-- | Checking the addresses of the pools (design/GSLB.md).
module Check (
    checkZone,
    Health (..),
    step,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (mapConcurrently)
import qualified Control.Exception as E
import Control.Monad (unless, when)
import Data.IORef
import Data.IP
import Data.List (sort)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Network.Socket
import System.Timeout (timeout)

import DNS.Log

import Exception
import Pool
import Types

----------------------------------------------------------------

-- | Whether an address is up, and how many results in a row have said
--   otherwise.
data Health = Health Bool Int deriving (Eq, Show)

-- | The health after one more result, given the failures in a row
--   which take an address down and the successes which bring it back.
--
-- >>> scanl (step 3 2) (Health True 0) [False, False, True, False, False, False, True, True]
-- [Health True 0,Health True 1,Health True 2,Health True 0,Health True 1,Health True 2,Health False 0,Health False 1,Health True 0]
step :: Int -> Int -> Health -> Bool -> Health
step down _ (Health True n) ok
    | ok = Health True 0
    | n + 1 >= down = Health False 0
    | otherwise = Health True (n + 1)
step _ up (Health False n) ok
    | not ok = Health False 0
    | n + 1 >= up = Health True 0
    | otherwise = Health False (n + 1)

----------------------------------------------------------------

-- | Checking the zone's addresses for ever, telling the zone when the
--   ones which are down change.  An address is up until found down.
checkZone :: Env -> CheckConf -> IORef Zone -> IO ()
checkZone env cc zoneref = do
    label <- zoneLabel . zoneName <$> readIORef zoneref
    loopLogErrIn env WARNING label $ loop label M.empty
  where
    loop label healths = do
        z <- readIORef zoneref
        let ips = candidates (zonePools z) (zoneRRs z)
        oks <- mapConcurrently (reachable cc) ips
        let healths' =
                M.fromList
                    [ (ip, step (checkDown cc) (checkUp cc) (M.findWithDefault (Health True 0) ip healths) ok)
                    | (ip, ok) <- zip ips oks
                    ]
            isUp (Health u _) = u
            changed = [(ip, isUp h) | (ip, h) <- M.toList healths', maybe True isUp (M.lookup ip healths) /= isUp h]
            down = sort [ip | (ip, h) <- M.toList healths', not (isUp h)]
        unless (null changed) $
            envPutLines env WARNING Nothing [label ++ show ip ++ if u then " is up" else " is down" | (ip, u) <- changed]
        when (down /= zoneChecked z) $ do
            atomicModifyIORef' zoneref $ \z' -> (z'{zoneChecked = down}, ())
            zoneWakeUp z
        threadDelay $ checkInterval cc * 1000000
        loop label healths'

-- | Whether a TCP connection to the address can be made in time.
reachable :: CheckConf -> IP -> IO Bool
reachable cc ip = either (const False) isJust <$> trySync (timeout us conn)
  where
    us = checkTimeout cc * 1000000
    sa = toSockAddr (ip, checkPort cc)
    family = case ip of
        IPv4 _ -> AF_INET
        IPv6 _ -> AF_INET6
    conn = E.bracket (socket family Stream defaultProtocol) close (`connect` sa)
