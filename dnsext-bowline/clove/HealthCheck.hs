-- | Checking the addresses of the targets (design/GSLB.md).
module HealthCheck (
    healthCheck,
    Health (..),
    step,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.Async (mapConcurrently, mapConcurrently_)
import qualified Control.Exception as E
import Control.Monad (unless, void, when)
import Data.IORef
import Data.IP
import Data.List (nub, sort)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Network.Socket
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

import DNS.Log
import DNS.Types (toRepresentation)

import Exception
import Site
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

-- | Checking the zone's addresses for ever, one loop for each way of
--   checking them, telling the zone when the ones which are down change.
--   An address is up until found down.
healthCheck :: Env -> IORef Zone -> IO ()
healthCheck env zoneref = do
    z0 <- readIORef zoneref
    let label = zoneLabel $ zoneName z0
        ccs = nub [targetHealthCheck t | (_, t) <- gslbSites (zoneGslb z0)]
    mapConcurrently_ (\cc -> loopLogErrIn env WARNING label $ loop label cc M.empty) ccs
  where
    loop label cc healths = do
        z <- readIORef zoneref
        let ips = [ip | (cc', ip) <- monitored (gslbSites (zoneGslb z)) (zoneRRs z), cc' == cc]
        oks <- mapConcurrently (reachable cc) ips
        let healths' =
                M.fromList
                    [ (ip, step (healthCheckDown cc) (healthCheckUp cc) (M.findWithDefault (Health True 0) ip healths) ok)
                    | (ip, ok) <- zip ips oks
                    ]
            isUp (Health u _) = u
            changed = [(ip, isUp h) | (ip, h) <- M.toList healths', maybe True isUp (M.lookup ip healths) /= isUp h]
            down = [(cc, ip) | (ip, h) <- M.toList healths', not (isUp h)]
            port = " port " ++ show (healthCheckPort cc)
        unless (null changed) $
            envPutLines env WARNING Nothing [label ++ show ip ++ port ++ if u then " is up" else " is down" | (ip, u) <- changed]
        unless (null $ healthCheckNotify cc) $
            mapM_
                (void . forkIO . notify env label (healthCheckNotify cc))
                [ (toRepresentation name, ip, u)
                | (ip, u) <- changed
                , (name, t) <- gslbSites (zoneGslb z)
                , (cc, ip) `elem` monitored [(name, t)] (zoneRRs z)
                ]
        moved <- atomicModifyIORef' zoneref $ \z' ->
            let new = sort $ down ++ filter ((/= cc) . fst) (zoneChecked z')
             in (z'{zoneChecked = new}, new /= zoneChecked z')
        when moved $ zoneWakeUp z
        threadDelay $ healthCheckInterval cc * 1000000
        loop label cc healths'

-- | Telling the program of a change: it is given the target, the
--   address and @up@ or @down@, with no shell in between.
notify :: Env -> String -> FilePath -> (String, IP, Bool) -> IO ()
notify env label prog (name, ip, u) = do
    r <- trySync $ readProcessWithExitCode prog [name, show ip, if u then "up" else "down"] ""
    case r of
        Right (ExitSuccess, _, _) -> pure ()
        Right (ExitFailure n, _, err) -> warn $ "exit " ++ show n ++ ": " ++ takeWhile (/= '\n') err
        Left e -> warn $ show e
  where
    warn w = envPutLines env WARNING Nothing [label ++ "health-check-notify: " ++ prog ++ ": " ++ w]

-- | Whether a TCP connection to the address can be made in time.
reachable :: HealthCheckConf -> IP -> IO Bool
reachable cc ip = either (const False) isJust <$> trySync (timeout us conn)
  where
    us = healthCheckTimeout cc * 1000000
    sa = toSockAddr (ip, healthCheckPort cc)
    family = case ip of
        IPv4 _ -> AF_INET
        IPv6 _ -> AF_INET6
    conn = E.bracket (socket family Stream defaultProtocol) close (`connect` sa)
