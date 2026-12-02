{-# LANGUAGE OverloadedStrings #-}

-- | Names whose A and AAAA records are chosen by which addresses are
--   down (design/GSLB.md).
module Pool (
    Policy (..),
    Pools,
    readPools,
    choose,
    candidates,
    unusedInPools,
    loadDown,
) where

import qualified Control.Exception as E
import Data.IP
import Data.List (nub, sort, sortOn, (\\))
import Data.Maybe (mapMaybe)
import qualified System.IO.Error as E
import Text.Read (readMaybe)

import DNS.Types

-- $setup
-- >>> :seti -XOverloadedStrings
-- >>> import DNS.Types
-- >>> let a n i = ResourceRecord n A IN 60 (rd_a i)
-- >>> let pools = [("www.example.", AllUp), ("api.example.", Failover ["192.0.2.2", "192.0.2.1"])]
-- >>> let rrs = [a "www.example." "192.0.2.1", a "www.example." "192.0.2.2", a "api.example." "192.0.2.1", a "api.example." "192.0.2.2"]
-- >>> let addrs = mapMaybe (\r -> (,) (rrname r) <$> addrOf r)

----------------------------------------------------------------

data Policy
    = -- | Every address which is not down
      AllUp
    | -- | The first of these which is not down
      Failover [IP]
    deriving (Eq, Show)

type Pools = [(Domain, Policy)]

-- | The pools of a zone, from @pool-all-up@ and @pool-failover@.  In
--   the latter a name is followed by its addresses in order of priority.
--
-- >>> readPools "example." ["www.example."] ["api.example.", "192.0.2.2", "192.0.2.1"]
-- Right [("www.example.",AllUp),("api.example.",Failover [192.0.2.2,192.0.2.1])]
-- >>> readPools "example." [] ["192.0.2.2", "api.example."]
-- Left "pool-failover: 192.0.2.2 comes before any name"
-- >>> readPools "example." ["www.example."] ["www.example.", "192.0.2.1"]
-- Left "pool-all-up, pool-failover: given more than once: www.example."
readPools :: Domain -> [String] -> [String] -> Either String Pools
readPools zone allup failover = do
    fo <- failovers failover
    let pools = [(fromRepresentation n, AllUp) | n <- allup] ++ fo
        names = map fst pools
    case nub (names \\ nub names) of
        [] -> pure ()
        ds -> Left $ "pool-all-up, pool-failover: given more than once: " ++ unwords (map toRepresentation ds)
    case filter (not . (`isSubDomainOf` zone)) names of
        [] -> pure ()
        ds -> Left $ "pool-all-up, pool-failover: not in the zone: " ++ unwords (map toRepresentation ds)
    pure pools
  where
    failovers :: [String] -> Either String Pools
    failovers [] = pure []
    failovers (s : ss)
        | isAddr s = Left $ "pool-failover: " ++ s ++ " comes before any name"
        | otherwise = case span isAddr ss of
            ([], _) -> Left $ "pool-failover: " ++ s ++ " has no address"
            (ips, rest) -> ((fromRepresentation s, Failover (mapMaybe readMaybe ips)) :) <$> failovers rest
    isAddr x = (readMaybe x :: Maybe IP) /= Nothing

----------------------------------------------------------------

-- | The records to serve: those of each pool, A and AAAA apart, left to
--   what is not down.  Where everything is down, what is served is
--   what would be served with nothing down.
--
-- >>> addrs $ choose pools [] rrs
-- [("www.example.",192.0.2.1),("www.example.",192.0.2.2),("api.example.",192.0.2.2)]
-- >>> addrs $ choose pools ["192.0.2.2"] rrs
-- [("www.example.",192.0.2.1),("api.example.",192.0.2.1)]
-- >>> addrs $ choose pools ["192.0.2.1", "192.0.2.2"] rrs
-- [("www.example.",192.0.2.1),("www.example.",192.0.2.2),("api.example.",192.0.2.2)]
choose :: Pools -> [IP] -> [ResourceRecord] -> [ResourceRecord]
choose [] _ rrs = rrs
choose pools down rrs = concatMap pick rrs
  where
    pick r = case (lookup (rrname r) pools, addrOf r) of
        (Just policy, Just ip)
            | ip `elem` chosen policy (rrname r) (rrtype r) -> [r]
            | otherwise -> []
        _ -> [r]
    chosen policy name typ = case policy of
        AllUp -> orAll $ filter up cands
        Failover prio -> case filter up $ ordered prio of
            ip : _ -> [ip]
            [] -> take 1 $ ordered prio
      where
        cands = [ip | r <- rrs, rrname r == name, rrtype r == typ, Just ip <- [addrOf r]]
        up = (`notElem` down)
        orAll [] = cands
        orAll ips = ips
        -- The candidates not listed come after the ones which are.
        ordered prio = sortOn (\ip -> length $ takeWhile (/= ip) prio) cands

-- | Every address the pools may serve.
--
-- >>> candidates pools rrs
-- [192.0.2.1,192.0.2.2]
candidates :: Pools -> [ResourceRecord] -> [IP]
candidates pools rrs = nub [ip | r <- rrs, rrname r `elem` map fst pools, Just ip <- [addrOf r]]

addrOf :: ResourceRecord -> Maybe IP
addrOf r = case rrtype r of
    A -> IPv4 . a_ipv4 <$> fromRData (rdata r)
    AAAA -> IPv6 . aaaa_ipv6 <$> fromRData (rdata r)
    _ -> Nothing

-- | What the pools name which the zone does not have: names without an
--   A or AAAA, and failover addresses which are not among them.
--
-- >>> unusedInPools (pools ++ [("ftp.example.", AllUp), ("db.example.", Failover ["192.0.2.3"])]) (rrs ++ [a "db.example." "192.0.2.4"])
-- ["ftp.example. has no A or AAAA","db.example. has no 192.0.2.3"]
unusedInPools :: Pools -> [ResourceRecord] -> [String]
unusedInPools pools rrs = concatMap unused pools
  where
    unused (name, policy) = case [ip | r <- rrs, rrname r == name, Just ip <- [addrOf r]] of
        [] -> [toRepresentation name ++ " has no A or AAAA"]
        ips -> case policy of
            Failover prio -> [toRepresentation name ++ " has no " ++ show ip | ip <- prio, ip `notElem` ips]
            AllUp -> []

----------------------------------------------------------------

-- | The addresses which are down, one to a line, sorted so that two
--   lists can be compared.  No file means none.
--   This function throws 'IOError'.
loadDown :: FilePath -> IO [IP]
loadDown file = do
    ls <- lines <$> readFile file `E.catch` absent
    nub . sort <$> mapM readLine [w | l <- ls, w : _ <- [words $ takeWhile (/= '#') l]]
  where
    absent e
        | E.isDoesNotExistError e = pure ""
        | otherwise = E.throwIO e
    readLine w = case readMaybe w of
        Just ip -> pure ip
        Nothing -> E.ioError $ E.userError $ file ++ ": not an address: " ++ w
