{-# LANGUAGE OverloadedStrings #-}

-- | Names whose A and AAAA are chosen from sites by which addresses are
--   up (design/GSLB.md).
module Site (
    Site (..),
    Target (..),
    HealthCheckConf (..),
    Sites,
    Mark (..),
    Status (..),
    noStatus,
    makeSites,
    loadSites,
    loadMarks,
    choose,
    monitored,
    unusedInSites,
) where

import Control.Applicative ((<|>))
import qualified Control.Exception as E
import Control.Monad (unless, when)
import Data.IORef
import Data.IP
import Data.List (nub, sort, (\\))
import Network.Socket (PortNumber)
import System.Directory (doesFileExist, executable, getPermissions)
import qualified System.IO.Error as E
import Text.Read (readMaybe)

import DNS.Config
import DNS.SVCB (SvcParamKey (..), https_params, https_target, lookupSvcParam, svcb_params, svcb_target)
import qualified DNS.SVCB as SVCB
import DNS.Types

import Config (checkRepeated, checkUnknown, getting)

-- $setup
-- >>> :seti -XOverloadedStrings
-- >>> import DNS.Types
-- >>> let a n i = ResourceRecord n A IN 60 (rd_a i)
-- >>> let aaaa n i = ResourceRecord n AAAA IN 60 (rd_aaaa i)
-- >>> let hc = HealthCheckConf 80 10 5 3 3 ""
-- >>> let tokyo = Site "tokyo" ["192.0.2.1", "192.0.2.2", "192.0.2.3", "2001:db8::1"]
-- >>> let osaka = Site "osaka" ["198.51.100.1", "198.51.100.2"]
-- >>> let sorry = Site "sorry" ["203.0.113.1"]
-- >>> let sites = [("www.example.", Target [tokyo, osaka] sorry hc)]
-- >>> let rrs = [a "www.example." "192.0.2.1", a "www.example." "192.0.2.2", a "www.example." "192.0.2.3", a "www.example." "198.51.100.1", a "www.example." "198.51.100.2", a "www.example." "203.0.113.1", aaaa "www.example." "2001:db8::1"]
-- >>> let served st = [show (rrtype r) ++ " " ++ maybe "" show (addrOf r) | r <- choose sites st rrs]
-- >>> let checked ips = Status (sort [(hc, ip) | ip <- ips]) []
-- >>> let s = CV_String

----------------------------------------------------------------

-- | Addresses taken together, usually those of one location.
data Site = Site
    { siteName :: String
    , siteAddrs :: [IP]
    -- ^ In the order they are served in
    }
    deriving (Eq, Show)

data Target = Target
    { targetFailover :: [Site]
    -- ^ In order of priority
    , targetFinalSite :: Site
    , targetHealthCheck :: HealthCheckConf
    }
    deriving (Eq, Show)

type Sites = [(Domain, Target)]

-- | How the addresses of a target are checked: by connecting to them
--   over TCP.  Times are in seconds.
data HealthCheckConf = HealthCheckConf
    { healthCheckPort :: PortNumber
    , healthCheckInterval :: Int
    , healthCheckTimeout :: Int
    , healthCheckDown :: Int
    -- ^ Failures in a row which take an address down
    , healthCheckUp :: Int
    -- ^ Successes in a row which bring it back
    , healthCheckNotify :: FilePath
    -- ^ The program told of each change, none if empty
    }
    deriving (Eq, Ord, Show)

-- | What the file @down@ of a zone names: an address or a site.
data Mark = MarkAddr IP | MarkSite String deriving (Eq, Ord, Show)

data Status = Status
    { statusChecked :: [(HealthCheckConf, IP)]
    -- ^ The addresses the checks found down, with how they were checked
    , statusDown :: [Mark]
    -- ^ Taken down by hand
    }
    deriving (Eq, Show)

noStatus :: Status
noStatus = Status [] []

----------------------------------------------------------------

-- | The sites and the targets served from them, from the file named by
--   @gslb-file@, which is in the shape of clove.conf: each @site@ or
--   @target@ begins a section.
--
-- >>> (== sites) <$> makeSites "example." [("site", s "tokyo"), ("addrs", CV_Strings ["192.0.2.1", "192.0.2.2", "192.0.2.3", "2001:db8::1"]), ("site", s "osaka"), ("addrs", CV_Strings ["198.51.100.1", "198.51.100.2"]), ("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example."), ("failover-groups", CV_Strings ["tokyo", "osaka"]), ("final-site", s "sorry")]
-- True
-- >>> map (healthCheckPort . targetHealthCheck . snd) <$> makeSites "example." [("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example."), ("final-site", s "sorry"), ("health-check-port", CV_Int 443)]
-- [443]
-- >>> makeSites "example." [("target", s "www.example."), ("failover-groups", s "tokyo"), ("final-site", s "tokyo")]
-- *** Exception: user error (www.example.: no such site: tokyo)
-- ...
-- >>> makeSites "example." [("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example."), ("failover-groups", s "sorry")]
-- *** Exception: user error (www.example.: no final-site)
-- ...
-- >>> makeSites "example." [("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example.org."), ("final-site", s "sorry")]
-- *** Exception: user error (www.example.org.: not in the zone)
-- ...
-- >>> makeSites "example." [("site", s "sorry"), ("addr", s "203.0.113.1")]
-- *** Exception: user error (sorry: unknown setting: addr)
-- ...
-- >>> makeSites "example." [("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example."), ("final-site", s "sorry"), ("health-check-interval", CV_Int 0)]
-- *** Exception: user error (www.example.: health-check-interval: not positive)
-- ...
-- >>> makeSites "example." [("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example."), ("final-site", s "sorry"), ("health-check-notify", s "/nonexistent")]
-- *** Exception: user error (www.example.: health-check-notify: not an executable file: /nonexistent)
-- ...
makeSites :: Domain -> [Conf] -> IO Sites
makeSites zone conf = do
    unless (null before) $ failure $ "settings before the first site or target: " ++ unwords (map fst before)
    sites <- mapM makeSite [c | c@(("site", _) : _) <- sections]
    dupl "site" $ map siteName sites
    targets <- mapM (makeTarget sites) [c | c@(("target", _) : _) <- sections]
    dupl "target" $ map (toRepresentation . fst) targets
    pure targets
  where
    (before, rest0) = break begins conf
    sections = loop rest0
    loop [] = []
    loop (c : cs) = let (body, rest) = break begins cs in (c : body) : loop rest
    begins (k, _) = k == "site" || k == "target"
    dupl what xs = case nub (xs \\ nub xs) of
        [] -> pure ()
        ds -> failure $ what ++ " given more than once: " ++ unwords ds

    makeSite c = do
        ref <- newIORef []
        name <- getting ref c "site" id ""
        addrs <- getting ref c "addrs" id []
        checkUnknown (name ++ ": ") ref c
        checkRepeated (name ++ ": ") c
        when ((readMaybe name :: Maybe IP) /= Nothing) $ failure $ "not a site name: " ++ name
        ips <- mapM (address name) addrs
        when (null ips) $ failure $ name ++ ": no addrs"
        pure $ Site name ips
    address name w = maybe (failure $ name ++ ": not an address: " ++ w) pure $ readMaybe w

    makeTarget sites c = do
        ref <- newIORef []
        d <- getting ref c "target" id ""
        fo <- getting ref c "failover-groups" id []
        lr <- getting ref c "final-site" id ""
        port <- getting ref c "health-check-port" id 80
        interval <- getting ref c "health-check-interval" id 10
        tout <- getting ref c "health-check-timeout" id 5
        down <- getting ref c "health-check-down" id 3
        up <- getting ref c "health-check-up" id 3
        notify <- getting ref c "health-check-notify" id ""
        checkUnknown (d ++ ": ") ref c
        checkRepeated (d ++ ": ") c
        let dom = fromRepresentation d
            here = failure . ((d ++ ": ") ++)
            find x = maybe (here $ "no such site: " ++ x) pure $ lookup x [(siteName st, st) | st <- sites]
        unless (dom `isSubDomainOf` zone) $ here "not in the zone"
        fo' <- mapM find fo
        dupl (d ++ ": failover-groups") fo
        when (null lr) $ here "no final-site"
        last' <- find lr
        mapM_
            (\(k, v) -> when (v <= (0 :: Int)) $ here $ k ++ ": not positive")
            [("health-check-interval", interval), ("health-check-timeout", tout), ("health-check-down", down), ("health-check-up", up)]
        unless (null notify) $ do
            ok <- doesFileExist notify
            exe <- if ok then executable <$> getPermissions notify else pure False
            unless exe $ here $ "health-check-notify: not an executable file: " ++ notify
        pure (dom, Target fo' last' $ HealthCheckConf port interval tout down up notify)

failure :: String -> IO a
failure = E.ioError . E.userError

-- | The sites of a zone, from the file named by @gslb-file@.
--   This function throws 'IOError', also when there is no such file.
loadSites :: Domain -> FilePath -> IO Sites
loadSites zone file = do
    there <- doesFileExist file
    unless there $ failure $ "gslb-file: no such file: " ++ file
    E.modifyIOError prefix $ loadFile file >>= makeSites zone
  where
    prefix e = E.ioeSetErrorString e $ file ++ ": " ++ E.ioeGetErrorString e

-- | The addresses and sites written in @down@, one to a line,
--   sorted so that two lists can be compared.  No file means none.
--   This function throws 'IOError'.
loadMarks :: Sites -> FilePath -> IO [Mark]
loadMarks sites file = do
    ls <- lines <$> readFile file `E.catch` absent
    nub . sort <$> mapM mark [w | l <- ls, w : _ <- [words $ takeWhile (/= '#') l]]
  where
    names = [siteName s | (_, t) <- sites, s <- targetFinalSite t : targetFailover t]
    mark w = case readMaybe w of
        Just ip -> pure $ MarkAddr ip
        Nothing
            | w `elem` names -> pure $ MarkSite w
            | otherwise -> E.ioError $ E.userError $ file ++ ": neither an address nor a site: " ++ w

absent :: IOError -> IO String
absent e
    | E.isDoesNotExistError e = pure ""
    | otherwise = E.throwIO e

----------------------------------------------------------------

-- | The records to serve.  For each target, the first site with an
--   address up, A and AAAA together, serves those up of the type asked,
--   which may be none; with no such site, the final site serves,
--   whatever is up or down.
--
-- >>> served $ checked []
-- ["A 192.0.2.1","A 192.0.2.2","A 192.0.2.3","AAAA 2001:db8::1"]
-- >>> served $ checked ["192.0.2.1"]
-- ["A 192.0.2.2","A 192.0.2.3","AAAA 2001:db8::1"]
-- >>> served $ checked ["192.0.2.1", "192.0.2.2", "192.0.2.3"]
-- ["AAAA 2001:db8::1"]
-- >>> served $ checked ["192.0.2.1", "192.0.2.2", "192.0.2.3", "2001:db8::1"]
-- ["A 198.51.100.1","A 198.51.100.2"]
-- >>> served $ checked ["192.0.2.1", "192.0.2.2", "192.0.2.3", "198.51.100.1", "198.51.100.2", "2001:db8::1"]
-- ["A 203.0.113.1"]
-- >>> served $ Status [] [MarkSite "tokyo"]
-- ["A 198.51.100.1","A 198.51.100.2"]
choose :: Sites -> Status -> [ResourceRecord] -> [ResourceRecord]
choose [] _ rrs = rrs
choose sites st rrs = filter keep rrs
  where
    keep r = case (lookup (rrname r) sites, addrOf r) of
        (Just t, Just ip) -> ip `elem` chosen t (rrname r) (rrtype r)
        _ -> True
    chosen t name typ = case filter alive $ targetFailover t of
        s : _ -> filter (isUp st t s) $ ofType s
        [] -> ofType $ targetFinalSite t
      where
        ofType s = filter (`elem` addrsOf rrs name typ) $ siteAddrs s
        alive s = any (isUp st t s) $ filter (`elem` addrsOf rrs name A ++ addrsOf rrs name AAAA) $ siteAddrs s

isUp :: Status -> Target -> Site -> IP -> Bool
isUp st t s ip
    | MarkSite (siteName s) `elem` statusDown st || MarkAddr ip `elem` statusDown st = False
    | otherwise = (targetHealthCheck t, ip) `notElem` statusChecked st

-- | The addresses to check, with how: those of the zone in the sites
--   which targets fail over to.
--
-- >>> map snd $ monitored sites rrs
-- [192.0.2.1,192.0.2.2,192.0.2.3,2001:db8::1,198.51.100.1,198.51.100.2]
monitored :: Sites -> [ResourceRecord] -> [(HealthCheckConf, IP)]
monitored sites rrs =
    nub
        [ (targetHealthCheck t, ip)
        | (name, t) <- sites
        , s <- targetFailover t
        , ip <- siteAddrs s
        , ip `elem` addrsOf rrs name A ++ addrsOf rrs name AAAA
        ]

-- | What in the sites does not fit the zone, and the address hints
--   for the targets in the zone (RFC 9460 Sec 7.3).
--
-- >>> unusedInSites sites (a "www.example." "192.0.2.9" : take 3 rrs ++ [aaaa "www.example." "2001:db8::1"])
-- ["www.example.: 192.0.2.9 is in no site","www.example.: osaka has 198.51.100.1, not in the zone","www.example.: osaka has 198.51.100.2, not in the zone","www.example.: sorry has 203.0.113.1, not in the zone","www.example.: the final site has no address in the zone"]
-- >>> let hint4 = SVCB.toSvcParams [(SPK_IPv4Hint, SVCB.spv_ipv4hint ["192.0.2.1"])]
-- >>> let hint6 = SVCB.toSvcParams [(SPK_IPv6Hint, SVCB.spv_ipv6hint ["2001:db8::1"])]
-- >>> unusedInSites sites (rrs ++ [ResourceRecord "www.example." SVCB.HTTPS IN 60 (SVCB.rd_https 1 "." hint4), ResourceRecord "shop.example." SVCB.HTTPS IN 60 (SVCB.rd_svcb 1 "www.example." hint6), ResourceRecord "api.example." SVCB.SVCB IN 60 (SVCB.rd_svcb 1 "www.example." hint4), ResourceRecord "mail.example." SVCB.HTTPS IN 60 (SVCB.rd_https 1 "." hint4)])
-- ["www.example.: www.example. HTTPS has ipv4hint","www.example.: shop.example. HTTPS has ipv6hint","www.example.: api.example. SVCB has ipv4hint"]
unusedInSites :: Sites -> [ResourceRecord] -> [String]
unusedInSites sites rrs = concatMap (\st -> unused st ++ hints st) sites
  where
    hints (name, _) =
        [ toRepresentation name ++ ": " ++ toRepresentation (rrname r) ++ " " ++ typ ++ " has " ++ k
        | r <- rrs
        , Just (typ, tn, ps) <- [svcbOf r]
        , (if tn == "." then rrname r else tn) == name
        , (key, k) <- [(SPK_IPv4Hint, "ipv4hint"), (SPK_IPv6Hint, "ipv6hint")]
        , Just _ <- [lookupSvcParam key ps]
        ]
    svcbOf r
        | rrtype r == SVCB.HTTPS = (,,) "HTTPS" <$> target r <*> params r
        | rrtype r == SVCB.SVCB = (,,) "SVCB" <$> target r <*> params r
        | otherwise = Nothing
    -- A zone file gives the data of HTTPS in the shape of SVCB.
    target r = (https_target <$> fromRData (rdata r)) <|> (svcb_target <$> fromRData (rdata r))
    params r = (https_params <$> fromRData (rdata r)) <|> (svcb_params <$> fromRData (rdata r))
    unused (name, t)
        | null ips = [n ++ "has no A or AAAA"]
        | otherwise =
            [n ++ show ip ++ " is in no site" | ip <- ips, ip `notElem` concatMap siteAddrs ss]
                ++ [n ++ siteName s ++ " has " ++ show ip ++ ", not in the zone" | s <- nub ss, ip <- siteAddrs s, ip `notElem` ips]
                ++ [n ++ "the final site has no address in the zone" | all (`notElem` ips) $ siteAddrs $ targetFinalSite t]
      where
        n = toRepresentation name ++ ": "
        ips = addrsOf rrs name A ++ addrsOf rrs name AAAA
        ss = targetFailover t ++ [targetFinalSite t]

addrsOf :: [ResourceRecord] -> Domain -> TYPE -> [IP]
addrsOf rrs name typ = [ip | r <- rrs, rrname r == name, rrtype r == typ, Just ip <- [addrOf r]]

addrOf :: ResourceRecord -> Maybe IP
addrOf r = case rrtype r of
    A -> IPv4 . a_ipv4 <$> fromRData (rdata r)
    AAAA -> IPv6 . aaaa_ipv6 <$> fromRData (rdata r)
    _ -> Nothing
