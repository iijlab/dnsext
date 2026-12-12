{-# LANGUAGE OverloadedStrings #-}

-- | Names whose A and AAAA are chosen from sites by which addresses are
--   up (design/GSLB.md).
module Site (
    Site (..),
    Group (..),
    Target (..),
    Region (..),
    Method (..),
    GslbFile (..),
    HealthCheckConf (..),
    Sites,
    Mark (..),
    Status (..),
    noStatus,
    makeSites,
    loadSites,
    loadMarks,
    choose,
    addrOf,
    candidates,
    inRegion,
    monitored,
    unusedInSites,
    typesByRegion,
) where

import Control.Applicative ((<|>))
import qualified Control.Exception as E
import Control.Monad (unless, when)
import Data.IORef
import Data.IP
import Data.List (intercalate, isPrefixOf, nub, sort, (\\))
import Data.Maybe (fromMaybe)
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
-- >>> let tokyo = Site "tokyo" ["192.0.2.1", "192.0.2.2", "192.0.2.3", "2001:db8::1"] 1
-- >>> let osaka = Site "osaka" ["198.51.100.1", "198.51.100.2"] 1
-- >>> let sorry = Site "sorry" ["203.0.113.1"] 1
-- >>> let alone st = Group (siteName st) [st]
-- >>> let sites = [("www.example.", Target [alone tokyo, alone osaka] sorry hc [])]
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
    , siteWeight :: Int
    -- ^ How likely it is chosen in its group
    }
    deriving (Eq, Show)

-- | Sites one of which is chosen for each query by weight.  A site
--   outside any group is a group of its own, of the same name.
data Group = Group
    { groupName :: String
    , groupSites :: [Site]
    }
    deriving (Eq, Show)

data Target = Target
    { targetFailover :: [Group]
    -- ^ In order of priority
    , targetFinalSite :: Site
    , targetHealthCheck :: HealthCheckConf
    , targetRegions :: [(String, Target)]
    -- ^ What each region is served in place of this, by @in-region@
    }
    deriving (Eq, Show)

-- | A region, whose version of the zone is chosen by a TSIG key with
--   @transfer: axfr@, and by the countries of the client with
--   @transfer: clove-axfr@.
data Region = Region
    { regionName :: String
    , regionKey :: Maybe Domain
    -- ^ The name of a key in tsig-file
    , regionCountries :: [String]
    -- ^ ISO 3166-1 alpha-2 codes
    }
    deriving (Eq, Show)

-- | How the zone reaches the secondaries (design/GSLB.md).
data Method = ByAxfr | CloveAxfr deriving (Eq, Show)

-- | What the file named by @gslb-file@ says.
data GslbFile = GslbFile
    { fileRegions :: [Region]
    , fileMethod :: Method
    , fileGeoIP :: FilePath
    -- ^ The MMDB file the regions of @transfer: clove-axfr@ are
    --   looked up in
    , fileECS :: Bool
    -- ^ Whether the region is that of the client subnet (RFC 7871)
    , fileSites :: Sites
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

-- | What the file @down@ of a zone names: an address, or a site or a group by name.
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

-- | The regions, and the sites and the targets served from them, from
--   the file named by @gslb-file@, which is in the shape of clove.conf:
--   each @region@, @site@, @group@ or @target@ begins a section.
--   The sites after a @group@ are in it, up to the next @group@,
--   @region@ or @target@.
--
-- >>> (== sites) . fileSites <$> makeSites "example." [("site", s "tokyo"), ("addrs", CV_Strings ["192.0.2.1", "192.0.2.2", "192.0.2.3", "2001:db8::1"]), ("site", s "osaka"), ("addrs", CV_Strings ["198.51.100.1", "198.51.100.2"]), ("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example."), ("failover-groups", CV_Strings ["tokyo", "osaka"]), ("final-site", s "sorry")]
-- True
-- >>> map (healthCheckPort . targetHealthCheck . snd) . fileSites <$> makeSites "example." [("site", s "sorry"), ("addrs", s "203.0.113.1"), ("target", s "www.example."), ("final-site", s "sorry"), ("health-check-port", CV_Int 443)]
-- [443]
-- >>> makeSites "example." [("target", s "www.example."), ("failover-groups", s "tokyo"), ("final-site", s "tokyo")]
-- *** Exception: user error (www.example.: no such group or site: tokyo)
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
--
-- A target with @in-region@ takes what it leaves out from the one without.
--
-- >>> let regional = [("site", s "tokyo"), ("addrs", s "192.0.2.1"), ("site", s "virginia"), ("addrs", s "198.51.100.1"), ("site", s "sorry"), ("addrs", s "203.0.113.1"), ("region", s "us"), ("key", s "us.example."), ("target", s "www.example."), ("failover-groups", s "tokyo"), ("final-site", s "sorry")]
-- >>> GslbFile rs _ _ _ [(_, t)] <- makeSites "example." $ ("transfer", s "axfr") : regional ++ [("target", s "www.example."), ("in-region", s "us"), ("failover-groups", CV_Strings ["virginia", "tokyo"])]
-- >>> rs
-- [Region {regionName = "us", regionKey = Just "us.example.", regionCountries = []}]
-- >>> [(r, map groupName $ targetFailover u, siteName $ targetFinalSite u) | (r, u) <- targetRegions t]
-- [("us",["virginia","tokyo"],"sorry")]
-- >>> makeSites "example." $ regional ++ [("target", s "www.example."), ("in-region", s "eu"), ("failover-groups", s "tokyo")]
-- *** Exception: user error (www.example. in-region eu: no such region)
-- ...
-- >>> makeSites "example." $ regional ++ [("target", s "www.example."), ("in-region", s "us"), ("health-check-port", CV_Int 443)]
-- *** Exception: user error (www.example. in-region us: only in the target without in-region: health-check-port)
-- ...
-- >>> makeSites "example." $ regional ++ [("target", s "ftp.example."), ("in-region", s "us"), ("failover-groups", s "tokyo")]
-- *** Exception: user error (ftp.example. in-region us: no target without in-region)
-- ...
-- >>> makeSites "example." $ ("transfer", s "clove-axfr") : regional
-- *** Exception: user error (us: key: only with transfer: axfr)
-- ...
--
-- With @transfer: clove-axfr@, a region is given by countries.
--
-- >>> let cs = ("transfer", s "clove-axfr") : ("geoip-file", s "country.mmdb") : take 6 regional
-- >>> let www' = [("target", s "www.example."), ("failover-groups", s "tokyo"), ("final-site", s "sorry")]
-- >>> (\g -> (fileRegions g, fileMethod g)) <$> makeSites "example." (cs ++ [("region", s "jp"), ("country", CV_Strings ["JP", "KR"])] ++ www')
-- ([Region {regionName = "jp", regionKey = Nothing, regionCountries = ["JP","KR"]}],CloveAxfr)
-- >>> makeSites "example." $ ("geoip-file", s "country.mmdb") : drop 2 cs ++ www'
-- *** Exception: user error (transfer: axfr has no geoip-file)
-- ...
-- >>> makeSites "example." $ take 1 cs ++ drop 2 cs ++ [("region", s "jp"), ("country", s "JP")] ++ www'
-- *** Exception: user error (geoip-file: none for the regions)
-- ...
-- >>> fileECS <$> makeSites "example." (("ecs", CV_Bool True) : cs ++ www')
-- True
-- >>> makeSites "example." $ ("ecs", CV_Bool True) : drop 2 cs ++ www'
-- *** Exception: user error (transfer: axfr has no ecs)
-- ...
-- >>> makeSites "example." $ cs ++ [("region", s "jp"), ("country", s "JP"), ("region", s "kr"), ("country", CV_Strings ["KR", "JP"])] ++ www'
-- *** Exception: user error (country given more than once: JP)
-- ...
-- >>> makeSites "example." $ cs ++ [("region", s "jp"), ("country", s "Japan")] ++ www'
-- *** Exception: user error (jp: country: not two capital letters: Japan)
-- ...
-- >>> makeSites "example." $ regional ++ [("region", s "eu"), ("key", s "us.example.")]
-- *** Exception: user error (key given more than once: us.example.)
-- ...
--
-- A group is named in @failover-groups@; a site outside groups is a
-- group of its own.
--
-- >>> let grouped = [("site", s "sorry"), ("addrs", s "203.0.113.1"), ("group", s "tokyo"), ("site", s "tokyo1"), ("addrs", s "192.0.2.1"), ("weight", CV_Int 3)]
-- >>> let www = [("target", s "www.example."), ("failover-groups", CV_Strings ["tokyo", "sorry"]), ("final-site", s "sorry")]
-- >>> GslbFile _ _ _ _ [(_, gt)] <- makeSites "example." $ grouped ++ www
-- >>> [(groupName g, [(siteName x, siteWeight x) | x <- groupSites g]) | g <- targetFailover gt]
-- [("tokyo",[("tokyo1",3)]),("sorry",[("sorry",1)])]
-- >>> makeSites "example." $ grouped ++ [("site", s "tokyo2"), ("addrs", s "192.0.2.2")] ++ www
-- *** Exception: user error (www.example.: failover-groups: tokyo: more than one site, which only clove-axfr serves)
-- ...
-- >>> makeSites "example." $ grouped ++ www ++ [("site", s "osaka"), ("addrs", s "198.51.100.1")]
-- *** Exception: user error (site: osaka: after a target or a region)
-- ...
-- >>> makeSites "example." $ grouped ++ [("group", s "osaka")] ++ www
-- *** Exception: user error (group: osaka: no site)
-- ...
-- >>> makeSites "example." $ grouped ++ [("group", s "sorry"), ("site", s "sorry2"), ("addrs", s "203.0.113.2")] ++ www
-- *** Exception: user error (both a site and a group: sorry)
-- ...
-- >>> makeSites "example." $ grouped ++ [("target", s "www.example."), ("failover-groups", s "tokyo1"), ("final-site", s "sorry")]
-- *** Exception: user error (www.example.: failover-groups: tokyo1 is a site in the group tokyo)
-- ...
-- >>> makeSites "example." $ grouped ++ [("target", s "www.example."), ("failover-groups", s "tokyo"), ("final-site", s "tokyo")]
-- *** Exception: user error (www.example.: final-site: tokyo is a group)
-- ...
-- >>> makeSites "example." $ ("site", s "osaka") : ("addrs", s "198.51.100.1") : ("weight", CV_Int 2) : grouped ++ www
-- *** Exception: user error (osaka: weight: outside a group)
-- ...
-- >>> makeSites "example." $ grouped ++ [("site", s "tokyo2"), ("addrs", s "192.0.2.2"), ("weight", CV_Int 256)] ++ www
-- *** Exception: user error (tokyo2: weight: not in 1..255)
-- ...
makeSites :: Domain -> [Conf] -> IO GslbFile
makeSites zone conf = do
    ref0 <- newIORef []
    transfer <- getting ref0 before "transfer" id "axfr"
    geoip <- getting ref0 before "geoip-file" id ""
    ecs <- getting ref0 before "ecs" id False
    checkUnknown "" ref0 before
    checkRepeated "" before
    method <- case transfer :: String of
        "axfr" -> pure ByAxfr
        "clove-axfr" -> pure CloveAxfr
        _ -> failure $ "transfer: neither axfr nor clove-axfr: " ++ transfer
    regions <- mapM (makeRegion method) [c | c@(("region", _) : _) <- sections]
    dupl "region" $ map regionName regions
    dupl "key" [toRepresentation k | Just k <- map regionKey regions]
    dupl "country" $ concatMap regionCountries regions
    case method of
        ByAxfr -> do
            unless (null geoip) $ failure "transfer: axfr has no geoip-file"
            when ecs $ failure "transfer: axfr has no ecs"
        CloveAxfr -> when (null geoip && not (null regions)) $ failure "geoip-file: none for the regions"
    placed <- place Nothing False sections
    sites <- mapM makeSite [(g, c) | Right (g, c) <- placed]
    names <- mapM makeGroupName [c | Left c <- placed]
    dupl "site" $ map (siteName . snd) sites
    dupl "group" names
    case filter (`elem` names) $ map (siteName . snd) sites of
        [] -> pure ()
        ns -> failure $ "both a site and a group: " ++ unwords ns
    let members n = [st | (Just n', st) <- sites, n' == n]
        groups = [Group (siteName st) [st] | (Nothing, st) <- sites] ++ [Group n (members n) | n <- names]
    mapM_ (\n -> when (null $ members n) $ failure $ "group: " ++ n ++ ": no site") names
    let targetsOf regional = [c | c@(("target", _) : _) <- sections, regional == any ((== "in-region") . fst) c]
        env = (map snd sites, groups, [(siteName st, n) | (Just n, st) <- sites])
    bases <- mapM (makeTarget method env regions []) $ targetsOf False
    dupl "target" $ map (toRepresentation . fst3) bases
    regionals <- mapM (makeTarget method env regions [(d, t) | (d, _, t) <- bases]) $ targetsOf True
    dupl "target with in-region" [toRepresentation d ++ " " ++ r | (d, r, _) <- regionals]
    pure $ GslbFile regions method geoip ecs [(d, t{targetRegions = [(r, u) | (d', r, u) <- regionals, d' == d]}) | (d, _, t) <- bases]
  where
    (before, rest0) = break begins conf
    sections = loop rest0
    loop [] = []
    loop (c : cs) = let (body, rest) = break begins cs in (c : body) : loop rest
    begins (k, _) = k `elem` ["region", "site", "group", "target"]
    dupl what xs = case nub (xs \\ nub xs) of
        [] -> pure ()
        ds -> failure $ what ++ " given more than once: " ++ unwords ds
    fst3 (x, _, _) = x

    makeRegion method c = do
        ref <- newIORef []
        name <- getting ref c "region" id ""
        key <- getting ref c "key" id ("" :: String)
        countries <- getting ref c "country" id []
        checkUnknown (name ++ ": ") ref c
        checkRepeated (name ++ ": ") c
        when (null name) $ failure "region: no name"
        case method of
            ByAxfr -> do
                unless (null countries) $ failure $ name ++ ": country: only with transfer: clove-axfr"
                when (null key) $ failure $ name ++ ": no key"
            CloveAxfr -> do
                unless (null key) $ failure $ name ++ ": key: only with transfer: axfr"
                when (null countries) $ failure $ name ++ ": no country"
        case filter (\x -> length x /= 2 || not (all (`elem` ['A' .. 'Z']) x)) countries of
            [] -> pure ()
            x : _ -> failure $ name ++ ": country: not two capital letters: " ++ x
        pure $ Region name (if null key then Nothing else Just $ fromRepresentation key) countries

    -- Each site with the group it is in, by the order of the sections.
    -- Sites and groups come before regions and targets.
    place _ _ [] = pure []
    place g late (c@((k, v) : _) : cs) = case k of
        "group"
            | late -> failure $ "group: " ++ str v ++ ": after a target or a region"
            | otherwise -> (Left c :) <$> place (Just $ str v) late cs
        "site"
            | late -> failure $ "site: " ++ str v ++ ": after a target or a region"
            | otherwise -> (Right (g, c) :) <$> place g late cs
        _ -> place Nothing True cs
    place g late ([] : cs) = place g late cs
    str (CV_String x) = x
    str v = show v

    makeGroupName c = do
        ref <- newIORef []
        name <- getting ref c "group" id ""
        checkUnknown (name ++ ": ") ref c
        when (null name || (readMaybe name :: Maybe IP) /= Nothing) $ failure $ "not a group name: " ++ name
        pure name

    makeSite (g, c) = do
        ref <- newIORef []
        name <- getting ref c "site" id ""
        addrs <- getting ref c "addrs" id []
        weight <- getting ref c "weight" id 1
        checkUnknown (name ++ ": ") ref c
        checkRepeated (name ++ ": ") c
        when ((readMaybe name :: Maybe IP) /= Nothing) $ failure $ "not a site name: " ++ name
        ips <- mapM (address name) addrs
        when (null ips) $ failure $ name ++ ": no addrs"
        when (g == Nothing && any ((== "weight") . fst) c) $ failure $ name ++ ": weight: outside a group"
        when (weight < 1 || weight > (255 :: Int)) $ failure $ name ++ ": weight: not in 1..255"
        pure (g, Site name ips weight)
    address name w = maybe (failure $ name ++ ": not an address: " ++ w) pure $ readMaybe w

    -- With @in-region@, what is left out is taken from the base.
    makeTarget method (sites, groups, memberOf) regions bases c = do
        ref <- newIORef []
        d <- getting ref c "target" id ""
        rg <- getting ref c "in-region" id ""
        let dom = fromRepresentation d
            label = if null rg then d else d ++ " in-region " ++ rg
            here = failure . ((label ++ ": ") ++)
            findGroup x = case (lookup x [(groupName g, g) | g <- groups], lookup x memberOf) of
                (Just g, _)
                    | method == ByAxfr
                    , length (groupSites g) > 1 ->
                        here $ "failover-groups: " ++ x ++ ": more than one site, which only clove-axfr serves"
                    | otherwise -> pure g
                (_, Just g) -> here $ "failover-groups: " ++ x ++ " is a site in the group " ++ g
                _ -> here $ "no such group or site: " ++ x
            findSite x = case lookup x [(siteName st, st) | st <- sites] of
                Just st -> pure st
                Nothing
                    | x `elem` map groupName groups -> here $ "final-site: " ++ x ++ " is a group"
                    | otherwise -> here $ "no such site: " ++ x
        unless (dom `isSubDomainOf` zone) $ here "not in the zone"
        base <-
            if null rg
                then pure Nothing
                else do
                    unless (rg `elem` map regionName regions) $ here "no such region"
                    case [k | (k, _) <- c, "health-check-" `isPrefixOf` k] of
                        [] -> pure ()
                        ks -> here $ "only in the target without in-region: " ++ unwords ks
                    maybe (here "no target without in-region") (pure . Just) $ lookup dom bases
        let inherit f x = maybe x f base
        fo <- getting ref c "failover-groups" id $ inherit (map groupName . targetFailover) []
        lr <- getting ref c "final-site" id $ inherit (siteName . targetFinalSite) ""
        port <- getting ref c "health-check-port" id 80
        interval <- getting ref c "health-check-interval" id 10
        tout <- getting ref c "health-check-timeout" id 5
        down <- getting ref c "health-check-down" id 3
        up <- getting ref c "health-check-up" id 3
        notify <- getting ref c "health-check-notify" id ""
        checkUnknown (label ++ ": ") ref c
        checkRepeated (label ++ ": ") c
        fo' <- mapM findGroup fo
        dupl (label ++ ": failover-groups") fo
        when (null lr) $ here "no final-site"
        last' <- findSite lr
        mapM_
            (\(k, v) -> when (v <= (0 :: Int)) $ here $ k ++ ": not positive")
            [("health-check-interval", interval), ("health-check-timeout", tout), ("health-check-down", down), ("health-check-up", up)]
        unless (null notify) $ do
            ok <- doesFileExist notify
            exe <- if ok then executable <$> getPermissions notify else pure False
            unless exe $ here $ "health-check-notify: not an executable file: " ++ notify
        let hc = maybe (HealthCheckConf port interval tout down up notify) targetHealthCheck base
        pure (dom, rg, Target fo' last' hc [])

failure :: String -> IO a
failure = E.ioError . E.userError

-- | The regions and the sites of a zone, from the file named by
--   @gslb-file@.  This function throws 'IOError', also when there is no
--   such file.
loadSites :: Domain -> FilePath -> IO GslbFile
loadSites zone file = do
    there <- doesFileExist file
    unless there $ failure $ "gslb-file: no such file: " ++ file
    E.modifyIOError prefix $ loadFile file >>= makeSites zone
  where
    prefix e = E.ioeSetErrorString e $ file ++ ": " ++ E.ioeGetErrorString e

-- | The addresses, sites and groups written in @down@, one to a line,
--   sorted so that two lists can be compared.  No file means none.
--   This function throws 'IOError'.
loadMarks :: Sites -> FilePath -> IO [Mark]
loadMarks sites file = do
    ls <- lines <$> readFile file `E.catch` absent
    nub . sort <$> mapM mark [w | l <- ls, w : _ <- [words $ takeWhile (/= '#') l]]
  where
    names = [n | (_, t) <- sites, u <- versions t, n <- siteName (targetFinalSite u) : concatMap groupNames (targetFailover u)]
    groupNames g = groupName g : map siteName (groupSites g)
    mark w = case readMaybe w of
        Just ip -> pure $ MarkAddr ip
        Nothing
            | w `elem` names -> pure $ MarkSite w
            | otherwise -> E.ioError $ E.userError $ file ++ ": neither an address nor a site or a group: " ++ w

absent :: IOError -> IO String
absent e
    | E.isDoesNotExistError e = pure ""
    | otherwise = E.throwIO e

----------------------------------------------------------------

-- | The records to serve.  For each target, the first group with an
--   address up, A and AAAA together, serves those up of the type asked
--   in all its sites, which may be none; with no such group, the final
--   site serves, whatever is up or down.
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
--
-- A group serves the addresses up in all its sites, and @down@ may
-- name it.
--
-- >>> let kanto = Group "kanto" [tokyo, Site "yokohama" ["192.0.2.4"] 1]
-- >>> let rrs' = rrs ++ [a "www.example." "192.0.2.4"]
-- >>> let served' st = [maybe "" show (addrOf r) | r <- choose [("www.example.", Target [kanto, alone osaka] sorry hc [])] st rrs', rrtype r == A]
-- >>> served' $ checked ["192.0.2.1", "192.0.2.2", "192.0.2.3"]
-- ["192.0.2.4"]
-- >>> served' $ Status [] [MarkSite "kanto"]
-- ["198.51.100.1","198.51.100.2"]
choose :: Sites -> Status -> [ResourceRecord] -> [ResourceRecord]
choose [] _ rrs = rrs
choose sites st rrs = filter keep rrs
  where
    keep r = case (lookup (rrname r) sites, addrOf r) of
        (Just t, Just ip) -> ip `elem` concatMap snd (candidates st rrs (rrname r) t)
        _ -> True

-- | The sites a query for a target may be answered from, each with its
--   addresses up in the zone: those of the first group with an address
--   up, A and AAAA together, or else the final site, whatever is up or
--   down.
candidates :: Status -> [ResourceRecord] -> Domain -> Target -> [(Site, [IP])]
candidates st rrs name t = case filter alive $ targetFailover t of
    g : _ -> [(s, filter (isUp st t g s) $ inZone s) | s <- groupSites g]
    [] -> [(targetFinalSite t, inZone $ targetFinalSite t)]
  where
    inZone s = filter (`elem` addrsOf rrs name A ++ addrsOf rrs name AAAA) $ siteAddrs s
    alive g = or [any (isUp st t g s) $ inZone s | s <- groupSites g]

-- | The sites as a region is served them.
--
-- >>> let virginia = Site "virginia" ["198.51.100.1"] 1
-- >>> let rsites = [("www.example.", Target [alone tokyo, alone osaka] sorry hc [("us", Target [alone virginia] sorry hc [])])]
-- >>> map (map groupName . targetFailover . snd) $ inRegion "us" rsites
-- [["virginia"]]
-- >>> map (map groupName . targetFailover . snd) $ inRegion "jp" rsites
-- [["tokyo","osaka"]]
inRegion :: String -> Sites -> Sites
inRegion r sites = [(name, fromMaybe t $ lookup r $ targetRegions t) | (name, t) <- sites]

-- | The targets whose regions serve different types from their first
--   groups: with ECS, a negative answer for one region reaches the
--   others (design/GSLB.md).
--
-- >>> let virginia = Site "virginia" ["198.51.100.1"] 1
-- >>> typesByRegion [("www.example.", Target [alone tokyo] sorry hc [("us", Target [alone virginia] sorry hc [])])]
-- ["www.example.: the regions serve different types: A AAAA in the default region, A in us"]
-- >>> typesByRegion [("www.example.", Target [alone tokyo] sorry hc [("us", Target [alone tokyo] sorry hc [])])]
-- []
typesByRegion :: Sites -> [String]
typesByRegion sites =
    [ toRepresentation name ++ ": the regions serve different types: " ++ intercalate ", " [unwords ts ++ " in " ++ r | (r, ts) <- typed]
    | (name, t) <- sites
    , let typed = [("the default region", types t)] ++ [(r, types t') | (r, t') <- targetRegions t]
    , length (nub $ map snd typed) > 1
    ]
  where
    types t = case targetFailover t of
        g : _ -> [n | (n, isType) <- [("A", isV4), ("AAAA", not . isV4)], any isType $ concatMap siteAddrs $ groupSites g]
        [] -> []
    isV4 IPv4{} = True
    isV4 _ = False

-- | A target and what it is in each region.
versions :: Target -> [Target]
versions t = t : map snd (targetRegions t)

isUp :: Status -> Target -> Group -> Site -> IP -> Bool
isUp st t g s ip
    | any (`elem` statusDown st) [MarkSite (groupName g), MarkSite (siteName s), MarkAddr ip] = False
    | otherwise = (targetHealthCheck t, ip) `notElem` statusChecked st

-- | The addresses to check, with how: those of the zone in the sites
--   which targets fail over to, in any region.
--
-- >>> map snd $ monitored sites rrs
-- [192.0.2.1,192.0.2.2,192.0.2.3,2001:db8::1,198.51.100.1,198.51.100.2]
monitored :: Sites -> [ResourceRecord] -> [(HealthCheckConf, IP)]
monitored sites rrs =
    nub
        [ (targetHealthCheck t, ip)
        | (name, t) <- sites
        , g <- concatMap targetFailover $ versions t
        , s <- groupSites g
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
                ++ [n ++ "the final site has no address in the zone" | lr <- nub lrs, all (`notElem` ips) $ siteAddrs lr]
      where
        n = toRepresentation name ++ ": "
        ips = addrsOf rrs name A ++ addrsOf rrs name AAAA
        lrs = map targetFinalSite $ versions t
        ss = concatMap groupSites (concatMap targetFailover (versions t)) ++ lrs

addrsOf :: [ResourceRecord] -> Domain -> TYPE -> [IP]
addrsOf rrs name typ = [ip | r <- rrs, rrname r == name, rrtype r == typ, Just ip <- [addrOf r]]

addrOf :: ResourceRecord -> Maybe IP
addrOf r = case rrtype r of
    A -> IPv4 . a_ipv4 <$> fromRData (rdata r)
    AAAA -> IPv6 . aaaa_ipv6 <$> fromRData (rdata r)
    _ -> Nothing
