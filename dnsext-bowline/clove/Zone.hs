{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Zone (
    newZones,
    updateZone,
    updateMeta,
    findZoneAlist,
    findZoneFor,
    toZoneAlist,
    zoneDirectory,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.Function (on)
import Data.IORef
import Data.IP
import Data.IP.RouteTable
import Data.List
import Data.Maybe
import GHC.Event
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import qualified System.IO.Error as E
import System.Posix.Time (epochTime)
import Text.Read

import DNS.Auth.Algorithm
import DNS.Auth.DB
import DNS.Log
import DNS.SEC
import DNS.SEC.Verify
import DNS.TSIG (TSIGKey)
import DNS.Types
import DNS.Types.Time (EpochTime)

import Algo
import qualified Axfr
import Config
import Exception
import GeoIP (countryRanges)
import KeyFile
import Meta
import Net (unmapRange)
import Serial
import Site
import TSIGKeys
import Types

----------------------------------------------------------------

newZones :: ZoneCheck -> Env -> TSIGKeys -> [ZoneConf] -> IO [Zone]
newZones zcheck env keys zcs = do
    checkDuplicate names
    mapM (\zc -> newZone zcheck env keys (signedChildrenOf (fromRepresentation $ cnf_zone zc)) zc) zcs
  where
    names = map (fromRepresentation . cnf_zone) zcs
    signed = [fromRepresentation (cnf_zone zc) | zc <- zcs, cnf_signing zc]
    -- Which of the zones clove serves might be this one's to delegate.
    -- Only the ones it is the nearest of: with example., a.example. and
    -- b.a.example. all served, b.a.example. is a.example.'s to delegate
    -- and not example.'s.  Nothing has been read at this point, so a
    -- zone cut which clove does not serve cannot be seen from here and
    -- the answer is only a candidate; 'checkChildDS' settles it against
    -- what the zone turns out to say.
    signedChildrenOf p =
        [ c
        | c <- signed
        , c /= p
        , c `isSubDomainOf` p
        , not $ or [c /= m && c `isSubDomainOf` m | m <- names, m /= p, m `isSubDomainOf` p]
        ]

-- | Refusing to serve the same zone twice.  Two entries with the same
--   name share a directory, so they overwrite each other's serial and
--   key files, and they are told apart inconsistently: a query goes to
--   the most specific match while a transfer or a notify goes to the
--   first entry listed, so the access control of one entry ends up
--   guarding the data of the other.
checkDuplicate :: [Domain] -> IO ()
checkDuplicate zones = case nub (zones \\ nub zones) of
    [] -> return ()
    ds -> E.ioError $ E.userError $ "duplicate zone: " ++ unwords (map toRepresentation ds)

----------------------------------------------------------------

newZone :: ZoneCheck -> Env -> TSIGKeys -> [Domain] -> ZoneConf -> IO Zone
newZone zcheck env keys signedChildren zoneconf@ZoneConf{..} = do
    -- Whether the zone is signed is decided by the configuration alone.
    -- It must not depend on whether the initial load happens to succeed,
    -- otherwise a transient failure would silently turn the zone into an
    -- unsigned one for the whole life time of the process.  A bad signing
    -- configuration is fatal instead of being degraded into "unsigned".
    msigning <- withZoneName $ readSigning zcheck env zone zoneconf
    spoof <- withZoneName $ readSpoof zcheck zoneconf
    Gslb regions method geoip ecs sites <-
        if null cnf_gslb_file then pure (Gslb [] ByAxfr "" False []) else withZoneName $ loadSites zone cnf_gslb_file
    ranges <- if null geoip then pure ([], []) else withZoneName $ regionRanges env geoip regions
    when ecs $ mapM_ (\w -> envPutLines env WARNING Nothing [zoneLabel zone ++ w]) $ typesByRegion sites
    regionKeys <-
        withZoneName $
            mapM (\r -> maybe (pure Nothing) (namedKey keys ("region " ++ regionName r ++ ": key") . toRepresentation) $ regionKey r) regions
    -- Only a signed zone has a serial of its own to move (design/GSLB.md).
    when (not (null cnf_gslb_file) && not cnf_signing) $
        withZoneName $
            E.ioError $
                E.userError "gslb-file: only for a zone with signing: yes"
    notifyKey <- withZoneName $ namedKey keys "notify-key" cnf_notify_key
    -- Each switch gates its key as it does its address list below.
    allowNotifyKey <- gated cnf_allow_notify <$> withZoneName (namedKey keys "allow-notify-key" cnf_allow_notify_key)
    sourceKey <- withZoneName $ namedKey keys "source-key" cnf_source_key
    -- Refused rather than dropped, whether the switch above them is on
    -- or not (design/CONFIG.md).
    withZoneName $ do
        readable "notify-addrs" isIP cnf_notify_addrs
        readable "allow-notify-addrs" isIP cnf_allow_notify_addrs
        readable "allow-transfer-addrs" isRange cnf_allow_transfer_addrs
    transferKey <- gated cnf_allow_transfer <$> withZoneName (namedKey keys "allow-transfer-key" cnf_allow_transfer_key)
    -- The source is not read here.  Reading it can block for as long as
    -- an unreachable upstream takes to time out, and nothing is
    -- listening yet at this point, so every other zone would be
    -- unreachable for that whole time too.  syncZone loads it.
    -- Until then the zone is not ready, which is answered with SERVFAIL.
    -- Each switch gates its own address list.  Listing addresses is not
    -- by itself a permission: "allow-transfer: no" must deny the
    -- transfer even when allow-transfer-addrs is not empty.
    let (a4, a6)
            | cnf_allow_transfer = readIPRange cnf_allow_transfer_addrs
            | otherwise = ([], [])
        t4 = fromList $ map (,True) a4
        t6 = fromList $ map (,True) a6
        notify_addrs
            | cnf_notify = readIP cnf_notify_addrs
            | otherwise = []
        allow_notify_addrs
            | cnf_allow_notify = readIP cnf_allow_notify_addrs
            | otherwise = []
    -- A switch which is off leaves what is under it unused, which is
    -- said rather than refused (design/CONFIG.md).
    unusedUnder "allow-transfer" cnf_allow_transfer cnf_allow_transfer_key cnf_allow_transfer_addrs
    unusedUnder "allow-notify" cnf_allow_notify cnf_allow_notify_key cnf_allow_notify_addrs
    unusedUnder "notify" cnf_notify cnf_notify_key cnf_notify_addrs
    when (fromFile source && not (null cnf_source_key)) $
        envPutLines env WARNING Nothing [zoneLabel zone ++ "source is a file, so source-key is not used"]
    (wakeup, wait) <- initSync
    -- Nothing has been read yet, so the expire is counted from now: a
    -- source which never answers must not leave the zone waiting for a
    -- refresh which already happened.
    now <- currentTime
    batches <- newIORef Nothing
    return $
        Zone
            { zoneSignedChildren = signedChildren
            , zoneSpoof = spoof
            , zoneCheck = zcheck
            , zoneDB = emptyDB
            , zoneBatches = batches
            , zoneRRs = []
            , zoneRegionDBs = []
            , zoneSites = sites
            , zoneMethod = method
            , zoneRegions = [(regionName r, k) | (r, k) <- zip regions regionKeys]
            , zoneMetaDB = Nothing
            , zoneRanges = ranges
            , zoneECS = ecs
            , zoneMeta = Nothing
            , zoneMetaWanted = False
            , zoneMetaTried = Nothing
            , zoneChecked = []
            , zoneStatus = noStatus
            , zoneReady = False
            , zoneFromFile = fromFile source
            , zoneAnswered = now
            , zoneFailing = False
            , zoneNotifyAddrs = notify_addrs
            , zoneNotifyPort = cnf_notify_port
            , zoneAllowNotifyAddrs = allow_notify_addrs
            , zoneNotifyKey = notifyKey
            , zoneAllowNotifyKey = allowNotifyKey
            , zoneSourceKey = sourceKey
            , zoneTransferKey = transferKey
            , zoneAllowTransfer = cnf_allow_transfer
            , zoneAllowTransfer4 = t4
            , zoneAllowTransfer6 = t6
            , zoneName = zone
            , zoneSource = source
            , zoneSigning = msigning
            , zoneWakeUp = wakeup
            , zoneTimeoutWait = wait
            }
  where
    zone = fromRepresentation cnf_zone
    source = readSource zoneconf
    gated allowed mkey = if allowed then mkey else Nothing
    unusedUnder switch allowed key addrs =
        unless (allowed || (null key && null addrs)) $
            envPutLines
                env
                WARNING
                Nothing
                [zoneLabel zone ++ switch ++ " is no, so " ++ switch ++ "-key and " ++ switch ++ "-addrs are not used"]
    withZoneName action =
        action `E.catchIOError` \e ->
            E.ioError $ E.ioeSetErrorString e (zoneLabel zone ++ E.ioeGetErrorString e)

-- | The networks of each region, from the countries the regions are
--   given by.  A country with no network is worth a word: it is likely
--   a typing mistake.
regionRanges :: Env -> FilePath -> [Region] -> IO ([(AddrRange IPv4, String)], [(AddrRange IPv6, String)])
regionRanges env file regions = do
    db <- BS.readFile file
    (r4, r6) <- either (E.ioError . E.userError . ((file ++ ": ") ++)) pure $ countryRanges (map fst countryRegion) db
    let found = nub $ map snd r4 ++ map snd r6
    mapM_ (\c -> envPutLines env WARNING Nothing [file ++ ": no network in the country " ++ c]) $ map fst countryRegion \\ found
    let named = mapMaybe (\(n, c) -> (,) n <$> Data.List.lookup c countryRegion)
    pure (named r4, named r6)
  where
    countryRegion = [(c, regionName r) | r <- regions, c <- regionCountries r]

-- | Finding the key a setting names.  Naming one which is not in the
--   key file is a mistake worth stopping for: the alternative is a zone
--   which quietly goes on without the TSIG somebody asked for.
namedKey :: TSIGKeys -> String -> String -> IO (Maybe TSIGKey)
namedKey keys setting name
    | null name = return Nothing
    | otherwise = case lookupTSIGKey (fromRepresentation name) keys of
        Just k -> return $ Just k
        Nothing ->
            E.ioError $
                E.userError $
                    setting ++ ": no key named " ++ name ++ " in the key file"

fromFile :: Source -> Bool
fromFile (FromFile _) = True
fromFile _ = False

initSync :: IO (WakeUp, TimeoutWait)
initSync = do
    var <- newTVarIO False
    tmgr <- getSystemTimerManager
    return (wakeup var, wait var tmgr)
  where
    wakeup var = atomically $ writeTVar var True
    wait var tmgr mtout = case mtout of
        Nothing -> waitBody var
        Just tout -> E.bracket (register tout) cancel $ \_ -> waitBody var
      where
        register tout = registerTimeout tmgr (tout * 1000000) $ wakeup var
        cancel = unregisterTimeout tmgr
    waitBody var = atomically $ do
        v <- readTVar var
        check v
        writeTVar var False

----------------------------------------------------------------

-- | The flag says whether a key rollover was due, which is when a
--   signed zone is signed again even if its source has nothing new.
updateZone :: Env -> Bool -> IORef Zone -> IO ()
updateZone env rolled zoneref = do
    zone <- readIORef zoneref
    now <- currentTime
    er <- trySync $ loadSourceWithSigning env rolled zone
    case er of
        -- Nothing was read, so the zone stays as it was -- for as long
        -- as it may.
        Left se -> do
            logSomeErrIn env WARNING (zoneLabel $ zoneName zone) se
            ready <- stillOurs now zone
            store $ \z -> z{zoneReady = ready, zoneFailing = True}
        Right Loaded{..}
            | loadedAnswered ->
                store $ \z ->
                    z
                        { zoneReady = True
                        , zoneDB = loadedDB
                        , zoneBatches = loadedBatches
                        , zoneRegionDBs = loadedRegionDBs
                        , zoneMetaDB = loadedMetaDB
                        , zoneRRs = loadedRRs
                        , zoneStatus = loadedStatus
                        , zoneAnswered = now
                        , zoneFailing = False
                        }
            -- The source said nothing, but what was read last time may
            -- have been signed again, so the database is taken all the
            -- same.
            | otherwise -> do
                ready <- stillOurs now zone
                store $ \z ->
                    z
                        { zoneReady = ready
                        , zoneDB = loadedDB
                        , zoneBatches = loadedBatches
                        , zoneRegionDBs = loadedRegionDBs
                        , zoneMetaDB = loadedMetaDB
                        , zoneRRs = loadedRRs
                        , zoneStatus = loadedStatus
                        , zoneFailing = True
                        }
  where
    store f = atomicModifyIORef' zoneref $ \z -> (f z, ())
    -- RFC 1035 Sec 3.3.13: the expire is the longest a secondary may
    -- go on answering for a zone whose source has stopped answering.
    -- Past it the zone is not ours to speak for, and it is answered the
    -- way a zone which never loaded is -- SERVFAIL, without the
    -- authoritative bit.  A zone read from a file has no source to lose
    -- and never expires.
    stillOurs now zone
        | zoneFromFile zone = pure $ zoneReady zone
        | not (zoneReady zone) = pure False
        | age <= expire = pure True
        | otherwise = do
            envPutLines
                env
                WARNING
                Nothing
                [ zoneLabel (zoneName zone)
                    ++ "the source has not answered for "
                    ++ show age
                    ++ " seconds, past the expire of "
                    ++ show expire
                    ++ ": the zone is not ours to answer for any more"
                ]
            pure False
      where
        age = now - zoneAnswered zone
        expire = fromIntegral $ soa_expire $ dbRD_SOA $ zoneDB zone

currentTime :: IO EpochTime
currentTime = fromIntegral . fromEnum <$> epochTime

-- | A secondary asking its source for the meta zone of the zone, after
--   each new serial of the zone and after a notify for the meta zone
--   (design/GSLB.md).  One which is refused answers from the zone alone.
updateMeta :: Env -> IORef Zone -> IO ()
updateMeta env zoneref = do
    z <- readIORef zoneref
    let serial = soa_serial $ dbRD_SOA $ zoneDB z
        upstream = case zoneSource z of
            FromUpstream4 ip4 port -> Just (IPv4 ip4, port)
            FromUpstream6 ip6 port -> Just (IPv6 ip6, port)
            FromFile _ -> Nothing
    case (zoneSigning z, upstream) of
        (Just _, _) -> when (zoneMetaWanted z) $ do
            say WARNING z "signing: yes, so the meta zone is not used"
            store $ \x -> x{zoneMetaWanted = False}
        (Nothing, Just (ip, port))
            | zoneReady z && (zoneMetaWanted z || zoneMetaTried z /= Just serial) -> do
                er <- trySync $ Axfr.axfrQuery env (zoneSourceKey z) ip port $ metaName $ zoneName z
                fresh <- case either (Left . show) readMeta er of
                    Right m
                        | metaSerial m == serial -> do
                            when (isNothing $ zoneMeta z) $ say NOTICE z "the meta zone is in use"
                            pure $ Just m
                        | otherwise -> do
                            say DEBUG z $ "the meta zone has the serial " ++ show (metaSerial m) ++ ", not " ++ show serial
                            pure Nothing
                    Left e -> do
                        -- Once, rather than after every serial of a
                        -- source which is not a clove-axfr primary.
                        when (isJust (zoneMeta z) || isNothing (zoneMetaTried z)) $
                            say NOTICE z $
                                "no meta zone, so answered from the zone alone: " ++ e
                        pure Nothing
                store $ \x -> x{zoneMeta = fresh, zoneMetaWanted = False, zoneMetaTried = Just serial}
        _ -> pure ()
  where
    store f = atomicModifyIORef' zoneref $ \x -> (f x, ())
    say lvl z msg = envPutLines env lvl Nothing [zoneLabel (zoneName z) ++ msg]

----------------------------------------------------------------

-- | Directory holding the per-zone state, that is the serial file and
--   the key files.  It must exist before anything is stored into it.
--
--   The trailing dot of the zone is dropped, so that \"example.jp.\"
--   becomes \"example.jp\".  That would leave the root zone with an
--   empty path, so it gets a name of its own.  Two zones must never be
--   given the same directory -- they would overwrite each other's
--   serial and keys -- and the trailing dot of that name is what makes
--   it safe: dropping the trailing dot of a representation can never
--   leave another one, because a zone has no empty label.  Plain
--   \"root\" would have collided with the zone \"root.\".
zoneDirectory :: Domain -> FilePath
zoneDirectory zone = case toRepresentation zone of
    "." -> "root."
    rep -> init rep -- dropping the trailing dot

-- | What reading the source came to.
data Loaded = Loaded
    { loadedDB :: DB
    , loadedBatches :: IORef (Maybe [[ResourceRecord]])
    -- ^ Empty for a database just built, and the one the zone already
    --   has where the database is the one it already has.
    , loadedRegionDBs :: [(String, (DB, IORef (Maybe [[ResourceRecord]])))]
    , loadedMetaDB :: Maybe (DB, IORef (Maybe [[ResourceRecord]]))
    , loadedRRs :: [ResourceRecord]
    , loadedStatus :: Status
    , loadedAnswered :: Bool
    -- ^ Whether the source answered.  False when it could not be reached
    --   or would not be believed, in which case what is here is what was
    --   here before, signed again where a rollover was due.
    }

-- | Rebuilding the zone database, signing it again if it is a signed
--   one.  The records passed in are the ones obtained last time; they
--   are used again when the source turns out to have nothing new, so
--   that signing again at a rollover never waits on the source changing.
--   This function throws 'AuthException'.
loadSourceWithSigning :: Env -> Bool -> Zone -> IO Loaded
loadSourceWithSigning env rolled z = case zoneSigning z of
    Nothing -> unsigned
    Just signing -> signed signing
  where
    -- A database just built has nothing cut up yet.
    loadedWith db rrs answered status = do
        batches <- newIORef Nothing
        return $ Loaded db batches [] Nothing rrs status answered

    zone = zoneName z
    source = zoneSource z
    sites = zoneSites z
    regions = map fst $ zoneRegions z
    oldRRs = zoneRRs z
    key = zoneSourceKey z
    zoneDir = zoneDirectory zone

    -- An unsigned zone whose source has nothing new for us has nothing
    -- new to build, so the database it is already answering from is
    -- kept.  Building it again would give the same database, and for a
    -- large zone that is seconds of work and a second copy of it in
    -- memory beside the one in use, once every refresh interval, for
    -- nothing.  A signed zone is the other case: its signatures age
    -- whether the records do or not, which is what 'signed' below
    -- rebuilds for.
    unsigned = do
        createDirectoryIfMissing True zoneDir
        mserial <- loadSerial zoneDir
        got <- loadSource env key zone (sinceSerial oldRRs mserial) source
        case got of
            Transferred rrs -> do
                db <- makeDBforSecondary (zoneCheck z) zone rrs
                saveSerial zoneDir $ soa_serial $ fst $ dbSOA db
                loadedWith db rrs True noStatus
            Unchanged -> return $ Loaded (zoneDB z) (zoneBatches z) [] Nothing oldRRs noStatus True
            Unreachable -> return $ Loaded (zoneDB z) (zoneBatches z) [] Nothing oldRRs noStatus False

    -- What a signed zone owes each signed zone below it which clove
    -- also serves.  Without the DS the delegation is insecure, so the
    -- child signs for nothing and a resolver has no way to tell the
    -- child's data from anybody else's -- which is what
    -- insecure.mufj.jp was.  clove can see both halves here, so it says
    -- so rather than serving it.
    checkChildDS rrs = do
        refuse "delegated without a DS" [c | c <- ours, isCut c, not (hasDS c)]
        refuse "served below this zone with nothing delegating them" [c | c <- ours, not (isCut c)]
      where
        refuse :: String -> [Domain] -> IO ()
        refuse _ [] = return ()
        refuse what cs =
            E.throwIO $
                AuthException $
                    "signed zone(s) "
                        ++ what
                        ++ ": "
                        ++ unwords (map toRepresentation cs)
                        ++ " (--insecure serves it anyway)"
        hasDS c = any (\r -> rrtype r == DS && rrname r == c) rrs
        -- Where this zone hands off, its own apex aside.
        cuts = [rrname r | r <- rrs, rrtype r == NS, rrname r /= zone]
        isCut c = c `elem` cuts
        -- Which of the candidates are this zone's business at all.
        -- clove may hold a zone and its grandchild without holding what
        -- is between them, and then the DS belongs in the zone clove
        -- does not have -- where it could not see it in any case.  The
        -- candidates were worked out from the zone names alone, before
        -- any zone had been read, so this is the first point at which
        -- that can be told.
        ours = [c | c <- zoneSignedChildren z, not (cutAbove c)]
        cutAbove c = or [c /= m && c `isSubDomainOf` m | m <- cuts]

    signed signing = do
        createDirectoryIfMissing True zoneDir
        mupstream <- loadUpstreamSerial zoneDir
        got <- renewed <$> loadSource env key zone (sinceSerial oldRRs mupstream) source
        status <-
            if null sites
                then pure noStatus
                else Status (zoneChecked z) <$> loadMarks sites (zoneDir </> "down")
        -- Signed again only for something new, a rollover or a change in
        -- what the sites serve, so that the serial moves exactly when the
        -- zone does (#312).
        let served st = [choose (inRegion r sites) st oldRRs | r <- "" : regions]
            moved = status /= zoneStatus z && served status /= served (zoneStatus z)
        case (got, rolled || moved) of
            (Unchanged, False) -> kept status True
            (Unreachable, False) -> kept status False
            _ -> signWith signing status $ said got

    -- A ZSK is published for one rollover duration before it signs and
    -- one after, which covers the caches only if every TTL is shorter.
    -- The DNSKEY RRset takes the TTL of the SOA, which is among these.
    warnTTL duration rrs =
        when (longest >= fromIntegral duration) $
            envPutLines
                env
                WARNING
                Nothing
                [ zoneLabel zone
                    ++ "the longest TTL in the zone, "
                    ++ show (fromIntegral longest :: Int)
                    ++ ", is not shorter than zsk-rollover-duration ("
                    ++ show duration
                    ++ "), so resolvers may fail to validate across a rollover"
                ]
      where
        longest = maximum $ map rrttl rrs

    -- A file read again the same has nothing new either.
    renewed (Transferred rrs) | rrs == oldRRs = Unchanged
    renewed got = got

    kept status = return . Loaded (zoneDB z) (zoneBatches z) (zoneRegionDBs z) (zoneMetaDB z) oldRRs status

    -- Falling back on the records obtained last time when the source
    -- has nothing new, or nothing to say at all.  The flag says whether
    -- it answered: one which did not leaves the zone nearer its expire.
    said (Transferred rrs) = (True, rrs)
    said Unchanged = (True, oldRRs)
    said Unreachable = (False, oldRRs)

    signWith Signing{..} status (answered, rrs0) = do
        mserial <- loadSerial zoneDir
        (soa0, soarr0, rrs) <- checkRRs rrs0
        checkUnsigned rrs
        when (zoneCheck z == Checked) $ checkChildDS rrs
        warnTTL signingZSKRollover $ soarr0 : rrs
        mapM_ (\w -> envPutLines env WARNING Nothing [zoneLabel zone ++ w]) $ unusedInSites sites rrs
        let soa = soa0{soa_serial = nextSerial (soa_serial soa0) mserial}
            soarr = soarr0{rdata = toRData soa}
            -- TTL of the DNSKEY RRset: the zone's own, taken from the
            -- apex SOA.  Not the SOA minimum, which RFC 2308 Sec 4
            -- redefined as the negative caching TTL and which is
            -- commonly a few minutes; no rule makes it the TTL of the
            -- keys.  NSEC3 does take it, and makeDBforPrimary uses it
            -- there (RFC 5155 Sec 3).
            keyTTL = rrttl soarr0
            kskKeyConfig = signingKSKConfig{keyConfTTL = keyTTL}
            zskKeyConfig = signingZSKConfig{keyConfTTL = keyTTL}
        -- Asked before anything is loaded: a zone starting out has no
        -- key to be missing, and loading makes one where there is none.
        fresh <- startingOut zoneDir
        (keyInfoKSK, dnskeyrr) <- loadKSKInfo env fresh zoneDir kskKeyConfig
        signKey <- makeSigner kskKeyConfig keyInfoKSK
        ((_keyInfoZSK0, dnskeyrr0), (keyInfoZSK1, dnskeyrr1), (_keyInfoZSK2, dnskeyrr2)) <-
            loadZSKInfo env fresh zoneDir zskKeyConfig
        signZone0 <- makeSigner zskKeyConfig keyInfoZSK1
        let signZone = maybe signZone0 (`inNameOf` signZone0) signingSigner
        let build ss =
                makeDBforPrimary (zoneCheck z) zone signingN3P signKey signZone $
                    soarr : choose ss status rrs ++ [dnskeyrr, dnskeyrr0, dnskeyrr1, dnskeyrr2]
        db <- build sites
        -- Every version has the serial of the default one.
        rdbs <- mapM (\r -> (\d b -> (r, (d, b))) <$> build (inRegion r sites) <*> newIORef Nothing) regions
        -- The meta zone has the serial of the zone (design/GSLB.md).
        mdb <-
            if zoneMethod z /= CloveAxfr
                then pure Nothing
                else do
                    ms <-
                        sequence
                            [ MetaSite r name (siteName s) (siteWeight s) . concatMap (getRRs True) <$> signZone True set
                            | r <- "" : regions
                            , (name, t) <- inRegion r sites
                            , (s, ips) <- candidates status rrs name t
                            , typ <- [A, AAAA]
                            , let set = [x | x <- rrs, rrname x == name, rrtype x == typ, maybe False (`elem` ips) $ addrOf x]
                            , not $ null set
                            ]
                    let ds =
                            [ MetaDenial r name $ denialOf d name
                            | (r, d) <- ("", db) : [(r, d) | (r, (d, _)) <- rdbs]
                            , (name, _) <- sites
                            ]
                        (r4, r6) = zoneRanges z
                        meta = Meta (soa_serial soa) ms ds (fromList r4) (fromList r6) (zoneECS z)
                    mdb <- makeDBforSecondary Unchecked (metaName zone) $ metaRecords zone soarr meta
                    Just . (,) mdb <$> newIORef Nothing
        -- Stored only after the zone has been built successfully so
        -- that a failure does not inflate the serial.
        saveSerial zoneDir $ soa_serial soa
        unless (byMySelf source) $ saveUpstreamSerial zoneDir $ soa_serial soa0
        (\l -> l{loadedRegionDBs = rdbs, loadedMetaDB = mdb}) <$> loadedWith db rrs0 answered status

-- | Refusing to sign a zone which is signed already.
--
--   The source of a signed zone is expected to be the bare zone.  When
--   it carries RRSIGs, signing it again signs those RRSIGs too, and
--   publishes the upstream's keys beside ours, its NSEC3 chain beside
--   ours, and its SOA beside ours -- a zone which answers plausibly and
--   is thoroughly wrong.  Measured on a signed secondary of a signed
--   primary: eight DNSKEYs, two NSEC3PARAMs and two SOAs.
--
--   The zone is left as it was, which for a zone already serving means
--   it goes on serving what it had.
checkUnsigned :: [ResourceRecord] -> IO ()
checkUnsigned rrs
    | any ((== RRSIG) . rrtype) rrs =
        E.ioError $
            E.userError $
                "the source is signed already, so it is not signed again."
                    ++ "  Set signing to no to serve it as it comes, or take the"
                    ++ " signatures out of the source."
    | otherwise = return ()

byMySelf :: Source -> Bool
byMySelf (FromFile _) = True
byMySelf _ = False

-- | With nothing to fall back on there is nothing to be gained by
--   asking only for what is newer: fetch the zone whatever the stored
--   serial says.
sinceSerial :: [ResourceRecord] -> Maybe Serial -> Maybe Serial
sinceSerial oldRRs mserial
    | null oldRRs = Nothing
    | otherwise = mserial

-- | Going to the source for the zone.  A file is always there to be
--   read; an upstream may have nothing newer, or nothing to say.
--   This function throws 'AuthException'.
loadSource
    :: Env
    -> Maybe TSIGKey
    -> Domain
    -> Maybe Serial
    -> Source
    -> IO FromUpstream
loadSource env key zone mserial source = case source of
    FromUpstream4 ip4 port -> Axfr.client env key mserial (IPv4 ip4) port zone
    FromUpstream6 ip6 port -> Axfr.client env key mserial (IPv6 ip6) port zone
    FromFile fn -> Transferred <$> loadZoneFile zone fn

checkRRs :: [ResourceRecord] -> IO (RD_SOA, ResourceRecord, [ResourceRecord])
checkRRs [] = E.ioError $ E.userError "No RRs"
checkRRs (soarr : rrs) = case fromRData $ rdata soarr of
    Nothing -> E.ioError $ E.userError "SOA does not exist"
    Just soa -> return (soa, soarr, rrs)

----------------------------------------------------------------

-- | Refusing what a setting holds where it is not an address.
readable :: String -> (String -> Bool) -> [String] -> IO ()
readable setting ok ss = case filter (not . ok) ss of
    [] -> return ()
    bad -> E.ioError $ E.userError $ setting ++ ": not an address: " ++ unwords bad

isIP :: String -> Bool
isIP s = isJust (readMaybe s :: Maybe IP)

isRange :: String -> Bool
isRange s = isJust (readMaybe s :: Maybe (AddrRange IPv6)) || isJust (readMaybe s :: Maybe (AddrRange IPv4))

readIP :: [String] -> [IP]
readIP ss = mapMaybe readMaybe ss

-- | The configuration's addresses, sorted into the two families the
--   route tables are kept in.  A range written as IPv4-mapped goes with
--   the IPv4 ones, since that is what it is and that is the table an
--   IPv4 peer is looked for in.
readIPRange :: [String] -> ([AddrRange IPv4], [AddrRange IPv6])
readIPRange ss0 = loop id id ss0
  where
    loop b4 b6 [] = (b4 [], b6 [])
    loop b4 b6 (s : ss)
        | Just a6 <- readMaybe s = case unmapRange a6 of
            Just a4 -> loop (b4 . (a4 :)) b6 ss
            Nothing -> loop b4 (b6 . (a6 :)) ss
        | Just a4 <- readMaybe s = loop (b4 . (a4 :)) b6 ss
        | otherwise = loop b4 b6 ss

readSource :: ZoneConf -> Source
readSource ZoneConf{..}
    | Just a6 <- readMaybe cnf_source = FromUpstream6 a6 cnf_source_port
    | Just a4 <- readMaybe cnf_source = FromUpstream4 a4 cnf_source_port
    | otherwise = FromFile cnf_source

-- | The records a zone is to attach to its responses over and above
--   what it has to say, where the configuration names files of them.
--   Sending them is the whole point of the setting and there is no
--   honest use for it, so it needs --insecure -- refused rather than
--   ignored, as with 'readSigner'.
--
--   The files are read as zone files with the root for an origin, so
--   every name in them is written out in full.  That is what they are
--   for: a record a zone has any business sending is one below it, and
--   these are the others.
readSpoof :: ZoneCheck -> ZoneConf -> IO Spoof
readSpoof zcheck ZoneConf{..} = do
    answer <- section "spoof-answer" cnf_spoof_answer
    authority <- section "spoof-authority" cnf_spoof_authority
    additional <- section "spoof-additional" cnf_spoof_additional
    nxdomain <- denied cnf_spoof_nxdomain
    strip <- stripped cnf_spoof_strip
    pure
        Spoof
            { spoofAnswer = answer
            , spoofAuthority = authority
            , spoofAdditional = additional
            , spoofNxdomain = nxdomain
            , spoofStrip = strip
            }
  where
    section _ "" = pure []
    section setting file = insecureOnly setting file $ loadZoneFile "." file
    -- The names to deny, whatever is really there.  Denying a name
    -- which exists is not something a zone does by accident either, so
    -- it is gated the same way and refused just as loudly.
    denied :: [String] -> IO [Domain]
    denied [] = pure []
    denied ns =
        insecureOnly "spoof-nxdomain" (unwords ns) $
            pure $
                map fromRepresentation ns
    -- The types to leave out, gated like the rest.  A name which is
    -- not a type is refused.
    stripped :: [String] -> IO [TYPE]
    stripped [] = pure []
    stripped ts =
        insecureOnly "spoof-strip" (unwords ts) $
            mapM typeNamed ts
    typeNamed t = case readMaybe t of
        Just ty -> pure ty
        Nothing -> E.ioError $ E.userError $ "spoof-strip: " ++ t ++ ": not a type"
    insecureOnly setting what action = case zcheck of
        Checked ->
            E.ioError $
                E.userError $
                    setting ++ ": " ++ what ++ ": sending what is not ours needs --insecure"
        Unchecked -> action

-- | The zone to name in the signer field of the RRSIGs, where the
--   configuration says one.  Naming a zone which did not sign them is
--   what insecure.mufj.jp served, so it is refused unless clove was
--   started with --insecure -- refused rather than ignored, since a
--   configuration which asks for it and does not get it is not a
--   configuration anybody meant to write.
readSigner :: ZoneCheck -> String -> IO (Maybe Domain)
readSigner _ "" = return Nothing
readSigner Checked s =
    E.ioError $
        E.userError $
            "signer: " ++ s ++ ": naming another zone as the signer needs --insecure"
readSigner Unchecked s = return $ Just $ fromRepresentation s

-- | Signing in another zone's name: what is signed is signed as it
--   always was, and the signer field of the RRSIG is then made to say a
--   zone which did not sign it.  A resolver cannot verify the result
--   with any key it can reach, which is the point.
inNameOf :: Domain -> Signer -> Signer
inNameOf name signer grouped rrs = map rename <$> signer grouped rrs
  where
    rename rs = rs{rrsetsigSig = renameRR <$> rrsetsigSig rs}
    renameRR rr = case fromRData (rdata rr) of
        Nothing -> rr
        Just sig -> rr{rdata = toRData sig{rrsig_zone = name}}

readSigning :: ZoneCheck -> Env -> Domain -> ZoneConf -> IO (Maybe Signing)
readSigning zcheck env dom ZoneConf{..}
    | not cnf_signing = return Nothing
    | otherwise = do
        signer <- readSigner zcheck cnf_signer
        checkDurations cnf_rrsig_lifetime cnf_zsk_rollover_duration
        kskAlgo <- case toPubAlgo cnf_ksk_algo of
            Just pa0 -> return pa0
            Nothing -> E.ioError $ E.userError $ "Public Algo: " ++ cnf_ksk_algo ++ " is unknown"
        zskAlgo <- case toPubAlgo cnf_zsk_algo of
            Just pa0 -> return pa0
            Nothing -> E.ioError $ E.userError $ "Public Algo: " ++ cnf_zsk_algo ++ " is unknown"
        checkAlgorithms kskAlgo zskAlgo
        checkKeySize env "ksk" kskAlgo cnf_ksk_size
        checkKeySize env "zsk" zskAlgo cnf_zsk_size
        dd <- case toDsDigest cnf_ds_digest of
            Just dd0 -> return dd0
            Nothing -> E.ioError $ E.userError $ "DS Digest: " ++ cnf_ds_digest ++ " is unknown"
        let keyConfKSK =
                KeyConfig
                    { keyConfZone = dom
                    , keyConfPubAlg = kskAlgo
                    , keyConfDigestAlg = dd
                    , keyConfTTL = 3600 -- overridden by SOA
                    , keyConfLifetime = toDNSTime $ fromIntegral cnf_rrsig_lifetime
                    , keyConfType = KSK
                    , keyConfSize = cnf_ksk_size
                    }
        let keyConfZSK =
                KeyConfig
                    { keyConfZone = dom
                    , keyConfPubAlg = zskAlgo
                    , keyConfDigestAlg = dd
                    , keyConfTTL = 3600 -- overridden by SOA
                    , keyConfLifetime = toDNSTime $ fromIntegral cnf_rrsig_lifetime
                    , keyConfType = ZSK
                    , keyConfSize = cnf_zsk_size
                    }
        h <- case toNsec3Hash cnf_nsec3_hash of
            Just h0 -> return h0
            Nothing -> E.ioError $ E.userError $ "NSEC3 Hash: " ++ cnf_nsec3_hash ++ " is unknown"
        let params = defaultNSEC3PARAM{nsec3param_hashalg = h}
            mn3p
                | cnf_nsec3 = Just (nsec3Config params){nsec3OptOut = cnf_nsec3_optout}
                | otherwise = Nothing
        return $
            Just $
                Signing
                    { signingKSKConfig = keyConfKSK
                    , signingZSKConfig = keyConfZSK
                    , signingSigner = signer
                    , signingZSKRollover = cnf_zsk_rollover_duration
                    , signingN3P = mn3p
                    }

----------------------------------------------------------------

-- | Shortest a duration may be, in seconds.  A key is published a whole
--   rollover duration before it starts signing, so that duration has to
--   cover the TTL of the DNSKEY RRset for resolvers to have the key by
--   then, and those TTLs are hours; and a signature which lives less
--   than this is of no use with any sensible TTL either.
minDuration :: Int
minDuration = 3600

-- | The zone is re-signed once per rollover duration, so a signature
--   has to outlive that interval with room to spare -- otherwise it
--   expires in the gap before the next one is made.  A third of the
--   interval is the room asked for here.
checkDurations :: Int -> Int -> IO ()
checkDurations lifetime rollover
    | rollover < minDuration =
        failWith $
            "zsk-rollover-duration must be at least "
                ++ show minDuration
                ++ " seconds, but is "
                ++ show rollover
    | lifetime < minDuration =
        failWith $
            "rrsig-lifetime must be at least "
                ++ show minDuration
                ++ " seconds, but is "
                ++ show lifetime
    | 3 * lifetime < 4 * rollover =
        failWith $
            "rrsig-lifetime must be at least "
                ++ show needed
                ++ " seconds, a third longer than zsk-rollover-duration ("
                ++ show rollover
                ++ "), but is "
                ++ show lifetime
    | otherwise = return ()
  where
    needed = (4 * rollover + 2) `div` 3
    failWith = E.ioError . E.userError

-- | Refusing a KSK and a ZSK of different algorithms.
--
--   RFC 4035 Sec 2.2 asks for an RRSIG on every RRset by at least one
--   key of every algorithm in the apex DNSKEY RRset.  clove signs the
--   DNSKEY RRset with the KSK and everything else with the ZSK, one
--   algorithm each, so a zone whose two keys differ would advertise two
--   algorithms while signing nothing with both.  A validator which
--   implements only one of them could then follow no path through the
--   zone at all.
--
--   Signing with two algorithms at once is what an algorithm rollover
--   needs, and clove cannot express it: one KSK and one line of ZSKs is
--   all it keeps.  Better to say so than to produce a zone that looks
--   signed and is not usable.
checkAlgorithms :: PubAlg -> PubAlg -> IO ()
checkAlgorithms ksk zsk
    | ksk == zsk = return ()
    | otherwise =
        E.ioError $
            E.userError $
                "ksk-algo and zsk-algo must name the same algorithm, but are "
                    ++ show ksk
                    ++ " and "
                    ++ show zsk

-- | Whether an algorithm takes a key size at all.  The others have one
--   fixed by the curve they are named after.
isRSA :: PubAlg -> Bool
isRSA alg = alg `elem` [RSASHA1, RSASHA1_NSEC3_SHA1, RSASHA256, RSASHA512]

-- | Narrowest and widest RSA modulus, in bits.  RFC 3110 Sec 2 puts it
--   between 512 and 4096 for DNS.  The floor here is higher: 512 bits
--   has not been safe for a very long time, and RFC 8624 Sec 3.1 asks
--   for 2048.
minKeySize, maxKeySize :: Int
minKeySize = 1024
maxKeySize = 4096

-- | Checking the size of an RSA key.
--
--   Leaving it at the default of nothing gave a key crypton refused to
--   generate at all, and a few hundred bits gave one too small to hold
--   a SHA-256 signature -- in both cases after start up, as a bare
--   CryptoError_PrimeSizeInvalid or SignatureTooLong naming neither the
--   zone nor the setting, with the zone left on SERVFAIL.
--
--   The size is in bits and the generator divides it by eight, so a
--   size which is not a multiple of eight quietly yields a smaller key
--   than was asked for.
checkKeySize :: Env -> String -> PubAlg -> Int -> IO ()
checkKeySize env what alg size
    -- Not an error: a size left over from another algorithm does no
    -- harm.  But the operator plainly expects it to be used, so it is
    -- worth saying that it is not.
    | not (isRSA alg) =
        when (size /= 0) $
            envPutLines
                env
                WARNING
                Nothing
                [what ++ "-size is not used by " ++ show alg ++ ", but is set to " ++ show size]
    | size < minKeySize || size > maxKeySize =
        failWith $
            what
                ++ "-size must be between "
                ++ show minKeySize
                ++ " and "
                ++ show maxKeySize
                ++ " bits for "
                ++ show alg
                ++ ", but is "
                ++ show size
    | size `mod` 8 /= 0 =
        failWith $
            what ++ "-size must be a multiple of 8, but is " ++ show size
    | otherwise = return ()
  where
    failWith = E.ioError . E.userError

----------------------------------------------------------------

-- | Finding the zone a name belongs to.  A name below a delegation
--   point belongs to the zone below it, so the most specific of the
--   configured zones wins.  Taking the first match instead made
--   \"www.sub.example.jp\" land in \"example.jp\" whenever that zone
--   happened to be written first in the configuration file.
findZoneAlist :: Domain -> ZoneAlist -> Maybe (Domain, IORef Zone)
findZoneAlist dom alist = case filter (\(k, _) -> dom `isSubDomainOf` k) alist of
    [] -> Nothing
    xs -> Just $ maximumBy (compare `on` (labelsCount . fst)) xs

-- | Finding the zone a question belongs to, which is not always the
--   zone the name belongs to.
--
--   A DS lives on the upper side of the delegation, in the parent.  RFC
--   4035 Sec 3.1.4.1 has a server which is authoritative for the child
--   and not the parent answer \"no data\" for it, since it has no way of
--   knowing better; a server which has the parent as well does know
--   better and answers from there.  clove took the most specific zone
--   whatever was asked, so where it was the primary for both halves it
--   answered its own DS records away and made every delegation it
--   served look unsigned.
findZoneFor :: TYPE -> Domain -> ZoneAlist -> Maybe (Domain, IORef Zone)
findZoneFor DS dom alist = case findZoneAlist dom above of
    Just parent -> Just parent
    -- No parent here: the child is all clove has, which is the case the
    -- RFC has answer "no data" from the child's apex.
    Nothing -> findZoneAlist dom alist
  where
    above = [e | e@(k, _) <- alist, k /= dom]
findZoneFor _ dom alist = findZoneAlist dom alist

toZoneAlist :: [Zone] -> IO ZoneAlist
toZoneAlist zones = do
    refs <- mapM newIORef zones
    return $ zip names refs
  where
    names = map zoneName zones
