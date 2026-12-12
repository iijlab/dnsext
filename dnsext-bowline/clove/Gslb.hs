-- | The GSLB of a zone (design/GSLB.md): what a primary makes of
--   @gslb-file@ and signs besides the default version, and the meta
--   zone a secondary asks its source for.
module Gslb (
    loadGslb,
    metaVersion,
    updateMeta,
) where

import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.IORef
import Data.IP
import Data.IP.RouteTable (fromList)
import Data.List (nub, (\\))
import Data.Maybe (isJust, isNothing, mapMaybe)
import qualified System.IO.Error as E

import DNS.Auth.DB
import DNS.Log
import DNS.SEC.Verify (Signer)
import DNS.TSIG (TSIGKey)
import DNS.Types

import qualified Axfr
import Exception
import GeoIP (countryRanges)
import Meta
import Site
import Types

-- | What @gslb-file@ makes of a zone, given how to find the key a
--   setting names.  Only a signed zone has a serial of its own to move.
loadGslb :: Env -> (String -> String -> IO (Maybe TSIGKey)) -> Domain -> FilePath -> Bool -> IO Gslb
loadGslb _ _ _ "" _ = pure noGslb
loadGslb env namedKey zone file signing = do
    GslbFile regions method geoip ecs sites <- loadSites zone file
    ranges <- if null geoip then pure ([], []) else regionRanges env geoip regions
    when ecs $ mapM_ (\w -> envPutLines env WARNING Nothing [zoneLabel zone ++ w]) $ typesByRegion sites
    keys <- mapM (\r -> maybe (pure Nothing) (namedKey ("region " ++ regionName r ++ ": key") . toRepresentation) $ regionKey r) regions
    unless signing $ E.ioError $ E.userError "gslb-file: only for a zone with signing: yes"
    pure $ Gslb sites method (zip (map regionName regions) keys) ranges ecs

-- | The networks of each region, from the countries the regions are
--   given by.  A country with no network is worth a word: it is likely
--   a typing mistake.
regionRanges :: Env -> FilePath -> [Region] -> IO ([(AddrRange IPv4, String)], [(AddrRange IPv6, String)])
regionRanges env file regions = do
    db <- BS.readFile file
    (r4, r6) <- either (E.ioError . E.userError . ((file ++ ": ") ++)) pure $ countryRanges (map fst countryRegion) db
    let found = nub $ map snd r4 ++ map snd r6
    mapM_ (\c -> envPutLines env WARNING Nothing [file ++ ": no network in the country " ++ c]) $ map fst countryRegion \\ found
    let named = mapMaybe (\(n, c) -> (,) n <$> lookup c countryRegion)
    pure (named r4, named r6)
  where
    countryRegion = [(c, regionName r) | r <- regions, c <- regionCountries r]

-- | The meta zone of a primary with @transfer: clove-axfr@, made from
--   the default version and those of the regions, with the serial of the
--   zone.  'Nothing' for any other primary.
metaVersion :: Zone -> Signer -> Status -> [ResourceRecord] -> ResourceRecord -> DB -> [(String, Version)] -> IO (Maybe Version)
metaVersion z signZone status rrs soarr db rdbs
    | gslbMethod g /= CloveAxfr = pure Nothing
    | otherwise = do
        ms <-
            sequence
                [ MetaSite r name (siteName s) (siteWeight s) . concatMap (getRRs True) <$> signZone True set
                | r <- "" : map fst (gslbRegions g)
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
            (r4, r6) = gslbRanges g
            meta = Meta (soa_serial $ dbRD_SOA db) ms ds (fromList r4) (fromList r6) (gslbECS g)
        mdb <- makeDBforSecondary Unchecked (metaName zone) $ metaRecords zone soarr meta
        Just . (,) mdb <$> newIORef Nothing
  where
    g = zoneGslb z
    sites = gslbSites g
    zone = zoneName z

-- | A secondary asking its source for the meta zone of the zone, after
--   each new serial of the zone and after a notify for the meta zone.
--   One which is refused answers from the zone alone.
updateMeta :: Env -> IORef Zone -> IO ()
updateMeta env zoneref = do
    z <- readIORef zoneref
    let ms = zoneMeta z
        serial = soa_serial $ dbRD_SOA $ zoneDB z
        upstream = case zoneSource z of
            FromUpstream4 ip4 port -> Just (IPv4 ip4, port)
            FromUpstream6 ip6 port -> Just (IPv6 ip6, port)
            FromFile _ -> Nothing
    case (zoneSigning z, upstream) of
        (Just _, _) -> when (metaWanted ms) $ do
            say WARNING z "signing: yes, so the meta zone is not used"
            store $ \x -> x{metaWanted = False}
        (Nothing, Just (ip, port))
            | zoneReady z && (metaWanted ms || metaTried ms /= Just serial) -> do
                er <- trySync $ Axfr.axfrQuery env (zoneSourceKey z) ip port $ metaName $ zoneName z
                fresh <- case either (Left . show) readMeta er of
                    Right m
                        | metaSerial m == serial -> do
                            when (isNothing $ metaCurrent ms) $ say NOTICE z "the meta zone is in use"
                            pure $ Just m
                        | otherwise -> do
                            say DEBUG z $ "the meta zone has the serial " ++ show (metaSerial m) ++ ", not " ++ show serial
                            pure Nothing
                    Left e -> do
                        -- Once, rather than after every serial of a
                        -- source which is not a clove-axfr primary.
                        when (isJust (metaCurrent ms) || isNothing (metaTried ms)) $
                            say NOTICE z $
                                "no meta zone, so answered from the zone alone: " ++ e
                        pure Nothing
                store $ const $ MetaState fresh False (Just serial)
        _ -> pure ()
  where
    store f = atomicModifyIORef' zoneref $ \x -> (x{zoneMeta = f $ zoneMeta x}, ())
    say lvl z msg = envPutLines env lvl Nothing [zoneLabel (zoneName z) ++ msg]
