{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}

module Main where

-- GHC
import Control.Concurrent (killThread, threadDelay)
import Control.Concurrent.Async (mapConcurrently_, race_, waitCatch, waitCatchSTM)
import Control.Concurrent.STM
import Control.Exception (bracket_, finally, throwIO)
import Control.Monad
import Data.List (partition)
import Data.Maybe (isNothing)
import Data.ByteString.Builder
import Data.Functor
import qualified Data.IORef as I
import Data.Int (Int64)
import Data.String (fromString)
import GHC.Stats
import System.Environment (getArgs, lookupEnv)
import System.IO (BufferMode (..), IOMode (AppendMode), hClose, hSetBuffering, openFile)
import System.IO.Error (tryIOError)
import System.Posix (Handler (Catch), UserID, getRealUserID, installHandler, setEffectiveGroupID, setEffectiveUserID, sigHUP)
import System.Timeout (timeout)
import Text.Printf (printf)

-- dnsext-* deps
import DNS.Iterative.Server as Server
import qualified DNS.Log as Log
import qualified DNS.RRCache as Cache
import qualified DNS.SEC as DNS
import DNS.SVCB (TYPE (..))
import qualified DNS.SVCB as DNS
import qualified DNS.ThreadAsync as TAsync
import qualified DNS.ThreadStats as TStat
import qualified DNS.Types as DNS
import DNS.Types.Internal (TYPE (..))
import Network.Socket hiding (close)
import qualified Network.Socket as NS
import qualified Network.TLS.SessionTicket as ST

-- this package
import Config
import qualified DNSTAP as TAP
import qualified Monitor as Mon
import Prometheus
import SocketUtil
import Types
import qualified WebAPI as API

----------------------------------------------------------------

help :: IO ()
help = putStrLn "bowline [<confFile>] [<conf-key>=<conf-value> ...]"

----------------------------------------------------------------

run :: UserID -> IO Config -> IO ()
run ruid readConfig = do
    TStat.setThreadLabel "bw.main"
    -- TimeCache uses Control.AutoUpdate which
    -- does not provide a way to kill the internal thread.
    tcache <- newTimeCache
    conf <- readConfig
    (ri, nkSuccess, nkFailure, kSuccess, kFailure) <- newReloadInfo $ Server.getTime tcache
    let rsuccess = \case Reload -> nkSuccess; KeepCache -> kSuccess
        rfailure = \case Reload -> nkFailure; KeepCache -> kFailure
    go tcache Nothing ri (\m -> m{reloadSuccess = rsuccess, reloadFailure = rfailure}) conf [] (return ())
  where
    -- On reload, the next generation starts as soon as this one hands over
    -- its sockets. In the meantime, this one finishes its sessions.
    go tcache mcache ri um conf inherited waitOlder = do
        mng <- um <$> newControl readConfig
        gcache <- maybe (getCache tcache conf) return mcache
        void $ installHandler sigHUP (Catch $ reloadCmd mng KeepCache () ()) Nothing -- reloading with cache on SIGHUP
        pool <- I.newIORef inherited
        handed <- newEmptyTMVarIO
        closing <- I.newIORef (return ())
        -- The longest time a generation may take to end. It is
        -- graceful-shutdown-timeout plus resolve-timeout plus two seconds.
        let cap = (cnf_graceful_shutdown_timeout conf + 2) * 1000000 + cnf_resolve_timeout conf
            inherit key = I.atomicModifyIORef' pool $ \ks -> (filter ((/= key) . fst) ks, lookup key ks)
            -- Sockets handed over but not taken are closed once the older generations end.
            bound = do
                unused <- I.atomicModifyIORef' pool ([],)
                closer <- TAsync.async "bw.close-unused" $ waitOlder >> mapM_ (NS.close . snd) unused
                I.writeIORef closing $ void $ waitCatch closer
        gen <- TAsync.async "bw.generation" $
            runConfig tcache gcache mng ri ruid conf inherit bound (atomically . putTMVar handed)
        r <- atomically $ (Right <$> takeTMVar handed) `orElse` (Left <$> waitCatchSTM gen)
        socks <- case r of
            Right socks -> return socks
            -- This generation failed. The older generations still finish
            -- before bowline exits.
            Left (Left e) -> timeout cap waitOlder >> throwIO e
            Left (Right ()) -> return []
        let waitThis = do
                atomically (waitCatchSTM gen) >>= either (putStrLn . ("generation: " ++) . show) return
                join $ I.readIORef closing
            waitAll = waitOlder >> waitThis
        ctl <- getCommand mng
        case ctl of
            Quit -> do
                putStrLn "\nQuitting..." -- fixme
                done <- timeout cap waitAll
                when (isNothing done) $ putStrLn "graceful shutdown: a generation did not end in time. Exiting."
            Reload1 rconf -> do
                putStrLn "\nReloading..." -- fixme
                stopping <- TAsync.async "bw.stop-cache" $ waitThis >> stopCache (gcacheRRCacheOps gcache)
                go tcache Nothing ri um rconf socks $ waitOlder >> void (waitCatch stopping)
            KeepCache1 rconf -> do
                putStrLn "\nReloading with the current cache..." -- fixme
                go tcache (Just gcache) ri um rconf socks waitAll

-- | Identifies a socket handed from one generation to the next.
type SockKey = (SocketType, SockAddr)

-- | One generation of bowline's servers. It takes over sockets from the
--   previous generation and reports when everything is bound. When it is
--   told to stop, it hands its sockets to the next generation.
runConfig
    :: TimeCache -> GlobalCache -> Control -> [(String, IO Int64)] -> UserID -> Config
    -> (SockKey -> IO (Maybe Socket)) -> IO () -> ([(SockKey, Socket)] -> IO ()) -> IO ()
runConfig tcache gcache@GlobalCache{..} mng0 reloadInfo ruid conf@Config{..} inherit bound handOver = do
    -- Setup
    let check_for_v6_ns
            | cnf_disable_v6_ns = pure True
            | otherwise = do
                let disabled _ = putStrLn "cnf_disable_v6_ns is False, but disabling, because IPv6 is not supported." $> True
                foldAddrInfo disabled (\_ -> pure False) Datagram (Just "::") 53
        readTrustAnchors' ps ins = do
            unless (null ps) $ putStrLn $ "loading trust-anchor-file: " ++ unwords ps
            unless (null ins) $ putStrLn $ "insecure domains: " ++ show ins
            negateTrustAnchors ins <$> readTrustAnchors ps
        readRootHint' path = do
            putStrLn $ "loading root-hints: " ++ path
            readRootHint path
    disable_v6_ns <- check_for_v6_ns
    (runLogger, putLines, stopLogger, reopenLog0) <- getLogger ruid conf tcache
    (runSSLKeyLogger, putSSLKeyLog, killSSLKeyLogger) <- getSSLKeyLogger ruid conf
    stopper <- Server.newStopper
    -- 'Nothing' until this generation is told to stop. Then it holds the
    -- sockets that the next generation takes.
    wantedRef <- I.newIORef Nothing
    --
    let rootpriv = do
            (runWriter, putDNSTAP) <- TAP.new conf putLines
            trustAnchors <- readTrustAnchors' cnf_trust_anchor_file cnf_domain_insecures
            rootHint <- mapM readRootHint' cnf_root_hints
            let setOps = setRootHint rootHint . setRootAnchor trustAnchors . setRRCacheOps gcacheRRCacheOps . setTimeCache tcache
            chaosZones <- getIdentity conf <&> \id_ -> getChaosZones $ id_ ++ getVersion conf
            stubZones <- getStubZones cnf_stub_zones trustAnchors
            updateHistogram <- getUpdateHistogram $ putStrLn "response_time_seconds_sum is not supported for Int shorter than 64bit."
            env <-
                newEmptyEnv <&> \env0 ->
                    (setOps env0)
                        { shortLog_ = cnf_short_log
                        , logLines_ = putLines
                        , logDNSTAP_ = putDNSTAP
                        , disableV6NS_ = disable_v6_ns
                        , mixedCaseQuery_ = cnf_mixed_case_query
                        , authPort_ = cnf_auth_port
                        , chaosZones_ = chaosZones
                        , localZones_ = getLocalZones cnf_local_zones
                        , localSynthZones_ = getLocalSynthZones cnf_local_synth_zones
                        , stubZones_ = stubZones
                        , negativeTrustAnchors_ = getNegTrustAnchors cnf_domain_insecures
                        , maxNegativeTTL_ = cropMaxNegativeTTL cnf_cache_max_negative_ttl
                        , failureRcodeTTL_ = cropFailureRcodeTTL cnf_cache_failure_rcode_ttl
                        , maxQueryCount_ = cnf_max_global_quota
                        , udpLimit_ = fromIntegral cnf_udp_limit_size
                        , putSSLKeyLog_ = putSSLKeyLog
                        , reloadInfo_ = reloadInfo
                        , nsid_ = cnf_nsid
                        , updateHistogram_ = updateHistogram
                        }
            --  filled env available
            (sm, killSM) <- ST.newSessionTicketManager' ST.defaultConfig{ST.ticketLifetime = cnf_tls_session_ticket_lifetime}
            addrs <- zipWithM (bindServers inherit) (trans stopper wantedRef SynthNone cnf_credentials sm) =<< listenAddrs putStrLn conf cnf_dns_addrs
            dns64addrs <- zipWithM (bindServers inherit) (trans stopper wantedRef SynthDNS64 cnf_dns64_credentials sm) =<< listenAddrs putStrLn conf cnf_dns64_addrs
            (mas, monInfo) <- Mon.bindMonitor inherit conf env
            asocks <- API.bindAPIs conf
            return (runWriter, env, addrs ++ dns64addrs, mas, monInfo, asocks, killSM)
    -- recover root-privilege to bind network-port and to access private-key on reloading
    (runWriter, env, all_addrs, mas, monInfo, asocks, killSM) <- withRoot ruid conf rootpriv
    bound
    ownSocks <- mapM keyed $ concat [sks | (_, _, sks) <- all_addrs] ++ map fst mas
    -- actions list for threads
    cacherStats <- Server.getWorkerStats cnf_cachers
    workerStats <- Server.getWorkerStats cnf_workers
    pipelineStop <- newTVarIO False
    (cachers, workers, toCacher) <- Server.mkPipeline env cacherStats workerStats (readTVar pipelineStop >>= check)
    servers <- sequence [(n,sks,) <$> mkserv env toCacher sks | (n, mkserv, sks) <- all_addrs, not (null sks)]
    mng <- getControl env cacherStats workerStats mng0{reopenLog = reopenLog0}
    let srvInfo1 name sas = unwords $ (name ++ ":") : map show sas
        monitors srvInfo = Mon.monitors conf env mng gcache srvInfo mas monInfo
    monitor <- monitors <$> mapM (\(n, _mk, sks) -> srvInfo1 n <$> mapM getSocketName sks) all_addrs
    -- Run
    gcacheSetLogLn putLines
    stopWriter <- runWriter
    runLogger
    runSSLKeyLogger
    apis <- forM (zip [1 :: Int ..] asocks) $ \(i, s) -> do
        stop <- newEmptyTMVarIO
        done <- newEmptyTMVarIO
        tid <- TStat.forkIO ("bw.webapi-srv." ++ show i) $
            API.run mng (atomically . putTMVar stop) s `finally` atomically (putTMVar done ())
        return (tid, stop, done)
    let -- The web API is stopped before the next generation binds its addresses.
        stopAPIs = do
            sequence_ [join $ atomically $ takeTMVar stop `orElse` (return () <$ readTMVar done) | (_, stop, done) <- apis]
            sequence_ [atomically $ readTMVar done | (_, _, done) <- apis]
        -- In the teardown, the web API is given one second to end.
        -- Then it is killed.
        endAPIs = do
            expired <- TAsync.deadlineSTM 1000000
            forM_ apis $ \(tid, stop, done) -> do
                join $ atomically $ takeTMVar stop `orElse` (return () <$ (readTMVar done `orElse` expired))
                ended <- atomically $ (True <$ readTMVar done) `orElse` (False <$ expired)
                unless ended $ killThread tid
    let withNum name xs = zipWith (\i x -> (name ++ printf "%4d" i, x)) [1 :: Int ..] xs
    let concPipeline =
            conc
                [ TAsync.concurrentlyList_ (withNum "bw.cacher" cachers)
                , TAsync.concurrentlyList_ (withNum "bw.worker" workers)
                ]
        concServer = TAsync.concurrentlyList_ [(n, serve n ass `finally` release sks) | (n, sks, ass) <- servers]
        serve n ass = TAsync.concurrentlyList_ [(n, as) | as <- ass]
        -- A UDP socket the next generation does not take is closed as soon as
        -- its server ends, so that queries to its address do not go to a
        -- socket which nobody reads.
        release sks = I.readIORef wantedRef >>= \case
            Nothing -> return ()
            Just wanted ->
                mapM_ NS.close [s | ((st, sa), s) <- ownSocks, s `elem` sks, st == Datagram, (st, sa) `notElem` wanted]
    {- Advisedly separating 'dumper' thread from Async thread-tree
       - Keep the 'dumper' thread alive until the end for debugging purposes
       - Not to be affected by issued `cancel` to thread-tree
       - Stopped and waited for in the teardown of its generation             -}
    dumperDone <- newTVarIO False
    dumperEnded <- newTVarIO $ not cnf_threads_dumper
    let dumper = TStat.dumper (putLines Log.SYSTEM Nothing) (readTVar dumperDone >>= check)
    sequence_ [TStat.forkIO "bw.dumper" (dumper `finally` atomically (writeTVar dumperEnded True)) | cnf_threads_dumper]
    -- Queries received before the stop are answered. Two generations never
    -- read one socket at the same time.
    let stopServers = do
            atomically $ waitQuit mng0
            wanted <- getCommand mng0 >>= \case
                Quit -> return []
                Reload1 c -> listenKeys c
                KeepCache1 c -> listenKeys c
            I.writeIORef wantedRef $ Just wanted
            Server.stopAll stopper
        handOver' = conc [conc monitor, stopServers] >> stopAPIs >> passOn
        -- Listening sockets the next generation does not take are closed, freeing their addresses.
        passOn = do
            mwanted <- I.readIORef wantedRef
            forM_ mwanted $ \wanted -> do
                let (given, rest) = partition ((`elem` wanted) . fst) ownSocks
                mapM_ (NS.close . snd) $ filter ((== Stream) . fst . fst) rest
                handOver given
        -- Sessions not finished within graceful-shutdown-timeout are cut off.
        cutOff = do
            atomically $ Server.stopped stopper
            threadDelay $ cnf_graceful_shutdown_timeout * 1000000
            putLines Log.WARN Nothing ["graceful shutdown: sessions cut off after " ++ show cnf_graceful_shutdown_timeout ++ " s"]
        -- A query still being resolved is given resolve-timeout to end.
        stopPipeline = atomically (writeTVar pipelineStop True) >> threadDelay cnf_resolve_timeout
    race_ concPipeline (conc [concServer `race_` cutOff, handOver'] >> stopPipeline)
        -- Teardown
        `finally` do
            endAPIs
            atomically $ writeTVar dumperDone True
            stopWriter
            killSSLKeyLogger
            stopLogger
            -- The thread dumper has ended when the generation ends.
            atomically $ readTVar dumperEnded >>= check
            killSM
  where
    keyed s = do
        st <- getSocketType s
        sa <- getSocketName s
        return ((st, sa), s)
    trans stopper wantedRef synth creds sm =
        -- In the order of 'serverPorts'.
        map (\(name, servers) -> (name ++ st, servers))
            [ ("bw.udp-srv.", udpServers (udpconf stopper wantedRef) synth)
            , ("bw.tcp-srv.", tcpServers vcconf synth)
            , ("bw.h2c-srv.", http2cServers vcconf synth)
            , ("bw.h2-srv.", http2Servers vcconf synth)
            , ("bw.h3-srv.", http3Servers vcconf synth)
            , ("bw.tls-srv.", tlsServers vcconf synth)
            , ("bw.quic-srv.", quicServers vcconf synth)
            ]
      where
        st = case synth of
                 SynthNone -> "nn"
                 SynthDNS64 -> "64"
        vcconf =
            VcServerConfig
                { vc_query_max_size = cnf_vc_query_max_size
                , vc_idle_timeout = cnf_vc_idle_timeout
                , vc_slowloris_size = cnf_vc_slowloris_size
                , vc_credentials = creds
                , vc_session_manager = sm
                , vc_early_data_size = cnf_early_data_size
                , vc_interface_automatic = cnf_interface_automatic
                , vc_stop = stopper
                , vc_drain = notTaken wantedRef
                }
    conc = mapConcurrently_ id
    -- True if the next generation takes none of the sockets.
    -- False before the stop.
    notTaken wantedRef ss = I.readIORef wantedRef >>= \case
        Nothing -> return False
        Just wanted -> all ((`notElem` wanted) . fst) <$> mapM keyed ss
    udpconf stopper wantedRef =
        UdpServerConfig
            { udp_interface_automatic = cnf_interface_automatic
            , udp_stop = stopped stopper
            , udp_drain = notTaken wantedRef . (: [])
            }

main :: IO ()
main = do
    DNS.runInitIO $ do
        DNS.addResourceDataForDNSSEC
        DNS.addResourceDataForSVCB
    args <- getArgs
    ruid <- getRealUserID
    case args of
        [] -> run ruid (return defaultConfig)
        a : _
            | a `elem` ["-h", "-help", "--help"] -> help
        confFile : aargs -> run ruid (withRootConf ruid $ loadConfig confFile aargs)

----------------------------------------------------------------

-- | Whether each server runs, and on which socket type and port.
serverPorts :: Config -> [(Bool, SocketType, PortNumber)]
serverPorts Config{..} =
    [ (cnf_udp, Datagram, cnf_udp_port)
    , (cnf_tcp, Stream, cnf_tcp_port)
    , (cnf_h2c, Stream, cnf_h2c_port)
    , (cnf_h2, Stream, cnf_h2_port)
    , (cnf_h3, Datagram, cnf_h3_port)
    , (cnf_tls, Stream, cnf_tls_port)
    , (cnf_quic, Datagram, cnf_quic_port)
    ]

-- | The addresses of each server in 'serverPorts'.
--   A server that is turned off has none.
listenAddrs :: (String -> IO ()) -> Config -> [HostName] -> IO [[AddrInfo]]
listenAddrs logLn conf hosts = forM (serverPorts conf) $ \(on, sty, port) ->
    if on then ainfosSkipError logLn sty port hosts else return []

-- | The sockets a configuration binds for its servers and monitors.
listenKeys :: Config -> IO [SockKey]
listenKeys conf@Config{..} = do
    srvs <- mapM (listenAddrs noLog conf) [cnf_dns_addrs, cnf_dns64_addrs]
    mons <- Mon.monitorAddrs noLog conf
    return [(addrSocketType ai, addrAddress ai) | ai <- concat (concat srvs) ++ mons]
  where
    noLog _ = return ()

bindServers
    :: (SockKey -> IO (Maybe Socket))
    -> (String, a)
    -> [AddrInfo]
    -> IO (String, a, [Socket])
bindServers inherit (n, a) as = (n,a,) <$> mapM takeOrBind as
  where
    takeOrBind ai = maybe (openBind ai) return =<< inherit (addrSocketType ai, addrAddress ai)
    openBind ai@AddrInfo{addrAddress = sa} = withLocationIOE (show sa ++ "/" ++ n) $ do
        s <- openSocket ai
        setSocketOption s ReuseAddr 1
        when (addrFamily ai == AF_INET6) $ setSocketOption s IPv6Only 1
        withFdSocket s setCloseOnExecIfNeeded
        bind s sa
        when (addrSocketType ai == Stream) $ listen s 1024
        return s

----------------------------------------------------------------

getCache :: TimeCache -> Config -> IO GlobalCache
getCache tc Config{..} = do
    ref <- I.newIORef $ \_ _ _ -> return ()
    let memoLogLn msg = do
            putLines <- I.readIORef ref
            putLines Log.WARN Nothing [msg]
        cacheConf = RRCacheConf cnf_cache_size 1800 memoLogLn $ Server.getTime tc
    cacheOps <- newRRCacheOps cacheConf
    let setLog = I.writeIORef ref
    return $ GlobalCache cacheOps (getCacheControl cacheOps) setLog

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
getCacheControl :: RRCacheOps -> CacheControl
getCacheControl RRCacheOps{..} =
    emptyCacheControl
    { ccRemove = rmName, ccRemoveType = rmType, ccRemoveBogus = rmBogus, ccRemoveNegative = rmNeg, ccClear = clearCache }
  where
    rmName name     = mapM_ (rmType name) types
    rmType name ty  = removeCache (DNS.Question name ty DNS.IN)
    types = [A, AAAA, NS, SOA, CNAME, DNAME, MX, PTR, SRV, TYPE 35, SVCB, HTTPS]
    rmBogus   = filterCache (\_ _ hit _ -> Cache.hitCases1 (\_ -> True) notBogus hit)
    notBogus  = Cache.positiveCases (\_ -> True) (\_ -> False) (\_ _ -> True)
    rmNeg     = filterCache (\_ _ hit _ -> Cache.hitCases1 (\_ -> False) (\_ -> True) hit)
{- FOURMOLU_ENABLE -}

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
getLogger :: UserID -> Config -> TimeCache -> IO (IO (), Log.PutLines IO, IO (), IO ())
getLogger ruid conf@Config{..} TimeCache{..}
    | cnf_log = do
        let getpts
                | cnf_log_timestamp = getTimeStr <&> (. (' ' :))
                | otherwise = pure id
            result hreop Log.Ops{..} Log.LowOps{..} = return (void $ TStat.forkIO "bw.logger" runLogger, putLines, stopLogger, hreop reopenLogger)
            lk open close fr = Log.newHandleLogger getpts open close cnf_log_level $ result fr
            handle = lk (pure $ Log.stdHandle cnf_log_output) (\_ -> pure ()) (\_ -> pure ())
            file fn = lk (withRoot ruid conf $ openFile fn AppendMode) hClose id
        maybe handle file cnf_log_file
    | otherwise = do
        let p _ _ ~_ = return ()
            n = return ()
        return (return (), p, n, n)

{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
getSSLKeyLogger :: UserID -> Config -> IO (IO (), String -> IO (), IO ())
getSSLKeyLogger ruid conf =
    maybe (pure nolog) mkLogger =<< lookupEnv "BOWLINE_SSLKEYLOGFILE"
  where
    mkLogger fn = either left pure =<< tryIOError (logger' fn)
    left e = putStrLn ("sslkey-logfile: logger open failed: " ++ show e) $> nolog
    logger' fn = Log.newHandleLogger (pure id) (open fn) hClose Log.INFO $
        \Log.Ops{..} Log.LowOps{..} -> pure (void $ TStat.forkIO "bw.sslkey" runLogger, \s -> putLines Log.INFO Nothing [s], stopLogger)
    open fn = do
        fh <- withRoot ruid conf $ openFile fn AppendMode
        hSetBuffering fh LineBuffering
        putStrLn $ "sslkey-logfile: opened: " ++ fn
        pure fh
    nolog = (nop, \_ -> return (), nop)
    nop = return ()
{- FOURMOLU_ENABLE -}

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
getIdentity :: Config -> IO [(DNS.Domain, LocalZoneType, [RR])]
getIdentity Config{..}
    | cnf_hide_identity       = Server.identityRefuse
    | Just s <- cnf_identity  = Server.identityString s
    | otherwise             = case cnf_identity_option of
        []                 ->   Server.identityHash
        "refuse"  : _      ->   Server.identityRefuse
        "hash"    : _      ->   Server.identityHash
        "host"    : _      ->   Server.identityHost
        "string"  : s : _  ->   Server.identityString s
        _         : _      ->   Server.identityHash
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
getVersion :: Config -> [(DNS.Domain, LocalZoneType, [RR])]
getVersion Config{..}
    | cnf_hide_version       = Server.versionRefuse
    | Just s <- cnf_version  = Server.versionString s
    | otherwise            = case cnf_version_option of
        []                 ->  Server.versionBlank
        "refuse"  : _      ->  Server.versionRefuse
        "blank"   : _      ->  Server.versionBlank
        "show"    : _      ->  Server.versionShow
        "string"  : s : _  ->  Server.versionString s
        _         : _      ->  Server.versionBlank
{- FOURMOLU_ENABLE -}

----------------------------------------------------------------

getControl :: Env -> [WorkerStatOP] -> [WorkerStatOP] -> Control -> IO Control
getControl env cstats wstats mng0 = do
    let ucacheQSize = return (0, 0 {- TODO: update ServerMonitor to drop -})
        mng =
            mng0
                { getStats = getStats' env ucacheQSize
                , getWStats = getWStats' cstats wstats
                }
    return mng

----------------------------------------------------------------

getStats' :: Env -> IO (Int, Int) -> IO Builder
getStats' env _ucacheQSize = do
    enabled <- getRTSStatsEnabled
    gc <-
        if enabled
            then fromRTSStats <$> getRTSStats
            else return mempty
    st <- Server.getStats env "bowline_"
    return (gc <> st)

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
getWStats' :: [WorkerStatOP] -> [WorkerStatOP] -> IO Builder
getWStats' cstats wstats =
    format
    <$> (map ("cachers:" ++) <$> Server.pprWorkerStats 0 cstats)
    <*> (map ("workers:" ++) <$> Server.pprWorkerStats 1 wstats)
 where
   format x y = fromString . unlines $ x ++ y
{- FOURMOLU_ENABLE -}

----------------------------------------------------------------

-- | Checking if this process has the root privilege.
amIrootUser :: IO Bool
amIrootUser = (== 0) <$> getRealUserID

recoverRoot :: IO ()
recoverRoot = do
    setEffectiveUserID 0
    setEffectiveGroupID 0

-- | Setting user and group.
setGroupUser :: Config -> IO ()
setGroupUser Config{..} = do
    setEffectiveGroupID cnf_group
    setEffectiveUserID cnf_user

withRoot :: UserID -> Config -> IO a -> IO a
withRoot ruid conf act
    | ruid == 0 = bracket_ recoverRoot (setGroupUser conf) act
    | otherwise = act

withRootConf :: UserID -> IO Config -> IO Config
withRootConf ruid getConf
    | ruid == 0 = recoverRoot >> getConf >>= \conf -> setGroupUser conf $> conf
    | otherwise = getConf
