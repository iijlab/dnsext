{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module DNS.Iterative.Server.QUIC where

-- GHC packages
import Control.Concurrent.STM (atomically, check, orElse, readTVar, registerDelay)
import qualified Control.Exception as E

-- dnsext-utils
import qualified DNS.ThreadAsync as TAsync
import DNS.Transport.Types

-- dnsext-do53 packages
import qualified DNS.Do53.Internal as DNS

-- other packages
import qualified Network.QUIC as QUIC
import qualified Network.QUIC.Internal as QUIC
import Network.QUIC.Server (ServerConfig (..))
import qualified Network.QUIC.Server as QUIC
import Network.TLS (Credentials (..), SessionManager)

-- this package
import DNS.Iterative.Imports
import DNS.Iterative.Internal (Env (..))
import DNS.Iterative.Server.Pipeline
import DNS.Iterative.Server.Stop
import DNS.Iterative.Server.Types
import DNS.Iterative.Server.UDP
import DNS.Iterative.Stats (incStatsDoQ, sessionStatsDoQ)

----------------------------------------------------------------

quicServers :: VcServerConfig -> ServerActions
quicServers VcServerConfig{..} synth env toCacher ss = do
    -- fixme: withLocationIOE naming
    when vc_interface_automatic $ mapM_ setPktInfo ss
    let quicserver = withLocationIOE "QUIC" $ do
            sessions <- newSessions
            stoppableDraining vc_stop (vc_drain ss) sessions $ \draining install ->
                QUIC.runWithSockets ss sconf{scInstallShutdownHandler = install} $
                    withSession sessions . go draining
    return [quicserver]
  where
    (_synth, foldCached, foldIterative) = extendSynthesis synth
    tmicro = vc_idle_timeout * 1_000_000
    deadline = (\late -> readTVar late >>= check) <$> registerDelay tmicro
    sconf = getServerConfig vc_credentials vc_session_manager "doq" (vc_idle_timeout * 1_000 + quicDeferMills) env
    quicDeferMills = 20 {- deferral until an exception is raised from quic library -}
    maxSize = fromIntegral vc_query_max_size
    go draining conn = sessionStatsDoQ (stats_ env) $ do
        info <- QUIC.getConnectionInfo conn
        let mysa = QUIC.localSockAddr info
            peersa = QUIC.remoteSockAddr info
            waitInput = return $ QUIC.waitAcceptableSTM conn
        (vcSess, toSender, fromX) <- initVcSession waitInput draining
        withVcTimer tmicro (atomically $ enableVcTimeout $ vcTimeout_ vcSess) $ \vcTimer -> do
            let recv = do
                    ended <- atomically $
                        (True <$ QUIC.connectionEndedSTM conn)
                            `orElse` (False <$ QUIC.waitAcceptableSTM conn)
                    -- The connection's end is the session's EOF.
                    if ended then return ("", PeerInfoVC peersa) else recvStream
                recvStream = do
                    strm <- QUIC.acceptStream conn
                    let peerInfo = PeerInfoStream peersa $ StreamQUIC strm
                    -- A stream never finished gives up after the idle timeout,
                    -- as PINGs keep the connection alive.
                    gaveUp <- deadline
                    let recvN =
                            QUIC.recvStreamWith strm 2048 gaveUp
                                >>= either (\_ -> E.throwIO DNS.GaveUp) return
                    bs <- DNS.recvVC maxSize recvN
                    checkReceived vc_slowloris_size vcTimer bs
                    incStatsDoQ peersa (stats_ env)
                    return (bs, peerInfo)
                send = getSendVC vcTimer $ \bs peerInfo -> do
                    case peerInfo of
                        PeerInfoStream _ (StreamQUIC strm) -> do
                            -- A peer granting no credit gives up likewise.
                            gaveUp <- deadline
                            let orGaveUp = either (\_ -> E.throwIO DNS.GaveUp) return
                                sendMany bss = QUIC.sendStreamManyWith strm bss gaveUp >>= orGaveUp
                            DNS.sendVC sendMany bs
                            QUIC.closeStreamWith strm (QUIC.ApplicationProtocolError 0) gaveUp >>= orGaveUp
                        _ -> return ()
                -- FIXME
                receiver = receiverVC "quic-recv" env vcSess recv toCacher
                           $ mkInput mysa toSender DoQ synth foldCached foldIterative
                sender = senderVC "quic-send" env vcSess send fromX
            TAsync.concurrently_ "bw.quic-send" sender "bw.quic-recv" receiver

getServerConfig :: Credentials -> SessionManager -> ByteString -> Int -> Env -> ServerConfig
getServerConfig creds sm alpn tmills env =
    QUIC.defaultServerConfig
        { scALPN = Just (\_ bss -> if alpn `elem` bss then return alpn else return "")
        , scCredentials = creds
        , scUse0RTT = True
        , scSessionManager = sm
        , QUIC.scParameters = (QUIC.scParameters QUIC.defaultServerConfig){QUIC.maxIdleTimeout = fromIntegral tmills}
        , QUIC.scKeyLog = putSSLKeyLog_ env
        , -- Draining is up to 'stoppableDraining', so a stop closes at once.
          QUIC.scShutdownGrace = 0
        }
