{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module DNS.DoX.TLS where

import Control.Concurrent.STM (STM, retry)
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import Data.ByteString.Char8 ()
import qualified Data.ByteString.Lazy as LBS
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Network.HTTP2.TLS.Client as H2TLS
import qualified Network.HTTP2.TLS.Internal as H2TLS
import Network.TLS

import DNS.Do53.Internal
import DNS.DoX.GiveUp
import DNS.DoX.Imports
import DNS.DoX.SAN
import qualified DNS.Log as Log
import DNS.ThreadAsync (deadlineSTM)
import DNS.Types

tlsPersistentResolver :: PersistentResolver
tlsPersistentResolver ri@ResolveInfo{..} body = toDNSError "tlsPersistentResolver" $ do
    settings <- makeSettings ri tag
    -- Using a fresh connection
    runDoT ri settings $ \ctx -> do
        let -- connection timeout, not query timeout
            to = ractionTimeoutTime rinfoActions * 10
        -- One reader for the connection: recvTLS hands over a whole TLS
        -- record, so two answers written together arrive together and
        -- a reader made for each message would drop the second.
        -- 'stopRef' holds the give-up of the current receive.
        stopRef <- newIORef retry
        recvVC' <- makeRecvVC rinfoVCLimit $ readIORef stopRef >>= recvDoTWith ctx
        let recvDoT g =
                maybe (E.throwIO TimeoutExpired) return
                    =<< withDeadline to (\d -> writeIORef stopRef (g <|> d) >> recvVC')
        vcPersistentResolver tag (sendDoT ctx) recvDoT ri body
  where
    tag = nameTag ri "TLS"

makeSettings :: ResolveInfo -> NameTag -> IO H2TLS.Settings
makeSettings ResolveInfo{..} tag = do
    resInfos <- ractionResumptionInfo rinfoActions tag
    return $
        H2TLS.defaultSettings
            { H2TLS.settingsValidateCert = ractionValidate rinfoActions
            , H2TLS.settingsOnServerCertificate =
                makeOnServerCertificate (ractionLog rinfoActions Log.DEMO Nothing . (: [])) $ ractionServerAltName rinfoActions
            , H2TLS.settingsUseEarlyData = ractionUseEarlyData rinfoActions
            , -- TLS SNI
              H2TLS.settingsServerNameOverride = rinfoServerName
            , H2TLS.settingsUseServerNameIndication = False
            , H2TLS.settingsKeyLogger = ractionKeyLog rinfoActions
            , H2TLS.settingsWantSessionResumeList =
                mapMaybe decodeTLSResumption resInfos
            , H2TLS.settingsSessionManager =
                noSessionManager
                    { sessionEstablish = \sid sd -> do
                        mapM_ (ractionOnResumptionInfo rinfoActions tag) $
                            encodeTLSResumption sid sd
                        return Nothing
                    }
            , H2TLS.settingsOnServerFinished = \i -> do
                let ~ver = if infoVersion i == TLS13 then "v1.3" else "v1.2"
                    ~mode = case infoTLS13HandshakeMode i of
                        Nothing -> if infoTLS12Resumption i then "Resumption" else "FullHandshake"
                        Just PreSharedKey -> "Resumption"
                        Just RTT0 -> "0-RTT"
                        Just x -> show x
                    ~msg = ver ++ "(" ++ mode ++ ")"
                ractionOnConnectionInfo rinfoActions tag msg
            , -- intentionally 10 times larger
              H2TLS.settingsTimeout = case ractionTimeoutTime rinfoActions of
                -- A negative timeout never expires. 0 disables the timeout.
                t | t < 0 -> 0
                  | otherwise -> max 1 (t `div` 100000)
            }

-- | A TLS session to resume: the session ID with a two-byte length,
--   then the session data in the format of 'encodeSessionData'.
encodeTLSResumption :: SessionID -> SessionData -> Maybe ByteString
encodeTLSResumption sid sd
    | len > 0xffff = Nothing
    | otherwise = mappend (BS.pack [fromIntegral (len `shiftR` 8), fromIntegral len] <> sid) <$> encodeSessionData sd
  where
    len = BS.length sid

-- | Decoding what 'encodeTLSResumption' made.
--
-- >>> decodeTLSResumption $ BS.pack [0, 1]
-- Nothing
decodeTLSResumption :: ByteString -> Maybe (SessionID, SessionData)
decodeTLSResumption bs = case BS.unpack hd of
    [h, l]
        | BS.length rest >= len ->
            let (sid, sd) = BS.splitAt len rest
             in (,) sid <$> decodeSessionData sd
      where
        len = fromIntegral h `shiftL` 8 .|. fromIntegral l
    _ -> Nothing
  where
    (hd, rest) = BS.splitAt 2 bs

tlsResolver :: OneshotResolver
tlsResolver ri@ResolveInfo{..} q qctl = toDNSError "tlsResolver" $ do
    settings <- makeSettings ri tag
    -- Using a fresh connection
    runDoT ri settings $ \ctx -> do
        let recvDoT g = recvVC rinfoVCLimit $ recvDoTWith ctx g
        vcResolver tag (sendDoT ctx) recvDoT ri q qctl
  where
    tag = nameTag ri "TLS"

-- | A give-up which succeeds at the query timeout.
--   It is disarmed when the connection is up.
connectGiveUp :: ResolveInfo -> IO GiveUp
connectGiveUp ResolveInfo{..} = newGiveUp =<< deadlineSTM (ractionTimeoutTime rinfoActions)

-- | Runs a client with a 'connectGiveUp'. Throws 'TimeoutExpired' if
--   the client gives up before the connection is up.
untilConnected :: ResolveInfo -> (GiveUp -> STM () -> IO (Either () a)) -> IO a
untilConnected ri run = do
    gu <- connectGiveUp ri
    orTimeoutExpired =<< run gu (giveUpSTM gu)

-- | Runs DoT over a new connection. Throws 'TimeoutExpired' if the setup
--   takes longer than the query timeout.
runDoT :: ResolveInfo -> H2TLS.Settings -> (Context -> IO a) -> IO a
runDoT ri@ResolveInfo{..} settings action = untilConnected ri $ \gu ->
    H2TLS.runTLSWith cliconf settings ipstr rinfoPort "dot" $ \ctx _ _ ->
        disarm gu >> action ctx
  where
    ipstr = show rinfoIP
    cliconf = H2TLS.defaultClientConfig settings $ H2TLS.defaultAuthority ipstr

-- | Sends a DNS message over VC. Throws 'GaveUp' when the 'STM' action
--   succeeds.
sendDoT :: Context -> ByteString -> STM () -> IO ()
sendDoT ctx bs g = sendVC (\bss -> sendDoTWith ctx bss g) bs

-- | Sends the chunks. Throws 'GaveUp' when the 'STM' action succeeds.
--   The sender and the receiver use separate give-ups.
sendDoTWith :: Context -> [ByteString] -> STM () -> IO ()
sendDoTWith ctx bss g =
    orGaveUp $ respectingGracefulClose ctx (Right ()) $ sendDataWith ctx (LBS.fromChunks bss) g

-- | Receives data. Throws 'GaveUp' when the 'STM' action succeeds.
recvDoTWith :: Context -> STM () -> IO ByteString
recvDoTWith ctx g = orGaveUp $ H2TLS.recvTLSWith ctx g

-- | Runs a query with a give-up at the query timeout. Returns
--   'Left TimeoutExpired' if the query fails after the timeout.
queryGivingUp
    :: ResolveInfo -> (STM () -> IO (Either DNSError a)) -> IO (Either DNSError a)
queryGivingUp ResolveInfo{..} action = do
    g <- deadlineSTM $ ractionTimeoutTime rinfoActions
    action g `E.catch` \e -> do
        given <- hasGivenUp g
        if given && isSync e then return (Left TimeoutExpired) else E.throwIO e

-- | 'False' for asynchronous exceptions. They come from other threads
--   and never count as giving up.
isSync :: E.SomeException -> Bool
isSync e = case E.fromException e of
    Just (E.SomeAsyncException _) -> False
    Nothing -> True

