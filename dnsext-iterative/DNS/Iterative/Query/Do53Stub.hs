{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

module DNS.Iterative.Query.Do53Stub where

-- GHC packages
import Control.Concurrent (myThreadId)
import Control.Concurrent.STM
import Control.Exception (SomeException (..), bracket, fromException, throwIO)
import qualified Control.Exception as E
import qualified Data.ByteString as BS
import qualified Data.List.NonEmpty as NE

-- dnsext-types
import DNS.Types
import DNS.Types.Decode
import DNS.Types.Encode

-- dnsext-utils
import qualified DNS.Log as Log
import DNS.ThreadAsync (deadlineSTM)
import qualified DNS.WorkerStats as WStats

-- dnsext packages
import DNS.Do53.Client (FlagOp (FlagClear, FlagSet), extDO, QueryControls, qctlEdns, ednsEnabled)
import DNS.Do53.Internal

-- other packages
import Network.Socket
import qualified Network.Socket.ByteString as NSB

-- this package
import DNS.Iterative.Imports

{- FOURMOLU_DISABLE -}
-- | Check response for a matching identifier and question.
casesResp :: Question -> Identifier -> DNSMessage -> (DNSError -> a) -> a -> a
casesResp q seqno resp mismatch match
    | identifier resp /= seqno  = mismatch SequenceNumberMismatch
    | q /= question resp        = mismatch QuestionMismatch
    | otherwise                 = match
{- FOURMOLU_ENABLE -}

fromIOException :: String -> E.IOException -> DNSError
fromIOException tag ioe = NetworkFailure (SomeException ioe) tag

{- FOURMOLU_DISABLE -}
tryDNS :: String -> IO a -> IO (Either DNSError a)
tryDNS ~tag action =
    E.try action >>= either left (return . Right)
  where
    left se
        | Just (e :: DNSError)  <- fromException se  = return $ Left   e
        | Just (e :: IOError)   <- fromException se  = return $ Left $ fromIOException tag e
        | otherwise                                  = throwIO se
{- FOURMOLU_ENABLE -}

-- | Runs the query until the deadline or until the given 'STM' action
--   succeeds. In both cases, 'TimeoutExpired' is thrown.
--   A negative time means no deadline.
timeoutDNS' :: String -> Int -> (STM () -> IO a) -> STM () -> IO a
timeoutDNS' tag micro action giveUp0 = do
    deadline <- deadlineSTM micro
    action (deadline <|> giveUp0) `E.catch` \GaveUp -> throwIO $ DNSErrorInfo TimeoutExpired tag

----------------------------------------------------------------

{- FOURMOLU_DISABLE -}
-- | A resolver using UDP and TCP.
--   fallback once for NoEDNS case
--   The name of the question is sent in the letter case of the first argument.
--   The second argument tells whether to ask again over TCP for a UDP response,
--   in addition to the truncated one and the one which does not match the query.
--   The query gives up when the third argument succeeds. Then
--   'TimeoutExpired' is thrown, the same as at the deadline.
udpTcpResolver1 :: QNameCase -> (Question -> DNSMessage -> Bool) -> STM () -> OneshotResolver
udpTcpResolver1 qcase askTCP giveUp0 ri@ResolveInfo{rinfoActions = ResolveActions{..}} q qctl0 = timeout' $ \giveUp -> do
    WStats.setThreadId ractionBlockingStat =<< myThreadId
    er1 <- udpGetResponse1 qcase ri q qctl0 giveUp
    dispatch giveUp qctl0 er1 $ Just $ \qctl1 -> do
        er2 <- udpGetResponse1 qcase ri q qctl1 giveUp
        dispatch giveUp qctl1 er2 Nothing
  where
    ~qtag = queryTag q (nameTag ri "UDP-TCP") qctl0
    timeout' act = timeoutDNS' ("iter.udpTcpResolver1: " ++ qtag) ractionTimeoutTime act giveUp0
    dispatch giveUp qctl er mayNoEDNS = casesUDP askTCP q qctl er (tcpResolver1 qcase giveUp ri q qctl) mayNoEDNS return
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
-- | Cases of the result of a UDP query:
--   failing, asking again over TCP, asking again without EDNS, or accepting the response.
--   The first argument is the condition given to 'udpTcpResolver1'.
--
-- >>> :seti -XOverloadedStrings
-- >>> q = Question "example." A IN
-- >>> resp = defaultResponse{question = q}
-- >>> formErr = resp{rcode = FormatErr, ednsHeader = NoEDNS}
-- >>> reply msg = Right (0, Reply (NameTag "192.0.2.1" 53 "UDP") msg 0 0)
-- >>> cases askTCP er = casesUDP askTCP q mempty er "TCP" (Just $ const "NoEDNS") (either (const "fail") (const "accept"))
-- >>> [cases askTCP er | askTCP <- [\_ _ -> False, \_ _ -> True], er <- [Left TimeoutExpired, reply resp, reply formErr]] :: [String]
-- ["fail","accept","NoEDNS","fail","TCP","TCP"]
casesUDP :: (Question -> DNSMessage -> Bool) -> Question -> QueryControls -> Either DNSError (Identifier, Reply) -> a -> Maybe (QueryControls -> a) -> (Either DNSError Reply -> a) -> a
casesUDP _ _ _qctl (Left e) _ _ done                     = done (Left e)
casesUDP askTCP q qctl (Right (ident, rply@Reply{replyDNSMessage = msg})) tcp mayNoEDNS done
    | casesResp q ident msg (\_ -> True) (askTCP q msg)  = tcp
    | Just noEDNS <- mayNoEDNS, askNoEDNS                = noEDNS qctl'
    | trunCation (flags msg)                             = tcp
    | otherwise                                          = done (Right rply)
  where
    askNoEDNS = not dok && qctl' /= qctl && formErrNoEDNS
    dok = extDO (qctlEdns qctl) == FlagSet
    qctl' = ednsEnabled FlagClear <> qctl
    formErrNoEDNS = rcode msg == FormatErr && ednsHeader msg == NoEDNS
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
-- | get one-shot UDP response
--   - intentionaly not checks SequenceNumberMismatch and QuestionMismatch
--   - purpose of applying the subsequent fallback strategy.
--   - ignoring rinfoUDPRetry
--   - no fallback for NoEDNS case
udpGetResponse1
    :: QNameCase -> ResolveInfo -> Question -> QueryControls -> STM ()
    -> IO (Either DNSError (Identifier, Reply))
udpGetResponse1 qcase ri@ResolveInfo{rinfoActions = ra@ResolveActions{..}, ..} q qctl0 giveUp = tryDNS qtag $ do
    logNoShort qtag
    go qctl0
  where
    logNoShort s = unless ractionShortLog (blockingIO "log" $ ractionLog Log.DEMO Nothing [s])
    tag = nameTag ri "UDP"
    ~qtag = queryTag q tag qctl0
    blockingIO n = raBlockingIO ra ("udp-rslv." ++ n ++ ": " ++ qtag)
    sblockingIO sock n action = withSockBucket sock $ \sbucket ->
        blockingIO (n ++ "." ++ show sock ++ "." ++ show sbucket) action

    -- Using only one socket and the same identifier.
    go qctl = bracket open close_ $ \sock -> do
        ractionSetSockOpt sock
        let send bs = sblockingIO sock "send" (orGaveUp $ NSB.sendWith sock bs giveUp)
            recv = sblockingIO sock "recv" (orGaveUp $ NSB.recvWith sock 2048 giveUp)
        ident <- ractionGenId
        sendQueryRecvAnswer ident qctl send recv

    sendQueryRecvAnswer ident qctl send recv = do
        let qry = encodeQueryInCase qcase ident q qctl
        _ <- send qry
        let tx = BS.length qry
        (,) ident <$> recvAnswer recv tx

    recvAnswer recv tx = do
        ans <- recv
        now <- ractionGetTime
        let errLogs n e s = ["udpGetResponse1.recvAnswer: " ++ n ++ ": e=" ++ show e ++ ", ip=" ++ show rinfoIP, s]
        case decodeAt now ans of
            Left e -> do
                ractionLog Log.DEBUG Nothing $
                    let showHex8 w
                            | w >= 16 = showHex w
                            | otherwise = ('0' :) . showHex w
                        dumpBS = ("\"" ++) . (++ "\"") . foldr (\w s -> "\\x" ++ showHex8 w s) "" . BS.unpack
                     in errLogs "decodeAt Left" e (dumpBS ans)
                E.throwIO e
            Right msg -> do
                let rx = BS.length ans
                return Reply
                    { replyTag = tag
                    , replyDNSMessage = msg
                    , replyTxBytes = tx
                    , replyRxBytes = rx
                    }

    open = do
        let host = show rinfoIP
            port = show rinfoPort
            hints = defaultHints{addrSocketType = Datagram, addrFlags = [AI_ADDRCONFIG]}
        addr <- NE.head <$> getAddrInfo (Just hints) (Just host) (Just port)
        E.bracketOnError (openSocket addr) close_ $ \s -> do
            let sa = addrAddress addr
            sblockingIO s "connect" (orGaveUp $ connectWith s sa giveUp)
            return s

    close_ s = sblockingIO s "close" (close s)
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
-- | one-shot UDP resolver
--   - ignoring rinfoUDPRetry
--   - no fallback for NoEDNS case
--   - raise on mismatch responses
udpResolver1 :: OneshotResolver
udpResolver1 ri@ResolveInfo{rinfoActions = ResolveActions{..}, ..} q qctl0 = do
    udpGetResponse1 lowerCase ri q qctl0 retry >>= either (return . Left) go
  where
    errLogs e s = ["udpResolver1: mismatch error: " ++ "e=" ++ show e ++ ", ip=" ++ show rinfoIP, s]
    go (ident, rply@Reply{replyDNSMessage = msg}) = do
        let mismatch e = ractionLog Log.DEBUG Nothing (errLogs e $ show msg) $> Left e
        casesResp q ident msg mismatch (return $ Right rply)
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
-- | A resolver using TCP.
tcpResolver1 :: QNameCase -> STM () -> OneshotResolver
tcpResolver1 qcase giveUp ri@ResolveInfo{rinfoActions = ra@ResolveActions{..}, ..} q qctl =
    -- Using a fresh connection
    bracket open close_ $ \sock -> do
        ractionSetSockOpt sock
        let send bs = sendVC (\xs -> sblockingIO sock "sendTCP" $ orGaveUp $ NSB.sendManyWith sock xs giveUp) bs
            recv = recvVC rinfoVCLimit $ sblockingIO sock "recvTCP" $ orGaveUp $ NSB.recvWith sock 2048 giveUp
        vcResolver1 qcase tag send recv ri q qctl
  where
    tag = nameTag ri "TCP"
    blockingIO n = raBlockingIO ra ("tcp-rslv." ++ n ++ ": " ++ fromNameTag tag)
    sblockingIO sock n action = withSockBucket sock $ \sbucket ->
        blockingIO (n ++ "." ++ show sock ++ "." ++ show sbucket) action
    open = blockingIO "openTCP" (orGaveUp $ openTCPWith rinfoIP rinfoPort giveUp)
    close_ s = sblockingIO s "close" (close s)
{- FOURMOLU_ENABLE -}

-- | Generic resolver for virtual circuit.
vcResolver1 :: QNameCase -> NameTag -> (BS -> IO ()) -> IO BS -> OneshotResolver
vcResolver1 qcase tag send recv ResolveInfo{rinfoActions = ResolveActions{..}} q qctl0 = do
    logNoShort qtag
    tryDNS qtag (go qctl0)
  where
    logNoShort s = unless ractionShortLog (ractionLog Log.DEMO Nothing [s])
    ~qtag = queryTag q tag qctl0
    go qctl = sendQueryRecvAnswer qctl

    sendQueryRecvAnswer qctl = do
        -- Using a fresh identifier.
        ident <- ractionGenId
        let qry = encodeQueryInCase qcase ident q qctl
        _ <- send qry
        let tx = BS.length qry
        res <- recvAnswer ident tx
        return res

    recvAnswer ident tx = do
        bs <- recv
        now <- ractionGetTime
        case decodeAt now bs of
            Left e -> E.throwIO e
            Right msg -> casesResp q ident msg E.throwIO match
              where
                match =
                    return $
                        Reply
                            { replyTag = tag
                            , replyDNSMessage = msg
                            , replyTxBytes = tx
                            , replyRxBytes = BS.length bs
                            }

-- | Encoding a query whose question name is in the given letter case.
encodeQueryInCase :: QNameCase -> Identifier -> Question -> QueryControls -> BS
encodeQueryInCase qcase ident q qctl = encode (modifyQuery qctl $ makeQuery ident q){questionCase = qcase}

withSockBucket :: Socket -> (Int -> IO a) -> IO a
withSockBucket sock k = do
    sbucket <- withFdSocket sock (\fd -> pure (fromIntegral $ fd `rem` 32)) :: IO Int
    k sbucket

raBlockingIO :: ResolveActions -> String -> IO a -> IO a
raBlockingIO ResolveActions{..} = WStats.blockingIO ractionBlockingStat
