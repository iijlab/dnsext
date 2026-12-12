{-# LANGUAGE RecordWildCards #-}

module Auth (server, tcpAllowAXFR) where

import DNS.Auth.Algorithm
import DNS.Log
import DNS.SEC
import DNS.Types
import DNS.Types.Decode
import DNS.Types.Encode

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.Bits (testBit, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.IORef
import Data.IP
import Network.Socket
import System.Posix.Time (epochTime)
import System.Random (randomRIO)

import Axfr
import DNS.TSIG
import DNS.Types.Time (EpochTime)
import Exception
import Meta (answerFromMeta, metaOf, metaSerial, regionOf)
import TSIGKeys
import Types
import Zone

-- | How many receive errors in a row are tolerated before the server
--   starts to back off.
recvErrorBurst :: Int
recvErrorBurst = 10

-- | How long to pause once a socket keeps failing.
recvRetryDelay :: Int
recvRetryDelay = 1000000

currentTime :: IO EpochTime
currentTime = fromIntegral . fromEnum <$> epochTime

peerOf :: SockAddr -> String
peerOf sa = maybe (show sa) (show . fst) $ fromSockAddr sa

-- | Serving the queries which come over one transport.  A connection
--   is not served any further after answering a query has failed: a
--   reply may have been left half written on it.
--
-- >>> :set -XOverloadedStrings
-- >>> import qualified Control.Exception as E
-- >>> import Network.Socket (SockAddr (..))
-- >>> let env = Env $ \_ _ _ -> return ()
-- >>> keys <- loadTSIGKeys env "/nonexistent"
-- >>> let query = encode $ makeQuery 1 $ Question "example." A IN
-- >>> :{
-- let served overConnection = do
--         n <- newIORef (0 :: Int)
--         let recv = do
--                 i <- atomicModifyIORef' n $ \i -> (i + 1, i + 1)
--                 if i > 2 then E.throwIO E.ThreadKilled else return $ Just (query, SockAddrInet 53 0)
--             proto =
--                 Proto
--                     { recvQuery = recv
--                     , sendReply = \_ _ -> E.throwIO $ userError "send"
--                     , allowAXFR = \_ _ _ _ -> return TransferRefused
--                     , protoName = "test"
--                     , recvErrorFatal = overConnection
--                     , replyLimit = const Nothing
--                     , duringTransfer = id
--                     , transferSlot = return Nothing
--                     }
--         server env keys proto [] `E.catch` \(E.SomeAsyncException _) -> return ()
--         readIORef n
-- :}
--
-- >>> served True
-- 1
-- >>> served False
-- 3
server :: Env -> TSIGKeys -> Proto -> ZoneAlist -> IO ()
server env@Env{..} keys proto@Proto{..} zoneAlist = loop 0
  where
    loop nerr = do
        er <- trySync recvQuery
        case er of
            Left se
                -- Over a connection this means the peer is gone.  Leave
                -- the loop; retrying would spin on a dead descriptor.
                | recvErrorFatal -> logSomeErr env DEBUG se
                -- A datagram socket, on the other hand, survives an
                -- error.  Linux even reports an asynchronous error for
                -- an earlier reply of ours through a later receive
                -- (udp(7)), which any client can provoke by closing its
                -- socket, so a single error must not stop the server.
                -- Only a socket which keeps failing without delivering
                -- anything is worth a warning and a pause.
                | nerr < recvErrorBurst -> do
                    logSomeErr env DEBUG se
                    loop (nerr + 1)
                | otherwise -> do
                    logSomeErr env WARNING se
                    threadDelay recvRetryDelay
                    loop (nerr + 1)
            Right Nothing -> return ()
            Right (Just query) -> do
                -- Failing to answer one query must never take the
                -- server down either.
                more <- handleLogErr env WARNING (not recvErrorFatal) $ go query
                when more $ loop 0
    -- Returns whether there is any point in reading another message.
    go (bs, sa) =
        case decode bs of
            Left e -> do
                envPutLines
                    DEBUG
                    Nothing
                    ["undecodable message from " ++ peerOf sa ++ "/" ++ protoName ++ ": " ++ show e]
                mapM_ (sendReply sa) $ formErrByQDCOUNT bs
                -- No other reply: 'decode' is all or nothing, so we do not
                -- have an identifier to answer FORMERR under.  Leaving
                -- a connection open after that only has the peer wait
                -- for the idle timeout, so it ends here.
                return $ not recvErrorFatal
            -- A response is not a question, and answering one is how
            -- two servers which both do it end up talking to each other
            -- until somebody stops them.  It is also how anybody who can
            -- forge a source address has us send a packet to whoever
            -- they name.  Nothing goes back.  Saying so at DEBUG rather
            -- than louder: a forged packet costs us nothing to drop, and
            -- a line of log for each one would cost more than the packet
            -- did.
            Right query
                | isResponse (flags query) -> do
                    envPutLines
                        DEBUG
                        Nothing
                        ["a response rather than a query from " ++ peerOf sa ++ "/" ++ protoName ++ ": ignored"]
                    return True
            Right query -> (>> return True) $ do
                -- RFC 8945 Sec 5.2: whatever the message is for, the
                -- TSIG on it is looked at first, and before anybody
                -- asks what holding that key is worth.
                echecked <- checkTSIG env keys proto sa bs query
                case echecked of
                    Left notAuth -> sendReply sa notAuth
                    Right sender -> do
                        -- Sec 5.3: and whatever we answer is signed with
                        -- the same key.
                        let seal = sealer proto query sender
                        case opcode query of
                            OP_NOTIFY -> handleNotify proto seal zoneAlist sa sender query
                            OP_STD -> do
                                let q = question query
                                    dom = qname q
                                    typ = qtype q
                                envPutLines
                                    DEBUG
                                    Nothing
                                    ["\"" ++ toRepresentation dom ++ "\" " ++ show typ ++ " from " ++ peerOf sa ++ "/" ++ protoName]
                                if typ == AXFR || typ == IXFR
                                    then do
                                        -- RFC 1995 Sec 4
                                        -- If incremental zone transfer is not
                                        -- available, the entire zone is returned.
                                        -- The first and the last RR of the response
                                        -- is the SOA record of the zone.  I.e. the
                                        -- behavior is the same as an AXFR response
                                        -- except the query type is IXFR.
                                        mx <- allowAXFR sa sender query zoneAlist
                                        case mx of
                                            TransferOk zone ->
                                                transfer env proto seal zone sender sa query
                                            TransferRefused ->
                                                sendReply sa $ seal $ refusal query
                                    else response proto seal zoneAlist sa sender query dom
                            _ -> sendReply sa $ seal $ notImplemented query

-- | FORMERR for a query whose QDCOUNT is not 1, made from its header
--   since it does not decode (RFC 9619 Sec 4, RFC 7873 Sec 5.4).
--
-- >>> let header b2 qd = BS.pack [0x12, 0x34, b2, 0x00, 0, qd, 0, 0, 0, 0, 0, 0]
-- >>> BS.unpack <$> formErrByQDCOUNT (header 0x01 0)
-- Just [18,52,129,1,0,0,0,0,0,0,0,0]
-- >>> BS.unpack <$> formErrByQDCOUNT (header 0x01 2)
-- Just [18,52,129,1,0,0,0,0,0,0,0,0]
-- >>> formErrByQDCOUNT (header 0x01 1)
-- Nothing
-- >>> formErrByQDCOUNT (header 0x81 0)
-- Nothing
-- >>> formErrByQDCOUNT (BS.take 11 (header 0x01 0))
-- Nothing
formErrByQDCOUNT :: ByteString -> Maybe ByteString
formErrByQDCOUNT bs
    | BS.length bs < 12 || testBit flags1 7 || qdcount == 1 = Nothing
    | otherwise = Just $ BS.pack $ [BS.index bs 0, BS.index bs 1, 0x80 .|. (flags1 .&. 0x79), 0x01] ++ replicate 8 0
  where
    flags1 = BS.index bs 2
    qdcount = fromIntegral (BS.index bs 4) * 256 + fromIntegral (BS.index bs 5) :: Int

response :: Proto -> Seal -> ZoneAlist -> SockAddr -> Sender -> DNSMessage -> Domain -> IO ()
response Proto{..} seal zoneAlist sa sender query dom = case findZoneFor (qtype $ question query) dom zoneAlist of -- isSubDomainOf
    Nothing -> sendReply sa $ seal $ refusal query
    Just (_, zoneref) -> do
        zone <- versionFor sender <$> readIORef zoneref
        -- A zone whose source could not be loaded holds the empty
        -- database, whose apex is the root, so every name in it would be
        -- answered with an authoritative NXDOMAIN and the placeholder
        -- SOA of that database.  We would be denying the existence of
        -- names we simply know nothing about, and downstream caches
        -- would keep the denial.
        if zoneReady zone
            then do
                -- The meta zone only goes with the serial it was made
                -- for (design/GSLB.md).
                mreply <- case zoneMeta zone of
                    Just meta
                        | metaSerial meta == soa_serial (dbRD_SOA $ zoneDB zone) ->
                            let region = maybe "" (regionOf meta . fst) $ fromSockAddr sa
                             in answerFromMeta meta region (zoneDB zone) query $ \n -> randomRIO (0, n - 1)
                    _ -> pure Nothing
                let reply = maybe (getAnswer (zoneDB zone) query) id mreply
                sendReply sa $ seal $ spoofed (zoneSpoof zone) reply
            else sendReply sa $ seal $ serverFailure query

-- | Attaching to a reply what the zone was configured to send beyond
--   what it has to say.  Nothing at all unless clove was started with
--   @--insecure@, and nothing anybody would want in a server: a
--   resolver is being handed a delegation or an address which is
--   nobody's to give, so that a scenario can find out what it makes of
--   one.  The records go on the end, after the zone's own, and are not
--   signed -- neither is glue, which is why this cannot be seen through.
spoofed :: Spoof -> DNSMessage -> DNSMessage
spoofed Spoof{..} reply = attached $ stripped $ denied reply
  where
    -- Types left out of the reply, with the RRSIGs over them.
    stripped r
        | null spoofStrip = r
        | otherwise =
            r
                { answer = keep (answer r)
                , authority = keep (authority r)
                , additional = keep (additional r)
                }
    keep = filter (not . held)
    held rr = rrtype rr `elem` spoofStrip || covers rr
    covers rr = case fromRData (rdata rr) of
        Just RD_RRSIG{..} -> rrsig_type `elem` spoofStrip
        Nothing -> False
    -- Only the rcode.  What the zone was going to say about the name is
    -- left where it is, the signed proof of it included, so a signed
    -- zone comes out saying one thing in the header and another below.
    denied r
        | qname (question r) `elem` spoofNxdomain = r{rcode = NXDomain}
        | otherwise = r
    attached r
        | null spoofAnswer && null spoofAuthority && null spoofAdditional = r
        | otherwise =
            r
                { answer = answer r ++ spoofAnswer
                , authority = authority r ++ spoofAuthority
                , additional = additional r ++ spoofAdditional
                }

-- | Someone says the zone has moved on (RFC 1996).  Whether to believe
--   them is what allow-notify-key and allow-notify-addrs decide; the
--   answer to a signed notify is signed either way.
handleNotify :: Proto -> Seal -> ZoneAlist -> SockAddr -> Sender -> DNSMessage -> IO ()
handleNotify Proto{..} seal zoneAlist sa sender query = case lookup dom zoneAlist of -- exact match
    Just zoneref -> judge zoneref $ pure ()
    -- A notify for the meta zone is judged as one for the zone
    -- (design/GSLB.md).
    Nothing -> case metaOf dom >>= (`lookup` zoneAlist) of
        Just zoneref -> judge zoneref $ atomicModifyIORef' zoneref $ \z -> (z{zoneMetaWanted = True}, ())
        Nothing -> refuse
  where
    judge :: IORef Zone -> IO () -> IO ()
    judge zoneref before = do
        Zone{..} <- readIORef zoneref
        case zoneAllowNotifyKey of
            -- With addresses listed as well, both have to hold.
            Just key
                | senderKey sender == Just key, null zoneAllowNotifyAddrs || listed zoneAllowNotifyAddrs -> heard before zoneWakeUp
                | otherwise -> refuse
            Nothing
                | listed zoneAllowNotifyAddrs -> heard before zoneWakeUp
                | otherwise -> refuse
    dom = qname $ question query
    listed addrs = maybe False ((`elem` addrs) . fst) $ fromSockAddr sa
    heard :: IO () -> IO () -> IO ()
    heard before wake = do
        sendReply sa $ seal $ fromQuery query
        before
        wake
    refuse = sendReply sa $ seal $ refusal query

-- | We will not answer this one.  Not authoritative: nothing is said
--   about the name.
refusal :: DNSMessage -> DNSMessage
refusal query = reply{rcode = Refused, flags = (flags reply){authAnswer = False}}
  where
    reply = fromQuery query

-- | An opcode we do not implement (RFC 8906 Sec 3.1.4).
notImplemented :: DNSMessage -> DNSMessage
notImplemented query = reply{rcode = NotImpl, flags = (flags reply){authAnswer = False}}
  where
    reply = fromQuery query

-- | The TSIG on the request was not good (RFC 8945 Sec 5.2).  The
--   answer carries a TSIG of its own saying which of the checks failed,
--   so that the peer is told why it was not authorised rather than only
--   that it was not.
--
--   Where the answer is signed at all -- which is where the clocks
--   disagree and nowhere else -- the MAC is taken over the plain
--   encoding rather than over whatever 'encodeReply' would make of it,
--   as in 'replySigned'.  An answer with nothing in it but the question
--   is nowhere near not fitting.
replyNotAuth :: Proto -> DNSMessage -> TSIGFault -> EpochTime -> ByteString
replyNotAuth proto query fault now = encodeReply proto query reply{additional = [rr]}
  where
    reply = (fromQuery query){rcode = NotAuth}
    rr = errorTSIG fault now $ encode reply

-- | We are configured for this zone but have nothing to say about it.
--   Not authoritative: there is no data to be authoritative about.
serverFailure :: DNSMessage -> DNSMessage
serverFailure query = reply{rcode = ServFail, flags = flgs}
  where
    reply = fromQuery query
    flgs = (flags reply){authAnswer = False}

-- | The message is not one we can make sense of far enough to answer it
--   properly (RFC 8945 Sec 5.2: a TSIG anywhere but last is one of
--   those).
replyFormErr :: Proto -> DNSMessage -> ByteString
replyFormErr proto query = encodeReply proto query $ (fromQuery query){rcode = FormatErr}

----------------------------------------------------------------

-- | Looking at the TSIG on a message, where it has one (RFC 8945 Sec
--   5.2).  What comes back is either the key it was signed with, for
--   the answer to be signed with in turn, or the whole of the answer,
--   because it carried a TSIG we would not take.
--
--   The keys are the ones clove holds, all of them.  A TSIG says who is
--   talking, which is not the same question as what they may have, and
--   answering the first one here is what lets every kind of message be
--   answered properly signed -- including the ones whose permission
--   comes from an address rather than from a key.
checkTSIG
    :: Env
    -> TSIGKeys
    -> Proto
    -> SockAddr
    -> ByteString
    -> DNSMessage
    -> IO (Either ByteString Sender)
checkTSIG Env{..} keys proto@Proto{..} sa whole msg
    | not carried = return $ Right Unsigned
    | otherwise = do
        now <- currentTime
        case verifyTSIG held now Nothing whole msg of
            TSIGOk mac -> case lastTSIG msg of
                Just (name, rd)
                    | Just key <- held name -> do
                        -- Sec 5.2.3: and it must not be a message from
                        -- before the last one taken under this key.
                        fresh <- takeTSIGTime keys name (fst <$> fromSockAddr sa) (tsig_time_signed rd) (fromIntegral now)
                        if fresh
                            then return $ Right $ SignedWith key mac now
                            else
                                refused now $
                                    TSIGFault
                                        { faultError = BADTIME
                                        , faultKeyName = name
                                        , faultRecord = rd
                                        , faultKey = Just key
                                        }
                -- Unreachable: the check just found that key.
                _ -> return $ Right Unsigned
            -- Sec 5.2: exactly one record, and last.  Anything else is
            -- a message to answer FORMERR and no more.
            TSIGMissing -> do
                envPutLines WARNING Nothing [said "a TSIG which is not one record at the end"]
                return $ Left $ replyFormErr proto msg
            TSIGFailed fault -> refused now fault
  where
    refused now fault = do
        envPutLines WARNING Nothing [said $ show fault]
        return $ Left $ replyNotAuth proto msg fault now
    said why =
        "    "
            ++ kind
            ++ " @"
            ++ peerOf sa
            ++ "/"
            ++ protoName
            ++ " \""
            ++ toRepresentation (qname $ question msg)
            ++ "\": "
            ++ why
    carried = any ((== TSIG) . rrtype) $ additional msg
    held n = lookupTSIGKey n keys
    kind = case opcode msg of
        OP_NOTIFY -> "notify"
        _ | qtype (question msg) `elem` [AXFR, IXFR] -> "axfr"
        _ -> "query"

-- | Closing off an answer for the message it answers.
sealer :: Proto -> DNSMessage -> Sender -> Seal
sealer proto query Unsigned = encodeReply proto query
sealer proto query (SignedWith key mac now) = sealWith proto query key now mac

-- | The answer, signed with the key its query came with and bound to it
--   (RFC 8945 Sec 5.3).
--
--   Room for the record is taken out of what the transport allows
--   before the answer is made to fit, so that the signature is never
--   what pushes the answer over, and is never one of the things dropped
--   to bring it back under.  An answer which had to be truncated is
--   still signed: the far end is to be able to tell that the truncation
--   is ours.
sealWith :: Proto -> DNSMessage -> TSIGKey -> EpochTime -> Opaque -> Seal
sealWith Proto{..} query key now requestMAC reply = encode signedReply
  where
    fitted = fitting (subtract (tsigRoom key) <$> replyLimit query) reply
    (rr, _) = signTSIG key now defaultFudge (Just requestMAC) $ encode fitted
    signedReply = fitted{additional = additional fitted ++ [rr]}

----------------------------------------------------------------

-- | Encoding a reply for the transport it is going to be sent over.
encodeReply :: Proto -> DNSMessage -> DNSMessage -> ByteString
encodeReply Proto{..} query reply = encode $ fitting (replyLimit query) reply

-- | The reply as much of it as the transport leaves room for.
--
--   RFC 2181 Sec 9: the TC bit should not be set merely because some
--   additional data did not fit, so that section goes first and the
--   answer is still sent as a complete one.  Only when the answer
--   itself does not fit is TC set, with the sections emptied, so that
--   the client asks again over TCP.  A referral keeps its in-domain
--   glue, or is truncated without it (RFC 9471 Sec 3.1).
fitting :: Maybe Int -> DNSMessage -> DNSMessage
fitting Nothing reply = reply
fitting (Just lim) reply
    | size reply <= lim = reply
    | size trimmed <= lim = trimmed
    | otherwise = truncated
  where
    size = BS.length . encode
    trimmed = reply{additional = filter inDomainGlue $ additional reply}
    -- The zones a referral hands off to; none for any other reply.
    cuts
        | null (answer reply) = [rrname r | r <- authority reply, rrtype r == NS]
        | otherwise = []
    inDomainGlue r = rrtype r `elem` [A, AAAA] && any (rrname r `isSubDomainOf`) cuts
    truncated =
        reply
            { flags = (flags reply){trunCation = True}
            , answer = []
            , authority = []
            , additional = []
            }
