{-# LANGUAGE OverloadedStrings #-}

module DNS.Do53.IO (
    openTCP,
    openTCPWith,

    -- * Receiving DNS messages
    recvTCP,
    recvVC,
    makeRecvVC,

    -- * Sending pre-encoded messages
    sendTCP,
    sendVC,

    -- * Misc
    makeAddrInfo,

    -- * Giving up
    GaveUp (..),
    orGaveUp,
    withDeadline,
)
where

import Control.Concurrent.STM (STM, atomically, check, orElse, readTVar, registerDelay, retry)
import qualified Control.Exception as E
import DNS.Do53.Imports
import DNS.Do53.Types
import DNS.Types hiding (Seconds)
import DNS.Types.Decode (decodeVCLength)
import DNS.Types.Encode (encodeVCLength)
import qualified Data.ByteString as BS
import Network.Socket (
    AddrInfo (..),
    Family (..),
    SocketType (..),
    close,
    connect,
    connectWith,
    defaultProtocol,
    openSocket,
 )
import Network.Socket.BufferPool (makeRecvN)
import Network.Socket.ByteString (recv)
import qualified Network.Socket.ByteString as NSB

----------------------------------------------------------------

-- | Opening a TCP socket.
openTCP :: IP -> PortNumber -> IO Socket
openTCP a p = do
    let ai = makeAddrInfo a p
    sock <- openSocket ai
    connect sock $ addrAddress ai
    return sock

-- | 'openTCP' which the caller can give up on while it connects.  The
--   socket is closed when it gives up.
openTCPWith :: IP -> PortNumber -> STM a -> IO (Either a Socket)
openTCPWith a p giveUp = do
    let ai = makeAddrInfo a p
    E.bracketOnError (openSocket ai) close $ \sock -> do
        r <- connectWith sock (addrAddress ai) giveUp
        case r of
            Left x -> close sock >> return (Left x)
            Right () -> return $ Right sock

makeAddrInfo :: IP -> PortNumber -> AddrInfo
makeAddrInfo a p =
    AddrInfo
        { addrFlags = []
        , addrFamily = case a of
            IPv4 _ -> AF_INET
            IPv6 _ -> AF_INET6
        , addrSocketType = Stream
        , addrProtocol = defaultProtocol
        , addrAddress = toSockAddr (a, p)
        , addrCanonName = Nothing
        }

----------------------------------------------------------------

-- TCP and QUIC has its own RecvN (i.e., Int -> IO BS).
-- TLS has Recv. This must be converted to RecvN by makeRecvN in the
-- "recv" package. If not converted, a message is also read when
-- obtaining the length of the message!

-- | Receiving data from a virtual circuit.
-- This function returns exactly-necessary-length data.
-- If necessary-length data is not received, an exception is thrown.
--
-- A reader is made for the one message and thrown away with it, so
-- whatever the socket handed over beyond that message goes too.  That
-- is only safe where nothing else is coming: for a connection which
-- carries more than one message, use 'makeRecvVC' and keep the reader
-- it gives.
recvVC :: VCLimit -> IO BS -> IO BS
recvVC lim rcv = do
    recvN <- makeRecvN "" rcv
    recvVCwith lim recvN

-- | A reader for a virtual circuit, made once for the connection.
--
-- What a read brings back beyond the message being asked for belongs to
-- the next one, and the reader is what holds it.  Made afresh for each
-- message, as 'recvVC' does, it takes those octets with it when it
-- goes: a peer which sends its next answer without waiting -- which is
-- what answering a pipelined query looks like -- has everything after
-- the first message in a read dropped.
makeRecvVC :: VCLimit -> IO BS -> IO (IO BS)
makeRecvVC lim rcv = recvVCwith lim <$> makeRecvN "" rcv

recvVCwith :: VCLimit -> (Int -> IO BS) -> IO BS
recvVCwith lim recvN = do
    b2 <- recvN 2
    let len = decodeVCLength b2
    when (fromIntegral len > lim) $
        E.throwIO $
            DecodeError $
                "length is over the limit: should be len <= lim, but (len: "
                    ++ show len
                    ++ ") > (lim: "
                    ++ show lim
                    ++ ") "
    bs <- recvN len
    if BS.null bs
        then E.throwIO $ DecodeError "message length is not enough"
        else return bs

-- | Receiving data from a TCP socket.
recvTCP :: Socket -> IO BS
recvTCP sock = recv sock 2048

----------------------------------------------------------------

-- | Send a single encoded 'DNSMessage' over VC.  An explicit length is
-- prepended to the encoded buffer before transmission.  If you want to
-- send a batch of multiple encoded messages back-to-back over a single
-- VC connection, and then loop to collect the results, use 'encodeVC'
-- to prefix each message with a length, and then use 'sendAll' to send
-- a concatenated batch of the resulting encapsulated messages.
sendVC :: ([BS] -> IO ()) -> BS -> IO ()
sendVC writev bs = do
    let lb = encodeVCLength $ BS.length bs
    writev [lb, bs]

-- | Sending data to a TCP socket.
sendTCP :: Socket -> [BS] -> IO ()
sendTCP = NSB.sendMany

----------------------------------------------------------------

-- | Thrown where an operation gives up on an 'STM' action, and caught by
--   'withDeadline'.
data GaveUp = GaveUp deriving (Show)

instance E.Exception GaveUp

-- | Throwing 'GaveUp' for the 'Left' of an operation which gave up.
orGaveUp :: IO (Either a b) -> IO b
orGaveUp io = io >>= either (\_ -> E.throwIO GaveUp) return

-- | Running the action with an 'STM' action which succeeds at the deadline
--   in microseconds.  'Nothing' if it gave up there, as 'System.Timeout.timeout'
--   answers; giving up on any other 'STM' action is thrown again.
withDeadline :: Int -> (STM () -> IO a) -> IO (Maybe a)
withDeadline us action = do
    giveUp <-
        if us < 0
            then return retry
            else (\late -> readTVar late >>= check) <$> registerDelay us
    (Just <$> action giveUp) `E.catch` \GaveUp -> do
        late <- atomically $ (True <$ giveUp) `orElse` return False
        if late then return Nothing else E.throwIO GaveUp
