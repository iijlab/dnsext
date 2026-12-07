{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RecordWildCards #-}

module DNS.Iterative.Server.UDP (
    udpServers,
    UdpServerConfig (..),
    setPktInfo,
)
where

-- GHC packages
import Control.Concurrent.STM
import Control.Exception (finally)
import Control.Monad (void, when)

-- dnsext-utils
import qualified DNS.ThreadAsync as TAsync
import DNS.Transport.Types

-- other packages
import Network.Socket (
    SocketOption (..),
    getSocketName,
    setSocketOption,
 )
import qualified Network.Socket.ByteString as NSB

-- this package
import DNS.Iterative.Internal (DNSQuery, FoldResponse, Env (..))
import DNS.Iterative.Server.Pipeline
import DNS.Iterative.Server.Types
import DNS.Iterative.Stats (incStatsUDP53)

----------------------------------------------------------------

newtype UdpServerConfig = UdpServerConfig
    { udp_interface_automatic :: Bool
    }

----------------------------------------------------------------

udpServers :: UdpServerConfig -> ServerActions
udpServers conf synth env toCacher ss = do
    concat <$> mapM (udpServer conf env synth foldCached foldIterative toCacher) ss
  where
    (_synth, foldCached, foldIterative) = extendSynthesis synth

udpServer
    :: UdpServerConfig -> Env -> Synthesis
    -> (forall p . DNSQuery p -> FoldResponse IO p)
    -> (forall q . FoldResponse IO q)
    -> (ToCacher -> IO ()) -> Socket -> IO [IO ()]
udpServer UdpServerConfig{..} env synth foldCached foldIterative toCacher s = do
    mysa <- getSocketName s
    when udp_interface_automatic $ setPktInfo s
    {- limit waiting area on server to constant size -}
    let queueBound = 64
    qs <- newTBQueueIO queueBound
    senderDone <- newTVarIO False
    -- Once the sender has ended, a response is dropped.
    let toSender x = atomically $ writeTBQueue qs x `orElse` (readTVar senderDone >>= check)
        fromX = atomically $ readTBQueue qs
        recv = do
            (peersa, bs, cmsgs, _) <- NSB.recvMsg s 2048 2048 0
            incStatsUDP53 peersa (stats_ env)
            return (bs, PeerInfoUDP peersa cmsgs)
        send bs (PeerInfoUDP peersa cmsgs) =
            void $ NSB.sendMsg s peersa [bs] cmsgs 0
        send _ _ = return ()
        receiver = receiverLogic env mysa recv toCacher toSender UDP synth foldCached foldIterative
        sender = senderLogic env send fromX `finally` atomically (writeTVar senderDone True)
    return [TAsync.concurrently_ "bw.udp-send" sender "bw.udp-recv" receiver]

setPktInfo :: Socket -> IO ()
setPktInfo s = do
    sa <- getSocketName s
    setSocketOption s (decideOption sa) 1

decideOption :: SockAddr -> SocketOption
decideOption SockAddrInet{} = RecvIPv4PktInfo
decideOption SockAddrInet6{} = RecvIPv6PktInfo
decideOption _ = error "decideOption"
