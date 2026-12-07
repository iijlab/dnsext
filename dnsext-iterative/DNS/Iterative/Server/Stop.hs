-- | Stopping the servers. Queries received before the stop are answered.
module DNS.Iterative.Server.Stop (
    Stopper,
    newStopper,
    stopped,
    stopAll,
    stoppable,
    stoppableDraining,
    Sessions,
    withSession,
) where

-- GHC packages
import Control.Concurrent.Async (waitCatch)
import Control.Concurrent.MVar
import Control.Monad (void)
import Control.Concurrent.STM
import qualified Control.Exception as E

-- this package
import qualified DNS.ThreadAsync as TAsync

-- | Tells the servers to stop. All the servers share one 'Stopper'.
data Stopper = Stopper (TVar Bool) (MVar (Maybe [IO ()]))

newStopper :: IO Stopper
newStopper = Stopper <$> newTVarIO False <*> newMVar (Just [])

-- | Succeeds when the servers are told to stop.
stopped :: Stopper -> STM ()
stopped (Stopper var _) = readTVar var >>= check

-- | Tells every server to stop, without waiting for it to end.
--   A server started afterwards is stopped immediately.
stopAll :: Stopper -> IO ()
stopAll (Stopper var acts) = modifyMVar_ acts $ \m -> do
    atomically $ writeTVar var True
    sequence_ $ concat m
    return Nothing

-- | Runs a server which 'stopAll' stops through its shutdown handler.
stoppable :: Stopper -> ((IO () -> IO ()) -> IO a) -> IO a
stoppable (Stopper _ acts) server = server $ \act ->
    modifyMVar_ acts $ maybe (Nothing <$ act) (return . Just . (act :))

-- | 'stoppable' for a server whose sessions share its sockets (QUIC).
--   When nothing takes over the sockets, the sessions answer the queries
--   already received before the server stops.
--   The server runs each session with 'withSession'.
stoppableDraining
    :: Stopper -> IO Bool -> (Sessions -> STM () -> (IO () -> IO ()) -> IO a) -> IO a
stoppableDraining stopper drain server = do
    sessions <- newSessions
    draining <- newTVarIO False
    stopping <- newEmptyTMVarIO
    ended <- newTVarIO False
    -- 'stopAll' does not wait. So the watcher stops the server after the
    -- sessions end.
    let watcher = do
            mstop <- atomically $
                (Just <$> (readTVar draining >>= check >> sessionsGone sessions >> readTMVar stopping))
                    `orElse` (Nothing <$ (readTVar ended >>= check))
            sequence_ mstop
    TAsync.withAsync "bw.drain-watcher" watcher $ \w ->
        flip E.finally (atomically (writeTVar ended True) >> waitCatch w) $
            stoppable stopper $ \install -> server sessions (readTVar draining >>= check) $ \stop ->
                install $ do
                    d <- drain
                    if d
                        then atomically $ writeTVar draining True >> void (tryPutTMVar stopping stop)
                        else stop

-- | The sessions of a server, waited for when it stops.
newtype Sessions = Sessions (TVar Int)

newSessions :: IO Sessions
newSessions = Sessions <$> newTVarIO 0

withSession :: Sessions -> IO a -> IO a
withSession (Sessions var) =
    E.bracket_ (atomically $ modifyTVar' var (+ 1)) (atomically $ modifyTVar' var (subtract 1))

sessionsGone :: Sessions -> STM ()
sessionsGone (Sessions var) = readTVar var >>= check . (== 0)
