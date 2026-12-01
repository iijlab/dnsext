-- | Stopping the servers.  Queries received before the stop are answered.
module DNS.Iterative.Server.Stop (
    Stopper,
    newStopper,
    stopped,
    stopAll,
    stoppable,
    stoppableDraining,
    Sessions,
    newSessions,
    withSession,
    waitSessions,
) where

-- GHC packages
import Control.Concurrent.Async (waitCatch)
import Control.Concurrent.MVar
import Control.Monad (void)
import Control.Concurrent.STM
import qualified Control.Exception as E

-- this package
import qualified DNS.ThreadAsync as TAsync

-- | What tells the servers to stop, shared by every server.
data Stopper = Stopper (TVar Bool) (MVar (Maybe [IO ()]))

newStopper :: IO Stopper
newStopper = Stopper <$> newTVarIO False <*> newMVar (Just [])

-- | Succeeding once the servers are told to stop.
stopped :: Stopper -> STM ()
stopped (Stopper var _) = readTVar var >>= check

-- | Telling every server to stop, without waiting for it to end.
--   A server started afterwards is stopped at once.
stopAll :: Stopper -> IO ()
stopAll (Stopper var acts) = modifyMVar_ acts $ \m -> do
    atomically $ writeTVar var True
    sequence_ $ concat m
    return Nothing

-- | Running a server which 'stopAll' stops, through its shutdown handler.
stoppable :: Stopper -> ((IO () -> IO ()) -> IO a) -> IO a
stoppable (Stopper _ acts) server = server $ \act ->
    modifyMVar_ acts $ maybe (Nothing <$ act) (return . Just . (act :))

-- | 'stoppable' for a server whose sessions share its sockets (QUIC).
--   When nothing takes the sockets over, the sessions answer the queries
--   already received before the server stops.
stoppableDraining
    :: Stopper -> IO Bool -> Sessions -> (STM () -> (IO () -> IO ()) -> IO a) -> IO a
stoppableDraining stopper drain sessions server = do
    draining <- newTVarIO False
    stopping <- newEmptyTMVarIO
    ended <- newTVarIO False
    -- The server is stopped here once drained, as 'stopAll' does not wait.
    let watcher = do
            mstop <- atomically $
                (Just <$> (readTVar draining >>= check >> sessionsGone sessions >> readTMVar stopping))
                    `orElse` (Nothing <$ (readTVar ended >>= check))
            sequence_ mstop
    TAsync.withAsync "bw.drain-watcher" watcher $ \w ->
        flip E.finally (atomically (writeTVar ended True) >> waitCatch w) $
            stoppable stopper $ \install -> server (readTVar draining >>= check) $ \stop ->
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

waitSessions :: Sessions -> IO ()
waitSessions = atomically . sessionsGone

sessionsGone :: Sessions -> STM ()
sessionsGone (Sessions var) = readTVar var >>= check . (== 0)
