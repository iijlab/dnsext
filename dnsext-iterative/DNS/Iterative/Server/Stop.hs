-- | Stopping the servers. Queries received before the stop are answered.
module DNS.Iterative.Server.Stop (
    Stopper,
    newStopper,
    stopped,
    stopAll,
) where

-- GHC packages
import Control.Concurrent.MVar
import Control.Concurrent.STM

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
