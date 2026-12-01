-- | Give-up actions for DoX clients. They are polled in STM.
--   A give-up for connecting can be disarmed.
module DNS.DoX.GiveUp (
    GiveUp,
    newGiveUp,
    giveUpSTM,
    disarm,
    hasGivenUp,
    orTimeoutExpired,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (join)

import DNS.Types (DNSError (TimeoutExpired))

-- | The give-up for connecting, disarmed once the connection is up.
newtype GiveUp = GiveUp (TVar (STM ()))

newGiveUp :: STM () -> IO GiveUp
newGiveUp g = GiveUp <$> newTVarIO g

giveUpSTM :: GiveUp -> STM ()
giveUpSTM (GiveUp var) = join $ readTVar var

-- | Stops the give-up from succeeding later.
--   If it has already succeeded, it stays succeeded.
disarm :: GiveUp -> IO ()
disarm (GiveUp var) = atomically $ join (readTVar var) `orElse` writeTVar var retry

-- | Whether the 'STM' action has already succeeded.
hasGivenUp :: STM () -> IO Bool
hasGivenUp g = atomically $ (True <$ g) `orElse` return False

-- | Throws 'TimeoutExpired' for 'Left', which means that the operation gave up.
orTimeoutExpired :: Either () a -> IO a
orTimeoutExpired = either (\_ -> E.throwIO TimeoutExpired) return
