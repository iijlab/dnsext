-- | Giving up on a DoX query at its deadline, polled in STM.
module DNS.DoX.GiveUp (
    deadline,
    GiveUp,
    newGiveUp,
    giveUpSTM,
    disarm,
    gaveUp,
    orTimeoutExpired,
) where

import Control.Concurrent.STM
import qualified Control.Exception as E
import Control.Monad (join)

import DNS.Types (DNSError (TimeoutExpired))

-- | Succeeds once the microseconds have passed; never for a negative time,
--   as for 'System.Timeout.timeout'.
deadline :: Int -> IO (STM ())
deadline us
    | us < 0 = return retry
    | otherwise = (\late -> readTVar late >>= check) <$> registerDelay us

-- | The give-up for connecting, disarmed once the connection is up.
newtype GiveUp = GiveUp (TVar (STM ()))

newGiveUp :: STM () -> IO GiveUp
newGiveUp g = GiveUp <$> newTVarIO g

giveUpSTM :: GiveUp -> STM ()
giveUpSTM (GiveUp var) = join $ readTVar var

-- | Never gives up from now on, unless it already has.
disarm :: GiveUp -> IO ()
disarm (GiveUp var) = atomically $ join (readTVar var) `orElse` writeTVar var retry

gaveUp :: STM () -> IO Bool
gaveUp g = atomically $ (True <$ g) `orElse` return False

-- | 'TimeoutExpired' when connecting was given up on, as from a timeout.
orTimeoutExpired :: Either () a -> IO a
orTimeoutExpired = either (\_ -> E.throwIO TimeoutExpired) return
