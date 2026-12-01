module DNS.ThreadAsync where

-- GHC internal
import GHC.Conc.Sync (labelThread)

-- base
import Control.Concurrent.STM (STM, atomically, check, orElse, readTVar, registerDelay, retry)
import Control.Exception (Exception, SomeAsyncException, SomeException, fromException, throwIO)
import Control.Monad

-- async
import Control.Concurrent.Async (Async, asyncThreadId, waitCatchSTM)
import qualified Control.Concurrent.Async as Async

{- FOURMOLU_DISABLE -}
async :: String -> IO a -> IO (Async a)
withAsync :: String -> IO a -> (Async a -> IO b) -> IO b
withAsyncs :: [(String, IO a)] -> ([Async a] -> IO b) -> IO b
concurrently :: String -> IO a -> String -> IO b -> IO (a, b)
concurrently_ :: String -> IO a -> String -> IO b -> IO ()
race :: String -> IO a -> String -> IO b -> IO (Either a b)
race_ :: String -> IO a -> String -> IO b -> IO ()
concurrentlyList :: [(String, IO a)] -> IO [a]
concurrentlyList_ :: [(String, IO a)] -> IO ()
raceList :: [(String, IO a)] -> IO (Async a, a)
raceList_ :: [(String, IO a)] -> IO ()
{- FOURMOLU_ENABLE -}

async name io = do
    a <- Async.async io
    labelThread (asyncThreadId a) name
    pure a

withAsync name io h0 =
    Async.withAsync io h
  where
    h a = do
        labelThread (asyncThreadId a) name
        h0 a

withAsyncs ps h = foldr op (\f -> h (f [])) ps id
  where
    op (n, io) action = \s -> withAsync n io $ \a -> action (s . (a :))

-- | Thrown to the waiting thread when a child thread died of an
--   asynchronous exception. The wrapping makes the exception synchronous
--   for the waiting thread.
--
-- >>> import Control.Concurrent
-- >>> import qualified Control.Exception as E
-- >>> E.try (concurrently "a" (myThreadId >>= killThread) "b" (threadDelay 1000000)) >>= either (\(ThreadDied n e) -> putStrLn (n ++ ": " ++ show e)) print
-- a: thread killed
data ThreadDied = ThreadDied String SomeException deriving (Show)

instance Exception ThreadDied

-- | Returns the result of a thread or rethrows its exception.
--   An asynchronous exception is wrapped in 'ThreadDied'.
rethrowing :: String -> Either SomeException a -> IO a
rethrowing _ (Right x) = pure x
rethrowing name (Left e) = case fromException e :: Maybe SomeAsyncException of
    Just _ -> throwIO $ ThreadDied name e
    Nothing -> throwIO e

-- | Succeeds when the thread has died.
--   The returned action rethrows the exception.
dying :: String -> Async a -> STM (IO b)
dying name a = waitCatchSTM a >>= either (pure . rethrowing name . Left) (const retry)

-- | Succeeds when the thread has returned.
succeeded :: Async a -> STM a
succeeded a = waitCatchSTM a >>= either (const retry) pure

{- FOURMOLU_DISABLE -}
concurrently nleft left nright right =
    withAsync nleft  left $ \a ->
    withAsync nright right $ \b ->
        join $ atomically $
            dying nleft a `orElse` dying nright b `orElse` (pure <$> ((,) <$> succeeded a <*> succeeded b))
{- FOURMOLU_ENABLE -}

concurrently_ nleft left nright right = void $ concurrently nleft left nright right

{- FOURMOLU_DISABLE -}
race nleft left nright right =
    withAsync nleft  left $ \a ->
    withAsync nright right $ \b -> do
        r <- atomically $ (Left <$> waitCatchSTM a) `orElse` (Right <$> waitCatchSTM b)
        either (fmap Left . rethrowing nleft) (fmap Right . rethrowing nright) r
{- FOURMOLU_ENABLE -}

race_ nleft left nright right = void $ race nleft left nright right

-- | Returns the results in order when all succeed.
--   If a thread dies, its exception is rethrown immediately.
--
-- >>> concurrentlyList $ zip [[c] | c <- ['a'..]] [pure x | x <- [1::Int .. 5]]
-- [1,2,3,4,5]
-- >>> import Control.Concurrent
-- >>> import qualified Control.Exception as E
-- >>> import System.Timeout (timeout)
-- >>> timeout 1000000 (E.try (concurrentlyList [("a", threadDelay 10000000), ("b", myThreadId >>= killThread)])) >>= mapM_ (either (\(ThreadDied n e) -> putStrLn (n ++ ": " ++ show e)) print)
-- b: thread killed
concurrentlyList ps = withAsyncs ps $ \as ->
    join $ atomically $
        foldr (orElse . uncurry dying) retry (zip (map fst ps) as) `orElse` (pure <$> mapM succeeded as)

concurrentlyList_ = void . concurrentlyList

raceList ps = withAsyncs ps $ \as -> do
    (n, (a, r)) <- atomically $ foldr (orElse . waiting) retry $ zip (map fst ps) as
    (,) a <$> rethrowing n r
  where
    waiting (n, a) = (\r -> (n, (a, r))) <$> waitCatchSTM a

raceList_ = void . raceList

-- | An 'STM' action which succeeds after the given microseconds.
-- A negative time never succeeds.
deadlineSTM :: Int -> IO (STM ())
deadlineSTM us
    | us < 0 = pure retry
    | otherwise = (\v -> readTVar v >>= check) <$> registerDelay us
