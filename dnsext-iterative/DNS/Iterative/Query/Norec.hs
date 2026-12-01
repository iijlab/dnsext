{-# LANGUAGE MonadComprehensions #-}
{-# LANGUAGE NumericUnderscores #-}

module DNS.Iterative.Query.Norec where

-- GHC packages
import Control.Concurrent (myThreadId)
import Control.Concurrent.STM
import Control.Concurrent.Async (waitCatch)
import Control.Exception (SomeAsyncException (..), bracket_, catch, finally, fromException, throwIO)
import Data.Foldable (toList)

-- other packages

-- dnsext-types
import DNS.Types

-- dnsext-utils
import qualified DNS.Log as Log
import qualified DNS.ThreadAsync as TAsync
import qualified DNS.ThreadStats as TStat
import DNS.WorkerStats

-- dnsext-do53
import DNS.Do53.Client (
    FlagOp (..),
    defaultResolveActions,
 )
import qualified DNS.Do53.Client as DNS
import DNS.Do53.Internal (
    ResolveActions (..),
    ResolveInfo (..),
    defaultResolveInfo,
 )
import qualified DNS.Do53.Internal as DNS

-- this package
import DNS.Iterative.Imports
import DNS.Iterative.Query.Class
import DNS.Iterative.Query.Do53Stub (udpTcpResolver1)
import DNS.Iterative.Query.SteppedWait (steppedWait)

-- | No more condition of TCP fallback than what Do53Stub has.
noMoreTCP :: Question -> DNSMessage -> Bool
noMoreTCP _ _ = False

{- FOURMOLU_DISABLE -}
norec :: MonadIO m => Env -> WorkerStatOP -> QNameCase -> (Question -> DNSMessage -> Bool) -> Bool -> NonEmpty Address -> Domain -> TYPE -> m (Either DNSError DNSMessage)
norec cxt wstat qcase askTCP dnssecOK aservers name typ =
    liftIO $ blockingIO wstat "norec" $ bracket_ setThId closeTasks body
  where
    body = steppedWait wstat TimeoutExpired RetryLimitExceeded waitInterval axs
    axs = [(tag ++ ".q1", action), (tag ++ ".q2", action)]
    tag = let (a:|as) = aservers in show name ++ " " ++ show typ ++ ": " ++ show (a:as)
    action giveUp = debugDelay >> norec_ 500_000 cxt wstat qcase askTCP dnssecOK aservers name typ giveUp
    setThId = setThreadId wstat =<< myThreadId
    closeTasks  = clearTasks wstat
    waitInterval = 250_000
    debugDelay   = return ()
{- FOURMOLU_ENABLE -}

-- $setup
-- >>> :seti -XOverloadedStrings
-- >>> import Network.Socket
-- >>> import DNS.Iterative.Query.Env (newEmptyEnv)

{- FOURMOLU_DISABLE -}
{- | Get the answer DNSMessage from the authoritative server.
   Note about flags in request to an authoritative server.
  * RD (Recursion Desired) must be 0 for request to authoritative server
  * EDNS must be enable for DNSSEC OK request

  A failure is returned as a value, even with a single server:

  >>> s <- socket AF_INET Datagram defaultProtocol
  >>> bind s $ SockAddrInet 0 $ tupleToHostAddress (127, 0, 0, 1)
  >>> port <- socketPort s
  >>> env <- newEmptyEnv
  >>> either (Left . fst . unwrapDNSErrorInfo) (const $ Right ()) <$> norec_ 100000 env noopWorkerStat lowerCase noMoreTCP False (("127.0.0.1", port) :| []) "example.org." A retry
  Left TimeoutExpired
  >>> close s
-}
norec_
    :: Int -> Env -> WorkerStatOP -> QNameCase -> (Question -> DNSMessage -> Bool) -> Bool -> NonEmpty Address
    -> Domain -> TYPE -> STM () -> IO (Either DNSError DNSMessage)
norec_ utimeout cxt wstat qcase askTCP dnssecOK aservers name typ giveUp = do
    asps@(x:|xs) <- sequence [ (,) x <$> getBlockingStatOP | x <- aservers ]
    addTasks wstat [bstat | (_, bstat) <- x:xs]
    let riActions bstatOP =
            defaultResolveActions
                { ractionGenId        = idGen_ cxt
                , ractionGetTime      = currentSeconds_ cxt
                , ractionLog          = logLines_ cxt
                , ractionShortLog     = shortLog_ cxt
                , ractionBlockingStat = bstatOP
                , ractionTimeoutTime  = utimeout
                }
        ris =
            [ defaultResolveInfo
                { rinfoIP        = aserver
                , rinfoPort      = port
                , rinfoActions   = riActions bstatOP
                , rinfoUDPRetry  = 1
                , rinfoVCLimit   = 8 * 1024
                }
            | ((aserver, port), bstatOP) <- asps
            ]
        q = Question name typ IN
        doFlagSet
            | dnssecOK = FlagSet
            | otherwise = FlagClear
        qctl = DNS.rdFlag FlagClear <> DNS.doFlag doFlagSet
    fmap DNS.replyDNSMessage <$> raceResolve (udpTcpResolver1 qcase askTCP) ris q qctl giveUp
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
-- | Asks all servers at the same time. The first answer is returned,
--   and the other queries give up. If no server answers, the last error
--   is returned.
raceResolve
    :: (STM () -> DNS.OneshotResolver) -> NonEmpty ResolveInfo -> Question -> DNS.QueryControls -> STM ()
    -> IO (Either DNSError DNS.Reply)
raceResolve rslv (ri :| []) q qctl giveUp = resolve1 rslv ri q qctl giveUp
raceResolve rslv ris q@(Question qn qt _) qctl giveUp = do
    done <- newTVarIO False
    results <- newTQueueIO
    caller <- TStat.getThreadLabel
    let giveUp' = giveUp <|> (readTVar done >>= check)
    let asking =
            [ (caller ++ ".do53-res: " ++ show (rinfoIP ri),
               resolve1 rslv ri q qctl giveUp' >>= atomically . writeTQueue results . (,) ri)
            | ri <- toList ris ]
        collect :: Int -> IO (Either DNSError DNS.Reply)
        collect n = do
            (ri, r) <- atomically $ readTQueue results
            case r of
                Right rply -> do
                    atomically $ writeTVar done True
                    ractionLog (rinfoActions ri) Log.DEMO Nothing
                        ["    query @" ++ DNS.fromNameTag (DNS.replyTag rply) ++ " " ++ show qn ++ " " ++ show qt ++ ": win"]
                    return $ Right rply
                Left e
                    | n <= 1 -> return $ Left e
                    | otherwise -> collect (n - 1)
    -- When 'collect' returns or throws, the other queries give up.
    -- Then we wait for them to finish.
    TAsync.withAsyncs asking $ \as ->
        collect (length ris) `finally` (atomically (writeTVar done True) >> mapM_ waitCatch as)

-- | Asks one server. Errors, including 'TimeoutExpired', are returned
--   as 'Left'. Asynchronous exceptions are thrown again.
resolve1
    :: (STM () -> DNS.OneshotResolver) -> ResolveInfo -> Question -> DNS.QueryControls -> STM ()
    -> IO (Either DNSError DNS.Reply)
resolve1 rslv ri q@(Question qn qt _) qctl giveUp =
    (either (Left . context) Right <$> rslv giveUp ri q qctl) `catch` \se ->
        case fromException se of
            Just (SomeAsyncException _) -> throwIO se
            Nothing -> return $ Left $ context $ fromMaybe (NetworkFailure se "") $ fromException se
  where
    context e = DNSErrorInfo e $ "query " ++ show qn ++ " " ++ show qt ++ " to " ++ show (rinfoIP ri) ++ "#" ++ show (rinfoPort ri)
{- FOURMOLU_ENABLE -}
