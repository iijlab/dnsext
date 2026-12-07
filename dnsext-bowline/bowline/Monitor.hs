{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE RecordWildCards #-}

module Monitor (
    bindMonitor,
    monitorAddrs,
    monitors,
) where

-- GHC packages
import Control.Applicative ((<|>))
import Control.Concurrent (getNumCapabilities, threadWaitReadSTM)
import Control.Concurrent.Async (Async, pollSTM, waitCatch, waitSTM)
import Control.Concurrent.STM (STM, atomically, modifyTVar', newTVarIO, readTVar, readTVarIO, writeTVar)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IORef
import Control.Exception (SomeException, throwIO)
import qualified Control.Exception as E
import Control.Monad
import Data.ByteString.Builder
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char (toUpper)
import Data.Functor (($>))
import Data.List (find, isInfixOf)
import Data.Maybe (isJust, isNothing)
import Foreign.Ptr (FunPtr, castFunPtrToPtr)
import System.IO (
    Handle,
    IOMode (ReadWriteMode),
    hClose,
    hFlush,
    hPutStr,
    hPutStrLn,
    stdout,
 )
import System.IO.Error (isEOFError, tryIOError)
import Text.Read (readMaybe)

-- dnsext-* packages
import DNS.Iterative.Internal (Env (..))
import DNS.Iterative.Server (withLocationIOE)
import qualified DNS.Log as Log
import qualified DNS.RRCache as Cache
import qualified DNS.ThreadAsync as TAsync
import qualified DNS.ThreadStats as TStat
import DNS.Types (Domain, Question (..), TYPE, toRepresentation)
import qualified DNS.Types as DNS
import DNS.Types.Time (EpochTime)
import qualified Network.Socket as S

-- other packages
import Network.Socket (
    AddrInfo (..),
    SockAddr,
    Socket,
    SocketOption (KeepAlive, SockOpt),
    SocketType (..),
 )
import System.Posix (dup, getEffectiveGroupID, getEffectiveUserID, stdInput)
import qualified System.Posix.IO.ByteString as P
import qualified Network.Socket.ByteString as NSB

-- this package
import Config
import SockOpt
import SocketUtil (ainfosSkipError)
import Types

data Command
    = Param
    | EParam
    | Find [String]
    | Lookup Domain TYPE
    | Stats
    | WStats
    | TStats [String]
    | Expire EpochTime
    | Flush Domain
    | FlushType Domain TYPE
    | FlushBogus
    | FlushNegative
    | FlushAll
    | ReopenLog
    | Noop
    | Exit
    | QuitCmd QAction
    | Help (Maybe String)
    deriving (Show)

newtype QAction = QAction (IO Bool)

instance Show QAction where
    show _ = "<QAction>"

qaction :: IO Bool -> Command
qaction = QuitCmd . QAction

{- FOURMOLU_DISABLE -}
-- | The addresses given by `monitor-addrs` and `monitor-port`.
monitorAddrs :: (String -> IO ()) -> Config -> IO [AddrInfo]
monitorAddrs logLn Config{..} = ainfosSkipError logLn Stream (fromIntegral cnf_monitor_port) cnf_monitor_addrs

-- | The first argument returns the socket that the previous generation
--   bound to the address, if any.
bindMonitor :: ((SocketType, SockAddr) -> IO (Maybe Socket)) -> Config -> Env -> IO ([(Socket, SockAddr)], [String])
bindMonitor inherit conf@Config{..} env = do
    ais  <- monitorAddrs putStrLn conf
    result . unzip <$> mapM servSock ais
  where
    kaNoAvails hasSock = [unwords $ "no-avail sockopts:" : map show keepNotAvails | hasSock]
    result (ps, ks) = (ps, ks ++ keepAliveAvail (kaNoAvails $ not $ null ps) [])
    logLn level = logLines_ env level Nothing . (: [])
    v6only  sock  S.SockAddrInet6 {} = S.setSocketOption sock S.IPv6Only 1
    v6only _sock  _                  = pure ()
    servSock ai@AddrInfo{addrAddress = a} = withLocationIOE (show a ++ "/mon") $ do
        inherited <- inherit (addrSocketType ai, a)
        sock <- maybe (S.socket (addrFamily ai) (addrSocketType ai) (addrProtocol ai)) return inherited
        let fresh = when (isNothing inherited)
        fresh $ v6only sock a
        fresh $ S.setSocketOption sock S.ReuseAddr 1
        let enableKeepAlive = setSocketKeepAlive sock cnf_monitor_keep_interval
        ka <- keepAliveAvail (pure "no-avail") (enableKeepAlive $> "enabled")
        fresh $ S.bind sock a
        let monInfo1 = unwords ["monitor:", show a, "<keepalive-" ++ ka ++ ">"]
        logLn Log.INFO monInfo1 $> ((sock, a), monInfo1)
{- FOURMOLU_ENABLE -}

setSocketKeepAlive :: Socket -> Int -> IO ()
setSocketKeepAlive sock interval = do
    S.setSocketOption sock TcpKeepIdle interval
    S.setSocketOption sock TcpKeepInterval interval
    S.setSocketOption sock KeepAlive 1

keepAliveAvail :: a -> a -> a
keepAliveAvail na av
    | not avail = na
    | otherwise = av
  where
    avail = null keepNotAvails

{- FOURMOLU_DISABLE -}
keepNotAvails :: [SocketOption]
keepNotAvails = foldr addAvail [] [KeepAlive, TcpKeepIdle, TcpKeepInterval]
  where
    addAvail so@(SockOpt lv nm) us
        | lv >= 0 && nm >= 0  = us
        | otherwise           = so : us
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
monitors
    :: Config -> Env -> Control -> GlobalCache -> [String]
    -> [(Socket, SockAddr)] -> [String] -> [IO ()]
monitors conf env mng@Control{..} gch srvInfo ps monInfo =
    [runStdConsole | cnf_monitor_stdio conf] ++ [monitorServer s | (s, _) <- ps]
  where
    runStdConsole = console conf env mng gch srvInfo monInfo stdinInput stdout "<std>"
    logLn level = logLines_ env level Nothing . (: [])
    handle :: (IOError -> IO a) -> IO a -> IO a
    handle onError = either onError return <=< tryIOError
    shut sock = void $ tryIOError $ S.shutdown sock S.ShutdownBoth
    monitorServer s = do
        -- Monitor sessions. A socket is closed only after its session has ended.
        sessions <- newTVarIO ([] :: [(Socket, Async ())])
        let accepted (sock, addr) = do
                let input = Input (S.waitAndCancelReadSocketSTM sock) (NSB.recv sock 4096)
                dupSock <- S.mkSocket =<< S.withFdSocket sock (fmap fromIntegral . dup . fromIntegral)
                sockh <- S.socketToHandle dupSock ReadWriteMode
                let repl = console conf env mng gch srvInfo monInfo input sockh $ show addr
                a <- TAsync.async "bw.monitor-session" $ repl `E.finally` (hClose sockh `E.finally` shut sock)
                atomically $ modifyTVar' sessions ((sock, a) :)
            reap = do
                ended <- atomically $ do
                    xs <- mapM (\x -> (,) x . isJust <$> pollSTM (snd x)) =<< readTVar sessions
                    writeTVar sessions [x | (x, False) <- xs]
                    pure [sock | ((sock, _), True) <- xs]
                mapM_ S.close ended
            step = reap >> (mapM accepted =<< S.acceptWith s waitQuit)
            loop =
                either (const $ return ()) (const loop)
                    =<< handle ((Right () <$) . logLn Log.INFO . ("monitor io-error: " ++) . show) step
            -- Shutting the sockets down ends the sessions, even when a peer
            -- stops reading.
            stopSessions = do
                xs <- readTVarIO sessions
                mapM_ (shut . fst) xs
                mapM_ (\(sock, a) -> waitCatch a >> S.close sock) xs
        S.listen s 5
        loggingException (logLn Log.INFO) loop `E.finally` stopSessions
{- FOURMOLU_ENABLE -}

{- FOURMOLU_DISABLE -}
console
    :: Config -> Env -> Control -> GlobalCache -> [String]
    -> [String] -> Input -> Handle -> String -> IO ()
console conf env ctl@Control{..} GlobalCache{gcacheControl=CacheControl{..}} srvInfo monInfo inp outH ainfo = do
    readLine <- lineReader inp waitQuit
    let run s = do
            let err = hPutStrLn outH ("monitor error: " ++ ainfo ++ ": command parse error: " ++ show s)
            maybe (err $> False) runCmd $ parseCmd $ words s

        -- Quitting ends the console, whether it waits for a command or runs one.
        repl = do
            hPutStr outH "monitor> " *> hFlush outH
            ml <- ioErr Nothing readLine
            forM_ ml $ \s ->
                either (const $ return ()) (\exit -> unless exit repl)
                    =<< withWait waitQuit (ioErr False (run s))
        ioErr d = handle (($> d) . logLn . ("monitor console io-error: " ++) . show)

    mapM_ outLn =<< getShowParam'
    loggingException logLn repl
  where
    handle :: (IOError -> IO a) -> IO a -> IO a
    handle onError = either onError return <=< tryIOError

    logLn = logLines_ env Log.INFO Nothing . (: [])

    parseTYPE s =
        find match types
      where
        us = map toUpper s
        match t = show t == us
        types = map DNS.toTYPE [1 .. 512]

    nomalizec c
        | c == '-'   = '_'
        | otherwise  = c
    parseCmd  []       = Just Noop
    parseCmd (cmd:as)  = case map nomalizec cmd:as of
        "param"           : _             -> Just   Param
        "find"            : _             -> Just $ Find as
        "lookup"          : n  : typ : _  -> Lookup (DNS.fromRepresentation n) <$> parseTYPE typ
        "stats"           : _             -> Just   Stats
        "t"               : _             -> Just $ TStats as
        "tstats"          : _             -> Just $ TStats as
        "w"               : _             -> Just   WStats
        "wstats"          : _             -> Just   WStats
        "expire"          : []            -> Just $ Expire 0
        "expire"          : x  : _        -> Expire <$> readMaybe x
        "flush"           : n  : _        -> Just $ Flush $ DNS.fromRepresentation n
        "flush_type"      : n  : ty : _   -> FlushType (DNS.fromRepresentation n) <$> readMaybe ty
        "flush_bogus"     : _             -> Just   FlushBogus
        "flush_negative"  : _             -> Just   FlushNegative
        "flush_all"       : _             -> Just   FlushAll
        "reopen_log"      : _             -> Just   ReopenLog
        "exit"            : _             -> Just   Exit
        "reload"          : _             -> Just $ qaction $ reloadCmd ctl Reload    False True
        "keep_cache"      : _             -> Just $ qaction $ reloadCmd ctl KeepCache False True
        "quit_server"     : _             -> Just $ qaction $ quitCmd ctl Quit $> True
        "help"            : w  : _        -> Just $ Help $ Just w
        "help" : []                       -> Just $ Help   Nothing
        _ : _                             -> Nothing

    getShowParam' = getShowParam conf srvInfo monInfo
    outLn = hPutStrLn outH

    runCmd (QuitCmd (QAction act)) = act
    runCmd  Exit = return True
    runCmd cmd = dispatch cmd $> False
      where
        dispatch  Param = mapM_ outLn =<< getShowParam'
        dispatch  Noop = return ()
        dispatch (Find ws) = do
            now <- currentSeconds_ env
            let showDump1 (Question{..}, (ts, Cache.Val rd rk)) =
                    unwords [toRepresentation qname, show qtype, show qclass, show (ts - now), show (rd, rk)]
            mapM_ outLn . filter (ws `allInfixOf`) . map showDump1 . Cache.dump =<< getCache_ env
        dispatch (Lookup dom typ) = (maybe (outLn "miss.") hit =<< lookupCache)
          where
            lookupCache = do
                let lk cache now = Cache.lookup now dom typ DNS.IN cache
                lk <$> getCache_ env <*> currentSeconds_ env
            hit (rrs, rank) = mapM_ outLn $ ("hit: " ++ show rank) : map show rrs
        dispatch  Stats = getStats >>= BL.hPutStrLn outH . toLazyByteString
        dispatch (TStats ws) = hPutStrLn outH . unlines . filter (ws `allInfixOf`) =<< TStat.dumpThreads
        dispatch  WStats = getWStats >>= BL.hPutStrLn outH . toLazyByteString
        dispatch (Expire offset) = expireCache_ env . (+ offset) =<< currentSeconds_ env
        dispatch (Flush n) = ccRemove n *> hPutStrLn outH "done."
        dispatch (FlushType n ty) = ccRemoveType n ty *> hPutStrLn outH "done."
        dispatch  FlushBogus      = ccRemoveBogus *> hPutStrLn outH "done."
        dispatch  FlushNegative   = ccRemoveNegative *> hPutStrLn outH "done."
        dispatch  FlushAll        = ccClear *> hPutStrLn outH "done."
        dispatch  ReopenLog = reopenLog *> hPutStrLn outH "done."
        dispatch (Help w) = printHelp w
        dispatch  x = outLn $ "command: unknown state: " ++ show x
        allInfixOf ws = and . mapM isInfixOf ws

    printHelp mw = case mw of
        Nothing -> hPutStr outH $ unlines [showHelp h | (_, h) <- helps]
        Just w ->
            maybe (outLn $ "unknown command: " ++ w) (outLn . showHelp) $ lookup w helps
      where
        showHelp (syn, msg) = syn ++ replicate (width - length syn) ' ' ++ " - " ++ msg
        width = 20
        helps =
            [ ("param",           ("param", "show server parameters"))
            , ("find",            ("find [WORD]..", "find dumped cache including words"))
            , ("lookup",          ("lookup DOMAIN TYPE", "lookup cache"))
            , ("stats",           ("stats", "show current server stats"))
            , ("tstats",          ("tstats [WORD]..", "show worker thread status including words"))
            , ("wstats",          ("wstats", "show worker thread status"))
            , ("expire",          ("expire [SECONDS]", "expire cache at the time SECONDS later"))
            , ("flush",           ("flush DOMAIN", "remove DOMAIN rrsets with several types from cache"))
            , ("flush_type",      ("flush DOMAIN TYPE", "remove rrset with DOMAIN and TYPE from cache"))
            , ("flush_bogus",     ("flush_bogus", "remove all bogus cache"))
            , ("flush_negative",  ("flush_negative", "remove all negative cache"))
            , ("flush_all",       ("flush_all", "remove all cache"))
            , ("reopen_log",      ("reopen_log", "reopen logfile when file logging"))
            , ("exit",            ("exit", "exit this management session"))
            , ("reload",          ("reload", "reload this server, flush cache"))
            , ("keep_cache",      ("keep_cache", "reload this server, with keeping cache"))
            , ("quit_server",     ("quit_server", "quit this server"))
            , ("help",            ("help", "show this help"))
            ]
{- FOURMOLU_ENABLE -}

loggingException :: (String -> IO a) -> IO b -> IO b
loggingException logging action = E.try action >>= either left pure
  where
    -- SomeException: asynchronous exceptions are re-thrown
    left :: SomeException -> IO b
    left e
        -- An asynchronous exception means the monitor is stopped.
        -- It is rethrown without logging.
        | Just (E.SomeAsyncException _) <- E.fromException e = throwIO e
        | otherwise = logging ("Monitor: un-expected exception: " ++ show e) >> throwIO e

-- | The input of a monitor console: stdin or a monitor connection.
data Input = Input (IO (STM (), IO ())) (IO BS.ByteString)

stdinInput :: Input
stdinInput = Input (threadWaitReadSTM stdInput) recv
  where
    recv = P.fdRead stdInput 4096 `E.catch` \e -> if isEOFError e then return BS.empty else throwIO e

-- | Returns an action that reads a line. The action returns 'Nothing' at
--   the end of input or when the 'STM' action succeeds.
lineReader :: Input -> STM () -> IO (IO (Maybe String))
lineReader (Input waitReadable recv) quit = do
    ref <- newIORef BS.empty
    let loop = do
            buf <- readIORef ref
            case C8.elemIndex '\n' buf of
                Just i -> do
                    writeIORef ref $ BS.drop (i + 1) buf
                    return $ Just $ C8.unpack $ BS.take i buf
                Nothing -> do
                    (readable, cancel) <- waitReadable
                    ok <- atomically ((True <$ readable) <|> (False <$ quit)) `E.finally` cancel
                    if not ok
                        then return Nothing
                        else do
                            bs <- recv
                            -- The last line may come without a newline.
                            if BS.null bs
                                then writeIORef ref BS.empty $> if BS.null buf then Nothing else Just (C8.unpack buf)
                                else writeIORef ref (buf <> bs) >> loop
    return loop

withWait :: STM a -> IO b -> IO (Either a b)
withWait qstm blockAct =
    TAsync.withAsync "bw.monitor" blockAct $ \a ->
        atomically $
            (Left <$> qstm)
                <|> (Right <$> waitSTM a)

{- FOURMOLU_DISABLE -}
getShowParam :: Config -> [String] -> [String] -> IO [String]
getShowParam conf srvInfo monInfo =
    format <$> sequence
        [ ("capabilities: " ++) . show <$> getNumCapabilities
        , ("euid: " ++) . show <$> getEffectiveUserID
        , ("egid: " ++) . show <$> getEffectiveGroupID
        , pure ("hs-init-addr: " ++ show faddr)
        ]
  where
    format rtInfo =
        [ "---------- configs  ----------" ] ++
        showConfig conf                      ++
        [ "---------- runtime  ----------" ] ++
        srvInfo                              ++
        monInfo                              ++
        rtInfo
    faddr = castFunPtrToPtr hsInitAddr
{- FOURMOLU_ENABLE -}

foreign import ccall "&hs_init" hsInitAddr :: FunPtr (IO ())
