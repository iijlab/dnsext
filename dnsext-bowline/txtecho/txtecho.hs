{-# LANGUAGE OverloadedStrings #-}

-- | An authoritative server for the zones of ACME DNS-01 challenges.
--
--   @txtecho add@ and @txtecho del@ are run from the certbot hooks and
--   rewrite the values file. @txtecho run@ answers the TXT records in
--   that file, reading it for each query.
module Main where

import Control.Applicative ((<|>))
import Control.Concurrent (forkFinally)
import Control.Concurrent.STM (
    STM,
    TVar,
    atomically,
    check,
    modifyTVar',
    newTVarIO,
    readTVar,
    readTVarIO,
    registerDelay,
    writeTVar,
 )
import qualified Control.Exception as E
import Control.Monad (forM_, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.Int (Int64)
import Data.List (find)
import qualified Data.List.NonEmpty as NE
import Data.Word (Word32)
import Network.Socket
import qualified Network.Socket.ByteString as NSB
import System.Console.GetOpt
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath (takeDirectory)
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr)
import System.Posix.Signals (Handler (Catch), installHandler, sigINT, sigTERM)
import System.Posix.Time (epochTime)

import DNS.Auth.Algorithm (fromQuery, getAnswer)
import DNS.Auth.DB (AuthException, ZoneCheck (..), makeDBforSecondary)
import DNS.Types
import DNS.Types.Decode (decode, decodeVCLength)
import DNS.Types.Encode (encode, encodeVCLength)
import qualified DNS.Types.Opaque as Opaque

-- $setup
-- >>> :set -XOverloadedStrings

----------------------------------------------------------------

data Options = Options
    { optFile :: FilePath
    , optNS :: Maybe String
    , optAddrs :: [HostName]
    , optPort :: String
    }

defaultOptions :: Options
defaultOptions =
    Options
        { optFile = "/run/txtecho/values"
        , optNS = Nothing
        , optAddrs = []
        , optPort = "53"
        }

options :: [OptDescr (Options -> Options)]
options =
    [ Option ['f'] ["file"] (ReqArg (\f o -> o{optFile = f}) "FILE") "values file (default /run/txtecho/values)"
    , Option ['n'] ["ns"] (ReqArg (\n o -> o{optNS = Just n}) "NAME") "run: name of this server in NS and SOA"
    , Option ['a'] ["addr"] (ReqArg (\a o -> o{optAddrs = optAddrs o ++ [a]}) "ADDR") "run: address to listen on (default 0.0.0.0 and ::)"
    , Option ['p'] ["port"] (ReqArg (\p o -> o{optPort = p}) "PORT") "run: port (default 53)"
    ]

usage :: String
usage =
    usageInfo
        ( unlines
            [ "Usage: txtecho [-f FILE] add NAME VALUE"
            , "       txtecho [-f FILE] del NAME VALUE"
            , "       txtecho [-f FILE] -n NAME [-a ADDR]... [-p PORT] run ZONE..."
            ]
        )
        options

main :: IO ()
main = do
    hSetBuffering stderr LineBuffering
    args <- getArgs
    case getOpt Permute options args of
        (fs, cmd, []) -> do
            let opts = foldl (flip id) defaultOptions fs
            case cmd of
                ["add", n, v] -> update opts addEntry n v
                ["del", n, v] -> update opts delEntry n v
                "run" : zs@(_ : _) | Just ns <- optNS opts -> run opts ns zs
                _ -> failWith usage
        (_, _, errs) -> failWith $ concat errs ++ usage

failWith :: String -> IO a
failWith msg = hPutStrLn stderr msg >> exitFailure

----------------------------------------------------------------

-- | A value placed by @add@, with when it was placed.
data Entry = Entry
    { entName :: Domain
    , entValue :: ByteString
    , entTime :: Int64
    }
    deriving (Eq, Show)

-- | An entry this old belongs to no certbot run in progress.
staleAfter :: Int64
staleAfter = 3600

-- | Adding a value, dropping stale entries.
--
-- >>> let e n v t = Entry n v t
-- >>> addEntry 5000 "a.example." "v2" [e "a.example." "v1" 2000]
-- [Entry {entName = "a.example.", entValue = "v1", entTime = 2000},Entry {entName = "a.example.", entValue = "v2", entTime = 5000}]
-- >>> addEntry 5000 "A.example." "v1" [e "a.example." "v1" 2000]
-- [Entry {entName = "a.example.", entValue = "v1", entTime = 5000}]
-- >>> addEntry 5000 "b.example." "v2" [e "a.example." "v1" 1399, e "a.example." "v0" 1400]
-- [Entry {entName = "a.example.", entValue = "v0", entTime = 1400},Entry {entName = "b.example.", entValue = "v2", entTime = 5000}]
addEntry :: Int64 -> Domain -> ByteString -> [Entry] -> [Entry]
addEntry now n v es = delEntry now n v es ++ [Entry n v now]

-- | Deleting a value, dropping stale entries.
--
-- >>> delEntry 5000 "a.example." "v1" [Entry "a.example." "v1" 4000, Entry "a.example." "v2" 4000]
-- [Entry {entName = "a.example.", entValue = "v2", entTime = 4000}]
delEntry :: Int64 -> Domain -> ByteString -> [Entry] -> [Entry]
delEntry now n v = filter keep
  where
    keep e = now - entTime e <= staleAfter && (entName e, entValue e) /= (n, v)

-- | A value must be one character-string of TXT without spaces, as
--   RFC 8555 Sec 8.4 makes it base64url.
--
-- >>> checkValue "gfj9Xq_Rg85nM-"
-- Right "gfj9Xq_Rg85nM-"
-- >>> checkValue "a b"
-- Left "illegal value: \"a b\""
-- >>> checkValue ""
-- Left "illegal value: \"\""
checkValue :: ByteString -> Either String ByteString
checkValue v
    | BS.null v || BS.length v > 255 || C8.any (\c -> c <= ' ' || c > '~') v =
        Left $ "illegal value: " ++ show v
    | otherwise = Right v

-- | One line of the values file, before its name is made a 'Domain'.
--
-- >>> parseLine "a.example. v1 1000"
-- Right ("a.example.","v1",1000)
-- >>> parseLine "a.example. v1"
-- Left "malformed line: \"a.example. v1\""
parseLine :: ByteString -> Either String (ByteString, ByteString, Int64)
parseLine l = case C8.words l of
    [n, v, t]
        | Just (i, rest) <- C8.readInt t
        , BS.null rest
        , Right _ <- checkValue v ->
            Right (n, v, fromIntegral i)
    _ -> Left $ "malformed line: " ++ show l

renderEntry :: Entry -> ByteString
renderEntry (Entry n v t) = C8.unwords [toRepresentation n, v, C8.pack (show t)]

-- | A name from the command line or the values file, evaluated here so
--   that an illegal one is an error of this IO.
toDomain :: ByteString -> IO Domain
toDomain s = do
    r <- E.try $ E.evaluate $ fromRepresentation s
    case r of
        Right d -> return d
        Left e -> E.throwIO $ userError $ "illegal name " ++ show s ++ ": " ++ show (e :: DNSError)

readEntries :: FilePath -> IO [Entry]
readEntries file = do
    exists <- doesFileExist file
    if not exists
        then return []
        else do
            ls <- filter (not . BS.null) . C8.lines <$> BS.readFile file
            mapM entry ls
  where
    entry l = case parseLine l of
        Left e -> E.throwIO $ userError $ file ++ ": " ++ e
        Right (n, v, t) -> do
            d <- toDomain n
            return $ Entry d v t

-- | Rewriting the file by rename, so that @run@ never reads half of it.
writeEntries :: FilePath -> [Entry] -> IO ()
writeEntries file es = do
    createDirectoryIfMissing True $ takeDirectory file
    let tmp = file ++ ".tmp"
    BS.writeFile tmp $ C8.unlines $ map renderEntry es
    renameFile tmp file

update :: Options -> (Int64 -> Domain -> ByteString -> [Entry] -> [Entry]) -> String -> String -> IO ()
update opts f n v0 = do
    v <- either failWith return $ checkValue $ C8.pack v0
    d <- toDomain $ C8.pack n
    now <- fromIntegral . fromEnum <$> epochTime
    es <- readEntries $ optFile opts
    writeEntries (optFile opts) $ f now d v es

----------------------------------------------------------------

data Zones = Zones
    { zsNS :: Domain
    , zsSerial :: Word32
    , zsZones :: NE.NonEmpty Domain
    }

ttl :: TTL
ttl = 60

-- | The records of a zone: its SOA, its NS and the TXT under it.
--
-- >>> let zs = Zones "ns.example." 1 ("_acme-challenge.example." NE.:| [])
-- >>> map (\r -> (rrname r, rrtype r)) $ zoneRRs zs "_acme-challenge.example." [Entry "_acme-challenge.example." "v1" 0, Entry "_acme-challenge.www.example." "v2" 0]
-- [("_acme-challenge.example.",SOA),("_acme-challenge.example.",NS),("_acme-challenge.example.",TXT)]
zoneRRs :: Zones -> Domain -> [Entry] -> [ResourceRecord]
zoneRRs zs zone es =
    rr zone SOA (rd_soa (zsNS zs) "nobody@invalid." (zsSerial zs) 3600 600 86400 ttl)
        : rr zone NS (rd_ns $ zsNS zs)
        : [rr (entName e) TXT (rd_txt $ Opaque.fromByteString $ entValue e) | e <- es, entName e `isSubDomainOf` zone]
  where
    rr n t d = ResourceRecord{rrname = n, rrtype = t, rrclass = IN, rrttl = ttl, rdata = d}

-- | The zone a question is for, or the first zone, whose database
--   answers REFUSED to a name outside it.
zoneFor :: Zones -> Domain -> Domain
zoneFor zs qn = maybe (NE.head $ zsZones zs) id $ find (qn `isSubDomainOf`) $ zsZones zs

answerFor :: FilePath -> Zones -> DNSMessage -> IO DNSMessage
answerFor file zs query = do
    r <- E.try (readEntries file)
    case r of
        Left e -> servfail $ show (e :: IOError)
        Right es -> do
            let zone = zoneFor zs $ qname $ question query
            d <- E.try $ makeDBforSecondary Unchecked zone $ zoneRRs zs zone es
            case d of
                Left e -> servfail $ show (e :: AuthException)
                Right db -> return $ getAnswer db query
  where
    servfail why = do
        logLine $ "SERVFAIL: " ++ why
        let reply = fromQuery query
        return reply{rcode = ServFail, flags = (flags reply){authAnswer = False}}

----------------------------------------------------------------

run :: Options -> String -> [String] -> IO ()
run opts ns zs0 = do
    nsd <- toDomain $ C8.pack ns
    zones <- mapM (toDomain . C8.pack) zs0
    serial <- fromIntegral . fromEnum <$> epochTime
    let zs = Zones nsd serial $ NE.fromList zones
        addrs = if null (optAddrs opts) then ["0.0.0.0", "::"] else optAddrs opts
        respond = respondTo (optFile opts) zs
    -- SIGTERM and SIGINT stop the servers, which end by themselves.
    stopping <- newTVarIO False
    let stop = readTVar stopping >>= check
        onStop = atomically $ writeTVar stopping True
    mapM_ (\sig -> installHandler sig (Catch onStop) Nothing) [sigTERM, sigINT]
    udps <- mapM (serverSocket Datagram $ optPort opts) addrs
    tcps <- mapM (serverSocket Stream $ optPort opts) addrs
    logLine $ "serving " ++ unwords zs0 ++ " on port " ++ optPort opts
    errs <- runAll onStop $ map (udpServer respond stop) udps ++ map (tcpServer respond stop) tcps
    mapM_ close (udps ++ tcps)
    case errs of
        [] -> logLine "stopped"
        _ -> failWith $ unlines $ map show errs

-- | Running the servers until all of them end.  One which fails stops
--   the others as SIGTERM does, and its exception is returned.
runAll :: IO () -> [IO ()] -> IO [E.SomeException]
runAll onStop servers = do
    running <- newTVarIO $ length servers
    errs <- newTVarIO []
    forM_ servers $ \server -> forkFinally server $ \r -> do
        case r of
            Left e -> atomically (modifyTVar' errs (e :)) >> onStop
            Right () -> return ()
        atomically $ modifyTVar' running (subtract 1)
    atomically $ readTVar running >>= check . (== 0)
    readTVarIO errs

-- | A socket of one family only, as clove opens them.
serverSocket :: SocketType -> String -> HostName -> IO Socket
serverSocket typ port addr = do
    ai <- NE.head <$> getAddrInfo (Just hints) (Just addr) (Just port)
    E.bracketOnError (openSocket ai) close $ \s -> do
        setSocketOption s ReuseAddr 1
        when (addrFamily ai == AF_INET6) $ setSocketOption s IPv6Only 1
        bind s $ addrAddress ai
        when (typ == Stream) $ listen s 32
        return s
  where
    hints =
        defaultHints
            { addrFlags = [AI_NUMERICHOST, AI_NUMERICSERV, AI_PASSIVE]
            , addrSocketType = typ
            }

-- | Encoded reply to an encoded query, or nothing to a message which
--   does not decode.
respondTo :: FilePath -> Zones -> SockAddr -> ByteString -> IO (Maybe ByteString)
respondTo file zs sa bs = case decode bs of
    Left e -> do
        logLine $ show sa ++ " undecodable: " ++ show e
        return Nothing
    Right query -> do
        reply <- answerFor file zs query
        let q = question query
        logLine $ show sa ++ " " ++ show (qname q) ++ " " ++ show (qtype q) ++ " " ++ show (rcode reply)
        r <- E.try $ E.evaluate $ encode reply
        case r of
            Right out -> return $ Just out
            Left e -> do
                logLine $ show sa ++ " unencodable: " ++ show (e :: DNSError)
                return Nothing

type Respond = SockAddr -> ByteString -> IO (Maybe ByteString)

udpServer :: Respond -> STM () -> Socket -> IO ()
udpServer respond stop s = loop
  where
    loop = do
        r <- NSB.recvFromWith s 2048 stop
        case r of
            Left () -> return ()
            Right (bs, sa) -> do
                mr <- respond sa bs
                mapM_ (send sa) mr
                loop
    send sa out = do
        e <- E.try $ NSB.sendTo s out sa
        case e of
            Left err -> logLine $ show sa ++ " " ++ show (err :: E.IOException)
            Right _ -> return ()

-- | Accepting until stopped, then waiting for the connections to end.
tcpServer :: Respond -> STM () -> Socket -> IO ()
tcpServer respond stop ls = do
    conns <- newTVarIO (0 :: Int)
    let loop = do
            r <- acceptWith ls stop
            case r of
                Left () -> return ()
                Right (s, sa) -> do
                    atomically $ modifyTVar' conns (+ 1)
                    _ <- forkFinally (tcpConn respond stop s sa) $ \e -> do
                        either (\err -> logLine $ show sa ++ " " ++ show err) return e
                        close s
                        atomically $ modifyTVar' conns (subtract 1)
                    loop
    loop
    atomically $ readTVar conns >>= check . (== 0)

-- | Queries on one connection, until the peer closes it, says nothing
--   for 'tcpIdle' or the server stops.
tcpConn :: Respond -> STM () -> Socket -> SockAddr -> IO ()
tcpConn respond stop s sa = do
    dl <- newDeadline tcpIdle
    let recvN n = go n []
          where
            go 0 acc = return $ Just $ BS.concat $ reverse acc
            go k acc = do
                r <- NSB.recvWith s k (expired dl <|> stop)
                case r of
                    Right bs | not (BS.null bs) -> go (k - BS.length bs) (bs : acc)
                    _ -> return Nothing
        loop = do
            mq <- recvN 2 >>= maybe (return Nothing) (recvN . decodeVCLength)
            case mq of
                Nothing -> return ()
                Just q -> do
                    tickle dl
                    mr <- respond sa q
                    case mr of
                        Nothing -> return ()
                        Just out -> do
                            w <- NSB.sendAllWith s (encodeVCLength (BS.length out) <> out) (expired dl)
                            case w of
                                Left () -> return ()
                                Right () -> tickle dl >> loop
    loop

tcpIdle :: Int
tcpIdle = 10 * 1000000

-- | When an idle connection is given up on, put off by 'tickle'.
data Deadline = Deadline (TVar (TVar Bool)) Int

newDeadline :: Int -> IO Deadline
newDeadline usecs = do
    late <- registerDelay usecs
    ref <- newTVarIO late
    return $ Deadline ref usecs

expired :: Deadline -> STM ()
expired (Deadline ref _) = readTVar ref >>= readTVar >>= check

tickle :: Deadline -> IO ()
tickle (Deadline ref usecs) = registerDelay usecs >>= atomically . writeTVar ref

logLine :: String -> IO ()
logLine = BS.hPut stderr . C8.pack . (++ "\n")
