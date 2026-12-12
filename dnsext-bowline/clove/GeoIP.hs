{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The networks of countries, read from a MaxMind DB file (MMDB) such
--   as DB-IP IP to Country Lite (design/GSLB.md).
module GeoIP (
    countryRanges,
) where

import Data.Bits
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import Data.IP
import qualified Data.Map.Strict as M
import Data.Word (Word8)

-- | What is read of a value of the data section.
data Value
    = VMap [(BS.ByteString, Value)]
    | VString BS.ByteString
    | VUInt Integer
    | VOther
    deriving (Show)

-- | The networks whose country is one of those given, with the
--   country, from the contents of an MMDB file.
countryRanges
    :: [String]
    -> BS.ByteString
    -> Either String ([(AddrRange IPv4, String)], [(AddrRange IPv6, String)])
countryRanges wanted db = do
    metaStart <- maybe (Left "no metadata") Right $ lastIndex marker db
    (meta, _) <- decodeValue db metaStart metaStart
    nodeCount <- uint "node_count" meta
    recordSize <- uint "record_size" meta
    ipVersion <- uint "ip_version" meta :: Either String Int
    let treeSize = nodeCount * recordSize `div` 4
        dataStart = treeSize + 16
        record n b = case recordSize of
            24 -> be (n * 6 + b * 3) 3
            28 -> do
                mid <- byte db (n * 7 + 3)
                low <- be (n * 7 + b * 4) 3
                pure $ (fromIntegral (if b == 0 then mid `shiftR` 4 else mid .&. 0x0f) `shiftL` 24) .|. low
            32 -> be (n * 8 + b * 4) 4
            _ -> Left $ "record_size: " ++ show recordSize
        -- The leaves under a node: the bits of the network, its length
        -- and where its data is.
        walk skip limit node bits depth
            | node == skip = Right []
            | otherwise = (++) <$> go 0 <*> go 1
          where
            go b = do
                v <- record node b
                let bits' = bits * 2 + fromIntegral b
                    depth' = depth + 1
                if
                    | v < nodeCount && depth' < limit -> walk skip limit v bits' depth'
                    | v > nodeCount -> Right [(bits', depth', v - nodeCount - 16)]
                    | otherwise -> Right []
        -- IPv4 is ::/96 of an IPv6 tree, where it may be aliased too.
        v4start
            | ipVersion == 4 = Right 0
            | otherwise = descend (96 :: Int) 0
        descend 0 n = Right n
        descend k n = do
            v <- record n 0
            if v < nodeCount then descend (k - 1) v else Right (-1)
    start4 <- v4start
    leaves4 <- if start4 < 0 then Right [] else walk (-1) 32 start4 0 0
    leaves6 <- if ipVersion == 4 then Right [] else walk start4 128 0 0 0
    let pointers = M.keys $ M.fromList [(p, ()) | (_, _, p) <- leaves4 ++ leaves6]
    countries <- M.fromList <$> mapM (\p -> (,) p <$> (country . fst =<< decodeValue db dataStart (dataStart + p))) pointers
    let keep leaves mk =
            [ (mk bits depth, c)
            | (bits, depth, p) <- leaves
            , Just c <- [M.lookup p countries]
            , c `elem` wanted
            ]
    pure (keep leaves4 range4, keep leaves6 range6)
  where
    marker = "\xab\xcd\xefMaxMind.com"
    be off n = foldl (\a w -> a `shiftL` 8 .|. fromIntegral w) 0 <$> mapM (byte db) [off .. off + n - 1]
    uint k meta = case lookupKey k meta of
        Just (VUInt n) -> Right $ fromIntegral n
        _ -> Left $ "metadata: no " ++ C8.unpack k
    country v = Right $ case lookupKey "country" v >>= lookupKey "iso_code" of
        Just (VString s) -> C8.unpack s
        _ -> ""
    range4 bits depth = makeAddrRange (toIPv4 $ octets 4 $ bits `shiftL` (32 - depth)) depth
    range6 bits depth = makeAddrRange (toIPv6b $ octets 16 $ bits `shiftL` (128 - depth)) depth
    octets :: Int -> Integer -> [Int]
    octets n x = [fromIntegral $ (x `shiftR` (8 * i)) .&. 0xff | i <- [n - 1, n - 2 .. 0]]

lookupKey :: BS.ByteString -> Value -> Maybe Value
lookupKey k (VMap kvs) = lookup k kvs
lookupKey _ _ = Nothing

-- | Where the metadata begins, just after the last marker.
lastIndex :: BS.ByteString -> BS.ByteString -> Maybe Int
lastIndex pat bs = go Nothing 0
  where
    go found from = case BS.breakSubstring pat (BS.drop from bs) of
        (before, rest)
            | BS.null rest -> (+ BS.length pat) <$> found
            | otherwise -> let i = from + BS.length before in go (Just i) (i + 1)

byte :: BS.ByteString -> Int -> Either String Word8
byte bs i
    | i >= 0 && i < BS.length bs = Right $ BS.index bs i
    | otherwise = Left "truncated"

-- | A value of the data section at an offset, and the offset after it.
--   Pointers count from the start of the section given.
decodeValue :: BS.ByteString -> Int -> Int -> Either String (Value, Int)
decodeValue bs section off0 = do
    ctrl <- byte bs off0
    (typ, off1) <-
        if ctrl `shiftR` 5 == 0
            then (\e -> (7 + fromIntegral e, off0 + 2)) <$> byte bs (off0 + 1)
            else Right (fromIntegral (ctrl `shiftR` 5) :: Int, off0 + 1)
    if typ == 1
        then do
            let ss = fromIntegral (ctrl `shiftR` 3) .&. 3 :: Int
                vvv = fromIntegral ctrl .&. 7 :: Int
            p <- case ss of
                0 -> (\x -> vvv `shiftL` 8 .|. x) <$> be off1 1
                1 -> (\x -> (vvv `shiftL` 16 .|. x) + 2048) <$> be off1 2
                2 -> (\x -> (vvv `shiftL` 24 .|. x) + 526336) <$> be off1 3
                _ -> be off1 4
            (v, _) <- decodeValue bs section (section + p)
            pure (v, off1 + ss + 1)
        else do
            (size, off2) <- case fromIntegral ctrl .&. 31 :: Int of
                29 -> (\x -> (29 + x, off1 + 1)) <$> be off1 1
                30 -> (\x -> (285 + x, off1 + 2)) <$> be off1 2
                31 -> (\x -> (65821 + x, off1 + 3)) <$> be off1 3
                s -> Right (s, off1)
            case typ of
                2 -> Right (VString $ BS.take size $ BS.drop off2 bs, off2 + size)
                3 -> Right (VOther, off2 + 8)
                4 -> Right (VOther, off2 + size)
                7 -> do
                    (kvs, off3) <- pairs size off2
                    Right (VMap kvs, off3)
                11 -> do
                    (_, off3) <- values size off2
                    Right (VOther, off3)
                14 -> Right (VOther, off2)
                15 -> Right (VOther, off2 + 4)
                _
                    | typ `elem` [5, 6, 8, 9, 10] -> (\x -> (VUInt $ fromIntegral x, off2 + size)) <$> be off2 size
                    | otherwise -> Right (VOther, off2)
  where
    be off n = foldl (\a w -> a `shiftL` 8 .|. fromIntegral w) (0 :: Int) <$> mapM (byte bs) [off .. off + n - 1]
    pairs :: Int -> Int -> Either String ([(BS.ByteString, Value)], Int)
    pairs 0 off = Right ([], off)
    pairs n off = do
        (k, off') <- decodeValue bs section off
        (v, off'') <- decodeValue bs section off'
        (rest, end) <- pairs (n - 1) off''
        key <- case k of
            VString s -> Right s
            _ -> Left "a map key which is not a string"
        Right ((key, v) : rest, end)
    values :: Int -> Int -> Either String ([Value], Int)
    values 0 off = Right ([], off)
    values n off = do
        (v, off') <- decodeValue bs section off
        (rest, end) <- values (n - 1) off'
        Right (v : rest, end)
