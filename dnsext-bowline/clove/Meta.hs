{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}

-- | The meta zone @_gslb.X@ which carries to a clove secondary what it
--   chooses the answers for the targets of the zone X from, with
--   @transfer: clove-axfr@ (design/GSLB.md).
module Meta (
    Meta (..),
    MetaSite (..),
    MetaDenial (..),
    metaName,
    metaOf,
    metaRecords,
    readMeta,
    regionOf,
    denialOf,
    weighted,
    answerFromMeta,
    answerWithMeta,
) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL
import Data.IP
import qualified Data.IP.RouteTable as T
import Data.Maybe (fromMaybe)

import DNS.Auth.Algorithm (getAnswer)
import DNS.Auth.DB (DB)
import DNS.SEC (RD_RRSIG (..), pattern NSEC, pattern NSEC3, pattern RRSIG)
import DNS.Types
import DNS.Types.Decode (decodeResourceRecord)
import DNS.Types.Encode (encodeResourceRecord)
import qualified DNS.Types.Opaque as Opaque

import Net (unmap)

-- $setup
-- >>> :seti -XOverloadedStrings
-- >>> let a i = ResourceRecord "www.example." A IN 60 (rd_a i)
-- >>> import qualified Data.IP.RouteTable as T
-- >>> let soa = ResourceRecord "example." SOA IN 60 (rd_soa "ns.example." "hostmaster.example." 7 3600 600 86400 60)

-- | A signed RRset of one site, with the RRSIG over it.
data MetaSite = MetaSite
    { msRegion :: String
    -- ^ Empty for the default region
    , msTarget :: Domain
    , msSite :: String
    , msWeight :: Int
    , msRRs :: [ResourceRecord]
    }
    deriving (Eq, Show)

-- | The signed NSEC or NSEC3 which says what types a target has in a
--   region, with the RRSIG over it.
data MetaDenial = MetaDenial
    { mdRegion :: String
    , mdTarget :: Domain
    , mdRRs :: [ResourceRecord]
    }
    deriving (Eq, Show)

data Meta = Meta
    { metaSerial :: Serial
    -- ^ The serial of the zone this goes with
    , metaSites :: [MetaSite]
    , metaDenials :: [MetaDenial]
    , metaRanges4 :: T.IPRTable IPv4 String
    -- ^ The region of each network
    , metaRanges6 :: T.IPRTable IPv6 String
    , metaECS :: Bool
    -- ^ Whether the region is that of the client subnet (RFC 7871)
    }
    deriving (Eq, Show)

-- | Private use types (RFC 6895 Sec 3.1).
typeSite, typeDenial, typeRange, typeECS, typeProbe :: TYPE
typeSite = toTYPE 65280
typeDenial = toTYPE 65281
typeRange = toTYPE 65282
typeECS = toTYPE 65283

-- | A type no zone has, asked to have the zone say what it has.
typeProbe = toTYPE 65534

-- | The name of the meta zone of a zone, fixed by rule.
--
-- >>> metaName "example."
-- "_gslb.example."
-- >>> metaName "."
-- "_gslb."
metaName :: Domain -> Domain
metaName zone = case toRepresentation zone of
    "." -> "_gslb."
    z -> fromRepresentation $ "_gslb." ++ z

-- | The zone a meta zone belongs to.
--
-- >>> metaOf "_gslb.example."
-- Just "example."
-- >>> metaOf "www.example."
-- Nothing
metaOf :: Domain -> Maybe Domain
metaOf dom = case toRepresentation dom of
    '_' : 'g' : 's' : 'l' : 'b' : '.' : rest -> Just $ fromRepresentation $ if null rest then "." else rest
    _ -> Nothing

----------------------------------------------------------------

-- | The meta zone, its SOA first, with the serial of the zone.
--
-- >>> let m = Meta (Serial 7) [MetaSite "" "www.example." "tokyo1" 3 [a "192.0.2.1"]] [MetaDenial "jp" "www.example." []] (T.fromList [("192.0.2.0/24", "jp")]) (T.fromList [("2001:db8::/32", "jp")]) True
-- >>> readMeta (metaRecords "example." soa m) == Right m
-- True
metaRecords :: Domain -> ResourceRecord -> Meta -> [ResourceRecord]
metaRecords zone soarr Meta{..} =
    soarr{rrname = name}
        : [ rr typeSite $ str msRegion <> dom msTarget <> str msSite <> B.word8 (fromIntegral msWeight) <> rrs msRRs | MetaSite{..} <- metaSites
          ]
        ++ [rr typeDenial $ str mdRegion <> dom mdTarget <> rrs mdRRs | MetaDenial{..} <- metaDenials]
        ++ [rr typeRange $ str r <> B.word8 4 <> B.word8 (fromIntegral $ mlen n) <> bytes (fromIPv4 $ addr n) | (n, r) <- T.toList metaRanges4]
        ++ [ rr typeRange $ str r <> B.word8 6 <> B.word8 (fromIntegral $ mlen n) <> bytes (fromIPv6b $ addr n) | (n, r) <- T.toList metaRanges6
           ]
        ++ [rr typeECS mempty | metaECS]
  where
    bytes = mconcat . map (B.word8 . fromIntegral)
    name = metaName zone
    rr typ b = ResourceRecord name typ IN 0 $ rd_unknown typ $ Opaque.fromByteString $ BL.toStrict $ B.toLazyByteString b
    str s = let bs = C8.pack s in B.word8 (fromIntegral $ BS.length bs) <> B.byteString bs
    dom = str . toRepresentation
    rrs xs = mconcat [B.word16BE (fromIntegral $ BS.length bs) <> B.byteString bs | bs <- map encodeResourceRecord xs]

-- | What a transfer of the meta zone holds, its SOA first.
readMeta :: [ResourceRecord] -> Either String Meta
readMeta [] = Left "no SOA"
readMeta (soarr : rest) = case fromRData $ rdata soarr of
    Nothing -> Left "no SOA"
    Just soa -> do
        sites <- mapM site [o | r <- rest, rrtype r == typeSite, Just o <- [opaque r]]
        denials <- mapM denial [o | r <- rest, rrtype r == typeDenial, Just o <- [opaque r]]
        ranges <- mapM range [o | r <- rest, rrtype r == typeRange, Just o <- [opaque r]]
        Right $
            Meta
                (soa_serial soa)
                sites
                denials
                (T.fromList [x | Left x <- ranges])
                (T.fromList [x | Right x <- ranges])
                (any ((== typeECS) . rrtype) rest)
  where
    opaque r = (\(RD_Unknown _ o) -> Opaque.toByteString o) <$> fromRData (rdata r)
    site bs0 = do
        (region, bs1) <- str bs0
        (target, bs2) <- str bs1
        (name, bs3) <- str bs2
        (w, bs4) <- maybe (Left "short") Right $ BS.uncons bs3
        xs <- rrs bs4
        Right $ MetaSite region (fromRepresentation target) name (fromIntegral w) xs
    denial bs0 = do
        (region, bs1) <- str bs0
        (target, bs2) <- str bs1
        xs <- rrs bs2
        Right $ MetaDenial region (fromRepresentation target) xs
    range bs0 = do
        (region, bs1) <- str bs0
        case BS.unpack bs1 of
            4 : len : ws | length ws == 4 -> Right $ Left (makeAddrRange (toIPv4 $ map fromIntegral ws) (fromIntegral len), region)
            6 : len : ws | length ws == 16 -> Right $ Right (makeAddrRange (toIPv6b $ map fromIntegral ws) (fromIntegral len), region)
            _ -> Left "a broken range"
    str bs = case BS.uncons bs of
        Just (n, r) | BS.length r >= fromIntegral n -> Right (C8.unpack $ BS.take (fromIntegral n) r, BS.drop (fromIntegral n) r)
        _ -> Left "short"
    rrs bs
        | BS.null bs = Right []
        | BS.length bs < 2 = Left "short"
        | otherwise = do
            let n = fromIntegral (BS.index bs 0) * 256 + fromIntegral (BS.index bs 1)
                (this, more) = BS.splitAt n $ BS.drop 2 bs
            x <- either (Left . show) Right $ decodeResourceRecord this
            (x :) <$> rrs more

----------------------------------------------------------------

-- | The region of a client, empty for the default one.
--
-- >>> let m = Meta (Serial 7) [] [] (T.fromList [("192.0.2.0/24", "jp")]) T.empty False
-- >>> map (regionOf m) ["192.0.2.1", "198.51.100.1", "::ffff:192.0.2.1", "2001:db8::1"]
-- ["jp","","jp",""]
regionOf :: Meta -> IP -> String
regionOf meta ip = case unmap ip of
    IPv4 a -> fromMaybe "" $ T.lookup (makeAddrRange a 32) $ metaRanges4 meta
    IPv6 a -> fromMaybe "" $ T.lookup (makeAddrRange a 128) $ metaRanges6 meta

-- | The signed NSEC or NSEC3 which a zone gives for a type the name
--   does not have, which lists the types it has.
denialOf :: DB -> Domain -> [ResourceRecord]
denialOf db name = filter isDenial $ authority $ getAnswer db probe
  where
    probe =
        defaultQuery
            { question = Question name typeProbe IN
            , ednsHeader = EDNSheader defaultEDNS{ednsDnssecOk = True}
            }

isDenial :: ResourceRecord -> Bool
isDenial r = rrtype r `elem` [NSEC, NSEC3] || covers
  where
    covers = case fromRData (rdata r) of
        Just sig -> rrsig_type sig `elem` [NSEC, NSEC3]
        Nothing -> False

-- | The one picked by a number from 0 up to the sum of the weights.
--
-- >>> [weighted [("tokyo1" :: String, 3), ("tokyo2", 1)] n | n <- [0 .. 3]]
-- [Just "tokyo1",Just "tokyo1",Just "tokyo1",Just "tokyo2"]
weighted :: [(a, Int)] -> Int -> Maybe a
weighted [] _ = Nothing
weighted [(x, _)] _ = Just x
weighted ((x, w) : xs) n
    | n < w = Just x
    | otherwise = weighted xs (n - w)

-- | The answer from the meta zone to a query from a client, with the
--   client subnet where the meta zone says to (RFC 7871).  The
--   function is given how to draw a number below a sum of weights.
--   'Nothing' when the zone answers the query by itself.
answerWithMeta :: Meta -> Maybe IP -> DB -> DNSMessage -> (Int -> IO Int) -> IO (Maybe DNSMessage)
answerWithMeta meta client db query draw
    | not (metaECS meta) = answerFromMeta meta byClient db query draw
    | otherwise = case subnets of
        [] -> answerFromMeta meta byClient db query draw
        OD_ClientSubnet src _ ip : _ -> do
            -- RFC 7871 Sec 7.2.1: SOURCE PREFIX-LENGTH 0 says nothing
            -- of the client.
            let region = if src > 0 then regionOf meta ip else byClient
            m <- answerFromMeta meta region db query draw
            pure $ Just $ case m of
                Just r | not (null $ answer r) -> scoped src ip src r
                -- RFC 7871 Sec 7.4: a negative answer is for everybody.
                Just r -> scoped src ip 0 r
                Nothing -> scoped src ip 0 $ getAnswer db query
        -- RFC 7871 Sec 6 and Sec 7.2.1
        _ -> pure $ Just (getAnswer db query){answer = [], authority = [], additional = [], rcode = FormatErr}
  where
    byClient = maybe "" (regionOf meta) client
    subnets = case ednsHeader query of
        EDNSheader e -> [o | od <- ednsOptions e, Just o <- [fromOData od]]
        _ -> []
    -- RFC 7871 Sec 7.2.1: FAMILY, SOURCE PREFIX-LENGTH and ADDRESS as asked.
    scoped src ip scope r = case ednsHeader r of
        EDNSheader e -> r{ednsHeader = EDNSheader e{ednsOptions = [toOData $ OD_ClientSubnet src scope ip]}}
        _ -> r

-- | The answer to a query for the A or AAAA of a target, from the meta
--   zone, in a region.  The function is given how to draw a number
--   below a sum of weights.  'Nothing' when the meta zone has nothing
--   to say about the name, which is then answered from the zone.
answerFromMeta :: Meta -> String -> DB -> DNSMessage -> (Int -> IO Int) -> IO (Maybe DNSMessage)
answerFromMeta meta region db query draw
    | qtype q `notElem` [A, AAAA] = pure Nothing
    | not known = pure Nothing
    | null sites = pure $ Just denied
    | otherwise = do
        n <- draw $ sum $ map msWeight sites
        pure $ Just $ case weighted [(s, msWeight s) | s <- sites] n of
            Just chosen -> (getAnswer db query){answer = signedOnly $ msRRs chosen}
            Nothing -> denied
  where
    q = question query
    target = qname q
    inRegion = [s | s <- metaSites meta, msRegion s == region, msTarget s == target]
    known = not (null inRegion) || any (\d -> mdRegion d == region && mdTarget d == target) (metaDenials meta)
    sites = [s | s <- inRegion, any ((== qtype q) . rrtype) $ msRRs s]
    -- NODATA: what the zone says of a type no name has, with the
    -- denial of the region in place of the zone's.
    denied =
        let probe = getAnswer db query{question = q{qtype = typeProbe}}
            own = concat [mdRRs d | d <- metaDenials meta, mdRegion d == region, mdTarget d == target]
            others = filter (not . isDenial) $ authority probe
         in probe{question = q, answer = [], authority = others ++ signedOnly own}
    dnssecOK = case ednsHeader query of
        EDNSheader e -> ednsDnssecOk e
        _ -> False
    signedOnly = if dnssecOK then id else filter ((/= RRSIG) . rrtype)
