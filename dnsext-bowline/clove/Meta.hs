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
    denialOf,
    weighted,
    answerFromMeta,
) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BL

import DNS.Auth.Algorithm (getAnswer)
import DNS.Auth.DB (DB)
import DNS.SEC (RD_RRSIG (..), pattern NSEC, pattern NSEC3, pattern RRSIG)
import DNS.Types
import DNS.Types.Decode (decodeResourceRecord)
import DNS.Types.Encode (encodeResourceRecord)
import qualified DNS.Types.Opaque as Opaque

-- $setup
-- >>> :seti -XOverloadedStrings
-- >>> let a i = ResourceRecord "www.example." A IN 60 (rd_a i)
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
    }
    deriving (Eq, Show)

-- | Private use types (RFC 6895 Sec 3.1).
typeSite, typeDenial, typeProbe :: TYPE
typeSite = toTYPE 65280
typeDenial = toTYPE 65281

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
-- >>> let m = Meta (Serial 7) [MetaSite "" "www.example." "tokyo1" 3 [a "192.0.2.1"]] [MetaDenial "jp" "www.example." []]
-- >>> readMeta (metaRecords "example." soa m) == Right m
-- True
metaRecords :: Domain -> ResourceRecord -> Meta -> [ResourceRecord]
metaRecords zone soarr Meta{..} =
    soarr{rrname = name}
        : [ rr typeSite $ str msRegion <> dom msTarget <> str msSite <> B.word8 (fromIntegral msWeight) <> rrs msRRs | MetaSite{..} <- metaSites
          ]
        ++ [rr typeDenial $ str mdRegion <> dom mdTarget <> rrs mdRRs | MetaDenial{..} <- metaDenials]
  where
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
        Right $ Meta (soa_serial soa) sites denials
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
