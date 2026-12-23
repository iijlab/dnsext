{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoStrict #-}

module DNS.ZoneFile.Lexer where

-- ghc packages
import Control.Applicative
import Control.Monad
import qualified Data.ByteString.Lazy as LB

-- other packages
import Data.Word8

-- this package
import DNS.Parser hiding (Parser)
import qualified DNS.Parser as Poly
import DNS.ZoneFile.Types

type LBS = LB.ByteString
type W8 = Word8
type Parser a = Poly.Parser LBS a

byte_token :: Parser Word8
byte_token = token

{-# INLINEABLE byte #-}
byte :: MonadParser W8 s m => Word8 -> m Word8
byte = this

{-# INLINEABLE charByte #-}
charByte :: MonadParser W8 s m => Char -> m Word8
charByte c = satisfy "charByte" ((== c) . w8toChar)

{-# INLINEABLE string #-}
string :: MonadParser W8 s m => String -> m [Word8]
string = mapM charByte

---

-- RFC 1035 5.1 Format

-- $setup
-- >>> :seti -XOverloadedStrings
-- >>> :seti -XTypeApplications
-- >>> :seti -Wno-name-shadowing
-- >>> import Data.String (fromString)
-- >>> import Data.Either (isLeft, isRight)
-- >>> import Text.Printf (printf)
-- >>> runParser = Poly.runParser @LBS

isSpc :: Word8 -> Bool
isSpc = (||) <$> (== _tab) <*> (== _space)

isNewline :: Word8 -> Bool
isNewline = (||) <$> (== _cr) <*> (== _lf)

-- |
-- >>> runParser spc " abc"
-- Right ((),"abc")
-- >>> runParser spc "\tpqr"
-- Right ((),"pqr")
-- >>> isLeft $ runParser spc "abc"
-- True
{-# INLINEABLE spc #-}
spc :: MonadParser W8 s m => m ()
spc = void $ satisfy "tab or space" isSpc

{- FOURMOLU_DISABLE -}
-- |
-- >>> runParser lineComment "; example"
-- Right ((),"")
-- >>> isLeft $ runParser lineComment "abc; example"
-- True
{-# INLINEABLE lineComment #-}
lineComment :: MonadParser W8 s m => m ()
lineComment = void( byte _semicolon *> many not_nl )
  where not_nl = satisfy "not newline" $ not . isNewline

-- |
-- >>> runParser newline "\n"
-- Right ((),"")
-- >>> runParser newline "\r\n"
-- Right ((),"")
-- >>> runParser newline "\r"
-- Right ((),"")
{-# INLINEABLE newline #-}
newline :: MonadParser W8 s m => m ()
newline =
    void
    ( byte _cr *> byte _lf  <|>
      byte _cr              <|>
      byte _lf )

-- | not escaped, not quoted, byte
-- >>> runParser cstringbSimple "abc"
-- Right (97,"bc")
-- >>> charset = "-+:" ++ ['0'..'9'] ++ ['A'..'Z'] ++ ['a'..'z']
-- >>> all isRight $ map (runParser (cstringbSimple <* eof) . fromString . (:"")) charset
-- True
-- >>> isLeft $ runParser cstringbSimple "."
-- True
-- >>> all isLeft $ map (runParser (cstringbSimple <* eof) . fromString . (:"")) ".;()\\\" \n"
-- True
{-# INLINEABLE cstringbSimple #-}
cstringbSimple :: MonadParser W8 s m => m Word8
cstringbSimple = satisfy (notchars ++ " && not `space` && not `newline` && isPrint && isAscii") check
  where
    notchars = "not (" ++ foldr1 (\x y -> x ++ " || " ++ y) [['`', c, '`'] | c <- ".@;()\\\"" ] ++ ")"
    check c =
        c `notElem` [_period, _at, _semicolon, _parenleft, _parenright, _backslash, _quotedbl] &&
        not (isSpc c) &&
        not (isNewline c) && isPrint c && isAscii c
{- FOURMOLU_ENABLE -}

{-# INLINEABLE backslash #-}
backslash :: MonadParser W8 s m => m ()
backslash = void $ byte _backslash

{- FOURMOLU_DISABLE -}
-- | backslash escaped byte
-- >>> runParser cstringbEscaped "\\abc"
-- Right (97,"bc")
-- >>> charset = " \t.\\\"" ++ "-+:" ++ ['A'..'Z'] ++ ['a'..'z']
-- >>> escaped c = fromString $ '\\':c:""
-- >>> all isRight $ map (runParser (cstringbEscaped <* eof) . escaped) charset
-- True
-- >>> isLeft $ runParser cstringbEscaped "\\\n"
-- True
{-# INLINEABLE cstringbEscaped #-}
cstringbEscaped :: MonadParser W8 s m => m Word8
cstringbEscaped = backslash *> satisfy "not isDigit && not `newline` && isPrint && isAscii || tab" check
  where check c = not (isDigit c) && not (isNewline c) && isPrint c && isAscii c || c == _tab

-- | byte written as @\\DDD@, three decimal digits (RFC 1035 Sec 5.1)
-- >>> runParser cstringbDDD "\\127"
-- Right (127,"")
-- >>> runParser cstringbDDD "\\255"
-- Right (255,"")
-- >>> escapedDDD i = fromString $ '\\' : printf "%03d" i
-- >>> dddProp i = runParser cstringbDDD (escapedDDD i) == Right (i, "")
-- >>> all dddProp [0..255]
-- True
-- >>> isLeft $ runParser cstringbDDD "\\256"
-- True
{-# INLINEABLE cstringbDDD #-}
cstringbDDD :: MonadParser W8 s m => m Word8
cstringbDDD = backslash *> (replicateM 3 digit >>= getDDD)
  where
    digit = satisfy "isDigit" isDigit
    getDDD ws
        | v > 255    = raise "DDD: greater than 255"
        | otherwise  = pure $ fromIntegral v
      where v = foldl (\a w -> a * 10 + fromIntegral (w - _0)) (0 :: Int) ws
-- |
-- >>> runParser cstringByte "zyx"
-- Right (122,"yx")
-- >>> runParser cstringByte "\\\t"
-- Right (9,"")
-- >>> runParser cstringByte "\\200"
-- Right (200,"")
{-# INLINEABLE cstringByte #-}
cstringByte :: MonadParser W8 s m => m Word8
cstringByte =
    cstringbSimple    <|>
    cstringbDDD       <|>
    cstringbEscaped

{-# INLINEABLE quote #-}
quote :: MonadParser W8 s m => m ()
quote = void $ byte _quotedbl

{-# INLINEABLE quotedByte #-}
quotedByte :: MonadParser W8 s m => m Word8
quotedByte =
    cstringByte  <|>
    satisfy "not (`\\` || `\"`) && not newline && isPrint || tab" check
  where
    check c =
        c `notElem` [_backslash, _quotedbl] &&
        not (isNewline c) && isPrint c && isAscii c
        || c == _tab
{- FOURMOLU_ENABLE -}

{-# INLINEABLE directive #-}
directive :: MonadParser W8 s m => m Directive
directive = D_Origin <$ string "$ORIGIN" <|> D_TTL <$ string "$TTL"

{- FOURMOLU_DISABLE -}
-- |
--
-- >>> runParser lex_cstring "abc"
-- Right ("abc","")
-- >>> runParser lex_cstring "\"y.z\""
-- Right ("y.z","")
{-# INLINEABLE lex_cstring #-}
lex_cstring :: MonadParser W8 s m => m CString
lex_cstring =
    cstringW8 <$>
    ( some cstringByte                  <|>
      quote *> many quotedByte <* quote )
{- FOURMOLU_ENABLE -}

{-# INLINEABLE comment #-}
comment :: MonadParser W8 s m => m ()
comment = void (many spc *> lineComment *> optional newline)

{- FOURMOLU_DISABLE -}
-- | The @\\#@ of RFC 3597.
--
-- >>> runParser ehash "\\# 4 0a0b0c0d"
-- Right (()," 4 0a0b0c0d")
-- >>> isLeft $ runParser ehash "\\#1"
-- True
-- >>> isLeft $ runParser ehash "#"
-- True
{-# INLINEABLE ehash #-}
ehash :: MonadParser W8 s m => m ()
ehash = do
    _ <- string "\\#"
    m <- optional (lookAhead cstringByte)
    maybe (pure ()) (const $ raise "ehash: more of a character-string after \\#") m

{-# INLINEABLE lexerToken #-}
lexerToken :: MonadParser W8 s m => m Token
lexerToken =
    Directive <$> directive     <|>
    At <$ byte _at              <|>
    LParen <$ byte _parenleft   <|>
    RParen <$ byte _parenright  <|>
    Blank <$ some spc           <|>
    Dot <$ byte _period         <|>
    EHash <$ ehash              <|>
    CS <$> lex_cstring          <|>
    Comment <$ comment
{- FOURMOLU_ENABLE -}

-- |
-- >>> lexLine "example.com. 7200 IN A 203.0.113.3  ; example record"
-- Right [CS "example",Dot,CS "com",Dot,Blank,CS "7200",Blank,CS "IN",Blank,CS "A",Blank,CS "203",Dot,CS "0",Dot,CS "113",Dot,CS "3",Blank,Comment]
lexLine :: LB.ByteString -> Either String [Token]
lexLine = lexLineAt 1

-- | The same, told which line of the file this is, so that what it has
--   to say about a line names the right one.
lexLineAt :: Int -> LB.ByteString -> Either String [Token]
lexLineAt lin = (fst <$>) . runParserAt (lin, 0) (many lexerToken <* eof)
