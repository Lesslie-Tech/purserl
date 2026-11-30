{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A small JSON library: a value type, an encoder and a parser, with just enough class machinery for the compiler's
-- JSON errors, the module graph and the IDE protocol. Object keys are kept sorted.
module Language.PureScript.Json
  ( Value(..)
  , Object
  , Pair
  , Parser
  , ToJSON(..)
  , FromJSON(..)
  , object
  , (.=)
  , (.:)
  , (.:?)
  , (.!=)
  , withObject
  , withText
  , encode
  , encodeText
  , decodeText
  , eitherDecodeStrict
  ) where

import Prelude

import Control.Applicative (Alternative(..))
import Control.Monad (MonadPlus)
import Control.Monad.Fail qualified as Fail
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, isDigit, isHexDigit, isSpace, ord, digitToInt)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NEL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Builder qualified as TB
import Data.Text.Lazy.Encoding qualified as TLE
import Numeric (showHex)
import Text.Read (readMaybe)

data Value
  = Null
  | Bool Bool
  | Number Double
  | String Text
  | Array [Value]
  | Object Object
  deriving (Show, Eq)

type Object = Map Text Value

type Pair = (Text, Value)

-- | The result of reading a value, which fails with a message.
newtype Parser a = Parser { runParser :: Either String a }

instance Functor Parser where
  fmap f (Parser a) = Parser (fmap f a)

instance Applicative Parser where
  pure = Parser . Right
  Parser f <*> Parser a = Parser (f <*> a)

instance Monad Parser where
  Parser a >>= f = Parser (a >>= runParser . f)

instance Fail.MonadFail Parser where
  fail = Parser . Left

instance Alternative Parser where
  empty = Fail.fail "empty"
  Parser a <|> b = either (const b) (Parser . Right) a

instance MonadPlus Parser

class ToJSON a where
  toJSON :: a -> Value
  -- | How a list of this type is written, which lets strings be written as strings.
  toJSONList :: [a] -> Value
  toJSONList = Array . map toJSON

class FromJSON a where
  parseJSON :: Value -> Parser a
  parseJSONList :: Value -> Parser [a]
  parseJSONList = \case
    Array vs -> traverse parseJSON vs
    v -> typeMismatch "array" v

instance ToJSON Value where
  toJSON = id

instance FromJSON Value where
  parseJSON = pure

instance ToJSON Text where
  toJSON = String

instance FromJSON Text where
  parseJSON = withText "string" pure

instance ToJSON Bool where
  toJSON = Bool

instance FromJSON Bool where
  parseJSON = \case
    Bool b -> pure b
    v -> typeMismatch "boolean" v

instance ToJSON Int where
  toJSON = Number . fromIntegral

instance FromJSON Int where
  parseJSON = \case
    Number n | n == fromIntegral (truncate n :: Int) -> pure (truncate n)
    v -> typeMismatch "integer" v

instance ToJSON a => ToJSON (Maybe a) where
  toJSON = maybe Null toJSON

instance FromJSON a => FromJSON (Maybe a) where
  parseJSON = \case
    Null -> pure Nothing
    v -> Just <$> parseJSON v

instance ToJSON a => ToJSON [a] where
  toJSON = toJSONList

instance FromJSON a => FromJSON [a] where
  parseJSON = parseJSONList

instance ToJSON Char where
  toJSON = String . T.singleton
  toJSONList = String . T.pack

instance FromJSON Char where
  parseJSON = withText "character" $ \t -> case T.unpack t of
    [c] -> pure c
    _ -> Fail.fail "expected a single character"
  parseJSONList = withText "string" (pure . T.unpack)

instance ToJSON a => ToJSON (NonEmpty a) where
  toJSON = toJSON . NEL.toList

instance ToJSON a => ToJSON (Map Text a) where
  toJSON = Object . fmap toJSON

instance FromJSON a => FromJSON (Map Text a) where
  parseJSON = withObject "object" (traverse parseJSON)

typeMismatch :: String -> Value -> Parser a
typeMismatch expected actual = Fail.fail ("expected " <> expected <> ", but got " <> describe actual)
  where
  describe = \case
    Null -> "null"
    Bool _ -> "a boolean"
    Number _ -> "a number"
    String _ -> "a string"
    Array _ -> "an array"
    Object _ -> "an object"

object :: [Pair] -> Value
object = Object . Map.fromList

infixr 8 .=
(.=) :: ToJSON v => Text -> v -> Pair
k .= v = (k, toJSON v)

infixl 9 .:, .:?
-- | Reads a field that must be present.
(.:) :: FromJSON a => Object -> Text -> Parser a
o .: k = case Map.lookup k o of
  Just v -> parseJSON v
  Nothing -> Fail.fail ("key " <> show k <> " not found")

-- | Reads a field that may be absent or null.
(.:?) :: FromJSON a => Object -> Text -> Parser (Maybe a)
o .:? k = case Map.lookup k o of
  Just v -> parseJSON v
  Nothing -> pure Nothing

infixl 5 .!=
(.!=) :: Parser (Maybe a) -> a -> Parser a
p .!= def = fromMaybe def <$> p

withObject :: String -> (Object -> Parser a) -> Value -> Parser a
withObject name f = \case
  Object o -> f o
  v -> typeMismatch ("object for " <> name) v

withText :: String -> (Text -> Parser a) -> Value -> Parser a
withText name f = \case
  String t -> f t
  v -> typeMismatch ("string for " <> name) v

-- Encoding

-- | Encodes as UTF-8.
encode :: ToJSON a => a -> BL.ByteString
encode = TLE.encodeUtf8 . TB.toLazyText . encodeValue . toJSON

encodeText :: ToJSON a => a -> Text
encodeText = TL.toStrict . TB.toLazyText . encodeValue . toJSON

encodeValue :: Value -> TB.Builder
encodeValue = \case
  Null -> "null"
  Bool True -> "true"
  Bool False -> "false"
  Number n
    | n == fromIntegral (truncate n :: Integer) -> TB.fromString (show (truncate n :: Integer))
    | otherwise -> TB.fromString (show n)
  String t -> encodeString t
  Array vs -> "[" <> commaSeparated (map encodeValue vs) <> "]"
  Object o -> "{" <> commaSeparated [encodeString k <> ":" <> encodeValue v | (k, v) <- Map.toAscList o] <> "}"

commaSeparated :: [TB.Builder] -> TB.Builder
commaSeparated = mconcat . zipWith (\i b -> if i == (0 :: Int) then b else "," <> b) [0 ..]

encodeString :: Text -> TB.Builder
encodeString t = "\"" <> T.foldr (\c rest -> escape c <> rest) mempty t <> "\""
  where
  escape = \case
    '"' -> "\\\""
    '\\' -> "\\\\"
    '\n' -> "\\n"
    '\r' -> "\\r"
    '\t' -> "\\t"
    c | ord c < 0x20 -> "\\u" <> TB.fromString (replicate (4 - length (hex c)) '0' <> hex c)
      | otherwise -> TB.singleton c
  hex c = showHex (ord c) ""

-- Decoding

decodeText :: FromJSON a => Text -> Either String a
decodeText t = parseDocument t >>= runParser . parseJSON

-- | Decodes from UTF-8.
eitherDecodeStrict :: FromJSON a => BS.ByteString -> Either String a
eitherDecodeStrict = decodeText . TE.decodeUtf8With lenientDecode

type Scan a = Text -> Either String (a, Text)

parseDocument :: Text -> Either String Value
parseDocument t = do
  (v, rest) <- parseValue t
  if T.null (T.dropWhile isSpace rest) then Right v else Left "unexpected content after the JSON value"

parseValue :: Scan Value
parseValue input = case T.uncons (T.dropWhile isSpace input) of
  Nothing -> Left "unexpected end of input"
  Just (c, rest) -> case c of
    '{' -> parseObject rest
    '[' -> parseArray rest
    '"' -> first String <$> parseString rest
    _ | Just r <- T.stripPrefix "true" (T.cons c rest) -> Right (Bool True, r)
      | Just r <- T.stripPrefix "false" (T.cons c rest) -> Right (Bool False, r)
      | Just r <- T.stripPrefix "null" (T.cons c rest) -> Right (Null, r)
      | c == '-' || isDigit c -> parseNumber (T.cons c rest)
      | otherwise -> Left ("unexpected character " <> show c)

parseNumber :: Scan Value
parseNumber t =
  let (digits, rest) = T.span (`elem` ("+-0123456789.eE" :: String)) t
  in case readMaybe (T.unpack digits) of
    Just n -> Right (Number n, rest)
    Nothing -> Left ("invalid number " <> show digits)

parseArray :: Scan Value
parseArray t = case T.uncons (T.dropWhile isSpace t) of
  Just (']', rest) -> Right (Array [], rest)
  _ -> go [] t
  where
  go acc input = do
    (v, rest) <- parseValue input
    case T.uncons (T.dropWhile isSpace rest) of
      Just (',', rest') -> go (v : acc) rest'
      Just (']', rest') -> Right (Array (reverse (v : acc)), rest')
      _ -> Left "expected , or ] in an array"

parseObject :: Scan Value
parseObject t = case T.uncons (T.dropWhile isSpace t) of
  Just ('}', rest) -> Right (Object Map.empty, rest)
  _ -> go Map.empty t
  where
  go acc input = case T.uncons (T.dropWhile isSpace input) of
    Just ('"', afterQuote) -> do
      (key, afterKey) <- parseString afterQuote
      case T.uncons (T.dropWhile isSpace afterKey) of
        Just (':', afterColon) -> do
          (v, rest) <- parseValue afterColon
          let acc' = Map.insert key v acc
          case T.uncons (T.dropWhile isSpace rest) of
            Just (',', rest') -> go acc' rest'
            Just ('}', rest') -> Right (Object acc', rest')
            _ -> Left "expected , or } in an object"
        _ -> Left "expected : after an object key"
    _ -> Left "expected a string as an object key"

-- | Reads a string whose opening quote has been consumed.
parseString :: Scan Text
parseString = go []
  where
  go acc input =
    let (chunk, rest) = T.break (\c -> c == '"' || c == '\\') input
        acc' = chunk : acc
    in case T.uncons rest of
      Nothing -> Left "unterminated string"
      Just ('"', after) -> Right (T.concat (reverse acc'), after)
      Just (_, after) -> case T.uncons after of
        Just (e, after')
          | Just c <- lookup e simpleEscapes -> go (T.singleton c : acc') after'
          | e == 'u' -> do
              (c, after'') <- unicodeEscape after'
              go (T.singleton c : acc') after''
        _ -> Left "invalid escape in a string"
  simpleEscapes = [('"', '"'), ('\\', '\\'), ('/', '/'), ('b', '\b'), ('f', '\f'), ('n', '\n'), ('r', '\r'), ('t', '\t')]

-- | Reads the four hex digits of a \u escape, and the second escape of a surrogate pair.
unicodeEscape :: Scan Char
unicodeEscape t = do
  (hi, rest) <- hex4 t
  if hi >= 0xD800 && hi < 0xDC00
    then case T.stripPrefix "\\u" rest of
      Just rest' -> do
        (lo, rest'') <- hex4 rest'
        if lo >= 0xDC00 && lo < 0xE000
          then Right (chr (0x10000 + (hi - 0xD800) * 0x400 + (lo - 0xDC00)), rest'')
          else Right ('\xFFFD', rest)
      Nothing -> Right ('\xFFFD', rest)
    else Right (if hi >= 0xDC00 && hi < 0xE000 then '\xFFFD' else chr hi, rest)
  where
  hex4 input =
    let (ds, rest) = T.splitAt 4 input
    in if T.length ds == 4 && T.all isHexDigit ds
      then Right (T.foldl' (\n d -> n * 16 + digitToInt d) 0 ds, rest)
      else Left "invalid \\u escape in a string"
