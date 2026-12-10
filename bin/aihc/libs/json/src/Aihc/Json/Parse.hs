{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A strict JSON parser (RFC 8259).
--
-- The parser accepts only valid JSON. It rejects these inputs, which some
-- parsers accept silently:
--
-- * an object with the same key two times,
-- * a string with bytes that are not valid UTF-8,
-- * a @\\u@ escape that is half of a surrogate pair,
-- * a number with a leading zero, a trailing comma, and data after the value,
-- * nesting deeper than 'maxDepth'.
--
-- Two ideas come from simdjson. A string without an escape is decoded in one
-- step from a slice of the input. Only a string with a backslash goes on the
-- slow path. The parser also validates all of the input, and it does not
-- repair bad data.
module Aihc.Json.Parse
  ( ParseError (..),
    parseJson,
    parseJsonLines,
    renderParseError,
    maxDepth,
  )
where

import Aihc.Json.Value (Value (..), makeNumber)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BU
import Data.Char (chr)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)

-- | A parse error. The line and the column start at 1. The column counts
-- bytes.
data ParseError = ParseError
  { parseErrorOffset :: !Int,
    parseErrorLine :: !Int,
    parseErrorColumn :: !Int,
    parseErrorMessage :: !Text
  }
  deriving (Eq, Show)

-- | Show an error as @line L, column C: message@.
renderParseError :: ParseError -> Text
renderParseError err =
  "line "
    <> T.pack (show (parseErrorLine err))
    <> ", column "
    <> T.pack (show (parseErrorColumn err))
    <> ": "
    <> parseErrorMessage err

-- | The maximum depth of nested arrays and objects.
maxDepth :: Int
maxDepth = 512

-- | Parse one JSON document. White space can come before and after the value.
parseJson :: ByteString -> Either ParseError Value
parseJson input = either (Left . locate input 0) Right (document input)

-- | Parse a JSON Lines document: one JSON value on each line.
-- The parser ignores a line that has only white space.
parseJsonLines :: ByteString -> Either ParseError [Value]
parseJsonLines input = go 0 (BS8.lines input)
  where
    go _ [] = Right []
    go offset (line : rest)
      | BS.all isWhiteSpace line = go next rest
      | otherwise = case document line of
          Left (at, message) -> Left (locate input offset (at, message))
          Right value -> (value :) <$> go next rest
      where
        next = offset + BS.length line + 1

type Failure = (Int, Text)

type Result a = Either Failure (a, Int)

document :: ByteString -> Either Failure Value
document input = do
  (value, end) <- parseValue input 0 (skipWhiteSpace input 0)
  let after = skipWhiteSpace input end
  if after < BS.length input
    then Left (after, "unexpected data after the JSON value")
    else Right value

locate :: ByteString -> Int -> Failure -> ParseError
locate input base (at, message) =
  ParseError
    { parseErrorOffset = offset,
      parseErrorLine = 1 + BS.count 10 before,
      parseErrorColumn = 1 + offset - maybe 0 (+ 1) (BS.elemIndexEnd 10 before),
      parseErrorMessage = message
    }
  where
    offset = base + at
    before = BS.take offset input

isWhiteSpace :: Word8 -> Bool
isWhiteSpace w = w == 0x20 || w == 0x0A || w == 0x0D || w == 0x09

skipWhiteSpace :: ByteString -> Int -> Int
skipWhiteSpace input = go
  where
    n = BS.length input
    go i
      | i < n && isWhiteSpace (BU.unsafeIndex input i) = go (i + 1)
      | otherwise = i

byteAt :: ByteString -> Int -> Maybe Word8
byteAt input i
  | i >= 0 && i < BS.length input = Just (BU.unsafeIndex input i)
  | otherwise = Nothing

describeByte :: Word8 -> Text
describeByte w
  | w >= 0x21 && w < 0x7F = "'" <> T.singleton (chr (fromIntegral w)) <> "'"
  | otherwise = "byte 0x" <> T.pack (hex2 w)
  where
    hex2 x = [hexDigit (x `div` 16), hexDigit (x `mod` 16)]
    hexDigit d = "0123456789abcdef" !! fromIntegral d

parseValue :: ByteString -> Int -> Int -> Result Value
parseValue input depth i = case byteAt input i of
  Nothing -> Left (i, "unexpected end of input: expected a value")
  Just w -> case w of
    0x7B -> nested (parseObject input (depth + 1) i)
    0x5B -> nested (parseArray input (depth + 1) i)
    0x22 -> do
      (text, end) <- parseString input i
      Right (String text, end)
    0x74 -> literal "true" (Bool True)
    0x66 -> literal "false" (Bool False)
    0x6E -> literal "null" Null
    _
      | w == 0x2D || isDigit w -> parseNumber input i
      | otherwise -> Left (i, "unexpected " <> describeByte w <> ": expected a value")
  where
    nested result
      | depth >= maxDepth = Left (i, "the nesting is deeper than " <> T.pack (show maxDepth) <> " levels")
      | otherwise = result
    literal :: ByteString -> Value -> Result Value
    literal word value
      | word `BS.isPrefixOf` BS.drop i input = Right (value, i + BS.length word)
      | otherwise = Left (i, "unknown literal: expected true, false, or null")

parseArray :: ByteString -> Int -> Int -> Result Value
parseArray input depth open = start (skipWhiteSpace input (open + 1))
  where
    start i
      | byteAt input i == Just 0x5D = Right (Array [], i + 1)
      | otherwise = items [] i
    items acc i = do
      (item, end) <- parseValue input depth i
      let j = skipWhiteSpace input end
      case byteAt input j of
        Just 0x2C -> items (item : acc) (skipWhiteSpace input (j + 1))
        Just 0x5D -> Right (Array (reverse (item : acc)), j + 1)
        Just w -> Left (j, "unexpected " <> describeByte w <> ": expected ',' or ']'")
        Nothing -> Left (j, "unexpected end of input: expected ',' or ']'")

parseObject :: ByteString -> Int -> Int -> Result Value
parseObject input depth open = start (skipWhiteSpace input (open + 1))
  where
    start i
      | byteAt input i == Just 0x7D = Right (Object [], i + 1)
      | otherwise = members Set.empty [] i
    members seen acc i = case byteAt input i of
      Just 0x22 -> do
        (key, afterKey) <- parseString input i
        if key `Set.member` seen
          then Left (i, "duplicate key " <> T.pack (show key))
          else Right ()
        let colon = skipWhiteSpace input afterKey
        case byteAt input colon of
          Just 0x3A -> Right ()
          Just w -> Left (colon, "unexpected " <> describeByte w <> ": expected ':'")
          Nothing -> Left (colon, "unexpected end of input: expected ':'")
        (item, end) <- parseValue input depth (skipWhiteSpace input (colon + 1))
        let j = skipWhiteSpace input end
            acc' = (key, item) : acc
        case byteAt input j of
          Just 0x2C -> members (Set.insert key seen) acc' (skipWhiteSpace input (j + 1))
          Just 0x7D -> Right (Object (reverse acc'), j + 1)
          Just w -> Left (j, "unexpected " <> describeByte w <> ": expected ',' or '}'")
          Nothing -> Left (j, "unexpected end of input: expected ',' or '}'")
      Just w -> Left (i, "unexpected " <> describeByte w <> ": expected a string key")
      Nothing -> Left (i, "unexpected end of input: expected a string key")

-- | Parse a string. The index is at the opening quote.
parseString :: ByteString -> Int -> Result Text
parseString input open = case findSpecial (open + 1) of
  -- The fast path: the string has no escape.
  Just (j, 0x22) -> do
    text <- decodeUtf8At (open + 1) (slice (open + 1) j)
    Right (text, j + 1)
  _ -> slow mempty (open + 1)
  where
    n = BS.length input
    slice from to = BS.take (to - from) (BS.drop from input)
    isSpecial w = w == 0x22 || w == 0x5C || w < 0x20
    findSpecial from = case BS.findIndex isSpecial (BS.drop from input) of
      Nothing -> Nothing
      Just k -> Just (from + k, BU.unsafeIndex input (from + k))
    decodeUtf8At at bytes = case TE.decodeUtf8' bytes of
      Left _ -> Left (at, "the string is not valid UTF-8")
      Right text -> Right text
    slow acc i = case findSpecial i of
      Nothing -> Left (open, "the string has no closing quote")
      Just (j, w)
        | w == 0x22 -> do
            text <- decodeUtf8At (open + 1) (BL.toStrict (Builder.toLazyByteString (acc <> Builder.byteString (slice i j))))
            Right (text, j + 1)
        | w == 0x5C -> do
            (escaped, next) <- escape (j + 1)
            slow (acc <> Builder.byteString (slice i j) <> escaped) next
        | otherwise -> Left (j, "a control character must be escaped in a string")
    escape i = case byteAt input i of
      Nothing -> Left (i, "unexpected end of input in an escape")
      Just w -> case w of
        0x22 -> simple '"'
        0x5C -> simple '\\'
        0x2F -> simple '/'
        0x62 -> simple '\b'
        0x66 -> simple '\f'
        0x6E -> simple '\n'
        0x72 -> simple '\r'
        0x74 -> simple '\t'
        0x75 -> unicode i
        _ -> Left (i - 1, "unknown escape \\" <> describeByte w)
      where
        simple c = Right (Builder.charUtf8 c, i + 1)
    -- The index is at the 'u'.
    unicode i = do
      high <- hex4 (i + 1)
      if
        | high >= 0xD800 && high <= 0xDBFF ->
            if byteAt input (i + 5) == Just 0x5C && byteAt input (i + 6) == Just 0x75
              then do
                low <- hex4 (i + 7)
                if low >= 0xDC00 && low <= 0xDFFF
                  then Right (Builder.charUtf8 (chr (0x10000 + (high - 0xD800) * 0x400 + (low - 0xDC00))), i + 11)
                  else Left (i + 5, "the low half of a surrogate pair is missing")
              else Left (i - 1, "the low half of a surrogate pair is missing")
        | high >= 0xDC00 && high <= 0xDFFF -> Left (i - 1, "a low surrogate has no high surrogate")
        | otherwise -> Right (Builder.charUtf8 (chr high), i + 5)
    hex4 i
      | i + 4 > n = Left (i, "unexpected end of input in a \\u escape")
      | otherwise = go 0 i
      where
        go acc k
          | k == i + 4 = Right acc
          | otherwise = case hexValue (BU.unsafeIndex input k) of
              Just d -> go (acc `shiftL` 4 .|. d) (k + 1)
              Nothing -> Left (k, "a \\u escape needs four hexadecimal digits")

hexValue :: Word8 -> Maybe Int
hexValue w
  | isDigit w = Just (fromIntegral (w - 0x30))
  | w >= 0x61 && w <= 0x66 = Just (fromIntegral (w - 0x61 + 10))
  | w >= 0x41 && w <= 0x46 = Just (fromIntegral (w - 0x41 + 10))
  | otherwise = Nothing

isDigit :: Word8 -> Bool
isDigit w = w >= 0x30 && w <= 0x39

-- | Parse a number. The grammar is
-- @-? (0 | [1-9][0-9]*) (. [0-9]+)? ([eE] [+-]? [0-9]+)?@.
parseNumber :: ByteString -> Int -> Result Value
parseNumber input start = do
  let negative = byteAt input start == Just 0x2D
      intStart = if negative then start + 1 else start
      intEnd = digitsFrom intStart
  if
    | intEnd == intStart -> Left (intStart, "a number needs a digit")
    | byteAt input intStart == Just 0x30 && intEnd > intStart + 1 ->
        Left (intStart, "a number cannot have a leading zero")
    | otherwise -> Right ()
  (fracStart, fracEnd) <-
    if byteAt input intEnd == Just 0x2E
      then
        let end = digitsFrom (intEnd + 1)
         in if end == intEnd + 1
              then Left (end, "a number needs a digit after the decimal point")
              else Right (intEnd + 1, end)
      else Right (intEnd, intEnd)
  (exponentValue, end) <- case byteAt input fracEnd of
    Just w | w == 0x65 || w == 0x45 -> do
      let signAt = fracEnd + 1
          (sign, digitsAt) = case byteAt input signAt of
            Just 0x2D -> (-1, signAt + 1)
            Just 0x2B -> (1, signAt + 1)
            _ -> (1, signAt)
          expEnd = digitsFrom digitsAt
      let expDigits = BS.dropWhile (== 0x30) (slice digitsAt expEnd)
          value = sign * digitsToInteger expDigits
      if
        | expEnd == digitsAt -> Left (expEnd, "a number needs a digit in the exponent")
        | BS.length expDigits > 10 || abs value > maxExponent ->
            Left (digitsAt, "the exponent of the number is too large")
        | otherwise -> Right (fromInteger value, expEnd)
    _ -> Right (0 :: Int, fracEnd)
  let intDigits = slice intStart intEnd
      fracDigits = slice fracStart fracEnd
      allDigits = intDigits <> fracDigits
      -- Remove the trailing zeros before the conversion, not after it.
      significant = BS.dropWhileEnd (== 0x30) allDigits
      zeros = BS.length allDigits - BS.length significant
      magnitude = digitsToInteger significant
      coefficient = if negative then negate magnitude else magnitude
  Right (Number (makeNumber coefficient (exponentValue - BS.length fracDigits + zeros)), end)
  where
    n = BS.length input
    slice from to = BS.take (to - from) (BS.drop from input)
    digitsFrom i
      | i < n && isDigit (BU.unsafeIndex input i) = digitsFrom (i + 1)
      | otherwise = i

-- | The largest exponent that the parser accepts. A larger exponent can
-- overflow the 'Int' exponent of a number.
maxExponent :: Integer
maxExponent = 1000000000

-- | Convert ASCII digits to an integer. The function converts 18 digits at
-- a time with 'Int' arithmetic.
digitsToInteger :: ByteString -> Integer
digitsToInteger digits
  | BS.length digits <= 18 = toInteger (small digits)
  | otherwise =
      let (front, back) = BS.splitAt (BS.length digits - 18) digits
       in digitsToInteger front * 1000000000000000000 + toInteger (small back)
  where
    small :: ByteString -> Int
    small = BS.foldl' (\acc w -> acc * 10 + fromIntegral (w - 0x30)) 0
