{-# LANGUAGE OverloadedStrings #-}

-- | JSON encoders.
--
-- The encoders write the members of an object in their order in the value.
-- Use 'Aihc.Json.Value.sortMembers' first to write the keys in sorted order.
module Aihc.Json.Encode
  ( encode,
    encodeStrict,
    encodeBuilder,
    encodePretty,
    encodePrettyBuilder,
    encodeNumber,
  )
where

import Aihc.Json.Value (Number, Value (..), numberCoefficient, numberExponent)
import Data.ByteString (ByteString)
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.Char (ord)
import Data.List (intersperse)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | Encode a value with no white space.
encode :: Value -> BL.ByteString
encode = Builder.toLazyByteString . encodeBuilder

-- | Encode a value with no white space, as a strict byte string.
encodeStrict :: Value -> ByteString
encodeStrict = BL.toStrict . encode

-- | Encode a value with no white space.
encodeBuilder :: Value -> Builder
encodeBuilder value = case value of
  Array items -> "[" <> commas (map encodeBuilder items) <> "]"
  Object members -> "{" <> commas [encodeString key <> ":" <> encodeBuilder item | (key, item) <- members] <> "}"
  _ -> encodeScalar value
  where
    commas = mconcat . intersperse ","

-- | Encode a value with an indent of two spaces. An empty array is @[]@ and
-- an empty object is @{}@. The output has no final line break.
encodePretty :: Value -> BL.ByteString
encodePretty = Builder.toLazyByteString . encodePrettyBuilder

-- | Encode a value with an indent of two spaces.
encodePrettyBuilder :: Value -> Builder
encodePrettyBuilder = go 0
  where
    go :: Int -> Value -> Builder
    go level value = case value of
      Array [] -> "[]"
      Object [] -> "{}"
      Array items -> block level "[" "]" (map (go (level + 1)) items)
      Object members ->
        block level "{" "}" [encodeString key <> ": " <> go (level + 1) item | (key, item) <- members]
      _ -> encodeScalar value
    block level open close items =
      open
        <> mconcat (intersperse "," [newline (level + 1) <> item | item <- items])
        <> newline level
        <> close
    newline level = "\n" <> Builder.string7 (replicate (2 * level) ' ')

encodeScalar :: Value -> Builder
encodeScalar value = case value of
  Null -> "null"
  Bool True -> "true"
  Bool False -> "false"
  Number number -> encodeNumber number
  String text -> encodeString text
  Array _ -> encodeBuilder value
  Object _ -> encodeBuilder value

-- | Encode a number. An integer with an exponent from 0 to 20 has no
-- exponent in the output. A number with a small fraction has a decimal
-- point. Other numbers have one digit before the decimal point and an
-- exponent.
encodeNumber :: Number -> Builder
encodeNumber number
  | e >= 0 && e <= 20 = sign <> Builder.string7 digits <> Builder.string7 (replicate e '0')
  | e < 0 && negate e < len = sign <> Builder.string7 whole <> "." <> Builder.string7 fraction
  | e < 0 && negate e - len < 6 =
      sign <> "0." <> Builder.string7 (replicate (negate e - len) '0') <> Builder.string7 digits
  | otherwise =
      sign
        <> Builder.string7 lead
        <> (if null rest then mempty else "." <> Builder.string7 rest)
        <> "e"
        <> Builder.intDec (e + len - 1)
  where
    c = numberCoefficient number
    e = numberExponent number
    sign = if c < 0 then "-" else mempty
    digits = show (abs c)
    len = length digits
    (whole, fraction) = splitAt (len + e) digits
    (lead, rest) = splitAt 1 digits

-- | Encode a string. The encoder escapes the quote, the backslash, and the
-- control characters.
encodeString :: Text -> Builder
encodeString text = "\"" <> go text <> "\""
  where
    go rest
      | T.null rest = mempty
      | otherwise =
          let (plain, special) = T.break needsEscape rest
           in TE.encodeUtf8Builder plain <> case T.uncons special of
                Nothing -> mempty
                Just (c, more) -> escape c <> go more
    needsEscape c = c == '"' || c == '\\' || c < ' '
    escape c = case c of
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      '\b' -> "\\b"
      '\f' -> "\\f"
      _ -> "\\u00" <> Builder.word8HexFixed (fromIntegral (ord c))
