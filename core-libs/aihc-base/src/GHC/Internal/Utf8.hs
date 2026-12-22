-- | The UTF-8 codec that string marshalling and the program arguments
-- share. Bytes are plain 'Int's so that both users can pass what their
-- byte access returns. In 'decodeUtf8', a malformed sequence decodes to
-- U+FFFD.
--
-- The roundtrip variants are the @UTF-8//ROUNDTRIP@ codec of the file
-- system encoding, as in base. Each byte of a malformed sequence decodes to
-- the lone surrogate U+DC00 plus the byte. Each lone surrogate from U+DC80
-- to U+DCFF encodes back to its byte. Thus each byte sequence decodes and
-- encodes back to the same bytes.
module GHC.Internal.Utf8
  ( encodeUtf8,
    decodeUtf8,
    encodeUtf8Roundtrip,
    decodeUtf8Roundtrip,
  )
where

import GHC.Internal.Base (String, (++))
import GHC.Internal.Base (ord)
import GHC.Internal.Char (Char (..))
import GHC.Internal.Char (chr)
import GHC.Internal.Classes (Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Bool (Bool (..), (&&), (||))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Foldable (Foldable (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (Integral (..))

encodeUtf8 :: String -> [Int]
encodeUtf8 = foldr (\character rest -> encodeCodePoint (ord character) ++ rest) []

encodeCodePoint :: Int -> [Int]
encodeCodePoint codePoint =
  case codePoint <= 127 of
    True -> [codePoint]
    False ->
      case codePoint <= 2047 of
        True -> [192 + quot codePoint 64, 128 + rem codePoint 64]
        False ->
          case codePoint <= 65535 of
            True ->
              [ 224 + quot codePoint 4096,
                128 + rem (quot codePoint 64) 64,
                128 + rem codePoint 64
              ]
            False ->
              [ 240 + quot codePoint 262144,
                128 + rem (quot codePoint 4096) 64,
                128 + rem (quot codePoint 64) 64,
                128 + rem codePoint 64
              ]

encodeUtf8Roundtrip :: String -> [Int]
encodeUtf8Roundtrip string = foldr (\character rest -> encodeEscaped (ord character) ++ rest) [] string

-- | Encode a code point, but give the byte of an escaped byte.
encodeEscaped :: Int -> [Int]
encodeEscaped codePoint =
  case codePoint >= 56448 && codePoint <= 56575 of
    True -> [codePoint - 56320]
    False -> encodeCodePoint codePoint

decodeUtf8 :: [Int] -> String
decodeUtf8 bytes = decodeUtf8With (\_ -> replacement) bytes

decodeUtf8Roundtrip :: [Int] -> String
decodeUtf8Roundtrip bytes = decodeUtf8With (\byte -> chr (56320 + byte)) bytes

-- | Decode UTF-8. The function gives the character for the first byte of a
-- malformed sequence. The decoder then continues after that byte.
decodeUtf8With :: (Int -> Char) -> [Int] -> String
decodeUtf8With invalid = go
  where
    go [] = []
    go (first : rest) =
      case first < 128 of
        True -> chr first : go rest
        False -> decodeMultibyte invalid go first rest

decodeMultibyte :: (Int -> Char) -> ([Int] -> String) -> Int -> [Int] -> String
decodeMultibyte invalid decodeRest first rest =
  case first >= 194 && first <= 223 of
    True ->
      case rest of
        second : remaining ->
          case continuation second of
            True -> chr ((first - 192) * 64 + second - 128) : decodeRest remaining
            False -> invalid first : decodeRest rest
        [] -> [invalid first]
    False ->
      case first >= 224 && first <= 239 of
        True -> decodeThree invalid decodeRest first rest
        False ->
          case first >= 240 && first <= 244 of
            True -> decodeFour invalid decodeRest first rest
            False -> invalid first : decodeRest rest

decodeThree :: (Int -> Char) -> ([Int] -> String) -> Int -> [Int] -> String
decodeThree invalid decodeRest first rest =
  case rest of
    second : (third : remaining) ->
      let codePoint = (first - 224) * 4096 + (second - 128) * 64 + third - 128
       in case continuation second && continuation third && codePoint >= 2048 && notSurrogate codePoint of
            True -> chr codePoint : decodeRest remaining
            False -> invalid first : decodeRest rest
    _ -> invalid first : decodeRest rest

decodeFour :: (Int -> Char) -> ([Int] -> String) -> Int -> [Int] -> String
decodeFour invalid decodeRest first rest =
  case rest of
    second : (third : (fourth : remaining)) ->
      let codePoint = (first - 240) * 262144 + (second - 128) * 4096 + (third - 128) * 64 + fourth - 128
       in case continuation second && continuation third && continuation fourth && codePoint >= 65536 && codePoint <= 1114111 of
            True -> chr codePoint : decodeRest remaining
            False -> invalid first : decodeRest rest
    _ -> invalid first : decodeRest rest

continuation :: Int -> Bool
continuation byte = byte >= 128 && byte <= 191

notSurrogate :: Int -> Bool
notSurrogate codePoint = codePoint < 55296 || codePoint > 57343

replacement :: Char
replacement = chr 65533
