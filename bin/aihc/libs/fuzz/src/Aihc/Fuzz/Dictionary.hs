-- | Dictionaries: files with the tokens of an input format.
--
-- The format is the format of AFL and of libFuzzer. Each line is empty, a
-- comment that starts with @#@, or a token in quotes. A token can have a
-- name before it: @name="token"@. In a token, @\\\\@, @\\"@ and @\\xNN@ are
-- escapes.
module Aihc.Fuzz.Dictionary
  ( parseDictionary,
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Char (chr, digitToInt, isAlphaNum, isHexDigit)

-- | The tokens of a dictionary, or the number of the first line that does
-- not have the format, and the reason.
parseDictionary :: ByteString -> Either (Int, String) [ByteString]
parseDictionary contents =
  concat <$> traverse line (zip [1 ..] (BS8.lines contents))
  where
    line (number, text) = either (Left . (,) number) Right (parseLine (strip text))
    strip = BS8.dropWhileEnd (`elem` " \t\r") . BS8.dropWhile (`elem` " \t")

parseLine :: ByteString -> Either String [ByteString]
parseLine text
  | BS.null text || BS8.head text == '#' = Right []
  | otherwise =
      case BS8.uncons (BS8.dropWhile (`elem` " \t=") (BS8.dropWhile isNameCharacter text)) of
        Just ('"', quoted) -> do
          token <- parseToken (BS8.unpack quoted)
          if null token
            then Left "the token is empty"
            else Right [BS8.pack token]
        _ -> Left "the line has no token in quotes"
  where
    -- AFL permits a level after the name: @name\@1="token"@.
    isNameCharacter character = isAlphaNum character || character `elem` "_-.@"

-- | The characters up to the closing quote, which must end the line.
parseToken :: String -> Either String String
parseToken text =
  case text of
    "\"" -> Right ""
    '"' : _ -> Left "text comes after the closing quote"
    '\\' : 'x' : high : low : rest
      | isHexDigit high, isHexDigit low -> (chr (16 * digitToInt high + digitToInt low) :) <$> parseToken rest
    '\\' : character : rest
      | character `elem` "\\\"" -> (character :) <$> parseToken rest
    '\\' : _ -> Left "the escape is not \\\\, \\\", or \\xNN"
    character : rest -> (character :) <$> parseToken rest
    [] -> Left "the closing quote is missing"
