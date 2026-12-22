-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Data.OldList
  ( lines,
    unlines,
    words,
    unwords,
  )
where

import GHC.Internal.Data.Bool (Bool (..), (||))
import GHC.Internal.Base (String, (++))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Foldable (concatMap)
import GHC.Internal.List (break, dropWhile)

-- | Split a string at each newline.
-- The result does not include the newlines.
-- It works on an infinite string, but each requested line must end with a newline.
-- >>> lines "a\nb"
-- ["a","b"]
lines :: String -> [String]
lines [] = []
lines text =
  case break (== '\n') text of
    (line, rest) ->
      line
        : ( case rest of
              [] -> []
              (_ : remaining) -> lines remaining
          )

-- | Join strings and put a newline after each string.
-- This is the opposite of 'lines'.
unlines :: [String] -> String
unlines = concatMap (++ "\n")

-- | Split a string at white space.
-- The result has no empty words.
-- It works on an infinite string, but each requested word must end with white space.
-- >>> words "a  b c"
-- ["a","b","c"]
words :: String -> [String]
words text =
  case dropWhile isSpaceChar text of
    [] -> []
    trimmed ->
      case break isSpaceChar trimmed of
        (word, rest) -> word : words rest

isSpaceChar :: Char -> Bool
isSpaceChar character =
  character
    == ' '
    || character
    == '\t'
    || character
    == '\n'
    || character
    == '\r'
    || character
    == '\f'
    || character
    == '\v'
    || character
    == '\160'

-- | Join strings and put one space between them.
-- This is the opposite of 'words'.
unwords :: [String] -> String
unwords [] = []
unwords [word] = word
unwords (word : rest) = word ++ (' ' : unwords rest)
