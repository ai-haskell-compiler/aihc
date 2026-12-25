-- | This module has code from "Prelude". It has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Internal.Text.Read
  ( read,
    reads,
    readParen,
    lex,
  )
where

import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Base (String, (++))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Err (error)
import GHC.Internal.Read (Read (..))
import GHC.Prim.Read (ReadS, lexSpelling, minPrec)

-- | Parse a value from the start of a string.
-- Return each possible parse with the rest of the string.
-- Return an empty list if no parse is possible.
reads :: (Read a) => ReadS a
reads = readsPrec minPrec

-- | Parse a value from a whole string.
-- Spaces around the value are allowed.
-- It fails with an error if no parse exists or if more than one parse exists.
read :: (Read a) => String -> a
read input =
  case completePreludeReads (reads input) of
    [value] -> value
    [] -> error "Prelude.read: no parse"
    _ -> error "Prelude.read: ambiguous parse"

completePreludeReads :: [(a, String)] -> [a]
completePreludeReads [] = []
completePreludeReads ((value, rest) : results) =
  case lex rest of
    [([], [])] -> value : completePreludeReads results
    _ -> completePreludeReads results

-- | Make a parser that reads a value in parentheses.
-- If the flag is 'True', the parentheses are mandatory.
-- If the flag is 'False', they are optional.
readParen :: Bool -> ReadS a -> ReadS a
readParen required parser =
  case required of
    True -> mandatory
    False -> optional
  where
    optional input = parser input ++ mandatory input
    mandatory input = bindPreludeReadS (matchPreludeLexeme "(" input) afterOpen
    afterOpen _ input = bindPreludeReadS (optional input) afterValue
    afterValue value input = bindPreludeReadS (matchPreludeLexeme ")" input) (afterClose value)
    afterClose value _ rest = [(value, rest)]

bindPreludeReadS :: [(a, String)] -> (a -> String -> [(b, String)]) -> [(b, String)]
bindPreludeReadS [] _ = []
bindPreludeReadS ((value, rest) : results) next =
  next value rest ++ bindPreludeReadS results next

matchPreludeLexeme :: String -> ReadS String
matchPreludeLexeme expected input =
  case lex input of
    (actual, rest) : _ ->
      case actual == expected of
        True -> [(actual, rest)]
        False -> []
    _ -> []

-- | Read one lexeme from the start of a string, in the Haskell lexical syntax.
-- Return the lexeme and the rest of the string.
-- Return an empty list if the string starts with text that is not a lexeme.
-- If the string is empty or has only white space, return @[("", "")]@.
lex :: ReadS String
lex = lexSpelling
