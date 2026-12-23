-- | The 'Read' class and the functions that read values from strings.
module Text.Read
  ( Read (..),
    ReadS,
    read,
    reads,
    readParen,
    lex,
    readEither,
    readMaybe,
    Lexeme (..),
    lexP,
    parens,
    readListDefault,
    readListPrecDefault,
    ReadPrec,
    Prec,
    minPrec,
    lift,
    prec,
    step,
    reset,
    get,
    look,
    (+++),
    (<++),
    pfail,
    choice,
    readPrec_to_S,
    readS_to_Prec,
    readP_to_Prec,
    readPrec_to_P,
  )
where

import Data.Either (Either (..))
import Data.Maybe (Maybe (..))
import GHC.Internal.Read (Read (..), readListDefault, readListPrecDefault)
import GHC.Internal.Text.Read (readParen)
import GHC.Prim.Read (ReadS, lexP, parens)
import GHC.Read.Lex (Lexeme (..))
import Text.ParserCombinators.ReadP (skipSpaces)
import Text.ParserCombinators.ReadPrec
  ( Prec,
    ReadPrec,
    choice,
    get,
    lift,
    look,
    minPrec,
    pfail,
    prec,
    readP_to_Prec,
    readPrec_to_P,
    readPrec_to_S,
    readS_to_Prec,
    reset,
    step,
    (+++),
    (<++),
  )
import GHC.Internal.Base (Maybe (..), Monad (..), String)
import GHC.Internal.Data.Bool (otherwise)
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Text.Read (lex, read, readParen, reads)
import GHC.Prim.Read (ReadS)

-- | Parse a value, and say why if the string does not hold exactly one.
readEither :: (Read a) => String -> Either String a
readEither input =
  case fullParses (readPrec_to_S readWhole minPrec input) of
    [value] -> Right value
    [] -> Left "Prelude.read: no parse"
    _ -> Left "Prelude.read: ambiguous parse"
  where
    readWhole = do
      value <- readPrec
      lift skipSpaces
      return value

-- | Parse a value, or 'Nothing' if the string does not hold exactly one.
readMaybe :: (Read a) => String -> Maybe a
readMaybe input =
  case readEither input of
    Right value -> Just value
    Left _ -> Nothing

-- | The results of a parse that consumed the whole input.
fullParses :: [(a, String)] -> [a]
fullParses [] = []
fullParses ((value, rest) : results)
  | null rest = value : fullParses results
  | otherwise = fullParses results
