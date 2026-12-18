-- | A parser that reads a number token, as fixed-generic does.
module ReadNumber (readWhole) where

import GHC.Internal.Read (readNumber)
import GHC.Internal.Text.ParserCombinators.ReadPrec (ReadPrec, pfail)
import GHC.Internal.Text.Read.Lex (Lexeme (..), numberToInteger)

readWhole :: ReadPrec Integer
readWhole = readNumber convert

convert :: Lexeme -> ReadPrec Integer
convert (Number number) =
  case numberToInteger number of
    Just value -> return value
    Nothing -> pfail
convert _ = pfail
