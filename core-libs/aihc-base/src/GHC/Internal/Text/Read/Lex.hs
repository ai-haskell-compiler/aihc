-- | The lexer for Haskell lexemes. Each function is a 'ReadP' parser.
module GHC.Internal.Text.Read.Lex
  ( Lexeme (..),
    Number,
    lex,
    expect,
    hsLex,
    lexChar,
    numberToInteger,
    numberToFixed,
    numberToRational,
    numberToRangedRational,
    readIntP,
    readBinP,
    readOctP,
    readDecP,
    readHexP,
    isSymbolChar,
  )
where

import GHC.Internal.Data.Char (GeneralCategory (..), digitToInt, generalCategory, isDigit, isHexDigit, isOctDigit)
import GHC.Internal.Base (Monad (..), String)
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bool (Bool (..), not, (&&), (||))
import GHC.Internal.Data.Foldable (Foldable (..), notElem)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Read.Lex (Lexeme (..), Number, expectP, lexP, numberToFixed, numberToInteger, numberToRangedRational, numberToRational, readLitChar)
import GHC.Internal.Text.ParserCombinators.ReadP (ReadP, gather, look, munch1, readS_to_P, skipSpaces, string)
import GHC.Internal.Text.ParserCombinators.ReadPrec (minPrec, readPrec_to_P)

-- | Skip white space and read one lexeme.
lex :: ReadP Lexeme
lex = readPrec_to_P lexP minPrec

-- | Skip white space and read the given lexeme. Fail on a different lexeme.
expect :: Lexeme -> ReadP ()
expect lexeme = readPrec_to_P (expectP lexeme) minPrec

-- | Skip white space and read one Haskell lexeme. Give the text of the lexeme.
hsLex :: ReadP String
hsLex = do
  skipSpaces
  (text, _) <- gather (readPrec_to_P lexP minPrec)
  return text

-- | Read one character as in a Haskell character literal, without quotes.
-- The character can be an escape sequence. After the character, skip each
-- empty escape @\\&@.
lexChar :: ReadP Char
lexChar = do
  c <- readS_to_P readLitChar
  skipEmpties
  return c
  where
    skipEmpties = do
      rest <- look
      case rest of
        '\\' : '&' : _ -> string "\\&" >> skipEmpties
        _ -> return ()

-- | Read one or more digits in the given base.
-- The predicate selects the digits. The function gives the value of a digit.
readIntP :: (Num a) => a -> (Char -> Bool) -> (Char -> Int) -> ReadP a
readIntP base isDigitInBase digitValue = do
  digits <- munch1 isDigitInBase
  return (foldl (\acc digit -> acc * base + fromIntegral (digitValue digit)) 0 digits)

-- | Read one or more binary digits.
readBinP :: (Eq a, Num a) => ReadP a
readBinP = readIntP 2 (\c -> c == '0' || c == '1') digitToInt

-- | Read one or more octal digits.
readOctP :: (Eq a, Num a) => ReadP a
readOctP = readIntP 8 isOctDigit digitToInt

-- | Read one or more decimal digits.
readDecP :: (Eq a, Num a) => ReadP a
readDecP = readIntP 10 isDigit digitToInt

-- | Read one or more hexadecimal digits.
readHexP :: (Eq a, Num a) => ReadP a
readHexP = readIntP 16 isHexDigit digitToInt

-- | True if the character can be in a Haskell operator symbol.
isSymbolChar :: Char -> Bool
isSymbolChar c =
  not (isPuncChar c) && case generalCategory c of
    MathSymbol -> True
    CurrencySymbol -> True
    ModifierSymbol -> True
    OtherSymbol -> True
    DashPunctuation -> True
    OtherPunctuation -> c `notElem` "'\""
    ConnectorPunctuation -> c /= '_'
    _ -> False

isPuncChar :: Char -> Bool
isPuncChar c = c `elem` ",;()[]{}`"
