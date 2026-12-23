-- | Functions on characters.
module GHC.Internal.Data.Char
  ( Char,
    GeneralCategory (..),
    chr,
    digitToInt,
    intToDigit,
    generalCategory,
    isAlpha,
    isAlphaNum,
    isAscii,
    isAsciiLower,
    isAsciiUpper,
    isControl,
    isDigit,
    isHexDigit,
    isLatin1,
    isLetter,
    isLower,
    isLowerCase,
    isMark,
    isNumber,
    isOctDigit,
    isPrint,
    isPunctuation,
    isSeparator,
    isSpace,
    isSymbol,
    isUpper,
    isUpperCase,
    lexLitChar,
    showLitChar,
    ord,
    readLitChar,
    toLower,
    toTitle,
    toUpper,
  )
where

import GHC.Internal.Base (ord)
import GHC.Internal.Char (Char (..))
import GHC.Internal.Char (chr)
import GHC.Internal.Classes (Ord (..))
import GHC.Internal.Data.Bool (Bool (..), (&&))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Show (intToDigit, showLitChar)
import GHC.Internal.Unicode
import GHC.Prim.Read (lexLitChar, readLitChar)

-- | Convert a hexadecimal digit character to its value.
-- The function accepts @0@ to @9@, @a@ to @f@, and @A@ to @F@.
-- For any other character, it raises an error.
digitToInt :: Char -> Int
digitToInt character = digitValue (ord character)

digitValue :: Int -> Int
digitValue codePoint =
  case (48 <= codePoint && codePoint <= 57, 97 <= codePoint && codePoint <= 102, 65 <= codePoint && codePoint <= 70) of
    (True, _, _) -> codePoint - 48
    (_, True, _) -> codePoint - 87
    (_, _, True) -> codePoint - 55
    _ -> errorWithoutStackTrace "Char.digitToInt: not a digit"

-- | Test if the character is a letter.
-- The general category must be a letter category, as in 'generalCategory'.
isLetter :: Char -> Bool
isLetter value =
  case generalCategory value of
    UppercaseLetter -> True
    LowercaseLetter -> True
    TitlecaseLetter -> True
    ModifierLetter -> True
    OtherLetter -> True
    _ -> False

-- | Test if the character is a mark.
-- The general category must be a mark category.
isMark :: Char -> Bool
isMark value =
  case generalCategory value of
    NonSpacingMark -> True
    SpacingCombiningMark -> True
    EnclosingMark -> True
    _ -> False

-- | Test if the character is a number.
-- The general category must be a number category.
isNumber :: Char -> Bool
isNumber value =
  case generalCategory value of
    DecimalNumber -> True
    LetterNumber -> True
    OtherNumber -> True
    _ -> False

-- | Test if the character is a separator.
-- The general category must be a space, line, or paragraph separator.
isSeparator :: Char -> Bool
isSeparator value =
  case generalCategory value of
    Space -> True
    LineSeparator -> True
    ParagraphSeparator -> True
    _ -> False
