-- | Functions that show and read numbers in different bases and notations.
module GHC.Internal.Numeric
  ( showSigned,
    showInt,
    showIntAtBase,
    showHex,
    showOct,
    showBin,
    readInt,
    readBin,
    readOct,
    readDec,
    readHex,
    readSigned,
    readFloat,
    lexDigits,
    fromRat,
    floatToDigits,
    showEFloat,
    showFFloat,
    showGFloat,
    showFFloatAlt,
    showGFloatAlt,
    showFloat,
    showHFloat,
    Floating (..),
  )
where

import GHC.Internal.Data.Char (digitToInt, isDigit, isHexDigit, isOctDigit, isSpace)
import GHC.Internal.Float (FFFormat (..), Floating (..), floatToDigits, formatRealFloat, formatRealFloatAlt, showFloat)
import GHC.Internal.Float (Floating (..), RealFloat (..))
import GHC.Internal.Base (Maybe (..), String, id, (++), (.))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise, (&&), (||))
import GHC.Internal.Data.Tuple (fst)
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.List (dropWhile, span)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (Fractional (..), Integral (..), Rational, Real (..), RealFrac (..), fromIntegral, (^))
import GHC.Internal.Show (Show (..), ShowS, showString)
import GHC.Internal.Text.Read (readParen)
import GHC.Internal.Bignum.Integer (integerLogBase)
import GHC.Prim.Read (ReadS)
import GHC.Internal.Read.Lex (Lexeme (..), lexP, numberToRational)
import GHC.Internal.Real (denominator, numerator, showSigned)
import GHC.Internal.Show (intToDigit)
import GHC.Internal.Text.ParserCombinators.ReadPrec (readPrec_to_S)

-- | Show a non-negative integral number in decimal.
-- A negative number raises an error.
showInt :: (Integral a) => a -> ShowS
showInt = showIntAtBase 10 intToDigit

-- | Show a non-negative integral number in the given base.
-- The function from 'Int' to 'Char' gives the character for each digit.
-- A base of 1 or less raises an error. A negative number raises an error.
showIntAtBase :: (Integral a) => a -> (Int -> Char) -> a -> ShowS
showIntAtBase base toDigit value rest =
  case (base <= 1, value < 0) of
    (True, _) -> errorWithoutStackTrace "Numeric.showIntAtBase: unsupported base"
    (_, True) -> errorWithoutStackTrace "Numeric.showIntAtBase: negative number"
    _ -> showDigits base toDigit value rest

showDigits :: (Integral a) => a -> (Int -> Char) -> a -> ShowS
showDigits base toDigit value rest =
  case quotRem value base of
    (quotient, remainder) ->
      let digits = toDigit (fromIntegral remainder) : rest
       in if quotient == 0
            then digits
            else showDigits base toDigit quotient digits

-- | Show a non-negative integral number in hexadecimal with lower case letters.
-- A negative number raises an error.
showHex :: (Integral a) => a -> ShowS
showHex = showIntAtBase 16 intToDigit

-- | Show a non-negative integral number in octal.
-- A negative number raises an error.
showOct :: (Integral a) => a -> ShowS
showOct = showIntAtBase 8 intToDigit

-- | Show a non-negative integral number in binary.
-- A negative number raises an error.
showBin :: (Integral a) => a -> ShowS
showBin = showIntAtBase 2 intToDigit

-- | Read an unsigned number written in a positional base.
--
-- @isDigitChar@ accepts a digit of the base and @digitValue@ gives its
-- value. The reader fails when the input does not start with a digit.
readInt :: (Num a) => a -> (Char -> Bool) -> (Char -> Int) -> ReadS a
readInt base isDigitChar digitValue input =
  case span isDigitChar input of
    ([], _) -> []
    (digits, rest) -> [(accumulate 0 digits, rest)]
  where
    accumulate accumulator remaining =
      case remaining of
        [] -> accumulator
        digit : more -> accumulate (accumulator * base + fromIntegral (digitValue digit)) more

-- | Read an unsigned binary number.
readBin :: (Num a) => ReadS a
readBin = readInt 2 isBinDigit digitToInt

-- | Read an unsigned octal number.
readOct :: (Num a) => ReadS a
readOct = readInt 8 isOctDigit digitToInt

-- | Read an unsigned decimal number.
readDec :: (Num a) => ReadS a
readDec = readInt 10 isDigit digitToInt

-- | Read an unsigned hexadecimal number. Both letter cases are accepted.
readHex :: (Num a) => ReadS a
readHex = readInt 16 isHexDigit digitToInt

-- | Add an optional sign and optional parentheses to an unsigned reader.
--
-- The reader skips the space before the sign and before the number.
readSigned :: (Real a) => ReadS a -> ReadS a
readSigned readPositive = readParen False readSigned'
  where
    readSigned' input =
      case dropWhile isSpace input of
        '-' : afterSign -> [(negate value, rest) | (value, rest) <- readPositive (dropWhile isSpace afterSign)]
        withoutSpace -> readPositive withoutSpace

-- | Read the longest non-empty run of decimal digits.
lexDigits :: ReadS String
lexDigits input =
  case span isDigit input of
    ([], _) -> []
    (digits, rest) -> [(digits, rest)]

isBinDigit :: Char -> Bool
isBinDigit character = character == '0' || character == '1'

-- | Show a number in scientific notation, with the given number of digits
-- after the decimal point, or every significant digit for @Nothing@.
showEFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showEFloat decimals value = showString (formatRealFloat FFExponent decimals value)

-- | Show a number in standard decimal notation, with the given number of
-- digits after the decimal point, or every significant digit for @Nothing@.
showFFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showFFloat decimals value = showString (formatRealFloat FFFixed decimals value)

-- | Show a number in standard decimal notation for 0.1 <= x < 10^7, and in
-- scientific notation for other numbers.
showGFloat :: (RealFloat a) => Maybe Int -> a -> ShowS
showGFloat decimals value = showString (formatRealFloat FFGeneric decimals value)

-- | Like 'showFFloat', but always show the decimal point.
showFFloatAlt :: (RealFloat a) => Maybe Int -> a -> ShowS
showFFloatAlt decimals value = showString (formatRealFloatAlt FFFixed decimals True value)

-- | Like 'showGFloat', but always show the decimal point.
showGFloatAlt :: (RealFloat a) => Maybe Int -> a -> ShowS
showGFloatAlt decimals value = showString (formatRealFloatAlt FFGeneric decimals True value)

-- | Read an unsigned decimal number. The number can have a fraction and an
-- exponent. The reader skips the space before the number.
readFloat :: (RealFrac a) => ReadS a
readFloat input =
  [(fromRational (numberToRational token), rest) | (Number token, rest) <- readPrec_to_S lexP 0 input]

-- | Convert a rational number to the nearest floating-point number. A tie
-- goes to the even mantissa. The function uses only the 'RealFloat' methods.
-- Thus, an instance can define 'fromRational' as 'fromRat', as the half
-- package does.
fromRat :: (RealFloat a) => Rational -> a
fromRat value
  | denominator' == 0 =
      if numerator' > 0 then 1 / 0 else if numerator' < 0 then -1 / 0 else 0 / 0
  | numerator' > 0 = fromPositiveRat value
  | numerator' < 0 = negate (fromPositiveRat (negate value))
  | otherwise = encodeFloat 0 0
  where
    numerator' = numerator value
    denominator' = denominator value

-- | Convert a positive rational number. The methods 'floatRadix',
-- 'floatDigits', and 'floatRange' do not examine their argument. Thus, the
-- result can give its own type to them.
fromPositiveRat :: (RealFloat a) => Rational -> a
fromPositiveRat value = result
  where
    result = encodeFloat (round mantissa) exponent'
    radix = floatRadix result
    digits = floatDigits result
    minExponent = fst (floatRange result) - digits
    lowest = toRational (radix ^ (digits - 1))
    highest = toRational (radix ^ digits)
    logBase' = fromIntegral . integerLogBase radix
    estimate = max minExponent (logBase' (numerator value) - logBase' (denominator value) - digits)
    start
      | estimate < 0 = value * toRational (radix ^ negate estimate)
      | otherwise = value / toRational (radix ^ estimate)
    (mantissa, exponent') = normalize estimate start
    -- Make the mantissa less than radix ^ digits. Then make it at least
    -- radix ^ (digits - 1), but keep the exponent at minExponent or more.
    -- A smaller mantissa gives a subnormal number.
    normalize current scaled
      | scaled >= highest = normalize (current + 1) (scaled / toRational radix)
      | current <= minExponent = (scaled, current)
      | scaled < lowest = normalize (current - 1) (scaled * toRational radix)
      | otherwise = (scaled, current)

-- | Show a floating-point number in hexadecimal notation, as in C99.
-- For example, @showHFloat (212.21 :: Double) ""@ gives
-- @"0x1.a86b851eb851fp7"@.
showHFloat :: (RealFloat a) => a -> ShowS
showHFloat value = showString (hexFloat value)

hexFloat :: (RealFloat a) => a -> String
hexFloat value
  | isNaN value = "NaN"
  | isInfinite value = (if value < 0 then "-" else "") ++ "Infinity"
  | value < 0 || isNegativeZero value = '-' : hexMagnitude (negate value)
  | otherwise = hexMagnitude value

hexMagnitude :: (RealFloat a) => a -> String
hexMagnitude value
  | value == 0 = "0x0p+0"
  | otherwise =
      case floatToDigits 2 value of
        (leading : bits, exponent') -> "0x" ++ show leading ++ hexFraction bits ++ "p" ++ show (exponent' - 1)
        ([], _) -> errorWithoutStackTrace "Numeric.showHFloat: no digits"

-- | Group the binary digits of the fraction into hexadecimal digits. A
-- fraction with only zero digits shows as nothing.
hexFraction :: [Int] -> String
hexFraction bits
  | allZero bits = ""
  | otherwise = '.' : hexDigits bits ""
  where
    allZero remaining =
      case remaining of
        [] -> True
        bit : more -> bit == 0 && allZero more

hexDigits :: [Int] -> ShowS
hexDigits bits =
  case bits of
    [] -> id
    [a] -> hexDigit a 0 0 0
    [a, b] -> hexDigit a b 0 0
    [a, b, c] -> hexDigit a b c 0
    a : b : c : d : more -> hexDigit a b c d . hexDigits more
  where
    hexDigit a b c d = showHex (8 * a + 4 * b + 2 * c + d)
