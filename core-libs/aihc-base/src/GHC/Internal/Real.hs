{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- remainderOfProduct and modulusOfProduct keep their arguments: each is a
-- NOINLINE call with the arity of its body.

module GHC.Internal.Real
  ( Fractional (..),
    Integral (..),
    Real (..),
    RealFrac (..),
    Rational,
    Ratio (..),
    denominator,
    divZeroError,
    even,
    fromIntegral,
    gcd,
    infinity,
    integralEnumFrom,
    integralEnumFromThen,
    integralEnumFromThenTo,
    integralEnumFromTo,
    lcm,
    notANumber,
    numerator,
    numericEnumFrom,
    numericEnumFromThen,
    numericEnumFromThenTo,
    numericEnumFromTo,
    odd,
    overflowError,
    ratioPrec,
    ratioPrec1,
    ratioZeroDenominatorError,
    realToFrac,
    reduce,
    showSigned,
    underflowError,
    (%),
    (^),
    (^%^),
    (^^),
    (^^%^^),
  )
where

import GHC.Internal.Base (modInt#, (.))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..), not, (&&))
import GHC.Internal.Enum (Bounded (..), Enum (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Exception.Type (divZeroException, overflowException, ratioZeroDenomException, underflowException)
import GHC.Internal.Int (Int (..), Int16 (..), Int32 (..), Int64 (..), Int8 (..))
import GHC.Internal.Integer (Integer (..), integerMul, integerQuotRem, integerRem, magnitudeRemWord#, wordToInteger)
import GHC.Internal.Num (Num (..))
import GHC.Prim
  ( Int#,
    Word#,
    divInt#,
    int16ToInt#,
    int2Word#,
    int32ToInt#,
    int64ToInt#,
    int8ToInt#,
    intToInt16#,
    intToInt32#,
    intToInt64#,
    intToInt8#,
    negateInt#,
    quotInt#,
    quotRemWord2#,
    quotWord#,
    raise#,
    remInt#,
    remWord#,
    timesWord2#,
    word16ToWord#,
    word2Int#,
    word32ToWord#,
    word64ToWord#,
    word8ToWord#,
    wordToWord16#,
    wordToWord32#,
    wordToWord64#,
    wordToWord8#,
    (+#),
    (-#),
    (<#),
    (==#),
  )
import GHC.Internal.Show (Show (..), ShowS, showChar, showParen, showString)
import GHC.Internal.Word (Word (..), Word16 (..), Word32 (..), Word64 (..), Word8 (..))
import GHC.Prim.Real (Fractional (..), Ratio (..), Rational)

-- | Numbers that map to a ratio of integers.
-- The type must also have 'Num' and 'Ord'.
class (Num a, Ord a) => Real a where
  -- | Give the exact value as a 'Rational'.
  toRational :: a -> Rational

-- | Integer types.
-- The law is @quot x y * y + rem x y == x@ for a non-zero y.
-- The law is @div x y * y + mod x y == x@ for a non-zero y.
class (Real a, Enum a) => Integral a where
  -- | Integer division. The result is truncated toward zero.
  -- A zero divisor raises an error.
  quot :: a -> a -> a
  -- | The remainder of 'quot'. The result has the sign of the dividend.
  -- A zero divisor raises an error.
  rem :: a -> a -> a
  -- | Integer division. The result is rounded toward minus infinity.
  -- A zero divisor raises an error.
  div :: a -> a -> a
  -- | The remainder of 'div'. The result has the sign of the divisor.
  -- A zero divisor raises an error.
  mod :: a -> a -> a
  -- | Give the pair of 'quot' and 'rem'.
  quotRem :: a -> a -> (a, a)
  -- | Give the pair of 'div' and 'mod'.
  divMod :: a -> a -> (a, a)
  -- | Convert the value to an 'Integer'.
  toInteger :: a -> Integer

  -- The defaults of GHC: an instance must define 'quotRem' and 'toInteger'.
  quot dividend divisor = case quotRem dividend divisor of (quotient, _) -> quotient
  rem dividend divisor = case quotRem dividend divisor of (_, remainder) -> remainder
  div dividend divisor = case divMod dividend divisor of (quotient, _) -> quotient
  mod dividend divisor = case divMod dividend divisor of (_, remainder) -> remainder
  divMod dividend divisor =
    case quotRem dividend divisor of
      (quotient, remainder) -> case signum remainder == negate (signum divisor) of
        True -> (quotient - 1, remainder + divisor)
        False -> (quotient, remainder)

infixl 7 `quot`, `rem`, `div`, `mod`

-- | Types with a whole part and a fraction part.
class (Real a, Fractional a) => RealFrac a where
  -- | Split a value into a whole part and a fraction.
  -- The fraction has the sign of the argument and its size is less than 1.
  properFraction :: (Integral b) => a -> (b, a)
  -- | Find the whole part. The result is the nearest integer toward zero.
  truncate :: (Integral b) => a -> b
  -- | Find the nearest integer. A tie goes to the even integer.
  round :: (Integral b) => a -> b
  -- | Find the smallest integer that is not less than the argument.
  ceiling :: (Integral b) => a -> b
  -- | Find the largest integer that is not more than the argument.
  floor :: (Integral b) => a -> b

  -- The defaults of GHC: an instance must define 'properFraction'.
  truncate value = case properFraction value of (integral, _) -> integral
  round value =
    case properFraction value of
      (integral, fraction) ->
        let away = case fraction < 0 of
              True -> integral - 1
              False -> integral + 1
         in case compare (abs fraction) 0.5 of
              LT -> integral
              EQ -> case even integral of
                True -> integral
                False -> away
              GT -> away
  ceiling value =
    case properFraction value of
      (integral, fraction) -> case fraction > 0 of
        True -> integral + 1
        False -> integral
  floor value =
    case properFraction value of
      (integral, fraction) -> case fraction < 0 of
        True -> integral - 1
        False -> integral

instance Real Int where
  toRational (I# value) = IS value :% IS 1#

instance Real Integer where
  toRational value = value :% 1

instance Integral Int where
  quot dividend divisor = firstOfPair (intQuotRem dividend divisor)
  rem dividend divisor = secondOfPair (intQuotRem dividend divisor)
  div = intDiv
  mod = intMod
  quotRem = intQuotRem
  divMod dividend divisor = (intDiv dividend divisor, intMod dividend divisor)

  toInteger (I# value) = IS value

instance Integral Integer where
  quot dividend divisor = firstOfPair (integerQuotRemChecked dividend divisor)
  rem = integerRemChecked
  div dividend divisor = firstOfPair (integerDivModChecked dividend divisor)
  mod = integerModChecked
  quotRem = integerQuotRemChecked
  divMod = integerDivModChecked

  toInteger value = value

instance Real Word8 where
  toRational value = toInteger value :% 1

instance Integral Word8 where
  quot (W8# left) (W8# right) = W8# (wordToWord8# (quotWord# (word8ToWord# left) (word8ToWord# right)))
  rem (W8# left) (W8# right) = W8# (wordToWord8# (remWord# (word8ToWord# left) (word8ToWord# right)))
  div = quot
  mod = rem
  quotRem left right = (quot left right, rem left right)
  divMod left right = (quot left right, rem left right)
  toInteger (W8# value) = IS (word2Int# (word8ToWord# value))

instance Real Word16 where
  toRational value = toInteger value :% 1

instance Integral Word16 where
  quot (W16# left) (W16# right) = W16# (wordToWord16# (quotWord# (word16ToWord# left) (word16ToWord# right)))
  rem (W16# left) (W16# right) = W16# (wordToWord16# (remWord# (word16ToWord# left) (word16ToWord# right)))
  div = quot
  mod = rem
  quotRem left right = (quot left right, rem left right)
  divMod left right = (quot left right, rem left right)
  toInteger (W16# value) = IS (word2Int# (word16ToWord# value))

instance Real Word32 where
  toRational value = toInteger value :% 1

instance Integral Word32 where
  quot (W32# left) (W32# right) = W32# (wordToWord32# (quotWord# (word32ToWord# left) (word32ToWord# right)))
  rem (W32# left) (W32# right) = W32# (wordToWord32# (remWord# (word32ToWord# left) (word32ToWord# right)))
  div = quot
  mod = rem
  quotRem left right = (quot left right, rem left right)
  divMod left right = (quot left right, rem left right)
  toInteger (W32# value) = IS (word2Int# (word32ToWord# value))

instance Real Word64 where
  toRational value = toInteger value :% 1

instance Integral Word64 where
  quot (W64# left) (W64# right) = W64# (wordToWord64# (quotWord# (word64ToWord# left) (word64ToWord# right)))
  rem (W64# left) (W64# right) = W64# (wordToWord64# (remWord# (word64ToWord# left) (word64ToWord# right)))
  div = quot
  mod = rem
  quotRem left right = (quot left right, rem left right)
  divMod left right = (quot left right, rem left right)
  toInteger (W64# value) = wordToInteger (word64ToWord# value)

instance Real Word where
  toRational value = toInteger value :% 1

instance Integral Word where
  quot (W# left) (W# right) = W# (quotWord# left right)
  rem (W# left) (W# right) = W# (remWord# left right)
  div = quot
  mod = rem
  quotRem left right = (quot left right, rem left right)
  divMod left right = (quot left right, rem left right)
  toInteger (W# value) = wordToInteger value

instance Real Int8 where
  toRational value = toInteger value :% 1

instance Integral Int8 where
  quot left right = int8FromInt (quot (int8ToInt left) (int8ToInt right))
  rem left right = int8FromInt (rem (int8ToInt left) (int8ToInt right))
  div left right = int8FromInt (div (int8ToInt left) (int8ToInt right))
  mod left right = int8FromInt (mod (int8ToInt left) (int8ToInt right))
  quotRem left right = (quot left right, rem left right)
  divMod left right = (div left right, mod left right)
  toInteger value = toInteger (int8ToInt value)

int8ToInt :: Int8 -> Int
int8ToInt (I8# value) = I# (int8ToInt# value)

int8FromInt :: Int -> Int8
int8FromInt (I# value) = I8# (intToInt8# value)

instance Real Int16 where
  toRational value = toInteger value :% 1

instance Integral Int16 where
  quot left right = int16FromInt (quot (int16ToInt left) (int16ToInt right))
  rem left right = int16FromInt (rem (int16ToInt left) (int16ToInt right))
  div left right = int16FromInt (div (int16ToInt left) (int16ToInt right))
  mod left right = int16FromInt (mod (int16ToInt left) (int16ToInt right))
  quotRem left right = (quot left right, rem left right)
  divMod left right = (div left right, mod left right)
  toInteger value = toInteger (int16ToInt value)

int16ToInt :: Int16 -> Int
int16ToInt (I16# value) = I# (int16ToInt# value)

int16FromInt :: Int -> Int16
int16FromInt (I# value) = I16# (intToInt16# value)

instance Real Int32 where
  toRational value = toInteger value :% 1

instance Integral Int32 where
  quot left right = int32FromInt (quot (int32ToInt left) (int32ToInt right))
  rem left right = int32FromInt (rem (int32ToInt left) (int32ToInt right))
  div left right = int32FromInt (div (int32ToInt left) (int32ToInt right))
  mod left right = int32FromInt (mod (int32ToInt left) (int32ToInt right))
  quotRem left right = (quot left right, rem left right)
  divMod left right = (div left right, mod left right)
  toInteger value = toInteger (int32ToInt value)

int32ToInt :: Int32 -> Int
int32ToInt (I32# value) = I# (int32ToInt# value)

int32FromInt :: Int -> Int32
int32FromInt (I# value) = I32# (intToInt32# value)

instance Real Int64 where
  toRational value = toInteger value :% 1

instance Integral Int64 where
  quot left right = int64FromInt (quot (int64ToInt left) (int64ToInt right))
  rem left right = int64FromInt (rem (int64ToInt left) (int64ToInt right))
  div left right = int64FromInt (div (int64ToInt left) (int64ToInt right))
  mod left right = int64FromInt (mod (int64ToInt left) (int64ToInt right))
  quotRem left right = (quot left right, rem left right)
  divMod left right = (div left right, mod left right)
  toInteger value = toInteger (int64ToInt value)

int64ToInt :: Int64 -> Int
int64ToInt (I64# value) = I# (int64ToInt# value)

int64FromInt :: Int -> Int64
int64FromInt (I# value) = I64# (intToInt64# value)

-- | 'quotRem' on 'Int' with the two checks the primops do not make: a
-- zero divisor raises 'DivideByZero', and @minBound `quot` (-1)@ raises
-- 'Overflow' while its remainder is zero, as in GHC.
intQuotRem :: Int -> Int -> (Int, Int)
intQuotRem (I# dividend) (I# divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      case (==#) divisor (negateInt# 1#) of
        1# ->
          -- The only value whose negation is itself, apart from zero, is
          -- minBound.
          case (==#) dividend (negateInt# dividend) of
            1# ->
              case dividend of
                0# -> (I# 0#, I# 0#)
                _ -> (overflowError, I# 0#)
            _ -> (I# (negateInt# dividend), I# 0#)
        _ -> (I# (quotInt# dividend divisor), I# (remInt# dividend divisor))

-- | 'div' on 'Int' with the primop. A zero divisor raises 'DivideByZero',
-- and @minBound `div` (-1)@ raises 'Overflow', as in GHC.
intDiv :: Int -> Int -> Int
intDiv (I# dividend) (I# divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      case (==#) divisor (negateInt# 1#) of
        1# ->
          case (==#) dividend (negateInt# dividend) of
            1# ->
              case dividend of
                0# -> I# 0#
                _ -> overflowError
            _ -> I# (negateInt# dividend)
        _ -> I# (divInt# dividend divisor)
{-# INLINE intDiv #-}

-- | 'mod' on 'Int' with the primop. A zero divisor raises 'DivideByZero'.
-- The remainder has the sign of the divisor.
intMod :: Int -> Int -> Int
intMod (I# dividend) (I# divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      case (==#) divisor (negateInt# 1#) of
        1# -> I# 0#
        _ -> I# (modInt# dividend divisor)
{-# INLINE intMod #-}

-- | A value that raises the 'DivideByZero' exception when the program evaluates it.
divZeroError :: a
divZeroError = raise# divZeroException

-- | A value that raises the 'Overflow' exception when the program evaluates it.
overflowError :: a
overflowError = raise# overflowException

-- | A value that raises the 'Underflow' exception when the program evaluates it.
underflowError :: a
underflowError = raise# underflowException

-- | 'quotRem' on 'Integer'. A zero divisor raises 'DivideByZero'. Two small
-- values use the primops, and other values use the magnitude division. The
-- body is large, thus each use stays a call.
integerQuotRemChecked :: Integer -> Integer -> (Integer, Integer)
integerQuotRemChecked (IS dividend) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      case (==#) divisor (negateInt# 1#) of
        -- The quotient of the minimum Int and -1 is not an 'IS' value.
        1# -> integerQuotRem (IS dividend) (IS divisor)
        _ -> (IS (quotInt# dividend divisor), IS (remInt# dividend divisor))
integerQuotRemChecked _ (IS 0#) = divZeroError
integerQuotRemChecked dividend divisor = integerQuotRem dividend divisor
{-# NOINLINE integerQuotRemChecked #-}

-- | A remainder without a quotient. A zero divisor raises 'DivideByZero'.
-- A small divisor uses one word remainder of the magnitude. The magnitude
-- of a big numerator is always more than the magnitude of a small divisor.
integerRemChecked :: Integer -> Integer -> Integer
integerRemChecked (IS dividend) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      case divisor ==# negateInt# 1# of
        1# -> IS 0#
        _ -> IS (remInt# dividend divisor)
integerRemChecked (IP magnitude) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ -> IS (word2Int# (magnitudeRemWord# magnitude (absoluteWord# divisor)))
integerRemChecked (IN magnitude) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ -> IS (negateInt# (word2Int# (magnitudeRemWord# magnitude (absoluteWord# divisor))))
integerRemChecked dividend divisor = integerRem dividend divisor

-- | Compute a modulus without a quotient. The result has the divisor sign.
integerModChecked :: Integer -> Integer -> Integer
integerModChecked (IS dividend) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      case divisor ==# negateInt# 1# of
        1# -> IS 0#
        _ ->
          let remainder = remInt# dividend divisor
           in case remainder of
                0# -> IS 0#
                _ ->
                  case (remainder <# 0#) ==# (divisor <# 0#) of
                    1# -> IS remainder
                    _ -> IS (remainder +# divisor)
integerModChecked (IP magnitude) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      let remainder = word2Int# (magnitudeRemWord# magnitude (absoluteWord# divisor))
       in case remainder of
            0# -> IS 0#
            _ ->
              case divisor <# 0# of
                1# -> IS (divisor +# remainder)
                _ -> IS remainder
integerModChecked (IN magnitude) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      let remainder = word2Int# (magnitudeRemWord# magnitude (absoluteWord# divisor))
       in case remainder of
            0# -> IS 0#
            _ ->
              case divisor <# 0# of
                1# -> IS (negateInt# remainder)
                _ -> IS (divisor -# remainder)
integerModChecked dividend divisor =
  case integerRem dividend divisor of
    remainder ->
      case signum remainder == negate (signum divisor) of
        True -> remainder + divisor
        False -> remainder

-- | The remainder of a product. Two small factors and a small divisor do
-- not allocate the product. The remainder has the sign of the product.
integerMulRemChecked :: Integer -> Integer -> Integer -> Integer
integerMulRemChecked (IS left) (IS right) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      let remainder = word2Int# (productRemainderWord# left right divisor)
       in case (left <# 0#) ==# (right <# 0#) of
            1# -> IS remainder
            _ -> IS (negateInt# remainder)
integerMulRemChecked left right divisor = remainderOfProduct (integerMul left right) divisor

-- | The modulus of a product. Two small factors and a small divisor do
-- not allocate the product. The result has the divisor sign.
integerMulModChecked :: Integer -> Integer -> Integer -> Integer
integerMulModChecked (IS left) (IS right) (IS divisor) =
  case divisor of
    0# -> divZeroError
    _ ->
      let remainder = word2Int# (productRemainderWord# left right divisor)
       in case remainder of
            0# -> IS 0#
            _ ->
              case (left <# 0#) ==# (right <# 0#) of
                1# ->
                  case divisor <# 0# of
                    1# -> IS (divisor +# remainder)
                    _ -> IS remainder
                _ ->
                  case divisor <# 0# of
                    1# -> IS (negateInt# remainder)
                    _ -> IS (divisor -# remainder)
integerMulModChecked left right divisor = modulusOfProduct (integerMul left right) divisor

-- | The remainder of the magnitude of a product and the magnitude of a
-- nonzero divisor. The remainder is less than 2^63, thus it is an 'Int#'.
productRemainderWord# :: Int# -> Int# -> Int# -> Word#
productRemainderWord# left right divisor =
  let divisorMagnitude = absoluteWord# divisor
   in case timesWord2# (absoluteWord# left) (absoluteWord# right) of
        (# high, low #) ->
          case quotRemWord2# (remWord# high divisorMagnitude) low divisorMagnitude of
            (# _, remainder #) -> remainder

-- | The general paths of the product functions. The calls must stay calls:
-- an inlined copy gives the rules below the same application again, and
-- the rule would then call the product function again.
remainderOfProduct :: Integer -> Integer -> Integer
remainderOfProduct product divisor = integerRemChecked product divisor
{-# NOINLINE remainderOfProduct #-}

modulusOfProduct :: Integer -> Integer -> Integer
modulusOfProduct product divisor = integerModChecked product divisor
{-# NOINLINE modulusOfProduct #-}

-- A modular product is frequent in number theory code. The product of two
-- small values is often too large for 'IS', and the rules then remove an
-- 'IP' or 'IN' value and its byte array.
{-# RULES
"integerRemChecked/integerMul" forall left right divisor. integerRemChecked (integerMul left right) divisor = integerMulRemChecked left right divisor
"integerModChecked/integerMul" forall left right divisor. integerModChecked (integerMul left right) divisor = integerMulModChecked left right divisor
  #-}

-- | The magnitude of an 'Int#' as a 'Word#'. The magnitude of the minimum
-- Int is 2^63, and it is correct as a word.
absoluteWord# :: Int# -> Word#
absoluteWord# value =
  case value <# 0# of
    1# -> int2Word# (negateInt# value)
    _ -> int2Word# value

-- | 'divMod' on 'Integer'. The remainder has the sign of the divisor. The
-- body is large, thus each use stays a call.
integerDivModChecked :: Integer -> Integer -> (Integer, Integer)
integerDivModChecked dividend divisor =
  case integerQuotRemChecked dividend divisor of
    (quotient, divisionRemainder) ->
      case signum divisionRemainder == negate (signum divisor) of
        True -> (quotient - 1, divisionRemainder + divisor)
        False -> (quotient, divisionRemainder)
{-# NOINLINE integerDivModChecked #-}

firstOfPair :: (a, b) -> a
firstOfPair (first, _) = first

secondOfPair :: (a, b) -> b
secondOfPair (_, second) = second

instance (Eq a) => Eq (Ratio a) where
  (==) = equalRatio
  left /= right = not (left == right)

equalRatio :: (Eq a) => Ratio a -> Ratio a -> Bool
equalRatio (leftNumerator :% leftDenominator) (rightNumerator :% rightDenominator) =
  leftNumerator == rightNumerator && leftDenominator == rightDenominator

instance (Integral a) => Ord (Ratio a) where
  compare = compareRatio
  left < right = ratioLessBy compare left right
  left <= right = ratioLessOrEqualBy compare left right
  left > right = ratioGreaterBy compare left right
  left >= right = ratioGreaterOrEqualBy compare left right
  max = ratioMaxBy compare
  min = ratioMinBy compare

compareRatio :: (Integral a) => Ratio a -> Ratio a -> Ordering
compareRatio (leftNumerator :% leftDenominator) (rightNumerator :% rightDenominator) =
  compare (leftNumerator * rightDenominator) (rightNumerator * leftDenominator)

ratioLessBy :: (a -> a -> Ordering) -> a -> a -> Bool
ratioLessBy comparison left right =
  case comparison left right of
    LT -> True
    _ -> False

ratioLessOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
ratioLessOrEqualBy comparison left right =
  case comparison left right of
    GT -> False
    _ -> True

ratioGreaterBy :: (a -> a -> Ordering) -> a -> a -> Bool
ratioGreaterBy comparison left right =
  case comparison left right of
    GT -> True
    _ -> False

ratioGreaterOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
ratioGreaterOrEqualBy comparison left right =
  case comparison left right of
    LT -> False
    _ -> True

ratioMaxBy :: (a -> a -> Ordering) -> a -> a -> a
ratioMaxBy comparison left right =
  case comparison left right of
    GT -> left
    _ -> right

ratioMinBy :: (a -> a -> Ordering) -> a -> a -> a
ratioMinBy comparison left right =
  case comparison left right of
    GT -> right
    _ -> left

instance (Integral a) => Num (Ratio a) where
  (+) = addRatio
  (-) = subtractRatio
  (*) = multiplyRatio
  negate = negateRatio
  abs = absRatio
  signum = signumRatio
  fromInteger value = fromInteger value :% 1

addRatio :: (Integral a) => Ratio a -> Ratio a -> Ratio a
addRatio (leftNumerator :% leftDenominator) (rightNumerator :% rightDenominator) =
  reduce
    (leftNumerator * rightDenominator + rightNumerator * leftDenominator)
    (leftDenominator * rightDenominator)

subtractRatio :: (Integral a) => Ratio a -> Ratio a -> Ratio a
subtractRatio (leftNumerator :% leftDenominator) (rightNumerator :% rightDenominator) =
  reduce
    (leftNumerator * rightDenominator - rightNumerator * leftDenominator)
    (leftDenominator * rightDenominator)

multiplyRatio :: (Integral a) => Ratio a -> Ratio a -> Ratio a
multiplyRatio (leftNumerator :% leftDenominator) (rightNumerator :% rightDenominator) =
  reduce (leftNumerator * rightNumerator) (leftDenominator * rightDenominator)

negateRatio :: (Num a) => Ratio a -> Ratio a
negateRatio (valueNumerator :% valueDenominator) = negate valueNumerator :% valueDenominator

absRatio :: (Num a) => Ratio a -> Ratio a
absRatio (valueNumerator :% valueDenominator) = abs valueNumerator :% valueDenominator

signumRatio :: (Num a) => Ratio a -> Ratio a
signumRatio (valueNumerator :% _) = signum valueNumerator :% 1

instance (Integral a) => Fractional (Ratio a) where
  (/) = divideRatio
  recip = reciprocalRatio
  fromRational = ratioFromRational

divideRatio :: (Integral a) => Ratio a -> Ratio a -> Ratio a
divideRatio (leftNumerator :% leftDenominator) (rightNumerator :% rightDenominator) =
  (leftNumerator * rightDenominator) % (leftDenominator * rightNumerator)

reciprocalRatio :: (Integral a) => Ratio a -> Ratio a
reciprocalRatio (valueNumerator :% valueDenominator) =
  case valueNumerator == 0 of
    True -> ratioZeroDenominatorError
    False ->
      case valueNumerator < 0 of
        True -> negate valueDenominator :% negate valueNumerator
        False -> valueDenominator :% valueNumerator

ratioFromRational :: (Integral a) => Rational -> Ratio a
ratioFromRational (valueNumerator :% valueDenominator) = fromInteger valueNumerator % fromInteger valueDenominator

instance (Integral a) => Real (Ratio a) where
  toRational = ratioToRational

ratioToRational :: (Integral a) => Ratio a -> Rational
ratioToRational (valueNumerator :% valueDenominator) = toInteger valueNumerator :% toInteger valueDenominator

instance (Integral a) => RealFrac (Ratio a) where
  properFraction = ratioProperFraction
  truncate value = firstOfPair (ratioProperFraction value)
  round = ratioRound
  ceiling = ratioCeiling
  floor = ratioFloor

ratioProperFraction :: (Integral a, Integral b) => Ratio a -> (b, Ratio a)
ratioProperFraction (valueNumerator :% valueDenominator) =
  case quotRem valueNumerator valueDenominator of
    (quotient, fractionRemainder) -> (fromInteger (toInteger quotient), fractionRemainder :% valueDenominator)

ratioRound :: (Integral a, Integral b) => Ratio a -> b
ratioRound value =
  case ratioProperFraction value of
    (integral, roundRemainder) ->
      case compare (abs roundRemainder + abs roundRemainder) 1 of
        LT -> integral
        EQ ->
          case even integral of
            True -> integral
            False -> integral + ratioDirection roundRemainder
        GT -> integral + ratioDirection roundRemainder

ratioCeiling :: (Integral a, Integral b) => Ratio a -> b
ratioCeiling value =
  case ratioProperFraction value of
    (integral, ceilingRemainder) ->
      case ceilingRemainder > 0 of
        True -> integral + 1
        False -> integral

ratioFloor :: (Integral a, Integral b) => Ratio a -> b
ratioFloor value =
  case ratioProperFraction value of
    (integral, floorRemainder) ->
      case floorRemainder < 0 of
        True -> integral - 1
        False -> integral

ratioDirection :: (Integral a, Num b) => Ratio a -> b
ratioDirection value =
  case value < 0 of
    True -> negate 1
    False -> 1

instance (Integral a) => Enum (Ratio a) where
  succ value = value + 1
  pred value = value - 1
  toEnum value = fromIntegral value :% 1
  fromEnum value = fromInteger (truncate value)
  enumFrom value = numericEnumFromThen value (value + 1)
  enumFromThen = numericEnumFromThen
  enumFromTo first = numericEnumFromThenTo first (first + 1)
  enumFromThenTo = numericEnumFromThenTo

infixl 7 %

-- | Make a ratio from a numerator and a denominator.
-- The result is in lowest terms and its denominator is positive.
-- A denominator of zero raises the 'RatioZeroDenominator' exception.
(%) :: (Integral a) => a -> a -> Ratio a
valueNumerator % valueDenominator = reduce (valueNumerator * signum valueDenominator) (abs valueDenominator)

-- | Divide the numerator and the denominator by their 'gcd'.
-- It does not change the signs.
-- A denominator of zero raises the 'RatioZeroDenominator' exception.
reduce :: (Integral a) => a -> a -> Ratio a
reduce _ 0 = ratioZeroDenominatorError
reduce valueNumerator valueDenominator =
  case gcd valueNumerator valueDenominator of
    divisor -> quot valueNumerator divisor :% quot valueDenominator divisor

-- | The 'Rational' value @1 :% 0@. GHC uses it for an infinite value.
infinity :: Rational
infinity = 1 :% 0

-- | The 'Rational' value @0 :% 0@. GHC uses it for a NaN value.
notANumber :: Rational
notANumber = 0 :% 0

-- | Get the numerator of a ratio.
numerator :: Ratio a -> a
numerator (value :% _) = value

-- | Get the denominator of a ratio.
denominator :: Ratio a -> a
denominator (_ :% value) = value

-- | A value that raises the 'RatioZeroDenominator' exception when the program evaluates it.
ratioZeroDenominatorError :: a
ratioZeroDenominatorError = raise# ratioZeroDenomException

-- | The precedence of the @:%@ operator in a shown 'Ratio'.
ratioPrec :: Int
ratioPrec = 7

-- | The precedence of an argument of the @:%@ operator in a shown 'Ratio'.
ratioPrec1 :: Int
ratioPrec1 = ratioPrec + 1

-- | Show a signed value. Put a negative value in parentheses when the
-- precedence is more than 6.
showSigned :: (Real a) => (a -> ShowS) -> Int -> a -> ShowS
showSigned showPositive precedence value =
  case value < 0 of
    True -> showParen (precedence > 6) (showChar '-' . showPositive (negate value))
    False -> showPositive value

-- | Convert an integer type to any number type.
-- The result can lose information if the target type is smaller.
fromIntegral :: (Integral a, Num b) => a -> b
fromIntegral value = fromInteger (toInteger value)

-- | Convert through 'Rational'. "GHC.Float" and "Foreign.C.Types" have
-- rules for floating point types, because a 'Rational' has no NaN. The
-- pragma keeps each call until phase 1, thus the rules can fire on it.
realToFrac :: (Real a, Fractional b) => a -> b
realToFrac value = fromRational (toRational value)
{-# NOINLINE [1] realToFrac #-}

-- | Return 'True' if the argument is divisible by 2.
even :: (Integral a) => a -> Bool
even value = rem value 2 == 0

-- | Return 'True' if the argument is not divisible by 2.
odd :: (Integral a) => a -> Bool
odd value = not (even value)

-- | The greatest common divisor of two integers.
-- The result is not negative if the program can represent it.
-- For a bounded type, @gcd minBound 0@ is @minBound@, because the positive value does not fit.
-- @gcd 0 0@ is 0.
gcd :: (Integral a) => a -> a -> a
gcd left right = gcdPositive (abs left) (abs right)

gcdPositive :: (Integral a) => a -> a -> a
gcdPositive left right =
  case right == 0 of
    True -> left
    False -> gcdPositive right (rem left right)

-- | The least common multiple of two integers.
-- The result is not negative if the program can represent it.
-- For a bounded type, @lcm minBound 1@ is @minBound@, because the positive value does not fit.
-- The result is 0 if one argument is 0.
lcm :: (Integral a) => a -> a -> a
lcm _ 0 = 0
lcm 0 _ = 0
lcm left right = abs (quot left (gcd left right) * right)

infixr 8 ^, ^^

-- | Raise a number to a non-negative integer power.
-- A negative exponent raises an error.
(^) :: (Num a, Integral b) => a -> b -> a
base ^ exponent =
  case exponent < 0 of
    True -> negativeExponentError
    False -> positivePower base exponent 1

positivePower :: (Num a, Integral b) => a -> b -> a -> a
positivePower base exponent accumulator =
  case exponent == 0 of
    True -> accumulator
    False ->
      case quotRem exponent 2 of
        (halfExponent, powerRemainder) ->
          case powerRemainder == 0 of
            True -> positivePower (base * base) halfExponent accumulator
            False -> positivePower (base * base) halfExponent (accumulator * base)

-- | Raise a number to an integer power.
-- A negative exponent gives the reciprocal of the positive power.
-- The program must be able to represent the positive value of the exponent.
-- For example, a bounded exponent of @minBound@ raises the error of a negative exponent.
-- Use an 'Integer' exponent to avoid this limit.
(^^) :: (Fractional a, Integral b) => a -> b -> a
base ^^ exponent =
  case exponent < 0 of
    True -> recip (base ^ negate exponent)
    False -> base ^ exponent

-- | The power of a 'Rational' with a non-negative exponent.
(^%^) :: (Integral a) => Rational -> a -> Rational
(valueNumerator :% valueDenominator) ^%^ exponent =
  case compare exponent 0 of
    LT -> negativeExponentError
    EQ -> 1 :% 1
    GT -> (valueNumerator ^ exponent) :% (valueDenominator ^ exponent)

-- | The power of a 'Rational' with an exponent of each sign.
(^^%^^) :: (Integral a) => Rational -> a -> Rational
(valueNumerator :% valueDenominator) ^^%^^ exponent =
  case compare exponent 0 of
    GT -> (valueNumerator ^ exponent) :% (valueDenominator ^ exponent)
    EQ -> 1 :% 1
    LT ->
      case compare valueNumerator 0 of
        GT -> (valueDenominator ^ negate exponent) :% (valueNumerator ^ negate exponent)
        EQ -> ratioZeroDenominatorError
        LT ->
          let powerNumerator = valueDenominator ^ negate exponent
              powerDenominator = negate valueNumerator ^ negate exponent
           in case even exponent of
                True -> powerNumerator :% powerDenominator
                False -> negate powerNumerator :% powerDenominator

negativeExponentError :: a
negativeExponentError = errorWithoutStackTrace "Negative exponent"

-- | The 'enumFrom' method of an 'Integral' type, through 'Integer'.
-- The list goes from the given value up to 'maxBound' in steps of one.
integralEnumFrom :: (Integral a, Bounded a) => a -> [a]
integralEnumFrom first = integralEnumFromTo first maxBound

-- | The 'enumFromThen' method of an 'Integral' type, through 'Integer'. The
-- list stops at the bound in the direction of the step.
integralEnumFromThen :: (Integral a, Bounded a) => a -> a -> [a]
integralEnumFromThen first second =
  integralEnumFromThenTo first second (if second >= first then maxBound else minBound)

-- | The 'enumFromTo' method of an 'Integral' type, through 'Integer'.
integralEnumFromTo :: (Integral a) => a -> a -> [a]
integralEnumFromTo first last = [fromInteger value | value <- enumFromTo (toInteger first) (toInteger last)]

-- | The 'enumFromThenTo' method of an 'Integral' type, through 'Integer'.
integralEnumFromThenTo :: (Integral a) => a -> a -> a -> [a]
integralEnumFromThenTo first second last =
  [fromInteger value | value <- enumFromThenTo (toInteger first) (toInteger second) (toInteger last)]

-- | The infinite list that starts with the value.
-- Each next value is the previous value plus one.
numericEnumFrom :: (Fractional a) => a -> [a]
numericEnumFrom first = first : numericEnumFrom (first + 1)

-- | The list of every value from the first value to the last value, in steps
-- of one. The last value has a tolerance of one half step, as GHC does.
numericEnumFromTo :: (Ord a, Fractional a) => a -> a -> [a]
numericEnumFromTo first = numericEnumFromThenTo first (first + 1)

-- | The infinite list that starts with the two values.
-- Each next value is the previous value plus the difference of the first two values.
numericEnumFromThen :: (Fractional a) => a -> a -> [a]
numericEnumFromThen first second = first : numericEnumFromThen second (second + (second - first))

-- | The list of every value from the first value to the last value, in steps
-- of the difference of the first two values. The last value has a tolerance of
-- one half step, as GHC does.
numericEnumFromThenTo :: (Ord a, Fractional a) => a -> a -> a -> [a]
numericEnumFromThenTo first second last = go first
  where
    step = second - first
    limit = last + step / 2

    go value =
      case step >= 0 of
        True ->
          case value <= limit of
            True -> value : go (value + step)
            False -> []
        False ->
          case value >= limit of
            True -> value : go (value + step)
            False -> []

instance (Show a) => Show (Ratio a) where
  showsPrec precedence value =
    showParen
      (precedence > 7)
      (showsPrec 8 (numerator value) . showString " % " . showsPrec 8 (denominator value))
