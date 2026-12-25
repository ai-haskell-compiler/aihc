{-# LANGUAGE MagicHash #-}

-- | Floating-point types, the classes for them, and the functions that convert and format them.
module GHC.Internal.Float
  ( Double (..),
    Float (..),
    FFFormat (..),
    Floating (..),
    RealFloat (..),
    castDoubleToWord64,
    castFloatToWord32,
    castWord32ToFloat,
    castWord64ToDouble,
    stgDoubleToWord64,
    stgFloatToWord32,
    stgWord32ToFloat,
    stgWord64ToDouble,
    double2Float,
    double2Int,
    float2Double,
    expt,
    float2Int,
    int2Double,
    int2Float,
    isDoubleDenormalized,
    isDoubleFinite,
    isDoubleInfinite,
    isDoubleNaN,
    isDoubleNegativeZero,
    isFloatDenormalized,
    isFloatFinite,
    isFloatInfinite,
    isFloatNaN,
    isFloatNegativeZero,
    rationalToDouble,
    rationalToFloat,
    floatToDigits,
    formatRealFloat,
    formatRealFloatAlt,
    roundTo,
    showFloat,
    showSignedFloat,
  )
where

import GHC.Internal.Data.Bool (Bool (..), not, otherwise, (&&), (||))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Int (Int (..))
import GHC.Internal.Base (Maybe (..), String, id, (++), (.))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Integer (Integer (..), integerToInt#)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (quot, quotRem)
import GHC.Prim (Int#, Word#, int2Word#)
import GHC.Prim
  ( Double#,
    Float#,
    Int#,
    Word#,
    Word32#,
    Word64#,
    acosDouble#,
    acosFloat#,
    acoshDouble#,
    acoshFloat#,
    and#,
    andI#,
    asinDouble#,
    asinFloat#,
    asinhDouble#,
    asinhFloat#,
    expm1Double#,
    expm1Float#,
    log1pDouble#,
    log1pFloat#,
    atanDouble#,
    atanFloat#,
    atanhDouble#,
    atanhFloat#,
    castDoubleToWord64#,
    castFloatToWord32#,
    castWord32ToFloat#,
    castWord64ToDouble#,
    cosDouble#,
    cosFloat#,
    coshDouble#,
    coshFloat#,
    divideFloat#,
    double2Float#,
    double2Int#,
    eqFloat#,
    eqWord#,
    expDouble#,
    expFloat#,
    fabsDouble#,
    fabsFloat#,
    float2Double#,
    float2Int#,
    gtFloat#,
    int2Double#,
    int2Float#,
    int2Word#,
    logDouble#,
    logFloat#,
    ltFloat#,
    minusFloat#,
    negateDouble#,
    negateFloat#,
    orI#,
    or#,
    plusFloat#,
    powerFloat#,
    sinDouble#,
    sinFloat#,
    sinhDouble#,
    sinhFloat#,
    sqrtDouble#,
    sqrtFloat#,
    tanDouble#,
    tanFloat#,
    tanhDouble#,
    tanhFloat#,
    timesFloat#,
    uncheckedShiftL#,
    uncheckedShiftRL#,
    word2Int#,
    word32ToWord#,
    word64ToWord#,
    wordToWord32#,
    wordToWord64#,
    (*#),
    (*##),
    (**##),
    (+#),
    (+##),
    (-#),
    (-##),
    (/##),
    (<##),
    (==#),
    (==##),
    (>#),
    (>##),
  )
import GHC.Prim.Enum (Enum (..))
import GHC.Internal.Real (Fractional (..), Integral (..), Rational, Real (..), RealFrac (..), denominator, even, fromIntegral, numerator, numericEnumFrom, numericEnumFromThen, numericEnumFromThenTo, numericEnumFromTo, realToFrac, (%), (^), (^^))
import GHC.Internal.Show (Show (..), ShowS, intToDigit, showChar, showList__, showParen, showString, shows)
import GHC.Types (Double (..), Float (..), Ordering (..))
import GHC.Internal.Word (Word32 (..), Word64 (..))

-- | Trigonometric and transcendental operations.
class (Fractional a) => Floating a where
  -- | The ratio of the circumference of a circle to its diameter.
  pi :: a
  -- | The exponential function. @exp x@ is e raised to the power x.
  exp :: a -> a
  -- | The natural logarithm. For a real type, @log 0@ is minus infinity.
  -- A negative argument gives NaN.
  log :: a -> a
  -- | The square root. For a real type, a negative argument gives NaN.
  sqrt :: a -> a
  -- | Raise the first argument to the power of the second argument.
  (**) :: a -> a -> a
  -- | @logBase b x@ is the logarithm of x in the base b.
  logBase :: a -> a -> a
  -- | The sine function. The argument is in radians.
  sin :: a -> a
  -- | The cosine function. The argument is in radians.
  cos :: a -> a
  -- | The tangent function. The argument is in radians.
  tan :: a -> a
  -- | The inverse of 'sin'. The result is in radians.
  asin :: a -> a
  -- | The inverse of 'cos'. The result is in radians.
  acos :: a -> a
  -- | The inverse of 'tan'. The result is in radians.
  atan :: a -> a
  -- | The hyperbolic sine function.
  sinh :: a -> a
  -- | The hyperbolic cosine function.
  cosh :: a -> a
  -- | The hyperbolic tangent function.
  tanh :: a -> a
  -- | The inverse of 'sinh'.
  asinh :: a -> a
  -- | The inverse of 'cosh'.
  acosh :: a -> a
  -- | The inverse of 'tanh'.
  atanh :: a -> a
  -- | @log1p x@ is @log (1 + x)@. It is more exact when x is near 0.
  log1p :: a -> a
  -- | @expm1 x@ is @exp x - 1@. It is more exact when x is near 0.
  expm1 :: a -> a
  -- | @log1pexp x@ is @log (1 + exp x)@. It is more exact for a large x.
  log1pexp :: a -> a
  -- | @log1mexp x@ is @log (1 - exp x)@ for a negative x.
  -- It is more exact when x is near 0.
  log1mexp :: a -> a

  -- The other defaults of GHC: an instance must define 'pi', 'exp', 'log',
  -- 'sin', 'cos', 'asin', 'acos', 'atan', 'sinh', 'cosh', 'asinh', 'acosh',
  -- and 'atanh'.
  x ** y = exp (log x * y)
  logBase x y = log y / log x
  sqrt x = x ** 0.5
  tan x = sin x / cos x
  tanh x = sinh x / cosh x
  log1p x = log (1 + x)
  expm1 x = exp x - 1
  log1pexp x = log1p (exp x)
  log1mexp x = log1p (negate (exp x))

infixr 8 **

-- | Machine-independent decomposition of real floating-point values.
class (RealFrac a, Floating a) => RealFloat a where
  -- | The base of the representation. The argument is not evaluated.
  -- The value is 2 for the IEEE types.
  floatRadix :: a -> Integer
  -- | The number of base 'floatRadix' digits in the significand.
  -- The argument is not evaluated.
  floatDigits :: a -> Int
  -- | The lowest and highest value of the exponent.
  -- The argument is not evaluated.
  floatRange :: a -> (Int, Int)
  -- | Split a value into a significand and an exponent.
  -- @decodeFloat 0@ is @(0, 0)@.
  -- Use 'encodeFloat' to join the two parts again.
  decodeFloat :: a -> (Integer, Int)
  -- | Make a value from a significand and an exponent.
  -- This function is the inverse of 'decodeFloat'.
  encodeFloat :: Integer -> Int -> a
  -- | The exponent of the argument when you write it as 'significand' times
  -- the radix raised to this exponent. It is the second part of 'decodeFloat'
  -- plus 'floatDigits'. The result is 0 when the argument is 0.
  exponent :: a -> Int
  -- | The first part of 'decodeFloat', scaled. A finite value that is not 0
  -- gives a result with a magnitude of at least 0.5 and less than 1.
  -- The result has the sign of the argument. The result is 0 when the argument is 0.
  significand :: a -> a
  -- | @scaleFloat n x@ multiplies x by the radix raised to the power n.
  -- The class default gives x when x is 0, NaN, or infinite.
  -- The instances for 'Float' and 'Double' compute x times 2 raised to the power n.
  -- Thus the result can be NaN when that factor overflows to infinity or underflows to 0.
  scaleFloat :: Int -> a -> a
  -- | Return 'True' if the value is NaN (not a number).
  isNaN :: a -> Bool
  -- | Return 'True' if the value is positive or negative infinity.
  isInfinite :: a -> Bool
  -- | Return 'True' if the value is too small for the normal form.
  isDenormalized :: a -> Bool
  -- | Return 'True' if the value is negative zero.
  isNegativeZero :: a -> Bool
  -- | Return 'True' if the type follows the IEEE 754 standard.
  isIEEE :: a -> Bool
  -- | @atan2 y x@ is the angle in radians of the point (x, y).
  -- The result is between minus pi and pi.
  -- It uses the signs of both arguments to find the quadrant.
  atan2 :: a -> a -> a

  -- The defaults of GHC.
  exponent x =
    case decodeFloat x of
      (mantissa, power) -> case mantissa == 0 of
        True -> 0
        False -> power + floatDigits x
  significand x =
    case decodeFloat x of
      (mantissa, _) -> encodeFloat mantissa (negate (floatDigits x))
  scaleFloat 0 x = x
  scaleFloat k x
    | x == 0 || isNaN x || isInfinite x = x
    | otherwise =
        case (decodeFloat x, floatRange x) of
          ((mantissa, power), (low, high)) ->
            let bound = high - low + 4 * floatDigits x
             in encodeFloat mantissa (power + max (negate bound) (min bound k))
  atan2 y x
    | x > 0 = atan (y / x)
    | x == 0 && y > 0 = pi / 2
    | x < 0 && y > 0 = pi + atan (y / x)
    | (x <= 0 && y < 0) || (x < 0 && isNegativeZero y) || (isNegativeZero x && isNegativeZero y) =
        negate (atan2 (negate y) x)
    | y == 0 && (x < 0 || isNegativeZero x) = pi
    | x == 0 && y == 0 = y
    | otherwise = x + y

-- | Round a list of digits in the given base to the given number of digits.
-- The result carries a leading one when the rounding overflows.
--
-- An exact half rounds to an even last digit, as in GHC. Thus @3.435@ with
-- the digits @[3, 4, 3, 5]@ becomes @[3, 4, 4]@, and @0.125@ becomes
-- @[1, 2]@. With no digit before the half, the half rounds down.
roundTo :: Int -> Int -> [Int] -> (Int, [Int])
roundTo base digitCount digits =
  case roundDigits base True digitCount digits of
    (0, rounded) -> (0, rounded)
    (_, rounded) -> (1, 1 : rounded)

-- | The second argument tells whether the digit before the digits is even.
roundDigits :: Int -> Bool -> Int -> [Int] -> (Int, [Int])
roundDigits base previousEven remaining digits =
  case remaining == 0 of
    True -> (roundCarry base previousEven digits, [])
    False ->
      case digits of
        [] -> (0, replicateZero remaining)
        (digit : rest) ->
          case roundDigits base (even digit) (remaining - 1) rest of
            (carry, roundedRest) ->
              let total = digit + carry
               in case total == base of
                    True -> (1, 0 : roundedRest)
                    False -> (0, total : roundedRest)

roundCarry :: Int -> Bool -> [Int] -> Int
roundCarry _ _ [] = 0
roundCarry base previousEven (digit : rest) =
  let half = base `quot` 2
   in case digit > half of
        True -> 1
        False ->
          case digit == half of
            True -> roundHalf previousEven rest
            False -> 0

-- | The carry of a half digit. A nonzero digit after it makes the value
-- more than a half, so it rounds up. An exact half rounds up only after an
-- odd digit.
roundHalf :: Bool -> [Int] -> Int
roundHalf previousEven [] =
  case previousEven of
    True -> 0
    False -> 1
roundHalf previousEven (digit : rest) =
  case digit == 0 of
    True -> roundHalf previousEven rest
    False -> 1

replicateZero :: Int -> [Int]
replicateZero count =
  case count <= 0 of
    True -> []
    False -> 0 : replicateZero (count - 1)

-- | The bits of an unboxed 'Double', as an unboxed 'Word64'. GHC gives the
-- same function under this name.
stgDoubleToWord64 :: Double# -> Word64#
stgDoubleToWord64 = castDoubleToWord64#

-- | The unboxed 'Double' that has the given bits.
stgWord64ToDouble :: Word64# -> Double#
stgWord64ToDouble = castWord64ToDouble#

-- | The bits of an unboxed 'Float', as an unboxed 'Word32'.
stgFloatToWord32 :: Float# -> Word32#
stgFloatToWord32 = castFloatToWord32#

-- | The unboxed 'Float' that has the given bits.
stgWord32ToFloat :: Word32# -> Float#
stgWord32ToFloat = castWord32ToFloat#

-- | Give the IEEE 754 bit pattern of a single-precision value.
castFloatToWord32 :: Float -> Word32
castFloatToWord32 (F# value) = W32# (castFloatToWord32# value)

-- | Give the single-precision value of an IEEE 754 bit pattern.
castWord32ToFloat :: Word32 -> Float
castWord32ToFloat (W32# value) = F# (castWord32ToFloat# value)

-- | Give the IEEE 754 bit pattern of a double-precision value.
castDoubleToWord64 :: Double -> Word64
castDoubleToWord64 (D# value) = W64# (castDoubleToWord64# value)

-- | Give the double-precision value of an IEEE 754 bit pattern.
castWord64ToDouble :: Word64 -> Double
castWord64ToDouble (W64# value) = D# (castWord64ToDouble# value)

-- | Convert an 'Int' to a 'Double'.
-- A large value can lose precision.
int2Double :: Int -> Double
int2Double (I# value) = D# (int2Double# value)

-- | Convert an 'Int' to a 'Float'.
-- A large value can lose precision.
int2Float :: Int -> Float
int2Float (I# value) = F# (int2Float# value)

-- | Convert a 'Double' to an 'Int' and remove the fraction.
-- The result is not specified for NaN, infinity, or a value outside the range of 'Int'.
double2Int :: Double -> Int
double2Int (D# value) = I# (double2Int# value)

-- | Convert a 'Float' to an 'Int' and remove the fraction.
-- The result is not specified for NaN, infinity, or a value outside the range of 'Int'.
float2Int :: Float -> Int
float2Int (F# value) = I# (float2Int# value)

-- | Convert a 'Double' to a 'Float'.
-- The result can lose precision.
double2Float :: Double -> Float
double2Float (D# value) = F# (double2Float# value)

-- | Convert a 'Float' to a 'Double'.
float2Double :: Float -> Double
float2Double (F# value) = D# (float2Double# value)

-- | Convert a primitive comparison result to a 'Bool'.
isTrue :: Int# -> Bool
isTrue value =
  case value of
    0# -> False
    _ -> True

instance Eq Float where
  F# left == F# right = isTrue (eqFloat# left right)
  left /= right = not (left == right)

instance Ord Float where
  compare (F# left) (F# right) =
    case ltFloat# left right of
      0# ->
        case gtFloat# left right of
          0# -> EQ
          _ -> GT
      _ -> LT
  F# left < F# right = isTrue (ltFloat# left right)
  F# left > F# right = isTrue (gtFloat# left right)
  left <= right = not (left > right)
  left >= right = not (left < right)
  max left right = if left < right then right else left
  min left right = if left < right then left else right

floatSignum :: Float# -> Float#
floatSignum value =
  case gtFloat# value (int2Float# 0#) of
    0# ->
      case ltFloat# value (int2Float# 0#) of
        0# -> value
        _ -> int2Float# ((-#) 0# 1#)
    _ -> int2Float# 1#

instance Num Float where
  F# left + F# right = F# (plusFloat# left right)
  F# left - F# right = F# (minusFloat# left right)
  F# left * F# right = F# (timesFloat# left right)
  negate (F# value) = F# (negateFloat# value)
  abs (F# value) = F# (fabsFloat# value)
  signum (F# value) = F# (floatSignum value)
  fromInteger (IS value) = F# (int2Float# value)
  fromInteger value = integerToFloat value

instance Eq Double where
  D# left == D# right = isTrue ((==##) left right)
  left /= right = not (left == right)

instance Ord Double where
  compare (D# left) (D# right) =
    case (<##) left right of
      0# ->
        case (>##) left right of
          0# -> EQ
          _ -> GT
      _ -> LT
  D# left < D# right = isTrue ((<##) left right)
  D# left > D# right = isTrue ((>##) left right)
  left <= right = not (left > right)
  left >= right = not (left < right)
  max left right = if left < right then right else left
  min left right = if left < right then left else right

doubleSignum :: Double# -> Double#
doubleSignum value =
  case (>##) value (int2Double# 0#) of
    0# ->
      case (<##) value (int2Double# 0#) of
        0# -> value
        _ -> int2Double# ((-#) 0# 1#)
    _ -> int2Double# 1#

instance Num Double where
  D# left + D# right = D# ((+##) left right)
  D# left - D# right = D# ((-##) left right)
  D# left * D# right = D# ((*##) left right)
  negate (D# value) = D# (negateDouble# value)
  abs (D# value) = D# (fabsDouble# value)
  signum (D# value) = D# (doubleSignum value)
  fromInteger (IS value) = D# (int2Double# value)
  fromInteger value = integerToDouble value

-- Conversions from Integer and Rational round to the nearest value, with ties
-- to even, like GHC. They do not go through the machine integer, so a large
-- value does not wrap.

-- | The number of bits in a nonnegative Integer.
integerBitLength :: Integer -> Int
integerBitLength = go 0
  where
    go count value
      | value >= 4294967296 = go (count + 32) (value `quot` 4294967296)
      | value > 0 = go (count + 1) (value `quot` 2)
      | otherwise = count

-- | The Double for two to the power of an exponent from -1022 to 1023.
powerOfTwo :: Int -> Double
powerOfTwo (I# exponent') =
  D# (castWord64ToDouble# (wordToWord64# (uncheckedShiftL# (int2Word# ((+#) exponent' 1023#)) 52#)))

-- | Multiply by two to the power of an exponent. Each step is exact until
-- the result overflows or becomes subnormal.
scaleDouble :: Double -> Int -> Double
scaleDouble value exponent'
  | exponent' > 1000 = scaleDouble (value * powerOfTwo 1000) (exponent' - 1000)
  | exponent' < -1000 = scaleDouble (value * powerOfTwo (-1000)) (exponent' + 1000)
  | otherwise = value * powerOfTwo exponent'

-- | Round a positive ratio to a value with the given number of mantissa bits
-- and the given minimum exponent. The result is in the Double range of exponents.
-- The mantissa is less than two to the power of the bits plus one, so the
-- conversion of the mantissa is exact, and so is the scaling, unless it overflows.
roundRatio :: Int -> Int -> Integer -> Integer -> Double
roundRatio digits minimumExponent numerator' denominator' =
  let estimate = integerBitLength numerator' - integerBitLength denominator' - digits
      quotientAt exponent'
        | exponent' >= 0 = quotRem numerator' (denominator' * 2 ^ exponent')
        | otherwise = quotRem (numerator' * 2 ^ negate exponent') denominator'
      exponent0 = max minimumExponent estimate
      tooLarge = case quotientAt exponent0 of
        (quotient0, _) -> quotient0 >= 2 ^ digits
      exponent1 =
        if exponent0 == estimate && tooLarge
          then exponent0 + 1
          else exponent0
      divisor = if exponent1 >= 0 then denominator' * 2 ^ exponent1 else denominator'
      (quotient, remainder) = quotientAt exponent1
      -- Round to the nearest value, with ties to even.
      mantissa = case compare (2 * remainder) divisor of
        LT -> quotient
        EQ -> if even quotient then quotient else quotient + 1
        GT -> quotient + 1
   in scaleDouble (D# (int2Double# (integerToInt# mantissa))) exponent1

-- | Convert the ratio of two Integers with a rounding to the given precision.
ratioToDouble :: Int -> Int -> Integer -> Integer -> Double
ratioToDouble digits minimumExponent numerator' denominator'
  | denominator' < 0 = ratioToDouble digits minimumExponent (negate numerator') (negate denominator')
  | denominator' == 0 = D# (int2Double# (integerToInt# (signum numerator'))) / D# (int2Double# 0#)
  | numerator' == 0 = D# (int2Double# 0#)
  | numerator' < 0 = negate (roundRatio digits minimumExponent (negate numerator') denominator')
  | otherwise = roundRatio digits minimumExponent numerator' denominator'

-- | Convert a ratio to a Double, rounded to 53 bits.
ratioDouble :: Integer -> Integer -> Double
ratioDouble = ratioToDouble 53 (-1074)

-- | Convert a ratio to a Float, rounded to 24 bits. The Double result is
-- exactly a Float value, or a value that is out of the Float range.
ratioFloat :: Integer -> Integer -> Float
ratioFloat numerator' denominator' =
  case ratioToDouble 24 (-149) numerator' denominator' of
    D# value -> F# (double2Float# value)

integerToDouble :: Integer -> Double
integerToDouble value = ratioDouble value 1

integerToFloat :: Integer -> Float
integerToFloat value = ratioFloat value 1

-- | The encodeFloat of GHC for Double. GHC rounds a mantissa in the machine
-- integer range to 53 bits, but it truncates a larger mantissa toward zero.
-- Then it multiplies by two to the power of the exponent, with one rounding.
encodeDouble :: Integer -> Int -> Double
encodeDouble (IS mantissa) exponent' = scaleDouble (D# (int2Double# mantissa)) (clampExponent exponent')
encodeDouble mantissa exponent' =
  let extra = integerBitLength (abs mantissa) - 53
      truncated = mantissa `quot` 2 ^ extra
   in scaleDouble (D# (int2Double# (integerToInt# truncated))) (clampExponent exponent' + extra)

-- | Limit an exponent so that the scaling stops soon. The limit gives
-- infinity or zero for each mantissa.
clampExponent :: Int -> Int
clampExponent exponent' = max (-2200) (min 2200 exponent')

-- | The encodeFloat of GHC for Float goes through the Double result.
encodeFloatValue :: Integer -> Int -> Float
encodeFloatValue mantissa exponent' =
  case encodeDouble mantissa exponent' of
    D# value -> F# (double2Float# value)

-- The Fractional, Floating, Real, RealFrac, and RealFloat instances of the
-- floating point types.

instance Fractional Float where
  F# left / F# right = F# (divideFloat# left right)
  recip (F# value) = F# (divideFloat# (int2Float# 1#) value)
  fromRational value = ratioFloat (numerator value) (denominator value)

-- | The 'Float' nearest to a numerator divided by a denominator.
rationalToFloat :: Integer -> Integer -> Float
rationalToFloat = ratioFloat

-- | The 'Double' nearest to a numerator divided by a denominator.
rationalToDouble :: Integer -> Integer -> Double
rationalToDouble = ratioDouble

instance Fractional Double where
  D# left / D# right = D# ((/##) left right)
  recip (D# value) = D# ((/##) (int2Double# 1#) value)
  fromRational value = ratioDouble (numerator value) (denominator value)

instance Floating Float where
  pi = F# (castWord32ToFloat# (wordToWord32# 0x40490FDB##))
  exp (F# value) = F# (expFloat# value)
  log (F# value) = F# (logFloat# value)
  sqrt (F# value) = F# (sqrtFloat# value)
  F# left ** F# right = F# (powerFloat# left right)
  logBase base value = log value / log base
  sin (F# value) = F# (sinFloat# value)
  cos (F# value) = F# (cosFloat# value)
  tan (F# value) = F# (tanFloat# value)
  asin (F# value) = F# (asinFloat# value)
  acos (F# value) = F# (acosFloat# value)
  atan (F# value) = F# (atanFloat# value)
  sinh (F# value) = F# (sinhFloat# value)
  cosh (F# value) = F# (coshFloat# value)
  tanh (F# value) = F# (tanhFloat# value)
  asinh (F# value) = F# (asinhFloat# value)
  acosh (F# value) = F# (acoshFloat# value)
  atanh (F# value) = F# (atanhFloat# value)
  log1p (F# value) = F# (log1pFloat# value)
  expm1 (F# value) = F# (expm1Float# value)
  log1pexp value = log1pexpOrd value
  log1mexp value = log1mexpOrd value

instance Floating Double where
  pi = D# (castWord64ToDouble# (wordToWord64# 0x400921FB54442D18##))
  exp (D# value) = D# (expDouble# value)
  log (D# value) = D# (logDouble# value)
  sqrt (D# value) = D# (sqrtDouble# value)
  D# left ** D# right = D# ((**##) left right)
  logBase base value = log value / log base
  sin (D# value) = D# (sinDouble# value)
  cos (D# value) = D# (cosDouble# value)
  tan (D# value) = D# (tanDouble# value)
  asin (D# value) = D# (asinDouble# value)
  acos (D# value) = D# (acosDouble# value)
  atan (D# value) = D# (atanDouble# value)
  sinh (D# value) = D# (sinhDouble# value)
  cosh (D# value) = D# (coshDouble# value)
  tanh (D# value) = D# (tanhDouble# value)
  asinh (D# value) = D# (asinhDouble# value)
  acosh (D# value) = D# (acoshDouble# value)
  atanh (D# value) = D# (atanhDouble# value)
  log1p (D# value) = D# (log1pDouble# value)
  expm1 (D# value) = D# (expm1Double# value)
  log1pexp value = log1pexpOrd value
  log1mexp value = log1mexpOrd value

-- | The 'log1pexp' of GHC: @log (1 + exp a)@. For a large @a@, the
-- result is near @a@, and @exp a@ can overflow.
log1pexpOrd :: (Ord a, Floating a) => a -> a
log1pexpOrd value
  | value <= 18 = log1p (exp value)
  | value <= 100 = value + exp (negate value)
  | otherwise = value

-- | The 'log1mexp' of GHC: @log (1 - exp a)@ for a negative @a@. Near 0,
-- 'expm1' keeps the precision.
log1mexpOrd :: (Ord a, Floating a) => a -> a
log1mexpOrd value
  | value > negate (log 2) = log (negate (expm1 value))
  | otherwise = log1p (negate (exp value))

-- | The mantissa and the exponent of a double, like decodeFloat.
decodeDouble :: Double -> (Integer, Int)
decodeDouble (D# value) =
  let bits = word64ToWord# (castDoubleToWord64# value)
      exponentField = word2Int# (and# (uncheckedShiftRL# bits 52#) 0x7FF##)
      mantissaField = and# bits 0xFFFFFFFFFFFFF##
      negative = isTrue ((>#) (word2Int# (uncheckedShiftRL# bits 63#)) 0#)
      signed mantissa = if negative then IS ((-#) 0# mantissa) else IS mantissa
   in case isTrue ((==#) exponentField 0#) of
        True ->
          case isTrue (eqWord# mantissaField 0##) of
            True -> (IS 0#, 0)
            False -> normalizeDecoded 4503599627370496 (signed (word2Int# mantissaField), -1074)
        False -> (signed (word2Int# (or# mantissaField 0x10000000000000##)), I# ((-#) exponentField 1075#))

-- | The mantissa and the exponent of a float, like decodeFloat.
decodeFloatValue :: Float -> (Integer, Int)
decodeFloatValue (F# value) =
  let bits = word32ToWord# (castFloatToWord32# value)
      exponentField = word2Int# (and# (uncheckedShiftRL# bits 23#) 0xFF##)
      mantissaField = and# bits 0x7FFFFF##
      negative = isTrue ((>#) (word2Int# (uncheckedShiftRL# bits 31#)) 0#)
      signed mantissa = if negative then IS ((-#) 0# mantissa) else IS mantissa
   in case isTrue ((==#) exponentField 0#) of
        True ->
          case isTrue (eqWord# mantissaField 0##) of
            True -> (IS 0#, 0)
            False -> normalizeDecoded 8388608 (signed (word2Int# mantissaField), -149)
        False -> (signed (word2Int# (or# mantissaField 0x800000##)), I# ((-#) exponentField 150#))

-- | Shift a denormalized mantissa up to the given lowest normal mantissa,
-- like the decodeFloat of GHC.
normalizeDecoded :: Integer -> (Integer, Int) -> (Integer, Int)
normalizeDecoded lowest (mantissa, exponent')
  | abs mantissa < lowest = normalizeDecoded lowest (mantissa * 2, exponent' - 1)
  | otherwise = (mantissa, exponent')

rationalFromDecoded :: (Integer, Int) -> Rational
rationalFromDecoded (mantissa, exponent')
  | exponent' >= 0 = (mantissa * (2 ^ exponent')) % 1
  | otherwise = mantissa % (2 ^ negate exponent')

instance Enum Float where
  succ value = value + 1
  pred value = value - 1
  toEnum = int2Float
  fromEnum value = fromInteger (truncate value)
  enumFrom = numericEnumFrom
  enumFromTo = numericEnumFromTo
  enumFromThen = numericEnumFromThen
  enumFromThenTo = numericEnumFromThenTo

instance Enum Double where
  succ value = value + 1
  pred value = value - 1
  toEnum = int2Double
  fromEnum value = fromInteger (truncate value)
  enumFrom = numericEnumFrom
  enumFromTo = numericEnumFromTo
  enumFromThen = numericEnumFromThen
  enumFromThenTo = numericEnumFromThenTo

instance Real Float where
  toRational value = rationalFromDecoded (decodeFloatValue value)

instance Real Double where
  toRational value = rationalFromDecoded (decodeDouble value)

-- | Truncate toward zero. A value outside the machine integer range goes
-- through the mantissa and the exponent.
truncateDouble :: Double -> Integer
truncateDouble whole@(D# value)
  | abs whole < 4611686018427387904 = IS (double2Int# value)
  | otherwise = truncateDecoded (decodeDouble whole)

truncateFloat :: Float -> Integer
truncateFloat whole@(F# value)
  | abs whole < 4611686018427387904 = IS (float2Int# value)
  | otherwise = truncateDecoded (decodeFloatValue whole)

truncateDecoded :: (Integer, Int) -> Integer
truncateDecoded (mantissa, exponent')
  | exponent' >= 0 = mantissa * 2 ^ exponent'
  | otherwise = mantissa `quot` 2 ^ negate exponent'

-- | Round half to even, like GHC.
roundFromTruncation :: (RealFrac a) => (a -> Integer) -> a -> Integer
roundFromTruncation truncation value =
  let whole = truncation value
      fraction = value - fromInteger whole
      away = if fraction < 0 then whole - 1 else whole + 1
      twice = abs fraction * 2
   in case compare twice 1 of
        LT -> whole
        EQ -> if even whole then whole else away
        GT -> away

ceilingFromTruncation :: (RealFrac a) => (a -> Integer) -> a -> Integer
ceilingFromTruncation truncation value =
  let whole = truncation value
   in if value - fromInteger whole > 0 then whole + 1 else whole

floorFromTruncation :: (RealFrac a) => (a -> Integer) -> a -> Integer
floorFromTruncation truncation value =
  let whole = truncation value
   in if value - fromInteger whole < 0 then whole - 1 else whole

instance RealFrac Float where
  properFraction value =
    let whole = truncateFloat value
     in (fromInteger whole, value - fromInteger whole)
  truncate value = fromInteger (truncateFloat value)
  round value = fromInteger (roundFromTruncation truncateFloat value)
  ceiling value = fromInteger (ceilingFromTruncation truncateFloat value)
  floor value = fromInteger (floorFromTruncation truncateFloat value)

instance RealFrac Double where
  properFraction value =
    let whole = truncateDouble value
     in (fromInteger whole, value - fromInteger whole)
  truncate value = fromInteger (truncateDouble value)
  round value = fromInteger (roundFromTruncation truncateDouble value)
  ceiling value = fromInteger (ceilingFromTruncation truncateDouble value)
  floor value = fromInteger (floorFromTruncation truncateDouble value)

-- | The conversions of a floating point value to an 'Int', as GHC.Float
-- gives them. The general methods go through 'Integer': a fast path, a
-- path through the mantissa and the exponent, and a path for a large
-- integer. Each method is thus a case with three results. Rasterific
-- calls twelve of them in a chain of strict lets, and the copies made the
-- optimized program exponential in size. These functions give the result
-- from one machine conversion, with no case. A value outside the 'Int'
-- range gives an unspecified result, as in GHC.
floorFloatInt :: Float -> Int
floorFloatInt (F# value) =
  let whole = float2Int# value
   in I# (whole -# ltFloat# value (int2Float# whole))

ceilingFloatInt :: Float -> Int
ceilingFloatInt (F# value) =
  let whole = float2Int# value
   in I# (whole +# ltFloat# (int2Float# whole) value)

truncateFloatInt :: Float -> Int
truncateFloatInt (F# value) = I# (float2Int# value)

-- | Round half to even. The fraction is exact, because the truncated
-- value is a float. The step is one away from zero.
roundFloatInt :: Float -> Int
roundFloatInt (F# value) =
  let whole = float2Int# value
      fraction = fabsFloat# (minusFloat# value (int2Float# whole))
      step = 1# -# (2# *# ltFloat# value (int2Float# 0#))
      half = divideFloat# (int2Float# 1#) (int2Float# 2#)
      away = orI# (gtFloat# fraction half) (andI# (eqFloat# fraction half) (andI# whole 1#))
   in I# (whole +# (step *# away))

floorDoubleInt :: Double -> Int
floorDoubleInt (D# value) =
  let whole = double2Int# value
   in I# (whole -# (value <## int2Double# whole))

ceilingDoubleInt :: Double -> Int
ceilingDoubleInt (D# value) =
  let whole = double2Int# value
   in I# (whole +# (int2Double# whole <## value))

truncateDoubleInt :: Double -> Int
truncateDoubleInt (D# value) = I# (double2Int# value)

-- | Round half to even. The fraction is exact, because the truncated
-- value is a double. The step is one away from zero.
roundDoubleInt :: Double -> Int
roundDoubleInt (D# value) =
  let whole = double2Int# value
      fraction = fabsDouble# (value -## int2Double# whole)
      step = 1# -# (2# *# (value <## 0.0##))
      away = orI# (fraction >## 0.5##) (andI# (fraction ==## 0.5##) (andI# whole 1#))
   in I# (whole +# (step *# away))

{-# RULES
"floor/Float->Int" floor = floorFloatInt
"ceiling/Float->Int" ceiling = ceilingFloatInt
"truncate/Float->Int" truncate = truncateFloatInt
"round/Float->Int" round = roundFloatInt
"floor/Double->Int" floor = floorDoubleInt
"ceiling/Double->Int" ceiling = ceilingDoubleInt
"truncate/Double->Int" truncate = truncateDoubleInt
"round/Double->Int" round = roundDoubleInt
"fromIntegral/Int->Float" fromIntegral = int2Float
"fromIntegral/Int->Double" fromIntegral = int2Double
  #-}

-- 'realToFrac' goes through 'Rational', and a 'Rational' has no NaN,
-- infinity, or negative zero. Thus, these rules convert a floating point
-- value directly, as GHC does. Then a NaN stays a NaN.
{-# RULES
"realToFrac/Double->Double" realToFrac = id :: Double -> Double
"realToFrac/Float->Float" realToFrac = id :: Float -> Float
"realToFrac/Double->Float" realToFrac = double2Float
"realToFrac/Float->Double" realToFrac = float2Double
  #-}

-- | The atan2 of GHC.Float, for both floating point types.
atan2Value :: (RealFloat a) => a -> a -> a
atan2Value y x
  | x > 0 = atan (y / x)
  | x == 0 && y > 0 = pi / 2
  | x < 0 && y > 0 = pi + atan (y / x)
  | (x <= 0 && y < 0) || (x < 0 && isNegativeZero y) || (isNegativeZero x && isNegativeZero y) = negate (atan2Value (negate y) x)
  | y == 0 && (x < 0 || isNegativeZero x) = pi
  | x == 0 && y == 0 = y
  | otherwise = x + y

instance RealFloat Float where
  floatRadix _ = 2
  floatDigits _ = 24
  floatRange _ = (-125, 128)
  decodeFloat = decodeFloatValue
  encodeFloat = encodeFloatValue
  exponent value =
    case decodeFloatValue value of
      (mantissa, exponent') -> if mantissa == 0 then 0 else exponent' + floatDigits value
  significand value =
    case decodeFloatValue value of
      (mantissa, _) -> encodeFloat mantissa (negate (floatDigits value))
  scaleFloat count value = value * (2 ^^ count)
  isNaN value = value /= value
  isInfinite (F# value) = isTrue (eqWord# (and# (word32ToWord# (castFloatToWord32# value)) 0x7FFFFFFF##) 0x7F800000##)
  isDenormalized (F# value) =
    let bits = word32ToWord# (castFloatToWord32# value)
     in isTrue (eqWord# (and# bits 0x7F800000##) 0##) && not (isTrue (eqWord# (and# bits 0x7FFFFF##) 0##))
  isNegativeZero (F# value) = isTrue (eqWord# (word32ToWord# (castFloatToWord32# value)) 0x80000000##)
  isIEEE _ = True
  atan2 = atan2Value

instance RealFloat Double where
  floatRadix _ = 2
  floatDigits _ = 53
  floatRange _ = (-1021, 1024)
  decodeFloat = decodeDouble
  encodeFloat = encodeDouble
  exponent value =
    case decodeDouble value of
      (mantissa, exponent') -> if mantissa == 0 then 0 else exponent' + floatDigits value
  significand value =
    case decodeDouble value of
      (mantissa, _) -> encodeFloat mantissa (negate (floatDigits value))
  scaleFloat count value = value * (2 ^^ count)
  isNaN value = value /= value
  isInfinite (D# value) = isTrue (eqWord# (and# (word64ToWord# (castDoubleToWord64# value)) 0x7FFFFFFFFFFFFFFF##) 0x7FF0000000000000##)
  isDenormalized (D# value) =
    let bits = word64ToWord# (castDoubleToWord64# value)
     in isTrue (eqWord# (and# bits 0x7FF0000000000000##) 0##) && not (isTrue (eqWord# (and# bits 0xFFFFFFFFFFFFF##) 0##))
  isNegativeZero (D# value) = isTrue (eqWord# (word64ToWord# (castDoubleToWord64# value)) 0x8000000000000000##)
  isIEEE _ = True
  atan2 = atan2Value

-- Showing floating-point numbers

-- | The layout of a formatted floating-point number.
data FFFormat = FFExponent | FFFixed | FFGeneric

instance Show Float where
  showsPrec = showSignedFloat showFloat
  showList = showList__ shows

instance Show Double where
  showsPrec = showSignedFloat showFloat
  showList = showList__ shows

-- | Show a signed floating-point number, parenthesising a negative number
-- above precedence 6 like GHC does.
showSignedFloat :: (RealFloat a) => (a -> ShowS) -> Int -> a -> ShowS
showSignedFloat showPositive precedence value
  | value < 0 || isNegativeZero value =
      showParen (precedence > 6) (showChar '-' . showPositive (negate value))
  | otherwise = showPositive value

-- | Show a non-negative floating-point number in the shortest decimal form
-- that reads back to the same value.
showFloat :: (RealFloat a) => a -> ShowS
showFloat value = showString (formatRealFloat FFGeneric Nothing value)

-- | Format a floating-point number. The digit count only applies to the
-- exponent and fixed layouts; @Nothing@ prints every significant digit.
formatRealFloat :: (RealFloat a) => FFFormat -> Maybe Int -> a -> String
formatRealFloat format decimals value = formatRealFloatAlt format decimals False value

-- | Format a floating-point number. If the flag is 'True', the fixed
-- layout always shows the decimal point, also when no digits follow it.
formatRealFloatAlt :: (RealFloat a) => FFFormat -> Maybe Int -> Bool -> a -> String
formatRealFloatAlt format decimals alt value
  | isNaN value = "NaN"
  | isInfinite value = if value < 0 then "-Infinity" else "Infinity"
  | value < 0 || isNegativeZero value = '-' : formatDigits format decimals alt (floatToDigits 10 (negate value))
  | otherwise = formatDigits format decimals alt (floatToDigits 10 value)

formatDigits :: FFFormat -> Maybe Int -> Bool -> ([Int], Int) -> String
formatDigits format decimals alt (digits, exponent') =
  case format of
    FFGeneric ->
      formatDigits (if exponent' < 0 || exponent' > 7 then FFExponent else FFFixed) decimals alt (digits, exponent')
    FFExponent -> formatExponent decimals digits exponent'
    FFFixed -> formatFixed decimals alt digits exponent'

formatExponent :: Maybe Int -> [Int] -> Int -> String
formatExponent decimals digits exponent' =
  case decimals of
    Nothing ->
      case mapList intToDigit digits of
        [] -> errorWithoutStackTrace "formatRealFloat/formatExponent: []"
        [digit] ->
          if digit == '0'
            then "0.0e0"
            else digit : ".0e" ++ show (exponent' - 1)
        (digit : rest) -> digit : '.' : rest ++ "e" ++ show (exponent' - 1)
    Just requested ->
      let count = max 1 requested
       in case digits of
            [0] -> '0' : '.' : replicateChar count '0' ++ "e0"
            _ ->
              case roundTo 10 (count + 1) digits of
                (carry, rounded) ->
                  case mapList intToDigit (if carry > 0 then initList rounded else rounded) of
                    [] -> errorWithoutStackTrace "formatRealFloat/formatExponent: rounded to nothing"
                    (digit : rest) -> digit : '.' : rest ++ 'e' : show (exponent' - 1 + carry)

formatFixed :: Maybe Int -> Bool -> [Int] -> Int -> String
formatFixed decimals alt digits exponent' =
  case decimals of
    Nothing
      | exponent' <= 0 -> "0." ++ replicateChar (negate exponent') '0' ++ mapList intToDigit digits
      | otherwise -> splitFixed exponent' [] (mapList intToDigit digits)
    Just requested ->
      let count = max 0 requested
       in if exponent' >= 0
            then case roundTo 10 (count + exponent') digits of
              (carry, rounded) ->
                case splitAtList (exponent' + carry) (mapList intToDigit rounded) of
                  (whole, fraction) -> nonEmptyDigits whole ++ (if null fraction && not alt then "" else '.' : fraction)
            else case roundTo 10 count (replicateZero (negate exponent') ++ digits) of
              (carry, rounded) ->
                case mapList intToDigit (if carry > 0 then rounded else 0 : rounded) of
                  [] -> errorWithoutStackTrace "formatRealFloat/formatFixed: rounded to nothing"
                  (digit : fraction) -> digit : (if null fraction && not alt then "" else '.' : fraction)

-- | Place the decimal point after the given number of digits, padding the
-- whole part with zeros when the digits run out first.
splitFixed :: Int -> String -> String -> String
splitFixed remaining whole fraction
  | remaining == 0 = nonEmptyDigits (reverseList whole) ++ '.' : nonEmptyDigits fraction
  | otherwise =
      case fraction of
        [] -> splitFixed (remaining - 1) ('0' : whole) []
        (digit : rest) -> splitFixed (remaining - 1) (digit : whole) rest

nonEmptyDigits :: String -> String
nonEmptyDigits [] = "0"
nonEmptyDigits digits = digits

-- | The shortest digit sequence in the given base that uniquely identifies
-- the number, with the exponent of the first digit, following Burger and
-- Dybvig's free-format algorithm as in GHC.
floatToDigits :: (RealFloat a) => Integer -> a -> ([Int], Int)
floatToDigits base value
  | value == 0 = ([0], 0)
  | otherwise =
      case decodeFloat value of
        (mantissa0, exponent0) ->
          let precision = floatDigits value
              radix = floatRadix value
              minExponent = case floatRange value of (lowest, _) -> lowest - precision
              -- A denormalized mantissa gets its exponent raised so the
              -- exponent never drops below the minimum.
              shift = minExponent - exponent0
              mantissa = if shift > 0 then mantissa0 `quot` expt radix shift else mantissa0
              exponent' = if shift > 0 then exponent0 + shift else exponent0
              scaled
                | exponent' >= 0 =
                    let radixPower = expt radix exponent'
                     in if mantissa == expt radix (precision - 1)
                          then (mantissa * radixPower * radix * 2, 2 * radix, radixPower * radix, radixPower)
                          else (mantissa * radixPower * 2, 2, radixPower, radixPower)
                | exponent' > minExponent && mantissa == expt radix (precision - 1) =
                    (mantissa * radix * 2, expt radix (negate exponent' + 1) * 2, radix, 1)
                | otherwise = (mantissa * 2, expt radix (negate exponent') * 2, 1, 1)
           in case scaled of
                (r, s, mUp, mDown) ->
                  let estimate =
                        if radix == 2 && base == 10
                          then
                            -- logBase 10 2 is slightly above 8651/28738, so a
                            -- non-negative estimate is one too small.
                            let logValue = precision - 1 + exponent0
                                approx = (logValue * 8651) `quot` 28738
                             in if logValue >= 0 then approx + 1 else approx
                          else
                            ceiling
                              ( (log (fromInteger (mantissa + 1) :: Float) + fromIntegral exponent' * log (fromInteger radix))
                                  / log (fromInteger base)
                              )
                      fixup n
                        | n >= 0 = if r + mUp <= expt base n * s then n else fixup (n + 1)
                        | otherwise = if expt base (negate n) * (r + mUp) <= s then n else fixup (n + 1)
                      k = fixup estimate
                      digits =
                        if k >= 0
                          then generateDigits base [] r (s * expt base k) mUp mDown
                          else
                            let scale = expt base (negate k)
                             in generateDigits base [] (r * scale) s (mUp * scale) (mDown * scale)
                   in (mapList fromInteger (reverseList digits), k)

generateDigits :: Integer -> [Integer] -> Integer -> Integer -> Integer -> Integer -> [Integer]
generateDigits base acc r s mUp mDown =
  case (r * base) `quotRem` s of
    (digit, remainder) ->
      let mUp' = mUp * base
          mDown' = mDown * base
       in case (remainder < mDown', remainder + mUp' > s) of
            (True, False) -> digit : acc
            (False, True) -> digit + 1 : acc
            (True, True) -> if remainder * 2 < s then digit : acc else digit + 1 : acc
            (False, False) -> generateDigits base (digit : acc) remainder s mUp' mDown'

-- | @expt base power@ is @base ^ power@.
expt :: Integer -> Int -> Integer
expt base power = base ^ power

mapList :: (a -> b) -> [a] -> [b]
mapList _ [] = []
mapList f (x : xs) = f x : mapList f xs

reverseList :: [a] -> [a]
reverseList = reverseOnto []
  where
    reverseOnto acc [] = acc
    reverseOnto acc (x : xs) = reverseOnto (x : acc) xs

replicateChar :: Int -> Char -> String
replicateChar count char =
  case count <= 0 of
    True -> []
    False -> char : replicateChar (count - 1) char

initList :: [a] -> [a]
initList [] = []
initList [_] = []
initList (x : xs) = x : initList xs

splitAtList :: Int -> [a] -> ([a], [a])
splitAtList count list
  | count <= 0 = ([], list)
  | otherwise =
      case list of
        [] -> ([], [])
        (x : xs) -> case splitAtList (count - 1) xs of (front, back) -> (x : front, back)

null :: [a] -> Bool
null [] = True
null _ = False

-- | 1 if the value is not NaN and not infinite, else 0.
isDoubleFinite :: Double -> Int
isDoubleFinite value = boolToInt (not (isNaN value || isInfinite value))

-- | 1 if the value is NaN, else 0.
isDoubleNaN :: Double -> Int
isDoubleNaN value = boolToInt (isNaN value)

-- | 1 if the value is positive or negative infinity, else 0.
isDoubleInfinite :: Double -> Int
isDoubleInfinite value = boolToInt (isInfinite value)

-- | 1 if the value is denormalized, else 0.
isDoubleDenormalized :: Double -> Int
isDoubleDenormalized value = boolToInt (isDenormalized value)

-- | 1 if the value is negative zero, else 0.
isDoubleNegativeZero :: Double -> Int
isDoubleNegativeZero value = boolToInt (isNegativeZero value)

-- | 1 if the value is not NaN and not infinite, else 0.
isFloatFinite :: Float -> Int
isFloatFinite value = boolToInt (not (isNaN value || isInfinite value))

-- | 1 if the value is NaN, else 0.
isFloatNaN :: Float -> Int
isFloatNaN value = boolToInt (isNaN value)

-- | 1 if the value is positive or negative infinity, else 0.
isFloatInfinite :: Float -> Int
isFloatInfinite value = boolToInt (isInfinite value)

-- | 1 if the value is denormalized, else 0.
isFloatDenormalized :: Float -> Int
isFloatDenormalized value = boolToInt (isDenormalized value)

-- | 1 if the value is negative zero, else 0.
isFloatNegativeZero :: Float -> Int
isFloatNegativeZero value = boolToInt (isNegativeZero value)

boolToInt :: Bool -> Int
boolToInt True = 1
boolToInt False = 0
