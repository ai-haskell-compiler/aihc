{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Operations on the 'Natural' type.
module GHC.Internal.Bignum.Natural
  ( Natural (..),
    naturalLog2,
    naturalCheck,
    naturalFromBigNat#,
    naturalToBigNat#,
    naturalZero,
    naturalOne,
    naturalIsZero,
    naturalIsOne,
    naturalFromWord#,
    naturalFromWord,
    naturalToWord#,
    naturalToWord,
    naturalToWordClamp#,
    naturalToWordClamp,
    naturalToWordMaybe#,
  )
where

import GHC.Internal.Data.Bits (Bits (..))
import GHC.Internal.Exception (ArithException (..), throw)
import GHC.Internal.Base (Maybe (..), Monad (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Data.Bool (Bool (..), (&&))
import GHC.Internal.Enum (Enum (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Read (Read (..))
import GHC.Internal.Real (Integral (..), Real (..), fromIntegral)
import GHC.Internal.Show (Show (..))
import GHC.Internal.Word (Word (..))
import GHC.Internal.Ix (Ix (..), indexError)
import GHC.Internal.Bignum.BigNat (BigNat#, bigNatCheck#, bigNatFromWord#, bigNatSize#)
import GHC.Prim (Word#, addWordC#, eqWord#, indexWordArray#, int2Word#, ltWord#, minusWord#, not#, timesWord2#, (<#), (>=#))
import GHC.Prim.Integer (Integer (..), integerFromMagnitude#, integerFromWord#, wordToInteger)
import GHC.Prim.Natural (Natural (..), naturalFromInteger#)
import GHC.Read (Read (..))
import GHC.Types (Word (..), isTrue#)
import GHC.Internal.Text.ParserCombinators.ReadPrec (ReadPrec, pfail)

-- The type itself is declared in @GHC.Prim.Natural@, because the compiler
-- names it as the kind of a type-level natural literal. Addition,
-- subtraction and multiplication of two 'NS' values use word primops. The
-- other operations go through 'Integer' rather than working on the limbs
-- directly: only the representation has to match GHC, and the operations
-- are free to reuse the magnitude code that already backs 'Integer'.

-- | Whether a natural number has the canonical representation.
-- A big natural number must have whole limbs, no trailing zero limb, and
-- a minimum of two limbs. A smaller value must use the small constructor.
naturalCheck :: Natural -> Bool
naturalCheck (NS _) = True
naturalCheck (NB magnitude) =
  isTrue# (bigNatCheck# magnitude) && isTrue# (bigNatSize# magnitude >=# 2#)

underflow :: a
underflow = throw Underflow

-- | The natural number 0.
naturalZero :: Natural
naturalZero = NS (int2Word# 0#)

-- | The natural number 1.
naturalOne :: Natural
naturalOne = NS (int2Word# 1#)

-- | The 'Integer' with the same value.
naturalToInteger :: Natural -> Integer
naturalToInteger (NS word) = integerFromWord# 1# word
naturalToInteger (NB magnitude) = IP magnitude

-- | The 'Natural' with the same value; a negative argument underflows.
--
-- The conversion itself is 'naturalFromInteger#', which the compiler also
-- uses to build @KnownNat@ evidence; only the sign check is here, because
-- the package below this one has no exceptions.
naturalFromInteger :: Integer -> Natural
naturalFromInteger (IS value)
  | isTrue# ((<#) value 0#) = underflow
naturalFromInteger (IN _) = underflow
naturalFromInteger value = naturalFromInteger# value
-- The rule below cannot match after the inliner copies the body, thus the
-- inliner must keep the call until phase 1.
{-# NOINLINE [0] naturalFromInteger #-}

-- A word is never negative, thus its conversion needs no sign check and
-- no 'Integer'. This is the path of @fromIntegral :: Word -> Natural@.
{-# RULES
"naturalFromInteger/wordToInteger" forall x. naturalFromInteger (wordToInteger x) = NS x
  #-}

instance Eq Natural where
  NS left == NS right = isTrue# (eqWord# left right)
  left == right = naturalToInteger left == naturalToInteger right

instance Ord Natural where
  compare (NS left) (NS right) = compareWord# left right
  compare left right = compare (naturalToInteger left) (naturalToInteger right)

compareWord# :: Word# -> Word# -> Ordering
compareWord# left right =
  case isTrue# (ltWord# left right) of
    True -> LT
    False ->
      case isTrue# (eqWord# left right) of
        True -> EQ
        False -> GT

instance Show Natural where
  showsPrec precedence value = showsPrec precedence (naturalToInteger value)

instance Num Natural where
  NS left + NS right =
    case addWordC# left right of
      (# result, 0# #) -> NS result
      _ -> naturalAddLarge (NS left) (NS right)
  left + right = naturalAddLarge left right
  NS left - NS right =
    case ltWord# left right of
      0# -> NS (minusWord# left right)
      _ -> underflow
  left - right = naturalSubLarge left right
  NS left * NS right =
    case timesWord2# left right of
      (# high, low #) ->
        case eqWord# high (int2Word# 0#) of
          1# -> NS low
          _ -> naturalMulLarge (NS left) (NS right)
  left * right = naturalMulLarge left right
  negate value =
    case value == naturalZero of
      True -> naturalZero
      False -> underflow
  abs value = value
  signum value = naturalFromInteger (signum (naturalToInteger value))
  fromInteger = naturalFromInteger

-- | The sum of two naturals is never negative, thus the conversion back
-- needs no sign check.
naturalAddLarge :: Natural -> Natural -> Natural
naturalAddLarge left right = naturalFromInteger# (naturalToInteger left + naturalToInteger right)
{-# NOINLINE naturalAddLarge #-}

naturalSubLarge :: Natural -> Natural -> Natural
naturalSubLarge left right =
  case left < right of
    True -> underflow
    False -> naturalFromInteger# (naturalToInteger left - naturalToInteger right)
{-# NOINLINE naturalSubLarge #-}

-- | The product of two naturals is never negative, thus the conversion back
-- needs no sign check.
naturalMulLarge :: Natural -> Natural -> Natural
naturalMulLarge left right = naturalFromInteger# (naturalToInteger left * naturalToInteger right)
{-# NOINLINE naturalMulLarge #-}

instance Real Natural where
  toRational value = toRational (naturalToInteger value)

instance Integral Natural where
  quot left right = naturalFromInteger (quot (naturalToInteger left) (naturalToInteger right))
  rem left right = naturalFromInteger (rem (naturalToInteger left) (naturalToInteger right))
  div left right = naturalFromInteger (div (naturalToInteger left) (naturalToInteger right))
  mod left right = naturalFromInteger (mod (naturalToInteger left) (naturalToInteger right))
  quotRem left right = naturalPair (quotRem (naturalToInteger left) (naturalToInteger right))
  divMod left right = naturalPair (divMod (naturalToInteger left) (naturalToInteger right))
  toInteger = naturalToInteger

naturalPair :: (Integer, Integer) -> (Natural, Natural)
naturalPair (left, right) = (naturalFromInteger left, naturalFromInteger right)

instance Enum Natural where
  succ value = value + naturalOne
  pred value = value - naturalOne
  toEnum value = naturalFromInteger (toInteger value)
  fromEnum value = fromInteger (naturalToInteger value)
  enumFrom first = naturalsFromThen (naturalToInteger first) (naturalToInteger first + 1)
  enumFromThen first second = naturalsFromThen (naturalToInteger first) (naturalToInteger second)
  enumFromTo first final = naturalsFromThenTo (naturalToInteger first) (naturalToInteger first + 1) (naturalToInteger final)
  enumFromThenTo first second final = naturalsFromThenTo (naturalToInteger first) (naturalToInteger second) (naturalToInteger final)

naturalsFromThen :: Integer -> Integer -> [Natural]
naturalsFromThen first second =
  case second >= first of
    True -> naturalFromInteger first : naturalsFromThen second (second + (second - first))
    False -> naturalsFromThenTo first second 0

naturalsFromThenTo :: Integer -> Integer -> Integer -> [Natural]
naturalsFromThenTo first second final = go first
  where
    step = second - first

    go value =
      case step >= 0 of
        True ->
          case value <= final of
            True -> naturalFromInteger value : go (value + step)
            False -> []
        False ->
          case value >= final && value >= 0 of
            True -> naturalFromInteger value : go (value + step)
            False -> []

-- GHC.Ix cannot hold this instance: GHC.Ix is an import of this module.
instance Ix Natural where
  range (lower, upper) = enumFromTo lower upper
  unsafeIndex (lower, _) value = fromIntegral (value - lower)
  index bounds value =
    case inRange bounds value of
      True -> unsafeIndex bounds value
      False -> indexError bounds value "Natural"
  inRange (lower, upper) value = lower <= value && value <= upper

instance Read Natural where
  readPrec = do
    value <- readPrec :: ReadPrec Integer
    case value < 0 of
      True -> pfail
      False -> return (naturalFromInteger value)

instance Bits Natural where
  left .&. right = naturalFromInteger (naturalToInteger left .&. naturalToInteger right)
  left .|. right = naturalFromInteger (naturalToInteger left .|. naturalToInteger right)
  xor left right = naturalFromInteger (xor (naturalToInteger left) (naturalToInteger right))
  complement _ = underflow
  shift value amount = naturalFromInteger (shift (naturalToInteger value) amount)
  rotate value amount = naturalFromInteger (rotate (naturalToInteger value) amount)
  zeroBits = naturalZero
  bit position = naturalFromInteger (bit position)
  testBit value = testBit (naturalToInteger value)
  bitSizeMaybe _ = Nothing
  bitSize _ = bitSize (0 :: Integer)
  isSigned _ = False
  shiftL value amount = naturalFromInteger (shiftL (naturalToInteger value) amount)
  unsafeShiftL value amount = naturalFromInteger (unsafeShiftL (naturalToInteger value) amount)
  shiftR value amount = naturalFromInteger (shiftR (naturalToInteger value) amount)
  unsafeShiftR value amount = naturalFromInteger (unsafeShiftR (naturalToInteger value) amount)
  popCount value = popCount (naturalToInteger value)

-- | The integer base-two logarithm. Zero gives zero.
naturalLog2 :: Natural -> Word
naturalLog2 value = count value 0
  where
    count remaining result =
      if remaining < 2
        then result
        else count (quot remaining 2) (result + 1)

-- | Convert a magnitude to a natural number in canonical form.
naturalFromBigNat# :: BigNat# -> Natural
naturalFromBigNat# magnitude = naturalFromInteger# (integerFromMagnitude# 1# magnitude)

-- | The magnitude of a 'Natural'.
naturalToBigNat# :: Natural -> BigNat#
naturalToBigNat# (NS word) = bigNatFromWord# word
naturalToBigNat# (NB magnitude) = magnitude

-- | Whether a natural number is 0.
naturalIsZero :: Natural -> Bool
naturalIsZero (NS word) = isTrue# (eqWord# word 0##)
naturalIsZero (NB _) = False

-- | Whether a natural number is 1.
naturalIsOne :: Natural -> Bool
naturalIsOne (NS word) = isTrue# (eqWord# word 1##)
naturalIsOne (NB _) = False

-- | The natural number with the value of a machine word.
naturalFromWord# :: Word# -> Natural
naturalFromWord# = NS

-- | The natural number with the value of a machine word.
naturalFromWord :: Word -> Natural
naturalFromWord (W# word) = NS word

-- | The low machine word of a natural number.
naturalToWord# :: Natural -> Word#
naturalToWord# (NS word) = word
naturalToWord# (NB magnitude) = indexWordArray# magnitude 0#

-- | The low machine word of a natural number.
naturalToWord :: Natural -> Word
naturalToWord value = W# (naturalToWord# value)

-- | The value of a natural number as a machine word, or the largest word
-- when the value does not fit.
naturalToWordClamp# :: Natural -> Word#
naturalToWordClamp# (NS word) = word
naturalToWordClamp# (NB _) = not# 0##

-- | The value of a natural number as a machine word, or the largest word
-- when the value does not fit.
naturalToWordClamp :: Natural -> Word
naturalToWordClamp value = W# (naturalToWordClamp# value)

-- | The value of a natural number as a machine word, if it fits.
naturalToWordMaybe# :: Natural -> (# (# #) | Word# #)
naturalToWordMaybe# (NS word) = (# | word #)
naturalToWordMaybe# (NB _) = (# (# #) | #)
