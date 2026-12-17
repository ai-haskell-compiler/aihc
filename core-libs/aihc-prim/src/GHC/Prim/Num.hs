{-# LANGUAGE MagicHash #-}

module GHC.Prim.Num
  ( Integer,
    Num (..),
    integerAdd,
    integerFromTwoWords#,
    integerNegate,
    integerShiftL#,
  )
where

import GHC.Prim (negateInt#, (*#), (+#), (-#), (<#))
import GHC.Prim.Integer
  ( Integer (..),
    integerAbs,
    integerAdd,
    integerFromTwoWords#,
    integerMul,
    integerNegate,
    integerShiftL#,
    integerSignum,
    integerSub,
    integerToInt#,
  )
import GHC.Types (Int (..))

-- | The class of numbers. Integer literals use 'fromInteger'. An instance
-- for an exact type must obey these laws. The instances for floating-point
-- types can break them, because rounding and values such as NaN change the
-- result. For example, @(x + y) + z@ can be different from @x + (y + z)@.
--
-- > (x + y) + z == x + (y + z)
-- > x + y == y + x
-- > fromInteger 0 + x == x
-- > negate x + x == fromInteger 0
-- > (x * y) * z == x * (y * z)
-- > fromInteger 1 * x == x
-- > x * fromInteger 1 == x
-- > x * (y + z) == (x * y) + (x * z)
-- > (x + y) * z == (x * z) + (y * z)
-- > abs x * signum x == x
class Num a where
  -- | Add two numbers.
  (+) :: a -> a -> a

  -- | Subtract the second number from the first number. By default,
  -- @x - y@ is @x + negate y@.
  (-) :: a -> a -> a

  -- | Multiply two numbers.
  (*) :: a -> a -> a

  -- | Change the sign of a number. By default, @negate x@ is @0 - x@.
  negate :: a -> a

  -- | Give the absolute value of a number.
  abs :: a -> a

  -- | Give the sign of a number. The result is -1, 0, or 1 for a type of
  -- integers.
  signum :: a -> a

  -- | Convert an 'Integer' to the type. Integer literals use this method.
  fromInteger :: Integer -> a

  -- The defaults are mutually recursive, as they are in GHC: an
  -- instance must define at least one of @(-)@ and 'negate'. The zero
  -- is spelled out because a literal in this module would need the
  -- 'fromInteger' that the class is still declaring.
  left - right = left + negate right
  negate value = fromInteger (IS 0#) - value

infixl 6 +, -

infixl 7 *

instance Num Integer where
  (+) = integerAdd
  (-) = integerSub
  (*) = integerMul
  negate = integerNegate
  abs = integerAbs
  signum = integerSignum
  fromInteger x = x

instance Num Int where
  I# x + I# y = I# ((+#) x y)
  I# x - I# y = I# ((-#) x y)
  I# x * I# y = I# ((*#) x y)
  negate (I# x) = I# (negateInt# x)
  abs (I# x) =
    case (<#) x 0# of
      0# -> I# x
      _ -> I# ((-#) 0# x)
  signum (I# x) =
    case x of
      0# -> I# 0#
      _ ->
        case (<#) x 0# of
          0# -> I# 1#
          _ -> I# ((-#) 0# 1#)
  fromInteger x = I# (integerToInt# x)
