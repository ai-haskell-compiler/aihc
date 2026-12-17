{-# LANGUAGE MagicHash #-}

-- | The signed integer types of fixed size.
module GHC.Int
  ( Int (..),
    Int8 (..),
    Int16 (..),
    Int32 (..),
    Int64 (..),
  )
where

import GHC.Internal.Integer (integerToInt#)
import GHC.Internal.Num (Num (..))
import GHC.Prim
  ( Int#,
    Int16#,
    Int32#,
    Int64#,
    Int8#,
    int16ToInt#,
    int32ToInt#,
    int64ToInt#,
    int8ToInt#,
    intToInt16#,
    intToInt32#,
    intToInt64#,
    intToInt8#,
    plusInt16#,
    plusInt32#,
    plusInt8#,
    subInt16#,
    subInt32#,
    subInt8#,
    timesInt16#,
    timesInt32#,
    timesInt8#,
    (*#),
    (+#),
    (-#),
    (<#),
  )
import GHC.Types (Int (..))

-- | The signed 8-bit integer type.
-- Arithmetic wraps around at the bounds of the type.
data Int8 = I8# Int8#

-- | The signed 16-bit integer type.
-- Arithmetic wraps around at the bounds of the type.
data Int16 = I16# Int16#

-- | The signed 32-bit integer type.
-- Arithmetic wraps around at the bounds of the type.
data Int32 = I32# Int32#

-- | The signed 64-bit integer type.
-- Arithmetic wraps around at the bounds of the type.
data Int64 = I64# Int64#

intAbs :: Int# -> Int#
intAbs value =
  case (<#) value 0# of
    0# -> value
    _ -> (-#) 0# value

intSignum :: Int# -> Int#
intSignum value =
  case value of
    0# -> 0#
    _ ->
      case (<#) value 0# of
        0# -> 1#
        _ -> (-#) 0# 1#

instance Num Int8 where
  I8# left + I8# right = I8# (plusInt8# left right)
  I8# left - I8# right = I8# (subInt8# left right)
  I8# left * I8# right = I8# (timesInt8# left right)
  negate (I8# value) = I8# (subInt8# (intToInt8# 0#) value)
  abs (I8# value) = I8# (intToInt8# (intAbs (int8ToInt# value)))
  signum (I8# value) = I8# (intToInt8# (intSignum (int8ToInt# value)))
  fromInteger value = I8# (intToInt8# (integerToInt# value))

instance Num Int16 where
  I16# left + I16# right = I16# (plusInt16# left right)
  I16# left - I16# right = I16# (subInt16# left right)
  I16# left * I16# right = I16# (timesInt16# left right)
  negate (I16# value) = I16# (subInt16# (intToInt16# 0#) value)
  abs (I16# value) = I16# (intToInt16# (intAbs (int16ToInt# value)))
  signum (I16# value) = I16# (intToInt16# (intSignum (int16ToInt# value)))
  fromInteger value = I16# (intToInt16# (integerToInt# value))

instance Num Int32 where
  I32# left + I32# right = I32# (plusInt32# left right)
  I32# left - I32# right = I32# (subInt32# left right)
  I32# left * I32# right = I32# (timesInt32# left right)
  negate (I32# value) = I32# (subInt32# (intToInt32# 0#) value)
  abs (I32# value) = I32# (intToInt32# (intAbs (int32ToInt# value)))
  signum (I32# value) = I32# (intToInt32# (intSignum (int32ToInt# value)))
  fromInteger value = I32# (intToInt32# (integerToInt# value))

instance Num Int64 where
  I64# left + I64# right = I64# (intToInt64# ((+#) (int64ToInt# left) (int64ToInt# right)))
  I64# left - I64# right = I64# (intToInt64# ((-#) (int64ToInt# left) (int64ToInt# right)))
  I64# left * I64# right = I64# (intToInt64# ((*#) (int64ToInt# left) (int64ToInt# right)))
  negate (I64# value) = I64# (intToInt64# ((-#) 0# (int64ToInt# value)))
  abs (I64# value) = I64# (intToInt64# (intAbs (int64ToInt# value)))
  signum (I64# value) = I64# (intToInt64# (intSignum (int64ToInt# value)))
  fromInteger value = I64# (intToInt64# (integerToInt# value))
