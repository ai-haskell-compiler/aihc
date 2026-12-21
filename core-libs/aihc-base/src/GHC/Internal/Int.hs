{-# LANGUAGE MagicHash #-}

-- | The signed integer types of fixed size.
module GHC.Internal.Int
  ( Int (..),
    Int8 (..),
    Int16 (..),
    Int32 (..),
    Int64 (..),

    -- * Shifts
    uncheckedIShiftL64#,
    uncheckedIShiftRA64#,

    -- * Equality operators
    eqInt,
    neInt,
    gtInt,
    geInt,
    ltInt,
    leInt,
    eqInt8,
    neInt8,
    gtInt8,
    geInt8,
    ltInt8,
    leInt8,
    eqInt16,
    neInt16,
    gtInt16,
    geInt16,
    ltInt16,
    leInt16,
    eqInt32,
    neInt32,
    gtInt32,
    geInt32,
    ltInt32,
    leInt32,
    eqInt64,
    neInt64,
    gtInt64,
    geInt64,
    ltInt64,
    leInt64,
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
    eqInt8#,
    neInt8#,
    gtInt8#,
    geInt8#,
    ltInt8#,
    leInt8#,
    eqInt16#,
    neInt16#,
    gtInt16#,
    geInt16#,
    ltInt16#,
    leInt16#,
    eqInt32#,
    neInt32#,
    gtInt32#,
    geInt32#,
    ltInt32#,
    leInt32#,
    eqInt64#,
    neInt64#,
    gtInt64#,
    geInt64#,
    ltInt64#,
    leInt64#,
    uncheckedIShiftL64#,
    uncheckedIShiftRA64#,
    (/=#),
    (<=#),
    (==#),
    (>#),
    (>=#),
  )
import GHC.Types (Bool, Int (..), isTrue#)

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

-- The comparison functions that rewrite rules match on, as in GHC. A rule
-- names @eqInt8@ rather than @==@ because a class method has become the
-- instance's own method by the time rules fire.

-- | The comparison functions for 'Int'.
-- They test equal, not equal, greater, greater or equal, less, and less or equal.
eqInt, neInt, gtInt, geInt, ltInt, leInt :: Int -> Int -> Bool
eqInt (I# x) (I# y) = isTrue# ((==#) x y)
neInt (I# x) (I# y) = isTrue# ((/=#) x y)
gtInt (I# x) (I# y) = isTrue# ((>#) x y)
geInt (I# x) (I# y) = isTrue# ((>=#) x y)
ltInt (I# x) (I# y) = isTrue# ((<#) x y)
leInt (I# x) (I# y) = isTrue# ((<=#) x y)

-- | The comparison functions for 'Int8'.
-- They test equal, not equal, greater, greater or equal, less, and less or equal.
eqInt8, neInt8, gtInt8, geInt8, ltInt8, leInt8 :: Int8 -> Int8 -> Bool
eqInt8 (I8# x) (I8# y) = isTrue# (eqInt8# x y)
neInt8 (I8# x) (I8# y) = isTrue# (neInt8# x y)
gtInt8 (I8# x) (I8# y) = isTrue# (gtInt8# x y)
geInt8 (I8# x) (I8# y) = isTrue# (geInt8# x y)
ltInt8 (I8# x) (I8# y) = isTrue# (ltInt8# x y)
leInt8 (I8# x) (I8# y) = isTrue# (leInt8# x y)

-- | The comparison functions for 'Int16'.
-- They test equal, not equal, greater, greater or equal, less, and less or equal.
eqInt16, neInt16, gtInt16, geInt16, ltInt16, leInt16 :: Int16 -> Int16 -> Bool
eqInt16 (I16# x) (I16# y) = isTrue# (eqInt16# x y)
neInt16 (I16# x) (I16# y) = isTrue# (neInt16# x y)
gtInt16 (I16# x) (I16# y) = isTrue# (gtInt16# x y)
geInt16 (I16# x) (I16# y) = isTrue# (geInt16# x y)
ltInt16 (I16# x) (I16# y) = isTrue# (ltInt16# x y)
leInt16 (I16# x) (I16# y) = isTrue# (leInt16# x y)

-- | The comparison functions for 'Int32'.
-- They test equal, not equal, greater, greater or equal, less, and less or equal.
eqInt32, neInt32, gtInt32, geInt32, ltInt32, leInt32 :: Int32 -> Int32 -> Bool
eqInt32 (I32# x) (I32# y) = isTrue# (eqInt32# x y)
neInt32 (I32# x) (I32# y) = isTrue# (neInt32# x y)
gtInt32 (I32# x) (I32# y) = isTrue# (gtInt32# x y)
geInt32 (I32# x) (I32# y) = isTrue# (geInt32# x y)
ltInt32 (I32# x) (I32# y) = isTrue# (ltInt32# x y)
leInt32 (I32# x) (I32# y) = isTrue# (leInt32# x y)

-- | The comparison functions for 'Int64'.
-- They test equal, not equal, greater, greater or equal, less, and less or equal.
eqInt64, neInt64, gtInt64, geInt64, ltInt64, leInt64 :: Int64 -> Int64 -> Bool
eqInt64 (I64# x) (I64# y) = isTrue# (eqInt64# x y)
neInt64 (I64# x) (I64# y) = isTrue# (neInt64# x y)
gtInt64 (I64# x) (I64# y) = isTrue# (gtInt64# x y)
geInt64 (I64# x) (I64# y) = isTrue# (geInt64# x y)
ltInt64 (I64# x) (I64# y) = isTrue# (ltInt64# x y)
leInt64 (I64# x) (I64# y) = isTrue# (leInt64# x y)
