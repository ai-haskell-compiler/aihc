{-# LANGUAGE MagicHash #-}

-- | The 'Enum' class that arithmetic sequences desugar through, and the
-- 'Bounded' class beside it. GHC defines both in @GHC.Internal.Enum@; aihc
-- keeps them in the prim package because the compiler's built-in scope only
-- loads prim modules, and because the type checker recognizes a stock class
-- by its package, module and name, and it may name the prim package only.
--
-- The instances stay in @GHC.Enum@.
module GHC.Prim.Enum
  ( Enum (..),
    Bounded (..),
  )
where

import GHC.Prim (Int#, not#, uncheckedShiftRL#, word2Int#, (+#), (-#), (<#), (>#))
import GHC.Types (Int (..))

-- | A type with values that have a fixed order and that map to 'Int'
-- values. Arithmetic sequences such as @[x .. y]@ use this class.
class Enum a where
  -- | Give the next value. It can fail with an error for the last value.
  -- For a floating-point type, it adds 1 and does not give the next representable value.
  succ :: a -> a

  -- | Give the previous value. It can fail with an error for the first value.
  -- For a floating-point type, it subtracts 1 and does not give the previous representable value.
  pred :: a -> a

  -- | Convert an 'Int' to a value. It can fail with an error if the number
  -- has no matching value.
  toEnum :: Int -> a

  -- | Convert a value to an 'Int'.
  fromEnum :: a -> Int

  -- | Give the values from the first value on. This is the sequence @[x ..]@.
  -- The sequence of a bounded type ends at its last value.
  -- The sequence of an unbounded type, such as 'Integer', does not end.
  enumFrom :: a -> [a]

  -- | Give the values from the first value in steps. The step is the
  -- difference to the second value. This is the sequence @[x, y ..]@.
  enumFromThen :: a -> a -> [a]

  -- | Give the values from the first value up to the second value. This is
  -- the sequence @[x .. y]@. For a floating-point type, the last value can be
  -- up to half a step after the second value.
  enumFromTo :: a -> a -> [a]

  -- | Give the values from the first value in steps, up to the last value.
  -- The step is the difference between the first two values. This is the
  -- sequence @[x, y .. z]@. For a floating-point type, the last value can be
  -- up to half a step after the last value that you give.
  enumFromThenTo :: a -> a -> a -> [a]

  succ value = case fromEnum value of
    I# index -> toEnum (I# ((+#) index 1#))
  pred value = case fromEnum value of
    I# index -> toEnum (I# ((-#) index 1#))
  enumFrom value = enumMap toEnum (enumIndices 0# (fromEnum value) (I# 1#) maximumInt)
  enumFromThen first second = case fromEnum first of
    I# x -> case fromEnum second of
      I# y -> case (<#) y x of
        1# -> enumMap toEnum (enumIndices 1# (I# x) (I# ((-#) y x)) minimumInt)
        _ -> enumMap toEnum (enumIndices 0# (I# x) (I# ((-#) y x)) maximumInt)
  enumFromTo first last = enumMap toEnum (enumIndices 0# (fromEnum first) (I# 1#) (fromEnum last))
  enumFromThenTo first second last = case fromEnum first of
    I# x -> case fromEnum second of
      I# y -> enumMap toEnum (enumIndices ((<#) y x) (I# x) (I# ((-#) y x)) (fromEnum last))

maximumInt :: Int
maximumInt = I# (word2Int# (uncheckedShiftRL# (not# 0##) 1#))

minimumInt :: Int
minimumInt = case maximumInt of
  I# value -> I# ((-#) ((-#) 0# value) 1#)

enumMap :: (a -> b) -> [a] -> [b]
enumMap _ [] = []
enumMap f (x : xs) = f x : enumMap f xs

-- Stop before an Int step can wrap.
enumIndices :: Int# -> Int -> Int -> Int -> [Int]
enumIndices descending (I# value) (I# step) (I# last) =
  case descending of
    1# -> case (<#) value last of
      1# -> []
      _ ->
        I# value : case (+#) value step of
          next -> case (>#) next value of
            1# -> []
            _ -> enumIndices descending (I# next) (I# step) (I# last)
    _ -> case (>#) value last of
      1# -> []
      _ ->
        I# value : case (+#) value step of
          next -> case (<#) next value of
            1# -> []
            _ -> enumIndices descending (I# next) (I# step) (I# last)

-- | A type with a smallest value and a largest value.
class Bounded a where
  -- | The smallest value of the type.
  minBound :: a

  -- | The largest value of the type.
  maxBound :: a
