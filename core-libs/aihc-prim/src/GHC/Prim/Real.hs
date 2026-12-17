{-# LANGUAGE MagicHash #-}

-- | The types that a fractional literal desugars to.
--
-- A fractional literal becomes @fromRational (numerator :% denominator)@.
-- The compiler builds that expression from the built-in scope, so the
-- ratio type and the Fractional class must live in the primitive package.
-- @GHC.Real@ of @aihc-base@ exports these declarations again.
module GHC.Prim.Real
  ( Fractional (..),
    Ratio (..),
    Rational,
  )
where

import GHC.Prim.Integer (Integer (..))
import GHC.Prim.Num (Num (..))

-- | As in @base@, the constructor is @(:%)@.
-- | A fraction of two values. The first value is the numerator and the
-- second value is the denominator.
data Ratio a = a :% a

-- | A fraction of two 'Integer' values.
type Rational = Ratio Integer

-- | The class of numbers that can be divided. Fractional literals use
-- 'fromRational'.
class (Num a) => Fractional a where
  -- | Divide the first number by the second number. By default, @x / y@ is
  -- @x * recip y@.
  (/) :: a -> a -> a

  -- | Give the reciprocal of a number. By default, @recip x@ is @1 / x@.
  recip :: a -> a

  -- | Convert a 'Rational' to the type. Fractional literals use this method.
  fromRational :: Rational -> a

  -- The defaults are mutually recursive, as they are in GHC: an instance
  -- must define at least one of @(/)@ and 'recip'. The one is spelled out
  -- because a literal in this module would need the class of the literal.
  recip value = fromInteger (IS 1#) / value
  left / right = left * recip right

infixl 7 /
