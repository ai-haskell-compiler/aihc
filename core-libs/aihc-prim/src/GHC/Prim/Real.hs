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
data Ratio a = a :% a

type Rational = Ratio Integer

class (Num a) => Fractional a where
  (/) :: a -> a -> a
  recip :: a -> a
  fromRational :: Rational -> a

  -- The defaults are mutually recursive, as they are in GHC: an instance
  -- must define at least one of @(/)@ and 'recip'. The one is spelled out
  -- because a literal in this module would need the class of the literal.
  recip value = fromInteger (IS 1#) / value
  left / right = left * recip right

infixl 7 /
