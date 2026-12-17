-- | The 'Void' type, which has no values.
module Data.Void
  ( Void,
    absurd,
    vacuous,
  )
where

import GHC.Internal.Base (Void)
import GHC.Internal.Exception.Type (Exception)
import Prelude (Bool (..), Eq (..), Functor (..), Ord (..), Ordering (..), Read (..), Semigroup (..), Show (..), seq)

-- | Make a value of any type from a 'Void' value.
-- 'Void' has no values, so no program can call this function with a defined value.
absurd :: Void -> a
absurd impossible = impossible `seq` absurd impossible

-- | Change the type of a functor that holds no values.
-- This is @fmap absurd@.
vacuous :: (Functor f) => f Void -> f a
vacuous = fmap absurd

-- | 'Void' has no values, so no two of them can differ.
instance Eq Void where
  _ == _ = True
  _ /= _ = False

instance Ord Void where
  compare _ _ = EQ
  _ < _ = False
  _ <= _ = True
  _ > _ = False
  _ >= _ = True
  max left _ = left
  min left _ = left

-- | No text gives a 'Void' value, so each parse fails.
instance Read Void where
  readsPrec _ _ = []

instance Show Void where
  showsPrec _ = absurd

-- | GHC base has this instance. For example, @webauthn@ uses 'Void' as an
-- error type that has no values.
instance Exception Void

instance Semigroup Void where
  left <> _ = left
