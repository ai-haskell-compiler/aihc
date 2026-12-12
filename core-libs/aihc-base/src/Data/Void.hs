module Data.Void
  ( Void,
    absurd,
    vacuous,
  )
where

import GHC.Internal.Base (Void)
import GHC.Internal.Exception.Type (Exception)
import Prelude (Bool (..), Eq (..), Functor (..), Ord (..), Ordering (..), Read (..), Semigroup (..), Show (..), seq)

absurd :: Void -> a
absurd impossible = impossible `seq` absurd impossible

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
