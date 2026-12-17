-- | Safe coercions between types that have the same representation.
module Data.Coerce (Coercible, coerce) where

import GHC.Prim (coerce)
import GHC.Types (Coercible)
