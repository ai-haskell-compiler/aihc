-- | The 'Natural' type and its safe subtraction.
module GHC.Internal.Numeric.Natural
  ( Natural,
    minusNaturalMaybe,
  )
where

import GHC.Internal.Base (Maybe (..))
import GHC.Internal.Classes (Ord (..))
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Num (Num (..))
import GHC.Internal.Bignum.Natural (Natural)

-- | Subtraction that reports an underflow instead of throwing one.
minusNaturalMaybe :: Natural -> Natural -> Maybe Natural
minusNaturalMaybe left right =
  case left < right of
    True -> Nothing
    False -> Just (left - right)
