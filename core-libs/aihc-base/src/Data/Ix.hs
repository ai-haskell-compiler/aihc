-- | The 'Ix' class for index types.
module Data.Ix
  ( Ix (range, index, inRange, rangeSize),
  )
where

import GHC.Ix (Ix (inRange, index, range, rangeSize))
