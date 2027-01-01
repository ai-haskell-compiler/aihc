module Demo where

import GHC.Classes (Eq, Ord)

data Color = Red | Green
  deriving (Eq, Ord)

data Large = Large Color Color Color Color Color Color Color Color Color Color Color Color Color Color Color
  deriving (Eq, Ord)
