module A where

import B (next)

data T = T

value :: T -> Int
value T = next 40
