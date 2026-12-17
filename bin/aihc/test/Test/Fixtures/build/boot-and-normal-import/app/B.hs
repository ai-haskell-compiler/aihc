module B where

import {-# SOURCE #-} A (T)

next :: Int -> Int
next n = n + 1

ignore :: T -> ()
ignore _ = ()
