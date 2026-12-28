module R where

import U

data S = S Int Int

data T = T {-# UNPACK #-} !S Int

run :: Int -> Int
run n = second (T (S n (n + 1)) (n + 2))
