module Scale (scale) where

scale :: Int -> (Int, Int -> Int)
scale n = (n, \y -> y * n)

-- The pragma keeps the lambda in this module.
{-# NOINLINE scale #-}
