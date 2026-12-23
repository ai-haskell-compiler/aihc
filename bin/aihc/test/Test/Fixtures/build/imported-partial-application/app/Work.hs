module Work (work) where

-- | The code takes one argument, does work, and then gives a function. The
-- type shows two arguments.
work :: Int -> Int -> Int
work n = case countDown n of
  0 -> \y -> y
  m -> \y -> y + m
{-# NOINLINE work #-}

countDown :: Int -> Int
countDown n = if n <= 0 then n else countDown (n - 1)
{-# NOINLINE countDown #-}
