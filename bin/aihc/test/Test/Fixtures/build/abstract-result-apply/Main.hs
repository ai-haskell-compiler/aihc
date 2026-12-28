{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}

module Main (main) where

import Data.IORef (newIORef, readIORef)
import GHC.Exts (TYPE)

-- The result has an abstract representation. The function gets one argument
-- from functions with one parameter and from functions with two parameters.
apply :: forall r a (b :: TYPE r). Int -> (a -> b) -> a -> b
apply count function argument
  | count > 0 = apply (count - 1) function argument
  | otherwise = function argument
{-# NOINLINE apply #-}

ones :: [Int -> Int]
ones = [\value -> value * 3 + 1, \value -> value - 1]
{-# NOINLINE ones #-}

twos :: [Int -> Int -> Int]
twos = [\left right -> left * 5 + right, \left right -> left - right]
{-# NOINLINE twos #-}

main :: IO ()
main = do
  one <- newIORef ones >>= readIORef
  two <- newIORef twos >>= readIORef
  print ([apply 2 function 4 | function <- one], [apply 2 function 4 2 | function <- two])
