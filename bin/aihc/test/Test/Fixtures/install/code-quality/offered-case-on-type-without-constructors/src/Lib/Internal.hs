module Lib.Internal (R (..), run) where

import GHC.Types (Int)

data R = R Int | Q

{-# NOINLINE run #-}
run :: Int -> R
run x = R x
