module Main (main) where

import Base.List (reverse)
import Sorted (sorted)
import Prelude hiding (reverse)

seven :: Int
seven = 8

main :: IO ()
main = print (seven : reverse sorted)
