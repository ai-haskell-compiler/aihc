module Main where

import A (T (..))
import C (answer)

main :: IO ()
main = print (answer T)
