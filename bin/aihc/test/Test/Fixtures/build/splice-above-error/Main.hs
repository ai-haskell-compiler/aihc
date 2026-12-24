-- | A module that imports a name from a splice.
module Main (main) where

import Middle (middle)

main :: IO ()
main = pure middle
