-- | A module that imports modules of aihc-base. When the build compiles
-- aihc-base into the store in the same command, this module reads the
-- optimizer interfaces of aihc-base from the staging directory.
module Unwrap (total) where

import Data.List (foldl')

total :: [Int] -> Int
total = foldl' (+) 0
