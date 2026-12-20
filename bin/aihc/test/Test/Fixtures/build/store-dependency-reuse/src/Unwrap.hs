-- | A module that imports a module of aihc-heap. When the build compiles
-- aihc-heap into the store in the same command, this module reads the
-- optimizer interfaces of aihc-heap from the staging directory.
module Unwrap (total) where

import GHC.Exts.Heap.Constants (wORD_SIZE)

total :: [Int] -> Int
total = foldr (+) (wORD_SIZE - 8)
