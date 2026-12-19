-- The boot file gives R without its constructors. Thus the interface of
-- this module imports R with no constructor list.
module Lib.Class (classy) where

import GHC.Prim (seq)
import GHC.Types (Int)
import {-# SOURCE #-} Lib.Internal (run)

{-# INLINE classy #-}
classy :: Int -> Int
classy x = run x `seq` x
