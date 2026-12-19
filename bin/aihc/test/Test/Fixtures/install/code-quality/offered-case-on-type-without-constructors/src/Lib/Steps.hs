-- The chain is deeper than the graft. Each of step0 and step1 makes two
-- calls, so the shrinking pass does not copy them. The grow pass then
-- copies the full chain in one pass, and step3 comes from the offered
-- bodies on demand.
module Lib.Steps (step0, step1, step2, step3) where

import GHC.Prim (seq)
import GHC.Types (Int)
import Lib.Internal (R (..), run)

{-# INLINE step0 #-}
step0 :: Int -> Int
step0 x = step1 x `seq` step1 x

{-# INLINE step1 #-}
step1 :: Int -> Int
step1 x = step2 x `seq` step2 x

{-# INLINE step2 #-}
step2 :: Int -> Int
step2 x = step3 x

{-# INLINE step3 #-}
step3 :: Int -> Int
step3 x = case run x of
  R y -> y
  Q -> x
