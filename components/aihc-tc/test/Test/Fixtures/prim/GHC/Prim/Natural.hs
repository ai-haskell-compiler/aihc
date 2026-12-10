{-# LANGUAGE MagicHash #-}

-- | The arbitrary-precision non-negative integer type. The type checker
-- names it as the kind of a type-level natural literal.
module GHC.Prim.Natural
  ( Natural (..)
  )
where

import GHC.Prim (ByteArray#, Word#)

-- | An arbitrary-precision non-negative integer. A value that fits in a
-- 'Word#' is in 'NS'. A larger value is a magnitude in 'NB'.
data Natural
  = NS Word#
  | NB ByteArray#
