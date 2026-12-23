-- | This module re-exports "GHC.Internal.Data.Char". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Char
  ( module GHC.Internal.Data.Char,
  )
where

import GHC.Internal.Data.Char
