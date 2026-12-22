-- | This module re-exports "GHC.Internal.Data.Tuple". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Tuple
  ( module GHC.Internal.Data.Tuple,
  )
where

import GHC.Internal.Data.Tuple
