-- | This module re-exports "GHC.Internal.Data.STRef". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.STRef
  ( module GHC.Internal.Data.STRef,
  )
where

import GHC.Internal.Data.STRef
