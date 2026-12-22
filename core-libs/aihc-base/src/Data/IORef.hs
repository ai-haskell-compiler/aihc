-- | This module re-exports "GHC.Internal.Data.IORef". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.IORef
  ( module GHC.Internal.Data.IORef,
  )
where

import GHC.Internal.Data.IORef
