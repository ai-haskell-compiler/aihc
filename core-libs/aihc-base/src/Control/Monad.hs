-- | This module re-exports "GHC.Internal.Control.Monad". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Monad
  ( module GHC.Internal.Control.Monad,
  )
where

import GHC.Internal.Control.Monad
