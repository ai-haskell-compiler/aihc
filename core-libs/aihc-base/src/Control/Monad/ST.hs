-- | This module re-exports "GHC.Internal.Control.Monad.ST". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Monad.ST
  ( module GHC.Internal.Control.Monad.ST,
  )
where

import GHC.Internal.Control.Monad.ST
