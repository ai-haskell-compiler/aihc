-- | This module re-exports "GHC.Internal.Control.Monad.ST.Lazy". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Monad.ST.Lazy
  ( module GHC.Internal.Control.Monad.ST.Lazy,
  )
where

import GHC.Internal.Control.Monad.ST.Lazy
