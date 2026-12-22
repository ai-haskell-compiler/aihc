-- | This module re-exports "GHC.Internal.Data.Functor". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Functor
  ( module GHC.Internal.Data.Functor,
  )
where

import GHC.Internal.Data.Functor
