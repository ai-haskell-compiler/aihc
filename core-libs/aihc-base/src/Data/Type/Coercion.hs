-- | This module re-exports "GHC.Internal.Data.Type.Coercion". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Type.Coercion
  ( module GHC.Internal.Data.Type.Coercion,
  )
where

import GHC.Internal.Data.Type.Coercion
