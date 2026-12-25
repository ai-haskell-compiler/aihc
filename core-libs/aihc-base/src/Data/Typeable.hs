-- | This module re-exports "GHC.Internal.Data.Typeable". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Typeable
  ( module GHC.Internal.Data.Typeable,
  )
where

import GHC.Internal.Data.Typeable
