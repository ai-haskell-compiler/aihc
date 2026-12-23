-- | This module re-exports "GHC.Internal.Data.List.NonEmpty". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.List.NonEmpty
  ( module GHC.Internal.Data.List.NonEmpty,
  )
where

import GHC.Internal.Data.List.NonEmpty
