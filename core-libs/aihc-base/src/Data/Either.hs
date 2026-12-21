-- | This module re-exports "GHC.Internal.Data.Either". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Data.Either
  ( module GHC.Internal.Data.Either,
  )
where

import GHC.Internal.Data.Either
