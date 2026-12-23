-- | This module re-exports "GHC.Internal.ResponseFile". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.ResponseFile
  ( module GHC.Internal.ResponseFile,
  )
where

import GHC.Internal.ResponseFile
