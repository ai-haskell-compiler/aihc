-- | This module re-exports "GHC.Internal.Word". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Word
  ( module GHC.Internal.Word,
  )
where

import GHC.Internal.Word
