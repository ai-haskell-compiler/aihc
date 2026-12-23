-- | This module re-exports "GHC.Internal.System.Environment.Blank". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module System.Environment.Blank
  ( module GHC.Internal.System.Environment.Blank,
  )
where

import GHC.Internal.System.Environment.Blank
