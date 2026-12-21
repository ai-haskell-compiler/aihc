-- | This module re-exports "GHC.Internal.Err". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Err
  ( module GHC.Internal.Err,
  )
where

import GHC.Internal.Err
