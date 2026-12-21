-- | This module re-exports "GHC.Internal.Exception". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Exception
  ( module GHC.Internal.Exception,
  )
where

import GHC.Internal.Exception
