-- | This module re-exports "GHC.Internal.IO.Exception". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Exception
  ( module GHC.Internal.IO.Exception,
  )
where

import GHC.Internal.IO.Exception
