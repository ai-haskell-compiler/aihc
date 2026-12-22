-- | This module re-exports "GHC.Internal.IO.Runtime.Open". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Runtime.Open
  ( module GHC.Internal.IO.Runtime.Open,
  )
where

import GHC.Internal.IO.Runtime.Open
