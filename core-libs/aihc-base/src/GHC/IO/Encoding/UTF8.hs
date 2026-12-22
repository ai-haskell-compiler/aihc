-- | This module re-exports "GHC.Internal.IO.Encoding.UTF8". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Encoding.UTF8
  ( module GHC.Internal.IO.Encoding.UTF8,
  )
where

import GHC.Internal.IO.Encoding.UTF8
