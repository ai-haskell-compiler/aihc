-- | This module re-exports "GHC.Internal.IO.Encoding.Latin1". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Encoding.Latin1
  ( module GHC.Internal.IO.Encoding.Latin1,
  )
where

import GHC.Internal.IO.Encoding.Latin1
