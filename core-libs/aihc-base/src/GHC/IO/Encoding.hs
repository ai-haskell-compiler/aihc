-- | This module re-exports "GHC.Internal.IO.Encoding". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Encoding
  ( module GHC.Internal.IO.Encoding,
  )
where

import GHC.Internal.IO.Encoding
