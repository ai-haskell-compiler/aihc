-- | This module re-exports "GHC.Internal.Foreign.C.String.Encoding". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Foreign
  ( module GHC.Internal.Foreign.C.String.Encoding,
  )
where

import GHC.Internal.Foreign.C.String.Encoding
