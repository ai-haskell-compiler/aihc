-- | This module re-exports "GHC.Internal.Foreign.C.String". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.C.String
  ( module GHC.Internal.Foreign.C.String,
  )
where

import GHC.Internal.Foreign.C.String
