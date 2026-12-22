-- | This module re-exports "GHC.Internal.Foreign.C.Error". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.C.Error
  ( module GHC.Internal.Foreign.C.Error,
  )
where

import GHC.Internal.Foreign.C.Error
