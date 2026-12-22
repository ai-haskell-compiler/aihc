-- | This module re-exports "GHC.Internal.Foreign.C.Types". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.C.Types
  ( module GHC.Internal.Foreign.C.Types,
  )
where

import GHC.Internal.Foreign.C.Types
