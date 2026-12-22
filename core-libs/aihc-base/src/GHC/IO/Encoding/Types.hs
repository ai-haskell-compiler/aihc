-- | This module re-exports "GHC.Internal.IO.Encoding.Types". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Encoding.Types
  ( module GHC.Internal.IO.Encoding.Types,
  )
where

import GHC.Internal.IO.Encoding.Types
