-- | This module re-exports "GHC.Internal.TypeNats". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.TypeNats
  ( module GHC.Internal.TypeNats,
  )
where

import GHC.Internal.TypeNats
