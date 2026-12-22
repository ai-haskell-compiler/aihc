-- | This module re-exports "GHC.Internal.ByteOrder". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.ByteOrder
  ( module GHC.Internal.ByteOrder,
  )
where

import GHC.Internal.ByteOrder
