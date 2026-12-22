-- | This module re-exports "GHC.Internal.List". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.List
  ( module GHC.Internal.List,
  )
where

import GHC.Internal.List
