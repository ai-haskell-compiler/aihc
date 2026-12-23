-- | This module re-exports "GHC.Internal.Control.Exception.Base". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Exception.Base
  ( module GHC.Internal.Control.Exception.Base,
  )
where

import GHC.Internal.Control.Exception.Base
