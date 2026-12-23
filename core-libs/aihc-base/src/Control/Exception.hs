-- | This module re-exports "GHC.Internal.Control.Exception". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Exception
  ( module GHC.Internal.Control.Exception,
  )
where

import GHC.Internal.Control.Exception
