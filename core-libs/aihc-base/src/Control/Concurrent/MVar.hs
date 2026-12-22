-- | This module re-exports "GHC.Internal.Control.Concurrent.MVar". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Concurrent.MVar
  ( module GHC.Internal.Control.Concurrent.MVar,
  )
where

import GHC.Internal.Control.Concurrent.MVar
