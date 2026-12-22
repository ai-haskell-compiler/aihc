-- | This module re-exports "GHC.Internal.Control.Monad.IO.Class". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Control.Monad.IO.Class
  ( module GHC.Internal.Control.Monad.IO.Class,
  )
where

import GHC.Internal.Control.Monad.IO.Class
