-- | This module re-exports "GHC.Internal.IO.Handle.Text". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.IO.Handle.Text
  ( module GHC.Internal.IO.Handle.Text,
  )
where

import GHC.Internal.IO.Handle.Text
