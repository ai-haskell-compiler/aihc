-- | This module re-exports "GHC.Internal.IO.Handle.Internals" of @aihc-internal@.
module GHC.IO.Handle.Internals
  ( module GHC.Internal.IO.Handle.Internals,
  )
where

import GHC.Internal.IO.Handle.Internals hiding (closeHandle)
