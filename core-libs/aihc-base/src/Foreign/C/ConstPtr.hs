-- | This module re-exports "GHC.Internal.Foreign.C.ConstPtr". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Foreign.C.ConstPtr
  ( module GHC.Internal.Foreign.C.ConstPtr,
  )
where

import GHC.Internal.Foreign.C.ConstPtr
