-- | This module re-exports "GHC.Internal.Generics". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Generics
  ( module GHC.Internal.Generics,
  )
where

import GHC.Internal.Generics
