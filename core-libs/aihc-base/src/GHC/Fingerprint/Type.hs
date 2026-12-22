-- | This module re-exports "GHC.Internal.Fingerprint.Type". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Fingerprint.Type
  ( module GHC.Internal.Fingerprint.Type,
  )
where

import GHC.Internal.Fingerprint.Type
