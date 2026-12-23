-- | This module re-exports "GHC.Internal.Fingerprint". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Fingerprint
  ( module GHC.Internal.Fingerprint,
  )
where

import GHC.Internal.Fingerprint
