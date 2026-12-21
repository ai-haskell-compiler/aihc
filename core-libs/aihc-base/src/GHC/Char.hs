-- | Operations on characters. This module re-exports them from
-- "GHC.Internal.Char", which has the module name of GHC's @ghc-internal@.
module GHC.Char
  ( chr,
    eqChar,
    neChar,
  )
where

import GHC.Internal.Char (chr, eqChar, neChar)
