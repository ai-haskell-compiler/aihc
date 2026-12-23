-- | This module re-exports "GHC.Internal.Text.ParserCombinators.ReadPrec". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Text.ParserCombinators.ReadPrec
  ( module GHC.Internal.Text.ParserCombinators.ReadPrec,
  )
where

import GHC.Internal.Text.ParserCombinators.ReadPrec
