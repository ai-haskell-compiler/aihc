-- | This module re-exports "GHC.Internal.Text.ParserCombinators.ReadP". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Text.ParserCombinators.ReadP
  ( module GHC.Internal.Text.ParserCombinators.ReadP,
  )
where

import GHC.Internal.Text.ParserCombinators.ReadP
