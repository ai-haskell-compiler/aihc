-- | GHC declares these items here and re-exports them from "Text.ParserCombinators.ReadPrec".
-- @aihc-internal@ depends on @aihc-base@ rather than the other way round,
-- so the declarations live in "Text.ParserCombinators.ReadPrec" and this module re-exports them.
module GHC.Internal.Text.ParserCombinators.ReadPrec
  ( module Text.ParserCombinators.ReadPrec,
  )
where

import Text.ParserCombinators.ReadPrec
