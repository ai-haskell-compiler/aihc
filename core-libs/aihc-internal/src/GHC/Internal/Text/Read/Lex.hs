-- | GHC declares these items here and re-exports them from "Text.Read.Lex".
-- @aihc-internal@ depends on @aihc-base@ rather than the other way round,
-- so the declarations live in "Text.Read.Lex" and this module re-exports them.
module GHC.Internal.Text.Read.Lex
  ( module Text.Read.Lex,
  )
where

import Text.Read.Lex
