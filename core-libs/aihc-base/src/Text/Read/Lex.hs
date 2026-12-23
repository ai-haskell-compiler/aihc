-- | This module re-exports "GHC.Internal.Text.Read.Lex". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module Text.Read.Lex
  ( module GHC.Internal.Text.Read.Lex,
  )
where

import GHC.Internal.Text.Read.Lex
