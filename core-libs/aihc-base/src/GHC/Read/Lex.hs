-- | This module re-exports "GHC.Internal.Read.Lex". The code has the module name of
-- GHC's @ghc-internal@, so a later change can move it to @aihc-internal@.
module GHC.Read.Lex
  ( module GHC.Internal.Read.Lex,
  )
where

import GHC.Internal.Read.Lex
