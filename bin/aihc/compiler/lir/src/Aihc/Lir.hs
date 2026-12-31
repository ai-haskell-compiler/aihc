-- | Lir, the low-level intermediate language between GC-GRIN and the machine
-- backends. See @docs/lir.md@.
module Aihc.Lir
  ( module Aihc.Lir.Syntax,
    LirParseError,
    parseModule,
    renderParseError,
    renderModule,
    LintError (..),
    lintModule,
    renderLintError,
    LoadError (..),
    renderLoadError,
    expandIncludes,
    loadModule,
  )
where

import Aihc.Lir.Lint
import Aihc.Lir.Parser
import Aihc.Lir.Pretty (renderModule)
import Aihc.Lir.Resolve
import Aihc.Lir.Syntax
