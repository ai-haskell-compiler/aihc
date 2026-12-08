-- | What the resolver gives for a compilation unit.
module Aihc.Resolve.Result
  ( ResolvedModule (..),
    ResolvedUnit (..),
    resolvedModules,
    ResolveFailure (..),
  )
where

import Aihc.Parser.Syntax (Extension)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Types (GlobalName, Package, ResolveError, ResolveWarning)

-- | One module after name resolution: its syntax with every name resolved,
-- and the top-level terms it can see, including through qualified imports.
data ResolvedModule = ResolvedModule
  { resolvedModulePackage :: !Package,
    resolvedModuleExtensions :: ![Extension],
    -- | The resolved syntax tree, with each resolution in an explicit field.
    resolvedModuleSyntax :: !R.Module,
    resolvedVisibleTerms :: ![GlobalName],
    -- | The warnings of the module. The list is lazy: a build that shows
    -- no warnings does not compute them.
    resolvedModuleWarnings :: [ResolveWarning]
  }
  deriving (Show)

-- | A compilation unit after name resolution. Every name of every module
-- resolved: a unit with a failed resolution is a 'ResolveFailure' instead.
--
-- Only the resolver makes a 'ResolvedUnit'. The public API does not export
-- its constructor. Thus, a type check that takes a 'ResolvedUnit' gets only
-- modules that resolved.
newtype ResolvedUnit = ResolvedUnit [ResolvedModule]
  deriving (Show)

-- | The modules of a resolved unit, in dependency order.
resolvedModules :: ResolvedUnit -> [ResolvedModule]
resolvedModules (ResolvedUnit modules) = modules

-- | A compilation unit that did not resolve. The modules carry the
-- resolutions that succeeded and each 'ResolveError'. Tools render them.
-- The compiler does not go on from here.
data ResolveFailure = ResolveFailure
  { failureErrors :: [ResolveError],
    failureModules :: [ResolvedModule]
  }
  deriving (Show)
