-- | What the resolver gives for a compilation unit.
module Aihc.Resolve.Result
  ( ResolvedModule (..),
    ResolvedUnit (..),
    resolvedModules,
    resolvedBoots,
    ResolveFailure (..),
  )
where

import Aihc.Parser.Syntax (Extension, SourceSpan)
import Aihc.Resolve.Boot (SourceImport)
import Aihc.Resolve.Location (Located, ModuleSource)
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
    resolvedModuleWarnings :: [ResolveWarning],
    -- | The SOURCE imports of the module that can need a boot file. The
    -- resolver does not always have the exports of the real module here.
    -- Thus, the caller compares them later with 'sourceImportConflicts'.
    -- The list is lazy, as the list of the warnings is.
    resolvedModuleSourceImports :: [SourceImport (Maybe SourceSpan)],
    -- | The source of the spans of 'resolvedModuleSyntax'.
    resolvedModuleSource :: !ModuleSource
  }
  deriving (Show)

-- | A compilation unit after name resolution. Every name of every module
-- resolved: a unit with a failed resolution is a 'ResolveFailure' instead.
--
-- Only the resolver makes a 'ResolvedUnit'. The public API does not export
-- its constructor. Thus, a type check that takes a 'ResolvedUnit' gets only
-- modules that resolved.
--
-- The second list holds the resolved @.hs-boot@ files that the unit sees.
-- Each boot file has the name of its real module. A boot file of a module
-- of the unit lets the type checker compare the module with the boot
-- file. A different boot file gives the facts of a SOURCE import.
data ResolvedUnit = ResolvedUnit [ResolvedModule] [ResolvedModule]
  deriving (Show)

-- | The modules of a resolved unit, in dependency order.
resolvedModules :: ResolvedUnit -> [ResolvedModule]
resolvedModules (ResolvedUnit modules _) = modules

-- | The resolved boot files of a unit.
resolvedBoots :: ResolvedUnit -> [ResolvedModule]
resolvedBoots (ResolvedUnit _ boots) = boots

-- | A compilation unit that did not resolve. The modules carry the
-- resolutions that succeeded and each 'ResolveError'. Tools render them.
-- The compiler does not go on from here.
data ResolveFailure = ResolveFailure
  { failureErrors :: [Located ResolveError],
    failureModules :: [ResolvedModule]
  }
  deriving (Show)
