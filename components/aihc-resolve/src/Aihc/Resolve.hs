{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

module Aihc.Resolve
  ( -- * Resolving a unit
    PreparedUnit,
    prepareUnit,
    prepareUnitWithAliases,
    prepareUnitWithBoots,
    preparedModules,
    preparedOwnExports,
    preparedVisibleExports,
    preparedBuiltins,
    mapPreparedModules,
    withResolveWarnings,
    QuoteExpansion,
    withQuoteExpansion,
    resolvePreparedUnit,
    ResolvedUnit,
    resolvedModules,
    resolvedBoots,
    selectResolvedModules,
    resolvedModuleKey,
    ResolvedModule (..),
    ResolveFailure (..),
    ResolveError (..),
    ResolveWarning (..),
    ModuleUnit (..),
    modulesInPackage,
    Package (..),
    PackageId (..),
    unnamedPackage,

    -- * Identities
    Entity (..),
    GlobalName (..),
    LocalId (..),
    globalTerm,
    fieldSelectorName,
    fieldOnlyName,
    ResolutionNamespace (..),

    -- * Annotations
    Resolved (..),
    ResolutionResult (..),
    resolvedOf,
    RecKnotVariables (..),
    Identifier (..),
    displayIdentifier,

    -- * Source locations
    ModuleSource,
    mkModuleSource,
    noModuleSource,
    withModuleSourceBase,
    moduleSourceBase,
    spanLocation,
    spanLocationIn,
    Located (..),
    locateBy,
    SourceLocation (..),

    -- * Exports between units
    ModuleExports,
    ModuleKey (..),
    Exports,
    ExportEntry (..),
    exportsEntries,
    exportsFromEntries,
    ExportTables (..),
    exportsTables,
    exportsFromTables,
    exportedTerms,
    exportedTypes,
    OperatorFixity (..),
    defaultOperatorFixity,
    moduleExportsFromList,
    moduleExportsWithOrigins,
    sharedModuleExports,
    moduleExportKeys,
    lookupModuleExport,
    modulesExporting,
    filterModuleExports,
    collectModuleExports,
    collectModuleExportsWithDeps,
    collectUnitExports,
    bootScopesOnly,
    moduleDeclarationExports,
    resolveExportList,
    ResolvedExport (..),
    exportedLocalNames,

    -- * The check for necessary boot files
    SourceImport (..),
    SourceImportNames (..),
    SourceImportUse (..),
    requiredBootFileFlag,
    sourceImportConflicts,

    -- * Record field selectors
    isFieldSelectorOf,

    -- * Builtins
    Builtins,
    builtins,
    builtinTermName,

    -- * Names in the scope of a module
    moduleTopLevelName,
    resolveSpliceBodies,
    spliceBodyImports,
    spliceBodyUses,
    ownPackageImport,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Boot
import Aihc.Resolve.Infix
import Aihc.Resolve.Location
import Aihc.Resolve.Monad
import Aihc.Resolve.Result
import Aihc.Resolve.Scope
import Aihc.Resolve.Span
import Aihc.Resolve.Syntax (primitiveFloatTypeName, primitiveLiteralTypeName, primitiveNumericTypeName)
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.FromParser
import Aihc.Resolve.Syntax.Traverse (Walk (..), Walkable (..), collectResolutions, idWalk)
import Aihc.Resolve.Types
import Aihc.Resolve.Warning (WarningInput (..), moduleWarnings)
import Control.Applicative ((<|>))
import Control.Monad (foldM, mapAndUnzipM)
import Data.Char (isAlpha, isUpper)
import Data.Either (partitionEithers)
import Data.Functor.Identity (Identity (..))
import Data.List (find, mapAccumL)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Ratio (denominator, numerator)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (mapAccumM)

-- | A compilation unit that is ready for name resolution: its modules, the
-- exports of its own modules, and all the exports that its modules can see.
--
-- Building the export scopes is most of what resolving a unit costs. A
-- 'PreparedUnit' builds them one time. The caller reads the builtins from
-- it with 'preparedBuiltins', and gives 'preparedOwnExports' to the units
-- above this one.
data PreparedUnit = PreparedUnit
  { preparedModules :: [ModuleUnit],
    -- | The boot files that the unit sees: of the modules that the unit
    -- imports with a SOURCE pragma, and of its own modules.
    preparedBoots :: [ModuleUnit],
    -- | The exports of the modules of the unit only. The units that import
    -- this unit see these exports.
    preparedOwnExports :: ModuleExports,
    -- | The exports that the modules of the unit can see: the exports of
    -- the unit, and the exports of its dependencies. A module of the unit
    -- has priority over a module of a dependency with the same key. They
    -- also include the boot scopes that the SOURCE imports of the unit see.
    preparedVisibleExports :: ModuleExports,
    -- | The scopes of each module, in the order of the modules.
    preparedModuleScopes :: [ModuleScopes],
    -- | Whether the resolution finds warnings. See 'withResolveWarnings'.
    preparedWarnings :: Bool,
    -- | The change of the quotes of each module. See 'withQuoteExpansion'.
    preparedQuoteExpansion :: Module -> Maybe QuoteExpansion
  }

-- | Prepare a unit against the exports of its dependencies. The unit has
-- no SOURCE import.
prepareUnit :: ModuleExports -> [ModuleUnit] -> PreparedUnit
prepareUnit dependencyExports = prepareUnitWithBoots dependencyExports []

-- | Prepare a unit against the exports of its dependencies. The boot files
-- are the @.hs-boot@ files of the modules that the unit imports with a
-- SOURCE pragma. Each boot file is a module unit with the name of its real
-- module. The real module can be in this unit or in a dependency.
prepareUnitWithBoots :: ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> PreparedUnit
prepareUnitWithBoots dependencyExports boots modules =
  preparedWith id dependencyExports boots modules (collectUnitScopes dependencyExports modules boots)

-- | Prepare a unit whose package also gives other names to some of its
-- modules. The function adds these aliases to a map of exports. The
-- exports of the unit and the aliases can refer to each other, thus the
-- preparation finds a fixed point. The own exports of the unit do not
-- include the aliases. The boot files are as in 'prepareUnitWithBoots'.
prepareUnitWithAliases :: (ModuleExports -> ModuleExports) -> ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> PreparedUnit
prepareUnitWithAliases aliases dependencyExports boots modules =
  preparedWith aliases dependencyExports boots modules (close mempty Map.empty)
  where
    close previousOwn previousBoots =
      let next = collectUnitScopes (aliases (previousOwn <> dependencyExports)) modules boots
       in if unitExports next == previousOwn && unitBootScopes next == previousBoots
            then next
            else close (unitExports next) (unitBootScopes next)

preparedWith :: (ModuleExports -> ModuleExports) -> ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> UnitExports -> PreparedUnit
preparedWith aliases dependencyExports boots modules UnitExports {unitExports = ownExports, unitBootScopes = bootScopes, unitModuleScopes = scopes} =
  PreparedUnit
    { preparedModules = modules,
      preparedBoots = boots,
      preparedOwnExports = ownExports,
      preparedVisibleExports = bootScopesOnly bootScopes <> aliases (ownExports <> dependencyExports),
      preparedModuleScopes = scopes,
      preparedWarnings = False,
      preparedQuoteExpansion = const Nothing
    }

-- | Find the warnings of each module when the unit resolves. Each
-- 'ResolvedModule' then has its warnings. Without this, the modules have no
-- warnings, and the resolution keeps no extra data for them.
withResolveWarnings :: PreparedUnit -> PreparedUnit
withResolveWarnings prepared = prepared {preparedWarnings = True}

-- | Change the Template Haskell quotes of the modules when the unit
-- resolves. The function gives the change for each module that has one.
-- The resolver applies it to each quote that is not in a different quote,
-- and resolves the new expression in the scope of the quote. The boot files
-- keep their quotes.
withQuoteExpansion :: (Module -> Maybe QuoteExpansion) -> PreparedUnit -> PreparedUnit
withQuoteExpansion expansion prepared = prepared {preparedQuoteExpansion = expansion}

-- | The builtins of a prepared unit: the names that the given modules
-- export, as the given package sees them.
preparedBuiltins :: Package -> [Text] -> PreparedUnit -> Builtins
preparedBuiltins package names prepared = builtins package (preparedVisibleExports prepared) names

-- | The global name of a term of the builtins. The result is 'Nothing'
-- when the builtins do not have the term, or when the name is ambiguous.
-- The driver uses this to give the desugarer the run-time error functions.
builtinTermName :: Text -> Builtins -> Maybe GlobalName
builtinTermName name wired =
  case builtinTerm name wired of
    Found (EntityGlobal global) -> Just global
    _ -> Nothing

-- | Change the modules of a prepared unit, and keep its exports. Use this
-- only for a change that keeps the top-level declarations and the export
-- lists of the modules, such as a change to the expressions of quotes.
mapPreparedModules :: (ModuleUnit -> ModuleUnit) -> PreparedUnit -> PreparedUnit
mapPreparedModules change prepared =
  prepared
    { preparedModules = modules,
      preparedModuleScopes = map (unitScopes (preparedVisibleExports prepared)) modules
    }
  where
    modules = map change (preparedModules prepared)

-- | The scopes of a module against the exports that it can see.
unitScopes :: ModuleExports -> ModuleUnit -> ModuleScopes
unitScopes exports unit =
  moduleScopes (moduleUnitPackage unit) exports (moduleUnitExtensions unit) (moduleUnitAst unit)

-- | Resolve a prepared unit against the scopes its modules can see: what
-- the unit's own modules export, on top of what its dependencies export.
--
-- The builtins supply the terms that desugared syntax applies, such as
-- @fromInteger@, and the types of primitive literals. They also supply the
-- list constructor @:@ and the equality type @~@, which every module sees
-- without an import. The resolver does not look up these names in a module
-- of its own choice.
--
-- A unit resolves as a whole: one name that does not resolve makes the
-- unit a 'ResolveFailure', so a 'ResolvedUnit' has no unresolved name.
--
-- The resolver does not run Template Haskell. A top-level splice makes
-- declarations that the resolver cannot see. Thus, a unit with a top-level
-- splice fails with one error for each splice, and the resolver does not
-- resolve its names. Each name that a splice must make would otherwise give
-- an "unbound" error that hides the cause.
resolvePreparedUnit :: Builtins -> PreparedUnit -> Either ResolveFailure ResolvedUnit
resolvePreparedUnit builtinScope prepared =
  resolveUnit (preparedWarnings prepared) (preparedQuoteExpansion prepared) builtinScope (preparedVisibleExports prepared) (preparedBoots prepared) (zip (preparedModules prepared) (preparedModuleScopes prepared))

-- | The key of a resolved module: its package and its name.
resolvedModuleKey :: ResolvedModule -> ModuleKey
resolvedModuleKey modu =
  ModuleKey (resolvedModulePackage modu) (fromMaybe "Main" (R.moduleName (resolvedModuleSyntax modu)))

-- | The modules of a resolved unit that have the given keys, in the order of
-- the keys. A key with no module adds nothing. A part of a resolved unit is
-- also resolved, thus a type check can take one component of a unit.
selectResolvedModules :: [ModuleKey] -> ResolvedUnit -> ResolvedUnit
selectResolvedModules keys unit =
  ResolvedUnit (mapMaybe (`Map.lookup` byKey) keys) (resolvedBoots unit)
  where
    byKey = Map.fromList [(resolvedModuleKey modu, modu) | modu <- resolvedModules unit]

-- | The resolution of 'resolvePreparedUnit', with the exports and the boot
-- files given separately.
--
-- The boot files resolve as modules with the names of their real modules.
-- Thus their declarations name the entities of the real modules. A module
-- of the unit with a boot file must export each name of the boot file.
-- The only warnings of a boot file are those of 'bootFixityWarnings'.
resolveUnit :: Bool -> (Module -> Maybe QuoteExpansion) -> Builtins -> ModuleExports -> [ModuleUnit] -> [(ModuleUnit, ModuleScopes)] -> Either ResolveFailure ResolvedUnit
resolveUnit findWarnings quoteExpansion wired exports bootUnits scopedModules
  | not (null spliceErrors) = Left (ResolveFailure spliceErrors spliceModules)
  | null errors = Right (ResolvedUnit modules boots)
  | otherwise = Left (ResolveFailure errors modules)
  where
    packageModules = map fst scopedModules
    spliceChecks = map (topLevelSpliceErrors . moduleUnitAst) packageModules
    -- Almost no module has a splice here. The check for one makes no tree.
    spliceErrors
      | any (any isTopLevelSplice . moduleDecls . moduleUnitAst) packageModules = concat (zipWith locateErrors packageModules (map fst spliceChecks))
      | otherwise = []
    locateErrors unit = map (locateBy resolveErrorSpan (moduleUnitSource unit))
    spliceModules =
      zipWith
        (\unit (_, modu) -> ResolvedModule (moduleUnitPackage unit) (moduleUnitExtensions unit) modu [] [] [] (moduleUnitSource unit))
        packageModules
        spliceChecks
    step warnings expansion currentNextLocal (unit, scopes) =
      resolveModule warnings (expansion (moduleUnitAst unit)) wired (moduleUnitPackage unit) exports (moduleUnitExtensions unit) (moduleUnitSpliceUses unit) (moduleUnitGroupStarts unit) currentNextLocal scopes (moduleUnitAst unit)
    (nextLocal, resolved) = mapAccumL (step findWarnings quoteExpansion) 0 scopedModules
    (_, resolvedBootUnits) = mapAccumL (step False (const Nothing)) nextLocal [(unit, unitScopes exports unit) | unit <- map withoutBootBodies bootUnits]
    errors =
      concat (zipWith resolutionErrors packageModules resolved)
        <> concat (zipWith resolutionErrors bootUnits resolvedBootUnits)
        <> concat [locateErrors unit (ownBootErrors unit) | unit <- packageModules]
    resolutionErrors unit (moduleErrors, _, _, _, _) = locateErrors unit moduleErrors
    -- A module of the unit must export each name of its boot file.
    ownBootErrors ModuleUnit {moduleUnitPackage = package, moduleUnitAst = modu} =
      let key = ModuleKey package (moduleKey modu)
       in case (lookupBootScope key exports, lookupExportScope key exports) of
            (Just bootScope, Just moduleScope') -> bootExportErrors modu moduleScope' bootScope
            _ -> []
    toResolved unit (_, visibleTerms, modu, warnings, imports) = ResolvedModule (moduleUnitPackage unit) (moduleUnitExtensions unit) modu visibleTerms warnings imports (moduleUnitSource unit)
    modules = zipWith withBootErrors packageModules (zipWith toResolved packageModules resolved)
    withBootErrors unit resolvedModule =
      case (ownBootErrors unit, R.moduleHead (resolvedModuleSyntax resolvedModule)) of
        ([], _) -> resolvedModule
        (_, Nothing) -> resolvedModule
        (moduleErrors, Just head') ->
          let syntax = resolvedModuleSyntax resolvedModule
           in resolvedModule {resolvedModuleSyntax = syntax {R.moduleHead = Just head' {R.moduleHeadErrors = moduleErrors}}}
    boots = zipWith withFixityWarnings bootUnits (zipWith toResolved bootUnits resolvedBootUnits)
    -- Only the unit of the real module compares the fixities. Otherwise,
    -- each importer of the boot file would give the same warning.
    withFixityWarnings unit resolvedBoot
      | findWarnings,
        key `Set.member` ownKeys,
        Just bootScope <- lookupBootScope key exports,
        Just moduleScope' <- lookupExportScope key exports =
          resolvedBoot {resolvedModuleWarnings = bootFixityWarnings moduleScope' bootScope (resolvedModuleSyntax resolvedBoot)}
      | otherwise = resolvedBoot
      where
        key = unitKey unit
    ownKeys = Set.fromList (map unitKey packageModules)
    unitKey unit = ModuleKey (moduleUnitPackage unit) (moduleKey (moduleUnitAst unit))

-- | A boot file without the bodies of its class defaults. A boot file only
-- declares that a default exists, and GHC does not use the body. The body
-- can use names that only the real module sees, for example a CPP macro of
-- an include of the real module. Each default becomes @m = m@, thus the
-- class still has a default for @m@.
withoutBootBodies :: ModuleUnit -> ModuleUnit
withoutBootBodies unit =
  unit {moduleUnitAst = modu {moduleDecls = map declaration (moduleDecls modu)}}
  where
    modu = moduleUnitAst unit
    declaration decl =
      case decl of
        DeclSourceSpan span' inner -> DeclSourceSpan span' (declaration inner)
        DeclClass classDecl -> DeclClass classDecl {classDeclItems = map item (classDeclItems classDecl)}
        _ -> decl
    item classItem =
      case classItem of
        ClassItemSourceSpan span' inner -> ClassItemSourceSpan span' (item inner)
        ClassItemDefault (FunctionBind name (match : _)) ->
          ClassItemDefault
            ( FunctionBind
                name
                [ match
                    { matchHeadForm = MatchHeadPrefix,
                      matchPats = [],
                      matchRhs = UnguardedRhs (matchSourceSpan match) (EVar (qualifyName Nothing name)) Nothing
                    }
                ]
            )
        ClassItemDefault (PatternBind multiplicity pat rhs)
          | PVar name <- peelPatternSourceSpan pat ->
              ClassItemDefault (PatternBind multiplicity pat (UnguardedRhs (rhsSourceSpan rhs) (EVar (qualifyName Nothing name)) Nothing))
        _ -> classItem
    rhsSourceSpan rhs =
      case rhs of
        UnguardedRhs span' _ _ -> span'
        GuardedRhss span' _ _ -> span'

-- | The top-level entity of a name in the scope of a module: a declaration
-- of the module or a name that the module imports. A Template Haskell name
-- quote in the body of a splice uses it, because the compiler runs the
-- splice before it resolves the module. The result is 'Nothing' for a name
-- that the scope does not have. The function makes the scope of the module
-- one time, for all the names.
moduleTopLevelName :: Builtins -> ModuleExports -> ModuleUnit -> ResolutionNamespace -> Name -> Maybe GlobalName
moduleTopLevelName wired exports unit =
  \namespace name ->
    case resolve namespace scope name of
      Found (EntityGlobal global) -> Just global
      _ -> Nothing
  where
    package = moduleUnitPackage unit
    modu = moduleUnitAst unit
    scope = moduleScope wired package exports (moduleUnitExtensions unit) modu
    resolve namespace =
      case namespace of
        ResolutionNamespaceType -> resolveTypeName
        _ -> resolveTermName

-- | Resolve the body of each splice of a module as an expression in the
-- scope of the module. A quote in a splice body names the declarations of
-- the module, also when the module does not export them. The compiler runs
-- the splices before it resolves the module, so it resolves the bodies
-- here, and changes their quotes with these resolutions. A name that does
-- not resolve has no resolution: the errors are not reported here, because
-- the splice module reports them.
resolveSpliceBodies :: Builtins -> ModuleExports -> ModuleUnit -> [Expr] -> [R.Expr]
resolveSpliceBodies wired exports unit bodies =
  let (_, _, resolved) =
        runResolveM
          scope
          (moduleInfo wired (moduleUnitExtensions unit) modu)
          0
          (mapM (withResetLocalSupply . resolveExpr) bodies)
   in resolved
  where
    package = moduleUnitPackage unit
    modu = moduleUnitAst unit
    scope = moduleScope wired package exports (moduleUnitExtensions unit) modu

-- | The imports of a list that the bodies of the splices of a module need.
-- The list is the imports of the module. The
-- splices run in a different module, with these imports only. Thus, that
-- module does not need the other imports, nor the packages that give
-- them. The compiler resolves the bodies in the scope of the module, and an
-- import stays when it gives a name that a body uses.
--
-- An import stays in three other cases. An import of @Prelude@ stops the
-- implicit import of @Prelude@, which can make a name ambiguous. An import
-- with an empty item list, such as @import M ()@, gives only instances. An
-- import of a module that the exports do not identify cannot be examined. A name that does not
-- resolve here does not resolve with fewer imports either, so it keeps no
-- import. A name that is only in a quote of a body does not
-- keep an import: give the bodies after the quotes are changed into calls
-- of the quote library, and the quotes then name no imported entity.
--
-- An import that gives only an orphan instance that a splice uses is not
-- found. Use an empty item list for such an import.
spliceBodyImports :: Builtins -> ModuleExports -> ModuleUnit -> [Expr] -> [ImportDecl] -> [ImportDecl]
spliceBodyImports builtinsScope exports unit bodies =
  filter needed
  where
    used = spliceBodyUses builtinsScope exports unit bodies
    needed importDecl =
      case importDeclSpec importDecl of
        _ | importDeclModule importDecl == "Prelude" -> True
        Just ImportSpec {importSpecHiding = False, importSpecItems = []} -> True
        _ ->
          case [scope | ImportMatch {importMatchScope = Just scope} <- importMatches (moduleUnitPackage unit) exports importDecl] of
            [scope] ->
              let imported = filterImportSpec (importDeclSpec importDecl) scope
                  entities = Map.elems (scopeTerms imported) <> Map.elems (scopeTypes imported)
               in any (\entity -> case entity of EntityGlobal global -> global `Set.member` used; _ -> False) entities
            _ -> True

-- | The top-level entities that the bodies of the splices of a module use.
-- The compiler resolves the bodies in the scope of the module. A name in a
-- quote of a body is also a use, as in GHC. A name that does not resolve is
-- not a use.
spliceBodyUses :: Builtins -> ModuleExports -> ModuleUnit -> [Expr] -> Set.Set GlobalName
spliceBodyUses builtinsScope exports unit bodies =
  Set.fromList [global | ResolutionOk Resolved {resolutionTarget = EntityGlobal global} <- collectResolutions Just (resolveSpliceBodies builtinsScope exports unit bodies)]

-- | Whether an import names a module of the package of the unit.
ownPackageImport :: ModuleExports -> ModuleUnit -> ImportDecl -> Bool
ownPackageImport exports unit importDecl =
  any
    ((== moduleUnitPackage unit) . moduleKeyPackage . fst)
    ( matchingModuleEntries (moduleUnitPackage unit) (importDeclPackage importDecl) (importDeclModule importDecl) exports
        <> [entry | isSourceImport importDecl, entry <- matchingBootEntries (moduleUnitPackage unit) (importDeclPackage importDecl) (importDeclModule importDecl) exports]
    )

resolveModule :: Bool -> Maybe QuoteExpansion -> Builtins -> Package -> ModuleExports -> [Extension] -> Set.Set GlobalName -> [Int] -> Int -> ModuleScopes -> Module -> (Int, ([ResolveError], [GlobalName], R.Module, [ResolveWarning], [SourceImport (Maybe SourceSpan)]))
resolveModule findWarnings quoteExpansion wired package exports extensions spliceUses groupStarts nextLocal scopes modu =
  let (imports', importErrors) = resolveModuleImports package exports (moduleImports modu)
      (scope, topLevelScope) = moduleScopeWithTopLevel wired scopes
      -- Each declaration group, with the number of its declarations and
      -- its scope. The last group sees all the declarations.
      groupSizes = declarationGroupSizes groupStarts (length (moduleDecls modu))
      groupScopes =
        zip groupSizes (moduleGroupScopes wired scopes (init (drop 1 (scanl (+) 0 groupSizes))) <> [(scope, topLevelScope)])
      info =
        (moduleInfo wired extensions modu)
          { moduleInfoWarnings = findWarnings,
            moduleInfoQuoteExpansion = quoteExpansion,
            moduleInfoTopLevelTerms = scopeTerms topLevelScope,
            moduleInfoFieldNames = Set.fromList (concat (Map.elems (scopeRecordFields topLevelScope)))
          }
      (nextLocal', declErrors, shadowWarnings, localGroups, decls') =
        runResolveMWithWarnings
          scope
          info
          nextLocal
          (resolveTopLevelDecls scope groupScopes (moduleDecls modu))
      visibleTerms =
        [ global
        | visibleScope <- scope : Map.elems (scopeQualifiedModules scope),
          EntityGlobal global <- Map.elems (scopeTerms visibleScope)
        ]
      resolvedExports = resolveModuleExportList scopes
      exportErrors = maybe [] (concatMap resolvedExportErrors) resolvedExports
      resolvedTree = resolveModuleHeadMembers resolvedExports (resolvedModuleTree modu imports' decls')
      warnings
        | findWarnings =
            moduleWarnings
              WarningInput
                { warningInputPackage = package,
                  warningInputExports = exports,
                  warningInputImports = moduleImports modu,
                  warningInputHasHead = isJust (moduleHead modu),
                  warningInputExportList = resolvedExports,
                  warningInputModule = resolvedTree,
                  warningInputLocalGroups = localGroups,
                  warningInputSpliceUses = Set.map EntityGlobal spliceUses,
                  warningInputShadowing = shadowWarnings
                }
        | otherwise = []
      bootImports
        | findWarnings = sourceImports (DuplicateRecordFields `elem` extensions) modu resolvedExports decls'
        | otherwise = []
   in ( nextLocal',
        ( importErrors <> declErrors <> exportErrors,
          visibleTerms,
          resolvedTree,
          warnings,
          bootImports
        )
      )

-- | Give the term entity to each member that an export item bundles. The
-- type checker must know which entity @T (P)@ names, because an import
-- can give a different entity with the same name. The name of an item
-- with an error gets that error. Other export names stay unresolved.
resolveModuleHeadMembers :: Maybe [ResolvedExport] -> R.Module -> R.Module
resolveModuleHeadMembers resolvedExportList resolvedModule =
  case (R.moduleHead resolvedModule, resolvedExportList) of
    (Just head', Just resolvedExports)
      | Just specs <- R.moduleHeadExports head',
        length specs == length resolvedExports ->
          resolvedModule {R.moduleHead = Just head' {R.moduleHeadExports = Just (zipWith annotateSpec resolvedExports specs)}}
    _ -> resolvedModule
  where
    annotateSpec resolvedExport spec =
      case spec of
        R.ExportSourceSpan ann inner -> R.ExportSourceSpan ann (annotateSpec resolvedExport inner)
        R.ExportVar pragma namespace name -> R.ExportVar pragma namespace (withError resolvedExport name)
        R.ExportAbs pragma namespace name -> R.ExportAbs pragma namespace (withError resolvedExport name)
        R.ExportAll pragma namespace name -> R.ExportAll pragma namespace (withError resolvedExport name)
        R.ExportWith pragma namespace name members -> R.ExportWith pragma namespace (withError resolvedExport name) (map (annotateMember resolvedExport) members)
        R.ExportWithAll pragma namespace name index members -> R.ExportWithAll pragma namespace (withError resolvedExport name) index (map (annotateMember resolvedExport) members)
        R.ExportModule {} -> spec
    -- An error names the item or one of its members, by its identifier.
    errorFor resolvedExport text =
      find ((== text) . resolveErrorName) (resolvedExportErrors resolvedExport)
    withError resolvedExport name =
      case errorFor resolvedExport (qualifiedText name) of
        Just resolveError -> name {R.nameResolution = Just (ResolutionError resolveError)}
        Nothing -> name
    qualifiedText name = maybe "" (<> ".") (R.nameQualifier name) <> R.nameText name
    annotateMember resolvedExport member
      | Just resolveError <- errorFor resolvedExport (R.nameText (R.ieBundledMemberName member)) =
          member {R.ieBundledMemberName = (R.ieBundledMemberName member) {R.nameResolution = Just (ResolutionError resolveError)}}
      | R.ieBundledMemberNamespace member == Just R.IEBundledNamespaceType = member
      | otherwise =
          let name = R.ieBundledMemberName member
           in case resolvedExportTerm resolvedExport (R.nameText name) of
                Just entity ->
                  member
                    { R.ieBundledMemberName =
                        name {R.nameResolution = Just (ResolutionOk (Resolved (knownSourceSpan (R.nameSourceSpan name)) (IdentifierNamed (R.nameText name)) ResolutionNamespaceTerm entity))}
                    }
                Nothing -> member

-- | The resolved tree of a module, from the resolved imports and the
-- resolved declarations. The module head stays unresolved, except for the
-- members that 'resolveModuleHeadMembers' resolves.
resolvedModuleTree :: Module -> [R.ImportDecl] -> [R.Decl] -> R.Module
resolvedModuleTree modu imports decls =
  R.Module
    { R.moduleSourceSpan = moduleSourceSpan modu,
      R.moduleHead = fromParserModuleHead <$> moduleHead modu,
      R.moduleLanguagePragmas = moduleLanguagePragmas modu,
      R.moduleImports = imports,
      R.moduleDecls = decls
    }

-- | Whether a declaration is a top-level Template Haskell splice.
isTopLevelSplice :: Decl -> Bool
isTopLevelSplice decl =
  case decl of
    DeclSourceSpan _ inner -> isTopLevelSplice inner
    DeclSplice _ -> True
    _ -> False

-- | The errors for the top-level Template Haskell splices of a module, and
-- the unresolved module with the error of each splice.
topLevelSpliceErrors :: Module -> ([ResolveError], R.Module)
topLevelSpliceErrors modu =
  let (errors, decls') = unzip (map checkDecl (moduleDecls modu))
   in (concat errors, resolvedModuleTree modu (map fromParserImportDecl (moduleImports modu)) decls')
  where
    checkDecl decl =
      case peelDeclSpan decl of
        (span', DeclSplice expr) ->
          let resolveError =
                ResolveError
                  { resolveErrorSpan = span',
                    resolveErrorName = spliceHeadName expr,
                    resolveErrorNamespace = ResolutionNamespaceTerm,
                    resolveErrorMessage = topLevelSpliceMessage
                  }
           in ([resolveError], R.DeclError resolveError (fromParserDecl decl))
        _ -> ([], fromParserDecl decl)

-- | The message of a top-level splice error.
topLevelSpliceMessage :: String
topLevelSpliceMessage = "top-level Template Haskell splices are not supported"

-- | The name of the function that a splice applies, such as @makeLenses@ in
-- @makeLenses ''T@. A splice with no such function gives the text "splice".
spliceHeadName :: Expr -> Text
spliceHeadName expr =
  case expr of
    ESourceSpan _ inner -> spliceHeadName inner
    EParen inner -> spliceHeadName inner
    ETHSplice inner -> spliceHeadName inner
    EApp fun _ -> spliceHeadName fun
    EVar name -> nameOccurrence name
    _ -> T.pack "splice"

-- | What the resolver needs to know about the module it is resolving. The
-- extensions come from the driver, which folded the language edition, the
-- package's default extensions and the module's pragmas into them.
moduleInfo :: Builtins -> [Extension] -> Module -> ModuleInfo
moduleInfo wired extensions modu =
  ModuleInfo
    { moduleInfoExtensions = extensions,
      moduleInfoRebindableSyntax = RebindableSyntax `elem` extensions,
      moduleInfoOverloadedStrings = OverloadedStrings `elem` extensions,
      moduleInfoOverloadedLists = OverloadedLists `elem` extensions,
      moduleInfoLexicalNegation = LexicalNegation `elem` extensions,
      moduleInfoRequiredTypeArguments = RequiredTypeArguments `elem` extensions,
      moduleInfoListTuplePuns = ListTuplePuns `elem` extensions,
      moduleInfoExplicitPreludeImport =
        any ((== "Prelude") . importDeclModule) (moduleImports modu),
      moduleInfoBuiltins = wired,
      moduleInfoWarnings = False,
      moduleInfoQuoteExpansion = Nothing,
      moduleInfoTopLevelTerms = Map.empty,
      moduleInfoFieldNames = Set.empty
    }

-- | Resolve the imports of a module, and give what they failed to name.
--
-- Import resolution runs before the module's own scope exists, so it is
-- outside 'ResolveM' and hands its errors back rather than recording them.
resolveModuleImports :: Package -> ModuleExports -> [ImportDecl] -> ([R.ImportDecl], [ResolveError])
resolveModuleImports package exports imports =
  (map fst resolved, concatMap snd resolved)
  where
    resolved = map resolveModuleImport imports

    resolveModuleImport importDecl =
      case importMatches package exports importDecl of
        [ImportMatch {importMatchScope = Just originScope}] -> annotateMissingImportItems originScope importDecl
        [ImportMatch {importMatchScope = Nothing}] -> missingModule "has no boot file for a SOURCE import" importDecl
        [] -> missingModule "not found" importDecl
        _ -> missingModule "ambiguous" importDecl

    missingModule message importDecl =
      let resolveError = missingModuleImport message importDecl
       in ((fromParserImportDecl importDecl) {R.importDeclError = Just resolveError}, [resolveError])

-- | The names that a boot file exports and that its real module does not
-- export with the same entity. A boot file only repeats what its real
-- module has. The unit of the real module makes this check, because the
-- units of the importers can come before it. The first scope is the scope
-- of the real module and the second scope is the boot scope. The errors
-- are at the name of the real module.
bootExportErrors :: Module -> Scope -> Scope -> [ResolveError]
bootExportErrors modu moduleScope' bootScope =
  missing ResolutionNamespaceTerm scopeTerms <> missing ResolutionNamespaceType scopeTypes
  where
    span' = spanStartNameSpan (knownSourceSpan (moduleSourceSpan modu)) (moduleKey modu)
    missing namespace select =
      [ resolveErrorAt
          span'
          (IdentifierNamed name)
          namespace
          (T.unpack name <> " is exported by the boot file of " <> T.unpack (moduleKey modu) <> ", but not by the module")
      | (name, entity) <- Map.toAscList (select bootScope),
        Map.lookup name (select moduleScope') /= Just entity
      ]

missingModuleImport :: String -> ImportDecl -> ResolveError
missingModuleImport message importDecl =
  resolveErrorAt
    (importModuleNameSpan importDecl)
    (IdentifierNamed (importDeclModule importDecl))
    ResolutionNamespaceModule
    message

annotateMissingImportItems :: Scope -> ImportDecl -> (R.ImportDecl, [ResolveError])
annotateMissingImportItems originScope importDecl =
  case importDeclSpec importDecl of
    Just importSpec@ImportSpec {importSpecHiding = False, importSpecItems} ->
      let annotated = map annotateItem importSpecItems
       in ( resolved {R.importDeclSpec = Just (R.ImportSpec (importSpecSourceSpan importSpec) False (map fst annotated))},
            mapMaybe snd annotated
          )
    _ -> (resolved, [])
  where
    resolved = fromParserImportDecl importDecl
    annotateItem item =
      case missingImportItemAnnotation originScope item of
        Nothing -> (fromParserImportItem item, Nothing)
        Just annotation -> (annotateImportItemError annotation item, Just annotation)

annotateImportItemError :: ResolveError -> ImportItem -> R.ImportItem
annotateImportItemError resolveError item =
  -- Keep the diagnostic span as the carrier span for annotated-source overlays.
  R.ImportItemError resolveError (maybe id R.ImportSourceSpan (resolveErrorSpan resolveError) (fromParserImportItem item))

missingImportItemAnnotation :: Scope -> ImportItem -> Maybe ResolveError
missingImportItemAnnotation originScope item =
  go item
  where
    go current =
      case current of
        ImportSourceSpan _ sub -> go sub
        ImportItemVar _ itemName ->
          missingImportedName item ResolutionNamespaceTerm itemName (scopeTerms originScope)
        ImportItemAbs (Just namespace) itemName
          | isTermNamespace namespace ->
              missingImportedName item ResolutionNamespaceTerm itemName (scopeTerms originScope)
        ImportItemAbs _ itemName ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
        ImportItemAll _ itemName ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
        ImportItemWith _ itemName members ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
            <|> missingImportMemberAnnotation originScope item members
        ImportItemAllWith _ itemName _ members ->
          missingImportedName item ResolutionNamespaceType itemName (scopeTypes originScope)
            <|> missingImportMemberAnnotation originScope item members

missingImportMemberAnnotation :: Scope -> ImportItem -> [IEBundledMember] -> Maybe ResolveError
missingImportMemberAnnotation originScope item members =
  missingMemberAnnotation <$> find missingMember members
  where
    missingMember member = nameOccurrence (ieBundledMemberName member) `notElem` exportedMembers
    exportedMembers =
      case importItemTypeName item of
        Nothing -> []
        Just itemName -> allTypeMembers (unqualifiedNameOccurrence itemName) originScope
    missingMemberAnnotation member =
      let memberName = nameOccurrence (ieBundledMemberName member)
       in resolveErrorAt
            (importMemberNameSpan (peelImportItemSpan item) memberName)
            (IdentifierNamed memberName)
            ResolutionNamespaceTerm
            "not exported"

missingImportedName :: ImportItem -> ResolutionNamespace -> UnqualifiedName -> Map.Map Text Entity -> Maybe ResolveError
missingImportedName item namespace itemName candidates
  | Map.member rendered candidates = Nothing
  | otherwise =
      Just
        ( resolveErrorAt
            (spanStartNameSpan (peelImportItemSpan item) rendered)
            (IdentifierNamed rendered)
            namespace
            "not exported"
        )
  where
    rendered = unqualifiedNameOccurrence itemName

type TermDefinition = UnqualifiedName -> Maybe Resolution

resolveBindingGroup :: TermDefinition -> Map.Map Text Binders -> [Decl] -> ResolveM [R.Decl]
resolveBindingGroup _ _ [] = pure []
resolveBindingGroup termDefinition signatureScopes (decl : rest) = do
  (signatureScopes', decl') <- resolveBindingDecl termDefinition signatureScopes decl
  decls' <- resolveBindingGroup termDefinition signatureScopes' rest
  pure (decl' : decls')

resolveBindingDecl :: TermDefinition -> Map.Map Text Binders -> Decl -> ResolveM (Map.Map Text Binders, R.Decl)
resolveBindingDecl termDefinition signatureScopes decl
  -- Most signatures have no scoped type variables.
  | Map.null signatureScopes = resolveDeclWithSignatureScope termDefinition signatureScopes decl
  | otherwise =
      extendBinders
        (fromMaybe noBinders (declSignatureScope decl signatureScopes))
        (resolveDeclWithSignatureScope termDefinition signatureScopes decl)

resolveDeclWithSignatureScope :: TermDefinition -> Map.Map Text Binders -> Decl -> ResolveM (Map.Map Text Binders, R.Decl)
resolveDeclWithSignatureScope termDefinition signatureScopes decl =
  direct $ \() -> case decl of
    DeclSourceSpan ann inner ->
      withPushedSpan ann $ do
        (signatureScopes', inner') <- resolveDeclWithSignatureScope termDefinition signatureScopes inner
        pure (signatureScopes', R.DeclSourceSpan ann inner')
    DeclTypeSig names ty -> do
      sp <- currentSpan
      (binderScope, ty') <- resolveTypeSignature ty
      names' <- mapM (resolveTermDefinitionAt sp termDefinition) names
      let !signatureScopes'
            | isNoBinders binderScope && Map.null signatureScopes = signatureScopes
            | otherwise =
                List.foldl'
                  (\acc name -> Map.insert (unqualifiedNameOccurrence name) binderScope acc)
                  signatureScopes
                  names
      pure (signatureScopes', R.DeclTypeSig names' ty')
    _ -> do
      decl' <- resolveDecl termDefinition decl
      let !signatureScopes'
            | Map.null signatureScopes = signatureScopes
            | otherwise =
                case declBinderCandidate decl of
                  Just (_, name) -> Map.delete (unqualifiedNameOccurrence name) signatureScopes
                  Nothing -> signatureScopes
      pure (signatureScopes', decl')

resolveDecl :: TermDefinition -> Decl -> ResolveM R.Decl
resolveDecl termDefinition (DeclSourceSpan ann inner) =
  direct (\() -> withPushedSpan ann (resolveDecl termDefinition inner))
resolveDecl termDefinition decl =
  resolveDeclCore termDefinition decl

-- | The error for syntax the resolver has no case for. The name is the
-- constructor of the form it met.
unhandledSyntax :: ResolutionNamespace -> Text -> ResolveM ResolveError
unhandledSyntax namespace constructor = do
  sp <- currentSpan
  resolveFailure sp (IdentifierNamed constructor) namespace "unhandled syntax"

resolveDeclCore :: TermDefinition -> Decl -> ResolveM R.Decl
resolveDeclCore termDefinition decl =
  direct $ \() -> case decl of
    DeclSourceSpan ann inner ->
      withPushedSpan ann (resolveDeclCore termDefinition inner)
    DeclValue valueDecl ->
      R.DeclValue <$> resolveValueDecl termDefinition valueDecl
    DeclImplicitParam name expr mDecls -> do
      -- An implicit-parameter binding does not bind a term name.
      -- The type checker connects each use to its binding.
      (expr', mDecls') <- resolveWhereGroup (resolveExpr expr) mDecls
      pure (R.DeclImplicitParam name expr' mDecls')
    DeclTypeSig names ty -> do
      ty' <- resolveType ty
      pure (R.DeclTypeSig (map fromParserUnqualifiedName names) ty')
    DeclStandaloneKindSig name kind -> do
      scope <- currentScope
      sp <- currentSpan
      let rendered = unqualifiedNameOccurrence name
      name' <- resolveUnqualifiedNameTo sp ResolutionNamespaceType (lookupTypeDefinition rendered scope) name
      R.DeclStandaloneKindSig name' <$> resolveType kind
    DeclTypeData dataDecl ->
      R.DeclTypeData <$> resolveDataDecl "type data " dataDecl
    DeclData dataDecl ->
      R.DeclData <$> resolveDataDecl "data " dataDecl
    DeclTypeSyn typeSynDecl ->
      R.DeclTypeSyn <$> resolveTypeSynDecl typeSynDecl
    DeclSplice expr -> R.DeclSplice <$> resolveExpr expr
    DeclNewtype newtypeDecl ->
      R.DeclNewtype <$> resolveNewtypeDecl newtypeDecl
    DeclClass classDecl ->
      R.DeclClass <$> resolveClassDecl classDecl
    DeclDefault tys ->
      R.DeclDefault <$> mapM resolveType tys
    DeclFixity {} -> pure (fromParserDecl decl)
    DeclForeign foreignDecl ->
      R.DeclForeign <$> resolveForeignDecl termDefinition foreignDecl
    DeclRoleAnnotation roleAnnotation -> do
      scope <- currentScope
      sp <- currentSpan
      let name = roleAnnotationName roleAnnotation
          rendered = unqualifiedNameOccurrence name
      name' <- resolveUnqualifiedNameTo sp ResolutionNamespaceType (lookupTypeDefinition rendered scope) name
      pure (R.DeclRoleAnnotation (R.RoleAnnotation name' (roleAnnotationRoles roleAnnotation)))
    DeclPragma pragma
      | Just (names, typeName) <- completePragmaNames (pragmaType pragma) ->
          R.DeclComplete <$> mapM resolveTermUseAtName names <*> traverse resolveTypeUseAtName typeName
      | ignoredPragma (pragmaType pragma) -> pure (fromParserPragmaDecl pragma)
      | otherwise -> R.DeclError <$> unhandledSyntax ResolutionNamespaceTerm "DeclPragma" <*> pure (fromParserPragmaDecl pragma)
    DeclRules rules ->
      R.DeclRules <$> mapM resolveRuleDecl rules
    DeclPatSyn patSyn -> do
      sp <- currentSpan
      (patSyn', unboundArgs) <- resolvePatSynDecl termDefinition patSyn
      unboundErrors <- mapM (unboundPatSynArgError sp) unboundArgs
      pure (List.foldl' (flip R.DeclError) (R.DeclPatSyn patSyn') unboundErrors)
    DeclPatSynSig names ty -> do
      sp <- currentSpan
      (_, ty') <- resolveTypeSignature ty
      names' <- mapM (resolveTermDefinitionAt (declKeywordNameSpan "pattern " sp "") termDefinition) names
      pure (R.DeclPatSynSig names' ty')
    DeclInstance instanceDecl ->
      R.DeclInstance <$> resolveInstanceDecl instanceDecl
    DeclStandaloneDeriving derivingDecl ->
      R.DeclStandaloneDeriving <$> resolveStandaloneDerivingDecl derivingDecl
    DeclTypeFamilyDecl familyDecl ->
      R.DeclTypeFamilyDecl <$> resolveTypeFamilyDecl familyDecl
    DeclDataFamilyDecl dataFamilyDecl ->
      R.DeclDataFamilyDecl <$> resolveDataFamilyDecl "data family " dataFamilyDecl
    DeclTypeFamilyInst familyInst ->
      R.DeclTypeFamilyInst <$> resolveTypeFamilyInst familyInst
    DeclDataFamilyInst dataFamilyInst ->
      R.DeclDataFamilyInst <$> resolveDataFamilyInst dataFamilyInst

-- | Resolve one rewrite rule of a @RULES@ pragma.
--
-- The type variables of a leading @forall@ scope over the types of the
-- pattern variables and over both sides, and the pattern variables scope
-- over both sides: inside a @RULES@ pragma, ScopedTypeVariables is always
-- on. A type variable that no @forall@ binds is left for the type checker
-- to bind, as in a signature. The left-hand side must be a top-level
-- variable applied to arguments; anything else is an error on the rule.
resolveRuleDecl :: RuleDecl -> ResolveM R.RuleDecl
resolveRuleDecl rule =
  direct $ \() -> withEffectiveSpan (knownSourceSpan (ruleSourceSpan rule)) $
    withResetLocalSupply $ do
      (typeScope, typeBinders') <- bindTyVarBinders (ruleTypeBinders rule)
      extendBinders typeScope $ do
        (binderScope, binders') <- bindRuleBinders (ruleBinders rule)
        extendBinders binderScope $ do
          lhs' <- resolveExpr (ruleLhs rule)
          rhs' <- resolveExpr (ruleRhs rule)
          ruleError' <-
            if ruleLhsHeadIsTopLevel lhs'
              then pure Nothing
              else do
                sp <- currentSpan
                Just
                  <$> resolveFailure
                    sp
                    (IdentifierNamed (ruleName rule))
                    ResolutionNamespaceTerm
                    "the left-hand side of a rule must be a top-level variable applied to arguments"
          pure
            R.RuleDecl
              { R.ruleSourceSpan = ruleSourceSpan rule,
                R.ruleError = ruleError',
                R.ruleName = ruleName rule,
                R.ruleActivation = ruleActivation rule,
                R.ruleTypeBinders = typeBinders',
                R.ruleBinders = binders',
                R.ruleLhs = lhs',
                R.ruleRhs = rhs'
              }

-- | Bind the pattern variables of a rule, each with a fresh local name.
-- The type of a binder is resolved in the scope of the rule's type
-- variables, which the caller has put in scope.
bindRuleBinders :: [RuleBinder] -> ResolveM (Binders, [R.RuleBinder])
bindRuleBinders =
  foldM step (noBinders, [])
  where
    step (bound, acc) binder =
      withEffectiveSpan (knownSourceSpan (ruleBinderSourceSpan binder)) $ do
        ty' <- traverse resolveType (ruleBinderType binder)
        sp <- currentSpan
        let name = ruleBinderName binder
            key = unqualifiedNameOccurrence name
        entity <- freshLocal
        name' <- resolveUnqualifiedNameTo sp ResolutionNamespaceTerm (Found entity) name
        pure (bindTerm key entity bound, acc <> [R.RuleBinder (ruleBinderSourceSpan binder) name' ty'])

-- | Whether the head of a resolved rule left-hand side is a top-level
-- variable: the function of an application chain, or the operator of an
-- infix expression.
ruleLhsHeadIsTopLevel :: R.Expr -> Bool
ruleLhsHeadIsTopLevel expr =
  case expr of
    R.ESourceSpan _ inner -> ruleLhsHeadIsTopLevel inner
    R.EParen inner -> ruleLhsHeadIsTopLevel inner
    R.EApp fun _ -> ruleLhsHeadIsTopLevel fun
    R.ETypeApp fun _ -> ruleLhsHeadIsTopLevel fun
    R.EInfix _ op _ -> isTopLevelValue op
    R.EVar name -> isTopLevelValue name
    _ -> False
  where
    isTopLevelValue name =
      case resolvedNameTarget name of
        Just EntityGlobal {} -> R.nameType name == NameVarId || R.nameType name == NameVarSym
        _ -> False

-- | The entity of a resolved name occurrence, if it resolved.
resolvedNameTarget :: R.Name -> Maybe Entity
resolvedNameTarget name = resolutionTarget <$> (resolvedOf =<< R.nameResolution name)

-- | Pragmas that only give optimisation or documentation hints, and
-- pragmas with a keyword that GHC does not know.
-- The resolver accepts them and does not resolve their contents.
ignoredPragma :: PragmaType -> Bool
ignoredPragma pragma =
  case pragma of
    PragmaInline kind _
      | kind == "INLINE"
          || kind == "INLINABLE"
          || kind == "INLINEABLE"
          || kind == "NOINLINE"
          || kind == "NOINLINEABLE"
          || kind == "NOINLINABLE"
          || kind == "CONLIKE" ->
          True
    PragmaDeprecated _ -> True
    PragmaWarning _ -> True
    -- A cost-centre pragma on a declaration is a profiler hint.
    PragmaSCC _ -> True
    -- GHC ignores a file-header pragma between declarations.
    PragmaLanguage _ -> True
    PragmaUnknown rawText ->
      -- A phase such as @INLINE[1]@ is part of the first word.
      case T.words (T.toUpper (T.drop 3 rawText)) of
        keyword : _ ->
          let name = T.takeWhile (/= '[') keyword
           in name `elem` ignoredPragmaKeywords || name `notElem` ghcPragmaKeywords
        [] -> False
    _ -> False

-- | The names of a @COMPLETE@ pragma, such as @{-# COMPLETE P, (:>) :: T #-}@:
-- the constructors and pattern synonyms of the set, and the type if the
-- pragma gives one. The parser keeps the pragma as its source text. A
-- pragma that does not have this shape gives 'Nothing'.
completePragmaNames :: PragmaType -> Maybe ([Name], Maybe Name)
completePragmaNames pragma =
  case pragma of
    PragmaUnknown rawText -> do
      body <- T.stripSuffix "#-}" (T.strip rawText) >>= T.stripPrefix "{-#"
      rest <- T.stripPrefix "COMPLETE" (T.strip body)
      let (namesText, typeText) = T.breakOn "::" rest
      names <- mapM conLikeName (T.splitOn "," namesText)
      typeName <-
        case T.stripPrefix "::" typeText of
          Nothing -> pure Nothing
          Just text -> Just <$> conLikeName text
      if null names then Nothing else Just (names, typeName)
    _ -> Nothing
  where
    conLikeName text =
      let trimmed = T.strip text
          unparenthesized = fromMaybe trimmed (T.stripPrefix "(" trimmed >>= T.stripSuffix ")")
          name = T.strip unparenthesized
          (qualifier, local) = splitQualifier name
       in case T.uncons local of
            Just (first, _)
              | first == ':' -> Just (mkName qualifier NameConSym local)
              | isUpper first -> Just (mkName qualifier NameConId local)
            _ -> Nothing
    -- A qualified name such as @M.P@ has a qualifier of capitalized words.
    splitQualifier name =
      let parts = T.splitOn "." name
       in case reverse parts of
            local : qualifierParts@(_ : _)
              | not (T.null local),
                all (maybe False (isUpper . fst) . T.uncons) qualifierParts ->
                  (Just (T.intercalate "." (reverse qualifierParts)), local)
            _ -> (Nothing, name)

-- | The keywords of the pragmas that GHC knows. GHC ignores a pragma with a
-- different keyword, and gives only the warning -Wunrecognised-pragmas.
-- Thus, the resolver also ignores such a pragma.
ghcPragmaKeywords :: [Text]
ghcPragmaKeywords =
  ignoredPragmaKeywords
    <> [ "SOURCE",
         "SCC",
         "UNPACK",
         "NOUNPACK",
         "OVERLAPPABLE",
         "OVERLAPPING",
         "OVERLAPS",
         "INCOHERENT",
         "CTYPE",
         "LINE",
         "COLUMN",
         "GENERATED",
         "CORE"
       ]

-- | Keywords of hint pragmas that do not change name resolution. The
-- file-header keywords are here because GHC ignores such a pragma between
-- declarations.
ignoredPragmaKeywords :: [Text]
ignoredPragmaKeywords =
  [ "INLINE",
    "INLINABLE",
    "INLINEABLE",
    "NOINLINE",
    "NOINLINABLE",
    "NOINLINEABLE",
    "CONLIKE",
    "RULES",
    "SPECIALISE",
    "SPECIALIZE",
    "SPECIALISE_INLINE",
    "SPECIALIZE_INLINE",
    "MINIMAL",
    "COMPLETE",
    "ANN",
    "OPAQUE",
    "DEPRECATED",
    "WARNING",
    "CFILES",
    "LANGUAGE",
    "OPTIONS",
    "OPTIONS_GHC",
    "OPTIONS_HADDOCK",
    "INCLUDE",
    -- GHC ignores the pragmas of the HLint tool.
    "HLINT"
  ]

resolveValueDecl :: TermDefinition -> ValueDecl -> ResolveM R.ValueDecl
resolveValueDecl termDefinition valueDecl =
  case valueDecl of
    FunctionBind name matches -> do
      sp <- currentSpan
      name' <- resolveTermDefinitionAt sp termDefinition name
      R.FunctionBind name' <$> mapM resolveMatch matches
    PatternBind multTag pat rhs ->
      R.PatternBind (fromParserMultiplicityTag multTag) <$> resolvePatternDefinition termDefinition pat <*> resolveRhs rhs

-- | Resolve a pattern synonym declaration. The right-hand side pattern
-- binds the argument variables. The result gives the arguments that the
-- pattern does not bind.
resolvePatSynDecl :: TermDefinition -> PatSynDecl -> ResolveM (R.PatSynDecl, [Text])
resolvePatSynDecl termDefinition patSyn = do
  sp <- currentSpan
  let name = patSynDeclName patSyn
      nameSpan = patSynNameSpan sp patSyn
  name' <-
    case termDefinition name of
      Just resolved -> resolveUnqualifiedNameTo nameSpan ResolutionNamespaceTerm resolved name
      Nothing -> pure (fromParserUnqualifiedName name)
  (patScope, pat') <- bindPattern (patSynDeclPat patSyn)
  dir' <-
    case patSynDeclDir patSyn of
      PatSynExplicitBidirectional matches -> R.PatSynExplicitBidirectional <$> mapM resolveMatch matches
      PatSynUnidirectional -> pure R.PatSynUnidirectional
      PatSynBidirectional -> pure R.PatSynBidirectional
  let unboundArgs = [arg | arg <- patSynArgNames (patSynDeclArgs patSyn), not (Map.member arg (binderTerms patScope))]
  pure (R.PatSynDecl name' (patSynDeclArgs patSyn) pat' dir', unboundArgs)

patSynArgNames :: PatSynArgs -> [Text]
patSynArgNames args =
  case args of
    PatSynPrefixArgs names -> names
    PatSynInfixArgs left right -> [left, right]
    PatSynRecordArgs fields -> fields

-- | The span of the pattern synonym name. An infix name follows its left
-- argument.
patSynNameSpan :: Maybe SourceSpan -> PatSynDecl -> Maybe SourceSpan
patSynNameSpan sp patSyn =
  case patSynDeclArgs patSyn of
    PatSynInfixArgs left _ -> declKeywordNameSpan ("pattern " <> left <> " ") sp nameOccurrence'
    _ -> declKeywordNameSpan "pattern " sp nameOccurrence'
  where
    nameOccurrence' = unqualifiedNameOccurrence (patSynDeclName patSyn)

unboundPatSynArgError :: Maybe SourceSpan -> Text -> ResolveM ResolveError
unboundPatSynArgError sp arg =
  resolveFailure sp (IdentifierNamed arg) ResolutionNamespaceTerm "pattern synonym argument is not bound by the pattern"

resolveForeignDecl :: TermDefinition -> ForeignDecl -> ResolveM R.ForeignDecl
resolveForeignDecl termDefinition foreignDecl = do
  sp <- currentSpan
  name' <- resolveTermDefinitionAt sp termDefinition (foreignName foreignDecl)
  ty' <- resolveType (foreignType foreignDecl)
  pure
    R.ForeignDecl
      { R.foreignDirection = foreignDirection foreignDecl,
        R.foreignCallConv = foreignCallConv foreignDecl,
        R.foreignSafety = foreignSafety foreignDecl,
        R.foreignEntity = foreignEntity foreignDecl,
        R.foreignName = name',
        R.foreignType = ty'
      }

resolveClassDecl :: ClassDecl -> ResolveM R.ClassDecl
resolveClassDecl classDecl = do
  scope <- currentScope
  declSpan <- currentSpan
  let resolveHeadName name =
        let rendered = unqualifiedNameOccurrence name
            span' = declKeywordNameSpan "class " declSpan rendered
         in resolveUnqualifiedNameTo span' ResolutionNamespaceType (lookupTypeDefinition rendered scope) name
  head' <- resolveBinderHeadKinds resolveHeadName (classDeclHead classDecl)
  context' <- traverse (mapM resolveType) (classDeclContext classDecl)
  let headVariables = Set.fromList (map tyVarBinderName (binderHeadParams (classDeclHead classDecl)))
  items' <- withHeadTypeVariables headVariables (mapM resolveClassDeclItem (classDeclItems classDecl))
  pure
    R.ClassDecl
      { R.classDeclContext = context',
        R.classDeclHead = head',
        R.classDeclFundeps = classDeclFundeps classDecl,
        R.classDeclItems = items'
      }

resolveClassDeclItem :: ClassDeclItem -> ResolveM R.ClassDeclItem
resolveClassDeclItem classDeclItem =
  direct $ \() -> case classDeclItem of
    ClassItemSourceSpan ann inner -> R.ClassItemSourceSpan ann <$> withPushedSpan ann (resolveClassDeclItem inner)
    ClassItemTypeSig names ty -> do
      scope <- currentScope
      sp <- currentSpan
      names' <- mapM (resolveTermDefinitionAt sp (topLevelTermDefinition scope)) names
      R.ClassItemTypeSig names' <$> resolveType ty
    ClassItemDefaultSig name ty -> R.ClassItemDefaultSig (fromParserUnqualifiedName name) <$> resolveType ty
    ClassItemDefault valueDecl -> do
      scope <- currentScope
      -- In a quote, a default method must not use the numbers of the
      -- local binders around the quote again, as for an instance method.
      inQuote <- inExpressionQuote
      let localSupply = if inQuote then id else withResetLocalSupply
      R.ClassItemDefault <$> localSupply (resolveValueDecl (topLevelTermDefinition scope) valueDecl)
    ClassItemFixity {} -> pure (fromParserClassDeclItem classDeclItem)
    ClassItemPragma pragma
      | ignoredPragma (pragmaType pragma) -> pure (fromParserClassDeclItem classDeclItem)
      | otherwise -> R.ClassItemError <$> unhandledSyntax ResolutionNamespaceTerm "ClassItemPragma" <*> pure (fromParserClassDeclItem classDeclItem)
    ClassItemTypeFamilyDecl familyDecl -> R.ClassItemTypeFamilyDecl <$> resolveTypeFamilyDecl familyDecl
    ClassItemDataFamilyDecl familyDecl -> R.ClassItemDataFamilyDecl <$> resolveDataFamilyDecl "data " familyDecl
    ClassItemDefaultTypeInst familyInst -> R.ClassItemDefaultTypeInst <$> resolveTypeFamilyInst familyInst

resolveInstanceDecl :: InstanceDecl -> ResolveM R.InstanceDecl
resolveInstanceDecl instanceDecl = direct $ \() -> do
  (forallScope, forallBinders') <- bindTyVarBinders (instanceDeclForall instanceDecl)
  (context', head', items') <-
    extendBinders forallScope $ do
      context' <- mapM resolveType (instanceDeclContext instanceDecl)
      head' <- resolveType (instanceDeclHead instanceDecl)
      items' <-
        withHeadTypeVariables (typeVariablesOf (instanceDeclHead instanceDecl)) $
          mapM (resolveInstanceDeclItem (instanceHeadClass head')) (instanceDeclItems instanceDecl)
      pure (context', head', items')
  noMethodError <- noMethodBindingErrorName
  pure
    R.InstanceDecl
      { R.instanceDeclPragmas = instanceDeclPragmas instanceDecl,
        R.instanceDeclWarning = instanceDeclWarning instanceDecl,
        R.instanceDeclForall = forallBinders',
        R.instanceDeclContext = context',
        R.instanceDeclHead = head',
        R.instanceDeclItems = items',
        R.instanceDeclNoMethodError = noMethodError
      }

-- | The function that a missing instance method calls, as GHC does. Only
-- the built-in scope gives it. A module that cannot see it, such as a low
-- module of the base package, gets no name and no error here. The type
-- checker reports an error only if an instance needs the function.
noMethodBindingErrorName :: ResolveM (Maybe R.Name)
noMethodBindingErrorName = do
  info <- currentModuleInfo
  case builtinSyntaxTerm info name of
    found@(Found _) -> do
      at <- exprMatchSpan
      Just . matchName at NameVarId name <$> resolution (matchResolutionSpan at) (IdentifierNamed name) ResolutionNamespaceTerm found
    NotFound _ -> pure Nothing
  where
    name = "noMethodBindingError"

-- | The class of a resolved instance head, with the name as written.
instanceHeadClass :: R.Type -> Maybe (Text, Entity)
instanceHeadClass ty =
  case ty of
    R.TSourceSpan _ inner -> instanceHeadClass inner
    R.TParen inner -> instanceHeadClass inner
    R.TKindSig inner _ -> instanceHeadClass inner
    R.TApp fun _ -> instanceHeadClass fun
    R.TCon name Unpromoted -> (,) (R.nameText name) <$> resolvedNameTarget name
    _ -> Nothing

-- | A method binding or a method signature in an instance names a method
-- of the class. The lookup goes through the methods of the class and not
-- through the term scope, as GHC does. Thus the method name does not have
-- to be in scope. For example, the import list can name only the class,
-- or the class can be in scope only under a qualifier. A method that the
-- export of the class leaves out is also a method if an import gives the
-- binder name as that method. A binder that is not a method of the class is
-- an error. If the class of the instance head is not known, the term
-- scope resolves the binder.
--
-- The result of a Template Haskell splice can name a method with its
-- package and its module. Such a binder names the method of that module,
-- also when the method is not in scope, as with GHC.
--
-- The result of a Template Haskell splice can name the class with its
-- package and its module, and the class can be out of scope. Then the
-- binder names the term of that name in the module of the class, and the
-- type checker finds a binder that is not a method of the class.
instanceMethodDefinition :: Maybe (Text, Entity) -> Scope -> TermDefinition
instanceMethodDefinition headClass scope name =
  case headClass of
    Just (_, EntityGlobal classGlobal)
      | Just exact <- exactBinderTerm name,
        globalNamePackage exact == globalNamePackage classGlobal,
        globalNameModule exact == globalNameModule classGlobal ->
          Just (Found (EntityGlobal exact))
    Just (className, resolvedClass@(EntityGlobal classGlobal))
      | methodLists@(_ : _) <- classMethodLists className resolvedClass ->
          Just
            ( if any (rendered `elem`) methodLists || methodInScope resolvedClass
                then Found (classMethod classGlobal)
                else NotFound ("not a method of the class " <> T.unpack className)
            )
      | not (classInScope className resolvedClass) -> Just (Found (classMethod classGlobal))
    _ -> Just (lookupTerm rendered scope)
  where
    rendered = unqualifiedNameOccurrence name
    -- A class and its methods have the same defining module, so the
    -- resolved method name comes from the resolved class name.
    classMethod classGlobal = globalTerm (globalNamePackage classGlobal) (globalNameModule classGlobal) (unqualifiedNameOccurrence name)
    -- A module can export a class with only some of its methods. Another
    -- import can give a different method of the class without the class.
    -- The binder then names that method, as in GHC (Haskell 2010 4.3.2).
    -- For example, carray imports MArray from Data.Array.MArray and
    -- unsafeRead from Data.Array.Base. A term that is not a method of this
    -- class stays an error.
    methodInScope resolvedClass =
      any
        ( \candidate -> case lookupTerm rendered candidate of
            Found method -> Map.lookup method (scopeMethodClasses candidate) == Just resolvedClass
            NotFound _ -> False
        )
        (scope : Map.elems (scopeQualifiedModules scope))
    classInScope className resolvedClass =
      any (\candidate -> lookupType className candidate == Found resolvedClass) (scope : Map.elems (scopeQualifiedModules scope))
    classMethodLists className resolvedClass =
      [ methods
      | candidate <- scope : Map.elems (scopeQualifiedModules scope),
        lookupType className candidate == Found resolvedClass,
        Just methods <- [Map.lookup className (scopeMethods candidate)]
      ]

-- | The scope that resolves the family name of an associated type instance
-- through the class of the instance head, like an instance method. The
-- lookup goes through the associated types of the class and not through
-- the type scope, as GHC does. Thus the family name can be out of scope,
-- for example when only the class is in scope through a qualified import.
-- The family name can also be ambiguous in the type scope, for example
-- when an import brings in a different type with the same name. If the
-- class of the instance head is not known, the type scope resolves the
-- family name.
associatedTypeInstanceScope :: Maybe (Text, Entity) -> Scope -> Type -> Binders
associatedTypeInstanceScope headClass scope lhs =
  case (headClass, typeHeadConstructorName lhs) of
    (Just (className, resolvedClass@(EntityGlobal classGlobal)), Just familyName)
      | any (familyName `elem`) (associatedTypeLists className resolvedClass) ->
          -- A class and its associated types have the same defining
          -- module, so the resolved family name comes from the resolved
          -- class name.
          let family =
                EntityGlobal
                  GlobalName
                    { globalNameText = familyName,
                      globalNamePackage = globalNamePackage classGlobal,
                      globalNameModule = globalNameModule classGlobal,
                      globalNameNamespace = ResolutionNamespaceType
                    }
           in noBinders {binderTypes = Map.singleton familyName family}
    _ -> noBinders
  where
    associatedTypeLists className resolvedClass =
      [ families
      | candidate <- scope : Map.elems (scopeQualifiedModules scope),
        lookupType className candidate == Found resolvedClass,
        Just families <- [Map.lookup className (scopeAssociatedTypes candidate)]
      ]

-- | The name of the type constructor at the head of a type application.
typeHeadConstructorName :: Type -> Maybe Text
typeHeadConstructorName ty =
  case ty of
    TSourceSpan _ inner -> typeHeadConstructorName inner
    TParen inner -> typeHeadConstructorName inner
    TKindSig inner _ -> typeHeadConstructorName inner
    TApp fun _ -> typeHeadConstructorName fun
    TCon name Unpromoted -> Just (nameOccurrence name)
    TInfix _ name Unpromoted _ -> Just (nameOccurrence name)
    _ -> Nothing

resolveInstanceDeclItem :: Maybe (Text, Entity) -> InstanceDeclItem -> ResolveM R.InstanceDeclItem
resolveInstanceDeclItem headClass instanceDeclItem =
  direct $ \() -> case instanceDeclItem of
    InstanceItemSourceSpan ann inner -> R.InstanceItemSourceSpan ann <$> withPushedSpan ann (resolveInstanceDeclItem headClass inner)
    InstanceItemBind valueDecl -> do
      scope <- currentScope
      -- In a quote, a method must not use the numbers of the local
      -- binders around the quote again. The change of the quote finds the
      -- binders of the quote by their numbers.
      inQuote <- inExpressionQuote
      let localSupply = if inQuote then id else withResetLocalSupply
      R.InstanceItemBind <$> localSupply (resolveValueDecl (instanceMethodDefinition headClass scope) valueDecl)
    InstanceItemTypeSig names ty -> do
      scope <- currentScope
      sp <- currentSpan
      names' <- mapM (resolveTermDefinitionAt sp (instanceMethodDefinition headClass scope)) names
      R.InstanceItemTypeSig names' <$> resolveType ty
    InstanceItemFixity {} -> pure (fromParserInstanceDeclItem instanceDeclItem)
    InstanceItemTypeFamilyInst familyInst -> do
      scope <- currentScope
      let familyScope = associatedTypeInstanceScope headClass scope (typeFamilyInstLhs familyInst)
      R.InstanceItemTypeFamilyInst <$> resolveTypeFamilyInstWithLhsScope familyScope familyInst
    InstanceItemDataFamilyInst familyInst -> do
      scope <- currentScope
      let familyScope = associatedTypeInstanceScope headClass scope (dataFamilyInstHead familyInst)
      R.InstanceItemDataFamilyInst <$> resolveDataFamilyInstWithHeadScope familyScope familyInst
    InstanceItemPragma pragma
      | ignoredPragma (pragmaType pragma) -> pure (fromParserInstanceDeclItem instanceDeclItem)
      | otherwise -> R.InstanceItemError <$> unhandledSyntax ResolutionNamespaceTerm "InstanceItemPragma" <*> pure (fromParserInstanceDeclItem instanceDeclItem)

resolveStandaloneDerivingDecl :: StandaloneDerivingDecl -> ResolveM R.StandaloneDerivingDecl
resolveStandaloneDerivingDecl derivingDecl = direct $ \() -> do
  (forallScope, forallBinders') <- bindTyVarBinders (standaloneDerivingForall derivingDecl)
  (strategy', context', head') <-
    extendBinders forallScope $
      (,,)
        <$> traverse resolveDerivingStrategy (standaloneDerivingStrategy derivingDecl)
        <*> mapM resolveType (standaloneDerivingContext derivingDecl)
        <*> resolveType (standaloneDerivingHead derivingDecl)
  pure
    R.StandaloneDerivingDecl
      { R.standaloneDerivingStrategy = strategy',
        R.standaloneDerivingPragmas = standaloneDerivingPragmas derivingDecl,
        R.standaloneDerivingWarning = standaloneDerivingWarning derivingDecl,
        R.standaloneDerivingForall = forallBinders',
        R.standaloneDerivingContext = context',
        R.standaloneDerivingHead = head'
      }

resolveDerivingClause :: DerivingClause -> ResolveM R.DerivingClause
resolveDerivingClause clause = do
  strategy' <- traverse resolveDerivingStrategy (derivingStrategy clause)
  classes' <-
    case derivingClasses clause of
      Left name -> Left <$> resolveTypeUseAtName name
      Right tys -> Right <$> mapM resolveType tys
  pure (R.DerivingClause strategy' classes')

resolveDerivingStrategy :: DerivingStrategy -> ResolveM R.DerivingStrategy
resolveDerivingStrategy strategy =
  case strategy of
    DerivingVia ty -> R.DerivingVia <$> resolveType ty
    DerivingStock -> pure R.DerivingStock
    DerivingNewtype -> pure R.DerivingNewtype
    DerivingAnyclass -> pure R.DerivingAnyclass

resolveMatch :: Match -> ResolveM R.Match
resolveMatch match =
  withEffectiveSpan (knownSourceSpan (matchSourceSpan match)) $ do
    (patScope, pats') <- bindPatterns (matchPats match)
    rhsHere <- (rhsSpan (matchRhs match) <|>) <$> currentSpan
    rhs' <- extendBinders patScope (withAmbientSpan rhsHere (resolveRhs (matchRhs match)))
    pure (R.Match (matchSourceSpan match) (matchHeadForm match) pats' rhs')

resolveRhs :: Rhs Expr -> ResolveM (R.Rhs R.Expr)
resolveRhs = resolveRhsWith resolveExpr

-- | Resolve a right-hand side. The function resolves its bodies, which are
-- expressions or arrow commands.
resolveRhsWith :: (Walkable resolved) => (body -> ResolveM resolved) -> Rhs body -> ResolveM (R.Rhs resolved)
resolveRhsWith resolveBody rhs =
  case rhs of
    UnguardedRhs anns expr mDecls ->
      withEffectiveSpan (knownSourceSpan anns) $ do
        (expr', mDecls') <- resolveWhereGroup (resolveBody expr) mDecls
        pure (R.UnguardedRhs anns expr' mDecls')
    GuardedRhss anns guardedRhss mDecls ->
      withEffectiveSpan (knownSourceSpan anns) $ do
        (guardedRhss', mDecls') <- resolveWhereGroup (mapM (resolveGuardedRhsWith resolveBody) guardedRhss) mDecls
        pure (R.GuardedRhss anns guardedRhss' mDecls')

resolveGuardedRhs :: GuardedRhs Expr -> ResolveM (R.GuardedRhs R.Expr)
resolveGuardedRhs = resolveGuardedRhsWith resolveExpr

resolveGuardedRhsWith :: (body -> ResolveM resolved) -> GuardedRhs body -> ResolveM (R.GuardedRhs resolved)
resolveGuardedRhsWith resolveBody guardedRhs =
  withEffectiveSpan (knownSourceSpan (guardedRhsSourceSpan guardedRhs)) $ do
    (scope', guards') <- resolveGuardQualifiers (guardedRhsGuards guardedRhs)
    body' <- extendBinders scope' (resolveBody (guardedRhsBody guardedRhs))
    pure (R.GuardedRhs (guardedRhsSourceSpan guardedRhs) guards' body')

-- | Resolve the qualifiers of a guard. The result scope has only the
-- binders of the qualifiers.
resolveGuardQualifiers :: [GuardQualifier] -> ResolveM (Binders, [R.GuardQualifier])
resolveGuardQualifiers = resolveInOrder (const resolveGuardQualifier)

-- | Resolve statements from left to right. The action gets whether the
-- statement is the last one, and it gives the binders of the statement.
-- Each statement sees the binders of the statements before it. The result
-- scope has the binders of all the statements.
resolveInOrder :: (Bool -> stmt -> ResolveM (Binders, resolved)) -> [stmt] -> ResolveM (Binders, [resolved])
resolveInOrder resolveOne = go noBinders
  where
    go bound [] = pure (bound, [])
    go bound (stmt : rest) = do
      (stmtBound, stmt') <- resolveOne (null rest) stmt
      let bound' = if isNoBinders stmtBound then bound else stmtBound `joinBinders` bound
      (allBound, rest') <- extendBinders stmtBound (go bound' rest)
      pure (allBound, stmt' : rest')

resolveGuardQualifier :: GuardQualifier -> ResolveM (Binders, R.GuardQualifier)
resolveGuardQualifier qualifier =
  withEffectiveSpan (peelGuardQualifierSpan qualifier) $ do
    let qualifierSpan = peelGuardQualifierSpan qualifier
        wrap = maybe id R.GuardSourceSpan qualifierSpan
    case peelGuardQualifierSourceSpan qualifier of
      GuardExpr expr -> do
        expr' <- resolveExpr expr
        pure (noBinders, wrap (R.GuardExpr expr'))
      GuardPat pat expr -> do
        expr' <- resolveExpr expr
        (patScope, pat') <- bindPattern pat
        pure (patScope, wrap (R.GuardPat pat' expr'))
      GuardLet decls -> do
        (binderAnnotations, localScope) <- allocateLocalDeclBinders decls
        decls' <- extendBinders localScope (resolveBoundDecls binderAnnotations Map.empty decls)
        pure (localScope, wrap (R.GuardLet decls'))
      GuardSourceSpan _ _ -> pure (noBinders, fromParserGuardQualifier qualifier)

-- | The type variables in the head of an instance.
typeVariablesOf :: Type -> Set.Set Text
typeVariablesOf ty =
  case ty of
    TSourceSpan _ inner -> typeVariablesOf inner
    TVar name -> Set.singleton (unqualifiedNameOccurrence name)
    TImplicitParam _ inner -> typeVariablesOf inner
    TForall telescope inner -> typeVariablesOf inner `Set.difference` Set.fromList (map tyVarBinderName (forallTelescopeBinders telescope))
    TExists binders inner -> typeVariablesOf inner `Set.difference` Set.fromList (map tyVarBinderName binders)
    TApp function argument -> typeVariablesOf function <> typeVariablesOf argument
    TTypeApp function argument -> typeVariablesOf function <> typeVariablesOf argument
    TInfix left _ _ right -> typeVariablesOf left <> typeVariablesOf right
    TFun arrow argument result -> arrowVariables arrow <> typeVariablesOf argument <> typeVariablesOf result
    TTuple _ _ elements -> foldMap typeVariablesOf elements
    TUnboxedSum elements -> foldMap typeVariablesOf elements
    TList _ elements -> foldMap typeVariablesOf elements
    TParen inner -> typeVariablesOf inner
    TKindSig inner kind -> typeVariablesOf inner <> typeVariablesOf kind
    TContext context inner -> foldMap typeVariablesOf context <> typeVariablesOf inner
    TCon {} -> Set.empty
    TBuiltinCon {} -> Set.empty
    TTypeLit {} -> Set.empty
    TStar {} -> Set.empty
    TQuasiQuote {} -> Set.empty
    TSplice {} -> Set.empty
    TWildcard -> Set.empty
  where
    arrowVariables arrow =
      case arrow of
        ArrowExplicit multiplicity -> typeVariablesOf multiplicity
        _ -> Set.empty

-- | The type that a name in an expression gives, when no term has the name.
-- Only the extension @RequiredTypeArguments@ permits this. The type is a type
-- constructor or a type variable. The variable comes from a signature with a
-- @forall@, or from the head of a class or an instance.
termAsType :: Scope -> Name -> ResolveM (Maybe Type)
termAsType scope name = do
  info <- currentModuleInfo
  inHead <- isHeadTypeVariable rendered
  pure $
    case resolveTypeName scope name of
      _ | not (moduleInfoRequiredTypeArguments info) -> Nothing
      Found _ | nameType name == NameConId -> Just (TCon name Unpromoted)
      found
        | isNothing (nameQualifier name),
          inHead || isLocal found ->
            Just (TVar (mkUnqualifiedName (nameType name) rendered))
      _ -> Nothing
  where
    rendered = nameOccurrence name
    isLocal found =
      case found of
        Found EntityLocal {} -> True
        _ -> False

resolveExpr :: Expr -> ResolveM R.Expr
resolveExpr expr =
  direct $ \() -> case expr of
    ESourceSpan ann inner ->
      R.ESourceSpan ann <$> withPushedSpan ann (resolveExpr inner)
    EVar name -> do
      inQuote <- inExpressionQuote
      -- GHC accepts a variable or a constructor that is not in scope in
      -- an expression quote. The quote gives an unbound variable, and the
      -- code that gets the syntax tree finds its binder.
      resolved <- currentTermUse name
      case resolved of
        NotFound _
          | inQuote,
            isNothing (nameQualifier name) ->
              pure (fromParserExpr expr)
        NotFound _ -> do
          scope <- currentScope
          termType <- termAsType scope name
          case termType of
            -- The name is a part of a required type argument. The syntax
            -- @f a@ is then the same as @f (type a)@.
            Just ty -> R.ETypeSyntax TypeSyntaxExplicitNamespace <$> resolveType ty
            Nothing -> R.EVar <$> resolveTermUseTo resolved name
        _ -> R.EVar <$> resolveTermUseTo resolved name
    -- An implicit parameter has no lexical binder. The type checker
    -- connects the use to a binding through constraint solving.
    EImplicitParam _ -> pure (fromParserExpr expr)
    ETypeSyntax form ty -> R.ETypeSyntax form <$> resolveType ty
    EInt value TInteger text -> (\syntax -> R.EInt syntax value TInteger text) <$> overloadedIntegerSyntax
    EInt value numericType text ->
      (\syntax -> R.EInt syntax value numericType text) <$> primitiveOrOverloaded (primitiveNumericTypeName numericType) overloadedIntegerSyntax
    EFloat source TFractional text -> do
      value <- limitedFloatValue source text
      integral <- numDecimalsIntegralValue value
      case integral of
        Just integer -> (\syntax -> R.EInt syntax integer TInteger text) <$> overloadedIntegerSyntax
        Nothing -> (\syntax -> R.EFloat syntax value TFractional text) <$> overloadedFractionalSyntax
    EFloat source floatType text -> do
      value <- limitedFloatValue source text
      (\syntax -> R.EFloat syntax value floatType text) <$> primitiveOrOverloaded (primitiveFloatTypeName floatType) overloadedFractionalSyntax
    EChar {} -> pure (fromParserExpr expr)
    ECharHash value text -> (\typeName -> R.ECharHash typeName value text) <$> primitiveTypeName "Char#"
    EString value text -> (\conversion -> R.EString conversion value text) <$> overloadedStringConversion
    EStringHash value text -> (\typeName -> R.EStringHash typeName value text) <$> primitiveTypeName "Addr#"
    -- An overloaded label applies the fromLabel syntax term, as GHC does.
    -- The expression #x is fromLabel at the label "x".
    EOverloadedLabel label text -> do
      method <- exprSyntaxTermName "fromLabel"
      pure (R.EOverloadedLabel method label text)
    EIf cond trueBranch falseBranch -> do
      cond' <- resolveExpr cond
      trueBranch' <- resolveExpr trueBranch
      falseBranch' <- resolveExpr falseBranch
      method <- rebindableIfName
      pure (R.EIf method cond' trueBranch' falseBranch')
    EMultiWayIf guardedRhss ->
      R.EMultiWayIf <$> mapM resolveGuardedRhs guardedRhss
    ELambdaPats pats body -> do
      (patScope, pats') <- bindPatterns pats
      body' <- extendBinders patScope (resolveExpr body)
      pure (R.ELambdaPats pats' body')
    ELambdaCase alts ->
      R.ELambdaCase <$> mapM resolveCaseAlt alts
    ELambdaCases alts ->
      R.ELambdaCases <$> mapM resolveLambdaCaseAlt alts
    EInfix {} ->
      resolveInfixExpr expr
    -- The parser only builds this for the view-pattern arrow, so it reaches
    -- the resolver only when a view pattern appears where a pattern cannot.
    EViewPat lhs rhs ->
      R.EViewPat <$> resolveExpr lhs <*> resolveExpr rhs
    ENegate inner ->
      do
        inner' <- resolveExpr inner
        (`R.ENegate` inner') <$> exprSyntaxTermName "negate"
    ESectionL inner op ->
      R.ESectionL <$> resolveExpr inner <*> resolveTermUseAtName op
    ESectionR op inner ->
      R.ESectionR <$> resolveTermUseAtName op <*> resolveExpr inner
    ELetDecls decls body -> do
      (binderAnnotations, localScope) <- allocateLocalDeclBinders decls
      decls' <- extendBinders localScope (resolveBoundDecls binderAnnotations Map.empty decls)
      body' <- extendBinders localScope (resolveExpr body)
      pure (R.ELetDecls decls' body')
    ECase scrutinee alts ->
      R.ECase <$> resolveExpr scrutinee <*> mapM resolveCaseAlt alts
    EArithSeq arithSeq -> do
      sequence' <- resolveArithSeq arithSeq
      -- Under OverloadedLists, GHC applies fromList to an arithmetic
      -- sequence. The sequence does not have a static length, thus it does
      -- not use fromListN.
      (`R.EArithSeq` sequence') <$> overloadedListsTermName "fromList"
    ERecordCon name fields wildcard -> do
      name' <- resolveTermUse name
      fields' <- resolveRecordFields fields
      ambient <- currentSpan
      let sp = knownSourceSpan (R.nameSourceSpan name') <|> ambient
      wildcardFields <- resolveRecordConWildcardFields sp name fields wildcard
      pure (R.ERecordCon name' (fields' <> wildcardFields) False)
    ERecordUpd record fields ->
      R.ERecordUpd <$> resolveExpr record <*> resolveRecordUpdateFields fields
    -- Record dot syntax applies the getField syntax term, as GHC does.
    -- The expression e.x is getField at the label "x", applied to e.
    -- A projection such as (.x.y) applies getField for each field in turn.
    EGetField record name -> do
      record' <- resolveExpr record
      method <- exprSyntaxTermName "getField"
      pure (R.EGetField method record' (fromParserName name))
    EGetFieldProjection fields -> do
      method <- exprSyntaxTermName "getField"
      pure (R.EGetFieldProjection method (map fromParserName fields))
    ETypeSig inner ty ->
      R.ETypeSig <$> resolveExpr inner <*> resolveType ty
    EParen inner ->
      R.EParen <$> resolveExpr inner
    EList items -> do
      items' <- mapM resolveExpr items
      syntax <- builtinSyntaxName ResolutionNamespaceTerm IdentifierList
      R.EList syntax <$> overloadedListsTermName "fromListN" <*> pure items'
    ETuple flavor items -> do
      items' <- mapM resolveMaybeExpr items
      syntax <- builtinSyntaxName ResolutionNamespaceTerm (IdentifierTuple flavor (length items))
      pure (R.ETuple syntax flavor items')
    EUnboxedSum alt arity inner ->
      R.EUnboxedSum alt arity <$> resolveExpr inner
    ETypeApp fun ty ->
      R.ETypeApp <$> resolveExpr fun <*> resolveType ty
    EApp fun arg ->
      R.EApp <$> resolveExpr fun <*> resolveExpr arg
    ETHSplice inner ->
      R.ETHSplice <$> withExpressionQuote False (resolveExpr inner)
    ETHTypedSplice inner ->
      R.ETHTypedSplice <$> withExpressionQuote False (resolveExpr inner)
    EPragma pragma inner ->
      R.EPragma pragma <$> resolveExpr inner
    EDo stmts DoMdo -> do
      stmts' <- resolveMdoStmts Nothing stmts
      pure (R.EDo stmts' DoMdo)
    EDo stmts DoPlain -> do
      (_, stmts') <- resolveDoStmts Nothing stmts
      applicative <- applicativeDo stmts stmts'
      pure (fromMaybe (R.EDo stmts' DoPlain) applicative)
    -- QualifiedDo: the block @M.do@ takes its methods from the module
    -- with the qualifier @M@.
    EDo stmts flavor@(DoQualifiedMdo qualifier) -> do
      stmts' <- resolveMdoStmts (Just qualifier) stmts
      pure (R.EDo stmts' flavor)
    EDo stmts flavor@(DoQualified qualifier) -> do
      (_, stmts') <- resolveDoStmts (Just qualifier) stmts
      pure (R.EDo stmts' flavor)
    -- A quasi-quote expression compiles to a runtime error. The quoter
    -- and the quoted text stay unresolved because nothing consumes them.
    EQuasiQuote {} -> pure (fromParserExpr expr)
    EListComp body stmts -> do
      info <- currentModuleInfo
      case traverse monadCompStmt stmts of
        Just monadStmts
          | MonadComprehensions `elem` moduleInfoExtensions info ->
              resolveMonadComprehension body monadStmts
        _ -> do
          (scope, stmts') <- resolveCompStmtsBinding stmts
          body' <- extendBinders scope (resolveExpr body)
          pure (R.EListComp body' stmts')
    -- Each branch of a parallel comprehension sees only the outer scope.
    -- The body sees the binders of all branches.
    EListCompParallel body branches -> do
      (bounds, branches') <- mapAndUnzipM resolveCompStmtsBinding branches
      body' <- extendBinders (foldr joinBinders noBinders bounds) (resolveExpr body)
      pure (R.EListCompParallel body' branches')
    -- With a change for the quotes of the module, 'expandQuote' puts a new
    -- expression in the place of each quote below.
    -- The body of an expression quote is code for a later stage, but its
    -- names have the scope of the quote. The change of a quote into an
    -- expression that builds its syntax tree reads their resolutions.
    ETHExpQuote inner ->
      expandQuote resolveExpr expr $ R.ETHExpQuote <$> withExpressionQuote True (resolveExpr inner)
    -- The names of a typed expression quote also have the scope of the
    -- quote, as the names of an untyped expression quote.
    ETHTypedQuote inner ->
      expandQuote resolveExpr expr $ R.ETHTypedQuote <$> withExpressionQuote True (resolveExpr inner)
    -- The names of a declaration quote with only the declarations of
    -- 'resolvedQuoteDecl' have the scope of the quote, as the names of an
    -- expression quote. The binders
    -- of the quote are local to the quote, as the binders of a let. The
    -- change of the quote reads the resolutions. The body of a different
    -- declaration quote stays unresolved. But each splice in the body is an expression at the
    -- level of the quote, and the type checker examines it.
    ETHDeclQuote decls
      | all resolvedQuoteDecl decls -> expandQuote resolveExpr expr $ do
          (binderAnnotations, localScope) <- allocateLocalDeclBinders decls
          typeScope <- allocateQuoteTypeBinders decls
          R.ETHDeclQuote <$> withExpressionQuote True (extendBinders localScope (extendScope typeScope $ resolveBoundDecls binderAnnotations Map.empty decls))
      | otherwise ->
          expandQuote resolveExpr expr $ R.ETHDeclQuote <$> mapM (convertDecl quoteSpliceHooks) decls
    -- The names of a type quote have the scope of the quote, as the names
    -- of an expression quote. The change of the quote reads them.
    ETHTypeQuote ty ->
      expandQuote resolveExpr expr $ R.ETHTypeQuote <$> resolveType ty
    -- The names of a pattern quote have the scope of the quote. The
    -- change of the quote reads them.
    ETHPatQuote pat ->
      expandQuote resolveExpr expr $ R.ETHPatQuote . snd <$> withExpressionQuote True (bindPattern pat)
    -- A name quote gives the name of a term or of a type. The change of
    -- the quote into a Template Haskell name reads the resolution.
    ETHNameQuote inner ->
      expandQuote resolveExpr expr $ R.ETHNameQuote <$> resolveExpr inner
    ETHTypeNameQuote ty ->
      expandQuote resolveExpr expr $ R.ETHTypeNameQuote <$> resolveType ty
    EProc pat command -> do
      methods <- procMethods command
      withProcCommand $ do
        (patScope, pat') <- bindPattern pat
        command' <- extendBinders patScope (resolveCmd command)
        pure (R.EProc (Just methods) pat' command')
    -- The operand of a static form must be closed. Thus a use of a local
    -- binder from outside the operand is an error. GHC also accepts a
    -- local binder with a closed definition and a closed type. The
    -- resolver does not, because a closed type is a fact of the type
    -- checker.
    EStatic inner -> do
      inner' <- withStaticOperand (resolveExpr inner)
      (`R.EStatic` inner') <$> exprSyntaxTermName "staticForm"

-- | Whether the resolver resolves a declaration of a declaration quote.
-- An implicit-parameter binding is not in the list, because a declaration
-- group with it must not have other bindings. A pragma is only in the list
-- when the resolver ignores it or reads it as a COMPLETE pragma.
resolvedQuoteDecl :: Decl -> Bool
resolvedQuoteDecl decl =
  case snd (peelDeclSpan decl) of
    DeclValue {} -> True
    DeclTypeSig {} -> True
    DeclStandaloneKindSig {} -> True
    DeclInstance {} -> True
    DeclStandaloneDeriving {} -> True
    DeclData {} -> True
    DeclNewtype {} -> True
    DeclDataFamilyDecl {} -> True
    DeclDataFamilyInst {} -> True
    DeclTypeFamilyInst {} -> True
    DeclClass {} -> True
    DeclFixity {} -> True
    DeclTypeSyn {} -> True
    DeclTypeFamilyDecl {} -> True
    DeclTypeData {} -> True
    DeclRoleAnnotation {} -> True
    DeclDefault {} -> True
    DeclPatSyn {} -> True
    DeclPatSynSig {} -> True
    DeclForeign {} -> True
    DeclRules {} -> True
    DeclPragma pragma ->
      isJust (completePragmaNames (pragmaType pragma)) || ignoredPragma (pragmaType pragma)
    _ -> False

-- | The local binders of the data declarations, the newtype declarations,
-- the type data declarations, the type synonyms, the type families, the
-- data families, the data instances, the pattern synonyms, and the classes
-- of a declaration quote: each type, each constructor, each record field,
-- each pattern synonym, and each method.
-- A data instance in an instance also gives local binders. The fixities
-- that a class gives its methods are also in the scope.
-- The declarations of the quote can use them.
allocateQuoteTypeBinders :: [Decl] -> ResolveM Scope
allocateQuoteTypeBinders decls = do
  fieldScope <- currentScope
  foldM (add fieldScope) emptyScope decls
  where
    add fieldScope scope decl =
      case snd (peelDeclSpan decl) of
        inner@DeclData {} -> binders fieldScope scope inner
        inner@DeclNewtype {} -> binders fieldScope scope inner
        inner@DeclDataFamilyDecl {} -> binders fieldScope scope inner
        inner@DeclDataFamilyInst {} -> binders fieldScope scope inner
        inner@DeclClass {} -> binders fieldScope scope inner
        inner@DeclTypeData {} -> binders fieldScope scope inner
        inner@DeclTypeSyn {} -> binders fieldScope scope inner
        inner@DeclTypeFamilyDecl {} -> binders fieldScope scope inner
        inner@DeclPatSyn {} -> binders fieldScope scope inner
        DeclInstance instanceDecl ->
          foldM (binders fieldScope) scope (concatMap itemDataInstances (instanceDeclItems instanceDecl))
        _ -> pure scope
    itemDataInstances item =
      case item of
        InstanceItemSourceSpan _ inner -> itemDataInstances inner
        InstanceItemDataFamilyInst familyInst -> [DeclDataFamilyInst familyInst]
        _ -> []
    binders fieldScope scope decl = do
      let declared = declExportedNames fieldScope decl
      scope' <- foldM (\acc name -> (\entity -> insertTerm (unqualifiedNameOccurrence name) entity acc) <$> freshLocal) scope (declaredTerms declared)
      scope'' <- foldM (\acc name -> (\entity -> insertType (unqualifiedNameOccurrence name) entity acc) <$> freshLocal) scope' (declaredTypes declared)
      pure
        scope''
          { scopeConstructors = declaredConstructors declared `Map.union` scopeConstructors scope'',
            scopeRecordFields = declaredRecordFields declared `Map.union` scopeRecordFields scope'',
            scopeFixities = declaredFixities declared `Map.union` scopeFixities scope'',
            scopeTypeFixities = declaredFixities declared `Map.union` scopeTypeFixities scope''
          }

-- | Resolve the splices in the unresolved body of a quote.
--
-- The copy does not go into a nested quote, because the splices of a
-- nested quote are at a different level.
quoteSpliceHooks :: SpliceHooks ResolveM
quoteSpliceHooks =
  SpliceHooks
    { hookExprSplice = resolveExpr,
      hookTypeSplice = resolveExpr,
      hookPatternSplice = resolveExpr,
      hookDeclSplice = resolveExpr
    }

-- | An overloaded integer literal applies fromInteger to an Integer.
--
-- The literal also gets the Integer type, when the built-in scope has it.
overloadedIntegerSyntax :: ResolveM R.LiteralSyntax
overloadedIntegerSyntax = do
  at <- exprMatchSpan
  R.LiteralSyntaxOverloaded <$> integerTypeName at <*> syntaxTermName at "fromInteger"

-- | An overloaded fractional literal applies fromRational to a Rational.
--
-- The type of the Rational comes from the type of the method, so the
-- literal gets only the fromRational term.
overloadedFractionalSyntax :: ResolveM R.LiteralSyntax
overloadedFractionalSyntax = R.LiteralSyntaxOverloaded Nothing <$> exprSyntaxTermName "fromRational"

-- | The primitive type of a literal, if it has one. Else the literal is
-- overloaded.
primitiveOrOverloaded :: Maybe Text -> ResolveM R.LiteralSyntax -> ResolveM R.LiteralSyntax
primitiveOrOverloaded typeName overloaded =
  maybe overloaded (fmap R.LiteralSyntaxPrimitive . primitiveTypeName) typeName

-- | The integer value of a fractional literal under NumDecimals.
--
-- GHC's renamer changes a fractional literal with an integral value, such
-- as @1e12@, into an integer literal. The literal then has the type
-- @Num a => a@. The result is 'Nothing' without the extension or for a
-- value that is not integral.
numDecimalsIntegralValue :: FloatValue -> ResolveM (Maybe Integer)
numDecimalsIntegralValue value = do
  info <- currentModuleInfo
  let rational = floatValueToRational value
  pure $
    if NumDecimals `elem` moduleInfoExtensions info && denominator rational == 1
      then Just (numerator rational)
      else Nothing

-- | The value of a fractional literal with the given source text. The later
-- phases compute the exact number, and its size increases with the
-- exponent. Thus, a very large exponent is an error here, and the literal
-- becomes zero.
limitedFloatValue :: FloatValue -> Text -> ResolveM FloatValue
limitedFloatValue value text =
  direct $ \() -> case value of
    FloatValue _ expo base | abs expo > maxFloatExponent -> do
      sp <- currentSpan
      _ <- resolveFailure sp (IdentifierNamed text) ResolutionNamespaceTerm "the exponent of the literal is too large"
      pure (FloatValue 0 0 base)
    _ -> pure value
  where
    maxFloatExponent = 100000

-- | A fractional literal in a pattern with the limit of
-- 'limitedFloatValue' and the NumDecimals change of
-- 'numDecimalsIntegralValue'. The annotations of the literal stay.
numDecimalsLiteral :: Literal -> ResolveM Literal
numDecimalsLiteral lit =
  case lit of
    LitSourceSpan ann inner -> LitSourceSpan ann <$> numDecimalsLiteral inner
    LitFloat source TFractional text -> do
      value <- limitedFloatValue source text
      maybe (LitFloat value TFractional text) (\integer -> LitInt integer TInteger text) <$> numDecimalsIntegralValue value
    LitFloat source floatType text -> (\value -> LitFloat value floatType text) <$> limitedFloatValue source text
    _ -> pure lit

-- | OverloadedStrings applies fromString to a String literal.
--
-- The argument type comes from the type of the method, so the literal gets
-- only the fromString term. Without the extension a string literal keeps
-- its [Char] type and gets no name.
overloadedStringConversion :: ResolveM (Maybe R.Name)
overloadedStringConversion = do
  info <- currentModuleInfo
  if moduleInfoOverloadedStrings info
    then Just <$> exprSyntaxTermName "fromString"
    else pure Nothing

-- | The resolution of the Integer type in the built-in scope.
--
-- The result is 'Nothing' when the built-in scope does not have Integer.
-- A module without Integer then gives the literal only the fromInteger term.
integerTypeAnnotation :: Maybe SourceSpan -> ResolveM (Maybe ResolutionResult)
integerTypeAnnotation sp = do
  info <- currentModuleInfo
  case builtinIntegerType (moduleInfoBuiltins info) of
    NotFound _ -> pure Nothing
    resolved -> Just <$> resolution sp (IdentifierNamed "Integer") ResolutionNamespaceType resolved

-- | The name of a syntax term that the desugaring of an expression or a
-- statement applies.
--
-- The term comes from the built-in scope.
-- RebindableSyntax takes the term from the lexical scope instead.
exprSyntaxTermName :: Text -> ResolveM R.Name
exprSyntaxTermName name = do
  at <- exprMatchSpan
  syntaxTermName at name

-- | The spans of a syntax name of an expression: the current span for the
-- resolution and for the name.
exprMatchSpan :: ResolveM MatchSpan
exprMatchSpan = do
  sp <- currentSpan
  pure (MatchSpan sp sp)

-- | A syntax term that only OverloadedLists applies.
overloadedListsTermName :: Text -> ResolveM (Maybe R.Name)
overloadedListsTermName name = do
  info <- currentModuleInfo
  if moduleInfoOverloadedLists info
    then Just <$> exprSyntaxTermName name
    else pure Nothing

-- | The name of built-in list or tuple syntax.
builtinSyntaxName :: ResolutionNamespace -> Identifier -> ResolveM R.Name
builtinSyntaxName namespace identifier = do
  at <- exprMatchSpan
  matchName at NameConSym (displayIdentifier identifier)
    <$> resolution (matchResolutionSpan at) identifier namespace (Found EntitySyntax)

-- | The name of the type of a primitive literal.
primitiveTypeName :: Text -> ResolveM R.Name
primitiveTypeName name = do
  at <- exprMatchSpan
  matchName at NameConId name <$> primitiveLiteralTypeAnnotation (matchResolutionSpan at) name

-- | The resolution that names the type of a primitive literal.
primitiveLiteralTypeAnnotation :: Maybe SourceSpan -> Text -> ResolveM ResolutionResult
primitiveLiteralTypeAnnotation sp name = do
  info <- currentModuleInfo
  resolution sp (IdentifierNamed name) ResolutionNamespaceType (builtinType name (moduleInfoBuiltins info))

-- | RebindableSyntax gives an if expression the in-scope ifThenElse.
-- An ordinary if expression uses the built-in Bool and gets no name.
rebindableIfName :: ResolveM (Maybe R.Name)
rebindableIfName = do
  info <- currentModuleInfo
  if moduleInfoRebindableSyntax info
    then Just <$> exprSyntaxTermName "ifThenElse"
    else pure Nothing

-- | Resolve a literal pattern, or a negated literal pattern.
--
-- An overloaded integer pattern gets the syntax terms that compare it.
-- A string pattern gets them only under OverloadedStrings.
-- A primitive literal pattern gets the resolution of its primitive type.
resolvePatternLiteral :: Bool -> Literal -> ResolveM R.Pattern
resolvePatternLiteral negated sourceLit = do
  lit <- numDecimalsLiteral sourceLit
  patternSpan <- currentSpan
  let sp = literalSpan lit <|> patternSpan
      at = MatchSpan sp (patternSpan <|> sp)
  match <-
    case primitiveLiteralTypeName lit of
      Just typeName ->
        R.LiteralMatchPrimitive . matchName at NameConId typeName <$> primitiveLiteralTypeAnnotation sp typeName
      Nothing ->
        case peelLiteralSourceSpan lit of
          LitInt _ TInteger _ -> do
            integerType <- integerTypeName at
            overloaded at integerType "fromInteger"
          LitFloat _ TFractional _ -> overloaded at Nothing "fromRational"
          LitString _ _ -> do
            info <- currentModuleInfo
            if moduleInfoOverloadedStrings info
              then overloaded at Nothing "fromString"
              else pure R.LiteralMatchFixed
          _ -> pure R.LiteralMatchFixed
  pure ((if negated then R.PNegLit else R.PLit) match lit)
  where
    -- A negated literal pattern also negates the converted literal.
    overloaded at literalType conversion = do
      conversion' <- syntaxTermName at conversion
      negation <- if negated then Just <$> syntaxTermName at "negate" else pure Nothing
      equality <- syntaxTermName at "=="
      pure (R.LiteralMatchOverloaded (R.OverloadedLiteralMatch literalType conversion' negation equality))

-- | Resolve an n+k pattern with the names that its match uses.
--
-- The Haskell 98 Report gives the match of @n+k@ against @v@ as the test
-- @v >= fromInteger k@, and then @n@ binds to @v - fromInteger k@.
resolveNPlusKPattern :: R.UnqualifiedName -> Literal -> ResolveM R.Pattern
resolveNPlusKPattern name sourceLit = do
  lit <- numDecimalsLiteral sourceLit
  patternSpan <- currentSpan
  let sp = literalSpan lit <|> patternSpan
      at = MatchSpan sp (patternSpan <|> sp)
  match <-
    R.NPlusKMatch
      <$> integerTypeName at
      <*> syntaxTermName at "fromInteger"
      <*> syntaxTermName at ">="
      <*> syntaxTermName at "-"
  pure (R.PNPlusK match name lit)

-- | The spans of a syntax name that a pattern or an expression uses.
data MatchSpan = MatchSpan
  { -- | The span of the resolution: the literal, if it has a span.
    matchResolutionSpan :: Maybe SourceSpan,
    -- | The span of the name: the whole pattern or expression, which uses
    -- the name.
    matchNameSpan :: Maybe SourceSpan
  }

-- | The name of a syntax term that a pattern or an expression uses.
syntaxTermName :: MatchSpan -> Text -> ResolveM R.Name
syntaxTermName at name =
  matchName at kind name <$> syntaxTermAnnotation (matchResolutionSpan at) name
  where
    kind = if T.any isAlpha name then NameVarId else NameVarSym

-- | The name of the built-in Integer type, when the built-in scope has it.
integerTypeName :: MatchSpan -> ResolveM (Maybe R.Name)
integerTypeName at = fmap (matchName at NameConId "Integer") <$> integerTypeAnnotation (matchResolutionSpan at)

-- | A name that the resolver adds to a pattern or an expression for its
-- desugaring.
matchName :: MatchSpan -> NameType -> Text -> ResolutionResult -> R.Name
matchName at kind name result =
  R.Name Nothing kind name (fromMaybe noSourceSpan (matchNameSpan at)) Nothing (Just result)

-- | The innermost source span a literal's annotations carry.
literalSpan :: Literal -> Maybe SourceSpan
literalSpan = go Nothing
  where
    go ambient (LitSourceSpan ann inner) = go (pushSourceSpan ambient ann) inner
    go ambient _ = ambient

syntaxTermAnnotation :: Maybe SourceSpan -> Text -> ResolveM ResolutionResult
syntaxTermAnnotation sp name = do
  resolved <- resolveSyntaxTerm name
  resolution sp (IdentifierNamed name) ResolutionNamespaceTerm resolved

resolveSyntaxTerm :: Text -> ResolveM Resolution
resolveSyntaxTerm name = do
  scope <- currentScope
  info <- currentModuleInfo
  pure $
    if moduleInfoRebindableSyntax info
      then rebindableSyntaxTerm info scope name
      else builtinSyntaxTerm info name

builtinSyntaxTerm :: ModuleInfo -> Text -> Resolution
builtinSyntaxTerm info name =
  fromMaybe
    (NotFound "unknown built-in syntax term")
    (Map.lookup name (builtinSyntaxTerms (moduleInfoBuiltins info)))

rebindableSyntaxTerm :: ModuleInfo -> Scope -> Text -> Resolution
rebindableSyntaxTerm info scope name =
  case lookupTerm name scope of
    Found (EntityGlobal global)
      | globalNameModule global == "Prelude",
        not (moduleInfoExplicitPreludeImport info) ->
          NotFound "unbound"
    resolved -> resolved

resolveMaybeExpr :: Maybe Expr -> ResolveM (Maybe R.Expr)
resolveMaybeExpr expr = direct (\() -> traverse resolveExpr expr)

-- | Resolve the statements of a comprehension in the current scope. The
-- result scope has only the binders of the statements, and a later binder
-- shadows an earlier binder with the same name.
resolveCompStmtsBinding :: [CompStmt] -> ResolveM (Binders, [R.CompStmt])
resolveCompStmtsBinding = resolveInOrder (const resolveCompStmt)

-- | Resolve one statement of a comprehension. The result scope has only
-- the binders of the statement.
resolveCompStmt :: CompStmt -> ResolveM (Binders, R.CompStmt)
resolveCompStmt stmt =
  direct $ \() -> case stmt of
    CompSourceSpan ann inner -> do
      (bound, inner') <- withPushedSpan ann (resolveCompStmt inner)
      pure (bound, R.CompSourceSpan ann inner')
    CompGen pat src -> do
      src' <- resolveExpr src
      (patScope, pat') <- bindPattern pat
      pure (patScope, R.CompGen pat' src')
    CompGuard guard -> do
      guard' <- resolveExpr guard
      pure (noBinders, R.CompGuard guard')
    CompLetDecls decls -> do
      (binderAnnotations, localScope) <- allocateLocalDeclBinders decls
      decls' <- extendBinders localScope (resolveBoundDecls binderAnnotations Map.empty decls)
      pure (localScope, R.CompLetDecls decls')
    CompThen expr -> do
      expr' <- resolveExpr expr
      pure (noBinders, R.CompThen expr')
    CompThenBy f byExpr -> do
      f' <- resolveExpr f
      byExpr' <- resolveExpr byExpr
      pure (noBinders, R.CompThenBy f' byExpr')
    CompGroupUsing expr -> do
      expr' <- resolveExpr expr
      pure (noBinders, R.CompGroupUsing expr')
    CompGroupByUsing byExpr usingExpr -> do
      byExpr' <- resolveExpr byExpr
      usingExpr' <- resolveExpr usingExpr
      pure (noBinders, R.CompGroupByUsing byExpr' usingExpr')

-- | A comprehension statement in a monadic form. A TransformListComp
-- statement has no such form.
data MonadCompStmt
  = MonadCompAnn SourceSpan MonadCompStmt
  | MonadCompDo (DoStmt Expr)
  | MonadCompGuard Expr

monadCompStmt :: CompStmt -> Maybe MonadCompStmt
monadCompStmt stmt =
  case stmt of
    CompSourceSpan ann inner -> MonadCompAnn ann <$> monadCompStmt inner
    CompGen pat src -> Just (MonadCompDo (DoBind pat src))
    CompLetDecls decls -> Just (MonadCompDo (DoLetDecls decls))
    CompGuard condition -> Just (MonadCompGuard condition)
    _ -> Nothing

-- | Under MonadComprehensions, a comprehension @[e | quals]@ is a do block
-- in each monad, as in GHC:
--
-- > do { quals'; return e }
--
-- A generator becomes a bind, a let stays a let, and a guard @g@ becomes
-- the statement @guard g@. The do block then gets the usual monad methods.
resolveMonadComprehension :: Expr -> [MonadCompStmt] -> ResolveM R.Expr
resolveMonadComprehension body stmts = do
  (scope, stmts') <- resolveInOrder (const resolveMonadCompStmt) stmts
  extendBinders scope $ do
    body' <- resolveExpr body
    returnVar <- monadCompSyntaxVar "return"
    pure (R.EDo (stmts' <> [R.DoExpr Nothing (R.EApp returnVar body')]) DoPlain)

resolveMonadCompStmt :: MonadCompStmt -> ResolveM (Binders, R.DoStmt R.Expr)
resolveMonadCompStmt stmt =
  case stmt of
    MonadCompAnn ann inner -> do
      (scope', inner') <- withPushedSpan ann (resolveMonadCompStmt inner)
      pure (scope', R.DoSourceSpan ann inner')
    MonadCompDo doStmt -> resolveDoStmt Nothing False doStmt
    MonadCompGuard condition -> do
      condition' <- resolveExpr condition
      guardVar <- monadCompSyntaxVar "guard"
      method <- doMethodName Nothing False ">>"
      pure (noBinders, R.DoExpr method (R.EApp guardVar condition'))

-- | A variable that names a syntax term of a monad comprehension.
monadCompSyntaxVar :: Text -> ResolveM R.Expr
monadCompSyntaxVar name = do
  sp <- currentSpan
  ann <- syntaxTermAnnotation sp name
  pure (R.EVar ((R.mkName Nothing NameVarId name) {R.nameResolution = Just ann}))

resolveCaseAlt :: CaseAlt Expr -> ResolveM (R.CaseAlt R.Expr)
resolveCaseAlt alt = direct (\() -> resolveCaseAltWith resolveExpr alt)

resolveCaseAltWith :: (Walkable resolved) => (body -> ResolveM resolved) -> CaseAlt body -> ResolveM (R.CaseAlt resolved)
resolveCaseAltWith resolveBody alt =
  withEffectiveSpan (knownSourceSpan (caseAltSourceSpan alt)) $ do
    (patScope, pat') <- bindPattern (caseAltPattern alt)
    rhs' <- extendBinders patScope (resolveRhsWith resolveBody (caseAltRhs alt))
    pure (R.CaseAlt (caseAltSourceSpan alt) pat' rhs')

resolveLambdaCaseAlt :: LambdaCaseAlt -> ResolveM R.LambdaCaseAlt
resolveLambdaCaseAlt alt =
  direct $ \() -> withEffectiveSpan (knownSourceSpan (lambdaCaseAltSourceSpan alt)) $ do
    (patScope, pats') <- bindPatterns (lambdaCaseAltPats alt)
    rhs' <- extendBinders patScope (resolveRhs (lambdaCaseAltRhs alt))
    pure (R.LambdaCaseAlt (lambdaCaseAltSourceSpan alt) pats' rhs')

resolveRecordFields :: [RecordField Expr] -> ResolveM [R.RecordField R.Expr]
resolveRecordFields =
  mapM
    ( \field -> do
        value' <- resolveExpr (recordFieldPunValue field)
        pure (R.RecordField (fromParserName (recordFieldName field)) value' (recordFieldPun field))
    )

-- | The value of a record field. A pun @{ M.x }@ uses the variable @x@, as
-- in GHC. The qualifier selects only the field.
recordFieldPunValue :: RecordField Expr -> Expr
recordFieldPunValue field
  | recordFieldPun field = unqualify (recordFieldValue field)
  | otherwise = recordFieldValue field
  where
    unqualify expr =
      case expr of
        ESourceSpan annotation inner -> ESourceSpan annotation (unqualify inner)
        EVar name -> EVar name {nameQualifier = Nothing}
        _ -> expr

-- | A record update names the field selectors that it writes, and the
-- selector must be in scope. The resolution of each label tells the type
-- checker which data type the update rebuilds. Two data types can declare a
-- field with the same name, and then only the resolution separates them.
-- A field that a module declares with NoFieldSelectors is not a term, so
-- its label is looked up as a field first.
--
-- Two data types can declare fields with the same label, and each type
-- can declare its fields with NoFieldSelectors. Then a label alone does
-- not select a field. The update selects the fields of the one data type
-- that has a field for each label of the update, as GHC does.
resolveRecordUpdateFields :: [RecordField Expr] -> ResolveM [R.RecordField R.Expr]
resolveRecordUpdateFields fields = do
  scope <- currentScope
  let candidates = map (fieldOnlyCandidates scope . recordFieldName) fields
      ownerSets = [map fieldOwner items | items <- candidates, not (null items)]
      commonOwners =
        case ownerSets of
          [] -> []
          first : rest -> List.nub [owner | owner <- first, all (owner `elem`) rest]
  mapM
    ( \(field, items) -> do
        let selected =
              case commonOwners of
                [owner] -> [entity | item@(_, entity) <- items, fieldOwner item == owner]
                _ -> []
        name' <- case selected of
          entity : _ -> resolveFieldEntityAtName (recordFieldName field) entity
          [] -> resolveFieldLabelAtName (recordFieldName field)
        value' <- resolveExpr (recordFieldPunValue field)
        pure (R.RecordField name' value' (recordFieldPun field))
    )
    (zip fields candidates)
  where
    -- The data type that owns a field: the module that declares the field
    -- and the first constructor of the declaration.
    fieldOwner (constructor, entity) =
      case entity of
        EntityGlobal global -> (Just (globalNamePackage global, globalNameModule global), constructor)
        _ -> (Nothing, constructor)

-- | A record wildcard in a construction fills each remaining field with the
-- variable that has the field name. The construction lists these fields as
-- puns, so a later phase sees an ordinary record construction.
resolveRecordConWildcardFields :: Maybe SourceSpan -> Name -> [RecordField Expr] -> Bool -> ResolveM [R.RecordField R.Expr]
resolveRecordConWildcardFields sp conName fields wildcard = do
  scope <- currentScope
  mapM fieldPun (recordWildcardFieldNames scope conName fields wildcard)
  where
    fieldPun fieldName = do
      value <- resolveTermUse (Name Nothing NameVarId fieldName (fromMaybe noSourceSpan sp))
      pure
        R.RecordField
          { R.recordFieldName = R.mkName Nothing NameVarId fieldName,
            R.recordFieldValue = R.EVar value,
            R.recordFieldPun = True
          }

resolveDoStmts :: DoQualifier -> [DoStmt Expr] -> ResolveM (Binders, [R.DoStmt R.Expr])
resolveDoStmts qualifier = resolveInOrder (resolveDoStmt qualifier)

-- | Resolve one statement of a do block. The result scope has only the
-- binders of the statement.
resolveDoStmt :: DoQualifier -> Bool -> DoStmt Expr -> ResolveM (Binders, R.DoStmt R.Expr)
resolveDoStmt qualifier isLast stmt =
  case stmt of
    DoSourceSpan ann inner -> do
      (scope', inner') <- withPushedSpan ann (resolveDoStmt qualifier isLast inner)
      pure (scope', R.DoSourceSpan ann inner')
    DoExpr body -> do
      body' <- resolveExpr body
      method <- doMethodName qualifier isLast ">>"
      pure (noBinders, R.DoExpr method body')
    DoBind pat body -> do
      body' <- resolveExpr body
      (patScope, pat') <- bindPattern pat
      methods <- doBindMethods qualifier isLast pat'
      pure (patScope, R.DoBind methods pat' body')
    DoLetDecls decls -> do
      (binderAnnotations, localScope) <- allocateLocalDeclBinders decls
      decls' <- extendBinders localScope (resolveBoundDecls binderAnnotations Map.empty decls)
      pure (localScope, R.DoLetDecls decls')
    DoRecStmt stmts -> do
      (targets, recScope) <- allocateDoStmtBinders stmts
      stmts' <- extendBinders recScope (mapM (resolveRecGroupStmt qualifier targets) stmts)
      methods <- doRecMethods qualifier
      pure (recScope, R.DoRecStmt (Just methods) stmts')

-- | Rewrite a resolved do block with the Applicative methods when
-- ApplicativeDo is on. GHC does this rewrite in its renamer.
--
-- The rewrite applies only when the block has this form:
--
-- > do { p1 <- e1; ...; pn <- en; return e }
--
-- An expression statement is a bind with a wildcard pattern. Each pattern
-- is a variable, a wildcard, or a lazy pattern. No action uses a variable
-- that an earlier statement binds. The last statement applies @return@ or
-- @pure@, directly or with @$@. Then the block is
--
-- > fmap (\p1 ... pn -> e) e1 <*> ... <*> en
--
-- and it needs only a Functor or an Applicative instance. A block of a
-- different form stays a monadic do block.
--
-- The block can also have let statements between the binds. A let
-- statement must not use a variable that an earlier pattern binds. As in
-- GHC, the let statements then go around the applicative expression.
--
-- GHC also splits a block with dependencies into independent segments.
-- This rewrite does not do that.
--
-- The first list has the source statements, and the second list has the
-- resolved statements.
applicativeDo :: [DoStmt Expr] -> [R.DoStmt R.Expr] -> ResolveM (Maybe R.Expr)
applicativeDo sourceStmts stmts = do
  info <- currentModuleInfo
  fieldScope <- currentScope
  let extensions = moduleInfoExtensions info
      binderNames = concatMap (doStmtBinderKeys fieldScope) sourceStmts
  if ApplicativeDo `notElem` extensions
    || RebindableSyntax `elem` extensions
    || length binderNames /= Set.size (Set.fromList binderNames)
    then pure Nothing
    else case List.unsnoc (map R.peelDoStmtSourceSpan stmts) of
      Just (args, R.DoExpr _ final)
        | Just parts <- traverse applicativeArg args,
          (lets, actions@(_ : _)) <- partitionEithers parts,
          independentActions actions,
          independentLets parts,
          Just result <- returnedExpr info final ->
            Just . flip (foldr R.ELetDecls) lets <$> applicativeExpr actions result
      _ -> pure Nothing
  where
    applicativeArg stmt =
      case stmt of
        R.DoBind _ pat action | lazyPattern pat -> Just (Right (pat, action))
        R.DoExpr _ action -> Just (Right (R.PWildcard, action))
        R.DoLetDecls decls -> Just (Left decls)
        _ -> Nothing
    lazyPattern pat =
      case R.peelPatternSourceSpan pat of
        R.PParen inner -> lazyPattern inner
        R.PVar {} -> True
        R.PWildcard -> True
        R.PIrrefutable {} -> True
        _ -> False

-- | Whether no let statement uses a variable that an earlier pattern binds.
-- As in GHC, such let statements move to the start of the block. Thus they
-- go around the applicative expression, and each action and the result can
-- use their variables.
independentLets :: [Either [R.Decl] (R.Pattern, R.Expr)] -> Bool
independentLets = go Set.empty
  where
    go _ [] = True
    go bound (Left decls : rest) =
      Set.disjoint (localEntities decls) bound && go bound rest
    go bound (Right (pat, _) : rest) =
      go (Set.union bound (localEntities pat)) rest

-- | Whether no action or pattern uses a variable that an earlier pattern
-- binds.
independentActions :: [(R.Pattern, R.Expr)] -> Bool
independentActions = go Set.empty
  where
    go _ [] = True
    go bound ((pat, action) : rest) =
      let patLocals = localEntities pat
          uses = Set.union (localEntities action) patLocals
       in Set.disjoint uses bound && go (Set.union bound patLocals) rest

-- | The local entities that the resolutions of a resolved node name.
localEntities :: (Walkable a) => a -> Set.Set Entity
localEntities = Set.fromList . collectResolutions localEntity
  where
    localEntity result =
      case result of
        ResolutionOk Resolved {resolutionTarget = target@EntityLocal {}} -> Just target
        _ -> Nothing

-- | The argument of the last statement of an applicative do block. The
-- statement must be @return e@, @pure e@, @return $ e@, or @pure $ e@.
returnedExpr :: ModuleInfo -> R.Expr -> Maybe R.Expr
returnedExpr info expr =
  case peelExpr expr of
    R.EApp fun arg | isReturn fun -> Just arg
    R.EInfix fun op arg | isDollar op && isReturn fun -> Just arg
    _ -> Nothing
  where
    peelExpr e =
      case e of
        R.ESourceSpan _ inner -> peelExpr inner
        R.EParen inner -> peelExpr inner
        _ -> e
    builtinTarget name =
      case builtinTerm name (moduleInfoBuiltins info) of
        Found entity -> Just entity
        NotFound _ -> Nothing
    isReturn fun =
      case peelExpr fun of
        R.EVar name ->
          case resolvedNameTarget name of
            Just target -> Just target `elem` map builtinTarget ["return", "pure"]
            Nothing -> False
        _ -> False
    isDollar op =
      case resolvedNameTarget op of
        Just (EntityGlobal global) ->
          globalNameText global == "$" && globalNameModule global `elem` ["GHC.Base", "GHC.Internal.Base"]
        _ -> False

-- | Build @fmap (\p1 ... pn -> e) e1 <*> ... <*> en@.
applicativeExpr :: [(R.Pattern, R.Expr)] -> R.Expr -> ResolveM R.Expr
applicativeExpr actions result = do
  sp <- currentSpan
  fmapVar <- syntaxTermVar sp NameVarId "fmap"
  apVar <- syntaxTermVar sp NameVarSym "<*>"
  let lambda = R.EParen (R.ELambdaPats (map fst actions) result)
  case map snd actions of
    first : rest ->
      pure (foldl (R.EApp . R.EApp apVar) (R.EApp (R.EApp fmapVar lambda) first) rest)
    [] -> pure result
  where
    syntaxTermVar sp kind name = do
      ann <- syntaxTermAnnotation sp name
      pure (R.EVar ((R.mkName Nothing kind name) {R.nameResolution = Just ann}))

-- | Under OverloadedLists, a list pattern @[p1, ..., pn]@ matches through
-- @toList@, as in GHC. The resolver only records the syntax terms: @toList@
-- for a match, and @fromListN@ for the expression of a bidirectional
-- pattern synonym. The type checker and the desugarer do the conversion.
overloadedListPattern :: [R.Pattern] -> ResolveM R.Pattern
overloadedListPattern items = do
  info <- currentModuleInfo
  if moduleInfoOverloadedLists info
    then do
      sp <- currentSpan
      let at = MatchSpan sp sp
      match <- R.ListMatch <$> syntaxTermName at "toList" <*> syntaxTermName at "fromListN"
      pure (R.PList (Just match) items)
    else pure (R.PList Nothing items)

-- | Resolve the statements of an @mdo@ block.
--
-- Each variable that a statement binds is in scope in all statements of the
-- block, as in GHC. The statements before the last one then go into
-- segments. A segment is a minimal group of statements that some statement
-- uses before the group binds it. Each segment becomes a @rec@ statement, and
-- the other statements stay as ordinary statements. Thus the type checker
-- and the desugarer see only @rec@ statements, and an @mdo@ block without a
-- recursive use does not need a 'MonadFix' instance.
resolveMdoStmts :: DoQualifier -> [DoStmt Expr] -> ResolveM [R.DoStmt R.Expr]
resolveMdoStmts qualifier stmts =
  direct $ \() -> case List.unsnoc stmts of
    Nothing -> pure []
    Just (body, final) -> do
      (targets, recScope) <- allocateDoStmtBinders body
      fieldScope <- currentScope
      extendBinders recScope $ do
        body' <- mapM (resolveRecGroupStmt qualifier targets) body
        (_, final') <- resolveDoStmt qualifier True final
        segmented <- segmentMdoStmts qualifier fieldScope targets (fst (doStmtUses final')) (zip body body')
        pure (segmented <> [final'])

-- | Put each recursive segment of the resolved statements of an @mdo@ block
-- into a @rec@ statement. Each pair has the source statement and the
-- resolved statement. The set has the local variables that the last
-- statement of the block uses. Each @rec@ statement gets its
-- 'RecKnotVariables'.
segmentMdoStmts :: DoQualifier -> Scope -> Map.Map Text Entity -> Set.Set Entity -> [(DoStmt Expr, R.DoStmt R.Expr)] -> ResolveM [R.DoStmt R.Expr]
segmentMdoStmts qualifier fieldScope targets finalUses stmts = go indexed
  where
    indexed = zip [0 :: Int ..] (map snd stmts)
    stmtUses = Map.fromList [(index, doStmtUses stmt) | (index, stmt) <- indexed]
    usesOf index = maybe Set.empty fst (Map.lookup index stmtUses)
    -- The knot of the segment from the first index to the last index. It
    -- has each variable of the segment that a statement uses before the
    -- segment binds it, and each variable that a later statement uses.
    knotVariables first end =
      let segmentIndices = [first .. end]
          laterUses = Set.unions (finalUses : map usesOf [end + 1 .. length stmts - 1])
          earlyUse entity definer =
            or
              [ Set.member entity used && (index < definer || (selfUse && index == definer))
              | index <- segmentIndices,
                Just (used, selfUse) <- [Map.lookup index stmtUses]
              ]
       in Set.fromList
            [ entity
            | index <- segmentIndices,
              entity <- definitions !! index,
              Set.member entity laterUses || earlyUse entity index
            ]
    definitions =
      [ mapMaybe (`Map.lookup` targets) (doStmtBinderKeys fieldScope source)
      | (source, _) <- stmts
      ]
    definingIndex =
      Map.fromList [(entity, index) | (index, entities) <- zip [0 ..] definitions, entity <- entities]
    -- The last statement that the statement at an index uses before it binds
    -- the variable. A bind statement can use its own variables, but a let
    -- statement that uses its own variables is an ordinary recursive let.
    reach :: Int -> R.DoStmt R.Expr -> Maybe Int
    reach index stmt =
      let (uses, selfUse) = doStmtUses stmt
          laterUses =
            [ definer
            | entity <- Set.toList uses,
              Just definer <- [Map.lookup entity definingIndex],
              definer > index || (selfUse && definer == index)
            ]
       in if null laterUses then Nothing else Just (maximum laterUses)
    reaches = Map.fromList [(index, reach index stmt) | (index, stmt) <- indexed]
    reachOf index = Map.findWithDefault Nothing index reaches
    go [] = pure []
    go remaining@((index, stmt) : rest) =
      case reachOf index of
        Nothing -> (stmt :) <$> go rest
        Just firstEnd -> do
          let end = extend index firstEnd
              (segment, after) = splitAt (end - index + 1) remaining
              knot = RecKnotVariables (knotVariables index end)
          methods <- doRecMethods qualifier
          let recStmt = R.DoRecKnot knot (R.DoRecStmt (Just methods) (map snd segment))
          (recStmt :) <$> go after
    -- A statement inside the segment can reach further than the segment.
    extend index end =
      let end' = maximum (end : mapMaybe reachOf [index .. end])
       in if end' == end then end else extend index end'

-- | The local variables that a resolved statement uses, and whether the
-- statement can use its own variables recursively.
doStmtUses :: R.DoStmt R.Expr -> (Set.Set Entity, Bool)
doStmtUses stmt =
  case R.peelDoStmtSourceSpan stmt of
    R.DoBind _ _ body -> (localEntities body, True)
    R.DoExpr _ body -> (localEntities body, False)
    _ -> (localEntities stmt, False)

-- | Resolve one statement of a recursive group. The variables of the whole
-- group are already in scope, and each binder takes its entity from the
-- targets. Each statement gets a sequencing method, because the desugarer
-- puts the tuple of the group variables after the last statement.
resolveRecGroupStmt :: DoQualifier -> Map.Map Text Entity -> DoStmt Expr -> ResolveM (R.DoStmt R.Expr)
resolveRecGroupStmt qualifier targets stmt =
  case stmt of
    DoSourceSpan ann inner ->
      R.DoSourceSpan ann <$> withPushedSpan ann (resolveRecGroupStmt qualifier targets inner)
    DoExpr body -> do
      body' <- resolveExpr body
      method <- doMethodName qualifier False ">>"
      pure (R.DoExpr method body')
    DoBind pat body -> do
      body' <- resolveExpr body
      pat' <- resolvePatternDefinition definition pat
      methods <- doBindMethods qualifier False pat'
      pure (R.DoBind methods pat' body')
    DoLetDecls decls ->
      R.DoLetDecls <$> resolveBoundDecls targets Map.empty decls
    DoRecStmt stmts -> do
      stmts' <- mapM (resolveRecGroupStmt qualifier targets) stmts
      methods <- doRecMethods qualifier
      pure (R.DoRecStmt (Just methods) stmts')
  where
    definition name = Found <$> Map.lookup (unqualifiedNameOccurrence name) targets

-- | Resolve an arrow command. The methods of the desugaring are on the
-- @proc@ expression, thus a statement of a command has no methods.
resolveCmd :: Cmd -> ResolveM R.Cmd
resolveCmd command =
  direct $ \() -> case command of
    CmdSourceSpan ann inner ->
      R.CmdSourceSpan ann <$> withPushedSpan ann (resolveCmd inner)
    -- The arrow of @-\<\<@ is a part of the input, thus it can use the
    -- variables of the proc expression.
    CmdArrApp arrow HsHigherOrderApp argument ->
      (`R.CmdArrApp` HsHigherOrderApp) <$> resolveExpr arrow <*> resolveExpr argument
    CmdArrApp arrow HsFirstOrderApp argument ->
      (`R.CmdArrApp` HsFirstOrderApp) <$> withArrowTail (resolveExpr arrow) <*> resolveExpr argument
    CmdInfix left operator right -> do
      left' <- resolveCmd left
      operator' <- withArrowTail (resolveTermUseAtName operator)
      right' <- resolveCmd right
      pure (R.CmdInfix left' operator' right')
    CmdDo stmts ->
      R.CmdDo <$> resolveCmdStmts stmts
    CmdIf condition thenCommand elseCommand ->
      R.CmdIf <$> resolveExpr condition <*> resolveCmd thenCommand <*> resolveCmd elseCommand
    CmdCase scrutinee alts ->
      R.CmdCase <$> resolveExpr scrutinee <*> mapM (resolveCaseAltWith resolveCmd) alts
    CmdLet decls body -> do
      (binderAnnotations, localScope) <- allocateLocalDeclBinders decls
      decls' <- extendBinders localScope (resolveBoundDecls binderAnnotations Map.empty decls)
      body' <- extendBinders localScope (resolveCmd body)
      pure (R.CmdLet decls' body')
    CmdLam pats body -> do
      (patScope, pats') <- bindPatterns pats
      body' <- extendBinders patScope (resolveCmd body)
      pure (R.CmdLam pats' body')
    CmdApp inner argument ->
      R.CmdApp <$> resolveCmd inner <*> resolveExpr argument
    CmdPar inner ->
      R.CmdPar <$> resolveCmd inner
    CmdArrForm {} ->
      fromParserCmd command <$ unhandledSyntax ResolutionNamespaceTerm "CmdArrForm"

-- | Resolve the statements of a command. The binders of a statement are in
-- scope in the statements after it.
resolveCmdStmts :: [DoStmt Cmd] -> ResolveM [R.DoStmt R.Cmd]
resolveCmdStmts stmts =
  case stmts of
    [] -> pure []
    stmt : rest -> do
      (scope, stmt') <- resolveCmdStmt stmt
      (stmt' :) <$> extendBinders scope (resolveCmdStmts rest)

-- | Resolve one statement of a command. The scope has the binders of the
-- statement.
resolveCmdStmt :: DoStmt Cmd -> ResolveM (Binders, R.DoStmt R.Cmd)
resolveCmdStmt stmt =
  direct $ \() -> case stmt of
    DoSourceSpan ann inner -> do
      (scope, inner') <- withPushedSpan ann (resolveCmdStmt inner)
      pure (scope, R.DoSourceSpan ann inner')
    DoExpr body -> do
      body' <- resolveCmd body
      pure (noBinders, R.DoExpr Nothing body')
    DoBind pat body -> do
      body' <- resolveCmd body
      (patScope, pat') <- bindPattern pat
      pure (patScope, R.DoBind Nothing pat' body')
    DoLetDecls decls -> do
      (binderAnnotations, localScope) <- allocateLocalDeclBinders decls
      decls' <- extendBinders localScope (resolveBoundDecls binderAnnotations Map.empty decls)
      pure (localScope, R.DoLetDecls decls')
    DoRecStmt recStmts -> do
      (targets, recScope) <- allocateDoStmtBinders recStmts
      recStmts' <- extendBinders recScope (mapM (resolveCmdRecStmt targets) recStmts)
      pure (recScope, R.DoRecStmt Nothing recStmts')

-- | Resolve one statement of a recursive group of a command. The variables
-- of the whole group are already in scope, and each binder takes its
-- entity from the targets.
resolveCmdRecStmt :: Map.Map Text Entity -> DoStmt Cmd -> ResolveM (R.DoStmt R.Cmd)
resolveCmdRecStmt targets stmt =
  case stmt of
    DoSourceSpan ann inner ->
      R.DoSourceSpan ann <$> withPushedSpan ann (resolveCmdRecStmt targets inner)
    DoExpr body ->
      R.DoExpr Nothing <$> resolveCmd body
    DoBind pat body -> do
      body' <- resolveCmd body
      R.DoBind Nothing <$> resolvePatternDefinition definition pat <*> pure body'
    DoLetDecls decls ->
      R.DoLetDecls <$> resolveBoundDecls targets Map.empty decls
    DoRecStmt recStmts ->
      R.DoRecStmt Nothing <$> mapM (resolveCmdRecStmt targets) recStmts
  where
    definition name = Found <$> Map.lookup (unqualifiedNameOccurrence name) targets

-- | The methods of the desugaring of a @proc@ expression. Each proc
-- expression uses @arr@, @>>>@, and @first@. The other methods are only
-- for the commands that use them, as in GHC. Thus, with RebindableSyntax,
-- a module binds only the methods that its commands use.
procMethods :: Cmd -> ResolveM R.ProcMethods
procMethods command =
  R.ProcMethods
    <$> exprSyntaxTermName "arr"
    <*> exprSyntaxTermName ">>>"
    <*> exprSyntaxTermName "first"
    <*> method usesApp "app"
    <*> choice
    <*> method usesLoop "loop"
  where
    commands = subCommands command
    choice
      | any usesChoice commands =
          fmap Just (R.ProcChoice <$> exprSyntaxTermName "|||" <*> choiceConstructor "Left" <*> choiceConstructor "Right")
      | otherwise = pure Nothing
    -- A constructor is not rebindable syntax. Thus, it comes from the
    -- built-in scope, also with RebindableSyntax.
    choiceConstructor name = do
      at <- exprMatchSpan
      info <- currentModuleInfo
      matchName at NameConId name
        <$> resolution (matchResolutionSpan at) (IdentifierNamed name) ResolutionNamespaceTerm (builtinTerm name (moduleInfoBuiltins info))
    method uses name
      | any uses commands = Just <$> exprSyntaxTermName name
      | otherwise = pure Nothing
    usesApp part =
      case part of
        CmdArrApp _ HsHigherOrderApp _ -> True
        _ -> False
    usesChoice part =
      case part of
        CmdIf {} -> True
        CmdCase {} -> True
        _ -> False
    usesLoop part =
      case part of
        CmdDo stmts -> any (isRecStmt . peelDoStmtSourceSpan) stmts
        _ -> False
    isRecStmt stmt =
      case stmt of
        DoRecStmt {} -> True
        _ -> False

-- | A command and all the commands in it. A @proc@ expression in an
-- expression of the command has its own methods, thus its command is not
-- in the list.
subCommands :: Cmd -> [Cmd]
subCommands command =
  command : case command of
    CmdSourceSpan _ inner -> subCommands inner
    CmdArrApp {} -> []
    CmdInfix left _ right -> subCommands left <> subCommands right
    CmdDo stmts -> concatMap stmtCommands stmts
    CmdIf _ thenCommand elseCommand -> subCommands thenCommand <> subCommands elseCommand
    CmdCase _ alts -> concatMap (rhsCommands . caseAltRhs) alts
    CmdLet _ body -> subCommands body
    CmdLam _ body -> subCommands body
    CmdApp inner _ -> subCommands inner
    CmdPar inner -> subCommands inner
    CmdArrForm _ commands -> concatMap subCommands commands
  where
    stmtCommands stmt =
      case stmt of
        DoSourceSpan _ inner -> stmtCommands inner
        DoBind _ body -> subCommands body
        DoExpr body -> subCommands body
        DoLetDecls _ -> []
        DoRecStmt stmts -> concatMap stmtCommands stmts
    rhsCommands rhs =
      case rhs of
        UnguardedRhs _ body _ -> subCommands body
        GuardedRhss _ guardedRhss _ -> concatMap (subCommands . guardedRhsBody) guardedRhss

-- | The methods of the desugaring of a @rec@ statement: @mfix@ ties the
-- knot, @return@ gives the tuple of the group variables, and @>>=@ binds
-- that tuple for the statements that follow.
doRecMethods :: DoQualifier -> ResolveM R.DoRecMethods
doRecMethods qualifier =
  R.DoRecMethods
    <$> doSyntaxTermName qualifier "mfix"
    <*> doSyntaxTermName qualifier "return"
    <*> doSyntaxTermName qualifier ">>="

-- | Give one entity to each variable that the statements bind.
allocateDoStmtBinders :: [DoStmt body] -> ResolveM (Map.Map Text Entity, Binders)
allocateDoStmtBinders stmts = do
  fieldScope <- currentScope
  foldM addBinder (Map.empty, noBinders) (concatMap (doStmtBinderKeys fieldScope) stmts)
  where
    addBinder (targets, scope) key
      | Map.member key targets = pure (targets, scope)
      | otherwise = do
          entity <- freshLocal
          pure (Map.insert key entity targets, bindTerm key entity scope)

-- | The names of the variables that a statement binds, in source order.
-- The record fields give the variables of a record wildcard pattern.
doStmtBinderKeys :: Scope -> DoStmt body -> [Text]
doStmtBinderKeys fieldScope stmt =
  case stmt of
    DoSourceSpan _ inner -> doStmtBinderKeys fieldScope inner
    DoBind pat _ -> map (unqualifiedNameOccurrence . snd) (collectPatVarBinders fieldScope Nothing pat)
    DoLetDecls decls -> map (unqualifiedNameOccurrence . snd) (concatMap (declBinderCandidates fieldScope) decls)
    DoExpr _ -> []
    DoRecStmt stmts -> concatMap (doStmtBinderKeys fieldScope) stmts

-- | The method that sequences a do statement.
--
-- A bind statement uses @>>=@ and an expression statement uses @>>@.
-- The last statement is the result of the block and gets no method.
-- Ordinary do notation uses the built-in Monad methods.
-- RebindableSyntax uses lexical lookup instead.
-- A qualified do block uses the methods of its module qualifier.
doMethodName :: DoQualifier -> Bool -> Text -> ResolveM (Maybe R.Name)
doMethodName qualifier isLast name
  | isLast = pure Nothing
  | otherwise = Just <$> doSyntaxTermName qualifier name

-- | The module qualifier of a qualified do block such as @M.do@. It is
-- 'Nothing' for an unqualified do block.
type DoQualifier = Maybe Text

-- | The name of a method of a do statement. An unqualified do block gets
-- the syntax term. QualifiedDo gives the block @M.do@ the term @M.name@
-- of the lexical scope, as in GHC. RebindableSyntax does not change this.
doSyntaxTermName :: DoQualifier -> Text -> ResolveM R.Name
doSyntaxTermName qualifier name =
  case qualifier of
    Nothing -> exprSyntaxTermName name
    Just moduleQualifier -> do
      at <- exprMatchSpan
      scope <- currentScope
      let resolved = resolveTermName scope (mkName (Just moduleQualifier) kind name)
      result <- resolution (matchResolutionSpan at) (IdentifierNamed name) ResolutionNamespaceTerm resolved
      pure (matchName at kind name result) {R.nameQualifier = Just moduleQualifier}
  where
    kind = if T.any isAlpha name then NameVarId else NameVarSym

-- | The methods of a bind statement. The statement gets the @fail@ method
-- when its pattern can fail to match. The type checker drops the method
-- when the constructors of the pattern make it irrefutable.
doBindMethods :: DoQualifier -> Bool -> R.Pattern -> ResolveM (Maybe R.DoBindMethods)
doBindMethods qualifier isLast pat
  | isLast = pure Nothing
  | otherwise = do
      failure <-
        if patternMayFail pat
          then Just <$> doSyntaxTermName qualifier "fail"
          else pure Nothing
      method <- doSyntaxTermName qualifier ">>="
      pure (Just (R.DoBindMethods method failure))

-- | Whether a pattern can fail to match, as far as its syntax tells. A
-- constructor pattern can fail here; the type checker knows the other
-- constructors of its type and makes the final decision.
patternMayFail :: R.Pattern -> Bool
patternMayFail pat =
  case pat of
    R.PSourceSpan _ inner -> patternMayFail inner
    R.PParen inner -> patternMayFail inner
    R.PAs _ inner -> patternMayFail inner
    R.PStrict inner -> patternMayFail inner
    R.PTypeSig inner _ -> patternMayFail inner
    R.PView _ inner -> patternMayFail inner
    R.PVar {} -> False
    R.PWildcard -> False
    R.PIrrefutable {} -> False
    R.PTypeBinder {} -> False
    R.PTypeSyntax {} -> False
    R.PTuple _ items -> any patternMayFail items
    R.PBuiltinCon (BuiltinTuple _ _) _ items -> any patternMayFail items
    _ -> True

resolveArithSeq :: ArithSeq -> ResolveM R.ArithSeq
resolveArithSeq arithSeq =
  direct $ \() -> case arithSeq of
    ArithSeqSourceSpan ann inner ->
      R.ArithSeqSourceSpan ann <$> withPushedSpan ann (resolveArithSeq inner)
    ArithSeqFrom from -> do
      from' <- resolveExpr from
      method <- exprSyntaxTermName "enumFrom"
      pure (R.ArithSeqFrom method from')
    ArithSeqFromThen from then' -> do
      parts <- (,) <$> resolveExpr from <*> resolveExpr then'
      method <- exprSyntaxTermName "enumFromThen"
      pure (uncurry (R.ArithSeqFromThen method) parts)
    ArithSeqFromTo from to -> do
      parts <- (,) <$> resolveExpr from <*> resolveExpr to
      method <- exprSyntaxTermName "enumFromTo"
      pure (uncurry (R.ArithSeqFromTo method) parts)
    ArithSeqFromThenTo from then' to -> do
      from' <- resolveExpr from
      then'' <- resolveExpr then'
      to' <- resolveExpr to
      method <- exprSyntaxTermName "enumFromThenTo"
      pure (R.ArithSeqFromThenTo method from' then'' to')

-- | Resolve the declarations of a module. A value that the module defines
-- two times gets an error at its second definition.
--
-- The list gives each declaration group of the module: the number of its
-- declarations, its scope, and its scope without the builtin names. The declarations of a group resolve in the
-- scope of the group. A binder of a declaration and the check for a value
-- that the module defines two times use the scope of the full module.
resolveTopLevelDecls :: Scope -> [(Int, (Scope, Scope))] -> [Decl] -> ResolveM [R.Decl]
resolveTopLevelDecls scope groups decls = do
  duplicateErrors <- duplicateValueErrors scope decls
  decls' <- concat <$> mapM resolveGroup (splitGroups groups decls)
  pure (zipWith (maybe id R.DeclError) duplicateErrors decls')
  where
    resolveGroup (Nothing, groupDecls) =
      resolveBindingGroup (topLevelTermDefinition scope) Map.empty groupDecls
    resolveGroup (Just (groupScope, groupTopLevel), groupDecls) =
      withModuleScope groupScope groupTopLevel (resolveBindingGroup (topLevelTermDefinition scope) Map.empty groupDecls)
    -- One group resolves in the scope of the module, as before.
    splitGroups [] rest = [(Nothing, rest) | not (null rest)]
    splitGroups [_] rest = [(Nothing, rest)]
    splitGroups ((size, groupScopes) : others) rest =
      let (groupDecls, after) = splitAt size rest
       in (Just groupScopes, groupDecls) : splitGroups others after

-- | The number of declarations in each declaration group of a module, from
-- the positions where the groups start and the number of declarations. A
-- position at the start, at the end, or out of order starts no group.
declarationGroupSizes :: [Int] -> Int -> [Int]
declarationGroupSizes starts total =
  zipWith (-) (inner <> [total]) (0 : inner)
  where
    inner = Set.toAscList (Set.fromList [start | start <- starts, start > 0, start < total])

resolveBoundDecls :: Map.Map Text Entity -> Map.Map Text Binders -> [Decl] -> ResolveM [R.Decl]
resolveBoundDecls binderTargets signatureScopes decls =
  fst <$> resolveBoundDeclsWith binderTargets signatureScopes decls

-- | Resolve the declarations of a @let@ or @where@ group. The second
-- result has the refused uses of a binder of the group in the operand of
-- a @static@ form. The caller applies them to the syntax that it resolved
-- before the group and that the binders of the group scope over.
resolveBoundDeclsWith :: Map.Map Text Entity -> Map.Map Text Binders -> [Decl] -> ResolveM ([R.Decl], [StaticFailure])
resolveBoundDeclsWith binderTargets signatureScopes decls = do
  fieldScope <- currentScope
  mixedErrors <- mixedImplicitParamErrors decls
  duplicateErrors <- duplicateValueErrors fieldScope decls
  let definition name = Found <$> Map.lookup (unqualifiedNameOccurrence name) binderTargets
  info <- currentModuleInfo
  (decls', failures) <-
    if StaticPointers `elem` moduleInfoExtensions info
      then resolveClosedBindingGroup fieldScope binderTargets definition signatureScopes decls
      else (,[]) <$> resolveBindingGroup definition signatureScopes decls
  let group = zipWith (maybe id R.DeclError) (zipWith (<|>) mixedErrors duplicateErrors) decls'
  recordLocalGroup group
  pure (group, failures)

-- | Resolve the body of a @where@ group and then its declarations, in a
-- scope with the binders of the group. Most bodies have no group.
--
-- The body comes before the declarations, thus the resolver does not know
-- if a binder is closed when it resolves the body. A use of a binder in
-- the operand of a @static@ form is pending until the end of the group.
resolveWhereGroup :: (Walkable body) => ResolveM body -> Maybe [Decl] -> ResolveM (body, Maybe [R.Decl])
resolveWhereGroup resolveBody mDecls =
  case mDecls of
    Nothing -> (,Nothing) <$> resolveBody
    Just decls -> do
      (binderTargets, localScope) <- allocateLocalDeclBinders decls
      extendBinders localScope $ do
        body <- withOpenGroupLocals (Set.fromList [localId | EntityLocal localId <- Map.elems binderTargets]) resolveBody
        (decls', failures) <- resolveBoundDeclsWith binderTargets Map.empty decls
        pure (applyStaticFailures failures body, Just decls')

-- | A refused use of a local binder in the operand of a @static@ form:
-- the binder, the span of the use, and the error.
type StaticFailure = ((LocalId, Maybe SourceSpan), ResolveError)

-- | Put the errors of the refused uses on the names of the uses.
applyStaticFailures :: (Walkable a) => [StaticFailure] -> a -> a
applyStaticFailures [] syntax = syntax
applyStaticFailures failures syntax =
  runIdentity (walk idWalk {walkResolution = Identity . apply} syntax)
  where
    apply result =
      case result of
        ResolutionOk Resolved {resolutionSpan = span', resolutionNamespace = ResolutionNamespaceTerm, resolutionTarget = EntityLocal localId}
          | Just failure <- lookup (localId, span') failures -> ResolutionError failure
        _ -> result

-- | Resolve the declarations of a @let@ or @where@ group, and find the
-- closed binders of the group. The operand of a @static@ form can use a
-- closed binder.
--
-- As in GHC, a binder is closed if each free variable of its binding is
-- closed. A top-level name is closed. A binder of a pattern, such as the
-- argument of a function, is not closed. The bindings of the group can
-- use one another, thus the closed binders are the largest set that
-- obeys the rule.
--
-- A @static@ form in the group can use a binder of the group. The
-- resolver does not know then if the binder is closed. Thus the use is
-- pending until the end of the group. The second result has the refused
-- uses.
resolveClosedBindingGroup :: Scope -> Map.Map Text Entity -> TermDefinition -> Map.Map Text Binders -> [Decl] -> ResolveM ([R.Decl], [StaticFailure])
resolveClosedBindingGroup scope binderTargets definition signatureScopes decls = do
  let localTarget name = case Map.lookup (unqualifiedNameOccurrence name) binderTargets of
        Just (EntityLocal localId) -> Just localId
        _ -> Nothing
      declBinders decl =
        case snd (peelDeclSpan decl) of
          DeclTypeSig names _ -> mapMaybe localTarget names
          _ -> mapMaybe (localTarget . snd) (declBinderCandidates scope decl)
      binders = map declBinders decls
      groupBinders = Set.fromList (concat binders)
  decls' <- withOpenGroupLocals groupBinders (resolveBindingGroup definition signatureScopes decls)
  closedBefore <- closedLocals
  let -- A local variable from outside the binding has its name in the
      -- scope of the group. A binder in the binding is not in that scope.
      isOuter (name, localId) =
        Map.lookup name (scopeTerms scope) == Just (EntityLocal localId)
          || Map.lookup name binderTargets == Just (EntityLocal localId)
      outerUses decl' = filter isOuter (collectResolutions localTermUse decl')
      uses = map (Set.fromList . map snd . outerUses) decls'
      -- The free variables of each binder: the union for the declarations
      -- that have the binder.
      free = Map.fromListWith Set.union [(binder, used) | (declared, used) <- zip binders uses, binder <- declared]
      keeps closed binder =
        all (\used -> Set.member used closed || Set.member used closedBefore) (Set.toList (Map.findWithDefault Set.empty binder free))
      shrink closed =
        let closed' = Set.filter (keeps closed) closed
         in if Set.size closed' == Set.size closed then closed else shrink closed'
  refused <- closeGroupLocals groupBinders (shrink groupBinders)
  failures <- mapM refuse refused
  pure (map (applyStaticFailures failures) decls', failures)
  where
    localTermUse result =
      case result of
        ResolutionOk Resolved {resolutionIdentifier = IdentifierNamed name, resolutionNamespace = ResolutionNamespaceTerm, resolutionTarget = EntityLocal localId} -> Just (name, localId)
        _ -> Nothing
    refuse (localId, span') = do
      let name = fromMaybe "" (listToMaybe [text | (text, EntityLocal found) <- Map.toList binderTargets, found == localId])
      failure <- resolveFailure span' (IdentifierNamed name) ResolutionNamespaceTerm (openStaticOperandMessage name)
      pure ((localId, span'), failure)

-- | The message for a local variable that is not closed in the operand of
-- a @static@ form.
openStaticOperandMessage :: Text -> String
openStaticOperandMessage name =
  "the operand of a static form must be closed, but it uses the local variable " <> T.unpack name

-- | The error of each implicit-parameter binding in a group that also has
-- other declarations, in the order of the declarations.
--
-- GHC does not permit a @let@ or @where@ group with both kinds of binding.
mixedImplicitParamErrors :: [Decl] -> ResolveM [Maybe ResolveError]
mixedImplicitParamErrors decls
  | any isImplicitParamDecl decls && not (all isImplicitParamDecl decls) = mapM mark decls
  | otherwise = pure (map (const Nothing) decls)
  where
    isImplicitParamDecl decl =
      case snd (peelDeclSpan decl) of
        DeclImplicitParam {} -> True
        _ -> False
    mark decl =
      case peelDeclSpan decl of
        (declSpan, DeclImplicitParam name _ _) -> do
          ambient <- currentSpan
          Just
            <$> resolveFailure
              (spanStartNameSpan (declSpan <|> ambient) name)
              (IdentifierNamed name)
              ResolutionNamespaceTerm
              "implicit-parameter binding in a group with other bindings"
        _ -> pure Nothing

-- | The error of each value binding that defines a name again, in the
-- order of the declarations.
--
-- The parser gives each equation of a function as one binding. The
-- adjacent equations of a function with arguments are one definition.
-- Other bindings of one group that define the same name are two
-- definitions. GHC does not permit this. The field scope gives the record
-- fields that a pattern binding can pun.
duplicateValueErrors :: Scope -> [Decl] -> ResolveM [Maybe ResolveError]
duplicateValueErrors fieldScope decls
  -- Almost no group has a repeated name.
  | not (repeatsName Set.empty Nothing decls) = pure (Nothing <$ decls)
  | otherwise = traverse (traverse duplicateError) (repeatedBinders Set.empty Nothing decls)
  where
    -- Whether 'repeatedBinders' finds a name. Most bindings are functions.
    repeatsName _ _ [] = False
    -- The first declaration of a group repeats no name. Many local groups
    -- have only one declaration.
    repeatsName defined _ [_] | Set.null defined = False
    repeatsName defined previous (decl : rest) =
      case snd (peelDeclSpan decl) of
        DeclValue value@(FunctionBind name _)
          | isJust equation && equation == previous -> repeatsName defined previous rest
          | otherwise -> Set.member key defined || repeatsName (Set.insert key defined) equation rest
          where
            !equation = functionEquation value
            !key = unqualifiedNameOccurrence name
        DeclValue _ ->
          let names = map (unqualifiedNameOccurrence . snd) (declBinderCandidates fieldScope decl)
           in any (`Set.member` defined) names || repeatsName (List.foldl' (flip Set.insert) defined names) Nothing rest
        _ -> repeatsName defined Nothing rest
    -- The first binder of each declaration that repeats a name.
    repeatedBinders _ _ [] = []
    repeatedBinders defined previous (decl : rest) =
      case snd (peelDeclSpan decl) of
        DeclValue value
          | isJust equation && equation == previous -> Nothing : repeatedBinders defined equation rest
          | otherwise -> find (\(_, name) -> unqualifiedNameOccurrence name `Set.member` defined) binders : repeatedBinders defined' equation rest
          where
            equation = functionEquation value
            binders = declBinderCandidates fieldScope decl
            !defined' = List.foldl' (\acc (_, name) -> Set.insert (unqualifiedNameOccurrence name) acc) defined binders
        _ -> Nothing : repeatedBinders defined Nothing rest
    duplicateError (span', name) = do
      ambient <- currentSpan
      resolveFailure
        (span' <|> ambient)
        (IdentifierNamed (unqualifiedNameOccurrence name))
        ResolutionNamespaceTerm
        "duplicate definition of a value"
    -- The name of an equation that the next equation can continue. An
    -- equation without arguments is a full definition, as in GHC.
    functionEquation value =
      case value of
        FunctionBind name matches
          | not (null matches),
            all (not . null . matchPats) matches ->
              Just (unqualifiedNameOccurrence name)
        _ -> Nothing

declSignatureScope :: Decl -> Map.Map Text Binders -> Maybe Binders
declSignatureScope decl signatureScopes =
  case declBinderCandidate decl of
    Just (_, name) -> Map.lookup (unqualifiedNameOccurrence name) signatureScopes
    Nothing -> Nothing

-- | Bind a sequence of patterns left to right. A view pattern's expression
-- sees the variables that the patterns before it bind, so
-- @f egr (find egr -> i)@ and @(x, f x -> y)@ resolve as GHC scopes them.
bindPatterns :: [Pattern] -> ResolveM (Binders, [R.Pattern])
bindPatterns = go noBinders
  where
    go bound pats =
      direct $ \() -> case pats of
        [] -> pure (bound, [])
        pat : rest -> do
          let unbound = isNoBinders bound
          (scope, pat') <- if unbound then bindPattern pat else extendBinders bound (bindPattern pat)
          -- Most patterns bind no variable, or they are the first pattern
          -- that binds one.
          (allBound, rest') <- go (if unbound then scope else scope `joinBinders` bound) rest
          pure (allBound, pat' : rest')

-- | Bind the elements of a structure left to right. Each element sees the
-- variables that the elements before it bind. The result is the union of
-- all the bound variables.
bindLeftToRight :: (Traversable t) => (a -> ResolveM (Binders, b)) -> t a -> ResolveM (Binders, t b)
bindLeftToRight bind = mapAccumM step noBinders
  where
    step bound item = do
      (scope, item') <- extendBinders bound (bind item)
      -- Most binding structures have one element or bind few variables.
      pure (if isNoBinders bound then scope else scope `joinBinders` bound, item')

bindPattern :: Pattern -> ResolveM (Binders, R.Pattern)
bindPattern pat =
  direct $ \() -> case pat of
    PSourceSpan ann inner ->
      withPushedSpan ann $ do
        (scope, inner') <- bindPattern inner
        pure (scope, R.PSourceSpan ann inner')
    PVar name -> do
      sp <- currentSpan
      entity <- freshLocal
      let key = unqualifiedNameOccurrence name
      warnShadowing (knownSourceSpan (unqualifiedNameSourceSpan name) <|> sp) key
      name' <- resolveUnqualifiedNameTo sp ResolutionNamespaceTerm (Found entity) name
      pure (termBinder key entity, R.PVar name')
    PTypeBinder binder -> do
      entity <- freshLocal
      binder' <- resolveTyVarBinderKind binder
      let binderScope = bindType (tyVarBinderName binder) entity noBinders
      pure (binderScope, R.PTypeBinder binder')
    PTypeSyntax form ty -> do
      ty' <- resolveType ty
      pure (noBinders, R.PTypeSyntax form ty')
    PWildcard -> pure (noBinders, R.PWildcard)
    PLit lit -> do
      pat' <- resolvePatternLiteral False lit
      pure (noBinders, pat')
    PTuple flavor pats -> do
      (scope, pats') <- bindPatterns pats
      pure (scope, R.PTuple flavor pats')
    PUnboxedSum alt arity inner -> do
      (scope, inner') <- bindPattern inner
      pure (scope, R.PUnboxedSum alt arity inner')
    PList pats -> do
      (scope, pats') <- bindPatterns pats
      pat' <- overloadedListPattern pats'
      pure (scope, pat')
    PCon name typeArgs pats -> do
      name' <- resolveTermUseAtName name
      typeArgs' <- mapM resolveType typeArgs
      (scope, pats') <- bindPatterns pats
      pure (scope, R.PCon name' typeArgs' pats')
    -- A built-in constructor has no name for a scope to bind, so only the
    -- type arguments and the sub-patterns need resolving.
    PBuiltinCon builtin typeArgs pats -> do
      typeArgs' <- mapM resolveType typeArgs
      (scope, pats') <- bindPatterns pats
      pure (scope, R.PBuiltinCon builtin typeArgs' pats')
    PInfix {} -> do
      (scope, operands) <- bindLeftToRight bindPattern (flattenInfixPattern pat)
      pat' <- resolveInfixChain R.PInfix operands
      pure (scope, pat')
    PView expr inner -> do
      expr' <- resolveExpr expr
      (scope, inner') <- bindPattern inner
      pure (scope, R.PView expr' inner')
    POr {} -> do
      _ <- unhandledSyntax ResolutionNamespaceTerm "POr"
      pure (noBinders, fromParserPattern pat)
    PAs alias inner -> do
      here <- currentSpan
      let aliasKey = unqualifiedNameOccurrence alias
      aliasEntity <- freshLocal
      warnShadowing (knownSourceSpan (unqualifiedNameSourceSpan alias) <|> spanStartNameSpan here aliasKey) aliasKey
      alias' <- resolveUnqualifiedNameTo (spanStartNameSpan here aliasKey) ResolutionNamespaceTerm (Found aliasEntity) alias
      let aliasScope = termBinder aliasKey aliasEntity
      -- A view pattern in the inner pattern sees the alias.
      (innerScope, inner') <- extendBinders aliasScope (bindPattern inner)
      pure (joinBinders innerScope aliasScope, R.PAs alias' inner')
    PStrict inner -> do
      (scope, inner') <- bindPattern inner
      pure (scope, R.PStrict inner')
    PIrrefutable inner -> do
      (scope, inner') <- bindPattern inner
      pure (scope, R.PIrrefutable inner')
    PParen inner -> do
      (scope, inner') <- bindPattern inner
      pure (scope, R.PParen inner')
    PRecord name fields wildcard -> do
      name' <- resolveTermUseAtName name
      (fieldScope, fields') <-
        bindLeftToRight
          ( \field -> do
              (scope, fieldPat') <- bindPattern (recordFieldValue field)
              pure (scope, R.RecordField (fromParserName (recordFieldName field)) fieldPat' (recordFieldPun field))
          )
          fields
      wildcardEntries <- bindRecordWildcardFields name fields wildcard
      ambient <- currentSpan
      let sp = knownSourceSpan (R.nameSourceSpan name') <|> ambient
      -- A record wildcard binds each remaining field to a variable with the
      -- field name. The pattern lists these fields as puns, so a later phase
      -- sees an ordinary record pattern.
      let wildcardScope = noBinders {binderTerms = Map.fromList wildcardEntries}
      wildcardFields <-
        mapM
          ( \(fieldName, entity) -> do
              let binder = (mkUnqualifiedName NameVarId fieldName) {unqualifiedNameSourceSpan = fromMaybe noSourceSpan sp}
              binder' <- resolveUnqualifiedNameTo sp ResolutionNamespaceTerm (Found entity) binder
              pure
                R.RecordField
                  { R.recordFieldName = R.mkName Nothing NameVarId fieldName,
                    R.recordFieldValue = R.PVar binder',
                    R.recordFieldPun = True
                  }
          )
          wildcardEntries
      pure (joinBinders fieldScope wildcardScope, R.PRecord name' (fields' <> wildcardFields) False)
    PTypeSig inner ty -> do
      (scope, inner') <- bindPattern inner
      ty' <- resolveType ty
      pure (scope, R.PTypeSig inner' ty')
    PNegLit lit -> do
      pat' <- resolvePatternLiteral True lit
      pure (noBinders, pat')
    PNPlusK name lit -> do
      sp <- currentSpan
      entity <- freshLocal
      let key = unqualifiedNameOccurrence name
      warnShadowing (knownSourceSpan (unqualifiedNameSourceSpan name) <|> sp) key
      name' <- resolveUnqualifiedNameTo sp ResolutionNamespaceTerm (Found entity) name
      pat' <- resolveNPlusKPattern name' lit
      pure (termBinder key entity, pat')
    PSplice expr -> do
      expr' <- resolveExpr expr
      pure (noBinders, R.PSplice expr')
    PQuasiQuote {} -> do
      _ <- unhandledSyntax ResolutionNamespaceTerm "PQuasiQuote"
      pure (noBinders, fromParserPattern pat)

resolvePatternDefinition :: TermDefinition -> Pattern -> ResolveM R.Pattern
resolvePatternDefinition termDefinition pat =
  direct $ \() -> case pat of
    PSourceSpan ann inner ->
      R.PSourceSpan ann <$> withPushedSpan ann (resolvePatternDefinition termDefinition inner)
    PVar name -> do
      sp <- currentSpan
      R.PVar <$> resolveTermDefinitionAt sp termDefinition name
    PTypeBinder binder ->
      R.PTypeBinder <$> resolveTyVarBinderKind binder
    PTypeSyntax form ty ->
      R.PTypeSyntax form <$> resolveType ty
    PWildcard -> pure R.PWildcard
    PLit lit -> resolvePatternLiteral False lit
    PQuasiQuote {} -> fromParserPattern pat <$ unhandledSyntax ResolutionNamespaceTerm "PQuasiQuote"
    PTuple flavor pats ->
      R.PTuple flavor <$> mapM (resolvePatternDefinition termDefinition) pats
    PUnboxedSum alt arity inner ->
      R.PUnboxedSum alt arity <$> resolvePatternDefinition termDefinition inner
    PList pats ->
      overloadedListPattern =<< mapM (resolvePatternDefinition termDefinition) pats
    PCon name typeArgs pats ->
      R.PCon <$> resolveTermUseAtName name <*> mapM resolveType typeArgs <*> mapM (resolvePatternDefinition termDefinition) pats
    PBuiltinCon builtin typeArgs pats ->
      R.PBuiltinCon builtin <$> mapM resolveType typeArgs <*> mapM (resolvePatternDefinition termDefinition) pats
    PInfix {} -> do
      operands <- traverse (resolvePatternDefinition termDefinition) (flattenInfixPattern pat)
      resolveInfixChain R.PInfix operands
    PView expr inner ->
      R.PView <$> resolveExpr expr <*> resolvePatternDefinition termDefinition inner
    POr {} -> fromParserPattern pat <$ unhandledSyntax ResolutionNamespaceTerm "POr"
    PAs alias inner -> do
      sp <- currentSpan
      R.PAs <$> resolveTermDefinitionAt sp termDefinition alias <*> resolvePatternDefinition termDefinition inner
    PStrict inner ->
      R.PStrict <$> resolvePatternDefinition termDefinition inner
    PIrrefutable inner ->
      R.PIrrefutable <$> resolvePatternDefinition termDefinition inner
    PNegLit lit -> resolvePatternLiteral True lit
    PNPlusK name lit -> do
      sp <- currentSpan
      name' <- resolveTermDefinitionAt sp termDefinition name
      resolveNPlusKPattern name' lit
    PParen inner ->
      R.PParen <$> resolvePatternDefinition termDefinition inner
    PRecord name fields wildcard -> do
      name' <- resolveTermUseAtName name
      fields' <-
        mapM
          ( \field -> do
              value' <- resolvePatternDefinition termDefinition (recordFieldValue field)
              pure (R.RecordField (fromParserName (recordFieldName field)) value' (recordFieldPun field))
          )
          fields
      wildcardNames <- wildcardFieldNames name fields wildcard
      ambient <- currentSpan
      let sp = knownSourceSpan (R.nameSourceSpan name') <|> ambient
      -- A record wildcard binds each remaining field to a variable with the
      -- field name. The pattern lists these fields as puns, so a later phase
      -- sees an ordinary record pattern.
      wildcardFields <-
        mapM
          ( \fieldName -> do
              let binder = (mkUnqualifiedName NameVarId fieldName) {unqualifiedNameSourceSpan = fromMaybe noSourceSpan sp}
              binder' <- resolveTermDefinitionAt sp termDefinition binder
              pure
                R.RecordField
                  { R.recordFieldName = R.mkName Nothing NameVarId fieldName,
                    R.recordFieldValue = R.PVar binder',
                    R.recordFieldPun = True
                  }
          )
          wildcardNames
      pure (R.PRecord name' (fields' <> wildcardFields) False)
    PTypeSig inner ty ->
      R.PTypeSig <$> resolvePatternDefinition termDefinition inner <*> resolveType ty
    PSplice expr ->
      R.PSplice <$> resolveExpr expr

bindRecordWildcardFields :: Name -> [RecordField Pattern] -> Bool -> ResolveM [(Text, Entity)]
bindRecordWildcardFields conName fields wildcard =
  mapM bindField =<< wildcardFieldNames conName fields wildcard
  where
    bindField fieldName = do
      entity <- freshLocal
      pure (fieldName, entity)

-- | The field names that a record wildcard binds, taken from the
-- constructor in the current scope.
wildcardFieldNames :: Name -> [RecordField Pattern] -> Bool -> ResolveM [Text]
wildcardFieldNames conName fields wildcard = do
  scope <- currentScope
  pure (recordWildcardFieldNames scope conName fields wildcard)

resolveDataDecl :: Text -> DataDecl -> ResolveM R.DataDecl
resolveDataDecl keyword dataDecl = do
  scope <- currentScope
  declSpan <- currentSpan
  let resolveHeadName name =
        let rendered = unqualifiedNameOccurrence name
            span' = declKeywordNameSpan keyword declSpan rendered
         in resolveUnqualifiedNameTo span' ResolutionNamespaceType (lookupTypeDefinition rendered scope) name
  head' <- resolveBinderHeadKinds resolveHeadName (dataDeclHead dataDecl)
  context' <- mapM resolveType (dataDeclContext dataDecl)
  kind' <- traverse resolveType (dataDeclKind dataDecl)
  constructors' <- mapM resolveDataConDecl (dataDeclConstructors dataDecl) >>= mapM (resolveDataConDefinitions scope (declarationFirstConstructor (dataDeclConstructors dataDecl)))
  deriving' <- mapM resolveDerivingClause (dataDeclDeriving dataDecl)
  pure
    R.DataDecl
      { R.dataDeclCTypePragma = dataDeclCTypePragma dataDecl,
        R.dataDeclHead = head',
        R.dataDeclContext = context',
        R.dataDeclKind = kind',
        R.dataDeclConstructors = constructors',
        R.dataDeclDeriving = deriving'
      }

resolveTypeFamilyDecl :: TypeFamilyDecl -> ResolveM R.TypeFamilyDecl
resolveTypeFamilyDecl familyDecl = direct $ \() -> do
  (paramScope, params') <- bindTyVarBinders (typeFamilyDeclParams familyDecl)
  scope <- currentScope
  -- The head is the binder of the family. It names the declaration of the
  -- module, also when an import gives the name a different entity.
  let definitionScope =
        case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
          Just name
            | Found entity <- lookupTypeDefinition (unqualifiedNameOccurrence name) scope ->
                bindType (unqualifiedNameOccurrence name) entity noBinders
          _ -> noBinders
  (head', resultSig', equations') <-
    extendBinders paramScope $
      (,,)
        <$> extendBinders definitionScope (resolveType (typeFamilyDeclHead familyDecl))
        <*> traverse resolveTypeFamilyResultSig (typeFamilyDeclResultSig familyDecl)
        <*> traverse (mapM resolveTypeFamilyEq) (typeFamilyDeclEquations familyDecl)
  pure
    R.TypeFamilyDecl
      { R.typeFamilyDeclHeadForm = typeFamilyDeclHeadForm familyDecl,
        R.typeFamilyDeclExplicitFamilyKeyword = typeFamilyDeclExplicitFamilyKeyword familyDecl,
        R.typeFamilyDeclHead = head',
        R.typeFamilyDeclParams = params',
        R.typeFamilyDeclResultSig = resultSig',
        R.typeFamilyDeclEquations = equations'
      }

resolveTypeFamilyResultSig :: TypeFamilyResultSig -> ResolveM R.TypeFamilyResultSig
resolveTypeFamilyResultSig resultSig =
  case resultSig of
    TypeFamilyKindSig ty -> R.TypeFamilyKindSig <$> resolveType ty
    TypeFamilyTyVarSig binder -> R.TypeFamilyTyVarSig <$> resolveTyVarBinderKind binder
    TypeFamilyInjectiveSig binder injectivity ->
      R.TypeFamilyInjectiveSig <$> resolveTyVarBinderKind binder <*> pure injectivity

-- | Resolve a declaration head: its own name, and the kind signature of
-- every type variable it binds. A kind signature in a binder mentions
-- type constructors -- @(s :: Type -> Type)@ names @Type@ -- and those
-- have to be resolved like any other type, or the type checker is left to
-- guess the constructor from its unqualified name.
resolveBinderHeadKinds ::
  (UnqualifiedName -> ResolveM R.UnqualifiedName) ->
  BinderHead UnqualifiedName ->
  ResolveM (R.BinderHead R.UnqualifiedName)
resolveBinderHeadKinds resolveHeadName head' =
  case head' of
    PrefixBinderHead name params ->
      R.PrefixBinderHead <$> resolveHeadName name <*> mapM resolveTyVarBinderKind params
    InfixBinderHead lhs name rhs params ->
      R.InfixBinderHead
        <$> resolveTyVarBinderKind lhs
        <*> resolveHeadName name
        <*> resolveTyVarBinderKind rhs
        <*> mapM resolveTyVarBinderKind params

-- | Resolve the kind signature of a type variable binder. The binder itself
-- gets no entity here.
resolveTyVarBinderKind :: TyVarBinder -> ResolveM R.TyVarBinder
resolveTyVarBinderKind binder = do
  kind' <- traverse resolveType (tyVarBinderKind binder)
  pure
    R.TyVarBinder
      { R.tyVarBinderSourceSpan = tyVarBinderSourceSpan binder,
        R.tyVarBinderName = tyVarBinderName binder,
        R.tyVarBinderKind = kind',
        R.tyVarBinderSpecificity = tyVarBinderSpecificity binder,
        R.tyVarBinderVisibility = tyVarBinderVisibility binder
      }

resolveTypeFamilyEq :: TypeFamilyEq -> ResolveM R.TypeFamilyEq
resolveTypeFamilyEq equation = do
  (forallScope, forallBinders') <- bindTyVarBinders (typeFamilyEqForall equation)
  (lhs', rhs') <-
    extendBinders forallScope $
      (,)
        <$> resolveType (typeFamilyEqLhs equation)
        <*> resolveType (typeFamilyEqRhs equation)
  pure
    R.TypeFamilyEq
      { R.typeFamilyEqSourceSpan = typeFamilyEqSourceSpan equation,
        R.typeFamilyEqForall = forallBinders',
        R.typeFamilyEqHeadForm = typeFamilyEqHeadForm equation,
        R.typeFamilyEqLhs = lhs',
        R.typeFamilyEqRhs = rhs'
      }

resolveTypeFamilyInst :: TypeFamilyInst -> ResolveM R.TypeFamilyInst
resolveTypeFamilyInst inst = direct (\() -> resolveTypeFamilyInstWithLhsScope noBinders inst)

-- | Resolve a type family equation. The extra scope applies to the left
-- side only. An associated type instance names its family there without
-- the qualifier of the class. The right side resolves in the scope of the
-- module: in @instance C.MonadConc (Program pty n) where type ThreadId
-- (Program pty n) = ThreadId@ of @dejafu@, the right side is the data type
-- @ThreadId@ that the module imports, and the family is only in scope as
-- @C.ThreadId@.
resolveTypeFamilyInstWithLhsScope :: Binders -> TypeFamilyInst -> ResolveM R.TypeFamilyInst
resolveTypeFamilyInstWithLhsScope lhsScope familyInst = do
  (forallScope, forallBinders') <- bindTyVarBinders (typeFamilyInstForall familyInst)
  (lhs', rhs') <-
    extendBinders forallScope $
      (,)
        <$> extendBinders lhsScope (resolveType (typeFamilyInstLhs familyInst))
        <*> resolveType (typeFamilyInstRhs familyInst)
  pure
    R.TypeFamilyInst
      { R.typeFamilyInstForall = forallBinders',
        R.typeFamilyInstHeadForm = typeFamilyInstHeadForm familyInst,
        R.typeFamilyInstLhs = lhs',
        R.typeFamilyInstRhs = rhs'
      }

-- | Resolve a data family declaration. The keyword is what the declaration
-- starts with, which locates the family name inside the declaration span:
-- @data family@ at the top level and @data@ inside a class body.
resolveDataFamilyDecl :: Text -> DataFamilyDecl -> ResolveM R.DataFamilyDecl
resolveDataFamilyDecl keyword familyDecl = do
  scope <- currentScope
  declSpan <- currentSpan
  let resolveHeadName name =
        let rendered = unqualifiedNameOccurrence name
            span' = declKeywordNameSpan keyword declSpan rendered
         in resolveUnqualifiedNameTo span' ResolutionNamespaceType (lookupTypeDefinition rendered scope) name
  head' <- resolveBinderHeadKinds resolveHeadName (dataFamilyDeclHead familyDecl)
  kind' <- traverse resolveType (dataFamilyDeclKind familyDecl)
  pure (R.DataFamilyDecl head' kind')

resolveDataFamilyInst :: DataFamilyInst -> ResolveM R.DataFamilyInst
resolveDataFamilyInst = resolveDataFamilyInstWithHeadScope noBinders

-- | Resolve a data family instance. The extra scope applies to the head
-- only. An associated data instance names its family there without the
-- qualifier of the class. The constructor fields resolve in the scope of
-- the module: in @instance R.Reflex (SpiderTimeline x) where newtype Event
-- (SpiderTimeline x) a = SpiderEvent {unSpiderEvent :: Event x a}@ of
-- @reflex@, the field type is the data type @Event@ of the module, and the
-- family is only in scope as @R.Event@.
resolveDataFamilyInstWithHeadScope :: Binders -> DataFamilyInst -> ResolveM R.DataFamilyInst
resolveDataFamilyInstWithHeadScope headScope familyInst = do
  scope <- currentScope
  (forallScope, forallBinders') <- bindTyVarBinders (dataFamilyInstForall familyInst)
  (head', kind', constructors', deriving') <-
    extendBinders forallScope $
      (,,,)
        <$> extendBinders headScope (resolveType (dataFamilyInstHead familyInst))
        <*> traverse resolveType (dataFamilyInstKind familyInst)
        <*> (mapM resolveDataConDecl (dataFamilyInstConstructors familyInst) >>= mapM (resolveDataConDefinitions scope (declarationFirstConstructor (dataFamilyInstConstructors familyInst))))
        <*> mapM resolveDerivingClause (dataFamilyInstDeriving familyInst)
  pure
    R.DataFamilyInst
      { R.dataFamilyInstIsNewtype = dataFamilyInstIsNewtype familyInst,
        R.dataFamilyInstForall = forallBinders',
        R.dataFamilyInstHead = head',
        R.dataFamilyInstKind = kind',
        R.dataFamilyInstConstructors = constructors',
        R.dataFamilyInstDeriving = deriving'
      }

resolveTypeSynDecl :: TypeSynDecl -> ResolveM R.TypeSynDecl
resolveTypeSynDecl typeSynDecl = do
  scope <- currentScope
  declSpan <- currentSpan
  let resolveHeadName name =
        let rendered = unqualifiedNameOccurrence name
            span' = declKeywordNameSpan "type " declSpan rendered
         in resolveUnqualifiedNameTo span' ResolutionNamespaceType (lookupTypeDefinition rendered scope) name
  head' <- resolveBinderHeadKinds resolveHeadName (typeSynHead typeSynDecl)
  body' <- resolveType (typeSynBody typeSynDecl)
  pure (R.TypeSynDecl head' body')

resolveNewtypeDecl :: NewtypeDecl -> ResolveM R.NewtypeDecl
resolveNewtypeDecl newtypeDecl = do
  scope <- currentScope
  declSpan <- currentSpan
  let resolveHeadName name =
        let rendered = unqualifiedNameOccurrence name
            span' = declKeywordNameSpan "newtype " declSpan rendered
         in resolveUnqualifiedNameTo span' ResolutionNamespaceType (lookupTypeDefinition rendered scope) name
  head' <- resolveBinderHeadKinds resolveHeadName (newtypeDeclHead newtypeDecl)
  kind' <- traverse resolveType (newtypeDeclKind newtypeDecl)
  constructor' <- traverse resolveDataConDecl (newtypeDeclConstructor newtypeDecl) >>= traverse (resolveDataConDefinitions scope (declarationFirstConstructor (maybeToList (newtypeDeclConstructor newtypeDecl))))
  deriving' <- mapM resolveDerivingClause (newtypeDeclDeriving newtypeDecl)
  pure
    R.NewtypeDecl
      { R.newtypeDeclCTypePragma = newtypeDeclCTypePragma newtypeDecl,
        R.newtypeDeclHead = head',
        R.newtypeDeclContext = map fromParserType (newtypeDeclContext newtypeDecl),
        R.newtypeDeclKind = kind',
        R.newtypeDeclConstructor = constructor',
        R.newtypeDeclDeriving = deriving'
      }

-- | Resolve the types of a constructor declaration. The constructor name
-- and the field names stay unresolved: 'resolveDataConDefinitions'
-- resolves them.
resolveDataConDecl :: DataConDecl -> ResolveM R.DataConDecl
resolveDataConDecl dataConDecl =
  direct $ \() -> case dataConDecl of
    DataConSourceSpan ann inner -> R.DataConSourceSpan ann <$> withPushedSpan ann (resolveDataConDecl inner)
    PrefixCon forallVars context name bangTypes -> do
      (forallScope, forallVars') <- bindTyVarBinders forallVars
      extendBinders forallScope $
        R.PrefixCon forallVars' <$> mapM resolveType context <*> pure (fromParserUnqualifiedName name) <*> mapM resolveBangType bangTypes
    InfixCon forallVars context lhs name rhs -> do
      (forallScope, forallVars') <- bindTyVarBinders forallVars
      extendBinders forallScope $
        R.InfixCon forallVars' <$> mapM resolveType context <*> resolveBangType lhs <*> pure (fromParserUnqualifiedName name) <*> resolveBangType rhs
    RecordCon forallVars context name fields -> do
      (forallScope, forallVars') <- bindTyVarBinders forallVars
      extendBinders forallScope $
        R.RecordCon forallVars' <$> mapM resolveType context <*> pure (fromParserUnqualifiedName name) <*> mapM resolveFieldDecl fields
    GadtCon telescopes context names body -> do
      (forallScope, telescopes') <- bindForallTelescopes telescopes
      extendBinders forallScope $
        R.GadtCon telescopes' <$> mapM resolveType context <*> pure (map fromParserUnqualifiedName names) <*> resolveGadtBody body
    TupleCon forallVars context flavor fields -> do
      (forallScope, forallVars') <- bindTyVarBinders forallVars
      extendBinders forallScope $
        R.TupleCon forallVars' <$> mapM resolveType context <*> pure flavor <*> mapM resolveBangType fields
    UnboxedSumCon forallVars context pos arity field -> do
      (forallScope, forallVars') <- bindTyVarBinders forallVars
      extendBinders forallScope $
        R.UnboxedSumCon forallVars' <$> mapM resolveType context <*> pure pos <*> pure arity <*> resolveBangType field
    ListCon forallVars context -> do
      (forallScope, forallVars') <- bindTyVarBinders forallVars
      extendBinders forallScope $
        R.ListCon forallVars' <$> mapM resolveType context <*> pure (R.mkName Nothing NameConSym "[]")

resolveBangType :: BangType -> ResolveM R.BangType
resolveBangType bt = do
  ty' <- resolveType (bangType bt)
  pure
    R.BangType
      { R.bangSourceSpan = bangSourceSpan bt,
        R.bangPragmas = bangPragmas bt,
        R.bangStrict = bangStrict bt,
        R.bangLazy = bangLazy bt,
        R.bangType = ty'
      }

-- | Resolve the type of a field declaration. The multiplicity and the
-- field names stay unresolved.
resolveFieldDecl :: FieldDecl -> ResolveM R.FieldDecl
resolveFieldDecl fieldDecl = do
  fieldType' <- resolveBangType (fieldType fieldDecl)
  pure
    R.FieldDecl
      { R.fieldSourceSpan = fieldSourceSpan fieldDecl,
        R.fieldNames = map fromParserUnqualifiedName (fieldNames fieldDecl),
        R.fieldMultiplicity = fromParserType <$> fieldMultiplicity fieldDecl,
        R.fieldType = fieldType'
      }

-- | Bind the type variables of a chain of @forall@ telescopes.
-- Each telescope is in the scope of the telescopes before it.
bindForallTelescopes :: [ForallTelescope] -> ResolveM (Binders, [R.ForallTelescope])
bindForallTelescopes telescopes = direct (\() -> foldM step (noBinders, []) telescopes)
  where
    step (scope, acc) telescope = do
      (binderScope, binders') <- extendBinders scope (bindTyVarBinders (forallTelescopeBinders telescope))
      pure (binderScope `joinBinders` scope, acc <> [R.ForallTelescope (forallTelescopeVisibility telescope) binders'])

resolveGadtBody :: GadtBody -> ResolveM R.GadtBody
resolveGadtBody body =
  case body of
    GadtPrefixBody bangTypes ty ->
      R.GadtPrefixBody <$> mapM resolveBangTypePair bangTypes <*> resolveType ty
    GadtRecordBody fields ty ->
      R.GadtRecordBody <$> mapM resolveFieldDecl fields <*> resolveType ty
  where
    resolveBangTypePair (bt, arrowKind) = do
      bt' <- resolveBangType bt
      pure (bt', fromParserArrowKind arrowKind)

resolveType :: Type -> ResolveM R.Type
resolveType ty =
  direct $ \() -> case ty of
    TSourceSpan ann inner -> withPushedSpan ann (resolveType inner)
    TVar name ->
      R.TVar <$> resolveScopedTypeVariableUse name
    TCon name promoted ->
      R.TCon <$> resolveTypeConstructorUse promoted name <*> pure promoted
    -- Without @ListTuplePuns@, a bare @[]@ or @(,)@ is the data constructor.
    TBuiltinCon BuiltinList Unpromoted -> do
      promotion <- punPromotion Unpromoted
      case promotion of
        Promoted -> resolveType (TList Promoted [])
        Unpromoted -> pure (fromParserType ty)
    TBuiltinCon builtin@(BuiltinTuple Boxed _) Unpromoted ->
      fromParserType . TBuiltinCon builtin <$> punPromotion Unpromoted
    TBuiltinCon {} -> pure (fromParserType ty)
    TImplicitParam name inner ->
      R.TImplicitParam name <$> resolveType inner
    TTypeLit {} -> pure (fromParserType ty)
    TStar {} -> pure (fromParserType ty)
    TForall telescope inner -> do
      (binderScope, binders') <- bindTyVarBinders (forallTelescopeBinders telescope)
      inner' <- extendBinders binderScope (resolveType inner)
      pure (R.TForall (R.ForallTelescope (forallTelescopeVisibility telescope) binders') inner')
    TExists binders inner -> do
      (binderScope, binders') <- bindTyVarBinders binders
      inner' <- extendBinders binderScope (resolveType inner)
      pure (R.TExists binders' inner')
    -- A splice gives a list type as the applied constructor @[]@. This form
    -- is a type also without @ListTuplePuns@: a source type cannot apply the
    -- data constructor @[]@ to an argument.
    TApp left@(TBuiltinCon _ Unpromoted) right ->
      R.TApp (fromParserType left) <$> resolveType right
    TApp left right ->
      R.TApp <$> resolveType left <*> resolveType right
    TTypeApp left right ->
      R.TTypeApp <$> resolveType left <*> resolveType right
    TInfix {} -> resolveInfixType ty
    TFun arrowKind left right ->
      R.TFun <$> resolveArrowKind arrowKind <*> resolveType left <*> resolveType right
    TTuple flavor written items -> do
      items' <- mapM resolveType items
      sp <- currentSpan
      promotion <- if flavor == Boxed then punPromotion written else pure written
      syntax <- builtinSyntaxName (typePromotionNamespace promotion) (IdentifierTuple flavor (length items))
      pure (annotateTypeSpan sp (R.TTuple syntax flavor promotion items'))
    TUnboxedSum items ->
      R.TUnboxedSum <$> mapM resolveType items
    TList written items -> do
      items' <- mapM resolveType items
      sp <- currentSpan
      promotion <- punPromotion written
      syntax <- builtinSyntaxName (typePromotionNamespace promotion) IdentifierList
      pure (annotateTypeSpan sp (R.TList syntax promotion items'))
    TParen inner ->
      R.TParen <$> resolveType inner
    TKindSig inner kind ->
      R.TKindSig <$> resolveType inner <*> resolveType kind
    TContext constraints inner ->
      R.TContext <$> mapM resolveType constraints <*> resolveType inner
    TSplice expr ->
      R.TSplice <$> withExpressionQuote False (resolveExpr expr)
    TWildcard -> pure R.TWildcard
    TQuasiQuote {} -> fromParserType ty <$ unhandledSyntax ResolutionNamespaceType "TQuasiQuote"

-- | The promotion of a list or a boxed tuple in a type. Without
-- @ListTuplePuns@, the brackets and the parentheses in a type are the data
-- constructors, as in GHC: @[Int, Bool]@ and @[Int]@ are type-level lists,
-- and the list type is @List Int@.
punPromotion :: TypePromotion -> ResolveM TypePromotion
punPromotion written = do
  puns <- moduleInfoListTuplePuns <$> currentModuleInfo
  pure (if puns then written else Promoted)

resolveArrowKind :: ArrowKind -> ResolveM R.ArrowKind
resolveArrowKind arrowKind =
  direct $ \() -> case arrowKind of
    ArrowUnrestricted -> pure R.ArrowUnrestricted
    ArrowLinear -> pure R.ArrowLinear
    ArrowExplicit ty -> R.ArrowExplicit <$> resolveType ty

resolveTypeSignature :: Type -> ResolveM (Binders, R.Type)
resolveTypeSignature ty =
  direct $ \() -> case ty of
    -- Type signatures may carry span-only 'TSourceSpan' wrappers (see 'typeAnnSpan'); peel
    -- them so we still allocate scoped type variables and advance 'nextLocal'.
    TSourceSpan ann sub -> withPushedSpan ann (resolveTypeSignature sub)
    TForall telescope inner -> do
      (binderScope, binders') <- bindTyVarBinders (forallTelescopeBinders telescope)
      inner' <- extendBinders binderScope (resolveType inner)
      pure (binderScope, R.TForall (R.ForallTelescope (forallTelescopeVisibility telescope) binders') inner')
    _ -> do
      ty' <- resolveType ty
      pure (noBinders, ty')

-- | Give built-in type syntax its span. The resolver drops the span
-- wrappers of the parser, but the type checker reports errors of a tuple or
-- a list type at this span.
annotateTypeSpan :: Maybe SourceSpan -> R.Type -> R.Type
annotateTypeSpan sp = maybe id R.TSourceSpan sp

bindTyVarBinders :: [TyVarBinder] -> ResolveM (Binders, [R.TyVarBinder])
bindTyVarBinders binders =
  direct (\() -> foldM step (noBinders, []) binders)
  where
    step (boundScope, acc) binder = do
      binder' <- extendBinders boundScope (resolveTyVarBinderKind binder)
      entity <- freshLocal
      let boundScope' = bindType (tyVarBinderName binder) entity boundScope
      pure (boundScope', acc <> [binder'])

allocateLocalDeclBinders :: [Decl] -> ResolveM (Map.Map Text Entity, Binders)
allocateLocalDeclBinders decls = do
  fieldScope <- currentScope
  -- A signature names a binder of the group. Only a binding gives a
  -- warning, at the binder.
  mapM_
    (\(span', name) -> warnShadowing span' (unqualifiedNameOccurrence name))
    (concatMap (declBinderCandidates fieldScope) (filter isValueDecl decls))
  (targets, scope) <- foldM (step fieldScope) (Map.empty, noBinders) decls
  -- A local binder hides the fixity of an outer operator with the same
  -- name. Thus, each local binder gets its local fixity or the default.
  let declared = Map.unions (map localDeclFixities decls)
      fixities = Map.union declared (Map.map (const defaultOperatorFixity) targets)
  pure (targets, scope {binderFixities = Map.restrictKeys fixities (Map.keysSet targets)})
  where
    isValueDecl decl =
      case snd (peelDeclSpan decl) of
        DeclValue _ -> True
        _ -> False
    step fieldScope acc decl = foldM addBinder acc (declBinderCandidates fieldScope decl)
    addBinder (targets, scope) (_, name) = do
      entity <- freshLocal
      let key = unqualifiedNameOccurrence name
      pure (Map.insert key entity targets, bindTerm key entity scope)

-- | The term operator fixities that a local declaration group declares.
localDeclFixities :: Decl -> Map.Map Text OperatorFixity
localDeclFixities decl =
  case snd (peelDeclSpan decl) of
    DeclFixity assoc mNamespace mPrec ops
      | mNamespace /= Just IEEntityNamespaceType ->
          Map.fromList [(unqualifiedNameOccurrence op, OperatorFixity assoc (fromMaybe 9 mPrec)) | op <- ops]
    _ -> Map.empty

-- | Collect all term binders introduced by a declaration (handles tuple patterns etc.)
declBinderCandidates :: Scope -> Decl -> [(Maybe SourceSpan, UnqualifiedName)]
declBinderCandidates fieldScope decl =
  let (outerSp, innerDecl) = peelDeclSpan decl
   in case innerDecl of
        DeclValue valueDecl ->
          case valueDecl of
            FunctionBind name _ ->
              let loc = outerSp
               in [(spanStartNameSpan loc (unqualifiedNameOccurrence name), name)]
            PatternBind _ pat _ ->
              let loc = peelPatternSpan pat <|> outerSp
               in collectPatVarBinders fieldScope loc pat
        DeclTypeSig [name] _ ->
          [(spanStartNameSpan outerSp (unqualifiedNameOccurrence name), name)]
        _ -> []

declBinderCandidate :: Decl -> Maybe (Maybe SourceSpan, UnqualifiedName)
declBinderCandidate decl =
  let (outerSp, innerDecl) = peelDeclSpan decl
   in case innerDecl of
        DeclValue valueDecl ->
          case valueDecl of
            FunctionBind name _ ->
              let loc = outerSp
               in Just (spanStartNameSpan loc (unqualifiedNameOccurrence name), name)
            PatternBind _ pat _ ->
              case peelPatternSourceSpan pat of
                PVar name ->
                  let loc =
                        peelPatternSpan pat <|> outerSp
                   in Just (spanStartNameSpan loc (unqualifiedNameOccurrence name), name)
                _ -> Nothing
        DeclTypeSig [name] _ ->
          Just (spanStartNameSpan outerSp (unqualifiedNameOccurrence name), name)
        _ -> Nothing

topLevelTermDefinition :: Scope -> TermDefinition
topLevelTermDefinition scope name =
  Just (lookupTermDefinition (unqualifiedNameOccurrence name) scope)

resolveTermDefinitionAt :: Maybe SourceSpan -> TermDefinition -> UnqualifiedName -> ResolveM R.UnqualifiedName
resolveTermDefinitionAt span' termDefinition name =
  case termDefinition name of
    Just resolved ->
      resolveUnqualifiedNameTo (spanStartNameSpan span' (unqualifiedNameOccurrence name)) ResolutionNamespaceTerm resolved name
    Nothing -> pure (fromParserUnqualifiedName name)

resolveUnqualifiedNameTo :: Maybe SourceSpan -> ResolutionNamespace -> Resolution -> UnqualifiedName -> ResolveM R.UnqualifiedName
resolveUnqualifiedNameTo span' namespace resolved name =
  withResolution span' (IdentifierNamed (R.unqualifiedNameText copy)) namespace resolved $
    \result -> copy {R.unqualifiedNameResolution = Just result}
  where
    -- The text of the copy is the occurrence.
    !copy = fromParserUnqualifiedName name

resolveNameTo :: Maybe SourceSpan -> ResolutionNamespace -> Resolution -> Name -> ResolveM R.Name
resolveNameTo span' namespace resolved name =
  withResolution span' (IdentifierNamed (R.nameText copy)) namespace resolved $
    \result -> copy {R.nameResolution = Just result}
  where
    -- The text of the copy is the occurrence.
    !copy = fromParserName name

-- | A name occurrence with its resolution result.
nameWithResult :: Name -> ResolutionResult -> R.Name
nameWithResult name result =
  (fromParserName name) {R.nameResolution = Just result}

resolveTermUse :: Name -> ResolveM R.Name
resolveTermUse name = do
  target <- currentTermUse name
  resolveTermUseTo target name

-- | 'resolveTermUse' for a name with a known resolution in the scope.
resolveTermUseTo :: Resolution -> Name -> ResolveM R.Name
resolveTermUseTo target name = do
  sp <- currentSpan
  resolved <- closedTermUse sp name target
  resolveNameTo sp ResolutionNamespaceTerm resolved name

-- | Refuse a use of a local binder from outside the operand of the
-- innermost @static@ form. Also refuse a use, in the arrow of a command,
-- of a local binder of the @proc@ expression.
closedTermUse :: Maybe SourceSpan -> Name -> Resolution -> ResolveM Resolution
closedTermUse span' name resolved =
  case resolved of
    Found (EntityLocal localId) -> do
      restricted <- localUsesRestricted
      if restricted then localUse localId else pure resolved
    _ -> pure resolved
  where
    localUse localId = do
      outside <- isStaticOuterLocal localId
      commandLocal <- isCommandLocal (nameOccurrence name) localId
      -- A closed binder from outside the operand is permitted.
      use <- if outside then staticLocalUse span' localId else pure StaticLocalClosed
      pure $
        case use of
          StaticLocalOpen -> NotFound (openStaticOperandMessage (nameOccurrence name))
          _
            | commandLocal -> NotFound ("the arrow of a command cannot use the variable " <> T.unpack (nameOccurrence name) <> ", because the proc expression binds it")
            | otherwise -> resolved

-- | The resolution of a term occurrence: the term of its 'ExactTerm' mark,
-- or the term that the scope gives for its name.
currentTermUse :: Name -> ResolveM Resolution
currentTermUse name =
  direct $ \() -> case exactName name of
    -- The occurrence of a name without a mark is its full text.
    Nothing -> lookupCurrentTerm (nameQualifier name) (nameText name)
    Just global
      | globalNameNamespace global == ResolutionNamespaceTerm -> pure (Found (EntityGlobal global))
      | otherwise -> lookupCurrentTerm (nameQualifier name) (nameOccurrence name)

-- | The span of the token of a name. A name without a span takes the start
-- of the syntax around it, which has the given span.
nameTokenSpan :: Maybe SourceSpan -> Name -> Maybe SourceSpan
nameTokenSpan enclosing name =
  case knownSourceSpan (nameSourceSpan name) of
    Nothing -> spanStartNameSpan enclosing (nameOccurrence name)
    known -> known

-- | Resolve a term name that has its own place in the source, such as an
-- infix operator. The parser gives the name the span of its token. A name
-- without a span takes the start of the enclosing syntax.
resolveTermUseAtName :: Name -> ResolveM R.Name
resolveTermUseAtName name = do
  sp <- currentSpan
  let !nameSpan = nameTokenSpan sp name
  target <- currentTermUse name
  resolved <- closedTermUse nameSpan name target
  resolveNameTo nameSpan ResolutionNamespaceTerm resolved name

-- | Resolve the label of a record field in a record update. A field
-- without a selector function has no term with its label, so the label
-- names it before any term. A local binder cannot be a field, thus the
-- label skips the local binders, as in GHC. For example, the label in
-- @g s\@S { f } = s { f = f }@ names the field and not the pun binder.
--
-- With DuplicateRecordFields, two imported or declared record types can
-- give a label two selectors. GHC then selects the field from the type of
-- the record, as the @_code@ of @go x\@(ResponseError ..) = x { _code = ..
-- }@ in lsp-types, where an import also gives the @_code@ field of
-- @Diagnostic@. The label then gets no resolution, and the type checker
-- selects the data type from the type of the record.
--
-- The same rule applies to two fields that modules declare with
-- NoFieldSelectors. The @value@ fields of @TxOut@ and @SigInput@ in
-- haskoin-core are an example. The resolver does not select one of them.
resolveFieldLabelAtName :: Name -> ResolveM R.Name
resolveFieldLabelAtName name = do
  scope <- currentScope
  info <- currentModuleInfo
  case fieldOnlyCandidates scope name of
    [] -> do
      moduleScope' <- currentModuleScope
      if DuplicateRecordFields `elem` moduleInfoExtensions info && ambiguousTermName moduleScope' name
        then pure (fromParserName name)
        else withScope moduleScope' (resolveTermUseAtName name)
    candidates@((_, entity) : _)
      | all ((== entity) . snd) candidates -> resolveFieldEntityAtName name entity
      | otherwise -> pure (fromParserName name)

-- | Whether a term name can name more than one entity of a scope.
ambiguousTermName :: Scope -> Name -> Bool
ambiguousTermName scope name =
  case nameQualifier name of
    Nothing -> ambiguousIn scope
    Just qualifier -> maybe False ambiguousIn (Map.lookup qualifier (scopeQualifiedModules scope))
  where
    ambiguousIn names = maybe False ((> 1) . Set.size) (Map.lookup (nameOccurrence name) (scopeTermConflicts names))

-- | The fields with the label of a name that modules declare with
-- NoFieldSelectors. A qualified name looks in the scope of its qualifier.
fieldOnlyCandidates :: Scope -> Name -> [(Text, Entity)]
fieldOnlyCandidates scope name =
  case nameQualifier name of
    Nothing -> lookupFieldOnlyCandidates (nameOccurrence name) scope
    Just qualifier -> maybe [] (lookupFieldOnlyCandidates (nameOccurrence name)) (Map.lookup qualifier (scopeQualifiedModules scope))

-- | Resolve a record field label to a field that the scope gives.
resolveFieldEntityAtName :: Name -> Entity -> ResolveM R.Name
resolveFieldEntityAtName name entity = do
  sp <- currentSpan
  let !nameSpan = nameTokenSpan sp name
  resolveNameTo nameSpan ResolutionNamespaceTerm (Found entity) name

resolveInfixExpr :: Expr -> ResolveM R.Expr
resolveInfixExpr expr = do
  scope <- currentScope
  info <- currentModuleInfo
  let chain = flattenInfixExpr expr
      -- LexicalNegation makes a prefix negation bind tighter than all operators.
      chain'
        | moduleInfoLexicalNegation info = chain
        | otherwise = absorbNegations (resolveFixityName scope) splitNegate EInfix chain
  operands <- traverse resolveExpr chain'
  resolveInfixChain R.EInfix operands
  where
    -- An operand that is already an infix chain keeps its tree.
    -- Only a parser-made negation of an application can take more operators.
    splitNegate operand =
      case operand of
        ESourceSpan ann inner -> do
          (rewrap, negated) <- splitNegate inner
          pure (ESourceSpan ann . rewrap, negated)
        ENegate inner
          | not (isInfixOperand inner) -> Just (ENegate, inner)
        _ -> Nothing
    isInfixOperand operand =
      case operand of
        ESourceSpan _ inner -> isInfixOperand inner
        EInfix {} -> True
        _ -> False

-- | Check fixities before resolving the operators. Each operator gets one
-- resolution. An ambiguous chain keeps its left-nested tree and marks the
-- selected operator.
resolveInfixChain :: (a -> R.Name -> a -> a) -> InfixChain Name a -> ResolveM a
-- Most chains have one operator, and its fixity does not change the tree.
resolveInfixChain build (InfixChain left [(op, right)]) =
  (\name -> build left name right) <$> resolveTermUseAtName op
resolveInfixChain build chain = do
  scope <- currentScope
  ambient <- currentSpan
  let ops = prepareInfix (resolveFixityName scope) chain
  case ambiguousInfixOp ops of
    Nothing -> rebuildInfix build <$> traverseOperators resolveOperator ops
    Just ambiguous ->
      buildLeftInfix build <$> traverseOperators (resolveAmbiguousOperator ambient ambiguous) ops
  where
    resolveOperator op = do
      name <- resolveTermUseAtName (resolvedInfixName op)
      pure op {resolvedInfixName = name}
    resolveAmbiguousOperator ambient ambiguous op
      | resolvedInfixIndex op == resolvedInfixIndex ambiguous =
          ambiguousFixityName ambient (resolvedInfixName op)
      | otherwise = resolveTermUseAtName (resolvedInfixName op)

ambiguousFixityName :: Maybe SourceSpan -> Name -> ResolveM R.Name
ambiguousFixityName ambient name = do
  result <-
    resolution
      (knownSourceSpan (nameSourceSpan name) <|> spanStartNameSpan ambient (nameOccurrence name))
      (IdentifierNamed (nameOccurrence name))
      ResolutionNamespaceTerm
      (NotFound "ambiguous fixity")
  pure (nameWithResult name result)

-- | Apply operator fixities to a type chain and keep each promotion.
resolveInfixType :: Type -> ResolveM R.Type
resolveInfixType ty = direct $ \() -> do
  operands <- traverse resolveType (flattenInfix split ty)
  scope <- currentScope
  ambient <- currentSpan
  -- A promoted operator with a tick names a data constructor, thus it has
  -- the fixity of the term.
  let fixityOf (name, promotion) = case promotion of
        Unpromoted -> resolveTypeFixityName scope name
        _ -> resolveFixityName scope name
      operators = prepareInfix fixityOf operands
  case ambiguousInfixOp operators of
    Nothing -> rebuildInfix build <$> traverseOperators resolveOperator operators
    Just ambiguous -> buildLeftInfix build <$> traverseOperators (resolveAmbiguous ambient ambiguous) operators
  where
    split (TInfix left name promotion right) = Just (left, (name, promotion), right)
    split _ = Nothing
    build left (name, promotion) = R.TInfix left name promotion
    resolveOperator operator = do
      let (name, promotion) = resolvedInfixName operator
      resolved <-
        if isTypeVariableOperator promotion name
          then resolveTypeVariableOperator name
          else resolveTypeConstructorUse promotion name
      pure operator {resolvedInfixName = (resolved, promotion)}
    -- A type variable in backticks, as in a `k` b, is a type variable use.
    -- Its binder can be implicit. Thus, an unknown name is not an error.
    isTypeVariableOperator promotion name =
      promotion == Unpromoted && isNothing (nameQualifier name) && nameType name == NameVarId
    resolveTypeVariableOperator name = do
      sp <- currentSpan
      found <- lookupCurrentType Nothing (nameOccurrence name)
      case found of
        NotFound _ -> pure (fromParserName name)
        resolved -> resolveNameTo sp ResolutionNamespaceType resolved name
    resolveAmbiguous ambient ambiguous operator
      | resolvedInfixIndex operator == resolvedInfixIndex ambiguous = do
          let (name, promotion) = resolvedInfixName operator
          result <-
            resolution
              (knownSourceSpan (nameSourceSpan name) <|> spanStartNameSpan ambient (nameOccurrence name))
              (IdentifierNamed (nameOccurrence name))
              (typePromotionNamespace promotion)
              (NotFound "ambiguous fixity")
          pure (nameWithResult name result, promotion)
      | otherwise = resolvedInfixName <$> resolveOperator operator

flattenInfixExpr :: Expr -> InfixChain Name Expr
flattenInfixExpr = flattenInfix split
  where
    split (EInfix left op right) = Just (left, op, right)
    split _ = Nothing

flattenInfixPattern :: Pattern -> InfixChain Name Pattern
flattenInfixPattern = flattenInfix split
  where
    split (PInfix left op right) = Just (left, op, right)
    split _ = Nothing

resolveTypeConstructorUse :: TypePromotion -> Name -> ResolveM R.Name
resolveTypeConstructorUse promotion name =
  direct $ \() -> case promotion of
    Unpromoted ->
      case exactName name of
        -- The occurrence of a name without a mark is its full text.
        Nothing -> lookupCurrentType (nameQualifier name) (nameText name) >>= resolveUnpromoted
        Just global -> case globalNameNamespace global of
          -- A splice can give a data constructor with no promotion mark, as
          -- singletons-th does for @SBox (Box n)@. As in GHC, the
          -- constructor of its exact mark is the use, also if a type has
          -- the same name.
          ResolutionNamespaceTerm -> do
            sp <- currentSpan
            resolveNameTo sp ResolutionNamespaceTerm (Found (EntityGlobal global)) name
          ResolutionNamespaceType -> resolveUnpromoted (Found (EntityGlobal global))
          ResolutionNamespaceModule -> lookupCurrentType (nameQualifier name) (nameOccurrence name) >>= resolveUnpromoted
    -- A promoted constructor of a splice result has an 'ExactTerm' mark.
    Promoted -> do
      sp <- currentSpan
      target <- currentTermUse name
      resolveNameTo sp ResolutionNamespaceTerm target name
  where
    resolveUnpromoted target = do
      sp <- currentSpan
      info <- currentModuleInfo
      case target of
        unresolved@(NotFound _)
          | DataKinds `elem` moduleInfoExtensions info -> do
              promoted <- currentTermUse name
              case promoted of
                NotFound _ -> resolveNameTo sp ResolutionNamespaceType unresolved name
                resolved -> resolveNameTo sp ResolutionNamespaceTerm resolved name
        -- A constructor of a type data declaration is a type name with an
        -- entity of the term namespace. Its use is a promoted constructor.
        resolved@(Found (EntityGlobal global))
          | globalNameNamespace global == ResolutionNamespaceTerm ->
              resolveNameTo sp ResolutionNamespaceTerm resolved name
        resolved -> resolveNameTo sp ResolutionNamespaceType resolved name

typePromotionNamespace :: TypePromotion -> ResolutionNamespace
typePromotionNamespace promotion =
  case promotion of
    Unpromoted -> ResolutionNamespaceType
    Promoted -> ResolutionNamespaceTerm

resolveTypeUseAtName :: Name -> ResolveM R.Name
resolveTypeUseAtName name = do
  sp <- currentSpan
  let !nameSpan = nameTokenSpan sp name
  target <- lookupCurrentType (nameQualifier name) (nameOccurrence name)
  resolveNameTo nameSpan ResolutionNamespaceType target name

resolveScopedTypeVariableUse :: UnqualifiedName -> ResolveM R.UnqualifiedName
resolveScopedTypeVariableUse name = do
  sp <- currentSpan
  resolved <- lookupCurrentType Nothing (unqualifiedNameOccurrence name)
  -- A type variable the scope does not know is left alone: the binder that
  -- would give it a meaning may be implicit, so this is no error.
  case resolved of
    NotFound _ -> pure (fromParserUnqualifiedName name)
    _ -> resolveUnqualifiedNameTo sp ResolutionNamespaceType resolved name

-- | Resolve the constructor names and the field selectors of a constructor
-- declaration, after 'resolveDataConDecl' resolved its types.
resolveDataConDefinitions :: Scope -> Maybe Text -> R.DataConDecl -> ResolveM R.DataConDecl
resolveDataConDefinitions scope firstConstructor dataCon =
  direct (\() -> go Nothing dataCon)
  where
    go ambient current =
      case current of
        R.DataConSourceSpan ann inner -> R.DataConSourceSpan ann <$> go (pushSourceSpan ambient ann) inner
        R.PrefixCon forallVars context name bangTypes ->
          (\name' -> R.PrefixCon forallVars context name' bangTypes) <$> resolveConstructor ambient name
        R.RecordCon forallVars context name fields ->
          R.RecordCon forallVars context <$> resolveConstructor ambient name <*> pure (map resolveFieldSelectors fields)
        R.InfixCon forallVars context lhs name rhs ->
          (\name' -> R.InfixCon forallVars context lhs name' rhs) <$> resolveConstructor ambient name
        R.GadtCon forallVars context names body ->
          (\names' -> R.GadtCon forallVars context names' (resolveGadtFieldSelectors body)) <$> mapM (resolveConstructor ambient) names
        R.TupleCon {} -> pure current
        R.UnboxedSumCon {} -> pure current
        R.ListCon forallVars context _ ->
          R.ListCon forallVars context . matchName (MatchSpan ambient ambient) NameConSym "[]"
            <$> resolution ambient IdentifierList ResolutionNamespaceTerm (Found EntitySyntax)

    resolveConstructor span' name =
      let rendered = R.renderUnqualifiedName name
       in withResolution
            (spanStartNameSpan span' rendered)
            (IdentifierNamed rendered)
            ResolutionNamespaceTerm
            (lookupTermDefinition rendered scope)
            (\result -> name {R.unqualifiedNameResolution = Just result})

    resolveGadtFieldSelectors body =
      case body of
        R.GadtRecordBody fields result -> R.GadtRecordBody (map resolveFieldSelectors fields) result
        _ -> body

    -- A duplicate record field, and a field that a module declares with
    -- NoFieldSelectors, has a selector with its own name. The field binder
    -- gets that selector, so the type checker and the desugarer use the
    -- same name. A field of a declaration quote is local to the quote, and
    -- the change of the quote gives it a new name. Thus the field binder gets
    -- the local entity. Other field binders keep no resolution.
    resolveFieldSelectors field =
      field {R.fieldNames = map (resolveFieldSelector (knownSourceSpan (R.fieldSourceSpan field))) (R.fieldNames field)}

    resolveFieldSelector span' name =
      let rendered = R.renderUnqualifiedName name
          ownSelector constructor =
            Map.lookup (fieldSelectorName rendered constructor) (scopeTerms scope)
              <|> Map.lookup (fieldOnlyName rendered constructor) (scopeTerms scope)
          quotedField =
            case Map.lookup rendered (scopeTerms scope) of
              Just entity@(EntityLocal _) -> Just entity
              _ -> Nothing
       in case (firstConstructor >>= ownSelector) <|> quotedField of
            Just entity ->
              name {R.unqualifiedNameResolution = Just (ResolutionOk (Resolved (spanStartNameSpan span' rendered) (IdentifierNamed rendered) ResolutionNamespaceTerm entity))}
            Nothing -> name
