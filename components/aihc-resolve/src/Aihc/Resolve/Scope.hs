{-# LANGUAGE OverloadedStrings #-}

module Aihc.Resolve.Scope
  ( Scope (..),
    OperatorFixity (..),
    ModuleExports,
    Exports,
    ExportEntry (..),
    exportsEntries,
    exportsFromEntries,
    ExportTables (..),
    exportsTables,
    exportsFromTables,
    exportedTerms,
    exportedTypes,
    exportedMemberNames,
    Builtins (..),
    builtins,
    builtinTerm,
    builtinType,
    moduleExportsFromList,
    moduleExportsWithOrigins,
    sharedModuleExports,
    moduleExportKeys,
    lookupModuleExport,
    modulesExporting,
    filterModuleExports,
    isTermNamespace,
    ModuleKey (..),
    collectModuleExports,
    collectModuleExportsWithDeps,
    collectUnitExports,
    bootScopesOnly,
    moduleDeclarationExports,
    resolveExportList,
    resolveModuleExportList,
    UnitExports (..),
    collectUnitScopes,
    ResolvedExport (..),
    resolvedExportTerm,
    exportedLocalNames,
    moduleScope,
    ModuleScopes,
    moduleScopes,
    moduleScopeWithTopLevel,
    moduleGroupScopes,
    moduleKey,
    matchingModuleScopes,
    matchingModuleEntries,
    matchingBootEntries,
    lookupBootScope,
    lookupExportScope,
    ImportMatch (..),
    importMatches,
    moduleImportMatches,
    isSourceImport,
    filterImportSpec,
    lookupImportedModule,
    emptyScope,
    isEmptyScope,
    unionScope,
    DeclExports (..),
    declExportedNames,
    insertTerm,
    insertType,
    Binders (..),
    noBinders,
    isNoBinders,
    joinBinders,
    withBinders,
    bindTerm,
    termBinder,
    bindType,
    lookupTerm,
    lookupType,
    lookupTermDefinition,
    lookupTypeDefinition,
    typeFamilyHeadName,
    combineScope,
    lookupFixity,
    defaultOperatorFixity,
    resolveTermName,
    resolveTermOccurrence,
    resolveTypeName,
    resolveTypeOccurrence,
    resolveFixityName,
    resolveTypeFixityName,
    collectPatVarBinders,
    recordWildcardFieldNames,
    importItemTypeName,
    allTypeMembers,
    fieldSelectorName,
    isFieldSelectorOf,
    fieldOnlyName,
    lookupFieldOnlyCandidates,
    declarationFirstConstructor,
  )
where

import Aihc.Parser.Syntax
  ( ExportSpec (..),
    IEBundledMember (..),
    IEBundledNamespace (..),
    ImportDecl (..),
    Module (..),
    Name (..),
    moduleExports,
  )
import Aihc.Resolve.Scope.Builtins (Builtins (..), builtinTerm, builtinType, builtins)
import Aihc.Resolve.Scope.DeclExports
  ( DeclExports (..),
    declExportedNames,
    declarationFirstConstructor,
    typeFamilyHeadName,
  )
import Aihc.Resolve.Scope.ExportList (exportedScopeFor)
import Aihc.Resolve.Scope.Import (filterImportSpec, importItemTypeName, moduleImportsImplicitPrelude)
import Aihc.Resolve.Scope.Member
  ( allTypeMembers,
    associatedTypeMembers,
    isAssociatedType,
    isTermNamespace,
  )
import Aihc.Resolve.Scope.ModuleExports
  ( ExportEntry (..),
    ExportTables (..),
    Exports (..),
    ImportMatch (..),
    ModuleExports (..),
    ModuleKey (..),
    bootScopesOnly,
    exportedMemberNames,
    exportedTerms,
    exportedTypes,
    exportsEntries,
    exportsFromEntries,
    exportsFromTables,
    exportsTables,
    filterModuleExports,
    importMatches,
    isSourceImport,
    lookupBootScope,
    lookupExportScope,
    lookupImportedModule,
    lookupModuleExport,
    matchingBootEntries,
    matchingModuleEntries,
    matchingModuleScopes,
    moduleExportKeys,
    moduleExportsFromList,
    moduleExportsFromScopes,
    moduleExportsWithOrigins,
    moduleKey,
    modulesExporting,
    sharedModuleExports,
  )
import Aihc.Resolve.Scope.ModuleScopes (ModuleScopes (..), moduleGroupScopes, moduleImportMatches, moduleScope, moduleScopeWithTopLevel, moduleScopes)
import Aihc.Resolve.Scope.Names
  ( Binders (..),
    OperatorFixity (..),
    Scope (..),
    bindTerm,
    bindType,
    collectPatVarBinders,
    combineScope,
    defaultOperatorFixity,
    emptyScope,
    fieldOnlyName,
    fieldSelectorName,
    insertTerm,
    insertType,
    isEmptyScope,
    isFieldSelectorOf,
    isNoBinders,
    joinBinders,
    lookupFieldOnlyCandidates,
    lookupFixity,
    lookupTerm,
    lookupTermDefinition,
    lookupType,
    lookupTypeDefinition,
    noBinders,
    recordWildcardFieldNames,
    resolveFixityName,
    resolveTermName,
    resolveTermOccurrence,
    resolveTypeFixityName,
    resolveTypeName,
    resolveTypeOccurrence,
    termBinder,
    unionScope,
    withBinders,
  )
import Aihc.Resolve.Span (peelExportSpecSpan, spanStartNameSpan)
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.Char (isUpper)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

collectModuleExports :: [ModuleUnit] -> ModuleExports
collectModuleExports = collectModuleExportsWithDeps mempty

-- | Extract interfaces for a compilation unit while allowing its explicit
-- export lists to re-export names supplied by predecessor units.
--
-- A module's exported scope is built from what it declares and what it
-- imports. When no module of the unit imports another, one pass over the
-- modules is exact, because every import is already in @depExports@.
--
-- A unit whose modules do import each other needs a fixed point: the first
-- pass sees a sibling's scope as empty. The fixed point only changes the
-- scopes of the modules of this unit. The scopes of the dependencies stay
-- as the caller gave them. The loop thus holds the local scopes alone and
-- compares only those. A comparison of the dependency scopes finds no
-- difference, and they are much more numerous than the local scopes.
collectModuleExportsWithDeps :: ModuleExports -> [ModuleUnit] -> ModuleExports
collectModuleExportsWithDeps depExports packageModules = unitExports (collectUnitScopes depExports packageModules [])

-- | What 'collectUnitScopes' finds for a unit.
data UnitExports = UnitExports
  { -- | The exports of the modules of the unit.
    unitExports :: ModuleExports,
    -- | The boot scopes of the boot files.
    unitBootScopes :: Map.Map ModuleKey Scope,
    -- | The scopes of each module of the unit, in the order of the modules.
    -- The exports come from them. The resolution of the module uses them
    -- again, because the merge of the imports is a large part of its cost.
    unitModuleScopes :: [ModuleScopes]
  }

-- | The exports of the modules of a unit, and the boot scopes of the given
-- boot files. Each boot file is a module unit with the name of its real
-- module. The boot scopes are a separate result, because they must not go
-- to the units above this one.
--
-- A boot file can import a module of the unit, and a module of the unit
-- can import a boot file. Thus, the boot scopes are part of the fixed
-- point.
collectUnitExports :: ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> (ModuleExports, Map.Map ModuleKey Scope)
collectUnitExports depExports packageModules bootModules =
  (unitExports found, unitBootScopes found)
  where
    found = collectUnitScopes depExports packageModules bootModules

-- | The exports of 'collectUnitExports', and the scopes of the modules.
collectUnitScopes :: ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> UnitExports
collectUnitScopes depExports packageModules bootModules
  | not hasCycle = exportScopes emptyLocalScopes Map.empty
  | otherwise = closeExports emptyLocalScopes Map.empty
  where
    hasCycle = not (null bootModules) || any importsSibling packageModules
    siblingNames =
      Set.fromList [moduleKey modu | ModuleUnit {moduleUnitAst = modu} <- packageModules]
    importsSibling ModuleUnit {moduleUnitExtensions = extensions, moduleUnitAst = modu} =
      any ((`Set.member` siblingNames) . importDeclModule) (moduleImports modu)
        || (moduleImportsImplicitPrelude extensions modu && Set.member "Prelude" siblingNames)

    emptyLocalScopes =
      moduleExportsFromScopes
        [ (exportKey package modu, emptyScope)
        | ModuleUnit {moduleUnitPackage = package, moduleUnitAst = modu} <- packageModules
        ]

    -- The exported scope of every module and boot file of the unit, each
    -- read against the scopes in hand for its siblings.
    exportScopes localScopes bootScopes =
      let exports = localScopes <> bootScopesOnly bootScopes <> depExports
          scopesOf ModuleUnit {moduleUnitPackage = package, moduleUnitExtensions = extensions, moduleUnitAst = modu} =
            (moduleScopes package exports extensions modu) {scopesInCycle = hasCycle}
          scopeOf unit scopes =
            (exportKey (moduleUnitPackage unit) (moduleUnitAst unit), exportedScope scopes)
          packageScopes = map scopesOf packageModules
       in UnitExports
            { unitExports = moduleExportsFromScopes (zipWith scopeOf packageModules packageScopes),
              unitBootScopes = Map.fromList [scopeOf unit (scopesOf unit) | unit <- bootModules],
              unitModuleScopes = packageScopes
            }

    closeExports localScopes bootScopes =
      let next = exportScopes localScopes bootScopes
       in if unitExports next == localScopes && unitBootScopes next == bootScopes
            then next
            else closeExports (unitExports next) (unitBootScopes next)

    exportKey package modu = ModuleKey package (moduleKey modu)

-- | The top-level names that one module makes visible to other modules,
-- each tagged with the namespace that an export item would have to pick to
-- name it: its values, data constructors, record selectors and class
-- methods in the term namespace, its type constructors, classes and
-- synonyms in the type namespace.
--
-- The tag matters because an export item names one namespace and not the
-- other: in @module M (X) where data X = X@ the item names the type
-- constructor alone, and @module M (X(X))@ is what also names the data
-- constructor.
--
-- A name counts when the export list of the module resolves it to a
-- definition in that same module; a module without an export list exports
-- every top-level name, which 'exportedScope' has already worked out. The
-- result is 'Nothing' when the map holds no scope for the module, which a
-- caller must read as \"assume every name is exported\".
exportedLocalNames :: Package -> Text -> ModuleExports -> Maybe (Set (ResolutionNamespace, Text))
exportedLocalNames package name exports =
  localNames <$> lookupExportScope (ModuleKey package name) exports
  where
    localNames scope =
      Set.fromList
        [ (namespace, globalNameText global)
        | (namespace, entries) <-
            [ (ResolutionNamespaceTerm, scopeTerms scope),
              (ResolutionNamespaceType, scopeTypes scope)
            ],
          EntityGlobal global <- Map.elems entries,
          globalNamePackage global == packageId package,
          globalNameModule global == name
        ]

exportedScope :: ModuleScopes -> Scope
exportedScope scopes =
  exportedScopeFor scopes (moduleExports (scopesModule scopes))

-- | The identities and relationships of declarations in this module.
-- Imports supply facts for record wildcard patterns, but do not become declarations.
moduleDeclarationExports :: ModuleExports -> ModuleUnit -> Exports
moduleDeclarationExports exports (ModuleUnit package extensions modu _ _ _) =
  Exports (exportedScopeFor (moduleScopes package exports extensions modu) Nothing)

-- | One export item, its entities, any complete module exports, and its
-- errors. Module keys retain the source of an import alias.
--
-- An item can select no entity and be valid: @module X@ can name an import
-- that gives no names. Thus, read the errors, not the selection, to know
-- whether the item is valid.
data ResolvedExport = ResolvedExport
  { resolvedExportSpec :: ExportSpec,
    resolvedExportScope :: Exports,
    resolvedExportModules :: [ModuleKey],
    -- | The errors of the item: a name that is not in scope or that is
    -- ambiguous, and a @module X@ item that names no module in scope.
    resolvedExportErrors :: [ResolveError]
  }

-- | Resolve each explicit export item in source order.
-- The caller must include the unit's exports and its dependency exports.
--
-- Give the final exports of the unit. The errors are only correct when the
-- scopes of all the modules of the unit are complete.
resolveExportList :: ModuleExports -> ModuleUnit -> Maybe [ResolvedExport]
resolveExportList exports (ModuleUnit package extensions modu _ _ _) =
  resolveModuleExportList (moduleScopes package exports extensions modu)

-- | 'resolveExportList' for a module with known scopes.
resolveModuleExportList :: ModuleScopes -> Maybe [ResolvedExport]
resolveModuleExportList scopes@ModuleScopes {scopesPackage = package, scopesExports = exports, scopesExtensions = extensions, scopesModule = modu, scopesTopLevel = visibleScope} =
  map resolve <$> moduleExports modu
  where
    select = exportedScopeFor scopes
    resolve spec =
      let scope = select (Just [spec])
       in ResolvedExport spec (Exports scope) (completeModules spec scope) (exportItemErrors spec)
    moduleQualifiers =
      Set.fromList
        ( moduleKey modu
            : [fromMaybe (importDeclModule imp) (importDeclAs imp) | imp <- moduleImports modu]
              <> ["Prelude" | moduleImportsImplicitPrelude extensions modu]
        )
    exportItemErrors spec =
      case peelExportSpecInner spec of
        ExportModule _ qualifier
          | qualifier `Set.member` moduleQualifiers -> []
          | otherwise -> [resolveErrorAt (spanStartNameSpan itemSpan qualifier) (IdentifierNamed qualifier) ResolutionNamespaceModule "not imported"]
        ExportVar _ _ name -> nameErrors ResolutionNamespaceTerm name
        ExportAbs _ (Just namespace) name
          | isTermNamespace namespace -> nameErrors ResolutionNamespaceTerm name
        ExportAbs _ _ name -> nameErrors ResolutionNamespaceType name
        ExportAll _ _ name -> nameErrors ResolutionNamespaceType name
        ExportWith _ _ name members -> withMemberErrors name members
        ExportWithAll _ _ name _ members -> withMemberErrors name members
        ExportSourceSpan _ _ -> []
      where
        itemSpan = peelExportSpecSpan spec
        -- The members are only checked when the type or class resolves.
        withMemberErrors name members =
          case nameErrors ResolutionNamespaceType name of
            [] -> concatMap (memberErrors name) (filter (not . isVisibleMember) members)
            errors -> errors
          where
            -- Almost all members are members of the type in the visible
            -- scope. Only the other members need all the scopes.
            isVisibleMember member =
              ieBundledMemberNamespace member /= Just IEBundledNamespaceType && (text `Set.member` visibleMembers || isVisibleConstructor text)
              where
                text = nameOccurrence (ieBundledMemberName member)
            -- An item can bundle a pattern synonym with a type.
            isVisibleConstructor text = isConstructorName text && Map.member text (scopeTerms visibleScope)
            visibleMembers = Set.fromList (allTypeMembers (nameOccurrence name) visibleScope)
        memberErrors name member
          | memberText `elem` typeMembers = []
          | isAssociatedType (nameOccurrence name) memberScope memberText = []
          | isTypeMember = [memberError]
          | isConstructorName memberText = [memberError | not (any (Map.member memberText . scopeTerms) memberScopes)]
          | any (Set.member memberText) recordFieldNames = []
          | otherwise = [memberError]
          where
            memberName = ieBundledMemberName member
            memberText = nameOccurrence memberName
            isTypeMember = ieBundledMemberNamespace member == Just IEBundledNamespaceType
            -- A member with the type keyword is an associated type, or a
            -- constructor of the type at the type level, as GHC accepts.
            typeMembers
              | isTypeMember =
                  associatedTypeMembers (nameOccurrence name) memberScope
                    <> Map.findWithDefault [] (nameOccurrence name) (scopeConstructors memberScope)
              | otherwise = allTypeMembers (nameOccurrence name) memberScope
            memberError =
              resolveErrorAt
                (knownSourceSpan (nameSourceSpan memberName) <|> spanStartNameSpan itemSpan memberText)
                (IdentifierNamed memberText)
                (if isTypeMember then ResolutionNamespaceType else ResolutionNamespaceTerm)
                ("not a constructor, field, or method of " <> T.unpack (nameOccurrence name))
        nameErrors namespace name =
          let resolution =
                case namespace of
                  ResolutionNamespaceType -> resolveTypeName visibleScope name
                  _ -> resolveTermName visibleScope name
              rendered = maybe "" (<> ".") (nameQualifier name) <> nameOccurrence name
           in case resolution of
                Found _ -> []
                NotFound message -> [resolveErrorAt (spanStartNameSpan itemSpan rendered) (IdentifierNamed rendered) namespace message]
    -- The members of a type or class can be in scope unqualified or only
    -- qualified. A check of the members reads all the scopes.
    memberScope = List.foldl' unionScope visibleScope qualifiedScopes
    -- A search for a name in each scope costs less than a union of the
    -- terms of all the scopes.
    memberScopes = visibleScope : qualifiedScopes
    qualifiedScopes = Map.elems (scopeQualifiedModules visibleScope)
    -- A record field in scope can be a field of a pattern synonym, which an
    -- item can bundle with a type.
    recordFieldNames = map (Set.fromList . concat . Map.elems . scopeRecordFields) memberScopes
    -- A capitalized name or an operator that starts with a colon can be a
    -- pattern synonym, which an item can bundle with a type.
    isConstructorName text =
      case T.uncons text of
        Just (first, _) -> isUpper first || first == ':'
        Nothing -> False
    peelExportSpecInner (ExportSourceSpan _ inner) = peelExportSpecInner inner
    peelExportSpecInner other = other
    completeModules (ExportSourceSpan _ inner) scope = completeModules inner scope
    completeModules (ExportModule _ qualifier) scope =
      List.nub
        [ key
        | (key, origin) <- candidates qualifier,
          not (Set.null (entities origin)),
          entities origin `Set.isSubsetOf` entities scope
        ]
    completeModules _ _ = []
    entities scope = Set.fromList (Map.elems (scopeTerms scope) <> Map.elems (scopeTypes scope))
    candidates qualifier =
      concat
        [ unique (matchingModuleEntries package (importDeclPackage imp) (importDeclModule imp) exports)
        | imp <- moduleImports modu,
          fromMaybe (importDeclModule imp) (importDeclAs imp) == qualifier
        ]
        <> [(ModuleKey package (moduleKey modu), select Nothing) | qualifier == moduleKey modu]
        <> ( if qualifier == "Prelude" && moduleImportsImplicitPrelude extensions modu
               then unique (matchingModuleEntries package Nothing "Prelude" exports)
               else []
           )
    unique [entry] = [entry]
    unique _ = []

-- | The term entity that one export item gives to a name. A member that
-- the item bundles is such a name.
resolvedExportTerm :: ResolvedExport -> Text -> Maybe Entity
resolvedExportTerm export name =
  let Exports scope = resolvedExportScope export
   in Map.lookup name (scopeTerms scope)
