{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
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
  ( DataFamilyInst (..),
    Decl (..),
    ExportSpec (..),
    Extension (..),
    IEBundledMember (..),
    IEBundledNamespace (..),
    ImportDecl (..),
    Module (..),
    Name (..),
    moduleExports,
  )
import Aihc.Resolve.Scope.Builtins (Builtins (..), builtinTerm, builtinType, builtins, withSyntaxScopes)
import Aihc.Resolve.Scope.DeclExports
  ( DeclExports (..),
    declExportedNames,
    declarationFirstConstructor,
    topLevelScope,
    topLevelScopeAmong,
    typeFamilyHeadName,
    typeHeadName,
  )
import Aihc.Resolve.Scope.Import (filterImportSpec, importItemTypeName, importQualifier, isQualifiedImport, moduleImportsImplicitPrelude)
import Aihc.Resolve.Scope.Member
  ( allTypeMembers,
    allTypeMembersAmong,
    associatedTypeMembers,
    exportBundledMemberName,
    hiddenTypeMembers,
    isAssociatedType,
    isTermNamespace,
    isTypeDataEntity,
    listedMethodClasses,
    methodClasses,
    repeatsName,
    selectKeysAmong,
    selectTypeWithMembers,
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
    importMatchesScope,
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
    filterScopeByNames,
    hasSelectorName,
    insertQualifiedModule,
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
    mergeNames,
    noBinders,
    recordWildcardFieldNames,
    resolveFixityName,
    resolveTermName,
    resolveTermOccurrence,
    resolveTypeFixityName,
    resolveTypeName,
    resolveTypeOccurrence,
    termBinder,
    unionConstructors,
    unionScope,
    withBinders,
    withoutConflicts,
  )
import Aihc.Resolve.Span (peelDeclSpan, peelExportSpecSpan, spanStartNameSpan)
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Data.Char (isUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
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

-- | The names of all the items of an export list.
--
-- Two items can give different fields with one label. The module @Chart@
-- of chart-svg exports @module Chart.Style@ and @module Chart.Hud@, and the
-- two modules have a record with a field @size@. The label names only one of
-- the fields. Thus each of the fields also gets the name from
-- 'fieldSelectorName', as the duplicate fields of one module have.
exportItemScopes :: [ExportedItem] -> Scope
exportItemScopes items
  | null duplicateLabels = exported
  | otherwise = exported {scopeTerms = scopeTerms exported `Map.union` Map.fromList duplicates}
  where
    -- The items have no conflicts and no qualified scopes that the exports
    -- need, and 'exportedScopeFor' finds the classes of the methods.
    exported =
      emptyScope
        { scopeTerms = List.foldl' (addNamed termOf scopeTerms) Map.empty items,
          scopeTypes = List.foldl' (addNamed typeOf scopeTypes) Map.empty items,
          scopeConstructors = List.foldl' addConstructors Map.empty scopes,
          scopeRecordFields = Map.unionsWith mergeNames (map scopeRecordFields scopes),
          scopeMethods = Map.unions (map scopeMethods scopes),
          scopeAssociatedTypes = Map.unions (map scopeAssociatedTypes scopes),
          scopeFixities = List.foldl' (addNamed termOf scopeFixities) Map.empty items,
          scopeTypeFixities = List.foldl' (addNamed typeOf scopeTypeFixities) Map.empty items
        }
    -- Only an item with members can have more facts than one name and its
    -- fixity.
    scopes = [scope | ExportedScope scope <- items]
    termOf item = case item of
      ExportedTerm name source -> Just (name, source)
      _ -> Nothing
    typeOf item = case item of
      ExportedType name source -> Just (name, source)
      _ -> Nothing
    addNamed :: (ExportedItem -> Maybe (Text, Scope)) -> (Scope -> Map.Map Text value) -> Map.Map Text value -> ExportedItem -> Map.Map Text value
    addNamed nameOf entries found item = case item of
      ExportedScope scope -> addEntries found (entries scope)
      _ -> case nameOf item of
        Just (name, source) | Just entry <- Map.lookup name (entries source) -> Map.insertWith (\_ known -> known) name entry found
        _ -> found
    -- The same as 'Map.union'. The names of one type are few, and an
    -- insertion of each one costs less than a split of the exports.
    addEntries :: Map.Map Text value -> Map.Map Text value -> Map.Map Text value
    addEntries found new
      | Map.null found = new
      | Map.size new <= 8 = Map.foldlWithKey' (\known name entry -> if Map.member name known then known else Map.insert name entry known) found new
      | otherwise = found `Map.union` new
    -- The first item that gives a type name gives the type of the exports.
    addConstructors constructors item =
      unionConstructors (scopeTypes exported) constructors (scopeTypes item) (scopeConstructors item)
    duplicates = [(fieldSelectorName label constructor, entity) | (label, constructor, entity) <- fields (const True), label `Set.member` duplicateLabels]
    duplicateLabels = Set.fromList [label | (label, _, _) <- fields isDuplicate]
    isDuplicate (label, entity) = Map.lookup label (scopeTerms exported) /= Just entity
    -- The names of the selectors are the last check, because each one is a
    -- new text.
    fields wanted =
      [ (label, constructor, entity)
      | item <- scopes,
        (constructor, labels) <- Map.toList (scopeRecordFields item),
        label <- labels,
        Just entity <- [Map.lookup label (scopeTerms item)],
        wanted (label, entity),
        all ((`Map.notMember` scopeTerms item) . ($ constructor) . ($ label)) [fieldSelectorName, fieldOnlyName]
      ]

-- | The exported names of one namespace: all names, the names of the module,
-- and the names of other modules.
data ExportedNames = ExportedNames
  { allNames :: !(Map.Map Text Entity),
    ownNames :: Map.Map Text Entity,
    importedNames :: Map.Map Text Entity
  }

-- | What one export item gives. Most items name one term or one type, and
-- they need no scope of their own.
data ExportedItem
  = -- | The term with this name in the scope.
    ExportedTerm !Text Scope
  | -- | The type with this name in the scope, without members.
    ExportedType !Text Scope
  | ExportedScope Scope

-- | The terms, the types, the constructors and the record fields that some
-- items of an export list give, if each item names a declaration of the
-- module.
data OwnItems = OwnItems !(Map.Map Text Entity) !(Map.Map Text Entity) !(Map.Map Text [Text]) !(Map.Map Text [Text])

-- | The term entity that one export item gives to a name. A member that
-- the item bundles is such a name.
resolvedExportTerm :: ResolvedExport -> Text -> Maybe Entity
resolvedExportTerm export name =
  let Exports scope = resolvedExportScope export
   in Map.lookup name (scopeTerms scope)

exportedScopeFor :: ModuleScopes -> Maybe [ExportSpec] -> Scope
exportedScopeFor ModuleScopes {scopesPackage = package, scopesModule = modu, scopesOwn = ownScope, scopesImported = imported, scopesTopLevel = topLevel, scopesImports = importScopes, scopesTypeImports = typeImports, scopesHiddenTypes = hiddenTypes, scopesImplicitPrelude = implicitPrelude, scopesInCycle = inCycle, scopesPlainOwn = plainOwn} =
  \case
    Nothing ->
      let families = instanceFamilies ownScope
          exported = ownScope {scopeTypes = Map.union (scopeTypes ownScope) families}
       in if plainOwn && Map.null families
            then -- The module declares no class and gives no imported name.
              withoutConflicts ownScope {scopeMethodClasses = Map.empty}
            else withExportedMethodClasses (splitNames (scopeTerms exported)) (splitNames (scopeTypes exported)) (withoutConflicts exported)
    Just specs
      | not inCycle,
        Just own <- ownItems specs ->
          own
    Just specs ->
      let items = exportItemScopes (concatMap exportedItems specs)
          -- The next steps do not change the types and the terms.
          terms = splitNames (scopeTerms items)
          types = splitNames (scopeTypes items)
          termSources = memberSources terms
          typeSources = memberSources types
       in withExportedMethodClasses terms types
            . withoutConflicts
            . withPatternSynonymFields termSources
            . withSeparatelyExportedFields typeSources
            . withSeparatelyExportedAssociatedTypes typeSources
            $ withSeparatelyExportedMethods typeSources items
  where
    -- Most modules export only names that they declare, and most modules
    -- declare no class. Then one walk of the items gives the exports. The
    -- result is the same as from 'exportItemScopes' and the steps after it.
    -- The result is 'Nothing' if an item needs these steps.
    ownItems specs
      | plainOwn && not inCycle = ownItemsScope <$> foldM addOwnItem (OwnItems Map.empty Map.empty Map.empty Map.empty) specs
      | otherwise = Nothing
    ownItemsScope (OwnItems terms types constructors recordFields)
      -- Each constructor with fields is in the exports with all its fields.
      | Map.size recordFields == Map.size (scopeRecordFields ownScope) = exported
      -- The items can give a field without its constructor.
      | otherwise = withPatternSynonymFields [(ownScope, terms)] (withSeparatelyExportedFields [(ownScope, types)] exported)
      where
        exported =
          emptyScope
            { scopeTerms = terms,
              scopeTypes = types,
              scopeConstructors = constructors,
              scopeRecordFields = recordFields,
              scopeFixities = fixitiesOf terms (scopeFixities ownScope),
              scopeTypeFixities = fixitiesOf types (scopeTypeFixities ownScope)
            }
    fixitiesOf names fixities
      | Map.null fixities = Map.empty
      | otherwise = Map.intersection fixities names
    addOwnItem found spec =
      case spec of
        ExportSourceSpan _ inner -> addOwnItem found inner
        ExportVar _ _ name -> addOwnTerm found name
        ExportAbs _ (Just namespace) name
          | isTermNamespace namespace -> addOwnTerm found name
        ExportAbs _ _ name -> addOwnType found name
        ExportAll _ _ name -> addOwnType found name >>= (`addOwnConstructors` nameOccurrence name)
        _ -> Nothing
    addOwnTerm (OwnItems terms types constructors recordFields) name
      | isOwnSpelling name,
        Just entity <- Map.lookup (nameOccurrence name) (scopeTerms ownScope) =
          Just (OwnItems (Map.insert (nameOccurrence name) entity terms) types constructors recordFields)
      | otherwise = Nothing
    addOwnType (OwnItems terms types constructors recordFields) name
      | isOwnSpelling name,
        Just entity <- Map.lookup (nameOccurrence name) (scopeTypes ownScope) =
          Just (OwnItems terms (Map.insert (nameOccurrence name) entity types) constructors recordFields)
      | otherwise = Nothing
    addOwnConstructors found@(OwnItems terms types constructors recordFields) name =
      case Map.lookup name (scopeConstructors ownScope) of
        -- A type synonym has no constructors.
        Nothing -> Just found
        Just names
          | Map.member name constructors -> Nothing
          | otherwise ->
              Just (List.foldl' addOwnConstructor (OwnItems terms types (Map.insert name names constructors) recordFields) names)
    addOwnConstructor (OwnItems terms types constructors recordFields) constructor =
      case Map.lookup constructor (scopeRecordFields ownScope) of
        Nothing -> OwnItems (addMember terms constructor) types constructors recordFields
        Just labels -> OwnItems (List.foldl' addMember (addMember terms constructor) labels) types constructors (Map.insert constructor labels recordFields)
    addMember terms name = maybe terms (\entity -> Map.insert name entity terms) (Map.lookup name (scopeTerms ownScope))

    -- Each exported method keeps its class, also when the exports do not
    -- give the class. For example, @module Grow (grow) where import Cls@
    -- exports the method grow without its class. A qualified import, as in
    -- @module Grow (Q.grow) where import qualified Cls as Q@, gives the
    -- class of the method too. The exports keep only the
    -- entries that their method lists do not give.
    withExportedMethodClasses terms types scope =
      scope
        { scopeMethodClasses =
            Map.fromList
              [ entry
              | entry@(method, _) <- ownEntries <> importedEntries,
                Map.notMember method listed
              ]
        }
      where
        listed = listedMethodClasses scope
        ownEntities = Map.elems (ownNames terms) <> Map.elems (ownNames types)
        importedEntities = Map.elems (importedNames terms) <> Map.elems (importedNames types)
        ownClasses = methodClasses ownScope
        -- Most modules declare no class. Then no own entity has a class.
        ownEntries
          | Map.null ownClasses = []
          | otherwise = [(member, resolvedClass) | member <- ownEntities, Just resolvedClass <- [Map.lookup member ownClasses]]
        -- Most modules export only their own names. Then the methods of the
        -- imports are not necessary.
        importedEntries
          | null importedEntities = []
          | otherwise = concatMap (exportedClasses (Set.fromList importedEntities)) (ownScope : implicitPrelude : map importScopeFull importScopes)
        -- The entries of the exported entities only. A union of all the
        -- entries of the imports is much larger. An import list can remove
        -- the class of a method, thus the full exports of each import give
        -- the classes.
        exportedClasses entities source =
          memberClasses scopeAssociatedTypes scopeTypes
            <> memberClasses scopeMethods scopeTerms
            <> Map.toList (Map.restrictKeys (scopeMethodClasses source) entities)
          where
            memberClasses memberLists entries =
              [ (member, resolvedClass)
              | (className, names) <- Map.toList (memberLists source),
                name <- names,
                Map.member name (entries scope),
                Just member <- [Map.lookup name (entries source)],
                Map.lookup name (entries scope) == Just member,
                Just resolvedClass <- [Map.lookup className (scopeTypes source)]
              ]
    -- A class and its methods have the same defining module. Thus, the own
    -- scope has the class of each method that the module declares.
    isOwnEntity entity =
      case entity of
        EntityGlobal global -> globalNameModule global == moduleKey modu && globalNamePackage global == packageId package
        _ -> False

    -- The class of a method and the members of a type depend on the module
    -- that declares the name.
    splitNames names = ExportedNames names own others
      where
        (own, others) = Map.partition isOwnEntity names

    -- The scopes that can give members to the exported names, each with the
    -- names that it can add members to. The own scope has all the members of
    -- the own types and constructors, but a module of an import cycle can
    -- add members to an own type. Thus, almost always only an imported name
    -- can have members in the other scopes. Most modules export no imported
    -- name. Then the facts of the imports are not necessary.
    memberSources names
      | importsOwnType =
          (availableScope, allNames names)
            : [ (qualified, candidates)
              | (qualified, hasOwnType) <- qualifiedSources,
                let candidates = if hasOwnType then allNames names else importedNames names,
                not (Map.null candidates)
              ]
      | Map.null (importedNames names) = [(ownScope, ownNames names)]
      | otherwise = (ownScope, ownNames names) : (availableScope, importedNames names) : [(qualified, importedNames names) | (qualified, _) <- qualifiedSources]
    -- The members of each exported name in one source. The result has only
    -- the names that the source gives the same entity. It does not have the
    -- names whose members are all in the known lists. A class can declare a
    -- method two times, and the merge of the lists removes the second one.
    sourceMembers entries memberLists known (source, names) =
      [ (name, members)
      | (name, (members, resolved)) <- Map.toList (Map.intersectionWith (,) (memberLists source) names),
        Map.lookup name known /= Just members || repeatsName members,
        Map.lookup name (entries source) == Just resolved
      ]

    -- The qualified scopes, and whether each one gives a type that this
    -- module declares. Only an import cycle has such a scope.
    qualifiedSources =
      [(qualified, givesOwnType qualified) | qualified <- Map.elems (scopeQualifiedModules availableScope)]
    -- Each import has a qualified scope, thus these scopes tell if an import
    -- gives an own type.
    importsOwnType = any snd qualifiedSources
    givesOwnType scope
      | not inCycle = False
      | Map.size ownTypes <= Map.size types = anyEntry types ownTypes
      | otherwise = anyEntry ownTypes types
      where
        ownTypes = scopeTypes ownScope
        types = scopeTypes scope
    anyEntry others = Map.foldrWithKey (\name entity rest -> Map.lookup name others == Just entity || rest) False
    -- The imports that can hide a type that this module declares.
    ownTypeImports =
      [ importScope
      | importScope <- importScopes,
        isJust (importDeclSpec (importScopeDecl importScope)),
        givesOwnType (importScopeFull importScope)
      ]

    -- The own names and the imported names. The top-level scope also has
    -- the own names qualified by the name of the module.
    --
    -- An own name hides the imported name, thus the facts about the imported
    -- name are not facts about the own name. For example, an own operator
    -- without a fixity declaration must not export the fixity of an imported
    -- operator.
    availableScope =
      topLevel
        { scopeQualifiedModules = scopeQualifiedModules imported,
          scopeFixities = ownFacts scopeTerms scopeFixities,
          scopeTypeFixities = ownFacts scopeTypes scopeTypeFixities,
          scopeRecordFields = ownFacts scopeTerms scopeRecordFields
        }
    ownFacts :: (Scope -> Map.Map Text Entity) -> (Scope -> Map.Map Text facts) -> Map.Map Text facts
    ownFacts names facts =
      facts ownScope `Map.union` Map.filterWithKey (\name _ -> Map.notMember name (names ownScope)) (facts imported)

    -- A module without an export list exports the data family of each
    -- data instance that it declares, also when it imports the family, as
    -- in GHC (GHC issue 11164). hledger-web declares @Route App@ in
    -- @Hledger.Web.App@, and the modules that import it use @Route@.
    --
    -- The head of the instance names the family. An import can also give a
    -- different type with the same text: @vector@ has the class @MVector@
    -- and the data family @MVector@. Only an associated instance can have a
    -- family that is not in scope with the name of its head.
    instanceFamilies scope =
      (writtenFamilies `Map.restrictKeys` Map.keysSet (scopeConstructors scope)) `Map.withoutKeys` Map.keysSet (scopeTypes scope) `Map.union` importedFamilies scope
    writtenFamilies =
      Map.fromList
        [ (nameOccurrence name, entity)
        | DeclDataFamilyInst familyInst <- map (snd . peelDeclSpan) (moduleDecls modu),
          Just name <- [typeHeadName (dataFamilyInstHead familyInst)],
          Found entity <- [resolveTypeName topLevel name]
        ]
    importedFamilies scope =
      Map.fromList
        [ (familyName, entity)
        | familyName <- Map.keys (scopeConstructors scope),
          Map.notMember familyName (scopeTypes scope),
          entity : _ <- [mapMaybe (Map.lookup familyName . scopeTypes) (imported : Map.elems (scopeQualifiedModules imported))]
        ]

    -- A class item without members exports the class alone, but a
    -- separate item can export a method of it. The method stays a method
    -- of the class: an import item @C(..)@ names it (Haskell 2010 5.3.1),
    -- and an instance of the class can bind it.
    withSeparatelyExportedMethods sources scope =
      scope {scopeMethods = Map.unionWith mergeNames (scopeMethods scope) (Map.fromList (separateMembers scopeTypes scopeMethods scopeTerms sources scope))}

    -- A class item without members exports the class alone, but a
    -- separate item can export an associated type of it, as @module Styles
    -- (HasStyleName, StyleName)@ of pandoc does. The type stays an
    -- associated type of the class: an item @C(..)@ in a module that
    -- imports both names it, as in GHC.
    withSeparatelyExportedAssociatedTypes sources scope =
      scope {scopeAssociatedTypes = Map.unionWith mergeNames (scopeAssociatedTypes scope) (Map.fromList (separateMembers scopeTypes scopeAssociatedTypes scopeTypes sources scope))}

    -- The members that the scope exports as separate items, for each owner
    -- in the sources. The first argument gives the entities of the owners,
    -- the second the members of each owner, and the third the entities of
    -- the members.
    separateMembers owners memberLists members sources scope =
      [ (owner, exported)
      | source@(candidate, _) <- sources,
        (owner, names) <- sourceMembers owners memberLists (memberLists scope) source,
        let exported = exportedNames members candidate scope names,
        not (null exported)
      ]

    -- The names that the candidate and the exports give the same entity.
    exportedNames entries candidate scope names =
      [ name
      | name <- names,
        Just resolved <- [Map.lookup name (entries scope)],
        Map.lookup name (entries candidate) == Just resolved
      ]

    -- A type item without members exports the type alone, but a separate
    -- item can export a record field of it. The field stays a field of the
    -- type: an import item @T(..)@ names it (Haskell 2010 5.3.1). The
    -- constructor becomes a member of the type again only so that the field
    -- has an owner. The constructor term stays hidden.
    withSeparatelyExportedFields sources scope =
      scope
        { scopeConstructors = Map.unionWith mergeNames (scopeConstructors scope) (Map.fromListWith (<>) [(typeName, [constructor]) | (typeName, constructor, _) <- separateFields]),
          scopeRecordFields = Map.unionWith mergeNames (scopeRecordFields scope) (Map.fromListWith (<>) [(constructor, fields) | (_, constructor, fields) <- separateFields])
        }
      where
        -- The sort keeps the order of the sources for each type.
        separateFields =
          nubOrd
            ( List.sortOn
                (\(typeName, _, _) -> typeName)
                [ (typeName, constructor, exportedFields)
                | source@(candidate, _) <- sources,
                  not (Map.null (scopeRecordFields candidate)),
                  (typeName, constructors) <- sourceMembers scopeTypes scopeConstructors Map.empty source,
                  constructor <- constructors,
                  Just fields <- [Map.lookup constructor (scopeRecordFields candidate)],
                  Map.lookup constructor (scopeRecordFields scope) /= Just fields,
                  let exportedFields = separateNames constructor (exportedNames scopeTerms candidate scope fields),
                  not (null exportedFields)
                ]
            )
        separateNames constructor fields =
          case Map.lookup constructor (scopeRecordFields scope) of
            Nothing -> fields
            Just bundled
              | bundled == fields -> []
              | otherwise -> filter (`Set.notMember` Set.fromList bundled) fields

    -- A record pattern synonym that no type bundles has no type that owns
    -- its fields, and the export list gives the synonym and its fields as
    -- separate items. The fields stay fields of the synonym: a record
    -- wildcard @P{..}@ in an importing module names them, as in GHC.
    withPatternSynonymFields sources scope =
      scope {scopeRecordFields = Map.unionWith mergeNames (scopeRecordFields scope) (Map.fromListWith (<>) (separateMembers scopeTerms scopeRecordFields scopeTerms sources scope))}

    exportedItems spec =
      case spec of
        ExportSourceSpan _ inner -> exportedItems inner
        ExportModule _ exportModuleName
          | exportModuleName == moduleKey modu -> ExportedScope ownScope : reexportedQualifier exportModuleName
          | otherwise -> reexportedQualifier exportModuleName
        ExportVar _ _ name -> [ExportedTerm (nameOccurrence name) (namedSource scopeTerms name)]
        ExportAbs _ (Just namespace) name
          | isTermNamespace namespace -> [ExportedTerm (nameOccurrence name) (namedSource scopeTerms name)]
        ExportAbs _ _ name -> [ExportedType (nameOccurrence name) (namedSource scopeTypes name)]
        ExportAll _ _ name -> [selectBundle name [] True]
        ExportWith _ _ name members -> [selectBundle name (map exportBundledMemberName members) False]
        ExportWithAll _ _ name _ members -> [selectBundle name (map exportBundledMemberName members) True]
    selectBundle name members withAll =
      ExportedScope $ case bundledMemberScopes name members of
        OwnMembers -> selectTypeWithMembers ownHasSelectorNames (nameOccurrence name) [ownScope] members withAll
        MemberScopes scopes -> selectTypeWithMembers hasSelectorNames (nameOccurrence name) scopes members withAll
    ownHasSelectorNames = hasSelectorName (scopeTerms ownScope)
    -- Almost no module has a selector with a name of its own in scope. The
    -- scopes of each item have only names of the module and of the full
    -- exports of its imports. A check of these exports makes no merged scope.
    hasSelectorNames =
      ownHasSelectorNames || any (hasSelectorName . scopeTerms) (implicitPrelude : map importScopeFull importScopes)

    -- @module X@ re-exports every name that the module has in scope both
    -- unqualified and qualified by @X@, where both spellings name the same
    -- entity (Haskell 2010 5.5.2). @X@ is an import qualifier rather than a
    -- module name: several imports can share one alias, and an import list
    -- or a @hiding@ clause on them narrows what the alias re-exports.
    --
    -- Each import under the alias counts on its own. Two imports can share
    -- the alias and a name: @Control.Applicative as X (Alternative (..))@
    -- and @qualified Data.Aeson.KeyMap as X@ both have @empty@. Then @X.empty@
    -- is ambiguous, but the unqualified @empty@ names the method of
    -- 'Alternative', and the first import makes @X.empty@ name it too. Thus
    -- @module X@ re-exports it, as in GHC.
    --
    -- Each import is an item of its own. Two imports under the alias can
    -- give different fields with one label, and 'exportItemScopes' then
    -- keeps each field.
    reexportedQualifier qualifier =
      map (ExportedScope . reexportedImport) aliased
        <> [ ExportedScope (reexportedModuleScope (Map.findWithDefault emptyScope qualifier (scopeQualifiedModules availableScope)) unqualifiedScopes)
           | implicitQualifier
           ]
      where
        aliased = [importScope | importScope <- importScopes, importQualifier (importScopeDecl importScope) == qualifier]
        -- The implicit import of the Prelude is not in the list.
        implicitQualifier = qualifier == "Prelude"
    reexportedImport ImportScope {importScopeDecl = importDecl, importScopeNames = names}
      | isQualifiedImport importDecl = reexportedModuleScope names unqualifiedScopes
      -- An unqualified import gives each of its names unqualified.
      | otherwise = scopeOfNamed names

    -- Each scope that gives names unqualified. Two imports can give one
    -- name: HsLua of hslua imports 'error' from the Prelude and from
    -- HsLua.Core. The union keeps only one of them, but the unqualified
    -- name is in scope for each entity, so each import counts on its own.
    unqualifiedScopes =
      availableScope
        : ownScope
        : [ importScope
          | ImportScope {importScopeDecl = importDecl, importScopeNames = importScope} <- importScopes,
            not (isQualifiedImport importDecl)
          ]

    -- A qualified export item such as @L.smallChunkSize@ names an entity
    -- of the module that the qualifier imports. The module can also use
    -- its own name as the qualifier.
    exportSource name =
      case nameQualifier name of
        Just qualifier
          | qualifier /= moduleKey modu -> Map.findWithDefault availableScope qualifier (scopeQualifiedModules availableScope)
        _ -> availableScope
    -- The scope of the entity of an item without members. For an own name,
    -- the own scope gives the same facts as the available scope, and the
    -- facts of the imports are not necessary.
    namedSource :: (Scope -> Map.Map Text Entity) -> Name -> Scope
    namedSource entries name
      | isOwnSpelling name, Map.member (nameOccurrence name) (entries ownScope) = ownScope
      | otherwise = exportSource name
    -- Whether an item can name a declaration of the module.
    isOwnSpelling name = maybe True (== moduleKey modu) (nameQualifier name)

    -- The members that a type item bundles are entities of the type, not
    -- of the qualifier. A data instance of an imported family binds its
    -- constructors in this module, so @U.Vector (BitVec)@ names the family
    -- through the qualifier and the constructor unqualified. The scope of
    -- the qualifier comes first, so the type resolves as in 'exportSource'.
    --
    -- A member can also be in scope only qualified. @import M (T)@ with
    -- @import qualified M as Q@ puts the constructors of @T@ in scope as
    -- @Q.C@ only, and an item @T (..)@ exports them, as in GHC. The
    -- qualified scopes come last, thus an unqualified member wins.
    --
    -- The result is the scopes in the order of their priority. A union of
    -- the scopes has a cost for each name of the module, and an item needs
    -- only the members of one type.
    --
    -- The own scope has all the members of an own type, if no import gives
    -- an own type. The available scope is necessary only for a named member
    -- that is not a member of the type, such as an imported pattern synonym.
    -- It is also necessary for a class with associated types, because an
    -- imported term can have the name of an associated type.
    bundledMemberScopes name memberNames
      | isUnqualified,
        Just resolvedType <- Map.lookup occurrence (scopeTypes ownScope) =
          if not importsOwnType && null ownTypeImports && null (Map.findWithDefault [] occurrence (scopeAssociatedTypes ownScope)) && all (`elem` allTypeMembersAmong occurrence [ownScope]) memberNames
            then OwnMembers
            else
              MemberScopes $
                availableScope
                  : [qualified | (qualified, True) <- qualifiedSources, Map.lookup occurrence (scopeTypes qualified) == Just resolvedType]
                    <> hiddenMembers resolvedType ownTypeImports
      | otherwise = MemberScopes $ directScopes <> qualifiedMemberScopes <> hiddenTypeMemberScopes
      where
        occurrence = nameOccurrence name
        isUnqualified = isOwnSpelling name
        directScopes
          | isUnqualified = importedTypeFirst
          | otherwise = [exportSource name, availableScope]
        -- The fields of an imported type are entities of the module that
        -- declares the type. The module can declare duplicate fields with
        -- the same labels: @Data.Bytes.Types@ of @byteslice@ re-exports
        -- @Bytes (..)@ and declares @array@ for @MutableBytes@ too. The
        -- label then names the selector of this module. Thus the members
        -- that the imports give for a type that the module imports come
        -- first. Only those members: a local data instance of an imported
        -- family has its own fields, and an imported term with the name of
        -- such a field must not replace it.
        --
        -- The members come from the imports that give the type. Another
        -- import can give a term with the label of a field: @import Error@
        -- gives the field @path@ of @Error@, and @import Scope (Scope (..))@
        -- gives the field @path@ of @Scope@. The item @Scope (..)@ exports
        -- the field of @Scope@. The union of all imports has only one
        -- @path@, thus it comes last.
        importedTypeFirst
          | Map.notMember occurrence (scopeTypes ownScope),
            Just resolvedType <- Map.lookup occurrence (scopeTypes imported) =
              let sources = importsOfType resolvedType <> [imported]
                  members = Set.fromList (allTypeMembersAmong occurrence sources)
               in [emptyScope {scopeTerms = selectKeysAmong scopeTerms members sources}, availableScope]
          | otherwise = [availableScope]
        importsOfType resolvedType =
          [ importScope
          | importScope <- Map.findWithDefault [] occurrence typeImports,
            Map.lookup occurrence (scopeTypes importScope) == Just resolvedType
          ]
        qualifiedMemberScopes =
          maybe [] importsOfType (Map.lookup occurrence (scopeTypes (exportSource name)))
        -- An import can put the members of a type in scope without the type.
        -- @import M (T)@ with @import qualified M as Q hiding (T)@ puts the
        -- field @f@ of @T@ in scope as @Q.f@ only. The item @T (..)@ exports
        -- it, as in GHC (Haskell 2010 5.2). The import does not give the type,
        -- thus the full exports of the module give the members of the type.
        -- A member counts only if the import gives the same entity.
        hiddenTypeMemberScopes =
          case Map.lookup occurrence (scopeTypes (exportSource name)) of
            Nothing -> []
            Just resolvedType -> hiddenMembers resolvedType (Map.findWithDefault [] occurrence hiddenTypes)
        hiddenMembers resolvedType sources =
          [ hiddenTypeMembers occurrence full filtered
          | ImportScope {importScopeFull = full, importScopeNames = filtered} <- sources,
            Map.lookup occurrence (scopeTypes full) == Just resolvedType,
            Map.notMember occurrence (scopeTypes filtered)
          ]

-- | The part of a qualified scope that a @module X@ export item names: the
-- entries that the unqualified scope resolves to the same entity. A name
-- that the qualifier brought in but that no unqualified import made visible
-- is not re-exported, and neither is one that some other entity shadows
-- unqualified.
reexportedModuleScope :: Scope -> [Scope] -> Scope
reexportedModuleScope qualified availableScopes =
  (filterScopeByNames reexported qualified) {scopeQualifiedModules = Map.empty}
  where
    reexported name =
      any
        ( \available ->
            sameEntity (Map.lookup name (scopeTerms qualified)) (Map.lookup name (scopeTerms available))
              || sameEntity (Map.lookup name (scopeTypes qualified)) (Map.lookup name (scopeTypes available))
        )
        availableScopes
    sameEntity (Just qualifiedName) (Just availableName) = qualifiedName == availableName
    sameEntity _ _ = False

-- | The result of 'reexportedModuleScope' for a scope that is one of the
-- unqualified scopes: all the terms and types, and the facts about them.
scopeOfNamed :: Scope -> Scope
scopeOfNamed scope =
  scope
    { scopeConstructors = named (scopeConstructors scope),
      scopeRecordFields = named (scopeRecordFields scope),
      scopeMethods = named (scopeMethods scope),
      scopeAssociatedTypes = named (scopeAssociatedTypes scope),
      scopeFixities = named (scopeFixities scope),
      scopeTypeFixities = named (scopeTypeFixities scope),
      scopeQualifiedModules = Map.empty
    }
  where
    named :: Map.Map Text value -> Map.Map Text value
    named = Map.filterWithKey (\name _ -> Map.member name (scopeTerms scope) || Map.member name (scopeTypes scope))

-- | The names in scope inside one module. The extensions are the ones the
-- driver decided for the module; 'moduleImportsImplicitPrelude' reads them
-- rather than the module's pragmas.
--
-- The builtins come from the caller. The resolver does not know which
-- module defines a builtin name.
moduleScope :: Builtins -> Package -> ModuleExports -> [Extension] -> Module -> Scope
moduleScope wired packageId exports extensions modu =
  fst (moduleScopeWithTopLevel wired (moduleScopes packageId exports extensions modu))

-- | The names in scope inside one module, as 'moduleScope' gives them, and
-- the names of the declarations and the imports of the module only. The
-- second scope does not have the builtin names.
moduleScopeWithTopLevel :: Builtins -> ModuleScopes -> (Scope, Scope)
moduleScopeWithTopLevel wired scopes =
  (withSyntaxScopes wired (scopesTopLevel scopes), scopesTopLevel scopes)

-- | The names in scope in the declaration groups of a module, as
-- 'moduleScopeWithTopLevel' gives them. The argument gives the number of
-- declarations of the module up to the end of each group. A group sees the
-- imports and only the declarations of its own group and of the groups
-- above it, as in GHC. Thus, a constructor that a later group declares
-- does not make a name of an earlier group ambiguous.
moduleGroupScopes :: Builtins -> ModuleScopes -> [Int] -> [(Scope, Scope)]
moduleGroupScopes wired ModuleScopes {scopesPackage = package, scopesExtensions = extensions, scopesModule = modu, scopesImported = imported} ends =
  [ (withSyntaxScopes wired topLevel, topLevel)
  | end <- ends,
    let topLevel = qualifiedOwnScope modu (own end) `combineScope` imported
  ]
  where
    own end = topLevelScopeAmong (moduleDecls modu) imported package extensions modu {moduleDecls = take end (moduleDecls modu)}

-- | The own top-level names of a module. They are also in scope qualified
-- by the module name, so @M.x@ inside module @M@ names the local @x@.
qualifiedOwnScope :: Module -> Scope -> Scope
qualifiedOwnScope modu unqualifiedOwnScope =
  insertQualifiedModule (moduleKey modu) unqualifiedOwnScope unqualifiedOwnScope

-- | The scopes that the imports and the declarations of one module make.
--
-- The exports of the module, its body, and its export list all need these
-- scopes, and the imports are the expensive part. Thus, make them one time
-- for each module. Each scope is lazy.
data ModuleScopes = ModuleScopes
  { scopesPackage :: !Package,
    -- | The exports that the module can see.
    scopesExports :: ModuleExports,
    scopesExtensions :: [Extension],
    scopesModule :: !Module,
    -- | The names of each import declaration, in source order.
    scopesImports :: [ImportScope],
    -- | The names of the implicit Prelude import, or no names.
    scopesImplicitPrelude :: Scope,
    -- | The names that the declarations of the module bind.
    scopesOwn :: Scope,
    -- | The names that all the imports give, with the implicit Prelude.
    scopesImported :: Scope,
    -- | The own names, unqualified and qualified by the name of the module,
    -- and the imported names. Two different entities of one name make a use
    -- of the name ambiguous.
    scopesTopLevel :: Scope,
    -- | The qualified scopes of the imports that give each type of the
    -- export list, in the order of the qualifiers. The map has only the
    -- types that an export item gives with members, and not the types that
    -- the module declares.
    scopesTypeImports :: Map.Map Text [Scope],
    -- | The imports that do not give a type of the export list, but whose
    -- module exports it. The map has the types of 'scopesTypeImports'.
    scopesHiddenTypes :: Map.Map Text [ImportScope],
    -- | Whether the module can be in an import cycle. Only then can an
    -- import give an entity that the module declares.
    scopesInCycle :: !Bool,
    -- | Whether the module declares no class, no type data, and no field with
    -- a selector name of its own.
    scopesPlainOwn :: Bool
  }

-- | The scopes of one import declaration.
data ImportScope = ImportScope
  { importScopeDecl :: !ImportDecl,
    -- | The modules that the import can name. The search for them is a large
    -- part of the cost of a small module, thus the resolution of the import
    -- uses them again.
    importScopeMatches :: [ImportMatch],
    -- | All the exports of the module that the import names.
    importScopeFull :: Scope,
    -- | The names that the import list admits.
    importScopeNames :: Scope
  }

-- | The scopes of a module against the exports that it can see.
--
-- The own scope needs the imported one: a record wildcard in a top-level
-- pattern binding binds one name for each field of the constructor, and the
-- constructor can be an imported one.
moduleScopes :: Package -> ModuleExports -> [Extension] -> Module -> ModuleScopes
moduleScopes package exports extensions modu =
  ModuleScopes
    { scopesPackage = package,
      scopesExports = exports,
      scopesExtensions = extensions,
      scopesModule = modu,
      scopesImports = imports,
      scopesImplicitPrelude = implicitPrelude,
      scopesOwn = ownScope,
      scopesImported = imported,
      scopesTopLevel = qualifiedOwnScope modu ownScope `combineScope` imported,
      scopesTypeImports =
        sourcesByType [(scope, Map.restrictKeys (scopeTypes scope) bundledImports) | scope <- Map.elems (scopeQualifiedModules imported)],
      scopesHiddenTypes =
        sourcesByType
          [ (importScope, Map.restrictKeys (scopeTypes (importScopeFull importScope)) bundledImports `Map.difference` scopeTypes (importScopeNames importScope))
          | importScope <- imports,
            isJust (importDeclSpec (importScopeDecl importScope))
          ],
      scopesInCycle = True,
      scopesPlainOwn =
        Map.null (scopeMethods ownScope)
          && Map.null (scopeAssociatedTypes ownScope)
          && not (hasSelectorName (scopeTerms ownScope))
          && not (any isTypeDataEntity (scopeTypes ownScope))
    }
  where
    -- The types that the module exports with members and does not declare.
    -- A qualified item can name an imported type with the name of an own
    -- type.
    bundledImports =
      Set.fromList (mapMaybe bundledImport (fromMaybe [] (moduleExports modu)))
    bundledImport spec =
      case spec of
        ExportSourceSpan _ inner -> bundledImport inner
        ExportAll _ _ name -> importedType name
        ExportWith _ _ name _ -> importedType name
        ExportWithAll _ _ name _ _ -> importedType name
        _ -> Nothing
    importedType name
      | isNothing (nameQualifier name), Map.member (nameOccurrence name) (scopeTypes ownScope) = Nothing
      | otherwise = Just (nameOccurrence name)
    sourcesByType :: [(source, Map.Map Text Entity)] -> Map.Map Text [source]
    sourcesByType sources
      | Set.null bundledImports = Map.empty
      | otherwise = Map.fromListWith (flip (<>)) [(name, [source]) | (source, types) <- sources, name <- Map.keys types]
    imports =
      [ ImportScope importDecl matches full (filterImportSpec (importDeclSpec importDecl) full)
      | importDecl <- moduleImports modu,
        let matches = importMatches package exports importDecl
            full = importMatchesScope matches
      ]
    imported = importedScope imports `combineScope` implicitPrelude
    ownScope = topLevelScope imported package extensions modu
    preludeScope = lookupImportedModule package Nothing "Prelude" exports
    -- Implicit imports supply both unqualified names and the Prelude qualifier.
    -- Export lists must see the same imported names as module bodies.
    implicitPrelude
      | moduleImportsImplicitPrelude extensions modu =
          preludeScope {scopeQualifiedModules = Map.singleton "Prelude" preludeScope}
      | otherwise = emptyScope

-- | Each import of a module with the modules that it can name.
moduleImportMatches :: ModuleScopes -> [(ImportDecl, [ImportMatch])]
moduleImportMatches scopes =
  [(importScopeDecl importScope, importScopeMatches importScope) | importScope <- scopesImports scopes]

importedScope :: [ImportScope] -> Scope
importedScope imports =
  case span (isQualifiedImport . importScopeDecl) imports of
    -- The first unqualified import has nothing to merge with.
    (qualifiedImports, first : rest) ->
      let names = importScopeNames first
          qualifiers = List.foldl' addImport emptyScope qualifiedImports
       in List.foldl' addImport (insertQualifiedModule (importQualifier (importScopeDecl first)) names names {scopeQualifiedModules = Map.unionWith combineScope (scopeQualifiedModules qualifiers) (scopeQualifiedModules names)}) rest
    (qualifiedImports, []) -> List.foldl' addImport emptyScope qualifiedImports
  where
    addImport acc ImportScope {importScopeDecl = importDecl, importScopeNames = imported}
      | isQualifiedImport importDecl =
          insertQualifiedModule qualifier imported acc
      | otherwise =
          let qualifiedAcc = insertQualifiedModule qualifier imported acc
           in combineScope qualifiedAcc imported
      where
        qualifier = importQualifier importDecl

-- | The scopes that can give the members of an exported type.
data MemberScopes
  = -- | The own scope has all the members.
    OwnMembers
  | MemberScopes [Scope]
