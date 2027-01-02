{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The scope that the export list of a module gives.
module Aihc.Resolve.Scope.ExportList
  ( exportedScopeFor,
  )
where

import Aihc.Parser.Syntax (DataFamilyInst (..), Decl (..), ExportSpec (..), ImportDecl (..), Module (..), Name (..))
import Aihc.Resolve.Scope.DeclExports (typeHeadName)
import Aihc.Resolve.Scope.Import (importQualifier, isQualifiedImport)
import Aihc.Resolve.Scope.Member
  ( allTypeMembersAmong,
    exportBundledMemberName,
    hiddenTypeMembers,
    isTermNamespace,
    listedMethodClasses,
    methodClasses,
    selectKeysAmong,
    selectTypeWithMembers,
  )
import Aihc.Resolve.Scope.ModuleExports (moduleKey)
import Aihc.Resolve.Scope.ModuleScopes (ImportScope (..), ModuleScopes (..))
import Aihc.Resolve.Scope.Names
  ( Scope (..),
    emptyScope,
    fieldOnlyName,
    fieldSelectorName,
    hasSelectorName,
    mergeNames,
    resolveTypeName,
    unionConstructors,
    withoutConflicts,
  )
import Aihc.Resolve.Scope.OwnItem (isOwnSpelling, ownItems)
import Aihc.Resolve.Scope.Reexport (reexportedModuleScope, scopeOfNamed)
import Aihc.Resolve.Scope.SeparateMember
  ( anyEntry,
    withPatternSynonymFields,
    withSeparatelyExportedAssociatedTypes,
    withSeparatelyExportedFields,
    withSeparatelyExportedMethods,
  )
import Aihc.Resolve.Span (peelDeclSpan)
import Aihc.Resolve.Types
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)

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

exportedScopeFor :: ModuleScopes -> Maybe [ExportSpec] -> Scope
exportedScopeFor moduleScopes@ModuleScopes {scopesPackage = package, scopesModule = modu, scopesOwn = ownScope, scopesImported = imported, scopesTopLevel = topLevel, scopesImports = importScopes, scopesTypeImports = typeImports, scopesHiddenTypes = hiddenTypes, scopesImplicitPrelude = implicitPrelude, scopesInCycle = inCycle, scopesPlainOwn = plainOwn} =
  \case
    Nothing ->
      let families = instanceFamilies moduleScopes
          exported = ownScope {scopeTypes = Map.union (scopeTypes ownScope) families}
       in if plainOwn && Map.null families
            then -- The module declares no class and gives no imported name.
              withoutConflicts ownScope {scopeMethodClasses = Map.empty}
            else withExportedMethodClasses moduleScopes (splitNames (scopeTerms exported)) (splitNames (scopeTypes exported)) (withoutConflicts exported)
    Just specs
      | not inCycle,
        Just own <- ownItems moduleScopes specs ->
          own
    Just specs ->
      let items = exportItemScopes (concatMap exportedItems specs)
          -- The next steps do not change the types and the terms.
          terms = splitNames (scopeTerms items)
          types = splitNames (scopeTypes items)
          termSources = memberSources terms
          typeSources = memberSources types
       in withExportedMethodClasses moduleScopes terms types
            . withoutConflicts
            . withPatternSynonymFields termSources
            . withSeparatelyExportedFields typeSources
            . withSeparatelyExportedAssociatedTypes typeSources
            $ withSeparatelyExportedMethods typeSources items
  where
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
      | isOwnSpelling modu name, Map.member (nameOccurrence name) (entries ownScope) = ownScope
      | otherwise = exportSource name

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
        isUnqualified = isOwnSpelling modu name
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

-- | Each exported method keeps its class, also when the exports do not
-- give the class. For example, @module Grow (grow) where import Cls@
-- exports the method grow without its class. A qualified import, as in
-- @module Grow (Q.grow) where import qualified Cls as Q@, gives the
-- class of the method too. The exports keep only the
-- entries that their method lists do not give.
withExportedMethodClasses :: ModuleScopes -> ExportedNames -> ExportedNames -> Scope -> Scope
withExportedMethodClasses ModuleScopes {scopesOwn = ownScope, scopesImports = importScopes, scopesImplicitPrelude = implicitPrelude} terms types scope =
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

-- | A module without an export list exports the data family of each
-- data instance that it declares, also when it imports the family, as
-- in GHC (GHC issue 11164). hledger-web declares @Route App@ in
-- @Hledger.Web.App@, and the modules that import it use @Route@.
--
-- The head of the instance names the family. An import can also give a
-- different type with the same text: @vector@ has the class @MVector@
-- and the data family @MVector@. Only an associated instance can have a
-- family that is not in scope with the name of its head.
instanceFamilies :: ModuleScopes -> Map.Map Text Entity
instanceFamilies ModuleScopes {scopesModule = modu, scopesOwn = ownScope, scopesImported = imported, scopesTopLevel = topLevel} =
  (writtenFamilies `Map.restrictKeys` Map.keysSet (scopeConstructors ownScope)) `Map.withoutKeys` Map.keysSet (scopeTypes ownScope) `Map.union` importedFamilies
  where
    writtenFamilies =
      Map.fromList
        [ (nameOccurrence name, entity)
        | DeclDataFamilyInst familyInst <- map (snd . peelDeclSpan) (moduleDecls modu),
          Just name <- [typeHeadName (dataFamilyInstHead familyInst)],
          Found entity <- [resolveTypeName topLevel name]
        ]
    importedFamilies =
      Map.fromList
        [ (familyName, entity)
        | familyName <- Map.keys (scopeConstructors ownScope),
          Map.notMember familyName (scopeTypes ownScope),
          entity : _ <- [mapMaybe (Map.lookup familyName . scopeTypes) (imported : Map.elems (scopeQualifiedModules imported))]
        ]

-- | The scopes that can give the members of an exported type.
data MemberScopes
  = -- | The own scope has all the members.
    OwnMembers
  | MemberScopes [Scope]
