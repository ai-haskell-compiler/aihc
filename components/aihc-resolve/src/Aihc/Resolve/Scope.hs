{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedTuples #-}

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
    lookupImport,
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
  ( BinderHead,
    ClassDecl (..),
    ClassDeclItem (..),
    DataConDecl (..),
    DataDecl (..),
    DataFamilyDecl (..),
    DataFamilyInst (..),
    Decl (..),
    ExportSpec (..),
    Extension (..),
    FieldDecl (..),
    FixityAssoc (..),
    ForeignDecl (..),
    ForeignDirection (..),
    GadtBody (..),
    IEBundledMember (..),
    IEBundledNamespace (..),
    IEEntityNamespace (..),
    ImportDecl (..),
    ImportItem (..),
    ImportSpec (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    Module (..),
    Name (..),
    NameType (..),
    NewtypeDecl (..),
    PatSynArgs (..),
    PatSynDecl (..),
    Pattern (..),
    RecordField (..),
    SourceSpan,
    Type (..),
    TypeFamilyDecl (..),
    TypeSynDecl (..),
    UnqualifiedName,
    ValueDecl (..),
    binderHeadName,
    mkUnqualifiedName,
    moduleExports,
    moduleName,
    peelPatternSourceSpan,
    peelTypeHead,
    recordFieldValue,
  )
import Aihc.Resolve.Span (peelDeclSpan, peelExportSpecSpan, spanStartNameSpan)
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Control.DeepSeq (NFData (..))
import Control.Monad (foldM)
import Data.Char (isDigit, isLower, isUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.Map.Internal qualified as MapInternal
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

data Scope = Scope
  { scopeTerms :: Map.Map Text Entity,
    scopeTypes :: Map.Map Text Entity,
    scopeConstructors :: Map.Map Text [Text],
    scopeRecordFields :: Map.Map Text [Text],
    scopeMethods :: Map.Map Text [Text],
    -- | Associated type families of a class, keyed by the class name.
    scopeAssociatedTypes :: Map.Map Text [Text],
    -- | The fixity of each term operator.
    scopeFixities :: Map.Map Text OperatorFixity,
    -- | The fixity of each type operator. A type and a term can have the
    -- same name and different fixities: @servant@ has the type @:>@ with
    -- @infixr 4@, and @text@ has the pattern @:>@ with @infixl 5@.
    scopeTypeFixities :: Map.Map Text OperatorFixity,
    scopeQualifiedModules :: Map.Map Text Scope,
    -- | All the entities of each term name that two imports, or an import
    -- and a top-level declaration, give different entities. The entry in
    -- 'scopeTerms' is the entity of the left scope of 'combineScope'. A
    -- use of the name is ambiguous. A binder of the module uses the entry
    -- in 'scopeTerms'.
    scopeTermConflicts :: Map.Map Text (Set Entity),
    -- | The same as 'scopeTermConflicts', for type names.
    scopeTypeConflicts :: Map.Map Text (Set Entity),
    -- | The class of each method entity that the scope knows. An import
    -- list or an export list can give a method without its class. The
    -- method stays a method of its class, and an instance of the class
    -- can bind it. The exports keep the entry of each exported method that
    -- their method lists do not give. The store keeps the exports, thus
    -- the entries do not depend on the store.
    --
    -- The map also has the class of each associated type. An export item
    -- @C (T)@ can name a type @T@ that a different import gives without
    -- its class.
    scopeMethodClasses :: Map.Map Entity Entity
  }
  deriving (Eq, Generic)

-- The maps are strict, and an entity or a fixity has no lazy part. Thus only
-- the lists and the qualified scopes need a walk.
instance NFData Scope where
  rnf (Scope terms types constructors fields methods associatedTypes fixities typeFixities qualified termConflicts typeConflicts classes) =
    terms `seq` types `seq` fixities `seq` typeFixities `seq` termConflicts `seq` typeConflicts `seq` classes `seq`
      rnf constructors `seq` rnf fields `seq` rnf methods `seq` rnf associatedTypes `seq` rnf qualified

data OperatorFixity = OperatorFixity
  { operatorFixityAssoc :: !FixityAssoc,
    operatorFixityPrecedence :: !Int
  }
  deriving (Eq, Show, Read, Generic)

instance NFData OperatorFixity

data ModuleKey = ModuleKey
  { moduleKeyPackage :: !Package,
    moduleKeyName :: !Text
  }
  deriving (Eq, Ord, Show, Generic)

instance NFData ModuleKey

-- | The scope each module makes visible to the modules that import it.
--
-- An import names a module and, at most, the package it wants the module
-- from, so the entries are keyed by module name first: an import looks at
-- the packages that define that name rather than at every module of every
-- package. An unqualified import must identify one original module.
-- Multiple reexports of that module identify the same original module.
--
-- The third part holds the boot scopes: what the @.hs-boot@ file of a
-- module exports. An import with a SOURCE pragma sees the boot scope of
-- the module and not its full scope. A boot scope uses the entities of the
-- real module, but it has only the names and the fixities of the boot
-- file. Only the unit that imports the module calculates its boot scope,
-- thus a boot scope does not go to other units or to the store.
--
-- The '<>' operator is left-biased, as 'Map.union' is: where both sides
-- hold a scope or an origin for the same module of the same package, the
-- left one wins.
--
-- The last part holds the scopes of 'sharedModuleExports'. A search looks at
-- them after the first part.
data ModuleExports = ModuleExports !ScopesByName !(Map.Map ModuleKey (PackageId, Text)) !(Map.Map ModuleKey Scope) ![ScopesByName]
  deriving (Eq, Generic)

-- | The scopes of some modules, by the name of the module and then by its
-- package.
type ScopesByName = Map.Map Text (Map.Map Package Scope)

-- The resolver joins the exports for each unit, thus the instance is direct.
instance Semigroup ModuleExports where
  ModuleExports leftScopes leftOrigins leftBoots leftShared <> ModuleExports rightScopes rightOrigins rightBoots rightShared =
    ModuleExports (joinScopes leftScopes rightScopes) (leftOrigins `Map.union` rightOrigins) (leftBoots `Map.union` rightBoots) (leftShared <> rightShared)

instance Monoid ModuleExports where
  mempty = ModuleExports Map.empty Map.empty Map.empty []

-- | Join the scopes of some modules. The left scope of a module wins.
--
-- Most units have one module. An insertion of its scope costs less than a
-- union.
joinScopes :: ScopesByName -> ScopesByName -> ScopesByName
joinScopes left right
  | Map.null left = right
  | Map.null right = left
  | Map.size left <= 4 = LazyMap.foldrWithKey (LazyMap.insertWith Map.union) right left
  | Map.size right <= 4 = LazyMap.foldrWithKey (LazyMap.insertWith (flip Map.union)) left right
  | otherwise = LazyMap.unionWith Map.union left right

-- | The scopes of all the modules with a name.
scopesNamed :: Text -> ModuleExports -> Map.Map Package Scope
scopesNamed name (ModuleExports scopes _ _ shared) =
  List.foldl' (\found others -> maybe found (unionLeft found) (Map.lookup name others)) (Map.findWithDefault Map.empty name scopes) shared
  where
    unionLeft found others
      | Map.null found = others
      | otherwise = Map.union found others

-- | All the scopes in one map.
allScopes :: ModuleExports -> ScopesByName
allScopes (ModuleExports scopes _ _ shared) = List.foldl' joinScopes scopes shared

-- | The same exports, for a join with the exports of many units. A join does
-- not copy the scopes of the modules. For a module that the other exports
-- also have, the other scope wins on each side of the join. Thus, use this
-- only when the two scopes are equal.
sharedModuleExports :: ModuleExports -> ModuleExports
sharedModuleExports exports@(ModuleExports _ origins boots _) = ModuleExports Map.empty origins boots [allScopes exports]

instance NFData ModuleExports

-- | What one module exports, as the modules that import it see it.
newtype Exports = Exports Scope
  deriving (Eq, Generic)

instance NFData Exports

-- | One fact of what a module exports. 'exportsEntries' and
-- 'exportsFromEntries' turn an 'Exports' into these facts and back, which
-- is how a store writes and reads it.
data ExportEntry
  = ExportTerm !Text !Entity
  | ExportType !Text !Entity
  | -- | The constructors of a type, for @T(..)@ imports and exports.
    ExportConstructors !Text ![Text]
  | -- | The record fields of a constructor.
    ExportRecordFields !Text ![Text]
  | -- | The methods of a class.
    ExportMethods !Text ![Text]
  | -- | The associated type families of a class.
    ExportAssociatedTypes !Text ![Text]
  | -- | The fixity of a term operator.
    ExportFixity !Text !OperatorFixity
  | -- | The fixity of a type operator.
    ExportTypeFixity !Text !OperatorFixity
  | -- | The class of an exported method: the method entity, then the
    -- class entity.
    ExportMethodClass !Entity !Entity
  deriving (Eq, Show, Generic)

instance NFData ExportEntry

-- | The facts of what a module exports, in a fixed order.
exportsEntries :: Exports -> [ExportEntry]
exportsEntries (Exports scope) =
  concat
    [ [ExportTerm name entity | (name, entity) <- Map.toAscList (scopeTerms scope)],
      [ExportType name entity | (name, entity) <- Map.toAscList (scopeTypes scope)],
      [ExportConstructors name members | (name, members) <- Map.toAscList (scopeConstructors scope)],
      [ExportRecordFields name members | (name, members) <- Map.toAscList (scopeRecordFields scope)],
      [ExportMethods name members | (name, members) <- Map.toAscList (scopeMethods scope)],
      [ExportAssociatedTypes name members | (name, members) <- Map.toAscList (scopeAssociatedTypes scope)],
      [ExportFixity name fixity | (name, fixity) <- Map.toAscList (scopeFixities scope)],
      [ExportTypeFixity name fixity | (name, fixity) <- Map.toAscList (scopeTypeFixities scope)],
      [ExportMethodClass method resolvedClass | (method, resolvedClass) <- Map.toAscList (scopeMethodClasses scope)]
    ]

-- | The exports that some facts describe.
exportsFromEntries :: [ExportEntry] -> Exports
exportsFromEntries = Exports . List.foldl' add emptyScope
  where
    add scope entry =
      case entry of
        ExportTerm name entity -> scope {scopeTerms = Map.insert name entity (scopeTerms scope)}
        ExportType name entity -> scope {scopeTypes = Map.insert name entity (scopeTypes scope)}
        ExportConstructors name members -> scope {scopeConstructors = Map.insert name members (scopeConstructors scope)}
        ExportRecordFields name members -> scope {scopeRecordFields = Map.insert name members (scopeRecordFields scope)}
        ExportMethods name members -> scope {scopeMethods = Map.insert name members (scopeMethods scope)}
        ExportAssociatedTypes name members -> scope {scopeAssociatedTypes = Map.insert name members (scopeAssociatedTypes scope)}
        ExportFixity name fixity -> scope {scopeFixities = Map.insert name fixity (scopeFixities scope)}
        ExportTypeFixity name fixity -> scope {scopeTypeFixities = Map.insert name fixity (scopeTypeFixities scope)}
        ExportMethodClass method resolvedClass -> scope {scopeMethodClasses = Map.insert method resolvedClass (scopeMethodClasses scope)}

-- | The terms a module exports, by name.
exportedTerms :: Exports -> Map.Map Text Entity
exportedTerms (Exports scope) = scopeTerms scope

-- | The types a module exports, by name.
exportedTypes :: Exports -> Map.Map Text Entity
exportedTypes (Exports scope) = scopeTypes scope

-- | The names that an item @T(..)@ selects from what a module exports: the
-- constructors and fields of a type, or the methods and associated types of
-- a class.
exportedMemberNames :: Text -> Exports -> [Text]
exportedMemberNames name (Exports scope) = allTypeMembers name scope

-- | The facts of what a module exports, as one map for each kind of fact.
-- The kinds are those of 'ExportEntry'. A store writes and reads these maps
-- without an intermediate list.
data ExportTables = ExportTables
  { exportTableTerms :: !(Map.Map Text Entity),
    exportTableTypes :: !(Map.Map Text Entity),
    exportTableConstructors :: !(Map.Map Text [Text]),
    exportTableRecordFields :: !(Map.Map Text [Text]),
    exportTableMethods :: !(Map.Map Text [Text]),
    exportTableAssociatedTypes :: !(Map.Map Text [Text]),
    exportTableFixities :: !(Map.Map Text OperatorFixity),
    exportTableTypeFixities :: !(Map.Map Text OperatorFixity),
    exportTableMethodClasses :: !(Map.Map Entity Entity)
  }

exportsTables :: Exports -> ExportTables
exportsTables (Exports scope) =
  ExportTables
    { exportTableTerms = scopeTerms scope,
      exportTableTypes = scopeTypes scope,
      exportTableConstructors = scopeConstructors scope,
      exportTableRecordFields = scopeRecordFields scope,
      exportTableMethods = scopeMethods scope,
      exportTableAssociatedTypes = scopeAssociatedTypes scope,
      exportTableFixities = scopeFixities scope,
      exportTableTypeFixities = scopeTypeFixities scope,
      exportTableMethodClasses = scopeMethodClasses scope
    }

-- | The match on the record gives evaluated maps to the scope.
exportsFromTables :: ExportTables -> Exports
exportsFromTables (ExportTables terms types constructors recordFields methods associatedTypes fixities typeFixities classesOfMethods) =
  Exports
    emptyScope
      { scopeTerms = terms,
        scopeTypes = types,
        scopeConstructors = constructors,
        scopeRecordFields = recordFields,
        scopeMethods = methods,
        scopeAssociatedTypes = associatedTypes,
        scopeFixities = fixities,
        scopeTypeFixities = typeFixities,
        scopeMethodClasses = classesOfMethods
      }

-- | The names that every module sees without an import: the terms that
-- desugared syntax applies, such as @fromInteger@, the types of primitive
-- literals, the list constructor @:@ and the equality type @~@.
--
-- The builtins keep the scope of each module, in order of priority. A unit
-- uses only some names of them, and a union of the scopes copies all the
-- names for each unit. The other fields keep the results for the names that
-- the syntax uses most.
data Builtins = Builtins
  { builtinScopes :: [Scope],
    -- | The resolution of each name in 'builtinSyntaxTermNames'.
    builtinSyntaxTerms :: LazyMap.Map Text Resolution,
    -- | The resolution of the type @Integer@.
    builtinIntegerType :: Resolution,
    -- | The names that the syntax adds to the scope of each module.
    builtinImplicitSyntax :: ImplicitSyntax
  }

-- | The builtins that some modules export, read as the given package
-- sees them. A module that is not visible, or that more than one package
-- defines, adds nothing.
builtins :: Package -> ModuleExports -> [Text] -> Builtins
builtins currentPackage visibleExports names = found
  where
    scopes = [lookupImportedModule currentPackage Nothing name visibleExports | name <- names]
    found =
      Builtins
        { builtinScopes = scopes,
          builtinSyntaxTerms = LazyMap.fromSet (`builtinTerm` found) builtinSyntaxTermNames,
          builtinIntegerType = builtinType "Integer" found,
          builtinImplicitSyntax = implicitSyntax scopes
        }

-- | The entity of a term name of the builtins. The first module that
-- exports the name gives the entity.
builtinTerm :: Text -> Builtins -> Resolution
builtinTerm name = firstBuiltin name scopeTerms

-- | The same as 'builtinTerm', for type names.
builtinType :: Text -> Builtins -> Resolution
builtinType name = firstBuiltin name scopeTypes

firstBuiltin :: Text -> (Scope -> Map.Map Text Entity) -> Builtins -> Resolution
firstBuiltin name entries wired =
  case mapMaybe (Map.lookup name . entries) (builtinScopes wired) of
    entity : _ -> Found entity
    [] -> NotFound "unbound"

-- | The terms that the syntax applies, and the function that a missing
-- instance method calls.
builtinSyntaxTermNames :: Set Text
builtinSyntaxTermNames =
  Set.fromList
    [ "fromInteger",
      "fromRational",
      "fromString",
      "fromList",
      "fromListN",
      "toList",
      "getField",
      "fromLabel",
      "negate",
      "staticForm",
      "==",
      ">=",
      "-",
      ">>=",
      ">>",
      "return",
      "fail",
      "mfix",
      "guard",
      "fmap",
      "<*>",
      "enumFrom",
      "enumFromThen",
      "enumFromTo",
      "enumFromThenTo",
      "arr",
      ">>>",
      "first",
      "app",
      "|||",
      "loop",
      "noMethodBindingError"
    ]

-- | The exports of the given modules. The value of each module is lazy: a
-- caller can read the exports of a module when a unit first needs them.
moduleExportsFromList :: [(ModuleKey, Exports)] -> ModuleExports
moduleExportsFromList entries = moduleExportsFromEntries [(key, LazyMap.singleton (moduleKeyPackage key) scope) | (key, Exports scope) <- entries]

moduleExportsFromScopes :: [(ModuleKey, Scope)] -> ModuleExports
moduleExportsFromScopes entries = moduleExportsFromEntries [(key, Map.singleton (moduleKeyPackage key) scope) | (key, scope) <- entries]

moduleExportsFromEntries :: [(ModuleKey, Map.Map Package Scope)] -> ModuleExports
moduleExportsFromEntries entries =
  ModuleExports
    ( LazyMap.fromListWith
        (flip Map.union)
        [(name, byPackage) | (ModuleKey _ name, byPackage) <- entries]
    )
    Map.empty
    Map.empty
    []

-- | Attach the original package unit and module to module reexports.
moduleExportsWithOrigins :: [(ModuleKey, (PackageId, Text))] -> ModuleExports -> ModuleExports
moduleExportsWithOrigins entries (ModuleExports scopes origins boots shared)
  -- Almost all entries give the module itself. They do not go into the map.
  | Map.null origins = ModuleExports scopes (Map.fromList (filter (uncurry isReexport) entries)) boots shared
  | otherwise = ModuleExports scopes (Map.filterWithKey isReexport (Map.union (Map.fromList entries) origins)) boots shared
  where
    isReexport (ModuleKey package name) origin = origin /= (packageId package, name)

-- | Every module the map holds a scope for.
moduleExportKeys :: ModuleExports -> [ModuleKey]
moduleExportKeys exports =
  [ModuleKey package name | (name, byPackage) <- Map.toList (allScopes exports), package <- Map.keys byPackage]

lookupModuleExport :: ModuleKey -> ModuleExports -> Maybe Exports
lookupModuleExport key exports = Exports <$> lookupExportScope key exports

-- | The modules that export a top-level entity. An export cannot change
-- the name of an entity, thus a module exports the entity with its own
-- name. The result is in the order of the module names.
modulesExporting :: ModuleExports -> GlobalName -> [ModuleKey]
modulesExporting exports global =
  [ ModuleKey package name
  | (name, byPackage) <- Map.toList (allScopes exports),
    (package, scope) <- Map.toList byPackage,
    Map.lookup (globalNameText global) (entities scope) == Just (EntityGlobal global)
  ]
  where
    entities =
      case globalNameNamespace global of
        ResolutionNamespaceType -> scopeTypes
        _ -> scopeTerms

lookupExportScope :: ModuleKey -> ModuleExports -> Maybe Scope
lookupExportScope (ModuleKey package name) exports =
  Map.lookup package (scopesNamed name exports)

filterModuleExports :: (ModuleKey -> Bool) -> ModuleExports -> ModuleExports
filterModuleExports keep (ModuleExports byName origins boots shared) =
  ModuleExports
    (keptScopes byName)
    (Map.filterWithKey (\key _ -> keep key) origins)
    (Map.filterWithKey (\key _ -> keep key) boots)
    (map keptScopes shared)
  where
    keptScopes = Map.mapMaybeWithKey (\name byPackage -> nonEmpty (Map.filterWithKey (\package _ -> keep (ModuleKey package name)) byPackage))
    nonEmpty entries = if Map.null entries then Nothing else Just entries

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
      scope {scopeMethods = Map.unionWith mergeNames (scopeMethods scope) separateMethods}
      where
        separateMethods =
          Map.fromList
            [ (className, exportedMethods)
            | source@(candidate, _) <- sources,
              (className, methods) <- sourceMembers scopeTypes scopeMethods (scopeMethods scope) source,
              let exportedMethods = exportedNames scopeTerms candidate scope methods,
              not (null exportedMethods)
            ]

    -- A class item without members exports the class alone, but a
    -- separate item can export an associated type of it, as @module Styles
    -- (HasStyleName, StyleName)@ of pandoc does. The type stays an
    -- associated type of the class: an item @C(..)@ in a module that
    -- imports both names it, as in GHC.
    withSeparatelyExportedAssociatedTypes sources scope =
      scope {scopeAssociatedTypes = Map.unionWith mergeNames (scopeAssociatedTypes scope) separateAssociatedTypes}
      where
        separateAssociatedTypes =
          Map.fromList
            [ (className, exportedAssociatedTypes)
            | source@(candidate, _) <- sources,
              (className, associatedTypes) <- sourceMembers scopeTypes scopeAssociatedTypes (scopeAssociatedTypes scope) source,
              let exportedAssociatedTypes = exportedNames scopeTypes candidate scope associatedTypes,
              not (null exportedAssociatedTypes)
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
      scope {scopeRecordFields = Map.unionWith mergeNames (scopeRecordFields scope) synonymFields}
      where
        synonymFields =
          Map.fromListWith
            (<>)
            [ (constructor, exportedFields)
            | source@(candidate, _) <- sources,
              (constructor, fields) <- sourceMembers scopeTerms scopeRecordFields (scopeRecordFields scope) source,
              let exportedFields = exportedNames scopeTerms candidate scope fields,
              not (null exportedFields)
            ]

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

-- | The entry a map holds for one key, as a map of its own. An export or
-- import item names one entity, so this is a lookup rather than a walk over
-- the whole scope.
restrictToKey :: Text -> Map.Map Text value -> Map.Map Text value
restrictToKey name entries =
  case Map.lookup name entries of
    Nothing -> Map.empty
    Just value -> Map.singleton name value

-- | Select a type with its bundled members. A bundled member that is a
-- term but not a constructor, a record field, or a method of the type is a
-- pattern synonym. It becomes a constructor of the exported type.
--
-- The scopes are in the order of their priority. The result is the same as
-- for their union, but the function makes no union of full scopes.
--
-- The first argument tells if a scope can have a selector with a name of
-- its own. The members are the members that the item names. The last
-- argument tells if the item also has @..@, which names all the members.
selectTypeWithMembers :: Bool -> Text -> [Scope] -> [Text] -> Bool -> Scope
selectTypeWithMembers hasSelectorNames name scopes namedMembers withAll =
  emptyScope
    { scopeTerms =
        if hasSelectorNames
          then Map.unions [ownedSelectors, selectorNames, selectKeysAmong scopeTerms (termMembers `Set.difference` fieldOnlyLabels) scopes]
          else selectKeysAmong scopeTerms termMembers scopes,
      scopeTypes = selectKeysAmong scopeTypes (Set.insert name associatedSet) scopes `Map.union` dataConstructorTypes,
      scopeConstructors = bundledConstructors,
      scopeRecordFields = entriesOf fieldsOf constructorMembers `Map.union` exportedFields,
      scopeMethods = maybe Map.empty (Map.singleton name) (firstEntry scopeMethods name scopes),
      scopeAssociatedTypes =
        if null bundledAssociatedTypes then Map.empty else Map.singleton name bundledAssociatedTypes,
      scopeFixities = selectKeysAmong scopeFixities termMembers scopes,
      scopeTypeFixities = selectKeysAmong scopeTypeFixities (Set.insert name associatedSet) scopes
    }
  where
    members
      | withAll = namedMembers <> ownMembers
      | otherwise = namedMembers
    memberSet = Set.fromList members
    -- An associated type is a type name only. A term with the same name is
    -- a different entity: an imported operator, or a constructor of an
    -- associated data family. As in GHC, the item does not give that term,
    -- unless the term is also a member, such as a method of the class.
    termMembers
      | null bundledAssociatedTypes = memberSet
      | otherwise = memberSet `Set.difference` (associatedSet `Set.difference` Set.fromList ownTermMembers)
    uniqueMembers = nubNames members
    -- Most members are fields and methods. Such a name is not the name of a
    -- constructor or of a type.
    constructorMembers = Set.filter canNameConstructor termMembers
    associatedSet = Set.fromList bundledAssociatedTypes
    knownConstructors = constructorsAmong name scopes
    existingConstructors = fromMaybe [] knownConstructors
    -- The fields of the constructors of the type. The members and the
    -- exports both need them, thus the function finds them one time.
    knownFields = LazyMap.fromList [(constructor, recordFieldsAmong constructor scopes) | constructor <- existingConstructors]
    fieldsOf constructor = fromMaybe (recordFieldsAmong constructor scopes) (Map.lookup constructor knownFields)
    -- An item such as @T(f)@ exports the field @f@ but not the constructor
    -- of @T@. The field stays a field of the constructor, so that an
    -- import item @T(..)@ in a different module gives the field.
    exportedFields =
      Map.filter
        (not . null)
        (Map.map (filter (`Set.member` memberSet)) (entriesOf fieldsOf (Set.fromList (filter (`Set.notMember` memberSet) existingConstructors))))
    -- The type data constructors among the members. See
    -- 'typeDataConstructorTypes'.
    dataConstructorTypes =
      Map.filterWithKey
        (\member entity -> isTypeDataEntity entity && firstEntry scopeTerms member scopes == Just entity)
        (selectKeysAmong scopeTypes constructorMembers scopes)
    -- A duplicate field label names the selector of this type, not the
    -- selector of the other type that has the same label.
    fieldSelectors = selectorsNamed fieldSelectorName
    ownedSelectors = Map.fromListWith (\_ first -> first) [(member, entity) | (member, _, entity) <- fieldSelectors]
    selectorNames = Map.fromList ([(selector, entity) | (_, selector, entity) <- fieldSelectors] <> fieldOnlyEntries)
    -- A field without a selector function keeps its own name, and its label
    -- stays out of the term namespace.
    fieldOnlyFields = selectorsNamed fieldOnlyName
    fieldOnlyEntries = [(selector, entity) | (_, selector, entity) <- fieldOnlyFields]
    -- Search for the start of the name before a search for each constructor.
    selectorsNamed selectorName
      | not hasSelectorNames = []
      | otherwise =
          [ (member, selector, entity)
          | member <- uniqueMembers,
            hasName (selectorName member ""),
            constructor <- existingConstructors,
            let selector = selectorName member constructor,
            Just entity <- [firstEntry scopeTerms selector scopes]
          ]
    hasName start = any (maybe False ((start `T.isPrefixOf`) . fst) . Map.lookupGE start . scopeTerms) scopes
    -- The label of a field without a selector function is not a term of
    -- the type. A term with the same label in the scope is a different
    -- entity, for example an imported class method, and the item does not
    -- give it.
    fieldOnlyLabels = Set.fromList [member | (member, _, _) <- fieldOnlyFields]
    bundledAssociatedTypes =
      nubNames ([member | member <- ownAssociatedTypes, member `Set.member` memberSet] <> filter isAssociated members)
    -- See 'isAssociatedType'. A data family can have the name of the
    -- class, thus the constructors do not show that the type is no class.
    isAssociated member
      | canNameConstructor member,
        Just resolvedClass <- itemType,
        Just resolvedType <- firstEntry scopeTypes member scopes,
        -- The constructor of a type can have the name of the type.
        resolvedType /= resolvedClass =
          firstEntry scopeMethodClasses resolvedType scopes == Just resolvedClass
      | otherwise = False
    itemType = firstEntry scopeTypes name scopes
    -- The members that the type itself does not have. Almost all items have
    -- none. Only the other items need the fields and the methods of all the
    -- types in the scope.
    foreignMembers
      | null namedMembers = []
      | otherwise = [member | member <- nubNames namedMembers, member `Set.member` termMembers, member `Set.notMember` Set.fromList ownMembers, isJust (firstEntry scopeTerms member scopes)]
    ownMembers = ownTermMembers <> ownAssociatedTypes
    ownTermMembers = termMembersWith existingConstructors fieldsOf name scopes
    -- An item @D.T (P)@ can bundle a pattern synonym @P@ with a data type.
    -- A different scope can have a class @T@ with an associated type @P@.
    -- That class is not the parent, thus only a scope with the type of the
    -- item gives the associated types.
    ownAssociatedTypes =
      fromMaybe [] (firstEntry scopeAssociatedTypes name [scope | scope <- scopes, Map.lookup name (scopeTypes scope) == itemType])
    bundledPatternSynonyms
      | null foreignMembers = []
      | otherwise = filter (`Set.notMember` otherMembers) foreignMembers
    otherMembers =
      Set.fromList (concat [names | scope <- scopes, names <- Map.elems (scopeRecordFields scope) <> Map.elems (scopeMethods scope)])
    bundledConstructors
      | isJust knownConstructors || not (null bundledPatternSynonyms) =
          Map.singleton name (existingConstructors <> bundledPatternSynonyms)
      | otherwise = Map.empty

-- | Whether a name can be the name of a constructor or of a type. The name
-- of a variable starts with a lowercase letter or with an underscore.
canNameConstructor :: Text -> Bool
canNameConstructor name =
  case T.uncons name of
    Just (first, _) -> not (isLower first || first == '_')
    Nothing -> True

-- | Whether the entity of a type name is a constructor of a type data
-- declaration.
isTypeDataEntity :: Entity -> Bool
isTypeDataEntity entity =
  case entity of
    EntityGlobal global -> globalNameNamespace global == ResolutionNamespaceTerm
    _ -> False

-- | The entry of the first scope that has the key.
firstEntry :: (Ord key) => (Scope -> Map.Map key value) -> key -> [Scope] -> Maybe value
firstEntry entries key = go
  where
    go [] = Nothing
    go (scope : rest) =
      case Map.lookup key (entries scope) of
        Nothing -> go rest
        found -> found

-- | The entries of a set of keys. The first scope that has a key gives its
-- entry.
selectKeysAmong :: (Scope -> Map.Map Text value) -> Set Text -> [Scope] -> Map.Map Text value
selectKeysAmong entries keys scopes =
  case scopes of
    -- Most modules have no fixities, and most types are own types.
    [scope] | Map.null (entries scope) -> Map.empty
    _ -> entriesOf (\key -> firstEntry entries key scopes) keys

-- | The entries that a function gives for a set of keys.
entriesOf :: (Text -> Maybe value) -> Set Text -> Map.Map Text value
entriesOf entry keys =
  Map.fromDistinctAscList [(key, value) | key <- Set.toAscList keys, Just value <- [entry key]]

-- | The constructors of a type in the union of some scopes, as
-- 'unionConstructors' combines them.
constructorsAmong :: Text -> [Scope] -> Maybe [Text]
constructorsAmong name = go Nothing Nothing
  where
    go _ found [] = found
    go leftType found (scope : rest) =
      let rightType = Map.lookup name (scopeTypes scope)
          combined =
            case (found, Map.lookup name (scopeConstructors scope)) of
              (Just left, Just right) -> Just (sameTypeConstructors leftType rightType left right)
              (left, right) -> left <|> right
       in go (leftType <|> rightType) combined rest

-- | The record fields of a constructor in the union of some scopes.
recordFieldsAmong :: Text -> [Scope] -> Maybe [Text]
recordFieldsAmong constructor scopes =
  case mapMaybe (Map.lookup constructor . scopeRecordFields) scopes of
    [] -> Nothing
    first : rest -> Just (List.foldl' mergeNames first rest)

-- | 'allTypeMembers' for the union of some scopes.
allTypeMembersAmong :: Text -> [Scope] -> [Text]
allTypeMembersAmong name scopes =
  termMembersWith (fromMaybe [] (constructorsAmong name scopes)) (`recordFieldsAmong` scopes) name scopes
    <> fromMaybe [] (firstEntry scopeAssociatedTypes name scopes)

-- | The members of a type that are terms: the constructors, the record
-- fields, and the methods. The type has known constructors. The function
-- gives the record fields of a constructor.
termMembersWith :: [Text] -> (Text -> Maybe [Text]) -> Text -> [Scope] -> [Text]
termMembersWith constructors fieldsOf name scopes =
  constructors <> recordFields <> fromMaybe [] (firstEntry scopeMethods name scopes)
  where
    recordFields = concatMap (fromMaybe [] . fieldsOf) constructors

-- | The names of the first list, and then the names that only the second
-- list has. The result has each name one time.
mergeNames :: [Text] -> [Text] -> [Text]
mergeNames left right
  | left == right = nubNames left
  | otherwise = nubNames (left <> right)

-- | The same as 'List.nub'. A type can have more than 1000 constructors or
-- fields, thus a long list uses a set.
nubNames :: [Text] -> [Text]
nubNames names
  | null (drop 8 names) = List.nub names
  | otherwise = nubOrd names

-- | Whether 'nubNames' removes a name.
repeatsName :: [Text] -> Bool
repeatsName names
  | null (drop 8 names) = repeats names
  | otherwise = Set.size (Set.fromList names) /= length names
  where
    repeats [] = False
    repeats (name : rest) = name `elem` rest || repeats rest

-- | The type names of the given names that are constructors of a type data
-- declaration. An item @T(..)@ gives such a constructor as a term. The
-- constructor is also a type name, with the same entity.
typeDataConstructorTypes :: Set Text -> Scope -> Map.Map Text Entity
typeDataConstructorTypes names scope =
  Map.filterWithKey isTypeDataConstructor (Map.restrictKeys (scopeTypes scope) names)
  where
    isTypeDataConstructor name entity@(EntityGlobal global) =
      globalNameNamespace global == ResolutionNamespaceTerm && Map.lookup name (scopeTerms scope) == Just entity
    isTypeDataConstructor _ _ = False

allTypeMembers :: Text -> Scope -> [Text]
allTypeMembers name scope = allTermMembers name scope <> associatedTypeMembers name scope

-- | The members of a type or class that are terms: the constructors, the
-- record fields, and the methods.
allTermMembers :: Text -> Scope -> [Text]
allTermMembers name scope =
  constructors <> recordFields <> methods
  where
    constructors = Map.findWithDefault [] name (scopeConstructors scope)
    recordFields = concatMap (\constructor -> Map.findWithDefault [] constructor (scopeRecordFields scope)) constructors
    methods = Map.findWithDefault [] name (scopeMethods scope)

-- | The members of a type that an import gives when it does not give the
-- type. The first scope is the full exports of the module, and the second
-- scope is the part that the import gives. A member name, a field selector
-- name, or a field-only name counts only if both scopes give the same
-- entity for it. The member facts come from the full exports.
hiddenTypeMembers :: Text -> Scope -> Scope -> Scope
hiddenTypeMembers name full filtered =
  emptyScope
    { scopeTerms = Map.filterWithKey sameEntityInFull (Map.restrictKeys (scopeTerms filtered) candidates),
      scopeConstructors = restrictToKey name (scopeConstructors full),
      scopeRecordFields = Map.restrictKeys (scopeRecordFields full) (Set.fromList constructors),
      scopeMethods = restrictToKey name (scopeMethods full)
    }
  where
    constructors = Map.findWithDefault [] name (scopeConstructors full)
    members = allTypeMembers name full
    candidates =
      Set.fromList
        ( members
            <> [ selector
               | constructor <- constructors,
                 label <- Map.findWithDefault [] constructor (scopeRecordFields full),
                 selector <- [fieldSelectorName label constructor, fieldOnlyName label constructor]
               ]
        )
    sameEntityInFull key entity = Map.lookup key (scopeTerms full) == Just entity

-- | The associated type families that a class bundles in an export or
-- import item such as @C(..)@.
associatedTypeMembers :: Text -> Scope -> [Text]
associatedTypeMembers name scope = Map.findWithDefault [] name (scopeAssociatedTypes scope)

-- | Does a type name in the scope name an associated type of the class? An
-- import can give the type without its class. Then the class does not bundle
-- the type, but the type stays an associated type of the class.
isAssociatedType :: Text -> Scope -> Text -> Bool
isAssociatedType className scope name =
  case (Map.lookup className (scopeTypes scope), Map.lookup name (scopeTypes scope)) of
    (Just resolvedClass, Just resolvedType) -> Map.lookup resolvedType (scopeMethodClasses scope) == Just resolvedClass
    _ -> False

-- | The @pattern@ and @data@ namespace keywords select a term in an import
-- or export list.
isTermNamespace :: IEEntityNamespace -> Bool
isTermNamespace namespace =
  case namespace of
    IEEntityNamespaceType -> False
    IEEntityNamespacePattern -> True
    IEEntityNamespaceData -> True

exportBundledMemberName :: IEBundledMember -> Text
exportBundledMemberName = nameOccurrence . ieBundledMemberName

-- | The top-level scope of one module. The first argument is the scope of
-- the imports of the module. It gives the record fields of each imported
-- constructor. A record wildcard in a top-level pattern binding binds one
-- name for each such field.
topLevelScope :: Scope -> Package -> [Extension] -> Module -> Scope
topLevelScope imported package extensions modu =
  topLevelScopeAmong (moduleDecls modu) imported package extensions modu

-- | The names that the declarations of a module bind, as 'topLevelScope'
-- gives them. The first argument is all the declarations of the module,
-- and the module can have only a part of them, such as the declarations
-- up to the end of a declaration group. A record field gets the same
-- selector as in the full module: a field label that a declaration of a
-- later group also declares names a selector of its own.
topLevelScopeAmong :: [Decl] -> Scope -> Package -> [Extension] -> Module -> Scope
topLevelScopeAmong allDecls imported package extensions modu =
  withUniqueOccurrences
    emptyScope
      { -- The last entry of a name wins. The entries of the selectors come
        -- after the names of the declarations.
        scopeTerms =
          List.foldl' (\terms (name, entity) -> Map.insert name entity terms) declaredTermEntities selectors,
        -- A constructor of a type data declaration is a type name. It
        -- keeps the entity of the term namespace: the type checker knows
        -- it as a promoted constructor.
        scopeTypes =
          Map.fromList
            [ (unqualifiedNameOccurrence name, qualify namespace (unqualifiedNameOccurrence name))
            | names <- declaredFacts,
              (namespace, typeNames) <- [(ResolutionNamespaceTerm, declaredTypeDataConstructors names), (ResolutionNamespaceType, declaredTypes names)],
              name <- typeNames
            ],
        -- Each data instance of a data family adds constructors to the
        -- entry of the family, so keep the constructors of all instances.
        scopeConstructors = factsWith (Map.unionWith (<>)) declaredConstructors,
        scopeRecordFields = facts declaredRecordFields,
        scopeMethods = facts declaredMethods,
        scopeAssociatedTypes = facts declaredAssociatedTypes,
        scopeFixities = Map.filterWithKey (\name _ -> Set.notMember name onlyTypes) fixities,
        scopeTypeFixities = Map.filterWithKey (\name _ -> Set.notMember name onlyTerms) fixities
      }
  where
    hasFieldSelectors = FieldSelectors `elem` extensions
    qualify namespace name = EntityGlobal (GlobalName name (packageId package) (moduleKey modu) namespace)
    declared = [(decl, declExportedNames visibleFields decl) | decl <- moduleDecls modu]
    -- Most declarations are bindings and signatures. They have only terms,
    -- thus the other parts of the scope do not examine them.
    factDecls = filter (not . declaresOnlyTerms) (moduleDecls modu)
    declaredFacts = map (declExportedNames visibleFields) factDecls
    -- Each binding and each signature of a function gives its name. The
    -- entity is the same.
    declaredTermEntities =
      List.foldl' (\terms (decl, names) -> List.foldl' addTerm terms (withoutLabels decl (declaredTerms names))) Map.empty declared
    addTerm terms name
      | Map.member occurrence terms = terms
      | otherwise = Map.insert occurrence (qualify ResolutionNamespaceTerm occurrence) terms
      where
        !occurrence = unqualifiedNameOccurrence name
    -- The facts of the last declaration win.
    facts :: (DeclExports -> Map.Map Text value) -> Map.Map Text value
    facts = factsWith (flip Map.union)
    -- Most declarations do not have a given fact. The function gets the facts of the
    -- declarations above, and then the facts of one declaration.
    factsWith :: (Map.Map Text value -> Map.Map Text value -> Map.Map Text value) -> (DeclExports -> Map.Map Text value) -> Map.Map Text value
    factsWith join select = List.foldl' add Map.empty declaredFacts
      where
        add found names
          | Map.null new = found
          | Map.null found = new
          | otherwise = join found new
          where
            !new = select names
    fixities = facts declaredFixities
    selectors
      -- A field label that two declarations of the module declare names two
      -- selectors. Each selector gets its own name, and the label names one
      -- of them. A record export or a field declaration finds each selector
      -- by its own name.
      | hasFieldSelectors =
          [ (name, qualify ResolutionNamespaceTerm selector)
          | (label, selector) <- duplicateFieldSelectorsAmong allDecls factDecls,
            name <- [selector, label]
          ]
      -- With NoFieldSelectors, a record field is not a term: its label does
      -- not name the selector. Each field gets a name of its own, and only a
      -- record update, a record export, or a field declaration finds it.
      | otherwise =
          [ (name, qualify ResolutionNamespaceTerm name)
          | (constructor, labels) <- concatMap declRecordFieldOwners factDecls,
            label <- labels,
            let name = fieldOnlyName label constructor
          ]
    -- With NoFieldSelectors, the labels of the record fields of a declaration
    -- are not terms of the module.
    withoutLabels decl names
      | hasFieldSelectors = names
      | otherwise =
          let labels = concatMap snd (declRecordFieldOwners decl)
           in filter ((`notElem` labels) . unqualifiedNameOccurrence) names
    -- A pattern binding can come before the data declaration that gives it
    -- the record fields, so collect all fields of the module first.
    visibleFields =
      imported
        { scopeRecordFields =
            Map.unions
              ( [fields | decl <- factDecls, let fields = declaredRecordFields (declExportedNames emptyScope decl)]
                  <> [scopeRecordFields imported]
              )
        }
    -- A fixity declaration gives the fixity to each entity of the module
    -- with that name. A name that the module declares only as a type gets
    -- no term fixity, and a name that it declares only as a term gets no
    -- type fixity. Thus the fixity of an imported entity of the other
    -- namespace stays.
    ownDeclared = map (declExportedNames visibleFields) allDecls
    ownTerms = Set.fromList (map unqualifiedNameOccurrence (concatMap declaredTerms ownDeclared))
    ownTypes = Set.fromList (map unqualifiedNameOccurrence (concatMap (\names -> declaredTypes names <> declaredTypeDataConstructors names) ownDeclared))
    onlyTypes = ownTypes `Set.difference` ownTerms
    onlyTerms = ownTerms `Set.difference` ownTypes

-- | The names that one declaration adds to the module scope: terms, types,
-- constructors by type, record fields by constructor, methods by class,
-- associated type families by class, and operator fixities.
data DeclExports = DeclExports
  { declaredTerms :: [UnqualifiedName],
    declaredTypes :: [UnqualifiedName],
    -- | The constructors of a type data declaration. They are also in
    -- 'declaredTerms'.
    declaredTypeDataConstructors :: [UnqualifiedName],
    -- | The constructors of each type.
    declaredConstructors :: Map.Map Text [Text],
    -- | The record fields of each constructor.
    declaredRecordFields :: Map.Map Text [Text],
    -- | The methods of each class.
    declaredMethods :: Map.Map Text [Text],
    -- | The associated type families of each class.
    declaredAssociatedTypes :: Map.Map Text [Text],
    declaredFixities :: Map.Map Text OperatorFixity
  }

declExportedNames :: Scope -> Decl -> DeclExports
declExportedNames fieldScope decl =
  case decl of
    DeclSourceSpan _ inner -> declExportedNames fieldScope inner
    DeclValue valueDecl ->
      case valueDecl of
        FunctionBind name _ -> noDeclExports {declaredTerms = [name]}
        PatternBind _ pat _ ->
          noDeclExports {declaredTerms = (map snd (collectPatVarBinders fieldScope Nothing pat))}
    DeclTypeSig names _ -> noDeclExports {declaredTerms = names}
    DeclForeign foreignDecl
      | foreignDirection foreignDecl == ForeignImport ->
          noDeclExports {declaredTerms = [foreignName foreignDecl]}
      | otherwise -> noDeclExports
    DeclFixity assoc mNamespace mPrec ops
      | mNamespace /= Just IEEntityNamespaceType ->
          noDeclExports
            { declaredFixities =
                Map.fromList [(unqualifiedNameOccurrence op, OperatorFixity assoc (fromMaybe 9 mPrec)) | op <- ops]
            }
      | otherwise -> noDeclExports
    DeclClass classDecl ->
      let className = binderHeadName (classDeclHead classDecl)
          methodNames = classDeclMethodNames (classDeclItems classDecl)
          associatedNames = classDeclAssociatedTypeNames (classDeclItems classDecl)
       in noDeclExports
            { declaredTerms = methodNames,
              declaredTypes = className : associatedNames,
              declaredMethods = Map.singleton (unqualifiedNameOccurrence className) (map unqualifiedNameOccurrence methodNames),
              declaredAssociatedTypes = Map.singleton (unqualifiedNameOccurrence className) (map unqualifiedNameOccurrence associatedNames),
              declaredFixities = classDeclFixities (classDeclItems classDecl)
            }
    DeclTypeData dataDecl ->
      (dataDeclExports (dataDeclHead dataDecl) (dataDeclConstructors dataDecl))
        { declaredTypeDataConstructors = concatMap dataConDeclConstructors (dataDeclConstructors dataDecl)
        }
    DeclData dataDecl ->
      dataDeclExports (dataDeclHead dataDecl) (dataDeclConstructors dataDecl)
    DeclNewtype newtypeDecl ->
      let typeName = binderHeadName (newtypeDeclHead newtypeDecl)
          constructors = maybeToList (newtypeDeclConstructor newtypeDecl)
       in noDeclExports
            { declaredTerms = dataDeclTermNames constructors,
              declaredTypes = [typeName],
              declaredConstructors = constructorMap typeName (concatMap dataConDeclConstructors constructors),
              declaredRecordFields = recordFieldMap constructors
            }
    DeclDataFamilyDecl familyDecl ->
      noDeclExports {declaredTypes = [binderHeadName (dataFamilyDeclHead familyDecl)]}
    DeclDataFamilyInst familyInst -> dataFamilyInstExports familyInst
    DeclTypeFamilyDecl familyDecl ->
      case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
        Just name -> noDeclExports {declaredTypes = [name]}
        Nothing -> noDeclExports
    DeclTypeSyn typeSynDecl -> noDeclExports {declaredTypes = [binderHeadName (typeSynHead typeSynDecl)]}
    DeclPatSyn patSyn ->
      let name = patSynDeclName patSyn
          fields = patSynFieldNames patSyn
       in noDeclExports {declaredTerms = name : fields, declaredRecordFields = patSynRecordFieldMap name fields}
    DeclPatSynSig names _ -> noDeclExports {declaredTerms = names}
    -- The data family instances of a class instance bind their constructors
    -- and record fields at the top level, as @data instance@ declarations do.
    DeclInstance instanceDecl ->
      foldr unionDeclExports noDeclExports (mapMaybe instanceItemDataFamilyExports (instanceDeclItems instanceDecl))
    _ -> noDeclExports

-- | Whether 'declExportedNames' gives only 'declaredTerms' for a
-- declaration, and the declaration has no record fields.
declaresOnlyTerms :: Decl -> Bool
declaresOnlyTerms decl =
  case decl of
    DeclSourceSpan _ inner -> declaresOnlyTerms inner
    DeclValue {} -> True
    DeclTypeSig {} -> True
    DeclPatSynSig {} -> True
    DeclForeign {} -> True
    DeclPragma {} -> True
    _ -> False

noDeclExports :: DeclExports
noDeclExports =
  DeclExports
    { declaredTerms = [],
      declaredTypes = [],
      declaredTypeDataConstructors = [],
      declaredConstructors = Map.empty,
      declaredRecordFields = Map.empty,
      declaredMethods = Map.empty,
      declaredAssociatedTypes = Map.empty,
      declaredFixities = Map.empty
    }

unionDeclExports :: DeclExports -> DeclExports -> DeclExports
unionDeclExports left right =
  DeclExports
    { declaredTerms = declaredTerms left <> declaredTerms right,
      declaredTypes = declaredTypes left <> declaredTypes right,
      declaredTypeDataConstructors = declaredTypeDataConstructors left <> declaredTypeDataConstructors right,
      declaredConstructors = Map.unionWith (<>) (declaredConstructors left) (declaredConstructors right),
      declaredRecordFields = Map.union (declaredRecordFields left) (declaredRecordFields right),
      declaredMethods = Map.union (declaredMethods left) (declaredMethods right),
      declaredAssociatedTypes = Map.union (declaredAssociatedTypes left) (declaredAssociatedTypes right),
      declaredFixities = Map.union (declaredFixities left) (declaredFixities right)
    }

-- | The names a data family instance inside a class instance binds.
instanceItemDataFamilyExports :: InstanceDeclItem -> Maybe DeclExports
instanceItemDataFamilyExports item =
  case item of
    InstanceItemSourceSpan _ inner -> instanceItemDataFamilyExports inner
    InstanceItemDataFamilyInst familyInst -> Just (dataFamilyInstExports familyInst)
    _ -> Nothing

-- | The field selectors of a record pattern synonym.
patSynFieldNames :: PatSynDecl -> [UnqualifiedName]
patSynFieldNames patSyn =
  case patSynDeclArgs patSyn of
    PatSynRecordArgs fields -> map (mkUnqualifiedName NameVarId) fields
    _ -> []

patSynRecordFieldMap :: UnqualifiedName -> [UnqualifiedName] -> Map.Map Text [Text]
patSynRecordFieldMap name fields
  | null fields = Map.empty
  | otherwise = Map.singleton (unqualifiedNameOccurrence name) (map unqualifiedNameOccurrence fields)

dataFamilyInstExports :: DataFamilyInst -> DeclExports
dataFamilyInstExports familyInst =
  case typeFamilyHeadName (dataFamilyInstHead familyInst) of
    Nothing -> base
    Just familyName -> base {declaredConstructors = constructorMap familyName constructorNames}
  where
    constructors = dataFamilyInstConstructors familyInst
    termNames = dataDeclTermNames constructors
    constructorNames = concatMap dataConDeclConstructors constructors
    base = noDeclExports {declaredTerms = termNames, declaredRecordFields = recordFieldMap constructors}

typeFamilyHeadName :: Type -> Maybe UnqualifiedName
typeFamilyHeadName ty = (\name -> mkUnqualifiedName (nameType name) (nameOccurrence name)) <$> typeHeadName ty

-- | The type constructor at the head of a type, as the source writes it.
typeHeadName :: Type -> Maybe Name
typeHeadName ty =
  case peelTypeHead ty of
    TCon name _ -> Just name
    TInfix _ name _ _ -> Just name
    TApp function _ -> typeHeadName function
    TTypeApp function _ -> typeHeadName function
    _ -> Nothing

dataDeclExports :: BinderHead UnqualifiedName -> [DataConDecl] -> DeclExports
dataDeclExports headBinder constructors =
  let typeName = binderHeadName headBinder
   in noDeclExports
        { declaredTerms = dataDeclTermNames constructors,
          declaredTypes = [typeName],
          declaredConstructors = constructorMap typeName (concatMap dataConDeclConstructors constructors),
          declaredRecordFields = recordFieldMap constructors
        }

constructorMap :: UnqualifiedName -> [UnqualifiedName] -> Map.Map Text [Text]
constructorMap typeName constructors =
  Map.singleton (unqualifiedNameOccurrence typeName) (map unqualifiedNameOccurrence constructors)

recordFieldMap :: [DataConDecl] -> Map.Map Text [Text]
recordFieldMap constructors =
  Map.fromList
    [ (unqualifiedNameOccurrence conName, concatMap (map unqualifiedNameOccurrence . fieldNames) fields)
    | (conName, fields) <- concatMap dataConDeclRecordFields constructors
    ]

classDeclMethodNames :: [ClassDeclItem] -> [UnqualifiedName]
classDeclMethodNames = concatMap go
  where
    go (ClassItemSourceSpan _ inner) = go inner
    go (ClassItemTypeSig names _) = names
    go (ClassItemDefaultSig name _) = [name]
    go _ = []

-- | The operator fixities that a class body declares for its methods.
classDeclFixities :: [ClassDeclItem] -> Map.Map Text OperatorFixity
classDeclFixities = Map.fromList . concatMap go
  where
    go (ClassItemSourceSpan _ inner) = go inner
    go (ClassItemFixity assoc mNamespace mPrec ops)
      | mNamespace /= Just IEEntityNamespaceType =
          [(unqualifiedNameOccurrence op, OperatorFixity assoc (fromMaybe 9 mPrec)) | op <- ops]
    go _ = []

-- | The associated type and data families that a class declares.
classDeclAssociatedTypeNames :: [ClassDeclItem] -> [UnqualifiedName]
classDeclAssociatedTypeNames = concatMap go
  where
    go (ClassItemSourceSpan _ inner) = go inner
    go (ClassItemTypeFamilyDecl familyDecl) = maybeToList (typeFamilyHeadName (typeFamilyDeclHead familyDecl))
    go (ClassItemDataFamilyDecl familyDecl) = [binderHeadName (dataFamilyDeclHead familyDecl)]
    go _ = []

-- | The term names that constructor declarations bind: the constructors
-- that the source names and their record field selectors.
dataDeclTermNames :: [DataConDecl] -> [UnqualifiedName]
dataDeclTermNames constructors =
  concatMap dataConDeclConstructors constructors
    <> concatMap (concatMap fieldNames . snd) (concatMap dataConDeclRecordFields constructors)

-- | The name of the selector of a duplicate record field. Two data
-- declarations of one module can declare the same field label when
-- DuplicateRecordFields is on. Each selector then gets this name, from the
-- label and the first constructor of its declaration, as in GHC.
fieldSelectorName :: Text -> Text -> Text
fieldSelectorName label constructor = "$sel:" <> label <> ":" <> constructor

-- | The name of the selector of a record field that a module declares
-- with NoFieldSelectors. Its first part differs from 'fieldSelectorName',
-- so a module that imports the field does not make the label a term.
fieldOnlyName :: Text -> Text -> Text
fieldOnlyName label constructor = "$fld:" <> label <> ":" <> constructor

-- | Whether a map has a name that the function makes, for a label and a
-- constructor. Such a name has a start that no other name has. Thus, one
-- search shows that no name of the function is necessary.
hasNameWithStart :: (Text -> Text -> Text) -> Map.Map Text value -> Bool
hasNameWithStart selectorName entries =
  maybe False ((start `T.isPrefixOf`) . fst) (Map.lookupGE start entries)
  where
    start = T.dropEnd 1 (selectorName "" "")

-- | Whether a map has the name of a selector with a name of its own.
hasSelectorName :: Map.Map Text value -> Bool
hasSelectorName entries = hasNameWithStart fieldSelectorName entries || hasNameWithStart fieldOnlyName entries

-- | Each record field with this label that a module declares with
-- NoFieldSelectors, if a scope has one. Each item has the first
-- constructor of the declaration that owns the field. Two data types can
-- declare fields with the same label, and then the scope has more than
-- one item.
lookupFieldOnlyCandidates :: Text -> Scope -> [(Text, Entity)]
lookupFieldOnlyCandidates label scope =
  after prefix
  where
    -- Almost no label has such a field. Thus, one search costs less than a
    -- split of the terms.
    after start =
      case Map.lookupGT start (scopeTerms scope) of
        Just (name, entity)
          | Just constructor <- T.stripPrefix prefix name -> (constructor, entity) : after name
        _ -> []
    prefix = "$fld:" <> label <> ":"

-- | Whether a top-level name is the selector of a duplicate record field
-- with this label, or of a field without a selector function.
isFieldSelectorOf :: Text -> Text -> Bool
isFieldSelectorOf label name =
  ("$sel:" <> label <> ":") `T.isPrefixOf` name || ("$fld:" <> label <> ":") `T.isPrefixOf` name

-- | The duplicate field labels of the second list of declarations, with
-- their selector names. A label is a duplicate when the declarations of
-- the first list declare it more than one time.
duplicateFieldSelectorsAmong :: [Decl] -> [Decl] -> [(Text, Text)]
duplicateFieldSelectorsAmong allDecls decls =
  [ (label, fieldSelectorName label constructor)
  | (constructor, labels) <- concatMap declRecordFieldOwners decls,
    label <- labels,
    MonoidMap.get label counts > 1
  ]
  where
    counts :: MonoidMap Text (Sum Int)
    counts = MonoidMap.fromList [(label, 1) | (_, labels) <- concatMap declRecordFieldOwners allDecls, label <- labels]

-- | The first constructor that a declaration names. A duplicate record
-- field takes its selector name from it.
declarationFirstConstructor :: [DataConDecl] -> Maybe Text
declarationFirstConstructor constructors =
  case concatMap dataConDeclConstructors constructors of
    first : _ -> Just (unqualifiedNameOccurrence first)
    [] -> Nothing

-- | The first constructor and the field labels of each declaration that
-- declares record fields.
declRecordFieldOwners :: Decl -> [(Text, [Text])]
declRecordFieldOwners decl =
  case decl of
    DeclSourceSpan _ inner -> declRecordFieldOwners inner
    DeclData dataDecl -> owner (dataDeclConstructors dataDecl)
    DeclNewtype newtypeDecl -> owner (maybeToList (newtypeDeclConstructor newtypeDecl))
    DeclDataFamilyInst familyInst -> owner (dataFamilyInstConstructors familyInst)
    DeclInstance instanceDecl -> concatMap instanceItemOwners (instanceDeclItems instanceDecl)
    _ -> []
  where
    instanceItemOwners item =
      case item of
        InstanceItemSourceSpan _ inner -> instanceItemOwners inner
        InstanceItemDataFamilyInst familyInst -> owner (dataFamilyInstConstructors familyInst)
        _ -> []
    owner constructors =
      case (declarationFirstConstructor constructors, labelsOf constructors) of
        (Just first, labels@(_ : _)) -> [(first, labels)]
        _ -> []
    labelsOf constructors =
      List.nub (map unqualifiedNameOccurrence (concatMap (concatMap fieldNames . snd) (concatMap dataConDeclRecordFields constructors)))

-- | The constructors that one declaration names. Built-in syntax such as
-- @(,)@, @(# | #)@ and @[]@ binds no name: a use of it resolves to
-- 'EntitySyntax' without consulting the scope, so the scope holds no
-- entry for it.
dataConDeclConstructors :: DataConDecl -> [UnqualifiedName]
dataConDeclConstructors dataConDecl =
  case dataConDecl of
    DataConSourceSpan _ inner -> dataConDeclConstructors inner
    PrefixCon _ _ name _ -> [name]
    InfixCon _ _ _ name _ -> [name]
    RecordCon _ _ name _ -> [name]
    GadtCon _ _ names _ -> names
    TupleCon {} -> []
    UnboxedSumCon {} -> []
    ListCon {} -> []

dataConDeclRecordFields :: DataConDecl -> [(UnqualifiedName, [FieldDecl])]
dataConDeclRecordFields dataConDecl =
  let go d =
        case d of
          DataConSourceSpan _ inner -> go inner
          RecordCon _ _ name fields -> [(name, fields)]
          GadtCon _ _ names (GadtRecordBody fields _) -> [(name, fields) | name <- names]
          _ -> []
   in go dataConDecl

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

-- | A top-level scope with the names that the syntax and the builtins
-- give.
withSyntaxScopes :: Builtins -> Scope -> Scope
withSyntaxScopes wired topLevel =
  topLevel
    { scopeTerms = maybe id (addName ":" . fst) consName (scopeTerms topLevel),
      scopeTypes = maybe id (addName "~" . fst) equalityName (scopeTypes topLevel) `Map.union` builtinTypes,
      scopeFixities = maybe id (addName ":") (snd =<< consName) (scopeFixities topLevel),
      scopeTypeFixities = maybe id (addName "~") (snd =<< equalityName) (scopeTypeFixities topLevel)
    }
  where
    ImplicitSyntax consName equalityName = builtinImplicitSyntax wired
    addName :: Text -> value -> Map.Map Text value -> Map.Map Text value
    addName = Map.insertWith (\_ known -> known)

-- | The own top-level names of a module. They are also in scope qualified
-- by the module name, so @M.x@ inside module @M@ names the local @x@.
qualifiedOwnScope :: Module -> Scope -> Scope
qualifiedOwnScope modu unqualifiedOwnScope =
  insertQualifiedModule (moduleKey modu) unqualifiedOwnScope unqualifiedOwnScope

-- | The names from the builtins that the syntax reaches without an
-- import, each with its fixity.
--
-- The list constructor @:@ is an ordinary infix constructor. The empty list
-- is built-in syntax and needs no scope entry. Equality syntax uses the type
-- @~@. Imported and local names shadow these names.
data ImplicitSyntax = ImplicitSyntax (Maybe (Entity, Maybe OperatorFixity)) (Maybe (Entity, Maybe OperatorFixity))

implicitSyntax :: [Scope] -> ImplicitSyntax
implicitSyntax scopes =
  ImplicitSyntax (select ":" scopeTerms scopeFixities) (select "~" scopeTypes scopeTypeFixities)
  where
    select name entities fixities = (,firstEntry fixities name scopes) <$> firstEntry entities name scopes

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
      [ ImportScope importDecl full (filterImportSpec (importDeclSpec importDecl) full)
      | importDecl <- moduleImports modu,
        let full = lookupImport package exports importDecl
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

-- | Whether the module gets the implicit Prelude import.
--
-- NoImplicitPrelude removes the implicit import.
-- RebindableSyntax implies NoImplicitPrelude.
-- An explicit Prelude import replaces the implicit import.
moduleImportsImplicitPrelude :: [Extension] -> Module -> Bool
moduleImportsImplicitPrelude extensions modu =
  ImplicitPrelude `elem` extensions && not explicitPreludeImport
  where
    explicitPreludeImport = any ((== "Prelude") . importDeclModule) (moduleImports modu)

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

-- | Whether an import gives its names only with a qualifier.
isQualifiedImport :: ImportDecl -> Bool
isQualifiedImport importDecl = importDeclQualified importDecl || importDeclQualifiedPost importDecl

-- | The qualifier of the names of an import.
importQualifier :: ImportDecl -> Text
importQualifier importDecl = fromMaybe (importDeclModule importDecl) (importDeclAs importDecl)

lookupImportedModule :: Package -> Maybe Text -> Text -> ModuleExports -> Scope
lookupImportedModule currentPackage requestedPackage moduleName' exports =
  case matchingScopes of
    [scope] -> scope
    _ -> emptyScope
  where
    matchingScopes = matchingModuleScopes currentPackage requestedPackage moduleName' exports

matchingModuleScopes :: Package -> Maybe Text -> Text -> ModuleExports -> [Scope]
matchingModuleScopes currentPackage requestedPackage moduleName' exports =
  map snd (matchingModuleEntries currentPackage requestedPackage moduleName' exports)

-- | The scope that one import declaration names, before its import list.
-- An import with a SOURCE pragma names the boot scope of the module. The
-- scope is empty when the import names no module, more than one module,
-- or a module without a boot scope.
lookupImport :: Package -> ModuleExports -> ImportDecl -> Scope
lookupImport currentPackage exports importDecl =
  case importMatches currentPackage exports importDecl of
    [ImportMatch {importMatchScope = Just scope}] -> scope
    _ -> emptyScope

-- | The scopes that can give the members of an exported type.
data MemberScopes
  = -- | The own scope has all the members.
    OwnMembers
  | MemberScopes [Scope]

-- | One module that an import declaration can name.
newtype ImportMatch = ImportMatch
  { -- | The scope that the import sees: the full scope for a normal import,
    -- and the boot scope for an import with a SOURCE pragma. It is
    -- 'Nothing' for a SOURCE import of a module without a boot scope.
    importMatchScope :: Maybe Scope
  }

-- | The modules that one import declaration can name.
--
-- A SOURCE import names the boot scope of the module. The real module
-- is not necessary: the unit of the importer can come before the unit of
-- the real module. If no boot scope has the name, the match is the real
-- module without a boot scope, and the resolver reports the error.
importMatches :: Package -> ModuleExports -> ImportDecl -> [ImportMatch]
importMatches currentPackage exports importDecl
  | isSourceImport importDecl,
    bootEntries@(_ : _) <- matchingBootEntries currentPackage (importDeclPackage importDecl) (importDeclModule importDecl) exports =
      [ImportMatch (Just scope) | (_, scope) <- bootEntries]
  | otherwise =
      [ ImportMatch (if isSourceImport importDecl then Nothing else Just scope)
      | (_, scope) <- matchingModuleEntries currentPackage (importDeclPackage importDecl) (importDeclModule importDecl) exports
      ]

-- | The boot scopes that an import of a module name can name. A boot file
-- is always in the package of the importer, as in GHC.
matchingBootEntries :: Package -> Maybe Text -> Text -> ModuleExports -> [(ModuleKey, Scope)]
matchingBootEntries currentPackage requestedPackage moduleName' (ModuleExports _ _ boots _) =
  [ entry
  | entry@(ModuleKey package name, _) <- Map.toList boots,
    name == moduleName',
    package == currentPackage,
    case requestedPackage of
      Nothing -> True
      Just "this" -> True
      Just requested -> packageName package == requested
  ]

-- | Whether an import has a SOURCE pragma.
isSourceImport :: ImportDecl -> Bool
isSourceImport = isJust . importDeclSourcePragma

-- | The boot scope of a module, if the map has one.
lookupBootScope :: ModuleKey -> ModuleExports -> Maybe Scope
lookupBootScope key (ModuleExports _ _ boots _) = Map.lookup key boots

-- | The boot scopes in a map of exports, without the module scopes.
bootScopesOnly :: Map.Map ModuleKey Scope -> ModuleExports
bootScopesOnly boots = ModuleExports Map.empty Map.empty boots []

-- | The modules that an import of a module name can name.
--
-- An import without a package qualifier names a module of the current
-- package before a module of a dependency, as in GHC. Thus, a package can
-- have its own @Prelude@ that imports the @Prelude@ of @base@.
matchingModuleEntries :: Package -> Maybe Text -> Text -> ModuleExports -> [(ModuleKey, Scope)]
matchingModuleEntries currentPackage requestedPackage moduleName' exports@(ModuleExports _ origins _ _) =
  case requested of
    -- Almost all names have one module.
    _ : _ : _ -> preferCurrentPackage (List.nubBy (\(left, _) (right, _) -> origin left == origin right) requested)
    _ -> requested
  where
    requested =
      [ (ModuleKey package moduleName', scope)
      | (package, scope) <- Map.toList (scopesNamed moduleName' exports),
        case requestedPackage of
          Nothing -> True
          Just "this" -> package == currentPackage
          Just name -> packageName package == name
      ]
    origin key@(ModuleKey package name) = Map.findWithDefault (packageId package, name) key origins
    preferCurrentPackage entries
      | Nothing <- requestedPackage,
        current@(_ : _) <- filter ((== currentPackage) . moduleKeyPackage . fst) entries =
          current
      | otherwise = entries

-- | The class of each method and associated type that a scope knows: the
-- entries of the scope and the members of each class that the scope gives.
methodClasses :: Scope -> Map.Map Entity Entity
methodClasses scope = scopeMethodClasses scope `Map.union` listedMethodClasses scope

-- | The class of each method and associated type that a member list of the
-- scope gives.
listedMethodClasses :: Scope -> Map.Map Entity Entity
listedMethodClasses scope =
  Map.fromList (members scopeMethods scopeTerms <> members scopeAssociatedTypes scopeTypes)
  where
    members memberLists entities =
      [ (member, resolvedClass)
      | (className, names) <- Map.toList (memberLists scope),
        Just resolvedClass <- [Map.lookup className (scopeTypes scope)],
        name <- names,
        Just member <- [Map.lookup name (entities scope)]
      ]

filterImportSpec :: Maybe ImportSpec -> Scope -> Scope
filterImportSpec maybeSpec exported =
  case maybeSpec of
    Nothing -> scope
    Just ImportSpec {importSpecHiding = False, importSpecItems} ->
      let allowedTypes = Set.fromList (allowedTypeNames scope importSpecItems)
          allowedTerms = Set.fromList (allowedTermNames scope importSpecItems)
          allowedConstructors = Map.restrictKeys (scopeConstructors scope) allowedTypes
          -- Each import item names the fields of its own type. Two items
          -- can name types that have fields with the same label:
          -- @import Data.Bytes.Types (Bytes (Bytes, array), BytesN (BytesN))@
          -- in byteslice. The label @array@ then names the field of
          -- @Bytes@ only, because only that item names it.
          itemFields =
            [ (label, constructors)
            | item <- importSpecItems,
              Just itemName <- [importItemTypeName item],
              let itemTerms = Set.fromList (allowedTermNamesForItem scope item)
                  constructors = Map.findWithDefault [] (unqualifiedNameOccurrence itemName) allowedConstructors,
              label <- List.nub (concatMap (\constructor -> Map.findWithDefault [] constructor (scopeRecordFields scope)) constructors),
              label `Set.member` itemTerms
            ]
          -- An item such as @T(f)@ imports the field @f@ but not the
          -- constructor of @T@. The field stays a field of the constructor,
          -- so that a separate export item @f@ keeps it a member of @T@.
          importedLabels =
            Map.fromListWith
              Set.union
              [(constructor, Set.singleton label) | (label, constructors) <- itemFields, constructor <- constructors]
          importedFields =
            Map.filter
              (not . null)
              ( Map.intersectionWith
                  (\fields labels -> filter (`Set.member` labels) fields)
                  (scopeRecordFields scope)
                  importedLabels
              )
          -- A duplicate field label of the exporting module names only one
          -- of its selectors. A field of an imported type names the
          -- selector of that type, as an export item does.
          fieldSelectors =
            [ (label, selector, entity)
            | hasNameWithStart fieldSelectorName (scopeTerms scope),
              (label, constructors) <- itemFields,
              constructor <- constructors,
              let selector = fieldSelectorName label constructor,
              Just entity <- [Map.lookup selector (scopeTerms scope)]
            ]
          ownedSelectors = Map.fromListWith (\_ first -> first) [(label, entity) | (label, _, entity) <- fieldSelectors]
          selectorNames = Map.fromList ([(selector, entity) | (_, selector, entity) <- fieldSelectors] <> fieldOnlyEntries)
          -- A field without a selector function keeps its own name, and
          -- its label stays out of the term namespace.
          fieldOnlyEntries =
            [ (selector, entity)
            | hasNameWithStart fieldOnlyName (scopeTerms scope),
              (label, constructors) <- itemFields,
              constructor <- constructors,
              let selector = fieldOnlyName label constructor,
              Just entity <- [Map.lookup selector (scopeTerms scope)]
            ]
       in Scope
            { scopeTerms = Map.unions [ownedSelectors, selectorNames, Map.restrictKeys (scopeTerms scope) allowedTerms],
              scopeTypes = Map.restrictKeys (scopeTypes scope) allowedTypes `Map.union` typeDataConstructorTypes allowedTerms scope,
              scopeConstructors = allowedConstructors,
              scopeRecordFields = Map.restrictKeys (scopeRecordFields scope) allowedTerms `Map.union` importedFields,
              scopeMethods = Map.restrictKeys (scopeMethods scope) allowedTypes,
              -- As with the methods, the associated types of a class
              -- stay complete. An instance of the class can define an
              -- associated type that the import list does not name, as
              -- in GHC.
              scopeAssociatedTypes = Map.restrictKeys (scopeAssociatedTypes scope) allowedTypes,
              scopeFixities = Map.restrictKeys (scopeFixities scope) allowedTerms,
              scopeTypeFixities = Map.restrictKeys (scopeTypeFixities scope) allowedTypes,
              scopeQualifiedModules = scopeQualifiedModules scope,
              -- The exported scope of a module has no conflicts.
              scopeTermConflicts = Map.empty,
              scopeTypeConflicts = Map.empty,
              scopeMethodClasses = scopeMethodClasses scope
            }
    Just ImportSpec {importSpecHiding = True, importSpecItems} ->
      let hiddenTypes = Set.fromList (allowedTypeNames scope importSpecItems)
          -- A bare item @hiding (C)@ also hides a data constructor @C@.
          -- An item with a list, such as @hiding (T())@, hides only the
          -- type @T@ and not a constructor with the same name.
          hiddenTerms =
            Set.fromList (allowedTermNames scope importSpecItems <> concatMap bareHiddenConstructor importSpecItems)
          terms = Map.withoutKeys (scopeTerms scope) hiddenTerms
       in scope
            { scopeTerms = terms,
              scopeTypes = Map.withoutKeys (scopeTypes scope) hiddenTypes,
              scopeConstructors = Map.withoutKeys (scopeConstructors scope) hiddenTypes,
              scopeRecordFields = Map.withoutKeys (scopeRecordFields scope) hiddenTerms,
              scopeMethods = Map.withoutKeys (scopeMethods scope) hiddenTypes,
              scopeAssociatedTypes = Map.withoutKeys (scopeAssociatedTypes scope) hiddenTypes,
              scopeFixities = Map.withoutKeys (scopeFixities scope) hiddenTerms,
              scopeTypeFixities = Map.withoutKeys (scopeTypeFixities scope) hiddenTypes
            }
  where
    -- Keep the class of each method before the import list removes the
    -- class, so that an import of a method without its class keeps the
    -- method. For example, carray imports unsafeRead from Data.Array.Base
    -- and the class MArray from Data.Array.MArray.
    scope = exported {scopeMethodClasses = methodClasses exported}
    bareHiddenConstructor item =
      case item of
        ImportSourceSpan _ sub -> bareHiddenConstructor sub
        ImportItemAbs Nothing itemName -> [unqualifiedNameOccurrence itemName]
        _ -> []

-- | The type names that an import list admits. A bundled member of a class
-- item that is an associated type family of the class is a type name.
allowedTypeNames :: Scope -> [ImportItem] -> [Text]
allowedTypeNames scope = concatMap allowedTypeNamesForItem
  where
    allowedTypeNamesForItem item =
      case importItemTypeName item of
        Nothing -> []
        Just itemName ->
          let parentName = unqualifiedNameOccurrence itemName
              associated = associatedTypeMembers parentName scope
           in parentName : filter (`elem` associated) (bundledImportMembers scope item)

allowedTermNames :: Scope -> [ImportItem] -> [Text]
allowedTermNames scope = concatMap (allowedTermNamesForItem scope)

allowedTermNamesForItem :: Scope -> ImportItem -> [Text]
allowedTermNamesForItem scope item =
  case item of
    ImportSourceSpan _ sub -> allowedTermNamesForItem scope sub
    ImportItemVar _ itemName -> [unqualifiedNameOccurrence itemName]
    ImportItemAbs (Just namespace) itemName
      | isTermNamespace namespace -> [unqualifiedNameOccurrence itemName]
    ImportItemAbs {} -> []
    _ ->
      case importItemTypeName item of
        Nothing -> []
        Just itemName ->
          let parentName = unqualifiedNameOccurrence itemName
              associated = associatedTypeMembers parentName scope
              -- A class can have a method and an associated type with the
              -- same name. The form @C(..)@ names them both. GHC does not
              -- accept a member list that names one of them.
              isTerm member = member `notElem` associated || (namesAllMembers item && member `elem` allTermMembers parentName scope)
           in filter isTerm (bundledImportMembers scope item)
  where
    namesAllMembers listed =
      case listed of
        ImportItemAll {} -> True
        ImportItemAllWith {} -> True
        _ -> False

-- | The bundled members that an import item names, with @(..)@ expanded
-- to every member of the parent. A parent without members stands for
-- itself.
bundledImportMembers :: Scope -> ImportItem -> [Text]
bundledImportMembers scope item =
  case item of
    ImportSourceSpan _ sub -> bundledImportMembers scope sub
    ImportItemAll _ itemName -> allBundledMembers itemName
    ImportItemWith _ _ members -> map bundledMemberName members
    ImportItemAllWith _ itemName _ members -> map bundledMemberName members <> allBundledMembers itemName
    _ -> []
  where
    bundledMemberName = nameOccurrence . ieBundledMemberName
    allBundledMembers itemName =
      let parentName = unqualifiedNameOccurrence itemName
          members = allTypeMembers parentName scope
       in if null members then [parentName] else members

importItemTypeName :: ImportItem -> Maybe UnqualifiedName
importItemTypeName item =
  case item of
    ImportSourceSpan _ sub -> importItemTypeName sub
    ImportItemVar {} -> Nothing
    ImportItemAbs (Just namespace) _
      | isTermNamespace namespace -> Nothing
    ImportItemAbs _ itemName -> Just itemName
    ImportItemAll _ itemName -> Just itemName
    ImportItemWith _ itemName _ -> Just itemName
    ImportItemAllWith _ itemName _ _ -> Just itemName

resolveTermName :: Scope -> Name -> Resolution
resolveTermName scope name = resolveTermOccurrence scope (nameQualifier name) (nameOccurrence name)

resolveTypeName :: Scope -> Name -> Resolution
resolveTypeName scope name = resolveTypeOccurrence scope (nameQualifier name) (nameOccurrence name)

-- | 'resolveTermName' for the qualifier and the occurrence of a name.
resolveTermOccurrence :: Scope -> Maybe Text -> Text -> Resolution
resolveTermOccurrence scope qualifier occurrence =
  case qualifier of
    Just modu -> resolveQualifiedOccurrence scope lookupTerm modu occurrence
    Nothing -> lookupTerm occurrence scope

-- | 'resolveTypeName' for the qualifier and the occurrence of a name.
resolveTypeOccurrence :: Scope -> Maybe Text -> Text -> Resolution
resolveTypeOccurrence scope qualifier occurrence =
  case qualifier of
    Just modu -> resolveQualifiedOccurrence scope lookupType modu occurrence
    Nothing -> lookupType occurrence scope

resolveQualifiedOccurrence :: Scope -> (Text -> Scope -> Resolution) -> Text -> Text -> Resolution
resolveQualifiedOccurrence scope lookupName qualifier occurrence =
  case Map.lookup qualifier (scopeQualifiedModules scope) of
    Nothing -> NotFound ("unknown qualified import: " <> T.unpack qualifier)
    Just qualifiedScope -> lookupName occurrence qualifiedScope

moduleKey :: Module -> Text
moduleKey modu = fromMaybe (T.pack "Main") (moduleName modu)

emptyScope :: Scope
emptyScope = Scope Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty

-- | The fixed type names that are always available.
--
-- The map contains only the function arrow.
-- Types from @aihc-prim@ use ordinary name resolution.
-- Promoted constructors from @aihc-prim@ also use ordinary name resolution.
--
-- Every module scope gets this map with the lowest priority. User-defined
-- and imported names shadow it.
builtinTypes :: Map.Map Text Entity
builtinTypes = Map.fromList [(name, EntitySyntax) | name <- builtinTypeNames]

-- | Wired-in type-namespace names.
--
-- Note: names here must match exactly what the parser emits as the 'Name'
-- text inside 'TCon'.  For example, the function arrow appears as @"->"@
-- (not @"(->)"@).
builtinTypeNames :: [T.Text]
builtinTypeNames =
  ["->"]

-- | The names of the left scope shadow the names of the right scope. Use
-- this for a local binder and for the scopes of lower priority, such as the
-- builtin scope. Use 'combineScope' for imports and top-level declarations.
--
-- Most scopes on the left are the binders of a pattern or of a type. They
-- have only terms and types, thus all the other facts are the facts of the
-- right scope.
unionScope :: Scope -> Scope -> Scope
unionScope left right
  | onlyNames left =
      if Map.null (scopeTypes left)
        then
          if Map.null (scopeTerms left)
            then right
            else right {scopeTerms = terms, scopeTermConflicts = termConflicts}
        else
          if Map.null (scopeTerms left)
            then right {scopeTypes = types, scopeTypeConflicts = typeConflicts}
            else right {scopeTerms = terms, scopeTermConflicts = termConflicts, scopeTypes = types, scopeTypeConflicts = typeConflicts}
  | otherwise = mergeScopes shadowEntries left right
  where
    terms = scopeTerms left `shadowUnion` scopeTerms right
    types = scopeTypes left `shadowUnion` scopeTypes right
    termConflicts = shadowConflicts (scopeTerms left) (scopeTermConflicts left) (scopeTermConflicts right)
    typeConflicts = shadowConflicts (scopeTypes left) (scopeTypeConflicts left) (scopeTypeConflicts right)

-- | Whether a scope has no names and no facts.
isEmptyScope :: Scope -> Bool
isEmptyScope scope =
  Map.null (scopeTerms scope)
    && Map.null (scopeTypes scope)
    && Map.null (scopeTermConflicts scope)
    && Map.null (scopeTypeConflicts scope)
    && onlyNames scope

-- | Whether a scope has no facts other than terms and types.
onlyNames :: Scope -> Bool
onlyNames scope =
  Map.null (scopeConstructors scope)
    && Map.null (scopeRecordFields scope)
    && Map.null (scopeMethods scope)
    && Map.null (scopeAssociatedTypes scope)
    && Map.null (scopeFixities scope)
    && Map.null (scopeTypeFixities scope)
    && Map.null (scopeQualifiedModules scope)
    && Map.null (scopeMethodClasses scope)

-- | The names of the two scopes are all in scope. When the two scopes give
-- different entities to one name, a use of the name is ambiguous (Haskell
-- 2010 5.5.2). The left entity stays the entry of the name, for the binders
-- of the module. Thus, give the top-level declarations of the module as the
-- left scope.
combineScope :: Scope -> Scope -> Scope
combineScope = mergeScopes candidateEntries

-- | The conflicts of a merge where the left names shadow the right names.
shadowConflicts :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text (Set Entity) -> Map.Map Text (Set Entity)
shadowConflicts leftEntries leftConflicts rightConflicts
  | Map.null rightConflicts = leftConflicts
  -- Most scopes on the left are the few binders of a pattern.
  | Map.size leftEntries <= 8 =
      leftConflicts `Map.union` Map.foldlWithKey' (\conflicts name _ -> Map.delete name conflicts) rightConflicts leftEntries
  | otherwise =
      leftConflicts `Map.union` (rightConflicts `Map.withoutKeys` Map.keysSet leftEntries)

-- | The entries and the conflicts of a merge where the names of both sides
-- stay candidates. The left entries have priority, as in 'Map.union'.
--
-- One walk makes the two results, because a search for the shared names has
-- the same cost as the union.
candidateEntries :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> Entries
candidateEntries leftEntries leftConflicts rightEntries rightConflicts
  | Map.null leftEntries = Entries rightEntries (unionNew leftConflicts rightConflicts)
  | Map.null rightEntries = Entries leftEntries (unionNew leftConflicts rightConflicts)
  | otherwise =
      case unionShared shared leftEntries rightEntries [] of
        (# entries, found #) -> Entries entries (Map.fromDistinctAscList found `unionNew` leftConflicts `unionNew` rightConflicts)
  where
    noConflicts = Map.null leftConflicts && Map.null rightConflicts
    -- Most shared names have the same entity on both sides, for example a
    -- name that two imports both reexport.
    shared name leftEntity rightEntity rest
      | leftEntity == rightEntity, noConflicts = rest
      | otherwise =
          let entities = candidates leftConflicts name leftEntity `Set.union` candidates rightConflicts name rightEntity
           in if Set.size entities > 1 then (name, entities) : rest else rest
    candidates conflicts name entity = Map.findWithDefault (Set.singleton entity) name conflicts

-- | The entries and the conflicts of one namespace of a merge.
data Entries = Entries !(Map.Map Text Entity) !(Map.Map Text (Set Entity))

-- | The left-biased union of two maps. The function gets each shared key in
-- descending order, and it adds to the list of the larger keys. The result
-- is the union and the list. The list is strict, because two imports can
-- share hundreds of names, and almost none of them goes into the list.
unionShared :: (Text -> Entity -> Entity -> [shared] -> [shared]) -> Map.Map Text Entity -> Map.Map Text Entity -> [shared] -> (# Map.Map Text Entity, [shared] #)
unionShared shared = go
  where
    go left MapInternal.Tip found = (# left, found #)
    go MapInternal.Tip right found = (# right, found #)
    -- A search for each name of a small map costs less than a split of the
    -- two maps.
    go left right found
      | Map.size right <= 4 = addRight right left found
      | Map.size left <= 4 = addLeft left right found
    go (MapInternal.Bin _ name entity smaller larger) right found =
      case Map.splitLookup name right of
        (rightSmaller, rightEntity, rightLarger) ->
          case go larger rightLarger found of
            (# larger', foundLarger #) ->
              let !foundHere = maybe foundLarger (\other -> shared name entity other foundLarger) rightEntity
               in case go smaller rightSmaller foundHere of
                    (# smaller', foundAll #) -> let !entries = MapInternal.link name entity smaller' larger' in (# entries, foundAll #)
    -- Add the entries of the first map to the second map.
    addRight MapInternal.Tip entries found = (# entries, found #)
    addRight (MapInternal.Bin _ name entity smaller larger) entries found =
      case addRight larger entries found of
        (# entries', found' #) -> case Map.lookup name entries' of
          Nothing -> let !inserted = Map.insert name entity entries' in addRight smaller inserted found'
          Just leftEntity -> let !foundHere = shared name leftEntity entity found' in addRight smaller entries' foundHere
    addLeft MapInternal.Tip entries found = (# entries, found #)
    addLeft (MapInternal.Bin _ name entity smaller larger) entries found =
      case addLeft larger entries found of
        (# entries', found' #) ->
          let !inserted = Map.insert name entity entries'
              !foundHere = maybe found' (\other -> shared name entity other found') (Map.lookup name entries')
           in addLeft smaller inserted foundHere

-- | The same as 'Map.union'. Almost no scope has a conflict.
unionNew :: Map.Map Text value -> Map.Map Text value -> Map.Map Text value
unionNew left right
  | Map.null left = right
  | Map.null right = left
  | otherwise = Map.union left right

-- | The same as 'Map.union'. Most maps on the left are the few binders of a
-- pattern. An insertion of each name costs less than a split of the map on
-- the right.
shadowUnion :: Map.Map Text Entity -> Map.Map Text Entity -> Map.Map Text Entity
shadowUnion left right
  | Map.size left <= 4 = Map.foldlWithKey' (\entries name entity -> Map.insert name entity entries) right left
  | otherwise = Map.union left right

-- | The entries and the conflicts of a merge where the left names shadow the
-- right names.
shadowEntries :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> Entries
shadowEntries leftEntries leftConflicts rightEntries rightConflicts =
  Entries (shadowUnion leftEntries rightEntries) (shadowConflicts leftEntries leftConflicts rightConflicts)

mergeScopes ::
  (Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> Entries) ->
  Scope ->
  Scope ->
  Scope
mergeScopes merge left right =
  Scope
    { scopeTerms = terms,
      scopeTypes = types,
      scopeTermConflicts = termConflicts,
      scopeTypeConflicts = typeConflicts,
      scopeConstructors = unionConstructors (scopeTypes left) (scopeConstructors left) (scopeTypes right) (scopeConstructors right),
      -- Two imports can give different fields of one constructor. The
      -- module @module B (T, f) where@ gives only the field @f@ of the
      -- constructor of @T@, and the module that declares @T@ gives all
      -- fields. A record wildcard binds the fields of the two imports.
      scopeRecordFields = Map.unionWith mergeNames (scopeRecordFields left) (scopeRecordFields right),
      scopeMethods = scopeMethods left `Map.union` scopeMethods right,
      scopeAssociatedTypes = scopeAssociatedTypes left `Map.union` scopeAssociatedTypes right,
      scopeFixities = scopeFixities left `Map.union` scopeFixities right,
      scopeTypeFixities = scopeTypeFixities left `Map.union` scopeTypeFixities right,
      -- Two scopes can have the same qualifier. For example, the module
      -- @Koji@ can have @import qualified Api as Koji@. Then @Koji.x@ names
      -- the names of the module and the names of the import (Haskell 2010
      -- 5.5.1), thus combine the two qualified scopes. A name that the two
      -- give different entities is ambiguous after the qualifier.
      scopeQualifiedModules = Map.unionWith combineScope (scopeQualifiedModules left) (scopeQualifiedModules right),
      scopeMethodClasses = scopeMethodClasses left `Map.union` scopeMethodClasses right
    }
  where
    Entries terms termConflicts = merge (scopeTerms left) (scopeTermConflicts left) (scopeTerms right) (scopeTermConflicts right)
    Entries types typeConflicts = merge (scopeTypes left) (scopeTypeConflicts left) (scopeTypes right) (scopeTypeConflicts right)

-- | The constructors of the types of two scopes. The arguments are the
-- types and the constructors of the left scope, and then those of the right
-- scope.
unionConstructors :: Map.Map Text Entity -> Map.Map Text [Text] -> Map.Map Text Entity -> Map.Map Text [Text] -> Map.Map Text [Text]
unionConstructors leftTypes leftConstructors rightTypes =
  Map.unionWithKey
    (\name -> sameTypeConstructors (Map.lookup name leftTypes) (Map.lookup name rightTypes))
    leftConstructors

-- | The constructors of one type name in two scopes. The first two arguments
-- are the entities of the name.
--
-- Two scopes can have constructors for the same data family, for
-- example from two modules that each declare a data instance. A module
-- that declares a data instance of an imported family has constructors
-- for the family but no type entry for it. If the two type entries are
-- different types, the left scope shadows the right scope. Otherwise,
-- keep the constructors of both scopes.
sameTypeConstructors :: Maybe Entity -> Maybe Entity -> [Text] -> [Text] -> [Text]
sameTypeConstructors leftType rightType leftConstructors rightConstructors
  | leftConstructors == rightConstructors = leftConstructors
  | otherwise =
      case (leftType, rightType) of
        (Just left, Just right)
          | left /= right -> leftConstructors
        _ -> mergeNames leftConstructors rightConstructors

-- | Add a term binder to the scope.
--
-- A local binder with a unique name from a splice also binds its
-- occurrence name. GHC finds a local binder by its occurrence name, also
-- when the binder has a unique name from @newName@. Thus a binder
-- @newName "x"@ captures a use @mkName "x"@. The Template Haskell
-- conversion gives a unique name the text @x#u<number>@. A source name
-- cannot have this text. A nearer binder of the occurrence name hides
-- this binder, because the scope of the nearer binder is on the left.
insertTerm :: Text -> Entity -> Scope -> Scope
insertTerm name resolved scope =
  case (resolved, uniqueOccurrence name) of
    (EntityLocal _, Just occurrence) -> insertOne occurrence (insertOne name scope)
    _ -> insertOne name scope
  where
    insertOne key current =
      current
        { scopeTerms = Map.insert key resolved (scopeTerms current),
          scopeTermConflicts = withoutConflict key (scopeTermConflicts current)
        }

-- | The local binders of a pattern, a type, or a declaration group. They
-- have no other facts of a 'Scope'. The resolver makes this record for each
-- pattern, thus it is much smaller than a scope.
data Binders = Binders
  { binderTerms :: !(Map.Map Text Entity),
    binderTypes :: !(Map.Map Text Entity),
    -- | The fixities of the term binders of a declaration group.
    binderFixities :: !(Map.Map Text OperatorFixity)
  }

noBinders :: Binders
noBinders = Binders Map.empty Map.empty Map.empty

isNoBinders :: Binders -> Bool
isNoBinders (Binders terms types fixities) = Map.null terms && Map.null types && Map.null fixities

-- | The binders on the left shadow the binders on the right.
joinBinders :: Binders -> Binders -> Binders
joinBinders left@(Binders leftTerms leftTypes leftFixities) right@(Binders rightTerms rightTypes rightFixities)
  | isNoBinders left = right
  | isNoBinders right = left
  | otherwise = Binders (leftTerms `shadowUnion` rightTerms) (leftTypes `shadowUnion` rightTypes) (leftFixities `Map.union` rightFixities)

-- | The scope with the local binders before its names.
withBinders :: Binders -> Scope -> Scope
withBinders binders scope
  | isNoBinders binders = scope
  | otherwise =
      scope
        { scopeTerms = binderTerms binders `shadowUnion` scopeTerms scope,
          scopeTypes = binderTypes binders `shadowUnion` scopeTypes scope,
          scopeTermConflicts = shadowConflicts (binderTerms binders) Map.empty (scopeTermConflicts scope),
          scopeTypeConflicts = shadowConflicts (binderTypes binders) Map.empty (scopeTypeConflicts scope),
          scopeFixities = binderFixities binders `Map.union` scopeFixities scope
        }

-- | Add a term binder, as 'insertTerm' does.
bindTerm :: Text -> Entity -> Binders -> Binders
bindTerm name resolved binders =
  case (resolved, uniqueOccurrence name) of
    (EntityLocal _, Just occurrence) -> binders {binderTerms = Map.insert occurrence resolved terms}
    _ -> binders {binderTerms = terms}
  where
    terms = Map.insert name resolved (binderTerms binders)

-- | Only one term binder.
termBinder :: Text -> Entity -> Binders
termBinder name resolved
  | endsInDigit name = bindTerm name resolved noBinders
  | otherwise = Binders (Map.singleton name resolved) Map.empty Map.empty

bindType :: Text -> Entity -> Binders -> Binders
bindType name resolved binders = binders {binderTypes = Map.insert name resolved (binderTypes binders)}

-- | The conflicts without a name. Almost no scope has a conflict.
withoutConflict :: Text -> Map.Map Text (Set Entity) -> Map.Map Text (Set Entity)
withoutConflict name conflicts
  | Map.null conflicts = conflicts
  | otherwise = Map.delete name conflicts

-- | Add the occurrence name of each top-level binder with a unique name
-- from a splice. GHC finds a top-level binder from @newName@ by its
-- occurrence name, and an export item can name it so. The quasi-quoter
-- @matrix@ of cobot declares the type @BLOSUM62@ with @newName@, and
-- @Bio.Chain.Alignment.Scoring@ exports @BLOSUM62 (..)@. A binder of the
-- occurrence name itself hides the unique binder. If two unique binders
-- have the same occurrence name, the occurrence name stays unbound.
withUniqueOccurrences :: Scope -> Scope
withUniqueOccurrences scope =
  scope
    { scopeTerms = Map.union (scopeTerms scope) (Map.mapMaybe (`Map.lookup` scopeTerms scope) termKeys),
      scopeTypes = Map.union (scopeTypes scope) (Map.mapMaybe (`Map.lookup` scopeTypes scope) typeKeys),
      scopeConstructors = Map.union (scopeConstructors scope) (Map.mapMaybe (`Map.lookup` scopeConstructors scope) typeKeys),
      scopeMethods = Map.union (scopeMethods scope) (Map.mapMaybe (`Map.lookup` scopeMethods scope) typeKeys),
      scopeAssociatedTypes = Map.union (scopeAssociatedTypes scope) (Map.mapMaybe (`Map.lookup` scopeAssociatedTypes scope) typeKeys)
    }
  where
    termKeys = occurrenceKeys (scopeTerms scope)
    typeKeys = occurrenceKeys (scopeTypes scope)
    -- Each occurrence name with exactly one unique binder, and the key of
    -- that binder.
    occurrenceKeys :: Map.Map Text a -> Map.Map Text Text
    occurrenceKeys entries
      | not (Map.foldrWithKey (\name _ rest -> endsInDigit name || rest) False entries) = Map.empty
      | otherwise = uniqueKeys entries
    uniqueKeys entries =
      Map.mapMaybe
        (\keys -> case keys of [key] -> Just key; _ -> Nothing)
        ( Map.fromListWith
            (<>)
            [ (occurrence, [key])
            | key <- Map.keys entries,
              Just occurrence <- [uniqueOccurrence key],
              Map.notMember occurrence entries
            ]
        )

-- | The occurrence name of the text of a unique name from a splice, as
-- the Template Haskell conversion makes it: @x#u<number>@.
uniqueOccurrence :: Text -> Maybe Text
uniqueOccurrence name
  -- This runs for each binder, and almost no name ends in a digit.
  | not (endsInDigit name) = Nothing
  | otherwise =
      case T.breakOnEnd "#u" name of
        (prefix, number)
          | T.length prefix > 2,
            not (T.null number),
            T.all isDigit number ->
              Just (T.dropEnd 2 prefix)
        _ -> Nothing

endsInDigit :: Text -> Bool
endsInDigit name = not (T.null name) && isDigit (T.last name)

insertType :: Text -> Entity -> Scope -> Scope
insertType name resolved scope =
  scope
    { scopeTypes = Map.insert name resolved (scopeTypes scope),
      scopeTypeConflicts = withoutConflict name (scopeTypeConflicts scope)
    }

-- | Add names from one qualified import. Combine scopes that share an alias.
insertQualifiedModule :: Text -> Scope -> Scope -> Scope
insertQualifiedModule qualifier imported scope =
  scope
    { scopeQualifiedModules =
        Map.insertWith (flip combineScope) qualifier imported (scopeQualifiedModules scope)
    }

-- | The entity that a use of a term name names.
lookupTerm :: Text -> Scope -> Resolution
lookupTerm name scope = lookupUse name scopeTerms scopeTermConflicts scope

-- | The entity that a use of a type name names.
lookupType :: Text -> Scope -> Resolution
lookupType name scope = lookupUse name scopeTypes scopeTypeConflicts scope

-- | The use of a name in the namespace that the two functions select. The
-- functions are arguments, because a selection before the search makes a
-- suspended computation for each name.
lookupUse :: Text -> (Scope -> Map.Map Text Entity) -> (Scope -> Map.Map Text (Set Entity)) -> Scope -> Resolution
lookupUse name entries conflicts scope =
  case Map.lookup name (entries scope) of
    Nothing -> NotFound "unbound"
    Just entity
      | Just candidates <- Map.lookup name (conflicts scope),
        Set.size candidates > 1 ->
          ambiguousUse candidates
      | otherwise -> Found entity
{-# INLINE lookupUse #-}

ambiguousUse :: Set Entity -> Resolution
ambiguousUse candidates =
  NotFound ("ambiguous: it can name " <> List.intercalate " or " (map renderCandidate (Set.toList candidates)))
  where
    renderCandidate = \case
      EntityGlobal global -> T.unpack (globalNameModule global <> "." <> globalNameText global)
      EntityLocal _ -> "a local name"
      EntitySyntax -> "built-in syntax"

-- | The entity of a term name at a binder of the module. A binder names
-- the declaration of the module, also when an import gives the name a
-- different entity.
lookupTermDefinition :: Text -> Scope -> Resolution
lookupTermDefinition name scope =
  maybe (NotFound "unbound") Found (Map.lookup name (scopeTerms scope))

-- | The same as 'lookupTermDefinition', for type names.
lookupTypeDefinition :: Text -> Scope -> Resolution
lookupTypeDefinition name scope =
  maybe (NotFound "unbound") Found (Map.lookup name (scopeTypes scope))

-- | The scope without conflicts. The scope that a module exports has one
-- entity for each name.
withoutConflicts :: Scope -> Scope
withoutConflicts scope =
  scope
    { scopeTermConflicts = Map.empty,
      scopeTypeConflicts = Map.empty,
      scopeQualifiedModules = Map.map withoutConflicts (scopeQualifiedModules scope)
    }

lookupFixity :: Text -> Scope -> OperatorFixity
lookupFixity name scope =
  Map.findWithDefault defaultOperatorFixity name (scopeFixities scope)

defaultOperatorFixity :: OperatorFixity
defaultOperatorFixity = OperatorFixity InfixL 9

filterScopeByNames :: (Text -> Bool) -> Scope -> Scope
filterScopeByNames keep scope =
  Scope
    { scopeTerms = Map.filterWithKey (\name _ -> keep name) (scopeTerms scope),
      scopeTypes = Map.filterWithKey (\name _ -> keep name) (scopeTypes scope),
      scopeConstructors = Map.filterWithKey (\name _ -> keep name) (scopeConstructors scope),
      scopeRecordFields = Map.filterWithKey (\name _ -> keep name) (scopeRecordFields scope),
      scopeMethods = Map.filterWithKey (\name _ -> keep name) (scopeMethods scope),
      scopeAssociatedTypes = Map.filterWithKey (\name _ -> keep name) (scopeAssociatedTypes scope),
      scopeFixities = Map.filterWithKey (\name _ -> keep name) (scopeFixities scope),
      scopeTypeFixities = Map.filterWithKey (\name _ -> keep name) (scopeTypeFixities scope),
      scopeQualifiedModules = scopeQualifiedModules scope,
      scopeTermConflicts = Map.filterWithKey (\name _ -> keep name) (scopeTermConflicts scope),
      scopeTypeConflicts = Map.filterWithKey (\name _ -> keep name) (scopeTypeConflicts scope),
      scopeMethodClasses = scopeMethodClasses scope
    }

-- | The fixity of a type operator. A promoted data constructor is a term
-- entity, thus a name with no type fixity gets its term fixity.
lookupTypeFixity :: Text -> Scope -> OperatorFixity
lookupTypeFixity name scope =
  fromMaybe (lookupFixity name scope) (Map.lookup name (scopeTypeFixities scope))

-- | The fixity of a term operator at a use.
resolveFixityName :: Scope -> Name -> OperatorFixity
resolveFixityName = resolveFixityNameWith lookupFixity

-- | The fixity of a type operator at a use.
resolveTypeFixityName :: Scope -> Name -> OperatorFixity
resolveTypeFixityName = resolveFixityNameWith lookupTypeFixity

resolveFixityNameWith :: (Text -> Scope -> OperatorFixity) -> Scope -> Name -> OperatorFixity
resolveFixityNameWith lookupIn scope name =
  case nameQualifier name of
    Just qualifier ->
      case Map.lookup qualifier (scopeQualifiedModules scope) of
        Nothing -> defaultOperatorFixity
        Just qualifiedScope -> lookupIn (nameOccurrence name) qualifiedScope
    Nothing ->
      lookupIn (nameOccurrence name) scope

-- | The term variables that a pattern binds.
--
-- This is the definition side of the same walk that @bindPattern@ does in
-- "Aihc.Resolve". The two walks must agree. Thus this match gives one case
-- for each pattern form and has no catch-all case. If the pattern syntax
-- gets a new form, the compiler reports this function.
--
-- The first argument is the scope that gives the record fields of each
-- constructor. A record wildcard binds one variable for each field that the
-- pattern does not list, and only the constructor gives those field names.
collectPatVarBinders :: Scope -> Maybe SourceSpan -> Pattern -> [(Maybe SourceSpan, UnqualifiedName)]
collectPatVarBinders fieldScope ambient pat =
  case peelPatternSourceSpan pat of
    PVar name -> [binderAt name]
    PNPlusK name _ -> [binderAt name]
    PAs alias inner -> binderAt alias : go inner
    PRecord conName fields wildcard ->
      concatMap (go . recordFieldValue) fields
        <> map (binderAt . mkUnqualifiedName NameVarId) (recordWildcardFieldNames fieldScope conName fields wildcard)
    PTuple _ pats -> concatMap go pats
    PUnboxedSum _ _ inner -> go inner
    PList pats -> concatMap go pats
    PParen inner -> go inner
    PTypeSig inner _ -> go inner
    PView _ inner -> go inner
    PStrict inner -> go inner
    PIrrefutable inner -> go inner
    PInfix left _ right -> go left <> go right
    PCon _ _ pats -> concatMap go pats
    PBuiltinCon _ _ pats -> concatMap go pats
    -- 'peelPatternSourceSpan' removes each annotation, but the match must name
    -- this form to stay exhaustive.
    PSourceSpan _ inner -> go inner
    -- These forms bind no term variable.
    PTypeBinder _ -> []
    PTypeSyntax _ _ -> []
    PWildcard -> []
    PLit _ -> []
    PNegLit _ -> []
    PQuasiQuote _ _ -> []
    PSplice _ -> []
    -- The alternatives of an or-pattern must not bind a term variable.
    POr _ -> []
  where
    go = collectPatVarBinders fieldScope ambient
    binderAt name = (spanStartNameSpan ambient (unqualifiedNameOccurrence name), name)

-- | The fields that a record wildcard @..@ stands for: each field of the
-- constructor that the pattern or the construction does not list.
--
-- A qualified constructor such as @M.C@ gets its fields from the scope of the
-- qualifier @M@. Thus @M.C{..}@ binds the fields of @C@ when the module
-- imports @C@ only qualified. GHC does the same.
recordWildcardFieldNames :: Scope -> Name -> [RecordField a] -> Bool -> [Text]
recordWildcardFieldNames scope conName fields wildcard
  | not wildcard = []
  | otherwise = filter (`notElem` explicitFields) (Map.findWithDefault [] (nameOccurrence conName) recordFields)
  where
    explicitFields = map (nameOccurrence . recordFieldName) fields
    recordFields =
      case nameQualifier conName of
        Nothing -> scopeRecordFields scope
        Just qualifier -> maybe Map.empty scopeRecordFields (Map.lookup qualifier (scopeQualifiedModules scope))
