{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The exports of modules: the tables of a unit, and the search for the
-- module that an import names.
module Aihc.Resolve.Scope.ModuleExports
  ( ModuleKey (..),
    ModuleExports (..),
    sharedModuleExports,
    Exports (..),
    ExportEntry (..),
    exportsEntries,
    exportsFromEntries,
    exportedTerms,
    exportedTypes,
    exportedMemberNames,
    ExportTables (..),
    exportsTables,
    exportsFromTables,
    moduleExportsFromList,
    moduleExportsFromScopes,
    moduleExportsWithOrigins,
    moduleExportKeys,
    lookupModuleExport,
    modulesExporting,
    lookupExportScope,
    filterModuleExports,
    lookupImportedModule,
    matchingModuleScopes,
    lookupImport,
    ImportMatch (..),
    importMatches,
    matchingBootEntries,
    isSourceImport,
    lookupBootScope,
    bootScopesOnly,
    matchingModuleEntries,
    moduleKey,
  )
where

import Aihc.Parser.Syntax (ImportDecl (..), Module (..), moduleName)
import Aihc.Resolve.Scope.Member (allTypeMembers)
import Aihc.Resolve.Scope.Names (OperatorFixity (..), Scope (..), ScopesByName, emptyScope)
import Aihc.Resolve.Types
import Control.DeepSeq (NFData (..))
import Data.List qualified as List
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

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

moduleKey :: Module -> Text
moduleKey modu = fromMaybe (T.pack "Main") (moduleName modu)
