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
    ModuleScopes (scopesModule),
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
    unionScope,
    DeclExports (..),
    declExportedNames,
    insertTerm,
    insertType,
    lookupTerm,
    lookupType,
    lookupTermDefinition,
    lookupTypeDefinition,
    typeFamilyHeadName,
    combineScope,
    lookupFixity,
    defaultOperatorFixity,
    resolveTermName,
    resolvePlainTermName,
    resolveTypeName,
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
    duplicateFieldSelectors,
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
import Aihc.Resolve.Span (peelExportSpecSpan, spanStartNameSpan)
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Control.DeepSeq (NFData (..), rwhnf)
import Data.Char (isDigit, isUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.Map.Internal (Map (Bin, Tip), link)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal (Text (..))
import GHC.Generics (Generic, Generically (..))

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

-- | The maps are strict. Thus, a map with entities or fixities has no lazy
-- parts after the evaluation of the map.
instance NFData Scope where
  rnf scope =
    scopeTerms scope
      `seq` scopeTypes scope
      `seq` scopeFixities scope
      `seq` scopeTypeFixities scope
      `seq` scopeTermConflicts scope
      `seq` scopeTypeConflicts scope
      `seq` scopeMethodClasses scope
      `seq` rnfMembers (scopeConstructors scope)
      `seq` rnfMembers (scopeRecordFields scope)
      `seq` rnfMembers (scopeMethods scope)
      `seq` rnfMembers (scopeAssociatedTypes scope)
      `seq` rnf (scopeQualifiedModules scope)
    where
      rnfMembers = Map.foldr (\names rest -> List.foldl' (\_ name -> name `seq` ()) () names `seq` rest) ()

data OperatorFixity = OperatorFixity
  { operatorFixityAssoc :: !FixityAssoc,
    operatorFixityPrecedence :: !Int
  }
  deriving (Eq, Show, Read, Generic)

instance NFData OperatorFixity where
  rnf = rwhnf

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
data ModuleExports = ModuleExports (MonoidMap Text (Map.Map Package Scope)) (Map.Map ModuleKey (PackageId, Text)) (Map.Map ModuleKey Scope)
  deriving stock (Eq, Generic)
  deriving (Semigroup, Monoid) via Generically ModuleExports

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
--
-- One walk sorts the facts by kind. A store gives the facts of each kind in
-- ascending order, and 'Map.fromList' then makes the map in linear time.
-- The maps are lazy, because an import uses only a few of them.
exportsFromEntries :: [ExportEntry] -> Exports
exportsFromEntries entries =
  Exports
    emptyScope
      { scopeTerms = table (foundTerms found),
        scopeTypes = table (foundTypes found),
        scopeConstructors = table (foundConstructors found),
        scopeRecordFields = table (foundRecordFields found),
        scopeMethods = table (foundMethods found),
        scopeAssociatedTypes = table (foundAssociatedTypes found),
        scopeFixities = table (foundFixities found),
        scopeTypeFixities = table (foundTypeFixities found),
        scopeMethodClasses = table (foundMethodClasses found)
      }
  where
    !found = List.foldl' add (FoundEntries [] [] [] [] [] [] [] [] []) entries
    table :: (Ord key) => [(key, value)] -> Map.Map key value
    table = Map.fromList . reverse
    add facts entry =
      case entry of
        ExportTerm name entity -> facts {foundTerms = (name, entity) : foundTerms facts}
        ExportType name entity -> facts {foundTypes = (name, entity) : foundTypes facts}
        ExportConstructors name members -> facts {foundConstructors = (name, members) : foundConstructors facts}
        ExportRecordFields name members -> facts {foundRecordFields = (name, members) : foundRecordFields facts}
        ExportMethods name members -> facts {foundMethods = (name, members) : foundMethods facts}
        ExportAssociatedTypes name members -> facts {foundAssociatedTypes = (name, members) : foundAssociatedTypes facts}
        ExportFixity name fixity -> facts {foundFixities = (name, fixity) : foundFixities facts}
        ExportTypeFixity name fixity -> facts {foundTypeFixities = (name, fixity) : foundTypeFixities facts}
        ExportMethodClass method resolvedClass -> facts {foundMethodClasses = (method, resolvedClass) : foundMethodClasses facts}

-- | The facts that 'exportsFromEntries' found, by kind, the last one first.
data FoundEntries = FoundEntries
  { foundTerms :: ![(Text, Entity)],
    foundTypes :: ![(Text, Entity)],
    foundConstructors :: ![(Text, [Text])],
    foundRecordFields :: ![(Text, [Text])],
    foundMethods :: ![(Text, [Text])],
    foundAssociatedTypes :: ![(Text, [Text])],
    foundFixities :: ![(Text, OperatorFixity)],
    foundTypeFixities :: ![(Text, OperatorFixity)],
    foundMethodClasses :: ![(Entity, Entity)]
  }

-- | The facts of what a module exports, one map for each kind. A store
-- writes and reads the maps directly.
data ExportTables = ExportTables
  { tableTerms :: !(Map.Map Text Entity),
    tableTypes :: !(Map.Map Text Entity),
    -- | The constructors of each type.
    tableConstructors :: !(Map.Map Text [Text]),
    -- | The record fields of each constructor.
    tableRecordFields :: !(Map.Map Text [Text]),
    -- | The methods of each class.
    tableMethods :: !(Map.Map Text [Text]),
    -- | The associated type families of each class.
    tableAssociatedTypes :: !(Map.Map Text [Text]),
    -- | The fixities of the term operators.
    tableFixities :: !(Map.Map Text OperatorFixity),
    -- | The fixities of the type operators.
    tableTypeFixities :: !(Map.Map Text OperatorFixity),
    -- | The class of each exported method.
    tableMethodClasses :: !(Map.Map Entity Entity)
  }

exportsTables :: Exports -> ExportTables
exportsTables (Exports scope) =
  ExportTables
    { tableTerms = scopeTerms scope,
      tableTypes = scopeTypes scope,
      tableConstructors = scopeConstructors scope,
      tableRecordFields = scopeRecordFields scope,
      tableMethods = scopeMethods scope,
      tableAssociatedTypes = scopeAssociatedTypes scope,
      tableFixities = scopeFixities scope,
      tableTypeFixities = scopeTypeFixities scope,
      tableMethodClasses = scopeMethodClasses scope
    }

exportsFromTables :: ExportTables -> Exports
exportsFromTables tables =
  Exports
    emptyScope
      { scopeTerms = tableTerms tables,
        scopeTypes = tableTypes tables,
        scopeConstructors = tableConstructors tables,
        scopeRecordFields = tableRecordFields tables,
        scopeMethods = tableMethods tables,
        scopeAssociatedTypes = tableAssociatedTypes tables,
        scopeFixities = tableFixities tables,
        scopeTypeFixities = tableTypeFixities tables,
        scopeMethodClasses = tableMethodClasses tables
      }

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
    -- | The names that the syntax reaches in each module without an import.
    -- See 'implicitSyntaxScope'.
    builtinImplicitScope :: Scope
  }

-- | The builtins that some modules export, read as the given package
-- sees them. A module that is not visible, or that more than one package
-- defines, adds nothing.
builtins :: Package -> ModuleExports -> [Text] -> Builtins
builtins currentPackage visibleExports names = found
  where
    found =
      Builtins
        { builtinScopes = [lookupImportedModule currentPackage Nothing name visibleExports | name <- names],
          builtinSyntaxTerms = LazyMap.fromSet (\name -> firstBuiltin name scopeTerms found) builtinSyntaxTermNames,
          builtinIntegerType = builtinType "Integer" found,
          builtinImplicitScope = implicitSyntaxScope found `unionScope` builtinScope
        }

-- | The entity of a term name of the builtins. The first module that
-- exports the name gives the entity.
builtinTerm :: Text -> Builtins -> Resolution
builtinTerm name wired =
  fromMaybe (firstBuiltin name scopeTerms wired) (Map.lookup name (builtinSyntaxTerms wired))

-- | The same as 'builtinTerm', for type names.
builtinType :: Text -> Builtins -> Resolution
builtinType name = firstBuiltin name scopeTypes

firstBuiltin :: Text -> (Scope -> Map.Map Text Entity) -> Builtins -> Resolution
firstBuiltin name entries wired =
  search (builtinScopes wired)
  where
    search scopes =
      case scopes of
        [] -> NotFound "unbound"
        scope : rest -> maybe (search rest) Found (Map.lookup name (entries scope))

-- | The terms that the syntax applies, and the other terms that the resolver
-- needs for many declarations.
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
      "pure",
      "noMethodBindingError"
    ]

moduleExportsFromList :: [(ModuleKey, Exports)] -> ModuleExports
moduleExportsFromList entries = moduleExportsFromScopes [(key, scope) | (key, Exports scope) <- entries]

moduleExportsFromScopes :: [(ModuleKey, Scope)] -> ModuleExports
moduleExportsFromScopes entries =
  ModuleExports
    ( MonoidMap.fromListWith
        (flip (<>))
        [(name, Map.singleton package scope) | (ModuleKey package name, scope) <- entries]
    )
    Map.empty
    Map.empty

-- | Attach the original package unit and module to module reexports.
moduleExportsWithOrigins :: [(ModuleKey, (PackageId, Text))] -> ModuleExports -> ModuleExports
moduleExportsWithOrigins entries (ModuleExports scopes origins boots) =
  ModuleExports scopes (Map.filterWithKey (\(ModuleKey package name) origin -> origin /= (packageId package, name)) (Map.union (Map.fromList entries) origins)) boots

-- | Every module the map holds a scope for.
moduleExportKeys :: ModuleExports -> [ModuleKey]
moduleExportKeys (ModuleExports byName _ _) =
  [ModuleKey package name | (name, byPackage) <- MonoidMap.toList byName, package <- Map.keys byPackage]

lookupModuleExport :: ModuleKey -> ModuleExports -> Maybe Exports
lookupModuleExport key exports = Exports <$> lookupExportScope key exports

-- | The modules that export a top-level entity. An export cannot change
-- the name of an entity, thus a module exports the entity with its own
-- name. The result is in the order of the module names.
modulesExporting :: ModuleExports -> GlobalName -> [ModuleKey]
modulesExporting (ModuleExports byName _ _) global =
  [ ModuleKey package name
  | (name, byPackage) <- MonoidMap.toList byName,
    (package, scope) <- Map.toList byPackage,
    Map.lookup (globalNameText global) (entities scope) == Just (EntityGlobal global)
  ]
  where
    entities =
      case globalNameNamespace global of
        ResolutionNamespaceType -> scopeTypes
        _ -> scopeTerms

lookupExportScope :: ModuleKey -> ModuleExports -> Maybe Scope
lookupExportScope (ModuleKey package name) (ModuleExports byName _ _) =
  Map.lookup package (MonoidMap.get name byName)

filterModuleExports :: (ModuleKey -> Bool) -> ModuleExports -> ModuleExports
filterModuleExports keep (ModuleExports byName origins boots) =
  ModuleExports
    (MonoidMap.mapWithKey (\name -> Map.filterWithKey (\package _ -> keep (ModuleKey package name))) byName)
    (Map.filterWithKey (\key _ -> keep key) origins)
    (Map.filterWithKey (\key _ -> keep key) boots)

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
collectModuleExportsWithDeps depExports packageModules = unitExports (collectUnitScopes False depExports packageModules [])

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
    found = collectUnitScopes False depExports packageModules bootModules

-- | The exports of 'collectUnitExports', and the scopes of the modules. The
-- first argument tells if the given exports can have entities of the modules
-- of the unit. An alias of a module of the unit has them.
collectUnitScopes :: Bool -> ModuleExports -> [ModuleUnit] -> [ModuleUnit] -> UnitExports
collectUnitScopes ownAliases depExports packageModules bootModules
  | not siblings = exportScopes emptyLocalScopes Map.empty
  | otherwise = closeExports emptyLocalScopes Map.empty
  where
    siblings = not (null bootModules) || any importsSibling packageModules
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
            (moduleScopes package exports extensions modu) {scopesImportOwn = siblings || ownAliases}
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
resolveModuleExportList scopes@ModuleScopes {scopesOwn = ownScope, scopesImportOwn = importOwn, scopesPackage = package, scopesExports = exports, scopesExtensions = extensions, scopesModule = modu, scopesTopLevel = visibleScope} =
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
            [] -> concatMap (memberErrors name) members
            errors -> errors
        memberErrors name member
          -- The own members of an own type are correct. This test does not
          -- need the merge of all the scopes.
          | not isTypeMember,
            isNothing (nameQualifier name),
            not importOwn,
            Map.member (nameOccurrence name) (scopeTypes ownScope),
            memberText `elem` allTypeMembers (nameOccurrence name) ownScope =
              []
          | memberText `elem` typeMembers = []
          | isAssociatedType (nameOccurrence name) memberScope memberText = []
          | isTypeMember = [memberError]
          | isConstructorName memberText = [memberError | not (Map.member memberText (scopeTerms memberScope))]
          | memberText `Set.member` recordFieldNames = []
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
    memberScope = List.foldl' unionScope visibleScope (Map.elems (scopeQualifiedModules visibleScope))
    -- A record field in scope can be a field of a pattern synonym, which an
    -- item can bundle with a type.
    recordFieldNames = Set.fromList (concat (Map.elems (scopeRecordFields memberScope)))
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

-- | The union of the scopes of export items, as 'unionScope' gives it, but
-- without conflicts. An export list can have hundreds of items. Thus, make
-- each field of the union in one step.
unionExportScopes :: [Scope] -> Scope
unionExportScopes items =
  case items of
    [item] -> item
    _ ->
      Scope
        { scopeTerms = unions scopeTerms,
          scopeTypes = unions scopeTypes,
          scopeConstructors = snd (List.foldl' addConstructors (Map.empty, Map.empty) items),
          scopeRecordFields = Map.unionsWith appendNew (map scopeRecordFields items),
          scopeMethods = unions scopeMethods,
          scopeAssociatedTypes = unions scopeAssociatedTypes,
          scopeFixities = unions scopeFixities,
          scopeTypeFixities = unions scopeTypeFixities,
          scopeQualifiedModules = Map.unionsWith combineScope (map scopeQualifiedModules items),
          scopeTermConflicts = Map.empty,
          scopeTypeConflicts = Map.empty,
          scopeMethodClasses = unions scopeMethodClasses
        }
  where
    unions :: (Ord key) => (Scope -> Map.Map key value) -> Map.Map key value
    unions facts = Map.unions (map facts items)
    addConstructors (types, constructors) item
      | Map.null (scopeConstructors item) = (types', constructors)
      | otherwise = (types', unionConstructors types constructors (scopeTypes item) (scopeConstructors item))
      where
        types' = types `Map.union` scopeTypes item

-- | The names of all the items of an export list.
--
-- Two items can give different fields with one label. The module @Chart@
-- of chart-svg exports @module Chart.Style@ and @module Chart.Hud@, and the
-- two modules have a record with a field @size@. The label names only one of
-- the fields. Thus each of the fields also gets the name from
-- 'fieldSelectorName', as the duplicate fields of one module have.
exportItemScopes :: [Scope] -> Scope
exportItemScopes items
  | null duplicates = exported
  | otherwise = exported {scopeTerms = scopeTerms exported `Map.union` Map.fromList duplicates}
  where
    exported = unionExportScopes items
    duplicates
      | Set.null duplicateLabels = []
      | otherwise = [(fieldSelectorName label constructor, entity) | field@(_, label, constructor, entity) <- fields, label `Set.member` duplicateLabels, hasNoSelectorName field]
    duplicateLabels = Set.fromList [label | field@(_, label, _, entity) <- fields, Map.lookup label (scopeTerms exported) /= Just entity, hasNoSelectorName field]
    hasNoSelectorName (item, label, constructor, _) =
      all ((`Map.notMember` scopeTerms item) . ($ constructor) . ($ label)) [fieldSelectorName, fieldOnlyName]
    fields =
      [ (item, label, constructor, entity)
      | item <- items,
        (constructor, labels) <- Map.toList (scopeRecordFields item),
        label <- labels,
        Just entity <- [Map.lookup label (scopeTerms item)]
      ]

-- | The term entity that one export item gives to a name. A member that
-- the item bundles is such a name.
resolvedExportTerm :: ResolvedExport -> Text -> Maybe Entity
resolvedExportTerm export name =
  let Exports scope = resolvedExportScope export
   in Map.lookup name (scopeTerms scope)

exportedScopeFor :: ModuleScopes -> Maybe [ExportSpec] -> Scope
exportedScopeFor ModuleScopes {scopesPackage = package, scopesModule = modu, scopesImportOwn = importOwn, scopesOwn = ownScope, scopesImported = imported, scopesTopLevel = topLevel, scopesImports = importScopes, scopesTypeImports = typeImports} =
  withExportedMethodClasses . withoutConflicts . \case
    Nothing -> withInstanceFamilies ownScope
    Just specs -> withPatternSynonymFields (withSeparatelyExportedFields (withSeparatelyExportedAssociatedTypes (withSeparatelyExportedMethods (exportItemScopes (exportSpecScopes specs)))))
  where
    -- Each exported method keeps its class, also when the exports do not
    -- give the class. For example, @module Grow (grow) where import Cls@
    -- exports the method grow without its class. A qualified import, as in
    -- @module Grow (Q.grow) where import qualified Cls as Q@, gives the
    -- class of the method too. The exports keep only the
    -- entries that their method lists do not give.
    withExportedMethodClasses scope =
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
        (ownEntities, importedEntities) = List.partition isOwnEntity (Map.elems (scopeTerms scope) <> Map.elems (scopeTypes scope))
        ownClasses = methodClasses ownScope
        ownEntries = [(method, resolvedClass) | not (Map.null ownClasses), method <- ownEntities, Just resolvedClass <- [Map.lookup method ownClasses]]
        -- Most modules export only their own names. Then the methods of the
        -- imports are not necessary.
        importedEntries
          | null importedEntities = []
          | otherwise =
              Map.toList (Map.unions (map (methodClassesOf importedSet isImportedName) (ownScope : importedModules)))
        -- Each imported module has the classes of its own exports. The
        -- union of the imports is much larger.
        importedModules = map importScopeFull importScopes <> maybeToList (Map.lookup "Prelude" (scopeQualifiedModules imported))
        importedSet = Set.fromList importedEntities
        -- Whether a scope can have the name for one of the entities: the
        -- exported name, or the name at the definition. The occurrence name
        -- of a unique name from a splice is also such a name.
        isImportedName name =
          Map.member name (scopeTerms scope) || Map.member name (scopeTypes scope) || Set.member name otherNames
        otherNames =
          Set.fromList
            [ name
            | (key, entity) <- Map.toList (scopeTerms scope) <> Map.toList (scopeTypes scope),
              name <-
                case entity of
                  EntityGlobal global
                    | globalNameText global /= key -> globalNameText global : mapMaybe uniqueOccurrence [key, globalNameText global]
                  _ -> maybeToList (uniqueOccurrence key)
            ]
    -- A class and its methods have the same defining module. Thus, the own
    -- scope has the class of each method that the module declares.
    isOwnEntity entity =
      case entity of
        EntityGlobal global -> globalNameModule global == moduleKey modu && globalNamePackage global == packageId package
        _ -> False
    -- Whether the imports can have facts about an entity that the module
    -- exports. Most modules export only their own entities, and then only
    -- the own scope has facts about them.
    fromImports entity = importOwn || not (isOwnEntity entity)

    -- The scopes that can have facts about the entities of a map.
    candidateScopes entities
      | any fromImports entities = availableScope : Map.elems (scopeQualifiedModules availableScope)
      | otherwise = [ownScope]

    -- The own names and the imported names. The top-level scope also has
    -- the own names qualified by the name of the module.
    --
    -- The top-level scope can have the fixity of an imported operator for an
    -- own operator without a fixity declaration. The exports of the own
    -- operator must not give this fixity.
    availableScope =
      topLevel
        { scopeQualifiedModules = scopeQualifiedModules imported,
          scopeFixities = scopeFixities ownScope `Map.union` (scopeFixities topLevel `Map.withoutKeys` hiddenFixities ownScope imported)
        }

    -- A module without an export list exports the data family of each
    -- data instance that it declares, also when it imports the family, as
    -- in GHC (GHC issue 11164). hledger-web declares @Route App@ in
    -- @Hledger.Web.App@, and the modules that import it use @Route@.
    withInstanceFamilies scope =
      scope {scopeTypes = Map.union (scopeTypes scope) families}
      where
        families =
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
    withSeparatelyExportedMethods scope =
      scope {scopeMethods = Map.unionWith (\bundled separate -> List.nub (bundled <> separate)) (scopeMethods scope) separateMethods}
      where
        separateMethods =
          Map.fromList
            [ (className, exportedMethods)
            | candidate <- candidateScopes (scopeTypes scope),
              (className, (resolvedClass, methods)) <- Map.toList (Map.intersectionWith (,) (scopeTypes scope) (scopeMethods candidate)),
              Map.lookup className (scopeTypes candidate) == Just resolvedClass,
              let exportedMethods =
                    [ method
                    | method <- methods,
                      Just resolvedMethod <- [Map.lookup method (scopeTerms candidate)],
                      Map.lookup method (scopeTerms scope) == Just resolvedMethod
                    ],
              not (null exportedMethods)
            ]

    -- A class item without members exports the class alone, but a
    -- separate item can export an associated type of it, as @module Styles
    -- (HasStyleName, StyleName)@ of pandoc does. The type stays an
    -- associated type of the class: an item @C(..)@ in a module that
    -- imports both names it, as in GHC.
    withSeparatelyExportedAssociatedTypes scope =
      scope {scopeAssociatedTypes = Map.unionWith (\bundled separate -> List.nub (bundled <> separate)) (scopeAssociatedTypes scope) separateAssociatedTypes}
      where
        separateAssociatedTypes =
          Map.fromList
            [ (className, exportedAssociatedTypes)
            | candidate <- candidateScopes (scopeTypes scope),
              (className, (resolvedClass, associatedTypes)) <- Map.toList (Map.intersectionWith (,) (scopeTypes scope) (scopeAssociatedTypes candidate)),
              Map.lookup className (scopeTypes candidate) == Just resolvedClass,
              let exportedAssociatedTypes =
                    [ associatedType
                    | associatedType <- associatedTypes,
                      Just resolvedType <- [Map.lookup associatedType (scopeTypes candidate)],
                      Map.lookup associatedType (scopeTypes scope) == Just resolvedType
                    ],
              not (null exportedAssociatedTypes)
            ]

    -- A type item without members exports the type alone, but a separate
    -- item can export a record field of it. The field stays a field of the
    -- type: an import item @T(..)@ names it (Haskell 2010 5.3.1). The
    -- constructor becomes a member of the type again only so that the field
    -- has an owner. The constructor term stays hidden.
    withSeparatelyExportedFields scope =
      scope
        { scopeConstructors = Map.unionWith (\bundled separate -> List.nub (bundled <> separate)) (scopeConstructors scope) (Map.fromListWith (<>) [(typeName, [constructor]) | (typeName, constructor, _) <- separateFields]),
          scopeRecordFields = Map.unionWith (\bundled separate -> List.nub (bundled <> separate)) (scopeRecordFields scope) (Map.fromListWith (<>) [(constructor, fields) | (_, constructor, fields) <- separateFields])
        }
      where
        -- The sort keeps the order of the sources for each type.
        separateFields =
          nubOrd
            ( List.sortOn
                (\(typeName, _, _) -> typeName)
                [ (typeName, constructor, exportedFields)
                | (candidate, types) <- fieldSources,
                  not (Map.null (scopeRecordFields candidate)),
                  (typeName, (resolvedType, constructors)) <- Map.toList (Map.intersectionWith (,) types (scopeConstructors candidate)),
                  Map.lookup typeName (scopeTypes candidate) == Just resolvedType,
                  constructor <- constructors,
                  Just fields <- [Map.lookup constructor (scopeRecordFields candidate)],
                  let bundledFields = Map.findWithDefault [] constructor (scopeRecordFields scope),
                  fields /= bundledFields,
                  let exportedFields =
                        [ field
                        | field <- fields,
                          field `notElem` bundledFields,
                          Just resolvedField <- [Map.lookup field (scopeTerms candidate)],
                          Map.lookup field (scopeTerms scope) == Just resolvedField
                        ],
                  not (null exportedFields)
                ]
            )
        -- The scopes that can have facts about the exported types, each
        -- with these types. See 'candidateScopes'.
        fieldSources =
          [(ownScope, ownTypes) | not (Map.null ownTypes)]
            <> [ (candidate, importedTypes)
               | not (Map.null importedTypes),
                 candidate <- availableScope : Map.elems (scopeQualifiedModules availableScope)
               ]
        (importedTypes, ownTypes) = Map.partition fromImports (scopeTypes scope)

    -- A record pattern synonym that no type bundles has no type that owns
    -- its fields, and the export list gives the synonym and its fields as
    -- separate items. The fields stay fields of the synonym: a record
    -- wildcard @P{..}@ in an importing module names them, as in GHC.
    withPatternSynonymFields scope =
      scope {scopeRecordFields = Map.unionWith (\bundled separate -> List.nub (bundled <> separate)) (scopeRecordFields scope) synonymFields}
      where
        synonymFields =
          Map.fromListWith
            (<>)
            [ (constructor, exportedFields)
            | candidate <- candidateScopes (scopeTerms scope),
              (constructor, fields) <- Map.toList (scopeRecordFields candidate `Map.intersection` scopeTerms scope),
              Map.lookup constructor (scopeTerms candidate) == Map.lookup constructor (scopeTerms scope),
              let exportedFields =
                    [ field
                    | field <- fields,
                      Just resolvedField <- [Map.lookup field (scopeTerms candidate)],
                      Map.lookup field (scopeTerms scope) == Just resolvedField
                    ],
              not (null exportedFields)
            ]

    -- One scope has the terms of all adjacent term items.
    exportSpecScopes specs =
      case specs of
        [] -> []
        spec : rest
          | isJust (exportSpecTerm spec) ->
              let (terms, others) = List.span (isJust . exportSpecTerm) specs
               in selectTerms (mapMaybe exportSpecTerm terms) : exportSpecScopes others
          | otherwise -> exportSpecScope spec : exportSpecScopes rest

    -- The name of an item that exports one term.
    exportSpecTerm spec =
      case spec of
        ExportSourceSpan _ inner -> exportSpecTerm inner
        ExportVar _ _ name -> Just name
        ExportAbs _ (Just namespace) name | isTermNamespace namespace -> Just name
        _ -> Nothing

    -- An earlier item has priority over a later item with the same name.
    selectTerms names =
      emptyScope {scopeTerms = select scopeTerms, scopeFixities = select scopeFixities}
      where
        select :: (Scope -> Map.Map Text value) -> Map.Map Text value
        select facts =
          Map.fromListWith
            (\_ first -> first)
            [ (occurrence, value)
            | name <- names,
              let occurrence = nameOccurrence name,
              Just value <- [Map.lookup occurrence (facts (exportSource name))]
            ]

    exportSpecScope spec =
      case spec of
        ExportSourceSpan _ inner -> exportSpecScope inner
        ExportModule _ exportModuleName
          | exportModuleName == moduleKey modu -> ownScope `unionScope` reexportedQualifier exportModuleName
          | otherwise -> reexportedQualifier exportModuleName
        ExportVar _ _ name -> selectTerm (nameOccurrence name) (exportSource name)
        ExportAbs _ (Just namespace) name
          | isTermNamespace namespace -> selectTerm (nameOccurrence name) (exportSource name)
        ExportAbs _ _ name -> selectType (nameOccurrence name) (exportSource name)
        ExportAll _ _ name -> selectBundled name [] True
        ExportWith _ _ name members -> selectBundled name (map exportBundledMemberName members) False
        ExportWithAll _ _ name _ members -> selectBundled name (map exportBundledMemberName members) True

    -- A type item with the members that it lists and, if the flag is set,
    -- all the members of the type.
    selectBundled name listed withAll =
      selectTypeWithMembers typeName scope (scopeMemberNames complete) (listed <> (if withAll then allTypeMembers typeName scope else []))
      where
        typeName = nameOccurrence name
        -- An import has no member of an own type. But the item can list a
        -- pattern synonym that an import gives.
        sources
          | maybe False (not . fromImports) (Map.lookup typeName (scopeTypes (exportSource name))),
            all (\member -> Map.member member (scopeTerms ownScope) || Map.member member (scopeTypes ownScope)) listed =
              [ownScope]
          | otherwise = bundledMemberScopes name
        scope = typeMemberScope typeName listed sources
        complete = unionScopes sources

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
    reexportedQualifier qualifier
      -- One import has the alias in almost all modules. The import is then
      -- the full qualified scope. If the import is not qualified, each of
      -- its names is also in scope unqualified.
      | [ImportScope {importScopeDecl = importDecl, importScopeNames = importScope}] <- aliased,
        qualifier /= "Prelude" =
          if isQualifiedImport importDecl
            then reexportedModuleScope importScope unqualifiedScopes
            else ownNamesScope importScope
      | otherwise =
          List.foldl'
            unionScope
            (reexportedModuleScope qualifiedScope unqualifiedScopes)
            [reexportedModuleScope (importScopeNames importScope) unqualifiedScopes | importScope <- aliased]
      where
        qualifiedScope = Map.findWithDefault emptyScope qualifier (scopeQualifiedModules availableScope)
        aliased =
          [ importScope
          | importScope@ImportScope {importScopeDecl = importDecl} <- importScopes,
            fromMaybe (importDeclModule importDecl) (importDeclAs importDecl) == qualifier
          ]
    isQualifiedImport importDecl = importDeclQualified importDecl || importDeclQualifiedPost importDecl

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
        Nothing -> availableScope
        Just qualifier
          | qualifier == moduleKey modu -> availableScope
          | otherwise -> Map.findWithDefault availableScope qualifier (scopeQualifiedModules availableScope)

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
    -- The result is the scopes in the order of their priority.
    bundledMemberScopes name =
      directMemberScopes <> qualifiedMemberScopes name <> hiddenTypeMemberScopes name
      where
        directMemberScopes =
          case nameQualifier name of
            Nothing -> importedTypeFirst availableScope
            Just qualifier
              | qualifier == moduleKey modu -> importedTypeFirst availableScope
              | otherwise -> [exportSource name, availableScope]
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
        importedTypeFirst scope
          | Map.notMember (nameOccurrence name) (scopeTypes ownScope),
            Just resolvedType <- Map.lookup (nameOccurrence name) (scopeTypes imported) =
              let source = typeMemberScope (nameOccurrence name) [] (importsOfType name resolvedType <> [imported])
               in [emptyScope {scopeTerms = Map.restrictKeys (scopeTerms source) (Set.fromList (allTypeMembers (nameOccurrence name) source))}, scope]
          | otherwise = [scope]

    qualifiedMemberScopes name =
      case Map.lookup (nameOccurrence name) (scopeTypes (exportSource name)) of
        Nothing -> []
        Just resolvedType -> importsOfType name resolvedType

    -- The qualified scopes that give a type of an export item.
    importsOfType name resolvedType =
      [ importScope
      | importScope <- Map.findWithDefault [] (nameOccurrence name) (importsWithType typeImports),
        Map.lookup (nameOccurrence name) (scopeTypes importScope) == Just resolvedType
      ]

    -- An import can put the members of a type in scope without the type.
    -- @import M (T)@ with @import qualified M as Q hiding (T)@ puts the
    -- field @f@ of @T@ in scope as @Q.f@ only. The item @T (..)@ exports
    -- it, as in GHC (Haskell 2010 5.2). The import does not give the type,
    -- thus the full exports of the module give the members of the type.
    -- A member counts only if the import gives the same entity.
    hiddenTypeMemberScopes name =
      case Map.lookup (nameOccurrence name) (scopeTypes (exportSource name)) of
        Nothing -> []
        Just resolvedType ->
          [ hiddenTypeMembers (nameOccurrence name) full filtered
          | ImportScope {importScopeFull = full, importScopeNames = filtered} <- Map.findWithDefault [] (nameOccurrence name) (importsWithoutType typeImports),
            Map.lookup (nameOccurrence name) (scopeTypes full) == Just resolvedType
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

-- | 'reexportedModuleScope' for a scope whose names are all in scope
-- unqualified. All the terms and types stay. A fact about a name stays only
-- when the scope gives the name.
ownNamesScope :: Scope -> Scope
ownNamesScope scope =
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
    named = Map.filterWithKey (\name _ -> Map.member name (scopeTypes scope) || Map.member name (scopeTerms scope))

selectTerm :: Text -> Scope -> Scope
selectTerm name scope =
  emptyScope
    { scopeTerms = restrictToKey name (scopeTerms scope),
      scopeFixities = restrictToKey name (scopeFixities scope)
    }

selectType :: Text -> Scope -> Scope
selectType name scope =
  emptyScope
    { scopeTypes = restrictToKey name (scopeTypes scope),
      scopeTypeFixities = restrictToKey name (scopeTypeFixities scope)
    }

-- | The entry a map holds for one key, as a map of its own. An export or
-- import item names one entity, so this is a lookup rather than a walk over
-- the whole scope.
restrictToKey :: Text -> Map.Map Text value -> Map.Map Text value
restrictToKey name entries =
  case Map.lookup name entries of
    Nothing -> Map.empty
    Just value -> Map.singleton name value

-- | The entries of a map for some names, as 'Map.restrictKeys' gives them.
-- An item has few names and a scope has many. Thus, look each name up.
restrictToNames :: Map.Map Text value -> Set Text -> Map.Map Text value
restrictToNames entries names
  | Map.null entries = Map.empty
  | otherwise = Map.fromDistinctAscList [(name, value) | name <- Set.toAscList names, Just value <- [Map.lookup name entries]]

-- | Select a type with its bundled members. A bundled member that is a
-- term but not a constructor, a record field, or a method of the type is a
-- pattern synonym. It becomes a constructor of the exported type.
--
-- The scope can be the result of 'typeMemberScope'. The set has the names
-- that are record fields or methods of any type in the full scope.
selectTypeWithMembers :: Text -> Scope -> Set Text -> [Text] -> Scope
selectTypeWithMembers name scope otherMembers members =
  selectType name scope
    `unionScope` emptyScope
      { scopeTerms = Map.unions [ownedSelectors, selectorNames, restrictToNames (scopeTerms scope) (memberSet `Set.difference` fieldOnlyLabels)],
        scopeTypes = restrictToNames (scopeTypes scope) (Set.fromList bundledAssociatedTypes) `Map.union` typeDataConstructorTypes memberSet scope,
        scopeConstructors = bundledConstructors,
        scopeRecordFields = restrictToNames (scopeRecordFields scope) memberSet `Map.union` exportedFields,
        scopeMethods = restrictToKey name (scopeMethods scope),
        scopeAssociatedTypes =
          if null bundledAssociatedTypes then Map.empty else Map.singleton name bundledAssociatedTypes,
        scopeFixities = restrictToNames (scopeFixities scope) memberSet,
        scopeTypeFixities = restrictToNames (scopeTypeFixities scope) (Set.fromList bundledAssociatedTypes)
      }
  where
    memberSet = Set.fromList members
    existingConstructors = Map.findWithDefault [] name (scopeConstructors scope)
    -- An item such as @T(f)@ exports the field @f@ but not the constructor
    -- of @T@. The field stays a field of the constructor, so that an
    -- import item @T(..)@ in a different module gives the field.
    exportedFields =
      Map.filter
        (not . null)
        (Map.map (filter (`Set.member` memberSet)) (restrictToNames (scopeRecordFields scope) (Set.fromList existingConstructors)))
    -- A duplicate field label names the selector of this type, not the
    -- selector of the other type that has the same label.
    fieldSelectors =
      [ (member, selector, entity)
      | hasFieldSelectorNames scope,
        member <- List.nub members,
        constructor <- existingConstructors,
        let selector = fieldSelectorName member constructor,
        Just entity <- [Map.lookup selector (scopeTerms scope)]
      ]
    ownedSelectors = Map.fromListWith (\_ first -> first) [(member, entity) | (member, _, entity) <- fieldSelectors]
    selectorNames = Map.fromList ([(selector, entity) | (_, selector, entity) <- fieldSelectors] <> fieldOnlyEntries)
    -- A field without a selector function keeps its own name, and its label
    -- stays out of the term namespace.
    fieldOnlyFields =
      [ (member, selector, entity)
      | hasFieldOnlyNames scope,
        member <- List.nub members,
        constructor <- existingConstructors,
        let selector = fieldOnlyName member constructor,
        Just entity <- [Map.lookup selector (scopeTerms scope)]
      ]
    fieldOnlyEntries = [(selector, entity) | (_, selector, entity) <- fieldOnlyFields]
    -- The label of a field without a selector function is not a term of
    -- the type. A term with the same label in the scope is a different
    -- entity, for example an imported class method, and the item does not
    -- give it.
    fieldOnlyLabels = Set.fromList [member | (member, _, _) <- fieldOnlyFields]
    bundledAssociatedTypes =
      List.nub ([member | member <- associatedTypeMembers name scope, member `Set.member` memberSet] <> filter (isAssociatedType name scope) members)
    -- The members that the type itself does not have. Almost all items have
    -- none. Only the other items need the fields and the methods of all the
    -- types in the scope.
    foreignMembers =
      List.nub [member | member <- members, member `Set.notMember` ownMembers, Map.member member (scopeTerms scope)]
    ownMembers = Set.fromList (allTypeMembers name scope)
    bundledPatternSynonyms
      | null foreignMembers = []
      | otherwise = filter (`Set.notMember` otherMembers) foreignMembers
    bundledConstructors
      | Map.member name (scopeConstructors scope) || not (null bundledPatternSynonyms) =
          Map.singleton name (existingConstructors <> bundledPatternSynonyms)
      | otherwise = Map.empty

-- | The names that are record fields or methods of any type in the scope.
scopeMemberNames :: Scope -> Set Text
scopeMemberNames scope =
  Set.fromList (concat (Map.elems (scopeRecordFields scope)) <> concat (Map.elems (scopeMethods scope)))

-- | The union of scopes. An earlier scope shadows a later scope.
unionScopes :: [Scope] -> Scope
unionScopes = List.foldl' unionScope emptyScope

-- | The operators of the second scope that have a fixity, and that a
-- different term of the first scope hides. The hidden operator does not
-- give its fixity to the other term.
hiddenFixities :: Scope -> Scope -> Set Text
hiddenFixities first second =
  Map.keysSet (Map.filterWithKey isHidden (scopeFixities second))
  where
    isHidden name _ =
      case Map.lookup name (scopeTerms first) of
        Nothing -> False
        entity -> entity /= Map.lookup name (scopeTerms second)

-- | The part of 'unionScopes' that 'selectTypeWithMembers' reads for a type
-- and the listed members. The union of the full scopes has the same result,
-- but it is much larger. A module with many type items made this union for
-- each item.
typeMemberScope :: Text -> [Text] -> [Scope] -> Scope
typeMemberScope name listed scopes =
  case scopes of
    -- Almost all items have one scope. It is its own union.
    [scope] -> scope
    _ -> List.foldl' addScope emptyScope (map restrict scopes)
  where
    addScope earlier later =
      earlier `unionScope` later {scopeFixities = scopeFixities later `Map.withoutKeys` hiddenFixities earlier later}
    entriesOf facts key = concatMap (Map.findWithDefault [] key . facts) scopes
    constructors = List.nub (entriesOf scopeConstructors name)
    fields = concatMap (entriesOf scopeRecordFields) constructors
    members =
      Set.fromList (listed <> constructors <> fields <> entriesOf scopeMethods name <> entriesOf scopeAssociatedTypes name)
    termNames =
      Set.union members . Set.fromList $
        [ selector
        | any (\scope -> hasFieldSelectorNames scope || hasFieldOnlyNames scope) scopes,
          constructor <- constructors,
          member <- List.nub (listed <> fields),
          selector <- [fieldSelectorName member constructor, fieldOnlyName member constructor]
        ]
    typeNames = Set.insert name members
    restrict scope =
      emptyScope
        { scopeTerms = restrictToNames (scopeTerms scope) termNames,
          scopeTypes = restrictToNames (scopeTypes scope) typeNames,
          scopeConstructors = restrictToKey name (scopeConstructors scope),
          scopeRecordFields = restrictToNames (scopeRecordFields scope) members,
          scopeMethods = restrictToKey name (scopeMethods scope),
          scopeAssociatedTypes = restrictToKey name (scopeAssociatedTypes scope),
          scopeFixities = restrictToNames (scopeFixities scope) members,
          scopeTypeFixities = restrictToNames (scopeTypeFixities scope) typeNames,
          scopeMethodClasses = scopeMethodClasses scope
        }

-- | The type names of the given names that are constructors of a type data
-- declaration. An item @T(..)@ gives such a constructor as a term. The
-- constructor is also a type name, with the same entity.
typeDataConstructorTypes :: Set Text -> Scope -> Map.Map Text Entity
typeDataConstructorTypes names scope =
  Map.filterWithKey isTypeDataConstructor (restrictToNames (scopeTypes scope) names)
  where
    isTypeDataConstructor name entity@(EntityGlobal global) =
      globalNameNamespace global == ResolutionNamespaceTerm && Map.lookup name (scopeTerms scope) == Just entity
    isTypeDataConstructor _ _ = False

allTypeMembers :: Text -> Scope -> [Text]
allTypeMembers name scope =
  constructors <> recordFields <> methods <> associatedTypeMembers name scope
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
    -- A constructor with the name of its type also gives the type here.
    (Just resolvedClass, Just resolvedType) -> resolvedType /= resolvedClass && Map.lookup resolvedType (scopeMethodClasses scope) == Just resolvedClass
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
      { scopeTerms = Map.fromList (concatMap termEntries declared <> fieldEntries),
        scopeTypes = Map.fromList (concatMap typeEntries declared),
        -- Each data instance of a data family adds constructors to the
        -- entry of the family, so keep the constructors of all instances.
        scopeConstructors = Map.fromListWith (flip (<>)) (concatMap (Map.toList . declaredConstructors . snd) declared),
        scopeRecordFields = lastOf declaredRecordFields,
        scopeMethods = lastOf declaredMethods,
        scopeAssociatedTypes = lastOf declaredAssociatedTypes,
        -- A fixity declaration gives the fixity to each entity of the
        -- module with that name. A name that the module declares only as a
        -- type gets no term fixity, and a name that it declares only as a
        -- term gets no type fixity. Thus the fixity of an imported entity
        -- of the other namespace stays.
        scopeFixities = lastOf declaredFixities `Map.withoutKeys` (ownTypes `Set.difference` ownTerms),
        scopeTypeFixities = lastOf declaredFixities `Map.withoutKeys` (ownTerms `Set.difference` ownTypes)
      }
  where
    moduleKeyText = moduleKey modu
    decls = moduleDecls modu
    declared = [(decl, declExportedNames visibleFields decl) | decl <- decls]
    -- The last declaration of a name gives its facts.
    lastOf :: (DeclExports -> Map.Map Text value) -> Map.Map Text value
    lastOf facts = Map.fromList (concatMap (Map.toList . facts . snd) declared)
    term name = EntityGlobal (GlobalName name (packageId package) moduleKeyText ResolutionNamespaceTerm)
    termEntries (decl, names) =
      [ (occurrence, term occurrence)
      | name <- declaredTerms names,
        let occurrence = unqualifiedNameOccurrence name,
        occurrence `notElem` hidden
      ]
      where
        -- With NoFieldSelectors, the labels of the record fields of a
        -- declaration are not terms of the module.
        hidden
          | fieldSelectors = []
          | otherwise = concatMap snd (declRecordFieldOwners decl)
    -- A constructor of a type data declaration is a type name. It keeps the
    -- entity of the term namespace: the type checker knows it as a promoted
    -- constructor.
    typeEntries (_, names) =
      [ (occurrence, term occurrence)
      | name <- declaredTypeDataConstructors names,
        let occurrence = unqualifiedNameOccurrence name
      ]
        <> [ (occurrence, EntityGlobal (GlobalName occurrence (packageId package) moduleKeyText ResolutionNamespaceType))
           | name <- declaredTypes names,
             let occurrence = unqualifiedNameOccurrence name
           ]
    fieldSelectors = FieldSelectors `elem` extensions
    fieldEntries
      -- A field label that two declarations of the module declare names two
      -- selectors. Each selector gets its own name, and the label names one
      -- of them. A record export or a field declaration finds each selector
      -- by its own name.
      | fieldSelectors =
          [ entry
          | (label, selector) <- duplicateFieldSelectorsAmong allDecls decls,
            entry <- [(selector, term selector), (label, term selector)]
          ]
      -- With NoFieldSelectors, a record field is not a term: its label does
      -- not name the selector. Each field gets a name of its own, and only a
      -- record update, a record export, or a field declaration finds it.
      | otherwise =
          [ (name, term name)
          | (constructor, labels) <- concatMap declRecordFieldOwners decls,
            label <- labels,
            let name = fieldOnlyName label constructor
          ]
    -- A pattern binding can come before the data declaration that gives it
    -- the record fields, so collect all fields of the module first.
    visibleFields =
      imported
        { scopeRecordFields =
            Map.unions
              ( [fields | decl <- decls, let fields = declaredRecordFields (declExportedNames emptyScope decl)]
                  <> [scopeRecordFields imported]
              )
        }
    ownDeclared = map (declExportedNames visibleFields) allDecls
    ownTerms = Set.fromList (map unqualifiedNameOccurrence (concatMap declaredTerms ownDeclared))
    ownTypes = Set.fromList (map unqualifiedNameOccurrence (concatMap (\names -> declaredTypes names <> declaredTypeDataConstructors names) ownDeclared))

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
typeFamilyHeadName ty =
  case peelTypeHead ty of
    TCon name _ -> Just (mkUnqualifiedName (nameType name) (nameOccurrence name))
    TInfix _ name _ _ -> Just (mkUnqualifiedName (nameType name) (nameOccurrence name))
    TApp function _ -> typeFamilyHeadName function
    TTypeApp function _ -> typeFamilyHeadName function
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

-- | Whether a scope has a name from 'fieldSelectorName'. Almost no scope
-- has one. Then it is not necessary to make such names and to look them up.
hasFieldSelectorNames :: Scope -> Bool
hasFieldSelectorNames = hasTermWithPrefix "$sel:"

-- | 'hasFieldSelectorNames' for the names from 'fieldOnlyName'.
hasFieldOnlyNames :: Scope -> Bool
hasFieldOnlyNames = hasTermWithPrefix "$fld:"

hasTermWithPrefix :: Text -> Scope -> Bool
hasTermWithPrefix prefix scope =
  case Map.lookupGE prefix (scopeTerms scope) of
    Just (name, _) -> prefix `T.isPrefixOf` name
    Nothing -> False

-- | Each record field with this label that a module declares with
-- NoFieldSelectors, if a scope has one. Each item has the first
-- constructor of the declaration that owns the field. Two data types can
-- declare fields with the same label, and then the scope has more than
-- one item.
lookupFieldOnlyCandidates :: Text -> Scope -> [(Text, Entity)]
lookupFieldOnlyCandidates label scope =
  [ (T.drop (T.length prefix) name, entity)
  | (name, entity) <- Map.toAscList (Map.takeWhileAntitone (prefix `T.isPrefixOf`) (snd (Map.split prefix (scopeTerms scope))))
  ]
  where
    prefix = "$fld:" <> label <> ":"

-- | Whether a top-level name is the selector of a duplicate record field
-- with this label, or of a field without a selector function.
isFieldSelectorOf :: Text -> Text -> Bool
isFieldSelectorOf label name =
  ("$sel:" <> label <> ":") `T.isPrefixOf` name || ("$fld:" <> label <> ":") `T.isPrefixOf` name

-- | The duplicate record fields of a module, each with its selector name.
-- A label is a duplicate when more than one declaration declares it.
duplicateFieldSelectors :: [Decl] -> [(Text, Text)]
duplicateFieldSelectors decls = duplicateFieldSelectorsAmong decls decls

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
-- 'ResolvedSyntax' without consulting the scope, so the scope holds no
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
  topLevel `unionScope` builtinImplicitScope wired

-- | The own top-level names of a module. They are also in scope qualified
-- by the module name, so @M.x@ inside module @M@ names the local @x@.
qualifiedOwnScope :: Module -> Scope -> Scope
qualifiedOwnScope modu unqualifiedOwnScope =
  insertQualifiedModule (moduleKey modu) unqualifiedOwnScope unqualifiedOwnScope

-- | The names from the builtins that the syntax reaches without an
-- import.
--
-- The list constructor @:@ is an ordinary infix constructor. The empty list
-- is built-in syntax and needs no scope entry. Equality syntax uses the type
-- @~@. Imported and local names shadow these names.
implicitSyntaxScope :: Builtins -> Scope
implicitSyntaxScope wired =
  emptyScope
    { scopeTerms = first ":" scopeTerms,
      scopeFixities = first ":" scopeFixities,
      scopeTypes = first "~" scopeTypes,
      scopeTypeFixities = first "~" scopeTypeFixities
    }
  where
    first :: Text -> (Scope -> Map.Map Text value) -> Map.Map Text value
    first name facts = maybe Map.empty (Map.singleton name) (listToMaybe (mapMaybe (Map.lookup name . facts) (builtinScopes wired)))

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
    -- | Whether an import can give an entity of the module itself. This is
    -- possible only when the modules of a unit import each other.
    scopesImportOwn :: !Bool,
    -- | The names of each import declaration, in source order.
    scopesImports :: [ImportScope],
    -- | The names that the declarations of the module bind.
    scopesOwn :: Scope,
    -- | The names that all the imports give, with the implicit Prelude.
    scopesImported :: Scope,
    -- | The own names, unqualified and qualified by the name of the module,
    -- and the imported names. Two different entities of one name make a use
    -- of the name ambiguous.
    scopesTopLevel :: Scope,
    scopesTypeImports :: TypeImports
  }

-- | The imports of each type that an export item gives with members. A
-- module can have hundreds of imports and hundreds of these items. Thus,
-- an item must not look at all the imports.
data TypeImports = TypeImports
  { -- | The qualified scopes that give the type, in the order of the
    -- qualifiers.
    importsWithType :: Map.Map Text [Scope],
    -- | The imports that do not give the type, but whose module exports it.
    importsWithoutType :: Map.Map Text [ImportScope]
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
      scopesImportOwn = True,
      scopesImports = imports,
      scopesOwn = ownScope,
      scopesImported = imported,
      scopesTopLevel = qualifiedOwnScope modu ownScope `combineScope` imported,
      scopesTypeImports = typeImports
    }
  where
    typeImports =
      TypeImports
        { importsWithType =
            sourcesByType [(scope, scopeTypes scope `Map.restrictKeys` bundledTypes) | scope <- Map.elems (scopeQualifiedModules imported)],
          importsWithoutType =
            sourcesByType
              [ (importScope, (scopeTypes (importScopeFull importScope) `Map.restrictKeys` bundledTypes) `Map.difference` scopeTypes (importScopeNames importScope))
              | importScope <- imports,
                isJust (importDeclSpec (importScopeDecl importScope))
              ]
        }
    -- The types that the module exports with members.
    bundledTypes = Set.fromList (mapMaybe bundledType (fromMaybe [] (moduleExports modu)))
    bundledType spec =
      case spec of
        ExportSourceSpan _ inner -> bundledType inner
        ExportAll _ _ name -> Just (nameOccurrence name)
        ExportWith _ _ name _ -> Just (nameOccurrence name)
        ExportWithAll _ _ name _ _ -> Just (nameOccurrence name)
        _ -> Nothing
    sourcesByType :: [(source, Map.Map Text Entity)] -> Map.Map Text [source]
    sourcesByType sources
      | Set.null bundledTypes = Map.empty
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
importedScope =
  List.foldl' addImport emptyScope
  where
    addImport acc ImportScope {importScopeDecl = importDecl, importScopeNames = imported}
      | importDeclQualified importDecl || importDeclQualifiedPost importDecl =
          insertQualifiedModule qualifier imported acc
      | otherwise =
          let qualifiedAcc = insertQualifiedModule qualifier imported acc
           in combineScope qualifiedAcc imported
      where
        originModule = importDeclModule importDecl
        qualifier = fromMaybe originModule (importDeclAs importDecl)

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
matchingBootEntries currentPackage requestedPackage moduleName' (ModuleExports _ _ boots) =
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
lookupBootScope key (ModuleExports _ _ boots) = Map.lookup key boots

-- | The boot scopes in a map of exports, without the module scopes.
bootScopesOnly :: Map.Map ModuleKey Scope -> ModuleExports
bootScopesOnly = ModuleExports mempty Map.empty

-- | The modules that an import of a module name can name.
--
-- An import without a package qualifier names a module of the current
-- package before a module of a dependency, as in GHC. Thus, a package can
-- have its own @Prelude@ that imports the @Prelude@ of @base@.
matchingModuleEntries :: Package -> Maybe Text -> Text -> ModuleExports -> [(ModuleKey, Scope)]
matchingModuleEntries currentPackage requestedPackage moduleName' (ModuleExports byName origins _) =
  preferCurrentPackage $
    differentOrigins
      [ (ModuleKey package moduleName', scope)
      | (package, scope) <- Map.toList (MonoidMap.get moduleName' byName),
        case requestedPackage of
          Nothing -> True
          Just "this" -> package == currentPackage
          Just requested -> packageName package == requested
      ]
  where
    differentOrigins entries =
      case entries of
        -- Most module names have one entry.
        _ : _ : _ -> List.nubBy (\(left, _) (right, _) -> origin left == origin right) entries
        _ -> entries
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

-- | The part of 'methodClasses' for some entities. The test accepts all the
-- names that the scope can have for them.
methodClassesOf :: Set Entity -> (Text -> Bool) -> Scope -> Map.Map Entity Entity
methodClassesOf wanted isName scope =
  Map.restrictKeys (scopeMethodClasses scope) wanted
    `Map.union` Map.restrictKeys (listedMethodClassesWith isName scope) wanted

-- | The class of each method and associated type that a member list of the
-- scope gives.
listedMethodClasses :: Scope -> Map.Map Entity Entity
listedMethodClasses = listedMethodClassesWith (const True)

-- | The classes that 'listedMethodClasses' gives for the member names that
-- pass a test.
listedMethodClassesWith :: (Text -> Bool) -> Scope -> Map.Map Entity Entity
listedMethodClassesWith keep scope =
  Map.fromList (members scopeMethods scopeTerms <> members scopeAssociatedTypes scopeTypes)
  where
    members memberLists entities =
      [ (member, resolvedClass)
      | (className, allNames) <- Map.toList (memberLists scope),
        names@(_ : _) <- [filter keep allNames],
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
          allowedConstructors = restrictToNames (scopeConstructors scope) allowedTypes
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
            | hasFieldSelectorNames scope,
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
            | hasFieldOnlyNames scope,
              (label, constructors) <- itemFields,
              constructor <- constructors,
              let selector = fieldOnlyName label constructor,
              Just entity <- [Map.lookup selector (scopeTerms scope)]
            ]
       in Scope
            { scopeTerms = Map.unions [ownedSelectors, selectorNames, restrictToNames (scopeTerms scope) allowedTerms],
              scopeTypes = restrictToNames (scopeTypes scope) allowedTypes `Map.union` typeDataConstructorTypes allowedTerms scope,
              scopeConstructors = allowedConstructors,
              scopeRecordFields = restrictToNames (scopeRecordFields scope) allowedTerms `Map.union` importedFields,
              scopeMethods = restrictToNames (scopeMethods scope) allowedTypes,
              -- As with the methods, the associated types of a class
              -- stay complete. An instance of the class can define an
              -- associated type that the import list does not name, as
              -- in GHC.
              scopeAssociatedTypes = restrictToNames (scopeAssociatedTypes scope) allowedTypes,
              scopeFixities = restrictToNames (scopeFixities scope) allowedTerms,
              scopeTypeFixities = restrictToNames (scopeTypeFixities scope) allowedTypes,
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
          let associated = associatedTypeMembers (unqualifiedNameOccurrence itemName) scope
           in filter (`notElem` associated) (bundledImportMembers scope item)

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
resolveTermName scope name =
  case nameQualifier name of
    Just qualifier ->
      resolveQualifiedName scope lookupTerm qualifier (nameOccurrence name)
    Nothing ->
      lookupTerm (nameOccurrence name) scope

-- | 'resolveTermName' for a name without the definition that
-- 'exactNameText' puts into its text. The text is then the occurrence.
resolvePlainTermName :: Scope -> Name -> Resolution
resolvePlainTermName scope name =
  case nameQualifier name of
    Just qualifier -> resolveQualifiedName scope lookupTerm qualifier (nameText name)
    Nothing -> lookupTerm (nameText name) scope

resolveTypeName :: Scope -> Name -> Resolution
resolveTypeName scope name =
  case nameQualifier name of
    Just qualifier ->
      resolveQualifiedName scope lookupType qualifier (nameOccurrence name)
    Nothing ->
      lookupType (nameOccurrence name) scope

resolveQualifiedName :: Scope -> (Text -> Scope -> Resolution) -> Text -> Text -> Resolution
resolveQualifiedName scope lookupName qualifier occurrence =
  case Map.lookup qualifier (scopeQualifiedModules scope) of
    Nothing -> NotFound ("unknown qualified import: " <> T.unpack qualifier)
    Just qualifiedScope -> lookupName occurrence qualifiedScope

moduleKey :: Module -> Text
moduleKey modu = fromMaybe (T.pack "Main") (moduleName modu)

emptyScope :: Scope
emptyScope = Scope Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty

-- | Scope containing fixed Haskell names that are always available.
--
-- The term namespace is empty.
-- Promoted constructors from @aihc-prim@ use ordinary name resolution.
-- The type namespace contains only the function arrow.
-- Types from @aihc-prim@ use ordinary name resolution.
--
-- This scope is merged into every module's scope unconditionally (lowest
-- priority — user-defined and imported names shadow it).
builtinScope :: Scope
builtinScope =
  Scope
    { scopeTerms = Map.empty,
      scopeTypes = Map.fromList (map mkBuiltinType builtinTypeNames),
      scopeConstructors = Map.empty,
      scopeRecordFields = Map.empty,
      scopeMethods = Map.empty,
      scopeAssociatedTypes = Map.empty,
      scopeFixities = Map.empty,
      scopeTypeFixities = Map.empty,
      scopeQualifiedModules = Map.empty,
      scopeTermConflicts = Map.empty,
      scopeTypeConflicts = Map.empty,
      scopeMethodClasses = Map.empty
    }
  where
    mkBuiltinType n = (n, EntitySyntax)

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
  | otherwise = mergeScopes shadowed left right
  where
    shadowed entries conflicts entries' conflicts' =
      (entries `Map.union` entries', shadowConflicts entries conflicts entries' conflicts')
    terms = scopeTerms left `Map.union` scopeTerms right
    types = scopeTypes left `Map.union` scopeTypes right
    termConflicts = shadowConflicts (scopeTerms left) (scopeTermConflicts left) (scopeTerms right) (scopeTermConflicts right)
    typeConflicts = shadowConflicts (scopeTypes left) (scopeTypeConflicts left) (scopeTypes right) (scopeTypeConflicts right)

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
combineScope = mergeScopes unionCandidates

-- | The conflicts of a merge where the left names shadow the right names.
shadowConflicts :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text (Set Entity)
shadowConflicts leftEntries leftConflicts _ rightConflicts
  | Map.null rightConflicts = leftConflicts
  | otherwise =
      leftConflicts `Map.union` (rightConflicts `Map.withoutKeys` Map.keysSet leftEntries)

-- | The entities and the conflicts of a merge where the names of both sides
-- stay candidates. The entity of the left side stays the entry of a name.
unionCandidates :: Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> (Map.Map Text Entity, Map.Map Text (Set Entity))
unionCandidates leftEntries leftConflicts rightEntries rightConflicts
  -- This is the usual case. One pass gives the entries and the conflicts.
  | Map.null leftConflicts && Map.null rightConflicts =
      case unionDifferent leftEntries rightEntries [] of
        (# entries, different #) -> (entries, Map.fromDistinctAscList different)
  | otherwise =
      ( leftEntries `Map.union` rightEntries,
        Map.mergeWithKey shared (const Map.empty) (const Map.empty) leftEntries rightEntries
          `Map.union` leftConflicts
          `Map.union` rightConflicts
      )
  where
    shared name leftEntity rightEntity =
      let entities = candidates leftConflicts name leftEntity `Set.union` candidates rightConflicts name rightEntity
       in if Set.size entities > 1 then Just entities else Nothing
    candidates conflicts name entity = Map.findWithDefault (Set.singleton entity) name conflicts

-- | 'Map.union', with the names that the two maps give different entities.
-- The function adds these names to the front of the list, in ascending
-- order. Most names that the two maps share have the same entity, for
-- example a name that two imports both reexport.
unionDifferent :: Map.Map Text Entity -> Map.Map Text Entity -> [(Text, Set Entity)] -> (# Map.Map Text Entity, [(Text, Set Entity)] #)
unionDifferent left right different =
  case (left, right) of
    (_, Tip) -> (# left, different #)
    (Tip, _) -> (# right, different #)
    (_, Bin 1 name entity _ _) ->
      case Map.lookup name left of
        Nothing -> let !entries = Map.insert name entity left in (# entries, different #)
        Just other -> (# left, addDifferent name other entity different #)
    (Bin 1 name entity _ _, _) ->
      case Map.lookup name right of
        Just other
          | other == entity -> (# right, different #)
          | otherwise -> let !entries = Map.insert name entity right in (# entries, addDifferent name entity other different #)
        Nothing -> let !entries = Map.insert name entity right in (# entries, different #)
    (Bin _ name entity lower upper, _) ->
      case Map.splitLookup name right of
        (rightLower, other, rightUpper) ->
          case unionDifferent upper rightUpper different of
            (# upper', afterUpper #) ->
              case unionDifferent lower rightLower (maybe afterUpper (\found -> addDifferent name entity found afterUpper) other) of
                (# lower', different' #)
                  -- The right map gives no new name. Thus, the left map is
                  -- the union, and there is no new map.
                  | Map.size lower' == Map.size lower,
                    Map.size upper' == Map.size upper ->
                      (# left, different' #)
                  | otherwise -> let !entries = link name entity lower' upper' in (# entries, different' #)
  where
    addDifferent name entity other rest
      | entity == other = rest
      | otherwise = (name, Set.fromList [entity, other]) : rest

-- | Merge two scopes. The function gives the entries and the conflicts of
-- the terms and of the types.
mergeScopes ::
  (Map.Map Text Entity -> Map.Map Text (Set Entity) -> Map.Map Text Entity -> Map.Map Text (Set Entity) -> (Map.Map Text Entity, Map.Map Text (Set Entity))) ->
  Scope ->
  Scope ->
  Scope
mergeScopes merged left right =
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
      scopeRecordFields = Map.unionWith appendNew (scopeRecordFields left) (scopeRecordFields right),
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
    (terms, termConflicts) = merged (scopeTerms left) (scopeTermConflicts left) (scopeTerms right) (scopeTermConflicts right)
    (types, typeConflicts) = merged (scopeTypes left) (scopeTypeConflicts left) (scopeTypes right) (scopeTypeConflicts right)

-- | The names of the first list, and then the names that only the second
-- list has.
appendNew :: [Text] -> [Text] -> [Text]
appendNew left right
  | left == right = List.nub left
  | otherwise = List.nub (left <> right)

-- | The constructors of the types of two scopes. The arguments are the
-- types and the constructors of the left scope and of the right scope.
--
-- Two scopes can have constructors for the same data family, for example
-- from two modules that each declare a data instance. A module that
-- declares a data instance of an imported family has constructors for the
-- family but no type entry for it. If the two type entries are different
-- types, the left scope shadows the right scope. Otherwise, keep the
-- constructors of both scopes.
unionConstructors :: Map.Map Text Entity -> Map.Map Text [Text] -> Map.Map Text Entity -> Map.Map Text [Text] -> Map.Map Text [Text]
unionConstructors leftTypes left rightTypes =
  Map.unionWithKey sameTypeConstructors left
  where
    sameTypeConstructors name leftConstructors rightConstructors
      | leftConstructors == rightConstructors = leftConstructors
      | otherwise =
          case (Map.lookup name leftTypes, Map.lookup name rightTypes) of
            (Just leftType, Just rightType)
              | leftType /= rightType -> leftConstructors
            _ -> List.nub (leftConstructors <> rightConstructors)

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
          scopeTermConflicts = Map.delete key (scopeTermConflicts current)
        }

-- | Add the occurrence name of each top-level binder with a unique name
-- from a splice. GHC finds a top-level binder from @newName@ by its
-- occurrence name, and an export item can name it so. The quasi-quoter
-- @matrix@ of cobot declares the type @BLOSUM62@ with @newName@, and
-- @Bio.Chain.Alignment.Scoring@ exports @BLOSUM62 (..)@. A binder of the
-- occurrence name itself hides the unique binder. If two unique binders
-- have the same occurrence name, the occurrence name stays unbound.
withUniqueOccurrences :: Scope -> Scope
withUniqueOccurrences scope
  -- Almost no module has a unique binder at the top level.
  | Map.null termKeys && Map.null typeKeys = scope
  | otherwise =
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
    occurrenceKeys entries =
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

-- | Whether the last character of a text is an ASCII digit. In UTF-8, the
-- last byte of a different character is not the byte of a digit.
endsInDigit :: Text -> Bool
endsInDigit (Text array offset size) = size > 0 && last' >= 0x30 && last' <= 0x39
  where
    last' = A.unsafeIndex array (offset + size - 1)

insertType :: Text -> Entity -> Scope -> Scope
insertType name resolved scope =
  scope
    { scopeTypes = Map.insert name resolved (scopeTypes scope),
      scopeTypeConflicts = Map.delete name (scopeTypeConflicts scope)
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
lookupTerm !name !scope =
  case Map.lookup name (scopeTerms scope) of
    Nothing -> NotFound "unbound"
    Just entity -> unambiguous name (scopeTermConflicts scope) entity

-- | The entity that a use of a type name names.
lookupType :: Text -> Scope -> Resolution
lookupType !name !scope =
  case Map.lookup name (scopeTypes scope) of
    Nothing -> NotFound "unbound"
    Just entity -> unambiguous name (scopeTypeConflicts scope) entity

-- | The resolution of a use of a name that has an entity in a scope. The
-- map has the conflicts of the scope.
unambiguous :: Text -> Map.Map Text (Set Entity) -> Entity -> Resolution
unambiguous name conflicts entity
  | Map.null conflicts = Found entity
  | Just candidates <- Map.lookup name conflicts,
    Set.size candidates > 1 =
      NotFound ("ambiguous: it can name " <> List.intercalate " or " (map renderCandidate (Set.toList candidates)))
  | otherwise = Found entity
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
