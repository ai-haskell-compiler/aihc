{-# LANGUAGE OverloadedStrings #-}

-- | The scopes of one module: its own names, its imports, and its top
-- level.
module Aihc.Resolve.Scope.ModuleScopes
  ( moduleScope,
    moduleScopeWithTopLevel,
    moduleGroupScopes,
    ModuleScopes (..),
    ImportScope (..),
    moduleScopes,
    moduleImportMatches,
  )
where

import Aihc.Parser.Syntax (ExportSpec (..), Extension (..), ImportDecl (..), Module (..), Name (..), moduleExports)
import Aihc.Resolve.Scope.Builtins (Builtins (..), withSyntaxScopes)
import Aihc.Resolve.Scope.DeclExports (topLevelScope, topLevelScopeAmong)
import Aihc.Resolve.Scope.Import (filterImportSpec, importQualifier, isQualifiedImport, moduleImportsImplicitPrelude)
import Aihc.Resolve.Scope.Member (isTypeDataEntity)
import Aihc.Resolve.Scope.ModuleExports
  ( ImportMatch (..),
    ModuleExports (..),
    importMatches,
    importMatchesScope,
    lookupImportedModule,
    moduleKey,
  )
import Aihc.Resolve.Scope.Names (Scope (..), combineScope, emptyScope, hasSelectorName, insertQualifiedModule)
import Aihc.Resolve.Types
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)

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
