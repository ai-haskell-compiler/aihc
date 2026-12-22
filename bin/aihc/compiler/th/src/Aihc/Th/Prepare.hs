{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Prepare the splices of a module for its splice module, and resolve a
-- unit that has quotes.
--
-- The command line and the playground helper use the same steps:
--
-- 1. Bind the name quotes of the splice bodies to the names in the scope
--    of the module.
-- 2. Resolve the splice bodies in the scope of the module, and change
--    their quotes into calls of the quote library.
-- 3. Keep only the imports that the splice bodies need.
module Aihc.Th.Prepare
  ( PreparedSplices (..),
    prepareSplices,
    resolveUnitQuotes,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Syntax (Decl (..), Expr, ImportDecl (..), Module (..), Name (..), SourceSpan, UnqualifiedName (..), moduleName)
import Aihc.Resolve
  ( Builtins,
    ModuleExports,
    ModuleUnit (..),
    Package (..),
    PreparedUnit,
    ResolveFailure,
    ResolvedModule (..),
    ResolvedUnit,
    mapPreparedModules,
    moduleTopLevelName,
    preparedModules,
    resolvePreparedUnit,
    resolveSpliceBodies,
    resolvedModules,
    spliceBodyImports,
    spliceBodyUses,
    ownPackageImport,
  )
import Aihc.Resolve.Types (GlobalName (..), PackageId (..), ResolutionNamespace, decodeExactText, exactNameText)
import Aihc.Th.Quote (bindSpliceNameQuotes, desugarModuleQuotes, desugarSpliceBody, localBinderNames, quoteAlias, renameQuotedPackage, resolvedModuleHasQuote)
import Aihc.Th.Splices (Splice (..), expressionHasSplice, moduleSpliceSpans, moduleSplices, quasiQuoteSplices)
import Aihc.Th.Walk (gmapT)
import Data.Data (Data)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Text (Text)
import Data.Typeable (eqT, (:~:) (Refl))

-- | The splices of a module, ready for its splice module.
data PreparedSplices = PreparedSplices
  { -- | The module with the name quotes of its splice bodies bound. The
    -- splices of this module are in the order of the other fields.
    preparedModule :: !Module,
    -- | Each splice, with its quotes changed into calls of the quote
    -- library.
    preparedSplices :: ![Splice],
    -- | The source span of each splice.
    preparedSpans :: ![Maybe SourceSpan],
    -- | The imports of the module that the splice bodies need.
    preparedImports :: ![ImportDecl],
    -- | The top-level entities that the splice bodies use, also in their
    -- quotes. The warnings of the expanded module count them as used.
    preparedUses :: !(Set GlobalName)
  }

-- | Prepare the splices of a module unit. The arguments are the scope of
-- the unit and the imports that the splice module can have.
--
-- A name quote in a splice body gets its package and its module from the
-- scope of the module. A name of the package of the module keeps the
-- package id of the module, as in GHC. The names of the copies of the
-- modules of the package and the facts that @reify@ gives in the splice
-- have the same id. A splice can keep a name in the code that it makes,
-- as @deriveLift@ does. Thus, the id must not be the id of a splice
-- package.
prepareSplices :: Builtins -> ModuleExports -> ModuleUnit -> [ImportDecl] -> PreparedSplices
prepareSplices builtinScope exports unit imports =
  PreparedSplices
    { preparedModule = bound,
      preparedSplices = desugared,
      preparedSpans = moduleSpliceSpans bound,
      -- The splice module gets only the imports that the splice bodies
      -- need. Thus, the splice package does not compile a package that only
      -- the other code of the module uses.
      --
      -- A splice in a splice body, as @$(f $(g))@, runs when the splice
      -- package compiles the splice module. Thus, it sees the scope of the
      -- splice module, not the scope of the module. In GHC, it sees the
      -- scope of the module: @reifyInstances@ gives the instances of all
      -- the imports. The names of the bodies cannot tell which instances it
      -- needs. Thus, the splice module then also gets each import of a
      -- module of the own package. In @mkPersistWith sqlSettings
      -- $(discoverEntities) [...]@ of @persistent@, the entities of the
      -- other modules of the package are such instances. An import of a
      -- different package stays out, because the splice package must not
      -- compile a package that the splices do not use.
      preparedImports =
        if any (expressionHasSplice . spliceBody) desugared
          then filter (\importDecl -> importDecl `elem` bodyImports || ownPackageImport exports boundUnit importDecl) imports
          else bodyImports,
      -- The bodies before the name quotes are bound. A bound name quote is
      -- an expression that makes a name, and it does not use the entity.
      preparedUses = spliceBodyUses builtinScope exports unit (map (quasiQuoteSplices . spliceBody) (moduleSplices original))
    }
  where
    original = moduleUnitAst unit
    -- A quasi-quote in a splice body becomes a splice in the splice module,
    -- and that splice uses the quasi-quoter. Name resolution does not
    -- resolve the quasi-quoter of a quasi-quote, thus the search for the
    -- imports gets the splice form.
    bodyImports = spliceBodyImports builtinScope exports boundUnit (map (quasiQuoteSplices . spliceBody) desugared) imports
    localNames = localBinderNames original
    bound = bindSpliceNameQuotes localNames (moduleTopLevelName builtinScope exports unit) original
    boundUnit = unit {moduleUnitAst = bound}
    splices = moduleSplices bound
    -- A quote in a splice body names what it names at the splice: the
    -- compiler resolves the bodies in the scope of the module, and changes
    -- their quotes before the splice module gets them.
    resolvedBodies = resolveSpliceBodies builtinScope exports boundUnit (map spliceBody splices)
    desugared =
      zipWith3
        (\splice below resolved -> withBody splice (desugarSpliceBody localNames (if below then Just ownName else Nothing) (spliceBody splice) resolved))
        splices
        (belowDeclarationSplice bound)
        resolvedBodies
    -- A name that a declaration splice above declares is a top-level name
    -- of the module.
    ownName :: ResolutionNamespace -> Text -> GlobalName
    ownName namespace text =
      GlobalName
        { globalNameText = text,
          globalNamePackage = packageId (moduleUnitPackage unit),
          globalNameModule = fromMaybe "Main" (moduleName original),
          globalNameNamespace = namespace
        }

-- | For each splice of 'moduleSplices', whether a top-level declaration
-- splice is above the top-level declaration of the splice.
belowDeclarationSplice :: Module -> [Bool]
belowDeclarationSplice modu =
  concat
    [ replicate (length (moduleSplices modu {moduleDecls = [decl]})) below
    | (below, decl) <- zip (scanl (||) False (map isDeclarationSplice decls)) decls
    ]
  where
    decls = moduleDecls modu
    isDeclarationSplice decl =
      case decl of
        DeclSourceSpan _ inner -> isDeclarationSplice inner
        DeclSplice _ -> True
        _ -> False

spliceBody :: Splice -> Expr
spliceBody splice =
  case splice of
    ExpressionSplice body -> body
    DeclarationSplice body -> body
    TypeSplice body -> body
    PatternSplice body -> body

withBody :: Splice -> Expr -> Splice
withBody splice body =
  case splice of
    ExpressionSplice _ -> ExpressionSplice body
    DeclarationSplice _ -> DeclarationSplice body
    TypeSplice _ -> TypeSplice body
    PatternSplice _ -> PatternSplice body

-- | Resolve a unit, and change the expression quotes of its modules. A
-- quote needs the result of name resolution, and its new expression has
-- names that are not resolved. Thus, a unit with a quote resolves two
-- times. The second time starts from the parsed modules, with the new
-- expressions in the positions of the quotes.
--
-- A splice package has copies of the modules of a different package. The
-- optional pair has the package id of the splice package and the package
-- id of that original package. A name of the copies in a quote then gets
-- the id of the original package, as the splices of the original package
-- see it.
--
-- Both changes keep the top-level declarations and the export lists of the
-- modules, thus the exports of the prepared unit stay correct.
resolveUnitQuotes :: Maybe (Text, Text) -> Builtins -> PreparedUnit -> Either ResolveFailure ResolvedUnit
resolveUnitQuotes quotePackage builtinScope parsed =
  case resolvePreparedUnit builtinScope prepared of
    Right resolvedUnit
      | or [hasQuoteImports (moduleUnitAst unit) && resolvedModuleHasQuote (resolvedModuleSyntax modu) | (unit, modu) <- resolvedPairs] ->
          -- The modules of a unit have different keys, thus the key finds
          -- the resolved syntax of each module.
          let desugared = Map.fromList [(unitKey unit, modu) | (unit, modu) <- resolvedPairs]
              desugar unit =
                case Map.lookup (unitKey unit) desugared of
                  Just modu -> unit {moduleUnitAst = renamed (desugarModuleQuotes (moduleUnitAst unit) (resolvedModuleSyntax modu))}
                  Nothing -> unit
           in resolvePreparedUnit builtinScope (mapPreparedModules desugar prepared)
      where
        resolvedPairs = zip modules (resolvedModules resolvedUnit)
    result -> result
  where
    renamed = maybe id (uncurry renameQuotedPackage) quotePackage
    -- A splice result can name an entity of the original package, because
    -- the quotes give that id. In the splice package, the entity is in a
    -- copy, which has the id of the splice package.
    prepared =
      case quotePackage of
        Nothing -> parsed
        Just (own, original) -> mapPreparedModules (\unit -> unit {moduleUnitAst = renameExactPackage original own (moduleUnitAst unit)}) parsed
    modules = preparedModules prepared
    unitKey unit = (moduleUnitPackage unit, moduleName (moduleUnitAst unit))
    -- Only a module that got 'quoteImports' has the import with the
    -- alias of the quote library. Many modules import "Data.Maybe" or
    -- "GHC.Base" for other reasons, and the search for a quote examines
    -- the full syntax tree. The search uses the resolved form of the
    -- module, because its walk is much faster than the generic walk of the
    -- parsed form.
    hasQuoteImports modu = any ((== Just quoteAlias) . importDeclAs) (moduleImports modu)

-- | Change the package of each name that a Template Haskell splice binds
-- to a definition (see 'exactNameText'), from the first package id to the
-- second package id.
renameExactPackage :: (Data syntax) => Text -> Text -> syntax -> syntax
renameExactPackage from to = go
  where
    go :: forall value. (Data value) => value -> value
    go value =
      case eqT @value @Name of
        Just Refl -> value {nameText = renamedText (nameText value)}
        Nothing ->
          case eqT @value @UnqualifiedName of
            Just Refl -> value {unqualifiedNameText = renamedText (unqualifiedNameText value)}
            Nothing -> gmapT go value
    renamedText text =
      case decodeExactText text of
        Just global
          | globalNamePackage global == PackageId from -> exactNameText global {globalNamePackage = PackageId to}
        _ -> text
