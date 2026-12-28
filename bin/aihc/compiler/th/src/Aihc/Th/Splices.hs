{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The splices of a module: the splices in expressions, the splices in
-- types, and the splices in the position of a declaration.
--
-- The compiler runs a splice before name resolution of the module that has
-- it. This module finds the splices, makes the source text of the module
-- that runs them, and puts their results into the module.
--
-- The splice module is a separate Haskell module. It has the imports of
-- the original module, because the body of a splice can only use imported
-- names. For each splice, it has one closure that applies
-- @Aihc.TH.Splice.runExpressionSplice@,
-- @Aihc.TH.Splice.runTypeSplice@, or
-- @Aihc.TH.Splice.runDeclarationsSplice@ to the body.
--
-- The compiler runs the splices one at a time, in source order. Each top-level
-- declaration splice ends a declaration group. A splice can get the facts of
-- the declaration groups above it with @reify@. A top-level declaration
-- splice also gets the facts of the declarations directly above it.
module Aihc.Th.Splices
  ( SpliceRequest (..),
    PackageFile (..),
    Splice (..),
    SpliceResult (..),
    moduleSplices,
    expressionHasSplice,
    quasiQuoteSplices,
    moduleHasTypedSplice,
    moduleSpliceSpans,
    replaceModuleSplices,
    expandSplices,
    FactsAnswer,
    LocalFacts,
    LocalFixity,
    NameLookup,
    ScopedName (..),
    firstSpliceLocals,
    spliceNameLookup,
    RunSplice,
    spliceModuleName,
    splicePackageName,
    splicePackageVersion,
    splicePackageId,
    spliceResultsPath,
    spliceDocsPath,
    spliceForeignPath,
    spliceClosureName,
    spliceModuleText,
  )
where

import Aihc.Doc.Table (ModuleDocs)
import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve (ModuleSource, OperatorFixity, SourceLocation (..), spanLocation)
import Aihc.Resolve.Types (GlobalName, PackageId, ResolutionNamespace (..), knownSourceSpan)
import Aihc.Tc.Interface (TcInterface)
import Aihc.Th.Quote (quoteAlias, quoteImports)
import Aihc.Th.Walk (gmapM, gmapQ)
import Aihc.Th.Wire (Tree)
import Control.Applicative ((<|>))
import Control.Monad (foldM)
import Control.Monad.Trans.State.Strict (State, evalState, execState, get, modify', put, runState, state)
import Data.Char (isAlphaNum, toLower)
import Data.Data (Data)
import Data.Functor.Identity (runIdentity)
import Data.Map.Strict (Map)
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Monoid (Any (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (eqT, (:~:) (Refl))
import Prettyprinter (LayoutOptions (..), PageWidth (..), hardline, indent, layoutPretty, pretty, vsep)
import Prettyprinter.Render.Text (renderStrict)
import System.FilePath (takeDirectory, (</>))

-- | What the compiler needs to run the splices of one module.
data SpliceRequest = SpliceRequest
  { -- | The name of the package that has the module.
    spliceRequestPackage :: !Text,
    -- | The package id of the names of the package, as @name-version@.
    spliceRequestPackageId :: !Text,
    spliceRequestModule :: !Text,
    -- | The store without the directory of a target.
    spliceRequestStoreRoot :: !FilePath,
    -- | A directory for the files of this module.
    spliceRequestBuildRoot :: !FilePath,
    -- | A directory for the files of the splice package. All the modules
    -- of the package with splices use the same directory. Thus, the build
    -- of the splice package compiles a copied module again only when the
    -- copy changes.
    spliceRequestPackageBuildRoot :: !FilePath,
    -- | The directory of the Cabal file of the package. A splice can read
    -- the files in it, and a relative path in a splice starts at it, as
    -- with GHC.
    spliceRequestPackageRoot :: !FilePath,
    -- | The name and the version of each package that the module can
    -- import, apart from its own package.
    spliceRequestDependencies :: ![(Text, [Int])],
    -- | The version and the flags of each package below the module in the
    -- plan of its build, as plan constraints. The builds of the splices
    -- use the same packages as the build of the module.
    spliceRequestPlanConstraints :: ![String],
    -- | The name, the version, and the cabal file revision of each Hackage
    -- release below the module in the plan of its build. The builds of the
    -- splices take these releases with no version list, so they need no
    -- network when the build of the module needs none.
    spliceRequestPlanPins :: ![(Text, [Int], Int)],
    -- | The name and the directory of each local package below the module
    -- in the plan of its build. The builds of the splices take these
    -- packages from their directories, because Hackage does not have them.
    spliceRequestPlanLocals :: ![(Text, FilePath)],
    -- | The default extensions and the default language of the component.
    spliceRequestExtensions :: ![String],
    spliceRequestLanguage :: !(Maybe String),
    spliceRequestPragmas :: ![ExtensionSetting],
    -- | Each extension that is on in the module: the extensions of the
    -- language, the default extensions, and the pragmas, together. A
    -- splice gets them with @extsEnabled@ and @isExtEnabled@.
    spliceRequestEnabledExtensions :: ![Extension],
    -- | The imports of the module. An import of a module of its own
    -- package is only in the list when that module is in
    -- 'spliceRequestOwnModules'.
    spliceRequestImports :: ![ImportDecl],
    -- | The name and the package id of each module that the source of the
    -- module imports, in the order of the imports, with the implicit
    -- import of the Prelude. The reply to @reifyModule@ has these modules.
    spliceRequestModuleImports :: ![(Text, Text)],
    -- | Each source file of the package, by its path.
    spliceRequestPackageFiles :: !(Map FilePath PackageFile),
    -- | The name and the source file of each module of the package that the
    -- module imports, directly or through a different module of the
    -- package. The splice package compiles these modules again.
    spliceRequestOwnModules :: ![(Text, FilePath)],
    -- | The file with the splice results of each module of
    -- 'spliceRequestOwnModules' that has splices. The build of the package
    -- writes this file when it runs the splices of that module. The splice
    -- package then uses these results again for its copy of the module.
    -- Thus, it does not make a splice package of its own for the copy.
    spliceRequestOwnResults :: ![(Text, FilePath)],
    -- | The modules of its own package that the module imports, and that
    -- the splice package cannot have: modules of the same dependency cycle.
    -- The splice module does not import them.
    spliceRequestUnavailableImports :: ![Text],
    -- | Each splice, in the order of 'moduleSplices'.
    spliceRequestSplices :: ![Splice],
    -- | The path of the source file of the module, relative to the root
    -- directory of the package, as GHC gives it to @location@.
    spliceRequestSourceFile :: !FilePath,
    -- | The source span of each splice, in the order of 'moduleSplices'.
    spliceRequestSpans :: ![Maybe SourceSpan],
    -- | The source of the spans of the module.
    spliceRequestSource :: !ModuleSource,
    -- | The user trusts the package, so its splices run as native code with
    -- no sandbox (@--unsafe-disable-th-sandbox@).
    spliceRequestNative :: !Bool,
    -- | The store packages that the build of the module finished but did
    -- not publish yet, by the name of their store entry. The build of the
    -- splice package uses them, and does not compile them again.
    spliceRequestStagedPackages :: !(Map FilePath FilePath),
    -- | Run an action one time in the build of the module for each key,
    -- and give its result. A later call with the same key gives the
    -- result of the first call, and does not run its action. The splices
    -- of the modules of a package build their native image with it.
    spliceRequestOnce :: !(FilePath -> IO FilePath -> IO FilePath),
    -- | The documentation table of a module, from the id of its package
    -- and its name, for @getDoc@. The result is 'Nothing' for a module
    -- that the build of the request cannot see.
    spliceRequestDocs :: !(PackageId -> Text -> IO (Maybe ModuleDocs)),
    -- | Keep the absolute path of a file that a splice of the module gave
    -- to @addDependentFile@. A change of the file runs the splices again.
    spliceRequestAddDependentFile :: !(FilePath -> IO ())
  }

-- | The settings of the component of a source file of a package.
data PackageFile = PackageFile
  { -- | The path of the source file relative to the root of the package.
    -- For the output of a preprocessor, this is the path of its input.
    packageFileName :: !FilePath,
    packageFileExtensions :: ![String],
    packageFileCppOptions :: ![String],
    packageFileIncludeDirs :: ![FilePath],
    -- | The name and the version of each package that the file can import,
    -- apart from its own package.
    packageFileDependencies :: ![(Text, [Int])],
    -- | The choice of the component options about assertions:
    -- @'Just' 'True'@ for @-fignore-asserts@, @'Just' 'False'@ for
    -- @-fno-ignore-asserts@, and 'Nothing' when the options do not choose.
    packageFileIgnoreAsserts :: !(Maybe Bool),
    -- | The choice of the component options about strict fields:
    -- @'Just' 'True'@ for @-funbox-strict-fields@, @'Just' 'False'@ for
    -- @-fno-unbox-strict-fields@, and 'Nothing' when the options do not
    -- choose.
    packageFileUnboxStrictFields :: !(Maybe Bool)
  }
  deriving (Eq, Show)

-- | A splice of a module, with its body.
data Splice
  = -- | A splice in an expression. Its body gives one expression.
    ExpressionSplice Expr
  | -- | A splice in a type. Its body gives one type.
    TypeSplice Expr
  | -- | A splice in a pattern. Its body gives one pattern.
    PatternSplice Expr
  | -- | A splice in the position of a declaration. Its body gives a list
    -- of declarations.
    DeclarationSplice Expr
  deriving (Eq, Show)

-- | What the compiler puts in the position of a splice.
data SpliceResult
  = ExpressionResult Expr
  | TypeResult Type
  | PatternResult Pattern
  | DeclarationResult [Decl]
  | -- | The result of a splice that added declarations to the top level
    -- of the module with @addTopDecls@: these declarations, then the
    -- result. 'expandSplices' puts the declarations into the module.
    AddedTopDecls [Decl] SpliceResult
  deriving (Eq, Show)

-- | Each splice of a module, in source order. A splice in the body of a
-- splice or in a quote is not in the result: the compiler does not run it
-- for this module.
--
-- A quasi-quote is also a splice. The body of the splice of @[q|text|]@
-- applies a field of the quasi-quoter @q@ to the text: 'quasiQuoteBody'.
moduleSplices :: Module -> [Splice]
moduleSplices modu = reverse (execState (traverseSplices expression typeSplice patternSplice declaration modu) [])
  where
    expression _ body = do
      modify' (ExpressionSplice body :)
      pure (ETHSplice body)
    typeSplice body = do
      modify' (TypeSplice body :)
      pure (TSplice body)
    patternSplice body = do
      modify' (PatternSplice body :)
      pure (PSplice body)
    declaration decl body = do
      modify' (DeclarationSplice body :)
      pure [decl]

-- | Whether an expression has a splice that 'moduleSplices' would find in
-- it. A splice in a quote does not count, because it is part of the quote.
-- A quasi-quote is a splice.
expressionHasSplice :: Expr -> Bool
expressionHasSplice body = getAny (execState (traverseSplicesAt expression typeSplice patternSplice declaration body) (Any False))
  where
    expression _ _ inner = found (ETHSplice inner)
    typeSplice _ inner = found (TSplice inner)
    patternSplice _ inner = found (PSplice inner)
    declaration _ decl _ = found [decl]
    found :: a -> State Any a
    found value = value <$ put (Any True)

-- | Change each quasi-quote in an expression into its splice: the
-- splice that 'moduleSplices' gives for it. The function also changes the
-- quasi-quotes in the bodies of the splices. Name resolution does not
-- resolve the quasi-quoter of a quasi-quote. In the splice form, the
-- quasi-quoter is a variable, and name resolution finds its import.
-- A declaration splice does not change.
quasiQuoteSplices :: Expr -> Expr
quasiQuoteSplices = runIdentity . traverseSplicesAt expression typeSplice patternSplice declaration
  where
    expression _ typed body =
      pure $ case typed of
        Just original -> ETHTypedSplice (quasiQuoteSplices original)
        Nothing -> ETHSplice (quasiQuoteSplices body)
    typeSplice _ body = pure (TSplice (quasiQuoteSplices body))
    patternSplice _ body = pure (PSplice (quasiQuoteSplices body))
    declaration _ decl _ = pure [decl]

-- | Put one result in the position of each splice, in the order of
-- 'moduleSplices'. An expression gets parentheses, because it takes the
-- position of an atom. The result of a typed splice also keeps the type of
-- its body: 'typedSpliceResult'. A type also gets parentheses. The declarations of a declaration splice take its
-- position in the list of declarations. A splice with no result of its
-- kind stays. The declarations of 'AddedTopDecls' do not go into the
-- module: 'expandSplices' adds them.
replaceModuleSplices :: [SpliceResult] -> Module -> Module
replaceModuleSplices results modu = evalState (traverseSplices expression typeSplice patternSplice declaration modu) results
  where
    expression typed body =
      state $ \case
        AddedTopDecls _ inner : rest -> runState (expression typed body) (inner : rest)
        ExpressionResult result : rest -> (EParen (maybe result (\original -> typedSpliceResult modu original result) typed), rest)
        _ : rest -> (unchanged typed body, rest)
        [] -> (unchanged typed body, [])
    unchanged typed body = maybe (ETHSplice body) ETHTypedSplice typed
    typeSplice body =
      state $ \case
        AddedTopDecls _ inner : rest -> runState (typeSplice body) (inner : rest)
        TypeResult result : rest -> (TParen result, rest)
        _ : rest -> (TSplice body, rest)
        [] -> (TSplice body, [])
    patternSplice body =
      state $ \case
        AddedTopDecls _ inner : rest -> runState (patternSplice body) (inner : rest)
        PatternResult result : rest -> (PParen result, rest)
        _ : rest -> (PSplice body, rest)
        [] -> (PSplice body, [])
    declaration decl body =
      state $ \case
        AddedTopDecls _ inner : rest -> runState (declaration decl body) (inner : rest)
        DeclarationResult decls : rest -> (decls, rest)
        _ : rest -> ([decl], rest)
        [] -> ([decl], [])

-- | Put the result of the first splice of 'moduleSplices' in its position.
-- The other splices stay.
replaceFirstSplice :: SpliceResult -> Module -> Module
replaceFirstSplice result = replaceModuleSplices [result]

-- | The position of the first top-level declaration that has a splice, and
-- whether that declaration is a declaration splice itself.
firstSplicePosition :: Module -> Maybe (Int, Bool)
firstSplicePosition modu =
  case [(index, isDeclarationSplice decl) | (index, decl) <- zip [0 ..] (moduleDecls modu), not (null (moduleSplices modu {moduleDecls = [decl]}))] of
    first : _ -> Just first
    [] -> Nothing
  where
    isDeclarationSplice decl =
      case decl of
        DeclSourceSpan _ inner -> isDeclarationSplice inner
        DeclSplice _ -> True
        _ -> False

-- | Replace the splices of a module one at a time, in source order, with
-- the results of the function. The first argument is the number of
-- splices that the function can run. The function gets the position of
-- the splice in 'moduleSplices', the declarations above the splice that
-- the splice can get the facts of, the positions in these declarations
-- where a declaration group starts, and the module with the results of
-- the splices above the splice.
--
-- A top-level declaration splice ends a declaration group. A splice gets
-- the declarations of the groups above it. A top-level declaration
-- splice gets all the declarations above it.
--
-- The result is the expanded module and the positions in its
-- declarations where a declaration group starts. A group starts at the
-- first result of each top-level declaration splice. Name resolution
-- uses these positions, because a declaration does not see the
-- declarations of the groups below it.
--
-- The declarations that a splice adds with @addTopDecls@ go above the
-- top-level declaration that has the splice. Thus, they are in the
-- declaration group of the splice, as in GHC, and the result of the
-- splice can refer to them. If the splice is in an equation of a function,
-- the declarations go above the first equation of the function. Thus, the
-- equations of the function stay together.
expandSplices :: (Monad m) => Int -> (Int -> [Decl] -> [Int] -> Module -> m SpliceResult) -> Module -> m (Module, [Int])
expandSplices count runAt = go 0 0 []
  where
    go index boundary starts modu
      | index >= count = pure (modu, reverse starts)
      | otherwise =
          case firstSplicePosition modu of
            Nothing -> pure (modu, reverse starts)
            Just (position, isDeclaration) -> do
              let end = if isDeclaration then position else boundary
                  prefix = take end (moduleDecls modu)
              result <- runAt index prefix (filter (< end) (reverse starts)) modu
              let added = addedTopDecls result
                  (boundary', starts')
                    | isDeclaration = (position + length added + resultLength result, position : starts)
                    | otherwise = (boundary, starts)
                  replaced = replaceFirstSplice result modu
                  (above, below) = splitAt (firstEquation position (moduleDecls modu)) (moduleDecls replaced)
              go (index + 1) boundary' starts' replaced {moduleDecls = above <> added <> below}
    -- The position of the first equation of the function that has an
    -- equation at a position. For a different declaration, the result is
    -- the position.
    firstEquation position decls =
      case functionName (decls !! position) of
        Just name -> position - length (takeWhile ((== Just name) . functionName) (reverse (take position decls)))
        _ -> position
    functionName decl =
      case decl of
        DeclSourceSpan _ inner -> functionName inner
        DeclValue (FunctionBind name _) -> Just (unqualifiedNameText name)
        _ -> Nothing
    addedTopDecls result =
      case result of
        AddedTopDecls decls inner -> decls <> addedTopDecls inner
        _ -> []
    resultLength result =
      case result of
        AddedTopDecls _ inner -> resultLength inner
        DeclarationResult decls -> length decls
        ExpressionResult _ -> 0
        TypeResult _ -> 0
        PatternResult _ -> 0

-- | How the compiler answers a question about a name from the type facts
-- of the module that declares it, such as @reify@ or @reifyRoles@.
type FactsAnswer = TcInterface -> GlobalName -> Either Text Tree

-- | The facts that the compiler gives for a question about a name of the
-- module of a splice, or of a module of its own package. 'Nothing' sends
-- the question to the facts of the store.
type LocalFacts = FactsAnswer -> GlobalName -> IO (Maybe (Either Text Tree))

-- | The top-level entity of a name in the scope of a splice, in a
-- namespace. The name has no package, as a name from @mkName@.
type NameLookup = ResolutionNamespace -> Name -> Maybe ScopedName

-- | A name in the scope of a splice: a local variable around the splice,
-- or a top-level entity.
data ScopedName
  = -- | A variable that a pattern or a local declaration around the splice
    -- binds. A name from @mkName@ with its text refers to it.
    ScopedLocal
  | -- | A top-level entity, bound to its package and its module.
    ScopedGlobal GlobalName
  deriving (Eq, Show)

-- | The fixity that a declaration gives to a name of a module that the
-- module of a splice can see. The inner 'Nothing' is a name with no fixity
-- declaration. The outer 'Nothing' sends the question to the facts of the
-- store.
type LocalFixity = GlobalName -> IO (Maybe (Maybe OperatorFixity))

-- | Run one splice of a request: its position in 'spliceRequestSplices',
-- with the scope, the local facts, and the local fixities for that splice.
type RunSplice = Int -> NameLookup -> LocalFacts -> LocalFixity -> IO SpliceResult

-- | Visit each splice that 'moduleSplices' gives, and replace it. The
-- function for an expression splice gets the body of the splice, as
-- 'typedSpliceBody' gives it for a typed splice. For a typed splice
-- @$$e@, it also gets @e@. The function for a type splice or a pattern splice gets the body of the
-- splice. The function for a declaration splice gets the declaration and
-- its body, and it gives the declarations that take the position of the
-- splice.
traverseSplices :: forall m. (Monad m) => (Maybe Expr -> Expr -> m Expr) -> (Expr -> m Type) -> (Expr -> m Pattern) -> (Decl -> Expr -> m [Decl]) -> Module -> m Module
traverseSplices onExpression onType onPattern onDeclaration =
  traverseSplicesAt (const onExpression) (const onType) (const onPattern) (const onDeclaration)

-- | The source span of each splice of 'moduleSplices', in the same order.
-- The span is the span of the syntax node of the splice, or of the
-- nearest node around it that has a span.
moduleSpliceSpans :: Module -> [Maybe SourceSpan]
moduleSpliceSpans modu = reverse (execState (traverseSplicesAt expression typeSplice patternSplice declaration modu) [])
  where
    expression here _ body = do
      modify' (here :)
      pure (ETHSplice body)
    typeSplice here body = do
      modify' (here :)
      pure (TSplice body)
    patternSplice here body = do
      modify' (here :)
      pure (PSplice body)
    declaration here decl _ = do
      modify' (here :)
      pure [decl]

-- | 'traverseSplices', and each function also gets the source span of the
-- splice.
traverseSplicesAt :: forall m syntax. (Monad m, Data syntax) => (Maybe SourceSpan -> Maybe Expr -> Expr -> m Expr) -> (Maybe SourceSpan -> Expr -> m Type) -> (Maybe SourceSpan -> Expr -> m Pattern) -> (Maybe SourceSpan -> Decl -> Expr -> m [Decl]) -> syntax -> m syntax
traverseSplicesAt onExpression onType onPattern onDeclaration = go Nothing
  where
    go :: forall value. (Data value) => Maybe SourceSpan -> value -> m value
    go here value =
      case eqT @value @Expr of
        Just Refl -> expression here value
        Nothing ->
          case eqT @value @Type of
            Just Refl -> typ here value
            Nothing ->
              case eqT @value @Pattern of
                Just Refl -> pattern' here value
                Nothing ->
                  case eqT @value @[Decl] of
                    Just Refl -> concat <$> mapM (declaration here) value
                    Nothing -> gmapM (go here) value
    expression :: Maybe SourceSpan -> Expr -> m Expr
    expression here expr =
      case expr of
        ESourceSpan annotation inner -> ESourceSpan annotation <$> expression (innerSpan here annotation) inner
        ETHSplice body -> onExpression here Nothing body
        ETHTypedSplice body -> onExpression here (Just body) (typedSpliceBody body)
        EQuasiQuote quoter text -> onExpression here Nothing (quasiQuoteBody QuoteExpression quoter text)
        ETHExpQuote {} -> pure expr
        ETHTypedQuote {} -> pure expr
        ETHDeclQuote {} -> pure expr
        ETHTypeQuote {} -> pure expr
        ETHPatQuote {} -> pure expr
        _ -> gmapM (go here) expr
    typ :: Maybe SourceSpan -> Type -> m Type
    typ here ty =
      case ty of
        TSourceSpan annotation inner -> TSourceSpan annotation <$> typ (innerSpan here annotation) inner
        TSplice body -> onType here body
        TQuasiQuote quoter text -> onType here (quasiQuoteBody QuoteType quoter text)
        _ -> gmapM (go here) ty
    pattern' :: Maybe SourceSpan -> Pattern -> m Pattern
    pattern' here pat =
      case pat of
        PSourceSpan annotation inner -> PSourceSpan annotation <$> pattern' (innerSpan here annotation) inner
        PSplice body -> onPattern here body
        PQuasiQuote quoter text -> onPattern here (quasiQuoteBody QuotePattern quoter text)
        _ -> gmapM (go here) pat
    declaration :: Maybe SourceSpan -> Decl -> m [Decl]
    declaration here decl =
      let here' = declarationSpan here decl
       in case declarationSpliceBody decl of
            Just body -> onDeclaration here' decl body
            Nothing -> pure <$> gmapM (go here') decl
    -- The span of the outermost span wrapper of a declaration.
    declarationSpan here decl =
      case decl of
        DeclSourceSpan annotation _ -> innerSpan here annotation
        _ -> here
    innerSpan here span' = knownSourceSpan span' <|> here
    declarationSpliceBody decl =
      case decl of
        DeclSourceSpan _ inner -> declarationSpliceBody inner
        DeclSplice body -> Just (explicitSpliceBody body)
        _ -> Nothing
    -- A declaration splice with the splice syntax, @$(e)@, has the
    -- expression splice as its expression. A declaration splice without
    -- that syntax has @e@ itself.
    explicitSpliceBody body =
      case body of
        ESourceSpan _ inner
          | ETHSplice _ <- explicitSplice inner -> explicitSpliceBody inner
          | EQuasiQuote {} <- explicitSplice inner -> explicitSpliceBody inner
        ETHSplice inner -> inner
        EQuasiQuote quoter text -> quasiQuoteBody QuoteDeclarations quoter text
        _ -> body
    explicitSplice expr =
      case expr of
        ESourceSpan _ inner -> explicitSplice inner
        _ -> expr

-- | The body of the splice of a typed splice @$$e@: @unTypeCode e@. GHC
-- gives @e@ the type @Code m t@. The splice runs the code and puts its
-- syntax tree in the position of the splice. The type checker then checks
-- the result in that position. The splice module imports
-- @Aihc.TH.Splice@, which exports 'unTypeCode'.
typedSpliceBody :: Expr -> Expr
typedSpliceBody body =
  EApp (EVar (mkName (Just "Aihc.TH.Splice") NameVarId "unTypeCode")) (EParen body)

-- | The expression in the position of a typed splice @$$e@ with the
-- result @r@: @typedSpliceResult e r@. The function has the type
-- @Code Q a -> a -> a@. Thus, the type checker gives @r@ the type of the
-- body, as GHC does. The type can come from @e@ alone, or from the position
-- of the splice. The body stays in the module, and the type checker checks
-- it in the scope of the module. The splice module has the same imports,
-- so the names of the body have the same meaning.
--
-- The function comes from the quote library, through the imports of
-- 'quoteImports'. A module that has a typed splice gets these imports. A
-- module without them gets @r@ alone. A body with a splice in it also gives
-- @r@ alone: a splice outside of a splice body must not appear.
typedSpliceResult :: Module -> Expr -> Expr -> Expr
typedSpliceResult modu body result
  | hasQuoteLibrary && not (hasSplice body) =
      EApp (EApp (EVar (mkName (Just quoteAlias) NameVarId "typedSpliceResult")) (EParen body)) (EParen result)
  | otherwise = result
  where
    hasQuoteLibrary =
      any
        (\importDecl -> importDeclModule importDecl == "GHC.Internal.TH.Syntax" && importDeclAs importDecl == Just quoteAlias)
        (moduleImports modu)
    hasSplice expr = getAny (execState (traverseSplicesAt (\_ _ inner -> found (ETHSplice inner)) (\_ inner -> found (TSplice inner)) (\_ inner -> found (PSplice inner)) (\_ decl _ -> found [decl]) expr) (Any False))
    found value = value <$ modify' (const (Any True))

-- | Whether a module has a typed splice @$$e@ outside of a quote and
-- outside of a splice body. The module needs the imports of
-- 'quoteImports' for 'typedSpliceResult'.
moduleHasTypedSplice :: Module -> Bool
moduleHasTypedSplice modu = getAny (execState (traverseSplicesAt expression typeSplice patternSplice declaration modu) (Any False))
  where
    expression _ typed body = do
      modify' (<> Any (isJust typed))
      pure (ETHSplice body)
    typeSplice _ body = pure (TSplice body)
    patternSplice _ body = pure (PSplice body)
    declaration _ decl _ = pure [decl]

-- | The field of a quasi-quoter that a quasi-quote uses. The field
-- depends on the position of the quasi-quote.
data QuoteField
  = QuoteExpression
  | QuotePattern
  | QuoteType
  | QuoteDeclarations

-- | The body of the splice of a quasi-quote: the field of the quasi-quoter,
-- applied to the quasi-quoter and to the text. The splice module imports
-- @Aihc.TH.Splice@, which exports the fields.
quasiQuoteBody :: QuoteField -> Text -> Text -> Expr
quasiQuoteBody field quoter text =
  EApp (EApp (EVar (mkName (Just "Aihc.TH.Splice") NameVarId fieldName)) (EVar quoterName)) (EString text (T.pack (show (T.unpack text))))
  where
    fieldName =
      case field of
        QuoteExpression -> "quoteExp"
        QuotePattern -> "quotePat"
        QuoteType -> "quoteType"
        QuoteDeclarations -> "quoteDec"
    -- The name of the quasi-quoter can have a module qualifier.
    quoterName =
      case T.breakOnEnd "." quoter of
        ("", name) -> mkName Nothing NameVarId name
        (qualifier, name) -> mkName (Just (T.dropEnd 1 qualifier)) NameVarId name

-- | Give each splice in the body of a splice its location in the original
-- module: 'Aihc.TH.Splice.locatedSplice'. The compiler runs such a splice
-- when it builds the splice module. Without this change, @location@ gives
-- the position in the splice module. A quasi-quote becomes the splice that
-- 'moduleSplices' gives for it. A typed splice and a splice with no source
-- span do not change.
locateNestedSplices :: SpliceRequest -> Expr -> Expr
locateNestedSplices request = runIdentity . traverseSplicesAt expression typeSplice patternSplice declaration
  where
    expression here typed body =
      pure $ case typed of
        Just original -> ETHTypedSplice original
        Nothing -> ETHSplice (located here body)
    typeSplice here body = pure (TSplice (located here body))
    patternSplice here body = pure (PSplice (located here body))
    declaration _ decl _ = pure [decl]
    located here body =
      case here >>= spanLocation (spliceRequestSource request) of
        Just (SourceLocation _ startLine startColumn endLine endColumn) ->
          foldl
            EApp
            (EVar (mkName (Just "Aihc.TH.Splice") NameVarId "locatedSplice"))
            ( [ text (T.pack (spliceRequestSourceFile request)),
                text (spliceRequestPackageId request),
                text (spliceRequestModule request)
              ]
                <> map number [startLine, startColumn, endLine, endColumn]
                <> [EParen body]
            )
        Nothing -> body
    text value = EString value (T.pack (show (T.unpack value)))
    number value = EInt (toInteger value) TInteger (T.pack (show value))

-- | The name of the splice package. All the modules of a package use one
-- splice package, so its copies of the modules of the package compile one
-- time. An engine loads the splice module of only one module, so the
-- symbols of two splice modules are not in one image.
splicePackageName :: SpliceRequest -> Text
splicePackageName request =
  "aihc-splice-" <> part (spliceRequestPackage request)
  where
    -- A package name has letters, digits, and hyphens.
    part = T.map (\char -> if isAlphaNum char then toLower char else '-')

splicePackageVersion :: Text
splicePackageVersion = "0"

-- | The package id of the names of the splice package, as
-- @name-version@. The names of the copied modules of the original package
-- have this id in the splice package.
splicePackageId :: SpliceRequest -> Text
splicePackageId request = splicePackageName request <> "-" <> splicePackageVersion

-- | The file with the results of the splices of the module of a request.
spliceResultsPath :: SpliceRequest -> FilePath
spliceResultsPath request = spliceRequestBuildRoot request </> "results.tree"

-- | The file with the documentation that the splices of a module of the
-- package of a request added with @putDoc@. The build root of a request is
-- the directory of its module in the directory of the package.
spliceDocsPath :: SpliceRequest -> Text -> FilePath
spliceDocsPath request moduleText = takeDirectory (spliceRequestBuildRoot request) </> T.unpack moduleText </> "docs.tree"

-- | The file with the foreign source files that the splices of the module
-- of a request added to the module, for example with @addForeignSource@.
-- The build has no such file for a module with no foreign source file.
spliceForeignPath :: SpliceRequest -> FilePath
spliceForeignPath request = spliceRequestBuildRoot request </> "foreign.tree"

-- | The name of the splice module. The package of the splice module is
-- different for each original module, so one name is sufficient.
spliceModuleName :: Text
spliceModuleName = "AihcSplice"

-- | The name of the closure that runs a splice, from its position in
-- 'moduleSplices'.
spliceClosureName :: Int -> Text
spliceClosureName index = "aihcSplice" <> T.pack (show index)

-- | The source text of the splice module of a request.
spliceModuleText :: SpliceRequest -> Text
spliceModuleText request =
  renderStrict (layoutPretty (LayoutOptions (AvailablePerLine 120 1)) (vsep (pretty header : zipWith closure [0 ..] (spliceRequestSplices request)) <> hardline))
  where
    header =
      Module
        { moduleSourceSpan = noSourceSpan,
          moduleHead = Just (ModuleHead noSourceSpan spliceModuleName Nothing Nothing),
          moduleLanguagePragmas = spliceRequestPragmas request,
          -- A name quote in a splice body can be a call of the quote
          -- library. The splice package always depends on
          -- @template-haskell@, so the module always has the imports of the
          -- library.
          moduleImports = spliceRequestImports request <> missingQuoteImports <> [runnerImport],
          moduleDecls = []
        }
    missingQuoteImports =
      [ quoteImport
      | quoteImport <- quoteImports,
        (importDeclModule quoteImport, importDeclAs quoteImport) `notElem` [(importDeclModule existing, importDeclAs existing) | existing <- spliceRequestImports request]
      ]
    runnerImport =
      ImportDecl
        { importDeclSourceSpan = noSourceSpan,
          importDeclLevel = Nothing,
          importDeclPackage = Nothing,
          importDeclSourcePragma = Nothing,
          importDeclSafe = False,
          importDeclQualified = True,
          importDeclQualifiedPost = False,
          importDeclModule = "Aihc.TH.Splice",
          importDeclAs = Nothing,
          importDeclSpec = Nothing
        }
    -- The closure of the last splice also runs the actions that the
    -- splices of the module added with @addModFinalizer@.
    lastIndex = length (spliceRequestSplices request) - 1
    closure index splice =
      vsep
        ( [ pretty (spliceClosureName index) <> " :: Aihc.TH.Splice.SpliceClosure",
            pretty (spliceClosureName index) <> " ="
          ]
            <> if index == lastIndex
              then
                [ indent 2 "Aihc.TH.Splice.lastSplice",
                  indent 4 ("(Aihc.TH.Splice." <> runner),
                  indent 8 (pretty (parenthesized (locateNestedSplices request body))),
                  indent 4 ")"
                ]
              else
                [ indent 2 ("Aihc.TH.Splice." <> runner),
                  indent 4 (pretty (parenthesized (locateNestedSplices request body)))
                ]
        )
      where
        (runner, body) =
          case splice of
            ExpressionSplice expr -> ("runExpressionSplice", expr)
            TypeSplice expr -> ("runTypeSplice", expr)
            PatternSplice expr -> ("runPatternSplice", expr)
            DeclarationSplice expr -> ("runDeclarationsSplice", expr)
    -- The body of @$(e)@ has its parentheses, and the body of @$e@ has none.
    parenthesized body
      | hasParentheses body = body
      | otherwise = EParen body
    hasParentheses expr =
      case expr of
        ESourceSpan _ inner -> hasParentheses inner
        EParen _ -> True
        _ -> False

-- | The names in the scope of the first splice of a module, from the
-- top-level names of the module. A local variable around the splice hides
-- a top-level name, as in GHC.
--
-- The function finds the local variables one time, for all the names. The
-- search walks the full module, and a splice can ask for thousands of names.
spliceNameLookup :: (ResolutionNamespace -> Name -> Maybe GlobalName) -> Module -> NameLookup
spliceNameLookup topLevel modu =
  \namespace name ->
    if namespace == ResolutionNamespaceTerm
      && isNothing (nameQualifier name)
      && nameText name `Set.member` locals
      then Just ScopedLocal
      else ScopedGlobal <$> topLevel namespace name
  where
    locals = firstSpliceLocals modu

-- | The local variables in scope at the first splice of 'moduleSplices':
-- the variables that the patterns, the local declarations, and the
-- statements around the splice bind. GHC gives these variables to
-- @lookupValueName@, as the quasi-quoter of neat-interpolation needs for
-- @f x = [text|$x|]@.
--
-- The walk does not know the fields that a record wildcard @{..}@ binds,
-- and an @mdo@ block is in scope only below each statement.
firstSpliceLocals :: Module -> Set Text
firstSpliceLocals modu =
  case execState (localsWalk Set.empty marked) Nothing of
    Just found -> found
    Nothing -> Set.empty
  where
    -- Only the first splice gets the mark. The walk then needs no order of
    -- its own.
    marked = evalState (traverseSplices expression typeSplice patternSplice declaration modu) False
    expression _ body = ETHSplice <$> mark body
    typeSplice body = TSplice <$> mark body
    patternSplice body = PSplice <$> mark body
    declaration decl body = do
      body' <- mark body
      pure (if body' == firstSpliceMark then [DeclSplice body'] else [decl])
    mark body = do
      done <- get
      if done then pure body else firstSpliceMark <$ put True

-- | The body that marks the first splice for 'firstSpliceLocals'. It is not
-- a valid name of the source.
firstSpliceMark :: Expr
firstSpliceMark = EVar (mkName Nothing NameVarId "aihc first splice")

-- | Walk a syntax tree with the local variables in scope, and keep the
-- variables at the marked splice.
localsWalk :: forall value. (Data value) => Set Text -> value -> State (Maybe (Set Text)) ()
localsWalk scope value
  | Just Refl <- eqT @value @Expr = localsExpr scope value
  | Just Refl <- eqT @value @Pattern = localsPattern scope value
  | Just Refl <- eqT @value @Type = localsType scope value
  | Just Refl <- eqT @value @Decl = localsDecl scope value
  | Just Refl <- eqT @value @(Rhs Expr) = localsRhs scope value
  | Just Refl <- eqT @value @(CaseAlt Expr) = localsCaseAlt scope value
  | Just Refl <- eqT @value @LambdaCaseAlt = localsLambdaCaseAlt scope value
  | Just Refl <- eqT @value @(GuardedRhs Expr) = localsGuardedRhs scope value
  | otherwise = sequence_ (gmapQ (localsWalk scope) value)

localsFound :: Set Text -> State (Maybe (Set Text)) ()
localsFound scope = modify' (<|> Just scope)

localsExpr :: Set Text -> Expr -> State (Maybe (Set Text)) ()
localsExpr scope expr =
  case expr of
    ETHSplice body | body == firstSpliceMark -> localsFound scope
    ELambdaPats patterns body -> do
      mapM_ (localsPattern scope) patterns
      localsWalk (bindNames (concatMap patternBinders patterns) scope) body
    ELetDecls decls body -> do
      let scope' = bindNames (declBinders decls) scope
      mapM_ (localsDecl scope') decls
      localsExpr scope' body
    EDo statements _ -> () <$ localsStatements scope statements
    EListComp body statements -> do
      scope' <- localsCompStatements scope statements
      localsExpr scope' body
    EListCompParallel body branches -> do
      scopes <- mapM (localsCompStatements scope) branches
      localsExpr (Set.unions (scope : scopes)) body
    EProc pat command -> do
      localsPattern scope pat
      localsWalk (bindNames (patternBinders pat) scope) command
    _ -> sequence_ (gmapQ (localsWalk scope) expr)

localsPattern :: Set Text -> Pattern -> State (Maybe (Set Text)) ()
localsPattern scope pat =
  case pat of
    PSplice body | body == firstSpliceMark -> localsFound scope
    _ -> sequence_ (gmapQ (localsWalk scope) pat)

localsType :: Set Text -> Type -> State (Maybe (Set Text)) ()
localsType scope ty =
  case ty of
    TSplice body | body == firstSpliceMark -> localsFound scope
    _ -> sequence_ (gmapQ (localsWalk scope) ty)

localsDecl :: Set Text -> Decl -> State (Maybe (Set Text)) ()
localsDecl scope decl =
  case decl of
    DeclSplice body | body == firstSpliceMark -> localsFound scope
    DeclValue (FunctionBind _ matches) -> mapM_ localsMatch matches
    DeclValue (PatternBind _ pat rhs) -> do
      localsPattern scope pat
      localsRhs scope rhs
    _ -> sequence_ (gmapQ (localsWalk scope) decl)
  where
    localsMatch match = do
      mapM_ (localsPattern scope) (matchPats match)
      localsRhs (bindNames (concatMap patternBinders (matchPats match)) scope) (matchRhs match)

-- | A @where@ clause is in scope in the guards and in the bodies.
localsRhs :: Set Text -> Rhs Expr -> State (Maybe (Set Text)) ()
localsRhs scope rhs =
  case rhs of
    UnguardedRhs _ body decls -> do
      let scope' = whereScope decls
      mapM_ (mapM_ (localsDecl scope')) decls
      localsExpr scope' body
    GuardedRhss _ guarded decls -> do
      let scope' = whereScope decls
      mapM_ (mapM_ (localsDecl scope')) decls
      mapM_ (localsGuardedRhs scope') guarded
  where
    whereScope decls = bindNames (concatMap declBinders (maybeToList decls)) scope

localsCaseAlt :: Set Text -> CaseAlt Expr -> State (Maybe (Set Text)) ()
localsCaseAlt scope alternative = do
  localsPattern scope (caseAltPattern alternative)
  localsRhs (bindNames (patternBinders (caseAltPattern alternative)) scope) (caseAltRhs alternative)

localsLambdaCaseAlt :: Set Text -> LambdaCaseAlt -> State (Maybe (Set Text)) ()
localsLambdaCaseAlt scope alternative = do
  mapM_ (localsPattern scope) (lambdaCaseAltPats alternative)
  localsRhs (bindNames (concatMap patternBinders (lambdaCaseAltPats alternative)) scope) (lambdaCaseAltRhs alternative)

-- | Each guard is in scope in the guards after it and in the body.
localsGuardedRhs :: Set Text -> GuardedRhs Expr -> State (Maybe (Set Text)) ()
localsGuardedRhs scope guarded = do
  scope' <- foldM guard scope (guardedRhsGuards guarded)
  localsExpr scope' (guardedRhsBody guarded)
  where
    guard current qualifier =
      case qualifier of
        GuardSourceSpan _ inner -> guard current inner
        GuardExpr condition -> current <$ localsExpr current condition
        GuardPat pat source -> do
          localsExpr current source
          localsPattern current pat
          pure (bindNames (patternBinders pat) current)
        GuardLet decls -> do
          let current' = bindNames (declBinders decls) current
          mapM_ (localsDecl current') decls
          pure current'

-- | Each statement is in scope in the statements after it. A @rec@ block
-- is in scope in all of its statements.
localsStatements :: Set Text -> [DoStmt Expr] -> State (Maybe (Set Text)) (Set Text)
localsStatements = foldM statement
  where
    statement current stmt =
      case stmt of
        DoSourceSpan _ inner -> statement current inner
        DoBind pat source -> do
          localsExpr current source
          localsPattern current pat
          pure (bindNames (patternBinders pat) current)
        DoLetDecls decls -> do
          let current' = bindNames (declBinders decls) current
          mapM_ (localsDecl current') decls
          pure current'
        DoExpr body -> current <$ localsExpr current body
        DoRecStmt statements -> do
          let current' = bindNames (concatMap statementBinders statements) current
          _ <- localsStatements current' statements
          pure current'
    statementBinders stmt =
      case stmt of
        DoSourceSpan _ inner -> statementBinders inner
        DoBind pat _ -> patternBinders pat
        DoLetDecls decls -> declBinders decls
        DoExpr _ -> []
        DoRecStmt statements -> concatMap statementBinders statements

localsCompStatements :: Set Text -> [CompStmt] -> State (Maybe (Set Text)) (Set Text)
localsCompStatements = foldM statement
  where
    statement current stmt =
      case stmt of
        CompSourceSpan _ inner -> statement current inner
        CompGen pat source -> do
          localsExpr current source
          localsPattern current pat
          pure (bindNames (patternBinders pat) current)
        CompLetDecls decls -> do
          let current' = bindNames (declBinders decls) current
          mapM_ (localsDecl current') decls
          pure current'
        _ -> current <$ sequence_ (gmapQ (localsWalk current) stmt)

bindNames :: [Text] -> Set Text -> Set Text
bindNames names scope = Set.union (Set.fromList names) scope

-- | The variables that a pattern binds. A view pattern binds the variables
-- of its pattern, and not of its expression.
patternBinders :: Pattern -> [Text]
patternBinders pat =
  case pat of
    PSourceSpan _ inner -> patternBinders inner
    PVar name -> [unqualifiedNameText name]
    PAs name inner -> unqualifiedNameText name : patternBinders inner
    PNPlusK name _ -> [unqualifiedNameText name]
    PView _ inner -> patternBinders inner
    PTuple _ items -> concatMap patternBinders items
    PUnboxedSum _ _ inner -> patternBinders inner
    PList items -> concatMap patternBinders items
    PCon _ _ items -> concatMap patternBinders items
    PBuiltinCon _ _ items -> concatMap patternBinders items
    PInfix left _ right -> patternBinders left <> patternBinders right
    PStrict inner -> patternBinders inner
    PIrrefutable inner -> patternBinders inner
    PParen inner -> patternBinders inner
    PRecord _ fields _ -> concatMap (patternBinders . recordFieldValue) fields
    PTypeSig inner _ -> patternBinders inner
    _ -> []

-- | The variables that a group of local declarations binds.
declBinders :: [Decl] -> [Text]
declBinders = concatMap binders
  where
    binders decl =
      case decl of
        DeclSourceSpan _ inner -> binders inner
        DeclValue (FunctionBind name _) -> [unqualifiedNameText name]
        DeclValue (PatternBind _ pat _) -> patternBinders pat
        _ -> []
