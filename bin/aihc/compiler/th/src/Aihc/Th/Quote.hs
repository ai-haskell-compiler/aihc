{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ViewPatterns #-}

-- | Change an expression quote, a typed expression quote, or a type quote
-- into an expression that builds the syntax tree of its body, and a name
-- quote into the Template Haskell name.
--
-- The change needs the result of name resolution, because the form of a
-- variable in a quote depends on its binder:
--
-- * A top-level name becomes a Template Haskell name that is bound to its
--   package and its module. Thus, the name has the same meaning in each
--   module that gets the result of the quote.
-- * A variable that the quote binds becomes a name with no module.
-- * A variable that the code outside the quote binds becomes a call of
--   @lift@, which makes the syntax tree of the value of the variable.
--
-- The new expression has names that are not resolved, so the resolver
-- resolves it in the scope of the quote. The new expression must have the
-- form that the parser gives: the resolver adds annotations around some
-- syntax, and the type checker does not accept such annotations two times.
-- Thus, 'desugarQuote' takes the two forms of the quote. It reads the
-- resolutions from the resolved form, and takes the bodies of the splices
-- from the parsed form.
--
-- The new expression refers to the Template Haskell library through the
-- module aliases of 'quoteImports'. A module that has a quote gets these
-- imports before its first name resolution.
--
-- The change handles a subset of the expressions. A quote with a construct
-- outside the subset stays as it is.
module Aihc.Th.Quote
  ( moduleHasQuote,
    quoteAlias,
    quoteImports,
    qualifiedImport,
    quoteLibraryModules,
    desugarQuote,
    desugarSpliceBody,
    localBinderNames,
    renameQuotedPackage,
    bindSpliceNameQuotes,
    quotedModuleNames,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Parens (addExprParens)
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse qualified as RWalk
import Aihc.Resolve.Types (Entity (..), GlobalName (..), Identifier (..), LocalId (..), PackageId (..), ResolutionNamespace (..), ResolutionResult (..), ResolveError (..), Resolved (..), knownSourceSpan)
import Aihc.Tc.Annotations (TcInstanceAnnotation (..))
import Aihc.Tc.Syntax qualified as Tc
import Aihc.Tc.Syntax.Traverse qualified as TcWalk
import Aihc.Tc.Types (tyConName)
import Aihc.Th.Walk (gmapM, gmapQ)
import Control.Applicative ((<|>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), evalState, evalStateT, execState, modify', state)
import Data.Char (isSpace)
import Data.Data (Data)
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (eqT, (:~:) (Refl))
import Prettyprinter (layoutCompact, pretty)
import Prettyprinter.Render.Text (renderStrict)

-- | Whether a module has an expression quote or a name quote.
moduleHasQuote :: Module -> Bool
moduleHasQuote = any hasQuote . moduleDecls
  where
    -- The search stops at the first quote.
    hasQuote :: forall value. (Data value) => value -> Bool
    hasQuote value =
      case eqT @value @Expr of
        Just Refl
          | isQuote value -> True
        _ -> or (gmapQ hasQuote value)
    isQuote expr =
      case expr of
        ETHExpQuote {} -> True
        ETHNameQuote {} -> True
        ETHTypeNameQuote {} -> True
        ETHTypeQuote {} -> True
        ETHDeclQuote {} -> True
        ETHPatQuote {} -> True
        ETHTypedQuote {} -> True
        _ -> False

-- | The alias of the modules that the new expressions refer to.
quoteAlias :: Text
quoteAlias = "AihcQuoteLibrary"

-- | The alias of the module that gives the constructors of @Maybe@. Some
-- functions of the library take an optional argument.
quoteMaybeAlias :: Text
quoteMaybeAlias = "AihcQuoteMaybe"

-- | The alias of the import that gives the function that stops a quote
-- outside the subset.
quoteErrorAlias :: Text
quoteErrorAlias = "AihcQuoteError"

-- | The alias of the module that gives @asTypeOf@. The expression that
-- replaces a quote outside the subset uses it.
quoteBaseAlias :: Text
quoteBaseAlias = "AihcQuoteBase"

-- | The modules of the quote library. They are in @aihc-internal@, as the
-- names that GHC gives to a quote are in @ghc-internal@. Thus, a package
-- can use a quote when @aihc-internal@ is below it, also when it does not
-- depend on @template-haskell@. An example is @quote-quot@, which depends
-- only on @template-haskell-lift@.
quoteLibraryModules :: [Text]
quoteLibraryModules =
  [ "GHC.Internal.TH.Lib",
    "GHC.Internal.TH.Syntax",
    "GHC.Internal.TH.Lift"
  ]

-- | The imports that give the names of the new expressions. The functions
-- of @GHC.Internal.TH.Lib@ have the types of
-- @Language.Haskell.TH.Lib.Internal@, not of the public module.
quoteImports :: [ImportDecl]
quoteImports =
  map (qualified quoteAlias) quoteLibraryModules
    <> [ qualified quoteMaybeAlias "Data.Maybe",
         qualified quoteErrorAlias "GHC.Err",
         qualified quoteBaseAlias "GHC.Base"
       ]
  where
    qualified = qualifiedImport . Just

-- | A qualified import of a whole module, with an optional alias.
qualifiedImport :: Maybe Text -> Text -> ImportDecl
qualifiedImport alias name =
  ImportDecl
    { importDeclSourceSpan = noSourceSpan,
      importDeclLevel = Nothing,
      importDeclPackage = Nothing,
      importDeclSourcePragma = Nothing,
      importDeclSafe = False,
      importDeclQualified = True,
      importDeclQualifiedPost = False,
      importDeclModule = name,
      importDeclAs = alias,
      importDeclSpec = Nothing
    }

-- | A quote that this module changes.
data Quote
  = -- | @[| e |]@, with its body.
    ExpressionQuote Expr
  | -- | @'x@, with the expression of the name.
    NameQuote Expr
  | -- | @''T@, with the type of the name.
    TypeNameQuote Type
  | -- | @[t| t |]@, with its body.
    TypeQuote Type
  | -- | @[d| ds |]@, with its body.
    DeclarationQuote [Decl]
  | -- | @[p| p |]@, with its body.
    PatternQuote Pattern
  | -- | @[|| e ||]@, with its body.
    TypedQuote Expr

-- | A quote of the resolved form of a syntax tree, as 'Quote' is for the
-- parsed form.
data ResolvedQuote
  = ResolvedExpressionQuote R.Expr
  | ResolvedNameQuote R.Expr
  | ResolvedTypeNameQuote R.Type
  | ResolvedTypeQuote R.Type
  | ResolvedDeclarationQuote [R.Decl]
  | ResolvedPatternQuote R.Pattern
  | ResolvedTypedQuote R.Expr

-- | Change a quote of a module that is in the subset. The first expression
-- is the parsed form of the quote, and the second expression is its
-- resolved form. The result is the new expression, in the parsed form. The
-- quotes in the splices of the quote also change.
desugarQuote :: Expr -> R.Expr -> Expr
desugarQuote = desugarQuotes Set.empty mempty

-- | Change each quote of a splice body that is in the subset. The second
-- body is the parsed form, and the third body is the same body that the
-- compiler resolved in the scope of the module of the splice. Thus, a name
-- in a quote of the body has the meaning that it has at the splice.
--
-- The compiler resolves the body in the top-level scope of the module, not
-- in the scope of the binders around the splice. Thus, a variable in the
-- set of names, which a local binder of the module binds, becomes a name
-- with no module. The result of the splice then resolves that name at the
-- splice, where a binder around the splice can bind it.
--
-- A top-level declaration splice can declare a name, and a splice below it
-- can quote that name. The compiler resolves the body before the splices
-- run, thus the name does not resolve. For a splice below a top-level
-- declaration splice, the optional function then binds a name with no
-- qualifier to the module itself, as GHC does. The function makes the
-- top-level name of the module from its text.
--
-- The first argument is the package and the module of the splice. The
-- module that runs the splice does not have the names of that module. See
-- 'usesNameOfSplice'.
desugarSpliceBody :: (PackageId, Text) -> Set Text -> Maybe (ResolutionNamespace -> Text -> GlobalName) -> Expr -> R.Expr -> Expr
desugarSpliceBody home dynamic ownName = desugarQuotesWith ownName dynamic mempty {quoteSpliceHome = Just home}

-- | The names that a local binder of a module binds: a variable of a
-- pattern (function arguments, lambdas, case alternatives, do statements,
-- and pattern bindings) and a function of a let or a where. A top-level
-- pattern binding is also in the set: its names then resolve at the splice
-- too, to the same declarations.
localBinderNames :: Module -> Set Text
localBinderNames modu =
  Set.fromList (patternNames modu <> concatMap (concat . gmapQ nestedFunctionNames) (moduleDecls modu))
  where
    patternNames :: forall value. (Data value) => value -> [Text]
    patternNames value =
      case eqT @value @Pattern of
        Just Refl ->
          case value of
            PVar binder -> unqualifiedNameText binder : concat (gmapQ patternNames value)
            PAs binder _ -> unqualifiedNameText binder : concat (gmapQ patternNames value)
            PNPlusK binder _ -> [unqualifiedNameText binder]
            _ -> concat (gmapQ patternNames value)
        Nothing -> concat (gmapQ patternNames value)
    nestedFunctionNames :: forall value. (Data value) => value -> [Text]
    nestedFunctionNames value =
      case eqT @value @ValueDecl of
        Just Refl ->
          case value of
            FunctionBind binder _ -> unqualifiedNameText binder : concat (gmapQ nestedFunctionNames value)
            _ -> concat (gmapQ nestedFunctionNames value)
        Nothing -> concat (gmapQ nestedFunctionNames value)

-- | Change the package of each bound name that a changed quote makes, from
-- the first package id to the second package id.
renameQuotedPackage :: (Data syntax) => Text -> Text -> syntax -> syntax
renameQuotedPackage from to = runIdentity . go
  where
    go :: forall value. (Data value) => value -> Identity value
    go value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            EApp function (EString identity _)
              | isBoundNameFunction function,
                identity == from ->
                  pure (EApp function (stringLiteral to))
            _ -> gmapM go value
        Nothing -> gmapM go value
    isBoundNameFunction function =
      function `elem` [library "mkNameG_v", library "mkNameG_d", library "mkNameG_tc"]

-- | The top-level names of a module that the changed quotes of the module
-- name, each with its namespace. The first argument is the package id and
-- the second argument is the module name.
--
-- The splice result of a quote can refer to a name that the module does
-- not export. GHC accepts this. Thus, the backend must give each of these
-- names a symbol, as it does for an exported name.
--
-- A derived @Lift@ instance also names its constructors in this way. Thus,
-- the function also gives the names of these instances.
--
-- Only a module with the imports of 'quoteImports' can have a changed
-- quote. In the other modules, the function examines only the derived
-- @Lift@ instances. No other derived class names a constructor in this
-- way, and the derived code of a module can be much larger than its source.
quotedModuleNames :: Text -> Text -> Tc.Module -> Set (ResolutionNamespace, Text)
quotedModuleNames package home modu
  | any ((== Just quoteAlias) . Tc.importDeclAs) (Tc.moduleImports modu) =
      Set.fromList (collect modu)
  | otherwise =
      Set.fromList (concatMap collect (concatMap derivedLiftInstances (Tc.moduleDecls modu)))
  where
    collect :: (TcWalk.Walkable syntax) => syntax -> [(ResolutionNamespace, Text)]
    collect = TcWalk.runCollect (TcWalk.walk TcWalk.idWalk {TcWalk.walkExpr = visit})
    visit children expr =
      TcWalk.collected (maybe [] pure (select expr)) *> children expr
    derivedLiftInstances decl =
      case decl of
        Tc.DeclSourceSpan _ inner -> derivedLiftInstances inner
        Tc.DeclTc _ inner -> derivedLiftInstances inner
        Tc.DeclError _ inner -> derivedLiftInstances inner
        Tc.DeclInstance instanceDecl
          | Just _ <- Tc.instanceDeclDerived instanceDecl,
            maybe True isLift (Tc.instanceDeclTc instanceDecl) ->
              [instanceDecl]
        _ -> []
    isLift annotation = tyConName (tcInstanceClassTyCon annotation) == "Lift"
    -- A derived instance has a span around each application.
    select :: Tc.Expr -> Maybe (ResolutionNamespace, Text)
    select expr =
      case bare expr of
        Tc.EApp (bare -> Tc.EApp (bare -> Tc.EApp function packageText) homeText) nameText
          | Just namespace <- boundNameNamespace (bare function),
            Just package' <- stringValue packageText,
            Just home' <- stringValue homeText,
            Just name <- stringValue nameText,
            package' == package,
            home' == home ->
              Just (namespace, name)
        _ -> Nothing
    -- The resolver and the type checker can add information to the name.
    -- Thus, compare only the qualifier and the text of the name. A derived
    -- instance has no qualifier alias. Its name refers to a module of the
    -- quote library through its resolution.
    boundNameNamespace function =
      case function of
        Tc.EVar name
          | quoteLibraryName name,
            Tc.nameText name `elem` ["mkNameG_v", "mkNameG_d"] ->
              Just ResolutionNamespaceTerm
          | quoteLibraryName name,
            Tc.nameText name == "mkNameG_tc" ->
              Just ResolutionNamespaceType
        _ -> Nothing
    quoteLibraryName name =
      Tc.nameQualifier name == Just quoteAlias
        || case resolutionTarget <$> Tc.nameResolved name of
          Just (EntityGlobal global) -> globalNameModule global `elem` quoteLibraryModules
          _ -> False
    -- A derived instance gives each string as a list of characters.
    stringValue expr =
      case bare expr of
        Tc.EString _ _ value _ -> Just value
        Tc.EList _ _ _ characters -> T.pack <$> mapM charValue characters
        _ -> Nothing
    charValue expr =
      case bare expr of
        Tc.EChar _ character _ -> Just character
        _ -> Nothing
    bare expr =
      case expr of
        Tc.ESourceSpan _ inner -> bare inner
        Tc.ETc _ inner -> bare inner
        Tc.EParen inner -> bare inner
        _ -> expr

-- | Change each quote of a syntax tree that is in the subset, as
-- 'desugarSpliceBody' does. The set has the binders of the quotes that
-- contain the syntax tree. A quote in the body of a splice of a quote can
-- use a variable that the outer quote binds. Such a variable becomes a
-- name with no module, as in the outer quote.
desugarQuotes :: (Data parsed, RWalk.Walkable resolved) => Set Text -> QuoteBinders -> parsed -> resolved -> parsed
desugarQuotes = desugarQuotesWith Nothing

-- | Change each quote as 'desugarQuotes' does. The optional function binds
-- a name quote that does not resolve, as 'desugarSpliceBody' tells.
desugarQuotesWith :: (Data parsed, RWalk.Walkable resolved) => Maybe (ResolutionNamespace -> Text -> GlobalName) -> Set Text -> QuoteBinders -> parsed -> resolved -> parsed
desugarQuotesWith ownName dynamic outerBinders parsed resolved
  | length parsedQuotes == length resolvedQuotes = evalState (traverseQuotes replace parsed) replacements
  | otherwise = parsed
  where
    parsedQuotes = moduleQuotes parsed
    resolvedQuotes = maybe id (map . bindOwnConstructors) ownName (resolvedModuleQuotes resolved)
    replacements = zipWith replacement parsedQuotes resolvedQuotes
    replacement parsedQuote resolvedQuote =
      addExprParens
        <$> case (parsedQuote, resolvedQuote) of
          (ExpressionQuote parsedBody, ResolvedExpressionQuote resolvedBody) ->
            withNewNames (newNameBinders resolvedBody)
              <$> evalStateT (quoted dynamic (localBinders resolvedBody <> outerBinders) resolvedBody) (quoteSplices parsedBody)
          (_, ResolvedNameQuote expr) -> maybe (Left "the name") Right (quotedName dynamic outerBinders expr <|> (ownName >>= (`ownQuotedName` expr)))
          (_, ResolvedTypeNameQuote ty) -> maybe (Left "the type name") Right (quotedTypeName ty <|> (ownName >>= (`ownQuotedTypeName` ty)))
          (TypeQuote parsedBody, ResolvedTypeQuote resolvedBody) ->
            evalStateT (quotedTypeQuote dynamic outerBinders resolvedBody) (quoteSplices parsedBody)
          (PatternQuote parsedBody, ResolvedPatternQuote resolvedBody) ->
            let newNames = patternNewNameBinders resolvedBody
             in withNewNames newNames
                  <$> evalStateT (quotedPattern dynamic (localBindersWith newNames resolvedBody <> outerBinders) resolvedBody) (quoteSplices parsedBody)
          (DeclarationQuote parsedBody, ResolvedDeclarationQuote resolvedBody) ->
            withNewNames (newNameBinders resolvedBody)
              <$> evalStateT (quotedDeclarations dynamic (localBinders resolvedBody <> outerBinders) resolvedBody) (quoteSplices parsedBody)
          -- GHC gives @[|| e ||]@ the type @Code m t@, with @t@ the type of
          -- @e@. 'typedQuoteResult' gives the body to the type checker.
          --
          -- A typed quote in a splice of a quote can use a variable that
          -- the outer quote binds. The new expression of the outer quote
          -- does not bind that variable, thus the body cannot be in it.
          -- Such a quote gives its syntax tree alone. A quote that uses a
          -- name of the module of its splice does so too.
          (TypedQuote parsedBody, ResolvedTypedQuote resolvedBody) ->
            (\body -> (if usesEntity (Map.keysSet (quoteEntities outerBinders)) resolvedBody || usesNameOfSplice dynamic outerBinders resolvedBody then id else typedQuoteResult parsedBody) (call "unsafeCodeCoerce" [withNewNames (newNameBinders resolvedBody) body]))
              <$> evalStateT (quoted dynamic (localBinders resolvedBody <> outerBinders) resolvedBody) (quoteSplices parsedBody)
          _ -> Left "the form of the quote"
    replace original _ =
      state $ \case
        Right expr : rest -> (expr, rest)
        Left construct : rest -> (unsupportedQuote construct original, rest)
        [] -> (original, [])

-- | The expression that replaces a quote outside the subset. When the
-- program uses the quote, it stops with a message that names the construct
-- outside the subset and shows the quote.
-- The program can have such a quote and not use it, as with GHC.
--
-- The original quote stays as the second argument of @asTypeOf@. The
-- program does not evaluate it. But the type checker gives the quote and
-- its splices the same monad. Thus, a splice can fix the monad of a local
-- binding that only the splice uses, as with GHC.
unsupportedQuote :: Text -> Expr -> Expr
unsupportedQuote construct quote =
  EApp
    ( EApp
        (EVar (mkName (Just quoteBaseAlias) NameVarId "asTypeOf"))
        ( EParen
            ( EApp
                (EVar (mkName (Just quoteErrorAlias) NameVarId "errorWithoutStackTrace"))
                (stringLiteral ("The compiler does not support " <> construct <> " in the quote " <> shortened))
            )
        )
    )
    (EParen quote)
  where
    source = T.unwords (T.words (renderStrict (layoutCompact (pretty quote))))
    shortened
      | T.length source > 200 = T.take 200 source <> " ..."
      | otherwise = source

-- | The expression that replaces a typed quote @[|| e ||]@, with @code@
-- the syntax tree of @e@: @typedQuoteResult code (\\quote -> e')@. In
-- @e'@, each typed splice @$$s@ becomes @typedQuoteSplice quote s@. Thus,
-- the type checker gives the quote the type of its body, and each splice
-- the monad of the quote, as GHC does. Without this, a variable that only
-- the body uses can have an ambiguous type.
--
-- A body with a different splice or a nested quote gives @code@ alone,
-- because the type checker cannot check that body at the level of the
-- quote.
typedQuoteResult :: Expr -> Expr -> Expr
typedQuoteResult body code =
  case typedQuoteBody body of
    Just body' ->
      call "typedQuoteResult" [EParen code, EParen (ELambdaPats [PVar (mkUnqualifiedName NameVarId typedQuoteVariable)] body')]
    Nothing -> code

-- | The name of the typed quote in the body that 'typedQuoteResult' makes.
-- The name has a prime after a lowercase prefix. Thus, it is not
-- probable that the body of a quote uses the same name.
typedQuoteVariable :: Text
typedQuoteVariable = "aihc'typedQuote"

-- | The body of a typed quote, with each typed splice @$$s@ changed into
-- @typedQuoteSplice quote s@. The result is 'Nothing' if the body has a
-- different splice, a quasi-quote, or a nested quote.
typedQuoteBody :: Expr -> Maybe Expr
typedQuoteBody = go
  where
    go :: forall value. (Data value) => value -> Maybe value
    go value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            ETHTypedSplice inner ->
              Just (call "typedQuoteSplice" [EVar (mkName Nothing NameVarId typedQuoteVariable), EParen inner])
            ETHSplice {} -> Nothing
            EQuasiQuote {} -> Nothing
            ETHExpQuote {} -> Nothing
            ETHTypedQuote {} -> Nothing
            ETHDeclQuote {} -> Nothing
            ETHTypeQuote {} -> Nothing
            ETHPatQuote {} -> Nothing
            _ -> gmapM go value
        Nothing ->
          case eqT @value @Type of
            Just Refl ->
              case value of
                TSplice {} -> Nothing
                TQuasiQuote {} -> Nothing
                _ -> gmapM go value
            Nothing ->
              case eqT @value @Pattern of
                Just Refl ->
                  case value of
                    PSplice {} -> Nothing
                    PQuasiQuote {} -> Nothing
                    _ -> gmapM go value
                Nothing ->
                  case eqT @value @Decl of
                    Just Refl ->
                      case value of
                        DeclSplice {} -> Nothing
                        _ -> gmapM go value
                    Nothing -> gmapM go value

-- | Bind each name quote in the body of a splice to its package and its
-- module. The compiler runs a splice before it resolves the module, and
-- the module that runs the splice does not import the modules of its own
-- package. Thus, the function gives the top-level entity of a name in the
-- scope of the original module. A quote of a name that the function does
-- not know stays, and a quote in an expression quote stays.
bindSpliceNameQuotes :: Set Text -> (ResolutionNamespace -> Name -> Maybe GlobalName) -> Module -> Module
bindSpliceNameQuotes dynamic lookupName = runIdentity . outside
  where
    outside :: forall value. (Data value) => value -> Identity value
    outside value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            ETHSplice body -> pure (ETHSplice (runIdentity (inside body)))
            ETHTypedSplice body -> pure (ETHTypedSplice (runIdentity (inside body)))
            _ -> gmapM outside value
        Nothing ->
          case eqT @value @Decl of
            Just Refl ->
              case value of
                DeclSplice body -> pure (DeclSplice (runIdentity (inside body)))
                _ -> gmapM outside value
            Nothing -> gmapM outside value
    inside :: forall value. (Data value) => value -> Identity value
    inside value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            ETHNameQuote target | Just bound <- boundName target -> pure bound
            ETHTypeNameQuote target | Just bound <- boundTypeName target -> pure bound
            ETHExpQuote {} -> pure value
            ETHTypedQuote {} -> pure value
            ETHDeclQuote {} -> pure value
            ETHTypeQuote {} -> pure value
            ETHPatQuote {} -> pure value
            _ -> gmapM inside value
        Nothing -> gmapM inside value
    boundName expr =
      case expr of
        ESourceSpan _ inner -> boundName inner
        EParen inner -> boundName inner
        EVar name
          | isDynamicName dynamic name -> Just (addExprParens (dynamicName (nameText name)))
          | otherwise -> addExprParens . globalName name <$> lookupName ResolutionNamespaceTerm name
        _ -> addExprParens <$> builtinDataName expr
    boundTypeName ty =
      case ty of
        TSourceSpan _ inner -> boundTypeName inner
        TParen inner -> boundTypeName inner
        TCon name _ -> addExprParens . call "mkNameG_tc" . globalNameParts <$> lookupName ResolutionNamespaceType name
        _ -> addExprParens <$> builtinTypeName ty

-- | Each quote of a parsed syntax tree that is not in an expression quote.
-- 'resolvedModuleQuotes' gives the quotes of the resolved form in the same
-- order: the resolver changes the structure of infix expressions only, and
-- it keeps their operands in source order.
moduleQuotes :: (Data syntax) => syntax -> [Quote]
moduleQuotes modu = reverse (execState (traverseQuotes collectQuote modu) [])
  where
    collectQuote original quote = do
      modify' (quote :)
      pure original

-- | Visit each quote that 'moduleQuotes' gives, and replace it. The
-- function gets the expression of the quote and the quote.
traverseQuotes :: forall m syntax. (Monad m, Data syntax) => (Expr -> Quote -> m Expr) -> syntax -> m syntax
traverseQuotes onQuote = go
  where
    go :: forall value. (Data value) => value -> m value
    go value =
      case eqT @value @Expr of
        Just Refl -> expression value
        Nothing -> gmapM go value
    expression :: Expr -> m Expr
    expression expr =
      case expr of
        ETHExpQuote body -> onQuote expr (ExpressionQuote body)
        ETHNameQuote name -> onQuote expr (NameQuote name)
        ETHTypeNameQuote name -> onQuote expr (TypeNameQuote name)
        ETHTypeQuote body -> onQuote expr (TypeQuote body)
        ETHDeclQuote body -> onQuote expr (DeclarationQuote body)
        ETHPatQuote body -> onQuote expr (PatternQuote body)
        ETHTypedQuote body -> onQuote expr (TypedQuote body)
        _ -> gmapM go expr

-- | Each quote of a resolved syntax tree that is not in an expression
-- quote, in the order of 'moduleQuotes'.
resolvedModuleQuotes :: (RWalk.Walkable syntax) => syntax -> [ResolvedQuote]
resolvedModuleQuotes = RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkExpr = visit})
  where
    visit children expr =
      case expr of
        R.ETHExpQuote body -> RWalk.collected [ResolvedExpressionQuote body]
        R.ETHNameQuote name -> RWalk.collected [ResolvedNameQuote name]
        R.ETHTypeNameQuote name -> RWalk.collected [ResolvedTypeNameQuote name]
        R.ETHTypeQuote body -> RWalk.collected [ResolvedTypeQuote body]
        R.ETHDeclQuote body -> RWalk.collected [ResolvedDeclarationQuote body]
        R.ETHPatQuote body -> RWalk.collected [ResolvedPatternQuote body]
        R.ETHTypedQuote body -> RWalk.collected [ResolvedTypedQuote body]
        _ -> children expr

-- | The Template Haskell name of the term of a name quote. A top-level
-- term gives a name that is bound to its package and module. A local
-- variable gives a name with no module.
--
-- A name quote in a splice of a quote can refer to a variable that a
-- pattern of the quote binds. Such a variable has a name from @newName@,
-- and the name quote gives that name.
quotedName :: Set Text -> QuoteBinders -> R.Expr -> Maybe Expr
quotedName dynamic binders expr =
  case expr of
    R.ESourceSpan _ inner -> quotedName dynamic binders inner
    R.EParen inner -> quotedName dynamic binders inner
    R.EVar name ->
      case R.resolvedNameEntity name of
        Just (EntityGlobal global)
          | isDynamicResolvedName dynamic name -> Just (dynamicName (R.nameText name))
          | otherwise -> Just (resolvedGlobalName name global)
        Just entity@(EntityLocal local)
          | Just True <- quoteBinder entity binders -> Just (newNameVariable local)
          | otherwise -> Just (dynamicName (R.nameText name))
        _ -> Nothing
    R.EList _ _ [] -> builtinDataName (EList [])
    R.ETuple _ Boxed fields | all isNothing fields -> builtinDataName (ETuple Boxed (map (const Nothing) fields))
    _ -> Nothing

-- | Bind each type constructor, class, and data constructor of a quote that
-- is not in scope to the module, as 'ownQuotedName' does for a name quote. No
-- local binder can bind such a name. Thus, only a declaration splice above
-- can declare it. The package singletons-base quotes instances for a
-- newtype that a splice above declares. A variable stays unbound, because a
-- binder in the result of the splice can bind it.
bindOwnConstructors :: (ResolutionNamespace -> Text -> GlobalName) -> ResolvedQuote -> ResolvedQuote
bindOwnConstructors ownName quote =
  case quote of
    ResolvedExpressionQuote body -> ResolvedExpressionQuote (bind body)
    ResolvedTypedQuote body -> ResolvedTypedQuote (bind body)
    ResolvedTypeQuote body -> ResolvedTypeQuote (bind body)
    ResolvedPatternQuote body -> ResolvedPatternQuote (bind body)
    ResolvedDeclarationQuote body -> ResolvedDeclarationQuote (bind body)
    ResolvedNameQuote _ -> quote
    ResolvedTypeNameQuote _ -> quote
  where
    bind :: (RWalk.Walkable syntax) => syntax -> syntax
    bind = runIdentity . RWalk.walk RWalk.idWalk {RWalk.walkName = bindName, RWalk.walkExpr = bindExpr}
    bindName _ name =
      pure $ case R.nameResolution name of
        Just (ResolutionError failure)
          | resolveErrorMessage failure == "unbound" -> bound (resolveErrorNamespace failure) name
        _ -> name
    -- The resolver gives no error for a constructor in an expression quote.
    bindExpr children expr =
      case expr of
        R.EVar name | isNothing (R.nameResolution name) -> pure (R.EVar (bound ResolutionNamespaceTerm name))
        _ -> children expr
    bound namespace name
      | isConstructorType (R.nameType name),
        isNothing (R.nameQualifier name),
        isNothing (R.nameExact name) =
          name {R.nameResolution = Just (ResolutionOk (Resolved (knownSourceSpan (R.nameSourceSpan name)) (IdentifierNamed (R.nameText name)) namespace (EntityGlobal (ownName namespace (R.nameText name)))))}
      | otherwise = name

-- | The Template Haskell name of a name quote whose name does not resolve
-- and has no qualifier. The function makes the top-level name of the
-- module, as 'desugarSpliceBody' tells.
ownQuotedName :: (ResolutionNamespace -> Text -> GlobalName) -> R.Expr -> Maybe Expr
ownQuotedName ownName expr =
  case expr of
    R.ESourceSpan _ inner -> ownQuotedName ownName inner
    R.EParen inner -> ownQuotedName ownName inner
    R.EVar name
      | isNothing (R.resolvedNameEntity name),
        isNothing (R.nameQualifier name) ->
          Just (resolvedGlobalName name (ownName ResolutionNamespaceTerm (R.nameText name)))
    _ -> Nothing

-- | The Template Haskell name of a type name quote whose name does not
-- resolve, as 'ownQuotedName' gives it.
ownQuotedTypeName :: (ResolutionNamespace -> Text -> GlobalName) -> R.Type -> Maybe Expr
ownQuotedTypeName ownName ty =
  case ty of
    R.TSourceSpan _ inner -> ownQuotedTypeName ownName inner
    R.TParen inner -> ownQuotedTypeName ownName inner
    R.TCon name _
      | isNothing (R.resolvedNameEntity name),
        isNothing (R.nameQualifier name) ->
          Just (call "mkNameG_tc" (globalNameParts (ownName ResolutionNamespaceType (R.nameText name))))
    _ -> Nothing

-- | The Template Haskell name of a built-in data constructor: the unit
-- constructor @()@, a boxed tuple constructor, such as @(,)@, or the empty
-- list @[]@. As with 'builtinTypeName', the name is in the package
-- @ghc-prim@, and the compiler changes that package.
builtinDataName :: Expr -> Maybe Expr
builtinDataName expr =
  case expr of
    EList [] -> Just (call "mkNameG_d" (map stringLiteral ["ghc-prim", "GHC.Types", "[]"]))
    ETuple Boxed fields
      | all isNothing fields,
        length fields /= 1 ->
          Just (call "tupleDataName" [integer (toInteger (length fields))])
    _ -> Nothing

-- | The Template Haskell name of the type or class of a type name quote.
quotedTypeName :: R.Type -> Maybe Expr
quotedTypeName ty =
  case ty of
    R.TSourceSpan _ inner -> quotedTypeName inner
    R.TParen inner -> quotedTypeName inner
    R.TCon name _ ->
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) -> Just (call "mkNameG_tc" (globalNameParts global))
        _ -> Nothing
    _ -> resolvedBuiltinTypeName ty

-- | The Template Haskell name of a built-in type constructor: a boxed
-- tuple type, such as @()@ or @(,)@, the list type @[]@, or the function
-- type @(->)@. The resolver gives these types no package. Thus, the name
-- is in the package @ghc-prim@, as in GHC. A tuple name comes from
-- @tupleTypeName@ of the library. The list name has the text @[]@,
-- because the type facts of the compiler give that text to the list type.
-- The compiler changes the package of these names to the package that has
-- the built-in types. GHC gives the function type the name @->@ of
-- @GHC.Types@. A splice result changes that name to @ArrowT@.
builtinTypeName :: Type -> Maybe Expr
builtinTypeName ty =
  case ty of
    TTuple Boxed Unpromoted [] -> Just (arity 0)
    TBuiltinCon (BuiltinTuple Boxed size) Unpromoted -> Just (arity (toInteger size))
    TList Unpromoted [] -> Just list
    TBuiltinCon BuiltinList Unpromoted -> Just list
    TBuiltinCon BuiltinArrow Unpromoted -> Just (call "mkNameG_tc" (map stringLiteral ["ghc-prim", "GHC.Types", "->"]))
    _ -> Nothing
  where
    arity size = call "tupleTypeName" [integer size]
    list = call "mkNameG_tc" (map stringLiteral ["ghc-prim", "GHC.Types", "[]"])

-- | The Template Haskell name of a built-in type constructor of a resolved
-- type, as 'builtinTypeName' gives it.
resolvedBuiltinTypeName :: R.Type -> Maybe Expr
resolvedBuiltinTypeName ty =
  case ty of
    R.TTuple _ Boxed Unpromoted [] -> builtinTypeName (TTuple Boxed Unpromoted [])
    R.TBuiltinCon builtin Unpromoted -> builtinTypeName (TBuiltinCon builtin Unpromoted)
    R.TList _ Unpromoted [] -> builtinTypeName (TList Unpromoted [])
    _ -> Nothing

-- | The expression that builds the syntax tree of a resolved type quote
-- body. A type constructor becomes a name that is bound to its package and
-- its module, and a data constructor becomes a promoted name. A type
-- variable becomes a name with no module. A splice gives the syntax tree
-- itself, as in an expression quote. A kind signature, a binder of a
-- forall with a kind, and other constructs are outside the subset: the
-- quote stays as it is. The library function @sigT@ takes the kind as a
-- value and not as a computation, so a kind signature needs a different
-- form of the result.
--
-- The sets and the state are the same as for 'quoted'.
quotedType :: Set Text -> QuoteBinders -> R.Type -> QuoteM Expr
quotedType = quotedTypeIn Map.empty False

-- | The expression that builds the syntax tree of the body of a type
-- quote. As in GHC, each binder of a forall gets a name from @newName@.
-- Thus, a binder of the quote does not capture a variable with the same
-- occurrence name in a type that a splice puts the result into. For
-- example, the deriveVia of deriving-compat puts the instance variable of
-- @[t| forall a. Functor (MyEither a) |]@ into the reified signature
-- @forall a b. (a -> b) -> f a -> f b@.
--
-- A forall in a signature of an expression quote keeps names with no module.
-- The outer forall of a signature of a declaration gets its names in
-- 'quotedDeclarationList', because its variables scope over the binding.
quotedTypeQuote :: Set Text -> QuoteBinders -> R.Type -> QuoteM Expr
quotedTypeQuote = quotedTypeIn Map.empty True

-- | The expression that builds the syntax tree of a type. When the flag
-- is true, each binder of a forall gets a name from @newName@. The map has
-- the variables of the new expression that hold the names of type variables
-- of the type.
quotedTypeIn :: Map Text Expr -> Bool -> Set Text -> QuoteBinders -> R.Type -> QuoteM Expr
quotedTypeIn outerScope fresh dynamic binders = go (Map.union outerScope (quoteTypeVariableNames binders))
  where
    -- The scope has the variables of the new expression that hold the
    -- names of the binders of the foralls around the type.
    go :: Map Text Expr -> R.Type -> QuoteM Expr
    go scope ty =
      case ty of
        R.TSourceSpan _ inner -> go scope inner
        R.TParen inner -> go scope inner
        -- The namespace of the resolution decides the form, not the tick: with
        -- DataKinds, a data constructor with no tick is also promoted.
        R.TCon name _ ->
          case R.resolvedNameEntity name of
            Just (EntityGlobal global)
              | globalNameNamespace global == ResolutionNamespaceTerm -> pure (call "promotedT" [call "mkNameG_d" (globalNameParts global)])
              | globalNameNamespace global == ResolutionNamespaceType -> pure (call "conT" [call "mkNameG_tc" (globalNameParts global)])
            -- A type that a declaration of the quote binds becomes a name
            -- with no module, as the binder of the declaration.
            Just entity@(EntityLocal _)
              | isQuoteBinder entity binders -> pure (call "conT" [quoteBinderName entity name binders])
            _ -> notInSubset ("the type constructor " <> R.nameText name)
        R.TVar name -> pure (call "varT" [variableName scope (R.unqualifiedNameText name)])
        R.TApp function argument -> applied <$> go scope function <*> go scope argument
        -- GHC gives an application of the operator, not an infix type.
        R.TInfix left operator promotion right -> do
          operator' <- go scope (R.TCon operator promotion)
          left' <- go scope left
          right' <- go scope right
          pure (applied (applied operator' left') right')
        R.TFun R.ArrowUnrestricted argument result -> applied . applied (library "arrowT") <$> go scope argument <*> go scope result
        R.TList _ Unpromoted [element] -> applied (library "listT") <$> go scope element
        -- GHC gives @[]@ the form @ListT@, @(,)@ the form @TupleT 2@, and
        -- @(->)@ the form @ArrowT@.
        R.TList _ Unpromoted [] -> pure (library "listT")
        R.TBuiltinCon BuiltinList Unpromoted -> pure (library "listT")
        R.TBuiltinCon (BuiltinTuple Boxed size) Unpromoted -> pure (call "tupleT" [integer (toInteger size)])
        R.TBuiltinCon BuiltinArrow Unpromoted -> pure (library "arrowT")
        R.TTuple _ Boxed Unpromoted items -> foldl applied (call "tupleT" [integer (toInteger (length items))]) <$> mapM (go scope) items
        -- GHC gives @*@ the form @StarT@, not the name of @Type@.
        R.TStar _ -> pure (library "starK")
        R.TTypeApp function argument -> (\function' argument' -> call "appKindT" [function', argument']) <$> go scope function <*> go scope argument
        R.TKindSig inner kind -> (\inner' kind' -> call "sigT" [inner', kind']) <$> go scope inner <*> go scope kind
        R.TTypeLit (TypeLitInteger number _) -> pure (call "litT" [call "numTyLit" [integer number]])
        R.TTypeLit (TypeLitSymbol string _) -> pure (call "litT" [call "strTyLit" [stringLiteral string]])
        R.TTypeLit (TypeLitChar char source) -> pure (call "litT" [call "charTyLit" [EChar char source]])
        -- An unboxed tuple, a promoted tuple, a promoted list, and an
        -- unboxed sum. A promoted list literal is a chain of promoted
        -- cons constructors, as in GHC.
        R.TTuple _ Unboxed Unpromoted items -> foldl applied (call "unboxedTupleT" [integer (toInteger (length items))]) <$> mapM (go scope) items
        R.TTuple _ Boxed Promoted items -> foldl applied (call "promotedTupleT" [integer (toInteger (length items))]) <$> mapM (go scope) items
        R.TList _ Promoted items -> foldr (\item rest -> applied (applied (library "promotedConsT") item) rest) (library "promotedNilT") <$> mapM (go scope) items
        R.TUnboxedSum items -> foldl applied (call "unboxedSumT" [integer (toInteger (length items))]) <$> mapM (go scope) items
        R.TBuiltinCon (BuiltinTuple Unboxed size) Unpromoted -> pure (call "unboxedTupleT" [integer (toInteger size)])
        R.TBuiltinCon (BuiltinTuple Boxed size) Promoted -> pure (call "promotedTupleT" [integer (toInteger size)])
        R.TBuiltinCon BuiltinList Promoted -> pure (library "promotedNilT")
        R.TBuiltinCon BuiltinCons Promoted -> pure (library "promotedConsT")
        -- A linear arrow is an arrow with the multiplicity @One@, as in
        -- GHC.
        R.TFun R.ArrowLinear argument result -> do
          argument' <- go scope argument
          result' <- go scope result
          pure (applied (applied (applied (library "mulArrowT") (call "promotedT" [call "mkNameG_d" (map stringLiteral ["ghc-prim", "GHC.Types", "One"])])) argument') result')
        R.TFun (R.ArrowExplicit multiplicity) argument result -> do
          multiplicity' <- go scope multiplicity
          argument' <- go scope argument
          result' <- go scope result
          pure (applied (applied (applied (library "mulArrowT") multiplicity') argument') result')
        -- Template Haskell keeps the name of an implicit parameter with no
        -- question mark.
        R.TImplicitParam name inner -> (\inner' -> call "implicitParamT" [stringLiteral (T.dropWhile (== '?') name), inner']) <$> go scope inner
        R.TWildcard -> pure (library "wildCardT")
        R.TContext constraints inner -> quantified scope [] constraints inner
        R.TForall (R.ForallTelescope ForallInvisible binders') inner ->
          case withoutTypeAnnotations inner of
            R.TContext constraints body -> quantified scope binders' constraints body
            body -> quantified scope binders' [] body
        R.TForall (R.ForallTelescope ForallVisible binders') inner -> do
          binders'' <- mapM (visibleBinder scope) binders'
          inner' <- go scope inner
          pure (call "forallVisT" [EList binders'', inner'])
        R.TSplice resolvedBody -> spliced dynamic binders resolvedBody
        _ -> notInSubset ("the type " <> constructorText ty)
    applied function argument = call "appT" [function, argument]
    quantified scope tyVarBinders constraints body = do
      let -- Each new variable has a different text from the variables of
          -- the foralls around it, because the scope grows at each forall.
          variables
            | fresh = [(R.tyVarBinderName tyVarBinder, "aihcQuoteTyVar" <> T.pack (show index)) | (index, tyVarBinder) <- zip [Map.size scope ..] tyVarBinders]
            | otherwise = []
          inner = Map.union (typeVariableScope variables) scope
      binders' <- mapM (invisibleBinder inner) tyVarBinders
      constraints' <- mapM (go inner) constraints
      body' <- go inner body
      pure (foldr bindFreshName (call "forallT" [EList binders', call "cxt" [EList constraints'], body']) variables)
    -- The kind of a binder can use the other binders of the forall.
    invisibleBinder inner tyVarBinder =
      let name = variableName inner (R.tyVarBinderName tyVarBinder)
       in case R.tyVarBinderKind tyVarBinder of
            Nothing -> pure (call "plainInvisTV" [name, invisibleSpecificity tyVarBinder])
            Just kind -> (\kind' -> call "kindedInvisTV" [name, invisibleSpecificity tyVarBinder, kind']) <$> go inner kind
    -- A binder of @forall k ->@ has the flag @()@ in GHC.
    visibleBinder scope tyVarBinder =
      case R.tyVarBinderKind tyVarBinder of
        Nothing -> pure (call "plainTV" [variableName scope (R.tyVarBinderName tyVarBinder)])
        Just kind -> (\kind' -> call "kindedTV" [variableName scope (R.tyVarBinderName tyVarBinder), kind']) <$> go scope kind
    withoutTypeAnnotations ty =
      case ty of
        R.TSourceSpan _ inner -> withoutTypeAnnotations inner
        _ -> ty
    variableName scope text = maybe (dynamicName text) id (Map.lookup text scope)

-- | The expressions for the names of type variables, from the variables of
-- the new expression that hold these names.
typeVariableScope :: [(Text, Text)] -> Map Text Expr
typeVariableScope variables = Map.fromList [(name, EVar (mkName Nothing NameVarId variable)) | (name, variable) <- variables]

-- | Bind a variable of the new expression to a name from @newName@:
-- @newName "a" >>= \variable -> rest@.
bindFreshName :: (Text, Text) -> Expr -> Expr
bindFreshName (name, variable) rest =
  EApp
    (EApp (EVar (mkName (Just quoteBaseAlias) NameVarSym ">>=")) (EParen (call "newName" [stringLiteral name])))
    (EParen (ELambdaPats [PVar (mkUnqualifiedName NameVarId variable)] rest))

-- | The syntax tree of a binder of an invisible forall, with its
-- specificity and its kind.
quotedInvisibleBinder :: Set Text -> QuoteBinders -> R.TyVarBinder -> QuoteM Expr
quotedInvisibleBinder dynamic binders tyVarBinder =
  case R.tyVarBinderKind tyVarBinder of
    Nothing -> pure (call "plainInvisTV" [name, invisibleSpecificity tyVarBinder])
    Just kind -> (\kind' -> call "kindedInvisTV" [name, invisibleSpecificity tyVarBinder, kind']) <$> quotedType dynamic binders kind
  where
    name = typeVariableName binders (R.tyVarBinderName tyVarBinder)

-- | The syntax tree of the specificity of a binder of an invisible forall.
invisibleSpecificity :: R.TyVarBinder -> Expr
invisibleSpecificity tyVarBinder =
  libraryConstructor $
    case R.tyVarBinderSpecificity tyVarBinder of
      TyVarBInferred -> "InferredSpec"
      TyVarBSpecified -> "SpecifiedSpec"

-- | The body of each expression splice, typed expression splice, type
-- splice, and pattern splice of a quote body, in source order. A splice in
-- the body of a splice is not in the result.
quoteSplices :: (Data syntax) => syntax -> [Expr]
quoteSplices = go
  where
    go :: forall value. (Data value) => value -> [Expr]
    go value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            ETHSplice body -> [body]
            ETHTypedSplice body -> [body]
            _ -> concat (gmapQ go value)
        Nothing ->
          case eqT @value @Type of
            Just Refl ->
              case value of
                TSplice body -> [body]
                _ -> concat (gmapQ go value)
            Nothing ->
              case eqT @value @Pattern of
                Just Refl ->
                  case value of
                    PSplice body -> [body]
                    _ -> concat (gmapQ go value)
                Nothing -> concat (gmapQ go value)

-- | The syntax tree of a splice in a quote: the body of the splice itself.
-- The state has the parsed splice bodies, and the first one is the body of
-- this splice. A quote in the body also changes, with the binders of the
-- quote that contains the splice.
spliced :: Set Text -> QuoteBinders -> R.Expr -> QuoteM Expr
spliced dynamic binders resolvedBody =
  StateT $ \case
    body : rest -> Right (EParen (desugarQuotes dynamic binders body resolvedBody), rest)
    [] -> Left "a splice"

-- | Whether a resolved syntax tree uses or binds an entity of the set.
usesEntity :: (RWalk.Walkable syntax) => Set Entity -> syntax -> Bool
usesEntity entities syntax
  | Set.null entities = False
  | otherwise = any (`Set.member` entities) (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkName = visitName, RWalk.walkUnqualifiedName = visitBinder}) syntax)
  where
    visitName children name = RWalk.collected (maybeToList (R.resolvedNameEntity name)) *> children name
    visitBinder children binder = RWalk.collected (maybeToList (R.resolvedBinderEntity binder)) *> children binder

-- | Whether the body of a typed quote in a splice body uses a name that
-- only the module of the splice has: a top-level name of that module, a
-- variable that a local binder around the splice can bind, or a name that
-- does not resolve because a declaration splice above declares it. The
-- compiler runs the splice in a different module, before it compiles the
-- module of the splice. Thus, that body cannot be in the splice body. The
-- type checker checks the result of the splice at the splice.
usesNameOfSplice :: (RWalk.Walkable syntax) => Set Text -> QuoteBinders -> syntax -> Bool
usesNameOfSplice dynamic binders syntax =
  case quoteSpliceHome binders of
    Nothing -> False
    Just home -> or (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkName = visitName home, RWalk.walkExpr = visitExpr, RWalk.walkType = visitType}) syntax)
  where
    visitName home children name =
      RWalk.collected [R.resolvedNameOrigin name == Just home || (isJust (R.resolvedNameOrigin name) && isDynamicResolvedName dynamic name)] *> children name
    visitExpr children expr =
      case expr of
        R.EVar name -> RWalk.collected [isUnresolved name] *> children expr
        _ -> children expr
    visitType children ty =
      case ty of
        R.TCon name _ -> RWalk.collected [isUnresolved name] *> children ty
        _ -> children ty
    isUnresolved name = isNothing (R.resolvedNameEntity name) && isNothing (R.nameQualifier name)

-- | The binders that are in scope in a part of a quote.
data QuoteBinders = QuoteBinders
  { -- | The binders that the quotes around a syntax tree bind. The value is
    -- true for a binder that has a name from @newName@.
    quoteEntities :: !(Map Entity Bool),
    -- | The type variables that can be in scope from a declaration or a
    -- pattern of the quote around the syntax tree. A signature does not
    -- quantify these variables.
    quoteScopedTypeVariables :: !(Set Text),
    -- | The type variables of the class head or the instance head around the
    -- syntax tree, with the variables of the new expression that hold their
    -- names from @newName@.
    quoteTypeVariableNames :: !(Map Text Expr),
    -- | The fields of the constructors that the quote declares, by their
    -- text. The use of a field in a construction or in a pattern has no
    -- entity.
    quoteFields :: !(Map Text LocalId),
    -- | The package and the module of the splice, for a quote in a splice
    -- body.
    quoteSpliceHome :: !(Maybe (PackageId, Text))
  }

instance Semigroup QuoteBinders where
  left <> right =
    QuoteBinders
      { quoteEntities = quoteEntities left <> quoteEntities right,
        quoteScopedTypeVariables = quoteScopedTypeVariables left <> quoteScopedTypeVariables right,
        quoteTypeVariableNames = quoteTypeVariableNames left <> quoteTypeVariableNames right,
        quoteFields = quoteFields left <> quoteFields right,
        quoteSpliceHome = quoteSpliceHome left <|> quoteSpliceHome right
      }

instance Monoid QuoteBinders where
  mempty = QuoteBinders Map.empty Set.empty Map.empty Map.empty Nothing

-- | The name of a type variable of a declaration quote: the variable that
-- holds the name of a variable of a head, or a name with no module.
typeVariableName :: QuoteBinders -> Text -> Expr
typeVariableName binders text = fromMaybe (dynamicName text) (Map.lookup text (quoteTypeVariableNames binders))

quoteBinder :: Entity -> QuoteBinders -> Maybe Bool
quoteBinder entity = Map.lookup entity . quoteEntities

-- | The name of an occurrence of a binder of a quote: the variable that
-- 'withNewNames' binds, or a name with no module.
quoteBinderName :: Entity -> R.Name -> QuoteBinders -> Expr
quoteBinderName entity name binders =
  case entity of
    EntityLocal local | Just True <- quoteBinder entity binders -> newNameVariable local
    _ -> dynamicName (R.nameText name)

-- | The name of a field of a constructor that the quote declares.
quoteFieldName :: QuoteBinders -> R.Name -> Expr
quoteFieldName binders name =
  maybe (dynamicName (R.nameText name)) newNameVariable (Map.lookup (R.nameText name) (quoteFields binders))

isQuoteBinder :: Entity -> QuoteBinders -> Bool
isQuoteBinder entity = Map.member entity . quoteEntities

-- | The local binders of a resolved syntax tree.
--
-- As in GHC, a variable that a pattern of an expression binds gets a name
-- from @newName@ each time the quote runs. Thus, a function can call
-- itself in a splice of its quote, and each level binds a different
-- variable. Such a variable is a parameter of a lambda expression or of a
-- function, or a variable of a case alternative or of a statement.
-- A variable that the pattern of a pattern binding binds keeps its name
-- with no module. The code outside a declaration quote can refer to such
-- a variable.
--
-- In GHC, each binder of a declaration quote has a different unique number.
-- Thus, the type and the constructor of @newtype T a = T a@ have different
-- names. The package singletons-th gives a promoted constructor as 'ConT'
-- with the name of the constructor, and only the unique number tells the two
-- apart. Here, a data constructor with the text of a type of the quote gets a
-- name from @newName@. A record field also gets a name from @newName@. The
-- package structs gives a function the name of a field, and uses it below a
-- variable from @newName@ with the same text. The conversion of the splice
-- result removes the unique number, see "Aihc.Th.Convert".
localBinders :: (RWalk.Walkable syntax) => syntax -> QuoteBinders
localBinders syntax = localBindersWith (newNameBinders syntax) syntax

-- | 'localBinders' with the variables that get a name from @newName@.
localBindersWith :: (RWalk.Walkable syntax) => [(Entity, Text)] -> syntax -> QuoteBinders
localBindersWith named syntax =
  mempty
    { quoteEntities = Map.fromSet (`Set.member` newNames) binders,
      quoteFields = Map.mapMaybe id (Map.fromListWith (\_ _ -> Nothing) [(text, Just local) | (EntityLocal local, text) <- fieldBinders syntax])
    }
  where
    binders = Set.fromList (RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkUnqualifiedName = visit})) syntax)
    newNames = Set.fromList (map fst named)
    visit children binder =
      case R.resolvedBinderEntity binder of
        Just entity@(EntityLocal _) -> RWalk.collected [entity] *> children binder
        _ -> children binder

-- | The variables of a resolved syntax tree that get a name from
-- @newName@, with their text, in source order. 'localBinders' tells which
-- variables these are.
newNameBinders :: (RWalk.Walkable syntax) => syntax -> [(Entity, Text)]
newNameBinders syntax = filter ((`Set.notMember` kept) . fst) (patternVariables syntax) <> filter ((`elem` typeNames) . snd) constructors <> fieldBinders syntax
  where
    constructors = RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDataConDecl = visitConstructor})) syntax
    visitConstructor children dataCon = RWalk.collected (concatMap localBinder (declaredBinders dataCon)) *> children dataCon
    declaredBinders dataCon =
      case dataCon of
        R.PrefixCon _ _ name _ -> [name]
        R.InfixCon _ _ _ name _ -> [name]
        R.RecordCon _ _ name _ -> [name]
        R.GadtCon _ _ names _ -> names
        _ -> []
    typeNames = RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDecl = visitTypeDecl})) syntax
    visitTypeDecl children decl = RWalk.collected (typeName decl) *> children decl
    typeName decl =
      case decl of
        R.DeclData dataDecl -> [headText (R.dataDeclHead dataDecl)]
        R.DeclNewtype newtypeDecl -> [headText (R.newtypeDeclHead newtypeDecl)]
        R.DeclTypeSyn synonym -> [headText (R.typeSynHead synonym)]
        R.DeclClass classDecl -> [headText (R.classDeclHead classDecl)]
        _ -> []
    headText = R.unqualifiedNameText . R.binderHeadName
    kept = Set.fromList (map fst (RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDecl = visitDecl, RWalk.walkClassDeclItem = visitClassItem, RWalk.walkInstanceDeclItem = visitInstanceItem})) syntax))
    visitDecl children decl =
      case decl of
        R.DeclValue valueDecl -> keptVariables valueDecl *> children decl
        _ -> children decl
    -- A method with no argument, as in @(<>) = (++)@, is also a pattern
    -- binding. Its name must agree with the name in the class.
    visitClassItem children item =
      case item of
        R.ClassItemDefault valueDecl -> keptVariables valueDecl *> children item
        _ -> children item
    visitInstanceItem children item =
      case item of
        R.InstanceItemBind valueDecl -> keptVariables valueDecl *> children item
        _ -> children item
    keptVariables valueDecl =
      case valueDecl of
        R.PatternBind _ pattern' _ -> RWalk.collected (patternVariables pattern')
        _ -> pure ()

-- | The variables of a pattern quote that get a name from @newName@: the
-- variables that an expression in a view pattern binds. As in GHC, the
-- variables of the pattern itself keep their names with no module, so the
-- code around the pattern can refer to them.
patternNewNameBinders :: R.Pattern -> [(Entity, Text)]
patternNewNameBinders pattern' = filter ((`Set.notMember` own) . fst) (newNameBinders pattern')
  where
    own = Set.fromList (map fst (variablesOfPatterns (const pure) pattern'))

-- | The variables that the patterns of a syntax tree bind, with their
-- text, in source order.
patternVariables :: (RWalk.Walkable tree) => tree -> [(Entity, Text)]
patternVariables = variablesOfPatterns visitExpr
  where
    -- As in GHC, a variable of a pattern quote keeps its name with no
    -- module.
    visitExpr children expr =
      case expr of
        R.ETHPatQuote _ -> pure expr
        _ -> children expr

variablesOfPatterns :: (RWalk.Walkable tree) => (forall f. (Applicative f) => (R.Expr -> f R.Expr) -> R.Expr -> f R.Expr) -> tree -> [(Entity, Text)]
variablesOfPatterns visitExpr = RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkPattern = visitPattern, RWalk.walkExpr = visitExpr}))
  where
    visitPattern children pattern' =
      case pattern' of
        R.PVar binder -> RWalk.collected (localBinder binder) *> children pattern'
        R.PAs binder _ -> RWalk.collected (localBinder binder) *> children pattern'
        _ -> children pattern'

-- | The entity and the text of a binder, if the binder is local.
localBinder :: R.UnqualifiedName -> [(Entity, Text)]
localBinder binder =
  case R.resolvedBinderEntity binder of
    Just entity@(EntityLocal _) -> [(entity, R.unqualifiedNameText binder)]
    _ -> []

-- | The record fields that the constructors of a syntax tree declare. Two
-- constructors of a type can have the same field.
fieldBinders :: (RWalk.Walkable syntax) => syntax -> [(Entity, Text)]
fieldBinders syntax = Map.toList (Map.fromList (RWalk.runCollect (RWalk.walk (quoteLevel RWalk.idWalk {RWalk.walkDataConDecl = visit})) syntax))
  where
    visit children dataCon = RWalk.collected (concatMap localBinder (concatMap R.fieldNames (fields dataCon))) *> children dataCon
    fields dataCon =
      case dataCon of
        R.RecordCon _ _ _ found -> found
        R.GadtCon _ _ _ (R.GadtRecordBody found _) -> found
        _ -> []

-- | Do not go into the splices of a quote. The body of a splice is code of
-- the level outside the quote. Thus, a binder in the body is not a binder of
-- the quote: a nested quote that uses it gets its value with @lift@. A
-- nested quote in the body finds its own binders.
quoteLevel :: (Applicative f) => RWalk.Walk f -> RWalk.Walk f
quoteLevel visitor =
  visitor
    { RWalk.walkExpr = \children expr ->
        case expr of
          R.ETHSplice _ -> pure expr
          R.ETHTypedSplice _ -> pure expr
          _ -> RWalk.walkExpr visitor children expr,
      RWalk.walkPattern = \children pattern' ->
        case pattern' of
          R.PSplice _ -> pure pattern'
          _ -> RWalk.walkPattern visitor children pattern',
      RWalk.walkType = \children ty ->
        case ty of
          R.TSplice _ -> pure ty
          _ -> RWalk.walkType visitor children ty,
      RWalk.walkDecl = \children decl ->
        case decl of
          R.DeclSplice _ -> pure decl
          _ -> RWalk.walkDecl visitor children decl
    }

-- | The variable of the new expression that has the name from @newName@
-- of a binder.
newNameVariable :: LocalId -> Expr
newNameVariable local = EVar (mkName Nothing NameVarId (newNameVariableText local))

newNameVariableText :: LocalId -> Text
newNameVariableText local = "aihcQuoteName" <> T.pack (show (localIdUnique local))

-- | Get a name from @newName@ for each variable of the list, and
-- bind the names around the new expression of a quote:
-- @newName "x" >>= \variable -> rest@.
withNewNames :: [(Entity, Text)] -> Expr -> Expr
withNewNames named body = foldr bind body [(text, local) | (EntityLocal local, text) <- named]
  where
    bind (text, local) rest =
      EApp
        (EApp (EVar (mkName (Just quoteBaseAlias) NameVarSym ">>=")) (EParen (call "newName" [stringLiteral text])))
        (EParen (ELambdaPats [PVar (mkUnqualifiedName NameVarId (newNameVariableText local))] rest))

-- | The expression that builds the syntax tree of a resolved quote body.
-- The set has the binders of the quote. The state has the splice bodies of
-- the parsed form of the quote: the new expression takes each splice body
-- from there, so it has no annotation of the resolver.
quoted :: Set Text -> QuoteBinders -> R.Expr -> QuoteM Expr
quoted dynamic binders = go
  where
    go expr =
      case expr of
        R.ESourceSpan _ inner -> go inner
        R.EParen inner -> go inner
        R.EVar name -> variable name
        R.EInt _ number TInteger _ -> pure (literal "integerL" (integer number))
        R.EInt _ number TIntHash _ -> pure (literal "intPrimL" (integer number))
        R.EInt _ number TWordHash _ -> pure (literal "wordPrimL" (integer number))
        -- The value of a fractional literal is its source text, as a
        -- literal of the type @Rational@.
        R.EFloat _ value floatType source -> pure (literal (fractionalLiteralFunction floatType) (rationalExpression value source))
        R.ECharHash _ char _ -> pure (literal "charPrimL" (EChar char (T.pack (show char))))
        R.EStringHash _ string _ -> pure (literal "stringPrimL" (byteList string))
        R.EOverloadedLabel _ label _ -> pure (call "labelE" [stringLiteral label])
        -- Template Haskell keeps the name of an implicit parameter with no
        -- question mark.
        R.EImplicitParam name -> pure (call "implicitParamVarE" [stringLiteral (T.dropWhile (== '?') name)])
        R.EStatic _ inner -> (\inner' -> call "staticE" [inner']) <$> go inner
        R.ETypeSyntax _ ty -> (\ty' -> call "typeE" [ty']) <$> quotedType dynamic binders ty
        -- A pragma in an expression, as @SCC@, has no syntax tree in
        -- Template Haskell. The quote gives the expression in it.
        R.EPragma _ inner -> go inner
        R.EUnboxedSum alternative' arity inner -> (\inner' -> call "unboxedSumE" [inner', integer (toInteger alternative' + 1), integer (toInteger arity)]) <$> go inner
        R.ETuple _ Unboxed fields -> (\fields' -> call "unboxedTupE" [EList fields']) <$> mapM optionalField fields
        R.ELambdaCases alternatives -> (\alternatives' -> call "lamCasesE" [EList alternatives']) <$> mapM lambdaCasesAlternative alternatives
        R.EListCompParallel body branches -> do
          body' <- go body
          branches' <- mapM (mapM (quotedCompStatement dynamic binders)) branches
          pure (call "compE" [EList [call "parS" [EList (map EList branches')], call "noBindS" [body']]])
        R.EGetField _ record field -> (\record' -> call "getFieldE" [record', stringLiteral (R.nameText field)]) <$> go record
        R.EGetFieldProjection _ (field : fields) -> pure (call "projectionE" [nonEmpty (map (stringLiteral . R.nameText) (field : fields))])
        R.ENegate _ inner
          | R.EInt _ number TInteger _ <- withoutAnnotations inner -> pure (literal "integerL" (integer (negate number)))
        -- GHC gives @-e@ as the application of @negate@ to @e@.
        R.ENegate negateName inner -> do
          negate' <- variable negateName
          inner' <- go inner
          pure (call "appE" [negate', inner'])
        R.EChar char source -> pure (literal "charL" (EChar char source))
        R.EString _ string _ -> pure (literal "stringL" (stringLiteral string))
        R.EApp function argument -> call "appE" <$> mapM go [function, argument]
        -- A visible type application. The type can have splices too.
        R.ETypeApp function argument -> do
          function' <- go function
          argument' <- quotedType dynamic binders argument
          pure (call "appTypeE" [function', argument'])
        R.EInfix left operator right -> do
          left' <- go left
          operator' <- variable operator
          right' <- go right
          pure (call "infixApp" [left', operator', right'])
        R.ELambdaPats patterns body -> do
          patterns' <- mapM (quotedPattern dynamic binders) patterns
          body' <- go body
          pure (call "lamE" [EList patterns', body'])
        R.ELambdaCase alternatives -> (\alternatives' -> call "lamCaseE" [EList alternatives']) <$> mapM alternative alternatives
        R.EMultiWayIf alternatives -> (\alternatives' -> call "multiIfE" [EList alternatives']) <$> mapM (quotedGuardedRhs dynamic binders) alternatives
        -- The body of a list comprehension is the last statement of the
        -- syntax tree. But the body is before the statements in the
        -- source, so the splices of the body come first.
        R.EListComp body statements -> do
          body' <- go body
          statements' <- mapM (quotedCompStatement dynamic binders) statements
          pure (call "compE" [EList (statements' <> [call "noBindS" [body']])])
        -- An arithmetic sequence of the list type. The form with
        -- OverloadedLists is outside the subset.
        -- With OverloadedLists, GHC gives the same syntax tree.
        R.EArithSeq _ sequence' -> arithmeticSequence sequence'
        -- A tuple without fields is a constructor, as in GHC. The package
        -- th-desugar makes a lambda expression from a tuple section.
        R.ETuple _ Boxed fields
          | all isNothing fields,
            Just name <- builtinDataName (ETuple Boxed (map (const Nothing) fields)) ->
              pure (call "conE" [name])
        -- A tuple section has 'Nothing' for each missing field.
        R.ETuple _ Boxed fields -> (\fields' -> call "tupE" [EList fields']) <$> mapM optionalField fields
        R.EList _ _ elements -> (\elements' -> call "listE" [EList elements']) <$> mapM go elements
        R.EIf _ condition whenTrue whenFalse -> call "condE" <$> mapM go [condition, whenTrue, whenFalse]
        R.ECase scrutinee alternatives -> do
          scrutinee' <- go scrutinee
          alternatives' <- mapM alternative alternatives
          pure (call "caseE" [scrutinee', EList alternatives'])
        -- The resolver gives the selector of each field of a record
        -- update.
        R.ERecordUpd record fields -> do
          record' <- go record
          fields' <- mapM (recordField updateFieldName) fields
          pure (call "recUpdE" [record', EList fields'])
        -- The resolver gives only the constructor of a record construction.
        -- A field selector is in the module of its constructor.
        R.ERecordCon name fields False
          | Just (EntityGlobal global) <- R.resolvedNameEntity name -> do
              fields' <- mapM (recordField (constructionFieldName global)) fields
              pure (call "recConE" [resolvedGlobalName name global, EList fields'])
          -- A constructor that a declaration of the quote binds has fields
          -- that the quote binds too.
          | Just entity@(EntityLocal _) <- R.resolvedNameEntity name,
            isQuoteBinder entity binders -> do
              fields' <- mapM (recordField (Just . quoteFieldName binders)) fields
              pure (call "recConE" [quoteBinderName entity name binders, EList fields'])
        -- A type signature. The type can have splices too.
        R.ETypeSig inner signature -> do
          inner' <- go inner
          signature' <- quotedType dynamic binders signature
          pure (call "sigE" [inner', signature'])
        -- A left section and a right section. GHC gives an infix
        -- application with one operand.
        R.ESectionL left operator -> do
          left' <- go left
          operator' <- variable operator
          pure (call "sectionL" [left', operator'])
        R.ESectionR operator right -> do
          operator' <- variable operator
          right' <- go right
          pure (call "sectionR" [operator', right'])
        R.ETHSplice resolvedBody -> spliced dynamic binders resolvedBody
        R.ELetDecls decls body -> do
          decls' <- quotedDeclarationList dynamic binders decls
          body' <- go body
          pure (withDeclarations decls' (\decls'' -> call "letE" [decls'', body']))
        R.EDo statements flavor -> (\statements' -> call function [qualifier, EList statements']) <$> mapM statement statements
          where
            (function, qualifier) =
              case flavor of
                DoPlain -> ("doE", maybeConstructor "Nothing")
                DoMdo -> ("mdoE", maybeConstructor "Nothing")
                DoQualified name -> ("doE", EApp (maybeConstructor "Just") (EApp (libraryConstructor "ModName") (stringLiteral name)))
                DoQualifiedMdo name -> ("mdoE", EApp (maybeConstructor "Just") (EApp (libraryConstructor "ModName") (stringLiteral name)))
        -- The body of @$$e@ has the type @Code m t@. The syntax tree of
        -- the splice is the syntax tree of that code.
        R.ETHTypedSplice resolvedBody -> (\body -> call "unTypeCode" [body]) <$> spliced dynamic binders resolvedBody
        _ -> notInSubset ("the expression " <> constructorText expr)
    arithmeticSequence sequence' =
      case sequence' of
        R.ArithSeqSourceSpan _ inner -> arithmeticSequence inner
        R.ArithSeqFrom _ from -> call "fromE" <$> mapM go [from]
        R.ArithSeqFromThen _ from next -> call "fromThenE" <$> mapM go [from, next]
        R.ArithSeqFromTo _ from to -> call "fromToE" <$> mapM go [from, to]
        R.ArithSeqFromThenTo _ from next to -> call "fromThenToE" <$> mapM go [from, next, to]
    -- A statement of a do expression.
    statement stmt =
      case stmt of
        R.DoSourceSpan _ inner -> statement inner
        R.DoRecKnot _ inner -> statement inner
        R.DoBind _ pattern' body -> do
          pattern'' <- quotedPattern dynamic binders pattern'
          body' <- go body
          pure (call "bindS" [pattern'', body'])
        R.DoLetDecls decls -> (`withDeclarations` (\decls' -> call "letS" [decls'])) <$> quotedDeclarationList dynamic binders decls
        R.DoExpr _ body -> (\body' -> call "noBindS" [body']) <$> go body
        R.DoRecStmt _ statements -> (\statements' -> call "recS" [EList statements']) <$> mapM statement statements
    recordField fieldName field = do
      name <- maybe (notInSubset ("the field " <> R.nameText (R.recordFieldName field))) pure (fieldName (R.recordFieldName field))
      value <- go (R.recordFieldValue field)
      pure (call "fieldExp" [name, value])
    updateFieldName name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) -> Just (call "mkNameG_v" (globalNameParts global))
        Just entity | isQuoteBinder entity binders -> Just (quoteBinderName entity name binders)
        _ -> Nothing
    constructionFieldName constructor name =
      Just (call "mkNameG_v" (map stringLiteral [packageIdText (globalNamePackage constructor), globalNameModule constructor, R.nameText name]))
    optionalField = maybe (pure (maybeConstructor "Nothing")) (fmap (EApp (maybeConstructor "Just")) . go)
    -- An alternative of @\\cases@, with its patterns.
    lambdaCasesAlternative (R.LambdaCaseAlt _ patterns rhs) = do
      patterns' <- mapM (quotedPattern dynamic binders) patterns
      (body, locals) <- quotedRhs dynamic binders rhs
      pure (withDeclarations locals (\locals' -> call "clause" [EList patterns', body, locals']))
    -- An alternative of a case expression or a lambda case, with its
    -- guards and its where clause.
    alternative (R.CaseAlt _ pattern' rhs) = do
      pattern'' <- quotedPattern dynamic binders pattern'
      (body, locals) <- quotedRhs dynamic binders rhs
      pure (withDeclarations locals (\locals' -> call "match" [pattern'', body, locals']))
    variable name =
      maybe (notInSubset ("the name " <> R.nameText name)) pure (variableExpression name)
    variableExpression name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global)
          | isDynamicResolvedName dynamic name -> Just (call "varE" [dynamicName (R.nameText name)])
          | otherwise -> Just (call (builder (R.nameType name)) [resolvedGlobalName name global])
        -- A constructor that a declaration of the quote binds is a
        -- constructor of the syntax tree too.
        Just entity@(EntityLocal _)
          | isQuoteBinder entity binders -> Just (call (builder (R.nameType name)) [quoteBinderName entity name binders])
          | otherwise -> Just (call "lift" [EVar (mkName (R.nameQualifier name) (R.nameType name) (R.nameText name))])
        -- The resolver accepts a variable or a constructor that is not in
        -- scope in a quote. As in GHC, the name becomes an unbound variable
        -- of the syntax tree.
        Nothing
          | isNothing (R.nameQualifier name) ->
              Just (call "unboundVarE" [dynamicName (R.nameText name)])
        _ -> Nothing

-- | The expression that builds the syntax tree of a resolved pattern in a
-- quote. A variable of the pattern becomes a name with no module. A splice
-- in the pattern gives its body, as in an expression. The sets and the
-- state are the same as for 'quoted'.
quotedPattern :: Set Text -> QuoteBinders -> R.Pattern -> QuoteM Expr
quotedPattern dynamic binders = go
  where
    go pattern' =
      case pattern' of
        R.PSourceSpan _ inner -> go inner
        R.PParen inner -> go inner
        R.PVar binder -> pure (call "varP" [patternBinderName binder])
        R.PWildcard -> pure (library "wildP")
        R.PLit _ literal' -> maybe (notInSubset ("the literal pattern " <> constructorText literal')) pure (patternLiteral False literal')
        -- GHC gives a negative literal pattern the negative value.
        R.PNegLit _ literal' -> maybe (notInSubset ("the literal pattern " <> constructorText literal')) pure (patternLiteral True literal')
        R.PTuple Unboxed fields -> (\fields' -> call "unboxedTupP" [EList fields']) <$> mapM go fields
        R.PUnboxedSum alternative' arity inner -> (\inner' -> call "unboxedSumP" [inner', integer (toInteger alternative' + 1), integer (toInteger arity)]) <$> go inner
        R.PView view inner -> (\view' inner' -> call "viewP" [view', inner']) <$> quoted dynamic binders view <*> go inner
        R.POr (first : rest) -> (\patterns -> call "orP" [nonEmpty patterns]) <$> mapM go (first : rest)
        R.PTypeSyntax _ ty -> (\ty' -> call "typeP" [ty']) <$> quotedType dynamic binders ty
        -- An invisible binder @\@a@ is the invisible pattern of a type
        -- variable.
        R.PTypeBinder tyVarBinder -> do
          let variable = call "varT" [typeVariableName binders (R.tyVarBinderName tyVarBinder)]
          ty <- case R.tyVarBinderKind tyVarBinder of
            Nothing -> pure variable
            Just kind -> (\kind' -> call "sigT" [variable, kind']) <$> quotedType dynamic binders kind
          pure (call "invisP" [ty])
        -- A constructor pattern with type arguments.
        R.PCon name types@(_ : _) arguments -> do
          constructor <- maybe (notInSubset ("the constructor " <> R.nameText name)) pure (constructorName name)
          types' <- mapM (quotedType dynamic binders) types
          arguments' <- mapM go arguments
          pure (call "conP" [constructor, EList types', EList arguments'])
        -- A built-in constructor with its arguments, as @(,) a b@ or @[]@.
        R.PBuiltinCon builtin types arguments
          | Just constructor <- builtinConstructorName builtin -> do
              types' <- mapM (quotedType dynamic binders) types
              arguments' <- mapM go arguments
              pure (call "conP" [constructor, EList types', EList arguments'])
        -- A record pattern. The field names are in the module of the
        -- constructor. A wildcard has no syntax tree in Template Haskell.
        R.PRecord name fields False
          | Just (EntityGlobal global) <- R.resolvedNameEntity name -> record (resolvedGlobalName name global) (\field -> call "mkNameG_v" (map stringLiteral [packageIdText (globalNamePackage global), globalNameModule global, R.nameText field])) fields
          | Just entity@(EntityLocal _) <- R.resolvedNameEntity name -> record (quoteBinderName entity name binders) (quoteFieldName binders) fields
        R.PTuple Boxed fields -> (\fields' -> call "tupP" [EList fields']) <$> mapM go fields
        -- A constructor pattern with no type arguments.
        R.PCon name [] arguments
          | Just (EntityGlobal global) <- R.resolvedNameEntity name ->
              (\arguments' -> call "conP" [resolvedGlobalName name global, EList [], EList arguments']) <$> mapM go arguments
          -- A local constructor is a constructor that a declaration of the
          -- quote binds.
          | Just entity@(EntityLocal _) <- R.resolvedNameEntity name ->
              (\arguments' -> call "conP" [quoteBinderName entity name binders, EList [], EList arguments']) <$> mapM go arguments
        R.PInfix left name right -> do
          constructor <- maybe (notInSubset ("the constructor " <> R.nameText name)) pure (constructorName name)
          left' <- go left
          right' <- go right
          pure (call "infixP" [left', constructor, right'])
        -- With OverloadedLists, GHC gives the same syntax tree.
        R.PList _ elements -> (\elements' -> call "listP" [EList elements']) <$> mapM go elements
        R.PAs binder inner -> (\inner' -> call "asP" [patternBinderName binder, inner']) <$> go inner
        R.PStrict inner -> (\inner' -> call "bangP" [inner']) <$> go inner
        R.PIrrefutable inner -> (\inner' -> call "tildeP" [inner']) <$> go inner
        R.PTypeSig inner signature -> do
          inner' <- go inner
          signature' <- quotedType dynamic binders signature
          pure (call "sigP" [inner', signature'])
        R.PSplice resolvedBody -> spliced dynamic binders resolvedBody
        _ -> notInSubset ("the pattern " <> constructorText pattern')
    patternBinderName binder =
      case R.resolvedBinderEntity binder of
        Just entity@(EntityLocal local) | Just True <- quoteBinder entity binders -> newNameVariable local
        _ -> dynamicName (R.unqualifiedNameText binder)
    record constructor fieldName fields = do
      fields' <- mapM (\field -> (\value -> call "fieldPat" [fieldName (R.recordFieldName field), value]) <$> go (R.recordFieldValue field)) fields
      pure (call "recP" [constructor, EList fields'])
    -- The name of a constructor: a top-level constructor, or a constructor
    -- that a declaration of the quote binds.
    constructorName name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) -> Just (resolvedGlobalName name global)
        Just entity@(EntityLocal _) -> Just (quoteBinderName entity name binders)
        Just EntitySyntax -> Nothing
        Nothing -> Nothing

-- | The syntax tree of a right side: the body and the declarations of the
-- where clause. A guard can be a Boolean expression, a pattern guard, or a
-- let guard. The sets and the state are the same as for 'quoted'.
quotedRhs :: Set Text -> QuoteBinders -> R.Rhs R.Expr -> QuoteM (Expr, QuotedDeclarations)
quotedRhs dynamic binders rhs =
  case rhs of
    R.UnguardedRhs _ body locals -> do
      body' <- quoted dynamic binders body
      locals' <- whereDeclarations locals
      pure (call "normalB" [body'], locals')
    R.GuardedRhss _ alternatives locals -> do
      alternatives' <- mapM (quotedGuardedRhs dynamic binders) alternatives
      locals' <- whereDeclarations locals
      pure (call "guardedB" [EList alternatives'], locals')
  where
    whereDeclarations = maybe (pure (QuotedDeclarations [] [])) (quotedDeclarationList dynamic binders)

-- | The syntax tree of one guarded alternative. As in GHC, one Boolean
-- guard is a normal guard, and other guards are a list of statements.
quotedGuardedRhs :: Set Text -> QuoteBinders -> R.GuardedRhs R.Expr -> QuoteM Expr
quotedGuardedRhs dynamic binders (R.GuardedRhs _ guards body) =
  case map withoutGuardAnnotations guards of
    [R.GuardExpr condition] -> do
      condition' <- quoted dynamic binders condition
      body' <- quoted dynamic binders body
      pure (call "normalGE" [condition', body'])
    guards' -> do
      statements <- mapM qualifier guards'
      body' <- quoted dynamic binders body
      pure (call "patGE" [EList statements, body'])
  where
    qualifier guard =
      case guard of
        R.GuardSourceSpan _ inner -> qualifier inner
        R.GuardExpr condition -> (\condition' -> call "noBindS" [condition']) <$> quoted dynamic binders condition
        R.GuardPat pattern' value -> do
          pattern'' <- quotedPattern dynamic binders pattern'
          value' <- quoted dynamic binders value
          pure (call "bindS" [pattern'', value'])
        R.GuardLet decls -> (`withDeclarations` (\decls' -> call "letS" [decls'])) <$> quotedDeclarationList dynamic binders decls
    withoutGuardAnnotations guard =
      case guard of
        R.GuardSourceSpan _ inner -> withoutGuardAnnotations inner
        _ -> guard

-- | The syntax tree of a statement of a list comprehension. A statement of
-- TransformListComp is outside the subset. The sets and the state are the
-- same as for 'quoted'.
quotedCompStatement :: Set Text -> QuoteBinders -> R.CompStmt -> QuoteM Expr
quotedCompStatement dynamic binders statement =
  case statement of
    R.CompSourceSpan _ inner -> quotedCompStatement dynamic binders inner
    R.CompGen pattern' value -> do
      pattern'' <- quotedPattern dynamic binders pattern'
      value' <- quoted dynamic binders value
      pure (call "bindS" [pattern'', value'])
    R.CompGuard condition -> (\condition' -> call "noBindS" [condition']) <$> quoted dynamic binders condition
    R.CompLetDecls decls -> (`withDeclarations` (\decls' -> call "letS" [decls'])) <$> quotedDeclarationList dynamic binders decls
    _ -> notInSubset ("the comprehension statement " <> constructorText statement)

-- | The expression that builds the syntax trees of a resolved declaration
-- quote body. The subset has value bindings, type signatures, standalone
-- kind signatures, instances with no pragmas, standalone deriving declarations with no pragmas, type
-- instances, and inline pragmas.
-- A binder of a declaration, also of a method of an instance, becomes a
-- name with no module. Thus, the declarations
-- of the result bind the names as they are written in the quote.
--
-- The sets and the state are the same as for 'quoted'.
quotedDeclarations :: Set Text -> QuoteBinders -> [R.Decl] -> QuoteM Expr
quotedDeclarations dynamic binders decls = (`withDeclarations` (\decls' -> call "sequenceQ" [decls'])) <$> quotedDeclarationList dynamic binders decls

-- | The expressions that build the syntax tree of each declaration of a
-- group. The first part has the type variables that more than one declaration
-- of the group uses, with the variables of the new expression that hold their
-- names from @newName@. See 'withDeclarations'.
data QuotedDeclarations = QuotedDeclarations ![(Text, Text)] ![Expr]

-- | Use the list of the declarations of a group in an expression.
withDeclarations :: QuotedDeclarations -> (Expr -> Expr) -> Expr
withDeclarations (QuotedDeclarations variables decls) use = foldr bindFreshName (use (EList decls)) variables

-- | The expressions that build the syntax tree of each declaration, as
-- 'quotedDeclarations' does.
--
-- As in GHC, a variable of the outer forall of a signature gets a name from
-- @newName@. The variable scopes over the binding, thus the signature and the
-- binding use one name. The package singletons-th makes its own variables with
-- @newName "t"@. It puts the variable @t@ of @forall t. ...@ below a forall
-- that binds such a variable. With no unique number, @t@ would then be a use
-- of the inner variable.
quotedDeclarationList :: Set Text -> QuoteBinders -> [R.Decl] -> QuoteM QuotedDeclarations
quotedDeclarationList dynamic outerBinders decls =
  QuotedDeclarations (map snd signatureVariables) . concat <$> mapM inScope (joinEquations declarationValue R.DeclValue decls)
  where
    inScope decl = do
      let variables = [(name, "aihcQuoteHeadVar" <> T.pack (show index)) | (index, name) <- zip [0 :: Int ..] (Set.toList (headTypeVariables decl))]
          scoped = [variable | (signature, variable) <- signatureVariables, not (Set.disjoint signature (signedNames decl))]
          declBinders = mempty {quoteScopedTypeVariables = declarationTypeVariables decls decl, quoteTypeVariableNames = typeVariableScope (scoped <> variables)}
      map (\expression -> foldr bindFreshName expression variables) <$> quotedDeclaration dynamic (declBinders <> binders) decl
    -- The names of each signature with each variable of its outer forall.
    signatureVariables =
      zipWith
        (\variable (names, name) -> (names, (name, variable)))
        freeVariables
        [(names, name) | decl <- decls, Just (names, tyVars) <- [signatureForall decl], name <- tyVars]
    -- The names of the scopes around the group are different.
    freeVariables = filter (`notElem` outerVariables) ["aihcQuoteSigVar" <> T.pack (show index) | index <- [0 :: Int ..]]
    outerVariables = [nameText name | EVar name <- Map.elems (quoteTypeVariableNames outerBinders)]
    signatureForall decl =
      case decl of
        R.DeclSourceSpan _ inner -> signatureForall inner
        R.DeclError _ inner -> signatureForall inner
        R.DeclTypeSig names ty -> (,) (Set.fromList (map R.unqualifiedNameText names)) <$> outerForall ty
        _ -> Nothing
    outerForall ty =
      case ty of
        R.TSourceSpan _ inner -> outerForall inner
        R.TParen inner -> outerForall inner
        R.TForall (R.ForallTelescope ForallInvisible tyVars) _ -> Just (map R.tyVarBinderName tyVars)
        _ -> Nothing
    signedNames decl =
      case decl of
        R.DeclSourceSpan _ inner -> signedNames inner
        R.DeclError _ inner -> signedNames inner
        R.DeclTypeSig names _ -> Set.fromList (map R.unqualifiedNameText names)
        R.DeclValue valueDecl -> valueBoundNames valueDecl
        _ -> Set.empty
    -- The head of a type family is a type in the resolved syntax, not a
    -- binder. Thus the binders of the quote do not have it.
    binders = outerBinders <> mempty {quoteEntities = Map.fromList [(entity, False) | entity <- concatMap familyHeads decls]}
    familyHeads decl =
      case decl of
        R.DeclSourceSpan _ inner -> familyHeads inner
        R.DeclError _ inner -> familyHeads inner
        R.DeclTypeFamilyDecl familyDecl -> familyHead familyDecl
        R.DeclClass classDecl -> concatMap classFamilyHeads (R.classDeclItems classDecl)
        _ -> []
    classFamilyHeads item =
      case item of
        R.ClassItemSourceSpan _ inner -> classFamilyHeads inner
        R.ClassItemError _ inner -> classFamilyHeads inner
        R.ClassItemTypeFamilyDecl familyDecl -> familyHead familyDecl
        _ -> []
    familyHead familyDecl =
      case withoutTypeSpan (R.typeFamilyDeclHead familyDecl) of
        R.TCon name _ | Just entity@(EntityLocal _) <- R.resolvedNameEntity name -> [entity]
        R.TInfix _ name _ _ | Just entity@(EntityLocal _) <- R.resolvedNameEntity name -> [entity]
        _ -> []

-- | A type without the source spans at its head.
withoutTypeSpan :: R.Type -> R.Type
withoutTypeSpan ty =
  case ty of
    R.TSourceSpan _ inner -> withoutTypeSpan inner
    R.TParen inner -> withoutTypeSpan inner
    _ -> ty

-- | The value binding of a declaration.
declarationValue :: R.Decl -> Maybe R.ValueDecl
declarationValue decl =
  case decl of
    R.DeclSourceSpan _ inner -> declarationValue inner
    R.DeclError _ inner -> declarationValue inner
    R.DeclValue valueDecl -> Just valueDecl
    _ -> Nothing

-- | The type variables of the head of a class or an instance.
--
-- As in GHC, these variables get names from @newName@. The package
-- singletons-th makes its own variables with @newName "t"@. A variable @t@ of
-- the class with no unique number would then be a use of such a variable.
headTypeVariables :: R.Decl -> Set Text
headTypeVariables decl =
  case decl of
    R.DeclSourceSpan _ inner -> headTypeVariables inner
    R.DeclError _ inner -> headTypeVariables inner
    R.DeclClass classDecl -> Set.fromList (map R.tyVarBinderName (R.binderHeadParams (R.classDeclHead classDecl)))
    R.DeclInstance instanceDecl -> foldMap typeVariables (R.instanceDeclHead instanceDecl : R.instanceDeclContext instanceDecl)
    _ -> Set.empty

-- | The type variables that a declaration of a group can bring into scope
-- for the signatures in it. These are the variables of a class head or an
-- instance head, the variables of the explicit foralls of the signature of
-- the binding or of the methods, and the variables of the patterns in it.
declarationTypeVariables :: [R.Decl] -> R.Decl -> Set Text
declarationTypeVariables decls = go
  where
    go decl =
      case decl of
        R.DeclSourceSpan _ inner -> go inner
        R.DeclError _ inner -> go inner
        R.DeclValue valueDecl -> bodyTypeVariables valueDecl <> foldMap (signatureTypeVariables (valueBoundNames valueDecl)) decls
        R.DeclClass classDecl -> Set.fromList (map R.tyVarBinderName (R.binderHeadParams (R.classDeclHead classDecl))) <> bodyTypeVariables decl <> foldMap forallTypeVariables (itemTypes decl)
        R.DeclInstance instanceDecl -> typeVariables (R.instanceDeclHead instanceDecl) <> bodyTypeVariables decl <> foldMap forallTypeVariables (itemTypes decl)
        _ -> Set.empty
    signatureTypeVariables bound decl =
      case decl of
        R.DeclSourceSpan _ inner -> signatureTypeVariables bound inner
        R.DeclError _ inner -> signatureTypeVariables bound inner
        R.DeclTypeSig names ty | any ((`Set.member` bound) . R.unqualifiedNameText) names -> forallTypeVariables ty
        _ -> Set.empty
    itemTypes = RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkClassDeclItem = visitClassItem, RWalk.walkInstanceDeclItem = visitInstanceItem})
    visitClassItem children item =
      case item of
        R.ClassItemTypeSig _ ty -> item <$ RWalk.collected [ty]
        _ -> children item
    visitInstanceItem children item =
      case item of
        R.InstanceItemTypeSig _ ty -> item <$ RWalk.collected [ty]
        _ -> children item
    bodyTypeVariables :: (RWalk.Walkable syntax) => syntax -> Set Text
    bodyTypeVariables = Set.fromList . RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkPattern = visitPattern, RWalk.walkExpr = visitExpr})
    visitPattern children pattern' = RWalk.collected (Set.toList (patternTypeVariables pattern')) *> children pattern'
    visitExpr children expr =
      case expr of
        R.ETypeSig _ ty -> RWalk.collected (Set.toList (forallTypeVariables ty)) *> children expr
        _ -> children expr
    patternTypeVariables pattern' =
      case pattern' of
        R.PTypeSig _ ty -> typeVariables ty
        R.PTypeSyntax _ ty -> typeVariables ty
        R.PTypeBinder tyVarBinder -> Set.insert (R.tyVarBinderName tyVarBinder) (foldMap typeVariables (R.tyVarBinderKind tyVarBinder))
        R.PCon _ types _ -> foldMap typeVariables types
        R.PBuiltinCon _ types _ -> foldMap typeVariables types
        _ -> Set.empty

-- | The names that a value binding binds.
valueBoundNames :: R.ValueDecl -> Set Text
valueBoundNames valueDecl =
  case valueDecl of
    R.FunctionBind name _ -> Set.singleton (R.unqualifiedNameText name)
    R.PatternBind _ pattern' _ -> Set.fromList (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkPattern = visitBinder}) pattern')
  where
    visitBinder children pattern' =
      case pattern' of
        R.PVar binder -> pattern' <$ RWalk.collected [R.unqualifiedNameText binder]
        R.PAs binder _ -> RWalk.collected [R.unqualifiedNameText binder] *> children pattern'
        _ -> children pattern'

-- | The type variables that a type uses.
typeVariables :: R.Type -> Set Text
typeVariables = Set.fromList . RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkType = visit})
  where
    visit children ty =
      case ty of
        R.TVar name -> ty <$ RWalk.collected [R.unqualifiedNameText name]
        _ -> children ty

-- | The variables that the foralls of a type bind.
forallTypeVariables :: R.Type -> Set Text
forallTypeVariables = Set.fromList . RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkType = visit})
  where
    visit children ty =
      case ty of
        R.TForall telescope _ -> RWalk.collected (map R.tyVarBinderName (R.forallTelescopeBinders telescope)) *> children ty
        _ -> children ty

-- | The variables that a signature quantifies with no forall. A signature
-- with a splice has none here: the type of the splice can use a variable of
-- the signature by its occurrence name.
implicitTypeVariables :: QuoteBinders -> R.Type -> [Text]
implicitTypeVariables binders ty
  | hasSplice = []
  | otherwise = Set.toList (typeVariables ty `Set.difference` (forallTypeVariables ty <> quoteScopedTypeVariables binders))
  where
    hasSplice = or (RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkType = visit}) ty)
    visit children inner =
      case inner of
        R.TSplice _ -> inner <$ RWalk.collected [True]
        _ -> children inner

-- | The expressions that build the syntax tree of one declaration, with the
-- binders that are in scope in it.
quotedDeclaration :: Set Text -> QuoteBinders -> R.Decl -> QuoteM [Expr]
quotedDeclaration dynamic binders = declaration
  where
    declaration decl =
      case decl of
        R.DeclSourceSpan _ inner -> declaration inner
        R.DeclError _ inner -> declaration inner
        R.DeclValue valueDecl -> pure <$> valueDeclaration valueDecl
        R.DeclTypeSig names ty -> signatures names ty
        -- Template Haskell has no syntax for the explicit forall and the
        -- warning of an instance. GHC also leaves them out.
        R.DeclInstance instanceDecl
          | Just overlap <- instanceOverlap (R.instanceDeclPragmas instanceDecl) -> do
              context <- mapM (quotedType dynamic binders) (R.instanceDeclContext instanceDecl)
              instanceHead <- quotedType dynamic binders (R.instanceDeclHead instanceDecl)
              items <- concat <$> mapM instanceItem (joinEquations instanceItemValue R.InstanceItemBind (R.instanceDeclItems instanceDecl))
              pure [call "instanceWithOverlapD" [maybeExpression overlap, call "cxt" [EList context], instanceHead, EList items]]
        R.DeclStandaloneDeriving derivingDecl -> do
              strategy <- traverse derivingStrategy (R.standaloneDerivingStrategy derivingDecl)
              context <- mapM (quotedType dynamic binders) (R.standaloneDerivingContext derivingDecl)
              instanceHead <- quotedType dynamic binders (R.standaloneDerivingHead derivingDecl)
              pure [call "standaloneDerivWithStrategyD" [maybeExpression strategy, call "cxt" [EList context], instanceHead]]
        -- Template Haskell has no syntax for the CTYPE pragma of a data
        -- type or a newtype.
        R.DeclData dataDecl -> do
              context <- mapM (quotedType dynamic binders) (R.dataDeclContext dataDecl)
              (name, parameters) <- typeHead (R.dataDeclHead dataDecl)
              kind <- traverse (quotedType dynamic binders) (R.dataDeclKind dataDecl)
              constructors <- mapM constructor (R.dataDeclConstructors dataDecl)
              clauses <- mapM derivingClause (R.dataDeclDeriving dataDecl)
              pure [call "dataD" [call "cxt" [EList context], name, EList parameters, maybeExpression kind, EList constructors, EList clauses]]
        R.DeclNewtype newtypeDecl
          | Just constructor' <- R.newtypeDeclConstructor newtypeDecl -> do
              context <- mapM (quotedType dynamic binders) (R.newtypeDeclContext newtypeDecl)
              (name, parameters) <- typeHead (R.newtypeDeclHead newtypeDecl)
              kind <- traverse (quotedType dynamic binders) (R.newtypeDeclKind newtypeDecl)
              constructor'' <- constructor constructor'
              clauses <- mapM derivingClause (R.newtypeDeclDeriving newtypeDecl)
              pure [call "newtypeD" [call "cxt" [EList context], name, EList parameters, maybeExpression kind, constructor'', EList clauses]]
        R.DeclDataFamilyDecl familyDecl -> do
          (name, parameters) <- typeHead (R.dataFamilyDeclHead familyDecl)
          kind <- traverse (quotedType dynamic binders) (R.dataFamilyDeclKind familyDecl)
          pure [call "dataFamilyD" [name, EList parameters, maybeExpression kind]]
        R.DeclDataFamilyInst dataInstance -> pure <$> dataFamilyInstance dataInstance
        R.DeclTypeFamilyInst familyInstance -> pure <$> typeFamilyInstance familyInstance
        R.DeclPragma pragma -> inlinePragma pragma
        R.DeclFixity assoc namespace precedence operators -> fixity assoc namespace precedence operators
        R.DeclClass classDecl -> do
          context <- mapM (quotedType dynamic binders) (fromMaybe [] (R.classDeclContext classDecl))
          (name, parameters) <- typeHead (R.classDeclHead classDecl)
          items <- concat <$> mapM classItem (joinEquations classItemValue R.ClassItemDefault (R.classDeclItems classDecl))
          pure [call "classD" [call "cxt" [EList context], name, EList parameters, EList (map functionalDependency (R.classDeclFundeps classDecl)), EList items]]
        R.DeclStandaloneKindSig name kind -> (\kind' -> [call "kiSigD" [binderName name, kind']]) <$> quotedType dynamic binders kind
        R.DeclTypeSyn synonym -> do
          (name, parameters) <- typeHead (R.typeSynHead synonym)
          body <- quotedType dynamic binders (R.typeSynBody synonym)
          pure [call "tySynD" [name, EList parameters, body]]
        R.DeclTypeFamilyDecl familyDecl -> pure <$> typeFamilyDeclaration familyDecl
        R.DeclTypeData dataDecl -> do
          (name, parameters) <- typeHead (R.dataDeclHead dataDecl)
          kind <- traverse (quotedType dynamic binders) (R.dataDeclKind dataDecl)
          constructors <- mapM constructor (R.dataDeclConstructors dataDecl)
          pure [call "typeDataD" [name, EList parameters, maybeExpression kind, EList constructors]]
        R.DeclRoleAnnotation annotation ->
          pure [call "roleAnnotD" [binderName (R.roleAnnotationName annotation), EList (map role (R.roleAnnotationRoles annotation))]]
        R.DeclDefault types -> (\types' -> [call "defaultD" [EList types']]) <$> mapM (quotedType dynamic binders) types
        R.DeclPatSyn patternSynonym -> pure <$> patternSynonymDeclaration patternSynonym
        R.DeclPatSynSig names ty -> do
          ty' <- quotedType dynamic binders ty
          pure [call "patSynSigD" [binderName name, ty'] | name <- names]
        -- Template Haskell keeps the name of an implicit parameter with no
        -- question mark.
        R.DeclImplicitParam name value Nothing -> (\value' -> [call "implicitParamBindD" [stringLiteral (T.dropWhile (== '?') name), value']]) <$> quoted dynamic binders value
        R.DeclForeign foreignDecl -> pure <$> foreignDeclaration foreignDecl
        R.DeclComplete names ty -> do
          names' <- mapM completeName names
          ty' <- traverse completeName ty
          pure [call "pragCompleteD" [EList names', maybeExpression ty']]
        -- Template Haskell has no syntax for a warning, and GHC leaves a
        -- rewrite rule of a quote out of the result too.
        R.DeclRules _ -> pure []
        _ -> notInSubset ("the declaration " <> constructorText decl)
    -- A name of a COMPLETE pragma: a constructor, a pattern synonym, or a
    -- type.
    completeName name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) -> pure (resolvedGlobalName name global)
        _ -> pure (dynamicName (R.nameText name))
    role role' =
      libraryConstructor $
        case role' of
          RoleNominal -> "NominalR"
          RoleRepresentational -> "RepresentationalR"
          RolePhantom -> "PhantomR"
          RoleInfer -> "InferR"
    -- An open or a closed type family, also an associated type family.
    typeFamilyDeclaration familyDecl = do
      name <- case withoutTypeSpan (R.typeFamilyDeclHead familyDecl) of
        R.TCon familyName _ -> pure (dynamicName (R.nameText familyName))
        R.TInfix _ familyName _ _ -> pure (dynamicName (R.nameText familyName))
        other -> notInSubset ("the type family head " <> constructorText other)
      parameters <- mapM parameter (R.typeFamilyDeclParams familyDecl)
      (result, injectivity) <- case R.typeFamilyDeclResultSig familyDecl of
        Nothing -> pure (library "noSig", maybeConstructor "Nothing")
        Just (R.TypeFamilyKindSig kind) -> (\kind' -> (call "kindSig" [kind'], maybeConstructor "Nothing")) <$> quotedType dynamic binders kind
        Just (R.TypeFamilyTyVarSig variable) -> (\variable' -> (call "tyVarSig" [variable'], maybeConstructor "Nothing")) <$> unitBinder variable
        Just (R.TypeFamilyInjectiveSig variable injectivity) ->
          (\variable' -> (call "tyVarSig" [variable'], EApp (maybeConstructor "Just") (injectivityAnnotation injectivity))) <$> unitBinder variable
      case R.typeFamilyDeclEquations familyDecl of
        Nothing -> pure (call "openTypeFamilyD" [name, EList parameters, result, injectivity])
        Just equations -> do
          equations' <- mapM familyEquation equations
          pure (call "closedTypeFamilyD" [name, EList parameters, result, injectivity, EList equations'])
    injectivityAnnotation injectivity =
      call "injectivityAnn" [typeVariableName binders (typeFamilyInjectivityResult injectivity), EList (map (typeVariableName binders) (typeFamilyInjectivityDetermined injectivity))]
    familyEquation equation = do
      forall' <- forallBinders (R.typeFamilyEqForall equation)
      left <- quotedType dynamic binders (R.typeFamilyEqLhs equation)
      right <- quotedType dynamic binders (R.typeFamilyEqRhs equation)
      pure (call "tySynEqn" [forall', left, right])
    -- The binders of an explicit forall of an equation, with the flag
    -- @()@. No forall gives 'Nothing'.
    forallBinders tyVarBinders
      | null tyVarBinders = pure (maybeConstructor "Nothing")
      | otherwise = EApp (maybeConstructor "Just") . EList <$> mapM unitBinder tyVarBinders
    unitBinder tyVarBinder =
      case R.tyVarBinderKind tyVarBinder of
        Nothing -> pure (call "plainTV" [typeVariableName binders (R.tyVarBinderName tyVarBinder)])
        Just kind -> (\kind' -> call "kindedTV" [typeVariableName binders (R.tyVarBinderName tyVarBinder), kind']) <$> quotedType dynamic binders kind
    patternSynonymDeclaration patternSynonym = do
      let arguments =
            case R.patSynDeclArgs patternSynonym of
              PatSynPrefixArgs names -> call "prefixPatSyn" [EList (map dynamicName names)]
              PatSynInfixArgs left right -> call "infixPatSyn" [dynamicName left, dynamicName right]
              PatSynRecordArgs names -> call "recordPatSyn" [EList (map dynamicName names)]
      direction <- case R.patSynDeclDir patternSynonym of
        R.PatSynUnidirectional -> pure (library "unidir")
        R.PatSynBidirectional -> pure (library "implBidir")
        R.PatSynExplicitBidirectional matches -> (\clauses -> call "explBidir" [EList clauses]) <$> mapM clause matches
      pattern' <- quotedPattern dynamic binders (R.patSynDeclPat patternSynonym)
      pure (call "patSynD" [binderName (R.patSynDeclName patternSynonym), arguments, direction, pattern'])
    -- A foreign import. The entity is the text of the declaration. A
    -- foreign export has no function in the library, so it is outside the
    -- subset.
    foreignDeclaration foreignDecl =
      case (R.foreignDirection foreignDecl, R.foreignSafety foreignDecl) of
        (ForeignImport, safety) -> do
          ty <- quotedType dynamic binders (R.foreignType foreignDecl)
          pure
            ( call
                "forImpD"
                [ libraryConstructor (callingConvention (R.foreignCallConv foreignDecl)),
                  libraryConstructor (maybe "Safe" safetyConstructor safety),
                  stringLiteral (foreignEntityText (R.foreignEntity foreignDecl)),
                  binderName (R.foreignName foreignDecl),
                  ty
                ]
            )
        (ForeignExport, _) -> notInSubset "a foreign export"
    callingConvention convention =
      case convention of
        CCall -> "CCall"
        StdCall -> "StdCall"
        CApi -> "CApi"
        CPrim -> "Prim"
        JavaScript -> "JavaScript"
    safetyConstructor safety =
      case safety of
        Safe -> "Safe"
        Unsafe -> "Unsafe"
        Interruptible -> "Interruptible"
    foreignEntityText entity =
      case entity of
        ForeignEntityDynamic -> "dynamic"
        ForeignEntityWrapper -> "wrapper"
        ForeignEntityStatic Nothing -> "static"
        ForeignEntityStatic (Just name) -> "static " <> name
        ForeignEntityAddress Nothing -> "&"
        ForeignEntityAddress (Just name) -> "&" <> name
        ForeignEntityNamed name -> name
        ForeignEntityOmitted -> ""
    -- A functional dependency. Its variables are the parameters of the
    -- class, thus they are names with no module.
    functionalDependency dependency =
      EApp
        (EApp (libraryConstructor "FunDep") (EList (map (typeVariableName binders) (functionalDependencyDeterminers dependency))))
        (EList (map (typeVariableName binders) (functionalDependencyDetermined dependency)))
    -- A method signature, a default signature, a fixity, a default
    -- method, or an inline pragma. An associated family and other pragmas
    -- are outside the subset.
    classItem item =
      case item of
        R.ClassItemSourceSpan _ inner -> classItem inner
        R.ClassItemError _ inner -> classItem inner
        R.ClassItemTypeSig names ty -> signatures names ty
        R.ClassItemDefaultSig name ty -> (\ty' -> [call "defaultSigD" [binderName name, ty']]) <$> quotedType dynamic binders ty
        R.ClassItemFixity assoc namespace precedence operators -> fixity assoc namespace precedence operators
        R.ClassItemDefault valueDecl -> pure <$> valueDeclaration valueDecl
        R.ClassItemPragma pragma -> inlinePragma pragma
        R.ClassItemTypeFamilyDecl familyDecl -> pure <$> typeFamilyDeclaration familyDecl
        R.ClassItemDataFamilyDecl familyDecl -> do
          (name, parameters) <- typeHead (R.dataFamilyDeclHead familyDecl)
          kind <- traverse (quotedType dynamic binders) (R.dataFamilyDeclKind familyDecl)
          pure [call "dataFamilyD" [name, EList parameters, maybeExpression kind]]
        R.ClassItemDefaultTypeInst familyInstance -> pure <$> typeFamilyInstance familyInstance
    -- One fixity declaration for each operator, with the same fixity. A
    -- fixity with no precedence has the precedence 9, as in GHC. The
    -- @pattern@ namespace is outside the subset.
    fixity assoc namespace precedence operators = do
      specifier <- case namespace of
        Nothing -> pure "NoNamespaceSpecifier"
        Just IEEntityNamespaceType -> pure "TypeNamespaceSpecifier"
        Just IEEntityNamespaceData -> pure "DataNamespaceSpecifier"
        -- A pattern synonym is in the namespace of the data constructors.
        Just IEEntityNamespacePattern -> pure "DataNamespaceSpecifier"
      let function =
            case assoc of
              InfixL -> "infixLWithSpecD"
              InfixR -> "infixRWithSpecD"
              Infix -> "infixNWithSpecD"
      pure
        [ call function [integer (maybe 9 toInteger precedence), libraryConstructor specifier, binderName operator]
        | operator <- operators
        ]
    -- A type instance, also an associated type instance.
    typeFamilyInstance familyInstance = do
      forall' <- forallBinders (R.typeFamilyInstForall familyInstance)
      left <- quotedType dynamic binders (R.typeFamilyInstLhs familyInstance)
      right <- quotedType dynamic binders (R.typeFamilyInstRhs familyInstance)
      pure (call "tySynInstD" [call "tySynEqn" [forall', left, right]])
    -- An INLINE, an INLINABLE, or a NOINLINE pragma for one name, with an
    -- optional CONLIKE and an optional phase. The name is a name with no
    -- module, as the binders of the declarations are. Template Haskell
    -- has no syntax for some pragmas, as MINIMAL, WARNING, and
    -- DEPRECATED, and GHC leaves them out of the result. The quote also
    -- leaves out the other pragmas, because they do not change the
    -- meaning of the declarations.
    inlinePragma pragma =
      case R.pragmaType pragma of
        R.PragmaInline kind body
          | Just inline <- lookup (T.toUpper kind) inlineKinds,
            (conLike, rest) <- (elem "CONLIKE" (T.words body), filter (/= "CONLIKE") (T.words body)),
            (activations, [name]) <- span (T.isPrefixOf "[") rest,
            Just phases <- pragmaPhases activations ->
              pure
                [ call
                    "pragInlD"
                    [ dynamicName (T.dropAround (`elem` ("()" :: String)) name),
                      libraryConstructor inline,
                      libraryConstructor (if conLike then "ConLike" else "FunLike"),
                      phases
                    ]
                ]
        _ -> pure []
    inlineKinds =
      [ ("INLINE", "Inline"),
        ("INLINABLE", "Inlinable"),
        ("INLINEABLE", "Inlinable"),
        ("NOINLINE", "NoInline")
      ]
    pragmaPhases activations =
      case activations of
        [] -> Just (libraryConstructor "AllPhases")
        [activation]
          | Just phase <- T.stripPrefix "[~" activation >>= T.stripSuffix "]" >>= number -> Just (EApp (libraryConstructor "BeforePhase") (integer phase))
          | Just phase <- T.stripPrefix "[" activation >>= T.stripSuffix "]" >>= number -> Just (EApp (libraryConstructor "FromPhase") (integer phase))
        _ -> Nothing
    number text
      | not (T.null text), T.all (`elem` ['0' .. '9']) text = Just (read (T.unpack text))
      | otherwise = Nothing
    -- A data instance or a newtype instance.
    dataFamilyInstance dataInstance = do
      forall' <- forallBinders (R.dataFamilyInstForall dataInstance)
      instanceHead <- quotedType dynamic binders (R.dataFamilyInstHead dataInstance)
      kind <- traverse (quotedType dynamic binders) (R.dataFamilyInstKind dataInstance)
      constructors <- mapM constructor (R.dataFamilyInstConstructors dataInstance)
      clauses <- mapM derivingClause (R.dataFamilyInstDeriving dataInstance)
      let common = [call "cxt" [EList []], forall', instanceHead, maybeExpression kind]
      case (R.dataFamilyInstIsNewtype dataInstance, constructors) of
        (False, _) -> pure (call "dataInstD" (common <> [EList constructors, EList clauses]))
        (True, [constructor']) -> pure (call "newtypeInstD" (common <> [constructor', EList clauses]))
        (True, _) -> notInSubset "a newtype instance with no constructor"
    -- The overlap mode of an instance: no overlap pragma, or one overlap
    -- pragma. Template Haskell has no syntax for the other pragmas of an
    -- instance.
    instanceOverlap pragmas =
      case [overlap | R.PragmaInstanceOverlap overlap <- map R.pragmaType pragmas] of
        [] -> Just Nothing
        [overlap] -> Just (Just (libraryConstructor (overlapConstructor overlap)))
        _ -> Nothing
    overlapConstructor overlap =
      case overlap of
        R.Overlappable -> "Overlappable"
        R.Overlapping -> "Overlapping"
        R.Overlaps -> "Overlaps"
        R.Incoherent -> "Incoherent"
    -- The name and the parameters of a data type or a newtype. A
    -- parameter can have a kind, and it can be invisible (@\@k@).
    typeHead binderHead =
      case binderHead of
        R.PrefixBinderHead name parameters -> (,) (binderName name) <$> mapM parameter parameters
        R.InfixBinderHead left name right more -> (\left' right' more' -> (binderName name, left' : right' : more')) <$> parameter left <*> parameter right <*> mapM parameter more
    parameter tyVarBinder =
      case R.tyVarBinderKind tyVarBinder of
        Nothing -> pure (call "plainBndrTV" [name, visibility])
        Just kind -> (\kind' -> call "kindedBndrTV" [name, visibility, kind']) <$> quotedType dynamic binders kind
      where
        name = typeVariableName binders (R.tyVarBinderName tyVarBinder)
        visibility
          | R.tyVarBinderVisibility tyVarBinder == TyVarBVisible = library "bndrReq"
          | otherwise = library "bndrInvis"
    -- A constructor with no forall and no context, or a GADT constructor.
    -- A GADT constructor with a linear field or a binder with a kind is
    -- outside the subset.
    constructor dataCon =
      case dataCon of
        R.DataConSourceSpan _ inner -> constructor inner
        -- A constructor with an existential forall or a context has the
        -- form @ForallC@, as in GHC.
        R.PrefixCon tyVarBinders context name fields -> existential tyVarBinders context ((\fields' -> call "normalC" [declaredBinder name, EList fields']) <$> mapM field fields)
        R.InfixCon tyVarBinders context left name right -> existential tyVarBinders context ((\left' right' -> call "infixC" [left', declaredBinder name, right']) <$> field left <*> field right)
        R.RecordCon tyVarBinders context name fields -> existential tyVarBinders context ((\fields' -> call "recC" [declaredBinder name, EList (concat fields')]) <$> mapM recordField fields)
        R.GadtCon telescopes context names body -> gadtQuantified telescopes context (gadtBody names body)
        _ -> notInSubset ("the constructor " <> constructorText dataCon)
    declaredBinder name =
      case R.resolvedBinderEntity name of
        Just (EntityLocal local) | Just True <- quoteBinder (EntityLocal local) binders -> newNameVariable local
        _ -> binderName name
    existential tyVarBinders context inner
      | null tyVarBinders && null context = inner
      | otherwise = quantifiedConstructor tyVarBinders context inner
    gadtBody names body =
      case body of
        R.GadtPrefixBody arguments result
          | all ((== R.ArrowUnrestricted) . snd) arguments -> do
              fields <- mapM (field . fst) arguments
              result' <- quotedType dynamic binders result
              pure (call "gadtC" [EList (map declaredBinder names), EList fields, result'])
        R.GadtRecordBody fields result -> do
          fields' <- concat <$> mapM recordField fields
          result' <- quotedType dynamic binders result
          pure (call "recGadtC" [EList (map declaredBinder names), EList fields', result'])
        _ -> notInSubset "a GADT constructor with a linear field"
    -- GHC gives a GADT constructor with an explicit forall or a context
    -- the form @ForallC@. The variables that the signature binds
    -- implicitly are not in the result, as in GHC.
    -- The binders and the context come before the body in the source.
    -- Thus, the splices in them come first in the state.
    gadtQuantified telescopes context inner =
      case telescopes of
        [] | null context -> inner
        [] -> quantifiedConstructor [] context inner
        [R.ForallTelescope ForallInvisible tyVarBinders] -> quantifiedConstructor tyVarBinders context inner
        _ -> notInSubset "a GADT constructor with more than one forall"
    quantifiedConstructor tyVarBinders context inner = do
      binders' <- mapM (quotedInvisibleBinder dynamic binders) tyVarBinders
      context' <- mapM (quotedType dynamic binders) context
      inner' <- inner
      pure (call "forallC" [EList binders', call "cxt" [EList context'], inner'])
    -- One field for each name of a record field declaration, with the same
    -- type. A field with a multiplicity is outside the subset.
    recordField fieldDecl
      | isNothing (R.fieldMultiplicity fieldDecl) = do
          field' <- field (R.fieldType fieldDecl)
          pure [call "varBangType" [declaredBinder name, field'] | name <- R.fieldNames fieldDecl]
      | otherwise = notInSubset "a record field with a multiplicity"
    -- A field type with its strictness and its unpack pragma.
    field bangType' = do
      ty <- quotedType dynamic binders (R.bangType bangType')
      let strictness
            | R.bangStrict bangType' = "sourceStrict"
            | R.bangLazy bangType' = "sourceLazy"
            | otherwise = "noSourceStrictness"
          unpackedness =
            case [kind | R.PragmaUnpack kind <- map R.pragmaType (R.bangPragmas bangType')] of
              UnpackPragma : _ -> "sourceUnpack"
              NoUnpackPragma : _ -> "sourceNoUnpack"
              [] -> "noSourceUnpackedness"
      pure (call "bangType" [call "bang" [library unpackedness, library strictness], ty])
    derivingClause clause' = do
      strategy <- traverse derivingStrategy (R.derivingStrategy clause')
      classes <- case R.derivingClasses clause' of
        Left name -> (: []) <$> quotedType dynamic binders (R.TCon name Unpromoted)
        Right classes -> mapM (quotedType dynamic binders) classes
      pure (call "derivClause" [maybeExpression strategy, EList classes])
    derivingStrategy strategy =
      case strategy of
        R.DerivingStock -> pure (library "stockStrategy")
        R.DerivingNewtype -> pure (library "newtypeStrategy")
        R.DerivingAnyclass -> pure (library "anyclassStrategy")
        R.DerivingVia via -> (\via' -> call "viaStrategy" [via']) <$> quotedType dynamic binders via
    maybeExpression = maybe (maybeConstructor "Nothing") (EApp (maybeConstructor "Just"))
    instanceItem item =
      case item of
        R.InstanceItemSourceSpan _ inner -> instanceItem inner
        R.InstanceItemError _ inner -> instanceItem inner
        R.InstanceItemBind valueDecl -> pure <$> valueDeclaration valueDecl
        R.InstanceItemTypeSig names ty -> signatures names ty
        R.InstanceItemDataFamilyInst dataInstance -> pure <$> dataFamilyInstance dataInstance
        R.InstanceItemTypeFamilyInst familyInstance -> pure <$> typeFamilyInstance familyInstance
        R.InstanceItemPragma pragma -> inlinePragma pragma
        R.InstanceItemFixity assoc namespace precedence operators -> fixity assoc namespace precedence operators
        _ -> notInSubset ("the instance item " <> constructorText item)
    -- One signature for each name, with the same type.
    --
    -- As in GHC, a variable that the signature quantifies with no forall
    -- gets a name from @newName@. Two signatures of a quote then have
    -- different variables. The promotion of @reverse l = rev l []@ with a
    -- local @rev :: [a] -> [a] -> [a]@ in @singletons@ needs this: one type
    -- family gets the types of @l@ and of the arguments of @rev@.
    signatures names ty = do
      let variables = [(name, "aihcQuoteTyVar" <> T.pack (show index)) | (index, name) <- zip [0 :: Int ..] (implicitTypeVariables binders ty)]
      ty' <- quotedTypeIn (typeVariableScope variables) False dynamic binders ty
      pure [foldr bindFreshName (call "sigD" [binderName name, ty']) variables | name <- names]
    classItemValue item =
      case item of
        R.ClassItemSourceSpan _ inner -> classItemValue inner
        R.ClassItemError _ inner -> classItemValue inner
        R.ClassItemDefault valueDecl -> Just valueDecl
        _ -> Nothing
    instanceItemValue item =
      case item of
        R.InstanceItemSourceSpan _ inner -> instanceItemValue inner
        R.InstanceItemError _ inner -> instanceItemValue inner
        R.InstanceItemBind valueDecl -> Just valueDecl
        _ -> Nothing
    valueDeclaration valueDecl =
      case valueDecl of
        -- A binding with no arguments is a value, as in GHC.
        R.FunctionBind name [R.Match _ _ [] rhs] -> do
          (body, locals) <- rightSide rhs
          pure (withDeclarations locals (\locals' -> call "valD" [call "varP" [binderName name], body, locals']))
        R.FunctionBind name matches -> do
          clauses <- mapM clause matches
          pure (call "funD" [binderName name, EList clauses])
        R.PatternBind R.NoMultiplicityTag pattern' rhs -> do
          pattern'' <- quotedPattern dynamic binders pattern'
          (body, locals) <- rightSide rhs
          pure (withDeclarations locals (\locals' -> call "valD" [pattern'', body, locals']))
        _ -> notInSubset ("the binding " <> constructorText valueDecl)
    clause (R.Match _ _ patterns rhs) = do
      patterns' <- mapM (quotedPattern dynamic binders) patterns
      (body, locals) <- rightSide rhs
      pure (withDeclarations locals (\locals' -> call "clause" [EList patterns', body, locals']))
    rightSide = quotedRhs dynamic binders
    binderName name = dynamicName (R.unqualifiedNameText name)

-- | Join the adjacent equations of one function into one binding.
--
-- The resolved syntax has one binding for each equation of a function. In
-- Template Haskell, one @FunD@ has all the equations of a function. Two
-- @FunD@ declarations with one name are two bindings of that name. Thus
-- @go [] = z@ and @go (y : ys) = k y (go ys)@ become one @FunD@ with two
-- clauses.
--
-- The first function gives the value binding of an item. The second
-- function makes an item from a value binding.
joinEquations :: (item -> Maybe R.ValueDecl) -> (R.ValueDecl -> item) -> [item] -> [item]
joinEquations view build = go
  where
    go [] = []
    go (item : rest) =
      case view item of
        Just (R.FunctionBind name matches)
          | (more@(_ : _), others) <- sameFunction name rest ->
              build (R.FunctionBind name (matches <> concat more)) : go others
        _ -> item : go rest
    -- The equations at the start of the list that bind the given name,
    -- and the other items.
    sameFunction name items =
      case items of
        item : rest
          | Just (R.FunctionBind other matches) <- view item,
            R.unqualifiedNameText other == R.unqualifiedNameText name ->
              let (more, others) = sameFunction name rest
               in (matches : more, others)
        _ -> ([], items)

-- | The syntax tree of a literal pattern. When the flag is true, the
-- literal is negative. A literal of a sized primitive type, as @1#Int8@,
-- has no syntax tree in Template Haskell.
patternLiteral :: Bool -> Literal -> Maybe Expr
patternLiteral negative literal' =
  case literal' of
    LitSourceSpan _ inner -> patternLiteral negative inner
    LitInt number TInteger _ -> Just (pattern' "integerL" (integer (sign number)))
    LitInt number TIntHash _ -> Just (pattern' "intPrimL" (integer (sign number)))
    LitInt number TWordHash _ | not negative -> Just (pattern' "wordPrimL" (integer number))
    LitFloat value floatType source
      | negative -> Just (pattern' (fractionalLiteralFunction floatType) (ENegate (rationalExpression value source)))
      | otherwise -> Just (pattern' (fractionalLiteralFunction floatType) (rationalExpression value source))
    LitChar char source | not negative -> Just (pattern' "charL" (EChar char source))
    LitCharHash char _ | not negative -> Just (pattern' "charPrimL" (EChar char (T.pack (show char))))
    LitString string _ | not negative -> Just (pattern' "stringL" (stringLiteral string))
    LitStringHash string _ | not negative -> Just (pattern' "stringPrimL" (byteList string))
    _ -> Nothing
  where
    sign number = if negative then negate number else number
    pattern' constructor value = call "litP" [call constructor [value]]

-- | The function of the library that makes a literal of a fractional
-- type.
fractionalLiteralFunction :: FloatType -> Text
fractionalLiteralFunction floatType =
  case floatType of
    TFractional -> "rationalL"
    TFloatHash -> "floatPrimL"
    TDoubleHash -> "doublePrimL"

-- | An expression of the type @Rational@ with the value of a fractional
-- literal. The source text of the literal has the exact value, with no
-- suffix of a primitive literal.
rationalExpression :: FloatValue -> Text -> Expr
rationalExpression value source = EFloat value TFractional (T.dropWhileEnd (== '#') source)

-- | The list of the bytes of a primitive string literal. The literal has
-- one character for each byte.
byteList :: Text -> Expr
byteList = EList . map (integer . toInteger . fromEnum) . T.unpack

-- | A non-empty list, as @NonEmpty@ of the base library.
nonEmpty :: [Expr] -> Expr
nonEmpty items =
  case items of
    first : rest -> EInfix first (mkName (Just quoteBaseAlias) NameConSym ":|") (EList rest)
    [] -> EList []

-- | The Template Haskell name of a built-in data constructor of a
-- pattern, as 'builtinDataName' gives it.
builtinConstructorName :: BuiltinCon -> Maybe Expr
builtinConstructorName builtin =
  case builtin of
    BuiltinTuple Boxed size | size /= 1 -> Just (call "tupleDataName" [integer (toInteger size)])
    BuiltinList -> Just (call "mkNameG_d" (map stringLiteral ["ghc-prim", "GHC.Types", "[]"]))
    BuiltinCons -> Just (call "mkNameG_d" (map stringLiteral ["ghc-prim", "GHC.Types", ":"]))
    _ -> Nothing

-- | The Template Haskell name of a top-level term.
globalName :: Name -> GlobalName -> Expr
globalName name = globalNameOfType (nameType name)

-- | The Template Haskell name of a top-level term of a resolved name.
resolvedGlobalName :: R.Name -> GlobalName -> Expr
resolvedGlobalName name = globalNameOfType (R.nameType name)

globalNameOfType :: NameType -> GlobalName -> Expr
globalNameOfType nameType' global =
  call (if isConstructorType nameType' then "mkNameG_d" else "mkNameG_v") (globalNameParts global)

-- | The package, the module, and the text of a top-level name, as the
-- arguments of the functions that make a bound Template Haskell name.
globalNameParts :: GlobalName -> [Expr]
globalNameParts global =
  map stringLiteral [packageIdText (globalNamePackage global), globalNameModule global, globalNameText global]

-- | Whether a name is a variable with no qualifier in the set of names. A
-- binder around a splice can bind such a variable.
isDynamicName :: Set Text -> Name -> Bool
isDynamicName dynamic name =
  isNothing (nameQualifier name) && not (isConstructorType (nameType name)) && nameText name `Set.member` dynamic

-- | Whether a resolved name is a variable with no qualifier in the set of
-- names, as 'isDynamicName' tells for a parsed name.
isDynamicResolvedName :: Set Text -> R.Name -> Bool
isDynamicResolvedName dynamic name =
  isNothing (R.nameQualifier name) && not (isConstructorType (R.nameType name)) && R.nameText name `Set.member` dynamic

-- | The Template Haskell name of a variable that the quote binds.
dynamicName :: Text -> Expr
dynamicName text = call "mkName" [stringLiteral text]

builder :: NameType -> Text
builder nameType'
  | isConstructorType nameType' = "conE"
  | otherwise = "varE"

isConstructorType :: NameType -> Bool
isConstructorType nameType' = nameType' `elem` [NameConId, NameConSym]

literal :: Text -> Expr -> Expr
literal constructor value = call "litE" [call constructor [value]]

integer :: Integer -> Expr
integer number
  | number < 0 = ENegate (EInt (negate number) TInteger (T.pack (show (negate number))))
  | otherwise = EInt number TInteger (T.pack (show number))

stringLiteral :: Text -> Expr
stringLiteral string = EString string (T.pack (show (T.unpack string)))

-- | The monad of the change of a quote body. The state has the parsed
-- splice bodies of the quote. A construct outside the subset gives a
-- description of the construct for the message of 'unsupportedQuote'.
type QuoteM = StateT [Expr] (Either Text)

-- | Stop the change of a quote at a construct outside the subset.
notInSubset :: Text -> QuoteM value
notInSubset = lift . Left

-- | The name of the constructor of a syntax tree, for a message.
constructorText :: (Show syntax) => syntax -> Text
constructorText = T.pack . takeWhile (not . isSpace) . dropWhile (== '(') . show

-- | An application of a function of the Template Haskell library.
call :: Text -> [Expr] -> Expr
call function = foldl EApp (library function)

library :: Text -> Expr
library function = EVar (mkName (Just quoteAlias) NameVarId function)

-- | A data constructor of @Maybe@.
maybeConstructor :: Text -> Expr
maybeConstructor name = EVar (mkName (Just quoteMaybeAlias) NameConId name)

-- | A data constructor of the Template Haskell library.
libraryConstructor :: Text -> Expr
libraryConstructor name = EVar (mkName (Just quoteAlias) NameConId name)

withoutAnnotations :: R.Expr -> R.Expr
withoutAnnotations expr =
  case expr of
    R.ESourceSpan _ inner -> withoutAnnotations inner
    _ -> expr
