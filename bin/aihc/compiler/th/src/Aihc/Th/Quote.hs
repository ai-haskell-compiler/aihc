{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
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
-- The new expression has names that are not resolved, so name resolution
-- runs again on the module. The second time must start from the module as
-- the parser gave it: the resolver adds annotations around some syntax, and
-- the type checker does not accept such annotations two times. Thus,
-- 'desugarModuleQuotes' takes the two forms of the module. It reads the
-- resolutions from the resolved form and puts the new expressions into the
-- parsed form.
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
    quoteLibraryModules,
    desugarModuleQuotes,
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
import Aihc.Resolve.Types (Entity (..), GlobalName (..), PackageId (..), ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Syntax qualified as Tc
import Aihc.Tc.Syntax.Traverse qualified as TcWalk
import Aihc.Th.Walk (gmapM, gmapQ)
import Control.Applicative ((<|>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT (..), evalState, evalStateT, execState, modify', state)
import Data.Data (Data)
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (eqT, (:~:) (Refl))
import Prettyprinter (layoutCompact, pretty)
import Prettyprinter.Render.Text (renderStrict)

-- | Whether a module has an expression quote or a name quote.
moduleHasQuote :: Module -> Bool
moduleHasQuote = not . null . moduleQuotes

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
    qualified alias name =
      ImportDecl
        { importDeclSourceSpan = noSourceSpan,
          importDeclLevel = Nothing,
          importDeclPackage = Nothing,
          importDeclSourcePragma = Nothing,
          importDeclSafe = False,
          importDeclQualified = True,
          importDeclQualifiedPost = False,
          importDeclModule = name,
          importDeclAs = Just alias,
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

-- | Change each quote of a module that is in the subset. The first module
-- is the parsed form, and the second module is the resolved form of the
-- same module. The result is the parsed form with the new expressions. A
-- quote in an expression quote stays, with the quote that contains it.
desugarModuleQuotes :: Module -> R.Module -> Module
desugarModuleQuotes = desugarQuotes Set.empty Set.empty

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
desugarSpliceBody :: Set Text -> Maybe (ResolutionNamespace -> Text -> GlobalName) -> Expr -> R.Expr -> Expr
desugarSpliceBody dynamic ownName = desugarQuotesWith ownName dynamic Set.empty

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
-- the function also gives the names of the derived instances.
--
-- Only a module with the imports of 'quoteImports' can have a changed
-- quote. In the other modules, the function examines only the derived
-- instances.
quotedModuleNames :: Text -> Text -> Tc.Module -> Set (ResolutionNamespace, Text)
quotedModuleNames package home modu
  | any ((== Just quoteAlias) . Tc.importDeclAs) (Tc.moduleImports modu) =
      Set.fromList (collect modu)
  | otherwise =
      Set.fromList (concatMap collect (concatMap derivedInstances (Tc.moduleDecls modu)))
  where
    collect :: (TcWalk.Walkable syntax) => syntax -> [(ResolutionNamespace, Text)]
    collect = TcWalk.runCollect (TcWalk.walk TcWalk.idWalk {TcWalk.walkExpr = visit})
    visit children expr =
      TcWalk.collected (maybe [] pure (select expr)) *> children expr
    derivedInstances decl =
      case decl of
        Tc.DeclSourceSpan _ inner -> derivedInstances inner
        Tc.DeclTc _ inner -> derivedInstances inner
        Tc.DeclError _ inner -> derivedInstances inner
        Tc.DeclInstance instanceDecl
          | Just _ <- Tc.instanceDeclDerived instanceDecl -> [instanceDecl]
        _ -> []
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
-- 'desugarModuleQuotes' does. The set has the binders of the quotes that
-- contain the syntax tree. A quote in the body of a splice of a quote can
-- use a variable that the outer quote binds. Such a variable becomes a
-- name with no module, as in the outer quote.
desugarQuotes :: (Data parsed, RWalk.Walkable resolved) => Set Text -> Set Entity -> parsed -> resolved -> parsed
desugarQuotes = desugarQuotesWith Nothing

-- | Change each quote as 'desugarQuotes' does. The optional function binds
-- a name quote that does not resolve, as 'desugarSpliceBody' tells.
desugarQuotesWith :: (Data parsed, RWalk.Walkable resolved) => Maybe (ResolutionNamespace -> Text -> GlobalName) -> Set Text -> Set Entity -> parsed -> resolved -> parsed
desugarQuotesWith ownName dynamic outerBinders parsed resolved
  | length parsedQuotes == length resolvedQuotes = evalState (traverseQuotes replace parsed) replacements
  | otherwise = parsed
  where
    parsedQuotes = moduleQuotes parsed
    resolvedQuotes = resolvedModuleQuotes resolved
    replacements = zipWith replacement parsedQuotes resolvedQuotes
    replacement parsedQuote resolvedQuote =
      addExprParens
        <$> case (parsedQuote, resolvedQuote) of
          (ExpressionQuote parsedBody, ResolvedExpressionQuote resolvedBody) ->
            evalStateT (quoted dynamic (outerBinders <> localBinders resolvedBody) resolvedBody) (quoteSplices parsedBody)
          (_, ResolvedNameQuote expr) -> quotedName dynamic expr <|> (ownName >>= (`ownQuotedName` expr))
          (_, ResolvedTypeNameQuote ty) -> quotedTypeName ty <|> (ownName >>= (`ownQuotedTypeName` ty))
          (TypeQuote parsedBody, ResolvedTypeQuote resolvedBody) ->
            evalStateT (quotedTypeQuote dynamic outerBinders resolvedBody) (quoteSplices parsedBody)
          (PatternQuote parsedBody, ResolvedPatternQuote resolvedBody) ->
            evalStateT (quotedPattern dynamic outerBinders resolvedBody) (quoteSplices parsedBody)
          (DeclarationQuote parsedBody, ResolvedDeclarationQuote resolvedBody) ->
            evalStateT (quotedDeclarations dynamic (outerBinders <> localBinders resolvedBody) resolvedBody) (quoteSplices parsedBody)
          -- GHC gives @[|| e ||]@ the type @Code m t@, with @t@ the type of
          -- @e@. 'typedQuoteResult' gives the body to the type checker.
          (TypedQuote parsedBody, ResolvedTypedQuote resolvedBody) ->
            (\body -> typedQuoteResult parsedBody (call "unsafeCodeCoerce" [body]))
              <$> evalStateT (quoted dynamic (outerBinders <> localBinders resolvedBody) resolvedBody) (quoteSplices parsedBody)
          _ -> Nothing
    replace original _ =
      state $ \case
        Just expr : rest -> (expr, rest)
        Nothing : rest -> (unsupportedQuote original, rest)
        [] -> (original, [])

-- | The expression that replaces a quote outside the subset. When the
-- program uses the quote, it stops with a message that shows the quote.
-- The program can have such a quote and not use it, as with GHC.
--
-- The original quote stays as the second argument of @asTypeOf@. The
-- program does not evaluate it. But the type checker gives the quote and
-- its splices the same monad. Thus, a splice can fix the monad of a local
-- binding that only the splice uses, as with GHC.
unsupportedQuote :: Expr -> Expr
unsupportedQuote quote =
  EApp
    ( EApp
        (EVar (mkName (Just quoteBaseAlias) NameVarId "asTypeOf"))
        ( EParen
            ( EApp
                (EVar (mkName (Just quoteErrorAlias) NameVarId "errorWithoutStackTrace"))
                (stringLiteral ("The compiler does not support a part of the quote " <> shortened))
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
quotedName :: Set Text -> R.Expr -> Maybe Expr
quotedName dynamic expr =
  case expr of
    R.ESourceSpan _ inner -> quotedName dynamic inner
    R.EParen inner -> quotedName dynamic inner
    R.EVar name ->
      case R.resolvedNameEntity name of
        Just (EntityGlobal global)
          | isDynamicResolvedName dynamic name -> Just (dynamicName (R.nameText name))
          | otherwise -> Just (resolvedGlobalName name global)
        Just (EntityLocal _) -> Just (dynamicName (R.nameText name))
        _ -> Nothing
    R.EList _ _ [] -> builtinDataName (EList [])
    R.ETuple _ Boxed fields | all isNothing fields -> builtinDataName (ETuple Boxed (map (const Nothing) fields))
    _ -> Nothing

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
quotedType :: Set Text -> Set Entity -> R.Type -> StateT [Expr] Maybe Expr
quotedType = quotedTypeWith False

-- | The expression that builds the syntax tree of the body of a type
-- quote. As in GHC, each binder of a forall gets a name from @newName@.
-- Thus, a binder of the quote does not capture a variable with the same
-- occurrence name in a type that a splice puts the result into. For
-- example, the deriveVia of deriving-compat puts the instance variable of
-- @[t| forall a. Functor (MyEither a) |]@ into the reified signature
-- @forall a b. (a -> b) -> f a -> f b@.
--
-- A forall in a signature of an expression quote or of a declaration
-- quote keeps names with no module, because its variables can scope over
-- the body of a binding.
quotedTypeQuote :: Set Text -> Set Entity -> R.Type -> StateT [Expr] Maybe Expr
quotedTypeQuote = quotedTypeWith True

-- | The expression that builds the syntax tree of a type. When the flag
-- is true, each binder of a forall gets a name from @newName@.
quotedTypeWith :: Bool -> Set Text -> Set Entity -> R.Type -> StateT [Expr] Maybe Expr
quotedTypeWith fresh dynamic binders = go Map.empty
  where
    -- The scope has the variables of the new expression that hold the
    -- names of the binders of the foralls around the type.
    go :: Map Text Expr -> R.Type -> StateT [Expr] Maybe Expr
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
              | entity `Set.member` binders -> pure (call "conT" [dynamicName (R.nameText name)])
            _ -> lift Nothing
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
        _ -> lift Nothing
    applied function argument = call "appT" [function, argument]
    quantified scope tyVarBinders constraints body = do
      let -- Each new variable has a different text from the variables of
          -- the foralls around it, because the scope grows at each forall.
          variables
            | fresh = [(R.tyVarBinderName tyVarBinder, "aihcQuoteTyVar" <> T.pack (show index)) | (index, tyVarBinder) <- zip [Map.size scope ..] tyVarBinders]
            | otherwise = []
          inner = Map.union (Map.fromList [(name, EVar (mkName Nothing NameVarId variable)) | (name, variable) <- variables]) scope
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
        Nothing -> pure (call "plainTV" [dynamicName (R.tyVarBinderName tyVarBinder)])
        Just kind -> (\kind' -> call "kindedTV" [dynamicName (R.tyVarBinderName tyVarBinder), kind']) <$> go scope kind
    withoutTypeAnnotations ty =
      case ty of
        R.TSourceSpan _ inner -> withoutTypeAnnotations inner
        _ -> ty
    variableName scope text = maybe (dynamicName text) id (Map.lookup text scope)
    -- @newName "a" >>= \variable -> rest@
    bindFreshName (name, variable) rest =
      EApp
        (EApp (EVar (mkName (Just quoteBaseAlias) NameVarSym ">>=")) (EParen (call "newName" [stringLiteral name])))
        (EParen (ELambdaPats [PVar (mkUnqualifiedName NameVarId variable)] rest))

-- | The syntax tree of a binder of an invisible forall, with its
-- specificity and its kind.
quotedInvisibleBinder :: Set Text -> Set Entity -> R.TyVarBinder -> StateT [Expr] Maybe Expr
quotedInvisibleBinder dynamic binders tyVarBinder =
  case R.tyVarBinderKind tyVarBinder of
    Nothing -> pure (call "plainInvisTV" [name, invisibleSpecificity tyVarBinder])
    Just kind -> (\kind' -> call "kindedInvisTV" [name, invisibleSpecificity tyVarBinder, kind']) <$> quotedType dynamic binders kind
  where
    name = dynamicName (R.tyVarBinderName tyVarBinder)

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
spliced :: Set Text -> Set Entity -> R.Expr -> StateT [Expr] Maybe Expr
spliced dynamic binders resolvedBody =
  StateT $ \case
    body : rest -> Just (EParen (desugarQuotes dynamic binders body resolvedBody), rest)
    [] -> Nothing

-- | The local binders of a resolved syntax tree.
localBinders :: (RWalk.Walkable syntax) => syntax -> Set Entity
localBinders = Set.fromList . RWalk.runCollect (RWalk.walk RWalk.idWalk {RWalk.walkUnqualifiedName = visit})
  where
    visit children binder =
      case R.resolvedBinderEntity binder of
        Just entity@(EntityLocal _) -> RWalk.collected [entity] *> children binder
        _ -> children binder

-- | The expression that builds the syntax tree of a resolved quote body.
-- The set has the binders of the quote. The state has the splice bodies of
-- the parsed form of the quote: the new expression takes each splice body
-- from there, so it has no annotation of the resolver.
quoted :: Set Text -> Set Entity -> R.Expr -> StateT [Expr] Maybe Expr
quoted dynamic binders = go
  where
    go expr =
      case expr of
        R.ESourceSpan _ inner -> go inner
        R.EParen inner -> go inner
        R.EVar name -> lift (variable name)
        R.EInt _ number TInteger _ -> pure (literal "integerL" (integer number))
        R.ENegate _ inner
          | R.EInt _ number TInteger _ <- withoutAnnotations inner -> pure (literal "integerL" (integer (negate number)))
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
          operator' <- lift (variable operator)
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
        R.EArithSeq Nothing sequence' -> arithmeticSequence sequence'
        R.ETuple _ Boxed fields -> do
          fields' <- mapM (maybe (lift Nothing) go) fields
          pure (call "tupE" [EList (map (EApp (maybeConstructor "Just")) fields')])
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
        -- A type signature. The type can have splices too.
        R.ETypeSig inner signature -> do
          inner' <- go inner
          signature' <- quotedType dynamic binders signature
          pure (call "sigE" [inner', signature'])
        -- A left section and a right section. GHC gives an infix
        -- application with one operand.
        R.ESectionL left operator -> do
          left' <- go left
          operator' <- lift (variable operator)
          pure (call "sectionL" [left', operator'])
        R.ESectionR operator right -> do
          operator' <- lift (variable operator)
          right' <- go right
          pure (call "sectionR" [operator', right'])
        R.ETHSplice resolvedBody -> spliced dynamic binders resolvedBody
        R.ELetDecls decls body -> do
          decls' <- quotedDeclarationList dynamic binders decls
          body' <- go body
          pure (call "letE" [EList decls', body'])
        R.EDo statements DoPlain -> (\statements' -> call "doE" [maybeConstructor "Nothing", EList statements']) <$> mapM statement statements
        -- The body of @$$e@ has the type @Code m t@. The syntax tree of
        -- the splice is the syntax tree of that code.
        R.ETHTypedSplice resolvedBody -> (\body -> call "unTypeCode" [body]) <$> spliced dynamic binders resolvedBody
        _ -> lift Nothing
    arithmeticSequence sequence' =
      case sequence' of
        R.ArithSeqSourceSpan _ inner -> arithmeticSequence inner
        R.ArithSeqFrom _ from -> call "fromE" <$> mapM go [from]
        R.ArithSeqFromThen _ from next -> call "fromThenE" <$> mapM go [from, next]
        R.ArithSeqFromTo _ from to -> call "fromToE" <$> mapM go [from, to]
        R.ArithSeqFromThenTo _ from next to -> call "fromThenToE" <$> mapM go [from, next, to]
    -- A statement of a do expression. A rec statement is outside the
    -- subset.
    statement stmt =
      case stmt of
        R.DoSourceSpan _ inner -> statement inner
        R.DoRecKnot _ inner -> statement inner
        R.DoBind _ pattern' body -> do
          pattern'' <- quotedPattern dynamic binders pattern'
          body' <- go body
          pure (call "bindS" [pattern'', body'])
        R.DoLetDecls decls -> (\decls' -> call "letS" [EList decls']) <$> quotedDeclarationList dynamic binders decls
        R.DoExpr _ body -> (\body' -> call "noBindS" [body']) <$> go body
        _ -> lift Nothing
    recordField fieldName field = do
      name <- lift (fieldName (R.recordFieldName field))
      value <- go (R.recordFieldValue field)
      pure (call "fieldExp" [name, value])
    updateFieldName name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) -> Just (call "mkNameG_v" (globalNameParts global))
        _ -> Nothing
    constructionFieldName constructor name =
      Just (call "mkNameG_v" (map stringLiteral [packageIdText (globalNamePackage constructor), globalNameModule constructor, R.nameText name]))
    -- An alternative of a case expression or a lambda case, with its
    -- guards and its where clause.
    alternative (R.CaseAlt _ pattern' rhs) = do
      pattern'' <- quotedPattern dynamic binders pattern'
      (body, locals) <- quotedRhs dynamic binders rhs
      pure (call "match" [pattern'', body, EList locals])
    variable name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global)
          | isDynamicResolvedName dynamic name -> Just (call "varE" [dynamicName (R.nameText name)])
          | otherwise -> Just (call (builder (R.nameType name)) [resolvedGlobalName name global])
        -- A constructor that a declaration of the quote binds is a
        -- constructor of the syntax tree too.
        Just entity@(EntityLocal _)
          | entity `Set.member` binders -> Just (call (builder (R.nameType name)) [dynamicName (R.nameText name)])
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
quotedPattern :: Set Text -> Set Entity -> R.Pattern -> StateT [Expr] Maybe Expr
quotedPattern dynamic binders = go
  where
    go pattern' =
      case pattern' of
        R.PSourceSpan _ inner -> go inner
        R.PParen inner -> go inner
        R.PVar binder -> pure (call "varP" [dynamicName (R.unqualifiedNameText binder)])
        R.PWildcard -> pure (library "wildP")
        R.PLit _ literal' -> lift (patternLiteral literal')
        R.PTuple Boxed fields -> (\fields' -> call "tupP" [EList fields']) <$> mapM go fields
        -- A constructor pattern with no type arguments.
        R.PCon name [] arguments
          | Just (EntityGlobal global) <- R.resolvedNameEntity name ->
              (\arguments' -> call "conP" [resolvedGlobalName name global, EList [], EList arguments']) <$> mapM go arguments
          -- A local constructor is a constructor that a declaration of the
          -- quote binds.
          | Just (EntityLocal _) <- R.resolvedNameEntity name ->
              (\arguments' -> call "conP" [dynamicName (R.nameText name), EList [], EList arguments']) <$> mapM go arguments
        R.PInfix left name right -> do
          constructor <- lift (constructorName name)
          left' <- go left
          right' <- go right
          pure (call "infixP" [left', constructor, right'])
        -- A list pattern of the list type. The form with OverloadedLists
        -- is outside the subset.
        R.PList Nothing elements -> (\elements' -> call "listP" [EList elements']) <$> mapM go elements
        R.PAs binder inner -> (\inner' -> call "asP" [dynamicName (R.unqualifiedNameText binder), inner']) <$> go inner
        R.PStrict inner -> (\inner' -> call "bangP" [inner']) <$> go inner
        R.PIrrefutable inner -> (\inner' -> call "tildeP" [inner']) <$> go inner
        R.PTypeSig inner signature -> do
          inner' <- go inner
          signature' <- quotedType dynamic binders signature
          pure (call "sigP" [inner', signature'])
        R.PSplice resolvedBody -> spliced dynamic binders resolvedBody
        -- A record pattern, such as @Just{}@ or @C {f = x}@. A field of a
        -- top-level constructor is in the module of the constructor. A
        -- record wildcard is outside the subset.
        R.PRecord name fields False -> do
          (constructor, fieldName) <- lift (recordNames name)
          fields' <- mapM (recordField fieldName) fields
          pure (call "recP" [constructor, EList fields'])
        _ -> lift Nothing
    recordField fieldName field = do
      value <- go (R.recordFieldValue field)
      pure (call "fieldPat" [fieldName (R.recordFieldName field), value])
    recordNames name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) ->
          Just
            ( resolvedGlobalName name global,
              \field -> call "mkNameG_v" (map stringLiteral [packageIdText (globalNamePackage global), globalNameModule global, R.nameText field])
            )
        Just (EntityLocal _) -> Just (dynamicName (R.nameText name), dynamicName . R.nameText)
        _ -> Nothing
    -- The name of a constructor: a top-level constructor, or a constructor
    -- that a declaration of the quote binds.
    constructorName name =
      case R.resolvedNameEntity name of
        Just (EntityGlobal global) -> Just (resolvedGlobalName name global)
        Just (EntityLocal _) -> Just (dynamicName (R.nameText name))
        Just EntitySyntax -> Nothing
        Nothing -> Nothing

-- | The syntax tree of a right side: the body and the declarations of the
-- where clause. A guard can be a Boolean expression, a pattern guard, or a
-- let guard. The sets and the state are the same as for 'quoted'.
quotedRhs :: Set Text -> Set Entity -> R.Rhs R.Expr -> StateT [Expr] Maybe (Expr, [Expr])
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
    whereDeclarations = maybe (pure []) (quotedDeclarationList dynamic binders)

-- | The syntax tree of one guarded alternative. As in GHC, one Boolean
-- guard is a normal guard, and other guards are a list of statements.
quotedGuardedRhs :: Set Text -> Set Entity -> R.GuardedRhs R.Expr -> StateT [Expr] Maybe Expr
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
        R.GuardLet decls -> (\decls' -> call "letS" [EList decls']) <$> quotedDeclarationList dynamic binders decls
    withoutGuardAnnotations guard =
      case guard of
        R.GuardSourceSpan _ inner -> withoutGuardAnnotations inner
        _ -> guard

-- | The syntax tree of a statement of a list comprehension. A statement of
-- TransformListComp is outside the subset. The sets and the state are the
-- same as for 'quoted'.
quotedCompStatement :: Set Text -> Set Entity -> R.CompStmt -> StateT [Expr] Maybe Expr
quotedCompStatement dynamic binders statement =
  case statement of
    R.CompSourceSpan _ inner -> quotedCompStatement dynamic binders inner
    R.CompGen pattern' value -> do
      pattern'' <- quotedPattern dynamic binders pattern'
      value' <- quoted dynamic binders value
      pure (call "bindS" [pattern'', value'])
    R.CompGuard condition -> (\condition' -> call "noBindS" [condition']) <$> quoted dynamic binders condition
    R.CompLetDecls decls -> (\decls' -> call "letS" [EList decls']) <$> quotedDeclarationList dynamic binders decls
    _ -> lift Nothing

-- | The expression that builds the syntax trees of a resolved declaration
-- quote body. The subset has value bindings, type signatures, standalone
-- kind signatures, instances with no pragmas, standalone deriving declarations with no pragmas, type
-- instances, and inline pragmas.
-- A binder of a declaration, also of a method of an instance, becomes a
-- name with no module. Thus, the declarations
-- of the result bind the names as they are written in the quote.
--
-- The sets and the state are the same as for 'quoted'.
quotedDeclarations :: Set Text -> Set Entity -> [R.Decl] -> StateT [Expr] Maybe Expr
quotedDeclarations dynamic binders decls = (\decls' -> call "sequenceQ" [EList decls']) <$> quotedDeclarationList dynamic binders decls

-- | The expressions that build the syntax tree of each declaration, as
-- 'quotedDeclarations' does.
quotedDeclarationList :: Set Text -> Set Entity -> [R.Decl] -> StateT [Expr] Maybe [Expr]
quotedDeclarationList dynamic binders = fmap concat . mapM declaration
  where
    declaration decl =
      case decl of
        R.DeclSourceSpan _ inner -> declaration inner
        R.DeclError _ inner -> declaration inner
        R.DeclValue valueDecl -> pure <$> valueDeclaration valueDecl
        R.DeclTypeSig names ty -> signatures names ty
        -- A standalone kind signature. As for the other binders, the name
        -- has no module.
        R.DeclStandaloneKindSig name kind -> (\kind' -> [call "kiSigD" [binderName name, kind']]) <$> quotedType dynamic binders kind
        R.DeclInstance instanceDecl
          | Just overlap <- instanceOverlap (R.instanceDeclPragmas instanceDecl),
            isNothing (R.instanceDeclWarning instanceDecl),
            null (R.instanceDeclForall instanceDecl) -> do
              context <- mapM (quotedType dynamic binders) (R.instanceDeclContext instanceDecl)
              instanceHead <- quotedType dynamic binders (R.instanceDeclHead instanceDecl)
              items <- concat <$> mapM instanceItem (R.instanceDeclItems instanceDecl)
              pure [call "instanceWithOverlapD" [maybeExpression overlap, call "cxt" [EList context], instanceHead, EList items]]
        R.DeclStandaloneDeriving derivingDecl
          | null (R.standaloneDerivingPragmas derivingDecl),
            isNothing (R.standaloneDerivingWarning derivingDecl),
            null (R.standaloneDerivingForall derivingDecl) -> do
              strategy <- traverse derivingStrategy (R.standaloneDerivingStrategy derivingDecl)
              context <- mapM (quotedType dynamic binders) (R.standaloneDerivingContext derivingDecl)
              instanceHead <- quotedType dynamic binders (R.standaloneDerivingHead derivingDecl)
              pure [call "standaloneDerivWithStrategyD" [maybeExpression strategy, call "cxt" [EList context], instanceHead]]
        R.DeclData dataDecl
          | isNothing (R.dataDeclCTypePragma dataDecl) -> do
              context <- mapM (quotedType dynamic binders) (R.dataDeclContext dataDecl)
              (name, parameters) <- typeHead (R.dataDeclHead dataDecl)
              kind <- traverse (quotedType dynamic binders) (R.dataDeclKind dataDecl)
              constructors <- mapM constructor (R.dataDeclConstructors dataDecl)
              clauses <- mapM derivingClause (R.dataDeclDeriving dataDecl)
              pure [call "dataD" [call "cxt" [EList context], name, EList parameters, maybeExpression kind, EList constructors, EList clauses]]
        R.DeclNewtype newtypeDecl
          | isNothing (R.newtypeDeclCTypePragma newtypeDecl),
            Just constructor' <- R.newtypeDeclConstructor newtypeDecl -> do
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
        R.DeclPragma pragma -> pure <$> inlinePragma pragma
        R.DeclFixity assoc namespace precedence operators -> fixity assoc namespace precedence operators
        R.DeclClass classDecl -> do
          context <- mapM (quotedType dynamic binders) (fromMaybe [] (R.classDeclContext classDecl))
          (name, parameters) <- typeHead (R.classDeclHead classDecl)
          items <- concat <$> mapM classItem (R.classDeclItems classDecl)
          pure [call "classD" [call "cxt" [EList context], name, EList parameters, EList (map functionalDependency (R.classDeclFundeps classDecl)), EList items]]
        _ -> lift Nothing
    -- A functional dependency. Its variables are the parameters of the
    -- class, thus they are names with no module.
    functionalDependency dependency =
      EApp
        (EApp (libraryConstructor "FunDep") (EList (map dynamicName (functionalDependencyDeterminers dependency))))
        (EList (map dynamicName (functionalDependencyDetermined dependency)))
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
        R.ClassItemPragma pragma -> pure <$> inlinePragma pragma
        _ -> lift Nothing
    -- One fixity declaration for each operator, with the same fixity. A
    -- fixity with no precedence has the precedence 9, as in GHC. The
    -- @pattern@ namespace is outside the subset.
    fixity assoc namespace precedence operators = do
      specifier <- case namespace of
        Nothing -> pure "NoNamespaceSpecifier"
        Just IEEntityNamespaceType -> pure "TypeNamespaceSpecifier"
        Just IEEntityNamespaceData -> pure "DataNamespaceSpecifier"
        Just IEEntityNamespacePattern -> lift Nothing
      let function =
            case assoc of
              InfixL -> "infixLWithSpecD"
              InfixR -> "infixRWithSpecD"
              Infix -> "infixNWithSpecD"
      pure
        [ call function [integer (maybe 9 toInteger precedence), libraryConstructor specifier, binderName operator]
        | operator <- operators
        ]
    -- A type instance, also an associated type instance. An explicit
    -- forall is outside the subset.
    typeFamilyInstance familyInstance
      | null (R.typeFamilyInstForall familyInstance) = do
          left <- quotedType dynamic binders (R.typeFamilyInstLhs familyInstance)
          right <- quotedType dynamic binders (R.typeFamilyInstRhs familyInstance)
          pure (call "tySynInstD" [call "tySynEqn" [maybeConstructor "Nothing", left, right]])
      | otherwise = lift Nothing
    -- An INLINE, an INLINABLE, or a NOINLINE pragma for one name, with an
    -- optional CONLIKE and an optional phase. The name is a name with no
    -- module, as the binders of the declarations are. Other pragmas are
    -- outside the subset.
    inlinePragma pragma =
      case R.pragmaType pragma of
        R.PragmaInline kind body
          | Just inline <- lookup (T.toUpper kind) inlineKinds,
            (conLike, rest) <- (elem "CONLIKE" (T.words body), filter (/= "CONLIKE") (T.words body)),
            (activations, [name]) <- span (T.isPrefixOf "[") rest,
            Just phases <- pragmaPhases activations ->
              pure
                ( call
                    "pragInlD"
                    [ dynamicName (T.dropAround (`elem` ("()" :: String)) name),
                      libraryConstructor inline,
                      libraryConstructor (if conLike then "ConLike" else "FunLike"),
                      phases
                    ]
                )
        _ -> lift Nothing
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
    -- A data instance or a newtype instance. An explicit forall or an
    -- inline kind is outside the subset.
    dataFamilyInstance dataInstance
      | null (R.dataFamilyInstForall dataInstance),
        isNothing (R.dataFamilyInstKind dataInstance) = do
          instanceHead <- quotedType dynamic binders (R.dataFamilyInstHead dataInstance)
          constructors <- mapM constructor (R.dataFamilyInstConstructors dataInstance)
          clauses <- mapM derivingClause (R.dataFamilyInstDeriving dataInstance)
          let common = [call "cxt" [EList []], maybeConstructor "Nothing", instanceHead, maybeConstructor "Nothing"]
          case (R.dataFamilyInstIsNewtype dataInstance, constructors) of
            (False, _) -> pure (call "dataInstD" (common <> [EList constructors, EList clauses]))
            (True, [constructor']) -> pure (call "newtypeInstD" (common <> [constructor', EList clauses]))
            (True, _) -> lift Nothing
      | otherwise = lift Nothing
    -- The overlap mode of an instance: no pragma, or one overlap pragma.
    -- Other pragmas are outside the subset.
    instanceOverlap pragmas =
      case map R.pragmaType pragmas of
        [] -> Just Nothing
        [R.PragmaInstanceOverlap overlap] -> Just (Just (libraryConstructor (overlapConstructor overlap)))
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
        R.InfixBinderHead left name right [] -> (\left' right' -> (binderName name, [left', right'])) <$> parameter left <*> parameter right
        _ -> lift Nothing
    parameter tyVarBinder =
      case R.tyVarBinderKind tyVarBinder of
        Nothing -> pure (call "plainBndrTV" [name, visibility])
        Just kind -> (\kind' -> call "kindedBndrTV" [name, visibility, kind']) <$> quotedType dynamic binders kind
      where
        name = dynamicName (R.tyVarBinderName tyVarBinder)
        visibility
          | R.tyVarBinderVisibility tyVarBinder == TyVarBVisible = library "bndrReq"
          | otherwise = library "bndrInvis"
    -- A constructor with no forall and no context, or a GADT constructor.
    -- A GADT constructor with a linear field or a binder with a kind is
    -- outside the subset.
    constructor dataCon =
      case dataCon of
        R.DataConSourceSpan _ inner -> constructor inner
        R.PrefixCon [] [] name fields -> (\fields' -> call "normalC" [binderName name, EList fields']) <$> mapM field fields
        R.InfixCon [] [] left name right -> (\left' right' -> call "infixC" [left', binderName name, right']) <$> field left <*> field right
        R.RecordCon [] [] name fields -> (\fields' -> call "recC" [binderName name, EList (concat fields')]) <$> mapM recordField fields
        R.GadtCon telescopes context names body -> gadtQuantified telescopes context (gadtBody names body)
        _ -> lift Nothing
    gadtBody names body =
      case body of
        R.GadtPrefixBody arguments result
          | all ((== R.ArrowUnrestricted) . snd) arguments -> do
              fields <- mapM (field . fst) arguments
              result' <- quotedType dynamic binders result
              pure (call "gadtC" [EList (map binderName names), EList fields, result'])
        R.GadtRecordBody fields result -> do
          fields' <- concat <$> mapM recordField fields
          result' <- quotedType dynamic binders result
          pure (call "recGadtC" [EList (map binderName names), EList fields', result'])
        _ -> lift Nothing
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
        _ -> lift Nothing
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
          pure [call "varBangType" [binderName name, field'] | name <- R.fieldNames fieldDecl]
      | otherwise = lift Nothing
    -- A field type with its strictness. A field with an unpack pragma is
    -- outside the subset.
    field bangType'
      | null (R.bangPragmas bangType') = do
          ty <- quotedType dynamic binders (R.bangType bangType')
          let strictness
                | R.bangStrict bangType' = "sourceStrict"
                | R.bangLazy bangType' = "sourceLazy"
                | otherwise = "noSourceStrictness"
          pure (call "bangType" [call "bang" [library "noSourceUnpackedness", library strictness], ty])
      | otherwise = lift Nothing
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
        R.InstanceItemPragma pragma -> pure <$> inlinePragma pragma
        _ -> lift Nothing
    -- One signature for each name, with the same type.
    signatures names ty = do
      ty' <- quotedType dynamic binders ty
      pure [call "sigD" [binderName name, ty'] | name <- names]
    valueDeclaration valueDecl =
      case valueDecl of
        -- A binding with no arguments is a value, as in GHC.
        R.FunctionBind name [R.Match _ _ [] rhs] -> do
          (body, locals) <- rightSide rhs
          pure (call "valD" [call "varP" [binderName name], body, EList locals])
        R.FunctionBind name matches -> do
          clauses <- mapM clause matches
          pure (call "funD" [binderName name, EList clauses])
        R.PatternBind R.NoMultiplicityTag pattern' rhs -> do
          pattern'' <- quotedPattern dynamic binders pattern'
          (body, locals) <- rightSide rhs
          pure (call "valD" [pattern'', body, EList locals])
        _ -> lift Nothing
    clause (R.Match _ _ patterns rhs) = do
      patterns' <- mapM (quotedPattern dynamic binders) patterns
      (body, locals) <- rightSide rhs
      pure (call "clause" [EList patterns', body, EList locals])
    rightSide = quotedRhs dynamic binders
    binderName name = dynamicName (R.unqualifiedNameText name)

-- | The syntax tree of a literal pattern. A literal with an unboxed type
-- or a fractional literal is outside the subset.
patternLiteral :: Literal -> Maybe Expr
patternLiteral literal' =
  case literal' of
    LitSourceSpan _ inner -> patternLiteral inner
    LitInt number TInteger _ -> Just (pattern' "integerL" (integer number))
    LitChar char source -> Just (pattern' "charL" (EChar char source))
    LitString string _ -> Just (pattern' "stringL" (stringLiteral string))
    _ -> Nothing
  where
    pattern' constructor value = call "litP" [call constructor [value]]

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
