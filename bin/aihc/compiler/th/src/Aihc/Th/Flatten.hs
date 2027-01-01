{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Change a module after its splices into plain Haskell source text.
--
-- The result of a splice has two kinds of names that source text cannot
-- have:
--
-- * A name that is bound to its package and its module, as @NameG@ gives
--   it. Its text holds the package and the module (see
--   'Aihc.Resolve.Types.exactNameText'). This module writes it as a
--   qualified name, and adds a qualified import of a module that exports
--   it.
-- * A unique name, as @newName@ gives it. Its text has the mark @#u@ or
--   @#l@ and a number. This module gives it a new identifier that no other
--   name of the module has. A top-level name from @newName@ keeps its
--   occurrence name if it can, because the source finds it by that name.
--
-- The module also removes the imports of the quote library that the
-- compiler adds, and the extensions that the source text does not need
-- after the splices and the preprocessors.
module Aihc.Th.Flatten
  ( FlatScope (..),
    flattenModule,
    hasTypedSpliceResult,
    spliceResultTypes,
    signSpliceResults,
    plainStars,
    bindGroupNames,
    exactNames,
    HiddenName (..),
    hiddenNames,
    hiddenNameLine,
    parseHiddenNameLine,
    isBuiltinSyntax,
    renderFlatModule,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Pretty ()
import Aihc.Parser.Syntax
import Aihc.Resolve.Syntax qualified as Resolved
import Aihc.Resolve.Syntax.Traverse (collected, runCollect)
import Aihc.Resolve.Syntax.Traverse qualified as ResolvedWalk
import Aihc.Resolve.Types (Entity (EntityGlobal), GlobalName (..), PackageId (..), ResolutionNamespace (..), ResolutionResult (..), Resolved (..), decodeExactText, exactNameText)
import Aihc.Tc.Annotations (TcOccurrence (..))
import Aihc.Tc.Syntax qualified as Tc
import Aihc.Tc.Syntax.Traverse qualified as TcWalk
import Aihc.Tc.Types (TcType (..))
import Aihc.Th.Convert (typeResultFromTree)
import Aihc.Th.Quote (moduleHasQuote, qualifiedImport, quoteImports)
import Aihc.Th.Reify (typeTree)
import Aihc.Th.Scope (ScopeWalk (..), bindOccurrences, declBinders, valueBinders, walkScope)
import Aihc.Th.Walk (gmapM, gmapQ, gmapT)
import Control.Monad.Trans.State.Strict (State, evalState, execState, get, put)
import Data.Char (isDigit)
import Data.Data (Data)
import Data.Functor.Identity (Identity (..))
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (eqT, (:~:) (Refl))
import Prettyprinter (LayoutOptions (..), PageWidth (..), layoutPretty, pretty)
import Prettyprinter.Render.Text (renderStrict)

-- | What the change needs to know about the scope of the module.
data FlatScope = FlatScope
  { -- | The package id of the package of the module.
    flatPackage :: !PackageId,
    -- | The name of the module.
    flatModule :: !Text,
    -- | The names of the modules that export a top-level entity, of the
    -- modules that the module can import. The first module is the best
    -- one to import.
    flatExporters :: GlobalName -> [Text],
    -- | True when the module gets the implicit import of the Prelude.
    flatImplicitPrelude :: !Bool,
    -- | Write a name that no module exports. The name then comes from the
    -- module that defines it, and the flat module compiles only when that
    -- module exports it. See 'hiddenNames'.
    flatAllowHidden :: !Bool
  }

-- | The prefix of the alias of each import that the change adds. A source
-- module does not usually use this prefix, so an added alias does not
-- change the meaning of a name of the source.
flatImportPrefix :: Text
flatImportPrefix = "Flat"

-- | Change a module after its splices into a module that has only source
-- names. The result is a message for each name that the change cannot
-- write.
flattenModule :: FlatScope -> Module -> Either [Text] Module
flattenModule scope modu =
  case problems of
    [] ->
      Right
        modu'
          { moduleLanguagePragmas = flatPragmas modu',
            moduleImports = keptImports <> implicitPrelude <> addedImports
          }
    _ -> Left problems
  where
    plain = promoteConstructors (plainTuplePatterns (removeTypedSpliceResults modu))
    globals = nub (sort (exactNames plain))
    chosen = [(global, qualifierOf scope global) | global <- globals]
    qualifiers = Map.fromList [(global, home) | (global, Right (Just home)) <- chosen]
    builtins = Set.fromList [global | (global, Right Nothing) <- chosen]
    exactProblems = [problem | (_, Left problem) <- chosen]
    -- A binder, such as a method of an instance, has no qualifier. Its name
    -- is the name of the entity.
    qualified = rewriteNameTexts (\text -> maybe text globalNameText (decodeExactText text)) (rewriteNames (qualifyName' qualifiers builtins) plain)
    captured = captureVariables qualified
    (renames, topLevel, uniqueProblems) = uniqueRenames captured
    modu' = renameUniques renames (rewriteNames (qualifyTopLevel (flatModule scope) topLevel) captured)
    problems = exactProblems <> uniqueProblems
    addedImports = map flatImport (Set.toAscList (Set.fromList (filter (T.isPrefixOf (flatImportPrefix <> ".")) (Map.elems qualifiers))))
    -- An import of the Prelude, also a qualified one, stops the implicit
    -- import of the Prelude. Thus the module then needs the implicit import
    -- as an explicit import.
    implicitPrelude =
      [ (flatImport (flatImportPrefix <> ".Prelude")) {importDeclQualified = False, importDeclAs = Nothing}
      | flatImplicitPrelude scope,
        any ((== "Prelude") . importDeclModule) addedImports,
        all ((/= "Prelude") . importDeclModule) keptImports
      ]
    usedQualifiers = Set.fromList (mapMaybe nameQualifier (moduleNames modu'))
    -- An import of the quote library stays only when a name of the module
    -- uses its alias, as the result of a typed splice does.
    quoteAliases = Set.fromList (mapMaybe importDeclAs quoteImports)
    keptImports =
      [ importDecl
      | importDecl <- moduleImports modu,
        maybe True (\alias -> alias `Set.notMember` quoteAliases || alias `Set.member` usedQualifiers) (importDeclAs importDecl)
      ]

-- | Replace each expression @typedSpliceResult e r@ with @r@. The compiler
-- puts the result of a typed splice @$$e@ in this expression, so that the
-- result gets the type of @e@ (see 'Aihc.Th.Splices.typedSpliceResult').
-- The function is in the quote library of aihc, and plain Haskell does not
-- have it. Without it, the type of @r@ comes only from its position, or
-- from the signature of 'signSpliceResults'.
removeTypedSpliceResults :: (Data syntax) => syntax -> syntax
removeTypedSpliceResults = changeTypedSpliceResults (const id)

-- | Replace each expression @typedSpliceResult e r@ with the result of the
-- function for @e@ and @r@.
changeTypedSpliceResults :: (Data syntax) => (Expr -> Expr -> Expr) -> syntax -> syntax
changeTypedSpliceResults change = go
  where
    go :: forall value. (Data value) => value -> value
    go value =
      case eqT @value @Expr of
        Just Refl | Just (body, result) <- typedSpliceParts value -> change body (go result)
        _ -> gmapT go value

-- | The body and the result of an expression @typedSpliceResult e r@.
typedSpliceParts :: Expr -> Maybe (Expr, Expr)
typedSpliceParts expr =
  case peelExprSourceSpan expr of
    EApp applied result
      | EApp function body <- peelExprSourceSpan applied,
        EVar name <- peelExprSourceSpan function,
        isTypedSpliceName (nameQualifier name) (nameText name) ->
          Just (body, result)
    _ -> Nothing

isTypedSpliceName :: Maybe Text -> Text -> Bool
isTypedSpliceName qualifier text =
  text == "typedSpliceResult" && qualifier `elem` [Just alias | Just alias <- map importDeclAs quoteImports]

-- | True when a module after its splices has the result of a typed splice.
hasTypedSpliceResult :: (Data syntax) => syntax -> Bool
hasTypedSpliceResult = go
  where
    go :: forall value. (Data value) => value -> Bool
    go value =
      case eqT @value @Expr of
        Just Refl | isJust (typedSpliceParts value) -> True
        _ -> or (gmapQ go value)

-- | The types of the results of the typed splices of a checked module. The
-- key is the source span of the body of the splice. The type checker gives
-- the type as the type argument of @typedSpliceResult@.
--
-- A type with a type variable is not in the result: the source text does
-- not always have a name for the variable.
spliceResultTypes :: Tc.Module -> Map SourceSpan Type
spliceResultTypes = Map.fromList . TcWalk.runCollect (TcWalk.walk TcWalk.idWalk {TcWalk.walkExpr = expression})
  where
    expression children expr = TcWalk.collected (resultType expr) *> children expr
    resultType expr =
      [ (key, signature)
      | Tc.EApp function body <- [expr],
        Tc.EVar name <- [Tc.peelExprSourceSpan function],
        isTypedSpliceName (Tc.nameQualifier name) (Tc.nameText name),
        Just key <- [bodySpan body],
        Just [ty] <- [tcOccTypeArgs <$> Tc.nameTc name],
        closed ty,
        Right signature <- [typeTree (const Nothing) ty >>= typeResultFromTree]
      ]
    bodySpan expr =
      case expr of
        Tc.ESourceSpan key _ -> Just key
        Tc.EParen inner -> bodySpan inner
        Tc.ETc _ inner -> bodySpan inner
        _ -> Nothing
    closed ty =
      case ty of
        TcTyConApp _ kindArguments arguments -> all closed (kindArguments <> arguments)
        TcArrowTy -> True
        TcFunTy argument result -> closed argument && closed result
        TcAppTy function argument -> closed function && closed argument
        TcTyLit _ -> True
        TcTyVar _ -> False
        TcMetaTv _ -> False
        TcForAllTy _ _ -> False
        TcQualTy _ _ -> False

-- | Give the result of each typed splice a signature with its type of
-- 'spliceResultTypes'. In @fromIntegral $$e@, only the body @e@ gives the
-- type of the splice, and the flat text does not have the body.
signSpliceResults :: Map SourceSpan Type -> Module -> Module
signSpliceResults types = changeTypedSpliceResults sign
  where
    sign body result = maybe result (EParen . ETypeSig result) (bodySpan body >>= (`Map.lookup` types))
    bodySpan expr =
      case expr of
        ESourceSpan key _ -> Just key
        EParen inner -> bodySpan inner
        _ -> Nothing

-- | The qualifier of a name that is bound to its package and its module.
-- 'Nothing' is a name of built-in syntax, which has no qualifier. A name
-- of the module itself has the name of the module as its qualifier, as
-- Haskell permits.
qualifierOf :: FlatScope -> GlobalName -> Either Text (Maybe Text)
qualifierOf scope global
  | isBuiltinSyntax (globalNameText global) = Right Nothing
  | globalNamePackage global == flatPackage scope && globalNameModule global == flatModule scope = Right (Just (flatModule scope))
  | otherwise =
      case flatExporters scope global of
        [] | flatAllowHidden scope -> Right (Just (alias (globalNameModule global)))
        [] ->
          Left
            ( "No module that the module can import exports "
                <> globalNameText global
                <> " of the module "
                <> globalNameModule global
                <> " of the package "
                <> packageIdText (globalNamePackage global)
                <> "."
            )
        best : _ -> Right (Just (alias best))
  where
    alias home = flatImportPrefix <> "." <> home

-- | The names of a syntax tree after its splices that no module exports. The
-- flat module has these names only when the scope permits them.
hiddenNames :: (Data syntax) => FlatScope -> syntax -> [GlobalName]
hiddenNames scope modu =
  [ global
  | global <- nub (sort (exactNames (removeTypedSpliceResults modu))),
    not (isBuiltinSyntax (globalNameText global)),
    (globalNamePackage global, globalNameModule global) /= (flatPackage scope, flatModule scope),
    null (flatExporters scope global)
  ]

-- | A name of 'hiddenNames'.
data HiddenName
  = -- | The module that defines the name does not export it.
    HiddenByModule !GlobalName
  | -- | The module that defines the name exports it, but the package of the
    -- flat module cannot import that module.
    HiddenByPackage !GlobalName
  deriving (Eq, Ord, Show)

-- | The line of the comment at the start of a flat module that gives a
-- hidden name: its kind, its namespace, its package, its module, and the
-- name.
hiddenNameLine :: HiddenName -> Text
hiddenNameLine hidden =
  case hidden of
    HiddenByModule global -> line "hidden-name:" global
    HiddenByPackage global -> line "hidden-package-name:" global
  where
    line mark global = T.unwords [mark, if globalNameNamespace global == ResolutionNamespaceType then "type" else "term", packageIdText (globalNamePackage global), globalNameModule global, globalNameText global]

-- | The hidden name that a line of a flat module gives. See
-- 'hiddenNameLine'.
parseHiddenNameLine :: Text -> Maybe HiddenName
parseHiddenNameLine line =
  case T.words line of
    ["--", mark, space, package, home, text] ->
      let global = GlobalName text (PackageId package) home (if space == "type" then ResolutionNamespaceType else ResolutionNamespaceTerm)
       in case mark of
            "hidden-name:" -> Just (HiddenByModule global)
            "hidden-package-name:" -> Just (HiddenByPackage global)
            _ -> Nothing
    _ -> Nothing

-- | True for the text of a name that the source syntax gives with special
-- syntax, and that thus has no qualified form.
isBuiltinSyntax :: Text -> Bool
isBuiltinSyntax text =
  text `elem` [":", "[]", "()", "->"]
    || ( T.isPrefixOf "(" text
           && T.isSuffixOf ")" text
           && T.all (`elem` ['(', ')', ',', '#', ' ']) text
       )

-- | The qualified import of a module, from the alias that 'qualifierOf'
-- gives. The alias of a name of the module itself gives no import.
flatImport :: Text -> ImportDecl
flatImport alias =
  qualifiedImport (Just alias) (T.drop (T.length flatImportPrefix + 1) alias)

qualifyName' :: Map GlobalName Text -> Set GlobalName -> Name -> Name
qualifyName' qualifiers builtins name =
  case decodeExactText (nameText name) of
    Just global
      | Just qualifier <- Map.lookup global qualifiers -> name {nameQualifier = Just qualifier, nameText = globalNameText global}
      | global `Set.member` builtins -> name {nameQualifier = Nothing, nameText = globalNameText global}
    _ -> name

-- | The extensions of the module after the change. The preprocessors ran,
-- and no splice is left. A quote that is left needs only the quotes of
-- @TemplateHaskellQuotes@. The result of a splice can have syntax that the
-- source module does not permit, thus the module gets the extensions of
-- its syntax.
flatPragmas :: Module -> [ExtensionSetting]
flatPragmas modu =
  nub (concatMap change (moduleLanguagePragmas modu) <> map EnableExtension (syntaxExtensions modu))
  where
    change setting =
      case setting of
        EnableExtension CPP -> []
        EnableExtension QuasiQuotes -> []
        EnableExtension TemplateHaskell
          | moduleHasQuote modu -> [EnableExtension TemplateHaskellQuotes]
          | otherwise -> []
        _ -> [setting]

-- | The extensions that only permit a form of syntax, and that the syntax
-- tree needs. An extension that also changes a type is not in the result.
syntaxExtensions :: (Data syntax) => syntax -> [Extension]
syntaxExtensions = Set.toAscList . go
  where
    go :: forall value. (Data value) => value -> Set Extension
    go value = Set.unions (Set.fromList (own value) : gmapQ go value)
    own :: forall value. (Data value) => value -> [Extension]
    own value
      | Just Refl <- eqT @value @Expr = expression value
      | Just Refl <- eqT @value @Pattern = pattern' value
      | Just Refl <- eqT @value @Literal = literal value
      | Just Refl <- eqT @value @Type = type' value
      | Just Refl <- eqT @value @Name = hash (nameText value)
      | Just Refl <- eqT @value @UnqualifiedName = hash (unqualifiedNameText value)
      | otherwise = []
    expression expr =
      case expr of
        EInt _ kind _ -> integer kind
        EFloat _ kind _ -> [MagicHash | kind /= TFractional]
        ECharHash {} -> [MagicHash]
        EStringHash {} -> [MagicHash]
        EMultiWayIf {} -> [MultiWayIf]
        ELambdaCase {} -> [LambdaCase]
        ELambdaCases {} -> [LambdaCase]
        ETuple flavor fields -> [UnboxedTuples | flavor == Unboxed] <> [TupleSections | any isNothing fields, any isJust fields]
        EUnboxedSum {} -> [UnboxedSums]
        ETypeApp {} -> [TypeApplications]
        ERecordCon _ _ True -> [RecordWildCards]
        EDo _ DoMdo -> [RecursiveDo]
        EApp function argument -> [BlockArguments | any isBlock [function, argument]]
        _ -> []
    pattern' pat =
      case pat of
        PStrict {} -> [BangPatterns]
        PView {} -> [ViewPatterns]
        PTuple Unboxed _ -> [UnboxedTuples]
        PUnboxedSum {} -> [UnboxedSums]
        PRecord _ _ True -> [RecordWildCards]
        _ -> []
    literal lit =
      case lit of
        LitInt _ kind _ -> integer kind
        LitFloat _ kind _ -> [MagicHash | kind /= TFractional]
        LitCharHash {} -> [MagicHash]
        LitStringHash {} -> [MagicHash]
        _ -> []
    type' ty =
      case ty of
        TForall {} -> [ExplicitForAll]
        TKindSig {} -> [KindSignatures]
        TTuple Unboxed _ _ -> [UnboxedTuples]
        TUnboxedSum {} -> [UnboxedSums]
        _ -> []
    integer kind
      | kind == TInteger = []
      | kind `elem` [TIntHash, TWordHash] = [MagicHash]
      | otherwise = [ExtendedLiterals, MagicHash]
    hash text = [MagicHash | T.isSuffixOf "#" text, isIdentifier text]
    -- An argument of this form has no parentheses in the text.
    isBlock expr =
      case peelExprSourceSpan expr of
        ELambdaPats {} -> True
        ELambdaCase {} -> True
        ELambdaCases {} -> True
        ELetDecls {} -> True
        EIf {} -> True
        EMultiWayIf {} -> True
        ECase {} -> True
        EDo {} -> True
        _ -> False

-- | Make the text of a type operator @*@ legal. The source text of a module
-- has either @*@ for the kind @Type@ or the operator @*@, and the extension
-- @StarIsType@ makes the choice. A splice can declare the operator in a
-- module with this extension. Then the module gets @NoStarIsType@, and each
-- @*@ for the kind gets the name @Type@ of the given package.
plainStars :: PackageId -> Module -> Module
plainStars prim modu
  | hasStarOperator modu = (nameStars modu) {moduleLanguagePragmas = nub (moduleLanguagePragmas modu <> [DisableExtension StarIsType])}
  | otherwise = modu
  where
    nameStars :: forall value. (Data value) => value -> value
    nameStars value =
      case eqT @value @Type of
        Just Refl | TStar _ <- value -> TCon (mkName Nothing NameConId (exactNameText kindType)) Unpromoted
        _ -> gmapT nameStars value
    kindType = GlobalName {globalNameText = "Type", globalNamePackage = prim, globalNameModule = "GHC.Types", globalNameNamespace = ResolutionNamespaceType}

-- | Bind the names that the declaration groups of a module keep apart. A
-- top-level splice divides the declarations into groups, and a declaration
-- does not see the groups below it. The flat text has no splices, thus it
-- has only one group. There, a declaration of a lower group can make an
-- imported name ambiguous, or can hide a constructor in a type. Such a name
-- gets its definition, and 'flattenModule' then writes it with its module.
--
-- The first argument resolves the module with the given starts of the
-- declaration groups. The function resolves the module with its groups and
-- with one group, and it compares the two results of each name. Thus it
-- does not need the rules for the scope of a local variable. An error in
-- the second result is also a difference.
--
-- The resolver finds the field of a record pattern or of a record
-- construction through its constructor. Thus a lower declaration does not
-- make such a field ambiguous, and it keeps its plain name.
bindGroupNames :: ([Int] -> Module -> [Resolved.Module]) -> [Int] -> Module -> Module
bindGroupNames _ [] modu = modu
bindGroupNames resolve starts modu
  | Map.null changed = modu
  | otherwise = modu {moduleDecls = plainPuns (numberNames bound (moduleDecls modu))}
  where
    numbered = modu {moduleDecls = numberNames (\number name -> name {nameSourceSpan = numberSpan number}) (moduleDecls modu)}
    changed = Map.differenceWith (\own whole -> if own == whole then Nothing else Just own) (globals starts) (globals [])
    bound number name =
      case Map.lookup number changed of
        Just global -> name {nameQualifier = Nothing, nameText = exactNameText global}
        Nothing -> name
    -- The resolver keeps the span of each name, thus the span can hold the
    -- number of the name. The span is empty, and no syntax has such a span.
    numberSpan number = SourceSpan number number
    globals groupStarts =
      Map.fromList
        [ (number, global)
        | (SourceSpan number end, global) <- runCollect (ResolvedWalk.walk ResolvedWalk.idWalk {ResolvedWalk.walkName = collectName}) (concatMap Resolved.moduleDecls (resolve groupStarts numbered)),
          number == end
        ]
    collectName children name =
      children name
        <* collected
          [ (Resolved.nameSourceSpan name, global)
          | Just (ResolutionOk resolved) <- [Resolved.nameResolution name],
            EntityGlobal global <- [resolutionTarget resolved]
          ]

-- | Change each 'Name' of a syntax tree. The function gets the number of the
-- name in the order of the tree, from 1.
numberNames :: (Data syntax) => (Int -> Name -> Name) -> syntax -> syntax
numberNames change syntax = evalState (go syntax) 1
  where
    go :: forall value. (Data value) => value -> State Int value
    go value =
      case eqT @value @Name of
        Just Refl -> do
          number <- get
          put (number + 1)
          pure (change number value)
        Nothing -> gmapM go value

-- | Write a record pun @r {x}@ as @r {x = x}@ when the field is bound to its
-- package and its module. The variable then keeps its name.
plainPuns :: (Data syntax) => syntax -> syntax
plainPuns = go
  where
    go :: forall value. (Data value) => value -> value
    go value
      | Just Refl <- eqT @value @(RecordField Expr) = plain (gmapT go value)
      | Just Refl <- eqT @value @(RecordField Pattern) = plain (gmapT go value)
      | otherwise = gmapT go value
    plain field
      | isJust (decodeExactText (nameText (recordFieldName field))) = field {recordFieldPun = False}
      | otherwise = field

-- | True when a type or the head of a declaration has the operator @*@
-- without a qualifier. An expression can always have this operator.
hasStarOperator :: (Data syntax) => syntax -> Bool
hasStarOperator = go
  where
    go :: forall value. (Data value) => value -> Bool
    go value = own value || or (gmapQ go value)
    own :: forall value. (Data value) => value -> Bool
    own value
      | Just Refl <- eqT @value @Type = type' value
      | Just Refl <- eqT @value @(BinderHead UnqualifiedName) = binder (binderHeadName value)
      | Just Refl <- eqT @value @Decl, DeclStandaloneKindSig name _ <- value = binder name
      | otherwise = False
    type' ty =
      case ty of
        TCon name _ -> star name
        TInfix _ name _ _ -> star name
        _ -> False
    star name = isNothing (nameQualifier name) && nameText name == "*"
    binder name = unqualifiedNameText name == "*"

-- | A splice can give a pattern of a tuple, a unit, or an empty list by the
-- name of its constructor. The source syntax of such a pattern has no name.
plainTuplePatterns :: (Data syntax) => syntax -> syntax
plainTuplePatterns = go
  where
    go :: forall value. (Data value) => value -> value
    go value =
      case eqT @value @Pattern of
        Just Refl -> change (gmapT go value)
        Nothing -> gmapT go value
    change pat =
      case pat of
        PCon name [] fields
          | Just global <- decodeExactText (nameText name) -> fromMaybe pat (special (globalNameText global) fields)
        _ -> pat
    special text fields
      | text == "()" && null fields = Just (PTuple Boxed [])
      | text == "[]" && null fields = Just (PList [])
      | Just commas <- tupleCommas text,
        length fields == T.length commas + 1 =
          Just (PTuple Boxed fields)
      | otherwise = Nothing

-- | The commas in the name of a constructor of a tuple.
tupleCommas :: Text -> Maybe Text
tupleCommas text = do
  commas <- T.stripPrefix "(" text >>= T.stripSuffix ")"
  if not (T.null commas) && T.all (== ',') commas then Just commas else Nothing

-- | Give a promotion tick to each data constructor in a type. A splice can
-- name such a constructor with @ConT@, and its name then tells that it is
-- a constructor. In the source text, only the tick tells it when a type has
-- the same name.
promoteConstructors :: (Data syntax) => syntax -> syntax
promoteConstructors = go
  where
    go :: forall value. (Data value) => value -> value
    go value =
      case eqT @value @Type of
        Just Refl -> change (gmapT go value)
        Nothing -> gmapT go value
    change ty =
      case ty of
        TCon name _ | isConstructor name -> fromMaybe (TCon name Promoted) (special . globalNameText =<< decodeExactText (nameText name))
        TInfix left name Unpromoted right | isConstructor name -> TInfix left name Promoted right
        _ -> ty
    isConstructor name = (globalNameNamespace <$> decodeExactText (nameText name)) == Just ResolutionNamespaceTerm
    -- The source text @'([])@ is not legal: a tick cannot be before the name
    -- of a list, a unit, or a tuple in parentheses.
    special text
      | text == "()" = Just (TTuple Boxed Promoted [])
      | text == "[]" = Just (TList Promoted [])
      | Just commas <- tupleCommas text = Just (TBuiltinCon (BuiltinTuple Boxed (T.length commas + 1)) Promoted)
      | otherwise = Nothing

-- | The names of a syntax tree that are bound to their package and their
-- module, in the order of the tree. The binder of a method of an instance
-- is also such a name: the module must import the method of the class.
exactNames :: (Data syntax) => syntax -> [GlobalName]
exactNames syntax = mapMaybe exactName (moduleNames syntax) <> mapMaybe decodeExactText (methodBinders syntax)
  where
    exactName name
      | isJust (nameQualifier name) = Nothing
      | otherwise = decodeExactText (nameText name)

-- | The texts of the methods that the instances of a syntax tree bind.
methodBinders :: (Data syntax) => syntax -> [Text]
methodBinders = go
  where
    go :: forall value. (Data value) => value -> [Text]
    go value =
      case eqT @value @InstanceDeclItem of
        Just Refl | InstanceItemBind binding <- value -> valueBinders binding
        _ -> concat (gmapQ go value)

-- | Give a variable with no unique mark the text of the unique local
-- binder that captures it. GHC finds a local binder by its occurrence
-- name, also when the binder has a unique name from @newName@. Name
-- resolution has the same rule, but the flat text has a different
-- identifier for the binder. The type variables have the text of their
-- binder already. A field name is not a variable, thus the change is only
-- for the names of an expression.
captureVariables :: Module -> Module
captureVariables = runIdentity . walk Map.empty
  where
    walk :: forall value. (Data value) => Map Text Text -> value -> Identity value
    walk = walkScope ScopeWalk {walkBind = bindOccurrences, walkNode = change}
    change :: forall value. (Data value) => Map Text Text -> value -> Maybe (Identity value)
    change scope value =
      case eqT @value @Expr of
        Just Refl ->
          case value of
            EVar name -> Just (pure (EVar (captured scope name)))
            EInfix left name right -> Just ((\left' -> EInfix left' (captured scope name)) <$> walk scope left <*> walk scope right)
            ESectionL left name -> Just ((`ESectionL` captured scope name) <$> walk scope left)
            ESectionR name right -> Just (ESectionR (captured scope name) <$> walk scope right)
            _ -> Nothing
        Nothing -> Nothing
    captured scope name
      | isNothing (nameQualifier name), Just unique <- Map.lookup (nameText name) scope = name {nameText = unique}
      | otherwise = name

-- | Write a use of a top-level value with its module, because a local
-- variable can hide the occurrence name that the value gets.
qualifyTopLevel :: Text -> Set Text -> Name -> Name
qualifyTopLevel home topLevel name
  | isNothing (nameQualifier name), nameText name `Set.member` topLevel = name {nameQualifier = Just home}
  | otherwise = name

-- | The 'Name' values of a syntax tree, in the order of the tree.
moduleNames :: (Data syntax) => syntax -> [Name]
moduleNames = go
  where
    go :: forall value. (Data value) => value -> [Name]
    go value =
      case eqT @value @Name of
        Just Refl -> [value]
        Nothing -> concat (gmapQ go value)

-- | Change each 'Name' of a syntax tree.
rewriteNames :: (Data syntax) => (Name -> Name) -> syntax -> syntax
rewriteNames change = go
  where
    go :: forall value. (Data value) => value -> value
    go value =
      case eqT @value @Name of
        Just Refl -> change value
        Nothing -> gmapT go value

-- | The texts of the names of a syntax tree. A literal and a pragma have no
-- names, so the walk does not go into them.
nameTexts :: (Data syntax) => syntax -> [Text]
nameTexts = go
  where
    go :: forall value. (Data value) => value -> [Text]
    go value
      | Just Refl <- eqT @value @Text = [value]
      | isJust (eqT @value @Literal) || isJust (eqT @value @Pragma) = []
      | otherwise = concat (gmapQ go value)

-- | Change each text of a name of a syntax tree. See 'nameTexts'.
rewriteNameTexts :: (Data syntax) => (Text -> Text) -> syntax -> syntax
rewriteNameTexts change = go
  where
    go :: forall value. (Data value) => value -> value
    go value
      | Just Refl <- eqT @value @Text = change value
      | isJust (eqT @value @Literal) || isJust (eqT @value @Pragma) = value
      | otherwise = gmapT go value

-- | The parts of the text of a unique name: the occurrence name without
-- its trailing hash marks, the trailing hash marks, and the mark with the
-- number. For example, @x##u12@ gives @x@, @#@ and @u12@. When a program
-- makes a new unique name from the text of a unique name, as @x#u12#u13@,
-- the occurrence name is @x@.
uniqueParts :: Text -> Maybe (Text, Text, Text)
uniqueParts text =
  case T.breakOnEnd "#" text of
    (before, mark)
      | Just (kind, number) <- T.uncons mark,
        kind `elem` ['u', 'l'],
        not (T.null number),
        T.all isDigit number,
        let occurrence = T.dropEnd 1 before,
        not (T.null occurrence) ->
          case uniqueParts occurrence of
            Just (base, hashes, _) -> Just (base, hashes, mark)
            Nothing ->
              let base = T.dropWhileEnd (== '#') occurrence
               in Just (base, T.drop (T.length base) occurrence, mark)
    _ -> Nothing

-- | A new identifier for each unique name of a module. The new
-- identifier is the occurrence name with a number, and it is different
-- from each other name of the tree. The numbers start at 1 for each
-- occurrence name, in the order of the tree. Thus the result does not
-- depend on the numbers that the compiler gave to the unique names.
--
-- The occurrence name of a top-level type finds the type, also when the
-- type has a unique name. An export item and the equations of a type family
-- of @singletons@ use this. Thus such a type keeps its occurrence name when
-- the module uses the occurrence name, and when no other top-level type has
-- it.
--
-- A top-level value also keeps its occurrence name when no other top-level
-- value has it. The export list and the declarations of the source name
-- the lens @ident@ that a splice makes with @newName "ident"@. The second
-- result has the texts of these values.
uniqueRenames :: Module -> (Map Text Text, Set Text, [Text])
uniqueRenames modu =
  (renames, Map.keysSet keptValues, problems)
  where
    texts = nub (nameTexts modu)
    uniques = [(text, parts) | text <- texts, Just parts <- [uniqueParts text]]
    taken = Set.fromList [text | text <- texts, not (isJust (uniqueParts text))]
    problems =
      [ "The change cannot give a new name to the unique operator " <> base <> "."
      | (_, (base, _, _)) <- uniques,
        not (isIdentifier base)
      ]
    items = [(text, parts) | (text, parts@(base, _, _)) <- uniques, isIdentifier base]
    renames = Map.unions [kept, keptValues, snd (execState (mapM_ fresh items) (taken, Map.empty))]
    types = nub (mapMaybe (typeText . peelDeclSourceSpan) (moduleDecls modu))
    kept = Map.filter (`Set.member` taken) (onlyOne types)
    keptValues = onlyOne (nub (declBinders (moduleDecls modu)))
    -- The unique binders whose occurrence name no other of the binders has.
    onlyOne binders =
      Map.fromList
        [ (text, occurrence)
        | (text, (base, hashes, _)) <- items,
          text `Set.member` Set.fromList binders,
          let occurrence = base <> hashes,
          Map.lookup occurrence counts == Just (1 :: Int)
        ]
      where
        counts = Map.fromListWith (+) [(maybe binder (\(base, hashes, _) -> base <> hashes) (uniqueParts binder), 1) | binder <- binders]
    typeText decl =
      case decl of
        DeclData dataDecl -> headText (dataDeclHead dataDecl)
        DeclNewtype newtypeDecl -> headText (newtypeDeclHead newtypeDecl)
        DeclTypeSyn synonym -> headText (typeSynHead synonym)
        DeclClass classDecl -> headText (classDeclHead classDecl)
        DeclDataFamilyDecl family -> headText (dataFamilyDeclHead family)
        DeclTypeFamilyDecl family | TCon name _ <- typeFamilyDeclHead family -> Just (nameText name)
        _ -> Nothing
    headText = Just . unqualifiedNameText . binderHeadName
    fresh :: (Text, (Text, Text, Text)) -> State (Set Text, Map Text Text) ()
    fresh (text, (base, hashes, _)) = do
      (used, known) <- get
      let candidate number = base <> "_" <> T.pack (show number) <> hashes
          pick number
            | candidate number `Set.member` used = pick (number + 1)
            | otherwise = candidate number
          new = pick (1 :: Int)
      put (Set.insert new used, Map.insert text new known)

-- | True for the text of an identifier, not of an operator.
isIdentifier :: Text -> Bool
isIdentifier text =
  case T.uncons text of
    Just (first, _) -> first == '_' || first `notElem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
    Nothing -> False

renameUniques :: (Data syntax) => Map Text Text -> syntax -> syntax
renameUniques renames
  | Map.null renames = id
  | otherwise = rewriteNameTexts (\text -> Map.findWithDefault text text renames)

-- | The source text of a module after 'flattenModule'. The first argument
-- is the text of a comment at the start of the module, one line for each
-- line of the text.
renderFlatModule :: [Text] -> Module -> Text
renderFlatModule header modu =
  T.unlines (map ("-- " <>) header) <> renderStrict (layoutPretty (LayoutOptions (AvailablePerLine 100 1)) (pretty modu)) <> "\n"
