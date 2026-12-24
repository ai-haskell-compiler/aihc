{-# LANGUAGE OverloadedStrings #-}

-- | The match of patterns and guards against the models of
-- "Aihc.Tc.Coverage.Model".
module Aihc.Tc.Coverage.Match
  ( Clause (..),
    modelLimit,
    matchClause,
    scrutineeVar,
    patternType,
    alwaysMatches,
    guardAlwaysHolds,
  )
where

import Aihc.Resolve (Entity (..), GlobalName (..), ResolutionResult (..), Resolved (..))
import Aihc.Tc.Annotations (TcAnnotation (..), TcBinderAnnotation (..), TcOccurrence (..), TcPatternAnnotation (..), TcWrapped (..), typeAnnotation)
import Aihc.Parser.Syntax (floatValueToRational)
import Aihc.Tc.Coverage.Model
import Aihc.Tc.Coverage.Types
import Aihc.Tc.Env (DataConInfo (..), PatSynInfo (..))
import Aihc.Tc.Syntax
import Aihc.Tc.Syntax.Traverse (Walk (..), idWalk, walk)
import Aihc.Tc.Types
import Control.Applicative ((<|>))
import Data.Char (isUpper)
import Data.Functor.Identity (Identity (..))
import Data.List qualified as List
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | One clause of a match: the patterns, and the guards of each guarded
-- right-hand side. A clause without guards has one empty list.
data Clause = Clause
  { clausePatterns :: ![Pattern],
    -- | The bindings that the guards can use.
    clauseBindings :: ![Decl],
    clauseGuards :: ![[GuardQualifier]]
  }

-- | The models that a match divides its input into.
data Outcome = Outcome
  { matched :: [Model],
    unmatched :: [Model]
  }

-- | The maximum number of models, as @-fmax-pmcheck-models@ of GHC.
--
-- The number of models can increase exponentially with the number of
-- clauses. The check drops the models above the limit. Each model that
-- stays describes values that exist. Thus the limit can hide a warning, but
-- it does not cause a false warning.
modelLimit :: Int
modelLimit = 30

limited :: [Model] -> [Model]
limited = take modelLimit

-- | Run a match for each model.
overModels :: (Model -> Outcome) -> [Model] -> Outcome
overModels match models =
  let outcomes = map match models
   in Outcome (limited (concatMap matched outcomes)) (limited (concatMap unmatched outcomes))

-- | Match one clause against the variables of the match. The first result
-- has the models of each guarded right-hand side. The second result has the
-- values that the clause does not match.
matchClause :: Facts -> [Var] -> Clause -> [Model] -> ([[Model]], [Model])
matchClause facts vars clause models =
  (bodies, limited (unmatched patterns <> rest))
  where
    patterns = overModels (matchPatterns facts (zip (clausePatterns clause) vars)) models
    (rest, bodies) = List.mapAccumL guarded (map (bindSimpleLets facts (clauseBindings clause)) (matched patterns)) (clauseGuards clause)
    guarded current qualifiers =
      let outcome = overModels (matchGuards facts qualifiers) current
       in (unmatched outcome, matched outcome)

-- | Match patterns from left to right.
matchPatterns :: Facts -> [(Pattern, Var)] -> Model -> Outcome
matchPatterns facts = inSequence (uncurry (matchPattern facts))

matchGuards :: Facts -> [GuardQualifier] -> Model -> Outcome
matchGuards facts = inSequence (matchGuard facts)

-- | Each item of the list must match.
inSequence :: (item -> Model -> Outcome) -> [item] -> Model -> Outcome
inSequence match items model =
  case items of
    [] -> Outcome [model] []
    item : rest ->
      let first = match item model
          others = overModels (inSequence match rest) (matched first)
       in Outcome (matched others) (unmatched first <> unmatched others)

matchGuard :: Facts -> GuardQualifier -> Model -> Outcome
matchGuard facts qualifier model =
  case qualifier of
    GuardSourceSpan _ inner -> matchGuard facts inner model
    GuardLet decls -> Outcome [bindSimpleLets facts decls model] []
    GuardPat pat expr ->
      let (var, model') = scrutineeVar facts expr model
       in matchPattern facts pat var model'
    GuardExpr expr
      | guardAlwaysHolds qualifier -> Outcome [model] []
      | otherwise ->
          let (var, model') = scrutineeVar facts expr model
              typed = setModelType facts (Just (TcTyConApp (factBoolTyCon facts) [] [])) var model'
           in case boolCon facts "True" of
                Just true -> matchCon facts true [] [] var typed
                Nothing -> Outcome [model] [model]

-- | Whether a guard is @otherwise@ or @True@.
guardAlwaysHolds :: GuardQualifier -> Bool
guardAlwaysHolds qualifier =
  case qualifier of
    GuardSourceSpan _ inner -> guardAlwaysHolds inner
    GuardLet _ -> True
    GuardPat pat _ -> alwaysMatches pat
    GuardExpr expr ->
      case plainExpr expr of
        EVar name
          | Just (EntityGlobal global) <- resolvedNameEntity name ->
              (globalNameText global, globalNameModule global) `elem` [("otherwise", "GHC.Internal.Base"), ("True", "GHC.Types")]
        _ -> False

boolCon :: Facts -> Text -> Maybe Con
boolCon facts name =
  List.find ((== name) . conName) =<< dataConstructors facts (TcTyConApp (factBoolTyCon facts) [] [])

-- | A binding such as @y = x@ gives the value of @x@ to @y@. When the group
-- also binds @x@, that binding goes first.
bindSimpleLets :: Facts -> [Decl] -> Model -> Model
bindSimpleLets facts decls model
  | null bindings = model
  | otherwise = snd (List.foldl' bind ([], model) bindings)
  where
    bindings = [(entity, body) | (name, body) <- mapMaybe (simpleBinding . peelDecl) decls, Just entity <- [resolvedBinderEntity name]]
    bind (done, current) (entity, body)
      | entity `elem` done = (done, current)
      | otherwise =
          let (done', before) = case plainExpr body of
                EVar name
                  | Just target <- resolvedNameEntity name,
                    Just targetBody <- lookup target bindings ->
                      bind (entity : done, current) (target, targetBody)
                _ -> (entity : done, current)
              (var, after) = scrutineeVar facts body before
           in (done', aliasVar entity var after)
    simpleBinding decl =
      case decl of
        DeclValue (FunctionBind name [Match {matchPats = [], matchRhs = UnguardedRhs _ _ body Nothing}]) -> Just (name, body)
        DeclValue (PatternBind _ pat (UnguardedRhs _ _ body Nothing)) | Just name <- variable pat -> Just (name, body)
        _ -> Nothing
    variable pat =
      case pat of
        PSourceSpan _ inner -> variable inner
        PTc _ inner -> variable inner
        PVar name -> Just name
        _ -> Nothing
    peelDecl decl =
      case decl of
        DeclSourceSpan _ inner -> peelDecl inner
        DeclTc _ inner -> peelDecl inner
        _ -> decl

-- | Whether a pattern matches each value. The test uses only the syntax.
alwaysMatches :: Pattern -> Bool
alwaysMatches pat =
  case pat of
    PSourceSpan _ inner -> alwaysMatches inner
    PTc _ inner -> alwaysMatches inner
    PParen inner -> alwaysMatches inner
    PAs _ inner -> alwaysMatches inner
    PStrict inner -> alwaysMatches inner
    PTypeSig inner _ -> alwaysMatches inner
    PIrrefutable _ -> True
    PVar _ -> True
    PWildcard -> True
    PTypeBinder _ -> True
    PTypeSyntax _ _ -> True
    PTuple _ items -> all alwaysMatches items
    _ -> False

-- | The type that the type checker found for the whole pattern.
patternType :: Pattern -> Maybe TcType
patternType pat =
  case pat of
    PSourceSpan _ inner -> patternType inner
    PParen inner -> patternType inner
    PStrict inner -> patternType inner
    PIrrefutable inner -> patternType inner
    PTypeSig inner _ -> patternType inner
    PTc (PatternType annotation) inner -> patternType inner <|> Just (annotatedType annotation inner)
    PTc _ inner -> patternType inner
    PVar name -> tcBinderAnnType <$> unqualifiedNameTc name
    PAs name inner -> patternType inner <|> (tcBinderAnnType <$> unqualifiedNameTc name)
    PLit _ literal -> literalType literal
    PNegLit _ literal -> literalType literal
    _ -> Nothing
  where
    literalType literal =
      case literal of
        LitSourceSpan _ inner -> literalType inner
        LitTc ty _ -> Just ty
        _ -> Nothing

-- | The type of a pattern. The annotation of a constructor or of a pattern
-- synonym can have the function type of the constructor.
annotatedType :: TcPatternAnnotation -> Pattern -> TcType
annotatedType annotation pat =
  case pat of
    PSourceSpan _ inner -> annotatedType annotation inner
    PCon _ _ items -> resultType (length (filter isField items)) (tcPatType annotation)
    PInfix {} -> resultType 2 (tcPatType annotation)
    _ -> tcPatType annotation

-- | The result of a constructor type with this number of fields. A
-- pattern of a simple constructor has the type of its value already.
resultType :: Int -> TcType -> TcType
resultType count ty =
  case ty of
    TcForAllTy _ body -> resultType count body
    TcQualTy _ body -> resultType count body
    TcFunTy _ result | count > 0 -> resultType (count - 1) result
    _ -> ty

matchPattern :: Facts -> Pattern -> Var -> Model -> Outcome
matchPattern facts pat var model =
  case pat of
    PSourceSpan _ inner -> matchPattern facts inner var model
    PParen inner -> matchPattern facts inner var model
    PTypeSig inner _ -> matchPattern facts inner var model
    PTc (PatternType annotation) inner -> matchAnnotated annotation inner
    PTc _ inner -> matchPattern facts inner var model
    PVar name -> matches (bindName name model)
    PWildcard -> matches model
    PTypeBinder _ -> matches model
    PTypeSyntax _ _ -> matches model
    PAs name inner -> matchPattern facts inner var (bindName name model)
    PStrict inner -> matchPattern facts inner var (forceVar var model)
    PIrrefutable _ -> matches model
    PTuple flavor items -> matchCon facts (tupleCon flavor (length items)) [] items var model
    PBuiltinCon (BuiltinTuple flavor arity) _ items -> matchCon facts (tupleCon flavor arity) [] (filter isField items) var model
    PUnboxedSum alternative arity inner ->
      matchCon facts (sumCon arity alternative) [] [inner] var model
    PCon name _ items -> matchNamed name [] (filter isField items)
    PInfix left name right -> matchNamed name [] [left, right]
    PList Nothing items -> matchList items
    PList (Just match) items
      -- The conversion of a list to a list is the identity.
      | Just (TcTyConApp tyCon _ _) <- modelType facts model var,
        tyCon == kindsListTyCon (factKinds facts) ->
          matchList items
      | otherwise ->
      let (view, model') = applicationVar (EVar (listMatchToList match)) Nothing var model
       in matchPattern facts (PList Nothing items) view model'
    PView expr inner ->
      let (view, model') = applicationVar expr (patternType inner) var model
       in matchPattern facts inner view model'
    POr alternatives -> matchOr alternatives
    PLit match literal -> matchLiteral match (peelLiteralSourceSpan literal) False
    PNegLit match literal -> matchLiteral match (peelLiteralSourceSpan literal) True
    PNPlusK _ name _ -> undecided {matched = map (bindName name) (matched undecided)}
    PRecord name fields _
      | null fields -> matchNamed name [] []
    _ -> undecided
  where
    matches result = Outcome [result] []
    -- The check knows nothing about the match.
    undecided = Outcome [model] [model]
    bindName name current = maybe current (\entity -> aliasVar entity var current) (resolvedBinderEntity name)
    typed ty = setModelType facts (Just ty) var
    matchAnnotated annotation inner =
      case inner of
        PCon name _ items -> withArguments name (filter isField items)
        PInfix left name right -> withArguments name [left, right]
        _ -> matchPattern facts inner var (known model)
      where
        ty = annotatedType annotation inner
        known = typed ty
        withArguments name items =
          case namedCon facts name (Just ty) of
            Just con -> matchCon facts con (tcPatTypeArgs annotation) items var (known model)
            Nothing -> undecided
    matchNamed name arguments items =
      case namedCon facts name (modelType facts model var) of
        Just con -> matchCon facts con arguments items var model
        Nothing -> undecided
    matchOr alternatives =
      case alternatives of
        [] -> Outcome [] [model]
        first : rest ->
          let outcome = matchPattern facts first var model
              others = overModels (matchPattern facts (POr rest) var) (unmatched outcome)
           in Outcome (limited (matched outcome <> matched others)) (unmatched others)
    -- The list pattern @[a, b]@ is @a : b : []@.
    matchList items =
      case listCons facts of
        Nothing -> undecided
        Just (nil, cons) ->
          case items of
            [] -> matchCon facts nil [] [] var model
            item : rest -> matchCon facts cons [] [item, PList Nothing rest] var model
    matchLiteral match literal negated =
      case literal of
        LitString text _
          | isStringType -> matchPattern facts (PList Nothing [PLit LiteralMatchFixed (LitTc (TcTyConApp (kindsCharTyCon (factKinds facts)) [] []) (LitChar char (T.pack (show char)))) | char <- T.unpack text]) var model
          | otherwise -> matchKey (LiteralText text) (T.pack (show text))
        LitStringHash text source -> matchKey (LiteralText text) source
        LitChar char _ -> matchKey (LiteralChar char) (T.pack (show char))
        LitCharHash char source -> matchKey (LiteralChar char) source
        LitInt value _ source -> matchKey (number (fromInteger value)) (signed source)
        LitFloat value _ source -> matchKey (number (floatValueToRational value)) (signed source)
        _ -> undecided
      where
        number value = LiteralNumber (if negated then negate value else value)
        signed source = if negated then "-" <> source else source
        matchKey key name = matchCon facts (Con (ConLiteral key) name (ShapeLiteral fixed)) [] [] var model
        fixed = case match of
          LiteralMatchOverloaded _ -> False
          _ -> True
        isStringType =
          fixed || case modelType facts model var of
            Just (TcTyConApp tyCon _ [TcTyConApp item _ []]) ->
              tyCon == kindsListTyCon (factKinds facts) && item == kindsCharTyCon (factKinds facts)
            _ -> False
    -- The value of a view function for this variable.
    applicationVar function ty argument current =
      let key = EApp (exprKey function) (EInt Nothing (LiteralSyntaxOverloaded Nothing viewName) (toInteger argument) TInteger "")
       in case lookupExpr key current of
            Just view -> (view, current)
            Nothing -> let (view, current') = freshVar ty current in (view, nameExpr key view current')
    viewName = qualifyName Nothing (mkUnqualifiedName NameVarId "view")

-- | A type abstraction of a constructor pattern is not a field.
isField :: Pattern -> Bool
isField pat =
  case pat of
    PSourceSpan _ inner -> isField inner
    PTc _ inner -> isField inner
    PTypeBinder _ -> False
    _ -> True

tupleCon :: TupleFlavor -> Int -> Con
tupleCon flavor arity = Con ConTuple "" (ShapeTuple (flavor == Boxed) arity)

listCons :: Facts -> Maybe (Con, Con)
listCons facts = do
  constructors <- dataConstructors facts (TcTyConApp (kindsListTyCon (factKinds facts)) [] [])
  nil <- List.find ((== "[]") . conName) constructors
  cons <- List.find ((== ":") . conName) constructors
  pure (nil, cons)

-- | The constructor or the pattern synonym of a pattern with this type.
namedCon :: Facts -> Name -> Maybe TcType -> Maybe Con
namedCon facts name ty =
  case resolvedNameEntity name of
    Just entity
      | Just info <- factPatSyn facts entity -> Just (Con (ConNamed entity) (psiName info) (ShapePatSyn info))
    target -> do
      constructors <- dataConstructors facts =<< ty
      List.find (isTarget target) constructors
  where
    isTarget target con =
      conName con == entityName target
        && case (target, conKey con) of
          (Just (EntityGlobal global), ConNamed (EntityGlobal other)) -> globalNameModule global == globalNameModule other
          _ -> True
    entityName target =
      case target of
        Just (EntityGlobal global) -> globalNameText global
        _ -> nameText name

-- | Match a constructor pattern with its type arguments and its fields.
matchCon :: Facts -> Con -> [TcType] -> [Pattern] -> Var -> Model -> Outcome
matchCon facts con arguments items var model =
  case varFields con var model of
    Just fields
      | null arguments -> matchFields fields model
      -- An earlier clause gave the fields their types, with the
      -- existential type variables of that clause.
      | otherwise -> matchFields fields (List.foldl' (\current (item, field) -> setModelType facts (patternType item) field current) model (zip items fields))
    Nothing ->
      let refused = maybe [] pure (refuseCon facts con var model)
       in case takeCon facts con arguments var model of
            Nothing -> Outcome [] refused
            Just (fields, taken) ->
              let outcome = matchFields fields taken
               in outcome {unmatched = refused <> unmatched outcome}
  where
    matchFields fields = matchPatterns facts (zip items fields)

-- | The variable of a scrutinee. Equal expressions have the same variable.
scrutineeVar :: Facts -> Expr -> Model -> (Var, Model)
scrutineeVar facts expr0 model =
  case plainExpr expr0 of
    EVar name
      | not (isConstructorName name),
        Just entity <- resolvedNameEntity name,
        entity /= EntitySyntax,
        maybe True (null . tcOccTypeArgs) (nameTc name) ->
          case lookupAlias entity model of
            Just var -> (var, model)
            Nothing -> let (var, model') = freshVar (exprType expr0) model in (var, aliasVar entity var model')
    expr
      | (EVar name, items) <- applicationParts [] expr,
        isConstructorName name,
        Just con <- namedCon facts name (exprType expr0 <|> (factTermResult facts =<< resolvedNameEntity name)),
        ShapeData info _ <- conShape con,
        length (dciFields info) == length items ->
          let (model', vars) = List.mapAccumL (\current item -> let (field, next) = scrutineeVar facts item current in (next, field)) model items
              (var, known) = conVar con vars model'
           in (var, setModelType facts (exprType expr0) var known)
    -- The scrutinee @(x, y)@ has the values of @x@ and @y@ as its items.
    ETuple _ _ flavor items
      | Just exprs <- sequence items ->
          let (model', vars) = List.mapAccumL (\current item -> let (var, next) = scrutineeVar facts item current in (next, var)) model exprs
           in conVar (tupleCon flavor (length exprs)) vars model'
    expr ->
      let key = exprKey expr
       in case lookupExpr key model of
            Just var -> (var, model)
            Nothing -> let (var, model') = freshVar (exprType expr0) model in (var, nameExpr key var model')

isConstructorName :: Name -> Bool
isConstructorName name = T.any (\character -> isUpper character || character == ':') (T.take 1 (nameText name))

-- | The function and the arguments of an application.
applicationParts :: [Expr] -> Expr -> (Expr, [Expr])
applicationParts arguments expr =
  case plainExpr expr of
    EApp function argument -> applicationParts (argument : arguments) function
    EInfix left name right -> (EVar name, left : right : arguments)
    ETypeApp function _ -> applicationParts arguments function
    plain -> (plain, arguments)

-- | An expression without its wrappers.
plainExpr :: Expr -> Expr
plainExpr expr =
  case expr of
    ESourceSpan _ inner -> plainExpr inner
    ETc _ inner -> plainExpr inner
    EParen inner -> plainExpr inner
    EPragma _ inner -> plainExpr inner
    _ -> expr

-- | The type of an expression, if the syntax tree has it.
exprType :: Expr -> Maybe TcType
exprType expr =
  case expr of
    ESourceSpan _ inner -> exprType inner
    EParen inner -> exprType inner
    EPragma _ inner -> exprType inner
    ETc (ExprInst occurrence) _ -> Just (tcOccType occurrence)
    ETc (ExprWrap wrapped) _ -> Just (tcWrappedType wrapped)
    ETc _ _ -> Nothing
    EVar name -> tcOccType <$> nameTc name
    EApp function _ ->
      case exprType function of
        Just (TcFunTy _ result) -> Just result
        _ -> Nothing
    _ -> Nothing

-- | An expression without the parts that differ between two equal
-- expressions: the locations and the evidence.
exprKey :: Expr -> Expr
exprKey = runIdentity . walk keyWalk
  where
    keyWalk =
      idWalk
        { walkSourceSpan = const (Identity noSourceSpan),
          walkResolution = Identity . withoutLocation,
          walkTcAnnotation = Identity . typeAnnotation . tcAnnType,
          walkExpr = \children expr -> children (plainExpr expr)
        }
    withoutLocation result =
      case result of
        ResolutionOk resolved -> ResolutionOk resolved {resolutionSpan = Nothing}
        ResolutionError _ -> result
