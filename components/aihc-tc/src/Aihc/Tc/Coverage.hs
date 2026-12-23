{-# LANGUAGE OverloadedStrings #-}

-- | The @-Wincomplete-patterns@ warning.
--
-- The check reads the final syntax tree of a module. For each match, it
-- finds the values that no clause matches. The clauses of an inner match
-- use what the outer matches know about a variable, as in GHC.
--
-- The models of the outer matches are lazy. Most matches end with a clause
-- that matches each value, or they have no missing value also without the
-- outer models. Such a match does not make a model for its context.
module Aihc.Tc.Coverage (checkModuleCoverage) where

import Aihc.Tc.Annotations (TcDictBinderAnnotation (..), TcInstanceAnnotation (..), TcInstanceMethodAnnotation (..), renderTcType)
import Aihc.Tc.Coverage.Match
import Aihc.Tc.Coverage.Model
import Aihc.Tc.Coverage.Types
import Aihc.Tc.Env (CompleteSet (..), DataFamilyInstanceInfo (..), TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence (plainSuperClasses)
import Aihc.Tc.Solve.Family (reduceTypeFamilies)
import Aihc.Tc.Syntax
import Aihc.Tc.Syntax.Traverse (Walk (..), Walkable, idWalk, walk)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring (..))
import Control.Applicative ((<|>))
import Control.Monad (join)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Give a warning for each match of a module that has missing values.
checkModuleCoverage :: Module -> TcM ()
checkModuleCoverage modu = do
  facts <- coverageFacts
  mapM_ report (runCheck (walk (coverageWalk facts) modu {moduleDecls = mergeEquations (moduleDecls modu)}) (Context [emptyModel] Nothing) [])
  where
    report (Finding location message) =
      emitWarning (Just "incomplete-patterns") location (OtherError (T.unpack message))

-- | The lookups of the check. Each lookup reads the state at the end of the
-- module check, and it changes nothing.
coverageFacts :: TcM Facts
coverageFacts = do
  Snapshot run <- takeSnapshot
  kinds <- getKinds
  wiring <- getWiring
  state <- getTcState
  families <- getDataFamilyInstances
  completeSets <- visibleCompleteSets
  let familyIndex =
        Map.fromListWith (flip (<>)) [(tyConKey tyCon, [info]) | info <- families, TcTyConApp tyCon _ _ <- [dfiiFamilyType info]]
      setIndex = Map.fromListWith (<>) [(member, [set]) | set <- completeSets, member <- completeSetMembers set]
      plainClass tyCon =
        fromMaybe False $
          run $
            lookupClass tyCon >>= maybe (pure False) (plainSuperClasses kinds tyCon)
  pure
    Facts
      { factDataType = join . run . lookupDataType,
        factFamilyInstances = \tyCon -> Map.findWithDefault [] (tyConKey tyCon) familyIndex,
        factPatSyn = join . run . lookupPatSynTarget,
        factTermResult = \entity ->
          case join (run (lookupTermKey entity)) of
            Just (TcIdBinder (ForAll _ _ ty) _) -> Just (functionResult ty)
            _ -> Nothing,
        factCompleteSets = \member -> Map.findWithDefault [] member setIndex,
        factReduceType = \ty -> fromMaybe ty (run (reduceTypeFamilies ty)),
        factIsTypeFamily = \tyCon -> (tciFlavor <$> stateTypeFamily tyCon state) == Just TypeFamilyTyCon,
        factPlainClass = plainClass,
        factKinds = kinds,
        factBoolTyCon = tcWiringBoolTyCon wiring
      }

-- | A warning: its location and its message.
data Finding = Finding !(Maybe SourceSpan) !Text

-- | What the walk knows at a node.
data Context = Context
  { -- | The models of the enclosing matches.
    contextModels :: [Model],
    -- | The location of the enclosing expression.
    contextSpan :: !(Maybe SourceSpan)
  }

-- | The applicative of the walk. It collects the warnings and makes no
-- syntax tree.
newtype Check a = Check (Context -> [Finding] -> [Finding])

runCheck :: Check a -> Context -> [Finding] -> [Finding]
runCheck (Check run) = run

instance Functor Check where
  fmap _ (Check run) = Check run

instance Applicative Check where
  pure _ = nothing
  Check left <*> Check right = Check (\context -> left context . right context)

nothing :: Check a
nothing = Check (\_ rest -> rest)

-- | Change the type of the result, which is never made.
retype :: Check a -> Check b
retype (Check run) = Check run

inContext :: (Context -> Context) -> Check a -> Check a
inContext change (Check run) = Check (run . change)

withModels :: [Model] -> Check a -> Check a
withModels models = inContext (\context -> context {contextModels = models})

inOrder :: [Check a] -> Check b
inOrder checks = Check (\context rest -> foldr (\(Check run) -> run context) rest checks)

coverageWalk :: Facts -> Walk Check
coverageWalk facts = w
  where
    w =
      idWalk
        { walkSourceSpanField = \_ _ -> nothing,
          walkName = \_ _ -> nothing,
          walkType = \_ _ -> nothing,
          walkLiteral = \_ _ -> nothing,
          walkDataConDecl = \_ _ -> nothing,
          walkImportItem = \_ _ -> nothing,
          walkExportSpec = \_ _ -> nothing,
          walkExpr = expression,
          walkDoStmt = \children stmt ->
            children $ case stmt of
              DoLetDecls decls -> DoLetDecls (mergeEquations decls)
              _ -> stmt,
          walkCompStmt = \children stmt ->
            children $ case stmt of
              CompLetDecls bound decls -> CompLetDecls bound (mergeEquations decls)
              _ -> stmt,
          walkGuardQualifier = \children qualifier ->
            children $ case qualifier of
              GuardLet decls -> GuardLet (mergeEquations decls)
              _ -> qualifier,
          walkCmd = \children cmd ->
            children $ case cmd of
              CmdLet decls body -> CmdLet (mergeEquations decls) body
              _ -> cmd,
          walkDecl = declaration,
          walkClassDeclItem = classItem,
          walkInstanceDeclItem = instanceItem
        }

    go :: (Walkable a) => a -> Check b
    go = retype . walk w

    expression children expr =
      case expr of
        ESourceSpan location inner ->
          inContext (\context -> context {contextSpan = knownSourceSpan location <|> contextSpan context}) (go inner)
        ECase _ scrutinee alternatives ->
          inOrder
            [ go scrutinee,
              matchCheck
                facts
                w
                "a case expression"
                Nothing
                (ScrutineeExpr scrutinee)
                [([pat], rhs) | CaseAlt _ pat rhs <- alternatives]
            ]
        ELambdaCase ty alternatives ->
          matchCheck facts w "a \\case expression" Nothing (ScrutineeTypes (take 1 (maybe [] argumentTypes ty <> [Nothing]))) [([pat], rhs) | CaseAlt _ pat rhs <- alternatives]
        ELambdaCases ty alternatives ->
          matchCheck facts w "a \\cases expression" Nothing (ScrutineeTypes (columns (concatMap argumentTypes ty) [pats | LambdaCaseAlt _ pats _ <- alternatives])) [(pats, rhs) | LambdaCaseAlt _ pats rhs <- alternatives]
        EMultiWayIf _ guarded ->
          matchCheck
            facts
            w
            "a multi-way if expression"
            (listToMaybe (mapMaybe (knownSourceSpan . guardedRhsSourceSpan) guarded))
            (ScrutineeTypes [])
            [([], GuardedRhss noSourceSpan [] guarded Nothing)]
        -- The code of a quote is not code of this module.
        ETHExpQuote {} -> nothing
        ETHTypedQuote {} -> nothing
        ETHDeclQuote {} -> nothing
        ETHTypeQuote {} -> nothing
        ETHPatQuote {} -> nothing
        ELetDecls decls body -> children (ELetDecls (mergeEquations decls) body)
        _ -> children expr

    declaration children decl =
      case decl of
        DeclTc ty inner | DeclValue value <- peelDeclSourceSpan inner -> valueCheck facts w (Just ty) value
        DeclValue value -> valueCheck facts w Nothing value
        -- The user cannot change the code of a derived instance.
        DeclInstance instanceDecl
          | isJust (instanceDeclDerived instanceDecl) -> nothing
          | Just info <- instanceDeclTc instanceDecl ->
              assuming facts (map tcDictBinderPred (tcInstanceContextDicts info)) $
                children (DeclInstance instanceDecl {instanceDeclItems = mergeInstanceItems (instanceDeclItems instanceDecl)})
        DeclClass classDecl -> children (DeclClass classDecl {classDeclItems = mergeClassItems (classDeclItems classDecl)})
        DeclPatSyn patSyn
          | PatSynExplicitBidirectional _ <- patSynDeclDir patSyn,
            Just equations <- patSynDeclEquations patSyn,
            Just matches <- patSynBuilder equations ->
              inOrder [go (patSynDeclPat patSyn), functionCheck facts w (unqualifiedNameText (patSynDeclName patSyn)) [] matches]
          | otherwise -> go (patSynDeclPat patSyn)
        DeclTypeSig {} -> nothing
        DeclRules {} -> nothing
        _ -> children decl

    classItem children item =
      case item of
        ClassItemDefault info value -> valueCheck facts w (tcInstanceMethodType <$> info) value
        _ -> children item

    instanceItem children item =
      case item of
        InstanceItemBind info value -> valueCheck facts w (tcInstanceMethodType <$> info) value
        _ -> children item

-- | Add the context of a signature to the models.
assuming :: Facts -> [Pred] -> Check a -> Check a
assuming facts predicates check
  | null predicates = check
  | otherwise = inContext (\context -> context {contextModels = map (assumeInModel facts predicates) (contextModels context)}) check

valueCheck :: Facts -> Walk Check -> Maybe TcType -> ValueDecl -> Check a
valueCheck facts w valueType value =
  case value of
    FunctionBind name matches ->
      assuming facts (maybe [] contextPredicates valueType) $
        functionCheck facts w (unqualifiedNameText name) (maybe [] argumentTypes valueType) matches
    PatternBind _ pat rhs ->
      inOrder
        [ retype (walk w pat),
          matchCheck facts w "a pattern binding" (rhsSpan rhs) (ScrutineeTypes []) [([], rhs)]
        ]
  where
    contextPredicates ty =
      case ty of
        TcForAllTy _ body -> contextPredicates body
        TcQualTy predicates body -> predicates <> contextPredicates body
        _ -> []
    rhsSpan rhs =
      case rhs of
        UnguardedRhs location _ _ _ -> knownSourceSpan location
        GuardedRhss location _ _ _ -> knownSourceSpan location

functionCheck :: Facts -> Walk Check -> Text -> [Maybe TcType] -> [Match] -> Check a
functionCheck facts w name types matches =
  matchCheck
    facts
    w
    ("an equation for " <> name)
    (listToMaybe (mapMaybe (knownSourceSpan . matchSourceSpan) matches))
    (ScrutineeTypes (columns types (map matchPats matches)))
    [(matchPats match, matchRhs match) | match <- matches]

-- | The argument types of a function type.
argumentTypes :: TcType -> [Maybe TcType]
argumentTypes ty =
  case ty of
    TcForAllTy _ body -> argumentTypes body
    TcQualTy _ body -> argumentTypes body
    TcFunTy argument result -> Just argument : argumentTypes result
    _ -> []

functionResult :: TcType -> TcType
functionResult ty =
  case ty of
    TcFunTy _ result -> functionResult result
    _ -> ty

-- | One type for each column. A pattern for a type argument is a column
-- without a type in the function type, so the types then do not agree with
-- the columns.
columns :: [Maybe TcType] -> [[Pattern]] -> [Maybe TcType]
columns types rows
  | any (any isTypePattern) rows = []
  | otherwise = maybe [] (\row -> take (length row) types) (listToMaybe rows)

isTypePattern :: Pattern -> Bool
isTypePattern pat =
  case pat of
    PSourceSpan _ inner -> isTypePattern inner
    PTc _ inner -> isTypePattern inner
    PTypeBinder _ -> True
    PTypeSyntax _ _ -> True
    _ -> False

-- The syntax tree has one declaration for each equation of a function.

-- | Merge the equations of each function into one declaration.
mergeEquations :: [Decl] -> [Decl]
mergeEquations = mergeAdjacent merge
  where
    merge first second =
      case (peelDeclSourceSpan first, peelDeclSourceSpan second) of
        (DeclValue left, DeclValue right) | Just value <- mergeValues left right -> Just (replaceValue value first)
        _ -> Nothing
    replaceValue value decl =
      case decl of
        DeclSourceSpan location inner -> DeclSourceSpan location (replaceValue value inner)
        DeclTc ty inner -> DeclTc ty (replaceValue value inner)
        DeclError err inner -> DeclError err (replaceValue value inner)
        _ -> DeclValue value

mergeInstanceItems :: [InstanceDeclItem] -> [InstanceDeclItem]
mergeInstanceItems = mergeAdjacent merge
  where
    merge first second =
      case (first, second) of
        (InstanceItemSourceSpan location inner, _) -> InstanceItemSourceSpan location <$> merge inner second
        (_, InstanceItemSourceSpan _ inner) -> merge first inner
        (InstanceItemBind info left, InstanceItemBind _ right) -> InstanceItemBind info <$> mergeValues left right
        _ -> Nothing

mergeClassItems :: [ClassDeclItem] -> [ClassDeclItem]
mergeClassItems = mergeAdjacent merge
  where
    merge first second =
      case (first, second) of
        (ClassItemSourceSpan location inner, _) -> ClassItemSourceSpan location <$> merge inner second
        (_, ClassItemSourceSpan _ inner) -> merge first inner
        (ClassItemDefault info left, ClassItemDefault _ right) -> ClassItemDefault info <$> mergeValues left right
        _ -> Nothing

mergeValues :: ValueDecl -> ValueDecl -> Maybe ValueDecl
mergeValues left right =
  case (left, right) of
    (FunctionBind name matches, FunctionBind other more)
      | unqualifiedNameText name == unqualifiedNameText other -> Just (FunctionBind name (matches <> more))
    _ -> Nothing

-- | Merge each item with the items after it. The function gives the merged
-- item, or 'Nothing' for two items that do not belong together.
mergeAdjacent :: (a -> a -> Maybe a) -> [a] -> [a]
mergeAdjacent merge = foldr step []
  where
    step item (next : rest) | Just merged <- merge item next = merged : rest
    step item rest = item : rest

data Scrutinee
  = ScrutineeExpr !Expr
  | -- | The known types of the arguments. The list can be too short.
    ScrutineeTypes ![Maybe TcType]

-- | Check one match, and then walk its clauses with the models of the
-- values that they match.
matchCheck :: Facts -> Walk Check -> Text -> Maybe SourceSpan -> Scrutinee -> [([Pattern], Rhs Expr)] -> Check a
matchCheck facts w place location scrutinee clauses =
  Check $ \context rest ->
    let results = [(vars, runMatch vars model) | (vars, model) <- map (startMatch facts (null clauses) scrutinee columnTypes) (contextModels context)]
        missing = [(vars, model) | (vars, (_, uncovered)) <- results, model <- uncovered]
        -- The shape of this list does not depend on the models of the
        -- context, so they stay lazy.
        bodies =
          [ [take modelLimit (concat [fst result !! clauseIndex !! bodyIndex | (_, result) <- results]) | bodyIndex <- [0 .. length (clauseGuards clause) - 1]]
          | (clauseIndex, clause) <- zip [0 ..] checkedClauses
          ]
        finding =
          [ Finding (location <|> contextSpan context) message
          | not complete,
            Just message <- [describe facts place columnTypes missing]
          ]
     in finding <> foldr (\(clause, models) -> clauseWalk context clause models) rest (zip clauses bodies)
  where
    checkedClauses = map toClause clauses
    runMatch vars = matchClauses facts vars checkedClauses
    toClause (pats, rhs) =
      case rhs of
        UnguardedRhs {} -> Clause pats [] [[]]
        GuardedRhss _ _ guarded bindings -> Clause pats (concat bindings) (map guardedRhsGuards guarded)
    columnTypes =
      case scrutinee of
        ScrutineeExpr _ -> mergeTypes [Nothing] patternTypes
        ScrutineeTypes known -> mergeTypes known patternTypes
    patternTypes = map (listToMaybe . mapMaybe patternType) (List.transpose (map fst clauses))
    mergeTypes (left : lefts) (right : rights) = (right <|> left) : mergeTypes lefts rights
    mergeTypes [] rights = rights
    mergeTypes lefts [] = lefts

    -- Most matches are complete also without the models of the context.
    -- This test does not use these models.
    complete =
      any (\(pats, rhs) -> all alwaysMatches pats && rhsAlwaysMatches rhs) (reverse clauses)
        || null (snd (uncurry runMatch (startMatch facts (null clauses) (ScrutineeTypes []) columnTypes emptyModel)))
    rhsAlwaysMatches rhs =
      case rhs of
        UnguardedRhs {} -> True
        GuardedRhss _ _ guarded _ -> any (all guardAlwaysHolds . guardedRhsGuards) guarded

    clauseWalk context (pats, rhs) models rest =
      let inside check = runCheck (withModels (concat models) check) context
       in inside (walk w pats) (rhsWalk context rhs models rest)
    rhsWalk context rhs models rest =
      case rhs of
        UnguardedRhs _ _ body decls ->
          runCheck (withModels (concat models) (inOrder [retype (walk w (mergeEquations <$> decls)), retype (walk w body)])) context rest
        GuardedRhss _ _ guarded decls ->
          runCheck (withModels (concat models) (walk w (mergeEquations <$> decls))) context $
            foldr
              ( \(GuardedRhs _ guards body, bodyModels) ->
                  runCheck (withModels bodyModels (inOrder [retype (walk w guards), retype (walk w body)])) context
              )
              rest
              (zip guarded models)

-- | The variables of a match, and the model that has them.
startMatch :: Facts -> Bool -> Scrutinee -> [Maybe TcType] -> Model -> ([Var], Model)
startMatch facts noClauses scrutinee columnTypes model =
  case scrutinee of
    ScrutineeExpr expr ->
      let (var, model') = scrutineeVar facts expr model
          typed = List.foldl' (\current ty -> setModelType facts ty var current) model' columnTypes
       in -- A match on a value with no clause forces the value.
          ([var], if noClauses then forceVar var typed else typed)
    ScrutineeTypes _ ->
      let (model', vars) = List.mapAccumL (\current ty -> let (var, next) = freshVar ty current in (next, var)) model columnTypes
       in (vars, if noClauses then List.foldl' (flip forceVar) model' vars else model')

-- | Match the clauses in order. The result has the models of each
-- right-hand side, and the models that no clause matches.
matchClauses :: Facts -> [Var] -> [Clause] -> Model -> ([[[Model]]], [Model])
matchClauses facts vars clauses model = (bodies, missing)
  where
    (missing, bodies) = List.mapAccumL step [model] clauses
    step current clause = let (matchedModels, rest) = matchClause facts vars clause current in (rest, matchedModels)

-- | The message for the missing values. 'Nothing' when the check finds no
-- example that surely exists.
describe :: Facts -> Text -> [Maybe TcType] -> [([Var], Model)] -> Maybe Text
describe facts place columnTypes missing =
  case List.nub (concat [map (renderWitnesses (length vars)) (witnesses facts vars model) | (vars, model) <- missing]) of
    [] -> Nothing
    examples
      | null columnTypes -> Just ("incomplete guards in " <> place <> ". All guards can fail.")
      | otherwise ->
          Just $
            "incomplete patterns in "
              <> place
              <> ". No pattern matches these values"
              <> typeText
              <> ": "
              <> T.intercalate "; " (take exampleLimit examples)
              <> (if null (drop exampleLimit examples) then "" else "; ...")
  where
    typeText =
      case sequence columnTypes of
        Just [ty] -> " of type " <> renderedType ty
        Just types -> " of types " <> T.intercalate ", " (map renderedType types)
        Nothing -> ""
    renderedType = T.pack . renderTcType

-- | The maximum number of examples, as @-fmax-uncovered-patterns@ of GHC.
exampleLimit :: Int
exampleLimit = 4

renderWitnesses :: Int -> [Witness] -> Text
renderWitnesses count items = T.unwords (map (render (count > 1)) items) <> conditions
  where
    -- A value that is not one of some literals has a name in the example.
    excluded = concatMap exclusions items
    exclusions item =
      case item of
        WitnessNot names -> [names]
        WitnessCon _ fields -> concatMap exclusions fields
        WitnessAny -> []
    conditions = case List.nub excluded of
      [] -> ""
      sets -> " where " <> T.intercalate " and " [variable names <> " is not one of {" <> T.intercalate ", " names <> "}" | names <- sets]
    variable names = maybe "p" (\index -> if index == 0 then "p" else "p" <> T.pack (show index)) (List.elemIndex names (List.nub excluded))
    render nested item =
      case item of
        WitnessAny -> "_"
        WitnessNot names -> variable names
        WitnessCon con fields ->
          case conShape con of
            ShapeTuple boxed _
              | boxed -> "(" <> T.intercalate ", " (map (render False) fields) <> ")"
              | otherwise -> "(# " <> T.intercalate ", " (map (render False) fields) <> " #)"
            ShapeSum arity
              | ConSum alternative <- conKey con ->
                  "(# " <> T.replicate alternative "| " <> T.unwords (map (render False) fields) <> T.replicate (arity - alternative - 1) " |" <> " #)"
            _
              | conName con == ":",
                [_, _] <- fields ->
                  case listItems item of
                    Just listed -> "[" <> T.intercalate ", " (map (render False) listed) <> "]"
                    Nothing -> "(" <> consText item <> ")"
              | T.isPrefixOf ":" (conName con),
                [left, right] <- fields ->
                  let text = render True left <> " " <> conName con <> " " <> render True right
                   in if nested then "(" <> text <> ")" else text
              | null fields -> prefixName con
              | nested -> "(" <> application con fields <> ")"
              | otherwise -> application con fields
    application con fields = T.unwords (prefixName con : map (render True) fields)
    prefixName con
      | T.isPrefixOf ":" (conName con) = "(" <> conName con <> ")"
      | otherwise = conName con
    listItems item =
      case item of
        WitnessCon con [] | conName con == "[]" -> Just []
        WitnessCon con [first, others] | conName con == ":" -> (first :) <$> listItems others
        _ -> Nothing
    consText item =
      case item of
        WitnessCon con [first, others] | conName con == ":" -> render True first <> ":" <> consText others
        _ -> render True item
