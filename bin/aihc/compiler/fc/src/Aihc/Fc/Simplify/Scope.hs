-- | The extension of the environment below a binder, an alternative or an
-- argument.
module Aihc.Fc.Simplify.Scope
  ( localFunctionEnv,
    tailType,
    bindingEnv,
    localCandidateEnv,
    hasLocalCandidate,
    shadowNames,
    markUnlifted,
    isEvaluated,
    isValue,
    altContext,
    enclosingEnvIn,
    alternativeEnvIn,
    lambdaEnv,
    strictRhsTailCost,
    scrutineeTailCost,
    continuationEnv,
    siteExtra,
    noOneShot,
    rhsEnv,
    bodyEnv,
    unfocused,
    focusMore,
    focusOnTrivial,
    focusOnTrivials,
  )
where

import Aihc.Fc.Facts qualified as Facts
import Aihc.Fc.Facts (forgetNames, learnAlternative, learnBinding)
import Aihc.Fc.Name
import Aihc.Fc.Simplify.Occurrence (onlyCalledWith)
import Aihc.Fc.Simplify.View (constructorArgumentsReady, isDictionaryType, isLambdaHead, peelCasts, rebuildSpine, splitForAlls, typeSpine)
import Aihc.Fc.Simplify.Primitive (isPurePrimitiveCall)
import Aihc.Fc.Simplify.Env (AltContext (..), Candidate (..), CandidateSites (..), Scoped (..), Simpl (..), SimplFixed (..), callArgumentCounts, candidateGuidance, extendTypeBinder, isKnownConstructor, knownTop, opaqueVariable, scrutinises, underLambdas)
import Aihc.Fc.Simplify.Cast (coSym)
import Aihc.Fc.Simplify.Arity (withLocalArities, withLocalPartial)
import Aihc.Fc.Simplify.JoinSize (largeJoinPoint)
import Aihc.Fc.Size (continuationCopies, continuationSize, exprSizeAtMost, inlineSize, inlineTailLeaves, isLiftedBinder, isStrictBinder)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression)
import Aihc.Fc.TypeOf (TypeEnv (..), exprType, extendBinder, extendBinders, headCanReduce, lookupHeaderType, reduceType)
import Aihc.Fc.Views (collectSpine, exprMentionsAny, exprValueNamesIn, functionArity, isConstructorName, isRealWorldToken, spineHead)
import Control.Applicative ((<|>))
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | Whether a body has a case on one of its value parameters, or a call
-- of one with a value argument. This is the test of
-- 'parameterScrutinised' and 'parameterCallArities' for all the
-- parameters of 'bodyParameters', in one walk that stops at the first
-- find.
reducesParameter :: Expr -> Bool
reducesParameter body = not (Set.null names) && go body
  where
    names = parameters Set.empty body
    parameters !found expr =
      case expr of
        ExLam binder inner -> parameters (Set.insert (binderName binder) found) inner
        ExTyLam _ inner -> parameters found inner
        _ -> found
    go expr = spine False expr
    -- The walk goes through the casts of an application spine, and knows
    -- whether the head has a value argument.
    spine called expr =
      case expr of
        ExApp function argument -> spine True function || go argument
        ExTyApp function _ -> spine called function
        ExCast inner _ -> spine called inner
        ExVar var -> called && Set.member var names
        ExCase scrutinee _ alternatives -> isParameter scrutinee || go scrutinee || any (go . altRhs) alternatives
        -- 'scrutinises' does not walk this expression.
        ExAbsurd scrutinee _ -> any (\name -> any (>= 1) (callArgumentCounts name scrutinee)) names
        _ -> anySubexpression go expr
    isParameter expr =
      case fst (peelCasts expr) of
        ExVar var -> Set.member var names
        _ -> False

-- | The environment of the right-hand side of a let. A lambda whose every
-- use is a call that gives each of its parameters is not a closure: the
-- lowering calls it directly with what it captures, as a join point. Its
-- body does not read the fields of a known constructor from the
-- constructor ('readFieldsInside'). That read makes the constructor live
-- where only its fields were, and a loop then builds it in each iteration.
localFunctionEnv :: Simpl -> Bind -> Expr -> Simpl
localFunctionEnv env bind body
  | spEscapes env,
    parameters@(_ : _) <- valueParameters (bindRhs bind),
    onlyCalledWith (length parameters) name body =
      env {spEscapes = False}
  | otherwise = env
  where
    name = binderName (bindBinder bind)
    valueParameters expr =
      case expr of
        ExLam binder inner -> binder : valueParameters inner
        _ -> []

-- | Get the expression type from the FC type environment.
tailType :: Simpl -> Expr -> Maybe Type
tailType env expr =
  case expr of
    ExAbsurd {} -> known
    ExCase {} -> known
    ExLet binding body -> tailType (extendTypeBinder env (bindBinder binding)) body
    ExUnpack typeBinder binder _ body -> tailType (extendTypeBinder (extendTypeBinder env typeBinder) binder) body
    ExRec bindings body -> tailType env {spEnv = List.foldl' extendBinder (spEnv env) (map bindBinder bindings)} body
    ExCast {} -> known
    ExPack {} -> known
    ExForeignCall {} -> known
    _ -> case spineHead expr of
      ExVar {} -> known
      _ -> Nothing
  where
    known = exprType (spEnv env) expr

-- | The environment of the body of a binding. A known constructor
-- application is recorded for the case of a known constructor, and a
-- strict pure primitive call for the reuse of its binder.
--
-- One new environment holds every change, in place of one for each step.
bindingEnv :: Simpl -> Binder -> Expr -> Simpl
bindingEnv env0 binder rhs =
  env
    { spEnv = types,
      spEvaluated = evaluated,
      spFacts = facts,
      spLocals = locals,
      spLocalDictionaries = dictionaries,
      spCse = cse,
      spLocalArities = arities,
      spLocalPartials = withLocalPartial types arities (spFixed env) binder rhs (spLocalPartials env)
    }
  where
    name = binderName binder
    env = shadowNames [name] env0
    !types = extendBinder (spEnv env) binder
    arities = withLocalArities types [Bind binder rhs] (spLocalArities env)
    value = isValue env rhs
    evaluated
      -- A binder of an unlifted type holds a value. See 'markUnlifted'.
      | value || not (isLiftedBinder types binder) = Set.insert name (spEvaluated env)
      | otherwise = spEvaluated env
    facts
      | not value, isStrictBinder (spEnv env) binder = learnBinding name rhs (spFacts env)
      | otherwise = spFacts env
    holdsConstructor = isKnownConstructor (spArity (spFixed env)) rhs
    locals
      | holdsConstructor = withLocal name rhs (spLocals env)
      | otherwise = spLocals env
    dictionary
      | not holdsConstructor,
        isDictionaryType (binderType binder),
        (ExVar function, _ : _) <- collectSpine rhs =
          isJust (knownTop env function)
      | otherwise = False
    dictionaries
      | dictionary = Map.insert name rhs (spLocalDictionaries env)
      | otherwise = spLocalDictionaries env
    cse
      | not holdsConstructor,
        not dictionary,
        isStrictBinder (spEnv env) binder,
        isPurePrimitiveCall (spEnv env) rhs || isRealWorldToken rhs,
        Map.notMember rhs (spCse env) =
          Map.insert rhs name (spCse env)
      | otherwise = spCse env

-- | The environment of the body of a local function binding, with the
-- function as a candidate when a call can reduce it.
--
-- A lifted, non-recursive local lambda that scrutinises or calls a
-- parameter is a candidate with 'SitesReducing'. A known constructor or
-- a known function argument permits a copy within the site limit.
-- A constructor argument selects its case. A function argument exposes
-- its calls, so the copy can remove a continuation closure. A copy of a
-- lambda at a saturated call does no work twice.
--
-- A large join point is not a candidate: a function that the body only
-- calls with all its arguments in tail position. Such a function shares
-- a continuation, as the case of a case makes it, and a copy at each call
-- would copy the continuation again. See 'caseOfCase'.
--
-- A local function whose body is not larger than 'tinyLocalSize' is a
-- candidate at each site, also when no call reduces it. A copy of such a
-- body is about as large as the call. A join point can become this small
-- after it is made: the case of a case shares a large alternative, and a
-- later worker/wrapper split leaves only a call of the worker in it. The
-- lowering then compiles each call of the join point as a call of a
-- separate function, and a loop that goes through the join point does two
-- calls in each iteration.
localCandidateEnv :: Simpl -> Binder -> Expr -> Expr -> Simpl
localCandidateEnv env binder rhs body
  | isLiftedBinder (spEnv env) binder,
    not (isStrictBinder (spEnv env) binder),
    functionArity rhs > 0,
    reducing || tiny,
    not (largeJoinPoint env name rhs body),
    -- The free names of the right-hand side are a set that the
    -- candidate keeps. Thus the test comes last, so that a binding that
    -- is not a candidate does not make the set.
    Set.notMember name mentioned =
      env
        { spInline = Map.insert name (Candidate rhs (if reducing then SitesReducing else SitesUnconditional) False guidance) (spInline env),
          spLocalCandidates = withLocalCandidate (spLocalCandidates env)
        }
  | otherwise = env
  where
    name = binderName binder
    mentioned = exprFreeNames rhs
    withLocalCandidate (Scoped entries users0) =
      Scoped (Map.insert name mentioned entries) (Set.foldl' (\users free -> MonoidMap.adjust (Set.insert name) free users) users0 mentioned)
    -- The guidance walks the whole body for its size. Only a candidate
    -- needs it, so the tests below do not read it.
    guidance = candidateGuidance (spEnv env) (spArity (spFixed env)) rhs
    reducing = reducesParameter rhs
    tiny = exprSizeAtMost (spEnv env) tinyLocalSize (underLambdas rhs)

-- | The largest body of a local function that is a candidate at each site.
-- See 'localCandidateEnv'.
tinyLocalSize :: Int
tinyLocalSize = 6

-- | Whether an expression binds a local function with a let that
-- 'localCandidateEnv' can make a candidate: a lambda that scrutinises a
-- parameter.
hasLocalCandidate :: Expr -> Bool
hasLocalCandidate = go
  where
    go expr =
      case expr of
        ExLet bind body -> candidate (bindRhs bind) || go (bindRhs bind) || go body
        _ -> anySubexpression go expr
    candidate rhs = functionArity rhs > 0 && any (`scrutinises` rhs) (parameterNames rhs)
    parameterNames expr =
      case expr of
        ExLam binder body -> binderName binder : parameterNames body
        ExTyLam _ body -> parameterNames body
        _ -> []

-- | Forget what the environment knows about names that a binder binds
-- again. A tidied program gives sibling scopes the same names, and a
-- transformation that nests one scope in another then shadows a name.
-- The facts about the outer name must not reach the inner binder: an
-- evaluated outer variable does not make the inner one evaluated, and a
-- known value or a shared primitive call of the outer name is not the
-- inner one.
shadowNames :: [Name] -> Simpl -> Simpl
shadowNames names env
  -- Each name in the scope maps, other than 'spDone', is a name in scope,
  -- and the type environment has each name in scope. Thus a binder with
  -- a new name removes nothing. This is the usual case, because the
  -- binders that nest in a tidied program have different names.
  | any (`Map.member` teBinders (spEnv env)) names = removeNames names env
  | any (`Map.member` spDone env) names = env {spDone = List.foldl' (flip Map.delete) (spDone env) names}
  | otherwise = env

-- | 'shadowNames' for a list with a name that is in scope. This is a
-- function of its own, because its strict bindings run before a guard.
-- They must not run for the usual binder, which removes nothing.
removeNames :: [Name] -> Simpl -> Simpl
removeNames allNames env
  -- The maps keep their object when they hold none of the names, and the
  -- environment then keeps its own.
  | sameObject evaluated (spEvaluated env)
      && sameObject locals (scopedEntries (spLocals env))
      && sameObject localArities (spLocalArities env)
      && Map.size partials == Map.size (spLocalPartials env)
      && sameObject dictionaries (spLocalDictionaries env)
      && sameObject done (spDone env)
      && sameObject cse (spCse env)
      && sameObject excluded (spExcluded env)
      && null captured
      && sameObject facts (spFacts env) =
      env
  | otherwise =
      env
        { spEvaluated = evaluated,
          spLocals = (spLocals env) {scopedEntries = locals},
          spLocalArities = localArities,
          spLocalPartials = partials,
          spLocalDictionaries = dictionaries,
          spDone = done,
          spCse = cse,
          spExcluded = excluded,
          spInline = List.foldl' (flip Map.delete) (spInline env) captured,
          spLocalCandidates = (spLocalCandidates env) {scopedEntries = List.foldl' (flip Map.delete) candidates captured},
          spFacts = facts
        }
  where
    -- The names that are in scope. Only these can remove something, except
    -- from 'spDone'. An alternative often binds many names, and few of
    -- them are in scope.
    names = filter (`Map.member` teBinders (spEnv env)) allNames
    !evaluated = List.foldl' (flip Set.delete) (spEvaluated env) names
    -- A known application that mentions one of the names is not the one
    -- under the binder. See 'Scoped'.
    Scoped applications applicationUsers = spLocals env
    !locals
      | Map.null applications = applications
      | otherwise = List.foldl' (flip Map.delete) applications (names <> concatMap (\name -> Set.toList (MonoidMap.get name applicationUsers)) names)
    !localArities = List.foldl' (flip Map.delete) (spLocalArities env) names
    -- A partial application that one of the names binds again, or that
    -- mentions one of them, is not the one in scope.
    !partials =
      if Map.null (spLocalPartials env)
        then spLocalPartials env
        else Map.filterWithKey (\name rhs -> Set.notMember name shadowed && not (exprMentionsAny shadowed rhs)) (spLocalPartials env)
    !dictionaries = List.foldl' (flip Map.delete) (spLocalDictionaries env) names
    !done = List.foldl' (flip Map.delete) (spDone env) allNames
    !cse = if Map.null (spCse env) then spCse env else Map.filter (`Set.notMember` shadowed) (spCse env)
    !excluded = List.foldl' (\current name -> MonoidMap.nullify (ExVar name) current) (spExcluded env) names
    !facts = forgetNames shadowed (spFacts env)
    shadowed = Set.fromList names
    -- A local candidate that one of the names binds again, or whose body
    -- mentions one of them. The users of each name give the candidates
    -- to test: a scan of every candidate in scope for each binder was
    -- quadratic in a chain of local functions.
    Scoped candidates candidateUsers = spLocalCandidates env
    captured
      | Map.null candidates = []
      | otherwise =
          Set.toList . Set.fromList $
            [name | name <- names, Map.member name candidates]
              <> [ candidate
                 | name <- names,
                   candidate <- Set.toList (MonoidMap.get name candidateUsers),
                   Just mentioned <- [Map.lookup candidate candidates],
                   Set.member name mentioned
                 ]

-- | Record that a binder holds a known constructor application. See
-- 'spLocals'.
withLocal :: Name -> Expr -> Scoped Expr -> Scoped Expr
withLocal name application (Scoped locals users0) = Scoped (Map.insert name application locals) (mentions users0 application)
  where
    -- A binder binds a local name only. Thus a top-level name, such as
    -- the constructor, needs no entry. The usual argument is a variable,
    -- and it needs no set of names.
    mention users free
      | isLocalName free = MonoidMap.adjust (Set.insert name) free users
      | otherwise = users
    mentions !users expr =
      case expr of
        ExApp function argument -> mentions (mentions users function) argument
        ExTyApp function _ -> mentions users function
        ExVar free -> mention users free
        _ -> Set.foldl' mention users (exprFreeNames expr)

-- | Record that the binders of an unlifted type hold values: such a value
-- is never a thunk. A case with one default alternative on such a binder
-- then only names it, as on any evaluated variable.
markUnlifted :: [Binder] -> Simpl -> Simpl
markUnlifted binders env =
  case binders of
    [] -> env
    _ ->
      let !types = extendBinders (spEnv env) binders
          names = [binderName binder | binder <- binders, not (isLiftedBinder types binder)]
       in if null names
            then env {spEnv = types}
            else env {spEnv = types, spEvaluated = List.foldl' (flip Set.insert) (spEvaluated env) names}

-- | Whether an expression is a variable, under casts, that holds a value
-- in weak-head normal form.
isEvaluated :: Simpl -> Expr -> Bool
isEvaluated env expr =
  case fst (peelCasts expr) of
    ExVar name -> Set.member name (spEvaluated env)
    _ -> False

-- | Whether an expression is in weak-head normal form: a literal, a
-- lambda, a constructor application, or an evaluated variable.
isValue :: Simpl -> Expr -> Bool
isValue env expr =
  case expr of
    ExLit {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    ExVar name -> isConstructorName name || Set.member name (spEvaluated env)
    ExTyLam _ body -> isValue env body
    ExTyApp body _ -> isValue env body
    ExCast body _ -> isValue env body
    ExPack _ _ payload -> isValue env payload
    ExLet _ body -> isValue env body
    ExUnpack _ _ _ body -> isValue env body
    ExRec _ body -> isValue env body
    ExApp {} ->
      case collectSpine expr of
        (ExVar name, arguments) -> isConstructorName name && constructorArgumentsReady (spEnv env) arguments
        _ -> False
    _ -> False

-- | The shared parts of the environments of the alternatives of a case.
altContext :: Simpl -> Expr -> Maybe Binder -> [Alt] -> AltContext
altContext env scrutinee binder alternatives =
  AltContext
    { altOuter = env,
      altScrutinee = scrutinee,
      altCaseBinder = binder,
      altMatched = Set.fromList [altCon alt | alt <- alternatives, altCon alt /= AltDefault],
      altFacts = facts,
      altTeaches = Facts.alternativesTeach scrutinee facts,
      altTypeArguments = snd . typeSpine . reduceType (spEnv env) <$> (binderType <$> binder <|> tailType env scrutinee),
      altContinuation = continuationEnv env (inlineTailLeaves (spEnv env) scrutinee) (map altRhs alternatives)
    }
  where
    facts = Facts.caseAlternatives (map altCon alternatives)

-- | The environment inside an alternative of a case that now encloses
-- code that it did not enclose before. What the case teaches is news in a
-- walk of simplified code: the value of a scrutinee that is a variable,
-- or the result of a comparison.
enclosingEnvIn :: AltContext -> Alt -> Simpl
enclosingEnvIn context alternative
  | isNothing (spFocus inside) = inside
  | altTeaches context = unfocused inside
  | ExVar name <- fst (peelCasts (altScrutinee context)) = focusMore [name] inside
  | otherwise = inside
  where
    inside = alternativeEnvIn context alternative

-- | 'alternativeEnv' with the shared parts of the case. A walk over all
-- the alternatives of a case uses it, with one 'AltContext'.
alternativeEnvIn :: AltContext -> Alt -> Simpl
alternativeEnvIn context alternative =
  -- One new environment holds every change, in place of one for each
  -- step.
  env
    { spEnv = types,
      spExcluded = exclusions,
      spFacts = facts,
      spLocals = locals,
      spEvaluated = evaluatedFields 0 fields (insertMaybe scrutineeName (insertMaybe (binderName <$> binder) (spEvaluated env))),
      -- The CPS conversion copies a small alternative into each tail leaf
      -- of the scrutinee. See 'continuationEnv'.
      spWeight = spWeight continuation,
      spTailCost = spTailCost continuation
    }
  where
    env0 = altOuter context
    scrutinee = altScrutinee context
    binder = altCaseBinder context
    continuation = altContinuation context
    fields = altBinders alternative
    -- The usual binder has a new name, and 'shadowNames' then changes
    -- nothing. Thus only a binder with a known name makes the list.
    env
      | any rebinds binder || any rebinds (altTypeBinders alternative) || any rebinds fields =
          shadowNames (map binderName (foldr (:) [] binder <> altTypeBinders alternative <> fields)) env0
      | otherwise = env0
    rebinds named = Map.member (binderName named) (teBinders (spEnv env0)) || Map.member (binderName named) (spDone env0)
    !types =
      let bind scope named = Map.insert (binderName named) (binderType named) scope
          !scope' = List.foldl' bind (List.foldl' bind (maybe id (flip bind) binder (teBinders (spEnv env))) (altTypeBinders alternative)) fields
       in (spEnv env) {teBinders = scope'}
    -- The binders of the strict fields and the binders of an unlifted type
    -- hold values. See 'markUnlifted'.
    evaluatedFields :: Int -> [Binder] -> Set Name -> Set Name
    evaluatedFields !position rest !names =
      case rest of
        [] -> names
        field : more
          | position `IntSet.member` strictPositions || not (isLiftedBinder types field) -> evaluatedFields (position + 1) more (Set.insert (binderName field) names)
          | otherwise -> evaluatedFields (position + 1) more names
    insertMaybe name names = maybe names (`Set.insert` names) name
    -- The case binder and the scrutinee variable hold the application.
    locals
      | isNothing binder, isNothing scrutineeName = spLocals env
      | Just application <- known =
          maybe id (\named -> withLocal (binderName named) application) binder
            . maybe id (\name -> withLocal name (List.foldl' (\body co -> ExCast body (coSym co)) application (reverse scrutineeCasts))) scrutineeName
            $ spLocals env
      | otherwise = spLocals env
    -- A fact about the scrutinee holds inside the alternative only when
    -- no binder of the alternative binds a name of the scrutinee again.
    facts
      | not (altTeaches context) = spFacts env
      | rebindsScrutinee = spFacts env
      | otherwise = learnAlternative scrutinee (binderName <$> binder) (altFacts context) (altCon alternative) (spFacts env)
    rebindsScrutinee =
      case scrutinee of
        ExVar name -> any ((name ==) . binderName) binder || any ((name ==) . binderName) fields
        _ -> exprMentionsAny (Set.fromList (map binderName (foldr (:) [] binder <> fields))) scrutinee
    exclusions
      | AltDefault <- altCon alternative,
        Just _ <- scrutineeName =
          let excluded =
                MonoidMap.get scrutinee (spExcluded env)
                  <> altMatched context
           in maybe id (\named -> MonoidMap.set (ExVar (binderName named)) excluded) binder (MonoidMap.set scrutinee excluded (spExcluded env))
      | otherwise = spExcluded env
    known =
      case altCon alternative of
        AltData con -> altTypeArguments context >>= \arguments -> constructorApplication (spEnv env) con arguments alternative
        _ -> Nothing
    (scrutineeCore, scrutineeCasts) = peelCasts scrutinee
    scrutineeName =
      case scrutineeCore of
        ExVar name -> Just name
        _ -> Nothing
    -- The positions of the strict fields of the constructor.
    strictPositions =
      case altCon alternative of
        AltData con -> MonoidMap.get con (teConStrictFields (spEnv env))
        _ -> mempty

-- | The constructor application that an alternative matches: the
-- constructor at the type arguments of the scrutinee, applied to the type binders
-- and the field binders of the alternative. Each type argument of the
-- constructor is either fixed by the scrutinee type or bound by the
-- alternative, or the application is unknown.
constructorApplication :: TypeEnv -> Name -> [Type] -> Alt -> Maybe Expr
constructorApplication env con scrutineeArgs alternative = do
  conType <- lookupHeaderType env con
  let (foralls, resultArgs) = quantified conType
  if sameLength resultArgs scrutineeArgs then Just () else Nothing
  typeArgs <- fill foralls (altTypeBinders alternative) (zip resultArgs scrutineeArgs)
  Just (rebuildSpine (ExVar con) (map Left typeArgs <> map (Right . ExVar . binderName) (altBinders alternative)))
  where
    -- The type binders of the constructor type, and the type arguments of
    -- its result. The result of almost every constructor has a data type
    -- at the head, so the type needs no reduction as a whole.
    quantified ty =
      case ty of
        TyForAll binder body -> let (binders, arguments) = quantified body in (binder : binders, arguments)
        TyFun _ _ _ body -> quantified body
        _
          | headCanReduce env ty -> let (binders, result) = splitForAlls env ty in (binders, snd (typeSpine (reduceType env result)))
          | otherwise -> ([], snd (typeSpine ty))
    sameLength left right =
      case (left, right) of
        (_ : left', _ : right') -> sameLength left' right'
        ([], []) -> True
        _ -> False
    -- The type at the last argument that is the variable. An argument
    -- that is not a variable can reduce to one.
    fixedType name = List.foldl' (\found (argument, ty) -> if isVariable name argument then Just ty else found) Nothing
    isVariable name argument =
      case argument of
        TyVar variable -> variable == name
        _ | TyVar variable <- reduceType env argument -> variable == name
        _ -> False
    fill foralls existentials fixed =
      case foralls of
        [] -> if null existentials then Just [] else Nothing
        binder : rest
          | Just ty <- fixedType (binderName binder) fixed -> (ty :) <$> fill rest existentials fixed
          | existential : more <- existentials -> (TyVar (binderName existential) :) <$> fill rest more fixed
          | otherwise -> Nothing

-- | Simplify an application spine. The head and the arguments are
-- simplified first. A head that names a candidate is replaced by a copy of
-- its body when the size rule accepts the reduced result.
-- | The environment under a lambda: the result receives one argument
-- fewer, and the first lambda of the binding has been passed.
--
-- The binder of the lambda is in scope. One new environment holds every
-- change, in place of one for each step.
lambdaEnv :: Simpl -> Binder -> Expr -> Simpl
lambdaEnv env0 binder body =
  env
    { spEnv = types,
      -- The binder of an unlifted type holds a value. See 'markUnlifted'.
      spEvaluated = if isLiftedBinder types binder then spEvaluated env else Set.insert (binderName binder) (spEvaluated env),
      spCredit = max 0 (spCredit env - 1),
      spInside = True,
      spCaseContext = Nothing,
      spLazyField = False,
      spTailCost = 0,
      spInScrutinee = False,
      spEscapes = not (isLambdaHead body)
    }
  where
    env = shadowNames [binderName binder] env0
    !types = extendBinder (spEnv env) binder

-- | The largest weight or tail cost that a context records. The CPS size
-- of a chain of strict lets grows as a product, and the bound keeps the
-- products of the context in range. A site in such a context does not
-- fit any allowance.
costBound :: Int
costBound = 2 ^ (30 :: Int)

-- | A cost of the context multiplied by a count of tail leaves, within
-- 'costBound'.
scaleCost :: Int -> Int -> Int
scaleCost cost count = min costBound (min costBound cost * min costBound count)

-- | The tail cost of the right-hand side of a strict let: what one more
-- tail leaf of the right-hand side adds. The CPS conversion copies a
-- small body into each leaf, with the cost of each tail leaf of the body
-- in the context of the let. It shares a large body in a join point, and
-- a new leaf then adds a join call. See 'continuationSize'. The body is
-- measured as it stands before its simplification.
strictRhsTailCost :: Simpl -> Expr -> Int
strictRhsTailCost env body = continuationTailCost env [body] (inlineSize (spEnv env) body) (inlineTailLeaves (spEnv env) body)

-- | The tail cost of the scrutinee of a case: what one more tail leaf of
-- the scrutinee adds, as for 'strictRhsTailCost', with the alternatives
-- as the continuation. The alternatives are measured as they stand
-- before their simplification.
scrutineeTailCost :: Simpl -> NE.NonEmpty Alt -> Int
scrutineeTailCost env alternatives =
  continuationTailCost env (map altRhs (NE.toList alternatives)) (sum [1 + altSize alternative | alternative <- NE.toList alternatives]) (max 1 (sum (map altLeaves (NE.toList alternatives))))
  where
    altEnv alternative = List.foldl' extendBinder (spEnv env) (altTypeBinders alternative)
    altSize alternative = inlineSize (altEnv alternative) (altRhs alternative)
    altLeaves alternative = inlineTailLeaves (altEnv alternative) (altRhs alternative)

-- | What a second tail leaf in front of a continuation adds, from the
-- size and the tail leaves of the continuation. See 'strictRhsTailCost'.
continuationTailCost :: Simpl -> [Expr] -> Int -> Int -> Int
continuationTailCost env continuation size leaves
  | continuationCopies 2 continuation == 1 = scaleCost (spWeight env) (continuationSize 2 continuation size - size)
  | otherwise = min costBound (scaleCost (spWeight env) size + scaleCost (spTailCost env) leaves)

-- | The environment of a continuation after the given number of tail
-- leaves: the body of a strict let, or an alternative of a case. The
-- continuation counts once for each leaf, unless the CPS conversion
-- shares it. See 'continuationCopies'.
continuationEnv :: Simpl -> Int -> [Expr] -> Simpl
continuationEnv env leaves continuation =
  env {spWeight = scaleCost (spWeight env) copies, spTailCost = scaleCost (spTailCost env) copies}
  where
    copies = continuationCopies leaves continuation

-- | The growth of a site in the value around it, from its local growth
-- and the change in the number of tail leaves at the site: the local
-- growth counts once for each time the context counts the site, and
-- each new tail leaf gets a copy of the continuation. See 'spWeight' and
-- 'spTailCost'. A site that adds no tail leaf and has a weight of one
-- reads neither cost.
contextGrowth :: Simpl -> Int -> Int -> Int
contextGrowth env growth addedLeaves =
  weighted + leafCost
  where
    weighted
      | growth > 0 = scaleCost (spWeight env) growth
      | otherwise = growth
    leafCost
      | addedLeaves > 0 = scaleCost (spTailCost env) addedLeaves
      | otherwise = 0

-- | What the context of a site adds to its local growth. See
-- 'contextGrowth'. It is never less than zero.
siteExtra :: Simpl -> Int -> Int -> Int
siteExtra env growth addedLeaves = contextGrowth env growth addedLeaves - growth

-- | The environment of a part that is not in leading position, such as
-- the head or an argument of an application: no lambda in it is known to
-- be entered once.
noOneShot :: Simpl -> Simpl
noOneShot env
  | spCredit env == 0 && not (spInside env) && isNothing (spCaseContext env) = env {spTailCost = 0, spInScrutinee = False}
  | otherwise = env {spCredit = 0, spInside = False, spCaseContext = Nothing, spTailCost = 0, spInScrutinee = False}

-- | The environment of the right-hand side of a local binder: its
-- credit from the analysis of the body, when it has one.
rhsEnv :: Simpl -> Name -> Simpl
rhsEnv env name = env {spCredit = Map.findWithDefault 0 name (spCredits env), spInside = False, spCaseContext = Nothing, spTailCost = 0, spInScrutinee = False}

-- | The environment of a top-level body with the given credit. The
-- credits of its local binders come from 'localCredits'.
bodyEnv :: Simpl -> Int -> Map Name Int -> Simpl
bodyEnv env credit credits = env {spCredit = credit, spInside = False, spCredits = credits, spCaseContext = Nothing, spWeight = 1, spTailCost = 0, spInScrutinee = False}

-- | The walk of code that is not simplified yet.
unfocused :: Simpl -> Simpl
unfocused env
  | isNothing (spFocus env) = env
  | otherwise = env {spFocus = Nothing}

-- | The walk of simplified code has news about more names.
focusMore :: [Name] -> Simpl -> Simpl
focusMore names env =
  case spFocus env of
    Just focus | any (`Set.notMember` focus) names -> env {spFocus = Just (List.foldl' (flip Set.insert) focus names)}
    _ -> env

-- | The walk of simplified code in which a trivial expression takes the
-- place of a name.
--
-- A variable that the scope knows nothing about is news when the body
-- mentions it already: the two names become one. In
-- @case v of {I# x -> case b of {I# y -> e}}@, @v@ in the place of @b@
-- makes the inner case a second case of the same variable.
focusOnTrivial :: Binder -> Expr -> Expr -> Simpl -> Simpl
focusOnTrivial binder value = focusOnTrivials [Bind binder value]

-- | 'focusOnTrivial' for bindings that one substitution replaces. Two
-- binders that get the same variable also become one name.
focusOnTrivials :: [Bind] -> Expr -> Simpl -> Simpl
focusOnTrivials binds body env
  | isNothing (spFocus env) = env
  | length variables /= length used = unfocused env
  | otherwise = focusMore (Set.toList (Set.filter news (Map.keysSet counts))) env
  where
    binders = exprValueNamesIn (Set.fromList (map (binderName . bindBinder) binds)) body
    used = [bind | bind <- binds, Set.member (binderName (bindBinder bind)) binders]
    variables = [(var, bindBinder bind) | bind <- used, ExVar var@(nameOrigin -> OriginLocal {}) <- [bindRhs bind]]
    counts = Map.fromListWith (+) [(var, 1 :: Int) | (var, _) <- variables]
    mentioned = exprValueNamesIn (Map.keysSet counts) body
    learned = Set.fromList [var | (var, binder) <- variables, Set.member var (spEvaluated env), isLiftedBinder (spEnv env) binder]
    news var =
      not (opaqueVariable env var)
        || Set.member var learned
        || Set.member var mentioned
        || Map.findWithDefault 0 var counts > 1
