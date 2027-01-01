{-# LANGUAGE OverloadedStrings #-}

-- | The instantiation and the skolemization of types, and the check that
-- one type is as general as another.
module Aihc.Tc.Generate.Expr.Subsume
  ( atSpan,
    subsumeToExpected,
    givenEqualityArgumentScope,
    contextGivesEquality,
    checkInferredHigherRankArgument,
    finishHigherRankArgument,
    instantiateSigmaType,
    skolemizeSigmaType,
  )
where

import Aihc.Tc.Annotations
  ( CastDirection (..),
    TcAbstraction (..),
    TcAnnotated (..),
    TcWrapped (..),
    TcWrapper (..),
    abstractionWrapper,
    composeWrappers,
    instantiationWrapper,
    pendingCast,
    pendingTypeLambdaAnnotation,
  )
import Aihc.Tc.Condition (anyM)
import Aihc.Tc.Constraint
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (EvTerm (..))
import Aihc.Tc.Monad
import Aihc.Tc.QuickLook (metaVariables)
import Aihc.Tc.Solve.Dict (DictResult (..), MatchableGivens (..), reduceByInstance, solveDictWithGivens)
import Aihc.Tc.Solve.Equality (residualEquality)
import Aihc.Tc.Solve.Family (reduceTypeFamilies)
import Aihc.Tc.Solve.FunDep (improveFunDeps)
import Aihc.Tc.Syntax (Expr (..), ExprTc (..), SourceSpan, annotateExprCast)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyDeferring, unifyDeferringUnderGivens, unifyTypes)
import Aihc.Tc.Zonk (zonkImplicitParamPred, zonkPred, zonkType)
import Control.Monad (when)
import Data.List (partition)
import Data.Map.Strict qualified as Map

-- | Give an expression its source span, if it has one.
atSpan :: Maybe SourceSpan -> Expr -> Expr
atSpan Nothing = id
atSpan (Just sp) = ESourceSpan sp

-- | Make an inferred expression fit its expected type, where the two
-- types are not equal but the expression is more polymorphic. This is the
-- deep subsumption of GHC, which Haskell98 and Haskell2010 turn on.
--
-- 'subsume' finds the wrapper. The expression gets a cast to the source
-- type of the wrapper, and then the wrapper. The 'ExprWrap' annotation
-- holds the wrapper, and the desugarer applies it.
--
-- When the wrapper changes nothing, the expression stays as it is. The
-- caller then relates the two types by an equality, as before.
subsumeToExpected :: Maybe SourceSpan -> TcType -> (Expr, TcType, WantedConstraints) -> TcM (Expr, TcType, WantedConstraints)
subsumeToExpected sp expected result@(expr, actualTy, cts) = do
  expectedZonked <- zonkType expected
  actualZonked <- zonkType actualTy
  (sourceTy, wrapper, wrapperCts) <- subsume sp actualZonked expectedZonked
  case wrapper of
    WpHole -> pure result
    _ -> do
      equality <- wantedEq sp sourceTy actualTy
      let expr' = atSpan sp (ETc (ExprWrap (TcWrapped expectedZonked wrapper)) (annotateExprCast sourceTy (ctEvVar equality) expr))
      pure (expr', expectedZonked, cts <> wrapperCts <> simpleWanted equality)

-- | Find the wrapper that changes an expression of the actual type to
-- the expected type. The two types are zonked. The result has the source
-- type of the wrapper, the wrapper, and its wanted constraints. An
-- equality must relate the source type to the actual type. The source
-- type is the expected type where the wrapper changes nothing.
--
-- The rules look only at the structure that the two types have now. A
-- meta variable that gets a function type later has no rule. GHC has the
-- same limit.
--
-- Two function types give an eta expansion. With @gcast1 :: c (t a) ->
-- Maybe (c (t' a))@, the method equation @dataCast1 = gcast1@ has the
-- expected type @(forall d. Data d => c (t d)) -> Maybe (c a)@. The
-- expression becomes @\x -> gcast1 (x \@d0)@ with a wanted @Data d0@.
--
-- An actual polytype where a type without a quantifier is expected is
-- instantiated. This also applies to the result of a function type. With
-- the field @declaration :: forall l. D l s@ of a record @T s@, the
-- selector has the type @T s -> forall l. D l s@. Where @T s -> D l0 s@
-- is expected, the expression becomes @\x -> declaration x \@l0@.
subsume :: Maybe SourceSpan -> TcType -> TcType -> TcM (TcType, TcWrapper, WantedConstraints)
subsume sp actual expected =
  case (actual, expected) of
    (TcFunTy actualArg actualRes, TcFunTy expectedArg expectedRes) -> do
      (argSource, argWrapper, argCts) <- subsumeArgument sp expectedArg actualArg
      (resSource, resWrapper, resCts) <- subsume sp actualRes expectedRes
      let wrapper = case (argWrapper, resWrapper) of
            (WpHole, WpHole) -> WpHole
            _ -> WpFun expectedArg argWrapper resWrapper
      pure (TcFunTy argSource resSource, wrapper, argCts <> resCts)
    _
      | isPolyType actual && not (isPolyType expected) -> do
          (instanceTy, typeArgs, predicates) <- instantiateSigmaType actual
          predicateCts <- mapM (newWanted (OccurrenceOf "<expression>") sp) predicates
          (sourceTy, wrapper, cts) <- subsume sp instanceTy expected
          equality <- wantedEq sp sourceTy instanceTy
          let instantiation = instantiationWrapper typeArgs (map (EvVarTerm . ctEvVar) predicateCts)
              cast = WpCast (pendingCast CastToLeft sourceTy (ctEvVar equality))
          pure (actual, wrapper `composeWrappers` cast `composeWrappers` instantiation, simpleWanteds predicateCts <> cts <> simpleWanted equality)
      | otherwise -> pure (expected, WpHole, mempty)

-- | Find the wrapper for one binder of an eta expansion. The binder has
-- the expected argument type, and the expression takes the actual
-- argument type. The result has the type of the argument that the
-- expression gets, the wrapper that changes the binder to that type, and
-- its wanted constraints.
--
-- A binder with a polytype is instantiated where the expression takes a
-- type without a quantifier.
--
-- An argument whose actual type is a meta variable is also instantiated,
-- as GHC does. In @withC = id@ with @withC :: (C T => r) -> r@, the binder
-- gets the type @r@ and a wanted @C T@. Then the meta variable of @id@ takes
-- @r@. An actual polytype that is the expected polytype gets no
-- instantiation. The equality of the two function types then relates that
-- argument as before.
--
-- An actual polytype can have a different context, with the same type
-- variables and the same body. In @withC \@ShowOrd@ with @withC :: (forall
-- a. c a => Proxy a -> r) -> r@ and @class (Show a, Ord a) => ShowOrd a@,
-- the expected argument type can be @forall a. (Show a, Ord a) => Proxy a
-- -> r@. The binder is then instantiated under the skolems and the givens
-- of the actual polytype, as an argument of a higher-rank application is.
-- The givens @ShowOrd a@ prove the wanteds @Show a@ and @Ord a@.
--
-- The body of the actual type can have a meta variable, as in the use @w xs@
-- of @w :: Rec as -> (C as => r) -> r@ at the expected type @(C (a : as1) =>
-- r) -> r@. The bodies then unify first. If the contexts also unify, the
-- equality of the function types relates the argument. Here they do not, and
-- the given @C as1@ must prove the wanted @C (a : as1)@.
subsumeArgument :: Maybe SourceSpan -> TcType -> TcType -> TcM (TcType, TcWrapper, WantedConstraints)
subsumeArgument sp binderTy actualArg
  -- The actual argument type has only a context, and the binder has no
  -- quantifier. The two bodies can still have meta variables, as the
  -- existential @t0@ of a constructor field @(t0 -> m r) -> m ()@ against
  -- @(HasCallStack => intro -> m r) -> m ()@. Unify the bodies first, as
  -- the deep skolemization of GHC does. A failed unification changes
  -- nothing, and the equality of the function types reports it.
  --
  -- A binder that is a meta variable gets no unification here. In @apply
  -- (join o1)@ with @apply :: (a -> b) -> a -> b@ and @join o1 :: (x ~ y
  -- => r) -> r@, the meta variable of @a@ must take the qualified type.
  | contextOnly,
    not (isMetaVariable binderTy),
    (_, _, actualBody) <- sigmaParts actualArg,
    actualBody /= binderTy = do
      saved <- getTcState
      unified <- unifyTypes binderTy actualBody
      case unified of
        Right () -> do
          binderTy' <- zonkType binderTy
          actualArg' <- zonkType actualArg
          if snd3 (sigmaParts actualArg') == [] || third3 (sigmaParts actualArg') /= binderTy'
            then pure (binderTy, WpHole, mempty)
            else subsumeArgument sp binderTy' actualArg'
        _ -> do
          putTcState saved
          pure (binderTy, WpHole, mempty)
  | ([], expectedPredicates@(_ : _), expectedBody) <- sigmaParts binderTy,
    ([], actualPredicates@(_ : _), actualBody) <- sigmaParts actualArg,
    actualBody /= expectedBody = do
      saved <- getTcState
      bodies <- unifyTypes expectedBody actualBody
      related <- getTcState
      contexts <- unifyTypes (TcQualTy expectedPredicates expectedBody) (TcQualTy actualPredicates actualBody)
      case (bodies, contexts) of
        (Right (), Left _) -> do
          putTcState related
          binderTy' <- zonkType binderTy
          actualArg' <- zonkType actualArg
          if third3 (sigmaParts actualArg') == third3 (sigmaParts binderTy')
            then subsumeArgument sp binderTy' actualArg'
            else pure (binderTy, WpHole, mempty)
        _ -> do
          putTcState saved
          pure (binderTy, WpHole, mempty)
  | otherContext = do
      boundary <- getUniqueBoundary
      skolemized <- pushTcLevel (skolemizeSigmaType actualArg)
      (instanceTy, typeArgs, predicates) <- instantiateSigmaType binderTy
      predicateCts <- mapM (newWanted (OccurrenceOf "<eta>") sp) predicates
      (abstracted, residual) <- finishHigherRankArgument sp boundary actualArg skolemized etaPlaceholder instanceTy (simpleWanteds predicateCts)
      case peelSourceSpan abstracted of
        ETc (ExprAbs abstraction) inner
          | isEtaPlaceholder inner ->
              pure (actualArg, composeWrappers (abstractionWrapper (tcAbsTypeBinders abstraction) (tcAbsEvidenceBinders abstraction)) (instantiationWrapper typeArgs (map (EvVarTerm . ctEvVar) predicateCts)), residual)
        -- A cast under the givens has no place in an eta
        -- argument. The equality of the function types then
        -- relates the argument as before.
        _ -> pure (binderTy, WpHole, mempty)
  | isPolyType binderTy && not (isPolyType actualArg) = do
      (instanceTy, typeArgs, predicates) <- instantiateSigmaType binderTy
      predicateCts <- mapM (newWanted (OccurrenceOf "<eta>") sp) predicates
      pure (instanceTy, instantiationWrapper typeArgs (map (EvVarTerm . ctEvVar) predicateCts), simpleWanteds predicateCts)
  | otherwise = pure (binderTy, WpHole, mempty)
  where
    -- The two polytypes have the same type variables and the same body,
    -- but not the same context.
    otherContext =
      case (sigmaParts binderTy, sigmaParts actualArg) of
        ((expectedBinders, expectedPredicates, expectedBody), (actualBinders, actualPredicates, actualBody)) ->
          let renaming = Map.fromList [(tvUnique actualBinder, TcTyVar expectedBinder) | (expectedBinder, actualBinder) <- zip expectedBinders actualBinders]
              rename = applySubst renaming
           in isPolyType actualArg
                && length expectedBinders == length actualBinders
                && rename actualBody == expectedBody
                && rename (TcQualTy actualPredicates actualBody) /= TcQualTy expectedPredicates expectedBody
    contextOnly =
      case sigmaParts actualArg of
        ([], _ : _, _) -> not (isPolyType binderTy)
        _ -> False
    isMetaVariable ty = case ty of
      TcMetaTv _ -> True
      _ -> False
    snd3 (_, middle, _) = middle
    third3 (_, _, final) = final
    sigmaParts ty = case ty of
      TcForAllTy binder body -> let (binders, predicates, inner) = sigmaParts body in (binder : binders, predicates, inner)
      TcQualTy predicates body -> let (binders, more, inner) = sigmaParts body in (binders, predicates <> more, inner)
      _ -> ([], [], ty)
    peelSourceSpan inner = case inner of
      ESourceSpan _ rest -> peelSourceSpan rest
      _ -> inner
    -- The argument of 'finishHigherRankArgument' only carries its
    -- abstraction back. The desugarer never sees it.
    etaPlaceholder = EQuasiQuote Nothing "" "<eta>"
    isEtaPlaceholder inner = inner == etaPlaceholder

-- | The scope of an argument that is checked against a polytype. When the
-- context of the polytype gives an equality, the argument is an
-- implication with a given equality, as in GHC. Then the scope has a new
-- level, and each meta variable of the enclosing scope is untouchable in
-- it (see 'isUntouchableMeta'). The given can prove an equality that
-- mentions such a meta variable, thus only the enclosing scope can fix it.
-- In @withRefl t x :: r@ with @withRefl :: T w v -> (w ~ v => r) -> r@ and
-- @x :: v@, the argument must not fix @r := v@. The enclosing scope can
-- fix @r := w@, and the given then proves @v ~ w@.
givenEqualityArgumentScope :: Bool -> TcM a -> TcM a
givenEqualityArgumentScope givesEquality
  | givesEquality = pushTcLevel . withGivenEqualityScope
  | otherwise = id

-- | Whether a context gives an equality. An equality of a type with
-- itself gives no equality.
contextGivesEquality :: [Pred] -> TcM Bool
contextGivesEquality predicates = any isNontrivialEqualityPred <$> mapM zonkPred predicates

-- | Check an already inferred argument against a polytype. The boundary
-- was taken before the inference: a meta-variable older than it must not
-- mention the skolems.
--
-- The inferred type can be more polymorphic than the body of the
-- polytype. 'subsumeToExpected' then changes the argument to that body.
-- With the field @label :: forall t. L t@ of a record @B s@ and the
-- constructor @Map :: (forall s. v s -> w s) -> Map v w@, the argument of
-- @Map label@ becomes @\x -> label x \@s@.
checkInferredHigherRankArgument :: Maybe SourceSpan -> Unique -> TcType -> Expr -> TcType -> WantedConstraints -> TcM (Expr, WantedConstraints)
checkInferredHigherRankArgument sp boundary expectedTy arg' actualTy argCts = do
  skolemized@(_, _, expectedBody) <- skolemizeSigmaType expectedTy
  (arg'', actualTy', argCts') <- subsumeToExpected sp expectedBody (arg', actualTy, argCts)
  finishHigherRankArgument sp boundary expectedTy skolemized arg'' actualTy' argCts'

-- | Tie an argument of a higher-rank application to the skolemized
-- polytype it was checked or inferred against.
finishHigherRankArgument :: Maybe SourceSpan -> Unique -> TcType -> ([TyVarId], [Pred], TcType) -> Expr -> TcType -> WantedConstraints -> TcM (Expr, WantedConstraints)
finishHigherRankArgument sp boundary expectedTy (skolems, predicates, expectedBody) arg' actualTy argCts = do
  -- An equality that a stuck type family application leaves undecided
  -- becomes a wanted: the meta variable that blocks the reduction may
  -- only be solved by a later part of the enclosing binding.
  --
  -- A given of the enclosing scope can also be necessary. In @instance
  -- (pty ~ Basic) => Mask (Program pty n)@, the argument @f :: forall b.
  -- Program Basic n b -> ...@ of @mb :: (forall a. Program pty n a -> ...)
  -- -> ...@ needs the given @pty ~ Basic@.
  outerGivens <- getGivenPredicates
  -- A local given can still be an unknown constraint, as the @c@ of
  -- @(\\) :: HasDict c e => (c => r) -> e -> r@ is until the functional
  -- dependency of @HasDict@ fixes it. Its equalities can then rewrite the
  -- type of the argument: with the given @Sel r ~ f@, the result @Sel r@
  -- is @f@. When the expected type still holds a meta variable, as the
  -- type of a @case@ scrutinee does, a unification now would fix it without
  -- the givens. Thus the argument and all its wanteds wait for the given.
  unknownGivenTypes <- any isUnknownConstraint <$> mapM zonkPred predicates
  unknownGivens <-
    if unknownGivenTypes
      then typeMentionsMeta <$> zonkType expectedBody
      else pure False
  let underGivens = not (null predicates) || any isEqualityPred outerGivens
  givesEquality <- contextGivesEquality predicates
  -- An argument can be inferred before its expected type is known. Its
  -- own meta variables are not older than the boundary, and they belong
  -- to the scope of the argument. Thus they get the level of that scope
  -- and stay touchable in it.
  when givesEquality $ do
    ownTy <- zonkType (TcQualTy (map ctPred (wcSimple argCts)) actualTy)
    let Unique boundaryKey = boundary
        own = [meta | meta@(Unique key) <- metaVariables ownTy, key >= boundaryKey]
    givenEqualityArgumentScope True (adoptMetaLevels own)
  deferred <-
    if unknownGivens
      then pure [(actualTy, expectedBody)]
      else
        if underGivens
          then givenEqualityArgumentScope givesEquality (unifyDeferringUnderGivens sp actualTy expectedBody)
          else unifyDeferring sp (AppOrigin sp) actualTy expectedBody
  -- Under givens, a deferred equality can need them, as @StM m a ~ a@
  -- needs the given @Pure m a@. Then the argument gets a cast to the
  -- expected type, and the proof of the cast can use the givens.
  (castArg, deferredCts) <-
    if not underGivens || null deferred
      then (arg',) <$> mapM deferredConstraint deferred
      else do
        bodyCt <- wantedEq sp expectedBody actualTy
        pure (annotateExprCast expectedBody (ctEvVar bodyCt) arg', [bodyCt])
  reduceEscapingFamilySolutions boundary skolems (TcFunTy actualTy expectedBody)
  rejectEscapingHigherRankMetas sp boundary skolems actualTy
  givenCts <- mapM (newGiven (AppOrigin sp) sp) predicates
  let (equalityCts, dictionaryCts) =
        if unknownGivens
          then ([], wcSimple argCts <> deferredCts)
          else partition (isEqualityPred . ctPred) (wcSimple argCts <> deferredCts)
  residualEqualities <- givenEqualityArgumentScope givesEquality (concat <$> mapM (withGivenPredicates predicates . residualEquality) equalityCts)
  -- A functional dependency of a local given can fix a meta variable of
  -- the given: in @coerce (Magic k)@ of the reflection trick, the given
  -- @Reifies Skolem a0@ of the field of @Magic@ and the wanted @Reifies
  -- Skolem a@ of @k@ give @a0 := a@ by the dependency @s -> a@.
  _ <- improveFunDeps predicates dictionaryCts
  -- The improvement can give a meta variable of the enclosing scope a type
  -- with a skolem of the polytype: the given @Reifies Skolem a0@ and the
  -- wanted @Reifies Skolem (Proxy s)@ give @a0 := Proxy s@. The skolem
  -- then escapes, as GHC reports. Thus the escape check runs again, also
  -- over the givens, where such a meta variable can be.
  rejectEscapingHigherRankMetas sp boundary skolems (TcQualTy predicates actualTy)
  residualDictionaries <-
    if unknownGivens
      then pure dictionaryCts
      else concat <$> mapM (solveDictionary predicates) dictionaryCts
  -- A wanted that the local givens do not solve can need them and the
  -- givens of the enclosing scope together, as an instance context does.
  -- A given can also wait on a meta variable that a later argument
  -- solves, as the @c@ of @(c => r) -> e -> r@ waits on @e@. The wanted
  -- leaves with the local givens, as a wanted that leaves a pattern
  -- branch does.
  let withArgumentGivens ct = ct {ctBranchGivens = givenCts <> ctBranchGivens ct}
      annotatedArg = atSpan sp (ETc (ExprAbs (fromTcAnnotation (pendingTypeLambdaAnnotation expectedTy skolems (map ctEvVar givenCts)))) castArg)
  -- The implications of the argument are under the local givens too. The
  -- implication has no skolems: the check of the argument type reports an
  -- escape of its skolems, and the escape message of an implication is
  -- about a pattern.
  level <- getTcLevel
  let underArgument
        | null (wcImplications argCts) = []
        | otherwise =
            [ Implication
                { implLevel = level,
                  implSkolems = [],
                  implGivens = givenCts,
                  implWanted = mempty {wcImplications = wcImplications argCts},
                  implStatus = Unsolved,
                  implSpan = sp
                }
            ]
  pure (annotatedArg, WantedConstraints {wcSimple = map withArgumentGivens (residualEqualities <> residualDictionaries), wcImplications = underArgument})
  where
    deferredConstraint = uncurry (wantedEq sp)

    solveDictionary = solveDictionaryWithin (20 :: Int)

    solveDictionaryWithin fuel givens ct = do
      result <- solveDictWithGivens givens ct
      case result of
        DictSolved -> pure []
        DictStuck stuck -> reduceEscapingDictionary fuel givens stuck

    -- A stuck wanted that mentions a skolem of the polytype cannot leave
    -- the argument. When one instance matches it, that instance reduces
    -- it, and only the context of the instance can leave.
    reduceEscapingDictionary fuel givens stuck = do
      overflowed <- depthLimitReached
      predicate <- zonkPred (ctPred stuck)
      if fuel > 0 && not overflowed && any (`predMentionsTyVar` predicate) skolems
        then do
          reduced <- reduceByInstance WaitForGivens givens stuck
          case reduced of
            Just parts -> concat <$> mapM (solveDictionaryWithin (fuel - 1) givens) parts
            Nothing -> pure [stuck]
        else pure [stuck]

    predMentionsTyVar tyVar predicate =
      case predicate of
        ClassPredApp _ classKindArguments args -> any (typeMentionsTyVar tyVar) (classKindArguments <> args)
        _ -> False

instantiateSigmaType :: TcType -> TcM (TcType, [TcType], [Pred])
instantiateSigmaType = go []
  where
    go arguments (TcForAllTy binder body) = do
      argument <- freshMetaTvOfKind (tvKind binder)
      go (arguments <> [argument]) (applySubst (Map.singleton (tvUnique binder) argument) body)
    -- Consecutive contexts are one context: @Pro p => Str p => t@, which a
    -- synonym such as @type Optic_ k p = Constraints k p => ...@ gives
    -- under another context, is @(Pro p, Str p) => t@. The dictionaries
    -- are arguments in the same order in both forms.
    go arguments (TcQualTy predicates body) = pure (inner, arguments, predicates <> nested)
      where
        (nested, inner) = consecutiveContexts body
    go arguments ty = pure (ty, arguments, [])
    consecutiveContexts (TcQualTy predicates body) =
      let (nested, inner) = consecutiveContexts body in (predicates <> nested, inner)
    consecutiveContexts ty = ([], ty)

-- | Replace the quantified variables of a polytype with skolems. The
-- skolems are in scope only in the expression that has this type. Thus the
-- caller must run this function one level below the enclosing scope. Then an
-- enclosing binding group does not abstract over a constraint that mentions
-- the skolems (see 'Aihc.Tc.Solve.partitionTrappedCts'). An argument of a
-- polytype already has this level (see 'checkHigherRankArgument').
skolemizeSigmaType :: TcType -> TcM ([TyVarId], [Pred], TcType)
skolemizeSigmaType = go [] []
  where
    go skolems predicates (TcForAllTy binder body) = do
      skolem <- setTyVarKind (tvKind binder) <$> freshSkolemTv (tvName binder)
      go (skolems <> [skolem]) predicates (applySubst (Map.singleton (tvUnique binder) (TcTyVar skolem)) body)
    go skolems predicates (TcQualTy morePredicates body) = do
      -- The given @IP "x" a@ of @bindIP \@"x"@ is the implicit parameter
      -- @?x :: a@, so it binds @?x@ in the argument.
      givens <- mapM zonkImplicitParamPred morePredicates
      go skolems (predicates <> givens) body
    go skolems predicates ty = pure (skolems, predicates, ty)

rejectEscapingHigherRankMetas :: Maybe SourceSpan -> Unique -> [TyVarId] -> TcType -> TcM ()
rejectEscapingHigherRankMetas sp (Unique boundaryInt) skolems actualTy = do
  let olderMetas = filter (isOlderThan boundaryInt) (metaVariables actualTy)
  escaped <- anyM (metaMentionsAnySkolem skolems) olderMetas
  when escaped $
    emitError sp (OtherError "higher-rank type variable escapes its argument")
  where
    isOlderThan threshold (Unique metaInt) = metaInt < threshold

-- | Reduce the type families in the solution of an older meta variable
-- when the solution mentions a skolem of the polytype.
--
-- The unification can give an older meta variable a type family
-- application with a skolem. In @pure (D anyToken)@ with @data D s r = D
-- (forall g. P g s r)@, the meta variable @r0@ gets @ParserInput (P g
-- s0)@. The equation @ParserInput (P g s) = s@ reduces it to @s0@, so the
-- skolem @g@ does not escape. Without the reduction, the type of the
-- enclosing expression mentions @g@ outside its binder.
reduceEscapingFamilySolutions :: Unique -> [TyVarId] -> TcType -> TcM ()
reduceEscapingFamilySolutions (Unique boundaryInt) skolems ty =
  mapM_ reduceSolution (filter isOlder (metaVariables ty))
  where
    isOlder (Unique metaInt) = metaInt < boundaryInt
    mentionsSkolem solution = any (`typeMentionsTyVar` solution) skolems
    reduceSolution meta = do
      solution <- zonkType (TcMetaTv meta)
      case solution of
        TcMetaTv {} -> pure ()
        _
          | mentionsSkolem solution -> do
              reduced <- reduceTypeFamilies solution
              if mentionsSkolem reduced || reduced == solution
                then pure ()
                else writeMetaTv meta reduced
          | otherwise -> pure ()

metaMentionsAnySkolem :: [TyVarId] -> Unique -> TcM Bool
metaMentionsAnySkolem skolems meta = do
  ty <- zonkType (TcMetaTv meta)
  pure (any (`typeMentionsTyVar` ty) skolems)
