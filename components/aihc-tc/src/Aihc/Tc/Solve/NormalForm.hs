{-# LANGUAGE OverloadedStrings #-}

-- | The normal form of a type for the given equalities.
--
-- The solver changes the given equalities to rewrite rules, and it selects
-- instances only for the normal form of a wanted.
module Aihc.Tc.Solve.NormalForm
  ( givenNormalRules,
    normalForm,
    normalFormProof,
    unfoldBreakers,
    rewriteWithRules,
    rewritePredicateWithRules,
    rewriteGiven,
    containsType,
    differentConstructors,
    familyApplications,
    reductionDepthLimit,
    symmetric,
  )
where

import Aihc.Tc.Evidence (Coercion (..))
import Aihc.Tc.Kind (tcTypeKind, typeVariableUniques, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence (KindContext, allGivenEqualities, applicationPrefix, currentKindContext, kindArgumentProofs, proveKindWithRules, rewriteApplicationPrefix, rewriteCarriedKinds, rewriteTyConArguments, rewrittenKindArguments)
import Aihc.Tc.Solve.Decompose (isApplicationSplit, projectNominalEquality)
import Aihc.Tc.Solve.Family (isFamilyHeadedApplication, isTypeFamilyApplication, reduceTypeFamilies, unsaturateFamilyApplication)
import Aihc.Tc.Types
import Control.Monad (MonadPlus, foldM, guard, join, mapAndUnzipM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..), runMaybeT)
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust)

type Equality = (TcType, TcType, Coercion)

-- | The maximum number of nested reduction steps of one wanted, as the
-- default of GHC's @-freduction-depth@.
reductionDepthLimit :: Int
reductionDepthLimit = 200

-- | The rules that rewrite each type to its normal form for the givens.
-- 'Nothing' if the search for them reached its limit.
--
-- The rules are complete when three conditions hold:
--
-- * A left side is a variable or a type family application.
-- * No left side occurs in another left side, or in a right side.
-- * Each side is in normal form for the other rules, with its families
--   reduced.
--
-- The search takes one equality at a time and rewrites its two sides with
-- the rules that it has. Equal constructors give the equalities of their
-- arguments, and of their kinds when these are different. Else the equality
-- becomes a rule, and each older rule that contains the new left side
-- becomes an equality again.
--
-- The left side can occur in the right side, as in @F a ~ [G (F a)]@. The
-- families in the right side are reduced, so this test also finds a cycle
-- that goes through a type instance. A cycle breaker @c@ then replaces the
-- family application around the left side. The rule is @F a ~> [c]@, and @G
-- (F a) ~ c@ is a new equality.
--
-- Two givens can make different constructors equal, as @t ~ Char@ and @t ~
-- Bool@. A given can also need an infinite type, as @a ~ [a]@ (see
-- 'occursInConstructor'). Only such equalities are dropped. No program can
-- run the code below these givens, and a wanted there gets the instance for
-- its normal form like each other wanted.
--
-- Each other equality without a rule is kept. One example has the left side
-- below a type family application in a kind argument. Another example is two
-- applications of which one is ill-kinded (see 'projectApplication'). A kept
-- equality becomes an equality of the search again after each new rule. If
-- it is still there at the end, the solver does not know what it says about
-- its variables. 'blockKept' then replaces them by opaque variables. So a
-- wanted with one of them waits for each more specific instance.
--
-- A meta variable that is not solved can be a left side too. With @a ~ b0@
-- and @b0 ~ Char@, the rules are @a ~> Char@ and @b0 ~> Char@ in each order
-- of the givens. A meta variable can get its type after the search. The
-- zonked equalities are then different, and they are the key of the stored
-- rules. So the solver makes the rules again, and does not use the old ones.
-- With no other given for @b0@, the rule is @a ~> b0@, and the wanted waits
-- for the type of @b0@. 'nameMetas' has the exception.
--
-- The order of the givens and the direction of each given do not select the
-- result. The direction of a rule comes from the two sides, and a tie
-- between two variables ends at their uniques. So two different variables
-- always have an order. A set of rules that agrees with this order, proves
-- all equalities, and has no left side in another rule is the only such set.
-- This reason is exact for equalities of variables and constructors. The
-- search has two states that depend on the steps before: the breakers, and
-- the variables with a kind that the rules rewrite. For these, there are
-- only tests with all orders.
--
-- The search ends, for these reasons:
--
-- * A rewrite with a fixed set of rules ends. No left side occurs in a
--   right side of the set, so a rewrite makes no new place for a rule. The
--   exception is a reduction by a type instance, which can make a new
--   family application. 'normalForm' has a limit for it, because type
--   instances can have no normal form at all.
-- * The direction of a rule comes from a fixed order. A family application
--   is above a variable and a constructor. Of two applications the larger
--   one is above, by size and then by the order of types. A variable is
--   above a constructor. Of two variables, one with a kind that the rules
--   rewrite is above, then the one of the inner level.
-- * An older rule becomes an equality again only if the new rule rewrites
--   one of its sides, or the kind of its result. The new rule makes the
--   side smaller in the order. The kind can only change the direction of
--   the rule. It does so at most once for each rule, because a kind that
--   the rules rewrite stays such a kind.
-- * A kept equality becomes an equality again only after a new rule. The
--   points above limit the number of new rules, so they limit this too.
-- * A breaker replaces a family application that the givens or a type
--   instance have, and the same application always gets the same breaker.
--   A breaker is a variable, and no rule rewrites it to an application.
--
-- This argument does not include type instances that make new applications
-- without an end. For these, and for givens that need very many steps, the
-- number of steps has a limit. The wanted is then stuck.
givenNormalRules :: [Pred] -> TcM (Maybe [Equality])
givenNormalRules givens = do
  equalities <- allGivenEqualities givens
  if null equalities
    then pure (Just [])
    else do
      known <- lookupGivenNormalRules equalities
      case known of
        Just rules -> pure rules
        Nothing -> do
          context <- currentKindContext
          kinds <- concat <$> mapM kindEquality equalities
          rules <- complete context (reductionDepthLimit * (1 + length equalities)) (kinds <> equalities)
          recordGivenNormalRules equalities rules
          pure rules

-- | The equality of the kinds of two equal types, when the kinds are
-- different. The two types must be well-kinded (see 'projectApplication').
kindEquality :: Equality -> TcM [Equality]
kindEquality (left, right, proof) = do
  leftKind <- zonkKind =<< tcTypeKind left
  rightKind <- zonkKind =<< tcTypeKind right
  pure [(leftKind, rightKind, KindCo proof) | not (sameType leftKind rightKind)]

-- | An equality without a rule, and the variables and the applications that
-- it can still give a type.
type Kept = (Equality, [TcType])

complete :: KindContext -> Int -> [Equality] -> TcM (Maybe [Equality])
complete context = go [] []
  where
    go rules kept _ [] = Just <$> (nameMetas context =<< blockKept context rules kept)
    go rules kept fuel ((left, right, proof) : rest)
      | fuel <= 0 = pure Nothing
      | otherwise = do
          normal <- runMaybeT ((,) <$> normalise rules left <*> normalise rules right)
          case normal of
            Nothing -> pure Nothing
            Just ((left', leftProof), (right', rightProof))
              | sameType left' right' -> go rules kept (fuel - 1) rest
              | otherwise -> add rules kept (fuel - 1) rest left' right' (compose (symmetric leftProof) (compose proof rightProof))
    normalise rules ty = lift (unfoldBreakers rules ty) >>= MaybeT . normalForm context rules
    add rules kept fuel rest l r evidence = do
      leftShape <- shape l
      rightShape <- shape r
      parts <- if leftShape == Variable || rightShape == Variable then pure Nothing else projectNominalEquality (sameKind rules) l r evidence
      split <- isApplicationSplit l r
      -- 'projectApplication' gives the kinds for a split.
      kinds <- if split || not (keepsItsKinds rules l && keepsItsKinds rules r) then pure [] else concat <$> mapM kindEquality (fromMaybe [] parts)
      case parts of
        Just equalities
          | leftShape == Constructor || rightShape == Constructor || length equalities > 1 ->
              -- The function part is missing when an application is
              -- ill-kinded.
              let whole = [((l, r, evidence), freeVariables l <> freeVariables r) | split, length equalities < 2]
               in go rules (whole <> kept) fuel (kinds <> equalities <> rest)
        _
          | leftShape == Constructor && rightShape == Constructor ->
              go rules ([((l, r, evidence), freeVariables l <> freeVariables r) | not (differentConstructors l r)] <> kept) fuel rest
          | otherwise -> do
              forwards <- goesForwards rules (leftShape, l) (rightShape, r)
              if forwards then orient rules kept fuel rest l r evidence else orient rules kept fuel rest r l (symmetric evidence)
    -- Whether the kind arguments that an application carries are the ones
    -- that its arguments give, or are equal to them by the rules. If not,
    -- the application is ill-kinded.
    keepsItsKinds rules ty =
      case ty of
        TcTyConApp tyCon kindArguments arguments ->
          and (zipWith (sameKind rules) kindArguments (rewrittenKindArguments context tyCon kindArguments arguments))
        _ -> True
    sameKind rules left right = sameType left right || sameType (rewritten left) (rewritten right)
      where
        rewritten = fst . rewriteWithRules context rules
    shape ty =
      case ty of
        TcTyVar _ -> pure Variable
        TcMetaTv _ -> pure Variable
        -- A family application with extra arguments is an application, as in
        -- GHC. It cannot be a left side. The given @b ~ (Body b) P@ thus
        -- rewrites @b@, and an instance for @body P@ then matches.
        _ -> (\family -> if family then Family else Constructor) <$> isTypeFamilyApplication ty
    -- A family application goes to the other side, and a variable to a
    -- constructor. Of two family applications, the larger one goes to the
    -- smaller one.
    goesForwards _ (Family, l) (Family, r) = pure ((typeSize l, l) >= (typeSize r, r))
    goesForwards _ (Family, _) _ = pure True
    goesForwards _ _ (Family, _) = pure False
    goesForwards rules (Variable, l) (Variable, r) = (>=) <$> variableRank rules l <*> variableRank rules r
    goesForwards _ (leftShape, _) _ = pure (leftShape == Variable)
    -- The order of the variables: a breaker, a rigid variable, a meta
    -- variable that can still get a solution. Of two rigid variables, one
    -- with a kind that the rules rewrite is above. An example is @t ~
    -- 'Request@ and @(m :: Method t) ~ (n :: Method 'Request)@. Only @n@ can
    -- select a type instance for the kind @Method 'Request@. Then the one of the inner
    -- level is above, as in the equality solver.
    variableRank rules ty =
      case ty of
        TcTyVar variable -> do
          kind <- variableKind ty
          let (normal, _) = rewriteWithRules context rules kind
          (\level -> (1 :: Int, not (sameType normal kind), level, tvUnique variable)) <$> readSkolemLevel variable
        TcMetaTv unique -> (\breaker -> (if breaker then 2 else 0, False, 0, unique)) <$> isBreaker unique
        _ -> pure (0, False, 0, Unique 0)
    variableKind ty = zonkKind =<< tcTypeKind ty
    isBreaker unique = isJust . lookup unique <$> getCycleBreakers
    orient rules kept fuel rest from to evidence = do
      fromShape <- shape from
      broken <- runMaybeT (breakCycle from to)
      case broken of
        Nothing -> do
          infinite <- if fromShape == Variable then occursInConstructor from to else pure False
          go rules ([((from, to, evidence), [from]) | not infinite] <> kept) fuel rest
        Just (to', new) -> do
          (old, unchanged) <- partitionM (changedBy from) rules
          -- The new rule can make a rule possible for a kept equality.
          go ((from, to', evidence) : unchanged) [] fuel (new <> old <> map fst kept <> rest)
    -- The kind of a variable can change the direction of its rule.
    changedBy from (source, result, _)
      | containsType from source || containsType from result = pure True
      | TcTyVar _ <- source, TcTyVar _ <- result = containsType from <$> variableKind result
      | otherwise = pure False
    partitionM test = foldr (\item rest' -> (\yes (ins, outs) -> if yes then (item : ins, outs) else (ins, item : outs)) <$> test item <*> rest') (pure ([], []))

-- | Whether two types have different constructors at the head, so that no
-- substitution makes them equal.
differentConstructors :: TcType -> TcType -> Bool
differentConstructors left right =
  case (left, right) of
    (TcTyConApp leftTyCon _ _, TcTyConApp rightTyCon _ _) -> leftTyCon /= rightTyCon
    (TcTyLit leftLiteral, TcTyLit rightLiteral) -> leftLiteral /= rightLiteral
    _ -> isConstructor left && isConstructor right && not (isArrow left && isArrow right)
  where
    isConstructor ty =
      case ty of
        TcTyConApp {} -> True
        TcTyLit {} -> True
        _ -> isArrow ty
    isArrow ty =
      case ty of
        TcArrowTy -> True
        TcFunTy {} -> True
        _ -> False

-- | The rules, and a rule from each type that a kept equality can still
-- change to an opaque variable. The variable is the cycle breaker of the
-- type, so it stands for the type, and the rule holds by reflexivity.
blockKept :: KindContext -> [Equality] -> [Kept] -> TcM [Equality]
blockKept _ rules [] = pure rules
blockKept context rules kept = do
  -- A smaller type can occur in a larger one.
  blocking <- foldM block [] (List.sortOn typeSize (List.nubBy sameType (concatMap snd kept)))
  let opaque = fst . rewriteWithRules context blocking
  pure (blocking <> [(opaque from, opaque to, proof) | (from, to, proof) <- rules])
  where
    block blocking ty = do
      let (ty', _) = rewriteWithRules context blocking ty
      breaker <- cycleBreaker ty' (zonkKind =<< tcTypeKind ty')
      pure ((ty', breaker, Refl ty') : blocking)

-- | Give a meta variable the name of an existential variable. In @f (E x) =
-- case (r :: a :~: b0) of Refl -> o x@ with @E :: a -> E@, the rule is @a ~>
-- b0@. No wanted waits for the type of an existential variable (see
-- 'recordMatchSkolems'), so the wanted @O b0@ must not wait for @b0@. The
-- rule becomes @b0 ~> a@. When a variable of a signature also has a rule to
-- @b0@, the wanted waits, as it does for that variable.
--
-- The new name occurs in no other rule, because it was a left side. The
-- rules stay complete.
nameMetas :: KindContext -> [Equality] -> TcM [Equality]
nameMetas context rules = do
  breakers <- map fst <$> getCycleBreakers
  let metas = List.nub [unique | (TcTyVar _, TcMetaTv unique, _) <- rules, unique `notElem` breakers]
  foldM name rules metas
  where
    name current unique = do
      let meta = TcMetaTv unique
          names = List.sortOn tvUnique [variable | (TcTyVar variable, to, _) <- current, sameType to meta]
      existential <- and <$> mapM (isMatchSkolem . tvUnique) names
      pure $ case names of
        variable : _
          | existential,
            Just proof <- List.lookup variable [(from, evidence) | (TcTyVar from, _, evidence) <- current] ->
              let rule = (meta, TcTyVar variable, symmetric proof)
                  rename (from, to, evidence) =
                    let (from', fromProof) = rewriteWithRules context [rule] from
                        (to', toProof) = rewriteWithRules context [rule] to
                     in (from', to', compose (symmetric fromProof) (compose evidence toProof))
               in rule : [rename other | other@(from, _, _) <- current, not (sameType from (TcTyVar variable))]
        _ -> current

-- | The rigid variables of a type that no binder of the type binds.
freeVariables :: TcType -> [TcType]
freeVariables = go []
  where
    go bound ty =
      case ty of
        TcTyVar variable -> [ty | tvUnique variable `notElem` bound]
        TcTyConApp _ kindArguments arguments -> concatMap (go bound) (kindArguments <> arguments)
        TcFunTy domain range -> go bound domain <> go bound range
        TcAppTy function argument -> go bound function <> go bound argument
        TcForAllTy variable body -> go (tvUnique variable : bound) body
        TcQualTy predicates body -> concatMap (inPredicate bound) predicates <> go bound body
        _ -> []
    inPredicate bound predicate =
      case predicate of
        ClassPred _ arguments -> concatMap (go bound) arguments
        EqPred left right -> go bound left <> go bound right
        IParamPred _ payload -> go bound payload
        IrredPred constraint -> go bound constraint
        QuantifiedPred variables antecedents consequent -> concatMap (inPredicate (map tvUnique variables <> bound)) (consequent : antecedents)

data Shape = Variable | Family | Constructor
  deriving (Eq)

-- | Whether a type is a part of another type, below constructors, type
-- variable applications and binders only. Then no substitution makes the two equal,
-- because the type would be infinite. The types are in normal form, so a
-- type family application on the way has no reduction yet. It can still
-- drop the part, and it gives no answer here. A context also gives none.
occursInConstructor :: TcType -> TcType -> TcM Bool
occursInConstructor part = go
  where
    go ty
      | not (containsType part ty) = pure False
      | sameType part ty = pure True
      | otherwise = do
          family <- isTypeFamilyApplication ty
          spine <- unsaturateFamilyApplication ty
          case spine of
            _ | family -> pure False
            TcTyConApp _ kindArguments arguments -> or <$> mapM go (kindArguments <> arguments)
            TcAppTy function argument -> (||) <$> go function <*> go argument
            TcFunTy domain range -> (||) <$> go domain <*> go range
            TcForAllTy variable body | not (sameType part (TcTyVar variable)) -> go body
            TcQualTy _ body -> go body
            _ -> pure False

-- | Replace each outermost type family application that contains the left
-- side of a new rule by its cycle breaker. The result also has the equality
-- of each such application with its breaker. The breaker stands for the
-- application, so this equality holds by reflexivity.
breakCycle :: TcType -> TcType -> MaybeT TcM (TcType, [Equality])
breakCycle from = go []
  where
    go bound ty
      | not (containsType from ty) = pure (ty, [])
      | otherwise = do
          family <- lift (isTypeFamilyApplication ty)
          spine <- lift (unsaturateFamilyApplication ty)
          case spine of
            _
              | family -> do
                  -- A breaker cannot stand for a type with a bound variable.
                  if any (`elem` typeVariableUniques ty) bound then empty' else pure ()
                  breaker <- lift (cycleBreaker ty (zonkKind =<< tcTypeKind ty))
                  pure (breaker, [(ty, breaker, Refl ty) | not (sameType ty from)])
              | sameType from ty -> empty'
            TcTyConApp tyCon kindArguments arguments
              | any (containsType from) kindArguments -> empty'
              | otherwise -> do
                  (arguments', new) <- unzip <$> mapM (go bound) arguments
                  pure (TcTyConApp tyCon kindArguments arguments', concat new)
            TcAppTy function argument -> both mkAppTy (go bound function) (go bound argument)
            TcFunTy domain range -> both TcFunTy (go bound domain) (go bound range)
            TcForAllTy variable body -> do
              (body', new) <- go (tvUnique variable : bound) body
              pure (TcForAllTy variable body', new)
            _ -> empty'
    empty' = MaybeT (pure Nothing)
    both build left right = do
      (left', leftNew) <- left
      (right', rightNew) <- right
      pure (build left' right', leftNew <> rightNew)

-- | The normal form of a type: no rule rewrites it, and its families are
-- reduced. The proof is reflexivity for a type that is in normal form.
-- 'Nothing' if the rewrite reached its limit, or if it changes a kind
-- argument without a proof. Then the type has no known normal form, and no
-- instance is correct for it.
normalForm :: KindContext -> [Equality] -> TcType -> TcM (Maybe (TcType, Coercion))
normalForm context rules start = go reductionDepthLimit start (Refl start)
  where
    go :: Int -> TcType -> Coercion -> TcM (Maybe (TcType, Coercion))
    go fuel ty proof = do
      found <- runMaybeT (rewriteWith context (joinKinds context rules) rules ty)
      case found of
        Nothing -> pure Nothing
        Just (rewritten, step) -> do
          reduced <- reduceTypeFamilies rewritten
          if sameType reduced ty
            then pure (Just (ty, proof))
            else if fuel <= 0 then pure Nothing else go (fuel - 1) reduced (compose proof step)

-- | The proof that a class constraint is equal to its normal form. The
-- arguments are the class, its arguments, their normal forms and the proofs
-- of these. The normal form of an argument can have a different kind, so the
-- kind arguments of the class need proofs too. With the givens @f a ~ g b@
-- and @g b ~ Maybe Int@, the wanted @C \@(k1 -> Type) f@ becomes @C \@(Type
-- -> Type) Maybe@. The proof of @k1 ~ Type@ needs both givens.
-- The result is 'Nothing' if the rules do not prove the kinds equal.
normalFormProof :: KindContext -> [Equality] -> TyCon -> [TcType] -> [TcType] -> [Coercion] -> TcM (Maybe Coercion)
normalFormProof context rules className arguments normal proofs =
  runMaybeT (TyConAppCo className arguments proofs <$> kindArgumentProofs context (joinKinds context rules) className arguments normal)

-- | The proof that two kinds have the same normal form. No rule needs to
-- have these two kinds as its sides: the givens @k1 ~ Type@ and @k2 ~ Type@
-- prove @k1 ~ k2@. The complete rules have a proof for each rewrite,
-- because they also have the kinds of each given equality (see
-- 'kindEquality').
joinKinds :: KindContext -> [Equality] -> TcType -> TcType -> MaybeT TcM Coercion
joinKinds context rules left right = do
  (left', leftProof) <- MaybeT (normalForm context rules left)
  (right', rightProof) <- MaybeT (normalForm context rules right)
  guard (sameType left' right')
  pure (compose leftProof (symmetric rightProof))

-- | Put the applications back for the cycle breakers that the rules do not
-- use. Such a breaker comes from another set of givens.
unfoldBreakers :: [Equality] -> TcType -> TcM TcType
unfoldBreakers rules ty = do
  breakers <- getCycleBreakers
  let foreignBreakers = [(TcMetaTv unique, application) | (unique, application) <- breakers, not (any (uses (TcMetaTv unique)) rules)]
      uses breaker (from, to, _) = containsType breaker from || containsType breaker to
      -- An application contains only breakers that are older than its own.
      unfold = List.foldl' (\current (breaker, application) -> replaceType breaker application current) ty foreignBreakers
  pure unfold

replaceType :: TcType -> TcType -> TcType -> TcType
replaceType from to = go
  where
    go ty
      | not (containsType from ty) = ty
      | sameType from ty = to
      | otherwise =
          case ty of
            TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon (map go kindArguments) (map go arguments)
            TcAppTy function argument -> mkAppTy (go function) (go argument)
            TcFunTy domain range -> TcFunTy (go domain) (go range)
            TcForAllTy variable body -> TcForAllTy variable (go body)
            _ -> ty

compose :: Coercion -> Coercion -> Coercion
compose (Refl _) proof = proof
compose proof (Refl _) = proof
compose first second = Trans first second

symmetric :: Coercion -> Coercion
symmetric proof =
  case proof of
    Refl {} -> proof
    Sym inner -> inner
    _ -> Sym proof

-- | Rewrite every occurrence of a rule's left side, outermost first, and
-- prove the result equal to the original by congruence. Types under a
-- binder stay as they are. A type also stays as it is if the rewrite
-- changes a kind argument and one rule does not prove the change.
rewriteWithRules :: KindContext -> [Equality] -> TcType -> (TcType, Coercion)
rewriteWithRules context rules ty = fromMaybe (ty, Refl ty) (rewriteWith context (proveKindWithRules context rules) rules ty)

-- | Rewrite as 'rewriteWithRules' does. The caller gives the prover of two
-- kinds, for a rewrite that changes the kind of an argument.
rewriteWith :: (MonadPlus f) => KindContext -> (TcType -> TcType -> f Coercion) -> [Equality] -> TcType -> f (TcType, Coercion)
rewriteWith context proveKind rules = go
  where
    go ty =
      case [(to, proof) | (from, to, proof) <- rules, sameType from ty] of
        (to, proof) : _ -> pure (to, proof)
        [] ->
          case ty of
            TcTyConApp tyCon kindArguments arguments
              | Just (to, proof, extra) <- rewriteApplicationPrefix rules tyCon kindArguments arguments -> do
                  (extra', extraProofs) <- mapAndUnzipM go extra
                  pure (List.foldl' mkAppTy to extra', List.foldl' AppCo proof extraProofs)
            TcTyConApp tyCon kindArguments arguments -> do
              (arguments', proofs) <- mapAndUnzipM go arguments
              rewritten <-
                if and (zipWith sameType arguments' arguments)
                  then unchanged
                  else rewriteTyConArguments context proveKind tyCon kindArguments arguments arguments' proofs
              rewriteCarriedKinds go rewritten
            TcAppTy function argument -> do
              (function', functionProof) <- go function
              (argument', argumentProof) <- go argument
              if sameType function' function && sameType argument' argument
                then unchanged
                else pure (mkAppTy function' argument', AppCo functionProof argumentProof)
            TcFunTy domain range -> do
              (domain', domainProof) <- go domain
              (range', rangeProof) <- go range
              if sameType domain' domain && sameType range' range
                then unchanged
                else pure (TcFunTy domain' range', FunCo domainProof rangeProof)
            TcForAllTy variable body -> do
              (body', proof) <- go body
              if sameType body' body
                then unchanged
                else pure (TcForAllTy variable body', ForAllCo variable proof)
            TcQualTy predicates body -> do
              rewritten <- traverse (rewritePredicateWith context proveKind rules) predicates
              (body', bodyProof) <- go body
              case sequence rewritten of
                Just changes
                  | (predicates', proofs) <- unzip changes,
                    not (predicates' == predicates && sameType body' body) ->
                      pure (TcQualTy predicates' body', foldr FunCo bodyProof proofs)
                _ -> unchanged
            _ -> unchanged
      where
        unchanged = pure (ty, Refl ty)

-- | Rewrite a predicate as 'rewriteWithRules' does, and prove its evidence
-- type equal to the original one. The evidence type of a quantified
-- predicate is a polymorphic function from its antecedents. The evidence
-- type of an implicit parameter is its payload. An equality gives nothing,
-- so a quantified predicate with an equality in it gives nothing.
--
-- The prover fails if it does not prove two kind arguments of the class
-- equal. Then the whole rewrite fails, because the evidence is ill-kinded
-- without the proof.
rewritePredicateWith :: (MonadPlus f) => KindContext -> (TcType -> TcType -> f Coercion) -> [Equality] -> Pred -> f (Maybe (Pred, Coercion))
rewritePredicateWith context proveKind rules predicate =
  case predicate of
    ClassPred constructor arguments -> do
      (arguments', proofs) <- mapAndUnzipM rewriteType arguments
      kindProofs <- kindArgumentProofs context proveKind constructor arguments arguments'
      pure (Just (ClassPred constructor arguments', TyConAppCo constructor arguments proofs kindProofs))
    IrredPred constraint -> do
      (constraint', proof) <- rewriteType constraint
      pure (Just (IrredPred constraint', proof))
    QuantifiedPred variables antecedents consequent -> do
      antecedentRewrites <- traverse (rewritePredicateWith context proveKind rules) antecedents
      consequentRewrite <- rewritePredicateWith context proveKind rules consequent
      pure $ do
        (antecedents', antecedentProofs) <- unzip <$> sequence antecedentRewrites
        (consequent', consequentProof) <- consequentRewrite
        Just (QuantifiedPred variables antecedents' consequent', foldr ForAllCo (foldr FunCo consequentProof antecedentProofs) variables)
    IParamPred name payload -> do
      (payload', proof) <- rewriteType payload
      pure (Just (IParamPred name payload', proof))
    EqPred {} -> pure Nothing
  where
    rewriteType = rewriteWith context proveKind rules

-- | Rewrite a predicate with rules that are not complete, as the ones from
-- a stuck wanted. 'Nothing' if the predicate has no rewrite with a proof.
rewritePredicateWithRules :: KindContext -> [Equality] -> Pred -> Maybe (Pred, Coercion)
rewritePredicateWithRules context rules = join . rewritePredicateWith context (proveKindWithRules context rules) rules

-- | Rewrite a given with the complete rules of the given equalities. The
-- rewrite fails if it changes a kind argument without a proof. The inner
-- 'Nothing' is for a predicate that has no rewrite.
rewriteGiven :: KindContext -> [Equality] -> Pred -> MaybeT TcM (Maybe (Pred, Coercion))
rewriteGiven context rules = rewritePredicateWith context (joinKinds context rules) rules

-- | Whether a type occurs in another type. A family application with more
-- arguments than its family takes contains the saturated application.
containsType :: TcType -> TcType -> Bool
containsType from ty =
  sameType from ty
    || case ty of
      TcKindedTyCon tyCon kindArguments -> tyConKeepsKindArguments tyCon && any (containsType from) kindArguments
      TcTyConApp tyCon kindArguments arguments -> isJust (applicationPrefix from tyCon kindArguments arguments) || any (containsType from) kindArguments || any (containsType from) arguments
      TcAppTy function argument -> containsType from function || containsType from argument
      TcFunTy domain range -> containsType from domain || containsType from range
      TcForAllTy _ body -> containsType from body
      TcQualTy predicates body -> any inPredicate predicates || containsType from body
      _ -> False
  where
    inPredicate predicate =
      case predicate of
        ClassPred _ arguments -> any (containsType from) arguments
        EqPred left right -> containsType from left || containsType from right
        IParamPred _ payload -> containsType from payload
        IrredPred constraint -> containsType from constraint
        QuantifiedPred _ antecedents consequent -> any inPredicate (consequent : antecedents)

-- | The type family applications in a type that are not in another one.
familyApplications :: TcType -> TcM [TcType]
familyApplications ty = do
  family <- isFamilyHeadedApplication ty
  if family
    then pure [ty]
    else
      concat <$> case ty of
        TcTyConApp _ _ arguments -> mapM familyApplications arguments
        TcAppTy function argument -> mapM familyApplications [function, argument]
        TcFunTy domain range -> mapM familyApplications [domain, range]
        _ -> pure []

-- | The number of constructors, variables, and applications of a type.
typeSize :: TcType -> Int
typeSize ty =
  case ty of
    TcTyConApp _ _ arguments -> 1 + sum (map typeSize arguments)
    TcAppTy function argument -> 1 + typeSize function + typeSize argument
    TcFunTy domain range -> 1 + typeSize domain + typeSize range
    TcForAllTy _ body -> 1 + typeSize body
    TcQualTy _ body -> 1 + typeSize body
    _ -> 1
