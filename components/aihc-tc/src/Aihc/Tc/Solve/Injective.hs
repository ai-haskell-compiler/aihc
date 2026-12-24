{-# LANGUAGE OverloadedStrings #-}

-- | Improvement from type family injectivity.
--
-- An injectivity annotation @type family F a b = r | r -> a@ promises that
-- the result of the family determines the argument @a@. A wanted equality
-- whose one side is a saturated application of such a family may therefore
-- determine that argument, which solves meta variables that the equality
-- itself cannot solve: a family application is opaque, so the solver never
-- decomposes it.
--
-- Two rules produce the improvement:
--
--   * two applications of the same family are equal only if they agree on
--     the injective arguments, so @F t1 t2 ~ F s1 s2@ equates @t1@ and
--     @s1@;
--   * an equation @F p1 p2 = rhs@ is the only way the family can reach
--     @rhs@, so @F t1 t2 ~ rhs@ equates @t1@ with the pattern @p1@ under
--     the substitution that matches @rhs@.
--
-- Addition and subtraction on naturals have no annotation, but each is
-- injective in each argument when the other argument is fixed. Thus
-- @n + t0 ~ n + m@ and @n - t0 ~ n - m@ equate @t0@ and @m@, as in GHC.
--
-- Like functional dependency improvement this produces equalities, never
-- evidence: the equality constraint itself is still solved afterwards, by
-- reduction or by a given.
--
-- The annotation is taken on trust. GHC checks that the equations of a
-- family really are injective in the arguments the annotation names; aihc
-- does not, so a wrong annotation makes the solver derive a wrong equality
-- rather than report the annotation.
module Aihc.Tc.Solve.Injective
  ( improveInjectivity,
  )
where

import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..))
import Aihc.Tc.FunDep (atPositions)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad (TcM, freshMetaTvOfKind, freshSkolemTv, getWiring, injectivityFuelUsed, lookupTyConByIdentity, useInjectivityFuel)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Solve.Family (builtinArgumentView, familyEquations, isTypeFamilyApplication, reduceTypeFamilies, unsaturateFamilyApplication, wiredBuiltinFamily)
import Aihc.Tc.Tidy (typeMetas)
import Aihc.Tc.TypeLitFamily (BuiltinFamily (..))
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Control.Monad (foldM, forM_, unless, void, zipWithM_)
import Data.List (nubBy, partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Tuple (swap)

-- | Improve the wanted predicates from the injectivity annotations of the
-- families they mention, reading them in the light of the givens.
--
-- The result says whether improvement solved a meta variable, which means
-- the wanteds are worth another attempt.
improveInjectivity :: [Pred] -> [Pred] -> TcM Bool
improveInjectivity givens wanteds = do
  before <- mapM zonkPred wanteds
  equalities <- givenEqualities givens
  forM_ wanteds (improveConstraint equalities)
  after <- mapM zonkPred wanteds
  pure (before /= after)

-- | The equalities that the givens state, in both orientations, zonked and
-- reduced so that they can be compared with the sides of a wanted.
givenEqualities :: [Pred] -> TcM [(TcType, TcType)]
givenEqualities givens = do
  stated <- concat <$> mapM equality givens
  -- A given that gives a rigid variable its type rewrites the other
  -- givens, and an equality between two applications of one constructor
  -- gives the equalities of its arguments. With @as ~ a ': rest@ from
  -- one GADT match and @ConnsOf as ~ x ': xs@ from another, the givens
  -- also state @Conn a ~ x@.
  let rewrite = applySubst (Map.fromList [(tvUnique variable, ty) | (TcTyVar variable, ty) <- stated <> map swap stated, not (typeMentionsTyVar variable ty)])
  rewritten <- mapM (\(left, right) -> (,) <$> normalize (rewrite left) <*> normalize (rewrite right)) stated
  parts <- concat <$> mapM components rewritten
  let derived = [pair | pair <- rewritten <> parts, not (any (samePair pair) stated)]
  pure (concatMap orientations (stated <> derived))
  where
    equality predicate = case predicate of
      EqPred rawLeft rawRight -> do
        left <- normalize rawLeft
        right <- normalize rawRight
        pure [(left, right)]
      _ -> pure []
    orientations (left, right) = [(left, right), (right, left)]
    samePair (left, right) (left', right') = sameType left left' && sameType right right'
    components (left, right) = do
      children <- decomposeNominalEquality left right
      case children of
        Just pairs -> do
          normalized <- mapM (\(childLeft, childRight) -> (,) <$> normalize childLeft <*> normalize childRight) pairs
          (normalized <>) . concat <$> mapM components normalized
        Nothing -> pure []

normalize :: TcType -> TcM TcType
normalize ty = zonkType ty >>= reduceTypeFamilies >>= unsaturateFamilyApplication

-- | Improve one wanted. Only an equality names two types that injectivity
-- can relate.
improveConstraint :: [(TcType, TcType)] -> Pred -> TcM ()
improveConstraint equalities predicate =
  case predicate of
    EqPred left right -> improveTypes equalities left right
    _ -> pure ()

-- | Improve an equality between two types, and between the corresponding
-- parts of their outer structure: a family application is usually a field
-- of the type the wanted names rather than the whole of it.
--
-- A given that equates one side with something else offers a second
-- reading of that side, and a family application can appear in either
-- reading.
improveTypes :: [(TcType, TcType)] -> TcType -> TcType -> TcM ()
improveTypes equalities rawLeft rawRight = do
  left <- normalize rawLeft
  right <- normalize rawRight
  sequence_
    [ improvePair leftReading rightReading
    | leftReading <- readings left,
      rightReading <- readings right
    ]
  children <- decomposeNominalEquality left right
  forM_ (concat children) (uncurry (improveTypes equalities))
  where
    -- The givens can equate a side with a family application through a
    -- chain: with @sorted ~ S hs@ and @F sp ~ sorted@, the type @S hs@
    -- also reads as @F sp@.
    readings ty = reachable [ty] [ty]
    reachable seen [] = reverse seen
    reachable seen (current : pending) =
      let next = nubBy sameType [other | (one, other) <- equalities, sameType one current, not (any (sameType other) seen)]
       in reachable (reverse next <> seen) (pending <> next)

-- | A saturated application of a type family that declares an injectivity
-- annotation: its constructor, the argument positions the result
-- determines, and its arguments.
data InjectiveApplication = InjectiveApplication !TyCon ![Int] ![TcType]

injectiveApplication :: TcType -> TcM (Maybe InjectiveApplication)
injectiveApplication ty =
  case ty of
    TcTyCon tyCon arguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      pure $ case maybeInfo of
        Just info
          | tciFlavor info == TypeFamilyTyCon,
            length arguments == tciArity info,
            Just positions <- tciInjectivity info,
            not (null positions) ->
              Just (InjectiveApplication tyCon positions arguments)
        _ -> Nothing
    _ -> pure Nothing

improvePair :: TcType -> TcType -> TcM ()
improvePair left right = do
  cancelled <- improveCancellation left right
  unless cancelled (improveInjectivePair left right)

-- | Improve two sides with the rules of a built-in family. Two
-- applications of the same family use its rule for equal applications, as
-- @a + b ~ a + c@ gives @b ~ c@. An application that equals a literal uses
-- its rule for a literal result, as @m + 1 ~ 2@ gives @m ~ 1@. The result
-- says whether a rule of a built-in family applied.
improveCancellation :: TcType -> TcType -> TcM Bool
improveCancellation left right = do
  wiring <- getWiring
  let rules = wiredBuiltinFamily wiring
      improvement =
        case (left, right) of
          (TcTyCon leftTyCon leftArguments, TcTyCon rightTyCon rightArguments)
            | leftTyCon == rightTyCon,
              Just family <- rules leftTyCon ->
                builtinInteractInert family builtinArgumentView leftArguments rightArguments
          (TcTyLit result, TcTyCon tyCon arguments)
            | Just family <- rules tyCon -> builtinInteractTop family builtinArgumentView arguments result
          (TcTyCon tyCon arguments, TcTyLit result)
            | Just family <- rules tyCon -> builtinInteractTop family builtinArgumentView arguments result
          _ -> Nothing
  case improvement of
    Just equalities -> do
      improveEqualities (map fst equalities) (map snd equalities)
      pure True
    Nothing -> pure False

improveInjectivePair :: TcType -> TcType -> TcM ()
improveInjectivePair left right = do
  leftFamily <- injectiveApplication left
  rightFamily <- injectiveApplication right
  case (leftFamily, rightFamily) of
    (Just (InjectiveApplication leftTyCon positions leftArguments), Just (InjectiveApplication rightTyCon _ rightArguments))
      | leftTyCon == rightTyCon ->
          improveEqualities (atPositions positions leftArguments) (atPositions positions rightArguments)
    (Just family, Nothing) -> improveFromEquations family right
    (Nothing, Just family) -> improveFromEquations family left
    _ -> pure ()

-- | Improve a family application against a type that is not one.
--
-- Only an equation whose right-hand side matches the type can have
-- produced it, so its left-hand side names the arguments. A type that more
-- than one equation can produce says nothing. The annotation would not
-- permit it, but nothing here has checked that.
--
-- A family application inside the right-hand side can reduce to each type.
-- In @X (G p) a = Loc (An a) a@, the target @Loc Bool T@ has @Bool@ in the
-- position of @An a@. Thus a new variable stands for the application in the
-- match, as in GHC.
--
-- The match can leave a variable of the determined patterns open. In
-- @Demote (Maybe a) = Maybe (Demote a)@, the target @Maybe Bool@ gives no
-- type for @a@, but the argument must be @Maybe a@ for some @a@. An equation
-- that the match completes comes first. If there is none, the open variables
-- get new meta variables, as in GHC (see 'closeDetermined').
improveFromEquations :: InjectiveApplication -> TcType -> TcM ()
improveFromEquations (InjectiveApplication tyCon positions arguments) target = do
  targetIsFamily <- isTypeFamilyApplication target
  unless (targetIsFamily || isMetaTv target) $ do
    equations <- familyEquations tyCon >>= mapM openInnerFamilies
    let candidates = concatMap (determinedByEquation positions target) equations
    case partition (null . determinedOpen) candidates of
      ([complete], _) -> improve (determinedTypes complete)
      ([], [open]) -> improveOpen open
      _ -> pure ()
  where
    determinedArguments = atPositions positions arguments
    argumentMetas = concatMap typeMetas determinedArguments
    -- The new variables can make the same equality again without an end.
    -- The fuel stops this. If the target has no meta variable, each step
    -- goes to a smaller part of it, thus the steps end without fuel.
    improveOpen open = do
      (determined, fresh) <- closeDetermined determinedArguments open
      if null fresh || null (typeMetas target)
        then improve determined
        else do
          noFuel <- injectivityFuelUsed argumentMetas
          unless noFuel $ do
            before <- mapM zonkType (target : determinedArguments)
            improve determined
            after <- mapM zonkType (target : determinedArguments)
            -- A meta variable of an enclosing scope can be untouchable
            -- here. The improvement then changes nothing, and it must not
            -- use the fuel of a later improvement in that scope.
            unless (before == after) (useInjectivityFuel argumentMetas fresh)
    improve determined = improveEqualities determined determinedArguments

-- | The arguments that an equation determines, and the variables of the
-- equation in them that the match did not fix.
data Determined = Determined
  { determinedTypes :: ![TcType],
    determinedOpen :: ![TyVarId]
  }

-- | Give a type to each open variable of the determined arguments. If an
-- argument already has the form of its pattern, the variable stands for the
-- part of the argument in that position. Thus a second improvement of the
-- same equality changes nothing. Each other variable gets a new meta
-- variable. The result also has the new meta variables.
closeDetermined :: [TcType] -> Determined -> TcM ([TcType], [Unique])
closeDetermined arguments (Determined patterns open) = do
  substitution <- foldM close present absent
  pure (map (applySubst substitution) patterns, [unique | variable <- absent, Just (TcMetaTv unique) <- [Map.lookup (tvUnique variable) substitution]])
  where
    matched = fromMaybe Map.empty (matchTypes patterns arguments)
    present = Map.restrictKeys matched (Set.fromList (map tvUnique open))
    absent = [variable | variable <- open, not (Map.member (tvUnique variable) present)]
    close substitution variable = do
      meta <- freshMetaTvOfKind (applySubst substitution (tvKind variable))
      pure (Map.insert (tvUnique variable) meta substitution)

-- | Put a new variable in the position of each family application inside
-- the right-hand side of an equation.
openInnerFamilies :: TypeFamilyInstanceInfo -> TcM TypeFamilyInstanceInfo
openInnerFamilies equation = do
  right <- openParts (tfiiRight equation)
  pure equation {tfiiRight = right}
  where
    open ty = do
      family <- isTypeFamilyApplication ty
      if family then TcTyVar <$> freshSkolemTv "r" else openParts ty
    openParts ty =
      case ty of
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon kindArguments <$> mapM open arguments
        TcFunTy argument result -> TcFunTy <$> open argument <*> open result
        TcAppTy function argument -> TcAppTy <$> open function <*> open argument
        _ -> pure ty

isMetaTv :: TcType -> Bool
isMetaTv ty = case ty of
  TcMetaTv _ -> True
  _ -> False

-- | The arguments that one equation determines for a target type, when it
-- produces that type at all.
determinedByEquation :: [Int] -> TcType -> TypeFamilyInstanceInfo -> [Determined]
determinedByEquation positions target equation =
  case (tfiiLeft equation, matchTypes [tfiiRight equation] [target]) of
    (TcTyCon _ patterns, Just substitution)
      | length patterns > maximum positions,
        determined <- map (applySubst substitution) (atPositions positions patterns) ->
          [Determined determined [setTyVarKind (applySubst substitution (tvKind tyVar)) tyVar | tyVar <- tfiiTyVars equation, any (typeMentionsTyVar tyVar) determined]]
    _ -> []

-- | Equate the determined arguments. Improvement carries no evidence, so
-- the equality is solved by unification alone. Arguments that do not unify
-- are left to the constraint itself to report as unsolved.
--
-- A determined argument can itself be an application of a family that
-- cancels. Then the two arguments get the same improvement: @(t0 + k) + 1
-- ~ (n + k) + 1@ gives @t0 + k ~ n + k@, and that gives @t0 ~ n@.
--
-- A determined argument can also contain an application of an injective
-- family. Unification does not go into it, thus it gets this improvement
-- too: @X p [X t0 a] ~ X p [X p a]@ gives @[X t0 a] ~ [X p a]@, and that
-- gives @t0 ~ p@ if @X@ determines its first argument.
improveEqualities :: [TcType] -> [TcType] -> TcM ()
improveEqualities left right
  | length left /= length right = pure ()
  | otherwise = zipWithM_ improveOne left right
  where
    improveOne rawLeft rawRight = do
      leftType <- normalize rawLeft
      rightType <- normalize rawRight
      unless (sameType leftType rightType) $ do
        cancelled <- improveCancellation leftType rightType
        unless cancelled $ do
          void (unifyTypes leftType rightType)
          leftUnified <- normalize leftType
          rightUnified <- normalize rightType
          unless (sameType leftUnified rightUnified) (improveTypes [] leftUnified rightUnified)
