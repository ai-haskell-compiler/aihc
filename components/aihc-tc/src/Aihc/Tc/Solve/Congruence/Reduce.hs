-- | The reduction of type families in types that given equalities rewrite.
module Aihc.Tc.Solve.Congruence.Reduce
  ( reduceRewritten,
    reductionStages,
    expansionRounds,
    rewriteDepth,
  )
where

import Aihc.Tc.Condition (allM)
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (typeVariableUniques)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence.Kind (KindContext (..), currentKindContext, keepKindArguments, proveKindWithRules, rewriteCarriedKinds, rewriteTyConArguments)
import Aihc.Tc.Solve.Congruence.Type
  ( chainedTypeSize,
    familyArgumentTypes,
    familyHead,
    mentionsFamily,
    occursApplied,
    requiredVariables,
    rewriteApplicationPrefix,
    typeLargerThan,
  )
import Aihc.Tc.Solve.Family (comparesArguments, isTypeFamilyTyCon, reduceTypeFamilies)
import Aihc.Tc.Types
import Control.Monad (filterM, foldM, unless, (>=>))
import Data.Functor.Identity (Identity (..))
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as Set

-- | A given can expose a family equation inside a larger type.
--
-- One rewrite can leave the type stuck, and a second rewrite then lets it
-- reduce. With the givens @s ~ 'R r@ and @'R (x ': r) ~ E x ('R r)@, the
-- type @Map f (E x s)@ rewrites to @Map f (E x ('R r))@, which is stuck.
-- The second given rewrites it to @Map f ('R (x ': r))@, which reduces.
-- Thus a stuck rewrite is rewritten again, up to 'rewriteDepth' rewrites.
-- The proof composes the proofs of the rewrites in turn.
--
-- The search is exponential in the number of equalities. The givens @a ~
-- a2, ..., a ~ a9@ of a tuple instance in @lens@ make it too slow. Thus
-- the function does the search only when a rewrite can find a new
-- reduction:
--
-- * A rewrite puts only the sides of the equalities into the type. If
--   the type and the sides mention no type family, no rewrite can reduce.
--
-- * A rewrite that changes no argument of a family application, and that
--   puts no family into the type, leaves each family application as it
--   is. The rewrite then reduces to the same rewrite of the reduced type.
--   Congruence proves these types equal from the given. Thus the search
--   uses only the other rewrites. One rewrite of any rule still links the
--   type to a reduced form.
--
-- The result is a function for each type. The rules that the search uses
-- are the same for each type, and their selection reduces each side of
-- the equalities. Thus the caller prepares the rules once for all the
-- types: a large stuck given, as @s ~ Eval (IncAt 0 st)@ of @harpie@,
-- otherwise reduces again for each subterm of the givens.
--
-- The second list has the rules from a variable to the variable that
-- stands for it. Only the step that applies all the variable rules at one
-- time uses them. In the search, each such rule would multiply the types.
reduceRewritten :: [(TcType, TcType, Coercion)] -> [(TcType, TcType, Coercion)] -> TcM (TcType -> TcM [(TcType, TcType, Coercion)])
reduceRewritten equalities representatives = do
  stages <- reductionStages equalities representatives
  pure (stages >=> fmap concat . sequence)

-- | The stages of the search of 'reduceRewritten', from the least to the
-- largest cost. Each stage gives its own reductions. A caller that needs only
-- one good reduction can stop after the stage that finds it.
reductionStages :: [(TcType, TcType, Coercion)] -> [(TcType, TcType, Coercion)] -> TcM (TcType -> TcM [TcM [(TcType, TcType, Coercion)]])
reductionStages equalities representatives = do
  context <- currentKindContext
  reduceRewrittenWith context equalities representatives

reduceRewrittenWith :: KindContext -> [(TcType, TcType, Coercion)] -> [(TcType, TcType, Coercion)] -> TcM (TcType -> TcM [TcM [(TcType, TcType, Coercion)]])
reduceRewrittenWith context equalities representatives = do
  family <- isTypeFamilyTyCon
  searchRules <- map prepared <$> selectedRules family (filter (towardReduction family) rules)
  -- These values depend only on the rules. All the types share them.
  let sidesMentionFamily = any (mentionsFamily family) sides
      reduceVariables = variableReduction family
  stuckRules <- if null sides then pure False else onlyStuckFamilies context sides
  pure $ \ty -> do
    useless <-
      if not (sidesMentionFamily || mentionsFamily family ty)
        then pure True
        else if stuckRules then staysStuck ty else pure False
    let mentionedByType = typesMentionedUniques [ty]
    pure $
      if useless
        then []
        else
          [ firstReduction ty [rule | rule <- preparedRules, canOccur (ruleVariables rule) mentionedByType],
            reduceVariables ty,
            go ty (relevantRules family searchRules) rewriteDepth Set.empty (Set.singleton (KindedShape ty)) [(ty, Nothing)]
          ]
  where
    -- A family application can reduce only after many givens rewrite its
    -- variables. A GADT match on @LowerTriangular@ of @lapack@ gives
    -- @pack ~ Packed@, @lower ~ Filled@, @upper ~ Empty@, @meas ~ Shape@,
    -- @vert ~ Small@ and @horiz ~ Small@. Only then does the family
    -- application @Plain pack diag lower upper meas vert horiz height
    -- width@ of a given reduce. The search does one rewrite in each step,
    -- and 'rewriteDepth' is too small for that chain. Thus all the rules
    -- that rewrite a rigid variable to a type without a variable or a
    -- family at its head apply in one step. Such a rewrite does not make a
    -- cycle, and the cost is one more step.
    --
    -- A rewrite can put in a variable that a different rule rewrites. In
    -- @matrixMatrix@ of @lapack@, @lowerC ~ Bands sub@ and @sub ~ Succ
    -- offDiag@ give @Bands (Succ offDiag)@, which a family equation
    -- matches. Thus the rules apply again until the type does not change.
    -- A rule to a type that mentions its variable does not apply, and the
    -- number of passes has a limit, thus the rewrites stop.
    variableReduction family =
      let variableRules =
            [ rule
            | rule@(TcTyVar tyVar, to, _) <- rules,
              not (isVariable to),
              not (familyHead family to),
              tvUnique tyVar `notElem` typeVariableUniques to
            ]
              <> representatives
          kindRewrites = Map.fromListWith (\_ first -> first) [(tvUnique tyVar, to) | (TcTyVar tyVar, to, _) <- variableRules]
          -- The state has the variables of the type for 'canOccur'.
          step state@(current, mentioned, proof) rule
            | not (canOccur (ruleVariables rule) mentioned) = state
            | otherwise = case rewrite rule current of
                Nothing -> state
                Just (rewritten, stepProof) -> (rewritten, typesMentionedUniques [rewritten], Just (maybe stepProof (`Trans` stepProof) proof))
          steps applied (current, proof) =
            let (rewritten, _, proof') = List.foldl' step (current, typesMentionedUniques [current], proof) applied
             in (rewritten, proof')
          preparedVariableRules = map prepared variableRules
          passes count state
            | count <= (0 :: Int) = state
            | otherwise =
                let next = steps preparedVariableRules state
                 in if sameType (fst next) (fst state) then next else passes (count - 1) next
          normalize current = passes (length variableRules) (current, Nothing)
          -- A given can also give a type to a family application, as
          -- @DeleteIndex as1 bs1 x y del i ~ 'GotDeleted@ of a match on
          -- the result of a recursive call. The given names its own
          -- variables, thus the variable rules rewrite its two sides too.
          -- A given to a type with a family application does not apply. A
          -- chain of such givens can double the type at each rule.
          familyRules =
            [ prepared (from', to', maybe id (Trans . Sym) fromProof (maybe proof (Trans proof) toProof))
            | (from, to, proof) <- rules,
              familyHead family from,
              not (isVariable to),
              let (from', fromProof) = normalize from
                  (to', toProof) = normalize to,
              not (mentionsFamily family to')
            ]
          -- A reduced type can hold a family application that a given
          -- rewrites. Thus the rules apply again after each reduction.
          reductions ty count state
            | count <= (0 :: Int) = pure []
            | otherwise =
                case steps familyRules (passes (length variableRules) state) of
                  (_, Nothing) -> pure []
                  (rewritten, Just proof) -> do
                    reduced <- withFamilyKindRewrites kindRewrites (reduceTypeFamilies rewritten)
                    if sameType reduced rewritten
                      then pure []
                      else ((ty, reduced, proof) :) <$> reductions ty (count - 1) (reduced, Just proof)
       in \ty -> reductions ty rewriteDepth (ty, Nothing)
    sides = concat [[a, b] | (a, b, _) <- equalities]
    -- The search uses each equality in the two directions, but some
    -- directions cannot help a reduction:
    --
    -- * A rule from a variable to a type that mentions the variable, as
    --   @lowerA ~ MultipliedBands lowerA (Bands Zero)@ in @matrixMatrix@
    --   of @lapack@, only makes the type larger. A reduction needs a
    --   different rule for the variable in all cases.
    --
    -- * A rule from a type without a family to a variable or to a family
    --   application, as @Bands Zero ~ lowerA@ or @Filled ~
    --   MultipliedBands lowerA Filled@, removes the constructor that a
    --   family equation can match. The rule in the other direction gives
    --   the same type with the constructor. A family equation that
    --   matches the variable also matches the constructor, and no family
    --   equation matches a family application.
    --
    -- * A rule from a variable to a family application, as @lowerC ~
    --   MultipliedBands lowerA Filled@, when a different rule gives the
    --   variable a type without a family, as @lowerC ~ Filled@. The family
    --   application is equal to that type. Thus the rule with the type
    --   without a family is sufficient.
    --
    -- Each such rule multiplies the types of each step of the search.
    towardReduction family = \(from, to, _) -> case (from, to) of
      (TcTyVar tyVar, _)
        | tvUnique tyVar `elem` typeVariableUniques to -> False
        | familyHead family to -> not (Set.member (tvUnique tyVar) plainVariables)
        | otherwise -> True
      _
        | mentionsFamily family from -> True
        | otherwise -> not (isVariable to || familyHead family to)
      where
        -- The variables that a rule rewrites to a type without a family.
        plainVariables =
          Set.fromList
            [ tvUnique tyVar
            | (TcTyVar tyVar, other, _) <- rules,
              not (isVariable other),
              not (mentionsFamily family other),
              tvUnique tyVar `notElem` typeVariableUniques other
            ]
    -- The rules that 'notIntoStuckFamily' keeps. A result with a kind
    -- conflict depends on 'withExactFamilyKinds', thus the table does not
    -- get it.
    selectedRules family candidates
      | any typeMentionsMeta sides = filterM (notIntoStuckFamily family) candidates
      | otherwise = do
          known <- lookupSearchRules sides
          selected <- case known of
            Just selected -> pure selected
            Nothing -> do
              (selected, conflict) <- observingKindConflict (traverse (notIntoStuckFamily family) candidates)
              unless conflict (recordSearchRules sides selected)
              pure selected
          pure [rule | (rule, True) <- zip candidates selected]
    -- A rule from a side without a family to a stuck family application
    -- cannot help a reduction. A family equation does not match a family
    -- application, and the rule in the other direction makes the two sides
    -- the same. The search does not use such a rule. The givens @i ~ Index
    -- (m a)@ and @a ~ IxValue (m a)@ of @lu@ in @linear@ give such rules.
    --
    -- Only a side whose head stays a family application is stuck in this
    -- way. A side can reduce to a constructor application that holds a
    -- stuck family application. A family equation can match that
    -- constructor. The given @s ~ Eval (IncAt 0 st)@ of @harpie@ reduces
    -- to @(... ': Drop_ 1 ...)@, and @DeleteDims '[0] s@ reduces only
    -- after this rule rewrites @s@.
    --
    -- A side can also be stuck only on variables that other rules
    -- rewrite. The given @ls ~ Eval (GetLastPositions ds s)@ of
    -- @harpie@ is stuck, but it reduces when the givens @ds ~ '[0]@ and
    -- @s ~ ...@ rewrite its arguments. A chain of such rewrites can
    -- prove an equality, thus the search keeps such a rule too.
    --
    -- A rewrite can put in a variable that a different rule rewrites. The
    -- given @st ~ Eval (SetDims ds ls s)@ of @harpie@ reduces only after
    -- @ls@ becomes @Eval (GetLastPositions ds s)@ and then @ds@ becomes
    -- @'[0]@. One pass in the order of the rules does not rewrite the
    -- second @ds@ when the rule of @ds@ comes first. Thus the rules apply
    -- again, up to 'rewriteDepth' passes, as in the search.
    --
    -- The passes stop at a large type. A cycle of givens, as @s ~ Eval
    -- (IncAt 0 st)@ and @st ~ Eval (SetDims ds ls s)@ of @harpie@, makes the
    -- type larger in each pass, and the type stays stuck. One such type had
    -- 320,000 parts, and its reduction took most of the time of the module.
    notIntoStuckFamily family (from, to, _)
      | mentionsFamily family from || not (mentionsFamily family to) = pure True
      | otherwise = do
          reduced <- reduceTypeFamilies to
          if not (familyHead family reduced)
            then pure True
            else do
              let otherVariableRules = [other | other@RewriteRule {ruleEquality = (otherFrom, _, _)} <- preparedRules, isVariable otherFrom, not (sameType otherFrom from)]
                  pass current = List.foldl' (\rewritten other -> maybe rewritten fst (rewrite other rewritten)) current otherVariableRules
                  passes count current
                    | count <= (0 :: Int) = pure False
                    | otherwise = do
                        let rewritten = pass current
                        if sameType rewritten current || typeLargerThan chainedTypeSize rewritten
                          then pure False
                          else do
                            reducedRewritten <- reduceTypeFamilies rewritten
                            if familyHead family reducedRewritten
                              then passes (count - 1) rewritten
                              else pure True
              passes rewriteDepth to
    isVariable ty = case ty of
      TcTyVar _ -> True
      _ -> False
    -- The rules that can change a family application in the type.
    --
    -- A rewrite at a position outside all family arguments changes no
    -- family application of the type. The rewritten type then reduces as
    -- its parts reduce: the part around the position as before, and the
    -- right side of the rule as that side reduces alone. The right side is
    -- a vertex of the graph, and the search finds its reductions. Thus
    -- congruence proves the rewritten type equal to its reduced form, and
    -- the search does not need the rule. Such rules made the search too
    -- slow: in @matrixMatrix@ of @lapack@, the givens such as
    -- @MultipliedStrip lowerA lowerB ~ lowerC@ rewrite each @lowerC@ of
    -- a matrix type.
    --
    -- The function of an application is not such a position. A rewrite
    -- there can make a family application with more arguments, as the
    -- rule @V t ~ P@ does in @V t Int@.
    relevantRules family candidates current =
      [ rule
      | rule@RewriteRule {ruleEquality = (from, _, _)} <- candidates,
        canOccur (ruleVariables rule) mentioned,
        maybe True (any (sameType from)) inFamilyArguments || occursApplied from current
      ]
      where
        mentioned = typesMentionedUniques [current]
        inFamilyArguments = familyArgumentTypes family current
    firstReduction _ [] = pure []
    firstReduction ty (rule : rest) = do
      step <- reduceOne ty Nothing rule
      case step of
        Just (_, Just reduced, proof) -> pure [(ty, reduced, proof)]
        _ -> firstReduction ty rest
    rules = equalities <> [(b, a, Sym proof) | (a, b, proof) <- equalities]
    -- A rule can rewrite a type only when the type mentions each variable of
    -- the left side of the rule. The test of the variables is cheap, and
    -- 'rewrite' examines each part of the type. With the 62 nested matches
    -- of @recover-rtti@, almost all rules fail this test.
    preparedRules = map prepared rules
    prepared rule@(from, to, _) = RewriteRule {ruleVariables = requiredVariables from, ruleKeepsKind = sameKind from to, ruleEquality = rule}
    sameKind left right =
      let KindContext kinds kindEnv _ = context
       in case (typeKindWith kinds kindEnv left, typeKindWith kinds kindEnv right) of
            (Right leftKind, Right rightKind) -> sameType leftKind rightKind
            _ -> False
    canOccur required mentioned = IntSet.isSubsetOf required mentioned
    -- Two rewrites of different parts give the same type in the two orders.
    -- The search reduces such a type only one time. The first set has the
    -- types that a rewrite gave before, and the second set has the types
    -- that the search started from before.
    go :: TcType -> (TcType -> [RewriteRule]) -> Int -> Set.Set KindedShape -> Set.Set KindedShape -> [(TcType, Maybe Coercion)] -> TcM [(TcType, TcType, Coercion)]
    go ty rulesFor depth tried seen frontier
      | depth <= 0 || null frontier = pure []
      | otherwise = do
          let (tried', candidates) =
                newCandidates tried [(rewritten, maybe step (`Trans` step) before) | (current, before) <- frontier, rule <- rulesFor current, Just (rewritten, step) <- [rewrite rule current]]
          steps <- traverse reduceCandidate candidates
          let found = [(ty, reduced, proof) | (_, Just reduced, proof) <- steps]
              stuck = [(rewritten, Just proof) | (rewritten, Nothing, proof) <- steps]
              -- A reduced type can hold a family application that another
              -- given rewrites again. Two nested GADT matches give @s ~ Try
              -- f@ and @f ~ BF@. Then @Res s@ reduces to @PRes f@, and only
              -- the second given lets @PRes f@ reduce to @PRes BF@.
              reducedFrontier = [(reduced, Just proof) | (_, Just reduced, proof) <- steps]
              (seen', next) = newCandidates seen (stuck <> reducedFrontier)
          rest <- go ty rulesFor (depth - 1) tried' seen' next
          pure (found <> rest)
    -- The candidates with a new type, and the types with the new ones.
    newCandidates :: Set.Set KindedShape -> [(TcType, proof)] -> (Set.Set KindedShape, [(TcType, proof)])
    newCandidates known [] = (known, [])
    newCandidates known (candidate@(ty, _) : rest)
      | Set.member key known = newCandidates known rest
      | otherwise = let (known', others) = newCandidates (Set.insert key known) rest in (known', candidate : others)
      where
        key = KindedShape ty
    reduceOne current before rule =
      case rewrite rule current of
        Nothing -> pure Nothing
        Just (rewritten, step) -> Just <$> reduceCandidate (rewritten, maybe step (`Trans` step) before)
    reduceCandidate (rewritten, proof) = do
      reduced <- reduceTypeFamilies rewritten
      pure (rewritten, if sameType reduced rewritten then Nothing else Just reduced, proof)
    -- The rewritten type and its proof, or 'Nothing' if the rule does not
    -- change the type. A part that does not change needs no comparison
    -- with the type before. With such a comparison at each level, the
    -- rewrite of the tail of a type-level list was quadratic in the length
    -- of the list.
    rewrite :: RewriteRule -> TcType -> Maybe (TcType, Coercion)
    rewrite rule@RewriteRule {ruleKeepsKind, ruleEquality = equality@(from, to, proof)} current
      | sameType from current = if sameType to current then Nothing else Just (to, proof)
      | otherwise = case current of
          TcTyConApp constructor kindArguments arguments
            | Just (to', proof', extra) <- rewriteApplicationPrefix [equality] constructor kindArguments arguments ->
                let (extra', extraProofs) = unzip (map (rewriteTotal rule) extra)
                    rewritten = List.foldl' mkAppTy to' extra'
                 in if sameType rewritten current then Nothing else Just (rewritten, List.foldl' AppCo proof' extraProofs)
          TcTyConApp constructor kindArguments arguments ->
            let parts = map (rewrite rule) arguments
                (rewritten, proofs) = unzip (zipWith orReflexive arguments parts)
                changed
                  | all isNothing parts = Nothing
                  | ruleKeepsKind = Just (keepKindArguments constructor kindArguments arguments rewritten proofs)
                  | otherwise =
                      Just $
                        fromMaybe
                          (keepKindArguments constructor kindArguments arguments rewritten proofs)
                          (rewriteTyConArguments context (proveKindWithRules context rules) constructor kindArguments arguments rewritten proofs)
             in rewriteCarried rule current changed
          TcFunTy argument result ->
            both argument result TcFunTy FunCo
          TcAppTy function argument ->
            both function argument mkAppTy AppCo
          _ -> Nothing
      where
        both first second apply combine =
          case (rewrite rule first, rewrite rule second) of
            (Nothing, Nothing) -> Nothing
            (first', second') ->
              let (rewrittenFirst, firstProof) = orReflexive first first'
                  (rewrittenSecond, secondProof) = orReflexive second second'
               in Just (apply rewrittenFirst rewrittenSecond, combine firstProof secondProof)
    rewriteTotal rule ty = orReflexive ty (rewrite rule ty)
    orReflexive ty = fromMaybe (ty, Refl ty)
    -- Rewrite the kind arguments that the application carries, after the
    -- rewrite of its arguments. The proof of no rewrite is reflexive, and
    -- 'rewriteCarriedKinds' then gives the reflexive proof back.
    rewriteCarried rule current changed =
      case fst before of
        TcTyConApp constructor (_ : _) _
          | tyConKeepsKindArguments constructor ->
              case runIdentity (rewriteCarriedKinds (Identity . rewriteTotal rule) before) of
                after@(rewritten, _)
                  | isNothing changed && sameType rewritten current -> Nothing
                  | otherwise -> Just after
        _ -> changed
      where
        before = orReflexive current changed

-- | A rule of the search of 'reduceRewritten', with the facts that depend
-- only on the rule.
data RewriteRule = RewriteRule
  { -- | The variables that a type must mention before the rule can rewrite
    -- it. See 'requiredVariables'.
    ruleVariables :: !IntSet.IntSet,
    -- | Whether the two sides have the same kind. A rewrite with such a rule
    -- does not change the kind arguments that the arguments of an
    -- application give. In @recover-rtti@, a rewrite changes the tail of a
    -- type-level list with up to 62 elements. It then computed the kind of
    -- each element again, for each of its many rules.
    ruleKeepsKind :: Bool,
    -- | The two sides and the proof.
    ruleEquality :: !(TcType, TcType, Coercion)
  }

-- | Whether no rewrite with an equality of these sides can let a type
-- reduce that does not reduce before the rewrite.
--
-- This is true when each side is a stuck application of a type family, and
-- each part of it is a variable or such an application too. A rewrite then
-- replaces a stuck application by a stuck application of the same kind. An
-- equation sees no difference: a pattern that is a variable matches the two
-- applications, and each other pattern matches none of them. The exceptions
-- are a pattern with one variable two times and a built-in family, which
-- compare two arguments. See 'comparesArguments'.
--
-- The superclasses of @IsSql92Syntax syntax@ of @beam-core@ give 16
-- equalities such as @Sql92FromExpressionSyntax (Sql92SelectFromSyntax
-- syntax) ~ Sql92SelectExpressionSyntax syntax@. The search used these
-- rules in all chains of three rewrites, and it never found a reduction.
onlyStuckFamilies :: KindContext -> [TcType] -> TcM Bool
onlyStuckFamilies (KindContext _ kindEnv _) sides = do
  state <- getTcState
  let plain ty = case ty of
        TcTyConApp tyCon [] arguments
          | Just info <- stateTypeFamily tyCon state ->
              tciFlavor info == TypeFamilyTyCon
                && length arguments == tciArity info
                && fixedKind tyCon
                && all part arguments
        _ -> False
      part ty = case ty of
        TcTyVar _ -> True
        _ -> plain ty
      fixedKind tyCon = case kindEnv (tyConKey tyCon) of
        Just (ForAll [] _ _) -> True
        _ -> False
  if not (all plain sides)
    then pure False
    else allM staysStuck sides

-- | Whether a type has no reduction, and none of its families compares two
-- arguments. A type with a quantifier or a constraint gives 'False'.
staysStuck :: TcType -> TcM Bool
staysStuck ty = do
  family <- isTypeFamilyTyCon
  case familiesOf family [] ty of
    Nothing -> pure False
    Just families -> do
      separate <- allM (fmap not . comparesArguments) (List.nub families)
      if separate then sameType ty <$> reduceTypeFamilies ty else pure False
  where
    familiesOf family found current = case current of
      TcTyConApp tyCon kindArguments arguments ->
        foldM (familiesOf family) (if family tyCon then tyCon : found else found) (kindArguments <> arguments)
      TcFunTy argument result -> foldM (familiesOf family) found [argument, result]
      TcAppTy function argument -> foldM (familiesOf family) found [function, argument]
      TcForAllTy {} -> Nothing
      TcQualTy {} -> Nothing
      _ -> Just found

-- | The largest number of expansions of the congruence graph with family
-- reductions for one wanted. See 'proveFromEqualitiesDirect'.
expansionRounds :: Int
expansionRounds = 3

-- | The largest number of given rewrites in one chain of
-- 'reduceRewritten'.
rewriteDepth :: Int
rewriteDepth = 3
