-- | The equalities that the given constraints supply.
module Aihc.Tc.Solve.Congruence.Given
  ( allGivenEqualities,
    distinctEqualities,
    givenEqualities,
  )
where

import Aihc.Tc.Env (ClassInfo (..), TyConFlavor (..), TyConInfo (..), classFieldTypes, superClassPred)
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (kindMentionsMeta, predicateKindsMentionMeta)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence.Reduce (reductionStages, rewriteDepth)
import Aihc.Tc.Solve.Congruence.SuperClass (expandedClasses, mayExpandClass, plainSuperClasses)
import Aihc.Tc.Solve.Congruence.Type (familyHead, mentionsFamily, requiredVariables)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyApplication, isTypeFamilyTyCon, reduceTypeFamilies)
import Aihc.Tc.Solve.KindMatch (matchInstanceKinds)
import Aihc.Tc.Types
import Control.Monad (when)
import Data.Containers.ListUtils (nubOrdOn)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set

-- | The equalities of the givens. A given constraint that is a stuck
-- family application can reduce after the other givens rewrite it. In
-- @trans_NP@ of @sop-core@, the superclass @SameShapeAs xs ys@ of the given
-- @AllZip c xs ys@ is stuck, but a match on @Nil@ gives @xs ~ '[]@. The
-- rewritten constraint @SameShapeAs '[] ys@ reduces to @ys ~ '[]@, and
-- this is an equality of the givens too. The evidence casts the given
-- dictionary to the rewritten constraint.
allGivenEqualities :: [Pred] -> TcM [(TcType, TcType, Coercion)]
allGivenEqualities predicates
  | null predicates = pure []
  | any predicateKindsMentionMeta predicates = do
      (equalities, _, _) <- collectGivenEqualities (pure Nothing) predicates
      pure equalities
  | otherwise = do
      set <- numberGivens predicates
      known <- lookupGivenSet set
      case known of
        Just found -> pure (givenSetEqualities found)
        Nothing -> do
          before <- getUniqueBoundary
          ((equalities, asWritten, search), conflict) <- observingKindConflict (collectGivenEqualities (lookupLargestGivenSubset set) predicates)
          after <- getUniqueBoundary
          -- The reduction of a family can give a fresh kind meta-variable,
          -- and each use of the equalities needs its own. The variable can
          -- be only in a proof: a given can reduce to a class constraint
          -- that mentions it, and a superclass equality of that constraint
          -- does not. The givens have no meta variable. Thus, with no new
          -- unique, no side and no proof has one.
          --
          -- The same is true when each equality comes from the givens as
          -- written. A match on @Shape@ of @sop-core@ gives @SListI xs@
          -- with the stuck superclass @AllF Top xs@. Its reduction gives a
          -- fresh kind, but no equality.
          --
          -- A reduction can also use a fresh kind that the result does not
          -- mention. This is so for almost all givens of @matrixMatrix@ of
          -- @lapack@, thus the last test looks for a meta variable.
          --
          -- A larger set of givens continues the search of this set. The
          -- search can hold a fresh kind that the equalities do not have,
          -- and each use of the kind needs its own. Thus the search is kept
          -- only when its stuck constraints have no meta variable.
          when (before == after || asWritten || (not conflict && not (any equalityMentionsMeta equalities))) $
            recordGivenSet set (GivenSet equalities (if conflict then Nothing else closedSearch =<< search))
          pure equalities
  where
    closedSearch search
      | any openMentionsMeta (searchedOpen search) = Nothing
      | any equalityMentionsMeta (searchedConstraints search <> searchedSides search) = Nothing
      | otherwise = Just search
    openMentionsMeta (constraint, evidence, _) = equalityMentionsMeta (constraint, constraint, EvidenceCo (IrredPred constraint) evidence)

-- | Whether a side or the proof of a given equality mentions a meta
-- variable, also in a kind. The function gives 'True' for each form of
-- evidence that a given equality does not use.
equalityMentionsMeta :: (TcType, TcType, Coercion) -> Bool
equalityMentionsMeta (left, right, equalityProof) =
  kindMentionsMeta left || kindMentionsMeta right || proof equalityProof
  where
    proof coercion = case coercion of
      CoVar {} -> True
      GivenCo predicate -> predicateKindsMentionMeta predicate
      Refl ty -> kindMentionsMeta ty
      Sym inner -> proof inner
      Trans first second -> proof first || proof second
      TyConAppCo _ arguments proofs kindProofs -> any kindMentionsMeta arguments || any proof proofs || any proof kindProofs
      AppCo function argument -> proof function || proof argument
      FunCo domain range -> proof domain || proof range
      ForAllCo variable body -> kindMentionsMeta (tvKind variable) || proof body
      NthCo _ inner -> proof inner
      LeftCo inner -> proof inner
      RightCo inner -> proof inner
      KindCo inner -> proof inner
      EvidenceCo predicate evidence -> predicateKindsMentionMeta predicate || term evidence
      AxiomInstCo _ arguments -> any kindMentionsMeta arguments
    term evidence = case evidence of
      EvGiven predicate -> predicateKindsMentionMeta predicate
      EvSuperClass source _ predicate fields _ -> predicateKindsMentionMeta predicate || any kindMentionsMeta fields || term source
      EvCast source coercion -> term source || proof coercion
      _ -> True

-- | The equalities and the stuck constraints of one given.
--
-- The results do not depend on the other givens. A GADT match adds its
-- givens to the givens of the enclosing scope, thus nested matches collect
-- the outer givens again and again. The table of the current declaration
-- keeps the results of a given with no meta variable. A result with a new
-- unique can hold a fresh kind, thus the table does not get it.
collectGiven :: (Pred, EvTerm) -> TcM ([(TcType, TcType, Coercion)], [(TcType, EvTerm)])
collectGiven root@(predicate, _)
  | predicateKindsMentionMeta predicate = collect
  | otherwise = do
      known <- lookupGivenParts predicate
      case known of
        Just parts -> pure parts
        Nothing -> do
          before <- getUniqueBoundary
          (parts, conflict) <- observingKindConflict collect
          after <- getUniqueBoundary
          when (before == after && not conflict) (recordGivenParts predicate parts)
          pure parts
  where
    collect = (,) <$> givenEqualities [] root <*> stuckGivenConstraints [] root

-- | The equalities of 'allGivenEqualities', without the table. The second
-- result tells whether each equality comes from the givens as written, with
-- no new unique. A family reduction then has no part in the equalities. The
-- third result is the search for the equalities that need a rewrite.
--
-- The first argument gives the search of a subset of the givens. A nested
-- match adds its givens to the givens of the enclosing scope, and each
-- equality of the enclosing scope stays correct. Thus the search continues
-- from there: it examines the new constraints, and the stuck constraints
-- that a new rule can change. In @recover-rtti@, one function has 62 nested
-- matches, and each of them searched the constraints of all the matches
-- around it again.
--
-- A constraint or a side that reduced to a type without a family is not
-- stuck any more. A new rule can only give an equal type, thus the search
-- does not examine it again.
collectGivenEqualities :: TcM (Maybe GivenSearch) -> [Pred] -> TcM ([(TcType, TcType, Coercion)], Bool, Maybe GivenSearch)
collectGivenEqualities enclosing predicates = do
  let roots = [(predicate, EvGiven predicate) | predicate <- nubOrdOn Exact predicates]
  before <- getUniqueBoundary
  collected <- traverse collectGiven roots
  let written = concatMap fst collected
  after <- getUniqueBoundary
  reduced <- concat <$> traverse reducedGivenEquality written
  let equalities = distinctEqualities (sharedVariableEqualities (distinctEqualities (written <> reduced)))
  let stuck = concatMap snd collected
  family <- isTypeFamilyTyCon
  let stuckSides =
        [ (equality, isLeft)
        | equality@(left, right, _) <- equalities,
          (side, isLeft) <- [(left, True), (right, False)],
          familyHead family side
        ]
      asWritten = before == after && null reduced
  if null stuck && null stuckSides
    then pure (equalities, asWritten, Nothing)
    else do
      kinds <- getKinds
      earlier <- fromMaybe (GivenSearch Set.empty [] [] Map.empty [] Set.empty) <$> enclosing
      reduceStages <- reductionStages equalities []
      let ruleKey (left, right, _) = (KindedShape left, KindedShape right)
          isNew equality = Set.notMember (ruleKey equality) (searchedRules earlier)
          affected = reachesRule equalities (filter isNew equalities)
          (again, waiting) = List.partition (\(constraint, _, _) -> affected constraint) (searchedOpen earlier)
          -- The constraints to search again lose their old reductions.
          reductions = List.foldl' (\table (constraint, _, _) -> Map.delete (KindedShape constraint) table) (searchedReductions earlier) again
          sideKey equality isLeft = let (left, right) = ruleKey equality in (left, right, isLeft)
          searchedAgain (equality@(left, right, _), isLeft) =
            Set.notMember (sideKey equality isLeft) (searchedSettled earlier)
              && (isNew equality || affected (if isLeft then left else right))
      (derived, open, reductions') <- rewrittenEqualities kinds family reduceStages reductions ([(constraint, evidence, rewriteDepth) | (constraint, evidence) <- stuck] <> again)
      -- Many equalities can have the same side. In @ClosestPairDist@ of
      -- @aern2-real@, 506 equalities have 976 stuck sides, and only some of
      -- them are different. The search examines each different side one time.
      let sidesAgain = filter searchedAgain stuckSides
          stuckSide ((left, right, _), isLeft) = Exact (if isLeft then left else right)
      sideReductions <- Map.traverseWithKey (\(Exact side) () -> reduceStages side >>= firstPlain family) (Map.fromList [(stuckSide item, ()) | item <- sidesAgain])
      let sides = [(item, rewrittenSide family (Map.findWithDefault [] (stuckSide item) sideReductions) equality isLeft) | item@(equality, isLeft) <- sidesAgain]
      let allDerived = distinctEqualities (derived <> searchedConstraints earlier)
          allSides = distinctEqualities (concatMap snd sides <> searchedSides earlier)
          search =
            GivenSearch
              { searchedRules = Set.fromList (map ruleKey equalities),
                searchedConstraints = allDerived,
                searchedSides = allSides,
                searchedReductions = reductions',
                searchedOpen = open <> waiting,
                searchedSettled = Set.union (searchedSettled earlier) (Set.fromList [sideKey equality isLeft | ((equality, isLeft), _ : _) <- sides])
              }
      pure (distinctEqualities (equalities <> allDerived <> allSides), asWritten && null allDerived && null allSides, Just search)
  where
    -- A side of a given equality can be a stuck family application that
    -- reduces after the other givens rewrite it, as GHC rewrites each
    -- given with the given equalities. In @hcpure@ of @nthese@, a match
    -- on @SList xs@ gives @xs ~ (y ': ys)@, and a match on @SList (Tail
    -- xs)@ gives @Tail xs ~ (z ': zs)@. The rewritten side @Tail (y ':
    -- ys)@ reduces to @ys@. Thus @ys ~ (z ': zs)@ is an equality of the
    -- givens too.
    --
    -- The new side must have no family. A reduct with a family can
    -- mention the variable of the other side, as @st ~ Set ds l s@ can
    -- reduce to @st ~ (Stuck st ': Tl st)@. A rewrite with such an
    -- equality does not end.
    -- The reductions of the stages up to the first one that gives a type
    -- without a family.
    firstPlain _ [] = pure []
    firstPlain family (stage : later) = do
      reductions <- stage
      if any (\(_, reduced, _) -> not (mentionsFamily family reduced)) reductions
        then pure reductions
        else (reductions <>) <$> firstPlain family later
    rewrittenSide family reductions (left, right, proof) isLeft
      | isLeft = [(left', right, Trans (Sym step) proof) | (_, left', step) <- reductions, not (mentionsFamily family left'), not (sameType left' right)]
      | otherwise = [(left, right', Trans proof step) | (_, right', step) <- reductions, not (mentionsFamily family right'), not (sameType left right')]
    -- The equalities that the stuck constraints give after the other givens
    -- rewrite them.
    --
    -- Many constraints give the same constraint again. Each match on
    -- @ShapeCons :: SListI xs => Shape xs -> Shape (x ': xs)@ of @sop-core@
    -- gives a stuck @AllF Top xs@. The search reduces it in several ways,
    -- and each result has the constraint of the next match as a superclass.
    -- Without the table, the 62 nested matches of @recover-rtti@ expanded
    -- each constraint many times.
    --
    -- The table has the reductions of each constraint, and the largest fuel
    -- of its expansions. An expansion with the same fuel or less gives only
    -- equalities that an earlier expansion gave. 'distinctEqualities' keeps
    -- only the first ones, thus the walk skips the repeat.
    --
    -- The second result has the constraints that are still stuck. A
    -- constraint is not stuck any more when one of its reductions gives an
    -- equality without a family, or a class that gives no equality with a
    -- family.
    rewrittenEqualities ::
      TcKinds ->
      (TyCon -> Bool) ->
      (TcType -> TcM [TcM [(TcType, TcType, Coercion)]]) ->
      Map KindedShape (Int, Maybe [(TcType, TcType, Coercion)]) ->
      [(TcType, EvTerm, Int)] ->
      TcM ([(TcType, TcType, Coercion)], [(TcType, EvTerm, Int)], Map KindedShape (Int, Maybe [(TcType, TcType, Coercion)]))
    rewrittenEqualities _ _ _ expanded [] = pure ([], [], expanded)
    rewrittenEqualities kinds family reduceStages expanded ((constraint, evidence, fuel) : rest) = do
      (found, open, expanded') <- case Map.lookup key expanded of
        Just (earlierFuel, _)
          | earlierFuel >= fuel -> pure ([], [], expanded)
        Just (_, Just reductions) -> expandWith [pure reductions]
        _ -> do
          stages <- reduceStages constraint
          expandWith (directReduction : stages)
      (others, othersOpen, expanded'') <- rewrittenEqualities kinds family reduceStages expanded' rest
      pure (found <> others, open <> othersOpen, expanded'')
      where
        key = KindedShape constraint
        -- A given such as @SameShapeAs '[] ys@ can also reduce as it
        -- stands, without a rewrite. The System FC lint compares the types
        -- up to the same reductions, so the evidence needs no cast.
        directReduction = do
          direct <- reduceTypeFamilies constraint
          pure [(constraint, direct, Refl constraint) | not (sameType direct constraint)]
        -- The table has the constraint before the search of its reductions,
        -- because a reduction can give the constraint again. The stages stop
        -- when the constraint is not stuck any more. In @recover-rtti@, 62
        -- nested matches give as many stuck constraints, and one rewrite
        -- lets each of them reduce. The later stages made types with up to
        -- 62 elements for each of them.
        expandWith stages = do
          (found, open, settled, reductions, table) <- expandStages (Map.insert key (fuel, Nothing) expanded) stages
          let known = if any equalityMentionsMeta reductions then Nothing else Just reductions
          pure (found, [(constraint, evidence, fuel) | not settled] <> open, Map.insert key (fuel, known) table)
        expandStages table [] = pure ([], [], False, [], table)
        expandStages table (stage : later) = do
          reductions <- stage
          (found, open, settled, table') <- reducts table reductions
          if settled
            then pure (found, open, True, reductions, table')
            else do
              (more, moreOpen, laterSettled, moreReductions, table'') <- expandStages table' later
              pure (found <> more, open <> moreOpen, laterSettled, reductions <> moreReductions, table'')
        reducts table [] = pure ([], [], False, table)
        reducts table ((_, reduced, proof) : others) = do
          (found, open, settled, table') <- reduct table reduced proof
          (more, moreOpen, moreSettled, table'') <- reducts table' others
          pure (found <> more, open <> moreOpen, settled || moreSettled, table'')
        reduct table reduced proof =
          case constraintTypeToPred kinds reduced of
            Just equality@(EqPred left right) ->
              pure ([(left, right, EvidenceCo equality (EvSuperClass cast Nothing (IrredPred reduced) [reduced] 0))], [], not (mentionsFamily family left || mentionsFamily family right), table)
            -- The class can have stuck superclasses of its own. In
            -- @htrans@ of @nthese@, the given @AllZipN (Prod NThese)
            -- c xs ys@ reduces to @AllZip c xs ys@. Its superclass
            -- @SameShapeAs xs ys@ reduces only after a match gives
            -- @xs ~ (x ': xs')@. The fuel stops a class that gives
            -- a stuck superclass again without an end.
            Just classPredicate@ClassPred {} -> do
              direct <- givenEqualities [] (classPredicate, cast)
              deeper <- if fuel <= 0 then pure [] else stuckGivenConstraints [] (classPredicate, cast)
              (nested, open, table') <- rewrittenEqualities kinds family reduceStages table [(nestedConstraint, nestedEvidence, fuel - 1) | (nestedConstraint, nestedEvidence) <- deeper]
              pure (direct <> nested, open, not (any (\(left, right, _) -> mentionsFamily family left || mentionsFamily family right) direct), table')
            _ -> pure ([], [], False, table)
          where
            cast = case proof of
              Refl {} -> evidence
              _ -> EvCast evidence proof

-- | Whether the rewrites of a type with some rules can use one of the new
-- rules. A rule can rewrite a type only when the type mentions each variable
-- of its left side. The rewrite then puts in the variables of its right side.
-- Thus the function follows the variables, and it does no rewrite.
reachesRule :: [(TcType, TcType, Coercion)] -> [(TcType, TcType, Coercion)] -> TcType -> Bool
reachesRule rules new
  | null new = const False
  | otherwise = \ty -> go (typesMentionedUniques [ty]) edges
  where
    edges = concatMap (directions True) new <> concatMap (directions False) rules
    directions isNew (left, right, _) =
      [ (isNew, requiredVariables left, typesMentionedUniques [right]),
        (isNew, requiredVariables right, typesMentionedUniques [left])
      ]
    go mentioned remaining
      | any (\(isNew, _, _) -> isNew) usable = True
      | IntSet.size mentioned' == IntSet.size mentioned = False
      | otherwise = go mentioned' later
      where
        (usable, later) = List.partition (\(_, required, _) -> IntSet.isSubsetOf required mentioned) remaining
        mentioned' = IntSet.unions (mentioned : [added | (_, _, added) <- usable])

-- | A given equality whose sides reduce, as GHC canonicalizes it. The
-- reduced sides with the same constructor head give the equalities of
-- their arguments. In @Agda@, the given @Arity (a -> t) ~ 'Suc 'Zero@
-- reduces to @'Suc (Arity t) ~ 'Suc 'Zero@. Its argument equality @Arity
-- t ~ 'Zero@ then rewrites @IsZero (Arity t)@ to @'True@. The System FC
-- lint compares the types up to the same reductions, so the reduced
-- equality keeps the proof of the given.
reducedGivenEquality :: (TcType, TcType, Coercion) -> TcM [(TcType, TcType, Coercion)]
reducedGivenEquality (left, right, proof) = do
  family <- isTypeFamilyTyCon
  if not (mentionsFamily family left || mentionsFamily family right)
    then pure []
    else do
      left' <- reduceTypeFamilies left
      right' <- reduceTypeFamilies right
      if sameType left' left && sameType right' right
        then pure []
        else ((left', right', proof) :) <$> arguments family left' right' proof
  where
    arguments family a b co
      | familyHead family a || familyHead family b = pure []
      | otherwise = case (a, b) of
          (TcTyConApp leftCon _ _, TcTyConApp rightCon _ _)
            | leftCon == rightCon -> do
                children <- decomposeNominalEquality a b
                concat
                  <$> traverse
                    (\(index, (x, y)) -> ((x, y, NthCo index co) :) <$> arguments family x y (NthCo index co))
                    [(index, pair) | pairs <- maybe [] pure children, (index, pair) <- zip [0 ..] (reverse pairs), not (uncurry sameType pair)]
          _ -> pure []

-- | The equalities without a repeat of the same two sides. Many givens
-- can give the same equality. In @matrixMatrix@ of @lapack@, the class
-- constraints of each matrix give the same superclass equalities, and
-- the nested GADT matches give the same givens again. A repeat adds no
-- edge to the congruence graph and no new rewrite. But each repeat adds
-- one more rule to the search of 'reduceRewritten', and this search is
-- exponential in the number of rules. The first equality and its proof
-- stay.
distinctEqualities :: [(TcType, TcType, Coercion)] -> [(TcType, TcType, Coercion)]
distinctEqualities = nubOrdOn (\(left, right, _) -> (KindedShape left, KindedShape right))

-- | Two given equalities with the same rigid variable on one side also
-- give the equality of their other sides, as in GHC. Two GADT matches on
-- one index give @as ~ (bs ':> a)@ and @as ~ (cs ':> b)@. Their other sides
-- are equal, thus a later decomposition gives @a ~ b@. The proof goes
-- through the variable.
sharedVariableEqualities :: [(TcType, TcType, Coercion)] -> [(TcType, TcType, Coercion)]
sharedVariableEqualities equalities =
  equalities
    <> [ (first, second, Trans (Sym firstProof) secondProof)
       | (variable, first, firstProof) : rest <- List.tails oriented,
         (otherVariable, second, secondProof) <- rest,
         variable == otherVariable,
         not (sameType first second)
       ]
  where
    oriented =
      [ (tvUnique tyVar, other, proof)
      | (left, right, leftProof) <- equalities,
        (tyVar, other, proof) <- case (left, right) of
          (TcTyVar tyVar, _) -> [(tyVar, right, leftProof)]
          (_, TcTyVar tyVar) -> [(tyVar, left, Sym leftProof)]
          _ -> []
      ]

-- | The given constraints, with their evidence, that are neither an
-- equality nor a class: a family application that does not reduce yet.
stuckGivenConstraints :: [TyCon] -> (Pred, EvTerm) -> TcM [(TcType, EvTerm)]
stuckGivenConstraints visited (predicate, evidence) = case predicate of
  IrredPred constraint -> stuckFamily constraint
  ClassPred tyCon arguments
    | mayExpandClass visited tyCon -> do
        family <- isTypeFamilyApplication (TcTyCon tyCon arguments)
        maybeInfo <- if family then pure Nothing else lookupClass tyCon
        case maybeInfo of
          Nothing
            | family -> stuckFamily (TcTyCon tyCon arguments)
            | otherwise -> pure []
          Just info -> do
            kinds <- getKinds
            plain <- plainSuperClasses kinds tyCon info
            if plain then pure [] else stuckSuperClasses kinds tyCon arguments info
  _ -> pure []
  where
    stuckSuperClasses kinds tyCon arguments info = do
      let visibleSubstitution = Map.fromList (zip (map tvUnique (ciTyVars info)) arguments)
      substitution <- fromMaybe visibleSubstitution <$> matchInstanceKinds (ciTyVars info) visibleSubstitution
      let fields = classFieldTypes info substitution
          supers = map (superClassPred kinds substitution) (ciSuperClassTypes info)
          -- A superclass that is not a class or an equality is the
          -- constraint type itself.
          superItems =
            [ (index, fromMaybe (IrredPred (applySubst substitution superType)) super)
            | (index, superType, super) <- zip3 [0 ..] (ciSuperClassTypes info) supers
            ]
      concat
        <$> traverse
          (\(index, super) -> if repeatsGiven super then pure [] else stuckGivenConstraints (expandedClasses kinds tyCon visited) (super, EvSuperClass evidence (ciOrigin info) predicate fields index))
          superItems
    -- See 'givenEqualities'.
    repeatsGiven super = Exact super == Exact predicate
    -- A family can return a class that takes more arguments. The given
    -- @Element arr b@ applies the family @Element@ of arity one to two
    -- arguments, and @Element arr@ reduces to a partial class application.
    stuckFamily constraint = do
      family <- isFamilyHeaded constraint
      pure [(constraint, evidence) | family]
    isFamilyHeaded constraint =
      case constraint of
        TcTyCon tyCon arguments -> do
          maybeInfo <- lookupTyConByIdentity tyCon
          pure $ case maybeInfo of
            Just info -> tciFlavor info == TypeFamilyTyCon && length arguments >= tciArity info
            Nothing -> False
        _ -> pure False

-- | Preserve the dictionary path of each equality superclass.
givenEqualities :: [TyCon] -> (Pred, EvTerm) -> TcM [(TcType, TcType, Coercion)]
givenEqualities visited (predicate, evidence) = case predicate of
  EqPred left right ->
    pure
      [ ( left,
          right,
          case evidence of
            EvGiven {} -> GivenCo predicate
            _ -> EvidenceCo predicate evidence
        )
      ]
  IrredPred constraint -> do
    kinds <- getKinds
    case constraintTypeToPred kinds constraint of
      Just equality@(EqPred left right) ->
        pure [(left, right, EvidenceCo equality (EvSuperClass evidence Nothing predicate [constraint] 0))]
      -- A constraint variable that an instantiation solved to a class,
      -- such as @c@ of @Dict c@ at @Pure m a@, has the superclass
      -- equalities of that class. The given dictionary is the evidence.
      Just classPredicate@ClassPred {} -> givenEqualities visited (classPredicate, evidence)
      _ -> pure []
  ClassPred tyCon arguments
    | mayExpandClass visited tyCon -> do
        maybeInfo <- lookupClass tyCon
        case maybeInfo of
          Nothing -> pure []
          Just info -> do
            kinds <- getKinds
            plain <- plainSuperClasses kinds tyCon info
            if plain then pure [] else superClassEqualities kinds tyCon arguments info
  _ -> pure []
  where
    superClassEqualities kinds tyCon arguments info = do
      -- The field types also need the class kind variables. A method
      -- binder kind such as @f :: k -> Type@ mentions them.
      let visibleSubstitution = Map.fromList (zip (map tvUnique (ciTyVars info)) arguments)
      substitution <- fromMaybe visibleSubstitution <$> matchInstanceKinds (ciTyVars info) visibleSubstitution
      let fields = classFieldTypes info substitution
          supers = map (superClassPred kinds substitution) (ciSuperClassTypes info)
      concat
        <$> traverse
          (\(index, super) -> if repeatsGiven super then pure [] else givenEqualities (expandedClasses kinds tyCon visited) (super, EvSuperClass evidence (ciOrigin info) predicate fields index))
          [(index, super) | (index, Just super) <- zip [0 ..] supers]
    -- A class can have itself with the same arguments as a superclass. The
    -- class @All@ of @sop-core@ has the superclass @SListI xs@, which is
    -- @All Top xs@. For the given @All Top xs@, this superclass gives only
    -- the same equalities again, with longer proofs.
    repeatsGiven super = Exact super == Exact predicate
