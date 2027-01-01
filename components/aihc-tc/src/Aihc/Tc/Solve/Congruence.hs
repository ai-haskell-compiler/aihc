-- | Congruence closure with explicit nominal evidence.
module Aihc.Tc.Solve.Congruence
  ( proveGivenEquality,
    proveFromEqualities,
    givenEqualities,
    allGivenEqualities,
    applyGivenSubst,
    applicationPrefix,
    applyGivenSubstKeeping,
    PreparedGiven,
    applyPreparedSubst,
    prepareGivenSubst,
    preparedSource,
    cycleBreakers,
    rewriteApplicationPrefix,
    rewriteTyConArguments,
    rewriteCarriedKinds,
    rewrittenKindArguments,
    kindArgumentProofs,
    proveKindWithRules,
    KindContext,
    currentKindContext,
    plainSuperClasses,
    superClassFuel,
  )
where

import Aihc.Tc.Condition (allM)
import Aihc.Tc.Env (ClassInfo (..), TyConFlavor (..), TyConInfo (..), classFieldTypes, superClassPred)
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (givenKindEqualities, kindMentionsMeta, predicateKindsMentionMeta, rewriteGivenKind, typeVariableUniques)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality, isApplicationSplit, projectApplication)
import Aihc.Tc.Solve.Family (isFamilyHeadedApplication, isTypeFamilyApplication, comparesArguments, isTypeFamilyTyCon, plainApplication, reduceTypeFamilies)
import Aihc.Tc.Solve.KindMatch (matchInstanceKinds)
import Aihc.Tc.Solve.ProofGraph
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Applicative (Alternative (..))
import Control.Monad (MonadPlus, filterM, foldM, guard, mapAndUnzipM, unless, when, zipWithM, (>=>))
import Data.Containers.ListUtils (nubOrdOn)
import Data.Functor.Identity (Identity (..))
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Set qualified as Set

-- | Prove an equality with the congruence closure of the givens.
-- Closure uses only subterms of the givens and the wanted.
-- Each new edge joins two components, so closure terminates.
proveGivenEquality :: [Pred] -> TcType -> TcType -> TcM (Maybe Coercion)
proveGivenEquality predicates left right = do
  equalities <- allGivenEqualities predicates
  proveFromEqualities equalities left right

-- | Prove an equality from given equalities that are already taken apart.
-- Each equality keeps the proof of the given it came from.
--
-- The congruence graph does not look under a type quantifier. When it
-- finds no proof and both sides are function types, applications, or
-- quantified types, the parts are proved one by one. In @dejafu@, the
-- given @pty ~ Basic@ proves @(forall a. Program pty n a -> Program pty n
-- a) -> ...@ equal to the same type at @Basic@ in this way.
proveFromEqualities :: [(TcType, TcType, Coercion)] -> TcType -> TcType -> TcM (Maybe Coercion)
proveFromEqualities equalities left right = do
  direct <- proveFromEqualitiesDirect equalities left right
  case direct of
    Just proof -> pure (Just proof)
    Nothing
      | null equalities -> pure Nothing
      | otherwise ->
          case (left, right) of
            (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
              fmap (fmap (uncurry FunCo)) (both leftArgument rightArgument leftResult rightResult)
            (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
              fmap (fmap (uncurry AppCo)) (both leftFunction rightFunction leftArgument rightArgument)
            (TcForAllTy leftVariable leftBody, TcForAllTy rightVariable rightBody)
              | sameType (tvKind leftVariable) (tvKind rightVariable) ->
                  fmap (ForAllCo leftVariable)
                    <$> proveFromEqualities equalities leftBody (applySubst (Map.singleton (tvUnique rightVariable) (TcTyVar leftVariable)) rightBody)
            _ -> pure Nothing
  where
    both firstLeft firstRight secondLeft secondRight = do
      first <- proveFromEqualities equalities firstLeft firstRight
      case first of
        Nothing -> pure Nothing
        Just firstProof -> fmap (firstProof,) <$> proveFromEqualities equalities secondLeft secondRight

proveFromEqualitiesDirect :: [(TcType, TcType, Coercion)] -> TcType -> TcType -> TcM (Maybe Coercion)
proveFromEqualitiesDirect written left right
  | sameType left right = pure (Just (Refl (reflexiveWitness left right)))
  | null written = pure Nothing
  | otherwise = do
      state <- getTcState
      family <- isTypeFamilyTyCon
      let rigid tyCon = case tciFlavor <$> stateTyCon (tyConKey tyCon) state of
            Just DataTyCon -> True
            Just NewtypeTyCon -> True
            Just ClassTyCon -> True
            Just DataFamilyTyCon -> True
            _ -> False
          others = concat [[a, b] | (a, b, _) <- equalities]
          open meta = isNothing <$> readMetaTv meta
          isolatedIn side other = do
            let (metas, applications) = rigidMetas rigid family side
                alone meta = not (any (typeMentionsMetaUnique meta) (other : others))
                inGiven meta = any (typeMentionsMetaUnique meta) others
            openMeta <- or <$> mapM open (filter alone metas)
            if openMeta
              then pure True
              else
                or
                  <$> mapM
                    ( \(familyApplication, arguments) -> do
                        allOpen <- and <$> mapM open arguments
                        if not allOpen || not (any alone arguments) || any inGiven arguments
                          then pure False
                          else sameType familyApplication <$> reduceTypeFamilies familyApplication
                    )
                    applications
      leftIsolated <- isolatedIn left right
      rightIsolated <- isolatedIn right left
      if leftIsolated || rightIsolated then pure Nothing else remembered
  where
    equalities = distinctEqualities written
    -- The solver tries a wanted again in each round. See
    -- 'isFailedGivenProof'.
    remembered = do
      key <- traverse zonkType (left : right : concat [[a, b] | (a, b, _) <- equalities])
      failed <- isFailedGivenProof key
      if failed
        then pure Nothing
        else do
          before <- saveTcSnapshot
          ((exactResult, conflict), failing) <- withErrorTracking (observingKindConflict (withExactFamilyKinds True prove))
          -- A reduction whose kind arguments do not agree has no exact
          -- proof in System FC. It can also hide a longer proof that is
          -- exact. Thus the solver uses such a reduction only when no exact
          -- proof exists. The exact search can also rewrite a type to an
          -- ill-kinded type and give an error, which does not count.
          result <-
            if failing || (conflict && isNothing exactResult)
              then do
                restoreTcSnapshot before
                withExactFamilyKinds False prove
              else pure exactResult
          -- The search makes types that are equal only up to their kinds, as
          -- @'MkP s ('[] \@x)@ from @'MkP s ('[] \@k0)@ and the given @l ~
          -- '[] \@x@. The kind of such a type can unify @k0@ and @x@. A
          -- search with no proof must not keep this solution.
          when (isNothing result) $ do
            restoreMetaSolutions before
            recordFailedGivenProof key
          pure result
    prove = do
      -- Taking a function type apart names the arrow, so the constructor
      -- has to be declared even though no source syntax mentioned it.
      _ <- arrowType
      kinds <- getKinds
      kindEnv <- getKindLookup
      let context = KindContext kinds kindEnv Nothing
      -- Most wanteds need only the closure of the givens and the
      -- congruences of their own subterms. Each such wanted adds its
      -- subterms to the one closure of the givens.
      given <- givenClosure context
      let (graph, components', attached) = attachWanted context given left right
      case connectedProof graph components' left right of
        Just proof -> pure (Just proof)
        Nothing -> do
          kindEqualities <- concat <$> mapM (\(a, b, _) -> givenKindEqualities (a, b)) equalities
          let kindRewrites = [(a, b) | (a, b, _) <- equalities] <> kindEqualities
              vertices = givenClosureVertices given <> attached
          (closed, closedComponents, _) <- closeWithProjections context (Just given) vertices graph
          case connectedProof closed closedComponents left right of
            Just proof -> pure (Just proof)
            Nothing -> do
              expandedGiven <- expandedGivenClosure context given
              case expandedGiven >>= \closure -> let (closure', found, _) = attachWanted context closure left right in connectedProof closure' found left right of
                Just proof -> pure (Just proof)
                Nothing -> expandFor context vertices closed closedComponents kindRewrites kinds kindEnv
    givensMentionMeta = any (\(a, b, _) -> typeMentionsMeta a || typeMentionsMeta b) equalities
    -- The closure of the givens alone, without family reductions. The
    -- current declaration keeps it for the next wanted. The instances of
    -- @generics-sop@ prove about 600 wanteds from up to 36 givens, and each
    -- of them closed the givens again. Givens with meta variables can
    -- change, thus the table does not get their closure.
    givenClosure context = do
      known <- if givensMentionMeta then pure Nothing else lookupGivenClosure WithoutReductions equalities
      case known of
        Just closure -> pure closure
        Nothing -> do
          let givenVertices = Map.elems (Map.unions (map subterms (concat [[a, b] | (a, b, _) <- equalities])))
          ((closed, found, vertices), conflict) <- observingKindConflict (closeWithProjections context Nothing givenVertices (List.foldl' addGiven emptyProofGraph equalities))
          let closure = GivenClosure closed found vertices (vertexKeys closed found vertices)
          unless (givensMentionMeta || conflict) (recordGivenClosure WithoutReductions equalities closure)
          pure closure
    -- The closure of the givens alone, with the family reductions of their
    -- subterms. Each edge of it is a proof from the givens, thus it can
    -- prove each wanted that it connects. The solver proves many wanteds
    -- from one set of givens, and the current declaration keeps the
    -- closure for the next wanted. Without it, each wanted reduced and
    -- closed the givens again. In @harpie@, the matcher of the pattern
    -- synonym @(:<)@ has 20 given equalities, and their reductions give
    -- about 1000 vertices. Givens with meta variables can change, thus
    -- they get no closure.
    expandedGivenClosure context given
      | givensMentionMeta = pure Nothing
      | otherwise = do
          known <- lookupGivenClosure WithReductions equalities
          case known of
            Just closure -> pure (Just closure)
            Nothing -> do
              let vertices = givenClosureVertices given
              ((expandedVertices, expandedClosed, expandedComponents, _), conflict) <- observingKindConflict $ expand context Nothing expansionRounds Nothing (Map.keysSet (Map.unions (map subterms vertices))) vertices (givenClosureGraph given) (givenClosureComponents given)
              let closure = GivenClosure expandedClosed expandedComponents expandedVertices (vertexKeys expandedClosed expandedComponents expandedVertices)
              unless conflict (recordGivenClosure WithReductions equalities closure)
              pure (Just closure)
    -- The closure for one wanted, with the family reductions of its
    -- vertices.
    expandFor context vertices closed closedComponents kindRewrites kinds kindEnv = do
      (expandedVertices, expandedClosed, _, expandedProof) <- expand context (Just (left, right)) expansionRounds Nothing (Map.keysSet (Map.unions (map subterms vertices))) vertices closed closedComponents
      case expandedProof of
        Just proof -> pure (Just proof)
        Nothing
          | null kindRewrites -> pure Nothing
          | otherwise -> do
              -- A kind argument can also be equal by a kind equality
              -- of the givens, which has no evidence (see
              -- 'givenKindProof'). The closure tries this rule only
              -- when all other rules fail. A proof that a projection
              -- of a given gives must take precedence, because the
              -- System FC lint checks the kinds of its endpoints.
              --
              -- The rewrite uses the equalities that
              -- 'Aihc.Tc.Kind.refineGivenKind' uses: a given equality
              -- of kind variables, as @k ~ (a -> r)@ of a GADT match,
              -- also equates two kinds.
              let lenient = KindContext kinds kindEnv (Just (rewriteGivenKind kindRewrites))
              (lenientClosed, lenientComponents, _) <- closeWithProjections lenient Nothing expandedVertices expandedClosed
              pure (connectedProof lenientClosed lenientComponents left right)
    -- Add the family reductions of the vertices to the closed graph, and
    -- close it again.
    --
    -- The closure can find an equality of a variable that no given
    -- states as written. A GADT match gives @L r ~ L (M t)@, and the
    -- closure takes it apart to @r ~ M t@. Such an equality also rewrites
    -- a family argument: @Snd r@ becomes @Snd (M t)@, which reduces to
    -- @t@.
    --
    -- A reduction can give a new equality of this type, and the new
    -- equality can then let a different family application reduce. In
    -- @matrixMatrix@ of @lapack@, the given @MultipliedStrip lowerA lowerB
    -- ~ lowerC@ and a GADT match give @lowerC ~ Bands Zero@ only after a
    -- reduction. Only then does @PackingByStrip lowerC upperC measC pack@
    -- reduce. Thus the expansion starts again while it finds a new
    -- variable that is equal to a type without a family, up to
    -- 'expansionRounds' times. The expansion stops early when it connects
    -- the target, if there is one. The result has the components of the
    -- graph and the proof of the target.
    expand context target rounds previous initial vertices closed closedComponents = do
      family <- isTypeFamilyTyCon
      let -- The vertices that have an edge, with their numbers and roots.
          rooted = [(vertex, number, root) | vertex <- vertices, Just number <- [numberOfType closedComponents vertex], Just root <- [rootOfNumber closedComponents number]]
          -- The vertices that are not variables, by the roots of their
          -- components. Only a vertex in the component of a variable can be
          -- equal to it.
          byRoot = Map.fromListWith (flip (<>)) [(root, [(other, number)]) | (other, number, root) <- rooted, not (isVariable other)]
          -- The search of 'reduceRewritten' uses each equality in the two
          -- directions. Thus an equality that a given already states, in
          -- either direction, is not derived again. In @matrixMatrix@ of
          -- @lapack@, one component holds @lowerC@ and many givens such as
          -- @MultipliedStrip lowerA lowerB ~ lowerC@. The repeats made the
          -- search too slow.
          --
          -- All the types in a component are equal. When a variable is
          -- equal to a type without a family, one rule to the smallest such
          -- type is sufficient. Otherwise, the rules go only to the types of
          -- the first expansion. Each expansion adds new reduced forms, and
          -- a rule to each of them made the rules grow fast.
          --
          -- Two such types can have the same size, but different kind
          -- arguments. The GADT matches of @handle@ in @lsp@ give @m ~
          -- 'Custom \@CS \@t s@ and @t ~ 'Not@. Then @m@ is also equal to
          -- @'Custom \@CS \@'Not s@. Only the second type lets @Handler
          -- \@CS \@t m@ reduce, because the rewrite of @m@ does not change
          -- the kind arguments. Thus the rule goes to the type with the
          -- fewest type variables, kind arguments included.
          --
          -- A variable can also be equal to a constructor application that
          -- holds a stuck family application. In @matrixMatrix@ of
          -- @lapack@, @lowerC@ is equal to @Bands (sub :+: sub2)@, and the
          -- same is true for @upperC@. A family equation matches the
          -- constructor, thus @PackingByStrip lowerC upperC measC pack@
          -- reduces. Without a rule to this type, the search rewrites each
          -- variable through its given and the arguments of that given,
          -- and 'rewriteDepth' is too small for two variables.
          --
          -- Such a rule could put in a variable that a different rule
          -- rewrites. Each such chain makes the types larger. The givens
          -- @s ~ Eval (IncAt 0 st)@ and @st ~ Eval (SetDims ds ls s)@ of
          -- @harpie@ gave types that filled the memory. Thus a variable
          -- gets the rule only when the type mentions no variable that is
          -- itself equal to a type that is not a variable. No other rule
          -- can then rewrite a variable of the type.
          --
          -- The search finds the reduction without the rule when a family
          -- application mentions only one such variable. Thus the rule goes
          -- only to the variables that one family application of the first
          -- expansion mentions together. Each rule makes the search slower.
          stated = Set.fromList (concat [[(KindedShape a, KindedShape b), (KindedShape b, KindedShape a)] | (a, b, _) <- equalities])
          equalTypes =
            [ (variable, equal, plain)
            | (variable@(TcTyVar _), variableNumber, root) <- rooted,
              let equal =
                    [ (other, proof)
                    | (other, number) <- Map.findWithDefault [] root byRoot,
                      Just proof <- [numberProof closedComponents variableNumber number]
                    ]
                  plain = [candidate | candidate@(other, _) <- equal, not (mentionsFamily family other)]
            ]
          smallest = List.minimumBy (comparing (\(other, _) -> (Map.size (subterms other), length (typeVariableUniques other))))
          notStated (variable, other, _) = not (Set.member (KindedShape variable, KindedShape other) stated)
          derived =
            filter notStated $
              [ (variable, other, proof)
              | (variable, equal, plain) <- equalTypes,
                (other, proof) <- case plain of
                  [] -> [candidate | candidate@(other, _) <- equal, Set.member (KindedShape other) initial]
                  _ -> [smallest plain]
              ]
                <> [rule | rule@(_, other, _) <- headedRules, not (Set.member (KindedShape other) initial)]
          -- The rules to a type with a constructor at its head.
          headedRules = [rule | (unique, rule) <- headedCandidates, Set.member unique together]
          headedCandidates =
            [ (tvUnique tyVar, (variable, other, proof))
            | (variable@(TcTyVar tyVar), equal, []) <- equalTypes,
              candidates@(_ : _) <- [[candidate | candidate@(other, _) <- equal, not (familyHead family other), not (any (`Set.member` rewritten) (typeVariableUniques other))]],
              let (other, proof) = smallest candidates
            ]
          together =
            Set.unions
              [ mentioned
              | not (null (drop 1 headedCandidates)),
                vertex <- vertices,
                familyHead family vertex,
                Set.member (KindedShape vertex) initial,
                let mentioned = Set.intersection headedVariables (Set.fromList (typeVariableUniques vertex)),
                Set.size mentioned > 1
              ]
          headedVariables = Set.fromList (map fst headedCandidates)
          rewritten = Set.fromList [tvUnique tyVar | (TcTyVar tyVar, _ : _, _) <- equalTypes]
          -- One variable stands for all the variables that are equal to it.
          -- A family equation can name a variable two times, as @F (a ': as)
          -- ('S \@a i)@ does. Two GADT matches then give the two places
          -- different variables that only a projection of the givens makes
          -- equal. The variable with the smallest unique comes from the
          -- outermost scope, thus the kinds of the other terms can name it.
          -- A variable that is equal to a type without a family has a rule
          -- to that type instead.
          representatives =
            [ (variable, representative, proof)
            | members <- Map.elems (Map.fromListWith (flip (<>)) [(root, [(tvUnique tyVar, (vertex, number))]) | (vertex@(TcTyVar tyVar), number, root) <- rooted, not (Set.member (KindedShape vertex, True) plainVariables)]),
              let (smallestUnique, (representative, representativeNumber)) = List.minimumBy (comparing fst) members,
              (memberUnique, (variable, number)) <- members,
              memberUnique /= smallestUnique,
              Just proof <- [numberProof closedComponents number representativeNumber]
            ]
          -- The variables that are equal to a type without a family, or to
          -- a type with a constructor at its head. Only a new such variable
          -- can let a different family application reduce in the next
          -- expansion. The flag tells which type the variable has, because
          -- a type without a family can replace the other one.
          plainVariables =
            Set.fromList $
              [(KindedShape variable, True) | (variable, _, _ : _) <- equalTypes]
                <> [(KindedShape variable, False) | (variable, _, _) <- headedRules]
          isVariable ty = case ty of
            TcTyVar _ -> True
            _ -> False
      if rounds <= 0 || maybe False (plainVariables `Set.isSubsetOf`) previous
        then pure (vertices, closed, closedComponents, Nothing)
        else do
          -- The reductions of a subterm depend only on the rules and the
          -- subterm. Without meta variables, they are the same for each
          -- wanted that the solver proves from these givens.
          let rules = equalities <> derived
              cacheable = not (any (\(a, b, _) -> typeMentionsMeta a || typeMentionsMeta b) rules)
              usedRules = rules <> representatives
          known <- if cacheable then lookupGivenReductions usedRules else pure Map.empty
          -- A later expansion can give a new reduction only to a vertex
          -- that mentions a new variable of 'plainVariables'. The graph
          -- has the reductions of the other vertices already.
          --
          -- A later expansion also searches only the vertices of the
          -- givens and of the wanted, not the reduced forms that an
          -- earlier expansion added. A cycle of givens such as @s ~ Eval
          -- (IncAt 0 st)@ and @st ~ Eval (SetDims ds ls s)@ of @harpie@
          -- gives many large reduced forms. The search of each of them
          -- gave more and larger forms, and the type check did not stop.
          let searched = case previous of
                Nothing -> vertices
                Just before ->
                  let new = Set.map fst (plainVariables `Set.difference` before)
                   in [vertex | vertex <- vertices, Set.member (KindedShape vertex) initial, any (`Set.member` new) (Map.keys (subterms vertex))]
              missing = [vertex | vertex <- searched, not (Map.member (Exact vertex) known)]
          (found, conflict) <-
            if null missing
              then pure ([], False)
              else observingKindConflict $ do
                reduceVertex <- reduceRewritten rules representatives
                traverse (\vertex -> (vertex,) . distinctEqualities <$> reduceVertex vertex) missing
          when (cacheable && not conflict) $
            recordGivenReductions usedRules (Map.fromList [(Exact vertex, reduced) | (vertex, reduced) <- found, not (typeMentionsMeta vertex)])
          let reductions = concat (mapMaybe ((`Map.lookup` known) . Exact) searched) <> concatMap snd found
          let expanded = List.foldl' addGiven closed reductions
              expandedVertices = Map.elems (Map.unions (map subterms (vertices <> concat [[a, b] | (a, b, _) <- reductions])))
          (expandedClosed, expandedComponents, _) <- closeWithProjections context Nothing expandedVertices expanded
          case target >>= \(targetLeft, targetRight) -> connectedProof expandedClosed expandedComponents targetLeft targetRight of
            Just proof -> pure (expandedVertices, expandedClosed, expandedComponents, Just proof)
            Nothing -> expand context target (rounds - 1) (Just plainVariables) initial expandedVertices expandedClosed expandedComponents
    -- A projection only adds an edge when its two outer types are
    -- connected, and most pairs of vertices never are. Thus the
    -- projections of a pair are made only when the closure connects the
    -- pair, and the closure runs again with them. The result is the same
    -- as with the projections of all pairs, without the cost of each pair.
    -- The result is the closed graph and its components.
    --
    -- The function part of a projection can be a type that no vertex has, as
    -- the @(->) b@ of @f a ~ (b -> c)@. A second equality @g x ~ f@ then
    -- connects two applications that split again, @g x ~ (->) b@. Thus such
    -- a part becomes a vertex, and the closure runs again. Each new vertex is
    -- a shorter application of an old one, so the closure stops.
    --
    -- The closure can continue from a closure that has the first vertices of
    -- the list. That closure already has the projections of two of its
    -- vertices that it connects.
    --
    -- The result also has the vertices with the new parts.
    closeWithProjections context earlier initialVertices = close initialVertices []
      where
        earlierRoots = case earlier of
          Nothing -> IntMap.empty
          Just closure ->
            IntMap.fromList
              [ (index, root)
              | (index, ty) <- zip [0 :: Int ..] (givenClosureVertices closure),
                Just number <- [numberOfType (givenClosureComponents closure) ty],
                Just root <- [rootOfNumber (givenClosureComponents closure) number]
              ]
        projectedEarlier first second = case (IntMap.lookup first earlierRoots, IntMap.lookup second earlierRoots) of
          (Just leftRoot, Just rightRoot) -> leftRoot == rightRoot
          _ -> False
        close graphVertices before current = do
          splitting <- IntSet.fromList . map fst <$> filterM (\(_, ty) -> isApplicationSplit ty ty) (zip [0 :: Int ..] graphVertices)
          -- Each vertex, each part of a vertex, and each kind argument gets
          -- its number one time. The rounds use only the numbers.
          let (numberedStart, shapes) = List.mapAccumL numberVertex current graphVertices
          (result, projections) <- closeWithSplits graphVertices shapes splitting before numberedStart
          let known = Set.fromList (map KindedShape graphVertices)
              parts = Map.fromList [(KindedShape part, part) | (_, _, _, left', right') <- projections, part <- [left', right'], isApplicationPart part, not (Set.member (KindedShape part) known)]
          if Map.null parts then pure (fst result, snd result, graphVertices) else close (graphVertices <> Map.elems parts) projections (fst result)
        isApplicationPart ty = case ty of
          TcAppTy {} -> True
          TcTyConApp _ _ (_ : _) -> True
          _ -> False
        numberVertex graph ty = (graph'', (number, shape))
          where
            (graph', number) = numberType graph ty
            (graph'', shape) = case ty of
              TcAppTy {} -> (graph', FreeProjection)
              TcTyConApp tyCon kindArguments arguments
                | null kindArguments || not (null arguments) ->
                    let (withArguments, argumentNumbers) = List.mapAccumL numberType graph' arguments
                        (withKinds, kindNumbers) = List.mapAccumL numberType withArguments kindArguments
                     in (withKinds, HeadedProjection (tyCon, length arguments) argumentNumbers kindNumbers)
              TcFunTy argument result -> ArrowProjection <$> List.mapAccumL numberType graph' [argument, result]
              _ -> (graph', NoProjection)
        closeWithSplits graphVertices shapes splitting = go Set.empty
          where
            closing = closingVertices graphVertices (map fst shapes)
            numberedVertices =
              [ (index, number, if IntSet.member index splitting then FreeProjection else shape)
              | (index, (number, shape)) <- zip [0 :: Int ..] shapes
              ]
            indexed = IntMap.fromList (zip [0 ..] graphVertices)
            go done projections current = do
              let (closed, found) = closeGraph context closing projections current
                  rootOf = rootOfNumber found
                  groups =
                    Map.elems
                      ( Map.fromListWith
                          (flip (<>))
                          [(root, [(index, shape)]) | (index, number, shape) <- numberedVertices, Just root <- [rootOf number]]
                      )
                  fresh =
                    [ ((leftIndex, rightIndex), (indexed IntMap.! leftIndex, indexed IntMap.! rightIndex))
                    | group <- groups,
                      (leftIndex, rightIndex) <- Set.toAscList (Set.fromList (projectable group)),
                      not (Set.member (leftIndex, rightIndex) done),
                      not (projectedEarlier leftIndex rightIndex)
                    ]
                  -- The pairs of one component whose projections can add an
                  -- edge. 'projection' gives nothing for the other pairs.
                  -- A pair of two applications of one constructor, with
                  -- connected arguments and the same kind arguments, gives
                  -- only projections that are connected already. In
                  -- @matrixMatrix@ of @lapack@, one component has more than
                  -- a thousand vertices, and almost all pairs are of this
                  -- type.
                  projectable group =
                    let free = [index | (index, FreeProjection) <- group]
                        headed = [index | (index, HeadedProjection {}) <- group] <> [index | (index, ArrowProjection {}) <- group]
                        byKey = Map.elems (Map.fromListWith (flip (<>)) [(key, [((map part arguments, kinds), index)]) | (index, HeadedProjection key arguments kinds) <- group])
                        arrows = [[((map part parts, []), index) | (index, ArrowProjection parts) <- group]]
                        crossPairs members =
                          let buckets = Map.elems (Map.fromListWith (flip (<>)) [(signature, [index]) | (signature, index) <- members])
                           in [(min a b, max a b) | bucket : rest <- List.tails buckets, a <- bucket, b <- concat rest]
                     in [(min a b, max a b) | a <- free, b <- free <> headed, a /= b]
                          <> concatMap crossPairs (byKey <> arrows)
                  part number = maybe (Left number) Right (rootOf number)
              if null fresh
                then pure ((closed, found), projections)
                else do
                  new <- concat <$> traverse (projection . snd) fresh
                  go (List.foldl' (flip Set.insert) done (map fst fresh)) (projections <> new) closed
    projection (a, b) = case (a, b) of
      -- A family application with extra arguments splits as an
      -- application, as 'isApplicationSplit' tells.
      (TcTyCon {}, TcTyCon {}) -> do
        split <- isApplicationSplit a b
        if split then projectSplit a b else project a b
      (TcFunTy {}, TcFunTy {}) -> project a b
      (TcAppTy {}, TcAppTy {}) -> projectSplit a b
      (TcAppTy {}, TcFunTy {}) -> projectSplit a b
      (TcFunTy {}, TcAppTy {}) -> projectSplit a b
      (TcAppTy {}, TcTyCon {}) -> projectSplit a b
      (TcTyCon {}, TcAppTy {}) -> projectSplit a b
      _ -> pure []
    project a b = do
      children <- decomposeNominalEquality a b
      pure [(a, b, NthCo index, x, y) | pairs <- maybe [] pure children, (index, (x, y)) <- zip [0 ..] (reverse pairs)]
    -- A family application does not split.
    projectSplit a b = do
      children <- decomposeNominalEquality a b
      case children of
        Just [functions, arguments] -> map (\(x, y, project') -> (a, b, project', x, y)) <$> projectApplication sameType functions arguments
        _ -> pure []
    addGiven graph (a, b, proof) = addProof a b proof graph

-- | The meta variables of a type at rigid positions. A position is rigid
-- when the path from the root to it passes only through function arrows,
-- applications of data types, newtypes, and classes, and applications of a
-- type to one argument, as @p a@.
--
-- An unsolved meta variable that no given mentions is a vertex with no
-- edge in the congruence graph. No given equality, rewrite, or reduction
-- can replace it at a rigid position. Thus a type that holds it at a rigid
-- position is equal only to a type that mentions it too. The wanted @m ~
-- Eval (SlicesOk ds os ls s)@ of @harpie@ has no proof from the givens.
-- Without this test, each such wanted reduces all subterms of the givens
-- again.
--
-- A data family is injective, thus its applications are rigid too.
--
-- The second result has the type family applications at rigid positions
-- whose arguments are all meta variables, each with the meta variables.
-- When all the arguments are open, no given mentions them, and the
-- application does not reduce, no given can rewrite the application. Then
-- a meta variable that the other side does not mention makes it a vertex
-- with no edge too. A given that mentions an argument can rewrite it, and
-- then the application can reduce. In @matrixMatrix@ of
-- @lapack@, the solver tries the wanted @Plain ?pack ... ?width ~ Mosaic
-- Packed NoMirror Upper height@ before the unification of the meta
-- variables.
rigidMetas :: (TyCon -> Bool) -> (TyCon -> Bool) -> TcType -> ([Unique], [(TcType, [Unique])])
rigidMetas rigid family ty =
  case ty of
    TcMetaTv unique -> ([unique], [])
    TcTyConApp tyCon kindArguments arguments
      | rigid tyCon -> foldMap (rigidMetas rigid family) arguments
      | family tyCon,
        Just metas <- traverse metaOf arguments,
        not (null metas),
        null (concatMap typeVariableUniques kindArguments) ->
          ([], [(ty, metas)])
    TcFunTy argument result -> rigidMetas rigid family argument <> rigidMetas rigid family result
    TcAppTy function argument -> rigidMetas rigid family function <> rigidMetas rigid family argument
    _ -> ([], [])
  where
    metaOf argument = case argument of
      TcMetaTv unique -> Just unique
      _ -> Nothing

-- | Whether a type mentions a meta variable at any position.
typeMentionsMetaUnique :: Unique -> TcType -> Bool
typeMentionsMetaUnique unique = go
  where
    go ty = case ty of
      TcMetaTv other -> other == unique
      TcQualTy {} -> True
      _ -> anyTypePart (const False) go ty

-- | The result of a rewrite of the arguments of a constructor application,
-- and its proof.
--
-- A rewrite of an argument can change its kind, as the given @m ~
-- 'Method_X@ does for @m :: Method f t@. The kind arguments that the
-- arguments give then change too, as the @t@ of @TMessage \@f \@t m@, and
-- they need a proof. The proof comes from a given kind equality, as
-- @Method f t ~ Method f 'Notification@, or from one of its arguments.
-- An application that keeps its kind arguments gets the kind arguments
-- that the rewritten arguments give. A kind argument that the arguments
-- do not give, as a kind that only the result kind has, stays.
--
-- The caller gives the prover of two kinds. The rewrite fails if the prover
-- does not prove two kind arguments equal.
rewriteTyConArguments :: (MonadPlus f) => KindContext -> (TcType -> TcType -> f Coercion) -> TyCon -> [TcType] -> [TcType] -> [TcType] -> [Coercion] -> f (TcType, Coercion)
rewriteTyConArguments context proveKind constructor kindArguments arguments rewritten proofs
  | tyConKeepsKindArguments constructor && not (null kindArguments) =
      carriedKinds <|> argumentKinds
  | otherwise =
      bareKinds
  where
    rewrittenKinds = rewrittenKindArguments context constructor kindArguments rewritten
    -- The left side of each proof is the kind argument that the
    -- application carries. The arguments before the rewrite do not always
    -- give it. In @HeadLoT \@k \@Type ts@, the given @LoT k' ~ LoT (k ->
    -- Type)@ can relate the kind of the tail @ts :: LoT k'@ to the kind
    -- that @HeadLoT@ needs.
    carriedKinds = do
      kindProofs <- zipWithM proveKind kindArguments rewrittenKinds
      pure (TcTyConApp constructor rewrittenKinds rewritten, tyConAppCongruence constructor arguments proofs kindProofs)
    argumentKinds = do
      kindProofs <- kindArgumentProofs context proveKind constructor arguments rewritten
      if null kindProofs
        then pure (keepKindArguments constructor kindArguments arguments rewritten proofs)
        else do
          guard (length kindProofs == length kindArguments)
          pure (TcTyConApp constructor rewrittenKinds rewritten, tyConAppCongruence constructor arguments proofs (zipWith carriedProof kindArguments kindProofs))
    bareKinds = do
      kindProofs <- kindArgumentProofs context proveKind constructor arguments rewritten
      pure $
        if null kindProofs
          then keepKindArguments constructor kindArguments arguments rewritten proofs
          else (TcTyConApp constructor [] rewritten, TyConAppCo constructor arguments proofs kindProofs)
    -- A reflexive kind proof keeps the kind that the application carries.
    -- A kind argument that no side determines gets the proof 'Refl' of the
    -- scheme binder, and 'rewrittenKindArguments' keeps the carried kind.
    carriedProof carried proof =
      case proof of
        Refl {} -> Refl carried
        _ -> proof

-- | The rewritten application with the kind arguments that it had, and
-- with reflexive proofs for them. 'reduceRewrittenWith' also uses it if a
-- kind proof is missing. Its rules can lack the kind equality, as a rewrite
-- of a dictionary with the family rules alone.
keepKindArguments :: TyCon -> [TcType] -> [TcType] -> [TcType] -> [Coercion] -> (TcType, Coercion)
keepKindArguments constructor kindArguments arguments rewritten proofs =
  (TcTyConApp constructor kindArguments rewritten, tyConAppCongruence constructor arguments proofs (map Refl kindArguments))

-- | Rewrite the kind arguments that an application carries. The arguments
-- are the rewrite, the application and the proof of the rewrites before.
--
-- A family equation and an instance head also compare these kind arguments.
-- The visible arguments do not always give them. The promoted @'IZ \@a
-- \@as@ of @IZ :: Index (a ': as) a@ has no visible argument. The kind of
-- a variable can also give a kind argument, as the @as@ of @'IS \@b \@as
-- i@ for @i :: Index as a@. No rule rewrites the kind of a variable.
rewriteCarriedKinds :: (Applicative f) => (TcType -> f (TcType, Coercion)) -> (TcType, Coercion) -> f (TcType, Coercion)
rewriteCarriedKinds rewrite (current, before) =
  case current of
    TcTyConApp constructor kindArguments@(_ : _) arguments
      | tyConKeepsKindArguments constructor ->
          withKinds constructor kindArguments arguments <$> mapAndUnzipM rewrite kindArguments
    _ -> pure (current, before)
  where
    withKinds constructor kindArguments arguments (rewritten, proofs)
      | and (zipWith sameType rewritten kindArguments) = (current, before)
      | otherwise =
          ( TcTyConApp constructor rewritten arguments,
            before `andThen` tyConAppCongruence constructor arguments (map Refl arguments) proofs
          )
    andThen first second =
      case first of
        Refl _ -> second
        _ -> Trans first second

-- | A proof that two kinds are equal, from the rules and their parts.
proveKindWithRules :: KindContext -> [(TcType, TcType, Coercion)] -> TcType -> TcType -> Maybe Coercion
proveKindWithRules context rules = proveKind
  where
    proveKind left right
      | sameType left right = Just (Refl left)
      | otherwise = provenKind left right <|> congruentKind left right
    -- The two kinds can differ only in their parts. With the given @LoT k
    -- ~ LoT Type@, the kind @Type -> k@ is equal to @Type -> Type@, and no
    -- given has these two kinds.
    congruentKind left right =
      case (left, right) of
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          FunCo <$> proveKind leftArgument rightArgument <*> proveKind leftResult rightResult
        (TcTyCon leftCon leftArgs, TcTyCon rightCon rightArgs)
          | leftCon == rightCon,
            length leftArgs == length rightArgs ->
              tyConAppCongruence leftCon leftArgs
                <$> zipWithM proveKind leftArgs rightArgs
                <*> kindArgumentProofs context proveKind leftCon leftArgs rightArgs
        _ -> Nothing
    provenKind left right =
      listToMaybe [proof | (a, b, proof) <- concatMap kindParts both, sameType a left, sameType b right]
    -- An equality and the equalities of its parts. The given @LoT (k ->
    -- Type) ~ LoT (k -> k')@ gives @Type ~ k'@ from its second level.
    kindParts equality@(a, b, proof) =
      equality : case (a, b) of
        (TcTyCon leftCon leftArgs, TcTyCon rightCon rightArgs)
          | leftCon == rightCon,
            length leftArgs == length rightArgs ->
              projections proof (zip leftArgs rightArgs)
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          projections proof [(leftArgument, rightArgument), (leftResult, rightResult)]
        _ -> []
    projections proof pairs =
      concat [kindParts (a, b, NthCo index proof) | (index, (a, b)) <- zip [0 ..] (reverse pairs)]
    both = rules <> [(b, a, Sym proof) | (a, b, proof) <- rules]

-- | The kinds of the current module, for a strict proof of kind arguments.
currentKindContext :: TcM KindContext
currentKindContext = do
  kinds <- getKinds
  kindEnv <- getKindLookup
  pure (KindContext kinds kindEnv Nothing)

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

-- | The variables that each type with the same form as this type has. Two
-- types can have the same form, but different kinds of their variables.
-- Thus the variables of a kind do not count.
requiredVariables :: TcType -> IntSet.IntSet
requiredVariables ty = case ty of
  TcTyVar tyVar -> let Unique key = tvUnique tyVar in IntSet.singleton key
  TcTyConApp _ _ arguments -> IntSet.unions (map requiredVariables arguments)
  TcFunTy argument result -> IntSet.union (requiredVariables argument) (requiredVariables result)
  TcAppTy function argument -> IntSet.union (requiredVariables function) (requiredVariables argument)
  _ -> IntSet.empty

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

-- | Whether the head of a type, under its applications, is a type family.
familyHead :: (TyCon -> Bool) -> TcType -> Bool
familyHead family ty = case ty of
  TcTyConApp tyCon _ _ -> family tyCon
  TcAppTy function _ -> familyHead family function
  _ -> False

-- | Whether a type mentions a type family constructor in a position that
-- family reduction examines. A qualified type can hold a family in a
-- predicate, so it counts as a mention.
mentionsFamily :: (TyCon -> Bool) -> TcType -> Bool
mentionsFamily family = go
  where
    go ty = case ty of
      TcTyConApp tyCon _ arguments -> family tyCon || any go arguments
      TcQualTy {} -> True
      _ -> anyTypePart (const False) go ty

-- | The types that occur in the arguments of the type family applications
-- of a type. The kind arguments of a type in that position count too,
-- because a family equation compares them. The result is 'Nothing' for a
-- type with a qualified type, because each type can then occur.
familyArgumentTypes :: (TyCon -> Bool) -> TcType -> Maybe [TcType]
familyArgumentTypes family = outside []
  where
    outside found ty = case ty of
      TcTyConApp tyCon _ arguments
        | family tyCon -> foldM inside found arguments
        | otherwise -> foldM outside found arguments
      TcFunTy argument result -> outside found argument >>= (`outside` result)
      TcAppTy function argument -> outside found function >>= (`outside` argument)
      TcForAllTy _ body -> outside found body
      TcQualTy {} -> Nothing
      _ -> Just found
    inside found ty = case ty of
      TcTyConApp _ kindArguments arguments -> foldM inside (ty : found) kindArguments >>= \found' -> foldM inside found' arguments
      TcFunTy argument result -> inside (ty : found) argument >>= (`inside` result)
      TcAppTy function argument -> inside (ty : found) function >>= (`inside` argument)
      TcForAllTy _ body -> inside (ty : found) body
      TcQualTy {} -> Nothing
      _ -> Just (ty : found)

-- | Whether a type occurs as the function of an application in another
-- type, or as a proper prefix of a constructor application.
occursApplied :: TcType -> TcType -> Bool
occursApplied needle = go
  where
    go ty = case ty of
      TcAppTy function argument -> sameType needle function || go function || go argument
      TcTyConApp constructor kindArguments arguments ->
        isJust (applicationPrefix needle constructor kindArguments arguments)
          || any go arguments
      TcFunTy argument result -> go argument || go result
      TcForAllTy _ body -> go body
      TcQualTy {} -> True
      _ -> False

-- | A rule whose left side is a proper prefix of an application. The
-- family @V@ has arity one, and @V t Int@ is the application of @V t@ to
-- @Int@. Thus the given @V t ~ P@ rewrites @V t Int@ to @P Int@. The
-- result gives the right side of the rule, its proof, and the arguments
-- after the prefix. The rule with the shortest prefix comes first.
rewriteApplicationPrefix :: [(TcType, TcType, Coercion)] -> TyCon -> [TcType] -> [TcType] -> Maybe (TcType, Coercion, [TcType])
rewriteApplicationPrefix rules constructor kindArguments arguments =
  case List.sortOn fst matches of
    (count, (to, proof)) : _ -> Just (to, proof, drop count arguments)
    [] -> Nothing
  where
    matches =
      [ (count, (to, proof))
      | (from, to, proof) <- rules,
        Just count <- [applicationPrefix from constructor kindArguments arguments]
      ]

-- | The number of arguments in the proper prefix of an application that is
-- equal to a type. A family without parameters, as @type family F :: Type
-- -> Type@, is a prefix of @F Int@ with no arguments.
--
-- This is the only test for such an occurrence. The rewrite and the search
-- for the left side of a rule must agree. If not, a set of rules looks
-- complete, but a rule still rewrites the left side of another one.
applicationPrefix :: TcType -> TyCon -> [TcType] -> [TcType] -> Maybe Int
applicationPrefix from constructor kindArguments arguments =
  case from of
    TcTyConApp fromConstructor fromKinds fromArguments
      | let count = length fromArguments,
        fromConstructor == constructor,
        count < length arguments,
        TcTyConApp _ prefixKinds _ <- prefix count,
        sameType from (prefix count),
        -- 'sameType' takes a bare constructor at each kind. A rule for
        -- @ApplyTyCon \@k \@Type \@Type@ must not rewrite @ApplyTyCon \@k
        -- \@Type \@r f@, so the kind arguments agree when both have them.
        all (uncurry sameType) (pairedKindArguments fromKinds prefixKinds) ->
          Just count
    _ -> Nothing
  where
    prefix count = TcTyConApp constructor kindArguments (take count arguments)

-- | The largest number of expansions of the congruence graph with family
-- reductions for one wanted. See 'proveFromEqualitiesDirect'.
expansionRounds :: Int
expansionRounds = 3

-- | The largest number of given rewrites in one chain of
-- 'reduceRewritten'.
rewriteDepth :: Int
rewriteDepth = 3

-- | The size of a type that stops the passes of 'reduceRewrittenWith' that
-- apply the rules for the variables one after the other.
chainedTypeSize :: Int
chainedTypeSize = 1000

-- | Whether a type has more parts than a number. The walk stops at that
-- number.
typeLargerThan :: Int -> TcType -> Bool
typeLargerThan limit ty = walk limit [ty] < 0
  where
    walk count types
      | count < 0 = count
      | otherwise = case types of
          [] -> count
          first : rest -> walk (count - 1) (foldMapTypeParts (const []) pure first <> rest)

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

-- | How many times one chain of superclasses can have the same class. GHC
-- uses the same number for givens (@-fgivens-expansion-fuel@).
superClassFuel :: Int
superClassFuel = 3

-- | Whether a search through the superclasses of a given can enter the
-- class. The list has the classes on the path to it. A class can be its own
-- superclass, so the path has each class at most 'superClassFuel' times.
mayExpandClass :: [TyCon] -> TyCon -> Bool
mayExpandClass visited tyCon = length (filter (== tyCon) visited) < superClassFuel

-- | The path of 'mayExpandClass' for the superclasses of the class. The
-- parts of a constraint tuple are smaller than the tuple, so a tuple does
-- not count.
expandedClasses :: TcKinds -> TyCon -> [TyCon] -> [TyCon]
expandedClasses kinds tyCon visited
  | isConstraintTupleTyCon kinds tyCon = visited
  | otherwise = tyCon : visited

-- | Whether each superclass of the class, at each depth, is a class with
-- a known type constructor. Such a class gives no equality and no stuck
-- constraint for any arguments, so the search of its superclasses can
-- stop. Most classes are of this type.
--
-- A superclass with an equality, a type family, or a type variable as its
-- head is not plain. The substitution of the class arguments can change
-- the form of such a superclass. The substitution does not change the form
-- of a class with a known type constructor, a quantified constraint, or an
-- implicit parameter.
--
-- The table of the current declaration keeps the answer for each class.
plainSuperClasses :: TcKinds -> TyCon -> ClassInfo -> TcM Bool
plainSuperClasses kinds tyCon info = do
  cached <- lookupPlainSuperClasses tyCon
  case cached of
    Just plain -> pure plain
    Nothing -> do
      plain <- onlyPlainSuperClasses kinds [tyCon] info
      recordPlainSuperClasses tyCon plain
      pure plain

-- | 'plainSuperClasses' without the table. The list has the classes that
-- the search already visited, because a superclass can refer back to its
-- class.
onlyPlainSuperClasses :: TcKinds -> [TyCon] -> ClassInfo -> TcM Bool
onlyPlainSuperClasses kinds visited info = allM plainSuperClass (ciSuperClassTypes info)
  where
    plainSuperClass declared =
      case constraintTypeToPred kinds declared of
        Just (ClassPred tyCon arguments)
          | tyCon `elem` visited -> pure True
          | otherwise -> do
              family <- isTypeFamilyApplication (TcTyCon tyCon arguments)
              if family
                then pure False
                else lookupClass tyCon >>= maybe (pure True) (onlyPlainSuperClasses kinds (tyCon : visited))
        Just QuantifiedPred {} -> pure True
        Just IParamPred {} -> pure True
        _ -> pure False

-- | The kinds that congruence needs to find the implicit kind arguments
-- of a type constructor application. The function rewrites a kind with
-- the kind equalities that the givens imply. These equalities have no
-- evidence of their own (see 'Aihc.Tc.Kind.refineGivenKind'). Without
-- the function, each kind argument needs a proof.
data KindContext = KindContext TcKinds KindLookup (Maybe (TcType -> TcType))

-- | The vertices that 'closeGraph' compares. An index is the position of a
-- vertex in the list of the vertices.
data ClosingVertices = ClosingVertices
  { -- | The index of each vertex.
    _closingIndices :: !(Map KindedShape Int),
    -- | The number of each vertex in the graph, by its index.
    _closingNumbers :: !(IntMap.IntMap Int),
    -- | Each vertex with its index and the indices of its parts.
    _closingParts :: !(IntMap.IntMap (TcType, Maybe Int, Maybe (Maybe TyCon, [Maybe Int]), Maybe (Maybe Int, Maybe Int)))
  }

-- | Prepare the vertices, with their numbers in the graph, for all rounds
-- of the closure.
closingVertices :: [TcType] -> [Int] -> ClosingVertices
closingVertices vertices graphNumbers =
  ClosingVertices numbers (IntMap.fromList (zip [0 ..] graphNumbers)) (IntMap.fromList (zip [0 ..] numbered))
  where
    numbers = Map.fromList (zip (map KindedShape vertices) [0 ..])
    number ty = Map.lookup (KindedShape ty) numbers
    -- The parts of a vertex that a congruence proof needs connected: the
    -- arguments of a constructor, and the function and the argument of an
    -- application. These are the only ways 'congruence' can prove a pair.
    -- A part without a number is not a vertex. The test then cannot rule
    -- the pair out, and the full test decides.
    numbered =
      [ (ty, number ty, constructorPart ty, (\(function, argument) -> (number function, number argument)) <$> application ty)
      | ty <- vertices
      ]
    constructorPart ty = (\(tyCon, parts) -> (tyCon, map number parts)) <$> constructorParts ty

-- | The constructor of a vertex and the parts that a congruence proof needs
-- connected. 'Nothing' as the constructor is the function arrow.
constructorParts :: TcType -> Maybe (Maybe TyCon, [TcType])
constructorParts ty = case ty of
  TcFunTy a b -> Just (Nothing, [a, b])
  TcTyCon tyCon arguments -> Just (Just tyCon, arguments)
  -- A bare constructor that keeps its kind arguments, as @Reg \@t@,
  -- has no visible argument. Its kind arguments are its parts. With
  -- the given @t ~ 'Note@, the pair @Reg \@t@ and @Reg \@'Note@ then
  -- gets the congruence test.
  TcKindedTyCon tyCon kindArguments
    | tyConKeepsKindArguments tyCon -> Just (Just tyCon, kindArguments)
  _ -> Nothing

-- | The keys of a vertex. A key needs a number for each part.
keysOfVertex :: ProofGraph -> Components -> TcType -> [VertexKey]
keysOfVertex graph found ty =
  [ConstructorKey (tyConKey <$> tyCon) parts | Just (tyCon, arguments) <- [constructorParts ty], Just parts <- [traverse part arguments]]
    <> [ApplicationKey function argument | Just (functionType, argumentType) <- [application ty], Just function <- [part functionType], Just argument <- [part argumentType]]
  where
    part = vertexPart graph found

-- | The vertices of a closure by their keys. One vertex of each component is
-- sufficient for a key.
vertexKeys :: ProofGraph -> Components -> [TcType] -> VertexKeys
vertexKeys graph found vertices =
  Map.map (map snd . nubOrdOn fst) $
    Map.fromListWith (flip (<>)) [(key, [(vertexPart graph found ty, ty)]) | ty <- vertices, key <- keysOfVertex graph found ty]

-- | Add the subterms of a wanted to a closure of the givens. The parts of a
-- subterm come before the subterm. Thus the key of a subterm tells at one
-- time whether it is congruent to an older vertex.
--
-- The result has the graph, its components, and the new vertices. An edge of
-- the graph is a proof. But the graph can be without a congruence that joins
-- two components of the givens. Thus a failure here does not show that the
-- wanted has no proof.
attachWanted :: KindContext -> GivenClosure -> TcType -> TcType -> (ProofGraph, Components, [TcType])
attachWanted context closure left right = (graph', found', [ty | ty <- reverse new', Set.notMember (KindedShape ty) known])
  where
    (_, graph', found', _, new') =
      attach (attach (Set.empty, givenClosureGraph closure, givenClosureComponents closure, givenClosureKeys closure, []) left) right
    known = Set.fromList (map KindedShape (givenClosureVertices closure))
    attach state@(seen, _, _, _, _) ty
      | Set.member (KindedShape ty) seen = state
      | otherwise = vertex (List.foldl' attach state (vertexChildren ty)) ty
    vertex (seen, graph, found, keys, new) ty
      -- A subterm that a given connects already needs no edge.
      | Just number <- numberOfType found ty,
        isJust (rootOfNumber found number) =
          (seen', graph, found, keys, new)
      | otherwise = case listToMaybe (mapMaybe congruent candidates) of
          Nothing -> (seen', numbered, found, addKeys keys, ty : new)
          Just (other, proof) ->
            let (graphWithEdge, foundWithEdge) = attachVertex ty other proof (numbered, found)
             in (seen', graphWithEdge, foundWithEdge, addKeys keys, ty : new)
      where
        seen' = Set.insert (KindedShape ty) seen
        (numbered, _) = numberType graph ty
        ownKeys = keysOfVertex numbered found ty
        candidates = concat (mapMaybe (`Map.lookup` keys) ownKeys)
        -- The edge goes from the smaller shape to the larger one, as in
        -- 'closeGraph'. Thus both give the same proof.
        congruent other
          | KindedShape other < KindedShape ty = (other,) <$> congruence context prove other ty
          | otherwise = (other,) . mkSym <$> congruence context prove ty other
        prove = connectedProof numbered found
        addKeys table = List.foldl' (\current key -> Map.insertWith (flip (<>)) key [ty] current) table ownKeys

-- | The vertices directly below a vertex. 'subterms' collects the same types.
vertexChildren :: TcType -> [TcType]
vertexChildren ty = openKindArguments ty <> maybe [] (\(function, argument) -> [function, argument]) (application ty)

-- | Add the congruences of the pairs of vertices and the projections until
-- no edge joins two components. A round compares each pair with the
-- components at the start of the round. The edges that a round adds join
-- two components, so the number of rounds is at most the number of
-- vertices. A walk of the graph for each pair was too slow: the givens @a
-- ~ a2, ..., a ~ a9@ of the tuple instances of @Control.Lens.At@ make a
-- dense graph.
--
-- Each round tests each pair, and almost all tests fail. A large type is
-- costly to compare, as in the givens of @harpie@. Thus each vertex gets a
-- number once, and a round first tests the numbers of the parts of a pair.
-- Only a pair whose parts can be connected gets the full congruence test,
-- which makes the proof.
--
-- The result is the closed graph and its components.
closeGraph :: KindContext -> ClosingVertices -> [(TcType, TcType, Coercion -> Coercion, TcType, TcType)] -> ProofGraph -> (ProofGraph, Components)
closeGraph context (ClosingVertices numbers graphNumbers indexed) projections = loop
  where
    number ty = Map.lookup (KindedShape ty) numbers
    constructorTest left right = case (left, right) of
      (Just (Nothing, leftParts), Just (Nothing, rightParts)) -> Just (zip leftParts rightParts)
      (Just (Just leftCon, leftParts), Just (Just rightCon, rightParts))
        | leftCon == rightCon,
          length leftParts == length rightParts ->
            Just (zip leftParts rightParts)
      _ -> Nothing
    applicationTest leftConstructor rightConstructor left right = case (leftConstructor, rightConstructor, left, right) of
      (Just (Nothing, _), Just (Nothing, _), _, _) -> Nothing
      (_, _, Just (leftFunction, leftArgument), Just (rightFunction, rightArgument)) -> Just [(leftFunction, rightFunction), (leftArgument, rightArgument)]
      _ -> Nothing
    numberedProjections =
      [ (projection, number left, number right, number outerLeft, number outerRight)
      | projection@(outerLeft, outerRight, _, left, right) <- projections
      ]
    -- A pair can pass the test only when the two vertices have the same
    -- signature: the same constructor and connected parts, or connected
    -- functions and arguments. Thus a round groups the vertices by their
    -- signatures, and tests only the pairs in a group. A vertex with a
    -- part that has no number is not in all its groups. See 'wildPairs'.
    keyed = IntMap.toList indexed
    -- The vertices with a part that has no number, each with the vertices
    -- that can pass the test with it: the same constructor with the same
    -- number of parts, or two applications. Such a vertex is mostly a
    -- constructor with only kind arguments, as @'[] \@Type@. A test of this
    -- vertex with each vertex was the largest cost of the closure for the
    -- instances of @generics-sop@.
    --
    -- Many such vertices have the same constructor. Thus each vertex has
    -- the key of its set, and 'wildOthers' has each set one time.
    wildPairs =
      [ (index, (fmap constructorHead constructor, isJust application'))
      | (index, (_, _, constructor, application')) <- keyed,
        maybe False (elem Nothing . snd) constructor || maybe False (\(function, argument) -> isNothing function || isNothing argument) application'
      ]
    wildOthers =
      Map.fromList
        [ (key, IntSet.toAscList (IntSet.union (maybe IntSet.empty (\part -> Map.findWithDefault IntSet.empty part byHead) sameHead) (if isApplication then allApplications else IntSet.empty)))
        | (_, key@(sameHead, isApplication)) <- wildPairs
        ]
    constructorHead (constructor, parts) = (fmap tyConKey constructor, length parts)
    byHead = Map.fromListWith IntSet.union [(constructorHead part, IntSet.singleton index) | (index, (_, _, Just part, _)) <- keyed]
    allApplications = IntSet.fromList [index | (index, (_, _, _, Just _)) <- keyed]
    pairsOf rootId =
      let partIds = traverse (fmap rootId)
          constructorKey (_, _, constructorPart', _) = case constructorPart' of
            Just (constructor, parts) -> Just ((\ids -> (fmap tyConKey constructor, ids)) <$> partIds parts)
            Nothing -> Nothing
          applicationKey (_, _, _, application') = case application' of
            Just (function, argument) -> Just ((,) <$> fmap rootId function <*> fmap rootId argument)
            Nothing -> Nothing
          groups key = Map.elems (Map.fromListWith (<>) [(found, [index]) | (index, vertex) <- keyed, Just (Just found) <- [key vertex]])
          -- A pair of two vertices with one root is known to be connected.
          -- Thus a group is split into buckets by root, and only pairs of
          -- different buckets are tested. One edge to an earlier bucket
          -- is sufficient to connect a bucket. Thus each bucket gets a
          -- link: the first pair of the link that is congruent adds an
          -- edge. The link tries the first vertices of the two buckets
          -- first, and then each pair with an earlier bucket. In
          -- @matrixMatrix@ of @lapack@, a closure has about 2000 vertices.
          -- An edge for each congruent pair gave about 70000 edges in one
          -- round, and each edge needed a walk of the graph.
          --
          -- The closure stops when no link adds an edge. Then no pair of
          -- different buckets is congruent, as when each pair is tested.
          -- Thus the components are the same.
          byRoot indices = Map.elems (Map.fromListWith (flip (<>)) [(rootId index, [index]) | index <- indices])
          bucketLinks buckets = case buckets of
            (first : _) : _ ->
              [ (first, start) : [(a, b) | a <- bucket, b <- concat earlier]
              | (earlier, bucket@(start : _)) <- zip (List.inits buckets) buckets,
                not (null earlier)
              ]
            _ -> []
          grouped = concatMap (bucketLinks . byRoot) (groups constructorKey <> groups applicationKey)
          wildBuckets = Map.map (\others -> Map.toList (Map.fromListWith (flip (<>)) [(rootId index, [index]) | index <- others])) wildOthers
          withWild =
            [ [(a, b) | b <- bucket]
            | (a, key) <- wildPairs,
              (root, bucket) <- wildBuckets Map.! key,
              root /= rootId a
            ]
          candidate (a, b) =
            let (left, leftNumber, leftConstructor, leftApplication) = indexed IntMap.! min a b
                (right, rightNumber, rightConstructor, rightApplication) = indexed IntMap.! max a b
             in (left, right, leftNumber, rightNumber, constructorTest leftConstructor rightConstructor, applicationTest leftConstructor rightConstructor leftApplication rightApplication)
       in map (map candidate) (grouped <> withWild)
    loop graph =
      case List.foldl' project (List.foldl' extend (False, graph) (pairsOf rootId)) numberedProjections of
        (False, _) -> (graph, found)
        (True, graph') -> loop graph'
      where
        found = components graph
        roots :: IntMap.IntMap Int
        roots = IntMap.mapMaybe (rootOfNumber found) graphNumbers
        -- Two numbered types are known to be connected when they have the
        -- same root. A type that has no root is connected only to itself,
        -- and gets a negative identifier of its own.
        rootNumbers :: IntMap.IntMap Int
        rootNumbers = IntMap.fromList (zip (IntMap.elems roots) [0 ..])
        rootId index = maybe (-1 - index) (rootNumbers IntMap.!) (IntMap.lookup index roots)
        -- Whether two numbered types can be connected. 'Nothing' is a type
        -- without a number, which the full test decides.
        maybeConnected (Just a, Just b) = knownConnected a b
        maybeConnected _ = True
        knownConnected a b = a == b || Just True == ((==) <$> IntMap.lookup a roots <*> IntMap.lookup b roots)
        bothKnownConnected (Just a) (Just b) = knownConnected a b
        bothKnownConnected _ _ = False
        proof = connectedProof graph found
        project (changed, current) ((outerLeft, outerRight, select, left, right), leftNumber, rightNumber, outerLeftNumber, outerRightNumber)
          | bothKnownConnected leftNumber rightNumber || not (maybeConnected (outerLeftNumber, outerRightNumber)) = (changed, current)
          | connected found left right = (changed, current)
          | otherwise = case proof outerLeft outerRight of
              Nothing -> (changed, current)
              Just outerProof -> (True, addProof left right (select outerProof) current)
        extend (changed, current) link =
          case listToMaybe (mapMaybe congruentPair link) of
            Nothing -> (changed, current)
            Just (left, right, congruent) -> (True, addProof left right congruent current)
        congruentPair (left, right, leftNumber, rightNumber, constructorPairs, applicationPairs)
          | bothKnownConnected leftNumber rightNumber = Nothing
          | not (maybe False (all maybeConnected) constructorPairs || maybe False (all maybeConnected) applicationPairs) = Nothing
          | connected found left right = Nothing
          | otherwise = (left,right,) <$> congruence context proof left right

-- | Congruence permits equality under a family as well as under a data type.
-- This rule does not project equality out of a family application.
congruence :: KindContext -> (TcType -> TcType -> Maybe Coercion) -> TcType -> TcType -> Maybe Coercion
congruence context prove left right =
  case (left, right) of
    (TcFunTy a b, TcFunTy c d) ->
      FunCo <$> prove a c <*> prove b d
    -- Two applications that keep their kind arguments, as the promoted
    -- @'Custom \@t1 s@ and @'Custom \@t2 s@, need a proof of each pair of
    -- kind arguments. The visible arguments do not give them.
    (TcTyConApp leftCon leftKinds leftArgs, TcTyConApp rightCon rightKinds rightArgs)
      | leftCon == rightCon,
        length leftArgs == length rightArgs,
        not (null leftKinds),
        length leftKinds == length rightKinds ->
          -- An application with more arguments than the arity of a
          -- family, as @P (P h) f ~ P h f@, can need the proof of its
          -- prefix @P (P h) ~ P h@. Thus the application congruence is
          -- the second choice, as for a bare constructor.
          ( tyConAppCongruence leftCon leftArgs
              <$> traverse (uncurry prove) (zip leftArgs rightArgs)
              <*> traverse (uncurry keptKindProof) (zip leftKinds rightKinds)
          )
            <|> applicationCongruence
    (TcTyCon leftCon leftArgs, TcTyCon rightCon rightArgs)
      | leftCon == rightCon,
        length leftArgs == length rightArgs ->
          -- Without the proofs of the kind arguments, the application
          -- congruence would also give an ill-kinded coercion.
          case kindArgumentProofs context prove leftCon leftArgs rightArgs of
            Nothing -> Nothing
            Just kindProofs ->
              (tyConAppCongruence leftCon leftArgs <$> traverse (uncurry prove) (zip leftArgs rightArgs) <*> pure kindProofs)
                <|> applicationCongruence
    _ -> applicationCongruence
  where
    KindContext _ _ refineKind = context
    keptKindProof leftKind rightKind
      | sameType leftKind rightKind = Just (Refl leftKind)
      | otherwise = prove leftKind rightKind <|> givenKindProof refineKind leftKind rightKind
    -- A given can equate partial family applications even when their arguments differ.
    applicationCongruence = do
      (leftFunction, leftArgument) <- application left
      (rightFunction, rightArgument) <- application right
      AppCo <$> functionProof leftFunction rightFunction <*> prove leftArgument rightArgument
    -- A bare constructor and the same constructor with its kind arguments
    -- have one shape. The reflexive proof keeps the kind arguments, because
    -- the bare constructor of a partial application, as the @M1@ of @M1 D@,
    -- does not determine them.
    functionProof leftFunction rightFunction =
      case prove leftFunction rightFunction of
        Just (Refl _)
          | TcKindedTyCon {} <- rightFunction -> Just (Refl rightFunction)
        found -> found

-- | Prove the implicit kind arguments of the two sides equal.
--
-- Heterogeneous arguments can give the two sides different kind
-- arguments, as in @a ~~ a@ and @a ~~ b@ with @a :: k0@ and @b :: k1@.
-- A proof of @k0 ~ k1@ from the graph then relates the kind arguments.
-- When the kind arguments are equal, the list is empty.
--
-- Two kind arguments that differ need a proof. Without one, the sides are
-- not proved equal yet: the closure can find the proof later, from a
-- projection of a given. A GADT match gives @Method t ~ Method 'KN@ and
-- @m ~ 'MN@. The proof of @C \@t m ~ C \@'KN 'MN@ then needs @t ~ 'KN@,
-- which the projection of the first given gives. A reflexive kind proof
-- would give an ill-kinded coercion.
kindArgumentProofs :: (Alternative f) => KindContext -> (TcType -> TcType -> f Coercion) -> TyCon -> [TcType] -> [TcType] -> f [Coercion]
kindArgumentProofs (KindContext kinds kindEnv refineKind) prove tyCon leftArgs rightArgs
  | tyConIsMonokinded tyCon = pure []
  | otherwise = case (kindEnv (tyConKey tyCon), kindArguments leftArgs, kindArguments rightArgs) of
    (Just (ForAll quantified _ _), Right leftKinds, Right rightKinds)
      | any (differs leftKinds rightKinds) quantified ->
          traverse (proof leftKinds rightKinds) quantified
    _ -> pure []
  where
    -- The arguments alone do not always determine a kind argument. In
    -- the partial application @M1 (K1 a)@, the kind of @K1 a@ contains
    -- the kind variable of 'K1' itself. A kind that contains such a
    -- variable is not a kind argument, and it gets no proof.
    kindArguments arguments = do
      checked <- typeApplicationKindsWith kinds kindEnv tyCon arguments Nothing
      let open = Set.fromList (concatMap (argumentKindVariablesWith kindEnv) arguments)
          determined kind = not (any (`Set.member` open) (typeVariableUniques kind))
      pure (Map.filter determined (tcInvisibleKindSubstitution checked))
    differs leftKinds rightKinds tyVar =
      case (Map.lookup (tvUnique tyVar) leftKinds, Map.lookup (tvUnique tyVar) rightKinds) of
        (Just leftKind, Just rightKind) -> not (sameType leftKind rightKind)
        _ -> False
    -- A kind argument that only one side determines stays reflexive.
    proof leftKinds rightKinds tyVar =
      case (Map.lookup (tvUnique tyVar) leftKinds, Map.lookup (tvUnique tyVar) rightKinds) of
        (Just leftKind, Just rightKind)
          | sameType leftKind rightKind -> pure (Refl leftKind)
          | otherwise -> prove leftKind rightKind <|> maybe empty pure (givenKindProof refineKind leftKind rightKind)
        (Just leftKind, Nothing) -> pure (Refl leftKind)
        (Nothing, Just rightKind) -> pure (Refl rightKind)
        _ -> pure (Refl (TcTyVar tyVar))

-- | The kind arguments of an application whose arguments a rewrite
-- changed. A kind argument that the new arguments give takes that kind.
-- Another kind argument stays.
rewrittenKindArguments :: KindContext -> TyCon -> [TcType] -> [TcType] -> [TcType]
rewrittenKindArguments _ _ [] _ = []
rewrittenKindArguments (KindContext kinds kindEnv _) tyCon kindArguments arguments =
  case (kindEnv (tyConKey tyCon), typeApplicationKindsWith kinds kindEnv tyCon arguments Nothing) of
    (Just (ForAll quantified _ _), Right checked)
      | length quantified == length kindArguments ->
          let open = Set.fromList (concatMap (argumentKindVariablesWith kindEnv) arguments)
              determined kind = not (any (`Set.member` open) (typeVariableUniques kind))
              given = Map.filter determined (tcInvisibleKindSubstitution checked)
           in zipWith (\tyVar kind -> fromMaybe kind (Map.lookup (tvUnique tyVar) given)) quantified kindArguments
    _ -> kindArguments

-- | A reflexive proof of two kinds that the kind equalities of the givens
-- make equal. The given @v ~~ v'@ with @v :: k -> TYPE rep@ and @v' ::
-- Type -> Type@ gives @k ~ Type@. Thus @Codensity \@k v@ and @Codensity
-- \@Type v'@ are equal, as in the instances of @Control.Monad.Codensity@.
-- The type checker keeps no evidence for such a kind equality.
givenKindProof :: Maybe (TcType -> TcType) -> TcType -> TcType -> Maybe Coercion
givenKindProof refineKind leftKind rightKind = do
  refine <- refineKind
  if sameType (refine leftKind) (refine rightKind) then Just (Refl leftKind) else Nothing

application :: TcType -> Maybe (TcType, TcType)
application ty =
  case ty of
    TcAppTy function argument -> Just (function, argument)
    TcTyConApp tyCon kindArguments arguments
      | not (null arguments) -> Just (TcTyConApp tyCon kindArguments (init arguments), last arguments)
    TcFunTy domain range -> Just (TcAppTy TcArrowTy domain, range)
    _ -> Nothing

-- | The subterms of a type, one representative per shape.
--
-- The kind arguments of a constructor need a proof when they differ. A
-- kind argument that is an application of a constructor to type variables
-- needs a vertex for this proof. In the @'NotDeleted \@(y ': bs) i@ of a
-- family reduction, a projection gives @a ~ y@, and only the congruence of
-- @a ': bs@ and @y ': bs@ then relates the kind argument to the given @bs'
-- ~ (a ': bs)@.
subterms :: TcType -> Map KindedShape TcType
subterms ty = spine ty <> foldMap subterms (openKindArguments ty)
  where
    spine part =
      Map.insert (KindedShape part) part $ case application part of
        Just (function@TcTyConApp {}, argument) -> spine function <> subterms argument
        Just (function, argument) -> subterms function <> subterms argument
        Nothing -> Map.empty

-- | The kind arguments of a type that are applications to type variables.
openKindArguments :: TcType -> [TcType]
openKindArguments ty =
  case ty of
    TcTyConApp _ kindArguments _ -> filter isOpenApplication kindArguments
    _ -> []
  where
    isOpenApplication kind =
      case kind of
        TcTyConApp _ _ (_ : _) -> not (null (typeVariableUniques kind))
        _ -> False

-- | The family applications in the result of a rewrite that the same
-- rewrite must not change. The rewrite goes from a variable to a type.
--
-- A given can name its variable in a family argument of its other side, as
-- @cs ~ Alpha (Opaque cs)@ of @massiv-io@ does. The rewrite of @cs@ also
-- applies to the @cs@ in its result. When @Opaque (Alpha (Opaque cs))@ does
-- not reduce, each rewrite makes the type larger. The solver rewrites each
-- new wanted and each part of a wanted, thus the types grew without an end.
--
-- GHC puts a cycle-breaker variable in the place of @Opaque cs@. Here, the
-- caller keeps @Opaque cs@ as it is. This is only for an application that
-- the rewrite makes larger or gives back. After a rewrite with @ys ~ (Head
-- ys ': Tail ys)@, the application @F ys@ can reduce to a different type.
-- The rewrite must then apply to it.
cycleBreakers :: TcType -> TcType -> TcM [TcType]
cycleBreakers variable result = case variable of
  TcTyVar tyVar -> filterM grows [part | part <- Map.elems (subterms result), tvUnique tyVar `elem` typeVariableUniques part]
  _ -> pure []
  where
    grows part = do
      family <- isFamilyHeadedApplication part
      if not family
        then pure False
        else do
          reduced <- reduceTypeFamilies (applyGivenSubst [(variable, result)] part)
          stuck <- isFamilyHeadedApplication reduced
          pure (stuck && Map.member (KindedShape part) (subterms reduced))

-- | Apply a list of given equalities as a substitution to a type.
-- Each given @(lhs, rhs)@ rewrites occurrences of @lhs@ with @rhs@.
applyGivenSubst :: [(TcType, TcType)] -> TcType -> TcType
applyGivenSubst = applyGivenSubstKeeping []

-- | 'applyGivenSubst' that does not change the given types, at any position.
--
-- A type that no given rewrites stays the same object. The caller then
-- compares the type before and after with one comparison of two pointers.
applyGivenSubstKeeping :: [TcType] -> [(TcType, TcType)] -> TcType -> TcType
applyGivenSubstKeeping kept givens =
  case givens of
    [] -> id
    [given] -> applyGiven kept given
    _ -> applyPreparedKeeping kept (prepareGivenSubst givens)

-- | A given with the variables that a type must mention before the given can
-- rewrite it, and the variables that the given can put into the type. The
-- test of the variables is cheap, and the rewrite examines each part of the
-- type. In @matrixMatrix@ of @lapack@, more than a hundred givens rewrite
-- each other, and almost all of them fail this test.
data PreparedGiven = PreparedGiven !IntSet.IntSet IntSet.IntSet !(TcType, TcType)

preparedSource :: PreparedGiven -> TcType
preparedSource (PreparedGiven _ _ (source, _)) = source

prepareGivenSubst :: [(TcType, TcType)] -> [PreparedGiven]
prepareGivenSubst givens =
  [PreparedGiven (requiredVariables source) (typesMentionedUniques [result]) given | given@(source, result) <- givens]

-- | 'applyGivenSubst' with prepared givens.
applyPreparedSubst :: [PreparedGiven] -> TcType -> TcType
applyPreparedSubst = applyPreparedKeeping []

applyPreparedKeeping :: [TcType] -> [PreparedGiven] -> TcType -> TcType
applyPreparedKeeping _ [] = id
applyPreparedKeeping kept givens = \ty -> fst (foldr step (ty, typesMentionedUniques [ty]) givens)
  where
    -- The set can keep a variable that the type no longer mentions. Then a
    -- given only gets a rewrite that changes nothing.
    step (PreparedGiven required added given) state@(ty, mentioned)
      | IntSet.isSubsetOf required mentioned =
          let !ty' = applyGiven kept given ty
           in if sameObject ty ty' then state else (ty', IntSet.union mentioned added)
      | otherwise = state

applyGiven :: [TcType] -> (TcType, TcType) -> TcType -> TcType
applyGiven kept = applyOne
  where
    applyOne (lhs, rhs) t
      | equalType t lhs = rhs
      | any (equalType t) kept = t
      -- An over-applied family application is one application with more
      -- arguments than the left side. The given @Response m ~ Identity@
      -- makes @Response m a@ equal to @Identity a@, as in GHC.
      | TcTyConApp tc kindArgs args <- t,
        TcTyConApp lhsTc lhsKindArgs lhsArgs@(_ : _) <- lhs,
        tc == lhsTc,
        kindArgs == lhsKindArgs,
        length lhsArgs < length args,
        equalType (TcTyConApp tc kindArgs (take (length lhsArgs) args)) lhs =
          foldl mkAppTy rhs (map (applyOne (lhs, rhs)) (drop (length lhsArgs) args))
      | otherwise =
          case t of
            TcKindedTyCon {} -> t
            TcTyConApp tc kindArgs args ->
              let !kindArgs' = mapSame (applyOne (lhs, rhs)) kindArgs
                  !args' = mapSame (applyOne (lhs, rhs)) args
               in if sameObject kindArgs kindArgs' && sameObject args args' then t else TcTyConApp tc kindArgs' args'
            TcFunTy a b ->
              let !a' = applyOne (lhs, rhs) a
                  !b' = applyOne (lhs, rhs) b
               in if sameObject a a' && sameObject b b' then t else TcFunTy a' b'
            TcAppTy f a ->
              let !f' = applyOne (lhs, rhs) f
                  !a' = applyOne (lhs, rhs) a
               in if sameObject f f' && sameObject a a' && plainApplication f then t else mkAppTy f' a'
            TcForAllTy tv body ->
              let !body' = applyOne (lhs, rhs) body
               in if sameObject body body' then t else TcForAllTy tv body'
            TcQualTy predicates body ->
              TcQualTy (map (applyOnePred (lhs, rhs)) predicates) (applyOne (lhs, rhs) body)
            _ -> t
    applyOnePred equality = mapPredTypes (applyOne equality)

-- | The kind of projection that a vertex can give with another vertex of
-- its component. See 'closeWithProjections'.
data ProjectionClass
  = -- | An application, or a family application that splits as one. It
    -- can give a projection with each constructor application.
    FreeProjection
  | -- | An application of a constructor, by the constructor and the number
    -- of arguments, with the numbers of the arguments and of the kind
    -- arguments.
    HeadedProjection (TyCon, Int) [Int] [Int]
  | -- | A function type, with the numbers of its parts.
    ArrowProjection [Int]
  | -- | A type that gives no projection.
    NoProjection
