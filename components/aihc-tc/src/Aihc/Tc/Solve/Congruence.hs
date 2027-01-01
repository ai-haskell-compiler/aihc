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

import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Evidence
import Aihc.Tc.Kind (givenKindEqualities, rewriteGivenKind, typeVariableUniques)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence.Given (allGivenEqualities, distinctEqualities, givenEqualities)
import Aihc.Tc.Solve.Congruence.Graph (ProjectionClass (..), attachWanted, closeGraph, closingVertices, cycleBreakers, subterms, vertexKeys)
import Aihc.Tc.Solve.Congruence.Kind
  ( KindContext (..),
    currentKindContext,
    kindArgumentProofs,
    proveKindWithRules,
    rewriteCarriedKinds,
    rewriteTyConArguments,
    rewrittenKindArguments,
  )
import Aihc.Tc.Solve.Congruence.Reduce (expansionRounds, reduceRewritten)
import Aihc.Tc.Solve.Congruence.Substitution
  ( PreparedGiven (..),
    applyGivenSubst,
    applyGivenSubstKeeping,
    applyPreparedSubst,
    prepareGivenSubst,
    preparedSource,
  )
import Aihc.Tc.Solve.Congruence.SuperClass (plainSuperClasses, superClassFuel)
import Aihc.Tc.Solve.Congruence.Type (applicationPrefix, familyHead, mentionsFamily, rewriteApplicationPrefix, rigidMetas, typeMentionsMetaUnique)
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality, isApplicationSplit, projectApplication)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, reduceTypeFamilies)
import Aihc.Tc.Solve.ProofGraph
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (filterM, unless, when)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe)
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
