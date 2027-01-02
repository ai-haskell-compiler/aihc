-- | The rewrites that the given equalities make.
module Aihc.Tc.Solve.Equality.GivenRewrite
  ( rewriteByGivens,
    unfoldingRewrites,
    containsType,
    givenRewrites,
  )
where

import Aihc.Tc.Monad
import Aihc.Tc.Solve.Congruence
  ( PreparedGiven,
    allGivenEqualities,
    applyGivenSubst,
    applyGivenSubstKeeping,
    applyPreparedSubst,
    cycleBreakers,
    prepareGivenSubst,
    preparedSource,
  )
import Aihc.Tc.Solve.Decompose (decomposeNominalEquality)
import Aihc.Tc.Solve.Family (isFamilyHeadedApplication, isTypeFamilyApplication, reduceTypeFamilies, tyVarOccursOutsideFamilies)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkPred, zonkType)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set

-- | Apply the rewrites of 'givenRewrites' to a type, and reduce its
-- families. The rewrites repeat while the type changes. See
-- 'solveRewrittenByGivens' for the reasons.
rewriteByGivens :: [(TcType, TcType)] -> TcType -> TcM TcType
rewriteByGivens substitution ty = do
  -- The solver also rewrites each part of a wanted. Thus the first round must
  -- not rewrite the result of an earlier rewrite again.
  kept <- concat <$> mapM (uncurry cycleBreakers) cyclic
  reduced <- reduceTypeFamilies (applyGivenSubstKeeping kept folding ty)
  rewriteRounds (length repeatable) repeatable reduced
  where
    cyclic = filter (uncurry containsType) folding
    folding = filter (`notElem` unfoldingRewrites substitution) substitution
    repeatable = filter (\(source, result) -> not (containsType source result)) substitution

-- | The rewrites from a variable to a family application that contains it,
-- when the opposite rewrite is also there. The given @b ~ Body b P@ gives
-- such a pair (see 'rewritesOfGivens'). The normal rewrite of a type uses
-- only the opposite rewrite.
unfoldingRewrites :: [(TcType, TcType)] -> [(TcType, TcType)]
unfoldingRewrites substitution =
  [ (source, result)
  | (source, result) <- substitution,
    containsType source result,
    (result, source) `elem` substitution
  ]

-- | Apply the given rewrites and reduce the families again while the type
-- changes, at most the given number of extra rounds.
rewriteRounds :: Int -> [(TcType, TcType)] -> TcType -> TcM TcType
rewriteRounds rounds substitution ty = do
  rewritten <- reduceTypeFamilies (applyGivenSubst substitution ty)
  if rounds <= 0 || sameType rewritten ty
    then pure rewritten
    else rewriteRounds (rounds - 1) substitution rewritten

-- | True when the type is the second type or a part of it.
containsType :: TcType -> TcType -> Bool
containsType part = go
  where
    go ty
      | ty == part = True
      | otherwise = case ty of
          _ -> anyTypePart (const False) go ty

-- | The rewrites that the given equalities allow, each from a type to the
-- type that replaces it.
givenRewrites :: [Pred] -> TcM [(TcType, TcType)]
givenRewrites givens = do
  zonked <- mapM zonkPred givens
  if any predicateMentionsMeta zonked
    then rewritesOfGivens givens
    else do
      set <- numberGivens zonked
      known <- lookupGivenRewrites set
      case known of
        Just rewrites -> pure rewrites
        Nothing -> do
          rewrites <- rewritesOfGivens givens
          recordGivenRewrites set rewrites
          pure rewrites

-- | The rewrites of 'givenRewrites', without the cache.
rewritesOfGivens :: [Pred] -> TcM [(TcType, TcType)]
rewritesOfGivens givens = do
  equalities <- allGivenEqualities givens
  -- A given is oriented in its reduced form. The given @bool ~ BooleanOf
  -- (z -> a)@ reduces to @bool ~ (z -> BooleanOf a)@. As written it only
  -- rewrites the family application, but the wanted @(z -> t0) ~ bool@
  -- needs the rewrite of @bool@ to bind @t0@.
  -- A side can be a meta variable with a solution. The rewrite of an
  -- untouchable meta variable needs the zonked side (see 'orient').
  reduced <- traverse (\(left, right, _) -> (,) <$> (zonkType left >>= reduceTypeFamilies) <*> (zonkType right >>= reduceTypeFamilies)) equalities
  outside <- tyVarOccursOutsideFamilies
  parts <- distinctParts . concat <$> mapM (uncurry decompose) reduced
  -- Two givens with the same family application make its other sides
  -- equal, as in GHC. The given @h ~ GF (p s)@ of a class method and the
  -- given @GF (p s) ~ f s@ of its instance both orient to a rewrite of
  -- @GF (p s)@. Thus no rewrite applies to @h@, and the wanted @h ~ t0 s@
  -- stays stuck. The part @h ~ f s@ rewrites @h@ and binds @t0@ to @f@.
  familySides <- concat <$> mapM familySide parts
  let sidesByFamily = Map.fromListWith (flip (<>)) [(family, [(number, family, side)]) | (number, (family, side)) <- zip [0 :: Int ..] familySides]
  shared <-
    concat
      <$> sequence
        [ decompose first second
        | (number, (family, first)) <- zip [0 ..] familySides,
          (number', family', second) <- Map.findWithDefault [] family sidesByFamily,
          number' > number,
          sameType family family',
          not (sameType first second)
        ]
  saturated <- saturate givenSaturationRounds (distinctParts (parts <> shared))
  rewrites <- distinctParts . concat <$> mapM (orient outside) saturated
  pure (rewriteSources givenSaturationRounds rewrites rewrites)

-- | A rewrite whose source has the arguments that the other rewrites
-- give, as in GHC. With the givens @Anno (S (Anno b)) ~ A@ and @Anno b
-- ~ B@, the second rewrite can change a type to @Anno (S B)@ before the
-- first rewrite applies. A substitution applies each rewrite one time,
-- from the last one to the first one. Thus these rewrites come first.
-- A given can contain the application of a second given, which contains
-- the application of a third given. Thus each round uses the rewrites
-- of the previous rounds.
rewriteSources :: Int -> [(TcType, TcType)] -> [(TcType, TcType)] -> [(TcType, TcType)]
rewriteSources rounds written known
  | rounds <= 0 || null new = known
  | otherwise = rewriteSources (rounds - 1) written (new <> known)
  where
    knownKeys = Set.fromList (map partKey known)
    new =
      [ rewrite
      | rewrite <- mapMaybe (rewriteArguments (prepareGivenSubst known)) written,
        Set.notMember (partKey rewrite) knownKeys
      ]

-- | A rewrite of a type family application, with the rewrites applied to
-- the arguments of the application.
rewriteArguments :: [PreparedGiven] -> (TcType, TcType) -> Maybe (TcType, TcType)
rewriteArguments prepared (source, result) = case source of
  TcTyConApp tyCon kindArguments arguments@(_ : _)
    | arguments' <- map (applyPreparedSubst prepared) arguments,
      source' <- TcTyConApp tyCon kindArguments arguments',
      not (sameType source source'),
      not (sameType source' result) ->
        Just (source', result)
  _ -> Nothing

-- | The parts without a repeat. The superclasses of many givens give
-- the same family application, and each two of its sides give a part.
-- In @ClosestPairDist@ of @aern2-real@, 506 equalities gave 12,849
-- parts, and 896 of them were different. Each round of 'saturate'
-- rewrites each part with each rewrite.
distinctParts :: [(TcType, TcType)] -> [(TcType, TcType)]
distinctParts = nubOrdOn partKey

-- | The key that compares two parts with their kinds.
partKey :: (TcType, TcType) -> (KindedShape, KindedShape)
partKey (left, right) = (KindedShape left, KindedShape right)

-- | A given can fix a variable that a family argument of another given
-- names. Two nested GADT matches give @b ~ RingBase r@ and then @r ~
-- 'BoolRing@. As written, the first given only rewrites @RingBase r@
-- to @b@. The second given rewrites it to @b ~ RingBase 'BoolRing@,
-- which reduces to @b ~ 'BoolBase@, and that rewrites @b@ in the wanted
-- @Abstract b ~ Flag@. Thus the givens that fix a variable rewrite the
-- other givens, as in GHC. The original givens stay, and each round
-- adds only the new parts.
saturate :: Int -> [(TcType, TcType)] -> TcM [(TcType, TcType)]
saturate rounds current
  | rounds <= 0 = pure current
  | otherwise = do
      let fixed =
            [ tyVar
            | (left, right) <- current,
              (TcTyVar tyVar, other) <- [(left, right), (right, left)],
              not (isRigidVariable other)
            ]
      rewrites <- concat <$> mapM (variableRewrite fixed) current
      familyRewrites <- concat <$> mapM familyRewrite current
      if null rewrites && null familyRewrites
        then pure current
        else do
          let substitute = applyGivenSubst rewrites
              changed =
                [ (left', right')
                | (left, right) <- current,
                  let left' = substitute left
                      right' = substitute right,
                  not (sameType left' left && sameType right' right)
                ]
          reducedChanged <- traverse (\(left, right) -> (,) <$> reduceTypeFamilies left <*> reduceTypeFamilies right) changed
          unblocked <- concat <$> mapM (unblockedBy (prepareGivenSubst familyRewrites)) current
          newParts <- concat <$> mapM (uncurry decompose) (reducedChanged <> unblocked)
          let known (left, right) = any (\(left', right') -> sameType left left' && sameType right right') current
              currentKeys = Set.fromList (map partKey current)
              additions = [part | part@(left, right) <- distinctParts newParts, not (sameType left right), Set.notMember (partKey part) currentKeys, not (known part)]
          if null additions then pure current else saturate (rounds - 1) (current <> additions)

-- | A given can give a type to a family application that is an argument
-- of a family application of another given. The second application
-- can then reduce, as in GHC. In @instance (Rep s ~ SOP '[xs], RepNP s
-- ~ rep) => GenericNP s rep@ of @tuple-sop@, the second given reduces
-- to @ToNP (Rep s) ~ rep@. The first given changes it to @ToNP (SOP
-- '[xs]) ~ rep@, which reduces to @NP xs ~ rep@, and that rewrites
-- @rep@ in the wanted @rep ~ NP t0@. Only a given that reduces after
-- the rewrite gives a new part, and only when the new part fixes a
-- rigid variable. A new rewrite of a family application would replace
-- the written application in the solution of a meta variable.
familyRewrite :: (TcType, TcType) -> TcM [(TcType, TcType)]
familyRewrite (left, right) = do
  leftIsFamily <- isTypeFamilyApplication left
  rightIsFamily <- isTypeFamilyApplication right
  pure $ case (leftIsFamily, rightIsFamily) of
    (True, False) | not (containsType left right) -> [(left, right)]
    (False, True) | not (containsType right left) -> [(right, left)]
    _ -> []

unblockedBy :: [PreparedGiven] -> (TcType, TcType) -> TcM [(TcType, TcType)]
unblockedBy familyRewrites (left, right) = do
  let -- A given does not rewrite its own family application.
      others = [rewrite | rewrite <- familyRewrites, let source = preparedSource rewrite, not (sameType source left), not (sameType source right)]
      left' = applyPreparedSubst others left
      right' = applyPreparedSubst others right
  if null others || (sameType left' left && sameType right' right)
    then pure []
    else do
      reducedLeft <- reduceTypeFamilies left'
      reducedRight <- reduceTypeFamilies right'
      pure
        [ (reducedLeft, reducedRight)
        | not (sameType reducedLeft left' && sameType reducedRight right'),
          isRigidVariable reducedLeft || isRigidVariable reducedRight
        ]

-- | A rewrite of a rigid variable to a type that is not a family
-- application. The type must not name a variable that a given fixes.
-- The givens @s ~ G st@ and @st ~ Set ds l s@ make a cycle. If a
-- rewrite names a fixed variable, each round unrolls the cycle again.
--
-- A rewrite of a variable to a variable does not make a type larger,
-- so a fixed variable can be its result. It has the direction of
-- 'orient'. The method given @PI (Fixed p s) ~ s'@ reduces to @s ~
-- s'@, and the instance given @s ~ PI (p s)@ fixes both @s@ and @s'@.
-- The rewrite of @s@ changes the given @GF (p s) ~ f s@ to @GF (p s')
-- ~ f s'@, which rewrites the wanted @GF (p s') ~ t0 s'@.
variableRewrite :: [TyVarId] -> (TcType, TcType) -> TcM [(TcType, TcType)]
variableRewrite fixed (a, b) =
  case (a, b) of
    (TcTyVar _, TcTyVar _) | not (sameType a b) -> maybe [(a, b)] pure <$> skolemRewrite a b
    (TcTyVar _, _) | containsType a b -> foldOnly a b
    (_, TcTyVar _) | containsType b a -> foldOnly b a
    (TcTyVar _, _) | namesNoFixed b -> do
      family <- isTypeFamilyApplication b
      pure [(a, b) | not family]
    (_, TcTyVar _) | namesNoFixed a -> do
      family <- isTypeFamilyApplication a
      pure [(b, a) | not family]
    _ -> pure []
  where
    namesNoFixed ty = not (any (`tyVarOccursIn` ty) fixed)
    -- The given @b ~ Body b P@ makes each occurrence of @Body b P@
    -- smaller. See 'orient'.
    foldOnly variable application = do
      cyclic <- namesOwnFamily variable application
      pure [(application, variable) | cyclic]

-- | As in GHC, a given between two skolems of one kind rewrites the
-- skolem of the deeper level to the other one. A meta variable of the
-- enclosing scope can then get the skolem of that scope as its
-- solution. The nested matches of @There i <- names@ give @n ~ S n1@
-- and @n ~ S n2@. Thus the rewrite @n2 ~ n1@ lets the wanted @Idx n2 ~
-- Idx t0@ fix @t0@ to @n1@, which does not escape. The direction of a
-- given between skolems of different kinds stays as it is written.
skolemRewrite :: TcType -> TcType -> TcM (Maybe (TcType, TcType))
skolemRewrite a b = case (a, b) of
  (TcTyVar left, TcTyVar right)
    | not (sameType a b) && sameType (tvKind left) (tvKind right) -> do
        leftLevel <- readSkolemLevel left
        rightLevel <- readSkolemLevel right
        pure (Just (if leftLevel >= rightLevel then (a, b) else (b, a)))
  _ -> pure Nothing

-- | Whether a type is a rigid variable.
isRigidVariable :: TcType -> Bool
isRigidVariable ty = case ty of
  TcTyVar _ -> True
  _ -> False

-- | Whether a type is a meta variable of an enclosing scope, which this
-- scope does not solve.
untouchableMeta :: TcType -> TcM Bool
untouchableMeta ty = case ty of
  TcMetaTv unique -> isUntouchableMeta unique
  _ -> pure False

-- | The meta variables of a type.
metasOf :: TcType -> [Unique]
metasOf ty = case ty of
  TcMetaTv unique -> [unique]
  _ -> foldMapTypeParts (const mempty) metasOf ty

-- | A given between two applications of one constructor gives the
-- equalities of its arguments, as in GHC. A GADT match gives @(r ': rs)
-- ~ ('(s, t) ': ts)@, and the parts @r ~ '(s, t)@ and @rs ~ ts@ rewrite
-- the wanted @'(t0, t) ~ r@ to @'(t0, t) ~ '(s, t)@.
decompose :: TcType -> TcType -> TcM [(TcType, TcType)]
decompose left right = do
  leftIsFamily <- isTypeFamilyApplication left
  rightIsFamily <- isTypeFamilyApplication right
  children <-
    if leftIsFamily || rightIsFamily || isVariable left || isVariable right
      then pure Nothing
      else decomposeNominalEquality left right
  case children of
    Just pairs@(_ : _) -> concat <$> mapM (uncurry decompose) pairs
    _ -> pure [(left, right)]

-- | Whether a type is a rigid variable or a meta variable.
isVariable :: TcType -> Bool
isVariable ty = case ty of
  TcTyVar _ -> True
  TcMetaTv _ -> True
  _ -> False

-- | The family application of a part and its other side. When both sides
-- are family applications, each side is a family application of the
-- part. The givens @Domain a ~ Typed sym@ and @Domain a ~ Domain c@
-- then give @Domain c ~ Typed sym@, as in GHC. Without this part, no
-- rewrite applies to @Domain c@, and the wanted @Domain c ~ Typed t0@
-- stays stuck. The instances for tuples in @syntactic@ need it.
familySide :: (TcType, TcType) -> TcM [(TcType, TcType)]
familySide (left, right) = do
  leftIsFamily <- isTypeFamilyApplication left
  rightIsFamily <- isTypeFamilyApplication right
  pure $ case (leftIsFamily, rightIsFamily) of
    (True, False) -> [(left, right)]
    (False, True) -> [(right, left)]
    (True, True) -> [(left, right), (right, left)]
    _ -> []

-- | A rigid variable equal to a family application names that
-- application: with the given @Sub n m ~ d@ the wanted @Proxy t0 ~
-- Proxy d@ must bind @t0@ to @d@, not to @Sub n m@, so that the given
-- @KnownNat d@ still solves the wanted @KnownNat t0@. So the family
-- application rewrites to the variable, the way every other given
-- rewrites a family application to its other side.
--
-- A variable can occur in a family argument of the other side. The
-- given @ys ~ (Head ys ': Tail ys)@, which @SameShapeAs (x ': xs) ys@
-- of @sop-core@ reduces to, rewrites @ys@ in the wanted @(t0 ': t1) ~
-- ys@ and binds @t0@ to @Head ys@. A rewrite replaces each occurrence
-- once, so the occurrence in the family argument stays as it is.
--
-- When the other side is itself a family application with extra
-- arguments, as in @b ~ Body b P@ for @type Body b :: Type -> Type@,
-- both directions are rewrites. The application rewrites to the
-- variable, thus @Body (Body b P) P@ also becomes @b@. The opposite
-- direction makes a type larger, and only an unsolved wanted uses it
-- (see 'unfoldingRewrites'). GHC uses a cycle-breaker variable here.
--
-- A given can also fix an untouchable meta variable, as @a ~ Map R
-- Nat@ does when @a@ is the type index of a binder of the enclosing
-- scope. As in GHC, such a given rewrites the meta variable.
orient :: (TyVarId -> TcType -> Bool) -> (TcType, TcType) -> TcM [(TcType, TcType)]
orient outside (a, b) = do
  aIsFamily <- isTypeFamilyApplication a
  bIsFamily <- isTypeFamilyApplication b
  aUntouchable <- untouchableMeta a
  bUntouchable <- untouchableMeta b
  byLevel <- skolemRewrite a b
  aNamesItself <- namesOwnFamily a b
  bNamesItself <- namesOwnFamily b a
  pure $ case (a, b) of
    _ | Just rewrite <- byLevel -> [rewrite]
    _ | aNamesItself || bNamesItself -> [(b, a), (a, b)]
    (TcMetaTv unique, _)
      | aUntouchable && unique `notElem` metasOf b -> [(a, b)]
    (_, TcMetaTv unique)
      | bUntouchable && unique `notElem` metasOf a -> [(b, a)]
    (TcTyVar tyVar, _)
      | not (outside tyVar b) -> if bIsFamily then [(b, a)] else [(a, b)]
    (_, TcTyVar tyVar)
      | not (outside tyVar a) -> if aIsFamily then [(a, b)] else [(b, a)]
    _ | aIsFamily && not bIsFamily -> [(a, b)]
    _ | bIsFamily && not aIsFamily -> [(b, a)]
    _ -> []

-- | Whether a variable equals a family application that contains the
-- variable and has more arguments than the family takes.
namesOwnFamily :: TcType -> TcType -> TcM Bool
namesOwnFamily variable application =
  case variable of
    TcTyVar _
      | containsType variable application -> do
          saturated <- isTypeFamilyApplication application
          headed <- isFamilyHeadedApplication application
          pure (headed && not saturated)
    _ -> pure False

-- | The maximum number of rounds in which the givens that fix a variable
-- rewrite the other givens. Each round follows one more link of a chain of
-- givens. A limit keeps a cycle of givens from a loop.
givenSaturationRounds :: Int
givenSaturationRounds = 4

-- | Whether a rigid variable occurs in a type, also in a family argument.
tyVarOccursIn :: TyVarId -> TcType -> Bool
tyVarOccursIn tyVar = go
  where
    go ty = case ty of
      TcTyVar tyVar' -> tvUnique tyVar == tvUnique tyVar'
      _ -> anyTypePart (const False) go ty
