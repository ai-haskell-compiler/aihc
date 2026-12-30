{-# LANGUAGE MagicHash #-}

-- | Type family reduction.
--
-- A saturated application of a type family rewrites to the right-hand
-- side of the first equation whose left-hand side matches. The solver
-- reduces both sides of an equality and the arguments of a class
-- constraint before it compares them, so @Elem Bag@ and @Nat@ are the same
-- type when an equation says so.
module Aihc.Tc.Solve.Family
  ( reduceTypeFamilies,
    reducePredFamilies,
    normalizeFamilyPred,
    irreduciblePred,
    reclassifyIrreduciblePred,
    isTypeFamilyTyCon,
    typeMentionsFamily,
    isTypeFamilyApplication,
    waitsForReduction,
    reduceForOuterMeta,
    plainApplication,
    isFamilyHeadedApplication,
    unsaturateFamilyApplication,
    familyEquations,
    comparesArguments,
    wiredBuiltinFamily,
    builtinArgumentView,
    occursOutsideFamilies,
    tyVarOccursOutsideFamilies,
    familyArgumentMentionsMeta,
  )
where

import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), typeFamilyAxiomIndex)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad (TcM, TcState, freshMetaTvOfKind, getFamilyKindRewrites, getKindLookup, getKinds, getTcState, getTypeFamilyEquations, getWiring, isOutsideSkolemScope, lookupHeadReduction, lookupTypeFamilyByIdentity, needsExactFamilyKinds, observingKindConflict, readMetaTv, readMetaTvKind, readMetaTvLevel, recordHeadReduction, recordKindConflict, stateTypeFamily, trackKindMeta)
import Aihc.Tc.TypeLitFamily (ArgumentView (..), BuiltinFamily (..), TypeLitValue (..), builtinFamily)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring (..))
import Control.Monad (unless, zipWithM, (>=>))
import Data.IntSet qualified as IntSet
import Data.List (sortOn, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text qualified as T

-- | Rewrite every type family application in a type that an equation
-- matches. The type must be zonked.
--
-- Most types have no part to rewrite. A walk that allocates nothing finds
-- this first, and the result is then the type itself.
reduceTypeFamilies :: TcType -> TcM TcType
reduceTypeFamilies ty = do
  state <- getTcState
  if canReduceIn state ty then reduceTypeParts ty else pure ty

-- | Whether 'reduceTypeParts' can change a type: the type has an
-- application of a type family, an application that 'mkAppTy' normalizes,
-- or a constraint that can get a new form.
canReduceIn :: TcState -> TcType -> Bool
canReduceIn state ty =
  case ty of
    TcTyConApp tyCon kindArguments arguments
      -- Most kinds are 'Type'. It needs no lookup of its constructor.
      | not (tyConIsGenerative tyCon), KType <- ty -> False
      | otherwise -> isFamily tyCon || anyCanReduceIn state kindArguments || anyCanReduceIn state arguments
    TcFunTy argument result -> canReduceIn state argument || canReduceIn state result
    TcAppTy function argument -> canReduceIn state argument || spine 1 function
    TcForAllTy _ body -> canReduceIn state body
    TcQualTy predicates body -> any predicateCanReduce predicates || canReduceIn state body
    _ -> False
  where
    -- The function of an application that has the given number of arguments.
    -- The result includes the test of 'plainApplication' for each part of the
    -- application, with one walk of the application.
    spine :: Int -> TcType -> Bool
    spine count function =
      case function of
        TcAppTy TcArrowTy _ -> True
        TcAppTy inner argument -> canReduceIn state argument || spine (count + 1) inner
        TcKindedTyCon tyCon _ -> count >= tyConArity tyCon || canReduceIn state function
        TcTyConApp {} -> True
        _ -> canReduceIn state function
    isFamily tyCon =
      case stateTypeFamily tyCon state of
        Just info -> tciFlavor info == TypeFamilyTyCon
        Nothing -> False
    predicateCanReduce predicate =
      case predicate of
        ClassPred _ arguments -> anyCanReduceIn state arguments
        EqPred left right -> canReduceIn state left || canReduceIn state right
        IParamPred _ payload -> canReduceIn state payload
        IrredPred {} -> True
        QuantifiedPred _ antecedents consequent -> any predicateCanReduce antecedents || predicateCanReduce consequent

anyCanReduceIn :: TcState -> [TcType] -> Bool
anyCanReduceIn state types =
  case types of
    [] -> False
    ty : rest -> canReduceIn state ty || anyCanReduceIn state rest

-- | Rewrite the parts of a type, and then its head.
reduceTypeParts :: TcType -> TcM TcType
reduceTypeParts ty =
  -- A part that no equation rewrites stays the same object, so the result
  -- shares every such part of the input.
  case ty of
    -- The kind arguments can contain family applications. In @'[F 'True]@
    -- with @F :: k -> K k@, the kind argument of @':@ is @K Bool@. An
    -- instance for @'[u] :: [Rat]@ matches only when it reduces to @Rat@.
    -- A family without visible arguments can still reduce. Its kind
    -- arguments select the equation: @(Point :: Nat)@ for @type Point :: a@.
    TcTyConApp tyCon kindArguments arguments -> do
      kindArguments' <- mapMSame reduceTypeParts kindArguments
      arguments' <- mapMSame reduceTypeParts arguments
      reduceHead
        ( if sameObject kindArguments kindArguments' && sameObject arguments arguments'
            then ty
            else TcTyConApp tyCon kindArguments' arguments'
        )
    TcFunTy argument result -> do
      argument' <- reduceTypeParts argument
      result' <- reduceTypeParts result
      pure (if sameObject argument argument' && sameObject result result' then ty else TcFunTy argument' result')
    TcAppTy function argument -> do
      function' <- reduceTypeParts function
      argument' <- reduceTypeParts argument
      if sameObject function function' && sameObject argument argument' && plainApplication function
        then pure ty
        else reduceHead (mkAppTy function' argument')
    TcForAllTy tyVar body -> do
      body' <- reduceTypeParts body
      pure (if sameObject body body' then ty else TcForAllTy tyVar body')
    TcQualTy predicates body -> do
      predicates' <- mapMSame (reducePredFamilies >=> reclassifyIrreduciblePred) predicates
      body' <- reduceTypeParts body
      pure (if sameObject predicates predicates' && sameObject body body' then ty else TcQualTy predicates' body')
    _ -> pure ty

-- | Whether 'mkAppTy' of the function and an argument is the plain
-- application, so that a 'TcAppTy' of them stays as it is.
plainApplication :: TcType -> Bool
plainApplication function =
  case collectTypeApplications function of
    (TcKindedTyCon tyCon _, arguments)
      | length arguments + 1 >= tyConArity tyCon ->
          False
    _ ->
      case function of
        TcTyCon {} -> False
        TcAppTy TcArrowTy _ -> False
        _ -> True

-- | Map an action over a list, and keep the list when the action gives
-- each element back as it is.
mapMSame :: (Monad m) => (a -> m a) -> [a] -> m [a]
mapMSame f list =
  case list of
    [] -> pure list
    x : rest -> do
      x' <- f x
      rest' <- mapMSame f rest
      pure (if sameObject x x' && sameObject rest rest' then list else x' : rest')


-- | Rewrite the type family applications in a predicate.
reducePredFamilies :: Pred -> TcM Pred
reducePredFamilies predicate =
  case predicate of
    ClassPred className arguments -> do
      arguments' <- mapMSame reduceTypeFamilies arguments
      pure (if sameObject arguments arguments' then predicate else ClassPred className arguments')
    EqPred left right -> do
      left' <- reduceTypeFamilies left
      right' <- reduceTypeFamilies right
      pure (if sameObject left left' && sameObject right right' then predicate else EqPred left' right')
    IParamPred name payload -> do
      payload' <- reduceTypeFamilies payload
      pure (if sameObject payload payload' then predicate else IParamPred name payload')
    IrredPred constraint -> do
      constraint' <- reduceTypeFamilies constraint
      pure (if sameObject constraint constraint' then predicate else IrredPred constraint')
    QuantifiedPred variables antecedents consequent -> do
      antecedents' <- mapMSame reducePredFamilies antecedents
      consequent' <- reducePredFamilies consequent
      pure (if sameObject antecedents antecedents' && sameObject consequent consequent' then predicate else QuantifiedPred variables antecedents' consequent')

-- | Reclassify a predicate whose head is a type family as irreducible.
--
-- A constraint headed by a family reaches the checker in two shapes: as an
-- 'IrredPred' when the source wrote it, and as a 'ClassPred' when it was
-- rebuilt from a type -- an expanded constraint synonym, or a stored
-- superclass -- without access to the flavour of the head. Both have to
-- become the same predicate: a wanted and a given of one constraint must
-- compare equal, and the desugarer must not mint a dictionary type for a
-- family, which has no declaration.
normalizeFamilyPred :: Pred -> TcM Pred
normalizeFamilyPred predicate = do
  family <- isTypeFamilyTyCon
  let normalize predicate' =
        case predicate' of
          ClassPred tyCon arguments | family tyCon -> IrredPred (TcTyCon tyCon arguments)
          QuantifiedPred variables antecedents consequent ->
            QuantifiedPred variables (map normalize antecedents) (normalize consequent)
          _ -> predicate'
  pure (normalize predicate)

-- | The ordinary predicate that a stuck constraint type has become, if
-- any. A saturated family application is still stuck. A family
-- application with more arguments than the family arity is also still
-- stuck: @MinCtxt v a@ applies the stuck @MinCtxt v@ to @a@. A class
-- application is a class predicate: the head was a type family that
-- reduced, or a class variable that an instantiation solved.
irreduciblePred :: TcType -> TcM (Maybe Pred)
irreduciblePred ty = do
  spine <- unsaturateFamilyApplication ty
  stillStuck <- isTypeFamilyApplication (applicationHead spine)
  if stillStuck
    then pure Nothing
    else do
      kinds <- getKinds
      pure $ case constraintTypeToPred kinds ty of
        Just IrredPred {} -> Nothing
        predicate -> predicate

-- | Reclassify an irreducible predicate whose constraint type is now an
-- ordinary predicate. The solver compares a wanted and a given
-- structurally, and the desugarer keys a given dictionary by its
-- predicate, so @q b@ with @q@ solved to @Eq@ must be the same predicate
-- as @Eq b@ on both sides.
reclassifyIrreduciblePred :: Pred -> TcM Pred
reclassifyIrreduciblePred predicate =
  case predicate of
    IrredPred constraint -> do
      reclassified <- irreduciblePred constraint
      pure $ case reclassified of
        -- A constraint variable keeps lifted dictionary evidence after specialization.
        Just EqPred {} -> predicate
        _ -> fromMaybe predicate reclassified
    _ -> pure predicate

-- | The head of an application spine.
applicationHead :: TcType -> TcType
applicationHead ty =
  case ty of
    TcAppTy function _ -> applicationHead function
    _ -> ty

-- | Whether a type constructor is a type family.
isTypeFamilyTyCon :: TcM (TyCon -> Bool)
isTypeFamilyTyCon = do
  state <- getTcState
  pure (\tyCon -> maybe False ((== TypeFamilyTyCon) . tciFlavor) (stateTypeFamily tyCon state))

-- | Whether a type has a type family application.
typeMentionsFamily :: (TyCon -> Bool) -> TcType -> Bool
typeMentionsFamily family = go
  where
    go ty = case ty of
      TcTyCon tyCon arguments -> family tyCon || any go arguments
      TcFunTy argument result -> go argument || go result
      TcAppTy function argument -> go function || go argument
      TcForAllTy _ body -> go body
      TcQualTy _ body -> go body
      _ -> False

-- | Whether a type is a saturated application of a type family that no
-- equation reduces yet. The equality solver waits for such a type.
--
-- A family with no visible binder, as @type family ApplyTyCon \@k1 \@k2
-- \@r :: (k1 -> k2) -> (k1 ~> r)@, is saturated with its kind arguments
-- alone. Thus the bare kinded @ApplyTyCon \@k1 \@kr \@kr@ of a given
-- equality is a family application too.
isTypeFamilyApplication :: TcType -> TcM Bool
isTypeFamilyApplication ty =
  case ty of
    TcTyCon tyCon arguments -> saturatedFamily tyCon (length arguments)
    TcKindedTyCon tyCon _ -> saturatedFamily tyCon 0
    _ -> pure False
  where
    saturatedFamily tyCon count = do
      maybeInfo <- lookupTypeFamilyByIdentity tyCon
      pure $ case maybeInfo of
        Just info -> tciFlavor info == TypeFamilyTyCon && count == tciArity info
        Nothing -> False

-- | Whether a meta variable must wait for the reduction of a family
-- application before it gets the application as its solution. The meta
-- variable is outside the scope of some skolems, and the application has a
-- meta variable of that scope. That one can get a type that mentions a
-- skolem. With @val :: Lit x -> x@ and @Lit (E s a) = a@, the use of @y@ in
-- @let y = fromString t in ins [val y]@, with @ins :: (forall s. [E s
-- String]) -> Int@, gives @y0 ~ Lit x0@. Then @x0@ gets the type @E s
-- String@. The application reduces to @String@, which does not mention @s@.
waitsForReduction :: Unique -> TcType -> TcM Bool
waitsForReduction unique ty = do
  family <- isTypeFamilyApplication ty
  if not family
    then pure False
    else do
      level <- readMetaTvLevel unique
      hasInnerMeta <- any (> level) <$> mapM readMetaTvLevel (metaVariables ty)
      if hasInnerMeta then isOutsideSkolemScope unique else pure False
  where
    metaVariables part =
      case part of
        TcMetaTv meta -> [meta]
        TcTyConApp _ kindArguments arguments -> concatMap metaVariables (kindArguments <> arguments)
        TcFunTy argument result -> metaVariables argument <> metaVariables result
        TcAppTy function argument -> metaVariables function <> metaVariables argument
        _ -> []

-- | Reduce a family application that a meta variable outside the scope of
-- some skolems gets as its solution. The application can mention a skolem
-- that its reduction does not mention.
reduceForOuterMeta :: Unique -> TcType -> TcM TcType
reduceForOuterMeta unique ty = do
  family <- isTypeFamilyApplication ty
  outside <- if family then isOutsideSkolemScope unique else pure False
  if outside then reduceTypeFamilies ty else pure ty

-- | Whether a type is a family application, or a family application with
-- more arguments than the family takes. An example is @Body b P@ for @type
-- family Body b :: Type -> Type@.
isFamilyHeadedApplication :: TcType -> TcM Bool
isFamilyHeadedApplication ty =
  unsaturateFamilyApplication ty >>= isTypeFamilyApplication . applicationHead

-- | Whether a meta variable occurs in a type outside every saturated type
-- family application.
--
-- The occurs check fails only for such an occurrence. An occurrence in a
-- family argument does not make the equality insoluble: the application
-- can reduce and remove it. For example, @m ~ ST (PrimState m)@ holds
-- when @m@ is @ST s@, because @PrimState (ST s)@ reduces to @s@.
occursOutsideFamilies :: TcM (Unique -> TcType -> Bool)
occursOutsideFamilies = do
  outside <- leafOutsideFamilies
  pure (outside . isMeta)
  where
    isMeta u leaf =
      case leaf of
        TcMetaTv u' -> u == u'
        _ -> False

-- | Whether a rigid type variable occurs in a type outside every saturated
-- type family application. See 'occursOutsideFamilies'.
tyVarOccursOutsideFamilies :: TcM (TyVarId -> TcType -> Bool)
tyVarOccursOutsideFamilies = do
  outside <- leafOutsideFamilies
  pure (outside . isTyVar)
  where
    isTyVar tyVar leaf =
      case leaf of
        TcTyVar tyVar' -> tvUnique tyVar == tvUnique tyVar'
        _ -> False

-- | Whether a type has a saturated type family application with a meta
-- variable in its family arguments. Such an application can reduce when
-- the meta variable gets its solution.
familyArgumentMentionsMeta :: TcM (TcType -> Bool)
familyArgumentMentionsMeta = do
  state <- getTcState
  let familyArity tyCon =
        case stateTypeFamily tyCon state of
          Just info | tciFlavor info == TypeFamilyTyCon -> Just (tciArity info)
          _ -> Nothing
      go ty =
        case ty of
          TcTyCon tyCon arguments
            | Just arity <- familyArity tyCon,
              length arguments >= arity ->
                any typeMentionsMeta (take arity arguments) || any go (drop arity arguments)
            | otherwise -> any go arguments
          TcFunTy argument result -> go argument || go result
          TcForAllTy _ body -> go body
          TcAppTy function argument -> go function || go argument
          _ -> False
  pure go

-- | Whether a type has a leaf that the test accepts outside every
-- saturated type family application.
leafOutsideFamilies :: TcM ((TcType -> Bool) -> TcType -> Bool)
leafOutsideFamilies = do
  state <- getTcState
  let familyArity tyCon =
        case stateTypeFamily tyCon state of
          Just info | tciFlavor info == TypeFamilyTyCon -> Just (tciArity info)
          _ -> Nothing
      occurs isTarget = go
        where
          go ty =
            case ty of
              _ | isTarget ty -> True
              TcTyCon tyCon arguments
                | Just arity <- familyArity tyCon,
                  length arguments >= arity ->
                    any go (drop arity arguments)
                | otherwise -> any go arguments
              TcFunTy argument result -> go argument || go result
              TcForAllTy _ body -> go body
              TcQualTy predicates body -> any goPred predicates || go body
              TcAppTy function argument -> go function || go argument
              _ -> False
          goPred predicate =
            case predicate of
              ClassPredApp _ classKindArguments arguments -> any go (classKindArguments <> arguments)
              EqPred left right -> go left || go right
              IParamPred _ payload -> go payload
              IrredPred constraint -> go constraint
              QuantifiedPred variables antecedents consequent ->
                any (go . tvKind) variables || any goPred antecedents || goPred consequent
  pure occurs

-- | Split a type family application with more arguments than the family
-- arity into an application spine over the saturated family application.
-- The extra arguments of a family application decompose like the arguments
-- of a type constructor; only the family arguments do not.
unsaturateFamilyApplication :: TcType -> TcM TcType
unsaturateFamilyApplication ty =
  case ty of
    TcTyConApp tyCon kindArguments arguments -> do
      maybeInfo <- lookupTypeFamilyByIdentity tyCon
      pure $ case maybeInfo of
        Just info
          | tciFlavor info == TypeFamilyTyCon,
            length arguments > tciArity info ->
              let (familyArguments, extraArguments) = splitAt (tciArity info) arguments
               in foldl TcAppTy (TcTyConApp tyCon kindArguments familyArguments) extraArguments
        _ -> ty
    _ -> pure ty

-- | Rewrite the head of a type whose arguments are reduced.
reduceHead :: TcType -> TcM TcType
reduceHead ty =
  case ty of
    TcTyConApp tyCon _ arguments -> do
      maybeInfo <- lookupTypeFamilyByIdentity tyCon
      kindRewrites <- getFamilyKindRewrites
      case maybeInfo of
        Just info
          | tciFlavor info == TypeFamilyTyCon,
            length arguments >= tciArity info ->
              -- The table has only the results that no kind rewrite gives.
              if not (Map.null kindRewrites)
                then reduceFamilyHead info tyCon arguments
                else do
                  -- The table has no type with a meta variable. The test
                  -- for a meta variable walks the full type, thus it comes
                  -- after the lookup.
                  known <- lookupHeadReduction ty
                  case known of
                    Just reduced -> pure reduced
                    Nothing | typeMentionsMeta ty -> reduceFamilyHead info tyCon arguments
                    Nothing -> do
                      (reduced, conflict) <- observingKindConflict (reduceFamilyHead info tyCon arguments)
                      unless (conflict || typeMentionsMeta reduced) (recordHeadReduction ty reduced)
                      pure reduced
        _ -> pure ty
    _ -> pure ty
  where
    reduceFamilyHead info tyCon arguments = do
              let (familyArguments, extraArguments) = splitAt (tciArity info) arguments
              kinds <- getKinds
              wiring <- getWiring
              -- A built-in family has no equations to consult: the solver
              -- computes it, and only when every argument is a literal.
              case builtinTypeLitFamily wiring kinds tyCon familyArguments of
                Just reduced -> reduceTypeFamilies (foldl mkAppTy reduced extraArguments)
                Nothing -> do
                  equations <- familyEquations tyCon
                  family <- isTypeFamilyTyCon
                  kindEnv <- getKindLookup
                  kindRewrites <- getFamilyKindRewrites
                  let rewriteKind = rewriteVariables kindRewrites
                      kindOf = either (const Nothing) (Just . rewriteKind) . typeKindWith kinds kindEnv
                      kindsOfArguments viewed = either (const Nothing) (Just . map rewriteKind . take (length familyArguments) . tcVisibleArgumentKinds) (typeApplicationKindsWith kinds kindEnv tyCon viewed Nothing)
                  -- A meta variable in an argument has a kind, but the kind
                  -- environment does not know it. The poly-kinded @Dim (v ::
                  -- k)@ applied to @ContVec t0@ needs the kind of @ContVec
                  -- t0@ to find @k@. Without it, the argument kind stays @k@
                  -- and no equation matches. Thus each meta variable stands
                  -- for a variable of its kind while the kinds are computed.
                  -- The equations still match the arguments as they are.
                  viewedArguments <-
                    if any typeMentionsMeta familyArguments
                      then mapM metasAsVariables familyArguments
                      else pure familyArguments
                  let argumentKinds = kindsOfArguments viewedArguments
                  let bareKindArguments bare expectedKind = do
                        ForAll quantified _ bareKind <- kindEnv (tyConKey bare)
                        found <- matchTypes [bareKind] [expectedKind]
                        traverse (\variable -> Map.lookup (tvUnique variable) found) quantified
                  -- A family with an invisible binder, as @type family Sing
                  -- \@k :: k -> Type@, takes the kind argument of an
                  -- application from the kinds of its arguments. When no
                  -- argument gives the kind, as for a bare @Sing@, the kind
                  -- is not known, and only an equation that does not fix
                  -- the kind can match.
                  let openKindPositions = case (ty, kindEnv (tyConKey tyCon)) of
                        (TcTyConApp _ [] _, Just (ForAll quantified _ body)) ->
                          let arrowArguments kind = case kind of
                                TcFunTy argument result -> argument : arrowArguments result
                                _ -> []
                              given = take (length arguments) (arrowArguments body)
                           in [position | (position, variable) <- zip [0 ..] quantified, not (any (typeMentionsTyVar variable) given)]
                        _ -> []
                  -- The kinds of the extra arguments give the result kind,
                  -- and thus a kind argument such as the @k@ of @Sing f@.
                  -- A meta variable stands for a variable of its kind here
                  -- too, but only its kind is used.
                  extraKindViews <- mapM metasAsVariables extraArguments
                  -- An application that keeps its kind arguments gives the
                  -- kinds that no argument gives, as the @r@ of @ApplyTyCon
                  -- \@k1 \@k2 \@r f@.
                  let targetKinds = case ty of
                        TcTyConApp _ kindArguments _ -> kindArguments
                        _ -> []
                  case argumentKinds >>= \actualKinds -> firstEquation family kindOf bareKindArguments openKindPositions targetKinds equations familyArguments viewedArguments actualKinds extraKindViews of
                    Just (reduced, unmatched, agreeing) -> do
                      unless agreeing recordKindConflict
                      exact <- needsExactFamilyKinds
                      if exact && not agreeing
                        then pure ty
                        else do
                          -- An equation can take a kind from the viewed
                          -- arguments. The variables of the view must not
                          -- leave this function: no one solves them.
                          let viewed = Map.fromList [(unique, TcMetaTv unique) | unique <- concatMap viewedMetas (familyArguments <> extraArguments)]
                              restored = if Map.null viewed then reduced else applySubst viewed reduced
                          instantiated <- instantiateUnmatched unmatched restored
                          reduceTypeFamilies (foldl mkAppTy instantiated extraArguments)
                    Nothing -> pure ty

-- | Rewrite the variables of a type. The type that replaces a variable can
-- have a variable that a different rewrite replaces. Thus the rewrites apply
-- again until the type does not change, at most one time for each rewrite.
rewriteVariables :: Map.Map Unique TcType -> TcType -> TcType
rewriteVariables rewrites
  | Map.null rewrites = id
  | otherwise = go (Map.size rewrites)
  where
    go count ty
      | count <= 0 || sameType rewritten ty = rewritten
      | otherwise = go (count - 1) rewritten
      where
        rewritten = applySubst rewrites ty

-- | The type with each meta variable replaced by a variable of the same
-- unique and the kind of the meta variable. Only the kind of the result
-- is used.
--
-- An application keeps its kind arguments. A data family with a variable
-- in its result kind only, as @TyCon :: (k1 -> k2) -> r@, gets its result
-- kind from them.
metasAsVariables :: TcType -> TcM TcType
metasAsVariables ty =
  case ty of
    TcMetaTv unique -> TcTyVar . mkTyVarId (T.pack "meta") unique <$> (readMetaTvKind unique >>= substituteSolvedMetas)
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM metasAsVariables kindArguments <*> mapM metasAsVariables arguments
    TcAppTy function argument -> TcAppTy <$> metasAsVariables function <*> metasAsVariables argument
    TcFunTy argument result -> TcFunTy <$> metasAsVariables argument <*> metasAsVariables result
    _ -> pure ty

-- | The meta variables that 'metasAsVariables' replaces.
viewedMetas :: TcType -> [Unique]
viewedMetas ty =
  case ty of
    TcMetaTv unique -> [unique]
    TcTyConApp _ kindArguments arguments -> concatMap viewedMetas (kindArguments <> arguments)
    TcAppTy function argument -> viewedMetas function <> viewedMetas argument
    TcFunTy argument result -> viewedMetas argument <> viewedMetas result
    _ -> []

-- | The type with each solved meta variable replaced by its solution.
-- The kind of a meta variable is stored as it was when the meta variable
-- was made. A kind meta variable in it can be solved later, so the stored
-- kind is not up to date. This module cannot use 'Aihc.Tc.Kind.zonkKind',
-- because that module imports this one.
substituteSolvedMetas :: TcType -> TcM TcType
substituteSolvedMetas ty =
  case ty of
    TcMetaTv unique -> maybe (pure ty) substituteSolvedMetas =<< readMetaTv unique
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM substituteSolvedMetas kindArguments <*> mapM substituteSolvedMetas arguments
    TcAppTy function argument -> TcAppTy <$> substituteSolvedMetas function <*> substituteSolvedMetas argument
    TcFunTy argument result -> TcFunTy <$> substituteSolvedMetas argument <*> substituteSolvedMetas result
    _ -> pure ty

-- | Give each equation variable that the match left without a value a
-- fresh kind meta-variable. Such a variable is a result kind of the
-- family that no argument gives: the equation @Same NP = NP \@k2@ of
-- @sop-core@ is polymorphic in the result kind @k2@. A family application
-- does not keep its kind arguments, so the place where the reduced type is
-- used gives @k2@ its value, as unification does for any other kind
-- meta-variable. Without this step, the variable of the equation would
-- leave its scope.
instantiateUnmatched :: [TyVarId] -> TcType -> TcM TcType
instantiateUnmatched [] reduced = pure reduced
instantiateUnmatched unmatched reduced = do
  metas <- mapM fresh unmatched
  pure (applySubst (Map.fromList (zip (map tvUnique unmatched) metas)) reduced)
  where
    fresh variable = do
      meta <- freshMetaTvOfKind (tvKind variable)
      case meta of
        TcMetaTv unique -> trackKindMeta unique
        _ -> pure ()
      pure meta

-- | The value of a built-in type-literal family, when the family is one
-- and every argument is a literal, or the value that an identity of the
-- family gives.
builtinTypeLitFamily :: TcWiring -> TcKinds -> TyCon -> [TcType] -> Maybe TcType
builtinTypeLitFamily wiring kinds tyCon arguments = do
  rules <- wiredBuiltinFamily wiring tyCon
  case builtinSimplify rules builtinArgumentView arguments of
    Just simplified -> Just simplified
    Nothing -> do
      literals <- traverse (argumentLiteral builtinArgumentView) arguments
      value <- builtinEvaluate rules literals
      pure $ case value of
        TypeLitSymbol symbol -> TcTyLit (TyLitSymbol symbol)
        TypeLitChar char -> TcTyLit (TyLitChar char)
        TypeLitNatural natural -> TcTyLit (TyLitNat natural)
        TypeLitOrdering ordering -> TcTyCon (kindsDataCon kinds (T.pack (show ordering)) 0) []

-- | The rules of a built-in family, if the constructor is one. The
-- operations are the compiler's own, but where they are declared is not,
-- so the module comes from the wiring. A family of the same name declared
-- anywhere else stays an ordinary one.
wiredBuiltinFamily :: TcWiring -> TyCon -> Maybe BuiltinFamily
wiredBuiltinFamily wiring tyCon
  | tyConModuleName tyCon `elem` tcWiringTypeLitFamilyModules wiring = builtinFamily (tyConName tyCon)
  | otherwise = Nothing

-- | How the rules of a built-in family read the arguments of the solver.
builtinArgumentView :: ArgumentView TcType
builtinArgumentView =
  ArgumentView
    { argumentLiteral = \ty -> case ty of
        TcTyLit value -> Just value
        _ -> Nothing,
      literalArgument = TcTyLit,
      sameArgument = sameType
    }

-- | Whether a reduction of the type family compares two of its arguments:
-- an equation names one variable two times, or the family is built in.
comparesArguments :: TyCon -> TcM Bool
comparesArguments tyCon = do
  wiring <- getWiring
  equations <- familyEquations tyCon
  pure (isJust (wiredBuiltinFamily wiring tyCon) || any (repeats . tfiiLeft) equations)
  where
    repeats left =
      let variables = map (\(Unique key) -> key) (tyVarUniquesOf left)
       in IntSet.size (IntSet.fromList variables) /= length variables

-- | The equations of a type family, in declaration order.
familyEquations :: TyCon -> TcM [TypeFamilyInstanceInfo]
familyEquations tyCon = inOrder . Map.elems <$> getTypeFamilyEquations tyCon
  where
    -- Only a closed family has an order. The equations of an open family
    -- do not overlap in a way that the order can change, and a large open
    -- family, as @Eval@ of @first-class-families@, is costly to sort on
    -- each reduction.
    inOrder equations
      | any tfiiClosed equations = sortOn (typeFamilyAxiomIndex . tfiiAxiomName) equations
      | otherwise = equations

-- | The first equation that matches the arguments. In a closed family, an
-- earlier equation that does not match but is not apart from the
-- arguments either can still match once a stuck family application or a
-- type variable in them is known. As in GHC, such an equation blocks a
-- later equation only when the two equations are not compatible (see
-- 'compatibleEquations').
--
-- The result also lists the variables of the equation that the match did
-- not bind and that the reduced type still mentions.
--
-- The last part of the result tells whether the kind arguments agree.
--
-- The positions are the kind arguments that the application does not
-- give. An equation that fixes one of these kind arguments can match only
-- when the kind is known. In a closed family, such an equation blocks the
-- equations after it.
--
-- The viewed arguments are the arguments with each meta variable replaced
-- by a variable of its kind. They give the kinds of the types that the
-- equation variables match.
firstEquation :: (TyCon -> Bool) -> (TcType -> Maybe TcType) -> (TyCon -> TcType -> Maybe [TcType]) -> [Int] -> [TcType] -> [TypeFamilyInstanceInfo] -> [TcType] -> [TcType] -> [TcType] -> [TcType] -> Maybe (TcType, [TyVarId], Bool)
firstEquation family kindOf bareKindArguments openKindPositions targetKinds equations0 arguments viewedArguments argumentKinds extraArguments =
  search [] equations0
  where
    -- The blockers are the earlier equations of a closed family that are
    -- not apart from the arguments.
    search blockers equations =
      case equations of
        [] -> Nothing
        equation : rest -> searchAt blockers equation rest
    searchAt blockers equation rest =
      case equationArguments equation of
        Just _
          | fixesOpenKind equation ->
              if tfiiClosed equation then Nothing else search blockers rest
        Just patterns
          -- The structural match comes first. It is cheap, and it rejects
          -- almost every equation of a large open family such as @Eval@
          -- of @first-class-families@. The kinds of the patterns are
          -- costly, so they are computed only for an equation that matches.
          | Just argumentSubstitution <- matchTypes patterns arguments,
            not (or (zipWith (splitsFamilyApplication family) patterns arguments)),
            Just patternKinds <- traverse kindOf patterns,
            Just kindSubstitution <- matchTypes patternKinds argumentKinds,
            Just targetKindSubstitution <- matchTargetKinds equation,
            let substitution = targetKindSubstitution <> argumentSubstitution,
            Just variableSubstitution <- variableKinds equation (fromMaybe substitution (matchTypes patterns viewedArguments)),
            Just resultSubstitution <- matchResultKinds equation (substitution <> kindSubstitution <> variableSubstitution) ->
              let fullSubstitution = substitution <> kindSubstitution <> variableSubstitution <> resultSubstitution
                  completeSubstitution = kindedBareConstructors equation fullSubstitution <> fullSubstitution
                  reduced = applySubst completeSubstitution (tfiiRight equation)
                  unmatched =
                    [ variable
                    | variable <- tfiiTyVars equation,
                      not (Map.member (tvUnique variable) completeSubstitution),
                      typeMentionsTyVar variable reduced
                    ]
               in if all (compatibleEquations family equation) blockers then Just (reduced, unmatched, agreeingKinds equation targetKindSubstitution argumentSubstitution fullSubstitution) else Nothing
          | tfiiClosed equation,
            not (variableKindsApart equation patterns),
            couldUnifyAll family patterns arguments,
            couldUnifyAll family (equationKindPatterns equation) (pairedTargetKinds equation),
            maybe True (and . zipWith (couldUnify family) argumentKinds) (traverse kindOf patterns) ->
              search (equation : blockers) rest
        _ -> search blockers rest
    -- The kind patterns of an equation, as the @\@k1 \@(k2 -> k3) \@r@ of
    -- @ApplyTyCon@, against the kind arguments of the target. A target
    -- without kind arguments gets its kinds from its arguments only.
    equationKindPatterns equation =
      case tfiiLeft equation of
        TcTyConApp _ patterns _ | not (null targetKinds) -> patterns
        _ -> []
    pairedTargetKinds equation = take (length (equationKindPatterns equation)) targetKinds
    matchTargetKinds equation
      | null (equationKindPatterns equation) || length (equationKindPatterns equation) /= length targetKinds = Just Map.empty
      | otherwise = matchTypes (equationKindPatterns equation) targetKinds
    -- Whether the kind arguments of the application and those of an
    -- argument give the same type for each kind variable of the equation,
    -- and whether each argument has the kind of its equation variable. A
    -- bare constructor gets its kind from the equation, thus it agrees.
    -- See 'withExactFamilyKinds'.
    agreeingKinds equation targetKindSubstitution argumentSubstitution fullSubstitution =
      and (Map.elems (Map.intersectionWith agree targetKindSubstitution argumentSubstitution))
        && and
          [ agree (applySubst fullSubstitution (tvKind variable)) actualKind
          | variable <- tfiiTyVars equation,
            Just actual <- [Map.lookup (tvUnique variable) argumentSubstitution],
            not (isBareConstructor actual),
            Just actualKind <- [kindOf actual]
          ]
    isBareConstructor ty =
      case ty of
        TcTyConApp _ [] [] -> True
        _ -> False
    agree left right = sameType left right || typeMentionsMeta left || typeMentionsMeta right
    fixesOpenKind equation =
      case tfiiLeft equation of
        TcTyConApp _ kindPatterns _ ->
          not (all isTyVar [kindPattern | (position, kindPattern) <- zip [0 :: Int ..] kindPatterns, position `elem` openKindPositions])
        _ -> False
    -- A poly-kinded constructor with no visible argument gets its kind
    -- from the place where it is used. In @ApSingleR (f ': fs) x@ matched
    -- against @'[h]@, @fs@ binds the @'[]@ that @':@ gave the kind
    -- @[k -> k']@. Alone, that @'[]@ has the kind @[a]@ for each @a@, and
    -- the next reduction cannot find @k'@. Thus the variable keeps the
    -- kind arguments that its own kind gives.
    kindedBareConstructors equation fullSubstitution =
      Map.fromList
        [ (tvUnique variable, kindedTyCon bare kindArguments)
        | variable <- tfiiTyVars equation,
          Just (TcTyCon bare []) <- [Map.lookup (tvUnique variable) fullSubstitution],
          Just kindArguments <- [bareKindArguments bare (applySubst fullSubstitution (tvKind variable))]
        ]
    -- A kind variable that only the kind of an equation variable names:
    -- in @Rep (C b a) = ... (b (Const a))@ with @b :: (k -> Type) -> Type@,
    -- the right-hand side applies @Const@ at @k@, but no argument kind
    -- mentions @k@. The kind of the type that @b@ matched gives it.
    --
    -- A variable whose kind cannot match the kind of its type, with no
    -- meta variable in the two kinds, makes the equation not match. In
    -- @Reduced (Switcher c r xs) = r@ the variable @r@ has the kind
    -- 'Type'. A type variable @r@ of a rigid kind @k@ does not match it, as
    -- in GHC. The kind of another type can have a free variable of its
    -- signature: a bare @'[]@ or @TypeError m@. Thus another type is only
    -- checked when its kind has no variable. In @MkLink (arr :> sub) _@ of
    -- @servant@ the variable @arr@ has the kind @k1 -> k2@, and the
    -- 'Symbol' @\"x\"@ does not match it.
    --
    -- A kind with a meta variable can match the kind of the variable only
    -- after the meta variable is solved. Until then, the equation does not
    -- match. In @simpleToLink@ of @servant@, a meta variable @t0@ of the
    -- kind @k0@ does not match @arr@ of @MkLink (arr :> sub) _@.
    variableKinds equation substitution =
      let pairs =
            [ (tvKind variable, actual, actualKind)
            | variable <- tfiiTyVars equation,
              Just actual <- [Map.lookup (tvUnique variable) substitution],
              Just actualKind <- [kindOf actual]
            ]
       in case matchTypes [patternKind | (patternKind, _, _) <- pairs] [actualKind | (_, _, actualKind) <- pairs] of
            Just kinds -> Just kinds
            Nothing
              | any rigidMismatch pairs || rigidConflict pairs -> Nothing
              -- The kind of a bare poly-kinded constructor has the variable
              -- of its declaration, and it can disagree with the kind that
              -- a type variable gives. In @I (t a) = I t a@ against @b X@
              -- with @b :: (k -> Type) -> Type@, the kind of @b@ gives the
              -- kind of @a@, and the kind of the bare @X@ does not. Thus
              -- the type variables alone give the kinds.
              | otherwise ->
                  let reliable = [pair | pair@(_, actual, _) <- pairs, isTyVar actual]
                   in Just (fromMaybe Map.empty (matchTypes [patternKind | (patternKind, _, _) <- reliable] [actualKind | (_, _, actualKind) <- reliable]))
    -- An equation whose patterns match is apart from the arguments when
    -- the kind of one of its variables cannot become the kind of the type
    -- that the variable matches. In @PARAM k (t m) = t R@ with @t ::
    -- (Type -> Type) -> Type@, the type @Pair a b@ gives @t@ the type
    -- @Pair a@ of the kind @Type -> Type@. No substitution makes the two
    -- kinds equal, so the equation does not block the equations after it,
    -- as in GHC.
    variableKindsApart equation patterns =
      case matchTypes patterns arguments of
        Nothing -> False
        Just substitution ->
          or
            [ not (couldUnify family (tvKind variable) actualKind)
            | variable <- tfiiTyVars equation,
              Just actual <- [Map.lookup (tvUnique variable) substitution],
              Just actualKind <- [kindOf actual]
            ]
            || not (couldUnifyAll family [tvKind variable | (variable, _) <- determined] [actualKind | (_, actualKind) <- determined])
          where
            determined =
              [ (variable, actualKind)
              | variable <- tfiiTyVars equation,
                Just actual <- [Map.lookup (tvUnique variable) substitution],
                Just actualKind <- [kindOf actual],
                isTyVar actual || closedKind actualKind
              ]
    -- Two variables of an equation can share a kind variable, and their
    -- types can then give it two kinds. In @T (b :: k -> Type) ((b' :: k ->
    -- Type) f) = ...@ against @T (B :: (Type -> Type) -> Type) (Maybe
    -- Int)@, the type @B@ gives @k@ the kind @Type -> Type@, and @Maybe@
    -- gives it the kind @Type@. Thus the kinds must match together. Only a
    -- kind that the type determines counts: the kind of a bare poly-kinded
    -- constructor has the variable of its declaration.
    rigidConflict pairs =
      let determined = [pair | pair@(patternKind, actual, actualKind) <- pairs, isTyVar actual || closedKind actualKind, not (typeMentionsMeta patternKind || typeMentionsMeta actualKind)]
       in isNothing (matchTypes [patternKind | (patternKind, _, _) <- determined] [actualKind | (_, _, actualKind) <- determined])
    rigidMismatch (patternKind, actual, actualKind) =
      (isTyVar actual || closedKind actualKind || typeMentionsMeta actualKind)
        && not (typeMentionsMeta patternKind)
        && isNothing (matchTypes [patternKind] [actualKind])
    isTyVar ty =
      case ty of
        TcTyVar _ -> True
        _ -> False
    closedKind ty =
      case ty of
        TcTyVar _ -> False
        TcMetaTv _ -> False
        TcArrowTy -> True
        TcTyLit _ -> True
        TcKindedTyCon _ kindArguments -> all closedKind kindArguments
        TcTyConApp _ kindArguments typeArguments -> all closedKind kindArguments && all closedKind typeArguments
        TcFunTy argument result -> closedKind argument && closedKind result
        TcAppTy function argument -> closedKind function && closedKind argument
        TcForAllTy {} -> False
        TcQualTy {} -> False
    matchResultKinds _ _ | null extraArguments = Just Map.empty
    matchResultKinds equation substitution = do
      resultKind <- applySubst substitution <$> kindOf (tfiiLeft equation)
      extraKinds <- traverse kindOf extraArguments
      matchTypes (take (length extraKinds) (argumentKindsOf resultKind)) extraKinds
    argumentKindsOf (TcFunTy argument result) = argument : argumentKindsOf result
    argumentKindsOf _ = []

-- | Whether a match of a pattern against a type takes a saturated type
-- family application apart. The match does that when an application
-- pattern @f x@ meets @F s@ with a family @F@: then @f@ gets the bare @F@.
-- A family application is not an application of its head. It is equal to
-- the type that it reduces to. Thus the equation does not match it, as in
-- GHC. In @Defined (f x) = Defined f@, the stuck @Defined (F s0)@ must not
-- reduce to @Defined F@.
splitsFamilyApplication :: (TyCon -> Bool) -> TcType -> TcType -> Bool
splitsFamilyApplication family = go
  where
    go patternType target =
      case (patternType, target) of
        (TcAppTy {}, TcTyConApp targetTyCon _ targetArguments@(_ : _))
          | family targetTyCon && length targetArguments <= tyConArity targetTyCon -> True
        (TcAppTy function argument, TcTyConApp targetTyCon targetKindArguments targetArguments)
          | Just (initial, final) <- unsnoc targetArguments ->
              go function (TcTyConApp targetTyCon targetKindArguments initial) || go argument final
        (TcTyConApp tyCon kindArguments arguments, TcAppTy targetFunction targetArgument)
          | Just (initial, final) <- unsnoc arguments ->
              go (TcTyConApp tyCon kindArguments initial) targetFunction || go final targetArgument
        (TcTyConApp tyCon _ arguments, TcTyConApp targetTyCon _ targetArguments)
          | tyCon == targetTyCon -> or (zipWith go arguments targetArguments)
        (TcAppTy function argument, TcAppTy targetFunction targetArgument) ->
          go function targetFunction || go argument targetArgument
        (TcFunTy argument result, TcFunTy targetArgument targetResult) ->
          go argument targetArgument || go result targetResult
        _ -> False

-- | Whether two equations of a closed family are compatible, as in GHC.
-- The equations are compatible when their left sides are apart, or when
-- the unifier of the left sides makes the two right sides equal. Then the
-- earlier equation cannot block the later one. Where the two equations
-- agree, the earlier equation gives the same result as the later one.
--
-- In @servant@, the equations @Or () b = ()@ and @Or a () = ()@ are
-- compatible. Thus @Or (IsElem' e api) ()@ reduces to @()@, although the
-- stuck @IsElem' e api@ is not apart from @()@.
--
-- If the result is not known, the equations are not compatible. An
-- example is two equations that share a variable.
compatibleEquations :: (TyCon -> Bool) -> TypeFamilyInstanceInfo -> TypeFamilyInstanceInfo -> Bool
compatibleEquations family later earlier
  | any (`elem` laterVariables) earlierVariables = False
  | otherwise =
      case (tfiiLeft later, tfiiLeft earlier) of
        -- The heads are the same family. Unify the arguments only, because
        -- the unifier does not unify a family application.
        (TcTyConApp _ laterKinds laterArguments, TcTyConApp _ earlierKinds earlierArguments)
          | length laterArguments == length earlierArguments ->
              case unifyLeftSides family (laterVariables <> earlierVariables) (pairedKindArguments laterKinds earlierKinds <> zip laterArguments earlierArguments) Map.empty of
                LeftSidesApart -> True
                LeftSidesUnknown -> False
                LeftSidesUnify substitution ->
                  equalType (substituteAll substitution (tfiiRight later)) (substituteAll substitution (tfiiRight earlier))
        _ -> False
  where
    laterVariables = typeVariableUniques (tfiiLeft later)
    earlierVariables = typeVariableUniques (tfiiLeft earlier)

-- | The result of the unification of the left sides of two equations.
data LeftSideUnification
  = LeftSidesApart
  | LeftSidesUnknown
  | LeftSidesUnify !(Map.Map Unique TcType)

-- | Unify pairs of types. Only the variables in the list can get a
-- substitution. The result is 'LeftSidesUnknown' when a pair can become
-- equal or apart, for example a stuck family application.
unifyLeftSides :: (TyCon -> Bool) -> [Unique] -> [(TcType, TcType)] -> Map.Map Unique TcType -> LeftSideUnification
unifyLeftSides family variables = go
  where
    go pairs substitution =
      case pairs of
        [] -> LeftSidesUnify substitution
        (left, right) : rest -> step (resolve substitution left) (resolve substitution right) rest substitution
    resolve substitution ty =
      case ty of
        TcTyVar variable
          | Just bound <- Map.lookup (tvUnique variable) substitution -> resolve substitution bound
        _ -> ty
    bindable ty =
      case ty of
        TcTyVar variable | tvUnique variable `elem` variables -> Just variable
        _ -> Nothing
    step left right rest substitution =
      case (left, right) of
        (TcTyVar leftVariable, TcTyVar rightVariable)
          | tvUnique leftVariable == tvUnique rightVariable -> go rest substitution
        _
          | Just variable <- bindable left -> bind variable right rest substitution
          | Just variable <- bindable right -> bind variable left rest substitution
        (TcTyConApp leftTyCon leftKinds leftArguments, TcTyConApp rightTyCon rightKinds rightArguments)
          | family leftTyCon || family rightTyCon -> LeftSidesUnknown
          | leftTyCon /= rightTyCon -> LeftSidesApart
          | length leftArguments /= length rightArguments -> LeftSidesUnknown
          | otherwise -> go (pairedKindArguments leftKinds rightKinds <> zip leftArguments rightArguments <> rest) substitution
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          go ((leftArgument, rightArgument) : (leftResult, rightResult) : rest) substitution
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
          go ((leftFunction, rightFunction) : (leftArgument, rightArgument) : rest) substitution
        (TcTyLit leftLiteral, TcTyLit rightLiteral)
          | leftLiteral == rightLiteral -> go rest substitution
          | otherwise -> LeftSidesApart
        (TcArrowTy, TcArrowTy) -> go rest substitution
        (TcTyConApp tyCon _ _, TcTyLit _) | not (family tyCon) -> LeftSidesApart
        (TcTyLit _, TcTyConApp tyCon _ _) | not (family tyCon) -> LeftSidesApart
        (TcTyConApp tyCon _ _, TcFunTy {}) | not (family tyCon) -> LeftSidesApart
        (TcFunTy {}, TcTyConApp tyCon _ _) | not (family tyCon) -> LeftSidesApart
        (TcTyLit _, TcFunTy {}) -> LeftSidesApart
        (TcFunTy {}, TcTyLit _) -> LeftSidesApart
        _
          | left == right -> go rest substitution
          | otherwise -> LeftSidesUnknown
    -- A variable that occurs in its own binding gives an infinite type.
    -- GHC does not count such equations as apart.
    bind variable ty rest substitution
      | tvUnique variable `elem` typeVariableUniques (substituteAll substitution ty) = LeftSidesUnknown
      | otherwise = go rest (Map.insert (tvUnique variable) ty substitution)

-- | Apply a substitution again until the type does not change. The
-- bindings of 'unifyLeftSides' can contain other bound variables.
substituteAll :: Map.Map Unique TcType -> TcType -> TcType
substituteAll substitution ty =
  let ty' = applySubst substitution ty
   in if Exact ty' == Exact ty then ty else substituteAll substitution ty'

-- | The uniques of the type variables in a type, without their kinds.
typeVariableUniques :: TcType -> [Unique]
typeVariableUniques ty =
  case ty of
    TcTyVar variable -> [tvUnique variable]
    TcTyConApp _ kindArguments arguments -> concatMap typeVariableUniques (kindArguments <> arguments)
    TcFunTy argument result -> typeVariableUniques argument <> typeVariableUniques result
    TcAppTy function argument -> typeVariableUniques function <> typeVariableUniques argument
    TcForAllTy _ body -> typeVariableUniques body
    TcQualTy _ body -> typeVariableUniques body
    _ -> []

equationArguments :: TypeFamilyInstanceInfo -> Maybe [TcType]
equationArguments info =
  case tfiiLeft info of
    TcTyCon _ patterns -> Just patterns
    TcKindedTyCon {} -> Just []
    _ -> Nothing

-- | Whether patterns could match types once more is known about them.
--
-- As in GHC's apartness check, every type variable of the target counts
-- as unifiable -- a skolem here is instantiated elsewhere -- and so does a
-- stuck type family application, which may reduce to anything. A pattern
-- variable that occurs more than once, as @d@ in @d / d@, binds types
-- that must unify with each other. Thus @'Dim 'Pos1 / 'Dim 'Zero@ is apart
-- from @d / d@.
couldUnifyAll :: (TyCon -> Bool) -> [TcType] -> [TcType] -> Bool
couldUnifyAll family patterns targets =
  case concat <$> zipWithM (patternBindings family) patterns targets of
    Nothing -> False
    Just bindings ->
      all
        consistent
        (Map.elems (Map.fromListWith (<>) [(tvUnique variable, [target]) | (variable, target) <- bindings]))
  where
    consistent bound = and [typesCouldUnify family left right | (left, rest) <- picks bound, right <- rest]
    picks values = case values of
      [] -> []
      value : rest -> (value, rest) : picks rest

couldUnify :: (TyCon -> Bool) -> TcType -> TcType -> Bool
couldUnify family patternType target = couldUnifyAll family [patternType] [target]

-- | The types that the pattern variables bind when a pattern could match a
-- type, or 'Nothing' when the two are apart.
patternBindings :: (TyCon -> Bool) -> TcType -> TcType -> Maybe [(TyVarId, TcType)]
patternBindings family = go
  where
    go patternType target =
      case (patternType, target) of
        (TcTyVar variable, _) -> Just [(variable, target)]
        (_, TcTyVar _) -> Just []
        (_, TcMetaTv _) -> Just []
        (_, TcTyCon targetTyCon _) | family targetTyCon -> Just []
        -- The kind arguments are kinds, and a kind can still change.
        (TcKindedTyCon tyCon _, TcKindedTyCon targetTyCon _) -> sameTyCon tyCon targetTyCon
        (TcKindedTyCon tyCon _, TcTyCon targetTyCon []) -> sameTyCon tyCon targetTyCon
        (TcTyCon tyCon [], TcKindedTyCon targetTyCon _) -> sameTyCon tyCon targetTyCon
        (TcTyConApp tyCon kindArguments arguments, TcTyConApp targetTyCon targetKindArguments targetArguments)
          | tyCon == targetTyCon && length arguments == length targetArguments ->
              concat <$> mapM (uncurry go) (pairedKindArguments kindArguments targetKindArguments <> zip arguments targetArguments)
          | otherwise -> Nothing
        (TcFunTy argument result, TcFunTy targetArgument targetResult) ->
          (<>) <$> go argument targetArgument <*> go result targetResult
        (TcAppTy function argument, TcAppTy targetFunction targetArgument) ->
          (<>) <$> go function targetFunction <*> go argument targetArgument
        -- An application can have a variable head, as @subs m@. It is not
        -- apart from a constructor application, because the variable can
        -- become the constructor applied to the other arguments. Thus
        -- @IsUndefined (subs m)@ is not apart from @IsUndefined (Undefined
        -- m')@.
        (TcTyConApp tyCon kindArguments arguments, TcAppTy targetFunction targetArgument)
          | Just (initial, final) <- unsnoc arguments ->
              (<>) <$> go (TcTyConApp tyCon kindArguments initial) targetFunction <*> go final targetArgument
        (TcAppTy function argument, TcTyConApp targetTyCon targetKindArguments targetArguments)
          | Just (initial, final) <- unsnoc targetArguments ->
              (<>) <$> go function (TcTyConApp targetTyCon targetKindArguments initial) <*> go argument final
        (TcFunTy {}, TcAppTy {}) -> Just []
        (TcAppTy {}, TcFunTy {}) -> Just []
        _
          | patternType == target -> Just []
          | otherwise -> Nothing
    sameTyCon tyCon targetTyCon = if tyCon == targetTyCon then Just [] else Nothing

-- | Whether two types that one pattern variable binds could become equal.
-- A type variable, a meta variable, or a stuck family application on
-- either side can become anything.
typesCouldUnify :: (TyCon -> Bool) -> TcType -> TcType -> Bool
typesCouldUnify family = go
  where
    open ty = case ty of
      TcTyVar _ -> True
      TcMetaTv _ -> True
      TcTyCon tyCon _ -> family tyCon
      _ -> False
    go left right
      | open left || open right = True
      | otherwise =
          case (left, right) of
            (TcKindedTyCon tyCon _, TcKindedTyCon tyCon' _) -> tyCon == tyCon'
            (TcKindedTyCon tyCon _, TcTyCon tyCon' []) -> tyCon == tyCon'
            (TcTyCon tyCon [], TcKindedTyCon tyCon' _) -> tyCon == tyCon'
            (TcTyConApp tyCon kindArguments arguments, TcTyConApp tyCon' kindArguments' arguments') ->
              tyCon == tyCon'
                && length arguments == length arguments'
                && all (uncurry go) (pairedKindArguments kindArguments kindArguments')
                && and (zipWith go arguments arguments')
            (TcFunTy argument result, TcFunTy argument' result') -> go argument argument' && go result result'
            (TcAppTy function argument, TcAppTy function' argument') -> go function function' && go argument argument'
            (TcTyConApp tyCon kindArguments arguments, TcAppTy function' argument')
              | Just (initial, final) <- unsnoc arguments ->
                  go (TcTyConApp tyCon kindArguments initial) function' && go final argument'
            (TcAppTy function argument, TcTyConApp tyCon' kindArguments' arguments')
              | Just (initial, final) <- unsnoc arguments' ->
                  go function (TcTyConApp tyCon' kindArguments' initial) && go argument final
            (TcFunTy {}, TcAppTy {}) -> True
            (TcAppTy {}, TcFunTy {}) -> True
            _ -> left == right
