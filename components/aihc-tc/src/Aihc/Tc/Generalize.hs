-- | Let-generalization.
--
-- For top-level bindings, we generalize over free meta-variables that
-- are not in the environment, and abstract over residual class constraints
-- as dictionary parameters.
module Aihc.Tc.Generalize
  ( generalize,
    generalizeIgnoring,
    generalizeAndCommit,
    generalizeAndCommitIgnoring,
    generalizeAndCommitWithInterior,
    generalizeGroupAndCommitIgnoring,
    GroupQuantification (..),
    environmentMetaVars,
    collectMetaVars,
    predMetaVars,
    substMetasPred,
    quantifiableEquality,
    nubOrd,
  )
where

import Aihc.Tc.Kind (defaultKindMetas, deferKindMetas)
import Aihc.Tc.Monad (TcBinder (..), TcM, deferKindMeta, forgetSettledMetaTerms, freshSkolemTv, getKinds, getMetaTermEnv, getPolyKinds, readMetaTv, readMetaTvKind, writeMetaTv)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (filterM, forM, forM_, void, when)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | Generalize a monotype into a type scheme.
--
-- Collects free meta-variables in the type (but not in the environment),
-- promotes them to universally quantified type variables, and wraps
-- any residual predicates.
generalize :: TcType -> [Pred] -> TcM TypeScheme
generalize = generalizeIgnoring Set.empty

-- | Generalize a monotype and commit generalized meta-variables.
--
-- Pending annotations may still point at the original meta-variables. Once
-- those metas become quantified type variables, the meta store must know that
-- replacement so later zonking cannot expose raw type-checking metavariables.
generalizeAndCommit :: TcType -> [Pred] -> TcM TypeScheme
generalizeAndCommit = generalizeAndCommitIgnoring Set.empty

-- | Generalize a monotype while ignoring the selected environment binders.
--
-- This is used for recursive local binding groups: the group's placeholder
-- binders are in scope while the group is checked, but they are not part of
-- the outer environment that should block generalization.
generalizeIgnoring :: Set.Set Entity -> TcType -> [Pred] -> TcM TypeScheme
generalizeIgnoring ignoredKeys ty preds =
  fst <$> generalizeIgnoringWithSubst ignoredKeys [] ty preds

-- | Generalize while ignoring selected binders, then write the generalized
-- substitutions back to the meta store.
generalizeAndCommitIgnoring :: Set.Set Entity -> TcType -> [Pred] -> TcM TypeScheme
generalizeAndCommitIgnoring ignoredKeys ty preds = do
  (scheme, subst) <- generalizeIgnoringWithSubst ignoredKeys [] ty preds
  forM_ subst (uncurry writeMetaTv)
  pure scheme

-- | Generalize a monotype, and also quantify the meta-variables of some
-- interior types that the monotype does not mention. Then write the
-- substitution back to the meta store.
--
-- A rewrite rule needs this. An occurrence inside a side of a rule can
-- have a type variable that the type of the rule does not mention, for
-- example the intermediate type of @re (re s)@. The rule must match at
-- each such type, so the type variable becomes a type binder of the rule.
-- The type variables of the monotype come first in the scheme.
generalizeAndCommitWithInterior :: [TcType] -> TcType -> [Pred] -> TcM TypeScheme
generalizeAndCommitWithInterior interior ty preds = do
  (scheme, subst) <- generalizeIgnoringWithSubst Set.empty interior ty preds
  forM_ subst (uncurry writeMetaTv)
  pure scheme

-- | Generalize the bindings of one recursive group over one shared set of
-- type variables, then write the substitution back to the meta store.
--
-- The bindings of a group share meta-variables. A separate generalization
-- of each binding would turn a shared meta-variable into a type variable
-- of the first binding, and the later bindings would then mention a type
-- variable that they do not quantify. The caller selects which shared type
-- variables each scheme quantifies.
generalizeGroupAndCommitIgnoring :: GroupQuantification -> Set.Set Entity -> [Unique] -> [(TcType, [Pred])] -> TcM [TypeScheme]
generalizeGroupAndCommitIgnoring quantification ignoredKeys monoMetaVars bindings = do
  envMetaVars <- (++ monoMetaVars) <$> environmentMetaVars ignoredKeys
  zonked <- mapM zonkBinding bindings
  forM_ zonked (uncurry (defaultRuntimeRepMetas envMetaVars))
  zonked' <- mapM zonkBinding zonked
  let ownMetaVars = [nubOrd (collectMetaVars ty ++ concatMap predMetaVars preds) | (ty, preds) <- zonked']
      envMetaSet = Set.fromList envMetaVars
      uniqueMetaVars = filter (`Set.notMember` envMetaSet) (nubOrd (concat ownMetaVars))
      bindingMetaVars =
        case quantification of
          QuantifyOwnVariables -> ownMetaVars
          QuantifyGroupVariables -> map (const uniqueMetaVars) ownMetaVars
  settleKinds <- settleKindsNow
  when settleKinds (mapM_ defaultMetaKind uniqueMetaVars)
  kindVariables <- openKindVariables settleKinds envMetaVars uniqueMetaVars (map fst zonked') (concatMap snd zonked')
  tvs <- metaVarsToTyVars settleKinds uniqueMetaVars
  let subst = zip uniqueMetaVars (map TcTyVar tvs)
  forM_ subst (uncurry writeMetaTv)
  -- Resolve the kind metas before each use substitutes the kind variables.
  generalized <- mapM zonkBinding zonked'
  pure
    [ Scheme ([kindVariable | kindVariable <- kindVariables, any (typeMentionsTyVar kindVariable . tvKind) bound] <> bound) [] (map (substMetasPred subst) preds) (substMetas subst ty)
    | ((ty, preds), metaVars) <- zip generalized bindingMetaVars,
      let bound = [tv | (unique, tv) <- zip uniqueMetaVars tvs, unique `elem` metaVars]
    ]
  where
    zonkBinding (ty, preds) = (,) <$> zonkType ty <*> mapM zonkPred preds

-- | The shared type variables that each scheme of a group quantifies.
data GroupQuantification
  = -- | Each scheme quantifies the type variables that its own type or
    -- predicates mention. The bindings of a pattern binding need this:
    -- each one only selects its part of the shared right-hand side.
    QuantifyOwnVariables
  | -- | Each scheme quantifies all type variables of the group. A
    -- strongly connected component needs this. A use inside the group
    -- has the monomorphic type of the binding that it uses, so the body
    -- of each binding can mention each type variable of the group. In
    -- @r = const (f s); s = g (argument r)@, the type of @s@ does not
    -- mention the proxy type of @r@, but the use of @r@ in @s@ does. A
    -- variable that the type of a binding does not mention is instantiated
    -- at each use, and nothing determines it there.
    QuantifyGroupVariables

generalizeIgnoringWithSubst :: Set.Set Entity -> [TcType] -> TcType -> [Pred] -> TcM (TypeScheme, [(Unique, TcType)])
generalizeIgnoringWithSubst ignoredKeys interior ty preds = do
  envMetaVars <- environmentMetaVars ignoredKeys
  ty' <- zonkType ty
  preds' <- mapM zonkPred preds
  interior' <- mapM zonkType interior
  defaultRuntimeRepMetas envMetaVars (foldr TcFunTy ty' interior') preds'
  ty'' <- zonkType ty'
  preds'' <- mapM zonkPred preds'
  interior'' <- mapM zonkType interior'
  let freeMetaVars = collectMetaVars ty'' ++ concatMap predMetaVars preds'' ++ concatMap collectMetaVars interior''
      uniqueFreeMetaVars = nubOrd freeMetaVars
      envMetaSet = Set.fromList envMetaVars
      uniqueMetaVars = filter (`Set.notMember` envMetaSet) uniqueFreeMetaVars
  -- Only a quantified meta-variable needs a fixed kind now. A meta-variable
  -- of the environment, such as the type of a lambda-bound variable, keeps
  -- its open kind until a use fixes it; an unlifted use is still possible.
  settleKinds <- settleKindsNow
  when settleKinds (mapM_ defaultMetaKind uniqueMetaVars)
  -- Under PolyKinds an open kind of a quantified variable is a kind
  -- variable of the binding, as in GHC: @neuter x = Const x@ has the type
  -- @forall {k} a (b :: k). a -> Const a b@, and each use chooses @k@. A
  -- kind meta that the environment can still reach stays open.
  kindVariables <- openKindVariables settleKinds envMetaVars uniqueMetaVars (ty'' : interior'') preds''
  -- The kind defaulting can solve a quantified meta. An interior type of a
  -- rewrite rule holds the kind argument @k@ of @put :: forall k (f :: k ->
  -- Type) (t :: k). ...@ beside @t@. The kind of @t@ is then defaulted, and
  -- @k@ is 'Type'. Quantify only the metas that are still open, or @k@
  -- would also become a type variable that the kinds do not mention.
  openMetaVars <- filterM (fmap isNothing . readMetaTv) uniqueMetaVars
  -- Create a type variable for each free meta-variable, naming them
  -- sequentially starting from 'a'.
  tvs <- metaVarsToTyVars settleKinds openMetaVars
  let subst = zip openMetaVars (map TcTyVar tvs)
  quantifiedTy <- zonkType (substMetas subst ty'')
  quantifiedPreds <- mapM (zonkPred . substMetasPred subst) preds''
  pure (Scheme (kindVariables <> tvs) [] quantifiedPreds quantifiedTy, subst)

-- | The kind variables of a binding that quantifies the given metas: each
-- open kind meta that their kinds reach and the environment does not.
-- The types are the binding types: a meta at a value position of them has
-- a lifted kind, and its kind is not a kind variable.
--
-- A class predicate does not spell the kind arguments of its class, so a
-- binding whose predicates mention a quantified meta keeps its kinds open:
-- they are settled with the enclosing declaration, as before. A quantified
-- meta at a value position is the exception. Its kind is 'Type' in each
-- binding, and nothing settles it later if no use site tracks it: in @f x =
-- spr x@, with @class Ty r where spr :: r@, the kind of the type of @x@
-- stays open, and System FC gets a binder with an open kind. A meta of the
-- environment keeps its open kind here: in @g y = let h z = case sh z of
-- Unit -> y in h Unit +# 1#@, the type of @y@ is a value position of @h@,
-- and the later use of @y@ gives it an unlifted kind.
openKindVariables :: Bool -> [Unique] -> [Unique] -> [TcType] -> [Pred] -> TcM [TyVarId]
openKindVariables settleKinds envMetaVars quantified bindingTypes predicates
  | settleKinds = pure []
  | otherwise = do
      kinds <- getKinds
      let predicated = any (any (`elem` quantified) . predMetaVars) predicates
          valueMetas = concatMap valuePositionMetas bindingTypes
      forM_ (if predicated then filter (`elem` quantified) valueMetas else valueMetas) $ \meta -> do
        metaKind <- zonkType =<< readMetaTvKind meta
        case metaKind of
          TcMetaTv kindMeta -> writeMetaTv kindMeta (typeKind kinds)
          _ -> pure ()
      environmentReachable <- Set.fromList <$> reachableMetaVars envMetaVars
      reachable <- reachableMetaVars quantified
      let quantifiedSet = Set.fromList quantified
          open = [meta | meta <- reachable, meta `Set.notMember` quantifiedSet, meta `Set.notMember` environmentReachable]
          -- A kind meta that a predicate spells as a kind argument, as
          -- the @k@ of @SingKind ('KProxy :: KProxy k)@, is substituted
          -- in the predicate at each use. Thus it can be a kind variable
          -- also when the binding has predicates.
          spelled = concatMap predKindArgumentMetas predicates
      if predicated
        then quantifyKindMetas [meta | meta <- open, meta `elem` spelled]
        else quantifyKindMetas open

-- | The metas that stand for the type of a value: the type itself, and
-- the arguments and results of its function arrows. An arrow in an
-- argument of a type constructor also has value positions: in @h _ = Just
-- (\_ -> e)@, the type @a -> Maybe (b -> c)@ gives @b@ and @c@ a lifted
-- kind. A meta that is itself a type constructor argument, as the @b@ of
-- @Proxy b@, is not at a value position.
valuePositionMetas :: TcType -> [Unique]
valuePositionMetas ty =
  case ty of
    TcMetaTv unique -> [unique]
    TcFunTy argument result -> valuePositionMetas argument ++ valuePositionMetas result
    TcForAllTy _ body -> valuePositionMetas body
    TcQualTy _ body -> valuePositionMetas body
    _ -> nestedArrowMetas ty
  where
    nestedArrowMetas nested =
      case nested of
        TcFunTy {} -> valuePositionMetas nested
        TcTyCon _ arguments -> concatMap nestedArrowMetas arguments
        TcAppTy function argument -> nestedArrowMetas function ++ nestedArrowMetas argument
        TcForAllTy _ body -> nestedArrowMetas body
        TcQualTy _ body -> nestedArrowMetas body
        _ -> []

-- | Turn open kind metas into kind variables. A kind meta can have the
-- kind 'Type', or a promoted data kind, as the @t0 :: MessageKind@ of @m ::
-- Method t0@: @supported' m = ...@ with @m :: SMethod m0@ gets the type
-- @forall {t} (m :: Method t). SMethod m -> ...@, as in GHC. A kind that
-- still has a meta is not settled, and a representation is not quantified.
quantifyKindMetas :: [Unique] -> TcM [TyVarId]
quantifyKindMetas metas = do
  fmap concat . forM (zip [0 :: Int ..] metas) $ \(index, meta) -> do
    solution <- readMetaTv meta
    metaKind <- zonkType =<< readMetaTvKind meta
    case solution of
      Nothing
        | quantifiableKind metaKind -> do
            variable <- freshSkolemTv (T.pack ("k" <> show index))
            let kindVariable = setTyVarKind metaKind variable
            writeMetaTv meta (TcTyVar kindVariable)
            pure [kindVariable]
      _ -> pure []
  where
    quantifiableKind kind = case kind of
      KRuntimeRep -> False
      KLevity -> False
      _ -> null (collectMetaVars kind)

-- | Solve every RuntimeRep meta-variable that quantification would capture.
--
-- GHC never generalizes over a RuntimeRep variable, so @seqAlias = seq@ gets
-- the type @a -> b -> b@ instead of a representation-polymorphic scheme. The
-- representation variables of a binding hide in the /kinds/ of the type's
-- meta-variables, so we walk those kinds transitively and default each
-- unsolved RuntimeRep meta-variable to LiftedRep. Meta-variables the
-- environment already mentions are left alone: they belong to an enclosing
-- binding that decides their fate.
defaultRuntimeRepMetas :: [Unique] -> TcType -> [Pred] -> TcM ()
defaultRuntimeRepMetas envMetaVars ty preds = do
  reachable <- reachableMetaVars (collectMetaVars ty ++ concatMap predMetaVars preds)
  let envMetaSet = Set.fromList envMetaVars
  mapM_ defaultOne (filter (`Set.notMember` envMetaSet) reachable)
  where
    defaultOne unique = do
      solution <- readMetaTv unique
      case solution of
        Just {} -> pure ()
        Nothing -> do
          kinds <- getKinds
          kind <- zonkType =<< readMetaTvKind unique
          case kind of
            KRuntimeRep -> writeMetaTv unique (liftedRep kinds)
            _ -> pure ()

-- | The meta-variables reachable from a set of roots, following the kind of
-- each meta-variable. A type such as @a -> b -> b@ does not mention the
-- RuntimeRep variable of @b@ anywhere except in @b@'s kind.
reachableMetaVars :: [Unique] -> TcM [Unique]
reachableMetaVars = go Set.empty []
  where
    go _ found [] = pure (reverse found)
    go seen found (unique : rest)
      | unique `Set.member` seen = go seen found rest
      | otherwise = do
          kind <- zonkType =<< readMetaTvKind unique
          go (Set.insert unique seen) (unique : found) (collectMetaVars kind ++ rest)

-- | Meta-variables that the environment mentions. Generalization does not
-- quantify over them. The ignored binders are not part of the environment.
environmentMetaVars :: Set.Set Entity -> TcM [Unique]
environmentMetaVars ignoredKeys = do
  env <- getMetaTermEnv
  found <- mapM (\(key, binder) -> (key,) <$> binderMetaVars binder) [entry | entry@(key, _) <- Map.toList env, key `Set.notMember` ignoredKeys]
  forgetSettledMetaTerms [key | (key, []) <- found]
  pure (nubOrd (concatMap snd found))

-- | Collect free meta-variable uniques from a type.
collectMetaVars :: TcType -> [Unique]
collectMetaVars (TcMetaTv u) = [u]
collectMetaVars TcArrowTy = []
collectMetaVars (TcTyLit _) = []
collectMetaVars (TcTyVar _) = []
collectMetaVars (TcTyCon _ args) = concatMap collectMetaVars args
-- The kind arguments are kinds. A kind meta is not quantified: it is
-- settled with the other kinds when the module is finalized.
collectMetaVars (TcKindedTyCon _ _) = []
collectMetaVars (TcFunTy a b) = collectMetaVars a ++ collectMetaVars b
collectMetaVars (TcForAllTy _ body) = collectMetaVars body
collectMetaVars (TcQualTy ps body) = concatMap predMetaVars ps ++ collectMetaVars body
collectMetaVars (TcAppTy f a) = collectMetaVars f ++ collectMetaVars a

-- | Whether a binding can put an equality in its inferred context. GHC
-- puts an equality there only when one side is an application of a type
-- family to a meta-variable. For example, @IndexOf c ~ (Int, Int)@ waits
-- until a use of the binding gives @c@. The first argument tells which
-- type constructors are type families.
quantifiableEquality :: (TyCon -> Bool) -> TcType -> TcType -> Bool
quantifiableEquality isFamily left right = any familyOfMeta [left, right]
  where
    familyOfMeta ty =
      case ty of
        TcTyCon tyCon arguments -> isFamily tyCon && not (null (concatMap collectMetaVars arguments))
        _ -> False

-- | The meta-variables in the kind arguments of a predicate.
predKindArgumentMetas :: Pred -> [Unique]
predKindArgumentMetas predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> concatMap typeAndKindMetas classKindArguments <> concatMap kindArgumentMetas arguments
    EqPred left right -> kindArgumentMetas left <> kindArgumentMetas right
    IParamPred _ payload -> kindArgumentMetas payload
    IrredPred constraint -> kindArgumentMetas constraint
    QuantifiedPred _ antecedents consequent -> concatMap predKindArgumentMetas antecedents <> predKindArgumentMetas consequent
  where
    kindArgumentMetas ty =
      case ty of
        TcTyConApp _ kindArguments arguments -> concatMap typeAndKindMetas kindArguments <> concatMap kindArgumentMetas arguments
        TcFunTy argument result -> kindArgumentMetas argument <> kindArgumentMetas result
        TcAppTy function argument -> kindArgumentMetas function <> kindArgumentMetas argument
        TcForAllTy _ body -> kindArgumentMetas body
        TcQualTy predicates body -> concatMap predKindArgumentMetas predicates <> kindArgumentMetas body
        _ -> []
    typeAndKindMetas ty = collectMetaVars ty <> kindArgumentMetas ty

-- | Collect free meta-variable uniques from a predicate.
predMetaVars :: Pred -> [Unique]
predMetaVars (ClassPredApp _ classKindArguments args) = concatMap collectMetaVars (classKindArguments <> args)
predMetaVars (EqPred a b) = collectMetaVars a ++ collectMetaVars b
predMetaVars (IParamPred _ payload) = collectMetaVars payload
predMetaVars (IrredPred constraint) = collectMetaVars constraint
predMetaVars (QuantifiedPred variables antecedents consequent) =
  concatMap (collectMetaVars . tvKind) variables
    ++ concatMap predMetaVars antecedents
    ++ predMetaVars consequent

-- | Create a type variable from a meta-variable unique, using a
-- sequential index for naming (so the first generalized variable is
-- 'a', the second 'b', etc.).
metaVarsToTyVars :: Bool -> [Unique] -> TcM [TyVarId]
metaVarsToTyVars settleKinds uniques = mapM makeTyVar (zip [0 ..] uniques)
  where
    makeTyVar (index, unique) = do
      kind <- readMetaTvKind unique >>= (if settleKinds then defaultKindMetas else deferKindMetas deferKindMeta)
      rawTyVar <- freshSkolemTv (mkName index)
      pure (setTyVarKind kind rawTyVar)

    mkName i =
      let c = toEnum (fromEnum 'a' + i `mod` 26)
       in if i < 26
            then T.singleton c
            else T.pack [c] <> T.pack (show (i `div` 26))

defaultMetaKind :: Unique -> TcM ()
defaultMetaKind unique = do
  kind <- readMetaTvKind unique
  -- defaultKindMetas writes each solution to the meta-variable store.
  void (defaultKindMetas kind)

-- | Whether the kinds of the meta-variables a binding quantifies over
-- must be settled before they are quantified.
--
-- Without PolyKinds an open kind defaults to 'Type' here. With it the
-- kind is left open instead. A binding local to a kind-polymorphic
-- instance is used at that instance's own kind, which need not be 'Type',
-- and fixing the kind here would make the binding unusable in the very
-- body it belongs to; FC has no way to bind a kind variable of a local
-- scheme, so quantifying over it is not an option either. The kind is
-- settled once the component is checked, by
-- 'Aihc.Tc.Monad.takeDeferredKindMetas'.
settleKindsNow :: TcM Bool
settleKindsNow = not <$> getPolyKinds

-- | Substitute meta-variables with their corresponding type variables.
substMetas :: [(Unique, TcType)] -> TcType -> TcType
substMetas subst = go
  where
    go (TcMetaTv u) = case lookup u subst of
      Just ty -> ty
      Nothing -> TcMetaTv u
    go TcArrowTy = TcArrowTy
    go ty@(TcTyLit _) = ty
    go (TcTyVar tv) = TcTyVar tv
    go (TcKindedTyCon tc kindArgs) = TcKindedTyCon tc (map go kindArgs)
    go (TcTyConApp tc kindArgs args) = TcTyConApp tc (map go kindArgs) (map go args)
    go (TcFunTy a b) = TcFunTy (go a) (go b)
    go (TcForAllTy tv body) = TcForAllTy tv (go body)
    go (TcQualTy ps body) = TcQualTy (map (substMetasPred subst) ps) (go body)
    go (TcAppTy f a) = mkAppTy (go f) (go a)

-- | Substitute meta-variables in a predicate.
substMetasPred :: [(Unique, TcType)] -> Pred -> Pred
substMetasPred subst (ClassPredApp cls classKindArguments args) = ClassPredApp cls (map (substMetas subst) classKindArguments) (map (substMetas subst) args)
substMetasPred subst (EqPred a b) = EqPred (substMetas subst a) (substMetas subst b)
substMetasPred subst (IParamPred name payload) = IParamPred name (substMetas subst payload)
substMetasPred subst (IrredPred constraint) = IrredPred (substMetas subst constraint)
substMetasPred subst (QuantifiedPred variables antecedents consequent) =
  QuantifiedPred
    (map (\variable -> setTyVarKind (substMetas subst (tvKind variable)) variable) variables)
    (map (substMetasPred subst) antecedents)
    (substMetasPred subst consequent)

-- | Zonk a predicate (local copy to avoid circular imports).
zonkPred :: Pred -> TcM Pred
zonkPred (ClassPredApp cls classKindArguments args) = ClassPredApp cls <$> mapM zonkType classKindArguments <*> mapM zonkType args
zonkPred (EqPred a b) = EqPred <$> zonkType a <*> zonkType b
zonkPred (IParamPred name payload) = IParamPred name <$> zonkType payload
zonkPred (IrredPred constraint) = IrredPred <$> zonkType constraint
zonkPred (QuantifiedPred variables antecedents consequent) =
  QuantifiedPred
    <$> mapM zonkVariable variables
    <*> mapM zonkPred antecedents
    <*> zonkPred consequent
  where
    zonkVariable variable = setTyVarKind <$> zonkType (tvKind variable) <*> pure variable

-- | The meta-variables of one binder after zonking. Zonking only replaces
-- meta-variables, so a binder without any needs no zonk. Most binders in the
-- environment are closed top-level schemes.
binderMetaVars :: TcBinder -> TcM [Unique]
binderMetaVars (TcIdBinder (ForAll _ preds ty) _)
  | not (typeMentionsMeta ty) && not (any predicateMentionsMeta preds) = pure []
  | otherwise = do
      ty' <- zonkType ty
      preds' <- mapM zonkPred preds
      pure (collectMetaVars ty' ++ concatMap predMetaVars preds')
binderMetaVars (TcMonoIdBinder ty)
  | not (typeMentionsMeta ty) = pure []
  | otherwise = collectMetaVars <$> zonkType ty

-- | Remove duplicates from a list, and keep the first occurrence of each value.
nubOrd :: (Ord a) => [a] -> [a]
nubOrd = go Set.empty
  where
    go _ [] = []
    go seen (x : xs)
      | x `Set.member` seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs
