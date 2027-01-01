{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The unification of kinds, the equalities that the givens supply, and
-- the solutions of the kind metavariables.
module Aihc.Tc.Kind.Unify
  ( requireRuntimeKind,
    annotatedFamilyKinds,
    kindApplicationSpine,
    zonkTyVarKinds,
    synonymApplicationSpine,
    expandTcTypeSynonyms,
    instantiateForallKind,
    kindedTyConUse,
    settleFamilyResultKindUses,
    quantifiableKind,
    instantiateTyConKind,
    unifyKinds,
    unifyKindsAt,
    refineGivenKind,
    rewriteGivenKind,
    givenKindEqualities,
    refineGivenTyVarKinds,
    refineKeptKindArguments,
    bindKindMeta,
    zonkKind,
    zonkKinds,
    kindNeedsZonkIn,
    anyKindNeedsZonkIn,
    kindIsUnsettledIn,
    anyKindIsUnsettledIn,
    defaultKindMetas,
    deferKindMetas,
    kindMentionsMeta,
    predicateKindsMentionMeta,
    freshKindMeta,
    tcTypeKind,
    listType,
    listTypeKind,
    runtimeRepOrLifted,
  )
where

import Aihc.Resolve (ResolutionNamespace (..))
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..), TypeSynonymInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Instantiate (Instantiation (..), instantiateWithArgs)
import Aihc.Tc.Kind.Syntax (surfaceTypeSpan, typeApplicationSpine)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (occursOutsideFamilies, reduceTypeFamilies, isTypeFamilyTyCon, typeMentionsFamily)
import Aihc.Tc.Syntax (Name (..), SourceSpan, Type (..), TypePromotion (..))
import Aihc.Tc.Types
import Control.Monad (foldM, forM_, when, zipWithM_, (>=>))
import Data.IntMap.Lazy qualified as LazyIntMap
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | Require that a converted type has the kind @TYPE rep@. An open kind
-- becomes 'Type'. A given kind equality can show the kind: with the given
-- @k1 ~ Type@ the argument @r@ of @r -> IO ()@ with @r :: k1@ is a runtime
-- type.
requireRuntimeKind :: Type -> (TcType, TcType) -> TcM TcType
requireRuntimeKind ty (tcTy, actual) = do
  kinds <- getKinds
  actual' <- zonkKind actual >>= refineGivenKind
  case actual' of
    KTYPE {} -> pure tcTy
    KMeta unique -> bindKindMetaAt (surfaceTypeSpan ty) unique (typeKind kinds) >> pure tcTy
    _ -> emitError (surfaceTypeSpan ty) (KindMismatch (typeKind kinds) actual') >> pure tcTy

-- | Keep the kind arguments of an annotated type family application when
-- its visible arguments do not give them. In servant's
-- @Break (NoGeneric routes :: Type) a@, the family @NoGeneric ::
-- forall k. (Type -> Type) -> k@ gets @k@ only from the annotation. The
-- application does not keep its kind arguments (see 'kindedTyConUse'),
-- and the place of the type gives no kind: the parameter of @Break@ is
-- poly-kinded. Thus the annotation is the last place that knows the kind.
--
-- The kind arguments are kept only when the annotation gives each of them
-- without a meta variable. Otherwise the application stays as it is.
annotatedFamilyKinds :: TyCon -> [TcType] -> TcType -> TcType -> TcM TcType
annotatedFamilyKinds tyCon arguments annotated application = do
  found <- lookupTyConByIdentity tyCon
  case found of
    Just info
      | tciFlavor info == TypeFamilyTyCon,
        hasResultOnlyKindVariable (tciKindScheme info) (length arguments),
        not (typeMentionsMeta annotated) -> do
          kinds <- getKinds
          lookupKind <- getKindLookup
          zonkedArguments <- mapM zonkKind arguments
          let ForAll variables _ _ = tciKindScheme info
              kindArguments = do
                checked <- either (const Nothing) Just (typeApplicationKindsWith kinds lookupKind tyCon zonkedArguments (Just annotated))
                mapM (\variable -> Map.lookup (tvUnique variable) (tcInvisibleKindSubstitution checked)) variables
          pure $ case kindArguments of
            Just kindArguments'
              | not (any typeMentionsMeta kindArguments') -> TcTyConApp tyCon kindArguments' arguments
            _ -> application
    _ -> pure application

-- | The head of a type and the visible kind arguments that follow it
-- directly, as @T@ and @[k1, k2]@ for @T \@k1 \@k2@.
kindApplicationSpine :: Type -> (Type, [Type])
kindApplicationSpine = go []
  where
    go arguments ty =
      case ty of
        TSourceSpan _ inner -> go arguments inner
        TParen inner -> go arguments inner
        TTypeApp function argument -> go (argument : arguments) function
        _ -> (ty, arguments)

-- | Zonk the kinds of the type variables in a type, and the kind
-- arguments of its constructors. The type itself is not zonked, thus a
-- recursive synonym in it is not expanded. A kind argument can be a meta
-- that the generalization of the synonym kind solved: in @type P = Param@
-- it is the kind variable of the synonym, and each expansion must
-- instantiate it again.
zonkTyVarKinds :: TcType -> TcM TcType
zonkTyVarKinds ty =
  case ty of
    TcTyVar tyVar -> TcTyVar <$> zonkVariable tyVar
    TcMetaTv {} -> pure ty
    TcArrowTy -> pure ty
    TcTyLit {} -> pure ty
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM zonkKind kindArguments
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM zonkKind kindArguments <*> mapM zonkTyVarKinds arguments
    TcFunTy argument result -> TcFunTy <$> zonkTyVarKinds argument <*> zonkTyVarKinds result
    TcForAllTy tyVar body -> TcForAllTy <$> zonkVariable tyVar <*> zonkTyVarKinds body
    TcQualTy predicates body -> TcQualTy <$> mapM zonkPredicate predicates <*> zonkTyVarKinds body
    TcAppTy function argument -> TcAppTy <$> zonkTyVarKinds function <*> zonkTyVarKinds argument
  where
    zonkVariable tyVar = do
      kind <- zonkKind (tvKind tyVar)
      pure (setTyVarKind kind tyVar)
    zonkPredicate = traversePredParts zonkVariable zonkKind zonkTyVarKinds

-- | The head name, the visible kind arguments, and the arguments of a type
-- constructor application, whether it is spelled prefix (@Assert b c@) or
-- infix (@x <= y@). A synonym applied infix expands exactly as one applied
-- prefix does. A promoted infix constructor names a data constructor, never
-- a synonym.
--
-- The visible kind arguments directly follow the head, as @\@(Type ->
-- Constraint)@ in @PartialApplication \@(Type -> Constraint) HasLink arr@ of
-- @servant@. They give the kind variables of the synonym, not its
-- parameters.
synonymApplicationSpine :: Type -> Maybe (Name, [Type], [Type])
synonymApplicationSpine ty =
  case typeApplicationSpine ty of
    (TCon name _, arguments) ->
      let (kindArguments, rest) = span fst arguments
       in Just (name, map snd kindArguments, map snd rest)
    (TInfix lhs name Unpromoted rhs, arguments) -> Just (name, [], lhs : rhs : map snd arguments)
    _ -> Nothing

expandTcTypeSynonyms :: Set GlobalName -> TcType -> TcM TcType
expandTcTypeSynonyms expanding ty = do
  case ty of
    TcTyVar {} -> pure ty
    TcMetaTv {} -> pure ty
    TcArrowTy -> pure ty
    TcTyLit {} -> pure ty
    -- A synonym is never poly-kinded in this form: it is expanded where
    -- it is written.
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM (expandTcTypeSynonyms expanding) kindArguments
    TcTyConApp tyCon kindArguments arguments -> do
      expandedKinds <- mapM (expandTcTypeSynonyms expanding) kindArguments
      expandedArguments <- mapM (expandTcTypeSynonyms expanding) arguments
      maybeInfo <- lookupTyConByIdentity tyCon
      case maybeInfo >>= tciTypeSynonym of
        Just synonym
          | Just body <- tsiBody synonym,
            let params = tsiParams synonym,
            length expandedArguments >= length params ->
              if tyConKey tyCon `Set.member` expanding
                then do
                  emitError Nothing (OtherError ("recursive type synonym: " <> T.unpack (tyConName tyCon)))
                  pure (TcTyConApp tyCon expandedKinds expandedArguments)
                else do
                  let (synonymArguments, remainingArguments) = splitAt (length params) expandedArguments
                  kindSubstitution <- synonymKindSubstitution (tciKindScheme <$> maybeInfo) params synonymArguments
                  let substitution = Map.fromList (zip (map tvUnique params) synonymArguments) <> kindSubstitution
                      expandedBody = applySubst substitution body
                      expanding' = Set.insert (tyConKey tyCon) expanding
                  normalizedBody <- expandTcTypeSynonyms expanding' expandedBody
                  expandTcTypeSynonyms expanding' (foldl mkAppTy normalizedBody remainingArguments)
        _ -> pure (TcTyConApp tyCon expandedKinds expandedArguments)
    TcFunTy argument result -> TcFunTy <$> expandTcTypeSynonyms expanding argument <*> expandTcTypeSynonyms expanding result
    TcForAllTy tyVar body -> TcForAllTy tyVar <$> expandTcTypeSynonyms expanding body
    TcQualTy predicates body -> TcQualTy <$> mapM expandPredicate predicates <*> expandTcTypeSynonyms expanding body
    TcAppTy function argument -> mkAppTy <$> expandTcTypeSynonyms expanding function <*> expandTcTypeSynonyms expanding argument
  where
    expandPredicate = traversePredParts expandVariable (expandTcTypeSynonyms expanding) (expandTcTypeSynonyms expanding)
    expandVariable variable = do
      kind <- expandTcTypeSynonyms expanding (tvKind variable)
      pure (setTyVarKind kind variable)

instantiateForallKind :: (TcType, TcType) -> TcM (TcType, TcType)
instantiateForallKind (ty, kind) =
  case kind of
    TcForAllTy binder body | not (tvVisible binder) -> do
      kinds <- getKinds
      binderKind <- zonkKind (tvKind binder)
      argument <- if quantifiableKind kinds binderKind then freshTrackedMeta binderKind else freshMetaTvOfKind binderKind
      instantiateForallKind (mkAppTy ty argument, applySubst (Map.singleton (tvUnique binder) argument) body)
    _ -> pure (ty, kind)
  where
    freshTrackedMeta binderKind = do
      meta <- freshMetaTvOfKind binderKind
      case meta of
        TcMetaTv unique -> trackKindMeta unique
        _ -> pure ()
      pure meta

-- | A use of a type constructor with no visible argument yet, and its kind.
-- The kind scheme is instantiated with fresh metas, and a poly-kinded
-- constructor keeps them as its kind arguments. Unification solves them,
-- so the type keeps the kind at which the use site uses the constructor.
kindedTyConUse :: TyConInfo -> TcM (TcType, TcType)
kindedTyConUse info = do
  (scheme, openResult) <- familyKindSchemeForUse info
  instantiation <- instantiateWithArgs scheme
  forM_ openResult $ \(familyResult, variables, useResult) ->
    modifyDeclarations $ \state ->
      state
        { tcsFamilyResultKindUses =
            FamilyResultKindUse familyResult variables (instTypeArgs instantiation) useResult
              : tcsFamilyResultKindUses state
        }
  kinds <- getKinds
  -- Record kind metavariables so that the module boundary can finalize them.
  forM_ (instTypeArgs instantiation) $ \case
    TcMetaTv unique -> do
      kind <- readMetaTvKind unique >>= zonkKind
      when (quantifiableKind kinds kind) (trackKindMeta unique)
    _ -> pure ()
  let kindArguments = instTypeArgs instantiation
      -- Each application of a poly-kinded constructor keeps its kind
      -- arguments (see 'mkAppTy'). The visible arguments do not always
      -- give them. In @SLoTA :: Proxy t -> SLoT ts -> SLoT (t ':&&: ts)@,
      -- the field @SLoT ts@ has the kind argument of @ts@, not the kind of
      -- the result. System FC reads the kept kind arguments, and it does
      -- not calculate them again. A kind variable that is a visible
      -- dependent binder is not invisible, and it does not count.
      --
      -- A data type, a newtype, a data family, or a type synonym family
      -- keeps them. A type family needs them for a kind that only its
      -- result kind gives, as the @r@ of @ApplyTyCon \@k1 \@k2 \@r f@ in
      -- @singletons@. Equation matching reads them (see 'firstEquation').
      -- A promoted data constructor keeps them too, as the @f@ and @t@ of
      -- @'Custom :: forall f t. Symbol -> Method f t@. The place of the use
      -- does not always give them: @SomeMethod (SCustom p)@ leaves them
      -- open, and they default to @Any@. See
      -- @docs/design/tc-kind-arguments.md@.
      --
      -- A class keeps them when its kind has a visible dependent binder, as
      -- the @k1@ and @k2@ of @class ToListT2 k1 k2 (ss :: [(k1, k2)])@.
      -- The application then gives each binder its argument (see
      -- 'bindVisibleDependentArgument'). A class predicate does not keep
      -- them: the binders are also its visible arguments.
      keeps =
        not (null kindArguments)
          && ( ( tciFlavor info `elem` [DataTyCon, NewtypeTyCon, DataFamilyTyCon, TypeFamilyTyCon]
                   && hasInvisibleKindVariable (tciKindScheme info)
               )
                 || (tciFlavor info == ClassTyCon && not (null (visibleDependentBinders (tciKindScheme info))))
             )
      tyCon = setTyConKeepsKindArguments keeps (tciTyCon info)
  pure (kindedTyCon tyCon kindArguments, instType instantiation)

-- | The kind scheme of a use of a type constructor. The kind of a closed
-- type family without a result kind signature has a result kind
-- meta-variable until the equations of its declaration group give the
-- result kind (see 'registerTypeFamilyDeclHeaderWith'). The equations
-- can give a kind that has the kind variables of the family, as @[LT k]@
-- for @MinJoinR (l :: [LT k]) r@. Thus, the result kind is zonked first,
-- so that the use replaces those kind variables.
--
-- When the result kind is still open, a use of the family at other kind
-- arguments must not take that meta-variable: the use would give the
-- family the result kind of the use, with the kind variables of the use.
-- Thus, the use gets a new result kind meta-variable, and
-- 'settleFamilyResultKindUses' relates the two kinds later. The second
-- result has the family meta-variable, the kind variables of the family,
-- and the new meta-variable.
familyKindSchemeForUse :: TyConInfo -> TcM (TypeScheme, Maybe (Unique, [TyVarId], TcType))
familyKindSchemeForUse info
  | tciFlavor info /= TypeFamilyTyCon = pure (tciKindScheme info, Nothing)
  | otherwise =
      case tciKindScheme info of
        Scheme inferred specified predicates body
          | not (null (inferred <> specified)),
            (parameters, TcMetaTv familyResult) <- splitArrows (tciArity info) body,
            length parameters == tciArity info -> do
              zonkedResult <- zonkKind (TcMetaTv familyResult)
              case zonkedResult of
                TcMetaTv openResult -> do
                  useResult <- freshKindMeta
                  pure
                    ( Scheme inferred specified predicates (foldr KFun useResult parameters),
                      Just (openResult, inferred <> specified, useResult)
                    )
                _ -> pure (Scheme inferred specified predicates (foldr KFun zonkedResult parameters), Nothing)
        scheme -> pure (scheme, Nothing)
  where
    splitArrows count kind =
      case kind of
        TcFunTy parameter rest
          | count > 0 ->
              let (parameters, result) = splitArrows (count - 1 :: Int) rest
               in (parameter : parameters, result)
        _ -> ([], kind)

-- | Relate the result kind of each recorded use of a closed type family to
-- the result kind of the family (see 'familyKindSchemeForUse'). Call it
-- after the equations of a declaration group, before the kinds of the group
-- are generalized.
--
-- A use whose kind arguments are the kind variables of the family is the
-- family at its own kind, as the left side of an equation of the family.
-- Its result kind is the result kind of the family. Another use waits
-- until a use or an equation gives the result kind of the family.
--
-- When no use makes progress, a use whose kind arguments are different type
-- variables can give the result kind: its variables stand for the variables
-- of the family. In @type family L a (x :: a) (y :: a) s where { L a x y 'T
-- = y; L a x y 'F = x }@, each equation has its own @a@. The first one has
-- the result kind @a@ of the equation, and the family has the result kind
-- @a@ of its head.
--
-- A use that is then still open takes the result kind of the family as it
-- is.
settleFamilyResultKindUses :: TcM ()
settleFamilyResultKindUses = do
  uses <- getsDeclarations tcsFamilyResultKindUses
  modifyDeclarations (\state -> state {tcsFamilyResultKindUses = []})
  remaining <- settle uses
  forM_ remaining $ \use -> unifyKinds (TcMetaTv (frkuFamilyResult use)) (frkuUseResult use)
  where
    settle uses = do
      results <- mapM settleUse uses
      let remaining = [use | (use, False) <- zip uses results]
      if length remaining < length uses
        then settle remaining
        else do
          (stuck, rest) <- breakM settleRenamedUse remaining
          case rest of
            _ : others -> settle (stuck <> others)
            [] -> pure remaining
    breakM check uses =
      case uses of
        [] -> pure ([], [])
        use : others -> do
          found <- check use
          if found
            then pure ([], uses)
            else do
              (before, rest) <- breakM check others
              pure (use : before, rest)
    settleRenamedUse use = do
      useResult <- zonkKind (frkuUseResult use)
      arguments <- mapM zonkKind (frkuArguments use)
      let variables = [tvUnique variable | TcTyVar variable <- arguments]
          renaming = Map.fromList (zip variables (map TcTyVar (frkuVariables use)))
      case useResult of
        TcMetaTv _ -> pure False
        _
          | length variables == length arguments,
            Map.size renaming == length arguments -> do
              unifyKinds (TcMetaTv (frkuFamilyResult use)) (applySubst renaming useResult)
              pure True
          | otherwise -> pure False
    settleUse use = do
      familyResult <- zonkKind (TcMetaTv (frkuFamilyResult use))
      arguments <- mapM zonkKind (frkuArguments use)
      let ownKind = and (zipWith isVariable (frkuVariables use) arguments)
          isVariable variable argument =
            case argument of
              TcTyVar found -> tvUnique found == tvUnique variable
              _ -> False
      case familyResult of
        TcMetaTv _
          | ownKind -> do
              unifyKinds familyResult (frkuUseResult use)
              pure True
          | otherwise -> pure False
        _ -> do
          let substitution = Map.fromList (zip (map tvUnique (frkuVariables use)) arguments)
          unifyKinds (applySubst substitution familyResult) (frkuUseResult use)
          pure True

-- | Whether an open kind meta of this kind becomes a kind variable. A
-- kind variable of kind 'Type' does, and so does a higher-kinded one, as
-- the @f :: Type -> Type -> Type@ of @data First :: (a -> Exp b) -> f a c
-- -> Exp (f b c)@ in an equation for @First f x@. A runtime
-- representation or a levity defaults instead.
quantifiableKind :: TcKinds -> TcType -> Bool
quantifiableKind kinds kind =
  case kind of
    TcFunTy argument result -> quantifiableKind kinds argument && quantifiableKind kinds result
    _ -> kind == typeKind kinds

instantiateTyConKind :: TyConInfo -> TcM TcType
instantiateTyConKind info = snd <$> kindedTyConUse info

unifyKinds :: TcType -> TcType -> TcM ()
unifyKinds = unifyKindsAt Nothing

-- | Unify two kinds and report a mismatch at the given span.
--
-- The given equalities rewrite the two kinds only where the kinds differ.
-- Thus a meta variable gets the kind as it is written. Under the given @j ~
-- k@, the kind argument of @P' \@k0 j a@ with @a :: k@ is @k@, not @j@. A
-- type application in System FC has no kind cast, thus @a@ must have the
-- kind that the argument gives.
unifyKindsAt :: Maybe SourceSpan -> TcType -> TcType -> TcM ()
-- Most pairs are 'Type' and 'Type'. They need no zonk and no lookup.
unifyKindsAt _ expected@(TcTyConApp left _ _) actual@(TcTyConApp right _ _)
  | left == right, KType <- expected, KType <- actual = pure ()
unifyKindsAt sp expected actual = do
  expected' <- zonkKind expected
  actual' <- zonkKind actual
  unifyZonkedKindsAt sp expected' actual'

-- | Unify two zonked kinds. See 'unifyKindsAt'.
unifyZonkedKindsAt :: Maybe SourceSpan -> TcType -> TcType -> TcM ()
unifyZonkedKindsAt sp expected' actual' =
  case (expected', actual') of
    -- Two open kinds become one variable, and the unique that survives
    -- decides which settling rule reaches it. A tracked kind meta is one
    -- a declaration allocated, and the declaration's defaulting pass
    -- settles it. An untracked one is a kind argument of a use site, as
    -- when an instance head instantiates the kind variables of a
    -- poly-kinded constructor, and only a walk over that use settles it.
    -- Keep the tracked meta as the representative: the declaration then
    -- settles the kind, and the use site follows through the solution.
    -- Otherwise a class parameter kind can point at a use-site meta that
    -- no pass defaults, and the open kind reaches System FC.
    --
    -- When tracking does not decide, keep the older meta. 'tcTypeKind' makes
    -- new metas for a constructor without kind arguments. If an older meta
    -- got such a new meta as its solution, a type would change each time
    -- that its kind is read. The solver takes a change for progress, and it
    -- would not stop.
    (TcMetaTv left, TcMetaTv right) -> do
      leftTracked <- isTrackedKindMeta left
      rightTracked <- isTrackedKindMeta right
      if (leftTracked && not rightTracked) || (leftTracked == rightTracked && left < right)
        then bindKindMetaAt sp right expected'
        else bindKindMetaAt sp left actual'
      leftKind <- readMetaTvKind left >>= zonkKind
      rightKind <- readMetaTvKind right >>= zonkKind
      unifyRepresentation leftKind rightKind
    (TcMetaTv unique, kind) -> bindToKind unique kind
    (kind, TcMetaTv unique) -> bindToKind unique kind
    (TcTyVar left, TcTyVar right)
      | left == right -> pure ()
    (TcTyLit left, TcTyLit right)
      | left == right -> pure ()
    (TcTyVar {}, _) -> refineOr (if isConcreteRuntimeRep actual' then pure () else differentForms)
    (_, TcTyVar {}) -> refineOr (if isConcreteRuntimeRep expected' then pure () else differentForms)
    -- The kind arguments unify when both sides have them. A bare
    -- constructor that no use site kinded agrees with every kinding.
    (TcTyConApp left leftKinds leftArguments, TcTyConApp right rightKinds rightArguments)
      | left == right,
        length leftArguments == length rightArguments -> do
          -- A type family is not injective: @NegK Nat@ and @NegK TInt@ can
          -- reduce to the same kind. Thus two applications of a family
          -- with different arguments reduce before their arguments unify.
          family <- if leftArguments == rightArguments then pure False else ($ left) <$> isTypeFamilyTyCon
          reducedExpected <- if family then reduceTypeFamilies expected' else pure expected'
          reducedActual <- if family then reduceTypeFamilies actual' else pure actual'
          if reducedExpected /= expected' || reducedActual /= actual'
            then unifyKindsAt sp reducedExpected reducedActual
            else do
              mapM_ (uncurry (unifyKindsAt sp)) (pairedKindArguments leftKinds rightKinds)
              zipWithM_ (unifyKindsAt sp) leftArguments rightArguments
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      unifyKindsAt sp leftArgument rightArgument >> unifyKindsAt sp leftResult rightResult
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      unifyKindsAt sp leftFunction rightFunction >> unifyKindsAt sp leftArgument rightArgument
    -- An application @f a@ unifies with a saturated constructor application
    -- @[] Type@: the head takes all arguments but the last one. A kind
    -- variable @f :: Type -> Type@ in @data Map :: (a -> Exp b) -> f a ->
    -- Exp (f b)@ gets the kind @f a@, and a use site gives @[Type]@.
    --
    -- The split is homogeneous, as in GHC: the two arguments must have the
    -- same kind. @f a ~ Type@ is @f a ~ TYPE LiftedRep@, and @a :: Type@
    -- cannot be @LiftedRep :: RuntimeRep@. Thus the kinds of the arguments
    -- unify first, and a mismatch there rejects the split.
    (TcAppTy function argument, TcTyConApp tyCon kindArguments arguments@(_ : _)) ->
      splitApplication function argument (TcTyConApp tyCon kindArguments (init arguments)) (last arguments)
    (TcTyConApp tyCon kindArguments arguments@(_ : _), TcAppTy function argument) ->
      splitApplication function argument (TcTyConApp tyCon kindArguments (init arguments)) (last arguments)
    (TcForAllTy leftVar leftBody, TcForAllTy rightVar rightBody)
      | leftVar == rightVar -> unifyKindsAt sp leftBody rightBody
      -- Two @forall@ kinds are equal up to the names of their variables. One
      -- new rigid variable takes the place of the two. It must not go into
      -- the solution of a meta variable of the kinds.
      | tvVisible leftVar /= tvVisible rightVar -> mismatch
      | otherwise -> do
          unifyKindsAt sp (tvKind leftVar) (tvKind rightVar)
          variable <- freshSkolemTvOfKind (tvName leftVar) (tvKind leftVar)
          let open binder = applySubst (Map.singleton (tvUnique binder) (TcTyVar variable))
          unifyKindsAt sp (open leftVar leftBody) (open rightVar rightBody)
          zonkedExpected <- zonkKind expected'
          zonkedActual <- zonkKind actual'
          when (any (typeMentionsTyVar variable) [zonkedExpected, zonkedActual]) mismatch
    (TcQualTy leftPredicates leftBody, TcQualTy rightPredicates rightBody)
      | leftPredicates == rightPredicates -> unifyKindsAt sp leftBody rightBody
    _ -> refineOr differentForms
  where
    -- Unify the kinds that the given equalities rewrite. If they rewrite
    -- nothing, do the other action.
    refineOr otherwiseAction = do
      refinedExpected <- refineGivenKind expected'
      refinedActual <- refineGivenKind actual'
      if refinedExpected /= expected' || refinedActual /= actual'
        then unifyZonkedKindsAt sp refinedExpected refinedActual
        else otherwiseAction
    -- The solution of a meta variable of the kind @TYPE r@ gives an open
    -- @r@. With @data Atom d (k :: TYPE r)@ and the constructor @App ::
    -- Atom d (k1 -> k2) -> Atom d k1 -> Atom d k2@, a use of @'App@ at @k2
    -- := Type@ has the kind argument @r := LiftedRep@. No visible argument
    -- gives it, and an equation that matches the kind arguments needs it.
    bindToKind unique kind = do
      kindInScopeOf unique kind >>= bindKindMetaAt sp unique
      metaKind <- readMetaTvKind unique >>= zonkKind
      case metaKind of
        KTYPE (TcMetaTv {}) -> tcTypeKind kind >>= zonkKind >>= unifyRepresentation metaKind
        -- The solution also gives the open parts of the kind. With @newtype
        -- Compose (f :: k -> Type) (g :: l -> k) a = Compose (f (g a))@, the
        -- head @C ('Compose (n :: f (g a)))@ has the kind argument @k@. Only
        -- the kind of @f@ gives it.
        --
        -- A function kind can also give the open parts of the kind of the
        -- solution. With @Q :: forall (f :: Type -> Type) a. f a -> Type@
        -- and @m :: forall f a (s :: f a). Q s -> Int@, only the binder of
        -- @Q@ gives the kind of the @f@ of @m@.
        _
          | typeMentionsMeta metaKind || isFunctionKind metaKind -> tcTypeKind kind >>= unifyKindsAt sp metaKind
          | otherwise -> pure ()
    isFunctionKind kind = case kind of
      KFun {} -> True
      _ -> False
    unifyRepresentation left right =
      case (left, right) of
        (KFun {}, KFun {}) -> unifyKindsAt sp left right
        (KTYPE open@TcMetaTv {}, KTYPE representation) -> unifyKindsAt sp open representation
        (KTYPE representation, KTYPE open@TcMetaTv {}) -> unifyKindsAt sp open representation
        _ -> pure ()
    -- A meta variable of an outer scope cannot have a variable of an inner
    -- scope in its solution. The given equalities can rewrite such a
    -- variable to one of the outer scope.
    kindInScopeOf unique kind = do
      TcLevel level <- readMetaTvLevel unique
      escapes <- or <$> mapM (fmap (> level) . readSkolemLevel) (kindVariables kind)
      if escapes then refineGivenKind kind else pure kind
    kindVariables kind = case kind of
      TcTyVar tyVar -> [tyVar]
      TcTyConApp _ kindArguments arguments -> concatMap kindVariables (kindArguments <> arguments)
      TcFunTy argument result -> kindVariables argument <> kindVariables result
      TcAppTy function argument -> kindVariables function <> kindVariables argument
      _ -> []
    -- A kind can have a type family application, as the @TYPE (Rep a)@ of
    -- @Raw :: forall (a :: Type) -> TYPE (Rep a)@. The equations of the
    -- family rewrite it before the kinds disagree.
    differentForms = do
      reducedExpected <- reduceTypeFamilies expected'
      reducedActual <- reduceTypeFamilies actual'
      if reducedExpected /= expected' || reducedActual /= actual'
        then unifyKindsAt sp reducedExpected reducedActual
        else mismatch
    mismatch = do
      refinedExpected <- zonkKind expected' >>= refineGivenKind
      refinedActual <- zonkKind actual' >>= refineGivenKind
      emitError sp (KindMismatch refinedExpected refinedActual)
    -- Unify @function argument@ with @tyConHead lastArgument@.
    splitApplication function argument tyConHead lastArgument = do
      argumentKind <- tcTypeKind argument >>= zonkKind
      lastKind <- tcTypeKind lastArgument >>= zonkKind
      if kindsCanAgree argumentKind lastKind
        then do
          unifyKindsAt sp argumentKind lastKind
          unifyKindsAt sp function tyConHead
          unifyKindsAt sp argument lastArgument
        else mismatch

-- | Whether two kinds can unify: no rigid part of one differs from the
-- same part of the other. A meta variable on either side can take any
-- kind. This is a check before a split, so that a split that cannot be
-- well kinded reports the kinds that the caller unified.
kindsCanAgree :: TcType -> TcType -> Bool
kindsCanAgree left right =
  case (left, right) of
    (TcMetaTv {}, _) -> True
    (_, TcMetaTv {}) -> True
    (TcTyCon leftTyCon leftArguments, TcTyCon rightTyCon rightArguments) ->
      leftTyCon == rightTyCon
        && length leftArguments == length rightArguments
        && and (zipWith kindsCanAgree leftArguments rightArguments)
    (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
      kindsCanAgree leftArgument rightArgument && kindsCanAgree leftResult rightResult
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      kindsCanAgree leftFunction rightFunction && kindsCanAgree leftArgument rightArgument
    (TcAppTy {}, TcTyCon _ (_ : _)) -> True
    (TcTyCon _ (_ : _), TcAppTy {}) -> True
    _ -> left == right

-- | Use scoped equality evidence when a pattern refines a kind variable.
-- With no equality in scope there is nothing to rewrite with, and the walk
-- would only rebuild the kind as it already is. Most scopes are like that
-- and every kind unification asks.
--
-- A heterogeneous equality also equates the kinds of its two sides. The
-- given @v ~~ v'@ with @v :: k -> TYPE rep@ and @v' :: Type -> Type@ gives
-- @k ~ Type@ and @rep ~ LiftedRep@, as in the instances of
-- @Control.Monad.Codensity@.
refineGivenKind :: TcType -> TcM TcType
refineGivenKind kind
  -- The rewrite replaces only a type variable. A kind without a variable
  -- in a position that the walk visits, such as @Type -> Type@, stays as
  -- it is. Thus the function does not prepare the equalities for it. The
  -- instances of @morpheus-graphql-server@ asked for millions of such
  -- kinds, and each preparation zonked each given again.
  | not (rewritable kind) = pure kind
  | otherwise = do
      predicates <- getGivenPredicates
      reduced <- concat <$> mapM reducedGiven predicates
      case [(left, right) | EqPred left right <- predicates <> reduced] of
        [] -> pure kind
        givenEqualities -> do
          equalities <- mapM zonkEquality givenEqualities
          isFamily <- isTypeFamilyTyCon
          kindEqualities <- concat <$> mapM givenKindEqualities (givenEqualities <> applicationEqualities isFamily equalities)
          pure (rewriteGivenKind (joinedEqualities isFamily (equalities <> kindEqualities)) kind)
  where
    -- A given whose head is a type family can reduce to an equality. With
    -- @Interpret ('Kon (~~) ':@: a ':@: b) tys = Interpret a tys ~~
    -- Interpret b tys@ of @kind-generics@, the given gives the equality of
    -- the kinds of @a@ and @b@.
    reducedGiven predicate =
      case predicate of
        IrredPred constraint -> do
          kinds <- getKinds
          constraint' <- reduceTypeFamilies =<< zonkKind constraint
          pure (fromMaybe [] (constraintTypeToPreds kinds constraint'))
        _ -> pure []
    -- The positions that 'rewriteGivenKind' visits.
    rewritable ty = case ty of
      TcTyVar {} -> True
      TcKindedTyCon {} -> False
      TcTyConApp _ kindArguments arguments -> any rewritable kindArguments || any rewritable arguments
      TcFunTy argument result -> rewritable argument || rewritable result
      TcAppTy function argument -> rewritable function || rewritable argument
      _ -> False
    zonkEquality (left, right) = (,) <$> zonkKind left <*> zonkKind right

-- | Add the equalities that two equalities of the same variable imply. The
-- givens @as ~ (b1 : bs1)@ and @as ~ (b2 : bs2)@ of two matches give @b1 ~
-- b2@ and @bs1 ~ bs2@. A new equality can join with another equality, thus
-- the step repeats. Each new equality has smaller sides, thus it stops.
joinedEqualities :: (TyCon -> Bool) -> [(TcType, TcType)] -> [(TcType, TcType)]
joinedEqualities isFamily equalities =
  equalities <> go [] definitions
  where
    definitions = concatMap definition equalities
    definition equality =
      case equality of
        (TcTyVar _, TcTyVar _) -> []
        (TcTyVar variable, ty) -> [(tvUnique variable, ty)]
        (ty, TcTyVar variable) -> [(tvUnique variable, ty)]
        _ -> []
    go _ [] = []
    go seen (new@(variable, ty) : rest) =
      let implied =
            [ equality
            | (other, otherTy) <- seen,
              other == variable,
              not (typeMentionsFamily isFamily ty),
              not (typeMentionsFamily isFamily otherTy),
              equality <- splitKindEquality otherTy ty,
              equality /= (otherTy, ty)
            ]
       in implied <> go (new : seen) (rest <> concatMap definition implied)

-- | Rewrite the type variables of a kind with given equalities, as
-- 'refineGivenKind' does with the equalities in scope.
rewriteGivenKind :: [(TcType, TcType)] -> TcType -> TcType
rewriteGivenKind equalities = rewrite (acyclicRewrites equalities) Set.empty
  where
    -- An equality replaces only a variable.
    rewrite rewrites visited ty =
      case ty of
        TcTyVar {}
          | ty `Set.notMember` visited,
            replacement : _ <- [replacement | (left, right) <- rewrites, Just replacement <- [replace ty left right]] ->
              rewrite rewrites (Set.insert ty visited) replacement
        TcKindedTyCon {} -> ty
        TcTyConApp constructor kindArguments arguments -> TcTyConApp constructor (map recur kindArguments) (map recur arguments)
        TcFunTy argument result -> TcFunTy (recur argument) (recur result)
        TcAppTy function argument -> TcAppTy (recur function) (recur argument)
        _ -> ty
      where
        recur = rewrite rewrites visited
    replace ty left@(TcTyVar a) right@(TcTyVar b)
      | tvUnique a > tvUnique b, sameType ty left = Just right
      | tvUnique b > tvUnique a, sameType ty right = Just left
    replace _ TcTyVar {} TcTyVar {} = Nothing
    replace ty left@TcTyVar {} right | sameType ty left, not (sameType left right) = Just right
    replace ty left right@TcTyVar {} | sameType ty right, not (sameType left right) = Just left
    replace _ _ _ = Nothing

-- | The given equalities that a rewrite can use. A given such as @k ~ [k]@,
-- or the pair @k ~ [j]@ and @j ~ [k]@, has no solution. A rewrite with it
-- makes a kind larger at each refinement, and the solver improves the
-- wanteds again after each refinement, so the solver would not stop. Thus,
-- an equality whose variable can reach itself through the rewrites is not
-- a rewrite. The orientation is the one that 'refineGivenKind' uses.
acyclicRewrites :: [(TcType, TcType)] -> [(TcType, TcType)]
acyclicRewrites equalities =
  [equality | (equality, source) <- zip equalities sources, maybe True (not . onCycle) source]
  where
    sources = map rewriteSource equalities
    rewriteSource (left, right)
      | sameType left right = Nothing
    rewriteSource (TcTyVar a, TcTyVar b)
      | tvUnique a > tvUnique b = Just (a, TcTyVar b)
      | otherwise = Just (b, TcTyVar a)
    rewriteSource (TcTyVar a, right) = Just (a, right)
    rewriteSource (left, TcTyVar b) = Just (b, left)
    rewriteSource _ = Nothing
    variables = IntSet.fromList [key variable | (variable, _) <- catMaybes sources]
    -- The rewritten variables that the target of each variable mentions. A
    -- variable with more than one rewrite uses the first one.
    --
    -- A walk of each target for each variable was the largest cost of
    -- @DataFrame.Internal.Interpreter.Closure@ in @dataframe-core@.
    successors = LazyIntMap.fromListWith (\_ first -> first) [(key variable, mentioned target) | (variable, target) <- catMaybes sources]
    mentioned target = IntSet.intersection variables (typesMentionedUniques [target])
    key variable = let Unique unique = tvUnique variable in unique
    onCycle (variable, target) = go IntSet.empty (mentioned target)
      where
        start = key variable
        go seen fresh
          | IntSet.member start fresh = True
          | IntSet.null fresh = False
          | otherwise =
              let seen' = IntSet.union seen fresh
                  next = IntSet.unions [LazyIntMap.findWithDefault IntSet.empty found successors | found <- IntSet.toList fresh]
               in go seen' (IntSet.difference next seen')

-- | The equalities of the parts of given equalities between applications.
-- The kinds of the parts can be different, thus the parts give kind
-- equalities. A match on @App :: Rep f -> Rep a -> Rep (f a)@ with @f :: k1
-- -> Type@ and @a :: k1@ gives @f a ~ (b -> c)@. The parts are @f ~ (->) b@
-- and @a ~ c@, and they give @k1 ~ Type@.
--
-- Two equalities of one variable give an equality of their other sides. A
-- second match on @f@ gives @g x ~ f@, and thus @g x ~ (->) b@.
applicationEqualities :: (TyCon -> Bool) -> [(TcType, TcType)] -> [(TcType, TcType)]
applicationEqualities isFamily equalities
  | any isApplicationEquality equalities = go Map.empty equalities
  | otherwise = []
  where
    isApplicationEquality (left, right) = isVariableApplication left || isVariableApplication right
    isVariableApplication ty =
      case ty of
        TcAppTy TcArrowTy _ -> False
        TcAppTy {} -> True
        _ -> False
    -- Each step takes one equality away or splits it into smaller types. A
    -- variable gets one side only, so a pair of sides is compared one time.
    go _ [] = []
    go sides ((left, right) : rest) =
      case (left, right) of
        _ | sameType left right -> go sides rest
        (TcTyVar variable, _) -> addSide sides variable right rest
        (_, TcTyVar variable) -> addSide sides variable left rest
        _ -> case splitPair left right of
          Just parts -> parts <> go sides (parts <> rest)
          Nothing -> go sides rest
    addSide sides variable side rest =
      case Map.lookup (tvUnique variable) sides of
        Nothing -> go (Map.insert (tvUnique variable) side sides) rest
        Just other
          | isTyVar side || isTyVar other -> go sides rest
          | otherwise -> go sides ((other, side) : rest)
    isTyVar ty =
      case ty of
        TcTyVar {} -> True
        _ -> False
    splitPair left right
      | isApplicationEquality (left, right) = do
          (leftFunction, leftArgument) <- splitLast left
          (rightFunction, rightArgument) <- splitLast right
          Just [(leftFunction, rightFunction), (leftArgument, rightArgument)]
      | otherwise = Nothing
    splitLast ty =
      case ty of
        TcAppTy function argument -> Just (function, argument)
        TcFunTy domain range -> Just (TcAppTy TcArrowTy domain, range)
        TcTyConApp tyCon kindArguments arguments@(_ : _)
          | not (isFamily tyCon) -> Just (TcTyConApp tyCon kindArguments (init arguments), last arguments)
        _ -> Nothing

-- | The kind equalities that a given equality implies, split into the
-- equalities of their parts. The kind of a variable is at hand. The kind
-- of another type comes from the pure 'typeKindInEnv'. 'tcTypeKind' would
-- unify kinds and so ask for the given equalities again.
--
-- The given @tup ~ (,)@ of a match on @HRefl@, with @tup :: k1 -> k2 ->
-- Type@, gives @k1 ~ Type@ and @k2 ~ Type@, as in the @Binary@ instances of
-- @Distribution.Simple.SetupHooks.Rule@ in Cabal.
--
-- The two sides of a heterogeneous given can also be applications whose
-- kinds are variables, as in @Interpret a tys ~~ Interpret b tys@.
givenKindEqualities :: (TcType, TcType) -> TcM [(TcType, TcType)]
givenKindEqualities (TcTyVar left, TcTyVar right) = do
  leftKind <- zonkKind (tvKind left)
  rightKind <- zonkKind (tvKind right)
  pure (splitKindEquality leftKind rightKind)
givenKindEqualities (TcTyVar left, right) = do
  leftKind <- zonkKind (tvKind left)
  rightKind <- pureTypeKind right
  pure (maybe [] (splitKindEquality leftKind) rightKind)
givenKindEqualities (left, TcTyVar right) = do
  leftKind <- pureTypeKind left
  rightKind <- zonkKind (tvKind right)
  pure (maybe [] (`splitKindEquality` rightKind) leftKind)
givenKindEqualities (left, right)
  | hasKindArguments left && hasKindArguments right = do
      leftKind <- pureTypeKind left
      rightKind <- pureTypeKind right
      pure (fromMaybe [] (splitKindEquality <$> leftKind <*> rightKind))
  where
    -- An application of a constructor without kind arguments has a kind
    -- that no given changes.
    hasKindArguments ty =
      case ty of
        TcTyConApp _ kindArguments _ -> not (null kindArguments)
        TcAppTy {} -> True
        _ -> False
givenKindEqualities _ = pure []

-- | The kind of a type without kind unification, if the type gives it.
pureTypeKind :: TcType -> TcM (Maybe TcType)
pureTypeKind ty = do
  kinds <- getKinds
  kindEnv <- getKindLookup
  zonked <- zonkKind ty
  case typeKindWith kinds kindEnv zonked of
    Right kind -> Just <$> zonkKind kind
    Left _ -> pure Nothing

splitKindEquality :: TcType -> TcType -> [(TcType, TcType)]
splitKindEquality left right
  | sameType left right = []
splitKindEquality (TcFunTy leftArgument leftResult) (TcFunTy rightArgument rightResult) =
  splitKindEquality leftArgument rightArgument <> splitKindEquality leftResult rightResult
splitKindEquality (TcTyCon left leftArguments) (TcTyCon right rightArguments)
  | left == right,
    length leftArguments == length rightArguments =
      concat (zipWith splitKindEquality leftArguments rightArguments)
splitKindEquality left right = [(left, right)]

-- | Rewrite the kind of every type variable in a type with the equality
-- evidence that is in scope, the way 'refineGivenKind' rewrites one kind.
--
-- A GADT match can refine a kind variable: matching @typeRepKind f@
-- against the @Fun@ pattern gives @k ~ (arg -> res)@, which is what makes
-- @f x@ well kinded for an @f :: k@ bound by an earlier match. The
-- refinement lives in the constraint solver, so a type recorded without it
-- carries the unrefined variable, and a later pass that recomputes kinds
-- with no evidence to hand -- the FC converter -- cannot apply @f@ to
-- anything. Applying the refinement before the type is recorded keeps
-- those passes working from a type whose kinds already agree.
--
-- The type is the solution of a meta variable of the given kind. Only a
-- solution whose kind does not fit that kind needs the refinement. A
-- solution that fits keeps the kinds of its variables. Otherwise a
-- variable occurrence gets a kind that its binder does not have: under
-- the given @k1 ~ k0@, the pattern signature variable @c@ in @(HRefl ::
-- a :~~: c)@ stands for a variable of kind @k1@, and must not change it
-- to @k0@.
refineGivenTyVarKinds :: TcType -> TcType -> TcM TcType
refineGivenTyVarKinds declaredKind ty = do
  predicates <- getGivenPredicates
  if null [() | EqPred _ _ <- predicates]
    then pure ty
    else do
      declared <- zonkKind declaredKind
      actual <- tcTypeKind ty >>= zonkKind
      if kindFits declared actual
        then pure ty
        else go ty
  where
    go t =
      case t of
        TcTyVar tyVar -> do
          kind <- refineGivenKind (tvKind tyVar)
          pure (TcTyVar (setTyVarKind kind tyVar))
        -- A kept kind argument is a kind, and it gets the same refinement
        -- as the kinds of the variables in the arguments.
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM refineGivenKind kindArguments <*> mapM go arguments
        TcFunTy argument result -> TcFunTy <$> go argument <*> go result
        TcAppTy function argument -> TcAppTy <$> go function <*> go argument
        _ -> pure t

-- | Rewrite the kept kind arguments of a type with the kind equalities of
-- the givens (see 'refineGivenKind'). The instance head @MonadTrans
-- Codensity@ has the kind argument @Type@. Under the given @m ~~ m'@ with
-- @m :: k -> Type@ and @m' :: Type -> Type@, the wanted @MonadTrans
-- (Codensity \@k)@ has the kind argument @k@, which the givens make
-- 'Type'. A kind equality has no evidence.
refineKeptKindArguments :: TcType -> TcM TcType
refineKeptKindArguments ty =
  case ty of
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM refineGivenKind kindArguments <*> mapM refineKeptKindArguments arguments
    TcFunTy argument result -> TcFunTy <$> refineKeptKindArguments argument <*> refineKeptKindArguments result
    TcAppTy function argument -> TcAppTy <$> refineKeptKindArguments function <*> refineKeptKindArguments argument
    _ -> pure ty

-- | Whether one kind can take the place of another without equality
-- evidence: the two have the same form, and a meta variable on either
-- side can take the part of the other side that is in its place.
kindFits :: TcType -> TcType -> Bool
kindFits expected actual =
  case (expected, actual) of
    (TcMetaTv {}, _) -> True
    (_, TcMetaTv {}) -> True
    (TcTyCon expectedTyCon expectedArguments, TcTyCon actualTyCon actualArguments) ->
      expectedTyCon == actualTyCon
        && length expectedArguments == length actualArguments
        && and (zipWith kindFits expectedArguments actualArguments)
    (TcFunTy expectedArgument expectedResult, TcFunTy actualArgument actualResult) ->
      kindFits expectedArgument actualArgument && kindFits expectedResult actualResult
    (TcAppTy expectedFunction expectedArgument, TcAppTy actualFunction actualArgument) ->
      kindFits expectedFunction actualFunction && kindFits expectedArgument actualArgument
    _ -> expected == actual

-- | Whether a kind is a runtime representation with no variables left in
-- it, so that a representation-polymorphic variable may take it.
--
-- The head has to be a promoted representation constructor, and every
-- argument has to be free of variables: a @TupleRep@ whose fields are
-- still unsolved fixes no layout, and neither does a @BoxedRep@ of an
-- unknown levity. The head is recognised by its namespace and its name,
-- as the representation matchers in "Aihc.Tc.Types" are.
isConcreteRuntimeRep :: TcType -> Bool
isConcreteRuntimeRep ty =
  case ty of
    TcTyCon tyCon arguments ->
      tyConNamespace tyCon == ResolutionNamespaceTerm
        && "Rep" `T.isSuffixOf` tyConName tyCon
        && all isGroundKind arguments
    _ -> False

-- | Whether a kind contains no type variable and no unsolved meta.
isGroundKind :: TcType -> Bool
isGroundKind ty =
  case ty of
    TcTyVar {} -> False
    TcMetaTv {} -> False
    TcArrowTy -> False
    -- A literal names one type and mentions nothing, so it is ground.
    TcTyLit {} -> True
    TcKindedTyCon _ kindArguments -> all isGroundKind kindArguments
    TcTyConApp _ kindArguments arguments -> all isGroundKind kindArguments && all isGroundKind arguments
    TcFunTy argument result -> isGroundKind argument && isGroundKind result
    TcForAllTy {} -> False
    TcQualTy _ body -> isGroundKind body
    TcAppTy function argument -> isGroundKind function && isGroundKind argument

-- | Solve a kind meta with a kind, with no source span to report at.
bindKindMeta :: Unique -> TcType -> TcM ()
bindKindMeta = bindKindMetaAt Nothing

bindKindMetaAt :: Maybe SourceSpan -> Unique -> TcType -> TcM ()
bindKindMetaAt sp u kind
  | kind == TcMetaTv u = pure ()
  | occursInKind u kind = do
      -- An occurrence only under a family application does not make the
      -- equality insoluble, as in GHC: in @SndSigma (_ ':&: b) = b@ of
      -- @singletons@, @a0 ~ FstSigma (_ ':&: b)@ with @b :: t @@ a0@
      -- reduces to @a0 ~ a0@ once the kinds are known. The meta variable
      -- stays open.
      outside <- occursOutsideFamilies
      when (outside u kind) (emitError sp (KindMismatch (KMeta u) kind))
  | otherwise = do
      -- A meta variable of a variable kind, as the @a0 :: k0@ that a bare
      -- @SWrappedSing \@k0 \@a0@ gets, has a kind that only its solution
      -- gives. The two kinds unify, as in GHC. Only a kind that is a
      -- variable or an open meta variable takes part. Other kind metas
      -- keep their present rules.
      metaKind <- readMetaTvKind u >>= zonkKind
      writeMetaTv u kind
      let variableKind = case metaKind of
            TcTyVar {} -> True
            TcMetaTv {} -> True
            _ -> False
      when variableKind $ do
        actualKind <- tcTypeKind kind >>= zonkKind
        unifyKindsAt sp metaKind actualKind

-- | Zonk a kind, giving back the kind itself when nothing in it changes.
--
-- A kind is walked over and over -- every meta-variable the checker
-- allocates carries one, and every unification zonks both sides -- and
-- almost every one of those walks finds a settled kind such as
-- @TYPE (BoxedRep Lifted)@. Asking first whether the kind holds anything
-- to rewrite is a pure walk that allocates nothing, and it keeps the
-- checker from filling the heap with equal copies of the kinds it has.
zonkKind :: TcType -> TcM TcType
zonkKind kind = do
  state <- getTcState
  kinds <- getKinds
  if kindNeedsZonkIn kinds state kind then rebuildZonkedKind kind else pure kind

-- | Zonk each kind of a list. The result shares the longest end of the
-- list that does not change.
zonkKinds :: [TcType] -> TcM [TcType]
zonkKinds list =
  case list of
    [] -> pure list
    kind : rest -> do
      kind' <- zonkKind kind
      rest' <- zonkKinds rest
      pure $! if sameObject kind kind' && sameObject rest rest' then list else kind' : rest'

-- | Whether 'rebuildZonkedKind' would change anything in a kind: a solved
-- meta-variable, a type synonym to expand, or an application that
-- 'mkAppTy' normalises. The two walk the same shapes.
kindNeedsZonkIn :: TcKinds -> TcState -> TcType -> Bool
kindNeedsZonkIn = kindIsUnsettledIn False

-- | 'kindNeedsZonkIn' for a list.
anyKindNeedsZonkIn :: TcKinds -> TcState -> [TcType] -> Bool
anyKindNeedsZonkIn = anyKindIsUnsettledIn False

-- | Whether a kind needs a zonk. With 'True' as the first argument, a kind
-- that mentions an open meta-variable is also unsettled. This one walk
-- gives the answer of 'kindMentionsMeta' and of 'kindNeedsZonkIn'.
--
-- The functions are at the top level, and they take the state as an
-- argument. Local functions would be new closures at each call.
kindIsUnsettledIn :: Bool -> TcKinds -> TcState -> TcType -> Bool
kindIsUnsettledIn open kinds state kind =
  -- Most kinds are the object of 'Type' that the checker has.
  not (sameObject kind (typeKind kinds)) && kindPartIsUnsettledIn open kinds state kind

-- | 'kindIsUnsettledIn' for a kind that is not the object of 'Type'.
kindPartIsUnsettledIn :: Bool -> TcKinds -> TcState -> TcType -> Bool
kindPartIsUnsettledIn open kinds state kind =
  case kind of
    TcArrowTy -> False
    TcTyLit {} -> False
    TcMetaTv (Unique key) -> open || IntMap.member key (tcsMetaSolutions state)
    TcTyVar tyVar -> kindIsUnsettledIn open kinds state (tvKind tyVar)
    -- A different object of 'Type' needs no lookup of its constructor.
    KType -> False
    TcTyConApp tyCon kindArguments arguments
      | not (tyConIsGenerative tyCon || isPlainKindTyCon kinds tyCon),
        Just synonym <- kindSynonymIn state tyCon,
        Just {} <- tsiBody synonym,
        length arguments >= length (tsiParams synonym) ->
          True
      | otherwise -> anyKindIsUnsettledIn open kinds state kindArguments || anyKindIsUnsettledIn open kinds state arguments
    TcKindedTyCon _ kindArguments -> anyKindIsUnsettledIn open kinds state kindArguments
    TcFunTy argument result -> kindIsUnsettledIn open kinds state argument || kindIsUnsettledIn open kinds state result
    TcForAllTy tyVar body -> kindIsUnsettledIn open kinds state (tvKind tyVar) || kindIsUnsettledIn open kinds state body
    TcQualTy predicates body -> any (kindPredIsUnsettledIn open kinds state) predicates || kindIsUnsettledIn open kinds state body
    -- The first two shapes are those that 'mkAppTy' rewrites.
    TcAppTy TcTyCon {} _ -> True
    TcAppTy (TcAppTy TcArrowTy _) _ -> True
    TcAppTy function argument -> kindIsUnsettledIn open kinds state function || kindIsUnsettledIn open kinds state argument

-- | Whether one kind of a list is unsettled. See 'kindIsUnsettledIn'.
anyKindIsUnsettledIn :: Bool -> TcKinds -> TcState -> [TcType] -> Bool
anyKindIsUnsettledIn open kinds state list =
  case list of
    [] -> False
    kind : rest -> kindIsUnsettledIn open kinds state kind || anyKindIsUnsettledIn open kinds state rest

kindPredIsUnsettledIn :: Bool -> TcKinds -> TcState -> Pred -> Bool
kindPredIsUnsettledIn open kinds state predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> anyKindIsUnsettledIn open kinds state classKindArguments || anyKindIsUnsettledIn open kinds state arguments
    EqPred left right -> kindIsUnsettledIn open kinds state left || kindIsUnsettledIn open kinds state right
    IParamPred _ payload -> kindIsUnsettledIn open kinds state payload
    IrredPred constraint -> kindIsUnsettledIn open kinds state constraint
    QuantifiedPred variables antecedents consequent ->
      any (kindIsUnsettledIn open kinds state . tvKind) variables || any (kindPredIsUnsettledIn open kinds state) antecedents || kindPredIsUnsettledIn open kinds state consequent

-- | The kind variables of a synonym at one use, from the kinds of its
-- arguments. The body keeps the kind arguments of its poly-kinded
-- constructors, as the @k1@ and @k2@ of @Apply \@k1 \@k2 a b@ in @type a
-- \@\@ b = Apply a b@ with @(\@\@) :: (k1 ~> k2) -> k1 -> k2@. An expansion
-- must replace them, as it replaces the parameters. A kind variable that
-- no argument kind gives stays.
synonymKindSubstitution :: Maybe TypeScheme -> [TyVarId] -> [TcType] -> TcM (Map Unique TcType)
synonymKindSubstitution maybeScheme params arguments =
  case maybeScheme of
    Just (ForAll variables@(_ : _) _ _) -> do
      -- A synonym in a kind, as the @~>@ of @k1 ~> k2@, is expanded on
      -- both sides, so that the two kinds have one form.
      argumentKinds <- mapM (tcTypeKind >=> zonkKind >=> expandTcTypeSynonyms Set.empty) arguments
      paramKinds <- mapM (expandTcTypeSynonyms Set.empty . tvKind) params
      let kindVariables = Set.fromList (map tvUnique variables)
          add substitution (paramKind, argumentKind) =
            case matchTypes [paramKind] [argumentKind] of
              Just found ->
                let found' = Map.filterWithKey (\unique _ -> unique `Set.member` kindVariables) found
                 in if and (Map.intersectionWith (==) found' substitution) then found' <> substitution else substitution
              Nothing -> substitution
      pure (foldl add Map.empty (zip paramKinds argumentKinds))
    _ -> pure Map.empty

-- | Zonk a kind that needs a zonk, see 'kindNeedsZonkIn'. A part that
-- does not change stays the same object, but an application and a qualified
-- kind are always new objects.
rebuildZonkedKind :: TcType -> TcM TcType
rebuildZonkedKind kind =
  case kind of
    TcArrowTy -> pure kind
    TcTyLit {} -> pure kind
    TcMetaTv unique -> do
      solution <- readMetaTv unique
      case solution of
        Nothing -> pure kind
        Just solved -> do
          state <- getTcState
          -- Keep a settled solution and avoid another store write.
          kinds <- getKinds
          if kindNeedsZonkIn kinds state solved
            then do
              zonked <- rebuildZonkedKind solved
              writeMetaTv unique zonked
              pure zonked
            else pure solved
    TcTyVar tyVar -> do
      tyVar' <- zonkVariable tyVar
      pure $! if sameObject tyVar tyVar' then kind else TcTyVar tyVar'
    TcTyConApp tyCon kindArguments arguments -> do
      maybeSynonym <- lookupKindSynonym tyCon
      case maybeSynonym of
        Just synonym
          | Just {} <- tsiBody synonym,
            length arguments >= length (tsiParams synonym) ->
              rebuildZonkedKind =<< expandTcTypeSynonyms Set.empty kind
        _ -> do
          kindArguments' <- rebuildZonkedKinds kindArguments
          arguments' <- rebuildZonkedKinds arguments
          pure $! if sameObject kindArguments kindArguments' && sameObject arguments arguments' then kind else TcTyConApp tyCon kindArguments' arguments'
    TcFunTy argument result -> do
      argument' <- rebuildZonkedKind argument
      result' <- rebuildZonkedKind result
      pure $! if sameObject argument argument' && sameObject result result' then kind else TcFunTy argument' result'
    TcForAllTy tyVar body -> do
      tyVar' <- zonkVariable tyVar
      body' <- rebuildZonkedKind body
      pure $! if sameObject tyVar tyVar' && sameObject body body' then kind else TcForAllTy tyVar' body'
    TcQualTy predicates body -> TcQualTy <$> mapM zonkKindPred predicates <*> rebuildZonkedKind body
    -- A solved meta-variable can make the function a type constructor:
    -- @f b@ with @f := []@ becomes @[b]@. 'mkAppTy' gives the same form as
    -- a kind that has the constructor from the start.
    TcAppTy function argument -> do
      function' <- rebuildZonkedKind function
      argument' <- rebuildZonkedKind argument
      pure $! mkAppTy function' argument'
  where
    zonkKindPred predicate =
      case predicate of
        ClassPredApp className classKindArguments arguments -> ClassPredApp className <$> rebuildZonkedKinds classKindArguments <*> rebuildZonkedKinds arguments
        EqPred left right -> EqPred <$> rebuildZonkedKind left <*> rebuildZonkedKind right
        IParamPred name payload -> IParamPred name <$> rebuildZonkedKind payload
        IrredPred constraint -> IrredPred <$> rebuildZonkedKind constraint
        QuantifiedPred variables antecedents consequent ->
          QuantifiedPred
            <$> mapM zonkVariable variables
            <*> mapM zonkKindPred antecedents
            <*> zonkKindPred consequent
    zonkVariable variable = do
      kind' <- rebuildZonkedKind (tvKind variable)
      pure $! if sameObject kind' (tvKind variable) then variable else setTyVarKind kind' variable

-- | Zonk each kind of a list. See 'zonkKinds'.
rebuildZonkedKinds :: [TcType] -> TcM [TcType]
rebuildZonkedKinds list =
  case list of
    [] -> pure list
    kind : rest -> do
      kind' <- rebuildZonkedKind kind
      rest' <- rebuildZonkedKinds rest
      pure $! if sameObject kind kind' && sameObject rest rest' then list else kind' : rest'

-- | The synonym declaration of a type constructor in a kind, if it has one.
--
-- A promoted data constructor is never a synonym. The common kind
-- constructors @BoxedRep@ and @Lifted@ thus need no environment lookup.
lookupKindSynonym :: TyCon -> TcM (Maybe TypeSynonymInfo)
lookupKindSynonym tyCon = do
  state <- getTcState
  pure (kindSynonymIn state tyCon)

kindSynonymIn :: TcState -> TyCon -> Maybe TypeSynonymInfo
kindSynonymIn state tyCon
  | tyConNamespace tyCon == ResolutionNamespaceTerm = Nothing
  | otherwise = stateTypeSynonym tyCon state

defaultKindMetas :: TcType -> TcM TcType
defaultKindMetas = settleKindMetas Nothing

-- | Like 'defaultKindMetas', but a kind variable proper is left open and
-- reported to the callback instead of defaulting to 'Type'. Everything
-- else still settles, a representation meta-variable included: 'Type' is
-- the only kind a variable may still be open in.
deferKindMetas :: (Unique -> TcM ()) -> TcType -> TcM TcType
deferKindMetas = settleKindMetas . Just

-- A kind with no meta-variable in it has nothing to settle, and walking it
-- would only rebuild it as it already is.
settleKindMetas :: Maybe (Unique -> TcM ()) -> TcType -> TcM TcType
settleKindMetas _ kind
  | not (kindMentionsMeta kind) = pure kind
settleKindMetas defer kind =
  case kind of
    TcArrowTy -> pure kind
    TcTyLit {} -> pure kind
    TcMetaTv unique -> do
      solution <- readMetaTv unique
      case solution of
        Just solved -> do
          -- A partially solved kind such as @k1 -> k2@ keeps its shape; only
          -- the metas that remain inside it default.
          defaulted <- recur =<< zonkKind solved
          writeMetaTv unique defaulted
          pure defaulted
        Nothing -> do
          tracked <- isTrackedKindMeta unique
          kinds <- getKinds
          metaKind <- readMetaTvKind unique >>= zonkKind
          case (tracked, defer) of
            -- A kind argument can be a representation or a levity. In @F
            -- ('Var i) = 'Var i@ with @data V (k :: TYPE r)@, the kind of
            -- @i@ is @V \@r k@. It settles as in @TYPE r@ below.
            _
              | KRuntimeRep <- metaKind -> settleMeta unique (liftedRep kinds)
              | KLevity <- metaKind -> settleMeta unique (TcTyCon (kindsDataCon kinds "Lifted" 0) [])
            (False, _) -> pure kind
            -- A meta of a higher kind, as the @f :: Type -> Type@ of a bare
            -- poly-kinded constructor, cannot be 'Type'. It settles to
            -- @Any@ at its own kind, as in GHC.
            (True, _)
              | metaKind /= typeKind kinds -> do
                  settledKind <- recur metaKind
                  undetermined <- undeterminedTypeOfKind settledKind
                  writeMetaTv unique undetermined >> pure undetermined
            (True, Just onDefer) -> onDefer unique >> pure kind
            (True, Nothing) ->
              writeMetaTv unique (typeKind kinds) >> pure (typeKind kinds)
    TcTyVar tyVar -> do
      kind' <- recur (tvKind tyVar)
      pure (TcTyVar (setTyVarKind kind' tyVar))
    KTYPE (TcMetaTv representation) -> do
      -- An open representation defaults to lifted, not to 'Type'. The meta
      -- may come from instantiating a representation-polymorphic kind, so
      -- this does not depend on kind-meta tracking.
      solution <- readMetaTv representation
      case solution of
        Just {} -> recur =<< zonkKind kind
        Nothing -> do
          kinds <- getKinds
          writeMetaTv representation (liftedRep kinds) >> pure (typeKind kinds)
    BoxedRep (TcMetaTv levity) -> do
      -- An open boxed levity defaults to Lifted at a kind boundary.
      solution <- readMetaTv levity
      case solution of
        Just {} -> recur =<< zonkKind kind
        Nothing -> do
          kinds <- getKinds
          writeMetaTv levity (TcTyCon (kindsDataCon kinds "Lifted" 0) [])
          pure (liftedRep kinds)
    TcKindedTyCon tyCon kindArguments -> TcKindedTyCon tyCon <$> mapM recur kindArguments
    TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon <$> mapM recur kindArguments <*> mapM recur arguments
    TcFunTy argument result -> TcFunTy <$> recur argument <*> recur result
    TcForAllTy tyVar body -> do
      kind' <- recur (tvKind tyVar)
      TcForAllTy (setTyVarKind kind' tyVar) <$> recur body
    TcQualTy predicates body -> TcQualTy <$> mapM defaultKindPred predicates <*> recur body
    TcAppTy function argument -> TcAppTy <$> recur function <*> recur argument
  where
    settleMeta unique value = writeMetaTv unique value >> pure value
    recur = settleKindMetas defer
    defaultKindPred = traversePredParts defaultVariable recur recur
    defaultVariable variable = setTyVarKind <$> recur (tvKind variable) <*> pure variable

-- | Whether a kind mentions a meta-variable anywhere, the kind of a type
-- variable it binds or occurs in included.
kindMentionsMeta :: TcType -> Bool
kindMentionsMeta kind =
  case kind of
    TcMetaTv {} -> True
    TcArrowTy -> False
    TcTyLit {} -> False
    TcTyVar tyVar -> kindMentionsMeta (tvKind tyVar)
    TcKindedTyCon _ kindArguments -> any kindMentionsMeta kindArguments
    TcTyConApp _ kindArguments arguments -> any kindMentionsMeta kindArguments || any kindMentionsMeta arguments
    TcFunTy argument result -> kindMentionsMeta argument || kindMentionsMeta result
    TcForAllTy tyVar body -> kindMentionsMeta (tvKind tyVar) || kindMentionsMeta body
    TcQualTy predicates body -> any predicateKindsMentionMeta predicates || kindMentionsMeta body
    TcAppTy function argument -> kindMentionsMeta function || kindMentionsMeta argument

-- | 'kindMentionsMeta' for a predicate. Unlike 'predicateMentionsMeta', it
-- also looks at the kind of each type variable.
predicateKindsMentionMeta :: Pred -> Bool
predicateKindsMentionMeta predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> any kindMentionsMeta classKindArguments || any kindMentionsMeta arguments
    EqPred left right -> kindMentionsMeta left || kindMentionsMeta right
    IParamPred _ payload -> kindMentionsMeta payload
    IrredPred constraint -> kindMentionsMeta constraint
    QuantifiedPred variables antecedents consequent ->
      any (kindMentionsMeta . tvKind) variables
        || any predicateKindsMentionMeta antecedents
        || predicateKindsMentionMeta consequent

freshKindMeta :: TcM TcType
freshKindMeta = do
  unique <- freshUnique
  trackKindMeta unique
  recordMetaLevel unique
  pure (TcMetaTv unique)

occursInKind :: Unique -> TcType -> Bool
occursInKind needle kind =
  case kind of
    TcArrowTy -> False
    TcTyLit {} -> False
    TcMetaTv unique -> unique == needle
    TcTyVar tyVar -> occursInKind needle (tvKind tyVar)
    TcKindedTyCon _ kindArguments -> any (occursInKind needle) kindArguments
    TcTyConApp _ kindArguments arguments -> any (occursInKind needle) kindArguments || any (occursInKind needle) arguments
    TcFunTy argument result -> occursInKind needle argument || occursInKind needle result
    TcForAllTy tyVar body -> occursInKind needle (tvKind tyVar) || occursInKind needle body
    TcQualTy predicates body -> any occursInPred predicates || occursInKind needle body
    TcAppTy function argument -> occursInKind needle function || occursInKind needle argument
  where
    occursInPred predicate =
      case predicate of
        ClassPredApp _ classKindArguments arguments -> any (occursInKind needle) (classKindArguments <> arguments)
        EqPred left right -> occursInKind needle left || occursInKind needle right
        IParamPred _ payload -> occursInKind needle payload
        IrredPred constraint -> occursInKind needle constraint
        QuantifiedPred variables antecedents consequent ->
          any (occursInKind needle . tvKind) variables
            || any occursInPred antecedents
            || occursInPred consequent

tcTypeKind :: TcType -> TcM TcType
tcTypeKind ty =
  case ty of
    -- @(->)@ takes two ordinary types and gives one.
    TcArrowTy -> do
      kinds <- getKinds
      pure (KFun (typeKind kinds) (KFun (typeKind kinds) (typeKind kinds)))
    TcTyVar tyVar -> zonkKind (tvKind tyVar)
    TcTyLit literal -> do
      kinds <- getKinds
      pure (tyLitKind kinds literal)
    TcMetaTv unique -> readMetaTvKind unique >>= zonkKind
    TcKindedTyCon tyCon kindArguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      case maybeInfo of
        Just info -> do
          let ForAll variables _ body = tciKindScheme info
          zonkKind (applySubst (Map.fromList (zip (map tvUnique variables) kindArguments)) body)
        Nothing -> tcTypeKind (TcTyCon tyCon [])
    -- The kind arguments give the kind of the constructor.
    TcTyConApp tyCon kindArguments@(_ : _) arguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      case maybeInfo of
        Just info
          | scheme@(ForAll variables _ body) <- tciKindScheme info,
            length variables == length kindArguments -> do
              -- A visible dependent binder takes the argument itself, as
              -- for a bare constructor below.
              forM_ (visibleDependentBinders scheme) $ \(position, binder) ->
                case (lookup binder (zip variables kindArguments), drop position arguments) of
                  (Just kindArgument, argument : _) -> unifyKinds kindArgument argument
                  _ -> pure ()
              initialKind <- zonkKind (applySubst (Map.fromList (zip (map tvUnique variables) kindArguments)) body)
              foldM applyArgument initialKind arguments
        _ -> tcTypeKind (TcTyCon tyCon arguments)
    TcTyCon tyCon arguments -> do
      maybeInfo <- lookupTyConByIdentity tyCon
      initialKind <-
        case maybeInfo of
          Just info
            -- A visible dependent binder takes the argument itself.
            | scheme@(ForAll binders _ _) <- tciKindScheme info,
              dependent@(_ : _) <- visibleDependentBinders scheme -> do
                (kinded, kind) <- kindedTyConUse info
                let kindArguments = case kinded of
                      TcKindedTyCon _ found -> found
                      _ -> []
                forM_ dependent $ \(position, binder) ->
                  case (lookup binder (zip binders kindArguments), drop position arguments) of
                    (Just kindArgument, argument : _) -> unifyKinds kindArgument argument
                    _ -> pure ()
                pure kind
          Just info -> instantiateTyConKind info
          Nothing -> do
            emitError Nothing (OtherError ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon)))
            kinds <- getKinds
            pure (foldr KFun (typeKind kinds) (replicate (tyConArity tyCon) (typeKind kinds)))
      foldM applyArgument initialKind arguments
    TcFunTy {} -> typeKind <$> getKinds
    TcForAllTy binder body -> do
      bodyKind <- tcTypeKind body
      pure (typeAbstractionKind binder body bodyKind)
    -- A qualified type is a function from its dictionaries, so its kind
    -- is @Type@ also when the body is not lifted. When the body is a
    -- constraint, the type is a quantified constraint with a context, as
    -- @forall x. (x ~ ()) => C (p x)@, and its kind is @Constraint@.
    TcQualTy _ body -> do
      kinds <- getKinds
      bodyKind <- tcTypeKind body >>= zonkKind
      pure (if bodyKind == constraintKind kinds then bodyKind else typeKind kinds)
    TcAppTy function argument -> tcTypeKind function >>= (`applyArgument` argument)
  where
    -- A given equality rewrites the kind only when the kind is not a
    -- function kind. Otherwise the result kind would lose its written
    -- form: under the given @k ~ j@, the kind @LoT (k -> Type)@ of an
    -- argument would become @LoT (j -> Type)@.
    applyArgument functionKind argument = do
      zonkedKind <- zonkKind functionKind
      functionKind' <- case zonkedKind of
        TcFunTy {} -> pure zonkedKind
        _ -> refineGivenKind zonkedKind
      case functionKind' of
        -- An argument without a meta variable has a kind without one. If
        -- the parameter kind also has no meta variable, the unification of
        -- the two kinds can solve nothing. The result kind does not depend
        -- on the argument, so the kind of the argument is not necessary.
        -- Without this case, each bind of a meta variable to a large type
        -- calculates the kind of each node of the type again.
        TcFunTy argumentKind resultKind
          | not (kindMentionsMeta argumentKind),
            not (kindMentionsMeta argument) ->
              pure resultKind
        TcFunTy argumentKind resultKind -> do
          actualKind <- tcTypeKind argument
          unifyKinds argumentKind actualKind
          zonkKind resultKind
        -- The argument of a @forall@ kind is a kind argument.
        TcForAllTy binder resultKind -> do
          argumentKind <- tcTypeKind argument
          unifyKinds (tvKind binder) argumentKind
          zonkKind (applySubst (Map.singleton (tvUnique binder) argument) resultKind)
        TcMetaTv {} -> do
          argumentKind <- tcTypeKind argument
          resultKind <- freshKindMeta
          unifyKinds functionKind' (TcFunTy argumentKind resultKind)
          zonkKind resultKind
        _ -> do
          kinds <- getKinds
          emitError Nothing (KindMismatch (TcFunTy (typeKind kinds) (typeKind kinds)) functionKind')
          pure (typeKind kinds)

listType :: TcType -> TcM TcType
listType ty = do
  kinds <- getKinds
  tyCon <- wiredTyCon tcWiringListTyCon (KFun (typeKind kinds) (typeKind kinds))
  pure (TcTyCon tyCon [ty])

listTypeKind :: TcType -> TcType
listTypeKind kind = KFun kind kind

runtimeRepOrLifted :: TcKinds -> TcType -> TcType
runtimeRepOrLifted kinds kind =
  case runtimeRepFromKind kind of
    Right runtimeRep -> runtimeRep
    Left _ -> liftedRep kinds
