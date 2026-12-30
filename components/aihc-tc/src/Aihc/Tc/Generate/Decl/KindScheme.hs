{-# LANGUAGE OverloadedStrings #-}

-- | The kind variables of declarations: the generalization of kind schemes
-- and the default kinds at the end of a component.
module Aihc.Tc.Generate.Decl.KindScheme
  ( generalizeTyVarKinds,
    generalizeSchemeKinds,
    GlobalStateKeys (..),
    defaultDeferredKindMetas,
    recordGlobalTermKindArguments,
    withKindArguments,
    headerKindScheme,
    splitKindArrows,
    memberTyVar,
    defaultGlobalKindMetas,
  )
where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Env (AssociatedTypeInfo (..), ClassInfo (..), DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), InstanceEnv, InstanceInfo (..), PatSynInfo (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), TypeSynonymInfo (..), addInstanceEnv, instanceEnvSince)
import Aihc.Tc.Finalize (recordSchemeKindArguments)
import Aihc.Tc.Generalize (collectMetaVars, predMetaVars, reachableMetaVars)
import Aihc.Tc.Generate.Decl.Common (closeKindVariables, freeKindVariables, hasExplicitKindArguments, orderTyVarsByKind, typeKindArguments, zonkPred)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeKindMetas, generalizeMetasOfKinds)
import Aihc.Tc.Kind (defaultKindMetas, settleFamilyResultKindUses, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Types
import Aihc.Tc.Zonk (defaultPartialSchemeKinds, defaultPredKinds, defaultTyConKindScheme, defaultTyVarKinds, defaultTypeKinds, defaultTypeSchemeKinds, zonkType)
import Control.Monad (guard, unless, when)
import Data.IntSet qualified as IntSet
import Data.List (nub, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

-- | Skolemize the kind meta-variables these type variables still leave
-- open, so the binder they belong to quantifies over them instead of
-- defaulting them to 'Type'. A meta whose own kind is not 'Type' is
-- representation-polymorphic and defaults as before.
generalizeTyVarKinds :: [TyVarId] -> TcM ()
generalizeTyVarKinds = generalizeKindMetas DeclarationKindMetas

-- | The kind arguments of the kinded type constructors in a type. A bare
-- poly-kinded constructor, as the class @Top@ in @Proxy Top@, keeps its
-- kind there, and no type variable of the signature mentions it.
kindedTyConKinds :: TcType -> [TcType]
kindedTyConKinds ty =
  case ty of
    TcKindedTyCon _ kindArguments -> kindArguments
    TcTyConApp _ kindArguments arguments -> kindArguments <> concatMap kindedTyConKinds arguments
    -- A kind meta that the kind of an inner binder mentions belongs to
    -- that binder. In @(forall g ys. NP g ys) -> NP f xs@, the kind
    -- argument of the inner @NP@ is the kind of @g@, not a kind of the
    -- signature.
    TcForAllTy variable body ->
      let inner = collectMetaVars (tvKind variable)
       in filter (not . any (`elem` inner) . collectMetaVars) (kindedTyConKinds body)
    _ -> foldMapTypeParts predKindedTyConKinds kindedTyConKinds ty

predKindedTyConKinds :: Pred -> [TcType]
predKindedTyConKinds predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> classKindArguments <> concatMap kindedTyConKinds arguments
    QuantifiedPred variables antecedents consequent ->
      let inner = concatMap (collectMetaVars . tvKind) variables
       in filter (not . any (`elem` inner) . collectMetaVars) (concatMap predKindedTyConKinds (consequent : antecedents))
    _ -> foldMapPredParts (const mempty) kindedTyConKinds predicate

-- | Quantify the open kind variables of the scheme of a signature. The flag
-- says whether the signature has a wildcard.
generalizeSchemeKinds :: Bool -> TypeScheme -> TcM TypeScheme
generalizeSchemeKinds partial scheme@(Scheme inferred specified predicates body) = do
  -- A top-level signature is complete after its check, as an instance
  -- head is.
  generalizeKindMetas AllKindMetas (inferred <> specified)
  -- The kind of a bare constructor in the signature is also a kind of
  -- the signature: @topP :: Proxy Top@ is @forall {k}. Proxy (Top \@k)@,
  -- as in GHC.
  openBody <- zonkType body
  openPredicates <- mapM zonkPred predicates
  constructorKinds <- mapM zonkKind (kindedTyConKinds openBody <> concatMap predKindedTyConKinds openPredicates)
  -- The kind of a wildcard is not a kind of the signature. In @AbsSyn _
  -- _@, the binding gives the kind arguments of @AbsSyn@. Each open type
  -- meta-variable of a signature is a wildcard.
  wildcardKinds <-
    if partial
      then reachableMetaVars (collectMetaVars openBody <> concatMap predMetaVars openPredicates)
      else pure []
  constructorKindVariables <- generalizeMetasOfKinds wildcardKinds AllKindMetas constructorKinds
  -- A wildcard kind also stays open in the final step.
  NestedScheme _ inferred' specified' predicates' body' <-
    if partial
      then defaultPartialSchemeKinds scheme
      else do
        inferred' <- mapM defaultTyVarKinds inferred
        specified' <- mapM defaultTyVarKinds specified
        body' <- zonkType body
        predicates' <- mapM defaultPredKinds predicates
        pure (Scheme inferred' specified' predicates' body')
  pure (keepPredDepths scheme (withInventedKindVariables (Scheme (constructorKindVariables <> inferred') specified' predicates' body')))

-- | The global tables as one pass left them, so that a later pass can tell
-- the entries it added from the ones that were already there.
--
-- The tables themselves are kept rather than their key sets: a persistent
-- map costs nothing to hold on to, where taking its keys walked every
-- entry the imported interfaces brought in, once per module and per table.
data GlobalStateKeys = GlobalStateKeys
  { globalTerms :: !(Map Entity TcBinder),
    globalTyCons :: !(Map GlobalName TyConInfo),
    globalDataTypes :: !(Map GlobalName DataTypeInfo),
    globalClasses :: !(Map GlobalName ClassInfo),
    globalInstances :: !InstanceEnv,
    globalDataFamilyInstances :: !(Map TcAxiomKey DataFamilyInstanceInfo),
    globalTypeFamilyInstances :: !(Map TcAxiomKey TypeFamilyInstanceInfo),
    globalPatSyns :: !(Map Entity PatSynInfo)
  }

-- | Settle the kinds that a local generalization left open. The bodies
-- that use those bindings have been checked by now, so every kind that a
-- use fixes is already solved; whatever is left is 'Type' as it would
-- have been at the point of generalization.
defaultDeferredKindMetas :: TcM ()
defaultDeferredKindMetas = do
  deferred <- takeDeferredKindMetas
  mapM_ (defaultKindMetas . TcMetaTv) deferred

-- | Record the kind arguments in the schemes of the terms that this
-- component added. The interface gives these schemes to other modules.
recordGlobalTermKindArguments :: GlobalStateKeys -> TcM ()
recordGlobalTermKindArguments initialKeys = do
  current <- getsDeclarations tcsGlobalTerms
  let previous = globalTerms initialKeys
  unless (Map.size current == Map.size previous) $ do
    recorded <- traverse recordBinder (addedEntries current previous)
    modifyDeclarations (\state -> state {tcsGlobalTerms = Map.union recorded (tcsGlobalTerms state)})
  where
    recordBinder binder =
      case binder of
        TcIdBinder scheme closedness -> (`TcIdBinder` closedness) <$> recordSchemeKindArguments scheme
        TcMonoIdBinder {} -> pure binder

-- | Give an application of a data type or a newtype the kind arguments that
-- its visible arguments give. The first argument tells for which kind
-- schemes this is necessary. Another type does not change.
withKindArguments :: (TypeScheme -> Bool) -> TcType -> TcM TcType
withKindArguments isNecessary ty =
  case ty of
    TcTyConApp tyCon [] arguments@(_ : _) -> do
      kinds <- getKinds
      kindEnv <- getKindLookup
      resultInfo <- lookupTyConByIdentity tyCon
      pure $ fromMaybe ty $ do
        info <- resultInfo
        guard (tciFlavor info `elem` [DataTyCon, NewtypeTyCon])
        let scheme@(ForAll variables _ _) = tciKindScheme info
        guard (isNecessary scheme)
        checked <- either (const Nothing) Just (typeApplicationKindsWith kinds kindEnv tyCon arguments Nothing)
        kindArguments <- mapM (\variable -> Map.lookup (tvUnique variable) (tcInvisibleKindSubstitution checked)) variables
        pure (TcTyConApp tyCon kindArguments arguments)
    _ -> pure ty

-- | The kind scheme of a declaration with these variables. A variable that
-- the earlier scheme infers stays inferred, as @k@ of @type T :: forall {k}
-- (a :: k). Type@. A visible kind argument skips it.
headerKindScheme :: Maybe TypeScheme -> [TyVarId] -> [Pred] -> TcType -> TypeScheme
headerKindScheme earlier variables = Scheme inferred specified
  where
    inferredUniques = maybe [] (map tvUnique . typeSchemeInferred) earlier
    (inferred, specified) = partition ((`elem` inferredUniques) . tvUnique) variables

-- | The first parameter kinds of a kind, and the kind that is left.
splitKindArrows :: Int -> TcType -> ([TcType], TcType)
splitKindArrows count kind =
  case kind of
    TcFunTy parameter result
      | count > 0 ->
          let (parameters, rest) = splitKindArrows (count - 1) result
           in (parameter : parameters, rest)
    _ -> ([], kind)

-- | Close a list of variables under the kind variables their kinds
-- mention, with the invented kind variables first and the given
-- variables after them in dependency order (a given kind variable
-- before the variables whose kinds mention it). This is the order a
-- scheme that went through 'withInventedKindVariables' instantiates
-- its binders in.
inventedKindVariablesFirst :: [TyVarId] -> [TyVarId]
inventedKindVariablesFirst variables =
  filter (not . given) ordered <> filter given ordered
  where
    ordered = closeKindVariables variables
    given = (`memberTyVar` givenKeys)
    givenKeys = tyVarKeys variables

-- | Quantify the kind variables a scheme's binders mention but do not
-- bind. The source never wrote them -- the checker invented them for a
-- kind it left open -- so they are inferred binders, as in GHC's
-- @forall {k} (a :: k)@, and a visible type application skips them.
--
-- The binders are also put in dependency order, a kind variable before
-- the variables whose kinds mention it, so that instantiation can
-- substitute it into those kinds: @class C (a :: k)@ binds @a@ before @k@
-- in source order.
--
-- The invented kind variables come before all source binders, as
-- 'inventedKindVariablesFirst' gives. The metadata of a data constructor
-- uses that order, and System FC binds the constructor from the metadata.
-- A GADT constructor can have an inferred source binder before an invented
-- kind variable: @cat@ and @k0@ in @InputType :: CatType 'In a@ for @data
-- CatType (cat :: Cat) a@. The order must be @k0 cat a@ there, or the type
-- arguments of a use site are in the wrong order.
withInventedKindVariables :: TypeScheme -> TypeScheme
withInventedKindVariables scheme@(Scheme inferred specified predicates body) =
  keepPredDepths scheme (Scheme (filter (not . isSpecified) ordered) (filter isSpecified ordered) predicates body)
  where
    ordered = inventedKindVariablesFirst (inferred <> specified)
    isSpecified = (`memberTyVar` specifiedKeys)
    specifiedKeys = tyVarKeys specified

-- | The keys of the uniques of the variables, for 'memberTyVar'.
tyVarKeys :: [TyVarId] -> IntSet.IntSet
tyVarKeys variables = IntSet.fromList [key | variable <- variables, let Unique key = tvUnique variable]

memberTyVar :: TyVarId -> IntSet.IntSet -> Bool
memberTyVar variable = IntSet.member key
  where
    Unique key = tvUnique variable

defaultGlobalKindMetas :: GlobalStateKeys -> TcM ()
defaultGlobalKindMetas initialKeys = do
  settleFamilyResultKindUses
  -- Replace each table before the next traversal can retain its old values.
  defaultMap globalTyCons tcsGlobalTyCons (\new state -> state {tcsGlobalTyCons = Map.union new (tcsGlobalTyCons state)}) defaultTyConInfoKinds
  defaultMap globalTerms tcsGlobalTerms (\new state -> state {tcsGlobalTerms = Map.union new (tcsGlobalTerms state)}) defaultBinderKinds
  defaultMap globalDataTypes tcsDataTypes (\new state -> state {tcsDataTypes = Map.union new (tcsDataTypes state)}) defaultDataTypeKinds
  defaultMap globalClasses tcsClasses (\new state -> state {tcsClasses = Map.union new (tcsClasses state)}) defaultClassKinds
  currentInstances <- getsDeclarations tcsInstances
  let previousInstances = globalInstances initialKeys
  newInstances <- mapM defaultInstanceKinds (instanceEnvSince currentInstances previousInstances)
  let instances = foldr addInstanceEnv previousInstances newInstances
  modifyDeclarations (\state -> state {tcsInstances = instances})
  defaultMap globalDataFamilyInstances tcsDataFamilyInstances (\new state -> state {tcsDataFamilyInstances = Map.union new (tcsDataFamilyInstances state)}) defaultDataFamilyInstanceKinds
  defaultMap globalTypeFamilyInstances tcsTypeFamilyInstances updateTypeFamilyInstances defaultTypeFamilyInstanceKinds
  defaultMap globalPatSyns tcsPatSyns (\new state -> state {tcsPatSyns = Map.union new (tcsPatSyns state)}) defaultPatSynKinds
  where
    -- Only the entries that this component added need defaulting. Restrict
    -- the walk to them, and store only them.
    -- A table only ever gains entries, so one of the same size as the
    -- snapshot has nothing new in it and needs no walk at all. Most of
    -- these tables are untouched by most declaration groups, and they hold
    -- every entry the imported interfaces brought in.
    defaultMap selectPrevious selectCurrent store transform = do
      current <- getsDeclarations selectCurrent
      let previous = selectPrevious initialKeys
      unless (Map.size current == Map.size previous) $ do
        defaulted <- traverse transform (addedEntries current previous)
        modifyDeclarations (store defaulted)
    defaultPatSynKinds info = do
      scheme <- defaultTypeSchemeKinds (psiScheme info)
      required <- mapM defaultPredKinds (psiReqTheta info)
      provided <- mapM defaultPredKinds (psiProvTheta info)
      pure info {psiScheme = scheme, psiReqTheta = required, psiProvTheta = provided}
    defaultBinderKinds binder =
      case binder of
        TcIdBinder scheme closedness -> do
          defaulted <- defaultTypeSchemeKinds scheme
          pure (TcIdBinder (withInventedKindVariables defaulted) closedness)
        TcMonoIdBinder ty -> TcMonoIdBinder <$> defaultTypeKinds ty
    defaultTyConInfoKinds info = do
      defaulted <- defaultTyConKindScheme (tciKindScheme info)
      let ForAll variables predicates body = defaulted
      let kindScheme = headerKindScheme (Just defaulted) (closeKindVariables variables) predicates body
      synonym <- traverse defaultTypeSynonymKinds (tciTypeSynonym info)
      pure
        info
          { tciKindScheme = kindScheme,
            tciTypeSynonym = synonym
          }
    defaultTypeSynonymKinds synonym =
      TypeSynonymInfo
        <$> mapM defaultTyVarKinds (tsiParams synonym)
        <*> traverse defaultTypeKinds (tsiBody synonym)
    defaultDataTypeKinds info = do
      tyVars <- mapM defaultTyVarKinds (dtiTyVars info)
      resultKind <- defaultKindMetas (dtiResultKind info)
      constructors <- mapM defaultDataConKinds (dtiConstructors info)
      pure
        info
          { dtiTyVars = tyVars,
            dtiResultKind = resultKind,
            dtiConstructors = constructors
          }
    defaultDataConKinds info = do
      universalTyVars <- mapM defaultTyVarKinds (dciUnivTyVars info)
      existentialTyVars <- mapM defaultTyVarKinds (dciExTyVars info)
      visibleTyVars <- traverse (mapM defaultTyVarKinds) (dciVisibleTyVars info)
      predicates <- mapM defaultPredKinds (dciTheta info)
      fields <- mapM defaultDataConFieldKinds (dciFields info)
      resultType <- defaultTypeKinds (dciResTy info)
      -- The constructor's term scheme quantifies the kind variables the
      -- checker invented before the source variables (see
      -- 'withInventedKindVariables'), and a use site passes its type
      -- arguments in that order. The metadata lists the same variables
      -- in the same order, because the FC constructor declaration binds
      -- them from it.
      let universals = inventedKindVariablesFirst universalTyVars
      pure
        info
          { dciUnivTyVars = universals,
            dciExTyVars = filter (\tyVar -> tvUnique tyVar `notElem` map tvUnique universals) (inventedKindVariablesFirst existentialTyVars),
            dciVisibleTyVars = visibleTyVars,
            dciTheta = predicates,
            dciFields = fields,
            dciResTy = resultType
          }
    defaultDataConFieldKinds field = do
      fieldType' <- defaultTypeKinds (dcfiType field)
      rep <- defaultFieldRep (dcfiRep field)
      pure field {dcfiType = fieldType', dcfiRep = rep}
    defaultFieldRep rep =
      case rep of
        RepStored ty strict -> RepStored <$> defaultTypeKinds ty <*> pure strict
        RepUnpack key leaves -> RepUnpack key <$> mapM defaultFieldRep leaves
        RepCast tyCon arguments inner -> RepCast tyCon <$> mapM defaultTypeKinds arguments <*> defaultFieldRep inner
    defaultClassKinds info = do
      kindTyVars <- mapM defaultTyVarKinds (ciKindTyVars info)
      tyVars <- mapM defaultTyVarKinds (ciTyVars info)
      superClassTypes <- mapM defaultTypeKinds (ciSuperClassTypes info)
      methods <- mapM (traverse (fmap withInventedKindVariables . defaultTypeSchemeKinds)) (ciMethods info)
      defaultSignatures <- mapM (traverse (fmap withInventedKindVariables . defaultTypeSchemeKinds)) (ciDefaultSignatures info)
      -- The interface gives the associated type defaults to other modules,
      -- which cannot read the kind metas of this module.
      associatedTypes <- mapM defaultAssociatedTypeKinds (ciAssociatedTypes info)
      pure
        info
          { ciKindTyVars = kindTyVars,
            ciTyVars = tyVars,
            ciSuperClassTypes = superClassTypes,
            ciMethods = methods,
            ciDefaultSignatures = defaultSignatures,
            ciAssociatedTypes = associatedTypes
          }
    defaultAssociatedTypeKinds associated = do
      defaultEquation <- traverse defaultEquationKinds (atiDefault associated)
      pure associated {atiDefault = defaultEquation}
    defaultEquationKinds equation = do
      -- A kind variable of the family that is not a class parameter, as
      -- the @k@ of @type RecSubsetFCtx record (f :: k -> Type)@, is a
      -- variable of the default equation. The equations of the instances
      -- come later and share its meta-variable. Thus the default equation
      -- binds it here, before the kinds get their defaults.
      let (package, moduleName') = tfiiOrigin equation
      polyKinds <- isPolyKindOrigin (packageIdText package, moduleName')
      kindArgumentVariables <-
        if polyKinds
          then do
            generalizeTyVarKinds (tfiiTyVars equation)
            zonkedLeft <- zonkType (tfiiLeft equation)
            generalizeMetasOfKinds [] AllKindMetas (typeKindArguments zonkedLeft)
          else pure []
      tyVars <- mapM defaultTyVarKinds (tfiiTyVars equation <> kindArgumentVariables)
      left <- zonkType (tfiiLeft equation) >>= defaultTypeKinds
      right <- zonkType (tfiiRight equation) >>= defaultTypeKinds
      pure equation {tfiiTyVars = closeKindVariables tyVars, tfiiLeft = left, tfiiRight = right}
    defaultInstanceKinds info =
      InstanceInfo
        (iiClass info)
        (iiDictName info)
        (iiDictOrigin info)
        <$> defaultTypeKinds (iiDictType info)
        <*> mapM defaultTyVarKinds (iiTyVars info)
        <*> mapM defaultPredKinds (iiContext info)
        <*> mapM defaultTypeKinds (iiHead info)
        <*> pure (iiHeadSynonyms info)
        <*> pure (iiIncoherent info)
    defaultDataFamilyInstanceKinds info = do
      familyType <- defaultTypeKinds (dfiiFamilyType info)
      tyVars <- mapM defaultTyVarKinds (dfiiTyVars info)
      constructors <- mapM defaultDataConKinds (dfiiConstructors info)
      pure
        info
          { dfiiFamilyType = familyType,
            dfiiTyVars = tyVars,
            dfiiConstructors = constructors
          }
    defaultTypeFamilyInstanceKinds info = do
      -- Keep the kind variables from the family declaration in each equation.
      -- A standalone kind signature can supply them without PolyKinds.
      let (package, moduleName') = tfiiOrigin info
      polyKinds <- isPolyKindOrigin (packageIdText package, moduleName')
      familyInfo <- maybe (pure Nothing) lookupTyConByIdentity (headTyCon (tfiiLeft info))
      let hasKindVariables = case tciKindScheme <$> familyInfo of
            Just (ForAll variables _ _) -> not (null variables)
            Nothing -> False
      when (polyKinds || hasKindVariables) (generalizeTyVarKinds (tfiiTyVars info))
      -- A promoted constructor on the left side can leave a type variable
      -- of a variable kind open. In @UnwrapSing ('WrapSing s) = s@ with
      -- @WrapSing :: forall k (a :: k). Sing a -> WrappedSing a@, the kind
      -- of @s@ is @Sing \@k a0@ with a meta variable @a0 :: k@. The
      -- equation binds it, as GHC does.
      dependentVariables <-
        if polyKinds || hasKindVariables
          then do
            binderKinds <- mapM (zonkKind . tvKind) (tfiiTyVars info)
            -- The kind of a new variable can have an open meta variable
            -- too, as the @s0@ of @a1 :: s0@ in @SndSigma (_ ':&: b) = b@.
            -- Thus the kinds are searched again until no open meta is left.
            let bindOpenMetas done pending =
                  case pending of
                    [] -> pure []
                    meta : rest
                      | meta `elem` done -> bindOpenMetas done rest
                      | otherwise -> do
                          solved <- readMetaTv meta
                          metaKind <- readMetaTvKind meta >>= zonkKind
                          -- A runtime representation or a levity keeps its
                          -- default. Another open meta variable is a type of
                          -- the equation, as the @t0 :: s ~> Type@ of
                          -- @FstSigma ((_ :: Sing fst) ':&: _)@.
                          let representation = case metaKind of
                                KRuntimeRep -> True
                                KLevity -> True
                                _ -> False
                          case solved of
                            Nothing | not representation -> do
                              kindVariables <- bindOpenMetas (meta : done) (collectMetaVars metaKind)
                              metaKind' <- zonkKind metaKind
                              variable <- freshSkolemTvOfKind "a" metaKind'
                              writeMetaTv meta (TcTyVar variable)
                              (kindVariables <>) . (variable :) <$> bindOpenMetas (meta : done) rest
                            _ -> bindOpenMetas (meta : done) rest
            bindOpenMetas [] (nub (concatMap collectMetaVars binderKinds))
          else pure []
      -- A kind argument of the left side can name a kind that no variable
      -- kind names. In @type instance Apply (ApplyTyConAux2 f) x = TyCon (f
      -- x)@ with @ApplyTyConAux2 :: (k1 -> k2 -> k3) -> (k1 ~> r)@, only the
      -- kind arguments of @ApplyTyConAux2@ name @r@. The equation binds it,
      -- as GHC does, and does not default it.
      --
      -- The group is complete here, thus a use-site meta is open too. In
      -- @MessageParams ('Custom s)@ with @'Custom :: forall f t. Symbol ->
      -- Method f t@, the kind arguments @f :: D@ and @t :: K@ of @'Custom@
      -- are use-site metas, and the equation binds them.
      kindArgumentVariables <-
        if polyKinds || hasKindVariables
          then do
            zonkedLeft <- zonkType (tfiiLeft info)
            generalizeMetasOfKinds [] AllKindMetas (typeKindArguments zonkedLeft)
          else pure []
      tyVars <- mapM defaultTyVarKinds (tfiiTyVars info <> dependentVariables <> kindArgumentVariables)
      -- A kind meta-variable can stand in a type position of a side. The
      -- synonym @type Arity (ty :: k) = Arity' k@ uses its kind variable as
      -- a type, and its expansion in @F x = Proxy (Arity x)@ gives @Arity'
      -- k0@ with a meta-variable @k0@. The generalization above solves
      -- @k0@, so zonk both sides before the kinds are defaulted.
      left <- zonkType (tfiiLeft info) >>= defaultTypeKinds
      right <- zonkType (tfiiRight info) >>= defaultTypeKinds
      -- A kind variable that only the result kind of the family mentions,
      -- as the @k@ of @type family F t where F t = TypeError ...@ (@F ::
      -- forall j k. j -> k@), is not determined by an argument. Each
      -- equation binds it, as GHC does. A left side with explicit kind
      -- arguments, as @F \@k@ of @type family F :: k -> Constraint@,
      -- already instantiates each kind variable of the family. The
      -- equation then does not use the variable of the family, and an
      -- axiom binder that no side uses never matches.
      -- The right-hand side can give the result kind, as @x :: Type@ in
      -- @Fst (x, y) = x@ for @Fst :: forall k k'. k -> k'@. The equation then
      -- instantiates @k'@ at that kind, as in GHC, and does not bind it.
      kinds <- getKinds
      kindEnv <- getKindLookup
      --
      -- The right-hand side can also stay polymorphic in a result kind, as
      -- in @type instance Same NP = NP@ of @sop-core@ with @Same :: ((k1 ->
      -- Type) -> l1 -> Type) -> (k2 -> Type) -> l2 -> Type@. The right side
      -- is @NP \@k2@ (see 'bindOpenResultKindVariables'), of the kind @(k2
      -- -> Type) -> [k2] -> Type@. The equation binds @k2@, but @l2@ is
      -- @[k2]@ and the equation does not bind it.
      let bound = map tvUnique tyVars
          resultOnly =
            case familyInfo of
              Just tyConInfo
                | hasExplicitKindArguments (tfiiLeft info) -> []
                | ForAll variables _ body <- tciKindScheme tyConInfo ->
                    let (parameters, result) = splitKindArrows (tyConArity (tciTyCon tyConInfo)) body
                        parameterVariables = map tvUnique (concatMap freeKindVariables parameters)
                        resultVariables = map tvUnique (freeKindVariables result)
                        -- A visible dependent binder, as the @sig@ of
                        -- @SndSigma :: forall s t. forall (sig :: Sigma s t)
                        -- -> t @@ FstSigma sig@, is the visible argument.
                        dependentVariables' = map (tvUnique . snd) (visibleDependentBinders (tciKindScheme tyConInfo))
                        candidates =
                          [ variable
                          | variable <- variables,
                            tvUnique variable `elem` resultVariables,
                            tvUnique variable `notElem` parameterVariables,
                            tvUnique variable `notElem` dependentVariables',
                            tvUnique variable `notElem` bound
                          ]
                     in case familyEquationRightKindWith kinds kindEnv (closeKindVariables tyVars <> candidates) right of
                          Nothing -> candidates
                          Just rightKind ->
                            let values = fromMaybe Map.empty (matchTypes [result] [rightKind])
                                unresolved variable =
                                  case Map.lookup (tvUnique variable) values of
                                    Just (TcTyVar value) -> tvUnique value == tvUnique variable
                                    Just _ -> False
                                    Nothing -> True
                             in filter unresolved candidates
              _ -> []
      pure
        info
          { tfiiTyVars = orderTyVarsByKind (closeKindVariables (tyVars <> resultOnly)),
            tfiiLeft = maybe left (\tyConInfo -> keepResultKindArguments kinds kindEnv tyConInfo right left) familyInfo,
            tfiiRight = right
          }

-- | Give the left side of a family equation its kind arguments when only
-- the result kind of the family gives one of them. The kind of a closed
-- family with no signature is inferred from its equations, thus a left side
-- has no kind arguments when its equation is checked, or only the arguments
-- for the kind variables that the header names. In @type family Lc f x
-- where Lc f x = Apply RetSym0 (Apply f x)@ with @RetSym0 :: a ~> m a@, the
-- family has the kind @(a ~> r) -> a -> m r@. The left side is @Lc \@a \@r
-- \@m f x@, and an application with kind arguments then gives @m@ its value.
-- See 'firstEquation' in "Aihc.Tc.Solve.Family".
--
-- An equation that fixes such a kind stays as it is.
keepResultKindArguments :: TcKinds -> KindLookup -> TyConInfo -> TcType -> TcType -> TcType
keepResultKindArguments kinds kindEnv tyConInfo right left =
  case left of
    TcTyConApp tyCon given arguments
      | length given /= length variables,
        hasResultOnlyKindVariable scheme (length arguments),
        Right rightKind <- typeKindWith kinds kindEnv right,
        Right checked <- typeApplicationKindsWith kinds kindEnv tyCon arguments (Just rightKind),
        Just kindArguments <- mapM (\variable -> Map.lookup (tvUnique variable) (tcInvisibleKindSubstitution checked)) variables,
        and [isVariable kindArgument | (variable, kindArgument) <- zip variables kindArguments, variable `notElem` argumentVariables arguments] ->
          TcTyConApp tyCon kindArguments arguments
    _ -> left
  where
    scheme@(ForAll variables _ body) = tciKindScheme tyConInfo
    argumentVariables arguments = concatMap freeKindVariables (fst (splitKindArrows (length arguments) body))
    isVariable ty = case ty of
      TcTyVar {} -> True
      _ -> False
