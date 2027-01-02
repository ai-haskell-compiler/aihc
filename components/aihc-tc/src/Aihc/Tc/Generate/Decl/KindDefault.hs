{-# LANGUAGE OverloadedStrings #-}

-- | The default kinds of the global tables at the end of a component.
module Aihc.Tc.Generate.Decl.KindDefault
  ( defaultGlobalKindMetas,
  )
where

import Aihc.Tc.Env
  ( AssociatedTypeInfo (..),
    ClassInfo (..),
    DataConFieldInfo (..),
    DataConInfo (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    FieldRep (..),
    InstanceInfo (..),
    PatSynInfo (..),
    TyConInfo (..),
    TypeFamilyInstanceInfo (..),
    TypeSynonymInfo (..),
    addInstanceEnv,
    instanceEnvSince,
  )
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Generate.Decl.Common (closeKindVariables, freeKindVariables, hasExplicitKindArguments, orderTyVarsByKind, typeKindArguments)
import Aihc.Tc.Generate.Decl.KindScheme
  ( GlobalStateKeys (..),
    generalizeTyVarKinds,
    headerKindScheme,
    inventedKindVariablesFirst,
    splitKindArrows,
    withInventedKindVariables,
  )
import Aihc.Tc.Kind (defaultKindMetas, settleFamilyResultKindUses, zonkKind)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeMetasOfKinds)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Types
import Aihc.Tc.Zonk (defaultPredKinds, defaultTyConKindScheme, defaultTyVarKinds, defaultTypeKinds, defaultTypeSchemeKinds, zonkType)
import Control.Monad (unless)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

-- | Give each open kind variable in the entries that the component added
-- to the global tables its default kind.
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

defaultPatSynKinds :: PatSynInfo -> TcM PatSynInfo
defaultPatSynKinds info = do
  scheme <- defaultTypeSchemeKinds (psiScheme info)
  required <- mapM defaultPredKinds (psiReqTheta info)
  provided <- mapM defaultPredKinds (psiProvTheta info)
  pure info {psiScheme = scheme, psiReqTheta = required, psiProvTheta = provided}

defaultBinderKinds :: TcBinder -> TcM TcBinder
defaultBinderKinds binder =
  case binder of
    TcIdBinder scheme closedness -> do
      defaulted <- defaultTypeSchemeKinds scheme
      pure (TcIdBinder (withInventedKindVariables defaulted) closedness)
    TcMonoIdBinder ty -> TcMonoIdBinder <$> defaultTypeKinds ty

defaultTyConInfoKinds :: TyConInfo -> TcM TyConInfo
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

defaultTypeSynonymKinds :: TypeSynonymInfo -> TcM TypeSynonymInfo
defaultTypeSynonymKinds synonym =
  TypeSynonymInfo
    <$> mapM defaultTyVarKinds (tsiParams synonym)
    <*> traverse defaultTypeKinds (tsiBody synonym)

defaultDataTypeKinds :: DataTypeInfo -> TcM DataTypeInfo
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

defaultDataConKinds :: DataConInfo -> TcM DataConInfo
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

defaultDataConFieldKinds :: DataConFieldInfo -> TcM DataConFieldInfo
defaultDataConFieldKinds field = do
  fieldType' <- defaultTypeKinds (dcfiType field)
  rep <- defaultFieldRep (dcfiRep field)
  pure field {dcfiType = fieldType', dcfiRep = rep}

defaultFieldRep :: FieldRep -> TcM FieldRep
defaultFieldRep rep =
  case rep of
    RepStored ty strict -> RepStored <$> defaultTypeKinds ty <*> pure strict
    RepUnpack key leaves -> RepUnpack key <$> mapM defaultFieldRep leaves
    RepCast tyCon arguments inner -> RepCast tyCon <$> mapM defaultTypeKinds arguments <*> defaultFieldRep inner

defaultClassKinds :: ClassInfo -> TcM ClassInfo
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

defaultAssociatedTypeKinds :: AssociatedTypeInfo -> TcM AssociatedTypeInfo
defaultAssociatedTypeKinds associated = do
  defaultEquation <- traverse defaultEquationKinds (atiDefault associated)
  pure associated {atiDefault = defaultEquation}

defaultEquationKinds :: TypeFamilyInstanceInfo -> TcM TypeFamilyInstanceInfo
defaultEquationKinds equation = do
  -- A kind variable of the family that is not a class parameter, as
  -- the @k@ of @type RecSubsetFCtx record (f :: k -> Type)@, is a
  -- variable of the default equation. The equations of the instances
  -- come later and share its meta-variable. Thus the default equation
  -- binds it here, before the kinds get their defaults.
  polyKinds <- isPolyKindOrigin (tfiiOrigin equation)
  kindArgumentVariables <-
    if polyKinds
      then do
        generalizeTyVarKinds (tfiiTyVars equation)
        generalizeKindArguments (tfiiLeft equation)
      else pure []
  tyVars <- mapM defaultTyVarKinds (tfiiTyVars equation <> kindArgumentVariables)
  left <- zonkType (tfiiLeft equation) >>= defaultTypeKinds
  right <- zonkType (tfiiRight equation) >>= defaultTypeKinds
  pure equation {tfiiTyVars = closeKindVariables tyVars, tfiiLeft = left, tfiiRight = right}

defaultInstanceKinds :: InstanceInfo -> TcM InstanceInfo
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

defaultDataFamilyInstanceKinds :: DataFamilyInstanceInfo -> TcM DataFamilyInstanceInfo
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

defaultTypeFamilyInstanceKinds :: TypeFamilyInstanceInfo -> TcM TypeFamilyInstanceInfo
defaultTypeFamilyInstanceKinds info = do
  -- Keep the kind variables from the family declaration in each equation.
  -- A standalone kind signature can supply them without PolyKinds.
  polyKinds <- isPolyKindOrigin (tfiiOrigin info)
  familyInfo <- maybe (pure Nothing) lookupTyConByIdentity (headTyCon (tfiiLeft info))
  let hasKindVariables = case tciKindScheme <$> familyInfo of
        Just (ForAll variables _ _) -> not (null variables)
        Nothing -> False
      bindsKinds = polyKinds || hasKindVariables
  kindVariables <-
    if bindsKinds
      then do
        generalizeTyVarKinds (tfiiTyVars info)
        dependentVariables <- generalizeOpenKinds (tfiiTyVars info)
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
        kindArgumentVariables <- generalizeKindArguments (tfiiLeft info)
        pure (dependentVariables <> kindArgumentVariables)
      else pure []
  tyVars <- mapM defaultTyVarKinds (tfiiTyVars info <> kindVariables)
  -- A kind meta-variable can stand in a type position of a side. The
  -- synonym @type Arity (ty :: k) = Arity' k@ uses its kind variable as
  -- a type, and its expansion in @F x = Proxy (Arity x)@ gives @Arity'
  -- k0@ with a meta-variable @k0@. The generalization above solves
  -- @k0@, so zonk both sides before the kinds are defaulted.
  left <- zonkType (tfiiLeft info) >>= defaultTypeKinds
  right <- zonkType (tfiiRight info) >>= defaultTypeKinds
  kinds <- getKinds
  kindEnv <- getKindLookup
  let resultOnly = maybe [] (\tyConInfo -> resultOnlyKindVariables kinds kindEnv tyConInfo info tyVars right) familyInfo
  pure
    info
      { tfiiTyVars = orderTyVarsByKind (closeKindVariables (tyVars <> resultOnly)),
        tfiiLeft = maybe left (\tyConInfo -> keepResultKindArguments kinds kindEnv tyConInfo right left) familyInfo,
        tfiiRight = right
      }

-- | Quantify the open kind variables in the kinds of the variables of an
-- equation.
--
-- A promoted constructor on the left side can leave a type variable
-- of a variable kind open. In @UnwrapSing ('WrapSing s) = s@ with
-- @WrapSing :: forall k (a :: k). Sing a -> WrappedSing a@, the kind
-- of @s@ is @Sing \@k a0@ with a meta variable @a0 :: k@. The
-- equation binds it, as GHC does.
generalizeOpenKinds :: [TyVarId] -> TcM [TyVarId]
generalizeOpenKinds variables = do
  binderKinds <- mapM (zonkKind . tvKind) variables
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

-- | Quantify the open kind variables in the kind arguments of the left side
-- of an equation.
generalizeKindArguments :: TcType -> TcM [TyVarId]
generalizeKindArguments left = zonkType left >>= generalizeMetasOfKinds [] AllKindMetas . typeKindArguments

-- | The kind variables of the family that the equation binds, although
-- no argument mentions them.
--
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
--
-- The right-hand side can also stay polymorphic in a result kind, as
-- in @type instance Same NP = NP@ of @sop-core@ with @Same :: ((k1 ->
-- Type) -> l1 -> Type) -> (k2 -> Type) -> l2 -> Type@. The right side
-- is @NP \@k2@ (see 'bindOpenResultKindVariables'), of the kind @(k2
-- -> Type) -> [k2] -> Type@. The equation binds @k2@, but @l2@ is
-- @[k2]@ and the equation does not bind it.
resultOnlyKindVariables :: TcKinds -> KindLookup -> TyConInfo -> TypeFamilyInstanceInfo -> [TyVarId] -> TcType -> [TyVarId]
resultOnlyKindVariables kinds kindEnv tyConInfo info tyVars right
  | hasExplicitKindArguments (tfiiLeft info) = []
  | otherwise =
      case familyEquationRightKindWith kinds kindEnv (closeKindVariables tyVars <> candidates) right of
        Nothing -> candidates
        Just rightKind ->
          let values = fromMaybe Map.empty (matchTypes [result] [rightKind])
              unresolved variable =
                case Map.lookup (tvUnique variable) values of
                  Just (TcTyVar value) -> tvUnique value == tvUnique variable
                  Just _ -> False
                  Nothing -> True
           in filter unresolved candidates
  where
    ForAll variables _ body = tciKindScheme tyConInfo
    bound = map tvUnique tyVars
    (parameters, result) = splitKindArrows (tyConArity (tciTyCon tyConInfo)) body
    parameterVariables = map tvUnique (concatMap freeKindVariables parameters)
    resultVariables = map tvUnique (freeKindVariables result)
    -- A visible dependent binder, as the @sig@ of
    -- @SndSigma :: forall s t. forall (sig :: Sigma s t)
    -- -> t @@ FstSigma sig@, is the visible argument.
    dependentVariables = map (tvUnique . snd) (visibleDependentBinders (tciKindScheme tyConInfo))
    candidates =
      [ variable
      | variable <- variables,
        tvUnique variable `elem` resultVariables,
        tvUnique variable `notElem` parameterVariables,
        tvUnique variable `notElem` dependentVariables,
        tvUnique variable `notElem` bound
      ]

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
