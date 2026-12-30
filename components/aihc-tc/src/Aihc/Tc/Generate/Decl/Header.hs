{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The registration of declaration headers: the kind and the parameters of
-- each type constructor, before the check of its body.
module Aihc.Tc.Generate.Decl.Header
  ( componentTyConKeys,
    declarationTypeKeys,
    collectStandaloneKindSignatures,
    registerTypeDeclHeader,
    convertStandaloneKindSignatures,
    completeClassHeaderSchemes,
    predeclareTypeConstructor,
    storeTyConInfo,
    typeFamilyResultKindType,
    typeDeclParamInfos,
    paramKindEnv,
    implicitKindParams,
    hasOpenKindVariables,
    dependentParams,
    registerTypeSynonymBody,
    typeFamilyVisibleParams,
    invisibleHeadBinders,
    checkTypeSynonymBody,
  )
where

import Aihc.Resolve (PackageId (..), Resolved (..), resolvedOf)
import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..), TypeSynonymInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Generate.Decl.Common (atDecl, classDeclTypeFamilies, dataDeclArity, freeKindVariables, missingTypeInfo, mkDeclaredTyCon, newtypeDeclArity, resolvedTypeKey, typeFamilyHeadName, uniqueKindVariables, visibleHeadParams)
import Aihc.Tc.Generate.Decl.KindScheme (GlobalStateKeys (..), headerKindScheme, splitKindArrows)
import Aihc.Tc.Instantiate (instantiate)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeMetasOfKinds)
import Aihc.Tc.Kind (ParamInfo (..), TvKindEnv, convertSurfaceTypeWithKinds, inlineDeclaredKind, defaultKindMetas, freeTypeVars, freshKindMeta, makeParamEnv, makeParamEnvWith, prenexKindForallsFrom, completeHeaderKindScheme, standaloneKindSigToScheme, surfaceTypeSpan, takeVisibleArgumentKinds, expandResultKindArrows, hasPendingSynonymResult, tyConKindFromParamsWith, unifyKinds, unifyKindsAt, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( BinderHead (..),
    ClassDecl (..),
    DataConDecl (..),
    DataDecl (..),
    DataFamilyDecl (..),
    Decl (..),
    NewtypeDecl (..),
    TyVarBVisibility (..),
    TyVarBinder (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeFamilyInjectivity (..),
    TypeFamilyResultSig (..),
    TypeSynDecl (..),
    UnqualifiedName (..),
    binderHeadName,
    binderHeadParams,
    peelDataConSourceSpan,
    peelDeclSourceSpan,
    tyVarBinderKind,
    tyVarBinderName,
  )
import Aihc.Tc.Syntax.Traverse (collectResolutions)
import Aihc.Tc.Types
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (foldM, forM, forM_, replicateM, unless, void, zipWithM_)
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (mapAccumL, nub, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The type constructors this component declared itself.
componentTyConKeys :: GlobalStateKeys -> TcM (Set.Set GlobalName)
componentTyConKeys initialKeys = do
  tyCons <- getsDeclarations tcsGlobalTyCons
  pure (Map.keysSet (Map.difference tyCons (globalTyCons initialKeys)))

declarationTypeKeys :: Decl -> [GlobalName]
declarationTypeKeys declaration =
  case peelDeclSourceSpan declaration of
    DeclData info -> key (binderHeadName (dataDeclHead info))
    DeclTypeData info -> key (binderHeadName (dataDeclHead info))
    DeclNewtype info -> key (binderHeadName (newtypeDeclHead info))
    DeclTypeSyn info -> key (binderHeadName (typeSynHead info))
    DeclDataFamilyDecl info -> key (binderHeadName (dataFamilyDeclHead info))
    DeclTypeFamilyDecl info -> maybe [] key (typeFamilyHeadName (typeFamilyDeclHead info))
    DeclClass info -> key (binderHeadName (classDeclHead info)) <> concatMap (declarationTypeKeys . DeclTypeFamilyDecl) (classDeclTypeFamilies info)
    _ -> []
  where
    key = maybeToList . resolvedTypeKey

collectStandaloneKindSignatures :: [Decl] -> Map GlobalName Type
collectStandaloneKindSignatures = Map.fromList . mapMaybe collect
  where
    collect declaration =
      case declaration of
        DeclSourceSpan _ inner -> collect inner
        DeclTc _ inner -> collect inner
        DeclError _ inner -> collect inner
        DeclStandaloneKindSig name kind -> (,kind) <$> resolvedTypeKey name
        _ -> Nothing

-- | Register the head of a type-level declaration. A type constructor is
-- not a term binding, so this reports nothing: it only stores the kind.
registerTypeDeclHeader :: Map GlobalName (BinderHead UnqualifiedName) -> Map GlobalName TypeScheme -> Decl -> TcM ()
registerTypeDeclHeader _ kindSchemes (DeclData dataDecl) =
  registerDataDeclHeader (resolvedTypeKey (binderHeadName (dataDeclHead dataDecl)) >>= (`Map.lookup` kindSchemes)) dataDecl
registerTypeDeclHeader _ kindSchemes (DeclTypeData dataDecl) =
  registerDataDeclHeader (resolvedTypeKey (binderHeadName (dataDeclHead dataDecl)) >>= (`Map.lookup` kindSchemes)) dataDecl
registerTypeDeclHeader _ kindSchemes (DeclNewtype newtypeDecl) =
  registerNewtypeDeclHeader (resolvedTypeKey (binderHeadName (newtypeDeclHead newtypeDecl)) >>= (`Map.lookup` kindSchemes)) newtypeDecl
registerTypeDeclHeader associatedClasses kindSchemes (DeclDataFamilyDecl familyDecl) = do
  let familyKey = resolvedTypeKey (binderHeadName (dataFamilyDeclHead familyDecl))
  -- The class header was registered first: the hoisted family follows its
  -- class in the declaration list.
  sharedKinds <- maybe (pure Map.empty) classParamKinds (familyKey >>= (`Map.lookup` associatedClasses))
  registerDataFamilyDeclHeaderWith sharedKinds (familyKey >>= (`Map.lookup` kindSchemes)) familyDecl
registerTypeDeclHeader _ kindSchemes (DeclTypeFamilyDecl familyDecl) =
  registerTypeFamilyDeclHeader (typeFamilyHeadName (typeFamilyDeclHead familyDecl) >>= resolvedTypeKey >>= (`Map.lookup` kindSchemes)) familyDecl
registerTypeDeclHeader _ kindSchemes (DeclTypeSyn typeSynDecl) =
  registerTypeSynonymHeader (resolvedTypeKey (binderHeadName (typeSynHead typeSynDecl)) >>= (`Map.lookup` kindSchemes)) typeSynDecl
registerTypeDeclHeader _ kindSchemes (DeclClass classDecl) = do
  -- An associated family shares the class parameters' kinds: the class
  -- head was predeclared with one kind meta per parameter, and the class
  -- registration unifies those metas with what its methods fix. Registering
  -- the family against fresh, immediately defaulted metas would pin a class
  -- parameter to 'Type' before a method such as @m ()@ could say otherwise.
  let classHead = classDeclHead classDecl
      classBinder = binderHeadName classHead
      -- An invisible binder of the head is not a parameter (see
      -- 'invisibleHeadBinders').
      classParamNames = map tyVarBinderName (visibleHeadParams (binderHeadParams classHead))
  sharedKinds <- classParamKinds classHead
  -- The kind variables of the class head, as @k@ in @class C (r :: k ->
  -- Type)@. An associated family shares them with the class.
  let classKindNames = concatMap (maybe [] freeTypeVars . tyVarBinderKind) (binderHeadParams classHead)
      predeclaredKinds = map (sharedKinds Map.!) classParamNames
  -- A class head is predeclared with one kind meta per parameter, before
  -- the standalone kind signatures are read. A signature says what those
  -- kinds are -- @type KnownNat :: Natural -> Constraint@ -- so it is
  -- applied here, before anything defaults a parameter to 'Type'.
  case resolvedTypeKey classBinder >>= (`Map.lookup` kindSchemes) of
    Just scheme -> do
      -- The signature may quantify kind variables of its own -- @type (~)
      -- :: forall k. k -> k -> Constraint@ -- so it is instantiated before
      -- its argument kinds are compared with the predeclared ones.
      (declaredKind, _) <- instantiate scheme
      zipWithM_
        unifyKinds
        predeclaredKinds
        (takeVisibleArgumentKinds (length classParamNames) declaredKind)
    Nothing -> pure ()
  -- A class with a parameter that has no kind annotation, and with no
  -- standalone kind signature, has an inferred kind. GHC then infers the
  -- kinds of its associated families together with it.
  let inferredClassKind =
        isNothing (resolvedTypeKey classBinder >>= (`Map.lookup` kindSchemes))
          && any (isNothing . tyVarBinderKind) (visibleHeadParams (binderHeadParams classHead))
  mapM_
    ( \familyDecl ->
        registerTypeFamilyDeclHeaderWith
          inferredClassKind
          sharedKinds
          classKindNames
          (typeFamilyHeadName (typeFamilyDeclHead familyDecl) >>= resolvedTypeKey >>= (`Map.lookup` kindSchemes))
          familyDecl
    )
    (classDeclTypeFamilies classDecl)
registerTypeDeclHeader associatedClasses kindSchemes (DeclSourceSpan _ inner) = registerTypeDeclHeader associatedClasses kindSchemes inner
registerTypeDeclHeader associatedClasses kindSchemes (DeclTc _ inner) = registerTypeDeclHeader associatedClasses kindSchemes inner
registerTypeDeclHeader associatedClasses kindSchemes (DeclError _ inner) = registerTypeDeclHeader associatedClasses kindSchemes inner
registerTypeDeclHeader _ _ _ = pure ()

-- | The kind of each class parameter, by its name, from the predeclared
-- class head.
classParamKinds :: BinderHead UnqualifiedName -> TcM (Map Text TcType)
classParamKinds classHead = do
  let classBinder = binderHeadName classHead
      classParamNames = map tyVarBinderName (visibleHeadParams (binderHeadParams classHead))
  classTyCon <- mkDeclaredTyCon classBinder (unqualifiedNameText classBinder) (length classParamNames)
  predeclared <- lookupTyConByIdentity classTyCon
  let kinds = maybe [] (takeVisibleArgumentKinds (length classParamNames) . typeSchemeBody . tciKindScheme) predeclared
  pure (Map.fromList (zip classParamNames kinds))

-- | Convert the standalone kind signatures of a declaration group. A
-- signature can name another type constructor of the group, as
-- @SWrappedSing :: forall k (a :: k). WrappedSing a -> Type@ names
-- @WrappedSing :: k -> Type@. That constructor must have its signature
-- kind, which each use instantiates afresh. A provisional kind meta would
-- take the kind @k1 -> Type@ of the first use, and then disagree with the
-- signature @k -> Type@. Thus, the signatures are converted in dependency
-- order, and each scheme replaces the provisional kind of its constructor.
convertStandaloneKindSignatures :: GlobalStateKeys -> [(Text, Text)] -> [Decl] -> Map GlobalName Type -> TcM (Map GlobalName TypeScheme)
convertStandaloneKindSignatures initialKeys polyKindOrigins declarations signatures = foldM convert Map.empty ordered
  where
    ordered = concatMap flattenSignatures (stronglyConnComp [(key, key, references kind) | (key, kind) <- Map.toList signatures])
    flattenSignatures (AcyclicSCC key) = [key]
    flattenSignatures (CyclicSCC keys) = keys
    references kind =
      [ target
      | resolution <- collectResolutions resolvedOf kind,
        EntityGlobal global <- [resolutionTarget resolution],
        let target = global {globalNameNamespace = resolutionNamespace resolution},
        Map.member target signatures
      ]
    owners = Map.fromListWith (\_ first -> first) [(key, declaration) | declaration <- declarations, key <- declarationTypeKeys declaration]
    convert schemes key = do
      open <- standaloneKindSigToScheme (signatures Map.! key)
      scheme <- if (packageIdText (globalNamePackage key), globalNameModule key) `elem` polyKindOrigins then generalizeKindSignature initialKeys open else pure open
      forM_ (Map.lookup key owners) $
        atDecl (predeclareTypeConstructor (Just (key, scheme)))
      pure (Map.insert key scheme schemes)

-- | Quantify the kinds that a standalone kind signature leaves open, as in
-- GHC. The signature is complete, so its declaration cannot give these kinds.
-- @type T :: forall s. Proxy s@ has the kind @forall {k} (s :: k). Proxy s@.
-- The provisional kinds of the other declarations of the group stay open.
generalizeKindSignature :: GlobalStateKeys -> TypeScheme -> TcM TypeScheme
generalizeKindSignature initialKeys scheme@(Scheme inferred specified predicates body)
  | all (null . collectMetaVars) kinds = pure scheme
  | otherwise = do
      componentTyCons <- componentTyConKeys initialKeys
      variables <- withComponentTyCons componentTyCons (generalizeMetasOfKinds [] AllKindMetas kinds)
      Scheme . (variables <>) <$> mapM zonkBinder inferred <*> mapM zonkBinder specified <*> mapM zonkMark predicates <*> zonkKind body
  where
    kinds = body : map tvKind (inferred <> specified)
    zonkBinder variable = (`setTyVarKind` variable) <$> zonkKind (tvKind variable)
    -- A mark of a visible dependent binder names the binder.
    zonkMark predicate =
      case predicate of
        EqPred (TcTyVar binder) position -> (`EqPred` position) . TcTyVar <$> zonkBinder binder
        _ -> pure predicate

-- | The kind schemes of the class headers that have a complete kind and no
-- standalone kind signature. A class header has a complete kind when each
-- parameter has a kind annotation that names no other parameter, as in
-- GHC. Each use instantiates the scheme, as for a standalone kind
-- signature. Without the scheme, the classes of one recursive group share
-- one kind meta for each parameter. Then the annotation variables of two
-- classes meet: @class Rep (t :: k1 -> k2)@ with a default signature that
-- names @Ph t@, and @class Rep t => Ph (t :: k1 -> k2)@ in @roles@.
completeClassHeaderSchemes :: Set.Set GlobalName -> [Decl] -> TcM (Map GlobalName TypeScheme)
completeClassHeaderSchemes signed declarations = do
  kinds <- getKinds
  schemes <- forM (mapMaybe completeClass declarations) $ \(key, declaration, annotations) -> do
    scheme <- atDecl (const (completeHeaderKindScheme annotations (constraintKind kinds))) declaration
    atDecl (predeclareTypeConstructor (Just (key, scheme))) declaration
    pure (key, scheme)
  pure (Map.fromList schemes)
  where
    completeClass declaration =
      case peelDeclSourceSpan declaration of
        DeclClass classDecl
          | Just key <- resolvedTypeKey (binderHeadName (classDeclHead classDecl)),
            Set.notMember key signed,
            let params = visibleHeadParams (binderHeadParams (classDeclHead classDecl))
                names = map tyVarBinderName params,
            not (null params),
            Just annotations <- mapM tyVarBinderKind params,
            not (any (`elem` names) (concatMap freeTypeVars annotations)) ->
              Just (key, declaration, annotations)
        _ -> Nothing

-- | Predeclare the type constructors of a declaration. Without a scheme,
-- each constructor gets a provisional kind meta. With the key and the
-- scheme of a standalone kind signature, only that constructor changes,
-- and it gets the scheme.
predeclareTypeConstructor :: Maybe (GlobalName, TypeScheme) -> Decl -> TcM ()
predeclareTypeConstructor knownScheme declaration =
  case declaration of
    DeclSourceSpan _ inner -> predeclareTypeConstructor knownScheme inner
    DeclTc _ inner -> predeclareTypeConstructor knownScheme inner
    DeclError _ inner -> predeclareTypeConstructor knownScheme inner
    DeclTypeData dataDeclaration -> predeclareTypeConstructor knownScheme (DeclData dataDeclaration)
    DeclData dataDeclaration ->
      let binder = binderHeadName (dataDeclHead dataDeclaration)
          name = unqualifiedNameText binder
       in predeclare binder name (dataDeclArity dataDeclaration) DataTyCon
    DeclNewtype newtypeDeclaration ->
      let binder = binderHeadName (newtypeDeclHead newtypeDeclaration)
       in predeclare binder (unqualifiedNameText binder) (newtypeDeclArity newtypeDeclaration) NewtypeTyCon
    DeclTypeSyn synonymDeclaration ->
      let binder = binderHeadName (typeSynHead synonymDeclaration)
       in predeclare binder (unqualifiedNameText binder) (length (binderHeadParams (typeSynHead synonymDeclaration))) SynonymTyCon
    DeclDataFamilyDecl familyDeclaration ->
      let binder = binderHeadName (dataFamilyDeclHead familyDeclaration)
       in predeclare binder (unqualifiedNameText binder) (length (binderHeadParams (dataFamilyDeclHead familyDeclaration))) DataFamilyTyCon
    DeclClass classDeclaration -> do
      let binder = binderHeadName (classDeclHead classDeclaration)
      predeclare binder (unqualifiedNameText binder) (length (visibleHeadParams (binderHeadParams (classDeclHead classDeclaration)))) ClassTyCon
      mapM_ (predeclareTypeConstructor knownScheme . DeclTypeFamilyDecl) (classDeclTypeFamilies classDeclaration)
    DeclTypeFamilyDecl familyDeclaration ->
      case typeFamilyHeadName (typeFamilyDeclHead familyDeclaration) of
        Just binder -> predeclare binder (unqualifiedNameText binder) (length (typeFamilyVisibleParams familyDeclaration)) TypeFamilyTyCon
        Nothing -> pure ()
    _ -> pure ()
  where
    predeclare binder name arity flavor =
      case knownScheme of
        Just (key, scheme)
          | resolvedTypeKey binder == Just key -> store binder name arity flavor scheme
          | otherwise -> pure ()
        Nothing -> do
          kinds <- getKinds
          provisionalKind <-
            case flavor of
              ClassTyCon -> foldr KFun (constraintKind kinds) <$> replicateM arity freshKindMeta
              _ -> freshKindMeta
          store binder name arity flavor (Scheme [] [] [] provisionalKind)
    store binder name arity flavor scheme = do
      tyCon <- mkDeclaredTyCon binder name arity
      storeTyConInfo
        TyConInfo
          { tciName = name,
            tciArity = arity,
            tciTyCon = tyCon,
            tciKindScheme = scheme,
            tciFlavor = flavor,
            tciTypeSynonym = Nothing,
            tciInjectivity = Nothing
          }

storeTyConInfo :: TyConInfo -> TcM ()
storeTyConInfo info = do
  existing <- lookupTyConByIdentity (tciTyCon info)
  case existing of
    Just provisional -> do
      -- A provisional kind with binders is the scheme of a standalone
      -- kind signature (see 'convertStandaloneKindSignatures'). The
      -- registration converts the same signature, but it can name the
      -- binders with other variables. Only a provisional kind meta needs
      -- the unification.
      case tciKindScheme provisional of
        ForAll [] _ provisionalKind -> unifyKinds provisionalKind (typeSchemeBody (tciKindScheme info))
        _ -> pure ()
      replaceTyConEnvPermanent info
    Nothing -> extendTyConEnvPermanent info

-- | Register a data family header. As for an associated type family, the
-- parameters named in the map are class parameters: they take the class
-- parameter kinds and stay open until the class registration settles them.
registerDataFamilyDeclHeaderWith :: Map Text TcType -> Maybe TypeScheme -> DataFamilyDecl -> TcM ()
registerDataFamilyDeclHeaderWith sharedKinds maybeKindScheme familyDecl = do
  let familyBinder = binderHeadName (dataFamilyDeclHead familyDecl)
      familyName = unqualifiedNameText familyBinder
      params = binderHeadParams (dataFamilyDeclHead familyDecl)
      arity = length params
  (kindParams, paramInfos) <- headParamInfos maybeKindScheme params (dataFamilyDeclKind familyDecl)
  forM_ paramInfos $ \param ->
    forM_ (Map.lookup (paramName param) sharedKinds) (`unifyKinds` paramKind param)
  -- An inline kind can quantify its own variables, as in @data family F ::
  -- forall j. (j -> j -> Type) -> j -> forall k. k -> Type@. These variables
  -- are kind parameters too, as for a data type (see
  -- 'registerDataDeclHeader').
  (nestedTyVars, inlineMarks, inferredKind) <- inlineDeclaredKind (paramKindEnv kindParams) paramInfos (dataFamilyDeclKind familyDecl)
  familyTyCon <- mkDeclaredTyCon familyBinder familyName arity
  let declaredKind = maybe inferredKind typeSchemeBody maybeKindScheme
      kindTyVars = map paramTyVar kindParams <> maybe nestedTyVars (const []) maybeKindScheme
  storeTyConInfo
    TyConInfo
      { tciName = familyName,
        tciArity = arity,
        tciTyCon = familyTyCon,
        tciKindScheme = headerKindScheme maybeKindScheme kindTyVars (maybe inlineMarks (const []) maybeKindScheme) declaredKind,
        tciFlavor = DataFamilyTyCon,
        tciTypeSynonym = Nothing,
        tciInjectivity = Nothing
      }
  if Map.null sharedKinds
    then void (defaultKindMetas declaredKind)
    else do
      forM_ paramInfos $ \param ->
        unless (Map.member (paramName param) sharedKinds) (void (defaultKindMetas (paramKind param)))
      void (defaultKindMetas (typeResultKind arity declaredKind))

registerTypeFamilyDeclHeader :: Maybe TypeScheme -> TypeFamilyDecl -> TcM ()
registerTypeFamilyDeclHeader = registerTypeFamilyDeclHeaderWith False Map.empty []

-- | Register a type family header whose parameters named in the map take
-- the given kinds instead of defaulting to 'Type': the class parameters of
-- an associated family. Every other unannotated parameter defaults to
-- 'Type' here, as it would in GHC.
registerTypeFamilyDeclHeaderWith :: Bool -> Map Text TcType -> [Text] -> Maybe TypeScheme -> TypeFamilyDecl -> TcM ()
registerTypeFamilyDeclHeaderWith inferredClassKind sharedKinds classKindNames maybeKindScheme familyDecl =
  case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
    Nothing ->
      emitError Nothing (OtherError "type family head does not name a type family")
    Just familyBinder -> do
      let familyName = unqualifiedNameText familyBinder
          params = typeFamilyVisibleParams familyDecl
          arity = length params
      -- An associated family shares its kind variables with the class, so
      -- only a top-level family quantifies the kind variables it mentions.
      (declaredKindParams, declaredParamInfos) <-
        if Map.null sharedKinds
          then headParamInfos maybeKindScheme params (typeFamilyResultKindType familyDecl)
          else associatedFamilyParamInfos sharedKinds classKindNames maybeKindScheme params (typeFamilyResultKindType familyDecl)
      -- GHC infers the kind of an associated family together with the kind
      -- of its class when the class kind is inferred. A kind variable that
      -- the family names is then not rigid: in @class Push x where type P x
      -- :: k -> Type; push :: x a -> P x a@, the method makes @k@ the kind
      -- of @a@. Thus each such variable is a kind meta-variable until the
      -- class is registered. 'registerClassDecl' generalizes the open ones.
      --
      -- The same holds for a top-level closed family that leaves the kind of
      -- a parameter open: its equations, and the other families of its
      -- declaration group, infer the kind. The kind of the parameter must
      -- not get a rigid variable of one family of the group.
      let inferWithClass = inferredClassKind && isNothing maybeKindScheme
          inferWithGroup = inferFromEquations && Map.null sharedKinds && any (isNothing . tyVarBinderKind) params
          openKindParams = [param | param <- declaredKindParams, inferWithClass || inferWithGroup, not (Map.member (paramName param) sharedKinds)]
      openKinds <- mapM openKindVariable openKindParams
      let openSubstitution = Map.fromList openKinds
          kindParams = [param | param <- declaredKindParams, tvUnique (paramTyVar param) `Map.notMember` openSubstitution]
          openParam param =
            let kind = applySubst openSubstitution (paramKind param)
             in param {paramTyVar = setTyVarKind kind (paramTyVar param), paramKind = kind}
          paramInfos = map openParam declaredParamInfos
      forM_ paramInfos $ \param ->
        forM_ (Map.lookup (paramName param) sharedKinds) (`unifyKinds` paramKind param)
      -- A closed family without a standalone kind signature takes the kinds
      -- it does not write from its equations, as in GHC: @type family F ty n
      -- where F ty n = n <=? Bound ty@ has the result kind 'Bool' and gives
      -- @n@ the kind of @Bound ty@. Its result kind starts as a meta, and
      -- nothing here defaults its metas: the equations settle them when the
      -- declaration group is registered, and 'defaultGlobalKindMetas' closes
      -- what the equations leave open. An open family has no equations to
      -- read, so it defaults to 'Type' here, as in GHC.
      inferredKind <-
        if inferFromEquations && isNothing (typeFamilyResultKindType familyDecl)
          then do
            resultKind <- freshKindMeta
            pure (foldr (KFun . paramKind) resultKind paramInfos)
          else applySubst openSubstitution <$> tyConKindFromParamsWith (paramKindEnv declaredKindParams) declaredParamInfos (typeFamilyResultKindType familyDecl)
      familyTyCon <- mkDeclaredTyCon familyBinder familyName arity
      -- Without a signature, a parameter that a later parameter kind or
      -- the result kind uses is a visible dependent binder, as for a data
      -- type (see 'registerDataDeclHeader'). In @type family P (tag ::
      -- Type) :: Maybe (R tag)@, each use of @P@ gives @tag@ its argument.
      dependent <- case maybeKindScheme of
        Just _ -> pure []
        Nothing -> dependentParams paramInfos inferredKind
      let declaredKind = maybe inferredKind typeSchemeBody maybeKindScheme
      storeTyConInfo
        TyConInfo
          { tciName = familyName,
            tciArity = arity,
            tciTyCon = familyTyCon,
            -- A standalone kind signature may quantify variables of its
            -- own: @TypeError :: forall b. ErrorMessage -> b@ is a family
            -- at every result kind. They are binders of the declaration,
            -- as they are for a data type, so the scheme keeps them.
            -- The marks of the visible dependent binders stay with them.
            tciKindScheme = headerKindScheme maybeKindScheme (map paramTyVar kindParams <> map snd dependent) (maybe (map (uncurry visibleDependentPred) dependent) visibleDependentMarks maybeKindScheme) declaredKind,
            tciFlavor = TypeFamilyTyCon,
            tciTypeSynonym = Nothing,
            tciInjectivity = typeFamilyInjectivePositions familyDecl
          }
      unless (inferFromEquations || inferWithClass) $
        if Map.null sharedKinds
          then void (defaultKindMetas declaredKind)
          else do
            -- Only the class parameters stay open; the class registration
            -- settles them once its methods have been seen.
            forM_ paramInfos $ \param ->
              unless (Map.member (paramName param) sharedKinds) (void (defaultKindMetas (paramKind param)))
            void (defaultKindMetas (typeResultKind arity declaredKind))
  where
    inferFromEquations = isClosedFamily && isNothing maybeKindScheme
    isClosedFamily = isJust (typeFamilyDeclEquations familyDecl)

-- | A kind meta-variable for a kind variable that a header names. It has
-- the kind of the variable: the @m@ of @(u :: m a)@ has the kind @Type ->
-- Type@.
openKindVariable :: ParamInfo -> TcM (Unique, TcType)
openKindVariable param = do
  meta <- freshMetaTvOfKind (paramKind param)
  case meta of
    TcMetaTv unique -> trackKindMeta unique
    _ -> pure ()
  pure (tvUnique (paramTyVar param), meta)

-- | The argument positions that an injectivity annotation says the result
-- determines. @type family F a b = r | r -> a@ gives @Just [0]@.
--
-- The annotation is taken on trust: nothing here checks that the equations
-- of the family really are injective in those arguments, the way GHC's
-- injectivity check does.
typeFamilyInjectivePositions :: TypeFamilyDecl -> Maybe [Int]
typeFamilyInjectivePositions familyDecl =
  case typeFamilyDeclResultSig familyDecl of
    Just (TypeFamilyInjectiveSig _ injectivity) ->
      Just
        [ position
        | (position, param) <- zip [0 ..] (typeFamilyVisibleParams familyDecl),
          tyVarBinderName param `elem` typeFamilyInjectivityDetermined injectivity
        ]
    _ -> Nothing

-- | The declared result kind of a type family. A named result binder
-- gives its kind the same way as a plain result signature:
-- @type family F a = (r :: K) | r -> a@ has the result kind @K@.
-- A result binder without a kind gives no result kind, as a family
-- without a result signature does.
typeFamilyResultKindType :: TypeFamilyDecl -> Maybe Type
typeFamilyResultKindType familyDecl =
  case typeFamilyDeclResultSig familyDecl of
    Just (TypeFamilyKindSig ty) -> Just ty
    Just (TypeFamilyTyVarSig binder) -> tyVarBinderKind binder
    Just (TypeFamilyInjectiveSig binder _) -> tyVarBinderKind binder
    Nothing -> Nothing

-- | The marks of a standalone kind signature (see 'visibleDependentPred'
-- and 'nestedKindPred').
visibleDependentMarks :: TypeScheme -> [Pred]
visibleDependentMarks (ForAll _ predicates _) = filter isKindSchemePred predicates

-- | Register a data declaration's type constructor and data constructors.
--
-- For @data Bool = True | False@, this produces:
--   - @Bool :: *@
--   - @True :: Bool@
--   - @False :: Bool@
typeDeclParamInfos :: Maybe TypeScheme -> [TyVarBinder] -> TcM ([ParamInfo], [ParamInfo])
typeDeclParamInfos maybeKindScheme headBinders =
  case maybeKindScheme of
    Nothing -> ([],) <$> makeParamEnv headBinders
    Just scheme@(ForAll kindTyVars _ _) -> do
      -- An invisible binder of the head, as the @j@ of @data P \@j a@, is
      -- not a parameter. It is a second name of a specified variable of
      -- the kind signature (see 'invisibleHeadBinders'), and the
      -- declaration uses this name.
      let params = visibleHeadParams headBinders
          headNames = Map.fromList [(tvUnique variable, name) | (name, variable) <- invisibleHeadBinders scheme headBinders]
          kindParams = [(kindParam tyVar) {paramName = Map.findWithDefault (tvName tyVar) (tvUnique tyVar) headNames} | tyVar <- kindTyVars]
          kindEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- kindParams]
      writtenParams <- makeParamEnvWith kindEnv params
      -- A visible dependent binder of the kind, as the @s@ of @data P (s ::
      -- Type) (t :: s -> Type)@ with the kind @forall s -> (s -> Type) ->
      -- Type@, is the parameter at its position. The later argument kinds
      -- and the kinds of the other binders name that binder. Thus, the
      -- parameter is the binder itself, and only its name comes from the
      -- head. In @type NDFamily :: forall (name :: Name) -> forall (ks ::
      -- Params name). ParamsProxy name ks -> ...@, the binder @ks@ has the
      -- kind @Params name@ of the parameter @name@.
      -- A later written parameter kind names the written parameter. Thus,
      -- the parameters are renamed in order.
      let dependent = Map.fromList [(position, binder) | (position, binder) <- visibleDependentBinders scheme]
          renameParam renaming (position, param) =
            let kind = applySubst renaming (paramKind param)
                tyVar = fromMaybe (setTyVarKind kind (paramTyVar param)) (Map.lookup position dependent)
             in ( Map.insert (tvUnique (paramTyVar param)) (TcTyVar tyVar) renaming,
                  param {paramTyVar = tyVar, paramKind = tvKind tyVar}
                )
          paramInfos = snd (mapAccumL renameParam Map.empty (zip [0 :: Int ..] writtenParams))
      body <- expandResultKindArrows (typeSchemeBody scheme)
      let expectedKinds = takeVisibleArgumentKinds (length params) body
      pending <- hasPendingSynonymResult body
      if length expectedKinds == length params
        then do
          zipWithM_ (unifyKinds . paramKind) paramInfos expectedKinds
          let checkedParams = zipWith setParamKind expectedKinds paramInfos
          pure (kindParams, checkedParams)
        else
          if pending
            then do
              -- The result kind is a synonym of the same group, and its body
              -- is not registered yet. The structural check of the
              -- declaration does this check again after the synonym body.
              zipWithM_ (unifyKinds . paramKind) paramInfos expectedKinds
              let checkedParams = zipWith setParamKind expectedKinds paramInfos <> drop (length expectedKinds) paramInfos
              pure (kindParams, checkedParams)
            else do
              emitError Nothing (OtherError "standalone kind signature arity does not match its type declaration")
              pure (kindParams, paramInfos)
  where
    kindParam tyVar = ParamInfo (tvName tyVar) tyVar (tvKind tyVar)
    setParamKind kind param =
      param
        { paramTyVar = setTyVarKind kind (paramTyVar param),
          paramKind = kind
        }

-- | The parameters of a data, newtype or family head. Without a standalone
-- kind signature, a kind variable that the head or its result kind mentions
-- is one kind parameter of the type constructor.
--
-- - @type family Indexed (t :: k) (i :: Nat) :: k@ has the kind
--   @forall k. k -> Nat -> k@, and each use instantiates @k@ again.
-- - In @newtype Codensity (m :: k -> TYPE rep) a@, only a binder annotation
--   mentions @rep@.
-- - In @data All :: (x -> Type) -> [x] -> Type@, the two occurrences of @x@
--   are one variable.
headParamInfos :: Maybe TypeScheme -> [TyVarBinder] -> Maybe Type -> TcM ([ParamInfo], [ParamInfo])
headParamInfos maybeKindScheme params maybeResultKind =
  case maybeKindScheme of
    Just {} -> typeDeclParamInfos maybeKindScheme params
    Nothing -> do
      kindParams <- implicitKindParams params (maybe [] freeTypeVars maybeResultKind)
      paramInfos <- makeParamEnvWith (paramKindEnv kindParams) params
      pure (kindParams, paramInfos)

-- | The parameters of the header of an associated family. A class
-- parameter that the family uses only in a kind is a kind variable of the
-- family, as in GHC. In @class PPointed a where type Point :: a@, the
-- family @Point@ has the kind @forall a. a@. Each use instantiates @a@ again,
-- and the instance @type Point = 'Zero@ of @PPointed Nat@ gets @a = Nat@.
-- The kind of the variable is the kind of the class parameter.
associatedFamilyParamInfos :: Map Text TcType -> [Text] -> Maybe TypeScheme -> [TyVarBinder] -> Maybe Type -> TcM ([ParamInfo], [ParamInfo])
associatedFamilyParamInfos sharedKinds classKindNames maybeKindScheme params maybeResultKind =
  case maybeKindScheme of
    Just {} -> typeDeclParamInfos maybeKindScheme params
    Nothing -> do
      -- Each kind variable of the parameter kinds and of the result kind is
      -- one variable, as in GHC. In @type Fmap (x :: a -> b) (y :: f a) ::
      -- f b@, the two occurrences of @a@ are one variable. A class
      -- parameter in a kind, as @f@, has the kind of the class parameter.
      -- A kind variable of the class head is not a new variable: the
      -- kinds of the class parameters already give it.
      kindParams <-
        filter (\param -> paramName param `notElem` classKindNames || Map.member (paramName param) sharedKinds)
          <$> implicitKindParams params (maybe [] freeTypeVars maybeResultKind)
      forM_ kindParams $ \param ->
        forM_ (Map.lookup (paramName param) sharedKinds) (unifyKinds (paramKind param))
      paramInfos <- makeParamEnvWith (paramKindEnv kindParams) params
      pure (kindParams, paramInfos)

paramKindEnv :: [ParamInfo] -> TvKindEnv
paramKindEnv kindParams = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- kindParams]

-- | The kind variables that the binder kinds and the extra names mention,
-- without the binders themselves.
implicitKindParams :: [TyVarBinder] -> [Text] -> TcM [ParamInfo]
implicitKindParams binders extraNames = mapM makeImplicitParam implicitNames
  where
    explicitNames = map tyVarBinderName binders
    implicitNames = nub (concatMap (maybe [] freeTypeVars . tyVarBinderKind) binders <> extraNames) \\ explicitNames
    makeImplicitParam name = do
      rawTyVar <- freshSkolemTv name
      kind <- freshKindMeta
      pure
        ParamInfo
          { paramName = name,
            paramTyVar = setTyVarKind kind rawTyVar,
            paramKind = kind
          }

dataDeclParamInfos :: Maybe TypeScheme -> DataDecl -> TcM ([ParamInfo], [ParamInfo])
dataDeclParamInfos maybeKindScheme declaration =
  headParamInfos maybeKindScheme (binderHeadParams (dataDeclHead declaration)) (dataDeclKind declaration)

registerDataDeclHeader :: Maybe TypeScheme -> DataDecl -> TcM ()
registerDataDeclHeader maybeKindScheme dd = do
  let tyBinder = binderHeadName (dataDeclHead dd)
      tyName = unqualifiedNameText tyBinder
      arity = dataDeclArity dd
  (declaredKindParams, declaredParamInfos) <- dataDeclParamInfos maybeKindScheme dd
  -- A kind variable of an open head is a kind meta-variable until the
  -- declaration group is complete, as in 'registerTypeFamilyDeclHeaderWith'.
  openKinds <-
    if isNothing maybeKindScheme && hasOpenKindVariables dd
      then mapM openKindVariable declaredKindParams
      else pure []
  let openSubstitution = Map.fromList openKinds
      kindParams = [param | param <- declaredKindParams, tvUnique (paramTyVar param) `Map.notMember` openSubstitution]
      openParam param =
        let kind = applySubst openSubstitution (paramKind param)
         in param {paramTyVar = setTyVarKind kind (paramTyVar param), paramKind = kind}
      paramInfos = map openParam declaredParamInfos
      kindEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- kindParams]
  -- An inline kind can quantify its own variables, as in
  -- @data T :: forall r. TYPE r -> Type where@. These variables are kind
  -- parameters too, as in a standalone kind signature.
  (nestedTyVars, inlineMarks, inferredKind) <- inlineDeclaredKind kindEnv paramInfos (dataDeclKind dd)
  tc <- mkDeclaredTyCon tyBinder tyName arity
  -- Without a signature, a parameter that a later parameter kind uses is a
  -- visible dependent binder: @data P (s :: Type) (t :: s -> Type)@ has
  -- the kind @forall s -> (s -> Type) -> Type@, as in GHC.
  dependent <- case maybeKindScheme of
    Just _ -> pure []
    Nothing -> dependentParams paramInfos inferredKind
  let declaredKind = maybe inferredKind typeSchemeBody maybeKindScheme
      kindTyVars = map paramTyVar kindParams <> maybe nestedTyVars (const []) maybeKindScheme <> map snd dependent
  storeTyConInfo
    TyConInfo
      { tciName = tyName,
        tciArity = arity,
        tciTyCon = tc,
        tciKindScheme = headerKindScheme maybeKindScheme kindTyVars (maybe (map (uncurry visibleDependentPred) dependent <> inlineMarks) visibleDependentMarks maybeKindScheme) declaredKind,
        tciFlavor = DataTyCon,
        tciTypeSynonym = Nothing,
        tciInjectivity = Nothing
      }
  -- The parameter kinds stay open until the constructor fields of the whole
  -- declaration group are checked; 'defaultGlobalKindMetas' closes them.
  pure ()

-- | Whether the declaration group infers the kind variables that the head
-- of a data type names. The head leaves the kind of a parameter open, thus
-- the kind of the type is not complete. As for a closed family, that
-- parameter must not get a rigid variable of one declaration of the group.
--
-- A constructor with Haskell 98 syntax can name a kind variable of the head.
-- The variable is then rigid. The variables of the head do not scope over a
-- constructor with GADT syntax.
hasOpenKindVariables :: DataDecl -> Bool
hasOpenKindVariables declaration =
  any (isNothing . tyVarBinderKind) (binderHeadParams (dataDeclHead declaration))
    && isNothing (dataDeclKind declaration)
    && not (null (dataDeclConstructors declaration))
    && all (isGadtCon . peelDataConSourceSpan) (dataDeclConstructors declaration)
  where
    isGadtCon constructor =
      case constructor of
        GadtCon {} -> True
        _ -> False

-- | The parameters, by position, that a later parameter kind or the result
-- kind uses.
dependentParams :: [ParamInfo] -> TcType -> TcM [(Int, TyVarId)]
dependentParams paramInfos kind = do
  let laterKinds = drop 1 (takeVisibleArgumentKinds (length paramInfos) kind)
      resultKind = snd (splitKindArrows (length paramInfos) kind)
  laterKinds' <- mapM zonkKind laterKinds
  resultKind' <- zonkKind resultKind
  pure
    [ (position, tyVar)
    | (position, param) <- zip [0 ..] paramInfos,
      let tyVar = paramTyVar param,
      any (typeMentionsTyVar tyVar) (drop position laterKinds' <> [resultKind'])
    ]

-- | Register a newtype declaration's type constructor and representation
-- constructor.  Newtype erasure/coercion semantics are handled elsewhere; at
-- this stage the type checker only needs the source-level names and types.
registerNewtypeDeclHeader :: Maybe TypeScheme -> NewtypeDecl -> TcM ()
registerNewtypeDeclHeader maybeKindScheme nd = do
  let tyBinder = binderHeadName (newtypeDeclHead nd)
      tyName = unqualifiedNameText tyBinder
      params = binderHeadParams (newtypeDeclHead nd)
      arity = newtypeDeclArity nd
  (kindParams, paramInfos) <- headParamInfos maybeKindScheme params (newtypeDeclKind nd)
  -- Without a kind signature, the result kind is the kind of the field.
  -- An UnliftedNewtypes field gives an unlifted result kind.
  -- 'registerNewtypeConstructor' unifies this meta with the field kind.
  inferredKind <- case newtypeDeclKind nd of
    Nothing -> do
      resultKind <- freshKindMeta
      pure (foldr (KFun . paramKind) resultKind paramInfos)
    Just _ -> tyConKindFromParamsWith (paramKindEnv kindParams) paramInfos (newtypeDeclKind nd)
  -- See 'registerDataDeclHeader' for the variables of an inline kind.
  let (nestedTyVars, nestedMarks, inferredKind') = prenexKindForallsFrom 0 inferredKind
  tc <- mkDeclaredTyCon tyBinder tyName arity
  -- As for a data type, a parameter that a later parameter kind uses is a
  -- visible dependent binder: @newtype N (t :: K) (m :: M t)@ has the kind
  -- @forall t -> M t -> Type@.
  dependent <- case maybeKindScheme of
    Just _ -> pure []
    Nothing -> dependentParams paramInfos inferredKind'
  let declaredKind = maybe inferredKind' typeSchemeBody maybeKindScheme
      kindTyVars = map paramTyVar kindParams <> maybe nestedTyVars (const []) maybeKindScheme <> map snd dependent
  storeTyConInfo
    TyConInfo
      { tciName = tyName,
        tciArity = arity,
        tciTyCon = tc,
        tciKindScheme = headerKindScheme maybeKindScheme kindTyVars (maybe (map (uncurry visibleDependentPred) dependent <> nestedMarks) visibleDependentMarks maybeKindScheme) declaredKind,
        tciFlavor = NewtypeTyCon,
        tciTypeSynonym = Nothing,
        tciInjectivity = Nothing
      }
  -- The parameter kinds stay open until the constructor fields of the whole
  -- declaration group are checked; 'defaultGlobalKindMetas' closes them.
  pure ()

registerTypeSynonymHeader :: Maybe TypeScheme -> TypeSynDecl -> TcM ()
registerTypeSynonymHeader maybeKindScheme typeSynDecl = do
  let tyBinder = binderHeadName (typeSynHead typeSynDecl)
      tyName = unqualifiedNameText tyBinder
      params = visibleHeadParams (binderHeadParams (typeSynHead typeSynDecl))
      arity = length params
  -- A kind variable that a binder mentions, as @k@ in @type Arity (ty ::
  -- k) = Arity' k@, is one variable of the synonym kind. Each mention of
  -- it is the same variable, and the body can use it as a type.
  (_, paramInfos) <- headParamInfos maybeKindScheme params Nothing
  inferredResultKind <- freshKindMeta
  let inferredKind = foldr (KFun . paramKind) inferredResultKind paramInfos
  tyCon <- mkDeclaredTyCon tyBinder tyName arity
  -- Without a signature, a parameter that a later parameter kind uses is a
  -- visible dependent binder, as for a data type (see
  -- 'registerDataDeclHeader'). In @type Res (name :: Name) (ks :: Params
  -- name) (args :: Args name ks)@, each use of @Res@ gives @name@ and @ks@
  -- their arguments.
  dependent <- case maybeKindScheme of
    Just _ -> pure []
    Nothing -> dependentParams paramInfos inferredKind
  let declaredKindScheme = fromMaybe (specifiedScheme (map snd dependent) (map (uncurry visibleDependentPred) dependent) inferredKind) maybeKindScheme
  let synonym = TypeSynonymInfo (map paramTyVar paramInfos) Nothing
  storeTyConInfo
    TyConInfo
      { tciName = tyName,
        tciArity = arity,
        tciTyCon = tyCon,
        tciKindScheme = declaredKindScheme,
        tciFlavor = SynonymTyCon,
        tciTypeSynonym = Just synonym,
        tciInjectivity = Nothing
      }

registerTypeSynonymBody :: Decl -> TcM ()
registerTypeSynonymBody (DeclSourceSpan _ inner) = registerTypeSynonymBody inner
registerTypeSynonymBody (DeclTc _ inner) = registerTypeSynonymBody inner
registerTypeSynonymBody (DeclError _ inner) = registerTypeSynonymBody inner
registerTypeSynonymBody (DeclTypeSyn typeSynDecl) = do
  let tyBinder = binderHeadName (typeSynHead typeSynDecl)
      tyName = unqualifiedNameText tyBinder
  maybeInfo <- lookupDeclaredTyCon tyBinder
  case maybeInfo of
    Just info
      | Just synonym <- tciTypeSynonym info -> do
          let params = tsiParams synonym
              tvEnv = synonymBodyScope (tciKindScheme info) (binderHeadParams (typeSynHead typeSynDecl)) params
          (body, _) <- convertSurfaceTypeWithKinds tvEnv (typeSynBody typeSynDecl)
          replaceTyConEnvPermanent (info {tciTypeSynonym = Just (synonym {tsiBody = Just body})})
    _ -> missingTypeInfo ("type synonym " <> T.unpack tyName)
registerTypeSynonymBody _ = pure ()

-- | The type variables that the body of a synonym can use: the
-- parameters, the kind variables that the parameter kinds mention, and
-- the invisible binders of the head. A parameter hides a kind variable of
-- the same name.
synonymBodyScope :: TypeScheme -> [TyVarBinder] -> [TyVarId] -> TvKindEnv
synonymBodyScope kindScheme binders params =
  Map.fromList ([(tvName variable, (variable, tvKind variable)) | variable <- kindVariables <> params] <> invisible)
  where
    kindVariables = uniqueKindVariables (concatMap (freeKindVariables . tvKind) params)
    invisible = [(name, (variable, tvKind variable)) | (name, variable) <- invisibleHeadBinders kindScheme binders]

-- | The parameters of a type family head. An invisible binder, as @k@
-- in @type family Sing \@k :: k -> Type@, names a specified variable of
-- the standalone kind signature and is not a parameter.
typeFamilyVisibleParams :: TypeFamilyDecl -> [TyVarBinder]
typeFamilyVisibleParams = visibleHeadParams . typeFamilyDeclParams

-- | Each invisible binder of a declaration head names the next specified
-- variable of the standalone kind signature, as in GHC. In @type TyCon1
-- :: (k1 -> k2) -> (k1 ~> k2)@ and @type TyCon1 \@a \@b = ...@, the name
-- @a@ is @k1@ and @b@ is @k2@.
invisibleHeadBinders :: TypeScheme -> [TyVarBinder] -> [(Text, TyVarId)]
invisibleHeadBinders (Scheme _ specified _ _) binders =
  zip [tyVarBinderName binder | binder <- binders, tyVarBinderVisibility binder == TyVarBInvisible] specified

checkTypeSynonymBody :: Decl -> TcM ()
checkTypeSynonymBody (DeclSourceSpan _ inner) = checkTypeSynonymBody inner
checkTypeSynonymBody (DeclTc _ inner) = checkTypeSynonymBody inner
checkTypeSynonymBody (DeclError _ inner) = checkTypeSynonymBody inner
checkTypeSynonymBody (DeclTypeSyn typeSynDecl) = do
  let tyBinder = binderHeadName (typeSynHead typeSynDecl)
      tyName = unqualifiedNameText tyBinder
  maybeInfo <- lookupDeclaredTyCon tyBinder
  case maybeInfo of
    Just info
      | Just synonym <- tciTypeSynonym info -> do
          let params = tsiParams synonym
              tvEnv = synonymBodyScope (tciKindScheme info) (binderHeadParams (typeSynHead typeSynDecl)) params
              resultKind = typeResultKind (length params) (typeSchemeBody (tciKindScheme info))
          (body, bodyKind) <- convertSurfaceTypeWithKinds tvEnv (typeSynBody typeSynDecl)
          unifyKindsAt (surfaceTypeSpan (typeSynBody typeSynDecl)) resultKind bodyKind
          -- The stored body must name the kind variables of the synonym's
          -- own kind scheme, so that each expansion instantiates them
          -- afresh. A kind annotation in the body leaves kind metas
          -- behind ('TKindSig'); the declared kind has just fixed them, so
          -- this conversion replaces the one 'registerTypeSynonymBody'
          -- stored for the forward references of the group.
          body' <- zonkType body
          replaceTyConEnvPermanent (info {tciTypeSynonym = Just (synonym {tsiBody = Just body'})})
    _ -> missingTypeInfo ("type synonym " <> T.unpack tyName)
checkTypeSynonymBody _ = pure ()

typeResultKind :: Int -> TcType -> TcType
typeResultKind remaining kind
  | remaining <= 0 = kind
typeResultKind remaining (KFun _ result) = typeResultKind (remaining - 1) result
typeResultKind _ kind = kind
