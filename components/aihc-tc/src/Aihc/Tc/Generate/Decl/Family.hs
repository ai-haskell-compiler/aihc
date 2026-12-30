{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The registration of data family instances and type family equations.
module Aihc.Tc.Generate.Decl.Family
  ( registerDataFamilyInstance,
    registerClosedTypeFamilyEquations,
    registerTypeFamilyInstance,
    typeFamilyInstEquation,
    registerTypeFamilyEquationWith,
    checkTypeFamilyEquation,
    tcTypeMetas,
    tyConKindMetas,
  )
where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Deriving.Context (typeTyVars)
import Aihc.Tc.Env (DataFamilyInstanceInfo (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), dataFamilyAxiomKey, dataFamilyAxiomName, dataFamilyRepresentationName, typeFamilyAxiomKey, typeFamilyAxiomName)
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.FamilyOverlap (FamilyInstance (..))
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Generate.Decl.Common (TcBindingResult (..), closeKindVariables, dataConNames, dataFamilyInstanceTag, freeKindVariables, hasExplicitKindArguments, resolvedTypeKey, sourceTypeFamilyAxiomName, sourceTypeKey, typeFamilyHeadName, uniqueKindVariables)
import Aihc.Tc.Generate.Decl.KindScheme (generalizeTyVarKinds, splitKindArrows)
import Aihc.Tc.Generate.Decl.Header (dependentParams)
import Aihc.Tc.Generate.Decl.DataCon (checkedDataConInfos, registerDataConWithResult, registerRecordSelectors)
import Aihc.Tc.Kind (ParamInfo (..), checkSurfaceType, convertSurfaceTypeWithKinds, freeTypeVars, freshKindMeta, makeParamEnv, expandTcTypeSynonyms, tcTypeKind, tyConKindFromParams, unifyKinds, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( noSourceSpan,
    DataFamilyInst (..),
    NameType (..),
    TyVarBinder (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeFamilyEq (..),
    TypeFamilyInst (..),
    UnqualifiedName (..),
    mkUnqualifiedName,
  )
import Aihc.Tc.Types
import Aihc.Tc.Validity (checkFamilyEquationPatterns, checkInjectiveEquation, checkRepeatedFamilyInstance)
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (filterM, forM, forM_, unless, when, (<=<))
import Data.List (find, mapAccumL, nub, nubBy, partition, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

registerDataFamilyInstance :: (Text, Text) -> DataFamilyInst -> TcM [TcBindingResult]
registerDataFamilyInstance (packageName, moduleName') familyInst = do
  (kindParams, writtenParams) <- dataFamilyInstanceParams familyInst
  let tvEnv =
        Map.fromList
          [ (paramName param, (paramTyVar param, paramKind param))
          | param <- kindParams <> writtenParams
          ]
  constructorNames <- concat <$> mapM dataConNames (dataFamilyInstConstructors familyInst)
  kinds <- getKinds
  familyType <- checkSurfaceType tvEnv (dataFamilyInstHead familyInst) (typeKind kinds)
  let instanceTag = dataFamilyInstanceTag (packageName, moduleName') familyInst constructorNames
  case familyType of
    TcTyCon familyTyCon _ -> do
      maybeFamilyInfo <- lookupTyConByIdentity familyTyCon
      case maybeFamilyInfo of
        Just familyInfo
          | tciFlavor familyInfo == DataFamilyTyCon -> do
              -- The head variables do not scope over a GADT constructor
              -- signature. Thus, the @x@ of @Cons :: Sing x -> Sing (x ': xs)@
              -- is a new variable, also in @data instance Sing (x :: [k])@.
              let headParams = kindParams <> writtenParams
              bindings <- mapM (registerDataConWithResult (dataFamilyInstIsNewtype familyInst) (map paramName headParams) headParams familyType) (dataFamilyInstConstructors familyInst)
              -- Under PolyKinds the head and the fields can leave the kind
              -- of a parameter open, as @b@ in @Vector (Const a b)@. GHC
              -- quantifies such a kind for each instance, so the instance,
              -- its constructors, and its representation type constructor
              -- are kind-polymorphic. Without PolyKinds the open kinds
              -- default to 'Type' later.
              polyKinds <- isPolyKindOrigin (packageName, moduleName')
              when polyKinds (generalizeTyVarKinds (map paramTyVar writtenParams))
              -- The kind of a parameter can use a later parameter, as the
              -- @k@ of @P (a :: k) k@. The representation type constructor
              -- then takes @k@ first, as a visible dependent binder, as in
              -- GHC.
              paramInfos <- kindOrderedParams writtenParams
              representationKind <- tyConKindFromParams paramInfos (dataFamilyInstKind familyInst) >>= zonkKind
              dependent <- dependentParams paramInfos representationKind
              -- A kind variable that the head names, as the @k@ of
              -- @Sing (x :: [k])@, is a kind variable of the representation
              -- type constructor, and not one of its type parameters.
              let representationKindVariables =
                    filter
                      (\variable -> tvUnique variable `notElem` map (tvUnique . paramTyVar) paramInfos)
                      ( uniqueKindVariables
                          ( map paramTyVar kindParams
                              <> if polyKinds then freeKindVariables representationKind else []
                          )
                      )
                  familyName = tciName familyInfo
                  representationName = dataFamilyRepresentationName familyName instanceTag
                  representationTyCon =
                    mkTyConWithOrigin
                      (PackageId packageName)
                      moduleName'
                      representationName
                      (length paramInfos)
                  axiomName = dataFamilyAxiomName familyName instanceTag
                  representationInfo =
                    TyConInfo
                      { tciName = representationName,
                        tciArity = length paramInfos,
                        tciTyCon = representationTyCon,
                        tciKindScheme = Scheme representationKindVariables (map snd dependent) (map (uncurry visibleDependentPred) dependent) representationKind,
                        tciFlavor = DataTyCon,
                        tciTypeSynonym = Nothing,
                        tciInjectivity = Nothing
                      }
                  instanceWith constructors =
                    DataFamilyInstanceInfo
                      { dfiiFamilyName = familyName,
                        dfiiFamilyType = familyType,
                        dfiiTyVars = map paramTyVar paramInfos,
                        dfiiRepresentationTyCon = representationTyCon,
                        dfiiAxiomName = axiomName,
                        dfiiConstructorNames = constructorNames,
                        dfiiConstructors = constructors,
                        dfiiIsNewtype = dataFamilyInstIsNewtype familyInst
                      }
              -- Two instances without constructors and with the same head
              -- have the same names. The check of the settled instances takes
              -- each name one time, thus it cannot find them.
              known <- Map.lookup (dataFamilyAxiomKey (instanceWith [])) <$> getDataFamilyInstanceMap
              repeated <- checkRepeatedFamilyInstance (map DataFamilyInstance (maybeToList known)) (DataFamilyInstance (instanceWith []))
              if repeated
                then pure []
                else do
                  extendTyConEnvPermanent representationInfo
                  -- The constructors belong to the module of the instance, which
                  -- the representation type constructor names.
                  constructors <- concat <$> mapM (checkedDataConInfos (dataFamilyInstIsNewtype familyInst) representationTyCon) (dataFamilyInstConstructors familyInst)
                  addDataFamilyInstance (instanceWith constructors)
                  selectorBindings <- registerRecordSelectors (packageName, moduleName') (dataFamilyInstConstructors familyInst) constructors
                  pure (bindings <> selectorBindings)
        _ -> do
          emitError Nothing (OtherError ("data-family instance head does not name a data family: " <> T.unpack (tyConName familyTyCon)))
          pure []
    _ -> do
      emitError Nothing (OtherError ("invalid data-family instance head: " <> show familyType))
      pure []

-- | Put each parameter after the parameters that its kind uses. The other
-- parameters keep their order.
kindOrderedParams :: [ParamInfo] -> TcM [ParamInfo]
kindOrderedParams params = do
  kinds <- mapM (zonkKind . paramKind) params
  let uses param kind =
        [ tvUnique (paramTyVar other)
        | other <- params,
          tvUnique (paramTyVar other) /= tvUnique (paramTyVar param),
          typeMentionsTyVar (paramTyVar other) kind
        ]
  pure (place [] [(param, uses param kind) | (param, kind) <- zip params kinds])
  where
    place placed pending =
      case break (all (`elem` map (tvUnique . paramTyVar) placed) . snd) pending of
        (_, []) -> placed <> map fst pending
        (before, (param, _) : after) -> place (placed <> [param]) (before <> after)

-- | The kind variables and the type parameters of a data-family instance.
-- An implicit variable that occurs only in the kind annotations of the head
-- is a kind variable. Thus, @data instance Sing (x :: [k])@ has the kind
-- variable @k@ and the type parameter @x@.
dataFamilyInstanceParams :: DataFamilyInst -> TcM ([ParamInfo], [ParamInfo])
dataFamilyInstanceParams familyInst = do
  explicitParams <- makeParamEnv (dataFamilyInstForall familyInst)
  let explicitNames = map paramName explicitParams
      implicitNames = freeTypeVars (dataFamilyInstHead familyInst) \\ explicitNames
      typeLevelNames = typeLevelVars (dataFamilyInstHead familyInst)
      (implicitTypeNames, implicitKindNames) = partition (`elem` typeLevelNames) implicitNames
  kindParams <- mapM makeImplicitParam implicitKindNames
  implicitParams <- mapM makeImplicitParam implicitTypeNames
  pure (kindParams, explicitParams <> implicitParams)
  where
    -- The variables of a type outside of its kind annotations.
    typeLevelVars ty =
      case ty of
        TKindSig inner _ -> typeLevelVars inner
        TVar name -> [unqualifiedNameText name]
        TApp function argument -> typeLevelVars function <> typeLevelVars argument
        TTypeApp function argument -> typeLevelVars function <> typeLevelVars argument
        TParen inner -> typeLevelVars inner
        TSourceSpan _ inner -> typeLevelVars inner
        -- The other forms do not occur in an instance head, or they cannot
        -- have a kind annotation. All of their variables are type parameters.
        _ -> freeTypeVars ty
    makeImplicitParam name = do
      rawTyVar <- freshSkolemTv name
      kind <- freshKindMeta
      pure
        ParamInfo
          { paramName = name,
            paramTyVar = setTyVarKind kind rawTyVar,
            paramKind = kind
          }

registerClosedTypeFamilyEquations :: (Text, Text) -> TypeFamilyDecl -> TcM [TcBindingResult]
registerClosedTypeFamilyEquations origin familyDecl =
  case typeFamilyDeclEquations familyDecl of
    Nothing -> pure []
    Just equations -> do
      -- The header binders do not scope over the equations, as in GHC:
      -- @type family Zip (a :: Type -> Type) b where Zip (Pair a) b = ...@
      -- binds a new @a@ of kind 'Type' in its equation.
      mapM_ (registerTypeFamilyEquation origin True []) equations
      forM_ (typeFamilyHeadName (typeFamilyDeclHead familyDecl) >>= resolvedTypeKey) zonkFamilyEquations
      pure []

-- | Zonk the stored equations of a closed family. A later equation can give
-- the kind of a parameter that an earlier equation leaves open. In @type
-- family MulK k1 k2 where { MulK k k = k; MulK Rat _ = Rat }@, only the
-- second equation gives the kind of @k@. A kind of the same declaration
-- group can use the family before the group gets its default kinds. The
-- match of an equation reads the kinds of its variables, thus they must be
-- up to date.
zonkFamilyEquations :: GlobalName -> TcM ()
zonkFamilyEquations key = do
  family <- getsDeclarations (Map.lookup key . tcsGlobalTyCons)
  forM_ family $ \info -> do
    equations <- getTypeFamilyEquations (tciTyCon info)
    zonked <- traverse zonkEquation equations
    modifyDeclarations (updateTypeFamilyInstances zonked)
  where
    zonkEquation equation = do
      variables <- forM (tfiiTyVars equation) $ \variable -> (`setTyVarKind` variable) <$> zonkKind (tvKind variable)
      left <- zonkType (tfiiLeft equation)
      right <- zonkType (tfiiRight equation)
      pure equation {tfiiTyVars = variables, tfiiLeft = left, tfiiRight = right}

-- | Bind each open kind meta-variable at a result kind variable of the
-- family to that variable. A kind variable that only the result kind of
-- the family mentions gets its value from the right side, when the right
-- side gives one. When the right side leaves it open, the equation is
-- polymorphic in it, as in GHC: @type instance Same NP = NP@, with @Same
-- :: ((k1 -> Type) -> l1 -> Type) -> (k2 -> Type) -> l2 -> Type@, is
-- @Same \@k1 \@[k1] \@k2 \@[k2] NP = NP \@k2@. Without the binding, the open
-- kind defaults to 'Type', and the equation only holds at @NP \@Type@.
-- A representation is not bound here: it defaults to lifted, as GHC
-- defaults it.
--
-- A left side with explicit kind arguments, as the nullary @F@ of @type
-- instance F = C@ for @type family F :: k -> Constraint@, already names
-- each kind variable of the family by its own kind argument. That
-- argument is generalized with the other variables of the equation.
bindOpenResultKindVariables :: TcType -> TcType -> TcM ()
bindOpenResultKindVariables lhs _
  | hasExplicitKindArguments lhs = pure ()
bindOpenResultKindVariables lhs lhsKind =
  forM_ (headTyCon lhs) $ \familyTyCon -> do
    maybeFamilyInfo <- lookupTyConByIdentity familyTyCon
    case maybeFamilyInfo of
      Just familyInfo
        | tciFlavor familyInfo == TypeFamilyTyCon,
          ForAll variables _ body <- tciKindScheme familyInfo -> do
            kinds <- getKinds
            kind <- zonkKind lhsKind
            let (parameters, result) = splitKindArrows (tyConArity (tciTyCon familyInfo)) body
                parameterVariables = map tvUnique (concatMap freeKindVariables parameters)
                candidates =
                  [ variable
                  | variable <- freeKindVariables result,
                    tvUnique variable `elem` map tvUnique variables,
                    tvUnique variable `notElem` parameterVariables
                  ]
            -- The kind of a variable from a result kind signature can still
            -- be a solved meta: @u@ in @(r :: (u -> Type, [u]))@ gets the
            -- kind 'Type' only from its uses.
            resultOnly <- filterM (\variable -> (`sameType` typeKind kinds) <$> zonkKind (tvKind variable)) candidates
            forM_ (matchTypes [result] [kind]) $ \values ->
              forM_ resultOnly $ \variable ->
                case Map.lookup (tvUnique variable) values of
                  Just (TcMetaTv meta) -> do
                    solution <- readMetaTv meta
                    when (isNothing solution) (writeMetaTv meta (TcTyVar variable))
                  _ -> pure ()
      _ -> pure ()

-- | Bind each open kind meta-variable that an equation gives a kind
-- variable of its family to that variable. While the equations of a closed
-- family infer its kind, the kind is monomorphic in the equations, as in
-- GHC. Each equation instantiates the kind of the family again, and
-- without this binding the result kind comes from the instance and not
-- from the family. @type family Snd (a :: (k1, k2)) where Snd '(x, y) = y@
-- then gets the kind @(k1, k2) -> k0@ and not @(k1, k2) -> k2@.
-- A meta that the equation solves stays as it is: the equation is at that
-- kind.
bindFamilyKindVariables :: TcType -> TcM ()
bindFamilyKindVariables lhs =
  forM_ (headTyCon lhs) $ \familyTyCon -> do
    maybeFamilyInfo <- lookupTyConByIdentity familyTyCon
    case maybeFamilyInfo of
      Just familyInfo
        | tciFlavor familyInfo == TypeFamilyTyCon,
          ForAll variables _ body <- tciKindScheme familyInfo -> do
            let (parameters, _) = splitKindArrows (tyConArity (tciTyCon familyInfo)) body
                arguments = take (length parameters) (familyApplicationArguments lhs)
                expanded = expandTcTypeSynonyms Set.empty <=< zonkKind
            -- The match does not look through a synonym. The kind @a ~> b@
            -- of a parameter must have the form of the kind of its argument.
            parameterKinds <- mapM expanded (zipWith const parameters arguments)
            argumentKinds <- mapM (expanded <=< tcTypeKind) arguments
            forM_ (matchTypes parameterKinds argumentKinds) $ \values ->
              forM_ variables $ \variable ->
                forM_ (Map.lookup (tvUnique variable) values) $ \value -> do
                  zonked <- zonkKind value
                  case zonked of
                    TcMetaTv meta -> do
                      solution <- readMetaTv meta
                      when (isNothing solution) $ do
                        -- The kind of the family variable can still be a
                        -- meta here. Both kinds are the same kind.
                        unifyKinds (tvKind variable) =<< readMetaTvKind meta
                        writeMetaTv meta (TcTyVar variable)
                    _ -> pure ()
      _ -> pure ()
  where
    familyApplicationArguments ty =
      case collectTypeApplications ty of
        (TcTyCon _ headArguments, arguments) -> headArguments <> arguments
        (_, arguments) -> arguments

registerTypeFamilyInstance :: (Text, Text) -> TypeFamilyInst -> TcM [TcBindingResult]
registerTypeFamilyInstance origin familyInst = do
  registerTypeFamilyEquation origin False (typeFamilyInstForall familyInst) (typeFamilyInstEquation familyInst)
  pure []

typeFamilyInstEquation :: TypeFamilyInst -> TypeFamilyEq
typeFamilyInstEquation familyInst =
  TypeFamilyEq
    { typeFamilyEqSourceSpan = noSourceSpan,
      typeFamilyEqForall = typeFamilyInstForall familyInst,
      typeFamilyEqHeadForm = typeFamilyInstHeadForm familyInst,
      typeFamilyEqLhs = typeFamilyInstLhs familyInst,
      typeFamilyEqRhs = typeFamilyInstRhs familyInst
    }

registerTypeFamilyEquation :: (Text, Text) -> Bool -> [TyVarBinder] -> TypeFamilyEq -> TcM ()
registerTypeFamilyEquation = registerTypeFamilyEquationIn []

-- | Register an equation whose variables can have kinds from an enclosing
-- scope, as the variables of an associated equation from the head of its
-- instance.
registerTypeFamilyEquationIn :: [TyVarId] -> (Text, Text) -> Bool -> [TyVarBinder] -> TypeFamilyEq -> TcM ()
registerTypeFamilyEquationIn = registerTypeFamilyEquationWith Nothing (const (pure ())) []

-- | 'registerTypeFamilyEquationIn' with one more check of the checked
-- equation, as the check of the class arguments of an associated equation.
-- An associated equation also gives the dictionary name of its instance.
registerTypeFamilyEquationWith :: Maybe Text -> (TypeFamilyInstanceInfo -> TcM ()) -> [(Text, TcType)] -> [TyVarId] -> (Text, Text) -> Bool -> [TyVarBinder] -> TypeFamilyEq -> TcM ()
registerTypeFamilyEquationWith maybeDictName extraCheck classArguments scopeKinds origin isClosed extraBinders equation =
  checkTypeFamilyEquationIn classArguments scopeKinds origin isClosed extraBinders equation >>= mapM_ (mapM_ register <=< distinctAxiomName)
  where
    register info = do
      extraCheck info
      unless isClosed (checkInjectiveEquation info)
      addTypeFamilyInstance info
    -- Open family instances can differ only in an invisible kind
    -- argument: @type instance MEmpty = 'EQ@ and @type instance MEmpty =
    -- 'Nothing@ for @type family MEmpty :: a@. Their left sides have the
    -- same source text, thus the same axiom name. When a different
    -- equation has the name already, the name also gets the key of the
    -- right side. Two associated equations can also have the same right
    -- side, thus an associated equation gets the name of the dictionary of
    -- its instance. 'sourceTypeFamilyAxiomNames' gives the two names in the
    -- order that a lookup tries them.
    --
    -- Two equations whose left sides overlap can conflict. The check
    -- 'checkOwnFamilyInstances' reports this after the kinds are settled.
    -- It takes each name one time. Thus, if different equations have all
    -- the names, the conflict with them is reported here, and the equation
    -- is not registered.
    distinctAxiomName info
      | isClosed = pure (Just info)
      | otherwise = do
          instances <- getTypeFamilyInstanceMap
          let named suffixes = info {tfiiAxiomName = T.intercalate "$" (tfiiAxiomName info : suffixes)}
              rightKey = sourceTypeKey origin (typeFamilyEqRhs equation)
              free candidate = maybe True (sameTypeFamilyEquation candidate) (Map.lookup (typeFamilyAxiomKey candidate) instances)
              names = map named ([] : [[dictName] | Just dictName <- [maybeDictName]] <> [maybe [] pure maybeDictName <> [rightKey]])
          case find free names of
            Just candidate -> pure (Just candidate)
            Nothing -> do
              let known = [OpenFamilyEquation earlier | name <- names, Just earlier <- [Map.lookup (typeFamilyAxiomKey name) instances]]
              repeated <- checkRepeatedFamilyInstance known (OpenFamilyEquation info)
              pure (if repeated then Nothing else Just info)

-- | Check one type family equation. The result is @Nothing@ when the
-- equation head does not name a type family.
checkTypeFamilyEquation :: (Text, Text) -> Bool -> [TyVarBinder] -> TypeFamilyEq -> TcM (Maybe TypeFamilyInstanceInfo)
checkTypeFamilyEquation = checkTypeFamilyEquationIn [] []

-- | Check an equation whose variables can be variables of an enclosing
-- scope, as the variables of an associated equation are the variables of
-- its instance head. A variable of the equation gets the kind of the
-- scope variable of the same name when the equation leaves its own kind
-- open.
--
-- The kind variables of the instance are not variables of the equation.
-- Thus each of them becomes a fresh kind meta-variable of the equation,
-- one for each kind variable, and the equation generalizes it. In
-- @instance HasLink ((arr :: a -> b) :> sub)@ of @servant@, the equation
-- @type MkLink (arr :> sub) _ = ...@ gets @arr :: k1 -> k2@. Without the
-- arrow, the equation also matches @MkLink (sym :> sub) a@ of the
-- instance for a 'Symbol'.
--
-- The class arguments are the head types of the instance with the names of
-- the class parameters.
checkTypeFamilyEquationIn :: [(Text, TcType)] -> [TyVarId] -> (Text, Text) -> Bool -> [TyVarBinder] -> TypeFamilyEq -> TcM (Maybe TypeFamilyInstanceInfo)
checkTypeFamilyEquationIn classArguments scopeTyVars (packageName, moduleName') isClosed extraBinders equation = do
  paramInfos <- typeFamilyEquationParams extraBinders equation
  let shared =
        [ (scopeTyVar, param)
        | scopeTyVar <- scopeTyVars,
          param <- paramInfos,
          paramName param == tvName scopeTyVar
        ]
  sharedKinds <- forM shared $ \(scopeTyVar, param) -> (,) <$> zonkKind (tvKind scopeTyVar) <*> zonkKind (paramKind param)
  let openKinds =
        [ scopeKind
        | (scopeKind, ownKind) <- sharedKinds,
          TcMetaTv {} <- [ownKind],
          null (collectMetaVars scopeKind)
        ]
      scopeKindVariables = nubBy (\left right -> tvUnique left == tvUnique right) (concatMap typeTyVars openKinds)
  kindMetas <- forM scopeKindVariables $ \variable -> (,) (tvUnique variable) <$> freshKindMeta
  let kindSubstitution = Map.fromList kindMetas
  forM_ sharedKinds $ \(scopeKind, ownKind) ->
    case ownKind of
      TcMetaTv {}
        | null (collectMetaVars scopeKind) -> unifyKinds (applySubst kindSubstitution scopeKind) ownKind
      _ -> pure ()
  -- A wildcard on the left is a variable of the equation, and its kind is
  -- a fresh kind variable, as for a named variable. Without a name, the
  -- conversion gives a wildcard the kind @TYPE r@ of a partial signature.
  -- Then, in @Defined (f _) = Defined f@ with PolyKinds, @_@ gets the kind
  -- 'Type', and the equation does not match @Defined (T 'True)@. Thus each
  -- wildcard gets a name that source text cannot give.
  let (namedLhs, wildcardNames) = nameFamilyPatternWildcards (typeFamilyEqLhs equation)
  wildcardParams <- forM wildcardNames $ \name -> do
    rawTyVar <- freshSkolemTv "_"
    kind <- freshKindMeta
    pure (name, ParamInfo {paramName = "_", paramTyVar = setTyVarKind kind rawTyVar, paramKind = kind})
  let tvEnv =
        Map.fromList
          ( [ (paramName param, (paramTyVar param, paramKind param))
            | param <- paramInfos
            ]
              <> [(name, (paramTyVar param, paramKind param)) | (name, param) <- wildcardParams]
          )
  (rawLhs, lhsKind) <- convertSurfaceTypeWithKinds tvEnv namedLhs
  headParams <- bindClassKinds paramInfos rawLhs
  -- A family kind that still has metas is a kind that its equations
  -- infer. Read it before the right side can solve these metas.
  inferredKindMetas <- maybe (pure []) tyConKindMetas (headTyCon rawLhs)
  rawRhs <- checkSurfaceType tvEnv (typeFamilyEqRhs equation) =<< zonkKind lhsKind
  when (isClosed && not (null inferredKindMetas)) (bindFamilyKindVariables rawLhs)
  bindOpenResultKindVariables rawLhs lhsKind
  -- A wildcard on the left stands for an argument the equation does not
  -- name, which is a variable of the equation like any other: @Assert _
  -- errMsg = errMsg@ matches every @check@. It arrives as a meta, because
  -- only the parameter kind gave it its kind, so it is bound to a fresh
  -- variable here and joins the equation's own.
  -- A meta that the family kind still has is not a variable of this
  -- equation. Without PolyKinds, @type family HasSum f where HasSum V1 =
  -- 'False@ gives @f@ the kind @k0 -> Type@, with @k0@ from the kind of
  -- @V1@. Later, @k0@ defaults to 'Type', as GHC does.
  familyKindMetas <- maybe (pure []) tyConKindMetas (headTyCon rawLhs)
  metaParams <- bindWildcardParams familyKindMetas rawLhs
  lhs <- zonkType rawLhs
  rhs <- zonkType rawRhs
  checkFamilyEquationPatterns lhs
  -- A closed family's declared parameters are in scope for every
  -- equation, but an equation binds only the variables it mentions:
  -- @OrdCond 'LT lt _ _ = lt@ binds @lt@ and the wildcards, not @eq@ and
  -- @gt@. The System FC axiom is quantified exactly as the equation is,
  -- and it applies only when every binder is matched.
  let mentioned param = typeMentionsTyVar (paramTyVar param) lhs || typeMentionsTyVar (paramTyVar param) rhs
      allParamInfos = filter mentioned (paramInfos <> map snd wildcardParams <> metaParams <> headParams)
  case headTyCon lhs of
    Just familyTyCon -> do
      maybeFamilyInfo <- lookupTyConByIdentity familyTyCon
      case maybeFamilyInfo of
        Just familyInfo
          | tciFlavor familyInfo == TypeFamilyTyCon -> do
              existing <- getTypeFamilyInstances
              let familyName = tciName familyInfo
                  axiomName =
                    if isClosed
                      then typeFamilyAxiomName familyName (length existing)
                      else sourceTypeFamilyAxiomName (packageName, moduleName') (typeFamilyEqLhs equation)
                  instanceInfo =
                    TypeFamilyInstanceInfo
                      { tfiiFamilyName = familyName,
                        tfiiAxiomName = axiomName,
                        tfiiOrigin = (PackageId packageName, moduleName'),
                        tfiiTyVars = map paramTyVar allParamInfos,
                        tfiiLeft = lhs,
                        tfiiRight = rhs,
                        tfiiClosed = isClosed
                      }
              pure (Just instanceInfo)
        _ -> do
          emitError Nothing (OtherError ("type-family instance head does not name a type family: " <> T.unpack (tyConName familyTyCon)))
          pure Nothing
    Nothing -> do
      emitError Nothing (OtherError ("invalid type-family instance head: " <> show lhs))
      pure Nothing
  where
    -- A class parameter can be only a kind variable of the associated
    -- family. In @class Num a where type FromInteger (n :: Nat) :: a@, the
    -- left side @FromInteger n@ does not give @a@. The instance head gives
    -- it, as in GHC. A variable of the head that the equation does not name
    -- then becomes a variable of the equation.
    bindClassKinds paramInfos lhs =
      case (classArguments, lhs) of
        (_ : _, TcTyConApp familyTyCon kindArguments@(_ : _) _) -> do
          familyInfo <- lookupTyConByIdentity familyTyCon
          let variables = maybe [] ((\(ForAll binders _ _) -> binders) . tciKindScheme) familyInfo
              named = Map.fromList [(paramName param, TcTyVar (paramTyVar param)) | param <- paramInfos]
          bound <- forM (zip variables kindArguments) $ \(variable, kindArgument) -> do
            open <- zonkKind kindArgument
            case (open, lookup (tvName variable) classArguments) of
              (TcMetaTv _, Just headType) -> do
                zonked <- zonkType headType
                let headVariables = closeKindVariables (typeTyVars zonked)
                    renaming = Map.fromList [(tvUnique headVariable, param) | headVariable <- headVariables, Just param <- [Map.lookup (tvName headVariable) named]]
                unifyKinds open (applySubst renaming zonked)
                pure [ParamInfo {paramName = tvName headVariable, paramTyVar = headVariable, paramKind = tvKind headVariable} | headVariable <- headVariables, tvUnique headVariable `Map.notMember` renaming]
              _ -> pure []
          pure (nubBy (\left right -> tvUnique (paramTyVar left) == tvUnique (paramTyVar right)) (concat bound))
        _ -> pure []

-- | The left side of a family equation with each wildcard replaced by a
-- variable, and the names of these variables. A name has a space, thus no
-- variable of the source has it.
nameFamilyPatternWildcards :: Type -> (Type, [Text])
nameFamilyPatternWildcards ty0 =
  let (count, named) = go 0 ty0
   in (named, map wildcardName [0 .. count - 1])
  where
    wildcardName :: Int -> Text
    wildcardName index = T.pack ("_ wildcard " <> show index)
    go :: Int -> Type -> (Int, Type)
    go next ty =
      case ty of
        TWildcard -> (next + 1, TVar (mkUnqualifiedName NameVarId (wildcardName next)))
        TSourceSpan sp inner -> TSourceSpan sp <$> go next inner
        TApp f a -> two TApp f a
        -- A visible kind argument is not a pattern variable. Its wildcard
        -- stays a wildcard, and the kind check gives it a meta-variable of
        -- the kind of its binder. The other kinds of the left side can
        -- then solve it, as in GHC. In @type instance Apply \@_ \@_ FSym0
        -- x = F x@ with @FSym0 :: a ~> m a@, the second wildcard becomes
        -- @m a@. A rigid variable cannot be equal to @m a@, and the kind
        -- @m@ of the right side then stays open.
        TTypeApp f a -> (`TTypeApp` a) <$> go next f
        TInfix l name promotion r -> two (\l' r' -> TInfix l' name promotion r') l r
        TTuple name flavor promotion items -> TTuple name flavor promotion <$> many items
        TUnboxedSum items -> TUnboxedSum <$> many items
        TList name promotion items -> TList name promotion <$> many items
        TParen inner -> TParen <$> go next inner
        -- A kind signature names no wildcard of the pattern.
        TKindSig inner kind -> (`TKindSig` kind) <$> go next inner
        _ -> (next, ty)
      where
        two make l r =
          let (afterLeft, l') = go next l
              (afterRight, r') = go afterLeft r
           in (afterRight, make l' r')
        many = mapAccumL go next

-- | Bind every meta left in a family equation's left-hand side to a fresh
-- variable, and report those variables. Only a wildcard leaves one: every
-- other argument is a name the equation quantifies already.
bindWildcardParams :: [Unique] -> TcType -> TcM [ParamInfo]
bindWildcardParams excluded lhs = do
  zonked <- zonkType lhs
  mapM bindOne (filter (`notElem` excluded) (nub (tcTypeMetas zonked)))
  where
    bindOne unique = do
      kind <- zonkKind =<< readMetaTvKind unique
      tyVar <- freshSkolemTvOfKind "_" kind
      writeMetaTv unique (TcTyVar tyVar)
      pure
        ParamInfo
          { paramName = "_",
            paramTyVar = tyVar,
            paramKind = kind
          }

-- | The metas of a type, kind arguments included.
tcTypeMetas :: TcType -> [Unique]
tcTypeMetas ty =
  case ty of
    TcMetaTv unique -> [unique]
    -- A wildcard is a visible argument. The kind arguments of an
    -- application whose visible arguments do not give them are not
    -- wildcards: the kind generalization of the equation names them.
    TcKindedTyCon _ kindArguments -> concatMap tcTypeMetas kindArguments
    TcTyConApp _ _ arguments -> concatMap tcTypeMetas arguments
    _ -> foldMapTypeParts (const mempty) tcTypeMetas ty

-- | The metas that the kind of a type constructor still has.
tyConKindMetas :: TyCon -> TcM [Unique]
tyConKindMetas tyCon = do
  maybeInfo <- lookupTyConByIdentity tyCon
  case maybeInfo of
    Just info -> tcTypeMetas <$> zonkKind (typeSchemeBody (tciKindScheme info))
    Nothing -> pure []

typeFamilyEquationParams :: [TyVarBinder] -> TypeFamilyEq -> TcM [ParamInfo]
typeFamilyEquationParams extraBinders equation = do
  explicitParams <- makeParamEnv (extraBinders <> typeFamilyEqForall equation)
  let explicitNames = map paramName explicitParams
      implicitNames =
        nub (freeTypeVars (typeFamilyEqLhs equation) <> freeTypeVars (typeFamilyEqRhs equation)) \\ explicitNames
  implicitParams <- mapM makeImplicitParam implicitNames
  pure (explicitParams <> implicitParams)
  where
    makeImplicitParam name = do
      rawTyVar <- freshSkolemTv name
      kind <- freshKindMeta
      pure
        ParamInfo
          { paramName = name,
            paramTyVar = setTyVarKind kind rawTyVar,
            paramKind = kind
          }
