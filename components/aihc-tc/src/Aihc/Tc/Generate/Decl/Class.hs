{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | The registration of class and instance declarations.
module Aihc.Tc.Generate.Decl.Class
  ( registerClassDecl,
    registerInstanceDecl,
  )
where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Env (AssociatedTypeInfo (..), ClassInfo (..), FunDep (..), InstanceInfo (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.FunDep (checkInstanceFunDeps, classDependencyArguments)
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Generate.Decl.Common (TcBindingResult (..), allocateInstanceDictName, associatedDefaultAxiomName, bootInstanceDictName, checkInstanceHeadTypes, classDeclMethodNames, classDeclTypeFamilies, defaultMethodName, freeKindVariables, instanceDeclTypeFamilyInsts, makeInstanceTyVarEnv, missingTypeInfo, mkDeclaredTyCon, resolveInstanceTyVars, typeFamilyHeadName, typeFamilyInstName, uniqueKindVariables, unqualifiedNameSpan, valueDeclBinderName, visibleHeadParams)
import Aihc.Tc.Generate.Decl.KindScheme (headerKindScheme)
import Aihc.Tc.Generate.Decl.Header (implicitKindParams, invisibleHeadBinders, paramKindEnv, storeTyConInfo, typeFamilyVisibleParams)
import Aihc.Tc.Generate.Decl.Family (checkTypeFamilyEquation, registerTypeFamilyEquationWith, typeFamilyInstEquation)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeKindMetasExcept)
import Aihc.Tc.Kind (ParamInfo (..), TvKindEnv, floatResultQuantifiersFrom, sigmaRequiredSlots, checkSurfaceType, flattenSurfaceContext, freeTypeVars, freshKindMeta, instanceHeadArguments, makeParamEnvWith, splitSigma, surfaceContextToPreds, takeVisibleArgumentKinds, tcTypeKind, unifyKinds, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( SourceSpan,
    ClassDecl (..),
    ClassDeclItem (..),
    FunctionalDependency (..),
    InstanceDecl (..),
    InstanceOverlapPragma (..),
    Name (..),
    Pragma (..),
    PragmaType (..),
    TyVarBinder (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeFamilyInst (..),
    UnqualifiedName (..),
    knownSourceSpan,
    binderHeadName,
    binderHeadParams,
    instanceHeadName,
    nameText,
    peelClassDeclItemSourceSpan,
    tyVarBinderName,
  )
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.TypeScheme (schemeToType)
import Aihc.Tc.Types
import Aihc.Tc.Validity (checkAssociatedInstanceIndices, checkDefaultSignatureShape, checkInstanceTermination)
import Aihc.Tc.Zonk (zonkType)
import Control.Monad (filterM, forM, forM_, unless, when, zipWithM, zipWithM_)
import Data.List (elemIndex, find, nub, (\\))
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | A default method with several equations parses as one item per equation,
-- so the names are deduplicated: the class has one default per method.
classDeclDefaultMethodNames :: ClassDecl -> [Text]
classDeclDefaultMethodNames classDecl = nub (mapMaybe classItemDefaultMethodName (classDeclItems classDecl))

classItemDefaultMethodName :: ClassDeclItem -> Maybe Text
classItemDefaultMethodName item =
  case peelClassDeclItemSourceSpan item of
    ClassItemDefault _ valueDecl -> fst <$> valueDeclBinderName valueDecl
    _ -> Nothing

-- | Convert one source functional dependency into class parameter
-- positions, reporting every name that no class parameter binds. Such a
-- dependency has no positions to name, so it takes no part in solving.
checkClassFunDep :: Text -> [Text] -> FunctionalDependency -> TcM (Maybe FunDep)
checkClassFunDep className paramNames dependency = do
  forM_ unknown (emitError loc . FunDepUnknownTyVar className)
  pure (classFunDep paramNames dependency)
  where
    loc = knownSourceSpan (functionalDependencySourceSpan dependency)
    unknown =
      filter
        (`notElem` paramNames)
        (functionalDependencyDeterminers dependency <> functionalDependencyDetermined dependency)

-- | The class parameter positions that one source functional dependency
-- names.
classFunDep :: [Text] -> FunctionalDependency -> Maybe FunDep
classFunDep paramNames dependency =
  FunDep
    <$> traverse position (functionalDependencyDeterminers dependency)
    <*> traverse position (functionalDependencyDetermined dependency)
  where
    position name = elemIndex name paramNames

-- | Report a class whose superclasses lead back to the class, as GHC does
-- without UndecidableSuperClasses. The check follows the classes at the
-- head of each superclass constraint. Each class of a cycle is registered
-- after the classes before it, so the last class of the cycle finds it.
checkSuperClassCycle :: Maybe SourceSpan -> Text -> TyCon -> [TcType] -> TcM ()
checkSuperClassCycle loc className classTyCon superClassTypes = do
  undecidable <- tcUndecidableSuperClasses
  unless undecidable $ do
    cyclic <- reaches Set.empty (mapMaybe superClassHead superClassTypes)
    when cyclic $
      emitError loc (OtherError ("the superclasses of class " <> T.unpack className <> " contain a cycle (UndecidableSuperClasses permits it)"))
  where
    reaches _ [] = pure False
    reaches seen (tyCon : rest)
      | tyConKey tyCon == tyConKey classTyCon = pure True
      | Set.member (tyConKey tyCon) seen = reaches seen rest
      | otherwise = do
          info <- lookupClass tyCon
          let next = maybe [] (mapMaybe superClassHead . ciSuperClassTypes) info
          reaches (Set.insert (tyConKey tyCon) seen) (next <> rest)
    superClassHead ty =
      case fst (collectTypeApplications ty) of
        TcTyCon tyCon _ -> Just tyCon
        TcKindedTyCon tyCon _ -> Just tyCon
        _ -> Nothing

registerClassDecl :: (Text, Text) -> ClassDecl -> TcM [TcBindingResult]
registerClassDecl origin classDecl = do
  let classBinder = binderHeadName (classDeclHead classDecl)
      className = unqualifiedNameText classBinder
      headBinders = binderHeadParams (classDeclHead classDecl)
      -- An invisible binder of the head, as the @j@ of @class C \@j a@, is
      -- not a parameter (see 'invisibleHeadBinders').
      params = visibleHeadParams headBinders
  classTyCon <- mkDeclaredTyCon classBinder className (length params)
  -- A kind variable that only a binder annotation mentions, as @r@ in
  -- @class IsCode q (a :: TYPE r) c@, is a kind parameter of the class,
  -- the same as for a data declaration ('dataDeclParamInfos').
  --
  -- A standalone kind signature can bind a kind variable of the same name.
  -- The header registration gave the associated families the parameter
  -- kinds of the signature, so the class uses the variable of the
  -- signature. In @type C :: (k -> Type) -> Constraint@ and @class C (f ::
  -- k -> Type) where type R f :: k -> Type@, the @k@ of @f@ is the @k@ of
  -- the signature. A provisional kind with binders is the scheme of the
  -- signature (see 'convertStandaloneKindSignatures').
  provisional <- lookupTyConByIdentity classTyCon
  let signatureBinders = signatureKindBinders provisional
  -- The name of an invisible binder of the head is not an implicit kind
  -- parameter. It is a name of a variable of the signature.
  implicitParams <- map (signatureKindParam signatureBinders) <$> implicitBinderKindParams headBinders
  -- The kind variables of a standalone kind signature are parameters of
  -- the class in the order of the signature, also when no binder names
  -- them. In @type C :: forall kw kt. (kw -> Constraint) -> (kt -> kw) ->
  -- Constraint@ and @class C c w@, a method has the type @forall kw kt c
  -- w. ...@, and a visible type application gives @kw@ first, as in GHC.
  let signatureParams = case tciKindScheme <$> provisional of
        -- A visible dependent binder is a class parameter, not a kind
        -- parameter. An inferred binder, as @k@ in @forall {k}. [k] ->
        -- Constraint@, takes no visible type application.
        Just scheme@(ForAll binders _ _) ->
          [ ParamInfo (tvName binder) binder (tvKind binder)
          | binder <- binders,
            tvUnique binder `notElem` map (tvUnique . snd) (visibleDependentBinders scheme),
            tvUnique binder `notElem` map tvUnique (typeSchemeInferred scheme)
          ]
        Nothing -> []
      kindParams =
        signatureParams
          <> [param | param <- implicitParams, tvUnique (paramTyVar param) `notElem` map (tvUnique . paramTyVar) signatureParams]
  -- Each invisible binder of the head is a second name of a specified
  -- variable of the signature. The class uses this name.
  let invisibleEnv =
        Map.fromList
          [ (name, (variable, tvKind variable))
          | Just scheme <- [tciKindScheme <$> provisional],
            (name, variable) <- invisibleHeadBinders scheme headBinders
          ]
  paramInfos <- makeParamEnvWith (invisibleEnv <> paramKindEnv kindParams) params
  -- The signature gives the kind of each parameter.
  case tciKindScheme <$> provisional of
    Just scheme@(ForAll (_ : _) _ body)
      | null (visibleDependentBinders scheme) ->
          zipWithM_ unifyKinds (takeVisibleArgumentKinds (length params) body) (map paramKind paramInfos)
    _ -> pure ()
  -- The binders of a standalone kind signature are not in scope in the
  -- class, as in GHC. In @type C :: (k -> Type) -> Constraint@ and @class C
  -- t where m :: t k@, the @k@ of the method is a new variable. Only a kind
  -- variable that the class head writes is in scope.
  let kindEnv = invisibleEnv <> paramKindEnv implicitParams
      paramTyVars = map paramTyVar paramInfos
      allClassTyVars = map paramTyVar kindParams <> paramTyVars
      paramKinds = map paramKind paramInfos
      paramTvEnv = kindEnv <> Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- paramInfos]
  kinds <- getKinds
  -- A constraint synonym in the context gives the superclasses of its
  -- expansion: none for the empty constraint @()@, and one for each
  -- component of a constraint tuple.
  checkedSuperClassTypes <- mapM (\ty -> checkSurfaceType paramTvEnv ty (constraintKind kinds)) (flattenSurfaceContext (fromMaybe [] (classDeclContext classDecl)))
  let superClassTypes = concatMap (flattenConstraintType kinds) checkedSuperClassTypes
  -- The kind of a parameter can be a solved meta-variable that hides the
  -- kind variable of the signature. An instantiation of the scheme would
  -- then keep that variable.
  classKind <- zonkKind (foldr KFun (constraintKind kinds) paramKinds)
  let classPred = ClassPred classTyCon (map TcTyVar paramTyVars)
  storeTyConInfo
    TyConInfo
      { tciName = className,
        tciArity = length params,
        tciTyCon = classTyCon,
        tciKindScheme = specifiedScheme (map paramTyVar kindParams) [] classKind,
        tciFlavor = ClassTyCon,
        tciTypeSynonym = Nothing,
        tciInjectivity = Nothing
      }
  polyKinds <- isPolyKindOrigin origin
  methodResults <- concat <$> mapM (registerClassItem polyKinds classPred paramTvEnv allClassTyVars) (classDeclItems classDecl)
  methods <- mapM (registeredMethod classTyCon) (classDeclMethodNames classDecl)
  defaultSignatures <- catMaybes <$> mapM (registerClassDefaultSignature paramTvEnv allClassTyVars) (classDeclItems classDecl)
  forM_ defaultSignatures $ \(methodName, defaultScheme) ->
    forM_ (lookup methodName methods) $ \methodScheme -> checkDefaultSignatureShape methodName methodScheme defaultScheme
  let defaults = classDeclDefaultMethodNames classDecl
  defaultResults <- mapM (registerDefaultMethod classTyCon defaults defaultSignatures) methods
  associatedTypes <-
    catMaybes
      <$> mapM
        (registerAssociatedTypeFamily origin (map tyVarBinderName params) paramTyVars (classDeclTypeFamilyDefaults classDecl))
        (classDeclTypeFamilies classDecl)
  forM_ associatedTypes $ \associated -> do
    familyInfo <- lookupTyConByIdentity (atiTyCon associated)
    forM_ familyInfo $ \info -> do
      body <- zonkKind (typeSchemeBody (tciKindScheme info))
      let ForAll variables predicates _ = tciKindScheme info
          kindScheme = headerKindScheme (Just (tciKindScheme info)) (uniqueKindVariables (variables <> freeKindVariables body)) predicates body
      storeTyConInfo info {tciKindScheme = kindScheme}
  funDeps <- catMaybes <$> mapM (checkClassFunDep className (map tyVarBinderName params <> map paramName kindParams)) (classDeclFundeps classDecl)
  addClass
    ClassInfo
      { ciName = className,
        ciTyCon = classTyCon,
        ciOrigin = Just origin,
        ciKindTyVars = map paramTyVar kindParams,
        ciTyVars = paramTyVars,
        ciSuperClassTypes = superClassTypes,
        ciMethods = methods,
        ciDefaultMethods = defaults,
        ciDefaultSignatures = defaultSignatures,
        ciAssociatedTypes = associatedTypes,
        ciFunDeps = funDeps,
        ciRepresentationalRoles = []
      }
  checkSuperClassCycle (unqualifiedNameSpan classBinder) className classTyCon superClassTypes
  pure (methodResults <> catMaybes defaultResults)
  where
    signatureKindBinders provisional =
      case tciKindScheme <$> provisional of
        Just (ForAll binders _ _) -> Map.fromList [(tvName binder, binder) | binder <- binders]
        Nothing -> Map.empty
    signatureKindParam binders param =
      case Map.lookup (paramName param) binders of
        Just binder -> ParamInfo (tvName binder) binder (tvKind binder)
        Nothing -> param

    registeredMethod classTyCon methodName = do
      binder <- lookupTermKey (tyConMemberTermKey classTyCon methodName)
      case binder of
        Just (TcIdBinder scheme _) -> pure (methodName, scheme)
        _ -> missingTypeInfo ("class method " <> T.unpack methodName)

    registerDefaultMethod classTyCon defaults defaultSignatures (methodName, scheme)
      | methodName `elem` defaults = do
          let workerName = defaultMethodName methodName
              workerScheme = maybe scheme (defaultMethodWorkerScheme scheme) (lookup methodName defaultSignatures)
              workerType = schemeToType workerScheme
          extendTyConTermEnvPermanent classTyCon workerName (TcIdBinder workerScheme Closed)
          pure (Just (TcBindingResult (tyConMemberTermKey classTyCon workerName) workerName workerType))
      | otherwise = pure Nothing

-- | The associated type family defaults that a class declares.
classDeclTypeFamilyDefaults :: ClassDecl -> [TypeFamilyInst]
classDeclTypeFamilyDefaults classDecl = mapMaybe defaultItem (classDeclItems classDecl)
  where
    defaultItem item =
      case peelClassDeclItemSourceSpan item of
        ClassItemDefaultTypeInst familyInst -> Just familyInst
        _ -> Nothing

-- | Record an associated type family of a class: its type constructor,
-- the class parameters that its parameters name, and its checked
-- default equation.
registerAssociatedTypeFamily :: (Text, Text) -> [Text] -> [TyVarId] -> [TypeFamilyInst] -> TypeFamilyDecl -> TcM (Maybe AssociatedTypeInfo)
registerAssociatedTypeFamily origin classParamNames classTyVars defaults familyDecl =
  case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
    Nothing -> pure Nothing
    Just familyBinder -> do
      let familyName = unqualifiedNameText familyBinder
          params = typeFamilyVisibleParams familyDecl
          familyDefaults = [familyInst | familyInst <- defaults, typeFamilyInstName familyInst == Just familyName]
      familyTyCon <- mkDeclaredTyCon familyBinder familyName (length params)
      defaultEquation <-
        case familyDefaults of
          [] -> pure Nothing
          [familyInst] ->
            checkTypeFamilyEquation origin False (typeFamilyInstForall familyInst) (typeFamilyInstEquation familyInst)
              >>= traverse (bindClassKindArguments familyTyCon)
          _ -> do
            emitError Nothing (OtherError ("more than one default equation for associated type " <> T.unpack familyName))
            pure Nothing
      pure
        ( Just
            AssociatedTypeInfo
              { atiTyCon = familyTyCon,
                atiClassParams = [elemIndex (tyVarBinderName param) classParamNames | param <- params],
                atiDefault = defaultEquation
              }
        )
  where
    -- A class parameter can be a kind variable of the family and not a
    -- parameter of the family, as @m@ in @class C m where type R (x :: a)
    -- :: m a@. The default equation @type R x = RDef x@ then gives @m@
    -- only as a kind argument of its left side. That kind argument is the
    -- class parameter, as in GHC. Without this, no kind fixes it, and the
    -- equation keeps an open meta-variable. Inside the class, a family
    -- kind variable with the name of a class parameter is that parameter.
    --
    -- Only an open kind argument changes. The check of the equation can
    -- already bind the kind argument to a variable of the equation. A left
    -- side with no visible argument, as @type Mzero = MzeroDef@ for @type
    -- Mzero :: m a@, has its kind arguments in the place of the visible
    -- arguments, and the check binds them as wildcards. Then the class
    -- parameter replaces that variable.
    bindClassKindArguments familyTyCon equation = do
      familyInfo <- lookupTyConByIdentity familyTyCon
      case (tciKindScheme <$> familyInfo, tfiiLeft equation) of
        (Just (ForAll variables _ _), TcTyConApp _ kindArguments _) -> do
          let classArguments =
                [ (classTyVar, argument)
                | (variable, argument) <- zip variables kindArguments,
                  Just classTyVar <- [find ((== tvName variable) . tvName) classTyVars]
                ]
          replaced <- fmap catMaybes $ forM classArguments $ \(classTyVar, argument) -> do
            zonked <- zonkType argument
            case zonked of
              TcTyVar tyVar
                | tvUnique tyVar `elem` map tvUnique (tfiiTyVars equation) -> do
                    unifyKinds (tvKind classTyVar) (tvKind tyVar)
                    pure (Just (tvUnique tyVar, TcTyVar classTyVar))
              TcMetaTv {} -> Nothing <$ unifyKinds (TcTyVar classTyVar) zonked
              -- Another kind is a kind that the family or the class gave
              -- already, and this step does not change it.
              _ -> pure Nothing
          let substitution = Map.fromList replaced
          left <- applySubst substitution <$> zonkType (tfiiLeft equation)
          right <- applySubst substitution <$> zonkType (tfiiRight equation)
          pure
            equation
              { tfiiTyVars = filter ((`Map.notMember` substitution) . tvUnique) (tfiiTyVars equation),
                tfiiLeft = left,
                tfiiRight = right
              }
        _ -> pure equation

-- | Register the associated type family equations of an instance: the
-- explicit items first, then the class default of each family that the
-- instance does not define.
registerInstanceAssociatedTypes :: (Text, Text) -> ClassInfo -> Text -> [TyVarId] -> [TcType] -> InstanceDecl -> TcM ()
registerInstanceAssociatedTypes origin classInfo dictName instanceTyVars headTys instanceDecl = do
  let explicit = instanceDeclTypeFamilyInsts instanceDecl
      explicitNames = mapMaybe typeFamilyInstName explicit
  -- The variables of an explicit equation that the instance head names
  -- are the head variables, with their kinds. In @instance Render (R (ct
  -- :: Type) a)@, the equation @type Body (R ct a) = Bytes@ has @ct ::
  -- Type@. Without the head kind, the equation quantifies a kind variable
  -- and also matches @R '() a@ of another instance.
  mapM_ (\familyInst -> registerTypeFamilyEquationWith (Just dictName) checkIndices classArguments instanceTyVars origin False (typeFamilyInstForall familyInst) (typeFamilyInstEquation familyInst)) explicit
  mapM_
    (\(info, defaultEquation) -> instantiateAssociatedDefault origin dictName (ciTyVars classInfo) instanceTyVars headTys info defaultEquation >>= addTypeFamilyInstance)
    [ (info, defaultEquation)
    | info <- ciAssociatedTypes classInfo,
      tyConName (atiTyCon info) `notElem` explicitNames,
      Just defaultEquation <- [atiDefault info]
    ]
  where
    classArguments = zip (map tvName (ciTyVars classInfo)) headTys
    -- The class arguments of an explicit equation must be the head types.
    checkIndices equation =
      case tfiiLeft equation of
        TcTyConApp familyTyCon _ _ ->
          forM_ (find ((== familyTyCon) . atiTyCon) (ciAssociatedTypes classInfo)) $ \info ->
            checkAssociatedInstanceIndices
              [(familyPosition, classPosition) | (familyPosition, Just classPosition) <- zip [0 ..] (atiClassParams info)]
              headTys
              (tfiiLeft equation)
        _ -> pure ()

-- | Instantiate the default equation of an associated type family at the
-- head types of an instance. A family parameter that is not a class
-- parameter becomes a fresh type variable.
instantiateAssociatedDefault :: (Text, Text) -> Text -> [TyVarId] -> [TyVarId] -> [TcType] -> AssociatedTypeInfo -> TypeFamilyInstanceInfo -> TcM TypeFamilyInstanceInfo
instantiateAssociatedDefault (packageName, moduleName') dictName classTyVars instanceTyVars rawHeadTys info defaultEquation = do
  -- The head check can leave a solved kind meta in a head type, as the
  -- kind argument of @R@ in @instance C R@. Zonk it, so the axiom binds
  -- the instance variable that the meta stands for.
  headTys <- mapM zonkType rawHeadTys
  -- The kinds of the default equation can also hold solved kind metas,
  -- as the class kind variable @k@ in @type F r (f :: k -> Type)@. Zonk
  -- them, so the head kinds can fix that variable.
  defaultLeft <- zonkType (tfiiLeft defaultEquation)
  defaultRight <- zonkType (tfiiRight defaultEquation)
  let defaultArguments = typeArguments defaultLeft
  -- The class arguments fix the kind variables of the default equation:
  -- @type AllB (c :: k -> Constraint) b = ...@ at @b := Unit@ fixes @k@.
  headKinds <-
    sequence
      [ (,) (tvKind tyVar) <$> (zonkKind =<< tcTypeKind ty)
      | (TcTyVar tyVar, Just ty) <- zip defaultArguments (map (associatedClassArgument headTys) (atiClassParams info))
      ]
  let kindSubstitution = fromMaybe Map.empty (matchTypes (map fst headKinds) (map snd headKinds))
      -- The default equation can name a class parameter that is only a kind
      -- of the family, as @m@ in @type R x = RDef \@m x@ (see
      -- 'registerAssociatedTypeFamily'). The instance gives it its head
      -- type. The kind of a parameter of the family can also name it, as
      -- in @class C a where type N (x :: a)@.
      classSubstitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars headTys]
      parameterKinds = kindSubstitution <> classSubstitution
  args <- zipWithM (argumentType headTys parameterKinds) (map Just defaultArguments <> repeat Nothing) (atiClassParams info)
  let substitution =
        kindSubstitution
          <> Map.fromList [(tvUnique tyVar, arg) | (TcTyVar tyVar, arg) <- zip defaultArguments args]
          <> classSubstitution
      freshTyVars = [tyVar | TcTyVar tyVar <- args, tyVar `notElem` instanceTyVars]
      -- The kind arguments of the default left side stay in the axiom. A
      -- family with no visible argument, as @type Z :: m a@ with @type Z =
      -- ZDef@, has its kinds only there. Without them, the right side
      -- @ZDef \@m \@a@ names a variable @a@ that the axiom does not bind.
      leftKinds =
        case defaultLeft of
          TcTyConApp _ kindArguments _ -> map (applySubst substitution) kindArguments
          _ -> []
      kindTyVars =
        [ tyVar
        | tyVar <- tfiiTyVars defaultEquation,
          tvUnique tyVar `Map.notMember` substitution,
          any (typeMentionsTyVar tyVar) leftKinds
        ]
      -- The axiom binds only the instance variables that its left side
      -- names. A class parameter that the family does not take, as @m@ in
      -- @instance Component m Parent@, has no place in the axiom: no family
      -- application can instantiate it.
      axiomTyVars = [tyVar | tyVar <- instanceTyVars, any (typeMentionsTyVar tyVar) (args <> leftKinds)]
  pure
    TypeFamilyInstanceInfo
      { tfiiFamilyName = tyConName (atiTyCon info),
        tfiiAxiomName = associatedDefaultAxiomName info dictName,
        tfiiOrigin = (PackageId packageName, moduleName'),
        tfiiTyVars = axiomTyVars <> freshTyVars <> kindTyVars,
        tfiiLeft = TcTyConApp (atiTyCon info) leftKinds args,
        tfiiRight = applySubst substitution defaultRight,
        tfiiClosed = False
      }
  where
    -- A parameter that is not a class parameter gets a fresh variable of
    -- the kind the default equation gives it.
    argumentType headTys parameterKinds defaultArgument maybeIndex =
      case associatedClassArgument headTys maybeIndex of
        Just ty -> pure ty
        Nothing -> do
          rawTyVar <- freshSkolemTv "a"
          kind <- case defaultArgument of
            Just (TcTyVar tyVar) -> pure (applySubst parameterKinds (tvKind tyVar))
            _ -> freshKindMeta
          pure (TcTyVar (setTyVarKind kind rawTyVar))

associatedClassArgument :: [TcType] -> Maybe Int -> Maybe TcType
associatedClassArgument headTys maybeIndex = maybeIndex >>= \index -> listToMaybe (drop index headTys)

typeArguments :: TcType -> [TcType]
typeArguments ty =
  case ty of
    TcTyCon _ args -> args
    TcAppTy function argument -> typeArguments function <> [argument]
    _ -> []

registerClassItem :: Bool -> Pred -> TvKindEnv -> [TyVarId] -> ClassDeclItem -> TcM [TcBindingResult]
registerClassItem polyKinds classPred classTvEnv classTyVars item =
  case peelClassDeclItemSourceSpan item of
    ClassItemTypeSig names ty -> do
      NestedScheme _ inferred specified contextPreds methodBody <- classSignatureScheme classTvEnv classTyVars ty
      -- With PolyKinds, a kind that only the signature leaves open is a
      -- kind variable of the method, as for an ordinary signature: @ctx@
      -- in @dispatch :: Request ctx body -> m body@ has any kind. A meta
      -- that the kind of a class parameter mentions stays open, because
      -- the other methods can still determine it.
      when polyKinds $ do
        classKindMetas <- concatMap collectMetaVars <$> mapM (zonkKind . tvKind) classTyVars
        let methodTyVars = filter (\tyVar -> tvUnique tyVar `notElem` map tvUnique classTyVars) (inferred <> specified)
        generalizeKindMetasExcept classKindMetas AllKindMetas methodTyVars
      let preds = classPred : contextPreds
          scheme = Scheme inferred specified preds methodBody
          declaredTy = schemeToType scheme
      mapM
        ( \methodName -> do
            let displayName = renderBinderName methodName
            methodKey <- resolvedUnqualifiedTermKey methodName
            extendResolvedTermEnvPermanent methodName (TcIdBinder scheme Closed)
            zonkedTy <- zonkType declaredTy
            pure (TcBindingResult methodKey displayName zonkedTy)
        )
        names
    _ -> pure []

registerClassDefaultSignature :: TvKindEnv -> [TyVarId] -> ClassDeclItem -> TcM (Maybe (Text, TypeScheme))
registerClassDefaultSignature classTvEnv classTyVars item =
  case peelClassDeclItemSourceSpan item of
    ClassItemDefaultSig methodName ty -> do
      scheme <- classSignatureScheme classTvEnv classTyVars ty
      pure (Just (unqualifiedNameText methodName, scheme))
    _ -> pure Nothing

-- | The scheme of a class method signature or default signature. The
-- class variables come first, then the variables the signature leaves
-- implicit, then the binders of its explicit @forall@. An explicit
-- @forall@ is peeled like the one of an ordinary signature, so the
-- method type is a function type and the equations of a default or
-- instance body see their parameters; it also scopes the binders'
-- names over that body. The quantifiers of a function result come last,
-- as 'floatResultQuantifiers' moves them for an ordinary signature.
classSignatureScheme :: TvKindEnv -> [TyVarId] -> Type -> TcM TypeScheme
classSignatureScheme classTvEnv classTyVars ty = do
  let (explicitBinders, context, body) = splitSigma ty
      classVarNames = Map.keys classTvEnv
      freeVars = freeTypeVars ty \\ classVarNames
  rawExtraTyVars <- mapM freshSkolemTv freeVars
  extraKinds <- mapM (const freshKindMeta) freeVars
  let extraTyVars = zipWith setTyVarKind extraKinds rawExtraTyVars
      implicitEnv = classTvEnv <> Map.fromList (zip freeVars (zip extraTyVars extraKinds))
  explicitParams <- makeParamEnvWith implicitEnv explicitBinders
  -- The binder of a visible @forall@ keeps its slot, as in a signature
  -- of a function.
  let explicitSlots = sigmaRequiredSlots ty
      explicitTyVars = zipWith setTyVarRequiredSlot explicitSlots (map paramTyVar explicitParams)
      -- A binder of the explicit @forall@ hides a class variable with
      -- the same name. In @class C (s :: k -> Type) where m :: forall k.
      -- s k -> s k@, the @k@ of the method is its own binder.
      tvEnv =
        Map.fromList
          [ (paramName param, (paramTyVar param, paramKind param))
          | param <- explicitParams
          ]
          <> implicitEnv
  kinds <- getKinds
  checkedBody <- checkSurfaceType tvEnv body (typeKind kinds)
  contextPreds <- surfaceContextToPreds tvEnv context
  let (floatedTyVars, floatedPreds, methodBody) = floatResultQuantifiersFrom (length (catMaybes explicitSlots)) checkedBody
  pure (specifiedScheme (classTyVars <> extraTyVars <> explicitTyVars <> floatedTyVars) (contextPreds <> floatedPreds) methodBody)

-- | Report a type family application in an instance head, as GHC does. A
-- type family can reduce to the head of another instance, so an instance
-- on it can overlap with any instance.
checkInstanceHeadFamilies :: Maybe SourceSpan -> [TcType] -> TcM ()
checkInstanceHeadFamilies loc headTys = do
  families <- filterM isTypeFamily (concatMap appliedTyCons headTys)
  forM_ (take 1 families) $ \family ->
    emitError loc (OtherError ("an instance head cannot contain the type family application " <> T.unpack (tyConName family)))
  where
    isTypeFamily tyCon = maybe False ((== TypeFamilyTyCon) . tciFlavor) <$> lookupTyConByIdentity tyCon
    appliedTyCons ty =
      case ty of
        TcTyConApp tyCon _ arguments -> tyCon : concatMap appliedTyCons arguments
        _ -> foldMapTypeParts (const mempty) appliedTyCons ty

registerInstanceDecl :: (Text, Text) -> InstanceDecl -> TcM [TcBindingResult]
registerInstanceDecl origin instanceDecl =
  case instanceHeadName (instanceDeclHead instanceDecl) of
    Nothing -> pure []
    Just className -> do
      let headArgs = instanceHeadArguments (instanceDeclHead instanceDecl)
      (rawTvIds, tvEnv) <- makeInstanceTyVarEnv instanceDecl headArgs
      let classNameText = nameText className
      headTys <- checkInstanceHeadTypes className tvEnv headArgs
      checkInstanceHeadFamilies (knownSourceSpan (nameSourceSpan className)) headTys
      classInfo <- lookupClassNamed className >>= maybe (missingTypeInfo ("class " <> T.unpack classNameText)) pure
      bootName <- bootInstanceDictName origin (ciTyCon classInfo) headTys
      dictName <- maybe (allocateInstanceDictName origin classNameText headTys) pure bootName
      context <- surfaceContextToPreds tvEnv (instanceDeclContext instanceDecl)
      -- GHC counts the invisible kind arguments of the head too. In
      -- @instance Show a => Show# a@, the head is @Show# \@LiftedRep a@.
      terminationHead <- classDependencyArguments classInfo headTys
      checkInstanceTermination (knownSourceSpan (nameSourceSpan className)) terminationHead context
      -- The head check fixed the kinds; the same order as the annotation
      -- pass keeps the dictionary's type arguments aligned with its
      -- type lambdas.
      tvIds <- resolveInstanceTyVars origin rawTvIds headTys
      registerInstanceAssociatedTypes origin classInfo dictName tvIds headTys instanceDecl
      let sourceVariables = [[tyVar | name <- freeTypeVars headArg, Just (tyVar, _) <- [Map.lookup name tvEnv]] | headArg <- headArgs]
      checkInstanceFunDeps (knownSourceSpan (nameSourceSpan className)) classInfo tvIds sourceVariables headTys context
      let dictTy = foldr TcForAllTy (TcQualTy context (TcTyCon (ciTyCon classInfo) headTys)) tvIds
      synonyms <- mapM headSynonym headArgs
      addInstance
        InstanceInfo
          { iiClass = ciTyCon classInfo,
            iiDictName = dictName,
            iiDictOrigin = origin,
            iiDictType = dictTy,
            iiTyVars = tvIds,
            iiContext = context,
            iiHead = headTys,
            iiHeadSynonyms = if any isJust synonyms then synonyms else [],
            iiIncoherent = PragmaInstanceOverlap Incoherent `elem` map pragmaType (instanceDeclPragmas instanceDecl)
          }
      mapM_ (addInstanceSpan origin dictName) (knownSourceSpan (nameSourceSpan className))
      pure [TcBindingResult (originTermKey origin dictName) dictName dictTy]

-- | The type synonym that is a full argument of an instance head.
headSynonym :: Type -> TcM (Maybe TyCon)
headSynonym ty =
  case ty of
    TSourceSpan _ inner -> headSynonym inner
    TParen inner -> headSynonym inner
    TCon name _ -> do
      info <- lookupResolvedTyCon name
      pure (tciTyCon <$> List.find ((== SynonymTyCon) . tciFlavor) info)
    _ -> pure Nothing

implicitBinderKindParams :: [TyVarBinder] -> TcM [ParamInfo]
implicitBinderKindParams binders = implicitKindParams binders []
