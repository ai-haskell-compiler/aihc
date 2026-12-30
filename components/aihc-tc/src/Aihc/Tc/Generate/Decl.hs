{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Constraint generation for declarations.
--
-- Processes top-level data declarations and value bindings from a module.
module Aihc.Tc.Generate.Decl
  ( tcModule,
    tcModuleScc,
    tcBootModules,
    withModuleIdentity,
    workingSyntax,
    defaultMethodName,
    TcBindingResult (..),
  )
where

import Aihc.Resolve (OperatorFixity (..), Package (..), PackageId (..), Resolved (..), ResolvedModule (..), defaultOperatorFixity, resolvedOf)
import Aihc.Tc.Annotations
  ( TcDerivedInstance (..),
    TcDerivingPlan (..),
    TcModuleIdentity (..),
  )
import Aihc.Tc.Coverage (checkModuleCoverage)
import Aihc.Tc.Deriving (annotateAttachedDerivingTc, annotateDataFamilyInstDerivingTc, annotateStandaloneDerivingTc)
import Aihc.Tc.Deriving.Context (functorClassTyCon, inferDerivingContexts, isContextFreeStockPlan, settleContextFreePlans)
import Aihc.Tc.Deriving.Generate (generateDerivedInstances)
import Aihc.Tc.Env (ClassInfo (..), DataConInfo (..), DataTypeInfo (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), TypeSynonymInfo (..))
import Aihc.Tc.Env qualified as Env (Role (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Finalize (finalizeModuleTc)
import Aihc.Tc.Generalize (collectMetaVars)
import Aihc.Tc.Generate.Decl.Common (CheckedSig (..), TcBindingResult (..), atDecl, classDeclTypeFamilies, closeKindVariables, defaultMethodName, freeKindVariables, isForeignImport, lookupDataFamilyInstanceInfo, registerCheckedSig, resolvedTypeKey, unqualifiedNameSpan, workingSyntax)
import Aihc.Tc.Generate.Decl.KindScheme (GlobalStateKeys (..), defaultDeferredKindMetas, defaultGlobalKindMetas, generalizeSchemeKinds, headerKindScheme, recordGlobalTermKindArguments)
import Aihc.Tc.Generate.Decl.Header (checkTypeSynonymBody, collectStandaloneKindSignatures, completeClassHeaderSchemes, componentTyConKeys, convertStandaloneKindSignatures, declarationTypeKeys, hasOpenKindVariables, predeclareTypeConstructor, registerTypeDeclHeader, registerTypeSynonymBody, typeFamilyResultKindType)
import Aihc.Tc.Generate.Decl.DataCon (checkedDataConInfos, closePromotedDataConKinds, predeclareTypeLevelDataConstructors, registerDataConstructors, registerNewtypeConstructor)
import Aihc.Tc.Generate.Decl.Family (checkTypeFamilyEquation, registerClosedTypeFamilyEquations, registerDataFamilyInstance, registerTypeFamilyInstance, tcTypeMetas, tyConKindMetas)
import Aihc.Tc.Generate.Decl.Class (registerClassDecl, registerInstanceDecl)
import Aihc.Tc.Generate.Decl.PatSyn (checkBundledPatSyns, registerCompletePatSyn, registerCompleteSet, registerDeclaredRecordPatSyn)
import Aihc.Tc.Generate.Decl.Check (tcModuleBody)
import Aihc.Tc.Generate.Decl.Annotate (annotatePendingModule)
import Aihc.Tc.KindGeneralize (metasWithKindMetas)
import Aihc.Tc.Kind (explicitForallNames, freeTypeVars, hasExtraConstraintsWildcard, hasWildcardType, patSynSigToScheme, settleFamilyResultKindUses, sigToScheme, zonkKind)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( SourceSpan,
    BinderHead (..),
    ClassDecl (..),
    ClassDeclItem (..),
    DataDecl (..),
    DataFamilyDecl (..),
    DataFamilyInst (..),
    Decl (..),
    Extension (..),
    ForeignDecl (..),
    ImportDecl (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    IEEntityNamespace (..),
    Module (..),
    NewtypeDecl (..),
    Role (..),
    RoleAnnotation (..),
    TyVarBinder (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeSynDecl (..),
    UnqualifiedName (..),
    knownSourceSpan,
    binderHeadName,
    binderHeadParams,
    moduleName,
    peelClassDeclItemSourceSpan,
    peelDeclSourceSpan,
    tyVarBinderKind,
    typeSpan,
  )
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.Syntax.Traverse (collectResolutions)
import Aihc.Tc.Types
import Aihc.Tc.Unpack (decideConstructorRepresentations)
import Aihc.Tc.Validity (checkImportedFamilyInstances, checkOwnFamilyInstances, checkRoleAnnotation)
import Aihc.Tc.Zonk (defaultPartialSchemeKinds, defaultTypeSchemeKinds, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM, forM_, unless, when, zipWithM, zipWithM_)
import Data.Either (partitionEithers)
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp, stronglyConnCompR)
import Data.List (nub, sortOn, zip4)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data UserSig = UserSig
  { userSigName :: !Text,
    userSigType :: !Type,
    userSigSpan :: !(Maybe SourceSpan),
    userSigIsPatSyn :: !Bool
  }
  deriving (Show)

-- | Give a module the identity of its package and name, which the checked
-- module keeps for the phases after the type checker. A module whose
-- declarations are all instances names no top-level entity of its own, so
-- the identity cannot come from a resolution.
withModuleIdentity :: Package -> Module -> Module
withModuleIdentity package modu =
  modu {moduleIdentity = Just (TcModuleIdentity (packageId package) (fromMaybe "Main" (moduleName modu)))}

-- | Type-check a module, returning the same syntax tree annotated with the
-- inferred interface. Call 'moduleBindings' when a flat compatibility view is
-- needed by older callers.
tcModule :: ResolvedModule -> TcM Module
tcModule resolved = do
  modules <- tcModuleScc [resolved]
  case modules of
    [result] -> pure result
    _ -> finalizeModuleTc (workingSyntax resolved)

-- | Type-check one strongly connected module component. Data declarations and
-- explicit signatures are registered for the whole component before any
-- value body is checked, allowing a module to refer back to a signed binding
-- in another member of the same import cycle.
tcModuleScc :: [ResolvedModule] -> TcM [Module]
tcModuleScc resolvedModules' = do
  checkImportedFamilyInstances (listToMaybe resolvedModules' >>= knownSourceSpan . moduleSourceSpan . workingSyntax)
  (initialKeys, derivedKeys, schemes, derivingFinalized) <- tcModuleSccHeaders decideLayouts resolvedModules'
  checkOwnFamilyInstances
  withPolyKindOrigins (sccPolyKindOrigins resolvedModules') $
    tcModuleSccBodies resolvedModules' initialKeys derivedKeys schemes derivingFinalized
  where
    decideLayouts keys = decideConstructorRepresentations (globalDataTypes keys) (globalDataFamilyInstances keys)

-- | Register the facts of @.hs-boot@ files: their types, classes,
-- instances, and signatures. A boot file has no value bodies. Each boot
-- file has the name of its real module, thus its facts have the identities
-- of the real module. The bodies of class defaults and instances are not
-- checked: the real module checks them. Each constructor keeps the stored
-- fields of its registration: see "Aihc.Tc.Unpack".
tcBootModules :: [ResolvedModule] -> TcM ()
tcBootModules resolvedModules' = do
  (initialKeys, derivedKeys, _, _) <- tcModuleSccHeaders (const (pure ())) resolvedModules'
  withPolyKindOrigins (sccPolyKindOrigins resolvedModules') $ do
    defaultDeferredKindMetas
    defaultGlobalKindMetas derivedKeys
    recordGlobalTermKindArguments initialKeys

-- | The modules of a component that use PolyKinds.
sccPolyKindOrigins :: [ResolvedModule] -> [(Text, Text)]
sccPolyKindOrigins resolvedModules' =
  [ resolvedModuleOrigin modu
  | resolved <- resolvedModules',
    PolyKinds `elem` resolvedModuleExtensions resolved,
    let modu = withModuleIdentity (resolvedModulePackage resolved) (hoistAssociatedDataFamilies (workingSyntax resolved))
  ]

-- | The phases of a component before the value bodies: the type
-- declarations, the instances, the deriving clauses, and the signatures.
-- The action decides the heap layouts of the constructors that are not in
-- the given keys.
tcModuleSccHeaders :: (GlobalStateKeys -> TcM ()) -> [ResolvedModule] -> TcM (GlobalStateKeys, GlobalStateKeys, [Map Entity CheckedSig], [Module])
tcModuleSccHeaders decideLayouts resolvedModules' = withPolyKindOrigins polyKindOrigins $ do
  initialKeys <- globalStateKeys <$> getsDeclarations id
  -- Phase 1: for each component of the type declarations, register the type
  -- constructor headers before the synonym bodies. Then register the
  -- value-level declarations against those expanded types. This permits
  -- forward references from synonyms to data types. It also makes aliases
  -- available in constructor fields and class methods.
  let moduleExtensions = map resolvedModuleExtensions resolvedModules'
      declarations = concatMap moduleDecls modules
      standaloneKindSignatures = collectStandaloneKindSignatures declarations
      signedKeys = Map.keysSet standaloneKindSignatures
      -- The headers are registered in dependency order. A signature or a
      -- header kind that names a type constructor of the group comes after
      -- the header of that constructor. See 'headerDeclGroups'.
      registerHeaders component =
        forM_ (headerDeclGroups associatedFamilyClasses standaloneKindSignatures component) $ \group -> do
          let groupKeys = Set.fromList (concatMap declarationTypeKeys group)
          signatureSchemes <- convertStandaloneKindSignatures initialKeys polyKindOrigins group (Map.restrictKeys standaloneKindSignatures groupKeys)
          headerSchemes <- completeClassHeaderSchemes signedKeys group
          mapM_ (atDecl (registerTypeDeclHeader associatedFamilyClasses (signatureSchemes <> headerSchemes))) group
  mapM_ (atDecl (predeclareTypeConstructor Nothing)) declarations
  mapM_ (atDecl predeclareTypeLevelDataConstructors) declarations
  mapM_ (atDecl registerDeclaredRecordPatSyn) declarations
  mapM_ (atDecl registerCompletePatSyn) declarations
  forM_ modules $ \modu -> mapM_ (registerCompleteSet (resolvedModuleOrigin modu)) (moduleDecls modu)
  let structuralDeclarations =
        [ (resolvedModuleOrigin modu, declaration)
        | modu <- modules,
          declaration <- moduleDecls modu
        ]
  -- A constructor can leave the kind of its own type variable open, and
  -- that kind can be the open parameter kind of a later declaration of the
  -- group. In @data E = forall a. E (Proxy a) (W a)@ before @newtype W s =
  -- W (E -> s -> Int)@, only @W@ gives the kind of @a@. The set of the
  -- component keeps such a kind open. See 'reservedKindMetas'.
  headerTyCons <- componentTyConKeys initialKeys
  -- The kinds of a component are complete before the headers of a later
  -- component use them, as in GHC. In @data P f a = P (f a)@ with @data S ::
  -- forall k (f :: k -> Type) (a :: k). P f a -> Type@, the header of @S@
  -- must not give its own @k@ to the open kind of @P@.
  forM_ (structuralDeclComponents associatedFamilyClasses (filter (not . isInstanceDecl . snd) structuralDeclarations)) $ \component -> do
    registerHeaders (map snd (concat component))
    forM_ component $ \group -> withComponentTyCons headerTyCons $ do
      mapM_ (atDecl registerTypeSynonymBody . snd) group
      mapM_ (atDecl checkTypeSynonymBody . snd) group
      inferDependentParamKinds group
      mapM_ (atDeclOf registerStructuralDecl) group
      settleFamilyResultKindUses
      generalizeDeclarationKinds polyKindOrigins (Set.fromList (concatMap (declarationTypeKeys . snd) group))
      closePromotedDataConKinds polyKindOrigins (Set.fromList (concatMap (declarationDataConKeys . snd) group))
  mapM_ (atDecl registerRoleAnnotations) declarations
  componentTyCons <- componentTyConKeys initialKeys
  withComponentTyCons componentTyCons $
    mapM_ (atDeclOf registerStructuralDecl) (filter (isInstanceDecl . snd) structuralDeclarations)
  -- Deriving strategy and context inference depends only on registered type,
  -- class, and explicit-instance information. Finalize the entire SCC as one
  -- batch before checking signatures and bodies so sibling derived instances
  -- are mutually visible and ordinary values can use them.
  defaultGlobalKindMetas initialKeys
  decideLayouts initialKeys
  structuralKeys <- globalStateKeys <$> getsDeclarations id
  derivingAnnotated <- zipWithM (\extensions modu -> withModuleExtensions extensions (annotateModuleDerivingTc extensions modu)) moduleExtensions modules
  -- A derived Generic instance needs no context but declares the Rep
  -- equation of its datatype, which a default signature derived in the same
  -- clause (deriving (Generic, NFData)) constrains. Register those instances
  -- first so that context inference can reduce the representation.
  functorClass <- functorClassTyCon
  derivingRepresented <- zipWithM (\extensions -> withModuleExtensions extensions . registerDerivedInstances isContextFreeStockPlan . settleContextFreePlans functorClass) moduleExtensions derivingAnnotated
  -- A Coercible obligation needs the newtype constructors in scope. The
  -- context of @deriving Arbitrary via (GenericArbitraryRec '[1]
  -- `AndShrinking` T)@ in the tests of @filepath@ needs @Coercible
  -- (GenericArbitraryRec '[1] T) T@, for example. The batch holds all the
  -- modules of the cycle, thus their visible terms are in scope together.
  derivingInferred <-
    withVisibleTerms
      (map EntityGlobal (concatMap resolvedVisibleTerms resolvedModules'))
      (inferDerivingContexts derivingRepresented)
  derivingFinalized <- zipWithM (\extensions -> withModuleExtensions extensions . registerDerivedInstances (not . isContextFreeStockPlan)) moduleExtensions derivingInferred
  -- A derived instance registers type constructors and associated type
  -- equations of its own, after the structural pass settled the kinds of
  -- the ones the source declared. Settle theirs too before the bodies are
  -- checked: an instance annotation copies the equations of its associated
  -- types as they stand when the body pass reads them, and a kind
  -- meta-variable left open there reaches System FC.
  defaultGlobalKindMetas structuralKeys
  derivedKeys <- globalStateKeys <$> getsDeclarations id
  -- Phase 2: collect type signatures and convert them to schemes.
  rawSigs <- mapM (collectUserSigs . moduleDecls) derivingFinalized
  schemes <- zipWithM (\extensions -> withModuleExtensions extensions . checkModuleSignatures extensions) moduleExtensions rawSigs
  mapM_ (uncurry registerCheckedSig) (concatMap Map.toList schemes)
  pure (initialKeys, derivedKeys, schemes, derivingFinalized)
  where
    modules = [withModuleIdentity (resolvedModulePackage resolved) (hoistAssociatedDataFamilies (workingSyntax resolved)) | resolved <- resolvedModules']
    polyKindOrigins = sccPolyKindOrigins resolvedModules'
    associatedFamilyClasses =
      associatedDataFamilyClasses
        [declaration | resolved <- resolvedModules', declaration <- moduleDecls (workingSyntax resolved)]

    -- A structural declaration uses the flags and the fixity declarations
    -- of its module. For example, the coverage check of an instance reads
    -- UndecidableInstances, and an infix constructor has a fixity.
    originSettings =
      Map.fromList
        [ (resolvedModuleOrigin modu, withModuleExtensions (resolvedModuleExtensions resolved) . withModuleFixities (moduleTermFixities modu))
        | (modu, resolved) <- zip modules resolvedModules'
        ]
    atDeclOf check (origin, declaration) =
      fromMaybe id (Map.lookup origin originSettings) (atDecl (check origin) declaration)

-- | The fixity that each top-level fixity declaration of a module gives to
-- an operator that is a term. A declaration without a precedence has the
-- default precedence.
moduleTermFixities :: Module -> Map Text OperatorFixity
moduleTermFixities modu =
  Map.fromList
    [ (unqualifiedNameText operator, OperatorFixity assoc (fromMaybe (operatorFixityPrecedence defaultOperatorFixity) precedence))
    | DeclFixity assoc namespace precedence operators <- map peelDeclSourceSpan (moduleDecls modu),
      namespace /= Just IEEntityNamespaceType,
      operator <- operators
    ]

-- | The value bodies of a component, after 'tcModuleSccHeaders'.
tcModuleSccBodies :: [ResolvedModule] -> GlobalStateKeys -> GlobalStateKeys -> [Map Entity CheckedSig] -> [Module] -> TcM [Module]
tcModuleSccBodies resolvedModules' initialKeys derivedKeys schemes derivingFinalized = do
  let moduleExtensions = map resolvedModuleExtensions resolvedModules'
  -- A module of an import cycle can use a pattern synonym of another
  -- member, and a pattern synonym is known only after the check of its
  -- declaration. Thus, check the bodies in the order of the imports
  -- without the SOURCE imports, as GHC does. The result keeps the order
  -- of the modules.
  let bodyOrder = sourceFreeImportOrder modules
      bodyInputs = zip4 moduleExtensions (map resolvedVisibleTerms resolvedModules') schemes derivingFinalized
  orderedPending <- mapM (\index -> let (extensions, visible, moduleSchemes, modu) = bodyInputs !! index in withModuleExtensions extensions (tcModuleBody extensions visible moduleSchemes modu)) bodyOrder
  let pending = map snd (sortOn fst (zip bodyOrder orderedPending))
  mapM_ checkBundledPatSyns derivingFinalized
  -- No module interface in the SCC may retain state-local kind metavariables.
  defaultDeferredKindMetas
  defaultGlobalKindMetas derivedKeys
  annotated <- zipWithM (\extensions -> withModuleExtensions extensions . annotatePendingModule) moduleExtensions pending
  finalized <- zipWithM (\extensions -> withModuleExtensions extensions . finalizeModuleTc) moduleExtensions annotated
  recordGlobalTermKindArguments initialKeys
  coverage <- isCoverageEnabled
  when coverage $ zipWithM_ (\extensions -> withModuleExtensions extensions . checkModuleCoverage) moduleExtensions finalized
  pure finalized
  where
    modules = [withModuleIdentity (resolvedModulePackage resolved) (hoistAssociatedDataFamilies (workingSyntax resolved)) | resolved <- resolvedModules']

-- | The indices of the modules of an import cycle, with each module after
-- the modules that it imports without a SOURCE pragma. A cycle without a
-- SOURCE import keeps the order of the input.
sourceFreeImportOrder :: [Module] -> [Int]
sourceFreeImportOrder modules =
  concatMap flattenSCC (stronglyConnComp [(index, index, importedIndices modu) | (index, modu) <- indexed])
  where
    indexed = zip [0 ..] modules
    indices = Map.fromList [(name, index) | (index, modu) <- indexed, Just name <- [moduleName modu]]
    importedIndices modu =
      [ index
      | importDecl <- moduleImports modu,
        isNothing (importDeclSourcePragma importDecl),
        Just index <- [Map.lookup (importDeclModule importDecl) indices]
      ]

-- | Move the associated data families of a module to the top level. The
-- data family a class declares and the instance a class instance gives it
-- mean the same as the @data family@ and @data instance@ declarations
-- written beside the class and the instance, which is how the checker and
-- every later phase see them. Each moved declaration follows the class or
-- instance it came from and keeps its span.
hoistAssociatedDataFamilies :: Module -> Module
hoistAssociatedDataFamilies modu = modu {moduleDecls = concatMap hoistDecl (moduleDecls modu)}
  where
    hoistDecl decl =
      case decl of
        DeclSourceSpan ann inner ->
          case hoistDecl inner of
            inner' : hoisted -> DeclSourceSpan ann inner' : hoisted
            [] -> [decl]
        DeclTc info inner ->
          case hoistDecl inner of
            inner' : hoisted -> DeclTc info inner' : hoisted
            [] -> [decl]
        DeclError err inner ->
          case hoistDecl inner of
            inner' : hoisted -> DeclError err inner' : hoisted
            [] -> [decl]
        DeclClass classDecl ->
          let (items, families) = partitionEithers (map classItem (classDeclItems classDecl))
           in DeclClass classDecl {classDeclItems = items} : families
        DeclInstance instanceDecl ->
          let (items, instances) = partitionEithers (map instanceItem (instanceDeclItems instanceDecl))
           in DeclInstance instanceDecl {instanceDeclItems = items} : instances
        _ -> [decl]
    classItem item =
      case item of
        ClassItemSourceSpan ann inner -> either (Left . ClassItemSourceSpan ann) (Right . DeclSourceSpan ann) (classItem inner)
        ClassItemError err inner -> either (Left . ClassItemError err) (Right . DeclError err) (classItem inner)
        ClassItemDataFamilyDecl familyDecl -> Right (DeclDataFamilyDecl familyDecl)
        _ -> Left item
    instanceItem item =
      case item of
        InstanceItemSourceSpan ann inner -> either (Left . InstanceItemSourceSpan ann) (Right . DeclSourceSpan ann) (instanceItem inner)
        InstanceItemError err inner -> either (Left . InstanceItemError err) (Right . DeclError err) (instanceItem inner)
        InstanceItemDataFamilyInst familyInst -> Right (DeclDataFamilyInst familyInst)
        _ -> Left item

-- | The class head of each associated data family, by the family name. The
-- family parameters that the class also binds share the class parameter
-- kinds, but 'hoistAssociatedDataFamilies' moves the family out of its
-- class, so the header registration finds the class here.
associatedDataFamilyClasses :: [Decl] -> Map GlobalName (BinderHead UnqualifiedName)
associatedDataFamilyClasses declarations =
  Map.fromList
    [ (key, classDeclHead classDecl)
    | DeclClass classDecl <- map peelDeclSourceSpan declarations,
      ClassItemDataFamilyDecl familyDecl <- map peelClassDeclItemSourceSpan (classDeclItems classDecl),
      Just key <- [resolvedTypeKey (binderHeadName (dataFamilyDeclHead familyDecl))]
    ]

-- | Keep explicit roles in the checked interface. A data type keeps its
-- explicit nominal roles. A class keeps its explicit representational
-- roles, because a class parameter is nominal without an annotation.
registerRoleAnnotations :: Decl -> TcM ()
registerRoleAnnotations declaration = case peelDeclSourceSpan declaration of
  DeclRoleAnnotation annotation -> do
    declared <- lookupDeclaredTyCon (roleAnnotationName annotation)
    case declared of
      Just constructor -> do
        let key = tyConKey (tciTyCon constructor)
            roles = roleAnnotationRoles annotation
        -- The check compares the annotation with the roles that the
        -- declaration needs. Thus it comes before the annotation is stored.
        dataType <- lookupDataType (tciTyCon constructor)
        forM_ dataType $ \dataInfo -> checkRoleAnnotation (tciName constructor) dataInfo roles
        modifyDeclarations $ \state ->
          state
            { tcsDataTypes =
                Map.adjust (\dataInfo -> dataInfo {dtiAnnotatedRoles = map annotatedParameterRole roles}) key (tcsDataTypes state),
              tcsClasses =
                Map.adjust (\classInfo -> classInfo {ciRepresentationalRoles = map (== RoleRepresentational) roles}) key (tcsClasses state)
            }
      Nothing -> pure ()
  _ -> pure ()
  where
    annotatedParameterRole role = case role of
      RoleNominal -> Just Env.NominalRole
      RoleRepresentational -> Just Env.RepresentationalRole
      RolePhantom -> Just Env.PhantomRole
      _ -> Nothing

checkModuleSignatures :: [Extension] -> Map Entity UserSig -> TcM (Map Entity CheckedSig)
checkModuleSignatures extensions signatures = do
  checked <- traverse checkUserSig signatures
  if PolyKinds `elem` extensions
    then traverse generalizeSignatureKinds checked
    else traverse defaultSignatureKinds checked
  where
    defaultSignatureKinds signature = do
      let defaultKinds = if checkedSigPartial signature then defaultPartialSchemeKinds else defaultTypeSchemeKinds
      scheme <- defaultKinds (checkedSigScheme signature)
      pure signature {checkedSigScheme = scheme}

-- | Quantify implicit kind variables before the signature enters the environment.
generalizeSignatureKinds :: CheckedSig -> TcM CheckedSig
generalizeSignatureKinds signature = do
  scheme <- generalizeSchemeKinds (checkedSigPartial signature) (checkedSigScheme signature)
  pure signature {checkedSigScheme = scheme}

globalStateKeys :: TcDeclarations -> GlobalStateKeys
globalStateKeys state =
  GlobalStateKeys
    { globalTerms = tcsGlobalTerms state,
      globalTyCons = tcsGlobalTyCons state,
      globalDataTypes = tcsDataTypes state,
      globalClasses = tcsClasses state,
      globalInstances = tcsInstances state,
      globalDataFamilyInstances = tcsDataFamilyInstances state,
      globalTypeFamilyInstances = tcsTypeFamilyInstances state,
      globalPatSyns = tcsPatSyns state
    }

-- | Complete each type declaration group before its users constrain its kinds.
--
-- A hoisted associated data family depends on its class. The class and the
-- family share the kinds of the class parameters, and the class
-- registration settles them. Thus, an instance of the family, which
-- depends only on the family, comes after the class, as in GHC. Without
-- this dependency, @data instance Adaptation NoAdaptation i i e@ can set
-- the shared kinds to the kinds of its arguments before the class reads
-- its own annotations, as @(t :: k)@.
--
-- In a cycle, a use of a class that has a standalone kind signature needs
-- only the signature. Thus, the cycle breaks at that class, as in GHC. In
-- @type Sub (p :: k -> Type) = forall a. p a -> Dict (Is p a)@ with a
-- signature for @Is@, and @class Rep r where get :: Sub r@ with @class Rep
-- r => Is r a@, the kind of @Sub@ is general before @Rep@ uses it. The
-- headers of all the groups of such a component come before the groups.
--
-- A class whose head gives a kind without variables to each parameter is
-- the same. In @class F (f :: Type -> Type) where { type P f :: f k ->
-- Type; with :: P f a -> (Pure f a => r) -> r }@ and @class Pure f a where
-- pure' :: P f a@, the kind of @a@ is @f k@ for the @f@ of @Pure@. If the
-- method of @F@ came first, it would be @f k@ for the @f@ of @F@.
structuralDeclComponents :: Map GlobalName (BinderHead UnqualifiedName) -> [((Text, Text), Decl)] -> [[[((Text, Text), Decl)]]]
structuralDeclComponents associatedClasses declarations = map flatten (stronglyConnCompR nodes)
  where
    numbered = zip [0 :: Int ..] declarations
    owners = Map.fromList [(key, index) | (index, (_, declaration)) <- numbered, key <- declarationTypeKeys declaration <> declarationDataConKeys declaration]
    nodes = [(declaration, index, dependencies (snd declaration) <> classDependencies (snd declaration)) | (index, declaration) <- numbered]
    classDependencies declaration =
      [ owner
      | familyKey <- associatedFamilyKeys declaration,
        Just classHead <- [Map.lookup familyKey associatedClasses],
        Just classKey <- [resolvedTypeKey (binderHeadName classHead)],
        Just owner <- [Map.lookup classKey owners]
      ]
    associatedFamilyKeys declaration =
      case peelDeclSourceSpan declaration of
        DeclDataFamilyDecl {} -> declarationTypeKeys declaration
        _ -> []
    signatures = collectStandaloneKindSignatures (map snd declarations)
    kindResolutions declaration =
      concat [collectResolutions resolvedOf kind | key <- declarationTypeKeys declaration, Just kind <- [Map.lookup key signatures]]
    -- A binding registers no type, and no declaration depends on it. The
    -- order of the other declarations is the same without its references,
    -- and a walk of each body is not necessary.
    dependencies declaration
      | DeclValue {} <- peelDeclSourceSpan declaration = []
      | otherwise = typeDependencies declaration
    typeDependencies declaration =
      [ owner
      | resolution <- collectResolutions resolvedOf declaration <> kindResolutions declaration,
        EntityGlobal global <- [resolutionTarget resolution],
        Just owner <- [Map.lookup global {globalNameNamespace = resolutionNamespace resolution} owners]
      ]
    flatten (AcyclicSCC (declaration, _, _)) = [[declaration]]
    flatten (CyclicSCC group)
      | any (\(_, index, _) -> index `Set.member` kindedClasses) group =
          [ [declaration | (declaration, _, _) <- flattenSCC component]
          | component <- stronglyConnCompR [(declaration, index, filter (`Set.notMember` kindedClasses) owned) | (declaration, index, owned) <- group]
          ]
      | otherwise = [[declaration | (declaration, _, _) <- group]]
    -- The class declarations that have a standalone kind signature or a
    -- complete kind in the head.
    kindedClasses =
      Set.fromList
        [ index
        | (index, (_, declaration)) <- numbered,
          DeclClass classDecl <- [peelDeclSourceSpan declaration],
          any (`Map.member` signatures) (declarationTypeKeys declaration) || headGivesKind (classDeclHead classDecl)
        ]
    headGivesKind classHead =
      let params = binderHeadParams classHead
       in not (null params) && all (maybe False (null . freeTypeVars) . tyVarBinderKind) params

-- | The type declarations of a component in the order of their headers.
--
-- A header kind or a standalone kind signature can name another type
-- constructor of the component. That constructor must have its own kind
-- first. In @type NDFamily :: forall (name :: Name) -> forall (ks :: Params
-- name). ParamsProxy name ks -> ...@, the signature gives @name@ and @ks@ to
-- @ParamsProxy@. If the signature came first, the provisional kind of
-- @ParamsProxy@ would take the signature variables, and then disagree with
-- the header @type ParamsProxy (name :: Name) (ks :: Params name)@.
--
-- In a cycle, all signatures of the cycle come first, and then all headers,
-- in source order. A hoisted associated data family comes after its class,
-- as in 'structuralDeclComponents'.
headerDeclGroups :: Map GlobalName (BinderHead UnqualifiedName) -> Map GlobalName Type -> [Decl] -> [[Decl]]
headerDeclGroups associatedClasses signatures declarations = map flatten (stronglyConnComp nodes)
  where
    numbered = [(index, declaration) | (index, declaration) <- zip [0 :: Int ..] declarations, not (null (declarationTypeKeys declaration))]
    owners = Map.fromList [(key, index) | (index, declaration) <- numbered, key <- declarationTypeKeys declaration <> declarationDataConKeys declaration]
    nodes = [((index, declaration), index, dependencies declaration <> classDependencies declaration) | (index, declaration) <- numbered]
    classDependencies declaration =
      [ owner
      | familyKey <- associatedFamilyKeys declaration,
        Just classHead <- [Map.lookup familyKey associatedClasses],
        Just classKey <- [resolvedTypeKey (binderHeadName classHead)],
        Just owner <- [Map.lookup classKey owners]
      ]
    associatedFamilyKeys declaration =
      case peelDeclSourceSpan declaration of
        DeclDataFamilyDecl {} -> declarationTypeKeys declaration
        _ -> []
    headerKinds declaration =
      declarationHeaderKinds declaration <> [kind | key <- declarationTypeKeys declaration, Just kind <- [Map.lookup key signatures]]
    dependencies declaration =
      [ owner
      | resolution <- collectResolutions resolvedOf (headerKinds declaration),
        EntityGlobal global <- [resolutionTarget resolution],
        Just owner <- [Map.lookup global {globalNameNamespace = resolutionNamespace resolution} owners]
      ]
    flatten (AcyclicSCC (_, declaration)) = [declaration]
    flatten (CyclicSCC group) = map snd (sortOn fst group)

-- | The kinds that the header of a type declaration writes: the parameter
-- kinds and the result kind. The body is not part of the header.
declarationHeaderKinds :: Decl -> [Type]
declarationHeaderKinds declaration =
  case peelDeclSourceSpan declaration of
    DeclData info -> binderKinds (dataDeclHead info) <> maybeToList (dataDeclKind info)
    DeclTypeData info -> binderKinds (dataDeclHead info) <> maybeToList (dataDeclKind info)
    DeclNewtype info -> binderKinds (newtypeDeclHead info) <> maybeToList (newtypeDeclKind info)
    DeclTypeSyn info -> binderKinds (typeSynHead info)
    DeclDataFamilyDecl info -> binderKinds (dataFamilyDeclHead info) <> maybeToList (dataFamilyDeclKind info)
    DeclTypeFamilyDecl info -> mapMaybe tyVarBinderKind (typeFamilyDeclParams info) <> maybeToList (typeFamilyResultKindType info)
    DeclClass info -> binderKinds (classDeclHead info) <> concatMap (declarationHeaderKinds . DeclTypeFamilyDecl) (classDeclTypeFamilies info)
    _ -> []
  where
    binderKinds = mapMaybe tyVarBinderKind . binderHeadParams

-- | The keys of the data constructors a declaration binds. A promoted
-- constructor in a kind or a type takes its kind from the declaration, so a
-- declaration that uses one depends on the declaration that binds it.
declarationDataConKeys :: Decl -> [GlobalName]
declarationDataConKeys declaration =
  case peelDeclSourceSpan declaration of
    DeclData info -> concatMap constructorKeys (dataDeclConstructors info)
    DeclTypeData info -> concatMap constructorKeys (dataDeclConstructors info)
    DeclNewtype info -> maybe [] constructorKeys (newtypeDeclConstructor info)
    _ -> []
  where
    constructorKeys constructor =
      [key | DeclaredDataCon name <- dataConIdentities constructor, Just key <- [resolvedTypeKey name]]

-- | Infer the open parameter kinds of a declaration group that are
-- dependent parameters of the same type constructor.
--
-- In @type family Case a x (l :: L a) t@, the parameter @a@ is a visible
-- dependent binder, and the kind of @x@ is open. An equation of the group
-- can use @Case a y l 'True@ with @y :: a@ for its own variable @a@. The
-- kind of @x@ must then be the binder @a@ of 'Case'. It must not be the
-- variable of one equation, because another equation has another variable.
-- @singletons@ makes such families for a local function that has a type
-- signature with a scoped type variable, as the local @nub'@ of @nub@.
--
-- A data constructor of the group gives such a kind too: its context can
-- make the open kind of a data type the same as the result of a family.
--
-- The check of each equation and of each data type is a trial, and the
-- state then goes back. A type constructor gets only the kinds that name
-- its own binders and the kinds without variables. The trials repeat while they find a kind.
inferDependentParamKinds :: [((Text, Text), Decl)] -> TcM ()
inferDependentParamKinds group = do
  state <- getTcState
  let infos = mapMaybe (`stateTyCon` state) (concatMap (declarationTypeKeys . snd) group)
      candidates = [(tciTyCon info, binders) | info <- infos, binders@(_ : _) <- [visibleDependentBinders (tciKindScheme info)]]
      checks = concat [declarationChecks origin (peelDeclSourceSpan declaration) | (origin, declaration) <- group]
      rounds = do
        found <- or <$> mapM (trial candidates) checks
        when found rounds
  unless (null candidates || null checks) rounds
  where
    -- The checks of a declaration. Each check gives types that apply the
    -- type constructors of the group.
    declarationChecks origin declaration =
      case declaration of
        DeclTypeFamilyDecl familyDecl ->
          [ maybe [] (\info -> [tfiiLeft info, tfiiRight info]) <$> checkTypeFamilyEquation origin True [] equation
          | equation <- fromMaybe [] (typeFamilyDeclEquations familyDecl)
          ]
        DeclData dataDecl | hasOpenKindVariables dataDecl -> [dataConstructorTypes origin dataDecl]
        _ -> []
    dataConstructorTypes origin dataDecl = do
      _ <- registerDataConstructors False origin dataDecl
      maybeInfo <- lookupDeclaredTyCon (binderHeadName (dataDeclHead dataDecl))
      case maybeInfo of
        Nothing -> pure []
        Just info -> map dciResTy . concat <$> mapM (checkedDataConInfos False (tciTyCon info)) (dataDeclConstructors dataDecl)
    -- A use of the type constructor instantiates the binders of the stored
    -- kind. Thus the stored kind must show the binders that a trial found.
    storeKind tyCon = do
      maybeInfo <- lookupTyConByIdentity tyCon
      forM_ maybeInfo $ \info -> do
        let Scheme inferred specified predicates body = tciKindScheme info
        zonked <- zonkKind body
        replaceTyConEnvPermanent info {tciKindScheme = Scheme inferred specified predicates zonked}
    trial candidates check = do
      open <- concat <$> mapM (\(tyCon, binders) -> map (tyCon,binders,) . nub <$> tyConKindMetas tyCon) candidates
      if null open
        then pure False
        else do
          before <- saveTcSnapshot
          types <- check
          closedKinds <- mapM (\(_, _, meta) -> closedKind <$> zonkKind (TcMetaTv meta)) open
          -- The kind of a use of a closed family waits for the kind of the
          -- family. Relate them, as at the end of the group.
          settleFamilyResultKindUses
          solutions <- forM (zip open closedKinds) $ \((tyCon, binders, meta), closed) -> do
            kind <- zonkKind (TcMetaTv meta)
            pure (meta, closed <|> dependentKind tyCon binders kind types)
          restoreTcSnapshot before
          found <- or <$> mapM (uncurry solve) solutions
          when found (mapM_ (storeKind . fst) candidates)
          pure found
    solve meta maybeKind =
      case maybeKind of
        Nothing -> pure False
        Just kind -> do
          solution <- readMetaTv meta
          let known = isNothing solution && null (tcTypeMetas kind)
          when known (writeMetaTv meta kind)
          pure known
    -- A kind without variables, such as the kind of the pattern @'True@. A
    -- different trial can need it to find a kind that names a binder.
    closedKind kind
      | null (freeKindVariables kind), null (tcTypeMetas kind) = Just kind
      | otherwise = Nothing
    -- The kind with the binders of the type constructor in place of the
    -- variables that an application in the types gives them.
    -- A family result can name the binders already.
    dependentKind tyCon binders kind types =
      listToMaybe $
        [ kind
        | variables@(_ : _) <- [map tvUnique (freeKindVariables kind)],
          all (`elem` map (tvUnique . snd) binders) variables
        ]
        <> [ applySubst (Map.fromList renaming) kind
           | variables@(_ : _) <- [nub (map tvUnique (freeKindVariables kind))],
             arguments <- concatMap (applicationsOf tyCon) types,
             let renaming = [(tvUnique variable, TcTyVar binder) | (position, binder) <- binders, TcTyVar variable : _ <- [drop position arguments]],
             all (`elem` map fst renaming) variables
           ]
    applicationsOf tyCon ty =
      case ty of
        TcFunTy argument result -> applicationsOf tyCon argument <> applicationsOf tyCon result
        _ ->
          case collectTypeApplications ty of
            (TcTyConApp constructor kindArguments headArguments, arguments) ->
              let allArguments = headArguments <> arguments
               in [allArguments | constructor == tyCon] <> concatMap (applicationsOf tyCon) (kindArguments <> allArguments)
            (_, arguments) -> concatMap (applicationsOf tyCon) arguments

-- | Generalize data, newtype, and synonym kinds in their module extension scope.
generalizeDeclarationKinds :: [(Text, Text)] -> Set.Set GlobalName -> TcM ()
generalizeDeclarationKinds polyKindOrigins keys = do
  state <- getsDeclarations id
  let constructors = Map.filter (\info -> tciFlavor info `elem` [DataTyCon, NewtypeTyCon, SynonymTyCon, ClassTyCon, TypeFamilyTyCon, DataFamilyTyCon] && (packageIdText (tyConPackageId (tciTyCon info)), tyConModuleName (tciTyCon info)) `elem` polyKindOrigins) (Map.restrictKeys (tcsGlobalTyCons state) keys)
  generalizedKinds <- traverse generalizeDataKindInfo constructors >>= traverse zonkSynonymBody
  -- A class parameter that the kind of a later parameter names, as the @f@
  -- and @x@ of @class ShowSingApply' (f :: a ~> Type) (x :: a) (z :: Apply f
  -- x)@, is a variable of the generalized kind. It is a visible dependent
  -- binder, not also a kind variable of the class.
  let classes = tcsClasses state
      classParams key = maybe [] ciTyVars (Map.lookup key classes)
      markDependent key info =
        case tciKindScheme info of
          scheme@(Scheme inferred specified predicates body)
            | tciFlavor info == ClassTyCon,
              let variables = inferred <> specified
                  dependent = [(position, param) | (position, param) <- zip [0 ..] (classParams key), tvUnique param `elem` map tvUnique variables],
              not (null dependent),
              null (visibleDependentBinders scheme) ->
                info {tciKindScheme = Scheme inferred specified (predicates <> map (uncurry visibleDependentPred) dependent) body}
          _ -> info
      generalized = Map.mapWithKey markDependent generalizedKinds
  -- Only the classes among the generalized constructors change. A map
  -- over every class would read every imported class, and an imported
  -- interface can hold them as facts that decode on demand.
  let updateClass constructor info = info {ciKindTyVars = case tciKindScheme constructor of ForAll variables _ _ -> filter ((`notElem` map tvUnique (ciTyVars info)) . tvUnique) variables}
      updateClasses classes' = Map.foldrWithKey (\key constructor -> Map.adjust (updateClass constructor) key) classes' generalized
  modifyDeclarations (\current -> current {tcsGlobalTyCons = generalized `Map.union` tcsGlobalTyCons current, tcsClasses = updateClasses (tcsClasses current)})

-- | Zonk the stored body of a synonym after the kind generalization of its
-- group. The body can use a kind variable of a parameter kind as a type.
-- In @type GetName2 k = GetName k@ with @type GetName (e :: Attribute a
-- global) = a@, the body is the meta variable for @a@ in the kind of @k@.
-- The generalization makes this meta variable a kind variable of
-- @GetName2@. The later defaulting of kinds does not zonk a meta variable
-- of a type, thus the body must get the kind variable here.
zonkSynonymBody :: TyConInfo -> TcM TyConInfo
zonkSynonymBody info =
  case tciTypeSynonym info of
    Just synonym -> do
      body <- traverse zonkType (tsiBody synonym)
      pure info {tciTypeSynonym = Just synonym {tsiBody = body}}
    Nothing -> pure info

generalizeDataKindInfo :: TyConInfo -> TcM TyConInfo
generalizeDataKindInfo info = do
  scheme <- generalizeDataKind (tciKindScheme info)
  pure info {tciKindScheme = scheme}

generalizeDataKind :: TypeScheme -> TcM TypeScheme
generalizeDataKind scheme@(ForAll variables predicates body) = do
  kinds <- getKinds
  open <- zonkKind body
  -- GHC does not quantify a data type over a levity or a representation.
  -- It defaults them to lifted. Thus @data STRef s a = STRef (MutVar# s a)@
  -- gets @a :: Type@, although 'MutVar#' accepts an unlifted value.
  forM_ (nub (collectMetaVars open)) $ \meta -> do
    metaKind <- readMetaTvKind meta >>= zonkKind
    case metaKind of
      KLevity -> writeMetaTv meta (TcTyCon (kindsDataCon kinds "Lifted" 0) [])
      KRuntimeRep -> writeMetaTv meta (liftedRep kinds)
      _ -> pure ()
  kind <- zonkKind open
  -- A kind argument of the kind is also a kind of the declaration. In
  -- @data F :: Proxy ks -> Type@, the kind of @ks@ is the kind argument of
  -- @Proxy@. Each use of @F@ gives it a new value. A representation or a
  -- levity in a kind argument stays open, as before: the module settles it.
  let kindMetas = collectMetaVars kind
      representationMeta meta = do
        metaKind <- readMetaTvKind meta >>= zonkKind
        pure $ case metaKind of
          KLevity -> True
          KRuntimeRep -> True
          _ -> False
  argumentMetas <- filterM (fmap not . representationMeta) (declarationKindMetas kind)
  let metas = nub (kindMetas <> argumentMetas)
  -- A kind variable keeps the kind of its meta. In @type FMap = Map@ with
  -- @data Map :: (a -> b -> Type) -> f a -> f b -> Type@, the variable
  -- for @f@ has the kind @Type -> Type@.
  --
  -- The open metas of that kind become variables first. In @type family L x
  -- where L x = 'Proxy@, the result kind is @Proxy \@k0 t0@, and @t0@ has the
  -- kind @k0@. The variable for @t0@ needs the variable for @k0@ in its kind.
  ordered <- metasWithKindMetas metas
  forM_ (zip [0 :: Int ..] ordered) $ \(index, meta) -> do
    metaKind <- readMetaTvKind meta >>= zonkKind
    variable <- freshSkolemTvOfKind ("k" <> T.pack (show index)) metaKind
    writeMetaTv meta (TcTyVar variable)
  kind' <- zonkKind kind
  -- A variable of the scheme keeps the zonked kind, and a kind variable
  -- that its kind names comes before it.
  variables' <- forM variables $ \variable -> (`setTyVarKind` variable) <$> zonkKind (tvKind variable)
  pure (headerKindScheme (Just scheme) (closeKindVariables (variables' <> freeKindVariables kind')) predicates kind')

-- | The metas of the kind of a declaration, with the metas of its kind
-- arguments. See 'generalizeDataKind'.
declarationKindMetas :: TcType -> [Unique]
declarationKindMetas kind =
  case kind of
    TcMetaTv unique -> [unique]
    _ -> foldMapTypeParts (const mempty) declarationKindMetas kind

annotateModuleDerivingTc :: [Extension] -> Module -> TcM Module
annotateModuleDerivingTc extensions modu = do
  declarations <- mapM (annotateDeclDerivingTc extensions (resolvedModuleOrigin modu)) (moduleDecls modu)
  pure modu {moduleDecls = declarations}

-- | Append the instance declarations that the deriving plans of a module
-- generate, registered like source instances so that the signatures and
-- bodies checked afterwards can use them.
registerDerivedInstances :: (TcDerivingPlan -> Bool) -> Module -> TcM Module
registerDerivedInstances selected modu = do
  generated <- generateDerivedInstances selected origin modu
  mapM_ (registerStructuralDecl origin) generated
  pure modu {moduleDecls = moduleDecls modu <> generated}
  where
    origin = resolvedModuleOrigin modu

annotateDeclDerivingTc :: [Extension] -> (Text, Text) -> Decl -> TcM Decl
annotateDeclDerivingTc extensions origin = go Nothing
  where
    go declSpan decl =
      case decl of
        DeclSourceSpan annotation inner -> DeclSourceSpan annotation <$> go (knownSourceSpan annotation <|> declSpan) inner
        DeclTc info inner -> DeclTc info <$> go declSpan inner
        DeclError err inner -> DeclError err <$> go declSpan inner
        DeclData dataDecl -> do
          clauses <- annotateAttachedDerivingTc extensions DataTyCon (dataDeclHead dataDecl) (dataDeclDeriving dataDecl)
          pure (DeclData dataDecl {dataDeclDeriving = clauses})
        DeclNewtype newtypeDecl -> do
          clauses <- annotateAttachedDerivingTc extensions NewtypeTyCon (newtypeDeclHead newtypeDecl) (newtypeDeclDeriving newtypeDecl)
          pure (DeclNewtype newtypeDecl {newtypeDeclDeriving = clauses})
        DeclStandaloneDeriving derivingDecl -> annotateStandaloneDerivingTc extensions derivingDecl
        DeclDataFamilyInst familyInst
          | not (null (dataFamilyInstDeriving familyInst)) -> do
              maybeInfo <- lookupDataFamilyInstanceInfo origin familyInst
              case maybeInfo of
                Just info -> do
                  clauses <- annotateDataFamilyInstDerivingTc extensions info (dataFamilyInstDeriving familyInst)
                  pure (DeclDataFamilyInst familyInst {dataFamilyInstDeriving = clauses})
                Nothing -> do
                  emitWarning Nothing declSpan (OtherError "the data family instance has no checked metadata; no instance is derived")
                  pure decl
        _ -> pure decl

-- | Collect type signatures from a list of declarations.
collectUserSigs :: [Decl] -> TcM (Map Entity UserSig)
collectUserSigs decls = do
  signatures <- concat <$> mapM (extractSig Nothing) decls
  foldM insertSignature Map.empty signatures
  where
    insertSignature collected (key, signature)
      | Map.member key collected = abortTc ("duplicate source signature key: " <> show key)
      | otherwise = pure (Map.insert key signature collected)
    extractSig ambient (DeclTypeSig names ty) = typeSigs False ambient names ty
    extractSig ambient (DeclForeign foreignDecl)
      | isForeignImport foreignDecl =
          do
            key <- resolvedUnqualifiedTermKey (foreignName foreignDecl)
            let name = unqualifiedNameText (foreignName foreignDecl)
                sigSp = ambient <|> unqualifiedNameSpan (foreignName foreignDecl) <|> typeSpan (foreignType foreignDecl)
            pure [(key, UserSig name (foreignType foreignDecl) sigSp False)]
    extractSig ambient (DeclSourceSpan ann inner) =
      extractSig (knownSourceSpan ann <|> ambient) inner
    extractSig ambient (DeclTc _ inner) = extractSig ambient inner
    extractSig ambient (DeclError _ inner) = extractSig ambient inner
    extractSig ambient (DeclPatSynSig names ty) = typeSigs True ambient names ty
    extractSig _ _ = pure []
    typeSigs isPatSyn ambient names ty =
      mapM
        ( \n -> do
            key <- resolvedUnqualifiedTermKey n
            let name = unqualifiedNameText n
                sigSp = ambient <|> unqualifiedNameSpan n <|> typeSpan ty
            pure (key, UserSig name ty sigSp isPatSyn)
        )
        names

checkUserSig :: UserSig -> TcM CheckedSig
checkUserSig userSig = do
  scheme <-
    if userSigIsPatSyn userSig
      then patSynSigToScheme (userSigType userSig)
      else sigToScheme (userSigType userSig)
  pure
    CheckedSig
      { checkedSigName = userSigName userSig,
        checkedSigScheme = scheme,
        checkedSigSpan = userSigSpan userSig,
        checkedSigScopedNames = explicitForallNames (userSigType userSig),
        checkedSigPartial = hasWildcardType (userSigType userSig),
        checkedSigExtraConstraints = hasExtraConstraintsWildcard (userSigType userSig)
      }

registerStructuralDecl :: (Text, Text) -> Decl -> TcM [TcBindingResult]
registerStructuralDecl origin (DeclData dataDecl) = registerDataConstructors False origin dataDecl
registerStructuralDecl origin (DeclTypeData dataDecl) = registerDataConstructors True origin dataDecl
registerStructuralDecl origin (DeclNewtype newtypeDecl) = registerNewtypeConstructor origin newtypeDecl
registerStructuralDecl origin (DeclDataFamilyInst familyInst) = registerDataFamilyInstance origin familyInst
registerStructuralDecl origin (DeclTypeFamilyDecl familyDecl) = registerClosedTypeFamilyEquations origin familyDecl
registerStructuralDecl origin (DeclTypeFamilyInst familyInst) = registerTypeFamilyInstance origin familyInst
registerStructuralDecl origin (DeclClass classDecl) = registerClassDecl origin classDecl
registerStructuralDecl origin (DeclInstance instanceDecl)
  | Just TcDerivedInstance {tcDerivedByClause = True} <- instanceDeclDerived instanceDecl = withUndecidableInstances (registerInstanceDecl origin instanceDecl)
  | otherwise = registerInstanceDecl origin instanceDecl
-- An instance of a deriving clause takes its context from the instance
-- that it coerces or from the fields of the type. GHC checks the
-- functional dependencies of such an instance with the liberal coverage
-- condition, also without UndecidableInstances: @newtype MFSolverT v n m
-- a = ... deriving (MonadReader s)@ has the context @MonadReader s m@,
-- which gives @s@ from @m@. A standalone deriving declaration states its
-- context, and GHC checks it as a written instance.
registerStructuralDecl origin (DeclSourceSpan _ inner) = registerStructuralDecl origin inner
registerStructuralDecl origin (DeclTc _ inner) = registerStructuralDecl origin inner
registerStructuralDecl origin (DeclError _ inner) = registerStructuralDecl origin inner
registerStructuralDecl _ _ = pure []

isInstanceDecl :: Decl -> Bool
isInstanceDecl (DeclSourceSpan _ inner) = isInstanceDecl inner
isInstanceDecl (DeclTc _ inner) = isInstanceDecl inner
isInstanceDecl (DeclError _ inner) = isInstanceDecl inner
isInstanceDecl DeclInstance {} = True
isInstanceDecl _ = False
