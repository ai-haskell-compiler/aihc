{-# LANGUAGE LambdaCase #-}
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
    tbName,
  )
where

import Aihc.Resolve (Identifier (..), OperatorFixity (..), Package (..), PackageId (..), ResolutionNamespace (..), Resolved (..), ResolvedModule (..), defaultOperatorFixity, displayIdentifier, resolvedOf)
import Aihc.Tc.Annotations
  ( TcAnnotated (..),
    TcAnnotation (..),
    TcClassAnnotation (..),
    TcClassMethodAnnotation (..),
    TcDerivedInstance (..),
    TcDerivingPlan (..),
    TcDictBinderAnnotation (..),
    TcForeignAbiType (..),
    TcForeignCApi (..),
    TcForeignCApiKind (..),
    TcForeignEffect (..),
    TcForeignImportAnnotation (..),
    TcForeignImportInfo (..),
    TcForeignMarshal (..),
    TcForeignSafety (..),
    TcForeignTarget (..),
    TcInstanceAnnotation (..),
    TcInstanceMethodAnnotation (..),
    TcModuleIdentity (..),
    renderTcType,
    typeAnnotation,
  )
import Aihc.Tc.Constraint
import Aihc.Tc.Coverage (checkModuleCoverage)
import Aihc.Tc.Deriving (annotateAttachedDerivingTc, annotateDataFamilyInstDerivingTc, annotateStandaloneDerivingTc)
import Aihc.Tc.Deriving.Cast (checkCoercedInstance)
import Aihc.Tc.Deriving.Context (functorClassTyCon, inferDerivingContexts, isContextFreeStockPlan, settleContextFreePlans, typeTyVars)
import Aihc.Tc.Deriving.Generate (generateDerivedInstances)
import Aihc.Tc.Env (AssociatedTypeInfo (..), CType (..), ClassInfo (..), CompleteSet (..), DataConFieldInfo (..), DataConFieldUnpack (..), DataConInfo (..), DataConSourceForm (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), FieldRep (..), FunDep (..), InstanceEnv, InstanceInfo (..), PatSynDirection (..), PatSynInfo (..), RecordHead (..), TyConFlavor (..), TyConInfo (..), TypeFamilyInstanceInfo (..), TypeSynonymInfo (..), addInstanceEnv, dataConArgTypes, dataFamilyAxiomKey, dataFamilyAxiomName, dataFamilyRepresentationName, instanceEnvSince, instanceIsForClass, typeFamilyAxiomKey, typeFamilyAxiomName)
import Aihc.Tc.Env qualified as Env (Role (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Evidence (Coercion (..), EvTerm (..), EvVar)
import Aihc.Tc.FamilyOverlap (FamilyInstance (..))
import Aihc.Tc.Finalize (finalizeModuleTc, recordSchemeKindArguments)
import Aihc.Tc.FunDep (checkInstanceFunDeps, classDependencyArguments)
import Aihc.Tc.Generalize (GroupQuantification (..), collectMetaVars, generalizeAndCommit, generalizeAndCommitWithInterior, generalizeGroupAndCommit, nubOrd, predMetaVars, quantifiableEquality, reachableMetaVars)
import Aihc.Tc.Generate.Bind (annotateRecursiveTermOccurrences, checkPatternBinding, freeVarsDecl, freeVarsMatch, inferRhsWithLocals)
import Aihc.Tc.Generate.Expr (checkExpr, checkRhs, inferExpr)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Generate.PatternBranch (solvePatternBranch)
import Aihc.Tc.Instantiate (Instantiation (..), instantiate, instantiateWithArgs)
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeKindMetas, generalizeKindMetasExcept, generalizeMetasOfKinds, metasWithKindMetas)
import Aihc.Tc.Kind (ParamInfo (..), TvKindEnv, floatResultQuantifiersFrom, sigmaRequiredSlots, prenexPolytype, checkRuntimeType, checkSurfaceType, checkClassArguments, convertSurfaceTypeWithKinds, inlineDeclaredKind, defaultKindMetas, explicitForallNames, flattenSurfaceContext, floatResultQuantifiers, freeTypeVars, freshKindMeta, hasExtraConstraintsWildcard, hasWildcardType, instanceHeadArguments, makeParamEnv, makeParamEnvWith, patSynSigToScheme, prenexKindForallsFrom, scopedSigTyVars, settleFamilyResultKindUses, sigToScheme, splitSigma, completeHeaderKindScheme, standaloneKindSigToScheme, substituteAvoidingCapture, substitutePredAvoidingCapture, surfaceContextToPreds, surfaceTypeSpan, takeVisibleArgumentKinds, expandResultKindArrows, expandTcTypeSynonyms, hasPendingSynonymResult, tcTypeKind, tyConKindFromParams, tyConKindFromParamsWith, unifyKinds, unifyKindsAt, zonkKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Solve (SolveResult (..), partitionTrappedCts, reportEqError, solveInferredWanteds, solveWanteds, solveWithImpls)
import Aihc.Tc.Solve.Defaulting (defaultAmbiguousMetas, headNormalForm)
import Aihc.Tc.Solve.Dict (DictResult (..), MatchableGivens (..), isDefaultedImplicitParam, reduceByInstance, reportUnsolvedDict, solveDict, solveDictWithGivens)
import Aihc.Tc.Solve.Equality (EqResult (..), solveEquality, solveGivenEquality, splitStuckEquality)
import Aihc.Tc.Solve.Family (isTypeFamilyTyCon, reclassifyIrreduciblePred)
import Aihc.Tc.Solve.FunDep (improveFunDeps)
import Aihc.Tc.Solve.InertSet (InertSet (..))
import Aihc.Tc.Solve.Injective (improveInjectivity)
import Aihc.Tc.Syntax
  ( noSourceSpan, SourceSpan,
    BangType (..),
    BinderHead (..),
    BuiltinCon (..),
    CallConv (..),
    CaseAlt (..),
    ClassDecl (..),
    ClassDeclItem (..),
    DataConDecl (..),
    DataDecl (..),
    DataFamilyDecl (..),
    DataFamilyInst (..),
    Decl (..),
    ExportSpec (..),
    Expr (..),
    ExprTc (..),
    Extension (..),
    FieldDecl (..),
    ForallTelescope (..),
    ForallVis (..),
    ForeignDecl (..),
    ForeignDirection (..),
    ForeignEntitySpec (..),
    ForeignSafety (..),
    FunctionalDependency (..),
    GadtBody (..),
    IEBundledMember (..),
    ImportDecl (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    IEEntityNamespace (..),
    InstanceOverlapPragma (..),
    ListMatch (..),
    Literal (..),
    LiteralMatch (..),
    LiteralSyntax (..),
    Match (..),
    MatchHeadForm (..),
    Module (..),
    Name (..),
    NameType (..),
    NewtypeDecl (..),
    OverloadedLiteralMatch (..),
    PatSynArgs (..),
    PatSynDecl (..),
    PatSynDir (..),
    PatSynEquations (..),
    Pattern (..),
    PatternTc (..),
    Pragma (..),
    PragmaType (..),
    PragmaUnpackKind (..),
    RecordField (..),
    ResolutionResult (..),
    Rhs (..),
    Role (..),
    RoleAnnotation (..),
    RuleBinder (..),
    RuleDecl (..),
    SourceSpan,
    TupleFlavor (..),
    TyVarBVisibility (..),
    TyVarBinder (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeFamilyEq (..),
    TypeFamilyInjectivity (..),
    TypeFamilyInst (..),
    TypeFamilyResultSig (..),
    TypeLiteral (..),
    TypeSynDecl (..),
    UnqualifiedName (..),
    ValueDecl (..),
    annotateDecl,
    annotateRhsCast,
    knownSourceSpan,
    binderHeadName,
    binderHeadParams,
    binderResolved,
    gadtBodyResultType,
    instanceHeadName,
    moduleExports,
    mkUnqualifiedName,
    moduleName,
    nameResolved,
    nameText,
    peelClassDeclItemSourceSpan,
    peelDataConSourceSpan,
    peelDeclSourceSpan,
    peelInstanceDeclItemSourceSpan,
    peelTypeHead,
    qualifyName,
    recordSelectorNames,
    setDataConTc,
    termResolved,
    tyVarBinderKind,
    tyVarBinderName,
    typeResolved,
    unqualifiedNameSourceSpan,
  )
import Aihc.Tc.Syntax.FromResolved (fromResolved)
import Aihc.Tc.Syntax.Traverse (collectResolutions, collectTcTypes)
import Aihc.Tc.TypeScheme (equivalentTypeSchemes, schemeToType, typeSchemeFromType)
import Aihc.Tc.Types
import Aihc.Tc.Unify (unifyTypes)
import Aihc.Tc.Unpack (decideConstructorRepresentations)
import Aihc.Tc.Validity (checkAssociatedInstanceIndices, checkDefaultSignatureShape, checkFamilyEquationPatterns, checkImportedFamilyInstances, checkInjectiveEquation, checkInstanceTermination, checkOwnFamilyInstances, checkRepeatedFamilyInstance, checkRoleAnnotation, checkSharedFieldResults)
import Aihc.Tc.Wiring (BuiltinDataCon (..), TcWiring (..), builtinDataCon)
import Aihc.Tc.Zonk (defaultPartialSchemeKinds, defaultPredKinds, defaultTyConKindScheme, defaultTyVarKinds, defaultTypeKinds, defaultTypeSchemeKinds, zonkType)
import Aihc.Tc.Zonk qualified as Zonk
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM, forM_, guard, mapAndUnzipM, replicateM, unless, void, when, zipWithM, zipWithM_, (<=<), (>=>))
import Data.Char (isAlpha, isAlphaNum, isSpace, ord)
import Data.Either (partitionEithers)
import Data.Graph (SCC (..), flattenSCC, stronglyConnComp, stronglyConnCompR)
import Data.IntSet qualified as IntSet
import Data.List (elemIndex, find, mapAccumL, nub, nubBy, partition, sortOn, zip4, (\\))
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | The innermost source span a declaration's annotations carry, or
-- 'Nothing' for a declaration the compiler synthesized.
peelDeclSpan :: Decl -> Maybe SourceSpan
peelDeclSpan = go Nothing
  where
    go ambient (DeclSourceSpan ann inner) = go (knownSourceSpan ann <|> ambient) inner
    go ambient (DeclTc _ inner) = go ambient inner
    go ambient (DeclError _ inner) = go ambient inner
    go ambient _ = ambient

-- | Result of type-checking a single binding.
data TcBindingResult = TcBindingResult
  { -- | Canonical binder identity: the key the binding is registered
    -- under, so that a consumer never has to reattach a package and
    -- module of its own. Symbolic binders are keyed without
    -- prefix-position parentheses, e.g. @++@ rather than @(++)@.
    tbKey :: !Entity,
    -- | Human-facing rendering for diagnostics and golden output.
    tbDisplayName :: !Text,
    tbType :: !TcType
  }
  deriving (Show, Read)

-- | The unqualified name the binding's key spells.
tbName :: TcBindingResult -> Text
tbName = termKeyName . tbKey

data UserSig = UserSig
  { userSigName :: !Text,
    userSigType :: !Type,
    userSigSpan :: !(Maybe SourceSpan),
    userSigIsPatSyn :: !Bool
  }
  deriving (Show)

data CheckedSig = CheckedSig
  { checkedSigName :: !Text,
    checkedSigScheme :: !TypeScheme,
    checkedSigSpan :: !(Maybe SourceSpan),
    -- | The names of the explicit @forall@ variables. They scope over the
    -- binding.
    checkedSigScopedNames :: ![Text],
    -- | Whether the signature has a wildcard. The checked body fills the
    -- wildcard in, and the binding is generalized over what it leaves open.
    checkedSigPartial :: !Bool,
    -- | Whether the context of the signature has the extra-constraints
    -- wildcard, as in @_ => a@. Then the binding is inferred, with the
    -- signature as the shape of its type.
    checkedSigExtraConstraints :: !Bool
  }
  deriving (Show)

-- | Give a module the identity of its package and name, which the checked
-- module keeps for the phases after the type checker. A module whose
-- declarations are all instances names no top-level entity of its own, so
-- the identity cannot come from a resolution.
withModuleIdentity :: Package -> Module -> Module
withModuleIdentity package modu =
  modu {moduleIdentity = Just (TcModuleIdentity (packageId package) (fromMaybe "Main" (moduleName modu)))}

-- | The syntax of a resolved module in the tree that the type checker
-- works on, with the source of its spans.
workingSyntax :: ResolvedModule -> Module
workingSyntax resolved = (fromResolved (resolvedModuleSyntax resolved)) {moduleSource = resolvedModuleSource resolved}

-- | The package and the name of a checked module.
resolvedModuleOrigin :: Module -> (Text, Text)
resolvedModuleOrigin resolvedModule =
  case moduleIdentity resolvedModule of
    Just (TcModuleIdentity packageId moduleName') -> (packageIdText packageId, moduleName')
    Nothing -> ("", fromMaybe "Main" (moduleName resolvedModule))

typeToScheme :: TcType -> TypeScheme
typeToScheme ty =
  let (tyVars, body) = peelForAlls ty
   in case body of
        TcQualTy predicates result -> specifiedScheme tyVars predicates result
        result -> specifiedScheme tyVars [] result

-- | The key a binding of this module gets. The module a binding is
-- recovered from is the module that declares it, so its origin is the
-- identity every consumer indexes it by.
originTermKey :: (Text, Text) -> Text -> Entity
originTermKey (package, moduleName') = GlobalTerm (PackageId package) moduleName'

-- | One data constructor that a declaration binds: a constructor the
-- source names, or a built-in form such as @(,)@, @(# | _ #)@ or @[]@,
-- which names nothing and whose identity the wiring supplies.
data DataConIdentity
  = DeclaredDataCon UnqualifiedName
  | BuiltinDataConIdentity BuiltinDataCon

dataConIdentities :: DataConDecl -> [DataConIdentity]
dataConIdentities dataConDecl =
  case dataConDecl of
    DataConSourceSpan _ inner -> dataConIdentities inner
    PrefixCon _ _ _ name _ -> [DeclaredDataCon name]
    InfixCon _ _ _ _ name _ -> [DeclaredDataCon name]
    RecordCon _ _ _ name _ -> [DeclaredDataCon name]
    GadtCon _ _ _ names _ -> map DeclaredDataCon names
    TupleCon _ _ _ flavor fields -> [BuiltinDataConIdentity (BuiltinTupleCon flavor (length fields))]
    UnboxedSumCon _ _ _ alternative arity _ -> [BuiltinDataConIdentity (BuiltinUnboxedSumCon alternative arity)]
    ListCon {} -> [BuiltinDataConIdentity BuiltinNilCon]

-- | The name a constructor has in the term environment. A declared
-- constructor is named by its source. A built-in one is named by the
-- identity the wiring gives it, which is the name every use of the form
-- looks up.
dataConIdentityName :: TcWiring -> DataConIdentity -> Text
dataConIdentityName wiring identity =
  case identity of
    DeclaredDataCon name -> unqualifiedNameText name
    BuiltinDataConIdentity builtin -> tyConName (builtinDataCon wiring builtin)

dataConNames :: DataConDecl -> TcM [Text]
dataConNames declaration = do
  wiring <- getWiring
  pure (map (dataConIdentityName wiring) (dataConIdentities declaration))

-- | The key one constructor of a declaration is registered under. A
-- constructor the source names has a resolver identity of its own; a
-- built-in form takes the identity of the type it declares, which is what
-- 'registerDataConWithResult' keys it by.
dataConIdentityKey :: TyCon -> DataConIdentity -> TcM Entity
dataConIdentityKey parent identity =
  case identity of
    DeclaredDataCon name -> resolvedUnqualifiedTermKey name
    BuiltinDataConIdentity builtin -> do
      wiring <- getWiring
      pure (tyConMemberTermKey parent (tyConName (builtinDataCon wiring builtin)))

-- | The keys of every constructor one declaration binds, in source order.
dataConKeys :: TyCon -> DataConDecl -> TcM [Entity]
dataConKeys parent = mapM (dataConIdentityKey parent) . dataConIdentities

binderBindingName :: UnqualifiedName -> (Text, Text)
binderBindingName name =
  (unqualifiedNameText name, renderBinderName name)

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

-- | Check a declaration with its span as the ambient span, so a diagnostic
-- the check emits without a span of its own reports at the declaration.
atDecl :: (Decl -> TcM a) -> Decl -> TcM a
atDecl check declaration = resetFunDepFuel >> withAmbientSpan (peelDeclSpan declaration) (check declaration)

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
    TcFunTy argument result -> kindedTyConKinds argument <> kindedTyConKinds result
    TcAppTy function argument -> kindedTyConKinds function <> kindedTyConKinds argument
    -- A kind meta that the kind of an inner binder mentions belongs to
    -- that binder. In @(forall g ys. NP g ys) -> NP f xs@, the kind
    -- argument of the inner @NP@ is the kind of @g@, not a kind of the
    -- signature.
    TcForAllTy variable body ->
      let inner = collectMetaVars (tvKind variable)
       in filter (not . any (`elem` inner) . collectMetaVars) (kindedTyConKinds body)
    TcQualTy predicates body -> concatMap predKindedTyConKinds predicates <> kindedTyConKinds body
    _ -> []

predKindedTyConKinds :: Pred -> [TcType]
predKindedTyConKinds predicate =
  case predicate of
    ClassPredApp _ classKindArguments arguments -> classKindArguments <> concatMap kindedTyConKinds arguments
    EqPred left right -> kindedTyConKinds left <> kindedTyConKinds right
    IParamPred _ payload -> kindedTyConKinds payload
    IrredPred constraint -> kindedTyConKinds constraint
    QuantifiedPred variables antecedents consequent ->
      let inner = concatMap (collectMetaVars . tvKind) variables
       in filter (not . any (`elem` inner) . collectMetaVars) (concatMap predKindedTyConKinds (consequent : antecedents))

-- | Quantify implicit kind variables before the signature enters the environment.
generalizeSignatureKinds :: CheckedSig -> TcM CheckedSig
generalizeSignatureKinds signature = do
  scheme <- generalizeSchemeKinds (checkedSigPartial signature) (checkedSigScheme signature)
  pure signature {checkedSigScheme = scheme}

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

registerCheckedSig :: Entity -> CheckedSig -> TcM ()
registerCheckedSig key sig = do
  extendTermKeyEnvPermanent key (TcIdBinder scheme Closed)
  where
    scheme = flattenSchemeContexts (checkedSigScheme sig)

-- | Merge nested contexts into one context. A pattern synonym signature
-- @req => prov => body@ keeps the split in its checked signature, but its
-- binder has the constructor-like type with one context.
flattenSchemeContexts :: TypeScheme -> TypeScheme
flattenSchemeContexts scheme@(Scheme inferred specified predicates body) =
  case body of
    TcForAllTy variable inner -> flattenSchemeContexts (keepPredDepths scheme (Scheme inferred (specified <> [variable]) predicates inner))
    TcQualTy more inner -> flattenSchemeContexts (keepPredDepths scheme (Scheme inferred specified (predicates <> more) inner))
    _ -> scheme

data PendingModule = PendingModule
  { pendingSyntax :: !Module,
    pendingValueResults :: ![TcBindingResult]
  }

tcModuleBody :: [Extension] -> [GlobalName] -> Map Entity CheckedSig -> Module -> TcM PendingModule
tcModuleBody extensions visibleTerms schemes m = withVisibleTerms (map EntityGlobal visibleTerms) $ do
  declaredDefaults <- moduleDefaultTypes (moduleDecls m)
  localDefaultTypes (OverloadedStrings `elem` extensions) (ExtendedDefaultRules `elem` extensions) declaredDefaults (tcModuleBodyWithDefaults schemes m)

-- | The candidate types of the module @default@ declaration.
--
-- A module without the declaration gives 'Nothing', and defaulting then uses
-- the Haskell 2010 standard list. @default ()@ gives @Just []@ and turns
-- defaulting off. A later declaration replaces an earlier one, as GHC
-- permits only one for each module.
moduleDefaultTypes :: [Decl] -> TcM (Maybe [TcType])
moduleDefaultTypes decls =
  case [tys | decl <- decls, DeclDefault tys <- [peelDeclSourceSpan decl]] of
    [] -> pure Nothing
    groups -> Just <$> mapM checkDefaultType (last groups)
  where
    checkDefaultType ty = do
      kinds <- getKinds
      checkSurfaceType Map.empty ty (typeKind kinds)

tcModuleBodyWithDefaults :: Map Entity CheckedSig -> Module -> TcM PendingModule
tcModuleBodyWithDefaults schemes m = do
  -- Phase 3: group and type-check value bindings using signatures.
  let sourceGroups = zip [0 :: Int ..] (groupValueDecls (moduleDecls m))
  grouped <- sortDeclGroups schemes sourceGroups
  -- Each binding group starts with empty solver caches, as each declaration
  -- does in 'atDecl'. A cached dictionary is a term that the new evidence
  -- shares. If the cache stays from one group to the next, the evidence of
  -- a later group can share terms many times over. A walk of such evidence
  -- then visits each shared term again, and its cost becomes exponential.
  groupResults <- concat <$> mapM (\group -> resetFunDepFuel >> tcDeclComponent schemes group) grouped
  let valueResults = concatMap tcGroupBindingResults groupResults
      checkedGroups =
        Map.fromList
          [ (tcGroupId result, decls)
          | result <- groupResults,
            Just decls <- [tcGroupAnnotatedDecls result]
          ]
      valueAnnotatedModule =
        m {moduleDecls = concatMap (renderCheckedGroup checkedGroups) sourceGroups}
  -- Phase 4: type-check instance method bodies. They are not top-level
  -- value bindings, but their occurrences still need the same instantiation
  -- and evidence records as ordinary expressions.
  classDecls <- mapM (atDecl tcClassDeclBodies) (moduleDecls valueAnnotatedModule)
  instanceHeaders <- mapM (atDecl (annotateInstanceHeaderTc (resolvedModuleOrigin m) False)) classDecls
  instanceDecls <- mapM (atDecl tcInstanceDeclBodies) instanceHeaders
  -- Rewrite rules come last: both sides of a rule are expressions over the
  -- generalized types of the values above.
  ruleDecls <- mapM (atDecl tcRulesDecl) instanceDecls
  hadDeferredCts <- not . null <$> getTopLevelDeferredCts
  solveTopLevelDeferredCts
  -- The end of the module can fix the type of a restricted binding. A use
  -- in another module reads the type from the environment.
  when hadDeferredCts $ mapM_ (zonkGlobalTermBinder . tbKey) valueResults
  valueResults' <- mapM (\result -> (\ty -> result {tbType = ty}) <$> zonkType (tbType result)) valueResults
  when hadDeferredCts $ rejectEscapingRigidVariables sourceGroups groupResults
  let pendingModule = valueAnnotatedModule {moduleDecls = ruleDecls}
  -- Phase 5: reject source top-level values whose finalized types are
  -- unlifted. Generated declarations without source spans are permitted so
  -- downstream passes can introduce internal unlifted bindings.
  checkTopLevelUnliftedBindings sourceGroups groupResults
  checkMissingSignatures schemes sourceGroups groupResults
  pure (PendingModule pendingModule valueResults')

annotatePendingModule :: PendingModule -> TcM Module
annotatePendingModule pending = do
  -- Only bindings that checked without errors are eligible for value
  -- annotations. Failed bindings remain in the recovery environment, but
  -- they must not be rendered as successful inferred types.
  annotateModuleTc (Map.fromList [(tbName result, tbType result) | result <- pendingValueResults pending]) (pendingSyntax pending)

-- | Check the rules of a @RULES@ pragma. Any other declaration is left alone.
tcRulesDecl :: Decl -> TcM Decl
tcRulesDecl decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann <$> tcRulesDecl inner
    DeclTc ann inner -> DeclTc ann <$> tcRulesDecl inner
    DeclError ann inner -> DeclError ann <$> tcRulesDecl inner
    DeclRules rules -> DeclRules <$> mapM tcRuleDecl rules
    _ -> pure decl

-- | Check one rewrite rule.
--
-- The type variables of a leading @forall@ are skolems in scope over the
-- binder types and both sides. Each pattern variable is a monomorphic
-- binder at its signature, or at a fresh meta-variable that the sides
-- determine. The left-hand side is inferred and the right-hand side is
-- checked against its type, so that both sides agree. What the sides leave
-- open is then generalized as a top-level binding would be: the rule's
-- annotation is the type of the function from the pattern variables to
-- the sides, closed over its type variables and residual constraints, so a
-- consumer finds the type binders, the dictionary binders and the binder
-- types in that one type. A rule with a type error keeps its source form.
--
-- An occurrence on the left-hand side can have a type that the type of the
-- rule does not mention. An example is the intermediate type of
-- @re (re s)@ for @re :: Box u a -> Box v a@. As GHC does, the rule
-- quantifies such a type variable too, so that the rule matches at each
-- intermediate type. The matcher finds the type in the type arguments of
-- the occurrence. A type that only the right-hand side mentions is not
-- quantified, because a match cannot find it.
tcRuleDecl :: RuleDecl -> TcM RuleDecl
tcRuleDecl rule = withAmbientSpan sp $ pushTcLevel $ do
  kinds <- getKinds
  typeBinders <- foldM (ruleTypeBinder kinds) [] (ruleTypeBinders rule)
  let scope = Map.fromList [(tvName tv, (tv, tvKind tv)) | tv <- typeBinders]
  withImpliedScopedTyVars scope $ do
    -- A type variable that a binder signature mentions and that no
    -- @forall@ binds is bound by the signature, as in a pattern signature,
    -- and scopes over the whole rule: the @g@ of @forall (o :: Star g i a
    -- b). traversed__ o = wander traverse o :: Star g i (f a) (f b)@.
    scopedBefore <- getScopedTyVars
    let signatureNames = nub (concatMap freeTypeVars (mapMaybe ruleBinderType (ruleBinders rule)))
    signatureTyVars <- mapM bindPatternTyVar (filter (`Map.notMember` scopedBefore) signatureNames)
    withPatternTyVars signatureTyVars $ do
      binders <- forM (ruleBinders rule) $ \binder -> do
        ty <- case ruleBinderType binder of
          Nothing -> freshMetaTv
          Just sig -> do
            scoped <- getScopedTyVars
            checkRuntimeType scoped sig
        pure (binder, ty)
      let ruleTypeOf lhsTy = foldr (TcFunTy . snd) lhsTy binders
      ((lhs', lhsTy, rhs', residualPreds), failed) <-
        withErrorTracking $
          withRuleBinders binders $ do
            (lhs', lhsTy, lhsCts) <- inferExpr (ruleLhs rule)
            (rhs', rhsTy, rhsCts) <- checkExpr lhsTy (ruleRhs rule)
            -- The check pushes the type into a lambda or a case; any other
            -- right-hand side comes back with its own type, which the two
            -- sides of a rule must share.
            sidesEv <- freshEvVar
            let sidesCt =
                  mkWantedEqCt
                    TypeTrace {typeTraceType = rhsTy, typeTraceRole = ActualType, typeTraceOrigin = ExpressionTypeOrigin sp}
                    TypeTrace {typeTraceType = lhsTy, typeTraceRole = ExpectedType, typeTraceOrigin = ExpressionTypeOrigin sp}
                    sidesEv
                    (UnifyOrigin sp)
                    sp
            solveResult <- solveWanteds (lhsCts <> rhsCts <> simpleWanted sidesCt)
            -- GHC quantifies a rule over an equality that the sides leave
            -- open, as in @PrimSize a ~ PrimSize b@. A rule type here holds
            -- dictionary binders only, so such a rule keeps its source form
            -- and reports nothing: the rule cannot rewrite, but the program
            -- is still correct.
            --
            -- GHC also quantifies a rule over a class constraint of the
            -- left-hand side that no instance solves, as in
            -- @Indexable Int64 (Indexed Int)@. No program can supply that
            -- dictionary, so the rule never rewrites. Such a rule also keeps
            -- its source form and reports nothing.
            residualCts <- mapM zonkCt (srResidual solveResult <> inertDicts (srInerts solveResult))
            let leavesEquality = any (isEqualityPred . ctPred) residualCts
            lhsPreds <- mapM (zonkPred . ctPred) (wcSimple lhsCts)
            let leavesConcreteDictionary = any (\ct -> isConcreteClassPred (ctPred ct) && ctPred ct `elem` lhsPreds) residualCts
            residualPreds <-
              if leavesEquality || leavesConcreteDictionary
                then pure Nothing
                else Just <$> generalizableResidualPreds (ruleTypeOf lhsTy) solveResult
            pure (lhs', lhsTy, rhs', residualPreds)
      case residualPreds of
        Nothing -> pure rule
        Just residualPreds'
          | failed -> pure rule
          | otherwise -> do
              let interior = collectTcTypes lhs'
              NestedScheme _ inferred specified predicates body <- generalizeAndCommitWithInterior interior (ruleTypeOf lhsTy) residualPreds'
              -- A binder signature can give a variable a kind that mentions a
              -- generalized kind variable, as @m@ in @forall (x :: T m). ...@
              -- with @T (m :: M s)@. Put each variable after the variables
              -- that its kind mentions. The kinds must be zonked first, because
              -- the generalization wrote the kind metas only now.
              quantified <- forM (typeBinders <> inferred <> specified) $ \tyVar ->
                (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)
              let closed = schemeToType (Scheme [] (orderTyVarsByKind quantified) predicates body)
              binders' <- forM binders $ \(binder, ty) ->
                pure binder {ruleBinderTc = Just ty}
              pure
                rule
                  { ruleTc = Just closed,
                    ruleBinders = binders',
                    ruleLhs = lhs',
                    ruleRhs = rhs'
                  }
  where
    sp = knownSourceSpan (ruleSourceSpan rule)

    isEqualityPred predicate = case predicate of
      EqPred {} -> True
      _ -> False

    isConcreteClassPred predicate = case predicate of
      ClassPred _ arguments ->
        null (predMetaVars predicate)
          && all (null . typeTyVars) arguments
          && not (isDefaultedImplicitParam predicate)
      _ -> False

    zonkCt ct = do
      predicate <- zonkPred (ctPred ct)
      pure ct {ctPred = predicate}

    withRuleBinders binders action =
      foldr (\(binder, ty) -> extendResolvedTermEnv (ruleBinderName binder) (TcMonoIdBinder ty)) action binders

    -- A type binder is a skolem at the kind its signature gives it, or at
    -- kind Type. The kind may name an earlier binder.
    ruleTypeBinder kinds bound binder = do
      kind <- case tyVarBinderKind binder of
        Nothing -> pure (typeKind kinds)
        Just kindSyntax ->
          checkSurfaceType (Map.fromList [(tvName tv, (tv, tvKind tv)) | tv <- bound]) kindSyntax (typeKind kinds)
      skolem <- freshSkolemTvOfKind (tyVarBinderName binder) kind
      pure (bound <> [skolem])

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

-- | The type constructors this component declared itself.
componentTyConKeys :: GlobalStateKeys -> TcM (Set.Set GlobalName)
componentTyConKeys initialKeys = do
  tyCons <- getsDeclarations tcsGlobalTyCons
  pure (Map.keysSet (Map.difference tyCons (globalTyCons initialKeys)))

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

-- | Close the kinds of the promoted data constructors of a group after the
-- kind generalization of the group. The generalization can make a kind
-- variable for the kind of a type parameter, as @k0@ for the @n@ of @data
-- Result n = OK@. The promoted @'OK@ then has the kind @forall k0 (n ::
-- k0). Result n@. A later group of the component can use @'OK@ before the
-- kinds of the component get their defaults. Without this step, that use
-- sees the parameter @n@ with the rigid kind @k0@, and @'OK :: Result Nat@
-- fails.
closePromotedDataConKinds :: [(Text, Text)] -> Set.Set GlobalName -> TcM ()
closePromotedDataConKinds polyKindOrigins keys = do
  state <- getsDeclarations id
  let promoted = Map.filter (\info -> (packageIdText (tyConPackageId (tciTyCon info)), tyConModuleName (tciTyCon info)) `elem` polyKindOrigins) (Map.restrictKeys (tcsGlobalTyCons state) keys)
  closed <- traverse close promoted
  unless (Map.null closed) $
    modifyDeclarations (\current -> current {tcsGlobalTyCons = closed `Map.union` tcsGlobalTyCons current})
  where
    close info = do
      let Scheme inferred specified predicates body = tciKindScheme info
      inferred' <- mapM zonkBinder inferred
      specified' <- mapM zonkBinder specified
      predicates' <- mapM zonkPred predicates
      body' <- zonkType body >>= keepResultKinds
      let bound = map tvUnique (inferred' <> specified')
          invented = filter ((`notElem` bound) . tvUnique) (closeKindVariables (inferred' <> specified'))
      pure info {tciKindScheme = Scheme inferred' (invented <> specified') predicates' body'}
    zonkBinder variable = (`setTyVarKind` variable) <$> zonkKind (tvKind variable)
    -- The result type of the declaration has no kind arguments. Its type
    -- parameters give them: @'Proxy@ has the kind @forall k (t :: k). Proxy
    -- \@k t@. A use of the constructor then has the kind argument, and an
    -- equation as @type instance Sing \@(Proxy (t :: k)) = SProxy@ finds
    -- its variable @k@.
    keepResultKinds ty =
      case ty of
        TcFunTy argument result -> TcFunTy argument <$> keepResultKinds result
        _ -> withKindArguments (\(ForAll variables predicates _) -> not (null variables) && null predicates) ty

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

-- | Keep the kind arguments in the result type of a constructor when the
-- kind of the data type has a nested @forall@. With @type T :: (j -> Type)
-- -> forall k. k -> Type@, the function @c :: forall k. k -> Type@ in @c a@
-- can stand for @T f@. The split of @T f a@ into @T f@, the kind of @a@, and
-- @a@ reads the kind arguments (see 'splitKindArgument').
nestedResultKindArguments :: TcType -> TcM TcType
nestedResultKindArguments = withKindArguments (not . null . nestedKindBinders)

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
  let typeMetas = collectMetaVars kind
      representationMeta meta = do
        metaKind <- readMetaTvKind meta >>= zonkKind
        pure $ case metaKind of
          KLevity -> True
          KRuntimeRep -> True
          _ -> False
  argumentMetas <- filterM (fmap not . representationMeta) (declarationKindMetas kind)
  let metas = nub (typeMetas <> argumentMetas)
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

-- | The kind scheme of a declaration with these variables. A variable that
-- the earlier scheme infers stays inferred, as @k@ of @type T :: forall {k}
-- (a :: k). Type@. A visible kind argument skips it.
headerKindScheme :: Maybe TypeScheme -> [TyVarId] -> [Pred] -> TcType -> TypeScheme
headerKindScheme earlier variables = Scheme inferred specified
  where
    inferredUniques = maybe [] (map tvUnique . typeSchemeInferred) earlier
    (inferred, specified) = partition ((`elem` inferredUniques) . tvUnique) variables

-- | The metas of the kind of a declaration, with the metas of its kind
-- arguments. See 'generalizeDataKind'.
declarationKindMetas :: TcType -> [Unique]
declarationKindMetas kind =
  case kind of
    TcMetaTv unique -> [unique]
    TcTyConApp _ kindArguments arguments -> concatMap declarationKindMetas (kindArguments <> arguments)
    TcFunTy argument result -> declarationKindMetas argument <> declarationKindMetas result
    TcAppTy function argument -> declarationKindMetas function <> declarationKindMetas argument
    TcForAllTy _ body -> declarationKindMetas body
    TcQualTy _ body -> declarationKindMetas body
    _ -> []

-- | The first parameter kinds of a kind, and the kind that is left.
splitKindArrows :: Int -> TcType -> ([TcType], TcType)
splitKindArrows count kind =
  case kind of
    TcFunTy parameter result
      | count > 0 ->
          let (parameters, rest) = splitKindArrows (count - 1) result
           in (parameter : parameters, rest)
    _ -> ([], kind)

closeKindVariables :: [TyVarId] -> [TyVarId]
closeKindVariables variables =
  uniqueKindVariables (concatMap (\variable -> freeKindVariables (tvKind variable) <> [variable]) variables)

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

uniqueKindVariables :: [TyVarId] -> [TyVarId]
uniqueKindVariables = go IntSet.empty
  where
    go _ [] = []
    go seen (variable : rest)
      | IntSet.member key seen = go seen rest
      | otherwise = variable : go (IntSet.insert key seen) rest
      where
        Unique key = tvUnique variable

freeKindVariables :: TcType -> [TyVarId]
freeKindVariables ty = case ty of
  TcTyVar variable -> freeKindVariables (tvKind variable) <> [variable]
  TcMetaTv {} -> []
  TcArrowTy -> []
  TcTyLit {} -> []
  TcKindedTyCon _ kindArguments -> concatMap freeKindVariables kindArguments
  TcTyConApp _ kindArguments arguments -> concatMap freeKindVariables kindArguments <> concatMap freeKindVariables arguments
  TcFunTy argument result -> freeKindVariables argument <> freeKindVariables result
  TcAppTy function argument -> freeKindVariables function <> freeKindVariables argument
  TcForAllTy variable body -> filter (/= variable) (freeKindVariables body)
  TcQualTy _ body -> freeKindVariables body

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
      familyInfo <- maybe (pure Nothing) lookupTyConByIdentity (typeFamilyApplicationHead (tfiiLeft info))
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

-- | The kind arguments of each constructor application in a type.
typeKindArguments :: TcType -> [TcType]
typeKindArguments ty =
  case ty of
    TcTyConApp _ kindArguments arguments -> kindArguments <> concatMap typeKindArguments arguments
    TcAppTy function argument -> typeKindArguments function <> typeKindArguments argument
    TcFunTy argument result -> typeKindArguments argument <> typeKindArguments result
    _ -> []

data TcDeclGroupResult = TcDeclGroupResult
  { tcGroupId :: !Int,
    tcGroupBindingResults :: ![TcBindingResult],
    tcGroupAnnotatedDecls :: !(Maybe [Decl])
  }

-- | Report a rigid type variable in the type of a restricted top-level
-- binding.
--
-- The monomorphism restriction leaves open meta variables in the type of
-- such a binding, and a later use fixes them. In @w = mempty@ and
-- @f :: [b] -> [b]; f y = y ++ w@, the use in @f@ gives @w@ the type
-- @[b]@. The variable @b@ has the scope of @f@ only. The level of a
-- top-level skolem is not recorded (see 'setSkolemLevel'), thus this check
-- reads the final types. It reads only a type that was open after its group.
rejectEscapingRigidVariables :: [(Int, DeclGroup)] -> [TcDeclGroupResult] -> TcM ()
rejectEscapingRigidVariables sourceGroups results =
  forM_ results $ \result -> do
    -- A pattern binding also gives a result for its full pattern. That
    -- result is not a binder.
    let open = [binding | binding <- tcGroupBindingResults result, tbDisplayName binding /= "<pattern>", not (null (collectMetaVars (tbType binding)))]
    types <- mapM (zonkType . tbType) open
    case [(tbDisplayName binding, variable) | (binding, ty) <- zip open types, variable <- take 1 (typeTyVars ty)] of
      (name, variable) : _ ->
        emitError
          (declGroupSourceSpan =<< Map.lookup (tcGroupId result) groupsById)
          (OtherError ("the type variable " <> T.unpack (tvName variable) <> " escapes its scope into the type of " <> T.unpack name))
      [] -> pure ()
  where
    groupsById = Map.fromList sourceGroups

checkTopLevelUnliftedBindings :: [(Int, DeclGroup)] -> [TcDeclGroupResult] -> TcM ()
checkTopLevelUnliftedBindings sourceGroups results =
  forM_ results $ \result ->
    case Map.lookup (tcGroupId result) groupsById of
      Just group
        | not (isPatSynGroup group),
          Just sourceSpan <- declGroupSourceSpan group ->
            forM_ (tcGroupBindingResults result) $ \binding -> do
              kind <- tcTypeKind (tbType binding)
              when (isUnliftedKind kind) $
                emitError (Just sourceSpan) (TopLevelUnliftedBinding (tbDisplayName binding) (tbType binding))
      _ -> pure ()
  where
    groupsById = Map.fromList sourceGroups
    -- A pattern synonym binds no value of its own type. Its builder takes
    -- a unit when its type is unlifted (see 'tcPatSynDecl').
    isPatSynGroup group =
      case group of
        SingleDecl decl | DeclPatSyn {} <- peelDeclSourceSpan decl -> True
        _ -> False
    isUnliftedKind kind =
      case runtimeRepFromKind kind of
        Right (BoxedRep Lifted) -> False
        Right _ -> True
        Left _ -> False

-- | Warn about each source top-level value that has no type signature, as
-- @-Wmissing-signatures@ of GHC does. The warning gives the inferred type.
-- A pattern synonym has its own flag in GHC, and a declaration that the
-- compiler made has no span. Neither gets a warning.
checkMissingSignatures :: Map Entity CheckedSig -> [(Int, DeclGroup)] -> [TcDeclGroupResult] -> TcM ()
checkMissingSignatures sigs sourceGroups results =
  forM_ results $ \result ->
    case Map.lookup (tcGroupId result) groupsById of
      Just group
        | not (isPatSynGroup group),
          Just sourceSpan <- declGroupSourceSpan group ->
            forM_ (tcGroupBindingResults result) $ \binding ->
              -- A pattern binding also gives a result for its full
              -- pattern. That result is not a binder.
              unless (Map.member (tbKey binding) sigs || tbDisplayName binding == "<pattern>") $ do
                ty <- zonkType (tbType binding)
                emitWarning (Just "missing-signatures") (Just sourceSpan) (MissingTopLevelSignature (tbDisplayName binding) ty)
      _ -> pure ()
  where
    groupsById = Map.fromList sourceGroups
    isPatSynGroup group =
      case group of
        SingleDecl decl | DeclPatSyn {} <- peelDeclSourceSpan decl -> True
        _ -> False

declGroupSourceSpan :: DeclGroup -> Maybe SourceSpan
declGroupSourceSpan group =
  case group of
    SingleDecl decl -> peelDeclSpan decl
    MergedFunctionBind sourceSpan _ _ _ -> sourceSpan

renderCheckedGroup :: Map Int [Decl] -> (Int, DeclGroup) -> [Decl]
renderCheckedGroup checkedGroups (groupId, group) =
  fromMaybe (renderDeclGroup group) (Map.lookup groupId checkedGroups)

annotateModuleTc :: Map Text TcType -> Module -> TcM Module
annotateModuleTc checkedValueTypes m = do
  let classMethods = collectClassMethodNames (moduleDecls m)
  decls <- mapM (annotateDeclTc (resolvedModuleOrigin m) classMethods checkedValueTypes False) (moduleDecls m)
  pure (m {moduleDecls = decls})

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

annotateDeclTc :: (Text, Text) -> Map Text [Text] -> Map Text TcType -> Bool -> Decl -> TcM Decl
annotateDeclTc origin classMethods checkedValueTypes derived decl =
  case decl of
    DeclInstance instanceDecl
      | isJust (instanceDeclTc instanceDecl) -> pure decl
    DeclSourceSpan ann inner ->
      DeclSourceSpan ann <$> annotateDeclTc origin classMethods checkedValueTypes derived inner
    DeclTc info inner ->
      DeclTc info <$> annotateDeclTc origin classMethods checkedValueTypes derived inner
    DeclError err inner ->
      DeclError err <$> annotateDeclTc origin classMethods checkedValueTypes derived inner
    DeclValue valueDecl
      | valueDeclWasChecked checkedValueTypes valueDecl -> do
          (ty, valueDecl') <- annotateValueDeclTc checkedValueTypes valueDecl
          pure (annotateDeclAt (valueDeclSpan valueDecl) (typeAnnotation ty) (DeclValue valueDecl'))
      | otherwise -> pure decl
    DeclData dataDecl -> annotateDataDeclTc dataDecl
    DeclTypeData dataDecl -> asTypeData <$> annotateDataDeclTc dataDecl
      where
        asTypeData annotated =
          case annotated of
            DeclData annotatedDecl -> DeclTypeData annotatedDecl
            _ -> annotated
    DeclNewtype newtypeDecl -> annotateNewtypeDeclTc newtypeDecl
    DeclTypeSyn typeSynDecl -> annotateTypeSynDeclTc typeSynDecl
    DeclDataFamilyDecl familyDecl -> annotateDataFamilyDeclTc familyDecl
    DeclDataFamilyInst familyInst -> annotateDataFamilyInstTc origin familyInst
    DeclTypeFamilyDecl familyDecl -> annotateTypeFamilyDeclTc familyDecl
    DeclTypeFamilyInst familyInst -> annotateTypeFamilyInstTc origin familyInst
    DeclForeign foreignDecl
      | isForeignImport foreignDecl -> annotateForeignDeclTc foreignDecl
      | otherwise -> annotateForeignExportTc foreignDecl
    DeclClass classDecl -> annotateClassDeclTc classDecl
    DeclInstance instanceDecl -> annotateInstanceDeclTc origin (derived || isJust (instanceDeclDerived instanceDecl)) instanceDecl
    DeclStandaloneDeriving {} -> pure decl
    DeclPatSyn patSynDecl
      | Just ty <- Map.lookup (unqualifiedNameText (patSynDeclName patSynDecl)) checkedValueTypes ->
          pure (annotateDeclAt (patSynBinderSpan (patSynDeclName patSynDecl)) (typeAnnotation ty) decl)
    _ -> pure decl

annotateInstanceHeaderTc :: (Text, Text) -> Bool -> Decl -> TcM Decl
annotateInstanceHeaderTc origin derived decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann <$> annotateInstanceHeaderTc origin derived inner
    DeclTc info inner -> DeclTc info <$> annotateInstanceHeaderTc origin derived inner
    DeclError err inner -> DeclError err <$> annotateInstanceHeaderTc origin derived inner
    DeclInstance instanceDecl ->
      case instanceDeclDerived instanceDecl of
        -- A generated instance that reuses another instance needs its plan
        -- to prove the casts of its methods.
        Just TcDerivedInstance {tcDerivedCoercedPlan = Just plan} -> annotateInstanceDeclWithPlan origin True (Just plan) instanceDecl
        Just _ -> annotateInstanceDeclTc origin True instanceDecl
        Nothing -> annotateInstanceDeclTc origin derived instanceDecl
    _ -> pure decl

valueDeclWasChecked :: Map Text TcType -> ValueDecl -> Bool
valueDeclWasChecked checkedValueTypes valueDecl =
  any (`Map.member` checkedValueTypes) (valueDeclBinderNames valueDecl)

valueDeclBinderNames :: ValueDecl -> [Text]
valueDeclBinderNames valueDecl =
  case valueDecl of
    FunctionBind binder _ -> [unqualifiedNameText binder]
    PatternBind _ pat _ -> patternBinders pat

annotateClassDeclTc :: ClassDecl -> TcM Decl
annotateClassDeclTc classDecl = do
  let className = unqualifiedNameText (binderHeadName (classDeclHead classDecl))
  classInfo <- lookupDeclaredClass (binderHeadName (classDeclHead classDecl))
  case classInfo of
    Nothing -> missingTypeInfo ("class " <> T.unpack className)
    Just info -> do
      kinds <- getKinds
      methods <- zipWithM (annotateClassMethod (ciTyCon info)) [0 :: Int ..] (classDeclMethodNames classDecl)
      items <- mapM (annotateClassDefaultItem (ciTyCon info)) (classDeclItems classDecl)
      let checked =
            TcClassAnnotation
              { tcClassTyCon = ciTyCon info,
                tcClassKindTyVars = ciKindTyVars info,
                tcClassTyVars = ciTyVars info,
                tcClassSuperClasses = map (constraintTypeDictBinder kinds) (ciSuperClassTypes info),
                tcClassMethods = methods,
                tcClassDefaultMethods = ciDefaultMethods info,
                tcClassDefaultSignatures =
                  [(methodName, schemeToType signature) | (methodName, signature) <- ciDefaultSignatures info],
                tcClassAssociatedTypes = ciAssociatedTypes info,
                tcClassFunDeps = ciFunDeps info
              }
      pure (DeclClass (classDecl {classDeclItems = items, classDeclTc = Just checked}))

annotateClassDefaultItem :: TyCon -> ClassDeclItem -> TcM ClassDeclItem
annotateClassDefaultItem classTyCon item =
  case item of
    ClassItemSourceSpan ann inner -> ClassItemSourceSpan ann <$> annotateClassDefaultItem classTyCon inner
    ClassItemError ann inner -> ClassItemError ann <$> annotateClassDefaultItem classTyCon inner
    ClassItemDefault _ valueDecl ->
      case valueDeclBinderName valueDecl of
        Just (methodName, _) -> do
          methodTy <- bindingType (tyConMemberTermKey classTyCon (defaultMethodName methodName))
          pure (ClassItemDefault (Just (TcInstanceMethodAnnotation methodName methodTy)) valueDecl)
        Nothing -> pure item
    ClassItemTypeFamilyDecl familyDecl ->
      case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
        Nothing -> pure item
        Just familyBinder -> do
          ty <- tyConBindingType familyBinder
          let annotatedHead = annotateTypeFamilyHead (typeAnnotation ty) (typeFamilyDeclHead familyDecl)
          pure (ClassItemTypeFamilyDecl (familyDecl {typeFamilyDeclHead = annotatedHead}))
    _ -> pure item

annotateClassMethod :: TyCon -> Int -> Text -> TcM TcClassMethodAnnotation
annotateClassMethod classTyCon index methodName = do
  methodTy <- bindingType (tyConMemberTermKey classTyCon methodName)
  let (tvs, _) = peelForAlls methodTy
  dictTy <- selectorDictTypeTc methodName methodTy
  pure
    TcClassMethodAnnotation
      { tcClassMethodName = methodName,
        tcClassMethodType = methodTy,
        tcClassMethodTyVars = tvs,
        tcClassMethodDictType = dictTy,
        tcClassMethodIndex = index
      }

annotateDataDeclTc :: DataDecl -> TcM Decl
annotateDataDeclTc dataDecl = do
  let binder = binderHeadName (dataDeclHead dataDecl)
      tyName = unqualifiedNameText binder
  ty <- tyConBindingType binder
  parent <- mkDeclaredTyCon binder tyName (dataDeclArity dataDecl)
  constructors <- mapM (annotateDataConDeclTc parent) (dataDeclConstructors dataDecl)
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (dataDeclHead dataDecl)
  pure (DeclData (dataDecl {dataDeclHead = annotatedHead, dataDeclConstructors = constructors}))

annotateNewtypeDeclTc :: NewtypeDecl -> TcM Decl
annotateNewtypeDeclTc newtypeDecl = do
  let binder = binderHeadName (newtypeDeclHead newtypeDecl)
      tyName = unqualifiedNameText binder
  ty <- tyConBindingType binder
  parent <- mkDeclaredTyCon binder tyName (newtypeDeclArity newtypeDecl)
  constructor <- mapM (annotateDataConDeclTc parent) (newtypeDeclConstructor newtypeDecl)
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (newtypeDeclHead newtypeDecl)
  pure (DeclNewtype (newtypeDecl {newtypeDeclHead = annotatedHead, newtypeDeclConstructor = constructor}))

annotateTypeSynDeclTc :: TypeSynDecl -> TcM Decl
annotateTypeSynDeclTc typeSynDecl = do
  ty <- tyConBindingType (binderHeadName (typeSynHead typeSynDecl))
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (typeSynHead typeSynDecl)
  pure (DeclTypeSyn (typeSynDecl {typeSynHead = annotatedHead}))

annotateDataFamilyDeclTc :: DataFamilyDecl -> TcM Decl
annotateDataFamilyDeclTc familyDecl = do
  ty <- tyConBindingType (binderHeadName (dataFamilyDeclHead familyDecl))
  let annotatedHead = annotateBinderHeadName (typeAnnotation ty) (dataFamilyDeclHead familyDecl)
  pure (DeclDataFamilyDecl (familyDecl {dataFamilyDeclHead = annotatedHead}))

annotateTypeFamilyDeclTc :: TypeFamilyDecl -> TcM Decl
annotateTypeFamilyDeclTc familyDecl =
  case typeFamilyHeadName (typeFamilyDeclHead familyDecl) of
    Nothing -> pure (DeclTypeFamilyDecl familyDecl)
    Just familyBinder -> do
      ty <- tyConBindingType familyBinder
      let annotatedHead = annotateTypeFamilyHead (typeAnnotation ty) (typeFamilyDeclHead familyDecl)
      pure (DeclTypeFamilyDecl (familyDecl {typeFamilyDeclHead = annotatedHead}))

annotateTypeFamilyHead :: TcAnnotation -> Type -> Type
annotateTypeFamilyHead tcAnn ty =
  case peelTypeHead ty of
    TCon name promo -> TCon (annotateName tcAnn name) promo
    TInfix left name promo right -> TInfix left (annotateName tcAnn name) promo right
    TApp function argument -> TApp (annotateTypeFamilyHead tcAnn function) argument
    TTypeApp function argument -> TTypeApp (annotateTypeFamilyHead tcAnn function) argument
    other -> other

annotateName :: TcAnnotation -> Name -> Name
annotateName tcAnn name =
  name {nameTc = nameTc name <|> Just (fromTcAnnotation tcAnn)}

annotateTypeFamilyInstTc :: (Text, Text) -> TypeFamilyInst -> TcM Decl
annotateTypeFamilyInstTc (packageName, moduleName') familyInst = do
  let expectedKeys =
        map
          (TcAxiomKey (PackageId packageName) moduleName')
          (sourceTypeFamilyAxiomNames (packageName, moduleName') Nothing (typeFamilyInstLhs familyInst) (typeFamilyInstRhs familyInst))
  familyInstances <- getTypeFamilyInstanceMap
  case listToMaybe (mapMaybe (`Map.lookup` familyInstances) expectedKeys) of
    Just familyInstance ->
      pure (DeclTypeFamilyInst familyInst {typeFamilyInstInfo = Just familyInstance})
    Nothing -> pure (DeclTypeFamilyInst familyInst)

annotateDataFamilyInstTc :: (Text, Text) -> DataFamilyInst -> TcM Decl
annotateDataFamilyInstTc origin familyInst = do
  -- 'registerDataFamilyInstance' keys the constructors by the checked
  -- head, which is the data family itself.
  parent <- dataFamilyInstHeadTyCon familyInst
  constructors <- mapM (annotateRegisteredDataConDeclTc parent) (dataFamilyInstConstructors familyInst)
  maybeInfo <- lookupDataFamilyInstanceInfo origin familyInst
  pure (DeclDataFamilyInst (familyInst {dataFamilyInstConstructors = constructors, dataFamilyInstInfo = maybeInfo}))

-- | The registered metadata of a data family instance of this module.
lookupDataFamilyInstanceInfo :: (Text, Text) -> DataFamilyInst -> TcM (Maybe DataFamilyInstanceInfo)
lookupDataFamilyInstanceInfo origin@(packageName, moduleName') familyInst = do
  parent <- dataFamilyInstHeadTyCon familyInst
  constructorNames <- concat <$> mapM dataConNames (dataFamilyInstConstructors familyInst)
  familyInstances <- getDataFamilyInstances
  let instanceTag = dataFamilyInstanceTag origin familyInst constructorNames
      expectedKey = TcAxiomKey (PackageId packageName) moduleName' (dataFamilyAxiomName (tyConName parent) instanceTag)
  pure (find ((== expectedKey) . dataFamilyAxiomKey) familyInstances)

annotateRegisteredDataConDeclTc :: TyCon -> DataConDecl -> TcM DataConDecl
annotateRegisteredDataConDeclTc parent dataConDecl = do
  keys <- dataConKeys parent dataConDecl
  case keys of
    [] -> pure dataConDecl
    key : _ -> do
      maybeBinder <- lookupTermKey key
      case maybeBinder of
        Just (TcIdBinder scheme _) -> annotateWithType (schemeToType scheme)
        Just (TcMonoIdBinder ty) -> annotateWithType ty
        Nothing -> pure dataConDecl
  where
    annotateWithType ty = do
      zonkedTy <- zonkType ty
      pure (setDataConTc zonkedTy dataConDecl)

annotateBinderHeadName :: TcAnnotation -> BinderHead UnqualifiedName -> BinderHead UnqualifiedName
annotateBinderHeadName tcAnn head' =
  case head' of
    PrefixBinderHead name params ->
      PrefixBinderHead (annotateUnqualifiedName tcAnn name) params
    InfixBinderHead lhs name rhs params ->
      InfixBinderHead lhs (annotateUnqualifiedName tcAnn name) rhs params

annotateUnqualifiedName :: TcAnnotation -> UnqualifiedName -> UnqualifiedName
annotateUnqualifiedName tcAnn name =
  name {unqualifiedNameTc = unqualifiedNameTc name <|> Just (fromTcAnnotation tcAnn)}

annotateDataConDeclTc :: TyCon -> DataConDecl -> TcM DataConDecl
annotateDataConDeclTc parent dataConDecl = do
  keys <- dataConKeys parent dataConDecl
  case keys of
    [] -> pure dataConDecl
    key : _ -> do
      ty <- dataConBindingType key
      selectors <- annotateRecordSelectorNames parent dataConDecl >>= recordSelectorTypes parent
      pure (setDataConTc ty selectors)

-- | Put the checked selector type on each field name that has a selector.
-- A field whose type has an existential variable has none.
recordSelectorTypes :: TyCon -> DataConDecl -> TcM DataConDecl
recordSelectorTypes parent declaration =
  case declaration of
    DataConSourceSpan ann inner -> DataConSourceSpan ann <$> recordSelectorTypes parent inner
    RecordCon tc forallVars context constructor fields ->
      RecordCon tc forallVars context constructor <$> mapM annotateField fields
    GadtCon tc forallBinders context constructors (GadtRecordBody fields result) ->
      GadtCon tc forallBinders context constructors . (`GadtRecordBody` result) <$> mapM annotateField fields
    _ -> pure declaration
  where
    annotateField field = do
      types <- mapM selectorTypeOf (fieldNames field)
      pure field {fieldSelectorTypes = catMaybes types}
    selectorTypeOf name = do
      let label = unqualifiedNameText name
          selector = Map.findWithDefault label label (recordSelectorNames [declaration])
      binder <- lookupTermKey (tyConMemberTermKey parent selector)
      case binder of
        Just _ -> do
          ty <- bindingType (tyConMemberTermKey parent selector)
          pure (Just (label, ty))
        Nothing -> pure Nothing

annotateRecordSelectorNames :: TyCon -> DataConDecl -> TcM DataConDecl
annotateRecordSelectorNames parent declaration =
  case declaration of
    RecordCon tc forallVars context constructor fields ->
      RecordCon tc forallVars context constructor <$> mapM annotateField fields
    GadtCon tc forallBinders context constructors (GadtRecordBody fields result) ->
      GadtCon tc forallBinders context constructors . (`GadtRecordBody` result) <$> mapM annotateField fields
    _ -> pure declaration
  where
    annotateField field = do
      names <- mapM annotateSelectorName (fieldNames field)
      pure field {fieldNames = names}
    -- A record selector belongs to the declaration, so it is keyed like
    -- the type, which is how 'registerRecordSelectors' registers it.
    annotateSelectorName name = do
      let label = unqualifiedNameText name
          selector = Map.findWithDefault label label (recordSelectorNames [declaration])
      ty <- bindingType (tyConMemberTermKey parent selector)
      pure (annotateUnqualifiedName (typeAnnotation ty) name)

dataConBindingType :: Entity -> TcM TcType
dataConBindingType key = do
  mBinder <- lookupTermKey key
  case mBinder of
    Just (TcIdBinder scheme _) -> zonkType (schemeToType scheme)
    Just (TcMonoIdBinder ty) -> zonkType ty
    Nothing -> missingTypeInfo ("data constructor " <> T.unpack (termKeyName key))

annotateForeignDeclTc :: ForeignDecl -> TcM Decl
annotateForeignDeclTc foreignDecl = do
  key <- resolvedUnqualifiedTermKey (foreignName foreignDecl)
  ty <- bindingType key
  let sourceSpan = unqualifiedNameSpan (foreignName foreignDecl)
      annotatedWith plan = annotateDeclAt sourceSpan (typeAnnotation ty) (DeclForeign foreignDecl {foreignPlan = plan})
      annotated = annotatedWith Nothing
  case foreignCallConv foreignDecl of
    callConv | callConv == CCall || callConv == CApi -> do
      let declaredName = unqualifiedNameText (foreignName foreignDecl)
          capi = callConv == CApi
      checkedPlan <- case foreignEntity foreignDecl of
        ForeignEntityWrapper | not capi -> checkForeignWrapper sourceSpan declaredName ty
        ForeignEntityDynamic | not capi -> do
          checkForeignDynamic sourceSpan ty
          checkForeignImportType sourceSpan TcForeignDynamic declaredName ty
        _ -> do
          entity <- checkForeignEntity sourceSpan capi declaredName (foreignEntity foreignDecl)
          plan <- checkForeignImportType sourceSpan (foreignEntityTarget entity) (foreignEntityName entity) ty
          checked <- checkForeignTarget sourceSpan plan {tcForeignCApi = foreignCApiFor capi entity}
          refineFunctionAddress ty checked
      let safety = foreignSafetyMark (foreignSafety foreignDecl)
      checkForeignHeapObjects sourceSpan safety checkedPlan
      registerForeignImport key (TcForeignCCallImport safety checkedPlan)
      pure (annotatedWith (Just checkedPlan))
    CPrim -> do
      checkPrimitiveImportType sourceSpan key ty
      let entity = case foreignEntity foreignDecl of
            ForeignEntityNamed text
              | named <- T.strip text,
                not (T.null named),
                named /= unqualifiedNameText (foreignName foreignDecl) ->
                  Just named
            _ -> Nothing
      registerForeignImport key (TcForeignPrimImport entity)
      pure annotated
    _ -> pure annotated

-- | Check the unlifted heap objects of a foreign import, such as a
-- @ThreadId#@.  As in GHC, C gets the address of the object.  Only an
-- argument of an @unsafe@ call can be one.  The collector can move the
-- object during a safe call, and C cannot give a heap object back.
checkForeignHeapObjects :: Maybe SourceSpan -> TcForeignSafety -> TcForeignImportAnnotation -> TcM ()
checkForeignHeapObjects sourceSpan safety plan = do
  when (isForeignHeapObject (tcForeignResult plan)) $
    emitError sourceSpan (OtherError ("a foreign import cannot give a heap object: " <> renderTcType (tcForeignSourceType (tcForeignResult plan))))
  forM_ (filter isForeignHeapObject (tcForeignArguments plan)) $ \argument ->
    unless (safety == TcForeignUnsafe) $
      emitError sourceSpan (OtherError ("only an unsafe foreign import can take a heap object: " <> renderTcType (tcForeignSourceType argument)))

isForeignHeapObject :: TcForeignMarshal -> Bool
isForeignHeapObject marshal = tcForeignAbiType marshal == TcForeignHeapObject

-- | Check a foreign export. The exported value must have the declared type,
-- or a type without constraints that the declared type instantiates. The
-- declared type must be one that a C function can take and give, as the
-- callback of a @wrapper@ import. The entity string is the C symbol. Without
-- it, the symbol is the name of the value.
annotateForeignExportTc :: ForeignDecl -> TcM Decl
annotateForeignExportTc foreignDecl = do
  key <- resolvedUnqualifiedTermKey (foreignName foreignDecl)
  valueType <- bindingType key
  declaredScheme <- sigToScheme (foreignType foreignDecl)
  let declared = schemeToType declaredScheme
      sourceSpan = unqualifiedNameSpan (foreignName foreignDecl)
      annotatedWith plan = annotateDeclAt sourceSpan (typeAnnotation declared) (DeclForeign foreignDecl {foreignPlan = plan})
      valueScheme = typeSchemeFromType valueType
      symbol = case foreignEntity foreignDecl of
        ForeignEntityNamed text
          | named <- T.strip text,
            not (T.null named) ->
              named
        _ -> unqualifiedNameText (foreignName foreignDecl)
  case foreignCallConv foreignDecl of
    CCall -> do
      unless (equivalentTypeSchemes valueScheme declaredScheme) $ do
        (instantiated, predicates) <- instantiate valueScheme
        unless (null predicates) $
          emitError sourceSpan (OtherError "a foreign export of a value with constraints must repeat the type of the value")
        unified <- unifyTypes instantiated declared
        either (emitError sourceSpan) pure unified
      let (arguments, result) = splitFunctionType declared
      when (null arguments && not (isIOType result)) $
        emitError sourceSpan (OtherError "a foreign export must be a function or an IO action")
      plan <- checkForeignImportType sourceSpan TcForeignCall symbol declared
      when (any (isByteArrayType . tcForeignSourceType) (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a foreign export cannot use a byte array value")
      when (any isForeignHeapObject (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a foreign export cannot use a heap object")
      pure (annotatedWith (Just plan))
    _ -> do
      emitError sourceSpan (OtherError "a foreign export must use the ccall calling convention")
      pure (annotatedWith Nothing)
  where
    isIOType (TcTyCon (TyCon "IO" 1) [_]) = True
    isIOType _ = False
    isByteArrayType (TcTyCon constructor _) = tyConName constructor `elem` ["ByteArray#", "MutableByteArray#"]
    isByteArrayType _ = False

-- | A primitive declaration must retain the configured primitive type.
checkPrimitiveImportType :: Maybe SourceSpan -> Entity -> TcType -> TcM ()
checkPrimitiveImportType sourceSpan key declaredType = do
  wiring <- getWiring
  case key of
    GlobalTerm package declaredModule name -> do
      let canonicalIdentity@(canonicalPackage, canonicalModule, canonicalName) = tcWiringPrimitiveTerm wiring name
          canonicalKey = GlobalTerm canonicalPackage canonicalModule canonicalName
          canonicalLabel = T.unpack (canonicalModule <> "." <> canonicalName)
      when ((package, declaredModule, name) /= canonicalIdentity) $
        if Set.member canonicalIdentity (tcWiringRestrictedPrimitiveTerms wiring)
          then emitError sourceSpan (OtherError ("foreign primitive " <> T.unpack name <> " is only accepted at the configured identity " <> canonicalLabel))
          else do
            canonical <- lookupTermKey canonicalKey
            case canonical of
              Just binder -> do
                let canonicalType = case binder of
                      TcIdBinder scheme _ -> schemeToType scheme
                      TcMonoIdBinder ty -> ty
                unless (equivalentTypeSchemes (typeSchemeFromType canonicalType) (typeSchemeFromType declaredType)) $
                  emitError sourceSpan (OtherError ("foreign import prim " <> T.unpack name <> " must repeat the type of " <> canonicalLabel <> ": expected " <> renderTcType canonicalType <> ", got " <> renderTcType declaredType))
              Nothing -> pure ()
    _ -> pure ()

-- | Record the checked calling convention of a foreign import, so that the
-- interface of the module carries it.
registerForeignImport :: Entity -> TcForeignImportInfo -> TcM ()
registerForeignImport key info =
  modifyDeclarations $ \state -> state {tcsForeignImports = Map.insert key info (tcsForeignImports state)}

-- | The safety mark of a foreign import. A missing mark is safe.
foreignSafetyMark :: Maybe ForeignSafety -> TcForeignSafety
foreignSafetyMark safety =
  case safety of
    Nothing -> TcForeignSafe
    Just Safe -> TcForeignSafe
    Just Unsafe -> TcForeignUnsafe
    Just Interruptible -> TcForeignInterruptible

-- | How a foreign import reaches its entity, when the entity string says it
-- is reached through a header.
--
-- A @ccall@ import reaches its entity through the platform ABI, so it records
-- nothing.  So does an address import under either convention: GHC reads
-- @capi "header.h &x"@ as the address of the symbol @x@ rather than as
-- something the header defines.
foreignCApiFor :: Bool -> ForeignEntity -> Maybe TcForeignCApi
foreignCApiFor capi entity
  | not capi = Nothing
  | foreignEntityTarget entity == TcForeignAddress = Nothing
  | otherwise =
      Just
        TcForeignCApi
          { tcForeignCApiHeader = foreignEntityHeader entity,
            tcForeignCApiKind = if foreignEntityIsValue entity then TcForeignCApiValue else TcForeignCApiFunction
          }

-- | Read the C entity of a foreign import and report a bad entity.
checkForeignEntity :: Maybe SourceSpan -> Bool -> Text -> ForeignEntitySpec -> TcM ForeignEntity
checkForeignEntity sourceSpan capi declaredName entity =
  case resolveForeignEntity capi declaredName entity of
    Right resolved -> pure resolved
    Left message -> do
      emitError sourceSpan (OtherError message)
      pure (callEntity declaredName)

-- | The C entity string has the form @[static] [header] [&|value] [symbol]@.
-- The @static@ keyword says the entity is not a dynamic library import, which
-- is the only kind this compiler makes, so it is accepted and then ignored, as
-- GHC does.
--
-- The parser removes the @static@ keyword.  This function must read an
-- optional header file name, an optional @&@ address mark or @value@ keyword,
-- and the C entity.  An empty entity, or an entity that gives only a header
-- file name, names the declared Haskell function.
--
-- A @ccall@ import ignores the header, because it calls its entity through
-- the platform ABI.  A @capi@ import keeps it, see 'foreignCApiFor'.
resolveForeignEntity :: Bool -> Text -> ForeignEntitySpec -> Either String ForeignEntity
resolveForeignEntity capi declaredName entity =
  case entity of
    ForeignEntityOmitted -> Right (callEntity declaredName)
    ForeignEntityStatic Nothing -> Right (callEntity declaredName)
    ForeignEntityStatic (Just text) -> readEntityText TcForeignCall text
    ForeignEntityNamed text -> readEntityText TcForeignCall text
    ForeignEntityAddress Nothing -> Right (addressEntity declaredName)
    ForeignEntityAddress (Just text) -> readEntityText TcForeignAddress text
    ForeignEntityDynamic -> Left "a dynamic foreign import is not supported"
    ForeignEntityWrapper -> Left "a wrapper foreign import is not supported"
  where
    -- Read the entity words. If that fails, read them again without the first
    -- word, which is then the header file name.
    readEntityText defaultTarget text =
      let entityWords = T.words text
          withoutHeader = readEntityWords defaultTarget entityWords
          withHeader = do
            header <- listToMaybe entityWords
            resolved <- readEntityWords defaultTarget (drop 1 entityWords)
            pure resolved {foreignEntityHeader = Just header}
       in case withoutHeader <|> withHeader of
            Just resolved
              | Just problem <- entityProblem resolved -> Left (problem <> ": " <> T.unpack text)
              | otherwise -> Right resolved
            Nothing -> Left ("unsupported foreign import entity: " <> T.unpack text)
    readEntityWords defaultTarget entityWords =
      case entityWords of
        [] -> Just (ForeignEntity defaultTarget Nothing False declaredName)
        ["&"] -> Just (addressEntity declaredName)
        ["&", name] -> addressEntity <$> cIdentifier name
        -- A @value@ entity reads a C constant rather than calling a function.
        ["value", name] -> valueEntity <$> cIdentifier name
        [name]
          | Just addressName <- T.stripPrefix "&" name -> addressEntity <$> cIdentifier addressName
          | otherwise -> ForeignEntity defaultTarget Nothing False <$> cIdentifier name
        _ -> Nothing
    -- Only @capi@ reaches a constant through a header, so only @capi@ reads
    -- the @value@ keyword; under @ccall@ it would have to name a function.
    entityProblem resolved
      | foreignEntityIsValue resolved && not capi = Just "a value entity needs the capi calling convention"
      | capi, Just header <- foreignEntityHeader resolved, not (validHeaderName header) = Just "unsupported header file name in a foreign import entity"
      | otherwise = Nothing
    -- The header name of a @capi@ import is written into a generated C
    -- file, so it must be a name an include directive can hold. A @ccall@
    -- import does not use its header name, as in GHC, thus any name is
    -- permitted there.
    validHeaderName header =
      not (T.null header) && T.all (\character -> not (isSpace character) && character `notElem` ['"', '\\', '>', '<']) header
    cIdentifier name =
      case T.uncons name of
        Just (first, rest)
          | isIdentifierStart first && T.all isIdentifierPart rest -> Just name
        _ -> Nothing
    isIdentifierStart character = isAlpha character || character == '_'
    isIdentifierPart character = isAlphaNum character || character == '_'

-- | The C entity a foreign import names, as the entity string spells it.
data ForeignEntity = ForeignEntity
  { foreignEntityTarget :: !TcForeignTarget,
    -- | The header file the entity names, which only a @capi@ import uses.
    foreignEntityHeader :: !(Maybe Text),
    -- | Whether the entity is a @value@ rather than a function.
    foreignEntityIsValue :: !Bool,
    foreignEntityName :: !Text
  }
  deriving (Eq, Show)

callEntity :: Text -> ForeignEntity
callEntity = ForeignEntity TcForeignCall Nothing False

addressEntity :: Text -> ForeignEntity
addressEntity = ForeignEntity TcForeignAddress Nothing False

valueEntity :: Text -> ForeignEntity
valueEntity = ForeignEntity TcForeignCall Nothing True

-- | An address import (@foreign import ccall "&sym"@) names static data
-- rather than a function, so it takes no arguments and its value is the
-- symbol address itself.
checkForeignTarget :: Maybe SourceSpan -> TcForeignImportAnnotation -> TcM TcForeignImportAnnotation
checkForeignTarget sourceSpan plan =
  case tcForeignTarget plan of
    TcForeignDynamic -> pure plan
    TcForeignWrapper _ -> pure plan
    TcForeignFunctionAddress _ -> pure plan
    TcForeignAddress -> do
      unless (null (tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "an address foreign import must not take arguments")
      unless (tcForeignEffect plan == TcForeignPure) $
        emitError sourceSpan (OtherError "an address foreign import must not return IO")
      unless (tcForeignAbiType (tcForeignResult plan) == TcForeignAddr) $
        emitError sourceSpan (OtherError "an address foreign import must produce a pointer")
      pure plan
    TcForeignCall
      | Just capi <- tcForeignCApi plan,
        tcForeignCApiKind capi == TcForeignCApiValue -> do
          unless (null (tcForeignArguments plan)) $
            emitError sourceSpan (OtherError "a value foreign import must not take arguments")
          when (tcForeignAbiType (tcForeignResult plan) == TcForeignVoid) $
            emitError sourceSpan (OtherError "a value foreign import must produce a value")
          pure plan
      | otherwise -> pure plan

-- | An address import of type @FunPtr f@ takes the signature of @f@, so a
-- target that declares the function can, as wasm does when it links.  A
-- pointee that is no foreign function type, such as a type variable, leaves
-- the import a plain address.
refineFunctionAddress :: TcType -> TcForeignImportAnnotation -> TcM TcForeignImportAnnotation
refineFunctionAddress ty plan =
  case (tcForeignTarget plan, snd (splitFunctionType ty)) of
    (TcForeignAddress, TcTyCon (TyCon "FunPtr" 1) [pointee]) -> do
      let (argumentTypes, resultType) = splitFunctionType pointee
          (effect, valueResultType) =
            case resultType of
              TcTyCon (TyCon "IO" 1) [ioResult] -> (TcForeignRealWorld, ioResult)
              _ -> (TcForeignPure, resultType)
      arguments <- mapM resolveForeignValueType argumentTypes
      result <- resolveForeignValueType valueResultType
      pure $ case (sequence arguments, result) of
        (Right argumentMarshals, Right resultMarshal)
          | all ((/= TcForeignVoid) . tcForeignAbiType) argumentMarshals ->
              plan
                { tcForeignArguments = argumentMarshals,
                  tcForeignResult = resultMarshal,
                  tcForeignEffect = effect,
                  tcForeignTarget = TcForeignFunctionAddress (tcForeignResult plan)
                }
        _ -> plan
    _ -> pure plan

checkForeignImportType :: Maybe SourceSpan -> TcForeignTarget -> Text -> TcType -> TcM TcForeignImportAnnotation
checkForeignImportType sourceSpan target symbol ty = do
  let (argumentTypes, resultType) = splitFunctionType ty
      (effect, valueResultType) =
        case resultType of
          TcTyCon (TyCon "IO" 1) [ioResult] -> (TcForeignRealWorld, ioResult)
          _ -> (TcForeignPure, resultType)
  arguments <- mapM (checkForeignValueType sourceSpan) argumentTypes
  result <- checkForeignValueType sourceSpan valueResultType
  when (any ((== TcForeignVoid) . tcForeignAbiType) arguments) $
    emitError sourceSpan (OtherError "a foreign import argument must not have a unit type")
  pure
    TcForeignImportAnnotation
      { tcForeignArguments = arguments,
        tcForeignResult = result,
        tcForeignEffect = effect,
        tcForeignSymbol = symbol,
        tcForeignTarget = target,
        tcForeignCApi = Nothing
      }

-- | A wrapper preserves the callback ABI and the function pointer representation.
checkForeignWrapper :: Maybe SourceSpan -> Text -> TcType -> TcM TcForeignImportAnnotation
checkForeignWrapper sourceSpan symbol ty =
  case splitFunctionType ty of
    ([callback], TcTyCon (TyCon "IO" 1) [pointer]) -> do
      pointee <- foreignFunPtrPointee pointer
      case pointee of
        Just pointed -> checkWrapper callback pointer pointed
        Nothing -> wrongShape
    _ -> wrongShape
  where
    checkWrapper callback pointer pointed = do
      -- A type variable of the import is free in both types, and a type
      -- scheme comparison renames only variables that it binds.
      unless (callback == pointed || equivalentTypeSchemes (typeSchemeFromType callback) (typeSchemeFromType pointed)) $
        emitError sourceSpan (OtherError "a wrapper result must point to its callback type")
      let (callbackArguments, callbackResult) = splitFunctionType callback
      when (null callbackArguments && not (isIO callbackResult)) $
        emitError sourceSpan (OtherError "a callback must be a function or an IO action")
      pointerMarshal <- checkForeignValueType sourceSpan pointer
      plan <- checkForeignImportType sourceSpan TcForeignCall symbol callback
      when (any (isByteArray . tcForeignSourceType) (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a callback cannot use a byte array value")
      when (any isForeignHeapObject (tcForeignResult plan : tcForeignArguments plan)) $
        emitError sourceSpan (OtherError "a callback cannot use a heap object")
      pure plan {tcForeignTarget = TcForeignWrapper pointerMarshal}
    wrongShape = do
      emitError sourceSpan (OtherError "a wrapper import must have type f -> IO (FunPtr f)")
      checkForeignImportType sourceSpan TcForeignCall symbol ty
    isIO (TcTyCon (TyCon "IO" 1) [_]) = True
    isIO _ = False
    isByteArray (TcTyCon constructor _) = tyConName constructor `elem` ["ByteArray#", "MutableByteArray#"]
    isByteArray _ = False

-- | The pointee of a function pointer type. The type can be a newtype of
-- a function pointer, as @newtype Callback = Callback (FunPtr (IO ()))@:
-- the FFI chapter of the Haskell report marshals a value through any
-- number of newtypes, and GHC accepts such a wrapper result.
foreignFunPtrPointee :: TcType -> TcM (Maybe TcType)
foreignFunPtrPointee = go (0 :: Int)
  where
    go depth ty =
      case ty of
        TcTyCon (TyCon "FunPtr" 1) [pointed] -> pure (Just pointed)
        TcTyCon tyCon _
          | depth < 64 -> do
              mDataType <- lookupDataType tyCon
              case mDataType of
                Just dataType
                  | dtiFlavor dataType == NewtypeTyCon,
                    [constructor] <- dtiConstructors dataType,
                    [field] <- dciFields constructor,
                    Just substitution <- matchTypes [dciResTy constructor] [ty] ->
                      go (depth + 1) (applySubst substitution (dcfiType field))
                _ -> pure Nothing
        _ -> pure Nothing

checkForeignDynamic :: Maybe SourceSpan -> TcType -> TcM ()
checkForeignDynamic sourceSpan ty =
  case ty of
    TcForAllTy _ body -> checkForeignDynamic sourceSpan body
    TcFunTy (TcTyCon (TyCon "FunPtr" 1) [pointed]) function
      -- A type variable of the import is free in both types, and a type
      -- scheme comparison renames only variables that it binds.
      | pointed == function || equivalentTypeSchemes (typeSchemeFromType pointed) (typeSchemeFromType function) -> pure ()
    _ -> emitError sourceSpan (OtherError "a dynamic import must have type FunPtr f -> f")

splitFunctionType :: TcType -> ([TcType], TcType)
splitFunctionType ty =
  case ty of
    TcForAllTy _ body -> splitFunctionType body
    TcFunTy argument result ->
      let (arguments, finalResult) = splitFunctionType result
       in (argument : arguments, finalResult)
    _ -> ([], ty)

checkForeignValueType :: Maybe SourceSpan -> TcType -> TcM TcForeignMarshal
checkForeignValueType sourceSpan ty = do
  resolved <- resolveForeignValueType ty
  case resolved of
    Right marshal -> pure marshal
    Left problem -> do
      emitError sourceSpan (OtherError ("unsupported foreign import value type: " <> problem))
      primitiveMarshal ty [] "Int32#" TcForeignInt32 Nothing

-- | Find the primitive representation of a foreign value type.  The FFI
-- chapter of the Haskell report marshals a value through any number of
-- newtypes, and the boxed integer and pointer types of the base library are
-- single-constructor, single-field data types around a primitive type.  Both
-- unwrap the same way: through the one constructor of the type to its one
-- field, until a primitive type or a nullary constructor (the unit type of a
-- result) appears.
resolveForeignValueType :: TcType -> TcM (Either String TcForeignMarshal)
resolveForeignValueType sourceType = do
  cType <- foreignCType sourceType
  go cType (0 :: Int) [] sourceType
  where
    go cType depth constructors ty
      | depth > maximumUnwrapDepth = pure (Left ("too many newtype layers in " <> renderTcType sourceType))
      | otherwise =
          case ty of
            TcTyCon tyCon _
              | Just (primitiveName, abiType) <- lookup (tyConName tyCon, tyConArity tyCon) primitiveForeignTypes ->
                  Right <$> primitiveMarshal sourceType (reverse constructors) primitiveName abiType cType
              -- A byte array argument passes the address of its payload.
              | (tyConName tyCon, tyConArity tyCon) `elem` [("ByteArray#", 0), ("MutableByteArray#", 1)] ->
                  pure (Right (byteArrayMarshal ty))
              -- A thread passes the address of its heap object.  GHC base
              -- gives a ThreadId# to rts_getThreadId in this way.
              | (tyConName tyCon, tyConArity tyCon) == ("ThreadId#", 0) ->
                  pure (Right (heapObjectMarshal ty))
              | otherwise -> do
                  mDataType <- lookupDataType tyCon
                  case mDataType of
                    -- A Bool is an HsBool, which GHC declares as a C int of
                    -- the word width: False is 0, True is 1, and a nonzero
                    -- result is True. The constructors carry the two tags.
                    Just dataType
                      | isBoolTyCon tyCon,
                        constructorNames@[_, _] <- map dciName (dtiConstructors dataType) ->
                          Right <$> primitiveMarshal sourceType (reverse constructors <> constructorNames) "Int#" TcForeignInt cType
                    Just dataType
                      | [constructor] <- dtiConstructors dataType,
                        null (dciExTyVars constructor),
                        null (dciTheta constructor) ->
                          case dciFields constructor of
                            [field]
                              | Just substitution <- matchTypes [dciResTy constructor] [ty] ->
                                  go cType (depth + 1) (dciName constructor : constructors) (applySubst substitution (dcfiType field))
                            [] -> pure (Right (voidMarshal (reverse (dciName constructor : constructors))))
                            _ -> unsupported ty
                    _ -> unsupported ty
            _ -> unsupported ty
    unsupported ty
      | ty == sourceType = pure (Left (renderTcType ty))
      | otherwise = pure (Left (renderTcType ty <> " in " <> renderTcType sourceType))
    maximumUnwrapDepth = 64
    isBoolTyCon tyCon = tyConName tyCon == "Bool" && tyConModuleName tyCon == "GHC.Types" && tyConArity tyCon == 0
    byteArrayMarshal ty =
      TcForeignMarshal
        { tcForeignSourceType = sourceType,
          tcForeignPrimitiveType = ty,
          tcForeignConstructors = [],
          tcForeignAbiType = TcForeignAddr,
          tcForeignCType = Nothing
        }
    heapObjectMarshal ty =
      TcForeignMarshal
        { tcForeignSourceType = sourceType,
          tcForeignPrimitiveType = ty,
          tcForeignConstructors = [],
          tcForeignAbiType = TcForeignHeapObject,
          tcForeignCType = Nothing
        }
    voidMarshal constructors =
      TcForeignMarshal
        { tcForeignSourceType = sourceType,
          tcForeignPrimitiveType = sourceType,
          tcForeignConstructors = constructors,
          tcForeignAbiType = TcForeignVoid,
          tcForeignCType = Nothing
        }

-- | The C spelling of a foreign value type for a @capi@ wrapper, as GHC
-- derives it: a pointer type is spelled as a pointer to the C type of its
-- pointee, a type with a @CTYPE@ pragma is spelled as the pragma says, and a
-- newtype without one is spelled as its field.  A type with no spelling
-- along that path, a bare @Ptr a@ or a plain integer newtype for instance,
-- gives nothing, and the wrapper falls back to the ABI type.  The fallback
-- is why the pointee matters: a @void *@ satisfies a C function, but a
-- macro that reads through the pointer needs the real type.
foreignCType :: TcType -> TcM (Maybe CType)
foreignCType = go (0 :: Int)
  where
    go depth ty
      | depth > 64 = pure Nothing
      | otherwise =
          case ty of
            TcTyCon tyCon [pointee]
              | tyConName tyCon `elem` ["Ptr", "FunPtr"] -> fmap (pointer "") <$> go (depth + 1) pointee
              | tyConName tyCon == "ConstPtr" -> fmap (pointer "const ") <$> go (depth + 1) pointee
            TcTyCon tyCon _ -> do
              mDataType <- lookupDataType tyCon
              case mDataType of
                Just dataType
                  | Just cType <- dtiCType dataType -> pure (Just cType)
                  | dtiFlavor dataType == NewtypeTyCon,
                    [constructor] <- dtiConstructors dataType,
                    [field] <- dciFields constructor,
                    Just substitution <- matchTypes [dciResTy constructor] [ty] ->
                      go (depth + 1) (applySubst substitution (dcfiType field))
                _ -> pure Nothing
            _ -> pure Nothing
    pointer qualifier cType = cType {cTypeName = qualifier <> cTypeName cType <> " *"}

-- | Primitive types that the C ABI bridge understands, with the ABI value
-- each one marshals as.
primitiveForeignTypes :: [((Text, Int), (Text, TcForeignAbiType))]
primitiveForeignTypes =
  [ (("Int#", 0), ("Int#", TcForeignInt)),
    (("Int8#", 0), ("Int8#", TcForeignInt8)),
    (("Int16#", 0), ("Int16#", TcForeignInt16)),
    (("Int32#", 0), ("Int32#", TcForeignInt32)),
    (("Int64#", 0), ("Int64#", TcForeignInt64)),
    (("Word#", 0), ("Word#", TcForeignWord)),
    (("Word8#", 0), ("Word8#", TcForeignWord8)),
    (("Word16#", 0), ("Word16#", TcForeignWord16)),
    (("Word32#", 0), ("Word32#", TcForeignWord32)),
    (("Word64#", 0), ("Word64#", TcForeignWord64)),
    (("Float#", 0), ("Float#", TcForeignFloat)),
    (("Double#", 0), ("Double#", TcForeignDouble)),
    (("Addr#", 0), ("Addr#", TcForeignAddr)),
    -- A Char# is a Unicode code point, which C sees as a 32-bit word, and a
    -- StablePtr# is an address the runtime hands out.
    (("Char#", 0), ("Char#", TcForeignWord32)),
    (("StablePtr#", 1), ("StablePtr#", TcForeignAddr))
  ]

primitiveMarshal :: TcType -> [Text] -> Text -> TcForeignAbiType -> Maybe CType -> TcM TcForeignMarshal
primitiveMarshal sourceType constructors primitiveName abiType cType = do
  wiring <- getWiring
  kinds <- getKinds
  primitiveTyCon <- mkWiredTyCon (tcWiringPrimitiveTyCon wiring primitiveName) (typeKind kinds)
  pure
    TcForeignMarshal
      { tcForeignSourceType = sourceType,
        tcForeignPrimitiveType = TcTyCon primitiveTyCon [],
        tcForeignConstructors = constructors,
        tcForeignAbiType = abiType,
        tcForeignCType = cType
      }

annotateDeclAt :: Maybe SourceSpan -> TcAnnotation -> Decl -> Decl
annotateDeclAt Nothing tcAnn decl =
  annotateDecl (tcAnnType tcAnn) decl
annotateDeclAt (Just sp) tcAnn decl =
  DeclSourceSpan sp (annotateDecl (tcAnnType tcAnn) decl)

valueDeclSpan :: ValueDecl -> Maybe SourceSpan
valueDeclSpan valueDecl =
  case valueDecl of
    FunctionBind name _ -> unqualifiedNameSpan name
    PatternBind _ pat _ -> patternSpan pat

unqualifiedNameSpan :: UnqualifiedName -> Maybe SourceSpan
unqualifiedNameSpan =
  knownSourceSpan . unqualifiedNameSourceSpan

-- | The kind a declaration head is annotated with.
--
-- The binder carries the resolver identity of the declaration it heads, so
-- the kind is read from that declaration's own entry. Looking the name up
-- across the whole type-constructor environment would pick whichever
-- same-named constructor the environment iterates first, and default its
-- kind meta-variables rather than this declaration's.
tyConBindingType :: UnqualifiedName -> TcM TcType
tyConBindingType binder = do
  mInfo <- lookupDeclaredTyCon binder
  case mInfo of
    Just info -> defaultKindMetas (typeSchemeBody (tciKindScheme info))
    Nothing -> missingTypeInfo ("type constructor " <> T.unpack (unqualifiedNameText binder))

annotateValueDeclTc :: Map Text TcType -> ValueDecl -> TcM (TcType, ValueDecl)
annotateValueDeclTc checkedValueTypes valueDecl =
  case valueDecl of
    FunctionBind name matches -> do
      bindingTy <- checkedBinderType name
      pure (bindingTy, FunctionBind name matches)
    PatternBind anns pat rhs ->
      case patternBinderSyntaxName pat of
        Just name -> do
          bindingTy <- checkedBinderType name
          pure (bindingTy, PatternBind anns pat rhs)
        Nothing -> do
          -- A pattern binding that binds no single name is named by its
          -- shape, so only the checked results can give it a type.
          let name = patternBindingResultName pat
          ty <- maybe (missingTypeInfo ("pattern binding " <> T.unpack name)) pure (Map.lookup name checkedValueTypes)
          pure (ty, valueDecl)
  where
    checkedBinderType name =
      case Map.lookup (unqualifiedNameText name) checkedValueTypes of
        Just ty -> pure ty
        Nothing -> bindingType =<< resolvedUnqualifiedTermKey name

annotateInstanceDeclTc :: (Text, Text) -> Bool -> InstanceDecl -> TcM Decl
annotateInstanceDeclTc origin derived = annotateInstanceDeclWithPlan origin derived Nothing

annotateInstanceDeclWithPlan :: (Text, Text) -> Bool -> Maybe TcDerivingPlan -> InstanceDecl -> TcM Decl
annotateInstanceDeclWithPlan origin derived coercedPlan instanceDecl =
  case (instanceHeadName (instanceDeclHead instanceDecl), instanceHeadArguments (instanceDeclHead instanceDecl)) of
    -- An instance of a nullary class has no head types and still needs to be
    -- registered and annotated: the FC desugarer refuses an instance
    -- declaration that carries no type-checker annotation.
    (Nothing, _) -> pure (DeclInstance instanceDecl)
    (Just className, headArgTypes) -> do
      (rawTvIds, tvEnv) <- makeInstanceTyVarEnv instanceDecl headArgTypes
      let classNameText = nameText className
      rawHeadTys <- checkInstanceHeadTypes className tvEnv headArgTypes
      rawContext <- surfaceContextToPreds tvEnv (instanceDeclContext instanceDecl)
      tvIds <- resolveInstanceTyVars origin rawTvIds rawHeadTys
      headTys <- mapM defaultTypeKinds rawHeadTys
      -- A synonym in the context can put a kind meta in a type position:
      -- @type Arity (ty :: k) = Arity' k@ in servant. The meta is solved,
      -- but the kind defaults do not zonk a type, thus the context is
      -- zonked first.
      context <- mapM (defaultPredKinds <=< zonkPred) rawContext
      kinds <- getKinds
      classInfo <- lookupClassNamed className
      info <- maybe (missingTypeInfo ("class " <> T.unpack classNameText)) pure classInfo
      dictName <- lookupInstanceDictName origin (knownSourceSpan (nameSourceSpan className)) (ciTyCon info) headTys
      kindSubstitution <- instanceKindSubstitution info headTys
      let classSubstitution =
            Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip (ciTyVars info) headTys] <> kindSubstitution
          superClassTypes = map (applySubst classSubstitution) (ciSuperClassTypes info)
          defaults = ciDefaultMethods info
      superClasses <- mapM constraintTypePred superClassTypes
      superClassEvidence <- mapM (solveInstanceSuperClass classNameText context) superClasses
      -- Only a method the instance leaves to its class default needs the
      -- evidence of the default signature.
      let definedMethods =
            [ name
            | item <- instanceDeclItems instanceDecl,
              InstanceItemBind _ valueDecl <- [peelInstanceDeclItemSourceSpan item],
              name <- valueDeclBinderNames valueDecl
            ]
      defaultMethodUses <-
        sequence
          [ do
              expectedScheme <- methodExpectedScheme info headTys methodName
              let ForAll _ methodPredicates methodBody = expectedScheme
              -- A variable the default signature quantifies on its own and
              -- keeps out of the method type -- @f@ in @(RandomGen f,
              -- FrozenGen f m, g ~ MutableGen f m)@ -- is chosen when the
              -- instance takes the default, not fixed by it. It stands for
              -- whatever the signature's own constraints determine, so it is
              -- solved here rather than held rigid. A variable the method
              -- type does mention is determined by the match below instead.
              let classVariables = map tvUnique (ciKindTyVars info <> ciTyVars info)
                  signatureOwnVariables = [variable | variable <- signatureVariables, tvUnique variable `notElem` classVariables]
              signatureMetas <-
                Map.fromList
                  <$> sequence
                    [ (tvUnique variable,) <$> freshMetaTvOfKind (tvKind variable)
                    | variable <- signatureOwnVariables,
                      not (typeMentionsTyVar variable signatureBody)
                    ]
              let openSubstitution = Map.union signatureMetas classSubstitution
                  signatureSubstitution =
                    fromMaybe Map.empty (matchTypes [applySubst openSubstitution signatureBody] [methodBody])
                  instantiateSignature = applySubst signatureSubstitution . applySubst openSubstitution
                  predicates =
                    map (applySubstPred signatureSubstitution . applySubstPred openSubstitution) signaturePredicates
              evidence <- solveInstanceDefaultSignature classNameText (context <> methodPredicates) predicates
              -- The instance head gives the class binders of the worker. A
              -- binder the method type shares is the method's own variable,
              -- which the wrapper binds; one the signature keeps to itself
              -- is whatever solving chose.
              signatureTypes <- mapM (zonkType . instantiateSignature . TcTyVar) signatureVariables
              pure (methodName, signatureTypes, evidence)
          | methodName <- defaults,
            methodName `notElem` definedMethods,
            isNothing coercedPlan,
            Just (ForAll signatureVariables signaturePredicates signatureBody) <- [lookup methodName (ciDefaultSignatures info)]
          ]
      -- Without a default signature, the worker has the type of the method.
      ordinaryDefaultTypes <-
        sequence
          [ (methodName,) <$> methodTypesAtHead info headTys methodName
          | methodName <- defaults,
            methodName `notElem` definedMethods,
            isNothing coercedPlan,
            isNothing (lookup methodName (ciDefaultSignatures info))
          ]
      -- GHC warns when an instance leaves out a method with no default and
      -- fills the slot with a body that raises; the desugarer does the same.
      let missingMethods =
            [ methodName
            | not derived,
              (methodName, _) <- ciMethods info,
              methodName `notElem` definedMethods,
              methodName `notElem` defaults
            ]
      mapM_
        ( \methodName ->
            emitWarning
              (Just "missing-methods")
              (knownSourceSpan (nameSourceSpan className))
              (OtherError ("no implementation of " <> T.unpack methodName <> ", and class " <> T.unpack classNameText <> " gives no default; calling it raises at run time"))
        )
        missingMethods
      noMethodError <-
        if null missingMethods
          then pure Nothing
          else checkNoMethodBindingError (knownSourceSpan (nameSourceSpan className)) (instanceDeclNoMethodError instanceDecl)
      contextDicts <- mapM predDictBinder context
      superClassBinders <- mapM predDictBinder superClasses
      familyInstances <- getTypeFamilyInstanceMap
      let lookupEquation axiomName =
            Map.lookup (TcAxiomKey (PackageId (fst origin)) (snd origin) axiomName) familyInstances
          explicitNames = mapMaybe typeFamilyInstName (instanceDeclTypeFamilyInsts instanceDecl)
          explicitEquation familyInst = listToMaybe (mapMaybe lookupEquation (sourceTypeFamilyAxiomNames origin (Just dictName) (typeFamilyInstLhs familyInst) (typeFamilyInstRhs familyInst)))
          defaultEquations =
            [ equation
            | associated <- ciAssociatedTypes info,
              tyConName (atiTyCon associated) `notElem` explicitNames,
              Just _ <- [atiDefault associated],
              Just equation <- [lookupEquation (associatedDefaultAxiomName associated dictName)]
            ]
          annotateItem item =
            case item of
              InstanceItemSourceSpan ann inner -> InstanceItemSourceSpan ann (annotateItem inner)
              InstanceItemError ann inner -> InstanceItemError ann (annotateItem inner)
              InstanceItemTypeFamilyInst familyInst
                | Just equation <- explicitEquation familyInst -> InstanceItemTypeFamilyInst familyInst {typeFamilyInstInfo = Just equation}
              _ -> item
          items = map annotateItem (instanceDeclItems instanceDecl)
          associatedEquations = mapMaybe explicitEquation (instanceDeclTypeFamilyInsts instanceDecl) <> defaultEquations
      let dictTy = foldr TcForAllTy (TcQualTy context (TcTyCon (ciTyCon info) headTys)) tvIds
          methodOrder = map fst (ciMethods info)
          specializeVariable variable = setTyVarKind (applySubst kindSubstitution (tvKind variable)) variable
          classTyVars = map specializeVariable (ciTyVars info)
          specializeKinds (name, Scheme inferred specified predicates body) =
            ( name,
              Scheme
                (specializeVariables inferred)
                (specializeVariables specified)
                (map (applySubstPred kindSubstitution) predicates)
                (applySubst kindSubstitution body)
            )
          specializeVariables variables =
            [specializeVariable variable | variable <- variables, Map.notMember (tvUnique variable) kindSubstitution]
          classMethods = zipWith (classMethodFromInfo info {ciTyVars = classTyVars}) [0 :: Int ..] (map specializeKinds (ciMethods info))
          instAnn =
            TcInstanceAnnotation
              { tcInstanceDictName = dictName,
                tcInstanceDictType = dictTy,
                tcInstanceClassTyCon = ciTyCon info,
                tcInstanceTyVars = tvIds,
                tcInstanceHeadTypes = headTys,
                tcInstanceClassTyVars = classTyVars,
                tcInstanceClassOrigin = ciOrigin info,
                tcInstanceClassSuperClasses = map (constraintTypeDictBinder kinds) (ciSuperClassTypes info),
                tcInstanceClassMethods = classMethods,
                tcInstanceContextDicts = contextDicts,
                tcInstanceSuperClasses = zip superClassBinders superClassEvidence,
                tcInstanceMethodOrder = methodOrder,
                tcInstanceDefaultMethods = defaults,
                tcInstanceDefaultMethodEvidence = [(methodName, evidence) | (methodName, _, evidence) <- defaultMethodUses],
                tcInstanceDefaultMethodTypes = ordinaryDefaultTypes <> [(methodName, signatureTypes) | (methodName, signatureTypes, _) <- defaultMethodUses],
                tcInstanceAssociatedTypes = associatedEquations,
                tcInstanceNoMethodError = noMethodError,
                tcInstanceCoerced = Nothing
              }
      checkedAnn <- case coercedPlan of
        Nothing -> pure instAnn
        Just plan -> checkCoercedInstance origin solveInstanceSuperClass (proveInstanceCoercible (ciName info)) methodExpectedScheme methodSelectorTypes plan info context instAnn
      pure (DeclInstance (instanceDecl {instanceDeclItems = items, instanceDeclTc = Just checkedAnn}))

-- | The function that the body of a missing method calls. GHC calls
-- @noMethodBindingError@ of @Control.Exception.Base@, thus the method
-- raises a 'NoMethodError' that a program can catch. The type must be
-- @forall a. Addr# -> a@, because the desugarer applies the function to a
-- string literal at the type of the method.
--
-- A module that cannot see the function, such as a module of a package
-- below @aihc-base@, gets no function here. The type check of the module
-- does not need it. The desugarer reports the problem if it must make the
-- body of the method.
checkNoMethodBindingError :: Maybe SourceSpan -> Maybe Name -> TcM (Maybe Resolved)
checkNoMethodBindingError sp name =
  case nameResolved =<< name of
    Nothing -> pure Nothing
    Just resolution -> do
      binder <- lookupResolvedTerm "noMethodBindingError" (resolutionTarget resolution)
      case binder of
        Just (TcIdBinder (ForAll [variable] [] (TcFunTy (TcTyCon addrTyCon []) (TcTyVar result))) _)
          | tvUnique variable == tvUnique result,
            tyConName addrTyCon == "Addr#",
            tyConModuleName addrTyCon == "GHC.Prim" ->
              pure (Just resolution)
        _ -> do
          emitError sp (OtherError "noMethodBindingError must have the type forall a. Addr# -> a")
          pure Nothing

classMethodFromInfo :: ClassInfo -> Int -> (Text, TypeScheme) -> TcClassMethodAnnotation
classMethodFromInfo info index (methodName, scheme) =
  let methodType = schemeToType scheme
      (typeVariables, _) = peelForAlls methodType
      dictionaryType = TcTyCon (ciTyCon info) (map TcTyVar (ciTyVars info))
   in TcClassMethodAnnotation
        { tcClassMethodName = methodName,
          tcClassMethodType = methodType,
          tcClassMethodTyVars = typeVariables,
          tcClassMethodDictType = dictionaryType,
          tcClassMethodIndex = index
        }

-- | Discharge the context of the default signature that an instance takes
-- for a method it leaves out.
--
-- The predicates are solved one at a time, but they are one set: an
-- equality among them can name a type family whose injectivity annotation
-- determines a variable that the dictionary predicates mention. Improving
-- the equalities first gives the dictionaries that variable; without it
-- @f@ in @(RandomGen f, FrozenGen f m, g ~ MutableGen f m)@ would stay a
-- meta variable that no predicate on its own can solve.
-- | Solve the constraints of a default signature at an instance.
--
-- A constraint can be stuck only until a different constraint solves a
-- meta variable. In @(Functor f, Element (f a) ~ a, f a ~ mono)@, the last
-- equality chooses @f@ and @a@. Thus, the solver tries the stuck constraints
-- again while one round solves a constraint or a meta variable.
--
-- A variable of the default signature that the method type does not
-- mention is a meta variable here. A functional dependency can determine
-- it from a given: in @(Sat s0, State s0 m)@ with the given @State s m@
-- and @m -> s@, the dependency gives @s0 := s@. Thus each round first
-- improves the pending constraints against the givens.
solveInstanceDefaultSignature :: Text -> [Pred] -> [Pred] -> TcM [EvTerm]
solveInstanceDefaultSignature className givens predicates = do
  _ <- improveInjectivity givens [predicate | predicate@EqPred {} <- predicates]
  solved <- go Map.empty (zip [0 :: Int ..] predicates)
  pure (Map.elems solved)
  where
    go solved pending = do
      improvable <- mapM (\(_, predicate) -> (\evidence -> mkWantedCt predicate evidence (InstOrigin className) Nothing) <$> freshEvVar) pending
      _ <- improveFunDeps givens improvable
      before <- mapM (zonkPred . snd) pending
      attempts <- mapM (\(index, predicate) -> (index,predicate,) <$> attemptInstanceConstraint className givens predicate) pending
      after <- mapM (zonkPred . snd) pending
      let newlySolved = Map.fromList [(index, term) | (index, _, Right term) <- attempts]
          stuck = [(index, predicate, failure) | (index, predicate, Left failure) <- attempts]
          solved' = Map.union solved newlySolved
          progress = not (Map.null newlySolved) || before /= after
      if null stuck
        then pure solved'
        else
          if progress
            then go solved' [(index, predicate) | (index, predicate, _) <- stuck]
            else do
              reported <-
                mapM
                  ( \(index, _, (constraint, evidenceVariable)) -> do
                      reportUnsolvedDict constraint
                      pure (index, EvVarTerm evidenceVariable)
                  )
                  stuck
              pure (Map.union solved' (Map.fromList reported))

solveInstanceSuperClass :: Text -> [Pred] -> Pred -> TcM EvTerm
solveInstanceSuperClass className givens predicate = do
  fromInstance <- superClassFromInstance className givens predicate
  result <- maybe (attemptInstanceConstraint className givens predicate) (pure . Right) fromInstance
  case result of
    Right term -> pure term
    Left (stuck, evidenceVariable) -> do
      reportUnsolvedDict stuck
      pure (EvVarTerm evidenceVariable)

-- | Whether the givens prove that two types have the same representation.
-- A failed proof keeps no unification.
proveInstanceCoercible :: Text -> [Pred] -> TcType -> TcType -> TcM Bool
proveInstanceCoercible className givens source target = do
  coercible <- wiredTyConIdentity tcWiringCoercibleTyCon
  saved <- saveTcSnapshot
  result <- attemptInstanceConstraint className givens (ClassPred coercible [source, target])
  case result of
    Right _ -> pure True
    Left _ -> False <$ restoreTcSnapshot saved

-- | Solve a superclass of an instance through the single instance that
-- matches it. Only the instance context uses the givens.
--
-- A superclass of a given can be the dictionary that the instance
-- defines. In @instance (Alt p, Inp (Fx p)) => Pars (Fx p)@ with @class
-- Pars m => Look m@ and @class Look m => Inp m@, the given @Inp (Fx p)@
-- gives @Pars (Fx p)@, and its superclass @Alt (Fx p)@. If the superclass
-- of the dictionary comes from that path, the dictionary refers to itself
-- and the program does not end. GHC does not use such a path. The instance
-- @Alt p => Alt (Fx p)@ gives the superclass without a loop.
--
-- The instance matches the normal form of the superclass for the givens.
--
-- When the instance cannot solve the superclass, the state goes back, and
-- the usual solution applies.
superClassFromInstance :: Text -> [Pred] -> Pred -> TcM (Maybe EvTerm)
superClassFromInstance className givens predicate =
  case predicate of
    -- Without a given, the usual solution uses only instances, and it
    -- shares the dictionaries of an instance cycle.
    ClassPred {} | not (null givens) -> do
      saved <- saveTcSnapshot
      evidenceVariable <- freshEvVar
      let constraint = mkWantedCt predicate evidenceVariable (InstOrigin className) Nothing
      reduced <- reduceByInstance IgnoreGivens givens constraint
      solved <- case reduced of
        Just parts -> all isSolved <$> mapM (solveDictWithGivens givens) parts
        Nothing -> pure False
      evidence <- if solved then lookupEvidence evidenceVariable >>= traverse expand else pure Nothing
      case evidence of
        Just term -> pure (Just term)
        Nothing -> do
          restoreTcSnapshot saved
          pure Nothing
    _ -> pure Nothing
  where
    isSolved result =
      case result of
        DictSolved -> True
        DictStuck _ -> False
    expand term =
      case term of
        EvDict origin name types arguments -> EvDict origin name types <$> mapM expandArgument arguments
        EvCast inner coercion -> (`EvCast` coercion) <$> expand inner
        _ -> pure term
    expandArgument argument =
      case argument of
        EvVarTerm variable -> fromMaybe argument <$> lookupEvidence variable
        _ -> pure argument

-- | Try to solve one instance constraint. A stuck constraint gives no error.
-- The stuck result keeps the evidence variable of the attempt.
attemptInstanceConstraint :: Text -> [Pred] -> Pred -> TcM (Either (Ct, EvVar) EvTerm)
attemptInstanceConstraint className givens predicate = do
  evidenceVariable <- freshEvVar
  let constraint = mkWantedCt predicate evidenceVariable (InstOrigin className) Nothing
  result <- case predicate of
    EqPred {} -> do
      equality <- withGivenPredicates givens (solveEquality constraint)
      pure $ case equality of
        EqSolved -> DictSolved
        _ -> DictStuck constraint
    _ -> solveDictWithGivens givens constraint
  case result of
    DictSolved -> do
      evidence <- lookupEvidence evidenceVariable
      case evidence of
        Just term -> pure (Right term)
        Nothing -> missingTypeInfo ("superclass evidence for " <> T.unpack className)
    DictStuck stuck -> pure (Left (stuck, evidenceVariable))

tcClassDeclBodies :: Decl -> TcM Decl
tcClassDeclBodies (DeclSourceSpan ann inner) =
  DeclSourceSpan ann <$> tcClassDeclBodies inner
tcClassDeclBodies (DeclTc info inner) =
  DeclTc info <$> tcClassDeclBodies inner
tcClassDeclBodies (DeclError err inner) =
  DeclError err <$> tcClassDeclBodies inner
tcClassDeclBodies (DeclClass classDecl) = do
  let classBinder = binderHeadName (classDeclHead classDecl)
  classInfo <- lookupDeclaredClass classBinder
  case classInfo of
    Nothing -> missingTypeInfo ("class " <> T.unpack (unqualifiedNameText classBinder))
    Just info -> do
      items <- mapM (tcClassDefaultBody (ciTyCon info)) (classDeclItems classDecl)
      pure (DeclClass (classDecl {classDeclItems = items}))
tcClassDeclBodies decl = pure decl

tcClassDefaultBody :: TyCon -> ClassDeclItem -> TcM ClassDeclItem
tcClassDefaultBody classTyCon item =
  case item of
    ClassItemSourceSpan ann inner -> ClassItemSourceSpan ann <$> tcClassDefaultBody classTyCon inner
    ClassItemError ann inner -> ClassItemError ann <$> tcClassDefaultBody classTyCon inner
    ClassItemDefault tc valueDecl -> do
      checked <- tcClassDefaultValue classTyCon valueDecl
      pure (ClassItemDefault tc checked)
    _ -> pure item

tcClassDefaultValue :: TyCon -> ValueDecl -> TcM ValueDecl
tcClassDefaultValue classTyCon valueDecl =
  case valueDeclBinderName valueDecl of
    Nothing -> pure valueDecl
    Just (methodName, _) -> do
      binder <- lookupTermKey (tyConMemberTermKey classTyCon (defaultMethodName methodName))
      case binder of
        Just (TcIdBinder (ForAll methodTyVars givens methodTy) _) -> do
          classVariables <- maybe [] ciTyVars <$> lookupClass classTyCon
          recordMatchSkolems [variable | variable <- methodTyVars, tvUnique variable `elem` map tvUnique classVariables]
          case valueDecl of
            FunctionBind name matches -> do
              (argumentTypes, resultType, arityMatches, arityCts) <- splitMatchType methodTy matches
              -- The class and the default signature give the givens of the
              -- body. A pattern-match implication inside the body can then
              -- discharge a wanted against them, as in an instance method.
              results <-
                withScopedTyVars (tyVarScope methodTyVars) $
                  withGivenPredicates givens $
                    mapM (tcMatchEquation Nothing argumentTypes resultType) arityMatches
              solveInstanceBodyConstraints givens (simpleWanteds arityCts : map snd results)
              pure (FunctionBind name (map fst results))
            PatternBind annotations pattern' rhs -> do
              results <-
                withScopedTyVars (tyVarScope methodTyVars) $
                  withGivenPredicates givens $
                    mapM (tcMatchEquation Nothing [] methodTy) [zeroArgMatch (patternSpan pattern') rhs]
              solveInstanceBodyConstraints givens (map snd results)
              case results of
                [(match, _)] -> pure (PatternBind annotations pattern' (matchRhs match))
                _ -> pure valueDecl
        _ -> missingTypeInfo ("class default method " <> T.unpack methodName)

tcInstanceDeclBodies :: Decl -> TcM Decl
tcInstanceDeclBodies (DeclInstance instanceDecl)
  | Just annotation <- instanceDeclTc instanceDecl = do
      let classNameText = tyConName (tcInstanceClassTyCon annotation)
          headTys = tcInstanceHeadTypes annotation
      let givens = map tcDictBinderPred (tcInstanceContextDicts annotation)
      classInfo <- lookupClass (tcInstanceClassTyCon annotation) >>= maybe (missingTypeInfo ("class " <> T.unpack classNameText)) pure
      recordMatchSkolems (tcInstanceTyVars annotation)
      schemes <- freshMethodSchemes classInfo headTys
      -- The kind generalization gives a name such as @k1@ to each kind
      -- variable that it adds. The source does not have these variables, so
      -- their names must not capture a @k1@ of a method signature.
      let sourceNames =
            map tyVarBinderName (instanceDeclForall instanceDecl)
              <> concatMap freeTypeVars (instanceDeclHead instanceDecl : instanceDeclContext instanceDecl)
          instanceScope = tyVarScope (filter ((`elem` sourceNames) . tvName) (tcInstanceTyVars annotation))
          -- A generated body can name the variables of the instance head in
          -- each language edition.
          inScope
            | isJust (instanceDeclDerived instanceDecl) = withImpliedScopedTyVars instanceScope
            | otherwise = withScopedTyVars instanceScope
      items <-
        inScope $
          mapM (tcInstanceItemBody instanceScope schemes givens (instanceMethodSignatures (instanceDeclItems instanceDecl))) (instanceDeclItems instanceDecl)
      pure (DeclInstance (instanceDecl {instanceDeclItems = items}))
tcInstanceDeclBodies (DeclTc info inner) = DeclTc info <$> tcInstanceDeclBodies inner
tcInstanceDeclBodies (DeclSourceSpan ann inner) = DeclSourceSpan ann <$> tcInstanceDeclBodies inner
tcInstanceDeclBodies (DeclInstance instanceDecl) =
  case (instanceHeadName (instanceDeclHead instanceDecl), instanceHeadArguments (instanceDeclHead instanceDecl)) of
    -- An instance of a nullary class has no head types and still needs to be
    -- registered and annotated: the FC desugarer refuses an instance
    -- declaration that carries no type-checker annotation.
    (Nothing, _) -> pure (DeclInstance instanceDecl)
    (Just className, headArgTypes) -> do
      let classNameText = nameText className
      (_, tvEnv) <- makeInstanceTyVarEnv instanceDecl headArgTypes
      rawHeadTys <- checkInstanceHeadTypes className tvEnv headArgTypes
      rawGivens <- surfaceContextToPreds tvEnv (instanceDeclContext instanceDecl)
      headTys <- mapM defaultTypeKinds rawHeadTys
      givens <- mapM defaultPredKinds rawGivens
      classInfo <- lookupClassNamed className >>= maybe (missingTypeInfo ("class " <> T.unpack classNameText)) pure
      recordMatchSkolems (map fst (Map.elems tvEnv))
      schemes <- freshMethodSchemes classInfo headTys
      items <-
        withScopedTyVars tvEnv $
          mapM (tcInstanceItemBody tvEnv schemes givens (instanceMethodSignatures (instanceDeclItems instanceDecl))) (instanceDeclItems instanceDecl)
      pure (DeclInstance (instanceDecl {instanceDeclItems = items}))
tcInstanceDeclBodies decl =
  pure decl

-- | The scope of type variables that keep their source names, for an
-- instance head or a class head.
tyVarScope :: [TyVarId] -> Map Text (TyVarId, TcType)
tyVarScope tyVars = Map.fromList [(tvName tyVar, (tyVar, tvKind tyVar)) | tyVar <- tyVars]

-- | Zonk the kinds of the binders of a type scheme.
zonkSchemeKinds :: TypeScheme -> TcM TypeScheme
zonkSchemeKinds (Scheme inferred specified predicates body) =
  -- The body and the predicates keep the kind arguments of their
  -- poly-kinded constructors, as the kind @z@ of @D \@z k q@. The kind
  -- check solves them to binders, thus they are zonked too, and the
  -- instantiation replaces them.
  Scheme <$> mapM zonkBinder inferred <*> mapM zonkBinder specified <*> mapM zonkPred predicates <*> zonkType body
  where
    zonkBinder tyVar = do
      kind <- zonkKind (tvKind tyVar)
      pure (setTyVarKind kind tyVar)

instanceMethodSignatures :: [InstanceDeclItem] -> Map Text Type
instanceMethodSignatures = Map.fromList . concatMap collect
  where
    collect (InstanceItemSourceSpan _ inner) = collect inner
    collect (InstanceItemError _ inner) = collect inner
    collect (InstanceItemTypeSig names ty) = [(unqualifiedNameText name, ty) | name <- names]
    collect _ = []

-- | Check the instance signature against the class method type.
-- Explicit type variables keep their source names in the method body.
-- The type variables of the instance head scope over the signature also
-- without ScopedTypeVariables, as in GHC. Thus the @m@ of
-- @left :: MSF m a b -> ...@ in @instance Monad m => ArrowChoice (MSF m)@
-- is the @m@ of the instance context.
instanceMethodScope :: Map Text (TyVarId, TcType) -> Map Text Type -> Text -> [Pred] -> TypeScheme -> [Match] -> TcM TvKindEnv
instanceMethodScope instanceScope signatures name givens (ForAll _ predicates expected) matches =
  case Map.lookup name signatures of
    Nothing -> pure Map.empty
    Just signature -> do
      -- The signature is complete, thus its open kinds are kind variables.
      -- The body must not solve them. With an open kind @k@ of @bs@, the
      -- kind check of a match on @bs ~ '[]@ is not complete, and @Fmap ff
      -- bs@ does not reduce.
      scheme <- generalizeSchemeKinds False =<< withImpliedScopedTyVars instanceScope (sigToScheme signature)
      let ForAll variables signaturePredicates signatureType = scheme
      withScopedTyVars (scopedSigTyVars (explicitForallNames signature) variables) $ do
        (arguments, result, arityMatches, arityCts) <- splitMatchType signatureType matches
        checked <- withGivenPredicates (givens <> signaturePredicates) (mapM (tcMatchEquation Nothing arguments result) arityMatches)
        solveInstanceBodyConstraints (givens <> signaturePredicates) (simpleWanteds arityCts : map snd checked)
      -- The kind of a binder without a kind annotation is a meta variable,
      -- which the kind check of the signature can solve to a kind with
      -- another binder. In @forall z (k :: z -> Type) q. D k q -> Maybe
      -- ()@, the kind of @q@ is then @z -> Type@. The instantiation must
      -- replace that @z@ too, thus it needs the zonked kinds.
      instantiated <- instantiateWithArgs =<< zonkSchemeKinds scheme
      evidence <- freshEvVar
      let span' = surfaceTypeSpan signature
          origin = SigOrigin span'
          equality = mkWantedCt (EqPred (instType instantiated) expected) evidence origin span'
      constraints <- forM (instPreds instantiated) $ \predicate -> do
        ev <- freshEvVar
        pure (mkWantedCt predicate ev origin span')
      solveBodyConstraintsWithGivens (givens <> predicates) (simpleWanteds (equality : constraints))
      arguments <- mapM zonkType (instTypeArgs instantiated)
      -- A variable that the signature type and context do not mention
      -- cannot become another type. The type of an arrow does not keep its
      -- multiplicity, so the @m@ of @op :: forall a m. f a %m-> f a@ is
      -- such a variable. Its argument stays an unsolved meta, and the
      -- variable is still polymorphic.
      let unmentioned variable =
            not (typeMentionsTyVar variable signatureType || any (predicateMentionsTyVar variable) signaturePredicates)
          explicit variable = tvName variable `elem` explicitForallNames signature
      forM_ (zip variables arguments) $ \(variable, argument) ->
        when (explicit variable && not (unmentioned variable)) $
          case argument of
            TcTyVar _ -> pure ()
            _ -> emitError span' (OtherError "an explicit instance signature variable must remain polymorphic")
      pure
        ( Map.fromList
            [ (tvName variable, (scoped, tvKind scoped))
            | (variable, argument) <- zip variables arguments,
              explicit variable,
              scoped <- case argument of
                TcTyVar tyVar -> [tyVar]
                _ | unmentioned variable -> [variable]
                _ -> []
            ]
        )

-- | Check one method binding of an instance. The expected types come from
-- 'freshMethodSchemes', so the equations of one method that the source
-- splits over several items share one type.
tcInstanceItemBody :: Map Text (TyVarId, TcType) -> Map Text TypeScheme -> [Pred] -> Map Text Type -> InstanceDeclItem -> TcM InstanceDeclItem
tcInstanceItemBody instanceScope schemes givens signatures item =
  case item of
    InstanceItemSourceSpan ann inner ->
      InstanceItemSourceSpan ann <$> tcInstanceItemBody instanceScope schemes givens signatures inner
    InstanceItemError err inner ->
      InstanceItemError err <$> tcInstanceItemBody instanceScope schemes givens signatures inner
    InstanceItemBind _ (FunctionBind name matchesWithTypeArguments) -> do
      scheme <- instanceMethodScheme schemes (unqualifiedNameText name)
      let ForAll methodTyVars methodGivens methodTy = scheme
      -- A method can have required type arguments. Its equations give a
      -- pattern for each, as the equations of a function do.
      (matches, matchAliases) <- dropSchemeTypePatterns (typeSchemeSpecified scheme) matchesWithTypeArguments
      scope <- instanceMethodScope instanceScope signatures (unqualifiedNameText name) givens scheme matches
      (results, failed) <-
        withErrorTracking $ withScopedTyVars scope $ do
          (argTys, resTy, arityMatches, arityCts) <- splitMatchType methodTy matches
          -- The instance context and the method's own context are givens for
          -- the body, so a pattern-match implication inside it can discharge
          -- a wanted against them.
          results <-
            withGivenPredicates (givens <> methodGivens) $
              zipWithM
                (\aliases -> withTypePatternAliases methodTyVars aliases . tcMatchEquation Nothing argTys resTy)
                matchAliases
                arityMatches
          solveInstanceBodyConstraints (givens <> methodGivens) (simpleWanteds arityCts : map snd results)
          pure results
      -- A body with a type error keeps pending annotations that have no
      -- evidence. Keep the unchecked body so finalization does not abort.
      if failed
        then pure item
        else do
          let methodName = unqualifiedNameText name
              checkedType = foldr TcForAllTy (qualifiedType methodGivens methodTy) methodTyVars
              methodInfo = TcInstanceMethodAnnotation methodName checkedType
          pure (InstanceItemBind (Just methodInfo) (FunctionBind name (map fst results)))
    InstanceItemBind _ (PatternBind mult pat rhs) ->
      case patternBinderName pat of
        Just (methodName, _) -> do
          scheme <- instanceMethodScheme schemes methodName
          let ForAll methodTyVars methodGivens methodTy = scheme
          scope <- instanceMethodScope instanceScope signatures methodName givens scheme [zeroArgMatch (patternSpan pat) rhs]
          (results, failed) <-
            withErrorTracking $ withScopedTyVars scope $ do
              results <- withGivenPredicates (givens <> methodGivens) (mapM (tcMatchEquation Nothing [] methodTy) [zeroArgMatch (patternSpan pat) rhs])
              solveInstanceBodyConstraints (givens <> methodGivens) (map snd results)
              pure results
          case results of
            [(match, _)]
              | not failed ->
                  let checkedType = foldr TcForAllTy (qualifiedType methodGivens methodTy) methodTyVars
                      methodInfo = TcInstanceMethodAnnotation methodName checkedType
                   in pure (InstanceItemBind (Just methodInfo) (PatternBind mult pat (matchRhs match)))
            _ -> pure item
        Nothing -> pure item
    _ -> pure item
  where
    qualifiedType predicates ty
      | null predicates = ty
      | otherwise = TcQualTy predicates ty

solveInstanceBodyConstraints :: [Pred] -> [WantedConstraints] -> TcM ()
solveInstanceBodyConstraints givens results =
  solveBodyConstraintsWithGivens givens (mconcat results)

solveBodyConstraintsWithGivens :: [Pred] -> WantedConstraints -> TcM ()
solveBodyConstraintsWithGivens = solveBodyConstraintsWithOpenType Nothing

-- | Solve the constraints of a body under the givens of its signature. The
-- givens stay available after metavariable assignments and during
-- decomposition.
--
-- A partial signature leaves type variables open. The first argument is then
-- its type.
solveBodyConstraintsWithOpenType :: Maybe TcType -> [Pred] -> WantedConstraints -> TcM ()
solveBodyConstraintsWithOpenType openType givens wanteds = withGivenPredicates givens $ do
  let cts = wcSimple wanteds
  implications <- mapM addOuterGivens (wcImplications wanteds)
  residual <- filterM (fmap not . solveGivenEquality givens) cts
  solveResult <- solveWithImpls residual implications
  -- The inert set holds the stuck flat wanteds, which are in @cts@, and
  -- the wanteds that the implications deferred, which are not. An
  -- equality in the inert set always gets another attempt, also when it
  -- is in @cts@: a branch can give an equality outward to wait for a meta
  -- variable of its givens (see 'Aihc.Tc.Solve.solveWantedWithGivens'),
  -- and 'attemptClassCt' does not examine equalities.
  let deferred = filter (\ct -> isEqualityCt ct || ctEvVar ct `notElem` map ctEvVar cts) (inertDicts (srInerts solveResult))
  -- The residual holds the equalities that wait on a type family
  -- application. An implication can also defer an equality. Give it another
  -- attempt, because the enclosing solve can have solved its meta variables.
  flatStuck <- concat <$> mapM attemptClassCt cts
  deferredStuck <- concat <$> mapM attemptStuckCt deferred
  let stuck = srResidual solveResult <> flatStuck <> deferredStuck
  -- A complete signature makes every type variable of the binding rigid, so
  -- a meta-variable that survives the solve is ambiguous. Defaulting may
  -- make it concrete, which lets a second attempt discharge the constraint.
  -- Two kinds of type variables are not ambiguous. A later use can fix a
  -- type variable of a restricted top-level binding, so its constraints
  -- wait for the end of the module. The binding quantifies a type variable
  -- that a wildcard of its signature leaves open. As in GHC, defaulting does
  -- not fix it, and its constraints are errors, because the signature does
  -- not give them.
  monoMetas <- if null stuck then pure Set.empty else topLevelMonoMetas
  openMetas <- maybe (pure []) (fmap collectMetaVars . zonkType) openType
  defaulted <- defaultAmbiguousMetas (openMetas <> Set.toList monoMetas) stuck
  remaining <-
    if defaulted
      then concat <$> mapM attemptStuckCt stuck
      else pure stuck
  zonkedRemaining <- mapM (\ct -> (\predicate -> ct {ctPred = predicate}) <$> zonkPred (ctPred ct)) remaining
  let (waiting, unsolved) = partition (waitsForTopLevel monoMetas . ctPred) zonkedRemaining
  deferTopLevelCts waiting
  mapM_ reportUnsolvedDict unsolved
  where
    addOuterGivens implication = do
      outerGivens <- mapM givenConstraint givens
      pure (implication {implGivens = outerGivens <> implGivens implication})
    givenConstraint predicate = do
      evidence <- freshEvVar
      let origin = InstOrigin "class body"
      pure ((mkWantedCt predicate evidence origin Nothing) {ctFlavor = Given})
    -- Solve what it can and collect the rest. Reporting waits until
    -- defaulting has had its turn.
    attemptClassCt ct
      | isDictionaryPred (ctPred ct) = do
          -- The solve above gave evidence to most wanteds. Such a wanted
          -- needs no other attempt.
          evidence <- lookupEvidence (ctEvVar ct)
          case evidence of
            Just _ -> pure []
            Nothing -> do
              result <- solveDictWithGivens givens ct
              case result of
                DictSolved -> pure []
                DictStuck stuck -> pure [stuck]
      | otherwise = pure []
    -- An equality that waits on a type family application gets another
    -- attempt after defaulting.
    attemptStuckCt ct
      | EqPred {} <- ctPred ct = do
          result <- solveEquality ct
          case result of
            EqSolved -> pure []
            EqStuck stuck -> pure [stuck]
            EqError errCt -> do
              case ctPred errCt of
                EqPred left right ->
                  emitError (ctLoc errCt) (UnificationError left right (ctOrigin errCt) (ctEqProvenance errCt))
                predicate ->
                  emitError (ctLoc errCt) (UnsolvedWanted predicate (ctOrigin errCt))
              pure []
      | otherwise = attemptClassCt ct
    isEqualityCt ct =
      case ctPred ct of
        EqPred {} -> True
        _ -> False
    isDictionaryPred predicate =
      case predicate of
        ClassPred {} -> True
        IParamPred {} -> True
        -- A stuck constraint is dictionary-shaped: it reduces to a class
        -- constraint or to the empty constraint tuple, never to evidence
        -- that is erased.
        IrredPred {} -> True
        EqPred {} -> False
        QuantifiedPred {} -> False

bindingType :: Entity -> TcM TcType
bindingType key = do
  mBinder <- lookupTermKey key
  case mBinder of
    Just binder -> pure (binderType binder)
    Nothing -> missingTypeInfo ("binding " <> T.unpack (termKeyName key))

binderType :: TcBinder -> TcType
binderType (TcIdBinder scheme _) = schemeToType scheme
binderType (TcMonoIdBinder ty) = ty

-- | The expected type of every method of a class at an instance head,
-- with fresh variables for the ones that stay quantified, also inside the
-- type. A class from another module numbers its variables in the run of
-- that module, so they could have the uniques of local variables of the
-- instance body.
freshMethodSchemes :: ClassInfo -> [TcType] -> TcM (Map Text TypeScheme)
freshMethodSchemes classInfo headTys =
  Map.fromList <$> mapM (\(name, _) -> (name,) <$> freshMethodScheme name) (ciMethods classInfo)
  where
    freshMethodScheme name = do
      NestedScheme _ inferred specified predicates body <- methodExpectedScheme classInfo headTys name
      (inferred', afterInferred) <- freshBinders Map.empty inferred
      (specified', substitution) <- freshBinders afterInferred specified
      predicates' <- mapM (substitutePredAvoidingCapture substitution) predicates
      body' <- substituteAvoidingCapture substitution body
      pure (Scheme inferred' specified' predicates' body')
    freshBinders substitution =
      foldM
        ( \(done, current) tyVar -> do
            fresh <- copyTyVarVisibility tyVar <$> freshSkolemTvOfKind (tvName tyVar) (applySubst current (tvKind tyVar))
            pure (done <> [fresh], Map.insert (tvUnique tyVar) (TcTyVar fresh) current)
        )
        ([], substitution)

instanceMethodScheme :: Map Text TypeScheme -> Text -> TcM TypeScheme
instanceMethodScheme schemes methodName =
  maybe (missingTypeInfo ("class method " <> T.unpack methodName)) pure (Map.lookup methodName schemes)

instanceKindSubstitution :: ClassInfo -> [TcType] -> TcM (Map Unique TcType)
instanceKindSubstitution info arguments = do
  formalKinds <- mapM (zonkKind . tvKind) (ciTyVars info)
  actualKinds <- mapM (tcTypeKind >=> zonkKind) arguments
  let initial = Map.unions [fromMaybe Map.empty (matchTypes [formal] [actual]) | (formal, actual) <- zip formalKinds actualKinds]
  zipWithM_ unifyKinds (map (applySubst initial) formalKinds) actualKinds
  resolvedKinds <- mapM zonkKind actualKinds
  pure (fromMaybe initial (matchTypes formalKinds resolvedKinds))

methodExpectedScheme :: ClassInfo -> [TcType] -> Text -> TcM TypeScheme
methodExpectedScheme classInfo headTys methodName = do
  (NestedScheme _ inferred specified _ body, subst, methodPredicates) <- methodHeadSubstitution classInfo headTys methodName
  -- A method context can apply a class variable: @c a@ in
  -- @class KnownMinCtxt c where inj :: c a => ...@. At the head
  -- @Num@, it is the class predicate @Num a@.
  predicates' <- mapM (reclassifyIrreduciblePred . applySubstPred subst) methodPredicates
  pure
    ( Scheme
        (methodBindersAtHead subst inferred)
        (methodBindersAtHead subst specified)
        predicates'
        (applySubst subst body)
    )

-- | The type arguments of the selector of a class method at an instance
-- head. A method with a context of its own gives 'Nothing'. Its selector
-- takes the dictionaries of that context after all its type arguments.
methodSelectorTypes :: ClassInfo -> [TcType] -> Text -> TcM (Maybe [TcType])
methodSelectorTypes classInfo headTys methodName = do
  (_, _, methodPredicates) <- methodHeadSubstitution classInfo headTys methodName
  if null methodPredicates
    then Just <$> methodTypesAtHead classInfo headTys methodName
    else pure Nothing

-- | The type arguments of a class method at an instance head, one for each
-- quantifier of the method type. A class variable gets its head type. A
-- method variable stays a variable, as in 'methodExpectedScheme'. The kind
-- variables of the method can come before the class variables.
methodTypesAtHead :: ClassInfo -> [TcType] -> Text -> TcM [TcType]
methodTypesAtHead classInfo headTys methodName = do
  (NestedScheme _ inferred specified _ _, subst, _) <- methodHeadSubstitution classInfo headTys methodName
  pure [Map.findWithDefault (TcTyVar (methodBinderAtHead subst tyVar)) (tvUnique tyVar) subst | tyVar <- inferred <> specified]

-- | The scheme of a class method, the substitution of its class variables
-- and class kind variables at an instance head, and the predicates of the
-- method without the class receiver.
methodHeadSubstitution :: ClassInfo -> [TcType] -> Text -> TcM (TypeScheme, Map Unique TcType, [Pred])
methodHeadSubstitution classInfo headTys methodName =
  case lookup methodName (ciMethods classInfo) of
    Just scheme@(Scheme _ _ predicates _) ->
      case splitClassReceiver predicates headTys of
        Just (receiverSubst, methodPredicates) -> do
          kindSubst <- instanceKindSubstitution classInfo headTys
          pure (scheme, receiverSubst <> kindSubst, methodPredicates)
        Nothing -> missingTypeInfo ("class method receiver for " <> T.unpack methodName)
    Nothing -> missingTypeInfo ("class method " <> T.unpack methodName)

-- | The binders of a method scheme that stay quantified at an instance
-- head. Such a binder can still mention a class kind variable in its kind:
-- @p :: k -> Type@ in
-- @class HasResolution (a :: k) where resolution :: p a -> Integer@.
methodBindersAtHead :: Map Unique TcType -> [TyVarId] -> [TyVarId]
methodBindersAtHead subst tyVars =
  [methodBinderAtHead subst tyVar | tyVar <- tyVars, not (Map.member (tvUnique tyVar) subst)]

methodBinderAtHead :: Map Unique TcType -> TyVarId -> TyVarId
methodBinderAtHead subst tyVar = setTyVarKind (applySubst subst (tvKind tyVar)) tyVar

splitClassReceiver :: [Pred] -> [TcType] -> Maybe (Map Unique TcType, [Pred])
splitClassReceiver [] _ = Nothing
splitClassReceiver (predicate : predicates) headTys =
  case predicate of
    ClassPred _ classArgs -> (,predicates) <$> matchTypes classArgs headTys
    _ -> do
      (subst, rest) <- splitClassReceiver predicates headTys
      pure (subst, predicate : rest)

missingTypeInfo :: String -> TcM a
missingTypeInfo msg =
  abortTc ("internal type annotation error: missing " <> msg)

selectorDictTypeTc :: Text -> TcType -> TcM TcType
selectorDictTypeTc methodName methodTy =
  case snd (peelForAlls methodTy) of
    TcQualTy (pred' : _) _ -> predType pred'
    _ -> missingTypeInfo ("class dictionary type for method selector " <> T.unpack methodName)

peelForAlls :: TcType -> ([TyVarId], TcType)
peelForAlls (TcForAllTy tv body) =
  let (tvs, inner) = peelForAlls body
   in (tv : tvs, inner)
peelForAlls ty = ([], ty)

predDictBinder :: Pred -> TcM TcDictBinderAnnotation
predDictBinder pred' =
  case pred' of
    ClassPred classTyCon args ->
      pure (TcDictBinderAnnotation (tyConName classTyCon) args (TcTyCon classTyCon args) pred')
    EqPred {} -> do
      ty <- predType pred'
      pure (TcDictBinderAnnotation "<constraint>" [] ty pred')
    QuantifiedPred {} -> do
      ty <- predType pred'
      pure (TcDictBinderAnnotation "<quantified>" [] ty pred')
    IrredPred constraint ->
      pure (TcDictBinderAnnotation "<irreducible>" [] constraint pred')
    IParamPred name payload -> do
      ty <- predType pred'
      pure (TcDictBinderAnnotation name [payload] ty pred')

constraintTypeDictBinder :: TcKinds -> TcType -> TcDictBinderAnnotation
constraintTypeDictBinder kinds ty =
  case constraintTypeToPred kinds ty of
    Just predicate@(ClassPred classTyCon args) -> TcDictBinderAnnotation (tyConName classTyCon) args ty predicate
    Just predicate -> TcDictBinderAnnotation "<constraint>" [] ty predicate
    Nothing -> TcDictBinderAnnotation "<constraint>" [] ty (IrredPred ty)

constraintTypePred :: TcType -> TcM Pred
constraintTypePred ty = do
  kinds <- getKinds
  case constraintTypeToPred kinds ty of
    Just predicate -> pure predicate
    Nothing -> missingTypeInfo ("class predicate for constraint " <> show ty)

collectClassMethodNames :: [Decl] -> Map Text [Text]
collectClassMethodNames = Map.fromList . mapMaybe collect
  where
    collect decl =
      case peelDeclSourceSpan decl of
        DeclClass classDecl ->
          Just (unqualifiedNameText (binderHeadName (classDeclHead classDecl)), classDeclMethodNames classDecl)
        _ -> Nothing

classDeclMethodNames :: ClassDecl -> [Text]
classDeclMethodNames classDecl = concatMap classItemMethodNames (classDeclItems classDecl)

classItemMethodNames :: ClassDeclItem -> [Text]
classItemMethodNames item =
  case peelClassDeclItemSourceSpan item of
    ClassItemTypeSig names _ -> map unqualifiedNameText names
    _ -> []

-- | A default method with several equations parses as one item per equation,
-- so the names are deduplicated: the class has one default per method.
classDeclDefaultMethodNames :: ClassDecl -> [Text]
classDeclDefaultMethodNames classDecl = nub (mapMaybe classItemDefaultMethodName (classDeclItems classDecl))

classItemDefaultMethodName :: ClassDeclItem -> Maybe Text
classItemDefaultMethodName item =
  case peelClassDeclItemSourceSpan item of
    ClassItemDefault _ valueDecl -> fst <$> valueDeclBinderName valueDecl
    _ -> Nothing

valueDeclBinderName :: ValueDecl -> Maybe (Text, Text)
valueDeclBinderName valueDecl =
  case valueDecl of
    FunctionBind name _ -> Just (binderBindingName name)
    PatternBind _ pat _ -> patternBinderName pat

defaultMethodName :: Text -> Text
defaultMethodName methodName = "$dm" <> T.concatMap encodeCharacter methodName
  where
    encodeCharacter character
      | isAlphaNum character || character `elem` ("_$#'" :: String) = T.singleton character
      | otherwise = "$" <> T.pack (show (ord character)) <> "$"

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

-- | Order type variables so that a variable comes after every variable its
-- kind mentions: @instance C (TypeRep (a :: k))@ quantifies @k@ before
-- @a@. The order is otherwise stable.
orderTyVarsByKind :: [TyVarId] -> [TyVarId]
orderTyVarsByKind = go []
  where
    go emitted pending =
      case partition (ready emitted pending) pending of
        ([], _) -> reverse emitted <> pending
        (next, rest) -> go (reverse next <> emitted) rest
    ready emitted pending tyVar =
      not (any (\other -> other /= tyVar && other `notElem` emitted && kindMentionsUnique (tvUnique other) (tvKind tyVar)) pending)

-- | Settle the kinds an instance head left open and return the variables
-- the dictionary quantifies over.
--
-- Under PolyKinds a head such as @Eq (Ptr a)@ constrains nothing about
-- @a@'s kind, because @Ptr@ itself is kind-polymorphic. Defaulting the
-- open kind to 'Type' would make the instance unusable at a wanted whose
-- kind 'generalizeSignatureKinds' turned into a skolem, so quantify over
-- the kind instead, the way GHC does. Without PolyKinds the kinds default
-- as before.
resolveInstanceTyVars :: (Text, Text) -> [TyVarId] -> [TcType] -> TcM [TyVarId]
resolveInstanceTyVars origin rawTyVars headTypes = do
  polyKinds <- isPolyKindOrigin origin
  if polyKinds
    then do
      headKinds <- mapM tcTypeKind headTypes
      headVariables <- mapM (freshSkolemTvOfKind "_head") headKinds
      generalizeKindMetas AllKindMetas (rawTyVars <> headVariables)
      -- A kind argument in the head can be open too. In @C (SMethod
      -- 'Cancel)@ with @'Cancel :: forall f. Method f 'K1@, the head is
      -- @SMethod \@f0 \@'K1 ('Cancel \@f0)@, and the instance quantifies
      -- @f0@, as in GHC.
      _ <- generalizeMetasOfKinds [] AllKindMetas . concatMap typeKindArguments =<< mapM zonkType headTypes
      tyVars <- mapM defaultTyVarKinds rawTyVars
      heads <- mapM zonkType headTypes
      pure (orderTyVarsByKind (closeKindVariables (tyVars <> concatMap typeTyVars heads)))
    else orderTyVarsByKind <$> mapM defaultTyVarKinds rawTyVars

makeInstanceTyVarEnv :: InstanceDecl -> [Type] -> TcM ([TyVarId], TvKindEnv)
makeInstanceTyVarEnv instanceDecl headArgTypes = do
  explicitParams <- makeParamEnv (instanceDeclForall instanceDecl)
  let explicitNames = map paramName explicitParams
      freeVars = nub (explicitNames <> concatMap freeTypeVars (instanceDeclContext instanceDecl <> headArgTypes))
      implicitNames = freeVars \\ explicitNames
      explicitEnv = Map.fromList [(paramName param, (paramTyVar param, paramKind param)) | param <- explicitParams]
  rawImplicitTyVars <- mapM freshSkolemTv implicitNames
  implicitKinds <- mapM (const freshKindMeta) implicitNames
  let implicitTyVars = zipWith setTyVarKind implicitKinds rawImplicitTyVars
      implicitEnv = Map.fromList (zip implicitNames (zip implicitTyVars implicitKinds))
  pure (map paramTyVar explicitParams <> implicitTyVars, explicitEnv <> implicitEnv)

checkInstanceHeadTypes :: Name -> TvKindEnv -> [Type] -> TcM [TcType]
checkInstanceHeadTypes className tvEnv headArgTypes = checkClassArguments tvEnv className headArgTypes

-- | Instantiate a type scheme with fresh skolems for type-checking while
-- preserving the scheme predicates as scoped givens for the checked body.
-- Unlike regular instantiation (which uses metas), this produces rigid
-- type variables that cannot be unified during constraint solving.
skolemizeQualified :: TypeScheme -> TcM ([TyVarId], [Pred], TcType)
skolemizeQualified (ForAll tvs preds body) = do
  (skolems, subst) <- foldM extendSubst ([], Map.empty) tvs
  pure (skolems, map (applySubstPred subst) preds, applySubst subst body)
  where
    extendSubst (skolems, subst) tv = do
      rawSkolem <- freshSkolemTv (tvName tv)
      let skolem = setTyVarKind (applySubst subst (tvKind tv)) rawSkolem
      pure (skolems <> [skolem], Map.insert (tvUnique tv) (TcTyVar skolem) subst)

-- | Split a function type into argument types and result type.
splitFunTy :: TcType -> Int -> ([TcType], TcType)
splitFunTy ty 0 = ([], ty)
splitFunTy (TcFunTy a rest) n =
  let (args, res) = splitFunTy rest (n - 1)
   in (a : args, res)
splitFunTy ty _ = ([], ty)

-- | A group of declarations that should be typechecked together.
-- Multiple FunctionBind equations for the same name are merged.
data DeclGroup
  = SingleDecl Decl
  | MergedFunctionBind (Maybe SourceSpan) UnqualifiedName [Decl] [Match]

data DeclGraphKey
  = DeclGraphBinder !Entity
  | DeclGraphSynthetic !Int
  deriving (Eq, Ord, Show)

-- | Group consecutive FunctionBind declarations with the same name.
groupValueDecls :: [Decl] -> [DeclGroup]
groupValueDecls [] = []
groupValueDecls (d : ds) = case extractFunctionBind d of
  Just (sp, name, matches) ->
    let (sameNameDecls, rest) = span (hasSameName name) ds
        groupDecls = d : sameNameDecls
        allMatches = matches ++ concatMap (maybe [] (\(_, _, ms) -> ms) . extractFunctionBind) sameNameDecls
     in MergedFunctionBind sp name groupDecls allMatches : groupValueDecls rest
  Nothing -> SingleDecl d : groupValueDecls ds

-- | Extract function bind info from a declaration.
extractFunctionBind :: Decl -> Maybe (Maybe SourceSpan, UnqualifiedName, [Match])
extractFunctionBind decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name matches) ->
      let sp = peelDeclSpan decl
       in Just (sp, name, matches)
    _ -> Nothing

-- | Check if a declaration is a FunctionBind with the given name.
hasSameName :: UnqualifiedName -> Decl -> Bool
hasSameName name d = case extractFunctionBind d of
  Just (_, n, _) -> unqualifiedNameText n == unqualifiedNameText name
  Nothing -> False

-- | Sort top-level groups so acyclic forward references are checked after
-- their dependencies have been generalized into the global environment.
sortDeclGroups :: Map Entity CheckedSig -> [(Int, DeclGroup)] -> TcM [[(Int, DeclGroup)]]
sortDeclGroups signatures groups = do
  -- A group can bind more than one name, so a dependency edge goes to the
  -- graph key of the group that binds the name, not to the name itself.
  keyed <- mapM groupNodeKeys groups
  -- A value signature supplies its type before body checks.
  -- A pattern synonym still needs its matcher and builder declarations.
  let owners = Map.fromList [(binder, nodeKey) | ((_, group), nodeKey, binders) <- keyed, binder <- binders, not (completeValueSignature group binder)]
  nodes <- mapM (declGraphNode owners) keyed
  pure (map flattenScc (stronglyConnComp nodes))
  where
    groupNodeKeys numberedGroup@(groupId, group) = do
      nodeKey <- groupKey groupId group
      binders <- declGroupBinderKeys group
      pure (numberedGroup, nodeKey, binders)
    flattenScc (AcyclicSCC group) = [group]
    flattenScc (CyclicSCC cyclicGroups) = cyclicGroups
    completeValueSignature group binder = valueGroup group && maybe False (not . checkedSigPartial) (Map.lookup binder signatures)
    valueGroup MergedFunctionBind {} = True
    valueGroup (SingleDecl declaration) = case peelDeclSourceSpan declaration of
      DeclValue {} -> True
      _ -> False

declGraphNode :: Map Entity DeclGraphKey -> ((Int, DeclGroup), DeclGraphKey, [Entity]) -> TcM ((Int, DeclGroup), DeclGraphKey, [DeclGraphKey])
declGraphNode owners (numberedGroup, nodeKey, _) = do
  freeVars <- freeVarsGroup (snd numberedGroup)
  -- A group can use many groups, as the action table of a parser that
  -- Happy makes uses each reduction. Thus, remove the duplicates with a set.
  let deps = nubOrd (mapMaybe (`Map.lookup` owners) (Set.toList freeVars))
  pure (numberedGroup, nodeKey, deps)

groupKey :: Int -> DeclGroup -> TcM DeclGraphKey
groupKey ix group = do
  keys <- declGroupBinderKeys group
  case keys of
    key : _ -> pure (DeclGraphBinder key)
    [] -> pure (DeclGraphSynthetic ix)

declGroupBinderKeys :: DeclGroup -> TcM [Entity]
declGroupBinderKeys group =
  case group of
    MergedFunctionBind _sp binder _decls _matches -> (: []) <$> resolvedUnqualifiedTermKey binder
    SingleDecl decl ->
      case peelDeclSourceSpan decl of
        DeclValue (FunctionBind binder _) -> (: []) <$> resolvedUnqualifiedTermKey binder
        DeclValue (PatternBind _ pat _) -> maybe (pure []) (fmap (: []) . resolvedUnqualifiedTermKey) (patternBinderSyntaxName pat)
        -- The record fields of a pattern synonym are top-level binders of
        -- the same group, so a use of a field selector orders its group
        -- after the pattern synonym.
        DeclPatSyn patSyn -> do
          key <- resolvedUnqualifiedTermKey (patSynDeclName patSyn)
          fieldKeys <- mapM (patSynFieldTermKey key) (patSynRecordFields (patSynDeclArgs patSyn))
          pure (key : fieldKeys)
        _ -> pure []

freeVarsGroup :: DeclGroup -> TcM (Set.Set Entity)
freeVarsGroup group =
  case group of
    MergedFunctionBind _sp binder _decls matches -> do
      vars <- Set.unions <$> mapM freeVarsMatch matches
      binderKey <- resolvedUnqualifiedTermKey binder
      pure (Set.delete binderKey vars)
    SingleDecl decl -> freeVarsDecl decl

renderDeclGroup :: DeclGroup -> [Decl]
renderDeclGroup group =
  case group of
    SingleDecl decl -> [decl]
    MergedFunctionBind _ _ decls _ -> decls

replaceFunctionDeclMatches :: [Match] -> [Decl] -> [Decl]
replaceFunctionDeclMatches matches decls =
  snd (mapAccumL replace matches decls)
  where
    replace remaining decl =
      let count = functionDeclMatchCount decl
          (here, rest) = splitAt count remaining
       in (rest, replaceDeclFunctionMatches here decl)

functionDeclMatchCount :: Decl -> Int
functionDeclMatchCount decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind _ matches) -> length matches
    _ -> 0

replaceDeclFunctionMatches :: [Match] -> Decl -> Decl
replaceDeclFunctionMatches matches decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replaceDeclFunctionMatches matches inner)
    DeclTc ann inner -> DeclTc ann (replaceDeclFunctionMatches matches inner)
    DeclError ann inner -> DeclError ann (replaceDeclFunctionMatches matches inner)
    DeclValue (FunctionBind name _) -> DeclValue (FunctionBind name matches)
    _ -> decl

replacePatternBindRhs :: Rhs Expr -> Decl -> Decl
replacePatternBindRhs rhs decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replacePatternBindRhs rhs inner)
    DeclTc ann inner -> DeclTc ann (replacePatternBindRhs rhs inner)
    DeclError ann inner -> DeclError ann (replacePatternBindRhs rhs inner)
    DeclValue (PatternBind mult pat _) -> DeclValue (PatternBind mult pat rhs)
    _ -> decl

patternBinders :: Pattern -> [Text]
patternBinders = map unqualifiedNameText . patternBinderNames

-- | Type-check a declaration group.
tcDeclGroup :: Map Entity CheckedSig -> (Int, DeclGroup) -> TcM TcDeclGroupResult
tcDeclGroup sigs (groupId, group) =
  case group of
    SingleDecl d -> tcSingleDeclGroup sigs groupId d
    MergedFunctionBind _sp binder decls matches -> tcMergedFunctionGroup sigs groupId binder decls matches

-- | Infer functions without signatures together before generalization.
tcDeclComponent :: Map Entity CheckedSig -> [(Int, DeclGroup)] -> TcM [TcDeclGroupResult]
tcDeclComponent signatures groups = do
  keys <- concat <$> mapM (declGroupBinderKeys . snd) groups
  checkComponent (all (maybe True inferableSignature . (`Map.lookup` signatures)) keys)
  where
    -- As in GHC, a binding with a partial signature is inferred together
    -- with the other members of its group. The signature only gives the
    -- shape of the placeholder. A signature with a context or with scoped
    -- type variables is still checked alone.
    inferableSignature sig =
      checkedSigPartial sig
        && null (checkedSigScopedNames sig)
        && null (schemePreds (checkedSigScheme sig))
    schemePreds (Scheme _ _ preds _) = preds
    checkComponent canInferTogether
      | canInferTogether,
        length groups > 1,
        Just functions <- traverse componentFunction groups = pushTcLevel $ do
          -- Each body can use every member through its monomorphic placeholder.
          placeholders <- forM functions $ \(_, binder, _, _) -> do
            key <- resolvedUnqualifiedTermKey binder
            case Map.lookup key signatures of
              Nothing -> do
                ty <- freshMetaTv
                extendTermKeyEnvPermanent key (TcMonoIdBinder ty)
                pure (key, ty)
              Just sig -> do
                -- The partial signature registered a binder before the
                -- group check. The placeholder replaces it.
                adoptSignatureMetas sig
                (ty, _) <- instantiate (checkedSigScheme sig)
                replaceTermKeyEnvPermanent key (TcMonoIdBinder ty)
                pure (key, ty)
          ((inferred, predicates), failed) <- withErrorTracking $ do
            inferred <- forM (zip functions placeholders) $ \((_, _, matches, _), (_, placeholder)) -> do
              (matches', ty, constraints) <- tcMatches matches
              evidence <- freshEvVar
              let tie = mkWantedCt (EqPred placeholder ty) evidence (LetOrigin Nothing) Nothing
              pure (matches', ty, simpleWanted tie <> constraints)
            let types = [ty | (_, ty, _) <- inferred]
                wanteds = mconcat [cts | (_, _, cts) <- inferred]
                groupType = foldr1 TcFunTy types
            -- Solve all constraints before any member becomes polymorphic.
            predicates <- groupPredicates groupType wanteds [(Map.lookup key signatures, matches) | ((_, _, matches, _), (key, _)) <- zip functions placeholders]
            pure (inferred, predicates)
          if failed
            then pure [TcDeclGroupResult groupId [] Nothing | (groupId, _) <- groups]
            else do
              schemes <- generalizeGroupAndCommit QuantifyGroupVariables [] [(ty, predicates) | (_, ty, _) <- inferred]
              let recursiveSchemes = Map.fromList (zip (map fst placeholders) schemes)
              forM (zip3 functions placeholders (zip inferred schemes)) $ \((groupId, binder, _, replaceMatches), (key, placeholder), ((matches', _, _), scheme)) -> do
                finalizeInferredTermEnvPermanent key placeholder scheme
                declarations <- annotateRecursiveTermOccurrences recursiveSchemes (replaceMatches matches')
                ty <- zonkType (schemeToType scheme)
                pure (TcDeclGroupResult groupId [TcBindingResult key (renderBinderName binder) ty] (Just declarations))
      | otherwise = mapM (\group -> withAmbientSpan (declGroupSourceSpan (snd group)) (pushTcLevel (tcDeclGroup signatures group))) groups
    -- The predicates that each member abstracts over.
    --
    -- As in GHC, a partial signature without the extra-constraints wildcard
    -- does not let its binding abstract over a constraint. The members have
    -- the same predicates, thus one such signature applies to the group. If
    -- the monomorphism restriction applies to one member, it applies to the
    -- group.
    groupPredicates groupType wanteds members
      | [] <- partialSigs = generalizableResidualPreds groupType =<< solveInferredWanteds wanteds
      | otherwise = do
          restriction <- tcMonomorphismRestriction
          let restricted = restriction && any restrictedMember members
          predicates <-
            if restricted
              then restrictedResidualPreds groupType =<< solveWanteds wanteds
              else generalizableResidualPreds groupType =<< solveInferredWanteds wanteds
          case find (not . checkedSigExtraConstraints) partialSigs of
            Just sig -> [] <$ mapM_ (reportPartialSigPred sig) predicates
            Nothing -> pure predicates
      where
        partialSigs = mapMaybe fst members
        restrictedMember (maybeSig, matches) = all (null . matchPats) matches && not (maybe False checkedSigExtraConstraints maybeSig)
    componentFunction (groupId, group) =
      case group of
        MergedFunctionBind _ binder declarations matches ->
          Just (groupId, binder, matches, (`replaceFunctionDeclMatches` declarations))
        SingleDecl declaration ->
          case peelDeclSourceSpan declaration of
            DeclValue (PatternBind _ pattern' rhs)
              | Just binder <- patternBinderSyntaxName pattern' ->
                  Just
                    ( groupId,
                      binder,
                      [zeroArgMatch (patternSpan pattern') rhs],
                      \case
                        [match] -> [replacePatternBindRhs (matchRhs match) declaration]
                        _ -> [declaration]
                    )
            _ -> Nothing

tcSingleDeclGroup :: Map Entity CheckedSig -> Int -> Decl -> TcM TcDeclGroupResult
tcSingleDeclGroup sigs groupId d =
  case peelDeclSourceSpan d of
    DeclValue (PatternBind _ pat rhs) ->
      case patternBinderSyntaxName pat of
        Just binder -> do
          key <- resolvedUnqualifiedTermKey binder
          let displayName = renderBinderName binder
          (maybeMatches, bindings) <-
            case Map.lookup key sigs of
              Just sig ->
                tcTopLevelWithSig key displayName sig [zeroArgMatch (patternSpan pat <|> peelDeclSpan d) rhs]
              Nothing ->
                tcFunctionInfer key displayName [zeroArgMatch (patternSpan pat) rhs]
          let annotatedDecls = fmap (\case [match] -> [replacePatternBindRhs (matchRhs match) d]; _ -> [d]) maybeMatches
          pure (TcDeclGroupResult groupId bindings annotatedDecls)
        Nothing -> tcTopLevelPatternBind sigs groupId d pat rhs
    DeclPatSyn patSyn -> tcPatSynDecl sigs groupId d patSyn
    _ -> do
      bindings <- tcDecl d
      pure (TcDeclGroupResult groupId bindings Nothing)

-- | Type-check a top-level pattern binding that binds several variables,
-- such as @(low, high) = range x@.
--
-- Haskell 2010 rule 1 restricts a /simple/ pattern binding, which binds one
-- variable and is checked elsewhere. This binding may still be generalized
-- over the type variables that no constraint mentions, as GHC does, so
-- @panicPeeked, panicPopped :: void@ over a pair of calls to @error@ is
-- accepted. A residual class constraint is still an error: the restriction
-- leaves a pattern binding without quantified constraints.
--
-- The binders of the group are generalized together, over one shared set of
-- type variables, because they share the type of the right-hand side. The
-- desugarer builds one hidden value for that right-hand side and one
-- selector per binder, so each binder records the type variables its
-- selector abstracts and the type arguments that instantiate the shared
-- value. A type variable that the binder does not mention is instantiated
-- at the type that 'undeterminedTypeOfKind' gives: the unit type at kind
-- @Type@ and @Any@ at each other kind.
tcTopLevelPatternBind :: Map Entity CheckedSig -> Int -> Decl -> Pattern -> Rhs Expr -> TcM TcDeclGroupResult
tcTopLevelPatternBind sigs groupId d pat rhs = do
  let sp = patternSpan pat <|> peelDeclSpan d
      binders = patternBinderNames pat
  -- A binder with a signature is already in the environment. The others
  -- get a placeholder that the checked pattern fills in.
  placeholders <- forM binders $ \binder -> do
    key <- resolvedUnqualifiedTermKey binder
    case Map.lookup key sigs of
      Just sig -> do
        when (checkedSigPartial sig) (adoptSignatureMetas sig)
        ty <- unrestrictedSigType sig
        pure (binder, key, ty, Just sig)
      Nothing -> do
        ty <- freshMetaTv
        extendTermKeyEnvPermanent key (TcMonoIdBinder ty)
        pure (binder, key, ty, Nothing)
  ((rhs', rhsTy, pat'), failed) <-
    withErrorTracking $ do
      (rhs', rhsTy, rhsCts) <- inferRhsWithLocals inferExpr rhs
      (pat', bindings, patternCts) <- checkPatternBinding sp pat rhsTy
      tieCts <- forM bindings $ \(name, ty) ->
        case [placeholderTy | (binder, _, placeholderTy, _) <- placeholders, binder == name] of
          placeholderTy : _ -> do
            ev <- freshEvVar
            pure [mkWantedCt (EqPred placeholderTy ty) ev (LetOrigin sp) sp]
          [] -> pure []
      solveResult <- solveWanteds (rhsCts <> patternCts <> simpleWanteds (concat tieCts))
      -- The monomorphism restriction leaves a pattern binding without
      -- quantified constraints. Its class constraints wait for the end of
      -- the module, where a use can fix their type variables.
      residualPreds <- restrictedResidualPreds rhsTy solveResult
      forM_ residualPreds $ \predicate ->
        emitError sp (UnsolvedWanted predicate (LetOrigin sp))
      pure (rhs', rhsTy, pat')
  if failed
    then pure (TcDeclGroupResult groupId [] Nothing)
    else do
      schemes <- generalizeGroupAndCommit QuantifyOwnVariables [] ((rhsTy, []) : [(ty, []) | (_, _, ty, _) <- placeholders])
      case schemes of
        [] -> abortTc "pattern binding lost its generalized right-hand side"
        -- A pattern binding that binds no name, such as @_ = e@, is only
        -- type-checked, as GHC does. No program can use its value, so the
        -- module does not keep the declaration.
        _
          | null placeholders -> pure (TcDeclGroupResult groupId [] (Just []))
        rhsScheme@(ForAll rhsTyVars _ _) : binderSchemes -> do
          results <- forM (zip placeholders binderSchemes) $ \((binder, key, ty, maybeSig), scheme) -> do
            let name = unqualifiedNameText binder
            case maybeSig of
              Nothing -> finalizeInferredTermEnvPermanent key ty scheme
              -- The wildcards of a signature without type variables only
              -- give the shape of the inferred type.
              Just sig
                | checkedSigPartial sig,
                  null (typeSchemeTyVars (checkedSigScheme sig)) ->
                    replaceTermKeyEnvPermanent key (TcIdBinder scheme Closed)
              Just sig ->
                unless (equivalentTypeSchemes scheme (checkedSigScheme sig)) $
                  emitError (checkedSigSpan sig) $
                    OtherError
                      ( "the signature of "
                          <> T.unpack name
                          <> " does not match the type its pattern binding gives it: "
                          <> renderTcType (schemeToType scheme)
                      )
            typeArgs <- mapM (patternBindTypeArgument scheme) rhsTyVars
            zonkedTy <- zonkType (schemeToType scheme)
            let pending = TcAnnotation (typeSchemeBody scheme) (typeSchemeTyVars scheme) typeArgs [] [] [] 0
            pure ((name, pending), TcBindingResult key (renderBinderName binder) zonkedTy)
          zonkedRhsTy <- zonkType (schemeToType rhsScheme)
          rhsKey <- patternRhsTermKey pat
          let decl' = replacePatternBind (reannotatePatternBinders (map fst results) pat') rhs' d
              patternResult = TcBindingResult rhsKey "<pattern>" zonkedRhsTy
          pure (TcDeclGroupResult groupId (patternResult : map snd results) (Just [decl']))
  where
    -- The temporary monomorphic entries of this group must not stop it from
    -- generalizing over its own meta-variables.
    -- The monomorphism restriction still forbids a quantified constraint, so
    -- a signature with a context cannot describe a pattern binding.
    unrestrictedSigType sig =
      case checkedSigScheme sig of
        ForAll _ (_ : _) body -> do
          emitError (checkedSigSpan sig) (OtherError ("the signature of a pattern binding must not have a context: " <> T.unpack (checkedSigName sig)))
          pure body
        scheme -> fst <$> instantiate scheme

    -- The type argument that instantiates one type variable of the shared
    -- right-hand side for one selector.
    patternBindTypeArgument scheme tyVar
      | tyVar `elem` typeSchemeTyVars scheme = pure (TcTyVar tyVar)
      | otherwise = undeterminedTypeOfKind =<< zonkType (tvKind tyVar)

typeSchemeTyVars :: TypeScheme -> [TyVarId]
typeSchemeTyVars (ForAll tyVars _ _) = tyVars

-- | The binding-result name that carries the type of the right-hand side
-- of a top-level pattern binding with several binders.
patternBindingResultName :: Pattern -> Text
patternBindingResultName pat = "<pattern " <> T.unwords (patternBinders pat) <> ">"

-- | The key of the right-hand side of a pattern binding that binds no
-- single name. The right-hand side is not a binder of its own, so it
-- borrows the module of the binders it feeds.
patternRhsTermKey :: Pattern -> TcM Entity
patternRhsTermKey pat = do
  keys <- mapM resolvedUnqualifiedTermKey (patternBinderNames pat)
  case [(package, moduleName') | GlobalTerm package moduleName' _ <- keys] of
    (package, moduleName') : _ -> pure (GlobalTerm package moduleName' resultName)
    [] -> abortTc ("pattern binding " <> T.unpack resultName <> " binds no top-level name")
  where
    resultName = patternBindingResultName pat

replacePatternBind :: Pattern -> Rhs Expr -> Decl -> Decl
replacePatternBind pat rhs decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replacePatternBind pat rhs inner)
    DeclTc ann inner -> DeclTc ann (replacePatternBind pat rhs inner)
    DeclError ann inner -> DeclError ann (replacePatternBind pat rhs inner)
    DeclValue (PatternBind mult _ _) -> DeclValue (PatternBind mult pat rhs)
    _ -> decl

-- | Type-check a pattern synonym declaration.
--
-- The matcher @$mP scrutinee continue fail = case scrutinee of { pat ->
-- continue x1 .. xn; _ -> fail }@ is a synthesized function. Its type
-- gives the pattern synonym type @x1 -> .. -> xn -> scrutinee@. The
-- builder @$bP@ is the right-hand side pattern as an expression, or the
-- explicit builder equations. It is checked against the pattern synonym
-- type. The checked pattern and the checked builder equations replace the
-- source forms in the declaration.
tcPatSynDecl :: Map Entity CheckedSig -> Int -> Decl -> PatSynDecl -> TcM TcDeclGroupResult
tcPatSynDecl sigs groupId decl patSyn = do
  let binder = patSynDeclName patSyn
      name = unqualifiedNameText binder
      displayName = renderBinderName binder
      nameSpan = patSynBinderSpan binder
      argNames = patSynArgNames (patSynDeclArgs patSyn)
      arity = length argNames
      pat = patSynDeclPat patSyn
      failedResult = TcDeclGroupResult groupId [] Nothing
  key <- resolvedUnqualifiedTermKey binder
  (package, moduleName') <-
    case key of
      EntityGlobal global -> pure (globalNamePackage global, globalNameModule global)
      _ -> abortTc ("pattern synonym " <> T.unpack name <> " is not a top-level binder")
  completeAt <- declaredCompletePatSyn key
  case mapM (`patternVarBinder` pat) argNames of
    Nothing -> do
      emitError nameSpan (OtherError ("pattern synonym " <> T.unpack name <> " has an argument that its pattern does not bind"))
      pure failedResult
    Just argBinders -> do
      let matcherName = "$m" <> name
          builderName = "$b" <> name
          matcherKey = GlobalTerm package moduleName' matcherName
          builderKey = GlobalTerm package moduleName' builderName
          matcherMatch = patSynMatcherMatch pat argBinders
      maybeLayout <-
        case Map.lookup key sigs of
          Just sig -> patSynLayoutFromSig name arity sig
          Nothing -> inferPatSynLayout nameSpan name pat argBinders
      case maybeLayout of
        Nothing -> pure failedResult
        Just layout -> do
          let scheme = patSynLayoutScheme layout
          when (Map.notMember key sigs) $
            registerCheckedSig key (CheckedSig name scheme nameSpan [] False False)
          -- As in GHC, the universal variables of the explicit @forall@ of
          -- the signature scope over the pattern, and all its variables
          -- scope over the builder equations.
          let explicitNames = maybe [] checkedSigScopedNames (Map.lookup key sigs)
              universalNames = filter (`elem` map tvName (patSynLayoutUniversals layout)) explicitNames
          matcherSig <- (\sig -> sig {checkedSigScopedNames = universalNames}) <$> patSynMatcherSig matcherName nameSpan layout
          registerCheckedSig matcherKey matcherSig
          (maybeMatcherMatches, matcherResults) <- tcFunctionWithSig matcherKey matcherName matcherSig [matcherMatch]
          commitCheckedHelper matcherKey matcherResults
          case maybeMatcherMatches of
            Just [matcherMatch'] -> do
              checkedPat <- maybe (abortTc ("pattern synonym " <> T.unpack name <> " lost its checked pattern")) pure (matcherPattern matcherMatch')
              -- A builder with no arguments and an unlifted result, as
              -- the builder of @pattern ZW = MkZW (# #)@, takes a unit:
              -- a top-level binding cannot have an unlifted type. GHC
              -- gives it a @Void#@ argument for the same reason. The
              -- desugarer applies the builder to the unit at each use.
              voidBuilder <- if arity == 0 then patSynSchemeUnlifted scheme else pure False
              builderScheme <-
                if voidBuilder
                  then do
                    kinds <- getKinds
                    unitTyCon <- flip mkWiredTyCon (typeKind kinds) =<< wiredTupleTyCon Boxed 0
                    let Scheme inferred specified predicates body = patSynLayoutBuilderScheme layout
                    pure (Scheme inferred specified predicates (TcFunTy (TcTyCon unitTyCon []) body))
                  else pure (patSynLayoutBuilderScheme layout)
              let builderSig = CheckedSig builderName builderScheme nameSpan explicitNames False False
                  withVoidArgument matches
                    | voidBuilder = [match {matchPats = PWildcard : matchPats match} | match <- matches]
                    | otherwise = matches
              (direction, sourceBuilder) <-
                case patSynDeclDir patSyn of
                  PatSynUnidirectional -> pure (PatSynUnidirectionalInfo, Just Nothing)
                  PatSynExplicitBidirectional matches -> pure (PatSynExplicitBidirectionalInfo, Just (Just (withVoidArgument matches)))
                  PatSynBidirectional ->
                    case patternToExpr pat of
                      Just expr ->
                        pure (PatSynImplicitBidirectionalInfo, Just (Just (withVoidArgument [Match noSourceSpan Nothing MatchHeadPrefix (map PVar argBinders) (UnguardedRhs noSourceSpan [] expr Nothing)])))
                      Nothing -> do
                        emitError nameSpan (OtherError ("the pattern of the bidirectional pattern synonym " <> T.unpack name <> " is not an expression; give explicit builder equations"))
                        pure (PatSynImplicitBidirectionalInfo, Nothing)
              case sourceBuilder of
                Nothing -> pure failedResult
                Just builderMatches -> do
                  (maybeBuilderMatches, builderResults) <-
                    case builderMatches of
                      Nothing -> pure (Nothing, [])
                      Just matches -> do
                        registerCheckedSig builderKey builderSig
                        checked <- tcFunctionWithSig builderKey builderName builderSig matches
                        commitCheckedHelper builderKey (snd checked)
                        pure checked
                  case (builderMatches, maybeBuilderMatches) of
                    (Just _, Nothing) -> pure failedResult
                    _ -> do
                      -- The selectors use the pattern synonym, so it must be
                      -- known before they are checked.
                      addPatSyn
                        PatSynInfo
                          { psiName = name,
                            psiOrigin = (package, moduleName'),
                            psiArity = arity,
                            psiFields = patSynRecordFields (patSynDeclArgs patSyn),
                            psiDirection = direction,
                            psiScheme = scheme,
                            psiReqTheta = patSynLayoutRequired layout,
                            psiProvTheta = patSynLayoutProvided layout,
                            psiCompleteAt = completeAt
                          }
                      (selectorMatches, selectorResults) <-
                        tcPatSynRecordSelectors sigs package moduleName' nameSpan layout (patSynDeclArgs patSyn) (patSynUse key name argBinders) argBinders
                      zonkedTy <- zonkType (schemeToType scheme)
                      -- The source keeps the explicit builder equations for the
                      -- annotated output. The synthesized builder of an
                      -- implicit pattern synonym stays in the annotation.
                      let dir' =
                            case (patSynDeclDir patSyn, maybeBuilderMatches) of
                              (PatSynExplicitBidirectional {}, Just matches) -> PatSynExplicitBidirectional matches
                              (dir, _) -> dir
                          -- The annotated output needs a span on the checked pattern.
                          spannedPat =
                            case patternSpan checkedPat of
                              Nothing -> checkedPat
                              Just patSpan -> PSourceSpan patSpan checkedPat
                          equations = PatSynEquations matcherMatch' maybeBuilderMatches selectorMatches
                          patSyn' = patSyn {patSynDeclPat = spannedPat, patSynDeclDir = dir', patSynDeclEquations = Just equations}
                          decl' = replacePatSynDecl patSyn' decl
                          results = TcBindingResult key displayName zonkedTy : matcherResults <> builderResults <> selectorResults
                      pure (TcDeclGroupResult groupId results (Just [decl']))
            _ -> pure failedResult

-- | Whether the type of a pattern synonym has an unlifted result.
patSynSchemeUnlifted :: TypeScheme -> TcM Bool
patSynSchemeUnlifted (ForAll _ _ body) = do
  kind <- tcTypeKind =<< zonkType body
  pure $ case runtimeRepFromKind kind of
    Right (BoxedRep Lifted) -> False
    Right _ -> True
    Left _ -> False

-- | A pattern synonym bundled with a type in an export list must have that
-- type as its scrutinee type.
checkBundledPatSyns :: Module -> TcM ()
checkBundledPatSyns modu =
  mapM_ (go Nothing) (fromMaybe [] (moduleExports modu))
  where
    go sp spec =
      case spec of
        ExportSourceSpan ann inner -> go (knownSourceSpan ann <|> sp) inner
        ExportWith _ _ typeName members -> mapM_ (checkMember sp (nameText typeName)) members
        ExportWithAll _ _ typeName _ members -> mapM_ (checkMember sp (nameText typeName)) members
        _ -> pure ()
    -- The resolver gives the entity of the member. An imported pattern
    -- synonym can have the same name, thus the name text is not sufficient.
    checkMember sp typeName member = do
      let memberName = nameText (ieBundledMemberName member)
      patSyn <- maybe (pure Nothing) (lookupPatSynTarget . resolutionTarget) (termResolved (ieBundledMemberName member))
      forM_ patSyn $ \info ->
        case patSynResultTyConName info of
          Just resultName
            | resultName /= typeName ->
                emitError sp (OtherError ("pattern synonym " <> T.unpack memberName <> " has the scrutinee type " <> T.unpack resultName <> " and cannot be bundled with " <> T.unpack typeName))
          _ -> pure ()
    patSynResultTyConName info =
      let ForAll _ _ body = psiScheme info
       in case resultType body of
            TcTyCon tyCon _ -> Just (tyConName tyCon)
            TcKindedTyCon tyCon _ -> Just (tyConName tyCon)
            _ -> Nothing
    resultType ty =
      case ty of
        TcFunTy _ result -> resultType result
        _ -> ty

-- | The parts of a pattern synonym type
-- @forall univ. req => forall ex. prov => x1 -> .. -> xn -> scrutinee@.
data PatSynLayout = PatSynLayout
  { patSynLayoutUniversals :: ![TyVarId],
    patSynLayoutExistentials :: ![TyVarId],
    patSynLayoutRequired :: ![Pred],
    patSynLayoutProvided :: ![Pred],
    patSynLayoutArgTypes :: ![TcType],
    patSynLayoutResultType :: !TcType,
    -- | All type variables in the order of the signature. An expression
    -- use instantiates them in this order, thus the builder takes them in
    -- this order too. Without a signature, the universal variables come
    -- first.
    patSynLayoutSignatureOrder :: ![TyVarId]
  }

-- | The constructor-like scheme of a pattern synonym. The predicates are
-- the required predicates and then the provided predicates.
patSynLayoutScheme :: PatSynLayout -> TypeScheme
patSynLayoutScheme layout =
  specifiedScheme
    (patSynLayoutUniversals layout <> patSynLayoutExistentials layout)
    (patSynLayoutRequired layout <> patSynLayoutProvided layout)
    (foldr TcFunTy (patSynLayoutResultType layout) (patSynLayoutArgTypes layout))

-- | The scheme of the builder of a pattern synonym. It is the
-- constructor-like scheme with the type variables in the order of the
-- signature, because an expression use instantiates the signature.
patSynLayoutBuilderScheme :: PatSynLayout -> TypeScheme
patSynLayoutBuilderScheme layout =
  specifiedScheme
    (patSynLayoutSignatureOrder layout)
    (patSynLayoutRequired layout <> patSynLayoutProvided layout)
    (foldr TcFunTy (patSynLayoutResultType layout) (patSynLayoutArgTypes layout))

-- | The layout of a pattern synonym signature. A signature
-- @req => prov => body@ gives a scheme with the required context and a
-- qualified body with the provided context. A variable that the scrutinee
-- type or the required context mentions is universal, as in GHC. The other
-- variables are existential.
patSynLayoutFromSig :: Text -> Int -> CheckedSig -> TcM (Maybe PatSynLayout)
patSynLayoutFromSig name arity sig = do
  let ForAll tyVars required qualifiedBody = checkedSigScheme sig
      (explicitExistentials, innerBody) = collectForAllTypes qualifiedBody
      (provided, body) =
        case innerBody of
          TcQualTy predicates inner -> (predicates, inner)
          _ -> ([], innerBody)
      (argTys, resultType) = splitFunTy body arity
      isUniversal tyVar = typeMentionsTyVar tyVar resultType || any (predicateMentionsTyVar tyVar) required
      (universals, implicitExistentials) = partition isUniversal tyVars
      existentials = implicitExistentials <> explicitExistentials
  if length argTys /= arity
    then do
      emitError (checkedSigSpan sig) (OtherError ("pattern synonym signature for " <> T.unpack name <> " does not have " <> show arity <> " arguments"))
      pure Nothing
    else
      pure
        ( Just
            PatSynLayout
              { patSynLayoutUniversals = universals,
                patSynLayoutExistentials = existentials,
                patSynLayoutRequired = required,
                patSynLayoutProvided = provided,
                patSynLayoutArgTypes = argTys,
                patSynLayoutResultType = resultType,
                patSynLayoutSignatureOrder = tyVars <> explicitExistentials
              }
        )

-- | Infer the layout of a pattern synonym from its pattern. The pattern
-- binds the argument types. The unsolved constraints of the pattern are
-- required. The constraints that constructors in the pattern give are
-- provided, and their skolems are existential.
inferPatSynLayout :: Maybe SourceSpan -> Text -> Pattern -> [UnqualifiedName] -> TcM (Maybe PatSynLayout)
inferPatSynLayout sp name pat argBinders = pushTcLevel $ do
  scrutTy <- freshMetaTv
  ((patCheck, argTys, residual), failed) <-
    withErrorTracking $ do
      -- The existential variables of the pattern are in a scope below the
      -- pattern synonym, as those of a match are.
      patCheck <- pushTcLevel (checkPattern sp pat scrutTy)
      argTys <- mapM (argumentType patCheck) argBinders
      residual <-
        if null (pcGivenCts patCheck) && null (pcSkolems patCheck)
          then do
            solveResult <- solveWanteds (patternWanteds patCheck)
            -- The scrutinee and the argument types carry every meta-variable
            -- that the pattern synonym quantifies over.
            generalizableResidualPreds (foldr TcFunTy scrutTy argTys) solveResult
          else do
            -- A wanted of the pattern that the givens of a constructor do
            -- not solve is also required, as the class constraint of the
            -- view function in @pattern Id <- (match_id -> IsId)@.
            solveResult <- solveWanteds =<< pushTcLevel (solvePatternBranch sp patCheck mempty)
            generalizableResidualPreds (foldr TcFunTy scrutTy argTys) solveResult
      pure (patCheck, argTys, residual)
  if failed
    then pure Nothing
    else do
      generalized <- generalizeAndCommit (foldr TcFunTy scrutTy argTys) residual
      let ForAll universals required body = generalized
      -- Each given of the pattern is provided, as in GHC: a class
      -- constraint, an equality of a GADT constructor, and a constraint
      -- whose head is a type family. An equality of two equal types says
      -- nothing.
      provided <- filter (not . isReflexive) <$> mapM (zonkPred . ctPred) (pcGivenCts patCheck)
      let (argTys', resultType) = splitFunTy body (length argTys)
      pure
        ( Just
            PatSynLayout
              { patSynLayoutUniversals = universals,
                patSynLayoutExistentials = pcSkolems patCheck,
                patSynLayoutRequired = required,
                patSynLayoutProvided = provided,
                patSynLayoutArgTypes = argTys',
                patSynLayoutResultType = resultType,
                patSynLayoutSignatureOrder = universals <> pcSkolems patCheck
              }
        )
  where
    argumentType patCheck binder =
      case [ty | (bound, ty) <- pcBindings patCheck, unqualifiedNameText bound == unqualifiedNameText binder] of
        ty : _ -> pure ty
        [] -> abortTc ("pattern synonym " <> T.unpack name <> " does not bind " <> T.unpack (unqualifiedNameText binder))
    isReflexive predicate =
      case predicate of
        EqPred left right -> sameType left right
        _ -> False

-- | The matcher signature
-- @forall univ rep (r :: TYPE rep). req => scrutinee ->
-- (forall ex. prov => x1 -> .. -> xn -> r) -> (() -> r) -> r@.
--
-- The result is representation-polymorphic, as it is in GHC, so a pattern
-- synonym can match where the result is unlifted or unboxed: a strict
-- pattern binding selects one binder per match through the matcher, so
-- @let !(SBS arr) = ..@ of "Data.ByteString.Short" gives the matcher the
-- result @ByteArray#@.
--
-- A representation-polymorphic result is sound because a matcher never
-- materialises one: every branch tail-calls a continuation, so the values
-- are produced by the continuation and consumed by the caller of the
-- matcher, and the matcher only jumps. GRIN calls that shape
-- 'Aihc.Grin.Syntax.ResultForwarded'.
patSynMatcherSig :: Text -> Maybe SourceSpan -> PatSynLayout -> TcM CheckedSig
patSynMatcherSig matcherName sp layout = do
  kinds <- getKinds
  unitTyCon <- flip mkWiredTyCon (typeKind kinds) =<< wiredTupleTyCon Boxed 0
  representation <- freshSkolemTvOfKind "rep" (runtimeRepKind kinds)
  result <- freshSkolemTvOfKind "r" (mkTYPEKind kinds (TcTyVar representation))
  let resultTy = TcTyVar result
      unitTy = TcTyCon unitTyCon []
      -- Neither continuation can be a value of the result type, because a
      -- binder cannot have a representation-polymorphic type. A
      -- continuation with no arguments takes a unit, as it takes a @Void#@
      -- in GHC.
      continuationArgs =
        case patSynLayoutArgTypes layout of
          [] -> [unitTy]
          argTypes -> argTypes
      continuationBody = foldr TcFunTy resultTy continuationArgs
      qualifiedContinuation =
        case patSynLayoutProvided layout of
          [] -> continuationBody
          provided -> TcQualTy provided continuationBody
      continuation = foldr TcForAllTy qualifiedContinuation (patSynLayoutExistentials layout)
      failure = TcFunTy unitTy resultTy
      matcherTy = TcFunTy (patSynLayoutResultType layout) (TcFunTy continuation (TcFunTy failure resultTy))
  pure (CheckedSig matcherName (specifiedScheme (patSynLayoutUniversals layout <> [representation, result]) (patSynLayoutRequired layout) matcherTy) sp [] False False)

-- | Give a checked matcher or builder the type of its checked body. The
-- signature check closes the body over fresh skolems, and the desugarer
-- reads the exported type.
commitCheckedHelper :: Entity -> [TcBindingResult] -> TcM ()
commitCheckedHelper key results =
  case [tbType result | result <- results, tbKey result == key] of
    ty : _ -> do
      let binder = TcIdBinder (typeToScheme ty) Closed
      replaceTermKeyEnvPermanent key binder
    [] -> pure ()

-- | Register the record head of a record pattern synonym before any body
-- of the component is checked. A record update names only its field
-- labels, so nothing orders the binding group of the pattern synonym that
-- owns them first, and the update still has to find it.
registerDeclaredRecordPatSyn :: Decl -> TcM ()
registerDeclaredRecordPatSyn decl =
  case peelDeclSourceSpan decl of
    DeclPatSyn patSyn
      | fields@(_ : _) <- patSynRecordFields (patSynDeclArgs patSyn) -> do
          key <- resolvedUnqualifiedTermKey (patSynDeclName patSyn)
          case key of
            EntityGlobal global ->
              addDeclaredRecordPatSyn
                key
                RecordHead
                  { rhName = globalNameText global,
                    rhOrigin = (globalNamePackage global, globalNameModule global),
                    rhFields = map Just fields,
                    rhStrictFields = map (const False) fields
                  }
            _ -> pure ()
    _ -> pure ()

-- | Register a @COMPLETE@ pragma that names one pattern synonym alone. A
-- set of more than one name does not make one pattern irrefutable, so
-- only a set of one name is registered.
registerCompletePatSyn :: Decl -> TcM ()
registerCompletePatSyn decl =
  case peelDeclSourceSpan decl of
    DeclComplete [name] typeName
      | Just resolution <- termResolved name ->
          addDeclaredCompletePatSyn (resolutionTarget resolution) (resolutionTarget <$> (typeResolved =<< typeName))
    _ -> pure ()

-- | Register a @COMPLETE@ pragma for the check of incomplete patterns.
registerCompleteSet :: (Text, Text) -> Decl -> TcM ()
registerCompleteSet (package, moduleName') decl =
  case peelDeclSourceSpan decl of
    DeclComplete names typeName
      | Just members <- mapM (fmap resolutionTarget . termResolved) names ->
          addCompleteSet (CompleteSet (PackageId package, moduleName') members (resolvedGlobal =<< typeResolved =<< typeName))
    _ -> pure ()
  where
    resolvedGlobal resolution =
      case resolutionTarget resolution of
        EntityGlobal global -> Just global
        _ -> Nothing

-- | The field labels of a record pattern synonym. Other forms have none.
patSynRecordFields :: PatSynArgs -> [Text]
patSynRecordFields args =
  case args of
    PatSynRecordArgs fields -> fields
    _ -> []

-- | A field selector of a record pattern synonym lives in the module of
-- the synonym.
patSynFieldTermKey :: Entity -> Text -> TcM Entity
patSynFieldTermKey key field =
  case key of
    EntityGlobal global -> pure (GlobalTerm (globalNamePackage global) (globalNameModule global) field)
    _ -> abortTc ("record pattern synonym field " <> T.unpack field <> " is not a top-level binder")

-- | Check the field selectors of a record pattern synonym. The selector
-- of the field @f@ that the argument binder @x@ names is the function
-- @f $scrutinee = case $scrutinee of pat -> x@, where @pat@ uses the
-- pattern synonym. Its signature quantifies
-- the universal variables and keeps the required context, so it has the
-- type @req => scrutinee -> field@. A field whose type mentions an
-- existential variable has no selector.
--
-- A field can also have a type signature of its own, as
-- @bytes :: Integral n => Size -> n@ for @pattern B {bytes} <- ...@. Then
-- the selector has the type of that signature, which the module
-- registered with its other signatures.
tcPatSynRecordSelectors :: Map Entity CheckedSig -> PackageId -> Text -> Maybe SourceSpan -> PatSynLayout -> PatSynArgs -> Pattern -> [UnqualifiedName] -> TcM ([(Text, Match)], [TcBindingResult])
tcPatSynRecordSelectors sigs package moduleName' nameSpan layout args pat argBinders = do
  checked <- sequence (zipWith3 selector (patSynRecordFields args) argBinders (patSynLayoutArgTypes layout))
  pure (concatMap fst checked, concatMap snd checked)
  where
    selector field argBinder argType
      | any (`typeMentionsTyVar` argType) (patSynLayoutExistentials layout) = do
          emitError nameSpan (OtherError ("the field " <> T.unpack field <> " of a record pattern synonym has an existential type, so it has no selector"))
          pure ([], [])
      | otherwise = do
          let key = GlobalTerm package moduleName' field
              -- A field with a polytype, as @appP :: F -> (forall a. a ->
              -- a)@, gets its foralls in front, as a signature does.
              (floatedTyVars, floatedPredicates, selectorBody) = floatResultQuantifiers (TcFunTy (patSynLayoutResultType layout) argType)
              scheme = specifiedScheme (patSynLayoutUniversals layout <> floatedTyVars) (patSynLayoutRequired layout <> floatedPredicates) selectorBody
          sig <- case Map.lookup key sigs of
            Just userSig -> pure userSig
            Nothing -> do
              let sig = CheckedSig field scheme nameSpan [] False False
              registerCheckedSig key sig
              pure sig
          (maybeMatches, results) <- tcFunctionWithSig key field sig [patSynSelectorMatch pat argBinder]
          commitCheckedHelper key results
          case maybeMatches of
            Just [match] -> pure ([(field, match)], results)
            _ -> pure ([], results)

-- | The pattern that uses a pattern synonym with a variable for each
-- argument. A field selector matches its scrutinee with this pattern, as
-- in GHC. Thus, the type of each variable comes from the type of the
-- pattern synonym, and not from the pattern of the declaration. In the
-- pattern of the declaration, a variable that the selector does not
-- return can have an ambiguous type.
patSynUse :: Entity -> Text -> [UnqualifiedName] -> Pattern
patSynUse key name argBinders =
  PCon synonym [] (map PVar argBinders)
  where
    nameType'
      | ":" `T.isPrefixOf` name = NameConSym
      | otherwise = NameConId
    synonym = Name Nothing nameType' name noSourceSpan (Just (ResolutionOk (Resolved Nothing (IdentifierNamed name) ResolutionNamespaceTerm key))) Nothing Nothing

-- | The equation of a record pattern synonym field selector.
patSynSelectorMatch :: Pattern -> UnqualifiedName -> Match
patSynSelectorMatch pat argBinder =
  Match
    { matchSourceSpan = noSourceSpan,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = [PVar scrutinee],
      matchRhs =
        UnguardedRhs
          noSourceSpan
          []
          (ECase Nothing (localVar scrutinee) [CaseAlt noSourceSpan pat (UnguardedRhs noSourceSpan [] (localVar argBinder) Nothing)])
          Nothing
    }
  where
    scrutinee = synthesizedLocal (-1) "$scrutinee"

patSynArgNames :: PatSynArgs -> [Text]
patSynArgNames args =
  case args of
    PatSynPrefixArgs names -> names
    PatSynInfixArgs left right -> [left, right]
    PatSynRecordArgs fields -> fields

-- | The span of a pattern synonym binder. The resolver gives the name its
-- definition span.
patSynBinderSpan :: UnqualifiedName -> Maybe SourceSpan
patSynBinderSpan binder =
  unqualifiedNameSpan binder
    <|> (resolutionSpan =<< binderResolved binder)

-- | The binder in a pattern that has the given name.
patternVarBinder :: Text -> Pattern -> Maybe UnqualifiedName
patternVarBinder target = go
  where
    go pat =
      case pat of
        PVar name
          | unqualifiedNameText name == target -> Just name
          | otherwise -> Nothing
        PAs name inner
          | unqualifiedNameText name == target -> Just name
          | otherwise -> go inner
        PSourceSpan _ inner -> go inner
        PTc _ inner -> go inner
        PParen inner -> go inner
        PStrict inner -> go inner
        PIrrefutable inner -> go inner
        PTypeSig inner _ -> go inner
        PView _ inner -> go inner
        PUnboxedSum _ _ inner -> go inner
        PList _ items -> firstJust items
        PTuple _ items -> firstJust items
        PCon _ _ items -> firstJust items
        PBuiltinCon _ _ items -> firstJust items
        PInfix left _ right -> firstJust [left, right]
        PRecord _ fields _ -> firstJust (map recordFieldValue fields)
        _ -> Nothing
    firstJust = listToMaybe . mapMaybe go

-- | A local binder that the type checker makes. The negative unique does
-- not collide with a resolver local.
synthesizedLocal :: Int -> Text -> UnqualifiedName
synthesizedLocal unique text =
  UnqualifiedName
    NameVarId
    text
    noSourceSpan
    (Just (ResolutionOk (Resolved Nothing (IdentifierNamed text) ResolutionNamespaceTerm (EntityLocal (LocalId unique)))))
    Nothing

localVar :: UnqualifiedName -> Expr
localVar = EVar . qualifyName Nothing

patSynMatcherMatch :: Pattern -> [UnqualifiedName] -> Match
patSynMatcherMatch pat argBinders =
  Match
    { matchSourceSpan = noSourceSpan,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = map PVar [scrutinee, continue, failure],
      matchRhs =
        UnguardedRhs
          noSourceSpan
          []
          ( ECase
              Nothing
              (localVar scrutinee)
              [ CaseAlt noSourceSpan pat (UnguardedRhs noSourceSpan [] success Nothing),
                CaseAlt noSourceSpan PWildcard (UnguardedRhs noSourceSpan [] failed Nothing)
              ]
          )
          Nothing
    }
  where
    scrutinee = synthesizedLocal (-1) "$scrutinee"
    continue = synthesizedLocal (-2) "$continue"
    failure = synthesizedLocal (-3) "$failure"
    -- Both continuations take a unit where they have no argument of their
    -- own, because the result of a matcher is representation-polymorphic
    -- and a binder of that type has no fixed representation.
    success = foldl EApp (localVar continue) (if null argBinders then [unit] else map localVar argBinders)
    failed = EApp (localVar failure) unit
    unit = ETuple Nothing (syntaxName (displayIdentifier (IdentifierTuple Boxed 0))) Boxed []

-- | The checked pattern inside a checked matcher equation.
matcherPattern :: Match -> Maybe Pattern
matcherPattern match =
  case matchRhs match of
    UnguardedRhs _ _ expr _ -> go expr
    GuardedRhss {} -> Nothing
  where
    go expr =
      case expr of
        ESourceSpan _ inner -> go inner
        ETc _ inner -> go inner
        EParen inner -> go inner
        EPragma _ inner -> go inner
        ECase _ _ (alt : _) -> Just (caseAltPattern alt)
        _ -> Nothing

-- | The pattern of an implicitly bidirectional pattern synonym as an
-- expression.
patternToExpr :: Pattern -> Maybe Expr
patternToExpr pat
  | Just expr <- literalPatternToExpr pat = Just expr
  | Just expr <- negatedLiteralPatternToExpr pat = Just expr
patternToExpr pat =
  case pat of
    PSourceSpan ann inner -> ESourceSpan ann <$> patternToExpr inner
    PTc info inner -> patternTcExpr info <$> patternToExpr inner
    PVar name -> Just (localVar name)
    PTuple flavor items -> ETuple Nothing (tupleSyntaxName flavor (length items)) flavor <$> mapM (fmap Just . patternToExpr) items
    -- Under OverloadedLists, the list expression gets @fromListN@. The
    -- @toList@ of the match goes.
    PList match items ->
      EList Nothing (syntaxName (displayIdentifier IdentifierList)) (listMatchFromListN <$> match) <$> mapM patternToExpr items
    PCon name _ items -> foldl EApp (EVar name) <$> mapM patternToExpr items
    PBuiltinCon (BuiltinTuple flavor arity) _ items
      | length items == arity -> ETuple Nothing (tupleSyntaxName flavor arity) flavor <$> mapM (fmap Just . patternToExpr) items
    PInfix left name right -> EApp . EApp (EVar name) <$> patternToExpr left <*> patternToExpr right
    PUnboxedSum alt arity inner -> EUnboxedSum Nothing alt arity <$> patternToExpr inner
    -- A record pattern with a wildcard has no expression: the wildcard
    -- binds the names of the fields.
    PRecord name fields False -> (\fields' -> ERecordCon name fields' False) <$> mapM recordField fields
    PParen inner -> EParen <$> patternToExpr inner
    PStrict inner -> patternToExpr inner
    PTypeSig inner ty -> (`ETypeSig` ty) <$> patternToExpr inner
    _ -> Nothing
  where
    -- A punned field becomes a field with an explicit value, because the
    -- value of the field is the converted pattern.
    recordField field = (\value -> field {recordFieldValue = value, recordFieldPun = False}) <$> patternToExpr (recordFieldValue field)
    tupleSyntaxName flavor arity = syntaxName (displayIdentifier (IdentifierTuple flavor arity))

-- | The name of built-in list or tuple syntax in an expression that the
-- type checker makes. The type checker does not read its resolution, so the
-- name has none.
syntaxName :: Text -> Name
syntaxName text = Name Nothing NameConSym text noSourceSpan Nothing Nothing Nothing

-- | An annotated literal pattern as an expression.
--
-- The resolver gives a literal pattern the names of its match: the type
-- of the unconverted literal, the conversion that an overloaded literal
-- applies, and the @==@ that compares the result to the scrutinee. The
-- literal expression keeps the type and the conversion. The @==@ goes.
-- The annotations of the pattern and of the literal go outside.
literalPatternToExpr :: Pattern -> Maybe Expr
literalPatternToExpr = go []
  where
    go wrappers pattern' =
      case pattern' of
        PSourceSpan ann inner -> go (ESourceSpan ann : wrappers) inner
        PTc info inner -> go (patternTcExpr info : wrappers) inner
        PLit match literal ->
          let (literalWrappers, bare) = peelLiteralAnns literal
           in wrapAll (wrappers <> literalWrappers) <$> literalMatchExpr match bare
        _ -> Nothing

-- | An annotated negated literal pattern as an expression.
--
-- A negated literal pattern has the same names as a literal one, and one
-- more: the @negate@ it applies to the converted literal. An expression
-- applies that @negate@ to the converted literal, as the resolver writes
-- for @-1@. The @==@ goes.
negatedLiteralPatternToExpr :: Pattern -> Maybe Expr
negatedLiteralPatternToExpr = go []
  where
    go wrappers pattern' =
      case pattern' of
        PSourceSpan ann inner -> go (ESourceSpan ann : wrappers) inner
        PTc info inner -> go (patternTcExpr info : wrappers) inner
        PNegLit match literal -> do
          let (literalWrappers, bare) = peelLiteralAnns literal
          converted <- wrapAll (wrappers <> literalWrappers) <$> literalMatchExpr match bare
          -- Only an overloaded literal has a negate. Without one, the name
          -- has no resolution, as a negation without a resolved negate.
          let negation = case match of
                LiteralMatchOverloaded overloaded -> overloadedLiteralNegate overloaded
                _ -> Nothing
          pure (ENegate Nothing (fromMaybe (Name Nothing NameVarId "negate" noSourceSpan Nothing Nothing Nothing) negation) converted)
        _ -> Nothing

-- | The information of a pattern wrapper as an expression wrapper. Only
-- a cast stays. The type checker checks the expression again, and that
-- check gives the expression its types.
patternTcExpr :: PatternTc -> Expr -> Expr
patternTcExpr item =
  case item of
    PatternType _ -> id
    PatternCast cast -> ETc (ExprCast cast)
    PatternInstantiation -> id

-- | Apply wrappers to an expression, the first wrapper innermost.
wrapAll :: [Expr -> Expr] -> Expr -> Expr
wrapAll wrappers expr = foldl (\inner wrap -> wrap inner) expr wrappers

-- | The wrappers of a literal as expression wrappers, outermost last, and
-- the literal itself.
peelLiteralAnns :: Literal -> ([Expr -> Expr], Literal)
peelLiteralAnns literal =
  case literal of
    LitSourceSpan ann inner -> let (wrappers, bare) = peelLiteralAnns inner in (wrappers <> [ESourceSpan ann], bare)
    LitTc _ inner -> peelLiteralAnns inner
    _ -> ([], literal)

-- | A bare literal of a literal pattern as an expression, with the names of
-- its match that the expression uses. The result is 'Nothing' when the
-- match does not have the names that the expression needs.
literalMatchExpr :: LiteralMatch -> Literal -> Maybe Expr
literalMatchExpr match literal =
  case literal of
    LitSourceSpan ann inner -> ESourceSpan ann <$> literalMatchExpr match inner
    LitTc _ inner -> literalMatchExpr match inner
    LitInt value numericType source -> (\syntax -> EInt Nothing syntax value numericType source) <$> numericSyntax
    LitFloat value floatType source -> (\syntax -> EFloat Nothing syntax value floatType source) <$> numericSyntax
    LitChar value source -> Just (EChar Nothing value source)
    LitCharHash value source -> (\typeName -> ECharHash Nothing typeName value source) <$> primitiveType
    LitString value source ->
      case match of
        LiteralMatchOverloaded overloaded -> Just (EString Nothing (Just (overloadedLiteralConversion overloaded)) value source)
        _ -> Just (EString Nothing Nothing value source)
    LitStringHash value source -> (\typeName -> EStringHash Nothing typeName value source) <$> primitiveType
  where
    numericSyntax =
      case match of
        LiteralMatchFixed -> Nothing
        LiteralMatchPrimitive typeName -> Just (LiteralSyntaxPrimitive typeName)
        LiteralMatchOverloaded overloaded ->
          Just (LiteralSyntaxOverloaded (overloadedLiteralType overloaded) (overloadedLiteralConversion overloaded))
    primitiveType =
      case match of
        LiteralMatchPrimitive typeName -> Just typeName
        _ -> Nothing

replacePatSynDecl :: PatSynDecl -> Decl -> Decl
replacePatSynDecl patSyn decl =
  case decl of
    DeclSourceSpan ann inner -> DeclSourceSpan ann (replacePatSynDecl patSyn inner)
    DeclTc ann inner -> DeclTc ann (replacePatSynDecl patSyn inner)
    DeclError ann inner -> DeclError ann (replacePatSynDecl patSyn inner)
    DeclPatSyn {} -> DeclPatSyn patSyn
    _ -> decl

tcMergedFunctionGroup :: Map Entity CheckedSig -> Int -> UnqualifiedName -> [Decl] -> [Match] -> TcM TcDeclGroupResult
tcMergedFunctionGroup sigs groupId binder decls matches = do
  let displayName = renderBinderName binder
  key <- resolvedUnqualifiedTermKey binder
  (maybeMatches, bindings) <- case Map.lookup key sigs of
    Just sig ->
      -- Use the declared type signature for checking.
      tcTopLevelWithSig key displayName sig matches
    Nothing -> do
      -- No signature: infer the type.
      tcFunctionInfer key displayName matches
  let annotatedDecls = fmap (`replaceFunctionDeclMatches` decls) maybeMatches
  pure (TcDeclGroupResult groupId bindings annotatedDecls)

-- | Check a top-level binding against its signature. A partial signature
-- is then closed over what its wildcards left open.
tcTopLevelWithSig :: Entity -> Text -> CheckedSig -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcTopLevelWithSig key displayName sig matches
  | checkedSigExtraConstraints sig = tcFunctionInferWith (Just sig) key displayName matches
  | otherwise = do
      when (checkedSigPartial sig) (adoptSignatureMetas sig)
      (maybeMatches, bindings) <- tcFunctionWithSig key displayName sig matches
      bindings' <-
        if checkedSigPartial sig
          then mapM (generalizePartialSigBinding key) bindings
          else pure bindings
      pure (maybeMatches, bindings')

-- | Give the wildcards of a partial signature, and their kinds, the level
-- of the binding group that checks its binder. See 'adoptMetaLevels'.
adoptSignatureMetas :: CheckedSig -> TcM ()
adoptSignatureMetas sig = do
  ty <- zonkType (schemeToType (checkedSigScheme sig))
  adoptMetaLevels =<< reachableMetaVars (collectMetaVars ty)

-- | Close a binding with a partial signature over the wildcards its body
-- left open, as GHC infers the rest of a partial signature. The binder
-- registered from the signature still mentions the wildcard
-- meta-variables, so it is replaced by the generalized scheme.
generalizePartialSigBinding :: Entity -> TcBindingResult -> TcM TcBindingResult
generalizePartialSigBinding key (TcBindingResult resultKey displayName ty) = do
  let ForAll sigTyVars sigPreds body = typeSchemeFromType ty
  generalized <- generalizeAndCommit body sigPreds
  let ForAll extraTyVars preds body' = generalized
  -- The signature's binders were written; the generalized extras were not.
  let scheme = Scheme extraTyVars sigTyVars preds body'
      binder = TcIdBinder scheme Closed
  replaceTermKeyEnvPermanent key binder
  zonkedTy <- zonkType (schemeToType scheme)
  pure (TcBindingResult resultKey displayName zonkedTy)

-- | Type-check a function with a known type signature.
-- The signature's type variables are opened as rigid skolems so that
-- the body is checked against them. GADT patterns generate implication
-- constraints using the signature's skolems as given equalities.
tcFunctionWithSig :: Entity -> Text -> CheckedSig -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcFunctionWithSig key displayName sig matchesWithTypeArguments = do
  let scheme = checkedSigScheme sig
      Scheme _ specified _ _ = scheme
  -- The type checker opens all the binders of the signature. Thus the
  -- equations do not bind them, and the patterns for types go away. Such a
  -- pattern gives its name to the type variable of the binder in its
  -- equation.
  (matches, matchAliases) <- dropSchemeTypePatterns specified matchesWithTypeArguments
  ((skolems, sigPreds, sigTy, matches'), failed) <-
    withErrorTracking $ do
      -- Open the scheme with skolems (not metas) for checking.
      (skolems, sigPreds, sigTy) <- skolemizeQualified scheme
      (argTys, resTy, arityMatches, arityCts) <- splitMatchType sigTy matches
      -- Check each equation against the signature types. The explicit
      -- forall variables scope over the equations.
      let scoped = scopedSigTyVars (checkedSigScopedNames sig) skolems
          -- The type variable of a visible binder, by the name of the
          -- binder.
          binderTyVar name =
            Map.lookup name scoped <|> ((\tyVar -> (tyVar, tvKind tyVar)) <$> find ((== name) . tvName) skolems)
          withAliases aliases
            | null aliases = id
            | otherwise = withImpliedScopedTyVars (Map.fromList [(alias, tyVar) | (alias, name) <- aliases, Just tyVar <- [binderTyVar name]])
      results <-
        withGivenPredicates sigPreds $
          withScopedTyVars scoped $
            zipWithM
              (\aliases -> withAliases aliases . tcMatchEquation (Just (TypeSignatureOrigin (checkedSigName sig) (checkedSigSpan sig))) argTys resTy)
              matchAliases
              arityMatches
      let allWanteds = simpleWanteds arityCts <> foldMap snd results
      restriction <- tcMonomorphismRestriction
      if checkedSigPartial sig && restriction && null sigPreds && all (null . matchPats) matches
        then solveRestrictedPartialSig sig sigTy allWanteds
        else solveBodyConstraintsWithOpenType (sigTy <$ guard (checkedSigPartial sig)) sigPreds allWanteds
      pure (skolems, sigPreds, sigTy, map fst results)
  if failed
    then pure (Nothing, [])
    else do
      -- Close the binding over the same skolems that occur in its checked body.
      let qualifiedTy
            | null sigPreds = sigTy
            | otherwise = TcQualTy sigPreds sigTy
          checkedTy = foldr TcForAllTy qualifiedTy skolems
      zonkedTy <- zonkType checkedTy
      pure (Just matches', [TcBindingResult key displayName zonkedTy])

-- | Solve the constraints of a restricted binding with a partial signature.
--
-- As in GHC, a partial signature without a context does not stop the
-- monomorphism restriction. In @limit :: _@ and @limit = 3@, a later use of
-- @limit@ can fix the type variable that the wildcard leaves open. Thus the
-- constraints wait for the end of the module, as for a binding without a
-- signature.
solveRestrictedPartialSig :: CheckedSig -> TcType -> WantedConstraints -> TcM ()
solveRestrictedPartialSig sig sigTy wanteds = do
  solved <- solveWanteds wanteds
  mapM_ (reportPartialSigPred sig) =<< restrictedResidualPreds sigTy solved

-- | Report a constraint that a binding needs and its partial signature does
-- not give. As in GHC, only the extra-constraints wildcard lets the binding
-- abstract over such a constraint.
reportPartialSigPred :: CheckedSig -> Pred -> TcM ()
reportPartialSigPred sig predicate =
  emitError (checkedSigSpan sig) (UnsolvedWanted predicate (SigOrigin (checkedSigSpan sig)))

-- | 'dropTypePatterns' for each equation of a binding whose scheme has the
-- given specified binders.
dropSchemeTypePatterns :: [TyVarId] -> [Match] -> TcM ([Match], [[(Text, Text)]])
dropSchemeTypePatterns specified =
  mapAndUnzipM (dropTypePatterns [(slot, tvName binder) | binder <- specified, Just slot <- [tvRequiredSlot binder]] (map tvName specified))

-- | Bring the names of the patterns for types of one equation into scope.
-- Each name is the type variable of its binder (see 'dropTypePatterns').
withTypePatternAliases :: [TyVarId] -> [(Text, Text)] -> TcM a -> TcM a
withTypePatternAliases binders aliases
  | null aliases = id
  | otherwise =
      withImpliedScopedTyVars
        (Map.fromList [(alias, (tyVar, tvKind tyVar)) | (alias, name) <- aliases, Just tyVar <- [find ((== name) . tvName) binders]])

-- | Remove the patterns for types of an equation. These are the patterns at
-- the positions of the visible binders of the signature, and the type
-- abstractions. The arguments are the visible binders and the names of all
-- the specified binders of the signature.
--
-- The second result has the name of each such pattern, with the name of its
-- binder. As in GHC, the name is the type argument in the types of the
-- equation: in @f :: forall a -> a -> a@ and @f t x = (x :: t)@, the name
-- @t@ is the type variable @a@. In @g :: forall a. a -> a@ and
-- @g \@t x = (x :: t)@, it is also @a@. A type abstraction binds the first
-- binder after the binder of the previous pattern for a type.
dropTypePatterns :: [(Int, Text)] -> [Text] -> Match -> TcM (Match, [(Text, Text)])
dropTypePatterns required specified match
  | null required && not (any (isJust . abstractionOf) (matchPats match)) = pure (match, [])
  | otherwise = do
      (patterns, aliases) <- go 0 specified (matchPats match)
      pure (match {matchPats = patterns, matchHeadForm = MatchHeadPrefix}, aliases)
  where
    go :: Int -> [Text] -> [Pattern] -> TcM ([Pattern], [(Text, Text)])
    go _ _ [] = pure ([], [])
    go position binders (pattern' : rest)
      | Just abstraction <- abstractionOf pattern' =
          case binders of
            _ | isJust (tyVarBinderKind abstraction) -> failAt pattern' "unsupported: a type abstraction of an equation has a kind signature" >> go position (drop 1 binders) rest
            [] -> failAt pattern' "the equation has more type abstractions than the signature has type variables" >> go position [] rest
            binder : later -> withAlias (tyVarBinderName abstraction) binder <$> go position later rest
      | Just binder <- lookup position required = do
          name <-
            case binderPattern pattern' of
              Just name -> pure name
              Nothing -> "_" <$ failAt pattern' "unsupported: a required type argument can only have a wildcard pattern or a variable pattern"
          withAlias name binder <$> go (position + 1) (drop 1 (dropWhile (/= binder) binders)) rest
      | otherwise = withPattern pattern' <$> go (position + 1) binders rest
    withPattern pattern' (patterns, aliases) = (pattern' : patterns, aliases)
    withAlias name binder (patterns, aliases) = (patterns, [(name, binder) | name /= "_"] <> aliases)
    -- The pattern goes away, thus the error is at the equation.
    failAt pattern' message = emitError (knownSourceSpan (matchSourceSpan match) <|> patternSpan pattern') (OtherError message)
    abstractionOf pattern' =
      case pattern' of
        PSourceSpan _ inner -> abstractionOf inner
        PTypeBinder binder -> Just binder
        _ -> Nothing
    -- The name of a variable pattern or a wildcard.
    binderPattern pattern' =
      case pattern' of
        PSourceSpan _ inner -> binderPattern inner
        PParen inner -> binderPattern inner
        PWildcard -> Just "_"
        PVar name -> Just (unqualifiedNameText name)
        _ -> Nothing

-- | Type-check a function without a type signature (infer).
tcFunctionInfer :: Entity -> Text -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcFunctionInfer = tcFunctionInferWith Nothing

-- | Infer a function. A signature with the extra-constraints wildcard, as
-- in @value :: _ => a@, gives the shape of the type, as in GHC. The
-- shape is the signature with a fresh meta-variable for each of its type
-- variables, and its predicates are wanted. The binding then abstracts
-- over the constraints that its body needs. The monomorphism restriction
-- does not apply to it, as in GHC.
tcFunctionInferWith :: Maybe CheckedSig -> Entity -> Text -> [Match] -> TcM (Maybe [Match], [TcBindingResult])
tcFunctionInferWith shape key displayName matches = do
  restriction <- tcMonomorphismRestriction
  -- Haskell 2010 rule 1: a binding without arguments and without a
  -- signature does not abstract over its constraints.
  let restricted = restriction && isNothing shape && all (null . matchPats) matches
  mapM_ adoptSignatureMetas shape
  (placeholderTy, shapePreds) <- maybe ((,[]) <$> freshMetaTv) (instantiate . checkedSigScheme) shape
  ((matches', ty, residualPreds), failed) <-
    withErrorTracking $ do
      -- The signature registered a binder before the group check. The
      -- placeholder replaces it.
      (if isJust shape then replaceTermKeyEnvPermanent else extendTermKeyEnvPermanent) key (TcMonoIdBinder placeholderTy)
      (matches', ty, cts') <- tcMatches matches
      -- A recursive use sees the placeholder. The placeholder and the
      -- inferred type must be one type, else the use has a free result type.
      evidence <- freshEvVar
      let tie = mkWantedCt (EqPred placeholderTy ty) evidence (LetOrigin Nothing) Nothing
      shapeCts <- forM shapePreds $ \predicate -> do
        shapeEvidence <- freshEvVar
        pure (mkWantedCt predicate shapeEvidence (LetOrigin Nothing) Nothing)
      solveResult <- (if restricted then solveWanteds else solveInferredWanteds) (simpleWanteds (tie : shapeCts) <> cts')
      residualPreds <- (if restricted then restrictedResidualContexts True else generalizableResidualContexts) ty solveResult
      pure (matches', ty, residualPreds)
  if failed
    then pure (Nothing, [])
    else do
      -- A predicate of a nested context is deeper in the type of the
      -- binding by the number of the parameters of the binding (see
      -- 'schemePredDepths').
      let arity = maybe 0 (length . matchPats) (listToMaybe matches)
          depths = [if depth > 0 then arity + depth else 0 | (_, depth) <- residualPreds]
      scheme <- withPredDepths depths <$> generalizeAndCommit ty (map fst residualPreds)
      let schemeTy = schemeToType scheme
      zonkedTy <- zonkType schemeTy
      finalizeInferredTermEnvPermanent key placeholderTy scheme
      matches'' <- annotateRecursiveTermOccurrences (Map.singleton key scheme) matches'
      pure (Just matches'', [TcBindingResult key displayName zonkedTy])

generalizableResidualPreds :: TcType -> SolveResult -> TcM [Pred]
generalizableResidualPreds inferredType solveResult = map fst <$> generalizableResidualContexts inferredType solveResult

-- | 'generalizableResidualPreds' with the nested depth of each predicate
-- (see 'ctNestedDepth').
generalizableResidualContexts :: TcType -> SolveResult -> TcM [(Pred, Int)]
generalizableResidualContexts inferredType solveResult = do
  (openCts, trappedCts) <- openResidualCts inferredType solveResult
  -- A trapped constraint is not a part of the context. It waits for the end
  -- of the module if it mentions a type variable of a restricted top-level
  -- binding, because a later use can fix that variable. Nothing can solve
  -- each other trapped constraint.
  outerMetas <- filterM isOuterMeta (nubOrd (concatMap (predMetaVars . ctPred) trappedCts))
  let (waitingCts, lostCts) = partition (any (`elem` outerMetas) . predMetaVars . ctPred) trappedCts
  deferTopLevelCts waitingCts
  forM_ (nubBy sameCtPred lostCts) reportUnsolvedDict
  -- A constraint on the type variables of a restricted top-level binding
  -- waits for the end of the module, as in GHC. A later use can still fix
  -- these type variables.
  -- A binding without an open constraint does not need the metas. A walk
  -- of all deferred constraints for each binding takes quadratic time.
  monoMetas <- if null openCts then pure Set.empty else topLevelMonoMetas
  let (deferredCts, polymorphicCts) = partition (waitsForTopLevel monoMetas . ctPred) openCts
  deferTopLevelCts deferredCts
  -- Every occurrence still needs evidence, even when equal predicates share
  -- one constraint in the generalized type. The proof of an equality is
  -- the coercion that the caller gives for it.
  forM_ polymorphicCts bindGivenEvidence
  pure (nestedContexts polymorphicCts)

-- | The different predicates of some wanteds, each with its nested depth.
-- A predicate that also has a wanted without a nested depth gets the
-- depth zero.
nestedContexts :: [Ct] -> [(Pred, Int)]
nestedContexts cts
  | all ((== 0) . ctNestedDepth) cts = [(ctPred ct, 0) | ct <- distinct]
  | otherwise = [(ctPred ct, minimum [ctNestedDepth other | other <- cts, sameCtPred ct other]) | ct <- distinct]
  where
    distinct = nubBy sameCtPred cts

-- | The residual constraints of a binding that the monomorphism restriction
-- applies to.
--
-- The binding does not abstract over a class constraint. Thus, the
-- constrained type variables stay meta-variables, and their constraints
-- wait for the end of the module. A later use, such as @diffDays d0 d1 <=
-- maxlag@ for @maxlag = 7@, can fix them. The binding still abstracts over
-- an implicit parameter, as before.
--
-- These type variables belong to the module, so they get the level of the
-- top of the module. Thus, neither this binding nor a later binding that
-- uses it can quantify them. In @shape b = if b then square else circle@
-- with @square = "square"@ under OverloadedStrings, the result type of
-- @shape@ is the type variable of @square@.
restrictedResidualPreds :: TcType -> SolveResult -> TcM [Pred]
restrictedResidualPreds inferredType solveResult = map fst <$> restrictedResidualContexts False inferredType solveResult

-- | 'restrictedResidualPreds' with the nested depth of each predicate.
--
-- With the flag, the binding also abstracts over a wanted of a nested
-- context that the binding does not reach (see 'ctNestedDepth'). In GHC,
-- the quantifier of that context stays in the type of the binding, and
-- the restriction does not apply to it. With @via :: T -> forall a. C a
-- => a -> Int@, the binding @eq = via@ has the type @T -> forall a. C a
-- => a -> Int@. Here, its scheme is @forall a. C a => T -> a -> Int@.
--
-- A type variable that an other constraint of the binding constrains
-- stays monomorphic. Thus a nested wanted that mentions such a variable
-- waits with the other constraints.
restrictedResidualContexts :: Bool -> TcType -> SolveResult -> TcM [(Pred, Int)]
restrictedResidualContexts nested inferredType solveResult = do
  (openCts, trappedCts) <- openResidualCts inferredType solveResult
  let (implicitCts, classCts) = partition (isImplicitParam . ctPred) openCts
  (reachedCts, constraintCts) <-
    if nested && any ((> 0) . ctNestedDepth) classCts
      then do
        let (nestedCts, plainCts) = partition ((> 0) . ctNestedDepth) classCts
        constrained <- concat <$> mapM headNormalForm (plainCts <> trappedCts)
        outer <- filterM isOuterMeta (nubOrd (concatMap (predMetaVars . ctPred) nestedCts))
        let (free, held) = settleNested (Set.fromList (outer <> concatMap predMetaVars constrained)) nestedCts
        pure (free, plainCts <> held)
      else pure ([], classCts)
  let parameterCts = implicitCts <> reachedCts
      deferredCts = constraintCts <> trappedCts
  deferTopLevelCts deferredCts
  forM_ parameterCts bindGivenEvidence
  -- The type variables that the constraints constrain after their
  -- reduction through the instances, as in GHC. In @skipSome (char '*')@,
  -- @MonadPlus (ParsecT e s m)@ only constrains @s@, so @m@ generalizes.
  reduced <- concat <$> mapM headNormalForm deferredCts
  promoteTypes (TcLevel 0) (map TcMetaTv (nubOrd (concatMap predMetaVars reduced)))
  pure (nestedContexts parameterCts)
  where
    -- The nested wanteds that mention no constrained type variable, and
    -- the others. A nested wanted that stays constrains its type
    -- variables too.
    settleNested constrained candidates =
      let isFree ct =
            let metas = predMetaVars (ctPred ct)
             in not (null metas) && not (any (`Set.member` constrained) metas)
          (free, held) = partition isFree candidates
       in if null held
            then (free, [])
            else
              let (free', held') = settleNested (Set.union constrained (Set.fromList (concatMap (predMetaVars . ctPred) held))) free
               in (free', held <> held')
    isImplicitParam predicate =
      case predicate of
        IParamPred {} -> True
        _ -> False

bindGivenEvidence :: Ct -> TcM ()
bindGivenEvidence ct =
  bindEvidence (ctEvVar ct) $ case ctPred ct of
    predicate@EqPred {} -> EvCoercion (GivenCo predicate)
    predicate -> EvGiven predicate

sameCtPred :: Ct -> Ct -> Bool
sameCtPred left right = equalPred (ctPred left) (ctPred right)

-- | The type variables of the restricted top-level bindings of the module
-- that are still open.
topLevelMonoMetas :: TcM (Set.Set Unique)
topLevelMonoMetas = do
  deferred <- getTopLevelDeferredCts
  predicates <- mapM (zonkPred . ctPred) deferred
  pure (Set.fromList (concatMap predMetaVars predicates))

-- | Whether a constraint only mentions open type variables of restricted
-- top-level bindings. Such a constraint waits for the end of the module.
waitsForTopLevel :: Set.Set Unique -> Pred -> Bool
waitsForTopLevel monoMetas predicate =
  case predicateTypes of
    -- A quantified constraint and an implicit parameter never wait.
    Nothing -> False
    Just types -> not (null metas) && all (`Set.member` monoMetas) metas && null (concatMap typeTyVars types)
  where
    metas = predMetaVars predicate
    predicateTypes =
      case predicate of
        ClassPred _ arguments -> Just arguments
        EqPred left right -> Just [left, right]
        IParamPred {} -> Nothing
        IrredPred constraint -> Just [constraint]
        QuantifiedPred {} -> Nothing

-- | Solve the constraints of the restricted top-level bindings after all
-- bindings of the module are checked. The uses of the bindings fixed
-- their type variables where they could. Defaulting then fixes each
-- ambiguous type variable that is still open, as in GHC.
solveTopLevelDeferredCts :: TcM ()
solveTopLevelDeferredCts = do
  deferred <- takeTopLevelDeferredCts
  unless (null deferred) $ do
    solved <- solveWithImpls deferred []
    let stuck = srResidual solved <> inertDicts (srInerts solved)
    defaulted <- defaultAmbiguousMetas [] stuck
    remaining <-
      if defaulted
        then do
          again <- solveWithImpls stuck []
          pure (srResidual again <> inertDicts (srInerts again))
        else pure stuck
    forM_ (nubBy sameCtPred remaining) reportUnsolvedDict

-- | Write the solved meta-variables into the type of a top-level binder.
zonkGlobalTermBinder :: Entity -> TcM ()
zonkGlobalTermBinder key = do
  binder <- lookupTermKey key
  case binder of
    Just (TcIdBinder scheme@(Scheme inferred specified predicates body) closedness) -> do
      predicates' <- mapM zonkPred predicates
      body' <- zonkType body
      replaceTermKeyEnvPermanent key (TcIdBinder (keepPredDepths scheme (Scheme inferred specified predicates' body')) closedness)
    _ -> pure ()

-- | The residual constraints of a binding that a caller can still supply.
-- Defaulting fixes each ambiguous type variable first. A constraint that
-- becomes concrete and has no instance is reported here.
--
-- The second result is the trapped constraints. A caller cannot supply
-- them (see 'partitionTrappedCts').
openResidualCts :: TcType -> SolveResult -> TcM ([Ct], [Ct])
openResidualCts inferredType solveResult = do
  initialCts <- mapM zonkCtPred (srResidual solveResult <> inertDicts (srInerts solveResult))
  -- A meta-variable that the binding type or the environment mentions still
  -- becomes a quantified type variable, so defaulting must leave it alone.
  -- Anything else is ambiguous and the Haskell 2010 rule may make it
  -- concrete.
  keep <- generalizedMetaVars inferredType initialCts
  defaulted <- defaultAmbiguousMetas keep initialCts
  -- A stuck equality that the context cannot hold can have a part that it
  -- can hold, as for a local binding group (see 'splitStuckEquality'). In
  -- @gram (Box x) = [str "[", x]@ with @str :: PI m -> m (PI m)@ and
  -- @newtype Box f = Box (f String)@, the residual @t0 (PI t0) ~ t0
  -- [Char]@ splits to @PI t0 ~ [Char]@, and the binding abstracts over it.
  -- The grammars of the tests of @grammatical-parsers@ have this form.
  -- The parts replace the equality only when the binding abstracts over
  -- each of them. Otherwise the equality stays whole, and its error names
  -- the original types.
  isFamily <- isTypeFamilyTyCon
  splitCts <- concat <$> mapM (splitUnquantifiable isFamily keep) initialCts
  allResidualCts <- mapM zonkCtPred splitCts
  -- GHC never infers a HasCallStack constraint. An unsolved call-stack
  -- parameter gets the empty call stack. An unsolved exception-context
  -- parameter gets the empty exception context.
  let (callStackCts, residualCts) = partition (isDefaultedImplicitParam . ctPred) allResidualCts
  mapM_ reportUnsolvedDict callStackCts
  -- An equality that waited for a given of its branch can be false. No
  -- caller can prove it, so the binding must not abstract over it.
  falseCts <- filterM isFalseEquality residualCts
  mapM_ reportEqError (nubBy sameCtPred falseCts)
  let falseEvidence = map ctEvVar falseCts
      possibleCts = filter ((`notElem` falseEvidence) . ctEvVar) residualCts
      (openCts, defaultedCts) = partition (predicateCanGeneralize isFamily . ctPred) possibleCts
  -- Defaulting makes an ambiguous meta-variable concrete. A constraint that
  -- became concrete this way has an instance in most cases, so give the
  -- dictionary solver a second attempt before the error report. Every
  -- occurrence needs its own evidence, so the attempt covers each
  -- constraint, also when two constraints have the same predicate.
  concreteCts <- attemptAgain defaulted defaultedCts
  -- A fully concrete residual cannot be discharged by a caller-supplied
  -- dictionary, so reject it at the originating expression.
  forM_ (nubBy sameCtPred concreteCts) reportUnsolvedDict
  (trappedCts, suppliedCts) <- partitionTrappedCts openCts
  stuckTrappedCts <- attemptAgain defaulted trappedCts
  pure (suppliedCts, stuckTrappedCts)
  where
    zonkCtPred ct = do
      pred' <- zonkPred (ctPred ct)
      pure (ct {ctPred = pred'})

    isFalseEquality ct =
      case ctPred ct of
        EqPred {} | not (null (ctBranchGivens ct)) -> do
          before <- saveTcSnapshot
          result <- solveEquality ct
          restoreTcSnapshot before
          pure $ case result of
            EqError _ -> True
            _ -> False
        _ -> pure False

    splitUnquantifiable isFamily keep ct = do
      predicate <- zonkPred (ctPred ct)
      case predicate of
        EqPred left right | not (quantifiableEquality isFamily left right) -> do
          parts <- mapM zonkCtPred =<< splitStuckEquality ct
          let abstracted part = case ctPred part of
                partPredicate@(EqPred partLeft partRight) ->
                  quantifiableEquality isFamily partLeft partRight && all (`elem` keep) (predMetaVars partPredicate)
                _ -> False
          pure (if all abstracted parts then parts else [ct])
        _ -> pure [ct]

    attemptAgain defaulted cts
      | defaulted = concat <$> mapM attemptDefaultedCt cts
      | otherwise = pure cts

    -- Solve one constraint that defaulting made concrete, and keep it only
    -- when the solver still cannot discharge it.
    attemptDefaultedCt ct =
      case ctPred ct of
        ClassPred {} -> do
          result <- solveDict ct
          case result of
            DictSolved -> pure []
            DictStuck stuck -> pure [stuck]
        _ -> pure [ct]

-- | The meta-variables of residual constraints that defaulting must leave
-- alone: those of the binding type, which generalization quantifies, and
-- those of an enclosing scope (see 'TcLevel').
generalizedMetaVars :: TcType -> [Ct] -> TcM [Unique]
generalizedMetaVars inferredType cts = do
  zonked <- zonkType inferredType
  outer <- filterM isOuterMeta (nubOrd (concatMap (predMetaVars . ctPred) cts))
  pure (collectMetaVars zonked <> outer)

predicateCanGeneralize :: (TyCon -> Bool) -> Pred -> Bool
predicateCanGeneralize isFamily predicate =
  case predicate of
    -- A caller always supplies an implicit parameter, even at a concrete type.
    IParamPred {} -> True
    -- An equality that waits on a type family application with a
    -- meta-variable becomes a part of the context, as in GHC. Each caller
    -- supplies a proof for its own type. Each other residual equality is
    -- an error.
    EqPred left right -> quantifiableEquality isFamily left right
    _ -> not (null (predMetaVars predicate))

zonkPred :: Pred -> TcM Pred
zonkPred pred' =
  case pred' of
    ClassPredApp className classKindArguments args -> ClassPredApp className <$> mapM zonkType classKindArguments <*> mapM zonkType args
    EqPred left right -> EqPred <$> zonkType left <*> zonkType right
    IParamPred name payload -> IParamPred name <$> zonkType payload
    IrredPred constraint -> IrredPred <$> zonkType constraint
    QuantifiedPred variables antecedents consequent ->
      QuantifiedPred <$> mapM defaultTyVarKinds variables <*> mapM zonkPred antecedents <*> zonkPred consequent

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

resolvedTypeKey :: UnqualifiedName -> Maybe GlobalName
resolvedTypeKey name = do
  Resolved {resolutionNamespace = namespace, resolutionTarget = EntityGlobal global} <- binderResolved name
  pure global {globalNameNamespace = namespace}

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

predeclareTypeLevelDataConstructors :: Decl -> TcM ()
predeclareTypeLevelDataConstructors declaration =
  case declaration of
    DeclSourceSpan _ inner -> predeclareTypeLevelDataConstructors inner
    DeclTc _ inner -> predeclareTypeLevelDataConstructors inner
    DeclError _ inner -> predeclareTypeLevelDataConstructors inner
    DeclTypeData dataDeclaration -> predeclareTypeLevelDataConstructors (DeclData dataDeclaration)
    DeclData dataDeclaration -> do
      let parentBinder = binderHeadName (dataDeclHead dataDeclaration)
          parentName = unqualifiedNameText parentBinder
          parentArity = dataDeclArity dataDeclaration
      parent <- mkDeclaredTyCon parentBinder parentName parentArity
      mapM_ (predeclareConstructor parent) (dataDeclConstructors dataDeclaration)
    DeclNewtype newtypeDeclaration -> do
      let parentBinder = binderHeadName (newtypeDeclHead newtypeDeclaration)
          parentName = unqualifiedNameText parentBinder
          parentArity = newtypeDeclArity newtypeDeclaration
      parent <- mkDeclaredTyCon parentBinder parentName parentArity
      maybe (pure ()) (predeclareConstructor parent) (newtypeDeclConstructor newtypeDeclaration)
    _ -> pure ()
  where
    predeclareConstructor parent constructor = do
      let fields = dataConSourceFields constructor
          arity = length fields
      names <- dataConNames constructor
      mapM_ (predeclareName parent arity) names
    predeclareName parent arity name = do
      let dataConTyCon =
            mkTyConWithNamespace
              ResolutionNamespaceTerm
              (tyConPackageId parent)
              (tyConModuleName parent)
              name
              arity
      kindScheme <- Scheme [] [] [] <$> freshKindMeta
      storeTyConInfo
        TyConInfo
          { tciName = name,
            tciArity = arity,
            tciTyCon = dataConTyCon,
            tciKindScheme = kindScheme,
            tciFlavor = DataTyCon,
            tciTypeSynonym = Nothing,
            tciInjectivity = Nothing
          }

isForeignImport :: ForeignDecl -> Bool
isForeignImport foreignDecl =
  foreignDirection foreignDecl == ForeignImport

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

-- | The associated type families that a class declares.
classDeclTypeFamilies :: ClassDecl -> [TypeFamilyDecl]
classDeclTypeFamilies classDecl = mapMaybe familyItem (classDeclItems classDecl)
  where
    familyItem item =
      case peelClassDeclItemSourceSpan item of
        ClassItemTypeFamilyDecl familyDecl -> Just familyDecl
        _ -> Nothing

-- | The associated type family defaults that a class declares.
classDeclTypeFamilyDefaults :: ClassDecl -> [TypeFamilyInst]
classDeclTypeFamilyDefaults classDecl = mapMaybe defaultItem (classDeclItems classDecl)
  where
    defaultItem item =
      case peelClassDeclItemSourceSpan item of
        ClassItemDefaultTypeInst familyInst -> Just familyInst
        _ -> Nothing

-- | The associated type family equations that an instance declares.
instanceDeclTypeFamilyInsts :: InstanceDecl -> [TypeFamilyInst]
instanceDeclTypeFamilyInsts instanceDecl = mapMaybe familyItem (instanceDeclItems instanceDecl)
  where
    familyItem item =
      case item of
        InstanceItemSourceSpan _ inner -> familyItem inner
        InstanceItemError _ inner -> familyItem inner
        InstanceItemTypeFamilyInst familyInst -> Just familyInst
        _ -> Nothing

typeFamilyInstName :: TypeFamilyInst -> Maybe Text
typeFamilyInstName familyInst = unqualifiedNameText <$> typeFamilyHeadName (typeFamilyInstLhs familyInst)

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

-- | The axiom name of an instantiated associated type default. Each
-- instance gives its own equation, thus the name comes from the
-- dictionary name of the instance. The dictionary name is unique in its
-- module, and the header and body passes agree on it.
--
-- The head types alone do not give a unique name. Two instances can have
-- head types with the same constructor name from different modules, as
-- @Ixed (Data.Vector.Vector a)@ and @Ixed (Data.Vector.Storable.Vector a)@.
-- Two instances can also differ only in a class parameter that the family
-- does not take, as @RecElem Rec r r' rs rs' 'Z@ and @RecElem Rec ... ('S
-- i)@ for @RecElemFCtx record f@. Their equations are the same up to the
-- open kinds of each instance, and GHC accepts these compatible equations.
associatedDefaultAxiomName :: AssociatedTypeInfo -> Text -> Text
associatedDefaultAxiomName info dictName =
  "$ax$" <> tyConName (atiTyCon info) <> "$" <> fromMaybe dictName (T.stripPrefix "$f" dictName)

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
        TcFunTy argument result -> appliedTyCons argument <> appliedTyCons result
        TcForAllTy _ body -> appliedTyCons body
        TcQualTy _ body -> appliedTyCons body
        TcAppTy function argument -> appliedTyCons function <> appliedTyCons argument
        _ -> []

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

predType :: Pred -> TcM TcType
predType (ClassPred classTyCon args) = pure (TcTyCon classTyCon args)
predType (EqPred left right) = do
  kinds <- getKinds
  equalityTyCon <- wiredTyCon tcWiringEqualityTyCon (KFun (typeKind kinds) (KFun (typeKind kinds) (constraintKind kinds)))
  pure (TcTyCon equalityTyCon [left, right])
predType (IParamPred name payload) = implicitParamType name payload
predType (IrredPred constraint) = pure constraint
predType (QuantifiedPred variables antecedents consequent) = do
  consequentType <- predType consequent
  let qualifiedType
        | null antecedents = consequentType
        | otherwise = TcQualTy antecedents consequentType
  pure (foldr TcForAllTy qualifiedType variables)

instanceDictName :: TcKinds -> Text -> [TcType] -> Text
instanceDictName kinds className tys = "$f" <> className <> T.concat (map (typeSuffix kinds) tys)

-- The arrow has a name here as any other head does: an instance of
-- @(->)@ or of @(-> ) r@ names its dictionary after the constructor the
-- wiring gives, not after the form the type checker matches on.
typeSuffix :: TcKinds -> TcType -> Text
typeSuffix kinds ty =
  case ty of
    TcTyVar tv -> tvName tv
    TcArrowTy -> tyConName (kindsArrowTyCon kinds)
    TcAppTy TcArrowTy argument -> tyConName (kindsArrowTyCon kinds) <> typeSuffix kinds argument
    TcFunTy argument result ->
      tyConName (kindsArrowTyCon kinds) <> typeSuffix kinds argument <> typeSuffix kinds result
    TcTyCon tc [] -> tyConName tc
    TcKindedTyCon tc _ -> tyConName tc
    -- A list instance is named after the declaration, @$fShowList@, not
    -- after the syntax the type constructor is spelled with.
    TcTyCon tc [_]
      | tyConKey tc == tyConKey (kindsListTyCon kinds) -> tyConName (kindsListDeclaration kinds)
    TcTyCon tc args -> tyConName tc <> T.concat (map (typeSuffix kinds) args)
    TcAppTy function argument
      | (TcKindedTyCon {}, _) <- collectTypeApplications ty ->
          typeSuffix kinds function <> typeSuffix kinds argument
    _ -> "T"

allocateInstanceDictName :: (Text, Text) -> Text -> [TcType] -> TcM Text
allocateInstanceDictName origin className headTys = do
  kinds <- getKinds
  -- A boot instance keeps its name for the real instance with the same
  -- head. Another instance must not take the name before the real one:
  -- @instance C String@ before @instance C a => C [a]@ has the same short
  -- name. An importer of the boot file uses the name of the boot instance.
  bootInstances <- getBootInstances
  let bootNames = [iiDictName info | info <- bootInstances, iiDictOrigin info == origin]
      isTaken name = if name `elem` bootNames then pure True else isModuleInstanceName origin name
      shortName = instanceDictName kinds className headTys
      modules = nub (mapMaybe typeConstructorModule headTys)
      qualifiedName = shortName <> T.concat (map ("$" <>) modules)
  shortTaken <- isTaken shortName
  qualifiedTaken <- if shortTaken then isTaken qualifiedName else pure False
  if not shortTaken
    then pure shortName
    else
      if not qualifiedTaken
        then pure qualifiedName
        else do
          instances <- getModuleInstances origin
          let taken = Set.fromList (map iiDictName instances <> bootNames)
          pure (shortName <> "$" <> T.pack (show (Set.size taken)))

-- | The name of the registered instance with the class and the head. If
-- more than one instance has the head, the place of the declaration
-- selects one of them.
lookupInstanceDictName :: (Text, Text) -> Maybe SourceSpan -> TyCon -> [TcType] -> TcM Text
lookupInstanceDictName origin place classTyCon headTys = do
  instances <- getModuleInstancesForHead origin classTyCon headTys
  let matches info =
        instanceIsForClass classTyCon info
          -- Both directions preserve type structure and permit fresh type variables.
          && isJust (matchTypes (iiHead info) headTys)
          && isJust (matchTypes headTys (iiHead info))
  matched <- filterM sameKinds (filter matches instances)
  atPlace <- case matched of
    _ : _ : _ | isJust place -> filterM (fmap (== place) . getInstanceSpan origin . iiDictName) matched
    _ -> pure []
  case listToMaybe (atPlace <> matched) of
    Just info -> pure (iiDictName info)
    Nothing ->
      bootInstanceDictName origin classTyCon headTys
        >>= maybe (allocateInstanceDictName origin (tyConName classTyCon) headTys) pure
  where
    sameKinds info = do
      forward <- matchedVariableKinds (iiHead info) headTys
      backward <- matchedVariableKinds headTys (iiHead info)
      pure (forward && backward)
    matchedVariableKinds patterns targets = case matchTypes patterns targets of
      Nothing -> pure False
      Just substitution -> do
        let variables = concatMap typeTyVars patterns
            pairs = [(variable, target) | variable <- variables, Just target <- [Map.lookup (tvUnique variable) substitution]]
        patternKinds <- mapM (zonkKind . tvKind . fst) pairs
        targetKinds <- mapM ((tcTypeKind >=> zonkKind) . snd) pairs
        pure (isJust (matchTypes patternKinds targetKinds))

-- | The dictionary name of the boot instance with the same class and the
-- same head, up to the names of the type variables. GHC also gives the
-- real instance the name of the boot instance.
bootInstanceDictName :: (Text, Text) -> TyCon -> [TcType] -> TcM (Maybe Text)
bootInstanceDictName origin classTyCon headTys = do
  bootInstances <- getBootInstances
  instances <- getModuleInstances origin
  let taken = Set.fromList (map iiDictName instances)
      matches info =
        iiDictOrigin info == origin
          && instanceIsForClass classTyCon info
          && isJust (matchTypes bootHead realHead)
          && isJust (matchTypes realHead bootHead)
          && iiDictName info `Set.notMember` taken
        where
          bootHead = map eraseKindArguments (iiHead info)
      realHead = map eraseKindArguments headTys
  pure (iiDictName <$> find matches bootInstances)

typeConstructorModule :: TcType -> Maybe Text
typeConstructorModule ty =
  case ty of
    TcTyCon tyCon _ -> Just (tyConModuleName tyCon)
    TcKindedTyCon tyCon _ -> Just (tyConModuleName tyCon)
    _ -> Nothing

-- | Register a data family header. As for an associated type family, the
-- parameters named in the map are class parameters: they take the class
-- parameter kinds and stay open until the class registration settles them.
registerDataFamilyDeclHeaderWith :: Map Text TcType -> Maybe TypeScheme -> DataFamilyDecl -> TcM ()
registerDataFamilyDeclHeaderWith sharedKinds maybeKindScheme familyDecl = do
  let familyBinder = binderHeadName (dataFamilyDeclHead familyDecl)
      familyName = unqualifiedNameText familyBinder
      params = binderHeadParams (dataFamilyDeclHead familyDecl)
      arity = length params
  (kindParams, paramInfos) <- familyParamInfos maybeKindScheme params (dataFamilyDeclKind familyDecl)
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

-- | Use the first constructor for an inhabited instance. An empty instance
-- uses its source head because it has no constructor to identify it.
dataFamilyInstanceTag :: (Text, Text) -> DataFamilyInst -> [Text] -> Text
dataFamilyInstanceTag origin familyInst constructorNames =
  case constructorNames of
    firstConstructor : _ -> firstConstructor
    [] -> "$empty$" <> sourceTypeKey origin (dataFamilyInstHead familyInst)

-- | The data family that one instance head names.
dataFamilyInstHeadTyCon :: DataFamilyInst -> TcM TyCon
dataFamilyInstHeadTyCon familyInst = go (dataFamilyInstHead familyInst)
  where
    go ty =
      case peelTypeHead ty of
        TCon name _ -> resolvedHeadTyCon name
        TInfix _ name _ _ -> resolvedHeadTyCon name
        TApp function _ -> go function
        TTypeApp function _ -> go function
        head' -> abortTc ("data-family instance head does not name a data family: " <> show head')
    resolvedHeadTyCon name = do
      info <- lookupResolvedTyCon name
      maybe (missingTypeInfo ("data family " <> T.unpack (nameText name))) (pure . tciTyCon) info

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

typeFamilyHeadName :: Type -> Maybe UnqualifiedName
typeFamilyHeadName ty =
  case peelTypeHead ty of
    TCon name _ -> Just (unqualifiedFromResolvedName name)
    TInfix _ name _ _ -> Just (unqualifiedFromResolvedName name)
    TApp function _ -> typeFamilyHeadName function
    TTypeApp function _ -> typeFamilyHeadName function
    _ -> Nothing

unqualifiedFromResolvedName :: Name -> UnqualifiedName
unqualifiedFromResolvedName name =
  UnqualifiedName
    { unqualifiedNameType = nameType name,
      unqualifiedNameText = nameText name,
      unqualifiedNameSourceSpan = nameSourceSpan name,
      unqualifiedNameResolution = nameResolution name,
      unqualifiedNameTc = fromTcAnnotation . toTcAnnotation <$> nameTc name
    }

-- | The axiom name of one type family instance, within the module that holds
-- it. The first argument is that module's package and name.
sourceTypeFamilyAxiomName :: (Text, Text) -> Type -> Text
sourceTypeFamilyAxiomName home ty = "$ax$" <> sourceTypeKey home ty

-- | The axiom names that an open family instance can have, in the order
-- that a lookup tries them. A second instance with the same left side
-- adds the dictionary name of its class instance, or the key of its right
-- side if it is not in a class instance (see 'registerTypeFamilyEquationWith').
sourceTypeFamilyAxiomNames :: (Text, Text) -> Maybe Text -> Type -> Type -> [Text]
sourceTypeFamilyAxiomNames home maybeDictName lhs rhs =
  [name <> "$" <> fromMaybe (sourceTypeKey home rhs) maybeDictName, name]
  where
    name = sourceTypeFamilyAxiomName home lhs

sourceTypeKey :: (Text, Text) -> Type -> Text
sourceTypeKey home ty =
  case ty of
    TParen inner -> sourceTypeKey home inner
    TSourceSpan _ inner -> sourceTypeKey home inner
    TCon name _ -> typeConKey home name
    TVar name -> unqualifiedNameText name
    TApp function argument -> sourceTypeKey home function <> "$" <> sourceTypeKey home argument
    TTypeApp function argument -> sourceTypeKey home function <> "$" <> sourceTypeKey home argument
    TInfix left name _ right -> sourceTypeKey home left <> "$" <> typeConKey home name <> "$" <> sourceTypeKey home right
    -- The types with their own syntax have no name to contribute, so each
    -- shape names itself. A module that instantiates one associated family
    -- at @()@ and again at @[a]@ would otherwise put both equations on the
    -- same axiom key, and the second would be reported as a duplicate.
    --
    -- Each shape key has brackets. A declared constructor cannot have such
    -- a name, so a shape key is not the key of a constructor. For example,
    -- @(a, b)@ and @Tuple2 a b@ of a local @data Tuple2 a b@ get different
    -- keys.
    TFun _ argument result -> "(->)$" <> sourceTypeKey home argument <> "$" <> sourceTypeKey home result
    TList _ _ arguments -> arguments `keyedUnder` "[]"
    TTuple _ flavor _ arguments -> arguments `keyedUnder` tupleKey flavor (length arguments)
    TUnboxedSum arguments -> arguments `keyedUnder` ("(#" <> T.replicate (length arguments - 1) "|" <> "#)")
    TStar {} -> "(*)"
    TTypeLit literal ->
      case literal of
        TypeLitInteger value _ -> "Nat" <> T.pack (show value)
        TypeLitSymbol value _ -> "Symbol" <> T.concat ["$" <> T.pack (show (ord character)) | character <- T.unpack value]
        TypeLitChar value _ -> "Char" <> T.pack (show (ord value))
    TKindSig inner kind -> sourceTypeKey home inner <> "$Kind$" <> sourceTypeKey home kind
    _ -> "T"
  where
    arguments `keyedUnder` tag = T.concat (tag : [T.cons '$' (sourceTypeKey home argument) | argument <- arguments])
    commas arity = T.replicate (arity - 1) ","
    tupleKey flavor arity =
      case flavor of
        Boxed -> "(" <> commas arity <> ")"
        Unboxed -> "(#" <> commas arity <> "#)"

-- | The axiom-key fragment of one type constructor. A constructor the home
-- module declares itself contributes its bare name, and an imported one
-- contributes where it is defined: one module can hold instances of a single
-- associated type family for two constructors that share a name -- the lazy
-- and the strict @WriterT@, say -- and the bare names would put both
-- instances on one axiom key.
typeConKey :: (Text, Text) -> Name -> Text
typeConKey home name =
  case binderResolved (unqualifiedFromResolvedName name) of
    Just Resolved {resolutionTarget = EntityGlobal global}
      | (packageIdText (globalNamePackage global), globalNameModule global) /= home ->
          packageIdText (globalNamePackage global) <> ":" <> globalNameModule global <> "." <> globalNameText global
    _ -> nameText name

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
          then familyParamInfos maybeKindScheme params (typeFamilyResultKindType familyDecl)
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
  forM_ (typeFamilyApplicationHead lhs) $ \familyTyCon -> do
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
  forM_ (typeFamilyApplicationHead lhs) $ \familyTyCon -> do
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
  inferredKindMetas <- maybe (pure []) tyConKindMetas (typeFamilyApplicationHead rawLhs)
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
  familyKindMetas <- maybe (pure []) tyConKindMetas (typeFamilyApplicationHead rawLhs)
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
  case typeFamilyApplicationHead lhs of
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

-- | Whether the head of a family application has explicit kind arguments.
hasExplicitKindArguments :: TcType -> Bool
hasExplicitKindArguments ty =
  case ty of
    TcKindedTyCon {} -> True
    TcAppTy function _ -> hasExplicitKindArguments function
    _ -> False

-- | The metas of a type, kind arguments included.
tcTypeMetas :: TcType -> [Unique]
tcTypeMetas ty =
  case ty of
    TcMetaTv unique -> [unique]
    TcTyVar {} -> []
    TcArrowTy -> []
    TcTyLit {} -> []
    -- A wildcard is a visible argument. The kind arguments of an
    -- application whose visible arguments do not give them are not
    -- wildcards: the kind generalization of the equation names them.
    TcKindedTyCon _ kindArguments -> concatMap tcTypeMetas kindArguments
    TcTyConApp _ _ arguments -> concatMap tcTypeMetas arguments
    TcFunTy argument result -> tcTypeMetas argument <> tcTypeMetas result
    TcForAllTy _ body -> tcTypeMetas body
    TcQualTy _ body -> tcTypeMetas body
    TcAppTy function argument -> tcTypeMetas function <> tcTypeMetas argument

-- | The metas that the kind of a type constructor still has.
tyConKindMetas :: TyCon -> TcM [Unique]
tyConKindMetas tyCon = do
  maybeInfo <- lookupTyConByIdentity tyCon
  case maybeInfo of
    Just info -> tcTypeMetas <$> zonkKind (typeSchemeBody (tciKindScheme info))
    Nothing -> pure []

typeFamilyApplicationHead :: TcType -> Maybe TyCon
typeFamilyApplicationHead ty =
  case ty of
    TcTyCon tyCon _ -> Just tyCon
    TcKindedTyCon tyCon _ -> Just tyCon
    TcAppTy function _ -> typeFamilyApplicationHead function
    _ -> Nothing

-- | The marks of a standalone kind signature (see 'visibleDependentPred'
-- and 'nestedKindPred').
visibleDependentMarks :: TypeScheme -> [Pred]
visibleDependentMarks (ForAll _ predicates _) = filter isKindSchemePred predicates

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

-- | The parameters of a family header. Without a standalone kind
-- signature, a kind variable that the header mentions is one variable of
-- the family kind: @type family Indexed (t :: k) (i :: Nat) :: k@ has the
-- kind @forall k. k -> Nat -> k@, and each use instantiates @k@ again.
familyParamInfos :: Maybe TypeScheme -> [TyVarBinder] -> Maybe Type -> TcM ([ParamInfo], [ParamInfo])
familyParamInfos maybeKindScheme params maybeResultKind =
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

implicitBinderKindParams :: [TyVarBinder] -> TcM [ParamInfo]
implicitBinderKindParams binders = implicitKindParams binders []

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
  dataHeadParamInfos maybeKindScheme (binderHeadParams (dataDeclHead declaration)) (dataDeclKind declaration)

-- | The parameters of a data or newtype head. Without a standalone kind
-- signature, a kind variable that only a binder annotation mentions, as
-- @rep@ in @newtype Codensity (m :: k -> TYPE rep) a@, is a kind parameter
-- of the type constructor. A kind variable of the result kind is also a
-- kind parameter. Thus, the two occurrences of @x@ in
-- @data All :: (x -> Type) -> [x] -> Type@ are one variable.
dataHeadParamInfos :: Maybe TypeScheme -> [TyVarBinder] -> Maybe Type -> TcM ([ParamInfo], [ParamInfo])
dataHeadParamInfos maybeKindScheme binders maybeResultKind =
  case maybeKindScheme of
    Just {} -> typeDeclParamInfos maybeKindScheme binders
    Nothing -> do
      kindParams <- implicitKindParams binders (maybe [] freeTypeVars maybeResultKind)
      params <- makeParamEnvWith (paramKindEnv kindParams) binders
      pure (kindParams, params)

-- | The visible arity of a data type: its head parameters and then the
-- visible arguments of its result kind. @data Constant1 :: Type -> Function
-- b a -> Type@ has the arity 2, as GHC gives it. Thus, @Constant1 x@ is a
-- partial application, and it keeps the kind arguments of its use: no
-- visible argument gives the kind @a@.
dataDeclArity :: DataDecl -> Int
dataDeclArity declaration =
  length (visibleHeadParams (binderHeadParams (dataDeclHead declaration))) + resultKindArity (dataDeclKind declaration)

-- | The visible arity of a newtype. See 'dataDeclArity'.
newtypeDeclArity :: NewtypeDecl -> Int
newtypeDeclArity declaration =
  length (visibleHeadParams (binderHeadParams (newtypeDeclHead declaration))) + resultKindArity (newtypeDeclKind declaration)

-- | The number of visible arguments of a declared result kind.
resultKindArity :: Maybe Type -> Int
resultKindArity = maybe 0 go
  where
    go kind =
      case kind of
        TFun _ _ result -> 1 + go result
        TForall (ForallTelescope ForallVisible binders) inner -> length binders + go inner
        TForall _ inner -> go inner
        TParen inner -> go inner
        TSourceSpan _ inner -> go inner
        _ -> 0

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

-- | Register the constructors of a data declaration. The flag tells
-- whether a @type data@ declaration declares them.
registerDataConstructors :: Bool -> (Text, Text) -> DataDecl -> TcM [TcBindingResult]
registerDataConstructors typeData origin dataDecl = do
  let tyBinder = binderHeadName (dataDeclHead dataDecl)
      tyName = unqualifiedNameText tyBinder
  maybeInfo <- lookupDeclaredTyCon tyBinder
  case maybeInfo of
    Nothing -> missingTypeInfo ("data type " <> T.unpack tyName)
    Just info -> do
      -- The kind of the type constructor has all parameter kinds of an open
      -- head. The variables that the head names are not in its scheme.
      let ForAll schemeVariables _ _ = tciKindScheme info
          inScope kind = all (`elem` (map tvName schemeVariables <> map tyVarBinderName (binderHeadParams (dataDeclHead dataDecl)))) (freeTypeVars kind)
          withoutOpenKind binder
            | maybe True inScope (tyVarBinderKind binder) = binder
            | otherwise = binder {tyVarBinderKind = Nothing}
          headBinders
            | hasOpenKindVariables dataDecl = map withoutOpenKind (binderHeadParams (dataDeclHead dataDecl))
            | otherwise = binderHeadParams (dataDeclHead dataDecl)
      (allKindParams, paramInfos) <- typeDeclParamInfos (Just (tciKindScheme info)) headBinders
      -- A visible dependent binder of the kind is a parameter of the
      -- constructors, not a kind parameter.
      let dependentBinders = map (tvUnique . snd) (visibleDependentBinders (tciKindScheme info))
          kindParams = filter (\param -> tvUnique (paramTyVar param) `notElem` dependentBinders) allKindParams
      let writtenTyVars = map paramTyVar paramInfos
      -- Do not instantiate the kind parameters of the scheme. They are in
      -- scope in the constructors, so an implicit parameter of kind @[x]@
      -- shares the @x@ of the declared kind.
      declaredResultKind <- case tciKindScheme info of
        -- The result kind can be a synonym of a kind arrow, as @Effect@ in
        -- @data Empty :: Effect@. Its arrows give parameters too.
        ForAll [] _ _ -> tcTypeKind (TcTyCon (tciTyCon info) (map TcTyVar writtenTyVars)) >>= expandResultKindArrows
        -- The result kind can name a visible dependent binder. The written
        -- parameter at its position stands for it.
        scheme@(ForAll _ _ body) ->
          let dependent =
                Map.fromList
                  [ (tvUnique binder, TcTyVar tyVar)
                  | (position, binder) <- visibleDependentBinders scheme,
                    tyVar <- take 1 (drop position writtenTyVars)
                  ]
           in applySubst dependent . snd . splitKindArrows (length writtenTyVars) <$> (zonkKind body >>= expandResultKindArrows)
      (implicitTyVars, resultKind) <- implicitDataParameters (implicitDependentBinders (tciKindScheme info) (length writtenTyVars)) declaredResultKind
      -- The constructors get the parameters that only the kind gives, so a
      -- GADT result such as @T Bool@ refines the index of @data T :: Type -> Type@.
      let implicitParamInfos = [ParamInfo (tvName tyVar) tyVar (tvKind tyVar) | tyVar <- implicitTyVars]
          tyVars = writtenTyVars <> implicitTyVars
      bindings <- mapM (registerDataCon False (tciTyCon info) kindParams (paramInfos <> implicitParamInfos)) (dataDeclConstructors dataDecl)
      constructors <- concat <$> mapM (checkedDataConInfos False (tciTyCon info)) (dataDeclConstructors dataDecl)
      mapM_ registerTypeLevelDataCon constructors
      selectorBindings <- registerRecordSelectors origin (dataDeclConstructors dataDecl) constructors
      addDataType
        DataTypeInfo
          { dtiName = tyName,
            dtiTyCon = tciTyCon info,
            dtiTyVars = tyVars,
            dtiResultKind = resultKind,
            dtiFlavor = DataTyCon,
            dtiConstructors = constructors,
            dtiAnnotatedRoles = [],
            dtiCType = cTypePragma (dataDeclCTypePragma dataDecl),
            dtiTypeData = typeData
          }
      pure (bindings <> selectorBindings)

-- | An inline GADT kind can give parameters that the data head omits.
-- The list gives, in order, the visible dependent binder at each of these
-- parameters, if any. That binder is the parameter itself, as for a written
-- parameter (see 'typeDeclParamInfos'). In @data D :: forall (n :: Name) ->
-- Proxy n -> Type@, the first parameter is @n@, and the kind of the second
-- parameter names it.
implicitDataParameters :: [Maybe TyVarId] -> TcType -> TcM ([TyVarId], TcType)
implicitDataParameters binders kind =
  case kind of
    TcFunTy argument result -> do
      let (binder, rest) = case binders of
            first : others -> (first, others)
            [] -> (Nothing, [])
      variable <- maybe (setTyVarKind argument <$> freshSkolemTv "$parameter") pure binder
      (variables, resultKind) <- implicitDataParameters rest result
      pure (variable : variables, resultKind)
    _ -> pure ([], kind)

-- | The visible dependent binders of a kind scheme at the parameters after
-- the written ones. See 'implicitDataParameters'.
implicitDependentBinders :: TypeScheme -> Int -> [Maybe TyVarId]
implicitDependentBinders scheme written =
  [Map.lookup position binders | position <- [written ..]]
  where
    binders = Map.fromList (visibleDependentBinders scheme)

-- | Register a newtype declaration's type constructor and representation
-- constructor.  Newtype erasure/coercion semantics are handled elsewhere; at
-- this stage the type checker only needs the source-level names and types.
registerNewtypeDeclHeader :: Maybe TypeScheme -> NewtypeDecl -> TcM ()
registerNewtypeDeclHeader maybeKindScheme nd = do
  let tyBinder = binderHeadName (newtypeDeclHead nd)
      tyName = unqualifiedNameText tyBinder
      params = binderHeadParams (newtypeDeclHead nd)
      arity = newtypeDeclArity nd
  (kindParams, paramInfos) <- dataHeadParamInfos maybeKindScheme params (newtypeDeclKind nd)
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

registerNewtypeConstructor :: (Text, Text) -> NewtypeDecl -> TcM [TcBindingResult]
registerNewtypeConstructor origin newtypeDecl = do
  let tyBinder = binderHeadName (newtypeDeclHead newtypeDecl)
      tyName = unqualifiedNameText tyBinder
  maybeInfo <- lookupDeclaredTyCon tyBinder
  case maybeInfo of
    Nothing -> missingTypeInfo ("newtype " <> T.unpack tyName)
    Just info -> do
      (allKindParams, writtenParamInfos) <- typeDeclParamInfos (Just (tciKindScheme info)) (binderHeadParams (newtypeDeclHead newtypeDecl))
      -- A visible dependent binder of the kind is a parameter of the
      -- constructor, not a kind parameter. See 'registerDataConstructors'.
      let dependentBinders = map (tvUnique . snd) (visibleDependentBinders (tciKindScheme info))
          kindParams = filter (\param -> tvUnique (paramTyVar param) `notElem` dependentBinders) allKindParams
      -- As for a data type, an inline GADT kind can give parameters that
      -- the newtype head omits.
      let writtenTyVars = map paramTyVar writtenParamInfos
      declaredResultKind <- case tciKindScheme info of
        -- The result kind can be a synonym of a kind arrow, as @Effect@ in
        -- @data Empty :: Effect@. Its arrows give parameters too.
        ForAll [] _ _ -> tcTypeKind (TcTyCon (tciTyCon info) (map TcTyVar writtenTyVars)) >>= expandResultKindArrows
        scheme@(ForAll _ _ body) ->
          let dependent =
                Map.fromList
                  [ (tvUnique binder, TcTyVar tyVar)
                  | (position, binder) <- visibleDependentBinders scheme,
                    tyVar <- take 1 (drop position writtenTyVars)
                  ]
           in applySubst dependent . snd . splitKindArrows (length writtenTyVars) <$> (zonkKind body >>= expandResultKindArrows)
      (implicitTyVars, resultKind) <- implicitDataParameters (implicitDependentBinders (tciKindScheme info) (length writtenTyVars)) declaredResultKind
      let paramInfos = writtenParamInfos <> [ParamInfo (tvName tyVar) tyVar (tvKind tyVar) | tyVar <- implicitTyVars]
      registered <- mapM (registerDataCon True (tciTyCon info) kindParams paramInfos) (newtypeDeclConstructor newtypeDecl)
      let ForAll schemeKindVars _ _ = tciKindScheme info
      aligned <- mapM (alignNewtypeConstructor schemeKindVars implicitTyVars writtenTyVars) registered
      let constructor = fst <$> aligned
          tyVars = maybe writtenTyVars snd aligned
      constructors <- maybe (pure []) (checkedDataConInfos True (tciTyCon info)) (newtypeDeclConstructor newtypeDecl)
      mapM_ (emitError (newtypeConstructorSpan newtypeDecl) . OtherError) (concatMap newtypeConstructorErrors constructors)
      mapM_ registerTypeLevelDataCon constructors
      selectorBindings <- registerRecordSelectors origin (maybeToList (newtypeDeclConstructor newtypeDecl)) constructors
      -- The newtype and its field have one representation, so they have one
      -- kind. Compare the field with the constructor's own result, because
      -- a GADT constructor quantifies its own kind variables.
      forM_ constructors $ \constructorInfo -> do
        constructorResultKind <- tcTypeKind (dciResTy constructorInfo)
        forM_ (dataConArgTypes constructorInfo) $ \fieldType -> do
          fieldKind <- tcTypeKind fieldType
          unifyKindsAt (newtypeConstructorSpan newtypeDecl) constructorResultKind fieldKind
      addDataType
        DataTypeInfo
          { dtiName = tyName,
            dtiTyCon = tciTyCon info,
            dtiTyVars = tyVars,
            dtiResultKind = resultKind,
            dtiFlavor = NewtypeTyCon,
            dtiConstructors = constructors,
            dtiAnnotatedRoles = [],
            dtiCType = cTypePragma (newtypeDeclCTypePragma newtypeDecl),
            dtiTypeData = False
          }
      pure (maybeToList constructor <> selectorBindings)

-- | Give a newtype constructor the variables of the newtype, as GHC does.
-- A GADT constructor quantifies its own variables. The @r@ and @a@ of
-- @IO# :: forall r (a :: TYPE r). ... -> IO# a@ become the variables of
-- @newtype IO# :: forall r. TYPE r -> Type@. Thus the newtype axiom
-- relates the type and the field with one set of binders. The new scheme
-- is the same scheme with other names.
--
-- The first argument gives the variables of the kind scheme of the
-- newtype. A kind argument of the constructor result is at the position
-- of one of them. In @MkT :: forall r. Any \@(TYPE r) -> T \@r@ for
-- @type T :: TYPE r@, only the kind argument gives the @r@ of the newtype.
--
-- The second argument gives the parameters that only the inline kind gives.
-- They have no written name, so they take the names that the constructor
-- writes. The result also gives all parameters of the newtype.
alignNewtypeConstructor :: [TyVarId] -> [TyVarId] -> [TyVarId] -> TcBindingResult -> TcM (TcBindingResult, [TyVarId])
alignNewtypeConstructor schemeKindVars implicitTyVars writtenTyVars result = do
  -- The renaming below does not enter a meta variable. A kind argument of
  -- a field, as the @k@ of @Sing \@k a@, can still be a solved meta
  -- variable. Thus the binder is zonked first.
  maybeBinder <- lookupTermKey (tbKey result) >>= traverse zonkBinder
  -- The kind of a scheme variable can still be a solved meta variable.
  zonkedSchemeKindVars <- mapM (\tyVar -> (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)) schemeKindVars
  case maybeBinder of
    Just (TcIdBinder (Scheme inferred specified predicates body) closedness)
      | (_, resultType) <- splitFunctionType body,
        -- A bare constructor with kind arguments, as @T \@r@, is not a
        -- 'TcTyCon'. Thus match the full application.
        TcTyConApp _ kindArguments arguments <- resultType,
        Just constructorTyVars <- mapM asTyVar arguments,
        length constructorTyVars == length unnamedHeadTyVars -> do
          let headTyVars =
                writtenTyVars
                  <> zipWith (\implicitTyVar constructorTyVar -> mkTyVarId (tvName constructorTyVar) (tvUnique implicitTyVar) (tvKind implicitTyVar)) implicitTyVars (drop (length writtenTyVars) constructorTyVars)
          constructorKinds <- mapM (zonkKind . tvKind) constructorTyVars
          headKinds <- mapM (zonkKind . tvKind) headTyVars
          let quantified = map tvUnique (inferred <> specified)
              pairs =
                zip constructorTyVars headTyVars
                  <> concat (zipWith matchKindVariables constructorKinds headKinds)
                  <> kindArgumentPairs zonkedSchemeKindVars kindArguments
              renaming =
                Map.fromList
                  [ (tvUnique constructorTyVar, headTyVar)
                  | (constructorTyVar, headTyVar) <- pairs,
                    tvUnique constructorTyVar `elem` quantified
                  ]
              substitution = Map.map TcTyVar renaming
              renameBinder tyVar =
                fromMaybe (setTyVarKind (applySubst substitution (tvKind tyVar)) tyVar) (Map.lookup (tvUnique tyVar) renaming)
              scheme =
                Scheme
                  (map renameBinder inferred)
                  (map renameBinder specified)
                  (map (applySubstPred substitution) predicates)
                  (applySubst substitution body)
          if Map.null renaming
            then pure (result, headTyVars)
            else do
              replaceTermKeyEnvPermanent (tbKey result) (TcIdBinder scheme closedness)
              -- The visible binders of a GADT constructor are binders of
              -- its scheme, thus they get the same names. Without this, a
              -- visible type application of @L :: forall label a. a -> L
              -- label a@ finds no binder of the scheme.
              visible <- lookupConVisibleTyVars (tbKey result)
              forM_ visible (setConVisibleTyVars (tbKey result) . map renameBinder)
              zonkedType <- zonkType (applySubst substitution body)
              pure (result {tbType = zonkedType}, headTyVars)
    _ -> pure (result, unnamedHeadTyVars)
  where
    zonkBinder binder = case binder of
      TcIdBinder (Scheme inferred specified predicates body) closedness -> do
        predicates' <- mapM zonkPred predicates
        body' <- zonkType body
        pure (TcIdBinder (Scheme inferred specified predicates' body') closedness)
      _ -> pure binder
    unnamedHeadTyVars = writtenTyVars <> implicitTyVars
    -- The kind arguments of the result are in the order of the variables
    -- of the kind scheme. A variable at the position of a scheme variable
    -- is that variable.
    kindArgumentPairs kindVars kindArguments
      | length kindArguments == length kindVars =
          concat (zipWith matchKindVariables kindArguments (map TcTyVar kindVars))
      | otherwise = []
    asTyVar argument = case argument of
      TcTyVar tyVar -> Just tyVar
      _ -> Nothing
    -- The variables of the constructor kind at the positions of variables of
    -- the header kind.
    -- A variable also pairs the variables of its kind. In @SWrapSing ::
    -- forall k (a :: k) (ws :: WrappedSing a)@, only the kind of @a@ names
    -- @k@, and a kind argument of a field can name it too.
    matchKindVariables constructorKind headKind =
      case (constructorKind, headKind) of
        (TcTyVar constructorTyVar, TcTyVar headTyVar) ->
          (constructorTyVar, headTyVar) : matchKindVariables (tvKind constructorTyVar) (tvKind headTyVar)
        (TcTyConApp left leftKinds leftArguments, TcTyConApp right rightKinds rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              concat (zipWith matchKindVariables (pairedLeft leftKinds rightKinds) (pairedRight leftKinds rightKinds))
                <> concat (zipWith matchKindVariables leftArguments rightArguments)
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          matchKindVariables leftArgument rightArgument <> matchKindVariables leftResult rightResult
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
          matchKindVariables leftFunction rightFunction <> matchKindVariables leftArgument rightArgument
        _ -> []
    pairedLeft leftKinds rightKinds = map fst (pairedKindArguments leftKinds rightKinds)
    pairedRight leftKinds rightKinds = map snd (pairedKindArguments leftKinds rightKinds)

-- | The source span of a newtype's constructor, if the parser gave one.
-- | The reasons that a newtype constructor is not valid, as GHC gives
-- them. A newtype and its field have one representation, so the
-- constructor cannot force the field, store a dictionary, hide a type, or
-- refine the result type.
newtypeConstructorErrors :: DataConInfo -> [String]
newtypeConstructorErrors constructor =
  [ "a newtype constructor cannot have a strictness annotation, but " <> name <> " has one"
  | any (\field -> dcfiBang field || dcfiLazy field) (dciFields constructor)
  ]
    <> [ "a newtype constructor cannot have a context in its type, but " <> name <> " has one"
       | not (null (dciTheta constructor))
       ]
    <> [ "a newtype constructor cannot have existential type variables, but " <> name <> " has some"
       | not (null existentials)
       ]
    <> [ "the result type of the newtype constructor " <> name <> " must be the newtype applied to distinct type variables"
       | not refinesNothing
       ]
  where
    name = T.unpack (dciName constructor)
    -- A kind variable of a universal variable is not in the result type
    -- but it is not existential.
    existentials =
      [ tyVar
      | tyVar <- dciExTyVars constructor,
        not (any (typeMentionsTyVar tyVar . tvKind) (dciUnivTyVars constructor))
      ]
    refinesNothing =
      case collectTypeApplications (dciResTy constructor) of
        (TcTyConApp _ _ arguments, applied) ->
          let variables = [tvUnique tyVar | TcTyVar tyVar <- arguments <> applied]
           in length variables == length (arguments <> applied) && length (nub variables) == length variables
        _ -> True

newtypeConstructorSpan :: NewtypeDecl -> Maybe SourceSpan
newtypeConstructorSpan = dataConSpan <=< newtypeDeclConstructor
  where
    dataConSpan (DataConSourceSpan annotation inner) = knownSourceSpan annotation <|> dataConSpan inner
    dataConSpan _ = Nothing

-- | The C type a @CTYPE@ pragma names.
--
-- The parser keeps the pragma as its source text, which holds one or two
-- string literals: the C type, optionally preceded by the header that
-- declares it.  A pragma with any other shape names nothing.
cTypePragma :: Maybe Pragma -> Maybe CType
cTypePragma maybePragma = do
  pragma <- maybePragma
  let text = case pragmaType pragma of
        PragmaUnknown raw -> raw
        _ -> pragmaRawText pragma
  case quotedStrings text of
    [name] -> Just CType {cTypeHeader = Nothing, cTypeName = name}
    [header, name] -> Just CType {cTypeHeader = Just header, cTypeName = name}
    _ -> Nothing
  where
    quotedStrings text =
      case T.breakOn "\"" text of
        (_, rest)
          | T.null rest -> []
          | otherwise ->
              let (literal, remaining) = T.breakOn "\"" (T.drop 1 rest)
               in if T.null remaining then [] else literal : quotedStrings (T.drop 1 remaining)

registerTypeLevelDataCon :: DataConInfo -> TcM ()
registerTypeLevelDataCon constructor = do
  isFamily <- isTypeFamilyTyCon
  let name = dciName constructor
      fieldTypes = dataConArgTypes constructor
      arity = length fieldTypes
      (packageId, moduleName') = dciOrigin constructor
      dataConTyCon = mkTyConWithNamespace ResolutionNamespaceTerm packageId moduleName' name arity
      -- An equality of the context that gives a universal variable its
      -- value goes into the kind, as in GHC. The GADT constructor @M1 :: M
      -- 'A 'KR@ has the context @(f ~ 'A, t ~ 'KR)@, and the promoted
      -- @'M1@ has the kind @M 'A 'KR@, not @forall f t. M f t@. A use of a
      -- kind does not solve its context, thus without this step a match on
      -- @'M1@ cannot refine the kind variables of the index.
      --
      -- An equality of two applications of one constructor gives the
      -- equalities of its arguments. The constructor @VZ :: TyVar (x -> xs)
      -- x@ of @data TyVar (d :: Type) (k :: TYPE r)@ has the context @TYPE r
      -- ~ Type@, and the promoted @'VZ@ has the kind @TyVar \@LiftedRep (x
      -- -> xs) x@. A type family is not injective, thus @F a ~ F b@ does
      -- not give @a ~ b@, and the equality stays in the context.
      (values, theta) = List.foldl' universalValue (Map.empty, []) (dciTheta constructor)
      universalValue (found, kept) predicate =
        case applySubstPred found predicate of
          EqPred left right
            | Just value <- universalEquality left right -> bindValue found kept value
            | Just value <- universalEquality right left -> bindValue found kept value
            | Just pairs <- argumentEqualities left right,
              all (\(a, b) -> a == b || isJust (universalEquality a b) || isJust (universalEquality b a)) pairs ->
                List.foldl' universalValue (found, kept) [EqPred a b | (a, b) <- pairs, a /= b]
          other -> (found, kept <> [other])
      universalEquality left value = case left of
        TcTyVar variable
          | any (sameTyVar variable) (dciUnivTyVars constructor),
            not (typeMentionsTyVar variable value) ->
              Just (variable, value)
        _ -> Nothing
      bindValue found kept (variable, value) =
        let single = Map.singleton (tvUnique variable) value
         in (Map.insert (tvUnique variable) value (Map.map (applySubst single) found), map (applySubstPred single) kept)
      argumentEqualities left right = case (left, right) of
        (TcTyConApp leftCon leftKinds leftArguments, TcTyConApp rightCon rightKinds rightArguments)
          | leftCon == rightCon,
            not (isFamily leftCon),
            length leftKinds == length rightKinds,
            length leftArguments == length rightArguments ->
              Just (zip (leftKinds <> leftArguments) (rightKinds <> rightArguments))
        _ -> Nothing
      univTyVars = filter (\tyVar -> Map.notMember (tvUnique tyVar) values) (dciUnivTyVars constructor)
  -- A kept binder can have a kind that names a variable with a value, as
  -- the @a :: TYPE r@ of a constructor with the context @TYPE r ~ Type@.
  let substituteKind tyVar = setTyVarKind (applySubst values (tvKind tyVar)) tyVar
      kindScheme =
        specifiedScheme
          (map substituteKind (univTyVars <> dciExTyVars constructor))
          theta
          (applySubst values (foldr TcFunTy (dciResTy constructor) fieldTypes))
      info =
        TyConInfo
          { tciName = name,
            tciArity = arity,
            tciTyCon = dataConTyCon,
            tciKindScheme = kindScheme,
            tciFlavor = DataTyCon,
            tciTypeSynonym = Nothing,
            tciInjectivity = Nothing
          }
  storeTyConInfo info

-- | Register the selector of each record field. The resolver gives the
-- selector name of a duplicate record field, and any other label is its
-- own selector name.
registerRecordSelectors :: (Text, Text) -> [DataConDecl] -> [DataConInfo] -> TcM [TcBindingResult]
registerRecordSelectors origin declarations constructors = do
  family <- isTypeFamilyTyCon
  let -- The existential variables that the result type fixes after the
      -- equalities of the context are applied. A variable is fixed when a
      -- constructor argument or a type application reaches it, and no
      -- occurrence of it is under a type family application: @F x@ does
      -- not fix @x@, as in GHC. The System FC desugarer projects each
      -- fixed variable out of the context equality along such a path.
      determinedExistentials constructor =
        filter (fixedBy family (selectorResultType constructor)) (dciExTyVars constructor)
  forM_ (Map.toList (selectors determinedExistentials)) $ \(label, fields) ->
    checkSharedFieldResults label [(constructor, selectorResultType constructor) | (constructor, _) <- reverse fields]
  mapM (registerSelector determinedExistentials) (Map.toList (selectors determinedExistentials))
  where
    -- A field whose type mentions an existential variable has no selector.
    -- The constructor context does not reach the selector type. An
    -- equality of the context that gives a universal variable its value
    -- does reach it, as in GHC: @WithSetup :: { wsSetup :: ModelConc n x }
    -- -> Program (WithSetup x) n a@ of @dejafu@ has the context @pty ~
    -- WithSetup x@. The result type @Program (WithSetup x) n a@ then
    -- names @x@, and the selector has the type @Program (WithSetup x) n a
    -- -> ModelConc n x@.
    --
    -- Only a GADT result type gives such an equality. An equality that the
    -- source writes in the context of a constructor with the usual syntax
    -- does not reach the selector type, as in GHC. In @data ExprBuilder t
    -- st fs = forall fm. (fs ~ Flags fm) => SB {sbExprCounter :: ...}@ of
    -- @what4@, the selector has the type @ExprBuilder t st fs -> ...@.
    selectors determinedExistentials =
      Map.fromListWith
        (++)
        [ (label, [(constructor, field)])
        | constructor <- constructors,
          let determined = determinedExistentials constructor,
          field <- dciFields constructor,
          not (any (\tyVar -> typeMentionsTyVar tyVar (dcfiType field) && not (any (sameTyVar tyVar) determined)) (dciExTyVars constructor)),
          Just label <- [dcfiLabel field]
        ]
    selectorNames = recordSelectorNames declarations
    gadtSyntax = any (isGadtCon . peelDataConSourceSpan) declarations
    isGadtCon declaration = case declaration of
      GadtCon {} -> True
      _ -> False
    -- The value that an equality of the context gives a universal variable.
    --
    -- A universal variable that the signature writes is not a variable of
    -- the GADT result: its equality is a written context. In @CustomEq ::
    -- (m1 ~ 'Custom s, ..) => .. -> CustomEq m1 m2@ of @lsp-types@, the
    -- selector has the type @CustomEq m1 m2 -> ..@, as in GHC.
    universalValues constructor =
      Map.fromList
        [ (tvUnique variable, value)
        | gadtSyntax,
          EqPred (TcTyVar variable) value <- dciTheta constructor,
          any (sameTyVar variable) (dciUnivTyVars constructor),
          not (any (sameTyVar variable) (fromMaybe [] (dciVisibleTyVars constructor)))
        ]
    selectorResultType constructor = applySubst (universalValues constructor) (dciResTy constructor)
    registerSelector determinedExistentials (label, (constructor, field) : _) = do
      let values = universalValues constructor
      -- The selector quantifies its own variable for each existential
      -- variable that the result type names. The variable of the
      -- constructor belongs to a match on it, and the desugared selector
      -- relates the two by the equality of the context.
      renamed <- forM (determinedExistentials constructor) $ \tyVar -> freshSkolemTvOfKind (tvName tyVar) (tvKind tyVar)
      let renaming = Map.fromList (zip (map tvUnique (determinedExistentials constructor)) (map TcTyVar renamed))
          universals = filter (\tyVar -> Map.notMember (tvUnique tyVar) values) (dciUnivTyVars constructor)
          -- A visible type application of the selector skips the variables
          -- that the constructor signature does not write, as for the
          -- constructor. In @Field :: {unField :: Interpret t x} -> Field t
          -- x@ with @t :: Atom d Type@, the variable @d@ is inferred.
          (inferred, specified) = case dciVisibleTyVars constructor of
            Just visible -> break (`elem` map tvUnique visible) (map tvUnique universals)
            Nothing -> ([], map tvUnique universals)
          scheme =
            Scheme
              (filter ((`elem` inferred) . tvUnique) universals)
              (filter ((`elem` specified) . tvUnique) universals <> renamed)
              []
              (applySubst renaming (TcFunTy (selectorResultType constructor) (dcfiType field)))
      let binder = TcIdBinder scheme Closed
          selector = Map.findWithDefault label label selectorNames
          selectorKey = originTermKey origin selector
      extendTermKeyEnvPermanent selectorKey binder
      zonkedType <- zonkType (schemeToType scheme)
      pure (TcBindingResult selectorKey selector zonkedType)
    registerSelector _ (label, []) =
      abortTc ("record selector has no fields: " <> T.unpack label)

-- | Whether a type fixes a variable: a constructor argument or a type
-- application reaches it, and no occurrence of it is under a type family
-- application. See 'registerRecordSelectors'.
fixedBy :: (TyCon -> Bool) -> TcType -> TyVarId -> Bool
fixedBy family ty variable = reached ty && not (underFamily ty)
  where
    reached current =
      case current of
        TcTyVar other -> sameTyVar variable other
        TcTyCon tyCon arguments -> not (family tyCon) && any reached arguments
        TcAppTy function argument -> reached function || reached argument
        _ -> False
    underFamily current =
      case current of
        TcTyCon tyCon arguments
          | family tyCon -> typeMentionsTyVar variable current
          | otherwise -> any underFamily arguments
        TcAppTy function argument -> underFamily function || underFamily argument
        TcFunTy argument result -> underFamily argument || underFamily result
        _ -> False

registerTypeSynonymHeader :: Maybe TypeScheme -> TypeSynDecl -> TcM ()
registerTypeSynonymHeader maybeKindScheme typeSynDecl = do
  let tyBinder = binderHeadName (typeSynHead typeSynDecl)
      tyName = unqualifiedNameText tyBinder
      params = visibleHeadParams (binderHeadParams (typeSynHead typeSynDecl))
      arity = length params
  -- A kind variable that a binder mentions, as @k@ in @type Arity (ty ::
  -- k) = Arity' k@, is one variable of the synonym kind. Each mention of
  -- it is the same variable, and the body can use it as a type.
  (_, paramInfos) <- dataHeadParamInfos maybeKindScheme params Nothing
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

-- | The visible binders of a declaration head. An invisible binder, as
-- @k@ in @type T \@k = ...@, is not a parameter. See 'invisibleHeadBinders'.
visibleHeadParams :: [TyVarBinder] -> [TyVarBinder]
visibleHeadParams = filter ((== TyVarBVisible) . tyVarBinderVisibility)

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

-- | The identity of a declared type constructor. The wiring may give a
-- declaration another identity than the one its head spells; see
-- 'wiredDeclarationIdentity'.
mkDeclaredTyCon :: UnqualifiedName -> Text -> Int -> TcM TyCon
mkDeclaredTyCon binder name arity =
  case binderResolved binder of
    Just Resolved {resolutionTarget = EntityGlobal global} ->
      wiredDeclarationIdentity (mkTyConWithOrigin (globalNamePackage global) (globalNameModule global) name arity)
    _ -> abortTc ("type declaration has no package or module identity: " <> T.unpack name)

-- | Register a single data constructor as a polymorphic binding.
-- Returns the binding result for the constructor.
registerDataCon :: Bool -> TyCon -> [ParamInfo] -> [ParamInfo] -> DataConDecl -> TcM TcBindingResult
registerDataCon isNewtype tc kindParams paramInfos =
  -- The variables of the header do not scope over a GADT constructor
  -- signature, as in GHC. In @data C m where N :: C (m :: Method D 'N)@,
  -- the @m@ of the signature is a new variable, not the header @m@.
  registerDataConWithResult isNewtype (map paramName (kindParams <> paramInfos)) (kindParams <> paramInfos) (TcTyCon tc (map (TcTyVar . paramTyVar) paramInfos))

-- | The first argument is 'True' for a newtype constructor. The second
-- argument gives the parameter names that a GADT constructor signature
-- cannot see.
registerDataConWithResult :: Bool -> [Text] -> [ParamInfo] -> TcType -> DataConDecl -> TcM TcBindingResult
registerDataConWithResult isNewtype gadtHiddenNames paramInfos resTy con = case con of
  DataConSourceSpan _ inner -> registerDataConWithResult isNewtype gadtHiddenNames paramInfos resTy inner
  PrefixCon _ forallVars context conName args ->
    registerH98DataCon forallVars context (Just conName) (unqualifiedNameText conName) (map bangType args)
  InfixCon _ forallVars context lhs conName rhs ->
    registerH98DataCon forallVars context (Just conName) (unqualifiedNameText conName) (map bangType [lhs, rhs])
  RecordCon _ forallVars context conName fields ->
    registerH98DataCon forallVars context (Just conName) (unqualifiedNameText conName) (map bangType (recordBangFields fields))
  TupleCon _ forallVars context flavor fields ->
    registerBuiltinDataCon forallVars context (BuiltinTupleCon flavor (length fields)) (map bangType fields)
  UnboxedSumCon _ forallVars context alternative arity field ->
    registerBuiltinDataCon forallVars context (BuiltinUnboxedSumCon alternative arity) [bangType field]
  ListCon _ forallVars context _ ->
    registerBuiltinDataCon forallVars context BuiltinNilCon []
  GadtCon _ forallBinders context names body -> do
    explicitParams <- makeParamEnv (concatMap forallTelescopeBinders forallBinders)
    -- The kind variables of a GADT header do not scope over the
    -- constructor signatures. Thus, the @x@ of
    -- @Cons :: p x -> All p (x ': xs)@ is a new variable, also when
    -- @data All :: (x -> Type) -> [x] -> Type@ names a kind variable @x@.
    let explicitNames = map paramName (explicitParams <> gadtVisibleParams)
        implicitNames = filter (`notElem` explicitNames) (nub (concatMap freeTypeVars (gadtBodyResultType body : gadtBodyArgTypes body <> context)))
    implicitParams <- forM implicitNames $ \name -> do
      variable <- freshSkolemTv name
      kind <- freshKindMeta
      pure (ParamInfo name (setTyVarKind kind variable) kind)
    let constructorParams = explicitParams <> implicitParams
        constructorEnv =
          Map.fromList
            [ (paramName param, (paramTyVar param, paramKind param))
            | param <- constructorParams
            ]
            <> gadtVisibleEnv
        rawConstructorTyVars = map paramTyVar constructorParams
    let resultSurfTy = gadtBodyResultType body
        argSurfTys = gadtBodyArgTypes body
    -- The written result is the declared type, so its kind follows from
    -- the kind of that type. An UnliftedNewtypes result, as @W :: Word# -> W@
    -- for @newtype W :: TYPE 'WordRep@, is not of kind Type. The kind
    -- variables of the result are the constructor's own variables, as the
    -- @r@ of @Maybe# :: forall r (a :: TYPE r). (# (# #) | a #) -> Maybe# a@.
    writtenResultKind <- freshKindMeta
    rawGadtResTy <- checkSurfaceType constructorEnv resultSurfTy writtenResultKind
    -- A polytype field has the prenex form of a signature (see
    -- 'checkedFieldType').
    rawGadtArgTys <- mapM (checkedFieldType constructorEnv) argSurfTys
    rawPredicates <- surfaceContextToPreds constructorEnv context
    -- A field must have a fixed runtime representation, as in GHC. An
    -- open representation of a field thus becomes LiftedRep before the
    -- result claims it. In @Kon :: k -> Atom d k@ for @data Atom (d ::
    -- Type) (k :: TYPE r)@, the field @k@ gets the kind 'Type', and the
    -- result is @Atom \@LiftedRep d k@. Otherwise the result gives @k@ the
    -- kind @TYPE r@ of the declaration, and the field has no fixed
    -- representation.
    --
    -- A newtype field has the representation of the newtype, as with
    -- UnliftedNewtypes. In @MkN :: a -> N a@ for @newtype N (a :: TYPE r)
    -- :: TYPE r@, the field keeps the representation @r@.
    unless isNewtype (mapM_ defaultFieldRepresentation rawGadtArgTys)
    renaming <- claimResultKinds rawConstructorTyVars resTy rawGadtResTy
    -- The renaming does not enter a solved meta variable, as the kind
    -- argument of @Sing \@k a@ in a field. Thus the parts are zonked first.
    zonkedResTy <- zonkType rawGadtResTy
    zonkedArgTys <- mapM zonkType rawGadtArgTys
    zonkedPredicates <- mapM Zonk.zonkPred rawPredicates
    constructorTyVars <-
      forM [tyVar | tyVar <- rawConstructorTyVars, tvUnique tyVar `Map.notMember` renaming] $ \tyVar -> do
        kind <- zonkKind (tvKind tyVar)
        pure (setTyVarKind (applySubst renaming kind) tyVar)
    let gadtResTy = applySubst renaming zonkedResTy
        gadtArgTys = map (applySubst renaming) zonkedArgTys
        writtenPredicates = map (applySubstPred renaming) zonkedPredicates
    -- Under PolyKinds, the signature can leave the kind of a variable open.
    -- An example is @GEQ :: GOrdering t t@ for
    -- @type GOrdering :: k -> k -> Type@. GHC quantifies such a kind as an
    -- inferred binder, @forall {k} (t :: k)@, and does not default it.
    -- This applies only when the head kinds are complete. Without a kind
    -- signature, the open kinds can belong to the kind of the data type,
    -- which the rest of the declaration group can still change.
    polyKinds <- constructorPolyKinds names
    headKinds <- mapM (zonkKind . paramKind) paramInfos
    when (polyKinds && all (null . collectMetaVars) headKinds) (generalizeKindMetas AllKindMetas constructorTyVars)
    constructorTyVars' <- mapM (\tyVar -> (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)) constructorTyVars
    (universalTyVars, refinementPredicates, universalResTy) <- rejigGadtResult resTy gadtResTy
    keptResTy <- nestedResultKindArguments universalResTy
    let predicates = refinementPredicates <> writtenPredicates
        conTy = foldr TcFunTy keptResTy gadtArgTys
        candidateTyVars = filter (`notElem` universalTyVars) (paramVarIds <> constructorTyVars')
        quantifiedTyVars = universalTyVars <> filter (\tyVar -> typeMentionsTyVar tyVar conTy || any (predicateMentionsTyVar tyVar) predicates) candidateTyVars
        -- GHC gives a GADT constructor the binders its own signature
        -- writes: the explicit forall, or else the free variables of the
        -- signature. The data head is not part of that signature, so a
        -- head variable that the signature does not name (the @k1@ of
        -- @data (a :: k1) :~~: (b :: k2) where HRefl :: a :~~: a@) is
        -- inferred, and a visible type application skips it.
        --
        -- The binders keep their dependency order (see
        -- 'withInventedKindVariables'), because System FC applies the
        -- constructor to its type arguments in this order. Thus only the
        -- unwritten binders in front of the first written one become
        -- inferred.
        writtenNames
          | null forallBinders = concatMap freeTypeVars (context <> argSurfTys <> [resultSurfTy])
          | otherwise = map paramName explicitParams
        writtenUniques = [tvUnique tyVar | name <- writtenNames, Just (tyVar, _) <- [Map.lookup name constructorEnv]]
        (inferredTyVars, unslottedTyVars) = break ((`elem` writtenUniques) . tvUnique) (closeKindVariables quantifiedTyVars)
        -- The binder of a visible @forall@ takes a required type argument.
        -- All such binders come before the fields, thus the slot of a
        -- binder is the number of visible binders before it (see
        -- 'tvRequiredSlot').
        requiredSlots =
          Map.fromList
            ( zip
                [ tvUnique (paramTyVar param)
                | (param, ForallVisible) <- zip explicitParams (concatMap (\telescope -> map (const (forallTelescopeVisibility telescope)) (forallTelescopeBinders telescope)) forallBinders)
                ]
                [0 :: Int ..]
            )
        withRequiredSlot tyVar = setTyVarRequiredSlot (Map.lookup (tvUnique tyVar) requiredSlots) tyVar
        specifiedTyVars = map withRequiredSlot unslottedTyVars
        gadtScheme = Scheme inferredTyVars specifiedTyVars predicates conTy
        -- A visible type application instantiates the written binders in
        -- the written order, as in GHC. The scheme can have them in
        -- another order, and it can have unwritten universal variables
        -- among them.
        schemeTyVars = inferredTyVars <> specifiedTyVars
        visibleTyVars = [tyVar | unique <- nub writtenUniques, tyVar <- schemeTyVars, tvUnique tyVar == unique]
    mapM_ (\n -> extendResolvedTermEnvPermanent n (TcIdBinder gadtScheme Closed)) names
    -- Each GADT constructor keeps its visible binders, also when they are
    -- the specified binders. Template Haskell uses them to find the
    -- universal variables that the signature does not write.
    forM_ names $ \n -> do
      constructorKey <- resolvedUnqualifiedTermKey n
      setConVisibleTyVars constructorKey visibleTyVars
    case names of
      (n : _) -> do
        constructorKey <- resolvedUnqualifiedTermKey n
        zonkedTy <- zonkType conTy
        pure (TcBindingResult constructorKey (unqualifiedNameText n) zonkedTy)
      [] -> abortTc "a GADT constructor form declares no constructor name"
  where
    paramEnv =
      Map.fromList
        [ (paramName param, (paramTyVar param, paramKind param))
        | param <- paramInfos
        ]
    paramVarIds = map paramTyVar paramInfos
    gadtVisibleParams = filter ((`notElem` gadtHiddenNames) . paramName) paramInfos
    gadtVisibleEnv =
      Map.fromList
        [ (paramName param, (paramTyVar param, paramKind param))
        | param <- gadtVisibleParams
        ]
    -- The module that declares the constructor decides on PolyKinds.
    constructorPolyKinds names = case names of
      name : _
        | Just Resolved {resolutionTarget = EntityGlobal global} <- binderResolved name ->
            isPolyKindOrigin (packageIdText (globalNamePackage global), globalNameModule global)
      _ -> pure False
    -- A built-in form declares the constructor the wiring already names,
    -- so the declaration binds that name rather than spelling one.
    registerBuiltinDataCon forallVars context builtin fieldTypes = do
      wired <- wiredBuiltinDataCon builtin
      registerH98DataCon forallVars context Nothing (tyConName wired) fieldTypes

    -- A constructor the source names is keyed by its resolver identity.
    -- A built-in form spells no name of its own, so the wiring names the
    -- constructor and the declared type gives it its identity.
    registerH98DataCon forallVars context maybeName name fieldTypes = do
      constructorParams <- makeParamEnv forallVars
      let constructorEnv =
            Map.fromList
              [ (paramName param, (paramTyVar param, paramKind param))
              | param <- constructorParams
              ]
              <> paramEnv
          rawConstructorTyVars = map paramTyVar constructorParams
      rawArgTys <- mapM (checkedFieldType constructorEnv) fieldTypes
      rawPredicates <- surfaceContextToPreds constructorEnv context
      -- Under PolyKinds, the fields can leave the kind of an existential
      -- variable open. An example is the @m@ of @forall m. C (SMethod m)@
      -- for @data SMethod (m :: Method f t)@. GHC quantifies the open kind
      -- variables, as for a GADT constructor: @C :: forall {f} {t} (m ::
      -- Method f t). SMethod m -> T@. Without a kind signature, the open
      -- kinds can belong to the kind of the data type, so they stay open.
      polyKinds <- maybe (pure False) (constructorPolyKinds . pure) maybeName
      headKinds <- mapM (zonkKind . paramKind) paramInfos
      when (polyKinds && all (null . collectMetaVars) headKinds) (generalizeKindMetas AllKindMetas rawConstructorTyVars)
      constructorTyVars <- mapM (\tyVar -> (`setTyVarKind` tyVar) <$> zonkKind (tvKind tyVar)) rawConstructorTyVars
      argTys <- mapM zonkType rawArgTys
      predicates <- mapM Zonk.zonkPred rawPredicates
      keptResTy <- nestedResultKindArguments resTy
      let conTy = foldr TcFunTy keptResTy argTys
          scheme = specifiedScheme (closeKindVariables (paramVarIds <> constructorTyVars)) predicates conTy
      constructorKey <-
        case maybeName of
          Just sourceName -> do
            extendResolvedTermEnvPermanent sourceName (TcIdBinder scheme Closed)
            resolvedUnqualifiedTermKey sourceName
          Nothing ->
            case resTy of
              TcTyCon resultTyCon _ -> do
                extendTyConTermEnvPermanent resultTyCon name (TcIdBinder scheme Closed)
                pure (tyConMemberTermKey resultTyCon name)
              _ -> abortTc ("a built-in constructor form declares no type constructor: " <> T.unpack name)
      zonkedTy <- zonkType (schemeToType scheme)
      pure (TcBindingResult constructorKey name zonkedTy)

-- | Give an open representation of a field the representation LiftedRep.
-- See the GADT case of 'registerDataConWithResult'.
defaultFieldRepresentation :: TcType -> TcM ()
defaultFieldRepresentation field = do
  kind <- tcTypeKind field >>= zonkKind
  case kind of
    KTYPE (TcMetaTv meta) -> do
      kinds <- getKinds
      writeMetaTv meta (liftedRep kinds)
    _ -> pure ()

-- | Give the open kinds of a written GADT result the kind variables of the
-- declared result, as GHC does. In @SCons :: SList (x ': xs)@ for @data
-- SList :: [k] -> Type@, the written result is @SList \@k1 (x ': xs)@ with
-- an open @k1@. The kind argument is a variable, thus it is the kind
-- variable @k@ of the declaration, and @x :: k@. Otherwise the constructor
-- gets a kind variable of its own and the kind equality @[k] ~ [k1]@. A
-- match then gives a heterogeneous equality, and the type of a recursive
-- call in the alternative is ill-kinded.
--
-- Only an open kind meta takes a declared kind variable, and each declared
-- kind variable is taken one time. In @HRefl :: a :~~: a@ for @data (a ::
-- k1) :~~: (b :: k2)@, the first @a@ takes @k1@. The second position then
-- has the kind @k1@, not a meta, and the kind equality @k2 ~ k1@ stays.
--
-- A variable of the constructor's own signature takes a declared kind
-- variable in the same way, as the @s@ and @t@ of @(:%&:) :: forall s t
-- ... . SSigma (sfst ':&: snd :: Sigma s t)@ for @data SSigma :: forall s
-- t. Sigma s t -> Type@. The result renames such a variable to the
-- declared one. Otherwise a match gives the kind equality @Sigma s t ~
-- Sigma s1 t1@ that no given states.
claimResultKinds :: [TyVarId] -> TcType -> TcType -> TcM (Map.Map Unique TcType)
claimResultKinds constructorTyVars declaredResTy writtenResTy =
  case (declaredResTy, writtenResTy) of
    (TcTyCon declaredCon declaredArgs, TcTyCon writtenCon writtenArgs)
      | declaredCon == writtenCon,
        length declaredArgs == length writtenArgs ->
          snd <$> foldM claimArgument (Set.empty, Map.empty) (zip declaredArgs writtenArgs)
    _ -> pure Map.empty
  where
    constructorUniques = Set.fromList (map tvUnique constructorTyVars)
    claimArgument claimed (declaredArg, writtenArg) = do
      declaredKind <- tcTypeKind declaredArg >>= zonkKind
      writtenKind <- tcTypeKind writtenArg >>= zonkKind
      claimKind claimed declaredKind (applySubst (snd claimed) writtenKind)
    claimKind claimed@(taken, renaming) declared written =
      case (declared, written) of
        (TcTyVar kindVariable, TcMetaTv meta)
          | tvUnique kindVariable `Set.notMember` taken -> do
              writeMetaTv meta declared
              pure (Set.insert (tvUnique kindVariable) taken, renaming)
        (TcTyVar kindVariable, TcTyVar constructorVariable)
          | tvUnique kindVariable `Set.notMember` taken,
            tvUnique constructorVariable `Set.member` constructorUniques,
            tvUnique constructorVariable `Map.notMember` renaming,
            tvUnique constructorVariable /= tvUnique kindVariable -> do
              -- The kinds of the two variables pair too: the @k@ of @(a ::
              -- k)@ in @SWrapSing@ is the declared @k@.
              let renamed = (Set.insert (tvUnique kindVariable) taken, Map.insert (tvUnique constructorVariable) declared renaming)
              declaredKind <- zonkKind (tvKind kindVariable)
              writtenKind <- zonkKind (tvKind constructorVariable)
              claimKind renamed declaredKind (applySubst (snd renamed) writtenKind)
        -- Kind arguments pair when both sides keep them.
        (TcTyConApp left leftKinds leftArgs, TcTyConApp right rightKinds rightArgs)
          | left == right,
            length leftArgs == length rightArgs ->
              foldM (\current (leftArg, rightArg) -> claimKind current leftArg rightArg) claimed (pairedKindArguments leftKinds rightKinds <> zip leftArgs rightArgs)
        (TcFunTy leftArg leftResult, TcFunTy rightArg rightResult) -> do
          afterArg <- claimKind claimed leftArg rightArg
          left' <- zonkKind leftResult
          right' <- zonkKind rightResult
          claimKind afterArg left' right'
        _ -> pure claimed

-- | Give a GADT constructor the GHC representation: the result type is the
-- data type applied to distinct universal variables, and every index that the
-- declaration refines becomes an equality predicate. @Refl :: Equal a a@
-- therefore has the type @forall a b. (b ~ a) => Equal a b@, so a match on the
-- constructor binds the equality that the alternative body casts with.
--
-- The declared result of a data family instance is the instance head, which
-- can have indices that are not variables. Each variable of the head is then
-- a parameter, and the matching part of the written result is its index.
-- Thus, @Scale :: a -> M Scale () a@ in @data instance M Scale xl a@ has the
-- type @forall xl a. (xl ~ ()) => a -> M Scale xl a@, as in GHC.
--
-- The rejig applies when each head variable occurs once and the written
-- result matches the head. Otherwise the constructor keeps the written
-- result type.
rejigGadtResult :: TcType -> TcType -> TcM ([TyVarId], [Pred], TcType)
rejigGadtResult declaredResTy writtenResTy =
  case (declaredResTy, writtenResTy) of
    (TcTyCon declaredTyCon declaredArgs, TcTyCon writtenTyCon writtenArgs)
      | declaredTyCon == writtenTyCon,
        length declaredArgs == length writtenArgs,
        Just params <- concat <$> mapM headTyVars declaredArgs,
        distinctTyVars params,
        Just matched <- matchTypes declaredArgs writtenArgs,
        Just indices <- mapM (\param -> (,) param <$> Map.lookup (tvUnique param) matched) params -> do
          (universals, predicates) <- rejigIndices [] indices
          let renaming = Map.fromList (zip (map tvUnique params) (map TcTyVar universals))
          pure (universals, predicates, TcTyCon writtenTyCon (map (applySubst renaming) declaredArgs))
    _ -> pure ([], [], writtenResTy)
  where
    -- The variables of a head argument, from left to right. A head
    -- argument with a quantified or qualified type has no such list.
    headTyVars ty = case ty of
      TcTyVar tyVar -> Just [tyVar]
      TcTyConApp _ kindArgs args -> concat <$> mapM headTyVars (kindArgs <> args)
      TcFunTy argument result -> (<>) <$> headTyVars argument <*> headTyVars result
      TcAppTy function argument -> (<>) <$> headTyVars function <*> headTyVars argument
      TcArrowTy -> Just []
      TcTyLit _ -> Just []
      TcMetaTv _ -> Nothing
      TcForAllTy _ _ -> Nothing
      TcQualTy _ _ -> Nothing
    distinctTyVars tyVars = length (nub (map tvUnique tyVars)) == length tyVars

-- | Walk the written result indices left to right. An index that is a variable
-- no earlier index has claimed becomes the universal variable for that
-- position. Every other index becomes a fresh universal variable and an
-- equality with the written index.
--
-- The fresh variable takes the kind the data type declares for the
-- position, with the type's kind parameters read off the claimed positions.
-- @HRefl :: forall k (a :: k). a :~~: a@ over @data (a :: k1) :~~: (b :: k2)@
-- therefore gets @b :: k2@ rather than @b :: k@, and the kind equality
-- @k2 ~ k@ joins the index equality @b ~ a@, so a match at two different
-- kinds still instantiates the constructor.
--
-- The kind parameters of the data type come before the positions, as in
-- GHC. Thus a kind parameter claims its variable first, and each variable
-- belongs to one kind parameter at most. In @P :: forall k (a :: k). P k a@
-- for @data P j (a :: k)@, the variable @k@ is the kind parameter. The
-- position @j@ gets a fresh universal variable and the equality @j ~ k@.
-- In @E :: forall k (a :: k) (b :: k). E a b@ for @data E (a :: k1) (b ::
-- k2)@, the variable @k@ is @k1@, and @b@ gets the equality @k2 ~ k@.
rejigIndices :: [TyVarId] -> [(TyVarId, TcType)] -> TcM ([TyVarId], [Pred])
rejigIndices initialClaimed indices = do
  -- Read the kind parameters from all claimed indices first. An earlier
  -- index can have a kind that only a later index fixes, as the @[x]@ of
  -- @Zero :: Index (x ': xs) x@ for @data Index :: [x] -> x -> Type@.
  initialKindParams <- foldM claimIndex Map.empty (claimedIndices (map tvUnique initialClaimed) indices)
  go initialKindParams initialKindParams initialClaimed indices
  where
    claimedIndices _ [] = []
    claimedIndices seen ((param, writtenArg) : rest) =
      case writtenArg of
        TcTyVar tyVar
          | tvUnique tyVar `notElem` seen -> (param, tyVar) : claimedIndices (tvUnique tyVar : seen) rest
        _ -> claimedIndices seen rest

    claimIndex kindParams (param, tyVar) = do
      declaredKind <- zonkKind (tvKind param)
      writtenKind <- zonkKind (tvKind tyVar)
      pure $
        if fixesKindParam declaredKind writtenKind || sharesKindVariable kindParams declaredKind writtenKind
          then kindParams
          else claimKindParams kindParams declaredKind writtenKind

    -- The kind of the index gives a kind parameter a variable that another
    -- kind parameter has.
    sharesKindVariable kindParams declaredKind writtenKind =
      not (distinctValues (Map.elems (claimKindParams kindParams declaredKind writtenKind)))
    distinctValues values =
      let uniques = [tvUnique tyVar | TcTyVar tyVar <- values]
       in length (nub uniques) == length uniques

    -- A variable index is the universal variable of its position only if
    -- the variable is not a different kind parameter, and only if the kind
    -- of the index agrees with the claimed kind parameters.
    ownsVariable kindOwners param declaredKind tyVar writtenKind =
      and [owner == tvUnique param | (owner, TcTyVar value) <- Map.toList kindOwners, tvUnique value == tvUnique tyVar]
        && not (fixesKindParam declaredKind writtenKind)
        && not (sharesKindVariable kindOwners declaredKind writtenKind)

    -- A variable index can fix a kind parameter of the data type to a type
    -- that is not a variable. In @IsNot :: C (m :: Method D 'N)@ for @type
    -- C :: forall t. Method D t -> Type@, the kind of @m@ fixes @t@ to
    -- @'N@. The index is then not a universal variable: it gets a fresh
    -- universal variable and equalities, as an index that is not a
    -- variable does. GHC also gives the constructor the equality @t ~ 'N@.
    fixesKindParam declaredKind writtenKind =
      any (not . isTyVarType) (Map.elems (claimKindParams Map.empty declaredKind writtenKind))
    isTyVarType ty =
      case ty of
        TcTyVar _ -> True
        _ -> False

    go _ _ _ [] = pure ([], [])
    go kindOwners kindParams claimed ((param, writtenArg) : rest) = do
      owned <- case writtenArg of
        TcTyVar tyVar -> do
          declaredKind <- zonkKind (tvKind param)
          ownsVariable kindOwners param declaredKind tyVar <$> zonkKind (tvKind tyVar)
        _ -> pure False
      (universal, predicates, kindParams') <- case writtenArg of
        TcTyVar tyVar
          | tvUnique tyVar `notElem` map tvUnique claimed,
            owned -> do
              declaredKind <- zonkKind (tvKind param)
              writtenKind <- zonkKind (tvKind tyVar)
              pure (tyVar, [], claimKindParams kindParams declaredKind writtenKind)
        _ -> do
          declaredKind <- zonkKind (substituteKindParams kindParams (tvKind param))
          -- The kind of a bare poly-kinded index, as @'[]@, has fresh
          -- metas. They are open, so they take the declared kind.
          -- Otherwise, the kind equality keeps a meta that no pass settles.
          openWrittenKind <- tcTypeKind writtenArg >>= zonkKind
          fillWrittenKindMetas declaredKind openWrittenKind
          writtenKind <- zonkKind openWrittenKind
          fresh <- setTyVarKind declaredKind <$> freshSkolemTv (tvName param)
          let kindPredicates = [EqPred declaredKind writtenKind | declaredKind /= writtenKind]
          pure (fresh, kindPredicates <> [EqPred (TcTyVar fresh) writtenArg], kindParams)
      -- A later parameter kind can name this parameter, as the @k@ of
      -- @data T (k :: Type) :: k -> Type@. That kind then names the
      -- universal variable of this position.
      let kindParams''
            | tvUnique universal == tvUnique param = kindParams'
            | otherwise = Map.insert (tvUnique param) (TcTyVar universal) kindParams'
      (universals, restPredicates) <- go kindOwners kindParams'' (universal : claimed) rest
      pure (universal : universals, predicates <> restPredicates)

    -- Bind each open meta of a written kind to the part of the declared
    -- kind at the same position. Different shapes stay as they are, and
    -- the kind equality records them.
    fillWrittenKindMetas declared written =
      case (declared, written) of
        (_, TcMetaTv {}) -> unifyKinds declared written
        (TcTyCon left leftArguments, TcTyCon right rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              zipWithM_ fillWrittenKindMetas leftArguments rightArguments
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) -> do
          fillWrittenKindMetas leftArgument rightArgument
          fillWrittenKindMetas leftResult rightResult
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) -> do
          fillWrittenKindMetas leftFunction rightFunction
          fillWrittenKindMetas leftArgument rightArgument
        _ -> pure ()

    -- A claimed index whose declared kind mentions a kind parameter of the
    -- data type fixes that parameter to the part of the written kind at the
    -- same position. Thus, @p :: k0 -> Type@ in the position of
    -- @(x -> Type)@ fixes @x@ to @k0@.
    claimKindParams kindParams declaredKind writtenKind =
      case (declaredKind, writtenKind) of
        (TcTyVar kindParam, _)
          | tvUnique kindParam `Map.notMember` kindParams -> Map.insert (tvUnique kindParam) writtenKind kindParams
        (TcTyCon left leftArguments, TcTyCon right rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              foldl (\current (declared, written) -> claimKindParams current declared written) kindParams (zip leftArguments rightArguments)
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          claimKindParams (claimKindParams kindParams leftArgument rightArgument) leftResult rightResult
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
          claimKindParams (claimKindParams kindParams leftFunction rightFunction) leftArgument rightArgument
        _ -> kindParams

    substituteKindParams kindParams kind =
      case kind of
        TcTyVar tyVar -> fromMaybe kind (Map.lookup (tvUnique tyVar) kindParams)
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon kindArguments (map (substituteKindParams kindParams) arguments)
        TcFunTy argument result -> TcFunTy (substituteKindParams kindParams argument) (substituteKindParams kindParams result)
        TcAppTy function argument -> TcAppTy (substituteKindParams kindParams function) (substituteKindParams kindParams argument)
        _ -> kind

-- | The type of a constructor field, in the prenex form of a signature.
--
-- A signature has the quantifiers of its result at the front (see
-- 'floatResultQuantifiers'). A field must have the same form, or a
-- binding with the same written type cannot be the field. With @type p
-- :-> q = forall x. R p x -> R q x@, the field @forall u. s :-> u -> r
-- :-> u@ is @forall u x. (forall x. R s x -> R u x) -> R r x -> R u x@,
-- as the signature @f :: s :-> u -> r :-> u@ is.
checkedFieldType :: TvKindEnv -> Type -> TcM TcType
checkedFieldType tvEnv ty = prenexPolytype <$> checkRuntimeType tvEnv ty

-- | Extract argument types from a GadtBody.
gadtBodyArgTypes :: GadtBody -> [Type]
gadtBodyArgTypes (GadtPrefixBody argsWithKinds _) = map (bangType . fst) argsWithKinds
gadtBodyArgTypes (GadtRecordBody fields _) = map bangType (recordBangFields fields)

recordBangFields :: [FieldDecl] -> [BangType]
recordBangFields = concatMap $ \field -> replicate (length (fieldNames field)) (fieldType field)

-- | The first argument is True for the constructor of a newtype.
-- StrictData has no effect on the field of a newtype.
checkedDataConInfos :: Bool -> TyCon -> DataConDecl -> TcM [DataConInfo]
checkedDataConInfos isNewtype tyCon declaration = do
  strictData <- (&& not isNewtype) <$> tcStrictData
  fixities <- getModuleFixities
  let sourceFields = dataConSourceFields declaration
      origin = (tyConPackageId tyCon, tyConModuleName tyCon)
      gadtSyntax = case peelDataConSourceSpan declaration of
        GadtCon {} -> True
        _ -> False
  constructorNames <- dataConNames declaration
  forM constructorNames $ \constructorName ->
    checkedDataConInfo strictData origin (dataConSourceForm fixities declaration constructorName) gadtSyntax sourceFields constructorName

checkedDataConInfo :: Bool -> (PackageId, Text) -> DataConSourceForm -> Bool -> [(Maybe Text, BangType)] -> Text -> TcM DataConInfo
checkedDataConInfo strictData origin@(originPackage, originModule) sourceForm gadtSyntax sourceFields constructorName = do
  maybeBinder <- lookupTermKey (GlobalTerm originPackage originModule constructorName)
  case maybeBinder of
    Just (TcIdBinder (ForAll tyVars predicates constructorType) _) -> do
      let (argumentTypes, resultType) = splitFunctionType constructorType
      visibleTyVars <- lookupConVisibleTyVars (GlobalTerm originPackage originModule constructorName)
      if length sourceFields /= length argumentTypes
        then abortTc ("constructor metadata arity disagrees with checked type for " <> T.unpack constructorName)
        else do
          -- The kind of a variable of the result type can be a kind
          -- meta-variable that has a solution. In @newtype instance F p (a ::
          -- j)@, the kind of @a@ is such a meta-variable, and its solution
          -- is @j@. Thus the result type is zonked: it then names @j@, and
          -- @j@ is a universal variable.
          zonkedResultType <- zonkType resultType
          let mentioned = typesMentionedUniques [zonkedResultType]
              (universalTyVars, existentialTyVars) = partition (`memberTyVar` mentioned) tyVars
          pure
            DataConInfo
              { dciName = constructorName,
                dciOrigin = origin,
                dciUnivTyVars = universalTyVars,
                dciExTyVars = existentialTyVars,
                dciVisibleTyVars = visibleTyVars,
                dciTheta = predicates,
                dciFields = zipWith (checkedFieldInfo strictData) sourceFields argumentTypes,
                dciResTy = resultType,
                dciSourceForm = sourceForm,
                dciGadtSyntax = gadtSyntax
              }
    Just TcMonoIdBinder {} ->
      abortTc ("data constructor has a monomorphic binder: " <> T.unpack constructorName)
    Nothing ->
      missingTypeInfo ("data constructor " <> T.unpack constructorName)

-- | The first argument is True when StrictData applies to the field. Then
-- a field without a tilde is strict, as if it has a bang.
checkedFieldInfo :: Bool -> (Maybe Text, BangType) -> TcType -> DataConFieldInfo
checkedFieldInfo strictData (label, bang) fieldType' =
  DataConFieldInfo
    { dcfiLabel = label,
      dcfiType = fieldType',
      dcfiStrict = strict,
      dcfiBang = bangStrict bang,
      dcfiLazy = bangLazy bang,
      dcfiUnpack = fieldUnpack bang,
      dcfiRep = RepStored fieldType' strict
    }
  where
    strict = bangStrict bang || (strictData && not (bangLazy bang))

fieldUnpack :: BangType -> DataConFieldUnpack
fieldUnpack bang =
  case [unpack | Pragma (PragmaUnpack unpack) _ <- bangPragmas bang] of
    UnpackPragma : _ -> UnpackField
    NoUnpackPragma : _ -> NoUnpackField
    [] -> NoFieldUnpack

-- | The source form of one constructor of a declaration, from the fixity
-- declarations of its module. A constructor in GADT syntax is infix if it is
-- an operator with a fixity declaration and two arguments, as in GHC.
dataConSourceForm :: Map Text OperatorFixity -> DataConDecl -> Text -> DataConSourceForm
dataConSourceForm fixities declaration constructorName =
  case declaration of
    DataConSourceSpan _ inner -> dataConSourceForm fixities inner constructorName
    PrefixCon {} -> PrefixDataCon
    InfixCon {} -> InfixDataCon (fromMaybe defaultOperatorFixity declaredFixity)
    RecordCon {} -> RecordDataCon
    TupleCon _ _ _ Boxed _ -> SyntaxDataCon
    TupleCon _ _ _ Unboxed _ -> UnboxedTupleDataCon
    UnboxedSumCon _ _ _ alternative arity _ -> UnboxedSumDataCon alternative arity
    ListCon {} -> SyntaxDataCon
    GadtCon _ _ _ _ body ->
      case body of
        GadtPrefixBody [_, _] _
          | ":" `T.isPrefixOf` constructorName, Just fixity <- declaredFixity -> InfixDataCon fixity
        GadtPrefixBody {} -> PrefixDataCon
        GadtRecordBody {} -> RecordDataCon
  where
    declaredFixity = Map.lookup constructorName fixities

-- | The fields of the constructors that one declaration makes, each with its
-- label.
dataConSourceFields :: DataConDecl -> [(Maybe Text, BangType)]
dataConSourceFields declaration =
  case declaration of
    DataConSourceSpan _ inner -> dataConSourceFields inner
    PrefixCon _ _ _ _ fields -> map (Nothing,) fields
    InfixCon _ _ _ left _ right -> map (Nothing,) [left, right]
    RecordCon _ _ _ _ fields -> recordSourceFields fields
    TupleCon _ _ _ _ fields -> map (Nothing,) fields
    UnboxedSumCon _ _ _ _ _ field -> [(Nothing, field)]
    ListCon {} -> []
    GadtCon _ _ _ _ body ->
      case body of
        GadtPrefixBody fields _ -> map ((Nothing,) . fst) fields
        GadtRecordBody fields _ -> recordSourceFields fields

recordSourceFields :: [FieldDecl] -> [(Maybe Text, BangType)]
recordSourceFields = concatMap $ \field ->
  [(Just (unqualifiedNameText label), fieldType field) | label <- fieldNames field]

-- | Type-check a declaration, returning binding results for value bindings.
tcDecl :: Decl -> TcM [TcBindingResult]
tcDecl (DeclValue vd) = tcValueDecl vd
tcDecl (DeclSourceSpan _ inner) = tcDecl inner
tcDecl (DeclTc _ inner) = tcDecl inner
tcDecl (DeclError _ inner) = tcDecl inner
tcDecl _ = pure []

-- | Type-check a value declaration.
tcValueDecl :: ValueDecl -> TcM [TcBindingResult]
tcValueDecl (FunctionBind binder matches) = do
  let displayName = renderBinderName binder
  key <- resolvedUnqualifiedTermKey binder
  snd <$> tcFunctionInfer key displayName matches
tcValueDecl (PatternBind _ pat rhs) = case patternBinderName pat of
  -- Bare variable pattern (e.g. @x = 5@, @(.>.) = (++)@): type-check as a
  -- zero-argument function so that the binding gets generalized and registered
  -- in the environment.
  Just (_, displayName) -> do
    case patternBinderSyntaxName pat of
      Just binder -> do
        key <- resolvedUnqualifiedTermKey binder
        snd <$> tcFunctionInfer key displayName [zeroArgMatch (patternSpan pat) rhs]
      Nothing -> abortTc "a named pattern binding does not have binder syntax"
  -- Non-trivial pattern binding: infer the RHS type without generalization.
  Nothing -> do
    key <- patternRhsTermKey pat
    (_rhs', ty) <- tcRhs rhs
    zonkedTy <- zonkType ty
    pure [TcBindingResult key "<pattern>" zonkedTy]

-- | Extract the binder name from a pattern binding's LHS, if it is a bare
-- variable pattern.  Returns @(envName, displayName)@ for simple variable
-- patterns (possibly wrapped in parens or annotations), 'Nothing' for
-- non-trivial patterns like tuples or constructors.
-- The pair has the same order as 'binderBindingName'.
patternBinderSyntaxName :: Pattern -> Maybe UnqualifiedName
patternBinderSyntaxName (PVar n) = Just n
patternBinderSyntaxName (PParen inner) = patternBinderSyntaxName inner
patternBinderSyntaxName (PSourceSpan _ inner) = patternBinderSyntaxName inner
patternBinderSyntaxName (PTc _ inner) = patternBinderSyntaxName inner
patternBinderSyntaxName _ = Nothing

patternBinderName :: Pattern -> Maybe (Text, Text)
patternBinderName pat =
  binderBindingName <$> patternBinderSyntaxName pat

zeroArgMatch :: Maybe SourceSpan -> Rhs Expr -> Match
zeroArgMatch sp rhs =
  Match
    { matchSourceSpan = sourceSpanAnn sp,
      matchArityCast = Nothing,
      matchHeadForm = MatchHeadPrefix,
      matchPats = [],
      matchRhs = rhs
    }

sourceSpanAnn :: Maybe SourceSpan -> SourceSpan
sourceSpanAnn = fromMaybe noSourceSpan

patternSpan :: Pattern -> Maybe SourceSpan
patternSpan pat =
  case pat of
    PSourceSpan ann inner -> knownSourceSpan ann <|> patternSpan inner
    PTc _ inner -> patternSpan inner
    PVar name -> knownSourceSpan (unqualifiedNameSourceSpan name)
    PParen inner -> patternSpan inner
    PAs name _ -> knownSourceSpan (unqualifiedNameSourceSpan name)
    PStrict inner -> patternSpan inner
    PIrrefutable inner -> patternSpan inner
    PCon name _ _ -> nameSpan name
    PInfix _ name _ -> nameSpan name
    _ -> Nothing
  where
    -- The resolver gives a constructor occurrence its span.
    nameSpan name =
      knownSourceSpan (nameSourceSpan name)
        <|> (resolutionSpan =<< nameResolved name)

typeSpan :: Type -> Maybe SourceSpan
typeSpan ty =
  case ty of
    TSourceSpan ann inner ->
      knownSourceSpan ann <|> typeSpan inner
    TParen inner -> typeSpan inner
    TForall _ inner -> typeSpan inner
    TContext _ inner -> typeSpan inner
    TKindSig inner _ -> typeSpan inner
    _ -> Nothing

rhsExprSpan :: Rhs Expr -> Maybe SourceSpan
rhsExprSpan rhs =
  case rhs of
    UnguardedRhs anns _ expr _ -> exprSpan expr <|> knownSourceSpan anns
    GuardedRhss anns _ _ _ -> knownSourceSpan anns

exprSpan :: Expr -> Maybe SourceSpan
exprSpan expr =
  case expr of
    ESourceSpan ann inner ->
      knownSourceSpan ann <|> exprSpan inner
    EParen inner -> exprSpan inner
    EPragma _ inner -> exprSpan inner
    ETypeSig inner _ -> exprSpan inner
    _ -> Nothing

-- | Type-check a list of matches (equations for a function binding).
--
-- All equations must have the same number of patterns and produce
-- a consistent function type. We infer the type from each equation
-- and unify them.
tcMatches :: [Match] -> TcM ([Match], TcType, WantedConstraints)
tcMatches [] = do
  ty <- freshMetaTv
  pure ([], ty, mempty)
tcMatches matches@(m0 : _) = do
  let nArgs = length (matchPats m0)
  if nArgs == 0
    then do
      -- No patterns: just infer the RHS of the first match.
      (rhs0, ty0, cts0) <- inferRhsExpr (matchRhs m0)
      restResults <- mapM (unifyMatchRhs ty0) (drop 1 matches)
      let firstMatch = m0 {matchRhs = rhs0}
          restMatches = map fst restResults
          restCts = foldMap snd restResults
      pure (firstMatch : restMatches, ty0, cts0 <> restCts)
    else do
      -- Create fresh meta-variables for the argument types and result type.
      argTys <- mapM (const freshMetaTv) [1 .. nArgs]
      resTy <- freshMetaTv
      -- Process each equation.
      results <- mapM (tcMatchEquation Nothing argTys resTy) matches
      let funTy = foldr TcFunTy resTy argTys
      pure (map fst results, funTy, foldMap snd results)

-- | Type-check a single match equation against expected arg/result types.
-- Returns flat wanted constraints and implication constraints.
tcMatchEquation :: Maybe TypeOrigin -> [TcType] -> TcType -> Match -> TcM (Match, WantedConstraints)
tcMatchEquation expectedOrigin argTys resTy match = pushTcLevel $ do
  -- The equation is a branch, as a case alternative is. It has a level of
  -- its own, and its implication has that level. The argument types and
  -- the result type belong to the enclosing scope.
  let pats = matchPats match
      sp = knownSourceSpan (matchSourceSpan match)
  patCheck <- checkFunctionPatterns sp (zip pats argTys)
  -- Infer the RHS under the extended environment.
  (rhs', rhsTy, rhsCts) <- withPatternScope patCheck (checkRhs resTy (matchRhs match))
  -- RHS type must match the expected result type.
  ev <- freshEvVar
  let rhsSp = rhsExprSpan (matchRhs match) <|> sp
      resCt =
        mkWantedEqCt
          TypeTrace
            { typeTraceType = rhsTy,
              typeTraceRole = ActualType,
              typeTraceOrigin = ExpressionTypeOrigin rhsSp
            }
          TypeTrace
            { typeTraceType = resTy,
              typeTraceRole = ExpectedType,
              typeTraceOrigin = fromMaybe (ConstraintTypeOrigin (AppOrigin sp)) expectedOrigin
            }
          ev
          (AppOrigin rhsSp)
          rhsSp
  let pats' = map (annotatePatternBindings (pcBindings patCheck)) (pcPatterns patCheck)
      givenCts = pcGivenCts patCheck
      bodyWanteds = pcWantedCts patCheck <> rhsCts <> simpleWanted resCt
  if null givenCts && null (pcSkolems patCheck)
    then -- No constructor-local type variables or givens: keep flat wanteds.
      pure (match {matchPats = pats', matchRhs = annotateRhsCast resTy ev rhs'}, simpleWanteds (pcScrutineeCts patCheck) <> bodyWanteds)
    else do
      -- GADT givens: wrap body wanteds in an implication.
      level <- getTcLevel
      let impl =
            Implication
              { implLevel = level,
                implSkolems = pcSkolems patCheck,
                implGivens = givenCts,
                implWanted = bodyWanteds,
                implStatus = Unsolved,
                implSpan = sp
              }
      -- The scrutinee equalities stay outside the implication (see
      -- 'pcScrutineeCts').
      pure (match {matchPats = pats', matchRhs = annotateRhsCast resTy ev rhs'}, simpleWanteds (pcScrutineeCts patCheck) <> implicationWanteds [impl])

-- | Unify an additional match equation's RHS with the expected type.
unifyMatchRhs :: TcType -> Match -> TcM (Match, WantedConstraints)
unifyMatchRhs expectedTy match = do
  (rhs', rhsTy, rhsCts) <- inferRhsExpr (matchRhs match)
  ev <- freshEvVar
  let sp = knownSourceSpan (matchSourceSpan match)
      rhsSp = rhsExprSpan (matchRhs match) <|> sp
      eqCt =
        mkWantedEqCt
          TypeTrace
            { typeTraceType = rhsTy,
              typeTraceRole = ActualType,
              typeTraceOrigin = ExpressionTypeOrigin rhsSp
            }
          TypeTrace
            { typeTraceType = expectedTy,
              typeTraceRole = ExpectedType,
              typeTraceOrigin = ConstraintTypeOrigin (AppOrigin sp)
            }
          ev
          (AppOrigin rhsSp)
          rhsSp
  pure (match {matchRhs = rhs'}, rhsCts <> simpleWanted eqCt)

-- | Infer the type of a right-hand side expression.
inferRhsExpr :: Rhs Expr -> TcM (Rhs Expr, TcType, WantedConstraints)
inferRhsExpr = inferRhsWithLocals inferExpr

-- | Type-check a right-hand side (solving constraints immediately).
tcRhs :: Rhs Expr -> TcM (Rhs Expr, TcType)
tcRhs rhs = do
  (rhs', ty, cts) <- inferRhsWithLocals inferExpr rhs
  _ <- solveWanteds cts
  pure (rhs', ty)

-- | Render an unqualified name for display.
-- Operators (NameVarSym, NameConSym) are wrapped in parentheses.
renderBinderName :: UnqualifiedName -> Text
renderBinderName uname =
  case unqualifiedNameType uname of
    NameVarSym -> "(" <> unqualifiedNameText uname <> ")"
    NameConSym -> "(" <> unqualifiedNameText uname <> ")"
    _ -> unqualifiedNameText uname
