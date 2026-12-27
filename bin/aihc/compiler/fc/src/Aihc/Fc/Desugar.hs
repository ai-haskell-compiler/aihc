{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Convert a checked module into System FC types, axioms, and values.
module Aihc.Fc.Desugar
  ( desugarModuleFc,
    desugarModuleFcWith,
    DesugarFacts (..),
    FactIndex,
    factIndex,
    DesugarConfig (..),
    RuntimeErrorFunctions (..),
    noRuntimeErrorFunctions,
    withBuiltinRuntimeErrors,
    withIgnoredAsserts,
    moduleDesugarConfig,
    resolvedModuleOrigin,
    allPublicDesugarConfig,
    FcDesugarResult (..),
  )
where

import Aihc.Fc.Canonical (canonicalForeignCalls)
import Aihc.Fc.Convert
import Aihc.Fc.Coverage (CoverageModule)
import Aihc.Fc.Desugar.Value (PreparedValueInterface, RuntimeErrorFunctions (..), ValueFacts (..), desugarValues, noRuntimeErrorFunctions, joinSourceLocations, prepareValueInterface, spanSourceLocation)
import Aihc.Fc.Imports (emptyImports, importsForProgramLookup, pruneImports)
import Aihc.Fc.Name
import Aihc.Fc.Normalize (normalizeProgram)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgramWithTidiedImports, tidyTypeEnv)
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Fc.Wired (equalityRep, typeConstructor, wiredGhcTypes)
import Aihc.Resolve (Builtins, Entity (..), GlobalName (..), ModuleExports, ModuleSource, Package (..), PackageId (..), ResolutionNamespace (..), builtinTermName, exportedLocalNames)
import Aihc.Tc
  ( AssociatedTypeInfo (..),
    ClassInfo (..),
    DataConFieldInfo (..),
    DataConInfo (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    InstanceInfo (..),
    TcBindingResult (..),
    TcInterface (..),
    TyConFlavor (..),
    TyConInfo (..),
    TypeFamilyInstanceInfo (..),
    defaultMethodName,
    emptyTcInterface,
    repLeaves,
    tcInterfaceClasses,
    tcInterfaceDataFamilyInstances,
    tcInterfaceDataTypes,
    tcInterfaceInstances,
    tcInterfaceTerms,
    tcInterfaceTyCons,
    tcInterfaceTypeFamilyInstances,
    tcModuleDiagnostics,
    tcModuleSuccess,
    typeFamilyAxiomKey,
    unpackableConstructor,
  )
import Aihc.Tc.Annotations (TcInstanceAnnotation (..), TcModuleIdentity (..))
import Aihc.Tc.Env (DataConSourceForm (..), TypeSynonymInfo (..))
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Syntax
  ( DataDecl (..),
    Module (..),
    TypeFamilyDecl (..),
    TypeSynDecl (..),
    binderHeadName,
    binderHeadParams,
    peelDeclSourceSpan,
    tyVarBinderName,
    unqualifiedNameText,
  )
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types
  ( Pred (..),
    TcAxiomKey (..),
    TcKinds,
    TcType (..),
    TyVarId,
    TypeScheme (..),
    Unique (..),
    defaultMethodWorkerScheme,
    familyEquationRightKindWith,
    isEqualityTyCon,
    tvUnique,
    tyConKey,
    tyConModuleName,
    tyConName,
    tyConNamespace,
    tyConPackageId,
    typeKind,
    typeSchemeBody,
    TelescopeParam (..),
    kindTelescope,
    telescopeArguments,
    isKindSchemePred,
    visibleDependentBinders,
    pattern BoxedRep,
    pattern KConstraint,
    pattern KFun,
    pattern KTYPE,
  )
import Control.Applicative ((<|>))
import Data.IntSet qualified as IntSet
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data FcDesugarResult = FcDesugarResult
  { dsProgram :: !Program,
    dsSuccess :: !Bool,
    dsErrors :: ![String],
    -- | The tick boxes of the module, when the configuration asks for
    -- coverage. See "Aihc.Fc.Coverage".
    dsCoverage :: !(Maybe CoverageModule)
  }
  deriving (Show)

data DesugarConfig = DesugarConfig
  { primPackageId :: PackageId,
    -- | The kind vocabulary of the compiler that checked these modules.
    desugarKinds :: TcKinds,
    -- | The visible top-level names of the module, as
    -- 'Aihc.Resolve.exportedLocalNames' gives them. A name outside the set
    -- is private, so no other module can name it and the backend need not
    -- give it a symbol.
    exportedNames :: !(Maybe (Set (ResolutionNamespace, Text))),
    -- | The functions that a failed pattern match and a failed record
    -- selection call. Without them, such a failure stops the program.
    runtimeErrorFunctions :: !RuntimeErrorFunctions,
    -- | With a name, the desugarer puts tick boxes in the values of the
    -- module, and the name is the name of the module in the @.tix@ file.
    -- See "Aihc.Fc.Coverage".
    desugarCoverage :: !(Maybe Text),
    -- | With a name, the desugarer removes each use of this @assert@
    -- function, as GHC does with @-fignore-asserts@. A use @assert c x@
    -- then gives @x@, and the program does not examine @c@.
    ignoredAssertFunction :: !(Maybe GlobalName)
  }
  deriving (Show)

-- | Take the run-time error functions from the builtins of the unit. A
-- module that cannot see @Control.Exception.Base@, such as a low module of
-- the base package, does not get them.
withBuiltinRuntimeErrors :: Builtins -> DesugarConfig -> DesugarConfig
withBuiltinRuntimeErrors scope config =
  config
    { runtimeErrorFunctions =
        RuntimeErrorFunctions
          { patternErrorFunction = errorFunction "patError",
            recordSelectorErrorFunction = errorFunction "recSelError",
            recordConstructionErrorFunction = errorFunction "recConError"
          }
    }
  where
    errorFunction name =
      case builtinTermName name scope of
        Just global
          | isExceptionBaseModule (globalNameModule global) -> Just global
        _ -> Nothing

-- | Remove each use of @assert@ of @Control.Exception.Base@ from the
-- builtins of the unit. A module that cannot see that module cannot use
-- its @assert@, so the configuration does not change.
withIgnoredAsserts :: Builtins -> DesugarConfig -> DesugarConfig
withIgnoredAsserts scope config =
  case builtinTermName "assert" scope of
    Just global
      | isExceptionBaseModule (globalNameModule global) -> config {ignoredAssertFunction = Just global}
    _ -> config

-- | True for the module that defines the runtime error functions and
-- @assert@. The code of @Control.Exception.Base@ is in the hidden module
-- with the name of GHC's @ghc-internal@, and the public module re-exports it.
isExceptionBaseModule :: Text -> Bool
isExceptionBaseModule moduleName =
  moduleName == "Control.Exception.Base" || moduleName == "GHC.Internal.Control.Exception.Base"

-- | The desugaring configuration of one module, with the visibility of its
-- top-level names taken from the resolver export scope. A module that the
-- scope map does not mention keeps every name public.
moduleDesugarConfig :: TcKinds -> PackageId -> Package -> Text -> ModuleExports -> DesugarConfig
moduleDesugarConfig kinds prim package moduleName' exports =
  DesugarConfig
    { primPackageId = prim,
      desugarKinds = kinds,
      exportedNames = Set.union (compilerVisibleNames moduleName') <$> exportedLocalNames package moduleName' exports,
      runtimeErrorFunctions = noRuntimeErrorFunctions,
      desugarCoverage = Nothing,
      ignoredAssertFunction = Nothing
    }

-- | The configuration of a caller that knows of no export list, and so
-- keeps every top-level name public.
allPublicDesugarConfig :: TcKinds -> PackageId -> DesugarConfig
allPublicDesugarConfig kinds prim =
  DesugarConfig {primPackageId = prim, desugarKinds = kinds, exportedNames = Nothing, runtimeErrorFunctions = noRuntimeErrorFunctions, desugarCoverage = Nothing, ignoredAssertFunction = Nothing}

-- | The names of one module that the compiler builds references to on its
-- own, from whatever module it is desugaring, and that the export list of
-- the module therefore cannot hide.
--
-- @Type.Reflection@ keeps the representation of @TypeRep@ out of its export
-- list, yet 'Aihc.Fc.Desugar.Value.desugarTypeRepresentation' builds one for
-- every derived @Typeable@ instance, so the constructor belongs to the
-- interface of the module whatever the list says. This is the whole of the
-- set, not an excerpt: every other name that the Typeable and literal
-- machinery reaches for is one that its own module already exports.
--
-- Getting this wrong is quiet. A name that belongs here and is missing
-- becomes an undefined symbol at link time, not a compiler diagnostic.
compilerVisibleNames :: Text -> Set (ResolutionNamespace, Text)
compilerVisibleNames moduleName'
  | moduleName' `elem` ["Type.Reflection", "Type.Reflection.Internal"] = Set.singleton (ResolutionNamespaceTerm, "TypeRep")
  | otherwise = Set.empty

data HeaderSource
  = HeaderTerm !(Entity, TypeScheme)
  | HeaderTyCon !TyConInfo
  | HeaderDataType !DataTypeInfo
  | HeaderClass !ClassInfo
  | HeaderDataCon !DataConInfo
  | HeaderSynonym !TyConInfo
  | HeaderNewtype !DataTypeInfo
  | HeaderInstance !InstanceInfo
  | -- | A term that the desugarer makes, such as a default method worker
    -- or a constructor wrapper.
    HeaderGenerated !Name !TypeScheme
  | HeaderFamilyEquation !TypeFamilyInstanceInfo
  | -- | A type family with its known equations. The equations come with
    -- the family, so a use of the family can reduce its applications.
    HeaderFamily !TyConInfo ![TypeFamilyInstanceInfo]
  | HeaderDataFamily !DataFamilyInstanceInfo

withConversionContext :: String -> Either String a -> Either String a
withConversionContext context =
  either (Left . ((context <> ": ") <>)) Right

-- | The prepared facts of one interface: the tables that the desugarer
-- reads. Each field is lazy, so a table that no lookup reads is not made.
--
-- The driver makes one index for the facts of each module, and all units
-- that can see the module share it.
data FactIndex = FactIndex
  { ixKindSchemes :: Map.Map GlobalName TypeScheme,
    ixClassTyCons :: Set.Set GlobalName,
    ixSynonymTyCons :: Set.Set GlobalName,
    ixDataTypes :: Map.Map GlobalName DataTypeInfo,
    ixTyCons :: Map.Map GlobalName TyConInfo,
    ixClasses :: Map.Map GlobalName ClassInfo,
    ixTypeFamilyInstances :: Map.Map TcAxiomKey TypeFamilyInstanceInfo,
    -- | The equations of each type family, by the identity of the family.
    ixFamilyEquations :: Map.Map GlobalName [TypeFamilyInstanceInfo],
    ixBindings :: Map.Map Entity TcBindingResult,
    ixHeaders :: Map.Map Name HeaderSource,
    ixValues :: PreparedValueInterface
  }

-- | The index of the facts of one interface.
factIndex :: TcKinds -> PackageId -> TcInterface -> FactIndex
factIndex kinds primPackage interface =
  FactIndex
    { -- Keep imported kind schemes lazy until conversion needs them.
      ixKindSchemes = LazyMap.fromList [(tyConKey (tciTyCon info), tciKindScheme info) | info <- tcInterfaceTyCons interface],
      ixClassTyCons = classTyCons,
      ixSynonymTyCons = synonymTyCons,
      ixDataTypes = Map.fromList [(dataTypeSourceKey info, info) | info <- tcInterfaceDataTypes interface],
      ixTyCons = Map.fromList [(tyConSourceKey info, info) | info <- tcInterfaceTyCons interface],
      ixClasses = Map.fromList [(classSourceKey info, info) | info <- tcInterfaceClasses interface],
      ixTypeFamilyInstances = Map.fromList [(typeFamilyAxiomKey info, info) | info <- tcInterfaceTypeFamilyInstances interface],
      ixFamilyEquations =
        Map.fromListWith
          (flip (<>))
          [ (tyConKey family, [info])
          | info <- tcInterfaceTypeFamilyInstances interface,
            Just family <- [equationFamily (tfiiLeft info)]
          ],
      ixBindings = bindingsFromInterface interface,
      ixHeaders = headerIndex nameEnv interface,
      ixValues = prepareValueInterface interface
    }
  where
    -- A family with no visible binder, as @Sing \@k@, has a bare kinded
    -- left side: @Sing \@(k1 ~> k2) = SLambda@.
    equationFamily left =
      case left of
        TcTyCon family _ -> Just family
        TcKindedTyCon family _ -> Just family
        _ -> Nothing
    classTyCons = Set.fromList (map (tyConKey . ciTyCon) (tcInterfaceClasses interface))
    synonymTyCons = Set.fromList [tyConKey (tciTyCon info) | info <- tcInterfaceTyCons interface, tciFlavor info == SynonymTyCon]
    -- The name of a type constructor of this interface depends only on
    -- the classes and the synonyms of this interface.
    nameEnv =
      withClassTyConTest (`Set.member` classTyCons) $
        withSynonymTyConTest (`Set.member` synonymTyCons) (emptyConvertEnv kinds primPackage)

-- | The facts that a module can use, without a merge: those of its unit,
-- those of each imported module by the module of their origin, and extra
-- facts that the origin does not find.
--
-- A lookup reads the facts of the unit first, then the facts of the module
-- that the key names, then the extra facts.
data DesugarFacts = DesugarFacts
  { desugarFactsLocal :: FactIndex,
    desugarFactsModules :: Map.Map (Text, PackageId) FactIndex,
    desugarFactsExtra :: FactIndex
  }

-- | The facts of one interface. Each lookup reads that interface.
singleDesugarFacts :: TcKinds -> PackageId -> TcInterface -> DesugarFacts
singleDesugarFacts kinds primPackage interface =
  DesugarFacts (factIndex kinds primPackage interface) Map.empty (factIndex kinds primPackage emptyTcInterface)

-- | Find a fact: in the unit, then in the module of the origin, then in
-- the extra facts.
findFact :: (FactIndex -> Maybe value) -> Maybe (PackageId, Text) -> DesugarFacts -> Maybe value
findFact select origin facts =
  select (desugarFactsLocal facts)
    <|> (origin >>= \(package, moduleName') -> Map.lookup (moduleName', package) (desugarFactsModules facts) >>= select)
    <|> select (desugarFactsExtra facts)

globalNameOrigin :: GlobalName -> Maybe (PackageId, Text)
globalNameOrigin global = Just (globalNamePackage global, globalNameModule global)

fcNameOrigin :: Name -> Maybe (PackageId, Text)
fcNameOrigin name =
  case nameOrigin name of
    OriginTop package moduleName' -> Just (package, moduleName')
    _ -> Nothing

entityFactOrigin :: Entity -> Maybe (PackageId, Text)
entityFactOrigin key =
  case key of
    GlobalTerm package moduleName' _ -> Just (package, moduleName')
    _ -> Nothing

factsBinding :: DesugarFacts -> Entity -> Maybe TcBindingResult
factsBinding facts key = findFact (Map.lookup key . ixBindings) (entityFactOrigin key) facts

-- | The equations of a type family in each visible module, in the order
-- of their axiom keys.
factsFamilyEquations :: DesugarFacts -> GlobalName -> [TypeFamilyInstanceInfo]
factsFamilyEquations facts family =
  Map.elems
    ( Map.fromList
        [ (typeFamilyAxiomKey info, info)
        | index <- desugarFactsLocal facts : desugarFactsExtra facts : Map.elems (desugarFactsModules facts),
          info <- Map.findWithDefault [] family (ixFamilyEquations index)
        ]
    )

factsConvertEnv :: DesugarConfig -> DesugarFacts -> ConvertEnv
factsConvertEnv config facts =
  withKindLookup
    (\key -> findFact (Map.lookup key . ixKindSchemes) (globalNameOrigin key) facts)
    ( withClassTyConTest
        (member ixClassTyCons)
        ( withSynonymTyConTest
            (member ixSynonymTyCons)
            (withExportedNames (exportedNames config) (emptyConvertEnv (desugarKinds config) (primPackageId config)))
        )
    )
  where
    member select key =
      isJust (findFact (\index -> if Set.member key (select index) then Just () else Nothing) (globalNameOrigin key) facts)

convertTyConHeader :: ConvertEnv -> TyConInfo -> Either String (Name, Type)
convertTyConHeader env info = do
  converted <- convertKindScheme env (tciKindScheme info)
  pure (tyConNameFc env (tciTyCon info), converted)

convertTermHeader :: ConvertEnv -> (Entity, TypeScheme) -> Either String (Maybe (Name, Type))
convertTermHeader env (key, scheme) =
  case key of
    EntityGlobal global -> do
      let moduleName' = globalNameModule global
          identifier = globalNameText global
      converted <-
        either
          (\message -> Left (T.unpack moduleName' <> "." <> T.unpack identifier <> ": " <> message))
          Right
          (convertTypeScheme env scheme)
      pure (Just (Name identifier SortValue (OriginTop (globalNamePackage global) moduleName'), converted))
    EntityLocal {} -> pure Nothing
    EntitySyntax -> pure Nothing

convertInstanceHeader :: ConvertEnv -> InstanceInfo -> Either String (Name, Type)
convertInstanceHeader env info = do
  converted <- convertType env (iiDictType info)
  let (package, moduleName') = iiDictOrigin info
  pure (Name (iiDictName info) SortValue (OriginTop (PackageId package) moduleName'), converted)

convertKindScheme :: ConvertEnv -> TypeScheme -> Either String Type
convertKindScheme env scheme@(ForAll tyVars predicates body) = do
  -- A visible dependent binder takes its argument at its position, as a
  -- binder of the kind there, and not as an arrow. Its mark is not
  -- evidence.
  -- The kind gives the parameters in the order of 'kindTelescope'. The
  -- kind variables before the first visible argument come first.
  let dependent = visibleDependentBinders scheme
      bindersEnv = withTyVars tyVars env
      (leading, telescope) = span isKind (kindTelescope scheme)
      isKind parameter = case parameter of
        TelescopeKind _ -> True
        TelescopeVisible _ -> False
  convertedPredicates <- mapM (convertPred bindersEnv) (filter (not . isKindSchemePred) predicates)
  binders <- mapM (tyVarBinder bindersEnv) [variable | TelescopeKind variable <- leading]
  convertedBody <- telescopeKind bindersEnv dependent telescope body
  pure (foldr TyForAll (evidenceArrows bindersEnv body convertedPredicates convertedBody) binders)

-- | Convert a kind with the parameters that its arrows and its kind
-- variables give, in the order of 'kindTelescope'.
telescopeKind :: ConvertEnv -> [(Int, TyVarId)] -> [TelescopeParam] -> TcType -> Either String Type
telescopeKind bindersEnv dependent parameters kind =
  case (parameters, kind) of
    ([], _) -> convertKind bindersEnv kind
    (TelescopeKind variable : rest, _) -> do
      converted <- tyVarBinder bindersEnv variable
      TyForAll converted <$> telescopeKind bindersEnv dependent rest kind
    (TelescopeVisible position : rest, KFun argument result)
      | Just binder <- lookup position dependent -> do
          converted <- tyVarBinder bindersEnv binder
          TyForAll converted <$> telescopeKind bindersEnv dependent rest result
      | otherwise -> do
          argument' <- convertKind bindersEnv argument
          funType bindersEnv argument' <$> telescopeKind bindersEnv dependent rest result
    _ -> convertKind bindersEnv kind

convertTypeScheme :: ConvertEnv -> TypeScheme -> Either String Type
convertTypeScheme env (ForAll tyVars predicates body) = do
  let bindersEnv = withTyVars tyVars env
  binders <- mapM (tyVarBinder bindersEnv) tyVars
  convertedPredicates <- mapM (convertPred bindersEnv) predicates
  convertedBody <- convertType bindersEnv body
  pure (foldr TyForAll (evidenceArrows bindersEnv body convertedPredicates convertedBody) binders)

desugarModuleFc :: DesugarConfig -> [TcBindingResult] -> TcInterface -> Module -> FcDesugarResult
desugarModuleFc config bindings interface =
  desugarModuleFcWith config bindings (singleDesugarFacts (desugarKinds config) (primPackageId config) interface)

-- | Desugar a module with the facts of its unit and of the imported
-- modules, by the module of their origin.
desugarModuleFcWith :: DesugarConfig -> [TcBindingResult] -> DesugarFacts -> Module -> FcDesugarResult
desugarModuleFcWith config bindings interface checked =
  if not (tcModuleSuccess checked)
    then failedDesugar (map show (tcModuleDiagnostics checked))
    else case desugarFromInterface config bindings interface checked of
      Left message -> failedDesugar [message]
      Right (program, coverage) ->
        FcDesugarResult
          { dsProgram = program,
            dsSuccess = True,
            dsErrors = [],
            dsCoverage = coverage
          }

desugarFromInterface :: DesugarConfig -> [TcBindingResult] -> DesugarFacts -> Module -> Either String (Program, Maybe CoverageModule)
desugarFromInterface config moduleBindings facts checked = do
  let convertEnv = factsConvertEnv config facts
      (packageId, currentModule) = resolvedModuleOrigin checked
      moduleOrigin = (packageId, currentModule)
      -- The declarations of the module are facts of its unit.
      local = desugarFactsLocal facts
      dataTypes = ixDataTypes local
      tyCons = ixTyCons local
      classes = ixClasses local
      typeFamilyInstances = ixTypeFamilyInstances local
      localBindings = localBindingMap moduleBindings
      bindings key = Map.lookup key localBindings <|> factsBinding facts key
      valueFacts = ValueFacts (ixValues local) (Map.map ixValues (desugarFactsModules facts)) (ixValues (desugarFactsExtra facts))
  typeDecls <-
    concat
      <$> mapM
        (dsDecl convertEnv packageId currentModule dataTypes tyCons classes typeFamilyInstances bindings)
        (Syn.moduleDecls checked)
  let typeEnv = TypeOf.typeEnvFromProgram (cePrimPackage convertEnv) (Program emptyImports typeDecls Map.empty)
  (valueDecls, coverage) <- desugarValues (runtimeErrorFunctions config) (ignoredAssertFunction config) (desugarCoverage config) convertEnv typeEnv moduleBindings valueFacts moduleOrigin checked
  let decls = typeDecls <> valueDecls
      baseProgram = Program emptyImports decls Map.empty
  imports <-
    importsForProgramLookup
      (primPackageId config)
      (lookupHeader convertEnv bindings facts)
      baseProgram
  -- Normalization drops a binding nothing uses, and with it the last use of
  -- an import, so the imports are pruned after it.
  let normalized = pruneImports (normalizeProgram (primPackageId config) (Program imports decls (sourceLocations moduleOrigin (Syn.moduleSource checked) (Syn.moduleDecls checked))))
  pure (canonicalForeignCalls (tidyProgramWithTidiedImports normalized), coverage)

headerIndex :: ConvertEnv -> TcInterface -> Map.Map Name HeaderSource
headerIndex convertEnv interface =
  Map.fromList
    ( termFacts
        <> tyConFacts
        <> dataTypeFacts
        <> synonymFacts
        <> classFacts
        <> dataConFacts
        <> newtypeFacts
        <> instanceFacts
        <> defaultMethodFacts
        <> wrapperFacts
        <> familyFacts
        <> dataFamilyFacts
    )
  where
    termFacts =
      [ (Name identifier SortValue (OriginTop package moduleName'), HeaderTerm (key, scheme))
      | (key@(GlobalTerm package moduleName' identifier), scheme) <- tcInterfaceTerms interface,
        Set.notMember key familyConstructorKeys
      ]
    familyConstructorKeys =
      Set.fromList
        [ GlobalTerm (tyConPackageId tyCon) (tyConModuleName tyCon) constructorName
        | info <- tcInterfaceDataFamilyInstances interface,
          let tyCon = dfiiRepresentationTyCon info,
          constructorName <- dfiiConstructorNames info
        ]
    tyConFacts =
      [ (tyConNameFc convertEnv (tciTyCon info), tyConHeader info)
      | info <- tcInterfaceTyCons interface,
        tciFlavor info `notElem` [SynonymTyCon, ClassTyCon]
      ]
    -- The lookup of the header adds the equations, because each visible
    -- module can have equations of the family.
    tyConHeader info
      | tciFlavor info == TypeFamilyTyCon = HeaderFamily info []
      | otherwise = HeaderTyCon info
    dataTypeFacts =
      [ (tyConNameFc convertEnv (dtiTyCon info), HeaderDataType info)
      | info <- tcInterfaceDataTypes interface,
        dtiFlavor info == DataTyCon
      ]
    synonymFacts =
      [ (Name (tciName info) SortSynonym (OriginTop (tyConPackageId (tciTyCon info)) (tyConModuleName (tciTyCon info))), HeaderSynonym info)
      | info <- tcInterfaceTyCons interface,
        tciFlavor info == SynonymTyCon
      ]
    classFacts =
      concat
        [ [ (classDictTypeName (ciTyCon info), HeaderClass info),
            (classDictConName (ciTyCon info), HeaderClass info),
            (classDictAxiomName (ciTyCon info), HeaderClass info)
          ]
        | info <- tcInterfaceClasses interface
        ]
    dataConFacts =
      [ (Name (dciName constructor) SortDataConstructor (OriginTop package moduleName'), HeaderDataCon constructor)
      | dataType <- tcInterfaceDataTypes interface,
        constructor <- dtiConstructors dataType,
        let (package, moduleName') = dciOrigin constructor
      ]
    newtypeFacts =
      concat
        [ [ (tyConNameFc convertEnv (dtiTyCon info), HeaderNewtype info),
            (Name ("$ax$" <> dtiName info) SortAxiom (OriginTop (tyConPackageId (dtiTyCon info)) (tyConModuleName (dtiTyCon info))), HeaderNewtype info)
          ]
        | info <- tcInterfaceDataTypes interface,
          dtiFlavor info == NewtypeTyCon
        ]
    instanceFacts =
      [ (Name (iiDictName info) SortValue (OriginTop (PackageId package) moduleName'), HeaderInstance info)
      | info <- tcInterfaceInstances interface,
        let (package, moduleName') = iiDictOrigin info
      ]
    defaultMethodFacts =
      [ (workerName, HeaderGenerated workerName workerScheme)
      | info <- tcInterfaceClasses interface,
        Just (package, moduleName') <- [ciOrigin info],
        methodName <- ciDefaultMethods info,
        Just methodScheme <- [lookup methodName (ciMethods info)],
        let workerName = Name (defaultMethodName methodName) SortValue (OriginTop (PackageId package) moduleName')
            workerScheme = maybe methodScheme (defaultMethodWorkerScheme methodScheme) (lookup methodName (ciDefaultSignatures info))
      ]
    -- The wrapper of a constructor has the checked type of the constructor.
    -- Only a constructor that needs a wrapper has one, but a header for
    -- another name is not used.
    wrapperFacts =
      [ (constructorWrapperName constructor, HeaderGenerated (constructorWrapperName constructor) scheme)
      | dataType <- tcInterfaceDataTypes interface,
        dtiFlavor dataType == DataTyCon,
        info <- dtiConstructors dataType,
        let (package, moduleName') = dciOrigin info
            constructor = Name (dciName info) SortDataConstructor (OriginTop package moduleName'),
        Just scheme <- [Map.lookup (GlobalTerm package moduleName' (dciName info)) interfaceTerms]
      ]
    interfaceTerms = Map.fromList (tcInterfaceTerms interface)
    familyFacts =
      [ (lookupAxiomName (typeFamilyAxiomKey info), HeaderFamilyEquation info)
      | info <- tcInterfaceTypeFamilyInstances interface
      ]
    dataFamilyFacts =
      concat
        [ (Name (dfiiAxiomName info) SortAxiom origin, HeaderDataFamily info)
            : (Name ("$ax$" <> T.drop 1 (tyConName tyCon)) SortAxiom origin, HeaderDataFamily info)
            : (tyConNameFc convertEnv tyCon, HeaderDataFamily info)
            : [ (Name constructorName SortDataConstructor origin, HeaderDataFamily info)
              | constructorName <- dfiiConstructorNames info
              ]
        | info <- tcInterfaceDataFamilyInstances interface,
          let tyCon = dfiiRepresentationTyCon info
              origin = OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)
        ]

lookupHeader :: ConvertEnv -> (Entity -> Maybe TcBindingResult) -> DesugarFacts -> Name -> Either String (Maybe TypeOf.TypeEnv)
lookupHeader convertEnv bindings facts name =
  case findFact (Map.lookup name . ixHeaders) (fcNameOrigin name) facts of
    Nothing -> Right Nothing
    Just (HeaderFamily info _) -> Just . tidyTypeEnv <$> convertHeader convertEnv bindings (HeaderFamily info (factsFamilyEquations facts (tyConKey (tciTyCon info))))
    Just source -> Just . tidyTypeEnv <$> convertHeader convertEnv bindings source

convertHeader :: ConvertEnv -> (Entity -> Maybe TcBindingResult) -> HeaderSource -> Either String TypeOf.TypeEnv
convertHeader convertEnv bindings source =
  case source of
    HeaderTerm keyScheme -> do
      converted <- convertTermHeader convertEnv keyScheme
      case converted of
        Nothing -> Right (TypeOf.emptyTypeEnv (cePrimPackage convertEnv))
        Just (headerName, headerType') -> Right (headerOnly (cePrimPackage convertEnv) headerName headerType')
    HeaderTyCon info -> do
      (headerName, headerType') <- convertTyConHeader convertEnv info
      Right (headerOnly (cePrimPackage convertEnv) headerName headerType')
    HeaderDataType info -> do
      -- A type can have hundreds of constructors, and a module names a few of
      -- them. The type gives only their names, and the lookup of a
      -- constructor converts its type.
      headers <- declsEnv convertEnv . (: []) =<< convertDataType convertEnv info {dtiConstructors = []}
      let constructorNames =
            [ Name (dciName constructor) SortDataConstructor (OriginTop package moduleName')
            | constructor <- dtiConstructors info,
              let (package, moduleName') = dciOrigin constructor
            ]
      Right headers {TypeOf.teDataCons = Map.fromList [(tyConNameFc convertEnv (dtiTyCon info), constructorNames) | not (null constructorNames)]}
    HeaderClass info ->
      declsEnv convertEnv =<< convertClass convertEnv info
    HeaderDataCon info -> do
      constructor <- convertConstructor convertEnv info
      let headers = headerOnly (cePrimPackage convertEnv) (conName constructor) (conType constructor)
      Right
        headers
          { TypeOf.teConRepresentations = Map.fromList [(conName constructor, conRepresentation constructor) | conRepresentation constructor /= HeapConstructor],
            TypeOf.teConStrictFields =
              MonoidMap.singleton (conName constructor) (conStrictFields constructor)
          }
    HeaderSynonym info ->
      declsEnv convertEnv =<< convertSynonym convertEnv info
    HeaderNewtype info ->
      declsEnv convertEnv =<< convertNewtype convertEnv info
    HeaderInstance info -> do
      (headerName, headerType') <- convertInstanceHeader convertEnv info
      Right (headerOnly (cePrimPackage convertEnv) headerName headerType')
    HeaderGenerated headerName scheme -> do
      converted <- convertTypeScheme convertEnv scheme
      Right (headerOnly (cePrimPackage convertEnv) headerName converted)
    HeaderFamilyEquation info ->
      declsEnv convertEnv . (: []) =<< convertTypeFamilyEquation convertEnv info
    HeaderFamily info equations -> do
      (headerName, headerType') <- convertTyConHeader convertEnv info
      equationDecls <- mapM (convertTypeFamilyEquation convertEnv) equations
      equationEnv <- declsEnv convertEnv equationDecls
      let header = (headerOnly (cePrimPackage convertEnv) headerName headerType') {TypeOf.teFamilies = Map.singleton headerName (familyArity info)}
      Right (TypeOf.unionTypeEnv header equationEnv)
    HeaderDataFamily info ->
      let tyCon = dfiiRepresentationTyCon info
       in declsEnv convertEnv =<< convertDataFamilyInst convertEnv (tyConPackageId tyCon) (tyConModuleName tyCon) bindings info

headerOnly :: PackageId -> Name -> Type -> TypeOf.TypeEnv
headerOnly primPackage headerName headerType' =
  (TypeOf.emptyTypeEnv primPackage) {TypeOf.teHeaders = Map.singleton headerName headerType'}

declsEnv :: ConvertEnv -> [Decl] -> Either String TypeOf.TypeEnv
declsEnv convertEnv declarations =
  Right (TypeOf.typeEnvFromProgram (cePrimPackage convertEnv) (Program emptyImports declarations Map.empty))

bindingsFromInterface :: TcInterface -> Map.Map Entity TcBindingResult
bindingsFromInterface interface =
  -- An index must not decode the types of unused imported bindings.
  LazyMap.fromList (termBindings <> instanceBindings <> defaultMethodBindings)
  where
    termBindings =
      [ (key, TcBindingResult key identifier (interfaceSchemeType scheme))
      | (key@(GlobalTerm _ _ identifier), scheme) <- tcInterfaceTerms interface
      ]
    instanceBindings =
      [ (key, TcBindingResult key (iiDictName info) (iiDictType info))
      | info <- tcInterfaceInstances interface,
        let (package, moduleName') = iiDictOrigin info
            key = GlobalTerm (PackageId package) moduleName' (iiDictName info)
      ]
    defaultMethodBindings =
      [ (key, TcBindingResult key workerName (interfaceSchemeType workerScheme))
      | info <- tcInterfaceClasses interface,
        Just (package, moduleName') <- [ciOrigin info],
        methodName <- ciDefaultMethods info,
        Just methodScheme <- [lookup methodName (ciMethods info)],
        let workerName = defaultMethodName methodName
            key = GlobalTerm (PackageId package) moduleName' workerName
            workerScheme = maybe methodScheme (defaultMethodWorkerScheme methodScheme) (lookup methodName (ciDefaultSignatures info))
      ]

interfaceSchemeType :: TypeScheme -> TcType
interfaceSchemeType (ForAll [] [] ty) = ty
interfaceSchemeType (ForAll variables [] ty) = foldr TcForAllTy ty variables
interfaceSchemeType (ForAll [] predicates ty) = TcQualTy predicates ty
interfaceSchemeType (ForAll variables predicates ty) = foldr TcForAllTy (TcQualTy predicates ty) variables

failedDesugar :: [String] -> FcDesugarResult
failedDesugar messages =
  FcDesugarResult
    { dsProgram = Program emptyImports [] Map.empty,
      dsSuccess = False,
      dsErrors = messages,
      dsCoverage = Nothing
    }

-- | Index bindings by the identity they carry. A binding names the module
-- that declares it, so a list that spans several modules indexes without
-- collision.
localBindingMap :: [TcBindingResult] -> Map.Map Entity TcBindingResult
localBindingMap = Map.fromList . map (\binding -> (tbKey binding, binding))

dsDecl ::
  ConvertEnv ->
  PackageId ->
  Text ->
  Map.Map GlobalName DataTypeInfo ->
  Map.Map GlobalName TyConInfo ->
  Map.Map GlobalName ClassInfo ->
  Map.Map TcAxiomKey TypeFamilyInstanceInfo ->
  (Entity -> Maybe TcBindingResult) ->
  Syn.Decl ->
  Either String [Decl]
dsDecl env package moduleName' dataTypes tyCons classes typeFamilyInstances bindings decl =
  case decl of
    Syn.DeclDataFamilyInst Syn.DataFamilyInst {Syn.dataFamilyInstInfo = Just familyInfo} ->
      convertDataFamilyInst env package moduleName' bindings familyInfo
    Syn.DeclTypeFamilyInst Syn.TypeFamilyInst {Syn.typeFamilyInstInfo = Just familyEquation} ->
      (: []) <$> convertTypeFamilyEquation env familyEquation
    Syn.DeclInstance Syn.InstanceDecl {Syn.instanceDeclTc = Just instanceAnnotation} ->
      -- The associated type family equations of an instance, explicit
      -- ones and instantiated class defaults, become axioms.
      mapM (convertTypeFamilyEquation env) (tcInstanceAssociatedTypes instanceAnnotation)
    Syn.DeclTc _ inner -> dsDecl env package moduleName' dataTypes tyCons classes typeFamilyInstances bindings inner
    Syn.DeclSourceSpan _ inner -> dsDecl env package moduleName' dataTypes tyCons classes typeFamilyInstances bindings inner
    Syn.DeclError _ inner -> dsDecl env package moduleName' dataTypes tyCons classes typeFamilyInstances bindings inner
    _ ->
      case peelDeclSourceSpan decl of
        Syn.DeclData dataDecl -> do
          info <- lookupDataType DataTyCon package moduleName' (unqualifiedNameText (binderHeadName (dataDeclHead dataDecl))) dataTypes
          (: []) <$> convertDataType env info
        -- A @type data@ declaration becomes a data type too. No term
        -- uses its constructors.
        Syn.DeclTypeData dataDecl -> do
          info <- lookupDataType DataTyCon package moduleName' (unqualifiedNameText (binderHeadName (dataDeclHead dataDecl))) dataTypes
          (: []) <$> convertDataType env info
        Syn.DeclTypeSyn synonymDecl -> do
          info <- lookupSynonym package moduleName' (unqualifiedNameText (binderHeadName (typeSynHead synonymDecl))) tyCons
          convertSynonym env info
        Syn.DeclClass classDecl -> do
          info <- lookupClassInfo package moduleName' (unqualifiedNameText (binderHeadName (Syn.classDeclHead classDecl))) classes
          -- Nominal equality in a context is a coercion, not a dictionary.
          -- Its dictionary type still exists: it is what @a ~ b@ denotes
          -- inside a type, such as the right-hand side of a
          -- constraint-kinded family equation.
          classDecls <- convertClass env info
          -- Each associated type family of the class is an empty family
          -- type, the same as a top-level family declaration.
          families <-
            mapM
              ( \associated -> do
                  let familyName = tyConName (atiTyCon associated)
                  familyInfo <- lookupTyConFlavor TypeFamilyTyCon package moduleName' familyName tyCons
                  convertEmptyFamily env (associatedFamilyParamNames familyName classDecl) Nominal familyInfo
              )
              (ciAssociatedTypes info)
          pure (classDecls <> families)
        Syn.DeclNewtype newtypeDecl ->
          convertNewtype env
            =<< lookupDataType NewtypeTyCon package moduleName' (unqualifiedNameText (binderHeadName (Syn.newtypeDeclHead newtypeDecl))) dataTypes
        Syn.DeclDataFamilyDecl familyDecl -> do
          info <- lookupTyConFlavor DataFamilyTyCon package moduleName' (unqualifiedNameText (binderHeadName (Syn.dataFamilyDeclHead familyDecl))) tyCons
          (: []) <$> convertEmptyFamily env (map tyVarBinderName (binderHeadParams (Syn.dataFamilyDeclHead familyDecl))) Nominal info
        Syn.DeclTypeFamilyDecl familyDecl -> do
          let familyName = typeFamilyDeclName familyDecl
          info <- lookupTyConFlavor TypeFamilyTyCon package moduleName' familyName tyCons
          typeDecl <- convertEmptyFamily env (map tyVarBinderName (typeFamilyDeclParams familyDecl)) Nominal info
          axioms <-
            mapM
              (convertTypeFamilyEquation env)
              [ equation
              | equation <- Map.elems typeFamilyInstances,
                tfiiClosed equation,
                tfiiFamilyName equation == familyName,
                let (originPackage, originModule) = tfiiOrigin equation,
                originPackage == package,
                originModule == moduleName'
              ]
          pure (typeDecl : axioms)
        Syn.DeclForeign foreignDecl ->
          case Syn.foreignCallConv foreignDecl of
            Syn.CPrim -> Right []
            Syn.CCall -> Right []
            Syn.CApi -> Right []
            callConv -> Left ("unsupported System FC foreign calling convention: " <> show callConv)
        _ -> Right []

-- | The parameter names of an associated type family, as written in the
-- class body.
associatedFamilyParamNames :: Text -> Syn.ClassDecl -> [Text]
associatedFamilyParamNames familyName classDecl =
  concat
    [ map tyVarBinderName (Syn.typeFamilyDeclParams familyDecl)
    | item <- Syn.classDeclItems classDecl,
      Syn.ClassItemTypeFamilyDecl familyDecl <- [Syn.peelClassDeclItemSourceSpan item],
      typeFamilyDeclName familyDecl == familyName
    ]

sourceTyConKey :: PackageId -> Text -> Text -> GlobalName
sourceTyConKey package moduleName' name =
  GlobalName name package moduleName' ResolutionNamespaceType

dataTypeSourceKey :: DataTypeInfo -> GlobalName
dataTypeSourceKey info =
  let tyCon = dtiTyCon info
   in GlobalName (dtiName info) (tyConPackageId tyCon) (tyConModuleName tyCon) (tyConNamespace tyCon)

tyConSourceKey :: TyConInfo -> GlobalName
tyConSourceKey info =
  let tyCon = tciTyCon info
   in GlobalName (tciName info) (tyConPackageId tyCon) (tyConModuleName tyCon) (tyConNamespace tyCon)

classSourceKey :: ClassInfo -> GlobalName
classSourceKey info =
  let tyCon = ciTyCon info
   in GlobalName (ciName info) (tyConPackageId tyCon) (tyConModuleName tyCon) (tyConNamespace tyCon)

lookupDataType :: TyConFlavor -> PackageId -> Text -> Text -> Map.Map GlobalName DataTypeInfo -> Either String DataTypeInfo
lookupDataType flavor package moduleName' name dataTypes =
  case Map.lookup (sourceTyConKey package moduleName' name) dataTypes of
    Just info
      | dtiFlavor info == flavor -> Right info
    _ -> Left ("missing checked data type " <> T.unpack moduleName' <> "." <> T.unpack name)

lookupClassInfo :: PackageId -> Text -> Text -> Map.Map GlobalName ClassInfo -> Either String ClassInfo
lookupClassInfo package moduleName' name classes =
  case Map.lookup (sourceTyConKey package moduleName' name) classes of
    Just info -> Right info
    Nothing -> Left ("missing checked class " <> T.unpack moduleName' <> "." <> T.unpack name)

lookupTyConFlavor :: TyConFlavor -> PackageId -> Text -> Text -> Map.Map GlobalName TyConInfo -> Either String TyConInfo
lookupTyConFlavor flavor package moduleName' name tyCons =
  case Map.lookup (sourceTyConKey package moduleName' name) tyCons of
    Just info
      | tciFlavor info == flavor -> Right info
    _ -> Left ("missing checked type constructor " <> T.unpack moduleName' <> "." <> T.unpack name)

typeFamilyDeclName :: TypeFamilyDecl -> Text
typeFamilyDeclName familyDecl =
  fromMaybe "<type-family>" (familyHeadName (typeFamilyDeclHead familyDecl))

familyHeadName :: Syn.Type -> Maybe Text
familyHeadName ty =
  case Syn.peelTypeHead ty of
    Syn.TCon name _ -> Just (Syn.nameText name)
    Syn.TInfix _ name _ _ -> Just (Syn.nameText name)
    Syn.TApp function _ -> familyHeadName function
    Syn.TTypeApp function _ -> familyHeadName function
    _ -> Nothing

convertClass :: ConvertEnv -> ClassInfo -> Either String [Decl]
convertClass env info = do
  let tyVars = ciKindTyVars info <> ciTyVars info
      bindersEnv = withTyVars tyVars env
      dictName = classDictTypeName (ciTyCon info)
  binders <- mapM (tyVarBinder bindersEnv) tyVars
  result <- convertKind bindersEnv (typeKind (ceKinds bindersEnv))
  superFields <-
    if isEqualityTyCon (ceKinds env) (ciTyCon info)
      then case ciTyVars info of
        [left, right] -> (: []) <$> convertPred bindersEnv (EqPred (TcTyVar left) (TcTyVar right))
        _ -> Left "equality class requires two parameters"
      else mapM (convertType bindersEnv) (ciSuperClassTypes info)
  methodFields <- mapM (convertMethodField bindersEnv (ciName info) tyVars) (ciMethods info)
  let dictApp = foldl TyApp (TyCon dictName) (map (TyVar . binderName) binders)
      body = foldr (funType bindersEnv) dictApp (superFields <> methodFields)
      constructorType = foldr TyForAll body binders
      -- The dictionary type and its constructor carry a made-up name that no
      -- export list mentions. Any module that can write the class solves its
      -- constraints, so both follow the class itself.
      vis = exportedVis env ResolutionNamespaceType (ciName info)
      typeDecl constructors =
        DeclType
          TypeDecl
            { typeVis = vis,
              typeIsFamily = False,
              typeName = dictName,
              typeBinders = binders,
              typeResult = result,
              typeRoles = replicate (length binders) Representational,
              typeCons = constructors
            }
  case superFields <> methodFields of
    [methodField]
      | classHasNewtypeDictionary (ceKinds env) (ciTyCon info) (length superFields) (length methodFields) ->
          pure
            [ typeDecl [],
              DeclAxiom
                AxiomDecl
                  { axiomVis = Private,
                    axiomName = classDictAxiomName (ciTyCon info),
                    axiomBinders = binders,
                    axiomRole = Representational,
                    axiomLeft = dictApp,
                    axiomRight = methodField
                  }
            ]
    _ -> pure [typeDecl [ConDecl vis (classDictConName (ciTyCon info)) constructorType HeapConstructor mempty]]

convertMethodField :: ConvertEnv -> Text -> [TyVarId] -> (Text, TypeScheme) -> Either String Type
convertMethodField env className classTyVars (_methodName, scheme) = do
  fieldType <- classMethodFieldType className classTyVars scheme
  convertType env fieldType

classMethodFieldType :: Text -> [TyVarId] -> TypeScheme -> Either String TcType
classMethodFieldType className classTyVars (ForAll methodTyVars predicates body) = do
  remaining <- removeClassPredicate className predicates
  let extraTyVars = filter (`notElem` classTyVars) methodTyVars
      qualifiedBody =
        if null remaining
          then body
          else TcQualTy remaining body
  Right (foldr TcForAllTy qualifiedBody extraTyVars)

removeClassPredicate :: Text -> [Pred] -> Either String [Pred]
removeClassPredicate className predicates =
  case predicates of
    [] -> Left ("class method lacks its class predicate for " <> T.unpack className)
    ClassPred tyCon _ : rest
      | tyConName tyCon == className -> Right rest
    predicate : rest -> (predicate :) <$> removeClassPredicate className rest

convertNewtype :: ConvertEnv -> DataTypeInfo -> Either String [Decl]
convertNewtype env info = do
  let tyCon = dtiTyCon info
  tyVars <- telescopeTyVars env tyCon (dtiTyVars info)
  let bindersEnv = withTyVars tyVars env
  binders <- mapM (tyVarBinder bindersEnv) tyVars
  result <- convertKind bindersEnv (dtiResultKind info)
  representation <-
    case dtiConstructors info of
      [constructor]
        | [field] <- dciFields constructor ->
            convertType bindersEnv (dcfiType field)
      _ -> Left ("newtype " <> T.unpack (dtiName info) <> " does not have exactly one checked field")
  let typeName = tyConNameFc env tyCon
      lhs = foldl TyApp (TyCon typeName) (map (TyVar . binderName) binders)
      axiomName = Name ("$ax$" <> dtiName info) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
  pure
    [ DeclType
        TypeDecl
          { typeVis = exportedVis env ResolutionNamespaceType (dtiName info),
            typeIsFamily = False,
            typeName = typeName,
            typeBinders = binders,
            typeResult = result,
            typeRoles = replicate (length binders) Representational,
            typeCons = []
          },
      DeclAxiom
        AxiomDecl
          { axiomVis = Private,
            axiomName = axiomName,
            axiomBinders = binders,
            axiomRole = Representational,
            axiomLeft = lhs,
            axiomRight = representation
          }
    ]

-- | The number of arguments of a type family in System FC. It is the number
-- of binders that 'convertEmptyFamily' gives to the declaration, so it
-- counts the kind arguments too.
familyArity :: TyConInfo -> Int
familyArity info = length (telescopeArguments scheme (length arguments) (const ()) (map (const ()) arguments))
  where
    scheme@(ForAll _ _ constructorKind) = tciKindScheme info
    arguments = take (tciArity info) (visibleArgKinds constructorKind)

convertEmptyFamily :: ConvertEnv -> [Text] -> Role -> TyConInfo -> Either String Decl
convertEmptyFamily env paramNames roles info = do
  let tyCon = tciTyCon info
      -- The kind scheme's own variables are binders of the declaration, not
      -- free names: @TypeError :: forall b. ErrorMessage -> b@ is a family
      -- whose result kind is the variable it quantifies. Dropping them left
      -- the result kind mentioning a name nothing bound.
      ForAll kindTyVars _ constructorKind = tciKindScheme info
      bindersEnv = withTyVars kindTyVars env
      argKinds = take (tciArity info) (visibleArgKinds constructorKind)
      names =
        if length paramNames == length argKinds
          then paramNames
          else ["a" <> T.pack (show index) | index <- [1 .. length argKinds]]
      -- A visible dependent binder is the argument at its position. The
      -- later kinds name it.
      dependent = visibleDependentBinders (tciKindScheme info)
      argBinder (position, name, kind) =
        case lookup position dependent of
          Just binder -> tyVarBinder bindersEnv binder
          Nothing -> kindBinder bindersEnv name kind
  let parameters = telescopeArguments (tciKindScheme info) (length argKinds) (tyVarBinder bindersEnv) (map argBinder (zip3 [0 :: Int ..] names argKinds))
  binders <- sequence parameters
  -- A kind variable of a nested @forall@ after the parameters, as the @k@ of
  -- @data family Lift :: (j -> r) -> j -> forall k. k -> Type@, is a binder
  -- of the result kind.
  let covered = length argKinds
  result <- telescopeKind bindersEnv dependent (residualTelescope (tciKindScheme info) covered) (residualKind (tciKindScheme info) covered)
  pure
    ( DeclType
        TypeDecl
          { typeVis = exportedVis env ResolutionNamespaceType (tciName info),
            typeIsFamily = tciFlavor info == TypeFamilyTyCon,
            typeName = tyConNameFc env tyCon,
            typeBinders = binders,
            typeResult = result,
            typeRoles = replicate (length binders) roles,
            typeCons = []
          }
    )

kindBinder :: ConvertEnv -> Text -> TcType -> Either String Binder
kindBinder env name kind = do
  converted <- convertKind env kind
  pure (Binder (Name name SortTypeVariable (OriginLocal (Unique 0))) converted)

visibleArgKinds :: TcType -> [TcType]
visibleArgKinds kind =
  case kind of
    KFun argument result -> argument : visibleArgKinds result
    _ -> []

dropKindParams :: Int -> TcType -> TcType
dropKindParams remaining kind
  | remaining <= 0 = kind
dropKindParams remaining (KFun _ result) = dropKindParams (remaining - 1) result
dropKindParams _ kind = kind

convertDataFamilyInst :: ConvertEnv -> PackageId -> Text -> (Entity -> Maybe TcBindingResult) -> DataFamilyInstanceInfo -> Either String [Decl]
convertDataFamilyInst env package moduleName' bindings info = do
  let visibleTyVars = dfiiTyVars info
      representationTyCon = dfiiRepresentationTyCon info
      representationName = tyConNameFc env representationTyCon
  -- A kind-polymorphic instance, such as @Vector (Const a b)@ with
  -- @b :: k@, quantifies the kind variables of its representation type
  -- constructor. They come first, as they do for a newtype declaration.
  tyVars <- telescopeTyVars env representationTyCon visibleTyVars
  let bindersEnv = withTyVars tyVars env
  binders <- mapM (tyVarBinder bindersEnv) tyVars
  representationKind <- typeKindInEnv bindersEnv (TcTyCon representationTyCon (map TcTyVar visibleTyVars))
  result <- convertKind bindersEnv representationKind
  -- The family application has the kind of the representation type. That
  -- kind gives the invisible kind arguments that no visible argument
  -- gives, as the result kind @k := Type@ of @Param n (a :: Type)@ for
  -- @data family Param :: Nat -> j -> k@.
  familyType <- convertTypeWithExpectedKind bindersEnv (Just representationKind) (dfiiFamilyType info)
  let representationType = foldl TyApp (TyCon representationName) (map (TyVar . binderName) binders)
      -- A data family is generative, as in GHC. The instance axiom is
      -- representational, thus type equality does not reduce a data family
      -- application. A type family equation for another type constructor
      -- is then apart from it. A cast uses the axiom explicitly.
      familyAxiom =
        DeclAxiom
          AxiomDecl
            { axiomVis = Private,
              axiomName = Name (dfiiAxiomName info) SortAxiom (OriginTop package moduleName'),
              axiomBinders = binders,
              axiomRole = Representational,
              axiomLeft = familyType,
              axiomRight = representationType
            }
  if dfiiIsNewtype info
    then do
      fieldType <-
        case dfiiConstructorNames info of
          constructorName : _ -> do
            constructorType <- lookupBindingType bindings package moduleName' constructorName
            converted <- convertType bindersEnv constructorType
            constructorFieldType converted
          [] -> Left "newtype family instance has no constructor"
      let representationAxiomName =
            Name ("$ax$" <> T.drop 1 (tyConName representationTyCon)) SortAxiom (OriginTop package moduleName')
      pure
        [ DeclType
            TypeDecl
              { typeVis = Private,
                typeIsFamily = False,
                typeName = representationName,
                typeBinders = binders,
                typeResult = result,
                typeRoles = replicate (length binders) Representational,
                typeCons = []
              },
          DeclAxiom
            AxiomDecl
              { axiomVis = Private,
                axiomName = representationAxiomName,
                axiomBinders = binders,
                axiomRole = Representational,
                axiomLeft = representationType,
                axiomRight = fieldType
              },
          familyAxiom
        ]
    else do
      constructors <- mapM (convertFamilyConstructor bindersEnv info representationType) (dfiiConstructors info)
      pure
        [ DeclType
            TypeDecl
              { typeVis = Private,
                typeIsFamily = False,
                typeName = representationName,
                typeBinders = binders,
                typeResult = result,
                typeRoles = replicate (length binders) Representational,
                typeCons = constructors
              },
          familyAxiom
        ]

convertFamilyConstructor :: ConvertEnv -> DataFamilyInstanceInfo -> Type -> DataConInfo -> Either String ConDecl
convertFamilyConstructor bindersEnv instanceInfo representationType info = do
  declaration <- convertConstructor bindersEnv info
  -- The result of a GADT constructor uses the variables of its own
  -- signature, and not the variables of the instance head. Thus the
  -- constructor result @Sing x1@ of @Nil :: Sing '[]@ for
  -- @data instance Sing (x :: [k])@ gives the representation type
  -- arguments. Match the instance head against the constructor result to
  -- get them.
  result <-
    case matchTypes [dfiiFamilyType instanceInfo] [dciResTy info] of
      Just substitution
        | Just arguments <- mapM (\tyVar -> Map.lookup (tvUnique tyVar) substitution) (dfiiTyVars instanceInfo) -> do
            let constructorEnv = withTyVars (dciUnivTyVars info <> dciExTyVars info) bindersEnv
            convertType constructorEnv (TcTyCon (dfiiRepresentationTyCon instanceInfo) arguments)
      _ -> Right representationType
  replaced <- replaceResultType (conType declaration) result
  -- A module that uses a data instance builds and matches its constructor
  -- by name, so the constructor stays public, as the tables of the instance
  -- must be.
  pure declaration {conVis = Pub, conType = replaced}

lookupBindingType :: (Entity -> Maybe TcBindingResult) -> PackageId -> Text -> Text -> Either String TcType
lookupBindingType bindings package moduleName' name =
  case bindings (GlobalTerm package moduleName' name) of
    Just binding -> Right (tbType binding)
    Nothing -> Left ("missing checked constructor type " <> T.unpack moduleName' <> "." <> T.unpack name)

replaceResultType :: Type -> Type -> Either String Type
replaceResultType ty result =
  case ty of
    TyForAll binder body -> TyForAll binder <$> replaceResultType body result
    TyFun r1 r2 argument body -> TyFun r1 r2 argument <$> replaceResultType body result
    _ -> Right result

constructorFieldType :: Type -> Either String Type
constructorFieldType ty =
  case ty of
    TyForAll _ body -> constructorFieldType body
    TyFun _ _ argument _ -> Right argument
    _ -> Left "newtype family constructor is not a function"

convertTypeFamilyEquation :: ConvertEnv -> TypeFamilyInstanceInfo -> Either String Decl
convertTypeFamilyEquation env info = do
  let bindersEnv = withUnresolvedKindVars [tfiiLeft info, tfiiRight info] (withTyVars (tfiiTyVars info) env)
      TcAxiomKey package moduleName' axiomName = typeFamilyAxiomKey info
  binders <- mapM (tyVarBinder bindersEnv) (tfiiTyVars info)
  -- When the variables of the equation give the kind of the right-hand
  -- side, that kind is also the kind of the left-hand side. It gives the
  -- kind arguments that no argument of the family determines, as @k' :=
  -- Type@ in @Fst (x, y) = x@ for @Fst :: forall k k'. k -> k'@. The type
  -- checker does not bind these variables in the equation.
  let leftKind = familyEquationRightKindWith (ceKinds env) (ceKindLookup env) (tfiiTyVars info) (tfiiRight info)
  left <- convertTypeWithExpectedKind bindersEnv leftKind (tfiiLeft info)
  -- The right-hand side has the kind of the family application. That kind
  -- gives the invisible kind argument of a partial application, as in
  -- @type Rep (Forget r) = Const r@ at the kind @Type -> Type@.
  let rightKind = either (const Nothing) Just (typeKindInEnv bindersEnv (tfiiLeft info))
  right <- convertNestedTypeWithExpectedKind bindersEnv rightKind (tfiiRight info)
  -- The equation also binds the kind variables that no argument determines.
  unresolved <- unresolvedKindVarBinders bindersEnv binders (left : right : map binderType binders)
  pure
    ( DeclAxiom
        AxiomDecl
          { axiomVis = Private,
            axiomName = Name axiomName SortAxiom (OriginTop package moduleName'),
            axiomBinders = unresolved <> binders,
            axiomRole = Nominal,
            axiomLeft = left,
            axiomRight = right
          }
    )

lookupSynonym :: PackageId -> Text -> Text -> Map.Map GlobalName TyConInfo -> Either String TyConInfo
lookupSynonym = lookupTyConFlavor SynonymTyCon

convertDataType :: ConvertEnv -> DataTypeInfo -> Either String Decl
convertDataType env info = do
  let tyCon = dtiTyCon info
  tyVars <- telescopeTyVars env tyCon (dtiTyVars info)
  let bindersEnv = withTyVars tyVars env
  binders <- mapM (tyVarBinder bindersEnv) tyVars
  result <- convertKind bindersEnv (dtiResultKind info)
  converted <- mapM (convertConstructor env) (dtiConstructors info)
  -- A strict field in another module can unpack this constructor, also
  -- when the export list hides it. That module then builds and matches the
  -- constructor, so the constructor stays public, as its tables must be.
  let constructors = case unpackableConstructor info of
        Just _ -> [constructor {conVis = Pub} | constructor <- converted]
        Nothing -> converted
  pure
    ( DeclType
        TypeDecl
          { typeVis = exportedVis env ResolutionNamespaceType (dtiName info),
            typeIsFamily = False,
            typeName = tyConNameFc env tyCon,
            typeBinders = binders,
            typeResult = result,
            typeRoles = replicate (length binders) Representational,
            typeCons = constructors
          }
    )

convertConstructor :: ConvertEnv -> DataConInfo -> Either String ConDecl
convertConstructor env info = do
  let tyVars = dciUnivTyVars info <> dciExTyVars info
      bindersEnv = withTyVars tyVars env
  binders <- mapM (tyVarBinder bindersEnv) tyVars
  predicates <- mapM (convertPred bindersEnv) (dciTheta info)
  let leaves = concatMap (repLeaves . dcfiRep) (dciFields info)
  leafTypes <- mapM (convertType bindersEnv . fst) leaves
  result <- convertType bindersEnv (dciResTy info)
  body <-
    constructorFun
      bindersEnv
      (replicate (length predicates) Nothing <> map (Just . fst) leaves)
      (predicates <> leafTypes)
      (dciResTy info)
      result
  let constructorType = foldr TyForAll body binders
      (package, moduleName') = dciOrigin info
      -- A record update in another module rebuilds the constructor and
      -- names only its fields, so a constructor with an exported field
      -- selector is public even when the export list hides its name.
      fieldVisible =
        or
          [ exportedFieldVis env label == Pub
          | Just label <- map dcfiLabel (dciFields info)
          ]
      -- Built-in syntax such as @(,)@ or @[]@ has no name that an export
      -- list could mention, and the compiler references it from any
      -- module, so it stays public.
      constructorVis =
        case dciSourceForm info of
          SyntaxDataCon -> Pub
          UnboxedTupleDataCon -> Pub
          UnboxedSumDataCon {} -> Pub
          _
            | fieldVisible -> Pub
            | otherwise -> exportedVis env ResolutionNamespaceTerm (dciName info)
  pure
    ConDecl
      { conVis = constructorVis,
        conName = Name (dciName info) SortDataConstructor (OriginTop package moduleName'),
        conType = constructorType,
        conRepresentation = case dciSourceForm info of
          UnboxedTupleDataCon -> UnboxedTupleConstructor
          UnboxedSumDataCon alternative arity -> UnboxedSumConstructor alternative arity
          _ -> HeapConstructor,
        -- The use-site wrapper forces each strict lifted leaf.
        -- The dictionaries come first. The index counts representation leaves.
        conStrictFields =
          IntSet.fromList
            [ length predicates + position
            | (position, (_, strict)) <- zip [0 ..] leaves,
              strict
            ]
      }

constructorFun :: ConvertEnv -> [Maybe TcType] -> [Type] -> TcType -> Type -> Either String Type
constructorFun env fieldTys convertedFields resultTy convertedResult =
  go (zip fieldTys convertedFields)
  where
    go [] = Right convertedResult
    go ((maybeField, converted) : rest) = do
      restType <- go rest
      r1 <- case (maybeField, converted) of
        (Nothing, TyEq {}) -> Right (equalityRep (cePrimPackage env))
        _ -> maybe (Right (liftedRepType env)) (typeRepOrLifted env) maybeField
      r2 <-
        if null rest
          then typeRepOrLifted env resultTy
          else Right (liftedRepType env)
      Right (TyFun r1 r2 converted restType)

typeRepOrLifted :: ConvertEnv -> TcType -> Either String Type
typeRepOrLifted env ty =
  case typeRep env ty of
    Right representation -> Right representation
    Left _ -> Right (liftedRepType env)

-- | Convert a type synonym.
--
-- A constraint synonym has no System FC declaration. The type checker expands
-- it in every predicate before desugaring.
convertSynonym :: ConvertEnv -> TyConInfo -> Either String [Decl]
convertSynonym env info =
  case tciTypeSynonym info of
    Just synonym
      | Just {} <- tsiBody synonym,
        KConstraint <- synonymResultKind (tciKindScheme info) (tsiParams synonym) ->
          Right []
      | Just body <- tsiBody synonym -> do
          tyVars <- telescopeTyVars env (tciTyCon info) (tsiParams synonym)
          let bindersEnv = withTyVars tyVars env
              bodyKind = synonymResultKind (tciKindScheme info) (tsiParams synonym)
          binders <- withConversionContext "binders" (mapM (tyVarBinder bindersEnv) tyVars)
          result <- withConversionContext "result" (synonymResult bindersEnv (tciKindScheme info) (tsiParams synonym))
          convertedBody <- withConversionContext "body" $ case body of
            KTYPE representation -> TyApp (TyCon (typeConstructor (cePrimPackage env))) <$> convertRep bindersEnv representation
            -- The body of @LiftedRep@ and @UnliftedRep@. A type argument
            -- of this form becomes the synonym, so the body must not.
            BoxedRep levity -> TyApp (TyCon (wiredGhcTypes (cePrimPackage env) "BoxedRep" SortDataConstructor)) <$> convertType bindersEnv levity
            _ -> convertTypeWithExpectedKind bindersEnv (Just bodyKind) body
          pure
            [ DeclSynonym
                SynonymDecl
                  { synVis = exportedVis env ResolutionNamespaceType (tciName info),
                    synName = Name (tciName info) SortSynonym (OriginTop (tyConPackageId (tciTyCon info)) (tyConModuleName (tciTyCon info))),
                    synBinders = binders,
                    synResult = result,
                    synBody = convertedBody
                  }
            ]
      | otherwise -> Left ("type synonym " <> T.unpack (tciName info) <> " has no body")
    Nothing -> Left ("type synonym " <> T.unpack (tciName info) <> " has no synonym info")

-- | The result kind of a synonym. An eta-reduced synonym such as
-- @type RDoc = Doc@ keeps arrows after its parameters. They become the
-- binders that a type constructor kind has, so the kind of the body
-- matches the declared result. A kind variable of a nested @forall@ that
-- comes after one of these arrows, as the @r@ of @type Splice :: (Type ->
-- Type) -> forall r. TYPE r -> Type@, becomes a binder at its position. A
-- visible dependent binder, as the @s@ of @Type -> forall s -> s -> Type@,
-- is the binder of its own arrow.
synonymResult :: ConvertEnv -> TypeScheme -> [TyVarId] -> Either String Type
synonymResult env scheme params =
  etaBinders env (0 :: Int) (residualTelescope scheme (length params)) (synonymResultKind scheme params)
  where
    dependent = visibleDependentBinders scheme
    etaBinders scope index telescope kind =
      case (telescope, kind) of
        (TelescopeKind variable : rest, _) ->
          bindVariable scope index variable rest kind
        (TelescopeVisible position : rest, KFun _ result)
          | Just variable <- lookup position dependent ->
              bindVariable scope index variable rest result
        (_, KFun argument result) -> do
          binder <- kindBinder scope (T.pack ("eta" <> show index)) argument
          TyForAll binder <$> etaBinders scope (index + 1) (drop 1 telescope) result
        _ -> convertKind scope kind
    bindVariable scope index variable telescope kind = do
      let inner = withTyVar variable scope
      binder <- tyVarBinder inner variable
      TyForAll binder <$> etaBinders inner index telescope kind

synonymResultKind :: TypeScheme -> [TyVarId] -> TcType
synonymResultKind scheme params = residualKind scheme (length params)

-- | The parameters of a kind after the first visible arguments that a
-- declaration covers. The binders of the declaration are the telescope
-- before the first argument that the declaration does not cover. See
-- 'telescopeArguments'.
residualTelescope :: TypeScheme -> Int -> [TelescopeParam]
residualTelescope scheme covered = dropWhile (not . isResidualArgument) (kindTelescope scheme)
  where
    dependentPositions = map fst (visibleDependentBinders scheme)
    isResidualArgument parameter =
      case parameter of
        TelescopeVisible position -> position >= covered && position `notElem` dependentPositions
        TelescopeKind _ -> False

-- | The kind after the first visible arguments that a declaration covers.
residualKind :: TypeScheme -> Int -> TcType
residualKind scheme covered =
  dropDependent covered (dropKindParams covered (typeSchemeBody scheme))
  where
    -- A visible dependent binder that no parameter covers is a kind binder
    -- of the declaration, as the @s@ of @type Σ = Sigma@. Its arrow goes.
    dependentPositions = map fst (visibleDependentBinders scheme)
    dropDependent position kind =
      case kind of
        KFun _ result | position `elem` dependentPositions -> dropDependent (position + 1) result
        _ -> kind

resolvedModuleOrigin :: Module -> (PackageId, Text)
resolvedModuleOrigin checked =
  case Syn.moduleIdentity checked of
    Just (TcModuleIdentity package moduleName') -> (package, moduleName')
    Nothing -> error "System FC module has no TcModuleIdentity annotation"

-- | The source locations of the top-level bindings and the data constructors
-- of a module. The info table map of the runtime uses them. The location of
-- a function covers all of its equations.
sourceLocations :: (PackageId, Text) -> ModuleSource -> [Syn.Decl] -> Map.Map Name SourceLocation
sourceLocations (packageId, currentModule) source =
  Map.fromListWith joinSourceLocations . concatMap (declLocations Nothing)
  where
    origin = OriginTop packageId currentModule
    declLocations outer decl =
      case decl of
        Syn.DeclSourceSpan span' inner -> declLocations (Syn.knownSourceSpan span' <|> outer) inner
        Syn.DeclTc _ inner -> declLocations outer inner
        Syn.DeclError _ inner -> declLocations outer inner
        -- The span of the declaration is the span of the name. The span of
        -- each equation is in its match.
        Syn.DeclValue (Syn.FunctionBind binder matches) ->
          let name = Name (Syn.unqualifiedNameText binder) SortValue origin
              matchSpans = [span' | match <- matches, Just span' <- [Syn.knownSourceSpan (Syn.matchSourceSpan match)]]
           in case matchSpans of
                [] -> located name (outer <|> Syn.knownSourceSpan (Syn.unqualifiedNameSourceSpan binder))
                _ -> concatMap (located name . Just) matchSpans
        -- A binding with no arguments, such as @main = body@. Its location
        -- covers the name and the right-hand side.
        Syn.DeclValue (Syn.PatternBind _ pattern' rhs)
          | Syn.PVar binder <- Syn.peelPatternSourceSpan pattern' ->
              let name = Name (Syn.unqualifiedNameText binder) SortValue origin
               in located name (outer <|> Syn.knownSourceSpan (Syn.unqualifiedNameSourceSpan binder))
                    <> located name (Syn.knownSourceSpan (rhsSpan rhs))
        Syn.DeclData dataDecl -> concatMap (constructorLocations Nothing) (Syn.dataDeclConstructors dataDecl)
        Syn.DeclNewtype newtypeDecl -> concatMap (constructorLocations Nothing) (maybe [] pure (Syn.newtypeDeclConstructor newtypeDecl))
        _ -> []
    rhsSpan rhs =
      case rhs of
        Syn.UnguardedRhs span' _ _ _ -> span'
        Syn.GuardedRhss span' _ _ _ -> span'
    constructorLocations outer constructor =
      case constructor of
        Syn.DataConSourceSpan span' inner -> constructorLocations (Syn.knownSourceSpan span' <|> outer) inner
        Syn.PrefixCon _ _ _ name _ -> constructorLocation outer name
        Syn.InfixCon _ _ _ _ name _ -> constructorLocation outer name
        Syn.RecordCon _ _ _ name _ -> constructorLocation outer name
        Syn.GadtCon _ _ _ names _ -> concatMap (constructorLocation outer) names
        _ -> []
    constructorLocation outer name =
      located (Name (Syn.unqualifiedNameText name) SortDataConstructor origin) (outer <|> Syn.knownSourceSpan (Syn.unqualifiedNameSourceSpan name))
    located name span' = maybe [] (\location -> [(name, location)]) (spanSourceLocation currentModule source =<< span')
