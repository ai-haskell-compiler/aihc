{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Direct value desugaring from checked source syntax to System FC.
module Aihc.Fc.Desugar.Value
  ( desugarValues,
    RuntimeErrorFunctions (..),
    noRuntimeErrorFunctions,
    prepareValueInterface,
    PreparedValueInterface,
    ValueFacts (..),
    singleValueFacts,
    spanSourceLocation,
    joinSourceLocations,
  )
where

import Aihc.Capi (capiWrapperSymbol)
import Aihc.Fc.Convert
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Prim.Wiring (unboxedSumDataConName)
import Aihc.Resolve
  ( Entity (..),
    GlobalName (..),
    Identifier (..),
    ModuleSource,
    PackageId (..),
    RecKnotVariables (..),
    ResolutionNamespace (..),
    ResolutionResult (..),
    Resolved (..),
    displayIdentifier,
    packageIdText,
    resolvedOf,
    spanLocation,
  )
import Aihc.Resolve.Location qualified as Source
import Aihc.Tc
  ( ClassInfo (..),
    DataConFieldInfo (..),
    DataConInfo (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    FieldRep (..),
    InstanceInfo (..),
    PatSynInfo (..),
    TcBindingResult (..),
    TcInterface (..),
    TyConFlavor (..),
    applySubstRep,
    defaultMethodName,
    emptyTcInterface,
    patSynKey,
    repLeaves,
    tcInterfaceClasses,
    tcInterfaceDataFamilyInstances,
    tcInterfaceDataTypes,
    tcInterfaceForeignImports,
    tcInterfaceInstances,
    tcInterfacePatSyns,
    tcInterfaceTerms,
  )
import Aihc.Tc.Annotations
  ( TcAbstraction (..),
    TcAnnotated (..),
    TcAnnotation (..),
    TcBinderAnnotation (..),
    TcCastAnnotation (..),
    TcClassAnnotation (..),
    TcClassMethodAnnotation (..),
    TcCoercedInstance (..),
    TcCoercedMethod (..),
    TcDictBinderAnnotation (..),
    TcForeignAbiType (..),
    TcForeignEffect (..),
    TcForeignImportAnnotation (..),
    TcForeignImportInfo (..),
    TcForeignMarshal (..),
    TcForeignSafety (..),
    TcForeignTarget (..),
    TcInstanceAnnotation (..),
    TcInstanceMethodAnnotation (..),
    TcMatchArityCast (..),
    TcMethodCast (..),
    TcOccurrence (..),
    TcPatternAnnotation,
    TcRecStmt (..),
    TcWrapped (..),
    TcWrapper (..),
    typeAnnotation,
  )
import Aihc.Fc.Coverage (BoxLabel (..), CondBox (..), CoverageBox (..), CoverageModule, finishCoverage, tickPrimitive)
import Aihc.Tc.Bindings (compStmtBinderNames, recStmtBinderNames)
import Aihc.Tc.Evidence qualified as Ev
import Aihc.Tc.Kind (typeVariableUniques)
import Aihc.Tc.Match (matchConstructorResult, matchTypes)
import Aihc.Parser.Syntax (floatValueToRational, mergeSourceSpans, noSourceSpan, sourceSpanEndOffset, sourceSpanStartOffset)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Syntax.Traverse (sourceSpanList)
import Aihc.Tc.Types
  ( Exact (..),
    Pred (..),
    TcKinds,
    TcType (..),
    TyCon,
    TyVarId,
    TypeScheme (..),
    Unique (..),
    addrRep,
    applySubst,
    applySubstPred,
    doubleRep,
    floatRep,
    int16Rep,
    int32Rep,
    int64Rep,
    int8Rep,
    intRep,
    mkTyConWithOrigin,
    setTyVarKind,
    tvKind,
    tvUnique,
    tyConModuleName,
    tyConName,
    tyConPackageId,
    word16Rep,
    word32Rep,
    word64Rep,
    word8Rep,
    wordRep,
  )
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (filterM, foldM, forM, mapAndUnzipM, mfilter, unless, when, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, gets, mapStateT, modify', runStateT)
import Data.Bifunctor qualified as Bifunctor
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, isUpper, readLitChar)
import Data.Graph qualified as Graph
import Data.List (foldl', maximumBy, minimumBy)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Ord (comparing)
import Data.Ratio (denominator, numerator)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32)

-- | The functions of @Control.Exception.Base@ that the desugared code calls
-- when a pattern match or a record selection fails. As in GHC, each one
-- takes a UTF-8 @Addr#@ text and throws an exception that a program can
-- catch. 'Nothing' keeps the old behavior: the failure stops the program.
data RuntimeErrorFunctions = RuntimeErrorFunctions
  { patternErrorFunction :: !(Maybe GlobalName),
    recordSelectorErrorFunction :: !(Maybe GlobalName),
    recordConstructionErrorFunction :: !(Maybe GlobalName)
  }
  deriving (Eq, Show)

noRuntimeErrorFunctions :: RuntimeErrorFunctions
noRuntimeErrorFunctions = RuntimeErrorFunctions Nothing Nothing Nothing

data ValueState = ValueState
  { vsNextUnique :: !Int,
    vsRuntimeErrors :: !RuntimeErrorFunctions,
    -- | The @assert@ function whose uses the desugarer removes, when the
    -- module ignores assertions. See 'desugarIgnoredAssert'.
    vsIgnoredAssert :: !(Maybe GlobalName),
    -- | The location and the kind of the match that the desugarer starts
    -- next, as @location|detail@. The match takes it, and the matches
    -- inside it do not see it. See 'takeMatchFallback'.
    vsMatchContext :: !(Maybe Text),
    -- | The span of the innermost expression that has a known span.
    vsExprSpan :: !(Maybe Syn.SourceSpan),
    vsModuleOrigin :: !(PackageId, Text),
    -- | The source of the spans of the module.
    vsModuleSource :: !ModuleSource,
    vsConvertEnv :: !ConvertEnv,
    -- | The checked types of the bindings of the module, and of the
    -- bindings that 'withBindingTypes' adds.
    vsBindingTypes :: !(Map Entity TcType),
    -- | The facts of the unit and of the imported modules.
    vsFacts :: !ValueFacts,
    vsLocals :: !(Map Entity (Binder, TcType)),
    vsDictionaries :: !(Map DictionaryKey Binder),
    -- | The equalities that the dictionary scope gives, with the binder of
    -- the proof. A lookup by key needs the two types, thus the shape of a
    -- given equality is only visible here.
    vsGivenEqualities :: ![(TcType, TcType, Binder)],
    -- | The evidence that the current binding shares, when it has a place to
    -- put the bindings. 'Nothing' turns sharing off.
    vsEvidenceScope :: !(Maybe EvidenceScope),
    -- | The closed dictionaries of the module, by their evidence term and
    -- type, with the name of the top-level value that holds each one. The
    -- order of evidence terms ignores the kind arguments of applications,
    -- thus one term can stand for dictionaries of two types.
    vsModuleDictionaries :: !(Map (Ev.EvTerm, Exact TcType) Name),
    -- | The top-level values of 'vsModuleDictionaries', newest first.
    vsModuleDictionaryDeclsRev :: ![ValDecl],
    vsTypeEnv :: !TypeOf.TypeEnv,
    -- | A match argument that is in scope everywhere in the current match.
    -- A shared failure takes it as the parameter of its join point.
    vsJoinArgument :: !(Maybe (Binder, TcType)),
    -- | The pattern synonym matchers that the module calls. A matcher
    -- calls one of its continuations once, in tail position, thus a tail
    -- of a continuation is a tail of the call.
    vsMatchers :: !(Set Name),
    -- | The branches of the case commands that are being desugared. The
    -- key is the name of the variable that stands for the branch in the
    -- alternatives of the command. See 'desugarCmdCase'.
    vsCmdBranches :: !(Map Text (TcType, ValueM Expr)),
    -- | The conversions of closed types: types with no type variable and
    -- no meta variable. The key is the expected kind, the form of the
    -- conversion, and the type. The conversion of such a type does not
    -- change in the module. The checker gives each subexpression its type,
    -- and the representation of a large sum is in the type of each part of
    -- @from@ and @to@ of a derived 'Generic'. Without this table, each part
    -- converts the large type again.
    vsClosedTypes :: !(Map (Bool, Maybe (Tc.Exact TcType), Tc.Exact TcType) Type),
    -- | The tick boxes of the module, with @--coverage@. See
    -- "Aihc.Fc.Coverage".
    vsCoverage :: !(Maybe CoverageState)
  }

-- | The tick boxes that the desugarer made so far in a module.
data CoverageState = CoverageState
  { -- | The name of the module in the @.tix@ file.
    coverageModule :: !Text,
    -- | The boxes so far, the newest first. The index of a box is its
    -- position in the reversed list.
    coverageBoxesRev :: ![CoverageBox],
    coverageCount :: !Int,
    -- | Whether the desugarer makes boxes now. The two sides of a rule
    -- get no boxes, because a box would stop the match of the rule.
    coverageActive :: !Bool
  }

data PreparedValueInterface = PreparedValueInterface
  { preparedTypes :: !(Map Entity TcType),
    preparedConstructorInfos :: !(Map Text [DataConInfo]),
    preparedNewtypeConstructors :: !(Map Entity DataTypeInfo),
    -- | The newtypes by the identity of their type constructor.
    preparedNewtypeTyCons :: !(Map GlobalName DataTypeInfo),
    -- | The newtypes by the package, the module, and the source name of
    -- their type constructor, as the name of their axiom has them.
    preparedNewtypeAxioms :: !(Map (PackageId, Text, Text) DataTypeInfo),
    preparedFamilyConstructors :: !(Map Entity DataFamilyInstanceInfo),
    -- | The data family instances by the package, the module, and the
    -- source name of their family.
    preparedFamilyInstances :: !(Map (PackageId, Text, Text) [DataFamilyInstanceInfo]),
    preparedPatSyns :: !(Map Entity PatSynInfo),
    preparedForeignImports :: !(Map Entity TcForeignImportInfo),
    -- | Data types for constructor tag operations, by type constructor identity.
    preparedTagDataTypes :: !(Map (PackageId, Text, Text) DataTypeInfo),
    -- | Class method names by class type-constructor identity.
    preparedClassMethods :: !(Map GlobalName [Text]),
    -- | Declared superclass types by class type-constructor identity.
    preparedClassSuperClasses :: !(Map GlobalName [TcType])
  }

-- | The prepared facts that a module can use, without a merge: those of
-- its unit, those of each imported module by the module of their origin,
-- and extra facts that the origin does not find.
--
-- A lookup reads the facts of the unit first, then the facts of the module
-- that the key names, then the extra facts.
data ValueFacts = ValueFacts
  { valueFactsLocal :: PreparedValueInterface,
    valueFactsModules :: Map (Text, PackageId) PreparedValueInterface,
    valueFactsExtra :: PreparedValueInterface
  }

-- | The facts of one interface. Each lookup reads that interface.
singleValueFacts :: PreparedValueInterface -> ValueFacts
singleValueFacts prepared = ValueFacts prepared Map.empty (prepareValueInterface emptyTcInterface)

factOf :: (Ord key) => (PreparedValueInterface -> Map key value) -> Maybe (PackageId, Text) -> key -> ValueFacts -> Maybe value
factOf select origin key facts =
  Map.lookup key (select (valueFactsLocal facts))
    <|> (origin >>= \(package, moduleName') -> Map.lookup (moduleName', package) (valueFactsModules facts) >>= Map.lookup key . select)
    <|> Map.lookup key (select (valueFactsExtra facts))

entityOrigin :: Entity -> Maybe (PackageId, Text)
entityOrigin key =
  case key of
    GlobalTerm package moduleName' _ -> Just (package, moduleName')
    _ -> Nothing

globalOrigin :: GlobalName -> Maybe (PackageId, Text)
globalOrigin global = Just (Tc.globalNamePackage global, Tc.globalNameModule global)

importedBindingType :: Entity -> ValueFacts -> Maybe TcType
importedBindingType key = factOf preparedTypes (entityOrigin key) key

newtypeConstructorOf :: Entity -> ValueFacts -> Maybe DataTypeInfo
newtypeConstructorOf key = factOf preparedNewtypeConstructors (entityOrigin key) key

newtypeOfTyCon :: TyCon -> ValueFacts -> Maybe DataTypeInfo
newtypeOfTyCon tyCon = factOf preparedNewtypeTyCons (globalOrigin (Tc.tyConKey tyCon)) (Tc.tyConKey tyCon)

newtypeOfAxiom :: PackageId -> Text -> Text -> ValueFacts -> Maybe DataTypeInfo
newtypeOfAxiom package moduleName' name = factOf preparedNewtypeAxioms (Just (package, moduleName')) (package, moduleName', name)

familyConstructorOf :: Entity -> ValueFacts -> Maybe DataFamilyInstanceInfo
familyConstructorOf key = factOf preparedFamilyConstructors (entityOrigin key) key

patSynOf :: Entity -> ValueFacts -> Maybe PatSynInfo
patSynOf key = factOf preparedPatSyns (entityOrigin key) key

foreignImportOf :: Entity -> ValueFacts -> Maybe TcForeignImportInfo
foreignImportOf key = factOf preparedForeignImports (entityOrigin key) key

-- | The instances of a data family. An instance can be in each module,
-- so the lookup reads the facts of all modules.
familyInstancesOf :: (PackageId, Text, Text) -> ValueFacts -> [DataFamilyInstanceInfo]
familyInstancesOf key facts =
  List.nubBy
    (\left right -> dfiiAxiomName left == dfiiAxiomName right && dfiiRepresentationTyCon left == dfiiRepresentationTyCon right)
    (concatMap (Map.findWithDefault [] key . preparedFamilyInstances) (valueFactsLocal facts : Map.elems (valueFactsModules facts) <> [valueFactsExtra facts]))

tagDataTypeOf :: (PackageId, Text, Text) -> ValueFacts -> Maybe DataTypeInfo
tagDataTypeOf key@(package, moduleName', _) = factOf preparedTagDataTypes (Just (package, moduleName')) key

classMethodsOf :: GlobalName -> ValueFacts -> [Text]
classMethodsOf key = fromMaybe [] . factOf preparedClassMethods (globalOrigin key) key

classSuperClassesOf :: GlobalName -> ValueFacts -> [TcType]
classSuperClassesOf key = fromMaybe [] . factOf preparedClassSuperClasses (globalOrigin key) key

-- | The constructors with the given origin and name.
constructorsAt :: (PackageId, Text) -> Text -> ValueFacts -> [DataConInfo]
constructorsAt origin@(package, moduleName') name facts =
  -- The table has the constructors of each origin with the name, so a
  -- constructor of the unit with the same name must not stop the search.
  List.nubBy
    (\left right -> dciOrigin left == dciOrigin right)
    ( concatMap
        (filter ((== origin) . dciOrigin) . Map.findWithDefault [] name . preparedConstructorInfos)
        (valueFactsLocal facts : maybeToList (Map.lookup (moduleName', package) (valueFactsModules facts)) <> [valueFactsExtra facts])
    )

-- | The constructors with the given name in each visible module. This
-- reads the facts of each module, so use it only where no origin is known.
constructorsNamed :: Text -> ValueFacts -> [DataConInfo]
constructorsNamed name facts =
  List.nubBy
    (\left right -> dciOrigin left == dciOrigin right)
    (concatMap (Map.findWithDefault [] name . preparedConstructorInfos) (valueFactsLocal facts : valueFactsExtra facts : Map.elems (valueFactsModules facts)))

type ValueM = StateT ValueState (Either String)

type MatchWork = (Syn.Match, MatchLocals)

-- | What a match row has collected while the match compiler consumed its
-- columns: the variables its patterns bind, and the selector thunks that
-- its lazy patterns need around the body.
data MatchLocals = MatchLocals
  { matchLocalBinders :: [(Entity, (Binder, TcType))],
    -- | The selector thunks of lazy patterns. Each body is desugared only
    -- where the bindings are placed, after the match has taken the earlier
    -- columns apart: in @evalRP (RApp r) ~(f :< rest)@ of @yi-core@, the
    -- lazy pattern needs the given equality of the match on @RApp@.
    matchLocalSelectors :: [ValueM Bind]
  }

instance Semigroup MatchLocals where
  left <> right =
    MatchLocals
      (matchLocalBinders left <> matchLocalBinders right)
      (matchLocalSelectors left <> matchLocalSelectors right)

instance Monoid MatchLocals where
  mempty = MatchLocals [] []

matchBinderLocals :: [(Entity, (Binder, TcType))] -> MatchLocals
matchBinderLocals entries = MatchLocals entries []

-- | Run the body of a match row with its bindings in scope and its lazy
-- pattern selectors around the result.
withMatchLocals :: MatchLocals -> ValueM Expr -> ValueM Expr
withMatchLocals locals action = do
  selectors <- sequence (matchLocalSelectors locals)
  body <- withLocals (matchLocalBinders locals) action
  pure (foldr ExLet body selectors)

data ValueGroup
  = FunctionGroup !Entity !Text ![Syn.Match] !TcType
  | PatternGroup !Entity !Text !(Syn.Rhs Syn.Expr) !TcType

-- | A top-level pattern binding with several binders, such as
-- @(low, high) = range x@, with the checked type of its right-hand side.
data TopPatternGroup = TopPatternGroup !Syn.Pattern !(Syn.Rhs Syn.Expr) !TcType

data LocalValueGroup
  = LocalNamedGroup !ValueGroup
  | -- | @!x = e@ where @x@ has a signature or a polymorphic type. The
    -- annotation gives the instance of the type that forces the value.
    LocalForcedGroup !ValueGroup !TcAnnotation
  | LocalPatternGroup !Syn.Pattern !(Syn.Rhs Syn.Expr) !TcType !PatternForce
  | -- | @?x = e@ with the checked type of @e@.
    LocalImplicitParamGroup !Text !(Syn.Rhs Syn.Expr) !TcType

-- | How a local pattern binding is matched before the body.
data PatternForce
  = LazyPattern
  | -- | A strict pattern. The types instantiate the type variables of the
    -- right-hand side, when the type checker generalized the binding.
    StrictPattern ![TcType]

data LocalAllocation
  = LocalNamedAllocation !Entity !Binder !TcType !ValueGroup !(Maybe TcAnnotation)
  | LocalPatternAllocation !Syn.Pattern !(Syn.Rhs Syn.Expr) !Binder !TcType ![(Entity, Binder, TcType)] !PatternForce
  | LocalImplicitParamAllocation !Text !(Syn.Rhs Syn.Expr) !Binder !TcType

data TopValue = TopValue
  { topCoreName :: !Name,
    topType :: !TcType,
    topGroup :: !ValueGroup
  }

data Dictionary = Dictionary
  { dictionaryPredicate :: !Pred,
    dictionaryBinder :: !Binder
  }

-- | The superclass projections that one binding body shares. A projection is
-- a chain of cases on a dictionary, so a body that selects the same
-- superclass many times becomes much smaller when each chain has a name.
--
-- The scope holds only projections that the enclosing body can bind. A
-- construct that brings a new dictionary or type variable into scope opens
-- its own scope, so a projection never leaves the scope of its binder.
--
-- The key has the type of the projection too, for the same reason as in
-- 'vsModuleDictionaries'.
data EvidenceScope = EvidenceScope
  { evidenceCache :: !(Map (Ev.EvTerm, Type) Binder),
    evidenceBindsRev :: ![Bind]
  }

prepareValueInterface :: TcInterface -> PreparedValueInterface
prepareValueInterface interface =
  PreparedValueInterface
    { preparedTypes = termTypes,
      preparedConstructorInfos = constructorInfos,
      preparedNewtypeConstructors = newtypes,
      preparedNewtypeTyCons =
        Map.fromList
          [ (Tc.tyConKey (dtiTyCon dataType), dataType)
          | dataType <- tcInterfaceDataTypes interface,
            dtiFlavor dataType == NewtypeTyCon
          ],
      preparedNewtypeAxioms =
        Map.fromList
          [ ((tyConPackageId tyCon, tyConModuleName tyCon, dtiName dataType), dataType)
          | dataType <- tcInterfaceDataTypes interface,
            dtiFlavor dataType == NewtypeTyCon,
            let tyCon = dtiTyCon dataType
          ],
      preparedFamilyConstructors = familyConstructors,
      preparedFamilyInstances =
        Map.fromListWith
          (flip (<>))
          [ ((tyConPackageId family, tyConModuleName family, tyConName family), [info])
          | info <- tcInterfaceDataFamilyInstances interface,
            TcTyCon family _ <- [dfiiFamilyType info]
          ],
      preparedPatSyns = Map.fromList [(patSynKey info, info) | info <- tcInterfacePatSyns interface],
      preparedForeignImports = Map.fromList (tcInterfaceForeignImports interface),
      preparedTagDataTypes = tagDataTypes,
      preparedClassMethods =
        Map.fromList
          [ (Tc.tyConKey (ciTyCon info), map fst (ciMethods info))
          | info <- tcInterfaceClasses interface
          ],
      preparedClassSuperClasses =
        Map.fromList
          [ (Tc.tyConKey (ciTyCon info), ciSuperClassTypes info)
          | info <- tcInterfaceClasses interface
          ]
    }
  where
    termTypes =
      -- Preserve on-demand decoding of imported schemes and dictionary types.
      LazyMap.fromList
        ( [ (key, schemeType scheme)
          | (key@(GlobalTerm {}), scheme) <- tcInterfaceTerms interface
          ]
            <> [ (GlobalTerm (PackageId package) moduleName' (iiDictName info), iiDictType info)
               | info <- tcInterfaceInstances interface,
                 let (package, moduleName') = iiDictOrigin info
               ]
        )
    schemeType (ForAll [] [] ty) = ty
    schemeType (ForAll variables [] ty) = foldr TcForAllTy ty variables
    schemeType (ForAll [] predicates ty) = TcQualTy predicates ty
    schemeType (ForAll variables predicates ty) = foldr TcForAllTy (TcQualTy predicates ty) variables

    constructorInfos =
      Map.fromListWith
        (<>)
        ( [ (dciName constructor, [constructor])
          | dataType <- tcInterfaceDataTypes interface,
            constructor <- dtiConstructors dataType
          ]
            <> [ (dciName constructor, [constructor])
               | info <- tcInterfaceDataFamilyInstances interface,
                 constructor <- dfiiConstructors info
               ]
        )
    newtypes =
      Map.fromList
        [ (GlobalTerm package moduleName' (dciName constructor), dataType)
        | dataType <- tcInterfaceDataTypes interface,
          dtiFlavor dataType == NewtypeTyCon,
          constructor <- dtiConstructors dataType,
          let (package, moduleName') = dciOrigin constructor
        ]
    familyConstructors =
      Map.fromList
        [ (GlobalTerm (tyConPackageId tyCon) (tyConModuleName tyCon) constructorName, info)
        | info <- tcInterfaceDataFamilyInstances interface,
          let tyCon = dfiiRepresentationTyCon info,
          constructorName <- dfiiConstructorNames info
        ]
    -- Constructor tag operations use the declaration order of data constructors.
    tagDataTypes =
      Map.fromList
        [ ((tyConPackageId tyCon, tyConModuleName tyCon, tyConName tyCon), dataType)
        | dataType <- tcInterfaceDataTypes interface,
          dtiFlavor dataType == DataTyCon,
          let constructors = dtiConstructors dataType,
          not (null constructors),
          let tyCon = dtiTyCon dataType
        ]

-- | With a module name for coverage, the desugarer puts tick boxes in the
-- values, and the result has the boxes. See "Aihc.Fc.Coverage".
desugarValues :: RuntimeErrorFunctions -> Maybe GlobalName -> Maybe Text -> ConvertEnv -> TypeOf.TypeEnv -> [TcBindingResult] -> ValueFacts -> (PackageId, Text) -> Syn.Module -> Either String ([Decl], Maybe CoverageModule)
desugarValues runtimeErrors ignoredAssert coverage convertEnv typeEnv bindings interface moduleOrigin checked = do
  let -- Bindings carry the key they are registered under, so this indexes
      -- them without reattaching a module of its own.
      localTypes =
        Map.fromList
          [ (tbKey binding, tbType binding)
          | binding <- bindings
          ]
      initialState =
        ValueState
          { vsNextUnique = 1000,
            vsRuntimeErrors = runtimeErrors,
            vsIgnoredAssert = ignoredAssert,
            vsMatchContext = Nothing,
            vsExprSpan = Nothing,
            vsModuleOrigin = moduleOrigin,
            vsModuleSource = Syn.moduleSource checked,
            vsConvertEnv = convertEnv,
            vsBindingTypes = localTypes,
            vsFacts = interface,
            vsLocals = Map.empty,
            vsDictionaries = Map.empty,
            vsGivenEqualities = [],
            vsEvidenceScope = Nothing,
            vsModuleDictionaries = Map.empty,
            vsModuleDictionaryDeclsRev = [],
            vsTypeEnv = typeEnv,
            vsJoinArgument = Nothing,
            vsMatchers = Set.empty,
            vsCmdBranches = Map.empty,
            vsClosedTypes = Map.empty,
            vsCoverage = (\name -> CoverageState name [] 0 True) <$> coverage
          }
  (declarations, final) <- runStateT (desugarModuleValues checked) initialState
  pure $ case vsCoverage final of
    Nothing -> (declarations, Nothing)
    Just state ->
      let (module', finished) = finishCoverage (coverageModule state) (reverse (coverageBoxesRev state)) declarations
       in (finished, Just module')

desugarModuleValues :: Syn.Module -> ValueM [Decl]
desugarModuleValues checked = do
  phaseOne <- concat <$> mapM desugarEarlyDecl (Syn.moduleDecls checked)
  instances <- concat <$> mapM desugarInstanceDecl (Syn.moduleDecls checked)
  patSyns <- concat <$> mapM desugarPatSynDecl (Syn.moduleDecls checked)
  (groups, patternGroups) <- groupValues (Syn.moduleDecls checked)
  tops <- mapM allocateTopValue groups
  let specs = inlinePragmaSpecs (Syn.moduleDecls checked)
  values <- mapM (desugarTopValue specs) tops
  patternValues <- concat <$> mapM desugarTopPatternGroup patternGroups
  rules <- concat <$> mapM desugarRulesDecl (Syn.moduleDecls checked)
  wrappers <- desugarConstructorWrappers
  dictionaries <- gets (reverse . vsModuleDictionaryDeclsRev)
  compactStringValues (phaseOne <> wrappers <> instances <> patSyns <> map DeclVal (dictionaries <> values <> patternValues) <> rules)

-- | The rules of a @RULES@ pragma. Any other declaration gives none.
desugarRulesDecl :: Syn.Decl -> ValueM [Decl]
desugarRulesDecl declaration =
  case Syn.peelDeclSourceSpan declaration of
    Syn.DeclRules rules -> concat <$> mapM desugarRule rules
    _ -> pure []

-- | One rewrite rule. The type checker annotated the rule with the type
-- of the function from its pattern variables to its sides, closed over its
-- type variables and residual constraints; the rule abstracts over those
-- type variables, the dictionaries of those constraints, and the pattern
-- variables, in that order. A rule the checker rejected has no annotation
-- and gives nothing: its error was reported.
desugarRule :: Syn.RuleDecl -> ValueM [Decl]
desugarRule rule =
  case Syn.ruleTc rule of
    Nothing -> pure []
    Just ruleType -> do
      let (typeVariables, afterForAlls) = peelForAlls ruleType
          (predicates, bodyType) = peelConstraints afterForAlls
          (binderTypes, resultType) = peelFunctions (length (Syn.ruleBinders rule)) bodyType
      typeBinders <- convertTypeBinders typeVariables
      withTypeVariables typeVariables $ do
        dictionaries <- mapM freshDictionaryBinder predicates
        binders <- zipWithM ruleBinder (Syn.ruleBinders rule) binderTypes
        ty <- convertCheckedType resultType
        let side expression =
              withoutCoverage $
                withDictionaryScope (zipWith Dictionary predicates dictionaries) $
                  withLocals [(key, (binder, binderType)) | (key, binder, binderType) <- binders] (desugarExpr expression)
        lhs <- side (Syn.ruleLhs rule)
        rhs <- side (Syn.ruleRhs rule)
        pure
          [ DeclRule
              RuleDecl
                { ruleName = Syn.ruleName rule,
                  ruleActivation = convertRuleActivation (Syn.ruleActivation rule),
                  ruleTypeBinders = typeBinders,
                  ruleBinders = dictionaries <> [binder | (_, binder, _) <- binders],
                  ruleType = ty,
                  ruleLhs = lhs,
                  ruleRhs = rhs
                }
          ]
  where
    ruleBinder binder binderType =
      case binderTermKey (Syn.ruleBinderName binder) of
        Nothing -> failValue ("rule binder without a resolved name: " <> T.unpack (Syn.unqualifiedNameText (Syn.ruleBinderName binder)))
        Just key -> do
          fcBinder <- freshBinder (Syn.unqualifiedNameText (Syn.ruleBinderName binder)) binderType
          pure (key, fcBinder, binderType)

convertRuleActivation :: Maybe Syn.RuleActivation -> RuleActivation
convertRuleActivation activation =
  case activation of
    Nothing -> AlwaysActive
    Just (Syn.RuleActiveAfter phase) -> ActiveAfter phase
    Just (Syn.RuleActiveBefore phase) -> ActiveBefore phase
    Just Syn.RuleNeverActive -> NeverActive

-- | Whether one top-level term of the module is visible to other modules.
--
-- Only an exported name needs a symbol that other modules can reach; a
-- private one is the module's own business. Synthesised names that no
-- export list can mention decide their visibility at the site that builds
-- them.
termVisibility :: Text -> ValueM Vis
termVisibility name = gets (\state -> exportedVis (vsConvertEnv state) ResolutionNamespaceTerm name)

-- | Make the matcher and the builder of a pattern synonym. The matcher
-- @$mP@ takes the scrutinee, a success continuation with the argument
-- values, and a failure value. The builder @$bP@ is an ordinary function
-- from the checked builder equations. The type checker registers both
-- types.
desugarPatSynDecl :: Syn.Decl -> ValueM [Decl]
desugarPatSynDecl declaration =
  case patSynDeclAnnotation declaration of
    Just (annotation, patSyn) -> do
      moduleOrigin <- gets vsModuleOrigin
      key <- requiredBinderKey (Syn.patSynDeclName patSyn)
      facts <- gets vsFacts
      info <-
        case patSynOf key facts of
          Just info -> pure info
          Nothing -> failValue ("pattern synonym does not have checked information: " <> T.unpack (Syn.unqualifiedNameText (Syn.patSynDeclName patSyn)))
      matcher <- desugarPatSynHelper moduleOrigin "$m" info [Syn.patSynMatcher annotation]
      builder <- traverse (desugarPatSynHelper moduleOrigin "$b" info) (Syn.patSynBuilder annotation)
      selectors <- mapM (desugarPatSynSelector moduleOrigin) (Syn.patSynSelectors annotation)
      pure (matcher : maybeToList builder <> selectors)
    Nothing -> pure []

patSynDeclAnnotation :: Syn.Decl -> Maybe (Syn.PatSynEquations, Syn.PatSynDecl)
patSynDeclAnnotation = go
  where
    go declaration =
      case declaration of
        Syn.DeclSourceSpan _ inner -> go inner
        Syn.DeclError _ inner -> go inner
        Syn.DeclTc _ inner -> go inner
        Syn.DeclPatSyn patSyn -> (,patSyn) <$> Syn.patSynDeclEquations patSyn
        _ -> Nothing

-- | The matcher or the builder of a pattern synonym as an ordinary
-- top-level function. The type checker registers its type.
desugarPatSynHelper :: (PackageId, Text) -> Text -> PatSynInfo -> [Syn.Match] -> ValueM Decl
desugarPatSynHelper moduleOrigin prefix info matches = do
  helperType <- lookupBindingType (patSynHelperKey moduleOrigin prefix info)
  body <- desugarMatches helperType matches
  ty <- convertCheckedType helperType
  -- No export list mentions a @$m@ or @$b@ name, so the helper follows the
  -- synonym that it belongs to.
  vis <- termVisibility (psiName info)
  pure (DeclVal (ValDecl vis (topName moduleOrigin (patSynHelperName prefix info)) ty body InlineDefault))

-- | The field selector of a record pattern synonym as an ordinary
-- top-level function. The type checker checks its equation against the
-- pattern of the synonym and registers its type.
desugarPatSynSelector :: (PackageId, Text) -> (Text, Syn.Match) -> ValueM Decl
desugarPatSynSelector moduleOrigin (label, match) = do
  let (package, moduleName') = moduleOrigin
  selectorType <- lookupBindingType (GlobalTerm package moduleName' label)
  body <- desugarMatches selectorType [match]
  ty <- convertCheckedType selectorType
  vis <- termVisibility label
  pure (DeclVal (ValDecl vis (topName moduleOrigin label) ty body InlineDefault))

patSynHelperName :: Text -> PatSynInfo -> Text
patSynHelperName prefix info = prefix <> psiName info

patSynHelperKey :: (PackageId, Text) -> Text -> PatSynInfo -> Entity
patSynHelperKey (package, moduleName') prefix info = GlobalTerm package moduleName' (patSynHelperName prefix info)

-- | The pattern synonym that a constructor pattern uses, with the checked
-- annotation of the use.
patternPatSyn :: Syn.Pattern -> ValueM (Maybe (PatSynInfo, TcAnnotation))
patternPatSyn pattern' = do
  facts <- gets vsFacts
  pure $ do
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    info <- patSynOf key facts
    annotation <- constructorPatternAnnotation pattern'
    pure (info, annotation)

-- Type checker information

-- | The annotation of a pattern that has only a type.
typePattern :: TcType -> TcPatternAnnotation
typePattern = fromTcAnnotation . typeAnnotation

-- | The checked type of the information of a pattern wrapper, if it is
-- one.
patternInfoType :: Syn.PatternTc -> Maybe TcAnnotation
patternInfoType item =
  case item of
    Syn.PatternType annotation -> Just (toTcAnnotation annotation)
    _ -> Nothing

-- | The proof of the cast of a name, if the name has a cast that needs
-- one.
nameCastProof :: Syn.Name -> Maybe Ev.Coercion
nameCastProof name =
  case Syn.nameCast name of
    Just (TcCastAnnotation (Just proof) _) -> Just proof
    _ -> Nothing

-- | The annotation nearest to the constructor of a pattern. The type
-- checker puts the annotation of the use, with its type arguments, on the
-- constructor pattern. An outer annotation, as the one on a lambda
-- argument, has only the type of the pattern.
constructorPatternAnnotation :: Syn.Pattern -> Maybe TcAnnotation
constructorPatternAnnotation pattern' =
  case pattern' of
    Syn.PTc info inner -> constructorPatternAnnotation inner <|> patternInfoType info
    Syn.PSourceSpan _ inner -> constructorPatternAnnotation inner
    Syn.PParen inner -> constructorPatternAnnotation inner
    Syn.PStrict inner -> constructorPatternAnnotation inner
    Syn.PIrrefutable inner -> constructorPatternAnnotation inner
    Syn.PAs _ inner -> constructorPatternAnnotation inner
    Syn.PTypeSig inner _ -> constructorPatternAnnotation inner
    _ -> Nothing

patternAnnotation :: Syn.Pattern -> Maybe TcAnnotation
patternAnnotation pattern' =
  case pattern' of
    Syn.PTc info inner -> patternInfoType info <|> patternAnnotation inner
    Syn.PSourceSpan _ inner -> patternAnnotation inner
    Syn.PParen inner -> patternAnnotation inner
    Syn.PStrict inner -> patternAnnotation inner
    Syn.PIrrefutable inner -> patternAnnotation inner
    Syn.PAs _ inner -> patternAnnotation inner
    Syn.PTypeSig inner _ -> patternAnnotation inner
    Syn.PLit match _ -> literalMatchAnnotation match
    Syn.PNegLit match _ -> literalMatchAnnotation match
    Syn.PNPlusK match _ _ -> nameAnnotation (Syn.nPlusKFromInteger match)
    _ -> Nothing

-- | The checked type of an overloaded literal pattern. The type checker
-- gives the conversion of the literal the scrutinee type as its type.
literalMatchAnnotation :: Syn.LiteralMatch -> Maybe TcAnnotation
literalMatchAnnotation match =
  case match of
    Syn.LiteralMatchOverloaded overloaded -> nameAnnotation (Syn.overloadedLiteralConversion overloaded)
    _ -> Nothing

-- | The first checked type of a name.
nameAnnotation :: Syn.Name -> Maybe TcAnnotation
nameAnnotation = fmap toTcAnnotation . Syn.nameTc

firstPatternPatSyn :: Syn.Match -> ValueM (Maybe (PatSynInfo, TcAnnotation))
firstPatternPatSyn match =
  case Syn.matchPats match of
    pattern' : _ -> patternPatSyn pattern'
    [] -> pure Nothing

-- | The matcher of a pattern synonym applied to the type arguments of one
-- use. The matcher quantifies the pattern synonym variables, the
-- representation of its result and the result variable. The use gives the
-- pattern synonym arguments, and the result type gives the last two.
patSynMatcherReference :: PatSynInfo -> TcAnnotation -> TcType -> ValueM Expr
patSynMatcherReference info annotation resultType = do
  let (package, moduleName') = psiOrigin info
      matcherKey = GlobalTerm package moduleName' (patSynHelperName "$m" info)
      ForAll patternVariables _ _ = psiScheme info
      typeArguments = tcAnnTypeArgs annotation
  matcherType <- lookupBindingType matcherKey
  unless (length patternVariables == length typeArguments) $
    failValue ("pattern synonym use does not have the type arguments of its declaration: " <> T.unpack (psiName info))
  -- The matcher quantifies the universal variables and then the
  -- representation of the result and the result variable. The use gives the
  -- universal arguments and then the existential arguments.
  let (matcherVariables, _) = peelForAlls matcherType
      universalCount = length matcherVariables - 2
  unless (universalCount >= 0 && universalCount <= length typeArguments) $
    failValue ("pattern synonym matcher does not quantify the universal variables, the result representation and the result: " <> T.unpack (psiName info))
  universalTypes <- mapM convertCheckedType (take universalCount typeArguments)
  -- The matcher is polymorphic in the representation of its result, so a
  -- use gives that representation before the result type itself.
  resultRepresentation <- checkedRuntimeRep resultType
  convertedResultType <- convertCheckedType resultType
  let types = universalTypes <> [resultRepresentation, convertedResultType]
      matcherName = Name (patSynHelperName "$m" info) SortValue (OriginTop package moduleName')
  modify' (\state -> state {vsMatchers = Set.insert matcherName (vsMatchers state)})
  pure (foldl ExTyApp (ExVar matcherName) types)

-- | The absurd expression that reports a failed match on one binder.
emptyCaseFailure :: TcType -> Binder -> ValueM Expr
emptyCaseFailure resultType binder = do
  resultType' <- convertCheckedType resultType
  pure (ExAbsurd (ExVar (binderName binder)) resultType')

-- | Compile a row whose first pattern uses a pattern synonym. The matcher
-- gets the argument, a continuation over the fields, and the failure. The
-- fields become new match columns.
desugarPatSynPattern :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> MatchWork -> [MatchWork] -> PatSynInfo -> TcAnnotation -> ValueM Expr
desugarPatSynPattern resultType fallback argument arguments argumentTypes (match, locals) rest info annotation = do
  (ty, restTypes) <- requiredArgumentTypes argumentTypes
  pattern' <-
    case Syn.matchPats match of
      pattern' : _ -> pure pattern'
      [] -> failValue "pattern synonym row has no pattern"
  failure <-
    if null rest
      then maybe (emptyCaseFailure resultType argument) pure fallback
      else desugarMatchArguments resultType fallback (argument : arguments) argumentTypes rest
  shareFailure resultType (Just failure) $ \shared -> do
    failureExpression <- maybe (emptyCaseFailure resultType argument) pure shared
    extra <- patternMatchBindings pattern' argument ty
    let match' = match {Syn.matchPats = patternChildren pattern' <> drop 1 (Syn.matchPats match)}
    desugarPatSynCall info annotation resultType argument pattern' failureExpression $ \fields fieldTypes ->
      desugarMatchArguments resultType (Just failureExpression) (fields <> arguments) (fieldTypes <> restTypes) [(match', locals <> matchBinderLocals extra)]

-- | Match one binder against a pattern synonym pattern with a success
-- continuation.
desugarPatSynWithFailure :: TcType -> Binder -> Syn.Pattern -> PatSynInfo -> TcAnnotation -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarPatSynWithFailure resultType binder pattern' info annotation success failure = do
  failure' <- maybe (emptyCaseFailure resultType binder) pure failure
  shareFailure resultType (Just failure') $ \shared -> do
    failureExpression <- maybe (emptyCaseFailure resultType binder) pure shared
    desugarPatSynCall info annotation resultType binder pattern' failureExpression $ \fields fieldTypes ->
      desugarDoChildPatterns resultType (zip3 fields fieldTypes (patternChildren pattern')) success (Just failureExpression)

-- | Call the matcher of a pattern synonym on one binder. The matcher gets
-- the type arguments, the required dictionaries, the scrutinee, the
-- continuation, and the failure. The continuation binds the existential
-- type variables, the provided dictionaries, and the fields. The body
-- function gets the field binders and their types.
desugarPatSynCall :: PatSynInfo -> TcAnnotation -> TcType -> Binder -> Syn.Pattern -> Expr -> ([Binder] -> [TcType] -> ValueM Expr) -> ValueM Expr
desugarPatSynCall info annotation resultType scrutinee pattern' failureExpression body = do
  let children = patternChildren pattern'
      (requiredTerms, providedTerms) = splitAt (length (psiReqTheta info)) (tcAnnEvidenceTerms annotation)
      providedPredicates = [predicate | Ev.EvGiven predicate <- providedTerms]
      typeVariables = tcAnnTypeBinders annotation
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    fieldTypes <- mapM requiredPatternType children
    fields <- zipWithM freshPatternBinder children fieldTypes
    dictionaries <- mapM freshDictionaryBinder providedPredicates
    requiredArguments <- mapM desugarEvidence requiredTerms
    matcher <- patSynMatcherReference info annotation resultType
    castScrutinee <- castPatternScrutinee pattern' (ExVar (binderName scrutinee))
    body' <- withAlternativeScope (not (null typeBinders)) (zipWith Dictionary providedPredicates dictionaries) (body fields fieldTypes)
    unitType <- patSynMatcherUnitType info
    -- Neither continuation can be a value of the result type, which may be
    -- unlifted, so one with no argument of its own takes a unit.
    successBinders <- if null fields then pure <$> freshBinder "_pattern_success" unitType else pure fields
    failureBinder <- freshBinder "_pattern_failure" unitType
    let continuation = foldr ExTyLam (foldr ExLam (foldr ExLam body' successBinders) dictionaries) typeBinders
        failure = ExLam failureBinder failureExpression
    pure (ExApp (ExApp (ExApp (foldl ExApp matcher requiredArguments) castScrutinee) continuation) failure)

-- | The unit a pattern synonym matcher hands a continuation that has no
-- argument of its own. Reading the type from the matcher's own signature
-- keeps the call in step with the declaration.
patSynMatcherUnitType :: PatSynInfo -> ValueM TcType
patSynMatcherUnitType info = do
  let (package, moduleName') = psiOrigin info
  matcherType <- lookupBindingType (GlobalTerm package moduleName' (patSynHelperName "$m" info))
  let (_, qualified) = peelForAlls matcherType
      (_, body) = peelConstraints qualified
  case body of
    TcFunTy _ (TcFunTy _ (TcFunTy (TcFunTy domain _) _)) -> pure domain
    _ -> failValue ("pattern synonym matcher does not take a failure continuation: " <> T.unpack (psiName info))

desugarEarlyDecl :: Syn.Decl -> ValueM [Decl]
desugarEarlyDecl declaration =
  case annotatedForeignDecl declaration of
    Just (annotation, foreignPlan, foreignDecl)
      | Syn.foreignDirection foreignDecl == Syn.ForeignExport -> desugarForeignExport annotation foreignPlan foreignDecl
      | otherwise -> desugarForeign foreignPlan foreignDecl
    Nothing ->
      case declaration of
        Syn.DeclClass classDecl
          | Just classAnnotation <- Syn.classDeclTc classDecl ->
              (<>)
                <$> desugarClassSelectors classDecl classAnnotation
                <*> desugarClassDefaults classDecl
        Syn.DeclTc _ inner -> desugarEarlyDecl inner
        Syn.DeclSourceSpan _ inner -> desugarEarlyDecl inner
        Syn.DeclError _ inner -> desugarEarlyDecl inner
        Syn.DeclData dataDecl -> desugarRecordSelectors (Syn.dataDeclConstructors dataDecl)
        Syn.DeclNewtype newtypeDecl -> desugarRecordSelectors (maybeToList (Syn.newtypeDeclConstructor newtypeDecl))
        Syn.DeclDataFamilyInst familyInst -> desugarRecordSelectors (Syn.dataFamilyInstConstructors familyInst)
        _ -> pure []

-- | Make one selector function for each record label of a data or newtype
-- declaration. The type checker registers the selector type. A data
-- selector matches each constructor that has the label. A newtype selector
-- casts with the representation axiom.
desugarRecordSelectors :: [Syn.DataConDecl] -> ValueM [Decl]
desugarRecordSelectors declarations = do
  moduleOrigin <- gets vsModuleOrigin
  facts <- gets vsFacts
  let constructors =
        [ constructor
        | name <- concatMap recordConstructorNames declarations,
          constructor <- constructorsAt moduleOrigin name facts
        ]
      labels =
        List.nub
          [ label
          | constructor <- constructors,
            field <- dciFields constructor,
            Just label <- [dcfiLabel field]
          ]
  bindingTypes <- gets vsBindingTypes
  -- A field whose type mentions an existential variable has no selector,
  -- so the type checker gives it no binding type.
  -- A duplicate record field has a selector with its own name.
  let (package, moduleName') = moduleOrigin
      selectorNames = Syn.recordSelectorNames declarations
      selectorOf label = Map.findWithDefault label label selectorNames
      selectable label = Map.member (GlobalTerm package moduleName' (selectorOf label)) bindingTypes
      constructorCount = sum (map dataConDeclCount declarations)
  mapM (\label -> desugarRecordSelector constructorCount constructors label (selectorOf label)) (filter selectable labels)

-- | The number of constructors that one constructor declaration declares.
dataConDeclCount :: Syn.DataConDecl -> Int
dataConDeclCount declaration =
  case declaration of
    Syn.DataConSourceSpan _ inner -> dataConDeclCount inner
    Syn.GadtCon _ _ _ constructors _ -> length constructors
    _ -> 1

recordConstructorNames :: Syn.DataConDecl -> [Text]
recordConstructorNames declaration =
  case declaration of
    Syn.DataConSourceSpan _ inner -> recordConstructorNames inner
    Syn.RecordCon _ _ _ constructor _ -> [Syn.unqualifiedNameText constructor]
    Syn.GadtCon _ _ _ constructors (Syn.GadtRecordBody _ _) -> map Syn.unqualifiedNameText constructors
    _ -> []

desugarRecordSelector :: Int -> [DataConInfo] -> Text -> Text -> ValueM Decl
desugarRecordSelector constructorCount constructors label selector = do
  moduleOrigin <- gets vsModuleOrigin
  let (package, moduleName') = moduleOrigin
  bindingTypes <- gets vsBindingTypes
  selectorType <-
    case Map.lookup (GlobalTerm package moduleName' selector) bindingTypes of
      Just ty -> pure ty
      Nothing -> failValue ("record selector does not have a checked type: " <> T.unpack selector)
  let (typeVariables, afterForAlls) = peelForAlls selectorType
      (predicates, body) = peelConstraints afterForAlls
  (scrutineeType, fieldType) <-
    case body of
      TcFunTy argument result -> pure (argument, result)
      _ -> failValue ("record selector does not have a function type: " <> T.unpack selector)
  withTypeVariables typeVariables $ do
    dictionaries <- mapM freshDictionaryBinder predicates
    argument <- freshBinder "$record" scrutineeType
    selection <- desugarRecordSelection constructorCount label scrutineeType fieldType argument constructors
    typeBinders <- convertTypeBinders typeVariables
    selectorType' <- convertCheckedType selectorType
    vis <- termVisibility selector
    pure
      ( DeclVal
          ValDecl
            { valVis = vis,
              valInline = InlineDefault,
              valName = topName moduleOrigin selector,
              valType = selectorType',
              valBody = foldr ExTyLam (foldr ExLam selection (dictionaries <> [argument])) typeBinders
            }
      )

desugarRecordSelection :: Int -> Text -> TcType -> TcType -> Binder -> [DataConInfo] -> ValueM Expr
desugarRecordSelection constructorCount label scrutineeType fieldType argument constructors = do
  facts <- gets vsFacts
  let constructorKey constructor =
        let (package, moduleName') = dciOrigin constructor
         in GlobalTerm package moduleName' (dciName constructor)
      newtypeInfos = [dataType | constructor <- constructors, Just dataType <- [newtypeConstructorOf (constructorKey constructor) facts]]
      familyInfos = [info | constructor <- constructors, Just info <- [familyConstructorOf (constructorKey constructor) facts]]
  case (newtypeInfos, familyInfos) of
    -- A data-family constructor matches the representation type: cast the
    -- record with the family axiom first, as a pattern on it does. A
    -- newtype instance has no constructor in System FC, so its field is
    -- the record cast with the representation axiom as well.
    ([], info : _) -> do
      instanceArguments <- familyInstanceArguments info scrutineeType
      axiomArguments <- familyAxiomArguments info instanceArguments
      let familyCoercion = CoAxiom (familyAxiomName info) axiomArguments
          record = ExVar (binderName argument)
      if dfiiIsNewtype info
        then pure (ExCast record (CoTrans familyCoercion (CoAxiom (familyRepresentationAxiomName info) axiomArguments)))
        else do
          caseBinder <- freshBinder "$record_scrut" (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
          fieldType' <- convertCheckedType fieldType
          alternatives <- concat <$> mapM (recordSelectorAlternative label scrutineeType fieldType) constructors
          failure <- recordSelectorFailure constructorCount label fieldType constructors
          pure (caseFromList (ExCast record familyCoercion) (Just caseBinder) fieldType' (alternatives <> failure))
    (dataType : _, _) -> do
      typeArguments <-
        case scrutineeType of
          TcTyCon _ arguments -> pure arguments
          _ -> failValue ("newtype record selector does not select from a type constructor: " <> T.unpack label)
      convertedArguments <- convertNewtypeAxiomArguments dataType typeArguments
      let tyCon = dtiTyCon dataType
          axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
      pure (ExCast (ExVar (binderName argument)) (CoAxiom axiom convertedArguments))
    ([], []) -> do
      caseBinder <- freshBinder "$record_scrut" scrutineeType
      fieldType' <- convertCheckedType fieldType
      alternatives <- concat <$> mapM (recordSelectorAlternative label scrutineeType fieldType) constructors
      failure <- recordSelectorFailure constructorCount label fieldType constructors
      pure (caseFromList (ExVar (binderName argument)) (Just caseBinder) fieldType' (alternatives <> failure))

-- | The default alternative of a record selector, when a constructor of
-- the type does not have the field. The count is the number of all
-- constructors of the type, also those that are not records. As in GHC,
-- the alternative calls @recSelError@, which throws a 'RecSelError' that a
-- program can catch.
recordSelectorFailure :: Int -> Text -> TcType -> [DataConInfo] -> ValueM [Alt]
recordSelectorFailure constructorCount label fieldType constructors
  | length (filter (any ((== Just label) . dcfiLabel) . dciFields) constructors) >= constructorCount = pure []
  | otherwise = do
      function <- gets (recordSelectorErrorFunction . vsRuntimeErrors)
      case function of
        Nothing -> pure []
        Just global -> do
          call <- runtimeErrorCall global fieldType label
          pure [Alt AltDefault [] [] body | Just body <- [call]]

recordSelectorAlternative :: Text -> TcType -> TcType -> DataConInfo -> ValueM [Alt]
recordSelectorAlternative label scrutineeType fieldType constructor =
  case List.findIndex ((== Just label) . dcfiLabel) (dciFields constructor) of
    Nothing -> pure []
    Just index -> do
      substitution <- fromMaybe Map.empty <$> constructorSubstitution constructor scrutineeType
      let (package, moduleName') = dciOrigin constructor
          constructorNameOf = Name (dciName constructor) SortDataConstructor (OriginTop package moduleName')
          existentials = dciExTyVars constructor
          reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields constructor]
      typeBinders <- convertTypeBinders existentials
      withTypeVariables existentials $ do
        -- The match of the result type gives each universal variable its
        -- type in the selector, also one that an equality of the context
        -- fixes: the selector of @wsSetup@ in @dejafu@ selects from
        -- @Program (WithSetup x) n a@, and the context @pty ~ WithSetup x@
        -- of the constructor becomes @WithSetup x ~ WithSetup x@.
        let theta = map (applySubstPred substitution) (dciTheta constructor)
        dictionaries <- mapM freshDictionaryBinder theta
        leafGroups <- freshLeafBinders "$field" (zip (map dcfiLabel (dciFields constructor)) reps)
        let leaves = concat leafGroups
            before = sum (map length (take index leafGroups))
            selectedLeaves = take (length (leafGroups !! index)) (drop before leaves)
            -- An existential variable that an equality of the context
            -- fixes is a variable of the selector type too, under another
            -- name. Each one gets a proof @selector variable ~ existential
            -- variable@ from the projection of that equality.
            projections =
              Map.fromList
                [ (tvUnique variable, List.foldl' (\proof project -> project proof) (Ev.GivenCo predicate) path)
                | predicate@(EqPred left right) <- theta,
                  variable <- existentials,
                  Just path <- [argumentPath variable left right]
                ]
            ownFieldType = applySubst substitution (dcfiType (dciFields constructor !! index))
        if Map.null projections
          then do
            selected <- rebuildField fieldType (reps !! index) (map (ExVar . binderName) selectedLeaves)
            pure [Alt (AltData constructorNameOf) typeBinders (dictionaries <> leaves) selected]
          else do
            selected <- rebuildField ownFieldType (reps !! index) (map (ExVar . binderName) selectedLeaves)
            saved <- gets vsDictionaries
            kinds <- valueKinds
            modify' (\state -> state {vsDictionaries = foldr (\(predicate, binder) -> Map.insert (predicateKey kinds predicate) binder) (vsDictionaries state) (zip theta dictionaries)})
            (proof, bindings) <- convertCoercion (Ev.Sym (liftThrough projections ownFieldType))
            modify' (\state -> state {vsDictionaries = saved})
            unless (null bindings) (failValue ("record selector cast needs evidence bindings: " <> T.unpack label))
            pure [Alt (AltData constructorNameOf) typeBinders (dictionaries <> leaves) (ExCast selected proof)]

-- | The projections that lead from two equal types to the place where the
-- right one has a variable, outermost first. A projection goes into an
-- argument of a type constructor ('Ev.NthCo', which counts the arguments
-- from the last one) or into a side of a type application ('Ev.LeftCo',
-- 'Ev.RightCo'). The type checker gives a selector only when such a path
-- reaches the variable and no type family application holds it.
argumentPath :: TyVarId -> TcType -> TcType -> Maybe [Ev.Coercion -> Ev.Coercion]
argumentPath variable left right =
  case (left, right) of
    (_, TcTyVar other) | Tc.sameTyVar variable other -> Just []
    (TcTyCon leftCon leftArguments, TcTyCon rightCon rightArguments)
      | leftCon == rightCon && length leftArguments == length rightArguments ->
          listToMaybe
            [ Ev.NthCo index : path
            | (index, (leftArgument, rightArgument)) <- zip [0 ..] (reverse (zip leftArguments rightArguments)),
              Just path <- [argumentPath variable leftArgument rightArgument]
            ]
    (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
      listToMaybe
        ( [Ev.LeftCo : path | Just path <- [argumentPath variable leftFunction rightFunction]]
            <> [Ev.RightCo : path | Just path <- [argumentPath variable leftArgument rightArgument]]
        )
    _ -> Nothing

-- | A proof that a type with each variable of the map replaced by the left
-- side of its proof equals the type itself.
liftThrough :: Map.Map Unique Ev.Coercion -> TcType -> Ev.Coercion
liftThrough proofs ty
  | not (mentions ty) = Ev.Refl ty
  | otherwise =
      case ty of
        TcTyVar variable -> Map.findWithDefault (Ev.Refl ty) (tvUnique variable) proofs
        TcTyCon tyCon arguments -> Ev.TyConAppCo tyCon arguments (map (liftThrough proofs) arguments) []
        TcFunTy argument result -> Ev.FunCo (liftThrough proofs argument) (liftThrough proofs result)
        TcAppTy function argument -> Ev.AppCo (liftThrough proofs function) (liftThrough proofs argument)
        _ -> Ev.Refl ty
  where
    mentions current =
      case current of
        TcTyVar variable -> Map.member (tvUnique variable) proofs
        TcTyCon _ arguments -> any mentions arguments
        TcFunTy argument result -> mentions argument || mentions result
        TcAppTy function argument -> mentions function || mentions argument
        TcForAllTy _ body -> mentions body
        TcQualTy _ body -> mentions body
        _ -> False

annotatedForeignDecl :: Syn.Decl -> Maybe (TcAnnotation, Maybe TcForeignImportAnnotation, Syn.ForeignDecl)
annotatedForeignDecl = go Nothing
  where
    go maybeType declaration =
      case declaration of
        Syn.DeclTc info inner -> go (Just (typeAnnotation info) <|> maybeType) inner
        Syn.DeclSourceSpan _ inner -> go maybeType inner
        Syn.DeclError _ inner -> go maybeType inner
        Syn.DeclForeign foreignDecl -> (,Syn.foreignPlan foreignDecl,foreignDecl) <$> maybeType
        _ -> Nothing

-- | A foreign import declares no System FC value. Each use of the import
-- desugars to a foreign call, so this only validates the declaration.
desugarForeign :: Maybe TcForeignImportAnnotation -> Syn.ForeignDecl -> ValueM [Decl]
desugarForeign foreignPlan foreignDecl =
  case Syn.foreignCallConv foreignDecl of
    Syn.CPrim -> pure []
    -- A capi import is called like a ccall import once the type checker has
    -- accepted its entity, see 'capiEntityProblem'.
    callConv | callConv == Syn.CCall || callConv == Syn.CApi -> do
      unless (Syn.foreignDirection foreignDecl == Syn.ForeignImport) (failValue "System FC does not accept foreign exports")
      unless (isJust foreignPlan) (failValue "missing checked foreign import plan")
      _ <- convertForeignSafety (Syn.foreignSafety foreignDecl)
      pure []
    callConv -> failValue ("unsupported System FC foreign calling convention: " <> show callConv)

-- | A foreign export becomes a public value whose body is a foreign call
-- with the 'CCallExport' target. The call takes the exported value as its
-- argument and gives it, so the value of the declaration is the exported
-- value, and each pass that walks references sees the exported value.
-- Lowering emits the C function from the call. The value is public, so
-- that no pass drops it as unused.
desugarForeignExport :: TcAnnotation -> Maybe TcForeignImportAnnotation -> Syn.ForeignDecl -> ValueM [Decl]
desugarForeignExport annotation foreignPlan foreignDecl = do
  plan <- maybe (failValue "missing checked foreign export plan") pure foreignPlan
  key <- maybe (failValue "foreign export without a resolved value") pure (binderTermKey (Syn.foreignName foreignDecl))
  exported <- case key of
    GlobalTerm package moduleName' name -> pure (Name name SortValue (OriginTop package moduleName'))
    _ -> failValue "a foreign export must name a top-level value"
  let ty = tcAnnType annotation
  foreignType <- convertCheckedType ty
  dependencies <- foreignImportPlanDependencies ty plan
  moduleOrigin <- gets vsModuleOrigin
  convertEnv <- gets vsConvertEnv
  let symbol = tcForeignSymbol plan
      call =
        ForeignCall
          { foreignCallName = exported,
            foreignCallConvention =
              CCall
                CCallSpec
                  { ccallSymbol = symbol,
                    ccallTarget = CCallExport,
                    ccallSafety = ForeignSafe,
                    ccallArgumentTypes = map (convertCAbiType . tcForeignAbiType) (tcForeignArguments plan),
                    ccallResultType = convertCAbiType (tcForeignAbiType (tcForeignResult plan)),
                    ccallEffect = convertForeignEffect (tcForeignEffect plan)
                  },
            foreignCallDependencies = dependencies,
            foreignCallType = funType convertEnv foreignType foreignType
          }
  pure
    [ DeclVal
        ValDecl
          { valVis = Pub,
            valName = topName moduleOrigin ("$fexport$" <> symbol),
            valType = foreignType,
            valBody = ExForeignCall call [] [ExVar exported],
            valInline = InlineDefault
          }
    ]

-- | The System FC facts of a foreign import: its calling convention and the
-- axioms and constructors that its marshalling needs.
--
-- A @capi@ import of a function or a value does not call its entity: the
-- entity is reached through the C API of a header, so the call names the C
-- wrapper the compiler generates for it instead.  The key is the one of the
-- module that declares the import, so every use spells the same symbol.
foreignCallFacts :: Entity -> TcType -> TcForeignImportInfo -> ValueM (CallingConvention, [ForeignImportDependency])
foreignCallFacts key ty info =
  case info of
    TcForeignPrimImport _ -> pure (Prim, [])
    TcForeignCCallImport safety plan -> do
      convertedSafety <- convertForeignSafetyMark safety
      dependencies <- foreignImportPlanDependencies ty plan
      let symbol = case tcForeignCApi plan of
            Just _ -> capiWrapperSymbol key
            Nothing -> tcForeignSymbol plan
          convention =
            CCall
              CCallSpec
                { ccallSymbol = symbol,
                  ccallTarget = convertForeignTarget (tcForeignTarget plan),
                  ccallSafety = convertedSafety,
                  ccallArgumentTypes = map (convertCAbiType . tcForeignAbiType) (tcForeignArguments plan),
                  ccallResultType = convertCAbiType (tcForeignAbiType (tcForeignResult plan)),
                  ccallEffect = convertForeignEffect (tcForeignEffect plan)
                }
      pure (convention, dependencies)

-- | Desugar a use of a foreign import. The use becomes a saturated foreign
-- call under one lambda for each argument, so a partial use is a function
-- and a full application reduces to the call.
desugarForeignReference :: Name -> Entity -> TcForeignImportInfo -> [Type] -> [Expr] -> ValueM Expr
desugarForeignReference variable key info types evidence = do
  unless (null evidence) (failValue ("foreign import " <> T.unpack (nameText variable) <> " has unexpected evidence arguments"))
  ty <- lookupBindingType key
  foreignType <- convertCheckedType ty
  (convention, dependencies) <- foreignCallFacts key ty info
  let call =
        ForeignCall
          { foreignCallName = primitiveCallName variable info,
            foreignCallConvention = convention,
            foreignCallDependencies = dependencies,
            foreignCallType = foreignType
          }
  instantiated <- instantiateForeignType variable foreignType types
  -- The declared type gives the arity. A type argument can be a function
  -- type, and the call must not take the arguments of that function.
  env <- gets vsTypeEnv
  let arity = length (TypeOf.foreignArgumentTypes env (TypeOf.foreignTypeBody env foreignType))
  binders <- mapM (freshBinderFromType "_foreign_argument") (take arity (TypeOf.foreignArgumentTypes env instantiated))
  pure (foldr ExLam (ExForeignCall call types (map (ExVar . binderName) binders)) binders)

-- | The name of a foreign call. The entity string of a primitive import
-- selects the primitive, as in GHC. Then the name of the import is only an
-- alias of the primitive.
primitiveCallName :: Name -> TcForeignImportInfo -> Name
primitiveCallName variable info =
  case info of
    TcForeignPrimImport (Just entity) -> variable {nameText = entity}
    _ -> variable

-- | Substitute the type arguments of a use for the leading binders of the
-- foreign type.
instantiateForeignType :: Name -> Type -> [Type] -> ValueM Type
instantiateForeignType variable = go
  where
    go ty [] = pure ty
    go ty (argument : rest) =
      case ty of
        TyForAll binder body -> go (TypeOf.substType (binderName binder) argument body) rest
        _ -> failValue ("foreign import " <> T.unpack (nameText variable) <> " has too many type arguments")

convertForeignSafetyMark :: TcForeignSafety -> ValueM ForeignSafety
convertForeignSafetyMark safety =
  case safety of
    TcForeignUnsafe -> pure ForeignUnsafe
    TcForeignSafe -> pure ForeignSafe
    TcForeignInterruptible -> pure ForeignInterruptible

foreignImportPlanDependencies :: TcType -> TcForeignImportAnnotation -> ValueM [ForeignImportDependency]
foreignImportPlanDependencies ty plan = do
  typeDependencies <- foreignTypeNewtypeDependencies ty
  let pointerMarshals = case tcForeignTarget plan of
        TcForeignWrapper pointer -> [pointer]
        TcForeignFunctionAddress pointer -> [pointer]
        _ -> []
  marshalDependencies <- concat <$> mapM foreignMarshalDependencies (pointerMarshals <> tcForeignArguments plan <> [tcForeignResult plan])
  pure (List.nub (typeDependencies <> marshalDependencies))

foreignTypeNewtypeDependencies :: TcType -> ValueM [ForeignImportDependency]
foreignTypeNewtypeDependencies ty = do
  facts <- gets vsFacts
  pure (go facts ty)
  where
    go newtypes current =
      case current of
        TcTyVar {} -> []
        TcMetaTv {} -> []
        TcArrowTy -> []
        TcTyLit {} -> []
        TcTyCon tyCon arguments ->
          [foreignNewtypeDependency dataType | Just dataType <- [newtypeOfTyCon tyCon newtypes], dtiTyCon dataType == tyCon]
            <> concatMap (go newtypes) arguments
        -- A bare constructor has no value to marshal.
        TcKindedTyCon {} -> []
        TcFunTy argument result -> go newtypes argument <> go newtypes result
        TcForAllTy _ body -> go newtypes body
        TcQualTy _ body -> go newtypes body
        TcAppTy function argument -> go newtypes function <> go newtypes argument

-- | The constructors a foreign value marshals through, outermost first.  A
-- unary constructor continues to its field type; a nullary constructor, of a
-- unit result or of an enumeration such as @Bool@, has no field, so the
-- constructors after it belong to the same type.
foreignMarshalDependencies :: TcForeignMarshal -> ValueM [ForeignImportDependency]
foreignMarshalDependencies marshal = go (tcForeignSourceType marshal) (tcForeignConstructors marshal)
  where
    go _ [] = pure []
    go sourceType (constructorName : rest) = do
      facts <- gets vsFacts
      -- The source gives the constructor name and no origin, so this reads
      -- the constructors of that name in each visible module.
      let constructors = constructorsNamed constructorName facts
          constructorKey constructor =
            let (package, moduleName') = dciOrigin constructor
             in GlobalTerm package moduleName' (dciName constructor)
          newtypes = List.nub [dataType | constructor <- constructors, Just dataType <- [newtypeConstructorOf (constructorKey constructor) facts]]
      case [(dataType, constructor, fieldType) | dataType <- newtypes, constructor <- dtiConstructors dataType, dciName constructor == constructorName, Just fieldType <- [foreignConstructorField sourceType constructor]] of
        [(dataType, _, fieldType)] ->
          (foreignNewtypeDependency dataType :) <$> continue sourceType fieldType rest
        [] ->
          case [(constructor, fieldType) | constructor <- constructors, Just fieldType <- [foreignConstructorField sourceType constructor]] of
            [(constructor, fieldType)] ->
              let (package, moduleName) = dciOrigin constructor
                  dependency = ForeignConstructor (Name constructorName SortDataConstructor (OriginTop package moduleName))
               in (dependency :) <$> continue sourceType fieldType rest
            [] -> failValue ("missing checked foreign constructor " <> T.unpack constructorName)
            _ -> failValue ("ambiguous checked foreign constructor " <> T.unpack constructorName)
        _ -> failValue ("ambiguous checked foreign newtype constructor " <> T.unpack constructorName)
    continue _ (Just fieldType) rest = go fieldType rest
    continue sourceType Nothing rest = go sourceType rest

-- | The field type of a unary constructor at the source type, or 'Nothing'
-- inside for a nullary constructor.
foreignConstructorField :: TcType -> DataConInfo -> Maybe (Maybe TcType)
foreignConstructorField sourceType constructor = do
  substitution <- matchTypes [dciResTy constructor] [sourceType]
  case dciFields constructor of
    [field] -> pure (Just (applySubst substitution (dcfiType field)))
    [] -> pure Nothing
    _ -> Nothing

foreignNewtypeDependency :: DataTypeInfo -> ForeignImportDependency
foreignNewtypeDependency dataType =
  let tyCon = dtiTyCon dataType
   in ForeignAxiom (Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)))

-- | Whether the import calls the C symbol or takes its address
-- (@foreign import ccall "&sym"@).  The type checker reads the entity string
-- and gives this fact in the checked plan.
convertForeignTarget :: TcForeignTarget -> CCallTarget
convertForeignTarget target =
  case target of
    TcForeignCall -> CCallFunction
    TcForeignAddress -> CCallAddress
    TcForeignDynamic -> CCallDynamic
    TcForeignWrapper _ -> CCallWrapper
    TcForeignFunctionAddress _ -> CCallFunctionAddress

convertCAbiType :: TcForeignAbiType -> CAbiType
convertCAbiType abiType =
  case abiType of
    TcForeignInt -> CAbiInt
    TcForeignInt8 -> CAbiInt8
    TcForeignInt16 -> CAbiInt16
    TcForeignInt32 -> CAbiInt32
    TcForeignInt64 -> CAbiInt64
    TcForeignWord -> CAbiWord
    TcForeignWord8 -> CAbiWord8
    TcForeignWord16 -> CAbiWord16
    TcForeignWord32 -> CAbiWord32
    TcForeignWord64 -> CAbiWord64
    TcForeignFloat -> CAbiFloat
    TcForeignDouble -> CAbiDouble
    TcForeignAddr -> CAbiAddr
    TcForeignHeapObject -> CAbiHeapObject
    TcForeignVoid -> CAbiVoid

-- | An omitted safety mark means @safe@, as in the Haskell report. The runtime
-- is single-threaded, so every mark lowers to the same call. An
-- @interruptible@ call only allows an asynchronous exception to interrupt
-- the blocked thread; with one thread nothing can raise one during the call.
convertForeignSafety :: Maybe Syn.ForeignSafety -> ValueM ForeignSafety
convertForeignSafety safety =
  case safety of
    Just Syn.Unsafe -> pure ForeignUnsafe
    Just Syn.Safe -> pure ForeignSafe
    Nothing -> pure ForeignSafe
    Just Syn.Interruptible -> pure ForeignInterruptible

convertForeignEffect :: TcForeignEffect -> ForeignEffect
convertForeignEffect effect =
  case effect of
    TcForeignPure -> ForeignPure
    TcForeignRealWorld -> ForeignRealWorld

desugarClassSelectors :: Syn.ClassDecl -> TcClassAnnotation -> ValueM [Decl]
desugarClassSelectors classDecl classAnnotation = do
  let classTyVars = tcClassKindTyVars classAnnotation <> tcClassTyVars classAnnotation
      className = Syn.unqualifiedNameText (Syn.binderHeadName (Syn.classDeclHead classDecl))
  methodTypes <- mapM (methodFieldType className classTyVars) (tcClassMethods classAnnotation)
  let fieldTypes = map tcDictBinderType (tcClassSuperClasses classAnnotation) <> methodTypes
      superClassCount = length (tcClassSuperClasses classAnnotation)
  mapM (desugarSelector (tcClassTyCon classAnnotation) classTyVars fieldTypes superClassCount) (tcClassMethods classAnnotation)

desugarClassDefaults :: Syn.ClassDecl -> ValueM [Decl]
desugarClassDefaults classDecl = do
  equations <- concat <$> mapM defaultItem (Syn.classDeclItems classDecl)
  -- A default method with several equations parses as one item per equation,
  -- so the equations are collected before the worker is emitted: one worker
  -- per method, not one per equation.
  -- An @INLINE@ pragma in the class body is for the default method, so the
  -- worker takes it: an instance that leaves the method out calls the
  -- worker, and a copy at that call knows the instance.
  let specs = classInlineSpecs (Syn.classDeclItems classDecl)
  mapM (\(annotation, matches) -> desugarDefaultWorker (Map.findWithDefault InlineDefault (tcInstanceMethodName annotation) specs) annotation matches) (groupDefaultEquations equations)
  where
    defaultItem item =
      case item of
        Syn.ClassItemSourceSpan _ inner -> defaultItem inner
        Syn.ClassItemError _ inner -> defaultItem inner
        Syn.ClassItemDefault tc valueDecl ->
          case tc of
            Just annotation -> pure [(annotation, valueDeclMatches valueDecl)]
            Nothing -> failValue "class default method does not have a checked annotation"
        _ -> pure []

-- | Merge the equations of each default method, keeping both the methods and
-- their equations in source order.
groupDefaultEquations :: [(TcInstanceMethodAnnotation, [Syn.Match])] -> [(TcInstanceMethodAnnotation, [Syn.Match])]
groupDefaultEquations equations =
  [ (annotation, concat [matches | (candidate, matches) <- equations, sameMethod candidate annotation])
  | (seen, (annotation, _)) <- zip (List.inits equations) equations,
    not (any (\(candidate, _) -> sameMethod candidate annotation) seen)
  ]
  where
    sameMethod left right = tcInstanceMethodName left == tcInstanceMethodName right

valueDeclMatches :: Syn.ValueDecl -> [Syn.Match]
valueDeclMatches valueDecl =
  case valueDecl of
    Syn.FunctionBind _ sourceMatches -> sourceMatches
    Syn.PatternBind _ _ rhs -> [emptyMatch rhs]

desugarDefaultWorker :: InlineSpec -> TcInstanceMethodAnnotation -> [Syn.Match] -> ValueM Decl
desugarDefaultWorker spec annotation matches = do
  let workerType = tcInstanceMethodType annotation
      methodName = tcInstanceMethodName annotation
  body <- desugarMatches workerType matches
  convertedType <- convertCheckedType workerType
  moduleOrigin <- gets vsModuleOrigin
  pure
    ( DeclVal
        ValDecl
          { -- An instance in another module that leaves the method out calls
            -- the worker by name, and no export list mentions @$dm@ names,
            -- so a default worker is always public.
            valVis = Pub,
            valInline = spec,
            valName = topName moduleOrigin (defaultMethodName methodName),
            valType = convertedType,
            valBody = body
          }
    )

desugarSelector :: TyCon -> [TyVarId] -> [TcType] -> Int -> TcClassMethodAnnotation -> ValueM Decl
desugarSelector classTyCon classTyVars fieldTypes superClassCount method = do
  _ <- freshUnique
  let (typeVariables, afterForAlls) = peelForAlls (tcClassMethodType method)
      (predicates, resultType) = peelConstraints afterForAlls
  withTypeVariables typeVariables $ do
    dictionaries <- mapM freshDictionaryBinder predicates
    classDictionary <-
      case dictionaries of
        dictionary : _ -> pure dictionary
        [] -> freshEvidenceBinder (tcClassMethodDictType method)
    caseBinder <- freshEvidenceBinder (tcClassMethodDictType method)
    fields <- freshDictionaryFields classTyCon fieldTypes
    selected <-
      case drop (superClassCount + tcClassMethodIndex method) fields of
        field : _ -> pure field
        [] -> failValue ("invalid class method index for " <> T.unpack (tcClassMethodName method))
    extraTypes <- mapM (convertCheckedType . TcTyVar) (filter (\variable -> not (any (Tc.sameTyVar variable) classTyVars)) (tcClassMethodTyVars method))
    resultType' <- convertCheckedType resultType
    let extraDictionaries = drop 1 dictionaries
        selectedExpr =
          foldl
            ExApp
            (foldl ExTyApp (ExVar (binderName selected)) extraTypes)
            (map (ExVar . binderName) extraDictionaries)
    selection <- matchDictionary classTyCon (ExVar (binderName classDictionary)) caseBinder resultType' fields selectedExpr
    typeBinders <- convertTypeBinders typeVariables
    methodType' <- convertCheckedType (tcClassMethodType method)
    moduleOrigin <- gets vsModuleOrigin
    vis <- termVisibility (tcClassMethodName method)
    kinds <- valueKinds
    -- The dictionary of the class @IP@ is the value of the implicit
    -- parameter, so its method @ip@ gives the dictionary itself.
    let body
          | Tc.isImplicitParamClass kinds classTyCon = ExVar (binderName classDictionary)
          | otherwise = selection
    pure
      ( DeclVal
          ValDecl
            { valVis = vis,
              valInline = InlineDefault,
              valName = topName moduleOrigin (tcClassMethodName method),
              valType = methodType',
              valBody = foldr ExTyLam (foldr ExLam body dictionaries) typeBinders
            }
      )

methodFieldType :: Text -> [TyVarId] -> TcClassMethodAnnotation -> ValueM TcType
methodFieldType className classTyVars method = do
  remaining <-
    case removeClassPredicate predicates of
      Just result -> pure result
      Nothing -> failValue ("class method lacks its class predicate for " <> T.unpack className)
  let extraVariables = filter (\variable -> not (any (Tc.sameTyVar variable) classTyVars)) methodVariables
      qualifiedBody = if null remaining then body else TcQualTy remaining body
  pure (foldr TcForAllTy qualifiedBody extraVariables)
  where
    (methodVariables, afterForAlls) = peelForAlls (tcClassMethodType method)
    (predicates, body) = peelConstraints afterForAlls
    removeClassPredicate [] = Nothing
    removeClassPredicate (predicate : rest) =
      case predicate of
        ClassPred predicateClass _
          | tyConName predicateClass == className -> Just rest
        _ -> (predicate :) <$> removeClassPredicate rest

desugarInstanceDecl :: Syn.Decl -> ValueM [Decl]
desugarInstanceDecl declaration =
  case declaration of
    Syn.DeclTc _ inner -> desugarInstanceDecl inner
    Syn.DeclSourceSpan _ inner -> desugarInstanceDecl inner
    Syn.DeclError _ inner -> desugarInstanceDecl inner
    Syn.DeclInstance instanceDecl ->
      case Syn.instanceDeclTc instanceDecl of
        -- The code of a derived instance has the span of its @deriving@
        -- clause, and the user did not write it. Thus it gets no tick
        -- boxes.
        Just instanceAnnotation
          | Just _ <- Syn.instanceDeclDerived instanceDecl -> withoutCoverage (desugarInstance instanceAnnotation instanceDecl)
          | otherwise -> desugarInstance instanceAnnotation instanceDecl
        Nothing -> failValue "missing type-checker annotation for instance declaration"
    _ -> pure []

-- | The dictionary of one instance, and one worker for each of its
-- methods. The dictionary never holds a method body itself: every field it
-- fills is a call of a worker at the instance's own type variables and
-- context dictionaries. A method selection on a known dictionary then
-- reduces to a direct call, which is what the inliner needs to see.
desugarInstance :: TcInstanceAnnotation -> Syn.InstanceDecl -> ValueM [Decl]
desugarInstance annotation instanceDecl = withTypeVariables (tcInstanceTyVars annotation) $ do
  let methods = Map.fromListWith appendMatches (instanceMethods instanceDecl)
  contextDictionaries <- mapM makeContextDictionary (tcInstanceContextDicts annotation)
  (dictionaryBody, workers) <- withDictionaries contextDictionaries $ do
    case tcInstanceCoerced annotation of
      Just derived
        | Just proof <- tcCoercedDictionaryCast derived,
          Just evidence <- tcCoercedEvidence derived ->
            (,[]) <$> withCoercion proof (\converted -> (`ExCast` converted) <$> desugarEvidence evidence)
      derived -> do
        superClasses <- mapM (desugarEvidence . snd) (tcInstanceSuperClasses annotation)
        let specs = instanceInlineSpecs (Syn.instanceDeclItems instanceDecl)
        (bindShared, methodFields, workers) <- case derived of
          Nothing -> do
            methodBodies <-
              mapM
                (\name -> (name,) <$> desugarInstanceMethod annotation (instanceHeadSpan (Syn.instanceDeclHead instanceDecl)) contextDictionaries methods name)
                (tcInstanceMethodOrder annotation)
            (fields, workers) <- mapAndUnzipM (uncurry (hoistInstanceMethod annotation contextDictionaries specs)) methodBodies
            pure (id, fields, workers)
          Just body -> desugarCoercedFields annotation contextDictionaries specs body
        headTypes <- convertTyConApplicationArguments (tcInstanceClassTyCon annotation) (tcInstanceHeadTypes annotation)
        dictionary <- buildDictionary (tcInstanceClassTyCon annotation) headTypes (superClasses <> methodFields)
        pure (bindShared dictionary, workers)
  _ <- freshUnique
  _ <- freshUnique
  typeBinders <- convertTypeBinders (tcInstanceTyVars annotation)
  dictionaryType <- convertCheckedType (tcInstanceDictType annotation)
  let dictionaryBinders = map dictionaryBinder contextDictionaries
      body = foldr ExTyLam (foldr ExLam dictionaryBody dictionaryBinders) typeBinders
  moduleOrigin <- gets vsModuleOrigin
  pure
    ( DeclVal
        ValDecl
          { -- Instances are global: any module that solves the constraint
            -- names the dictionary, whatever the export list says.
            valVis = Pub,
            valInline = InlineDefault,
            valName = topName moduleOrigin (tcInstanceDictName annotation),
            valType = dictionaryType,
            valBody = body
          }
        : workers
    )
  where
    appendMatches (newType, newMatches) (_, oldMatches) = (newType, oldMatches <> newMatches)

-- | Move one method body out of the dictionary into a top-level worker,
-- and give back the call that takes its place in the dictionary. The
-- worker repeats the instance's own type and dictionary parameters, so the
-- call passes them straight back.
--
-- Only this module names a worker, so it stays private.
hoistInstanceMethod :: TcInstanceAnnotation -> [Dictionary] -> Map Text InlineSpec -> Text -> Expr -> ValueM (Expr, Decl)
hoistInstanceMethod annotation contextDictionaries specs methodName methodBody = do
  method <- requiredClassMethod annotation methodName
  workerType <- convertCheckedType (instanceWorkerType (tcInstanceDictType annotation) (instanceMethodFieldType annotation method))
  typeBinders <- convertTypeBinders (tcInstanceTyVars annotation)
  instanceTypes <- mapM (convertCheckedType . TcTyVar) (tcInstanceTyVars annotation)
  moduleOrigin <- gets vsModuleOrigin
  let dictionaryBinders = map dictionaryBinder contextDictionaries
      workerName = topName moduleOrigin (instanceMethodWorkerName (tcInstanceDictName annotation) methodName)
      worker =
        ValDecl
          { valVis = Private,
            valInline = Map.findWithDefault InlineDefault methodName specs,
            valName = workerName,
            valType = workerType,
            valBody = foldr ExTyLam (foldr ExLam methodBody dictionaryBinders) typeBinders
          }
      call =
        foldl
          ExApp
          (foldl ExTyApp (ExVar workerName) instanceTypes)
          (map (ExVar . binderName) dictionaryBinders)
  pure (call, DeclVal worker)

-- | The name of the worker that holds one method body of an instance.
instanceMethodWorkerName :: Text -> Text -> Text
instanceMethodWorkerName dictName methodName = dictName <> "$c" <> methodName

requiredClassMethod :: TcInstanceAnnotation -> Text -> ValueM TcClassMethodAnnotation
requiredClassMethod annotation methodName =
  case [candidate | candidate <- tcInstanceClassMethods annotation, tcClassMethodName candidate == methodName] of
    candidate : _ -> pure candidate
    [] -> failValue ("missing checked class method layout for " <> T.unpack methodName)

-- | The type of one dictionary field at an instance head: the method's own
-- type with its class constraint dropped and the class variables fixed to
-- the head types.
instanceMethodFieldType :: TcInstanceAnnotation -> TcClassMethodAnnotation -> TcType
instanceMethodFieldType annotation method = foldr TcForAllTy qualified extraTyVars
  where
    classTyVars = tcInstanceClassTyVars annotation
    extraTyVars = instanceMethodTyVars annotation method
    substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]
    (_, afterForAlls) = peelForAlls (tcClassMethodType method)
    (predicates, methodBody) = peelConstraints afterForAlls
    extraPredicates = map (applySubstPred substitution) (dropClassPredicate (tcInstanceClassTyCon annotation) predicates)
    resultType = applySubst substitution methodBody
    qualified = if null extraPredicates then resultType else TcQualTy extraPredicates resultType

-- | The method's own type variables at an instance head. The class
-- variables are fixed to the head types in their kinds too, as @r@ in the
-- kind of @a@ in @class C (r :: RuntimeRep) where m :: forall (a :: TYPE r). a@.
instanceMethodTyVars :: TcInstanceAnnotation -> TcClassMethodAnnotation -> [TyVarId]
instanceMethodTyVars annotation method =
  [ setTyVarKind (applySubst substitution (tvKind variable)) variable
  | variable <- tcClassMethodTyVars method,
    not (any (Tc.sameTyVar variable) classTyVars)
  ]
  where
    classTyVars = tcInstanceClassTyVars annotation
    substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]

-- | The type of a method worker: the dictionary's own quantifiers and
-- context in front of the field type, so the worker takes exactly the
-- parameters the dictionary passes it.
instanceWorkerType :: TcType -> TcType -> TcType
instanceWorkerType dictType fieldType =
  case dictType of
    TcForAllTy tyVar body -> TcForAllTy tyVar (instanceWorkerType body fieldType)
    TcQualTy predicates _ -> TcQualTy predicates fieldType
    _ -> fieldType

-- | The method fields of an instance that coerces the methods of another
-- instance, and the workers that some of them call.
--
-- When the class is in this module, a method without a context of its own
-- needs no worker. Its field is the class method selector, applied to the
-- reused dictionary. A cast changes it to the method type of the derived
-- instance. All such fields share one binding of the reused dictionary.
-- The binding is lazy. Thus the derived dictionary does not evaluate the
-- reused dictionary before a method does.
--
-- Each other method gets a worker. A selector of another module can be
-- private, because its module does not export the method. A selector
-- takes the dictionaries of the context of its method after all its type
-- arguments.
desugarCoercedFields :: TcInstanceAnnotation -> [Dictionary] -> Map Text InlineSpec -> TcCoercedInstance -> ValueM (Expr -> Expr, [Expr], [Decl])
desugarCoercedFields annotation contextDictionaries specs derived = do
  (modulePackage, moduleName') <- gets vsModuleOrigin
  let localClass = tcInstanceClassOrigin annotation == Just (packageIdText modulePackage, moduleName')
      selectorOf method
        | localClass = tcCoercedMethodSelectorTypes method
        | otherwise = Nothing
      methods = tcCoercedMethods derived
  (bindShared, shared) <-
    if any (isJust . selectorOf) methods
      then do
        evidence <- maybe (failValue "newtype method lacks representation evidence") desugarEvidence (tcCoercedEvidence derived)
        case evidence of
          ExVar _ -> pure (id, Just evidence)
          _ -> do
            binder <- freshEvidenceBinder (TcTyCon (tcInstanceClassTyCon annotation) (tcCoercedHeadTypes derived))
            pure (ExLet (Bind binder evidence), Just (ExVar (binderName binder)))
      else pure (id, Nothing)
  results <-
    forM methods $ \method ->
      case (,) <$> selectorOf method <*> shared of
        Just (selectorTypes, shared') -> do
          field <- selectorField (topName (modulePackage, moduleName') (tcCoercedMethodName method)) selectorTypes shared' method
          pure (field, Nothing)
        Nothing -> do
          body <- desugarCoercedMethod annotation derived method
          (call, worker) <- hoistInstanceMethod annotation contextDictionaries specs (tcCoercedMethodName method) body
          pure (call, Just worker)
  pure (bindShared, map fst results, mapMaybe snd results)
  where
    selectorField selector selectorTypes shared method = withTypeVariables (tcCoercedMethodTyVars method) $ do
      typeBinders <- convertTypeBinders (tcCoercedMethodTyVars method)
      types <- mapM convertCheckedType selectorTypes
      let applied = ExApp (foldl ExTyApp (ExVar selector) types) shared
      -- The evidence bindings of the coercion can mention the type
      -- variables of the method. Thus they go inside the type lambdas.
      cast <- castCoercedMethod method applied
      pure (foldr ExTyLam cast typeBinders)

-- | Select the field of the reused dictionary without a reference to a
-- public method, and cast it to the derived instance's method type.
desugarCoercedMethod :: TcInstanceAnnotation -> TcCoercedInstance -> TcCoercedMethod -> ValueM Expr
desugarCoercedMethod annotation derived method = withTypeVariables (tcCoercedMethodTyVars method) $ do
  typeBinders <- convertTypeBinders (tcCoercedMethodTyVars method)
  extraTypes <- mapM (convertCheckedType . TcTyVar) (tcCoercedMethodTyVars method)
  dictionaries <- mapM freshDictionaryBinder (tcCoercedMethodPredicates method)
  evidence <- maybe (failValue "newtype method lacks representation evidence") desugarEvidence (tcCoercedEvidence derived)
  let classTyCon = tcInstanceClassTyCon annotation
  sourceBinder <- freshEvidenceBinder (TcTyCon classTyCon (tcCoercedHeadTypes derived))
  fields <- freshDictionaryFields classTyCon (tcCoercedFieldTypes derived)
  selected <- case drop (tcCoercedMethodIndex method) fields of
    field : _ -> pure field
    [] -> failValue "newtype method index is outside the dictionary layout"
  projection <- matchDictionary classTyCon evidence sourceBinder (binderType selected) fields (ExVar (binderName selected))
  let instantiated = foldl ExTyApp projection extraTypes
  -- A dictionary of the derived method can have a different type from the
  -- dictionary that the reused method needs. Then the type checker gives a
  -- cast between the two types.
  arguments <-
    zipWithM
      ( \dictionary maybeProof -> case maybeProof of
          Nothing -> pure (ExVar (binderName dictionary))
          Just proof -> withCoercion proof (pure . ExCast (ExVar (binderName dictionary)))
      )
      dictionaries
      (tcCoercedMethodPredicateCasts method <> repeat Nothing)
  let applied = foldl ExApp instantiated arguments
  -- The coercion's evidence bindings may mention the method's own dictionary
  -- binders, so they belong inside the lambdas.
  cast <- castCoercedMethod method applied
  pure (foldr ExTyLam (foldr ExLam cast dictionaries) typeBinders)

-- | Change the reused method to the method type of the derived instance.
-- A proof gives a cast. When the context of the instance gives the proof,
-- the @Coercible@ evidence has no proof term. Then the method changes its
-- type as a use of @GHC.Prim.coerce@ does. A method is a lifted value.
castCoercedMethod :: TcCoercedMethod -> Expr -> ValueM Expr
castCoercedMethod method applied =
  case tcCoercedMethodCast method of
    TcMethodProof proof -> withCoercion proof (pure . ExCast applied)
    TcMethodCoercible source target -> do
      primitivePackage <- gets (cePrimPackage . vsConvertEnv)
      kinds <- valueKinds
      types <- mapM convertCheckedType [Tc.liftedRep kinds, source, target]
      function <- desugarPrimitiveCoerce (topName (primitivePackage, "GHC.Prim") "coerce") (GlobalTerm primitivePackage "GHC.Prim" "coerce") types
      pure (ExApp function applied)

desugarInstanceMethod :: TcInstanceAnnotation -> Maybe Syn.SourceSpan -> [Dictionary] -> Map Text (TcType, [Syn.Match]) -> Text -> ValueM Expr
desugarInstanceMethod annotation headSpan dictionaries methods methodName =
  case Map.lookup methodName methods of
    Just (methodType, matches) -> withDictionaries dictionaries (withFunctionMatchContext methodName matches (desugarMatches methodType matches))
    Nothing
      | methodName `elem` tcInstanceDefaultMethods annotation -> desugarDefaultMethod annotation dictionaries methodName
      | otherwise -> desugarMissingMethod annotation headSpan methodName

-- | The source span of an instance head, for the message of a missing
-- method. The span goes from the first part of the head to its last part.
instanceHeadSpan :: Syn.Type -> Maybe Syn.SourceSpan
instanceHeadSpan ty =
  case mapMaybe Syn.knownSourceSpan (sourceSpanList ty) of
    [] -> Nothing
    spans ->
      Just
        ( mergeSourceSpans
            (minimumBy (comparing sourceSpanStartOffset) spans)
            (maximumBy (comparing sourceSpanEndOffset) spans)
        )

-- | A method the instance leaves out and the class gives no default for.
-- GHC warns and fills the slot with a body that raises when it is forced,
-- so a program that never calls the method still compiles and runs. As in
-- GHC, the body is @noMethodBindingError "location|method"#@. The function
-- throws a 'NoMethodError' that a program can catch.
desugarMissingMethod :: TcInstanceAnnotation -> Maybe Syn.SourceSpan -> Text -> ValueM Expr
desugarMissingMethod annotation headSpan methodName = do
  method <-
    case [candidate | candidate <- tcInstanceClassMethods annotation, tcClassMethodName candidate == methodName] of
      candidate : _ -> pure candidate
      [] -> failValue ("missing checked class method layout for " <> T.unpack methodName)
  let classTyCon = tcInstanceClassTyCon annotation
      classTyVars = tcInstanceClassTyVars annotation
      extraTyVars = instanceMethodTyVars annotation method
      substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]
      (_, methodAfterForAlls) = peelForAlls (tcClassMethodType method)
      (methodPredicates, methodBody) = peelConstraints methodAfterForAlls
      extraPredicates = map (applySubstPred substitution) (dropClassPredicate classTyCon methodPredicates)
      resultType = applySubst substitution methodBody
  headLocation <- renderSpan headSpan
  resolution <-
    maybe
      ( failValue
          ( maybe "" ((<> ": ") . T.unpack) headLocation
              <> "the instance leaves out "
              <> T.unpack methodName
              <> ", and the class gives no default, but noMethodBindingError of Control.Exception.Base is not visible"
          )
      )
      pure
      (tcInstanceNoMethodError annotation)
  withTypeVariables extraTyVars $ do
    extraTypeBinders <- convertTypeBinders extraTyVars
    extraDictionaries <- mapM freshDictionaryBinder extraPredicates
    -- The function has the type @forall a. Addr# -> a@. The one type
    -- argument is the type of the method.
    let occurrence =
          TcAnnotation
            { tcAnnType = resultType,
              tcAnnTypeBinders = [],
              tcAnnTypeArgs = [resultType],
              tcAnnEvidenceTerms = [],
              tcAnnEvidenceBinders = [],
              tcAnnTermArgTypes = [],
              tcAnnInferredTypeArgs = 0
            }
    function <- desugarResolvedOccurrence occurrence resolution
    coded <- desugarUtf8AddrLiteral (fromMaybe "<unknown>" headLocation <> "|" <> methodName)
    pure (foldr ExTyLam (foldr ExLam (ExApp function coded) extraDictionaries) extraTypeBinders)

-- | A UTF-8 @Addr#@ literal, as GHC gives to the run-time error functions.
desugarUtf8AddrLiteral :: Text -> ValueM Expr
desugarUtf8AddrLiteral text = do
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  representation <- convertRuntimeRep (addrRep kinds)
  pure (ExLit (LitAddr representation (TE.encodeUtf8 text)) addrHashType)

desugarDefaultMethod :: TcInstanceAnnotation -> [Dictionary] -> Text -> ValueM Expr
desugarDefaultMethod annotation dictionaries methodName = do
  method <-
    case [candidate | candidate <- tcInstanceClassMethods annotation, tcClassMethodName candidate == methodName] of
      candidate : _ -> pure candidate
      [] -> failValue ("missing checked class method layout for " <> T.unpack methodName)
  convertedInstanceTypes <- mapM (convertCheckedType . TcTyVar) (tcInstanceTyVars annotation)
  let classTyVars = tcInstanceClassTyVars annotation
      extraTyVars = instanceMethodTyVars annotation method
      substitution = Map.fromList [(tvUnique tyVar, ty) | (tyVar, ty) <- zip classTyVars (tcInstanceHeadTypes annotation)]
      (_, methodAfterForAlls) = peelForAlls (tcClassMethodType method)
      (methodPredicates, _) = peelConstraints methodAfterForAlls
      extraPredicates = map (applySubstPred substitution) (dropClassPredicate (tcInstanceClassTyCon annotation) methodPredicates)
  withTypeVariables extraTyVars $ do
    extraTypeBinders <- convertTypeBinders extraTyVars
    extraDictionaries <- mapM freshDictionaryBinder extraPredicates
    -- A default signature gives the worker its own constraints, which the
    -- type checker solved at the instance head.
    signatureEvidence <-
      withDictionaries (zipWith Dictionary extraPredicates extraDictionaries) $
        traverse (mapM desugarEvidence) (lookup methodName (tcInstanceDefaultMethodEvidence annotation))
    -- Only the type checker knows the order of the worker's binders, and the
    -- type of a binder that only a default signature has.
    workerTypes <-
      case lookup methodName (tcInstanceDefaultMethodTypes annotation) of
        Just types -> mapM convertCheckedType types
        Nothing -> failValue ("missing checked type arguments of the default method " <> T.unpack methodName)
    let workerOrigin =
          case tcInstanceClassOrigin annotation of
            Just (packageName, moduleName') -> OriginTop (PackageId packageName) moduleName'
            Nothing -> OriginLocal (Unique 0)
        worker = foldl ExTyApp (ExVar (Name (defaultMethodName methodName) SortValue workerOrigin)) workerTypes
        dictionaryArguments = map (ExVar . binderName . dictionaryBinder) dictionaries
    moduleOrigin <- gets vsModuleOrigin
    let selfName = topName moduleOrigin (tcInstanceDictName annotation)
        self = foldl ExApp (foldl ExTyApp (ExVar selfName) convertedInstanceTypes) dictionaryArguments
        workerDictionaries = fromMaybe (map (ExVar . binderName) extraDictionaries) signatureEvidence
        body = foldl ExApp (ExApp worker self) workerDictionaries
    pure (foldr ExTyLam (foldr ExLam body extraDictionaries) extraTypeBinders)

dropClassPredicate :: TyCon -> [Pred] -> [Pred]
dropClassPredicate classTyCon predicates =
  case predicates of
    [] -> []
    ClassPred predicateClass _ : rest
      | predicateClass == classTyCon -> rest
    predicate : rest -> predicate : dropClassPredicate classTyCon rest

-- | The binder of one context dictionary of an instance. The predicate
-- decides how the binder's type is spelled: a stuck constraint such as
-- @TypeError msg@ is polymorphic in its result kind, and only the
-- predicate says that the context fixes that kind to @Constraint@.
makeContextDictionary :: TcDictBinderAnnotation -> ValueM Dictionary
makeContextDictionary annotation = do
  let predicate = tcDictBinderPred annotation
  binder <- freshDictionaryBinder predicate
  pure (Dictionary predicate binder)

instanceMethods :: Syn.InstanceDecl -> [(Text, (TcType, [Syn.Match]))]
instanceMethods instanceDecl = concatMap itemMethods (Syn.instanceDeclItems instanceDecl)
  where
    itemMethods item =
      case item of
        Syn.InstanceItemSourceSpan _ inner -> itemMethods inner
        Syn.InstanceItemError _ inner -> itemMethods inner
        Syn.InstanceItemBind (Just methodAnnotation) valueDecl -> methodItem methodAnnotation valueDecl
        _ -> []
    methodItem methodAnnotation valueDecl =
      case valueDecl of
        Syn.FunctionBind _ matches ->
          [(tcInstanceMethodName methodAnnotation, (tcInstanceMethodType methodAnnotation, matches))]
        Syn.PatternBind _ _ rhs ->
          [(tcInstanceMethodName methodAnnotation, (tcInstanceMethodType methodAnnotation, [emptyMatch rhs]))]

groupValues :: [Syn.Decl] -> ValueM ([ValueGroup], [TopPatternGroup])
groupValues [] = pure ([], [])
groupValues (declaration : rest) =
  case functionBinding declaration of
    Just (Just key, name, matches, Just checkedType) ->
      let (same, remaining) = span (sameFunction key) rest
          moreMatches = concatMap (maybe [] functionMatches . functionBinding) same
       in Bifunctor.first (FunctionGroup key name (matches <> moreMatches) checkedType :) <$> groupValues remaining
    Just (Nothing, name, _, _) -> failValue ("function " <> T.unpack name <> " does not have a resolved binder")
    Just (_, name, _, Nothing) -> failValue ("function " <> T.unpack name <> " does not have a checked type annotation")
    Nothing ->
      case patternBinding declaration of
        Just (Just key, name, rhs, Just checkedType) -> Bifunctor.first (PatternGroup key name rhs checkedType :) <$> groupValues rest
        Just (Nothing, name, _, _) -> failValue ("pattern binding " <> T.unpack name <> " does not have a resolved binder")
        Just (_, name, _, Nothing) -> failValue ("pattern binding " <> T.unpack name <> " does not have a checked type annotation")
        Nothing ->
          case Syn.peelDeclSourceSpan declaration of
            Syn.DeclValue (Syn.PatternBind _ pattern' rhs)
              | Just checkedType <- declarationType declaration ->
                  Bifunctor.second (TopPatternGroup pattern' rhs checkedType :) <$> groupValues rest
              | otherwise -> failValue "top-level pattern binding does not have a checked type annotation"
            _ -> groupValues rest

groupLocalValues :: [Syn.Decl] -> ValueM [LocalValueGroup]
groupLocalValues [] = pure []
groupLocalValues (declaration : rest) =
  case functionBinding declaration of
    Just (Just key, name, matches, Just checkedType) -> do
      let (same, remaining) = span (sameFunction key) rest
          moreMatches = concatMap (maybe [] functionMatches . functionBinding) same
      (LocalNamedGroup (FunctionGroup key name (matches <> moreMatches) checkedType) :) <$> groupLocalValues remaining
    Just (Nothing, name, _, _) -> failValue ("function " <> T.unpack name <> " does not have a resolved binder")
    Just (_, name, _, Nothing) -> failValue ("function " <> T.unpack name <> " does not have a checked type annotation")
    Nothing ->
      case patternBinding declaration of
        Just (Just key, name, rhs, Just checkedType) ->
          (LocalNamedGroup (PatternGroup key name rhs checkedType) :) <$> groupLocalValues rest
        Just (Nothing, name, _, _) -> failValue ("pattern binding " <> T.unpack name <> " does not have a resolved binder")
        Just (_, name, _, Nothing) -> failValue ("pattern binding " <> T.unpack name <> " does not have a checked type annotation")
        Nothing ->
          case Syn.peelDeclSourceSpan declaration of
            Syn.DeclValue (Syn.PatternBind _ pattern' rhs)
              | Just (name, force) <- forcedPatternBinder pattern' ->
                  case (binderTermKey name, declarationType declaration) of
                    (Just key, Just checkedType) ->
                      (LocalForcedGroup (PatternGroup key (Syn.unqualifiedNameText name) rhs checkedType) force :) <$> groupLocalValues rest
                    _ -> failValue ("strict binding " <> T.unpack (Syn.unqualifiedNameText name) <> " does not have a resolved binder and a checked type")
            Syn.DeclValue (Syn.PatternBind _ pattern' rhs) -> do
              -- The declaration gives the type of the right-hand side,
              -- which is polymorphic when the type checker generalized the
              -- binding.
              checkedType <- maybe (requiredPatternType pattern') pure (declarationType declaration)
              (LocalPatternGroup pattern' rhs checkedType (patternForce pattern') :) <$> groupLocalValues rest
            Syn.DeclImplicitParam name expr whereDecls ->
              case declarationType declaration of
                Just checkedType ->
                  (LocalImplicitParamGroup name (Syn.UnguardedRhs noSourceSpan [] expr whereDecls) checkedType :) <$> groupLocalValues rest
                Nothing -> failValue ("implicit parameter binding " <> T.unpack name <> " does not have a checked type annotation")
            _ -> groupLocalValues rest

-- | The binder of a pattern @!x@ that the type checker instantiated, with
-- the instance that forces the value. Only a binder with a signature or
-- with a polymorphic type has the instance.
forcedPatternBinder :: Syn.Pattern -> Maybe (Syn.UnqualifiedName, TcAnnotation)
forcedPatternBinder pattern'
  | patternHasInstantiation pattern',
    Just force <- patternAnnotation pattern',
    Just name <- strictBinder pattern' =
      Just (name, force)
  | otherwise = Nothing
  where
    strictBinder current =
      case current of
        Syn.PSourceSpan _ inner -> strictBinder inner
        Syn.PTc _ inner -> strictBinder inner
        Syn.PParen inner -> strictBinder inner
        Syn.PStrict inner -> barePatternBinder inner
        _ -> Nothing

patternForce :: Syn.Pattern -> PatternForce
patternForce pattern'
  | patternIsStrict pattern' = StrictPattern (maybe [] tcAnnTypeArgs (patternInstantiationAnnotation pattern'))
  | otherwise = LazyPattern

patternIsStrict :: Syn.Pattern -> Bool
patternIsStrict pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternIsStrict inner
    Syn.PTc _ inner -> patternIsStrict inner
    Syn.PParen inner -> patternIsStrict inner
    Syn.PStrict _ -> True
    _ -> False

patternBinderSpecs :: Syn.Pattern -> ValueM [(Entity, Text, TcType)]
patternBinderSpecs pattern' =
  case pattern' of
    Syn.PVar name -> do
      key <- requiredBinderKey name
      ty <- requiredPatternType pattern'
      pure [(key, Syn.unqualifiedNameText name, ty)]
    Syn.PNPlusK _ name _ -> do
      key <- requiredBinderKey name
      ty <- requiredPatternType pattern'
      pure [(key, Syn.unqualifiedNameText name, ty)]
    Syn.PSourceSpan _ inner -> patternBinderSpecs inner
    Syn.PTc _ inner -> patternBinderSpecs inner
    Syn.PParen inner -> patternBinderSpecs inner
    Syn.PAs name inner -> do
      key <- requiredBinderKey name
      ty <- requiredPatternType pattern'
      ((key, Syn.unqualifiedNameText name, ty) :) <$> patternBinderSpecs inner
    Syn.PStrict inner -> patternBinderSpecs inner
    Syn.PIrrefutable inner -> patternBinderSpecs inner
    Syn.PTypeSig inner _ -> patternBinderSpecs inner
    Syn.PView _ inner -> patternBinderSpecs inner
    Syn.PCon _ _ children -> concat <$> mapM patternBinderSpecs children
    Syn.PInfix left _ right -> (<>) <$> patternBinderSpecs left <*> patternBinderSpecs right
    Syn.PList _ children -> concat <$> mapM patternBinderSpecs children
    Syn.PUnboxedSum _ _ inner -> patternBinderSpecs inner
    Syn.PTuple _ children -> concat <$> mapM patternBinderSpecs children
    _ -> pure []

-- | The binders of a local pattern binding with their complete types. A
-- binder of a generalized pattern binding abstracts the type variables
-- that the type checker records on it.
patternBinderSchemes :: Syn.Pattern -> ValueM [(Entity, Text, TcType)]
patternBinderSchemes pattern' = do
  specs <- patternBinderSpecs pattern'
  let binderVariables = Map.fromList [(name, tcAnnTypeBinders annotation) | (name, annotation) <- patternBinderAnnotations pattern']
  pure [(key, name, foldr TcForAllTy ty (Map.findWithDefault [] name binderVariables)) | (key, name, ty) <- specs]

functionBinding :: Syn.Decl -> Maybe (Maybe Entity, Text, [Syn.Match], Maybe TcType)
functionBinding declaration =
  case Syn.peelDeclSourceSpan declaration of
    Syn.DeclValue (Syn.FunctionBind name matches) ->
      Just (binderTermKey name, Syn.unqualifiedNameText name, matches, declarationType declaration)
    _ -> Nothing

sameFunction :: Entity -> Syn.Decl -> Bool
sameFunction key declaration = maybe False (\(value, _, _, _) -> value == Just key) (functionBinding declaration)

functionMatches :: (Maybe Entity, Text, [Syn.Match], Maybe TcType) -> [Syn.Match]
functionMatches (_, _, matches, _) = matches

patternBinding :: Syn.Decl -> Maybe (Maybe Entity, Text, Syn.Rhs Syn.Expr, Maybe TcType)
patternBinding declaration =
  case Syn.peelDeclSourceSpan declaration of
    Syn.DeclValue (Syn.PatternBind _ pattern' rhs) -> do
      name <- barePatternBinder pattern'
      Just (binderTermKey name, Syn.unqualifiedNameText name, rhs, declarationType declaration)
    _ -> Nothing

declarationType :: Syn.Decl -> Maybe TcType
declarationType declaration =
  case declaration of
    Syn.DeclTc info _ -> Just info
    Syn.DeclSourceSpan _ inner -> declarationType inner
    Syn.DeclError _ inner -> declarationType inner
    _ -> Nothing

barePatternName :: Syn.Pattern -> Maybe Text
barePatternName pattern' = Syn.unqualifiedNameText <$> barePatternBinder pattern'

barePatternBinder :: Syn.Pattern -> Maybe Syn.UnqualifiedName
barePatternBinder pattern' =
  case pattern' of
    Syn.PVar name -> Just name
    Syn.PSourceSpan _ inner -> barePatternBinder inner
    Syn.PTc _ inner -> barePatternBinder inner
    Syn.PParen inner -> barePatternBinder inner
    _ -> Nothing

allocateTopValue :: ValueGroup -> ValueM TopValue
allocateTopValue group = do
  _ <- freshUnique
  let name = groupName group
      ty = groupType group
  moduleOrigin <- gets vsModuleOrigin
  pure (TopValue (topName moduleOrigin name) ty group)

groupKey :: ValueGroup -> Entity
groupKey group =
  case group of
    FunctionGroup key _ _ _ -> key
    PatternGroup key _ _ _ -> key

groupName :: ValueGroup -> Text
groupName group =
  case group of
    FunctionGroup _ name _ _ -> name
    PatternGroup _ name _ _ -> name

groupType :: ValueGroup -> TcType
groupType group =
  case group of
    FunctionGroup _ _ _ ty -> ty
    PatternGroup _ _ _ ty -> ty

-- | The inline pragmas among declarations, by the name each mentions. A
-- pragma the source spells in a way the compiler does not read gives
-- nothing: it is a hint.
inlinePragmaSpecs :: [Syn.Decl] -> Map Text InlineSpec
inlinePragmaSpecs decls = Map.fromList (mapMaybe declSpec decls)
  where
    declSpec decl =
      case Syn.peelDeclSourceSpan decl of
        Syn.DeclPragma pragma -> inlinePragmaSpec pragma
        _ -> Nothing

-- | The inline pragmas among the items of a class, by method name.
classInlineSpecs :: [Syn.ClassDeclItem] -> Map Text InlineSpec
classInlineSpecs items = Map.fromList (mapMaybe itemSpec items)
  where
    itemSpec item =
      case item of
        Syn.ClassItemSourceSpan _ inner -> itemSpec inner
        Syn.ClassItemError _ inner -> itemSpec inner
        Syn.ClassItemPragma pragma -> inlinePragmaSpec pragma
        _ -> Nothing

-- | The inline pragmas among the items of an instance, by method name.
instanceInlineSpecs :: [Syn.InstanceDeclItem] -> Map Text InlineSpec
instanceInlineSpecs items = Map.fromList (mapMaybe itemSpec items)
  where
    itemSpec item =
      case item of
        Syn.InstanceItemSourceSpan _ inner -> itemSpec inner
        Syn.InstanceItemError _ inner -> itemSpec inner
        Syn.InstanceItemPragma pragma -> inlinePragmaSpec pragma
        _ -> Nothing

-- | The name and the inline spec of an @INLINE@, @INLINABLE@ or
-- @NOINLINE@ pragma: @INLINE [1] f@, @NOINLINE CONLIKE (<>)@.
--
-- The space before the phase is optional. The parser gives @INLINE[1] f@ as
-- an unknown pragma, because the phase is part of the first word.
inlinePragmaSpec :: Syn.Pragma -> Maybe (Text, InlineSpec)
inlinePragmaSpec pragma =
  case Syn.pragmaType pragma of
    Syn.PragmaInline kind body -> inlineSpec kind (pragmaWords body)
    Syn.PragmaUnknown rawText
      | Just body <- T.stripPrefix "{-#" (T.strip rawText) >>= T.stripSuffix "#-}",
        kind : arguments <- pragmaWords body ->
          inlineSpec kind arguments
    _ -> Nothing
  where
    -- A phase is a word of its own, also when it has no space beside it.
    pragmaWords = T.words . T.replace "[" " [" . T.replace "]" "] "
    inlineSpec kind arguments = do
      let (activations, names) = List.partition (T.isPrefixOf "[") (filter (/= "CONLIKE") arguments)
      name <- case names of
        [single] -> Just (T.dropAround (`elem` ("()" :: String)) single)
        _ -> Nothing
      -- The activation says when inlining is allowed. Without one, INLINE
      -- and INLINABLE allow every phase and NOINLINE allows none.
      explicit <- case activations of
        [] -> Just Nothing
        [single] -> Just <$> pragmaActivation single
        _ -> Nothing
      let activation fallback = fromMaybe fallback explicit
      spec <- case T.toUpper kind of
        "INLINE" -> Just (InlineAlways (activation AlwaysActive))
        "INLINABLE" -> Just (InlineWhenUseful (activation AlwaysActive))
        "INLINEABLE" -> Just (InlineWhenUseful (activation AlwaysActive))
        "NOINLINE" -> Just (InlineNever (activation NeverActive))
        "NOINLINABLE" -> Just (InlineNever (activation NeverActive))
        "NOINLINEABLE" -> Just (InlineNever (activation NeverActive))
        _ -> Nothing
      pure (name, spec)

-- | @[2]@, @[~2]@ or @[~]@.
pragmaActivation :: Text -> Maybe RuleActivation
pragmaActivation text = do
  inner <- T.stripPrefix "[" text >>= T.stripSuffix "]"
  case T.stripPrefix "~" inner of
    Just "" -> Just NeverActive
    Just phase -> ActiveBefore <$> readPhase phase
    Nothing -> ActiveAfter <$> readPhase inner
  where
    readPhase phase
      | not (T.null phase) && T.all isDigit phase = Just (read (T.unpack phase))
      | otherwise = Nothing

desugarTopValue :: Map Text InlineSpec -> TopValue -> ValueM ValDecl
desugarTopValue specs top = do
  body <-
    case topGroup top of
      FunctionGroup _ name matches _ ->
        tickExpr (coveringSpan (mapMaybe (Syn.knownSourceSpan . Syn.matchSourceSpan) matches)) (TopLevelBox [name])
          =<< withFunctionMatchContext name matches (desugarMatches (topType top) matches)
      PatternGroup _ name rhs _ ->
        tickExpr (Syn.knownSourceSpan (rhsSourceSpan rhs)) (TopLevelBox [name])
          =<< withMatchContext ("function " <> name) (Syn.knownSourceSpan (rhsSourceSpan rhs)) (desugarMatches (topType top) [emptyMatch rhs])
  ty <- convertCheckedType (topType top)
  vis <- termVisibility (nameText (topCoreName top))
  pure
    ValDecl
      { valVis = vis,
        valInline = Map.findWithDefault InlineDefault (groupName (topGroup top)) specs,
        valName = topCoreName top,
        valType = ty,
        valBody = body
      }

-- | A top-level pattern binding becomes one hidden value for the
-- right-hand side and one public value per binder that selects its part.
-- A binder is lazy, as in GHC: the right-hand side is a thunk that the
-- first selection forces.
--
-- The binding may be polymorphic, in which case the right-hand side
-- abstracts over the type variables of the whole group and a binder
-- abstracts only over the ones its own type mentions. The selection then
-- goes through a hidden function that is generic in every type variable of
-- the group, because the pattern gives the /other/ binders types that the
-- value cannot mention. The type checker records on each binder the type
-- arguments that instantiate the group, one per type variable. The type
-- checker gives a variable that a binder does not mention the unit type at
-- kind @Type@ and @Any@ at each other kind.
desugarTopPatternGroup :: TopPatternGroup -> ValueM [ValDecl]
desugarTopPatternGroup (TopPatternGroup pattern' rhs rhsType) = do
  specs <- patternBinderSpecs pattern'
  moduleOrigin <- gets vsModuleOrigin
  let rhsName = topName moduleOrigin ("$pat$" <> T.intercalate "$" [name | (_, name, _) <- specs])
      (rhsTyVars, rhsBodyType) = peelForAlls rhsType
  rhsBody <- desugarMatches rhsType [emptyMatch rhs]
  convertedRhsType <- convertCheckedType rhsType
  selectors <-
    if null rhsTyVars
      then mapM (monomorphicSelector rhsName) specs
      else concat <$> mapM (polymorphicSelector rhsName rhsTyVars rhsBodyType) specs
  pure
    ( ValDecl
        { -- The right-hand side of a pattern binding has a made-up name that
          -- no export list can mention; only its own selectors read it.
          valVis = Private,
          valInline = InlineDefault,
          valName = rhsName,
          valType = convertedRhsType,
          valBody = rhsBody
        }
        : selectors
    )
  where
    monomorphicSelector rhsName (key, name, ty) = do
      moduleOrigin <- gets vsModuleOrigin
      rhsBinder <- freshBinder "_pat_rhs" rhsType
      body <- desugarBindingPattern (patternBindingSpan pattern' rhs) ty rhsBinder rhsType pattern' $ do
        (field, _) <- lookupLocal key name
        pure (ExVar (binderName field))
      convertedType <- convertCheckedType ty
      vis <- termVisibility name
      pure
        ValDecl
          { valVis = vis,
            valInline = InlineDefault,
            valName = topName moduleOrigin name,
            valType = convertedType,
            valBody = ExLet (Bind rhsBinder (ExVar rhsName)) body
          }

    polymorphicSelector rhsName rhsTyVars rhsBodyType (key, name, ty) = do
      moduleOrigin <- gets vsModuleOrigin
      selector <- patternSelector (patternBindingSpan pattern' rhs) pattern' rhsTyVars rhsBodyType (key, name, ty)
      let selectName = topName moduleOrigin ("$patsel$" <> name)
      selectType <- convertCheckedType (selectorType selector)
      convertedType <- convertCheckedType (selectorBinderType selector)
      vis <- termVisibility name
      pure
        [ ValDecl
            { valVis = Private,
              valInline = InlineDefault,
              valName = selectName,
              valType = selectType,
              valBody = selectorExpr selector
            },
          ValDecl
            { valVis = vis,
              valInline = InlineDefault,
              valName = topName moduleOrigin name,
              valType = convertedType,
              valBody = selectorUse selector (ExVar selectName) (ExVar rhsName)
            }
        ]

-- | The selection of one binder of a polymorphic pattern binding.
--
-- The selection goes through a hidden function that is generic in every
-- type variable of the right-hand side, so the pattern keeps the types that
-- the type checker gave it. The binder applies this function and the
-- right-hand side to the type arguments that the type checker records on
-- the binder, one for each type variable of the right-hand side.
data PatternSelector = PatternSelector
  { -- | The checked type of the selection function.
    selectorType :: !TcType,
    -- | The selection function.
    selectorExpr :: !Expr,
    -- | The checked type of the binder.
    selectorBinderType :: !TcType,
    -- | The value of the binder, from a reference to the selection function
    -- and a reference to the right-hand side.
    selectorUse :: Expr -> Expr -> Expr
  }

patternSelector :: Maybe Syn.SourceSpan -> Syn.Pattern -> [TyVarId] -> TcType -> (Entity, Text, TcType) -> ValueM PatternSelector
patternSelector span' pattern' rhsTyVars rhsBodyType (key, name, ty) = do
  (tyVars, typeArgs) <- patternBinderInstantiation
  selectBinders <- convertTypeBinders rhsTyVars
  (argumentBinder, selectBody) <- withTypeVariables rhsTyVars $ do
    argumentBinder <- freshBinder "_pat_rhs" rhsBodyType
    body <- desugarBindingPattern span' ty argumentBinder rhsBodyType pattern' selectedBinder
    pure (argumentBinder, body)
  typeBinders <- convertTypeBinders tyVars
  -- A type argument can be @Any@, whose kind only the variable that it
  -- instantiates gives.
  convertedArgs <- withTypeVariables tyVars (convertCheckedTypeArguments (foldr TcForAllTy rhsBodyType rhsTyVars) typeArgs)
  let instantiate expression = foldl ExTyApp expression convertedArgs
  pure
    PatternSelector
      { selectorType = foldr TcForAllTy (TcFunTy rhsBodyType ty) rhsTyVars,
        selectorExpr = foldr ExTyLam (ExLam argumentBinder selectBody) selectBinders,
        selectorBinderType = foldr TcForAllTy ty tyVars,
        selectorUse = \select rhs -> foldr ExTyLam (ExApp (instantiate select) (instantiate rhs)) typeBinders
      }
  where
    selectedBinder = do
      (field, _) <- lookupLocal key name
      pure (ExVar (binderName field))

    -- The type variables the binder abstracts, and the type arguments that
    -- instantiate the right-hand side for it.
    patternBinderInstantiation =
      case [annotation | (binderName', annotation) <- patternBinderAnnotations pattern', binderName' == name] of
        annotation : _
          | length (tcAnnTypeArgs annotation) == length rhsTyVars ->
              pure (tcAnnTypeBinders annotation, tcAnnTypeArgs annotation)
        _ -> failValue ("pattern binding selector " <> T.unpack name <> " does not have checked type arguments")

-- | The checked annotation of each named binder of a pattern.
patternBinderAnnotations :: Syn.Pattern -> [(Text, TcAnnotation)]
patternBinderAnnotations pattern' =
  case pattern' of
    Syn.PVar name -> binderAnnotation name
    Syn.PNPlusK _ name _ -> binderAnnotation name
    Syn.PAs name inner -> binderAnnotation name <> patternBinderAnnotations inner
    Syn.PSourceSpan _ inner -> patternBinderAnnotations inner
    Syn.PTc _ inner -> patternBinderAnnotations inner
    Syn.PParen inner -> patternBinderAnnotations inner
    Syn.PStrict inner -> patternBinderAnnotations inner
    Syn.PIrrefutable inner -> patternBinderAnnotations inner
    Syn.PTypeSig inner _ -> patternBinderAnnotations inner
    Syn.PView _ inner -> patternBinderAnnotations inner
    Syn.PCon _ _ children -> concatMap patternBinderAnnotations children
    Syn.PInfix left _ right -> patternBinderAnnotations left <> patternBinderAnnotations right
    Syn.PList _ children -> concatMap patternBinderAnnotations children
    Syn.PUnboxedSum _ _ inner -> patternBinderAnnotations inner
    Syn.PTuple _ children -> concatMap patternBinderAnnotations children
    _ -> []
  where
    binderAnnotation name =
      [ (Syn.unqualifiedNameText name, toTcAnnotation annotation)
      | Just annotation <- [Syn.unqualifiedNameTc name]
      ]

emptyMatch :: Syn.Rhs Syn.Expr -> Syn.Match
emptyMatch rhs =
  Syn.Match
    { Syn.matchSourceSpan = noSourceSpan,
      Syn.matchArityCast = Nothing,
      Syn.matchHeadForm = Syn.MatchHeadPrefix,
      Syn.matchPats = [],
      Syn.matchRhs = rhs
    }

-- | Desugar function equations. No equation is a lambda-case with no
-- alternative, @\\case {}@: a function of one argument that matches it with
-- an empty case.
desugarMatches :: TcType -> [Syn.Match] -> ValueM Expr
desugarMatches ty matches = do
  let (typeVariables, afterForAlls) = peelForAlls ty
      (predicates, bodyType) = peelConstraints afterForAlls
      argumentCount = maybe 1 (length . Syn.matchPats) (listToMaybe matches)
      (shownTypes, shownResult) = peelFunctions argumentCount bodyType
      -- The equations can bind more arguments than the checked type shows.
      -- The type checker then gives the arrow type of the other arguments
      -- and the proof that it is equal to the result that the type shows.
      arityCast =
        listToMaybe
          [ cast
          | length shownTypes < argumentCount,
            first <- take 1 matches,
            Just cast <- [Syn.matchArityCast first]
          ]
      (hiddenTypes, resultType, hiddenProof) =
        case arityCast of
          Just (TcMatchArityCast proof arrow) ->
            let (types, result) = peelFunctions (argumentCount - length shownTypes) arrow
             in (types, result, proof)
          Nothing -> ([], shownResult, Nothing)
      argumentTypes = shownTypes <> hiddenTypes
  typeBinders <- convertTypeBinders typeVariables
  (dictionaries, body) <-
    withTypeVariables typeVariables $ do
      dictionaries <- mapM freshDictionaryBinder predicates
      arguments <- zipWithM freshArgument [0 :: Int ..] argumentTypes
      matched <-
        withDictionaryScope (zipWith Dictionary predicates dictionaries) $
          case (matches, arguments) of
            ([], [argument]) -> emptyCaseFailure resultType argument
            ([], _) -> failValue "lambda-case with no alternative does not have a function type"
            _ -> do
              fallback <- takeMatchFallback resultType
              desugarMatchArguments resultType fallback arguments argumentTypes (map emptyMatchWork matches)
      -- The dictionary scope stays below each argument lambda, so the
      -- function keeps its arity.
      let (shownArguments, hiddenArguments) = splitAt (length shownTypes) arguments
          hiddenFunction = foldr ExLam matched hiddenArguments
      casted <- case hiddenProof of
        -- The proof can be a dictionary of the function, as the @cat ~
        -- (->)@ of @f :: (cat ~ (->)) => cat () Int@.
        Just proof -> withDictionaryScope (zipWith Dictionary predicates dictionaries) (withCoercion proof (pure . ExCast hiddenFunction))
        Nothing -> pure hiddenFunction
      pure (dictionaries, foldr ExLam casted shownArguments)
  pure (foldr ExTyLam (foldr ExLam body dictionaries) typeBinders)

withTypeVariables :: [TyVarId] -> ValueM a -> ValueM a
withTypeVariables variables action = do
  previous <- gets vsConvertEnv
  modify' $ \state -> state {vsConvertEnv = withTyVars variables previous}
  result <- action
  modify' $ \state -> state {vsConvertEnv = previous}
  pure result

-- | Compile match rows against argument binders. The fallback expression,
-- when given, runs when no row matches. Without a fallback, an empty case
-- reports the failure.
desugarMatchArguments :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarMatchArguments resultType fallback binders argumentTypes works = withJoinArgument (zip binders argumentTypes) $ do
  -- A lazy pattern never fails, so it must not reach the match compiler.
  -- Expand it first: its variables become selector thunks and the column
  -- itself becomes a wildcard.
  expanded <- mapM (expandLazyPatterns binders argumentTypes) works
  desugarMatchColumns resultType fallback binders argumentTypes expanded

-- | Whether a type quantifies type variables or has a context at the top.
isSigmaType :: TcType -> Bool
isSigmaType ty = case ty of
  TcForAllTy {} -> True
  TcQualTy {} -> True
  _ -> False

desugarMatchColumns :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarMatchColumns resultType fallback [] _ ((match, locals) : rest) = do
  failure <- matchFailure resultType fallback [] [] (Syn.matchRhs match) rest
  withMatchLocals locals (desugarRhsWithFailure resultType failure (Syn.matchRhs match))
desugarMatchColumns _ fallback [] _ [] = maybe (failValue "pattern match has no result") pure fallback
desugarMatchColumns resultType fallback binders@(argument : arguments) argumentTypes works
  | argumentType : restTypes <- argumentTypes,
    isSigmaType argumentType,
    representative : _ <- [pattern' | (match, _) <- works, pattern' : _ <- [Syn.matchPats match], patternHasInstantiation pattern'],
    Just annotation <- patternInstantiationAnnotation representative = do
      -- The type checker instantiated the scrutinee type for the match.
      types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
      evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
      let body = tcAnnType annotation
      field <- freshBinder "$pattern_value" body
      let applied = foldl ExApp (foldl ExTyApp (ExVar (binderName argument)) types) evidence
      -- The instantiated column matches the patterns under the
      -- instantiation. An annotation outside it has the polytype.
      result <- desugarMatchArguments resultType fallback (field : arguments) (body : restTypes) (map instantiatedMatchWork works)
      pure (ExLet (Bind field applied) result)
  -- Each existential pattern has its own type variables and dictionaries.
  -- Keep repeated constructors separate when they bind existential type variables.
  | first : rest@(_ : _) <- works,
    let existentialKeys = [patternKey pattern' | (match, _) <- works, pattern' : _ <- [Syn.matchPats match], not (null (patternTypeVariables pattern'))],
    length existentialKeys /= length (orderedUnique existentialKeys) = do
      failure <- desugarMatchArguments resultType fallback binders argumentTypes rest
      shareFailure resultType (Just failure) $ \shared ->
        desugarMatchArguments resultType shared binders argumentTypes [first]
  | any (firstPatternIsOverloadedLiteral . fst) works =
      desugarOverloadedLiteralMatches resultType fallback binders argumentTypes works
  | (first, firstLocals) : rest <- works,
    let firstPatterns = Syn.matchPats first,
    length firstPatterns == length binders,
    all patternIsIrrefutable firstPatterns = do
      extra <- matchArgumentBindings binders argumentTypes first
      failure <- matchFailure resultType fallback binders argumentTypes (Syn.matchRhs first) rest
      withMatchLocals (firstLocals <> matchBinderLocals extra) (desugarRhsWithFailure resultType failure (Syn.matchRhs first))
  | all (maybe False patternIsIrrefutable . listToMaybe . Syn.matchPats . fst) works = do
      (ty, restTypes) <- requiredArgumentTypes argumentTypes
      nextWorks <- mapM (extendMatchWork argument ty) works
      desugarMatchArguments resultType fallback arguments restTypes (map dropMatchWorkPattern nextWorks)
  | (prefix, viewWork : viewRest) <- break (firstPatternIsView . fst) works =
      if null prefix
        then desugarViewPattern resultType fallback argument arguments argumentTypes viewWork viewRest
        else do
          failure <- desugarMatchArguments resultType fallback binders argumentTypes (viewWork : viewRest)
          shareFailure resultType (Just failure) $ \shared ->
            desugarMatchArguments resultType shared binders argumentTypes prefix
  | otherwise = do
      patSynRows <- mapM (firstPatternPatSyn . fst) works
      case break (isJust . snd) (zip works patSynRows) of
        ([], (synWork, Just (info, annotation)) : synRest) ->
          desugarPatSynPattern resultType fallback argument arguments argumentTypes synWork (map fst synRest) info annotation
        (prefix, _ : _) -> do
          failure <- desugarMatchArguments resultType fallback binders argumentTypes (drop (length prefix) works)
          shareFailure resultType (Just failure) $ \shared ->
            desugarMatchArguments resultType shared binders argumentTypes (map fst prefix)
        _ -> do
          maybeFamily <- firstFamilyPattern (map fst works)
          maybeNewtype <- firstNewtypePattern (map fst works)
          case (maybeFamily, maybeNewtype) of
            (Just (pattern', info), _) -> desugarFamilyPatterns resultType fallback argument arguments argumentTypes works pattern' info
            (_, Just (pattern', dataType)) -> desugarNewtypePatterns resultType fallback argument arguments argumentTypes works pattern' dataType
            _
              -- Rows whose first pattern matches anything, after the last
              -- constructor row, are the failure of the constructor rows.
              -- When a constructor row can fail after its constructor
              -- matches, every alternative at every depth of the match
              -- would compile them again: a function of string literal
              -- equations and a final variable equation copied that
              -- equation once for each character of each literal. Compile
              -- them once and share them. Otherwise they occur once, in the
              -- default alternative, where they can use the case binder.
              | (constructorWorks@(_ : _), defaultWorks@(_ : _)) <- splitTrailingDefaults works,
                any rowCanFailAfterConstructor constructorWorks -> do
                  failure <- desugarMatchArguments resultType fallback binders argumentTypes defaultWorks
                  shareFailure resultType (Just failure) $ \shared ->
                    desugarDataPatterns resultType shared argument arguments argumentTypes constructorWorks
              | otherwise -> desugarDataPatterns resultType fallback argument arguments argumentTypes works

-- | Whether a row can still fail after its first constructor matches.
rowCanFailAfterConstructor :: MatchWork -> Bool
rowCanFailAfterConstructor (match, _) =
  case Syn.matchPats match of
    first : rest -> not (all patternIsIrrefutable (patternChildren first <> rest))
    [] -> False

-- | The rows before and after the last row whose first pattern is not a
-- default pattern.
splitTrailingDefaults :: [MatchWork] -> ([MatchWork], [MatchWork])
splitTrailingDefaults works =
  let (defaultsReversed, restReversed) = span (firstPatternIsDefault . fst) (reverse works)
   in (reverse restReversed, reverse defaultsReversed)

-- | Compile a row whose first pattern is a view pattern. The view function
-- is applied to the argument and the result is matched against the inner
-- pattern. The later rows are the failure of the inner match.
desugarViewPattern :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> MatchWork -> [MatchWork] -> ValueM Expr
desugarViewPattern resultType fallback argument arguments argumentTypes (match, locals) rest = do
  (ty, restTypes) <- requiredArgumentTypes argumentTypes
  (viewPattern, viewFunction, inner) <-
    case Syn.matchPats match of
      pattern' : _
        | Just (function, inner) <- patternView pattern' -> pure (pattern', function, inner)
      _ -> failValue "view pattern row does not start with a view pattern"
  failure <-
    if null rest
      then pure fallback
      else Just <$> desugarMatchArguments resultType fallback (argument : arguments) argumentTypes rest
  -- The view function sees the variables that the columns to its left
  -- bind, which the row has collected. Its type does too: a view function
  -- that is only such a variable, as @f@ in @g f (f -> x)@, has the type of
  -- that local. An as-pattern around the view pattern binds the argument,
  -- and the view function sees that alias too.
  extra <- patternMatchBindings viewPattern argument ty
  (applied, innerType) <-
    withLocals (matchLocalBinders (locals <> matchBinderLocals extra)) $
      desugarViewApplication viewFunction argument
  viewBinder <- freshPatternBinder inner innerType
  let match' = match {Syn.matchPats = inner : drop 1 (Syn.matchPats match)}
  body <-
    shareFailure resultType failure $ \shared ->
      desugarMatchArguments resultType shared (viewBinder : arguments) (innerType : restTypes) [(match', locals <> matchBinderLocals extra)]
  pure (ExLet (Bind viewBinder applied) body)

-- | Apply a checked view function to its argument, and give the type of
-- the result. The type checker can quantify the result of the view over
-- the type variables that only the result mentions. Then the view
-- function has a type abstraction, and the application goes under it:
-- @/\a. unF \@a x@ has the type @forall a. a -> a@.
desugarViewApplication :: Syn.Expr -> Binder -> ValueM (Expr, TcType)
desugarViewApplication viewFunction argument =
  case viewFunction of
    Syn.ETc (Syn.ExprAbs abstraction) inner
      | variables@(_ : _) <- tcAbsTypeBinders abstraction,
        null (tcAbsEvidenceBinders abstraction) -> do
          (function, result) <-
            withTypeVariables variables $
              (,) <$> desugarExpr inner <*> viewPatternResultType inner
          typeBinders <- convertTypeBinders variables
          pure (foldr ExTyLam (ExApp function (ExVar (binderName argument))) typeBinders, foldr TcForAllTy result variables)
    _ -> do
      function <- desugarExpr viewFunction
      result <- viewPatternResultType viewFunction
      pure (ExApp function (ExVar (binderName argument)), result)

-- | Read the result type of the checked view function.
viewPatternResultType :: Syn.Expr -> ValueM TcType
viewPatternResultType expression = do
  ty <- requiredExprType expression
  case ty of
    TcFunTy _ result -> pure result
    _ -> failValue "view pattern has no checked function type"

-- | Bind a failure expression once so that each use is a variable.
shareFailure :: TcType -> Maybe Expr -> (Maybe Expr -> ValueM Expr) -> ValueM Expr
shareFailure resultType failure body =
  case failure of
    Nothing -> body Nothing
    Just expression -> shareExpr resultType expression (body . Just)

-- | Run an action with a join argument. The first argument with a fixed
-- representation becomes the join argument, unless an enclosing match
-- already gave one. An enclosing argument is in scope here too.
withJoinArgument :: [(Binder, TcType)] -> ValueM a -> ValueM a
withJoinArgument candidates action = do
  previous <- gets vsJoinArgument
  case previous of
    Just _ -> action
    Nothing -> do
      fixed <- filterM (hasFixedRuntimeRep . snd) candidates
      case fixed of
        [] -> action
        argument : _ -> do
          modify' (\state -> state {vsJoinArgument = Just argument})
          result <- action
          modify' (\state -> state {vsJoinArgument = previous})
          pure result

-- | Bind an expression to a name so that the body can name it more than once.
--
-- The body gets a fresh variable. The binding stays only when the body names
-- it more than once, so a single use keeps the expression where it is and an
-- unused expression disappears. The binding is lazy, so the shared expression
-- does no work until the body needs it.
--
-- When each use is in a tail of the body, the binding is a join point: a
-- function of the join argument that each use calls. A lazy binding would
-- allocate a thunk each time the code runs, also when no use needs it. The
-- calls of a join point are in tail position, thus GRIN lowering compiles
-- each call to a direct call and allocates no closure. The body names the
-- parameter in place of the join argument, thus the simplifier can copy
-- the join point where a case gives the argument a known constructor.
--
-- The binding of a value with an unlifted type is strict. It would run a
-- failure that no use needs. Thus, such an expression is always a function,
-- also when a use is not in a tail. If there is no join argument, it is a
-- function of an unused @Int#@.
shareExpr :: TcType -> Expr -> (Expr -> ValueM Expr) -> ValueM Expr
shareExpr resultType expression body
  -- An atom costs nothing at each use, and a copy keeps it visible to
  -- the simplifier.
  | isAtom expression = body expression
  | otherwise = do
      fixed <- hasFixedRuntimeRep resultType
      -- A value whose representation is still a variable cannot be bound,
      -- so it is repeated at each use instead. Only the body of a
      -- representation-polymorphic pattern synonym matcher gets here, and
      -- its failure is one call of the matcher's failure continuation.
      if not fixed
        then body expression
        else do
          binder <- freshBinder "_fail" resultType
          joinArgument <- gets vsJoinArgument
          let name = binderName binder
          result <- body (ExVar name)
          -- The body adds the matchers that it calls.
          matchers <- gets vsMatchers
          case countUses name result of
            0 -> pure result
            1 -> pure (substituteVar name expression result)
            _ -> do
              kinds <- valueKinds
              kindEnv <- gets (ceKindLookup . vsConvertEnv)
              let unlifted = Tc.isUnliftedTypeWith kinds kindEnv resultType
              case joinArgument of
                Nothing | unlifted -> do
                  package <- gets (cePrimPackage . vsConvertEnv)
                  let intHashTcType = TcTyCon (mkTyConWithOrigin package "GHC.Prim" "Int#" 0) []
                  intHashType <- convertCheckedType intHashTcType
                  joinType <- convertCheckedType (TcFunTy intHashTcType resultType)
                  parameter <- freshBinderFromType "_unused" intHashType
                  call <- ExApp (ExVar name) <$> desugarTypeableIntHash 0
                  pure (ExLet (Bind binder {binderType = joinType} (ExLam parameter expression)) (substituteVar name call result))
                Just (argument, argumentType)
                  | unlifted || onlyTailUses matchers name result -> do
                      joinType <- convertCheckedType (TcFunTy argumentType resultType)
                      parameter <- freshBinderFromType (nameText (binderName argument)) (binderType argument)
                      let call = ExApp (ExVar name) (ExVar (binderName argument))
                          joinBody = substituteVar (binderName argument) (ExVar (binderName parameter)) expression
                      pure (ExLet (Bind binder {binderType = joinType} (ExLam parameter joinBody)) (substituteVar name call result))
                _ -> pure (ExLet (Bind binder expression) result)

-- | Whether an expression is a variable or a literal, with type arguments.
isAtom :: Expr -> Bool
isAtom expression =
  case expression of
    ExVar _ -> True
    ExLit _ _ -> True
    ExTyApp inner _ -> isAtom inner
    _ -> False

-- | Whether each use of a variable is the whole of a tail of an expression.
-- A cast does not change the position of a use. A call of a pattern
-- synonym matcher gives its result in a tail of its continuation or of
-- its failure, thus a tail of those lambdas is a tail of the call. The
-- matcher calls only one of them, and only once.
onlyTailUses :: Set Name -> Name -> Expr -> Bool
onlyTailUses matchers name = go
  where
    go expression =
      case expression of
        ExVar _ -> True
        ExLet binding inner -> countUses name (bindRhs binding) == 0 && go inner
        ExRec bindings inner -> all ((== 0) . countUses name . bindRhs) bindings && go inner
        ExCase scrutinee _ alternatives -> countUses name scrutinee == 0 && all (go . altRhs) alternatives
        ExCast inner _ -> go inner
        ExPack _ _ inner -> go inner
        ExUnpack _ _ package inner -> countUses name package == 0 && go inner
        _
          | Just (arguments, continuations) <- matcherCall expression [] ->
              all ((== 0) . countUses name) arguments && all (go . lambdaBody) continuations
          | otherwise -> countUses name expression == 0
    -- The arguments of a matcher call before the two continuations, and
    -- the continuations. Each continuation is a lambda.
    matcherCall expression arguments =
      case expression of
        ExApp function argument -> matcherCall function (argument : arguments)
        ExTyApp function _ -> matcherCall function arguments
        ExVar head'
          | Set.member head' matchers,
            (fixed, continuations@[_, _]) <- splitAt (length arguments - 2) arguments,
            all isLambda continuations ->
              Just (fixed, continuations)
        _ -> Nothing
    isLambda expression =
      case expression of
        ExLam {} -> True
        ExTyLam {} -> True
        _ -> False
    -- The success continuation binds the existential type variables, the
    -- provided dictionaries and the fields with lambdas.
    lambdaBody expression =
      case expression of
        ExLam _ inner -> lambdaBody inner
        ExTyLam _ inner -> lambdaBody inner
        _ -> expression

-- | Whether the code generator can lay out a value of this type. It cannot
-- when the representation is still a type variable, which is how the result
-- of a pattern synonym matcher is quantified.
hasFixedRuntimeRep :: TcType -> ValueM Bool
hasFixedRuntimeRep ty = do
  kinds <- valueKinds
  kindEnv <- gets (ceKindLookup . vsConvertEnv)
  pure $ case Tc.runtimeRepOfTypeWith kinds kindEnv ty of
    Right (TcTyVar _) -> False
    _ -> True

-- | The number of times an expression names a variable, counted up to two.
countUses :: Name -> Expr -> Int
countUses name = go 0
  where
    go total expression
      | total >= 2 = total
      | otherwise =
          case expression of
            ExVar other -> if other == name then total + 1 else total
            ExCoercion _ -> total
            ExLit _ _ -> total
            ExApp function argument -> go (go total function) argument
            ExTyApp function _ -> go total function
            ExLam _ inner -> go total inner
            ExTyLam _ inner -> go total inner
            ExLet binding inner -> go (go total (bindRhs binding)) inner
            ExRec bindings inner -> go (foldl' go total (map bindRhs bindings)) inner
            ExCase scrutinee _ (NE.toList -> alternatives) -> foldl' go (go total scrutinee) (map altRhs alternatives)
            ExAbsurd scrutinee _ -> go total scrutinee
            ExCast inner _ -> go total inner
            ExPack _ _ inner -> go total inner
            ExUnpack _ _ package inner -> go (go total package) inner
            ExForeignCall _ _ arguments -> foldl' go total arguments

-- | Replace every use of a variable with an expression. The name is fresh, so
-- no binder in the body shadows it.
substituteVar :: Name -> Expr -> Expr -> Expr
substituteVar name value = go
  where
    go expression =
      case expression of
        ExVar other -> if other == name then value else expression
        ExCoercion _ -> expression
        ExLit _ _ -> expression
        ExApp function argument -> ExApp (go function) (go argument)
        ExTyApp function ty -> ExTyApp (go function) ty
        ExLam binder inner -> ExLam binder (go inner)
        ExTyLam binder inner -> ExTyLam binder (go inner)
        ExLet binding inner -> ExLet binding {bindRhs = go (bindRhs binding)} (go inner)
        ExRec bindings inner -> ExRec [binding {bindRhs = go (bindRhs binding)} | binding <- bindings] (go inner)
        ExCase scrutinee binder alternatives ->
          ExCase (go scrutinee) binder (fmap (\alternative -> alternative {altRhs = go (altRhs alternative)}) alternatives)
        ExAbsurd scrutinee resultType -> ExAbsurd (go scrutinee) resultType
        ExCast inner coercion -> ExCast (go inner) coercion
        ExPack package witness inner -> ExPack package witness (go inner)
        ExUnpack typeBinder binder package inner -> ExUnpack typeBinder binder (go package) (go inner)
        ExForeignCall call types arguments -> ExForeignCall call types (map go arguments)

patternView :: Syn.Pattern -> Maybe (Syn.Expr, Syn.Pattern)
patternView pattern' =
  case peelPattern pattern' of
    Syn.PView function inner -> Just (function, inner)
    _ -> Nothing

firstPatternIsView :: Syn.Match -> Bool
firstPatternIsView match =
  case Syn.matchPats match of
    pattern' : _ -> isJust (patternView pattern')
    [] -> False

emptyMatchWork :: Syn.Match -> MatchWork
emptyMatchWork match = (match, mempty)

-- | Replace the lazy patterns of a row with wildcards and bind their
-- variables to selector thunks. A lazy pattern matches without forcing its
-- argument, so each of its variables instead forces the argument on its own
-- first use, exactly as a lazy @let@ pattern binding does.
expandLazyPatterns :: [Binder] -> [TcType] -> MatchWork -> ValueM MatchWork
expandLazyPatterns binders types (match, locals) = do
  let patterns = Syn.matchPats match
  expansions <- mapM expandColumn (zip3 binders types patterns)
  let expanded = map fst expansions <> drop (length expansions) patterns
  pure (match {Syn.matchPats = expanded}, locals <> mconcat (map snd expansions))
  where
    expandColumn (binder, ty, pattern') = expandLazyPattern binder ty pattern'

expandLazyPattern :: Binder -> TcType -> Syn.Pattern -> ValueM (Syn.Pattern, MatchLocals)
expandLazyPattern binder ty pattern' =
  case pattern' of
    Syn.PSourceSpan annotation inner -> rebuild (Syn.PSourceSpan annotation) inner
    Syn.PTc annotation inner -> rebuild (Syn.PTc annotation) inner
    Syn.PParen inner -> rebuild Syn.PParen inner
    Syn.PStrict inner -> rebuild Syn.PStrict inner
    Syn.PTypeSig inner signature -> rebuild (`Syn.PTypeSig` signature) inner
    Syn.PAs name inner -> rebuild (Syn.PAs name) inner
    Syn.PIrrefutable inner -> (Syn.PWildcard,) <$> lazyPatternSelectors binder ty inner
    _ -> pure (pattern', mempty)
  where
    rebuild wrap inner = do
      (expanded, selectors) <- expandLazyPattern binder ty inner
      pure (wrap expanded, selectors)

-- | One selector thunk per variable of a lazy pattern. Forcing a selector
-- matches the pattern against the argument and returns that variable.
lazyPatternSelectors :: Binder -> TcType -> Syn.Pattern -> ValueM MatchLocals
lazyPatternSelectors binder ty pattern' = do
  specs <- patternBinderSpecs pattern'
  mconcat <$> mapM selector specs
  where
    selector (key, name, variableType) = do
      variable <- freshBinder name variableType
      let body = desugarDoPattern variableType binder ty pattern' $ do
            (field, _) <- lookupLocal key name
            pure (ExVar (binderName field))
      pure (MatchLocals [(key, (variable, variableType))] [Bind variable <$> body])

extendMatchWork :: Binder -> TcType -> MatchWork -> ValueM MatchWork
extendMatchWork binder ty (match, locals) = do
  extra <- firstPatternBindings binder ty match
  pure (match, locals <> matchBinderLocals extra)

dropMatchWorkPattern :: MatchWork -> MatchWork
dropMatchWorkPattern (match, locals) = (dropFirstPattern match, locals)

desugarOverloadedLiteralMatches :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarOverloadedLiteralMatches resultType fallback arguments argumentTypes works =
  case works of
    [] -> maybe (overloadedPatternFailure resultType arguments) pure fallback
    work : rest -> do
      failure <- desugarOverloadedLiteralMatches resultType fallback arguments argumentTypes rest
      -- A row with several literal patterns tests each one in turn, and each
      -- test names the failure. Bind the failure once so that the later rows
      -- are not copied into every test.
      shareExpr resultType failure $ \shared ->
        desugarOverloadedLiteralMatch resultType arguments argumentTypes work shared

desugarOverloadedLiteralMatch :: TcType -> [Binder] -> [TcType] -> MatchWork -> Expr -> ValueM Expr
desugarOverloadedLiteralMatch resultType arguments argumentTypes (match, locals) failure =
  compile locals (zip3 arguments argumentTypes (Syn.matchPats match))
  where
    compile current [] = withMatchLocals current (desugarRhsWithFailure resultType (Just failure) (Syn.matchRhs match))
    compile current ((argument, ty, pattern') : rest)
      | patternIsIrrefutable pattern' = do
          extra <- patternMatchBindings pattern' argument ty
          compile (current <> matchBinderLocals extra) rest
      | Just name <- nPlusKPatternBinder pattern' =
          desugarNPlusKPattern resultType argument ty name pattern' failure $ \entries ->
            compile (current <> matchBinderLocals entries) rest
      | isOverloadedLiteralPattern pattern' = do
          test <- desugarOverloadedLiteralPatternTest (ExVar (binderName argument)) pattern'
          testBinder <- literalTestBinder "_case_guard" pattern'
          resultType' <- convertCheckedType resultType
          trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
          falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
          extra <- patternMatchBindings pattern' argument ty
          success <- compile (current <> matchBinderLocals extra) rest
          pure
            ( caseFromList
                test
                (Just testBinder)
                resultType'
                [ Alt (AltData trueName) [] [] success,
                  Alt (AltData falseName) [] [] failure
                ]
            )
      | otherwise =
          let remainingBinders = argument : [binder | (binder, _, _) <- rest]
              remainingTypes = ty : [remainingType | (_, remainingType, _) <- rest]
              remainingMatch = match {Syn.matchPats = pattern' : [remainingPattern | (_, _, remainingPattern) <- rest]}
           in desugarMatchArguments resultType (Just failure) remainingBinders remainingTypes [(remainingMatch, current)]

requiredArgumentTypes :: [TcType] -> ValueM (TcType, [TcType])
requiredArgumentTypes types =
  case types of
    ty : rest -> pure (ty, rest)
    [] -> failValue "pattern match does not have a checked argument type"

firstPatternIsOverloadedLiteral :: Syn.Match -> Bool
firstPatternIsOverloadedLiteral match =
  case Syn.matchPats match of
    pattern' : _ -> isOverloadedLiteralPattern pattern' || isJust (nPlusKPatternBinder pattern')
    [] -> False

-- | The match of an n+k pattern against a binder.
--
-- The continuation gets the bindings of the pattern: the variable of the
-- pattern, and each as-pattern binder around it.
desugarNPlusKPattern :: TcType -> Binder -> TcType -> Syn.UnqualifiedName -> Syn.Pattern -> Expr -> ([(Entity, (Binder, TcType))] -> ValueM Expr) -> ValueM Expr
desugarNPlusKPattern resultType binder ty name pattern' failure success = do
  let scrutinee = ExVar (binderName binder)
  literal <- nPlusKLiteral pattern'
  comparison <- desugarPatternMethod ">=" pattern'
  minus <- desugarPatternMethod "-" pattern'
  testBinder <- freshBinder "_npk_guard" =<< requiredPatternMethodResultType ">=" pattern'
  valueBinder <- freshBinder "_npk" ty
  resultType' <- convertCheckedType resultType
  trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
  falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
  valueEntry <- binderEntry name valueBinder ty
  aliases <- patternMatchBindings pattern' binder ty
  body <- success (aliases <> valueEntry)
  pure
    ( caseFromList
        (ExApp (ExApp comparison scrutinee) literal)
        (Just testBinder)
        resultType'
        [ Alt (AltData trueName) [] [] (ExLet (Bind valueBinder (ExApp (ExApp minus scrutinee) literal)) body),
          Alt (AltData falseName) [] [] failure
        ]
    )

-- | The variable of an n+k pattern under the wrappers of the pattern.
--
-- The match of @n+k@ against @v@ is the test @v >= fromInteger k@, and then
-- @n@ binds to @v - fromInteger k@. The type checker gave each method its
-- checked occurrence.
nPlusKPatternBinder :: Syn.Pattern -> Maybe Syn.UnqualifiedName
nPlusKPatternBinder pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> nPlusKPatternBinder inner
    Syn.PTc _ inner -> nPlusKPatternBinder inner
    Syn.PParen inner -> nPlusKPatternBinder inner
    Syn.PStrict inner -> nPlusKPatternBinder inner
    Syn.PAs _ inner -> nPlusKPatternBinder inner
    Syn.PTypeSig inner _ -> nPlusKPatternBinder inner
    Syn.PNPlusK _ name _ -> Just name
    _ -> Nothing

-- | The value @fromInteger k@ of an n+k pattern.
nPlusKLiteral :: Syn.Pattern -> ValueM Expr
nPlusKLiteral pattern' =
  case peelLiteral pattern' of
    Just integer -> ExApp <$> desugarPatternMethod "fromInteger" pattern' <*> desugarIntegerLiteral integer
    Nothing -> failValue ("invalid n+k pattern: " <> take 80 (show pattern'))
  where
    peelLiteral inner =
      case inner of
        Syn.PSourceSpan _ next -> peelLiteral next
        Syn.PTc _ next -> peelLiteral next
        Syn.PParen next -> peelLiteral next
        Syn.PStrict next -> peelLiteral next
        Syn.PAs _ next -> peelLiteral next
        Syn.PTypeSig next _ -> peelLiteral next
        Syn.PNPlusK _ _ literal
          | Syn.LitInt value Syn.TInteger _ <- Syn.peelLiteralSourceSpan literal -> Just value
        _ -> Nothing

overloadedPatternFailure :: TcType -> [Binder] -> ValueM Expr
overloadedPatternFailure resultType arguments = do
  resultType' <- convertCheckedType resultType
  case arguments of
    argument : _ -> do
      pure (ExAbsurd (ExVar (binderName argument)) resultType')
    [] -> failValue "overloaded literal match has no argument"

-- | The binder of the result of a literal test. An overloaded literal
-- compares with the equality method of its type, and a plain string literal
-- compares with @eqString@, which gives a @Bool@.
literalTestBinder :: Text -> Syn.Pattern -> ValueM Binder
literalTestBinder hint pattern' =
  case overloadedPatternValue pattern' of
    Just (PlainString _, _) -> do
      boolName <- primitiveName "GHC.Types" "Bool" SortTypeConstructor
      freshBinderFromType hint (TyCon boolName)
    _ -> freshBinder hint =<< requiredPatternMethodResultType "==" pattern'

-- | The test of a literal pattern. An overloaded literal converts with
-- fromInteger, fromRational or fromString, and the equality method compares
-- it with the scrutinee. A plain string literal compares with @eqString@.
desugarOverloadedLiteralPatternTest :: Expr -> Syn.Pattern -> ValueM Expr
desugarOverloadedLiteralPatternTest scrutinee pattern' = do
  (value, negative) <-
    maybe
      (failValue ("invalid overloaded literal pattern: " <> take 80 (show pattern')))
      pure
      (overloadedPatternValue pattern')
  case value of
    PlainString string -> do
      eqString <- primitiveName "GHC.Prim.String" "eqString" SortValue
      literal <- desugarStringCharacters string
      castScrutinee <- castPatternScrutinee pattern' scrutinee
      pure (ExApp (ExApp (ExVar eqString) castScrutinee) literal)
    _ -> do
      positive <-
        case value of
          OverloadedInteger integer -> do
            (method, annotation, resolution) <- requiredPatternOccurrence "fromInteger" pattern'
            known <-
              case nameCastProof method of
                Nothing -> knownIntegerLiteral annotation resolution integer
                Just _ -> pure Nothing
            case known of
              Just literal -> pure literal
              Nothing -> ExApp <$> desugarPatternMethod "fromInteger" pattern' <*> desugarIntegerLiteral integer
          OverloadedRational rational ->
            ExApp <$> desugarPatternMethod "fromRational" pattern' <*> desugarRationalLiteral rational
          OverloadedString string ->
            ExApp <$> desugarPatternMethod "fromString" pattern' <*> desugarStringCharacters string
      patternValue <-
        if negative
          then (`ExApp` positive) <$> desugarPatternMethod "negate" pattern'
          else pure positive
      equality <- desugarPatternMethod "==" pattern'
      pure (ExApp (ExApp equality scrutinee) patternValue)

-- | A method of the match of a pattern, cast onto the type that the match
-- uses when a given equality made it fit. The type checker puts the cast on
-- the method name.
desugarPatternMethod :: Text -> Syn.Pattern -> ValueM Expr
desugarPatternMethod name pattern' = do
  (method, annotation, resolution) <- requiredPatternOccurrence name pattern'
  castByName method =<< desugarResolvedOccurrence annotation resolution

requiredPatternMethodResultType :: Text -> Syn.Pattern -> ValueM TcType
requiredPatternMethodResultType name pattern' = do
  (_, annotation, _) <- requiredPatternOccurrence name pattern'
  case applicationResultType (tcAnnType annotation) >>= applicationResultType of
    Just result -> pure result
    Nothing -> failValue ("invalid checked pattern method type for " <> T.unpack name)

requiredPatternOccurrence :: Text -> Syn.Pattern -> ValueM (Syn.Name, TcAnnotation, Resolved)
requiredPatternOccurrence name pattern' =
  maybe
    (failValue ("missing checked " <> T.unpack name <> " occurrence for overloaded literal pattern"))
    pure
    (patternOccurrence name pattern')

patternOccurrence :: Text -> Syn.Pattern -> Maybe (Syn.Name, TcAnnotation, Resolved)
patternOccurrence target pattern' =
  listToMaybe
    [ (name, checked, resolution)
    | name <- patternMatchNames pattern',
      Just (ResolutionOk resolution) <- [Syn.nameResolution name],
      resolutionIdentifier resolution == IdentifierNamed target,
      resolutionNamespace resolution == ResolutionNamespaceTerm,
      Just checked <- [nameAnnotation name]
    ]

-- | The names of the match of a pattern, below its wrappers.
patternMatchNames :: Syn.Pattern -> [Syn.Name]
patternMatchNames pattern' =
  case pattern' of
    Syn.PTc _ inner -> patternMatchNames inner
    Syn.PSourceSpan _ inner -> patternMatchNames inner
    Syn.PParen inner -> patternMatchNames inner
    Syn.PStrict inner -> patternMatchNames inner
    Syn.PIrrefutable inner -> patternMatchNames inner
    Syn.PAs _ inner -> patternMatchNames inner
    Syn.PTypeSig inner _ -> patternMatchNames inner
    Syn.PLit match _ -> Syn.literalMatchNames match
    Syn.PNegLit match _ -> Syn.literalMatchNames match
    Syn.PNPlusK match _ _ -> Syn.nPlusKMatchNames match
    Syn.PList match _ -> foldMap Syn.listMatchNames match
    _ -> []

-- | The value of a literal pattern that compares with an equality test.
data OverloadedLiteral
  = OverloadedInteger Integer
  | OverloadedRational Rational
  | OverloadedString [Char]
  | -- | A string literal of two or more characters without
    -- OverloadedStrings. It compares with @eqString@, as in GHC, and not
    -- character by character: one test per equation makes much less code
    -- than a match on each character of each literal.
    PlainString [Char]

isOverloadedLiteralPattern :: Syn.Pattern -> Bool
isOverloadedLiteralPattern = isJust . overloadedPatternValue

-- | The literal of an overloaded literal pattern, with a flag for a negated literal.
overloadedPatternValue :: Syn.Pattern -> Maybe (OverloadedLiteral, Bool)
overloadedPatternValue pattern' = go pattern'
  where
    -- OverloadedStrings converts a string pattern with fromString. Without
    -- the extension the resolver leaves the pattern alone. A literal of two
    -- or more characters then compares with eqString, and a shorter one
    -- matches as the list of its characters, as in GHC.
    overloadedString = isJust (patternOccurrence "fromString" pattern')
    go inner' =
      case inner' of
        Syn.PSourceSpan _ inner -> go inner
        Syn.PTc _ inner -> go inner
        Syn.PParen inner -> go inner
        Syn.PStrict inner -> go inner
        Syn.PIrrefutable inner -> go inner
        Syn.PAs _ inner -> go inner
        Syn.PTypeSig inner _ -> go inner
        Syn.PLit _ literal -> (,False) <$> overloadedLiteralValue overloadedString literal
        Syn.PNegLit _ literal -> (,True) <$> overloadedLiteralValue overloadedString literal
        _ -> Nothing

overloadedLiteralValue :: Bool -> Syn.Literal -> Maybe OverloadedLiteral
overloadedLiteralValue overloadedString literal =
  case Syn.peelLiteralSourceSpan literal of
    Syn.LitInt value Syn.TInteger _ -> Just (OverloadedInteger value)
    Syn.LitFloat value Syn.TFractional _ -> Just (OverloadedRational (floatValueToRational value))
    Syn.LitString value source
      | overloadedString -> Just (OverloadedString (stringLiteralCharacters value source))
      | T.compareLength value 2 /= LT -> Just (PlainString (stringLiteralCharacters value source))
    _ -> Nothing

desugarDataPatterns :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarDataPatterns resultType fallback argument arguments argumentTypes works = do
  (scrutineeType, _) <- requiredArgumentTypes argumentTypes
  case listToMaybe [cast | (match, _) <- works, pattern' : _ <- [Syn.matchPats match], Just cast <- [patternScrutineeCast pattern']] of
    Just (target, proof) -> withCoercion proof (matchRefined target)
    Nothing -> do
      refinement <- scrutineeRefinement scrutineeType
      case refinement of
        Nothing -> do
          caseBinder <- freshBinderFromType "_scrut" (binderType argument)
          desugarScrutineePatterns resultType fallback (ExVar (binderName argument)) caseBinder caseBinder arguments argumentTypes works
        Just (refinedType, coercion) -> matchRefined refinedType coercion
  where
    matchRefined refinedType coercion = do
      caseBinder <- freshBinder "_scrut" refinedType
      desugarScrutineePatterns resultType fallback (ExCast (ExVar (binderName argument)) coercion) caseBinder argument arguments argumentTypes works

-- | The type checker supplies the cast before a constructor pattern match.
patternScrutineeCast :: Syn.Pattern -> Maybe (TcType, Ev.Coercion)
patternScrutineeCast pattern' = case pattern' of
  Syn.PTc (Syn.PatternCast (TcCastAnnotation (Just proof) target)) _ -> Just (target, proof)
  Syn.PTc _ inner -> patternScrutineeCast inner
  Syn.PSourceSpan _ inner -> patternScrutineeCast inner
  Syn.PParen inner -> patternScrutineeCast inner
  Syn.PStrict inner -> patternScrutineeCast inner
  Syn.PAs _ inner -> patternScrutineeCast inner
  Syn.PTypeSig inner _ -> patternScrutineeCast inner
  _ -> Nothing

-- | The pattern below its scrutinee cast, or the pattern itself when it has
-- no cast. A wrapper above the cast, for example the parentheses of
-- @\\(W v) -> ..@, has the scrutinee type. The pattern below the cast has
-- the constructor result type. A cast without a proof also counts: the
-- type checker gives no proof when the two types are equal after type
-- family reductions, as @EffectRep (DispatchOf (W w)) (W w)@ and
-- @StaticRep (W w)@ are.
patternBelowScrutineeCast :: Syn.Pattern -> Syn.Pattern
patternBelowScrutineeCast pattern' = fromMaybe pattern' (go pattern')
  where
    go current = case current of
      Syn.PTc (Syn.PatternCast _) inner -> Just inner
      Syn.PTc _ inner -> go inner
      Syn.PSourceSpan _ inner -> go inner
      Syn.PParen inner -> go inner
      Syn.PStrict inner -> go inner
      Syn.PAs _ inner -> go inner
      Syn.PTypeSig inner _ -> go inner
      _ -> Nothing

castPatternScrutinee :: Syn.Pattern -> Expr -> ValueM Expr
castPatternScrutinee pattern' expression =
  case patternScrutineeCast pattern' of
    Just (_, proof) -> withCoercion proof (pure . ExCast expression)
    Nothing -> pure expression

-- | The type that a given equality refines the scrutinee to, with the proof.
--
-- An earlier pattern of the same equation can match a GADT constructor. Such
-- a match gives an equality between a type variable and the type that the
-- constructor fixes it to. The type of a later argument can be that
-- variable, and then its own patterns match the fixed type. The case must
-- match the fixed type, thus the scrutinee carries the proof as a cast.
-- Without such an equality the result is 'Nothing' and the scrutinee keeps
-- its own type.
scrutineeRefinement :: TcType -> ValueM (Maybe (TcType, Coercion))
scrutineeRefinement scrutineeType =
  case scrutineeType of
    TcTyVar _ -> do
      equalities <- gets vsGivenEqualities
      pure
        ( listToMaybe
            ( [ (right, CoVar (binderName binder))
              | (left, right, binder) <- equalities,
                left == scrutineeType,
                not (isTypeVariable right)
              ]
                <> [ (left, CoSym (CoVar (binderName binder)))
                   | (left, right, binder) <- equalities,
                     right == scrutineeType,
                     not (isTypeVariable left)
                   ]
            )
        )
    _ -> pure Nothing

isTypeVariable :: TcType -> Bool
isTypeVariable ty =
  case ty of
    TcTyVar _ -> True
    _ -> False

-- | Match a scrutinee expression against constructor patterns. The root
-- binder gets the variable bindings of the first pattern. It has the checked
-- scrutinee type. The case binder has the type of the scrutinee expression.
desugarScrutineePatterns :: TcType -> Maybe Expr -> Expr -> Binder -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> ValueM Expr
desugarScrutineePatterns resultType fallback scrutinee caseBinder root arguments argumentTypes works = do
  (scrutineeType, restTypes) <- requiredArgumentTypes argumentTypes
  resultType' <- convertCheckedType resultType
  -- Each row is keyed once, and each group takes the rows of its key and
  -- the default rows, in their order. Keying the rows again for every
  -- group would render every literal of a function of thousands of
  -- literal equations once for each distinct literal.
  let keyedWorks = [(index, firstPatternKey match, work) | (index, work@(match, _)) <- zip [0 :: Int ..] works]
      keys = orderedUnique [key | (_, Just key, _) <- keyedWorks]
      defaultRows = [(index, work) | (index, Nothing, work) <- keyedWorks]
      defaultWorks = map snd defaultRows
      rowsByKey = Map.map reverse (Map.fromListWith (<>) [(key, [(index, work)]) | (index, Just key, work) <- keyedWorks])
      groupWorks key = map snd (mergeRows (Map.findWithDefault [] key rowsByKey) defaultRows)
  -- Every alternative can name the fallback, so bind it once outside the case
  -- instead of copying the later equations into each alternative.
  shareFailure resultType fallback $ \shared -> do
    constructorAlternatives <- mapM (\key -> desugarPatternGroup resultType shared arguments restTypes scrutineeType root (groupWorks key) key) keys
    defaultAlternatives <-
      case defaultWorks of
        [] -> pure [Alt AltDefault [] [] failure | Just failure <- [shared]]
        _ -> do
          updated <- mapM (extendMatchWork root scrutineeType) defaultWorks
          body <- desugarMatchArguments resultType shared arguments restTypes (map dropMatchWorkPattern updated)
          pure [Alt AltDefault [] [] body]
    pure (caseFromList scrutinee (Just caseBinder) resultType' (constructorAlternatives <> defaultAlternatives))

firstFamilyPattern :: [Syn.Match] -> ValueM (Maybe (Syn.Pattern, DataFamilyInstanceInfo))
firstFamilyPattern matches = do
  facts <- gets vsFacts
  pure $ do
    pattern' <-
      listToMaybe
        [ candidate
        | match <- matches,
          candidate : _ <- [Syn.matchPats match],
          not (patternIsDefault candidate)
        ]
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    info <- familyConstructorOf key facts
    pure (pattern', info)

-- | A data-family pattern matches the representation type. Cast the
-- scrutinee with the family axiom. A newtype instance also casts with the
-- representation axiom, and then binds the field.
--
-- The instance arguments come from the type of the pattern, not from the
-- type of the scrutinee. The type checker gives the constructor result type
-- to the pattern. The scrutinee type can be a type family application, for
-- example @Mutable Vector s ()@, that reduces to the instance type.
desugarFamilyPatterns :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> Syn.Pattern -> DataFamilyInstanceInfo -> ValueM Expr
desugarFamilyPatterns resultType fallback argument remaining argumentTypes works representative info = do
  (scrutineeType, restTypes) <- requiredArgumentTypes argumentTypes
  instanceType <- requiredPatternType representative
  instanceArguments <- familyInstanceArguments info instanceType
  axiomArguments <- familyAxiomArguments info instanceArguments
  scrutinee <- castPatternScrutinee representative (ExVar (binderName argument))
  let familyCoercion = CoAxiom (familyAxiomName info) axiomArguments
  if dfiiIsNewtype info
    then do
      child <-
        case patternChildren representative of
          [pattern'] -> pure pattern'
          _ -> failValue ("newtype family pattern does not have one field: " <> T.unpack (dfiiFamilyName info))
      childType <- requiredPatternType child
      field <- freshPatternBinder child childType
      rooted <- mapM (extendMatchWork argument scrutineeType) works
      expanded <- mapMaybeM (specializeMatchWork (patternKey representative) 1 [field] [childType]) rooted
      let unwrapped = ExCast scrutinee (CoTrans familyCoercion (CoAxiom (familyRepresentationAxiomName info) axiomArguments))
      body <- desugarMatchArguments resultType fallback (field : remaining) (childType : restTypes) expanded
      pure (ExLet (Bind field unwrapped) body)
    else do
      representationType <- convertCheckedType (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
      caseBinder <- freshBinderFromType "_scrut" representationType
      desugarScrutineePatterns resultType fallback (ExCast scrutinee familyCoercion) caseBinder argument remaining argumentTypes works

firstNewtypePattern :: [Syn.Match] -> ValueM (Maybe (Syn.Pattern, DataTypeInfo))
firstNewtypePattern matches = do
  facts <- gets vsFacts
  pure $ do
    pattern' <-
      listToMaybe
        [ candidate
        | match <- matches,
          candidate : _ <- [Syn.matchPats match],
          not (patternIsDefault candidate)
        ]
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    dataType <- newtypeConstructorOf key facts
    pure (pattern', dataType)

patternConstructorSourceName :: Syn.Pattern -> Maybe Syn.Name
patternConstructorSourceName pattern' =
  case peelPattern pattern' of
    Syn.PCon name _ _ -> Just name
    Syn.PInfix _ name _ -> Just name
    _ -> Nothing

desugarNewtypePatterns :: TcType -> Maybe Expr -> Binder -> [Binder] -> [TcType] -> [MatchWork] -> Syn.Pattern -> DataTypeInfo -> ValueM Expr
desugarNewtypePatterns resultType fallback argument remaining argumentTypes works representative dataType = do
  (scrutineeType, restTypes) <- requiredArgumentTypes argumentTypes
  child <-
    case patternChildren representative of
      [pattern'] -> pure pattern'
      _ -> failValue ("newtype pattern does not have one field: " <> T.unpack (dtiName dataType))
  childType <- newtypeFieldType dataType scrutineeType child
  field <- freshPatternBinder child childType
  typeArguments <- newtypePatternArguments representative
  convertedArguments <- convertNewtypeAxiomArguments dataType typeArguments
  rooted <- mapM (extendMatchWork argument scrutineeType) works
  expanded <- mapMaybeM (specializeMatchWork (patternKey representative) 1 [field] [childType]) rooted
  scrutinee <- castPatternScrutinee representative (ExVar (binderName argument))
  let tyCon = dtiTyCon dataType
      axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
      unwrapped = ExCast scrutinee (CoAxiom axiom convertedArguments)
  body <- desugarMatchArguments resultType fallback (field : remaining) (childType : restTypes) expanded
  pure (ExLet (Bind field unwrapped) body)

mapMaybeM :: (a -> ValueM (Maybe b)) -> [a] -> ValueM [b]
mapMaybeM action values = catMaybes <$> mapM action values

-- | The field type of a newtype pattern at the scrutinee type. The kind
-- variables of a poly-kinded newtype are not arguments of the scrutinee
-- type, so the kinds of its arguments give them: a field
-- @forall x. p b x -> q a x@ quantifies @x@ at a kind variable.
newtypeFieldType :: DataTypeInfo -> TcType -> Syn.Pattern -> ValueM TcType
newtypeFieldType dataType scrutineeType child = do
  env <- gets vsConvertEnv
  let kindSubstitution =
        case scrutineeType of
          TcTyCon tyCon arguments ->
            either (const Map.empty) Tc.tcInvisibleKindSubstitution (Tc.typeApplicationKindsWith (ceKinds env) (ceKindLookup env) tyCon arguments Nothing)
          _ -> Map.empty
  case dtiConstructors dataType of
    [constructor]
      | Just (Just fieldType) <- foreignConstructorField scrutineeType constructor ->
          pure (applySubst kindSubstitution fieldType)
    _ -> requiredPatternType child

newtypePatternArguments :: Syn.Pattern -> ValueM [TcType]
newtypePatternArguments pattern' = do
  -- An as-pattern binder or a lambda parameter can have a type family type.
  -- Use the checked constructor annotation for the newtype axiom arguments.
  annotation <- maybe (failValue "missing checked newtype pattern type") pure (patternAnnotation (patternBelowScrutineeCast pattern'))
  case constructorResultType (length (patternChildren pattern')) (tcAnnType annotation) of
    TcTyCon _ arguments -> pure arguments
    ty -> failValue ("newtype pattern has an invalid checked type: " <> show ty)

constructorResultType :: Int -> TcType -> TcType
constructorResultType arity ty =
  case ty of
    TcForAllTy _ body -> constructorResultType arity body
    TcQualTy _ body -> constructorResultType arity body
    TcFunTy _ result
      | arity > 0 -> constructorResultType (arity - 1) result
    _ -> ty

desugarPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> ValueM Alt
desugarPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key = do
  pattern' <-
    case [candidate | (match, _) <- works, candidate : _ <- [Syn.matchPats match], not (patternIsDefault candidate), patternKey candidate == key] of
      candidate : _ -> pure candidate
      [] -> failValue ("missing representative pattern for " <> T.unpack key)
  maybeInfo <- patternDataCon pattern'
  case maybeInfo of
    Just info
      | not (all (repIsStored . dcfiRep) (dciFields info)) ->
          desugarUnpackedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' info
    _ -> sourceGroup pattern'
  where
    sourceGroup pattern' = do
      constructor <- patternConstructor pattern'
      let subpatterns = patternChildren pattern'
          predicates = patternGivenPredicates pattern'
          typeVariables = patternTypeVariables pattern'
      withTypeVariables typeVariables $ do
        typeBinders <- convertTypeBinders typeVariables
        fieldTypes <- patternFieldTypes pattern' subpatterns
        fields <- zipWithM freshPatternBinder subpatterns fieldTypes
        dictionaries <- mapM freshDictionaryBinder predicates
        rooted <- mapM (extendMatchWork caseBinder scrutineeType) works
        expanded <- mapMaybeM (specializeMatchWork key (length fields) fields fieldTypes) rooted
        body <-
          withAlternativeScope
            (not (null typeBinders))
            (zipWith Dictionary predicates dictionaries)
            (desugarMatchArguments resultType fallback (fields <> remaining) (fieldTypes <> restTypes) expanded)
        pure (Alt constructor typeBinders (dictionaries <> fields) body)

specializeMatchWork :: Text -> Int -> [Binder] -> [TcType] -> MatchWork -> ValueM (Maybe MatchWork)
specializeMatchWork key arity fields fieldTypes (match, locals) =
  case specializeMatch key arity match of
    Nothing -> pure Nothing
    Just specialized ->
      case Syn.matchPats match of
        pattern' : _
          | not (patternIsDefault pattern'),
            patternKey pattern' == key -> do
              extra <- concat <$> mapM (\(child, field, fieldType) -> patternMatchBindings child field fieldType) (zip3 (patternChildren pattern') fields fieldTypes)
              pure (Just (specialized, locals <> matchBinderLocals extra))
        _ -> pure (Just (specialized, locals))

patternHasInstantiation :: Syn.Pattern -> Bool
patternHasInstantiation pattern' = case pattern' of
  Syn.PTc info inner -> info == Syn.PatternInstantiation || patternHasInstantiation inner
  Syn.PSourceSpan _ inner -> patternHasInstantiation inner
  Syn.PParen inner -> patternHasInstantiation inner
  _ -> False

-- | The annotation of the instantiation of a pattern: its type arguments,
-- its evidence and the instantiated type. A lambda parameter has the
-- polytype as an annotation outside the instantiation, thus the outermost
-- annotation is not always the instantiation.
patternInstantiationAnnotation :: Syn.Pattern -> Maybe TcAnnotation
patternInstantiationAnnotation pattern' = case pattern' of
  Syn.PTc Syn.PatternInstantiation inner -> patternAnnotation inner
  Syn.PTc _ inner -> patternInstantiationAnnotation inner
  Syn.PSourceSpan _ inner -> patternInstantiationAnnotation inner
  Syn.PParen inner -> patternInstantiationAnnotation inner
  _ -> Nothing

-- | Replace the first pattern of a match with the pattern under its
-- instantiation, when it has one. The annotation of the instantiation goes
-- too: its evidence is what the match applies the value to, not evidence
-- that the pattern binds (see 'patternGivenPredicates').
instantiatedMatchWork :: MatchWork -> MatchWork
instantiatedMatchWork (match, locals) =
  case Syn.matchPats match of
    pattern' : rest
      | Just inner <- underInstantiation pattern' -> (match {Syn.matchPats = inner : rest}, locals)
    _ -> (match, locals)
  where
    underInstantiation current = case current of
      Syn.PTc Syn.PatternInstantiation inner -> Just (skipApplication inner)
      Syn.PTc _ inner -> underInstantiation inner
      Syn.PSourceSpan _ inner -> underInstantiation inner
      Syn.PParen inner -> underInstantiation inner
      _ -> Nothing
    skipApplication current = case current of
      Syn.PTc (Syn.PatternType _) inner -> inner
      Syn.PSourceSpan annotation inner -> Syn.PSourceSpan annotation (skipApplication inner)
      _ -> current

patternGivenPredicates :: Syn.Pattern -> [Pred]
patternGivenPredicates = go
  where
    go pattern' =
      case pattern' of
        Syn.PTc Syn.PatternInstantiation inner -> skipApplication inner
        Syn.PTc info inner -> infoPredicates info <> go inner
        Syn.PSourceSpan _ inner -> go inner
        Syn.PParen inner -> go inner
        Syn.PStrict inner -> go inner
        Syn.PIrrefutable inner -> go inner
        Syn.PAs _ inner -> go inner
        Syn.PTypeSig inner _ -> go inner
        Syn.PCon name _ _ -> namePredicates name
        Syn.PInfix _ name _ -> namePredicates name
        _ -> []
    skipApplication (Syn.PTc (Syn.PatternType _) inner) = go inner
    skipApplication (Syn.PTc _ inner) = skipApplication inner
    skipApplication (Syn.PSourceSpan _ inner) = skipApplication inner
    skipApplication inner = go inner
    infoPredicates info =
      maybe [] evidencePredicates (patternInfoType info)
    namePredicates name =
      concat
        [ evidencePredicates checked
        | Just checked <- [nameAnnotation name]
        ]
    evidencePredicates checked = [predicate | Ev.EvGiven predicate <- tcAnnEvidenceTerms checked]

patternTypeVariables :: Syn.Pattern -> [TyVarId]
patternTypeVariables = go
  where
    go pattern' =
      case pattern' of
        Syn.PTc info inner -> infoTypeVariables info <> go inner
        Syn.PSourceSpan _ inner -> go inner
        Syn.PParen inner -> go inner
        Syn.PStrict inner -> go inner
        Syn.PIrrefutable inner -> go inner
        Syn.PAs _ inner -> go inner
        Syn.PTypeSig inner _ -> go inner
        _ -> []
    infoTypeVariables info =
      maybe [] tcAnnTypeBinders (patternInfoType info)

-- | The key of the first pattern of a row, or nothing for a default row.
firstPatternKey :: Syn.Match -> Maybe Text
firstPatternKey match =
  case Syn.matchPats match of
    pattern' : _ | not (patternIsDefault pattern') -> Just (patternKey pattern')
    _ -> Nothing

-- | The distinct values in the order of their first occurrence.
orderedUnique :: (Ord a) => [a] -> [a]
orderedUnique = go Set.empty
  where
    go _ [] = []
    go seen (value : rest)
      | value `Set.member` seen = go seen rest
      | otherwise = value : go (Set.insert value seen) rest

-- | Merge two lists of rows that are each in row order.
mergeRows :: [(Int, a)] -> [(Int, a)] -> [(Int, a)]
mergeRows [] rows = rows
mergeRows rows [] = rows
mergeRows left@(leftRow : leftRest) right@(rightRow : rightRest)
  | fst leftRow <= fst rightRow = leftRow : mergeRows leftRest right
  | otherwise = rightRow : mergeRows left rightRest

patternKey :: Syn.Pattern -> Text
patternKey pattern' =
  case peelPattern pattern' of
    Syn.PCon name _ _ -> Syn.nameText name
    Syn.PInfix _ name _ -> Syn.nameText name
    Syn.PList _ [] -> "[]"
    Syn.PList _ (_ : _) -> ":"
    Syn.PUnboxedSum alternative arity _ -> unboxedSumDataConName (alternative + 1) arity
    Syn.PTuple _ fields -> "(" <> T.replicate (max 0 (length fields - 1)) "," <> ")"
    Syn.PLit _ literal
      | isBoxedCharacterLiteral literal -> "C#"
      | otherwise -> T.pack (show (literalValueKey (Syn.peelLiteralSourceSpan literal)))
    _ -> "_"

-- | A literal without its source text. Two spellings of the same value, for
-- example the character of the string literal @"-"@ and the character
-- literal @'-'@, must have the same key. Otherwise each spelling gets its
-- own alternative, and the rows of the second alternative never match.
literalValueKey :: Syn.Literal -> Syn.Literal
literalValueKey literal =
  case literal of
    Syn.LitInt value numericType _ -> Syn.LitInt value numericType T.empty
    Syn.LitFloat value floatType _ -> Syn.LitFloat value floatType T.empty
    Syn.LitChar value _ -> Syn.LitChar value T.empty
    Syn.LitCharHash value _ -> Syn.LitCharHash value T.empty
    -- Two literals with different surrogates have the same text.
    Syn.LitString value source
      | T.any (== '\xFFFD') value -> Syn.LitString value (T.pack (show (stringLiteralCharacters value source)))
      | otherwise -> Syn.LitString value T.empty
    Syn.LitStringHash value _ -> Syn.LitStringHash value T.empty
    _ -> literal

firstPatternIsDefault :: Syn.Match -> Bool
firstPatternIsDefault match =
  case Syn.matchPats match of
    pattern' : _ -> patternIsDefault pattern'
    [] -> False

firstPatternBindings :: Binder -> TcType -> Syn.Match -> ValueM [(Entity, (Binder, TcType))]
firstPatternBindings binder ty match =
  case Syn.matchPats match of
    pattern' : _ -> patternMatchBindings pattern' binder ty
    [] -> pure []

matchArgumentBindings :: [Binder] -> [TcType] -> Syn.Match -> ValueM [(Entity, (Binder, TcType))]
matchArgumentBindings binders types match =
  concat <$> mapM (\(pattern', binder, ty) -> patternMatchBindings pattern' binder ty) (zip3 (Syn.matchPats match) binders types)

dropFirstPattern :: Syn.Match -> Syn.Match
dropFirstPattern match = match {Syn.matchPats = drop 1 (Syn.matchPats match)}

specializeMatch :: Text -> Int -> Syn.Match -> Maybe Syn.Match
specializeMatch key arity match =
  case Syn.matchPats match of
    pattern' : rest
      | patternIsDefault pattern' -> Just match {Syn.matchPats = replicate arity Syn.PWildcard <> rest}
      | patternKey pattern' == key -> Just match {Syn.matchPats = patternChildren pattern' <> rest}
      | otherwise -> Nothing
    [] -> Nothing

patternIsIrrefutable :: Syn.Pattern -> Bool
patternIsIrrefutable pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternIsIrrefutable inner
    Syn.PTc _ inner -> patternIsIrrefutable inner
    Syn.PParen inner -> patternIsIrrefutable inner
    Syn.PAs _ inner -> patternIsIrrefutable inner
    Syn.PIrrefutable {} -> True
    Syn.PTypeSig inner _ -> patternIsIrrefutable inner
    Syn.PVar {} -> True
    Syn.PWildcard -> True
    _ -> False

patternIsDefault :: Syn.Pattern -> Bool
patternIsDefault pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternIsDefault inner
    Syn.PTc _ inner -> patternIsDefault inner
    Syn.PParen inner -> patternIsDefault inner
    Syn.PAs _ inner -> patternIsDefault inner
    Syn.PStrict inner -> patternIsDefault inner
    Syn.PIrrefutable {} -> True
    Syn.PTypeSig inner _ -> patternIsDefault inner
    Syn.PVar {} -> True
    Syn.PWildcard -> True
    _ -> False

patternChildren :: Syn.Pattern -> [Syn.Pattern]
patternChildren pattern' =
  case peelPattern pattern' of
    Syn.PCon _ _ children -> children
    Syn.PInfix left _ right -> [left, right]
    Syn.PList _ [] -> []
    Syn.PList _ (item : items) ->
      let tailPattern = Syn.PList Nothing items
          -- The tail has the list type. An alias above the scrutinee cast,
          -- as @xs@ in @xs\@[_, _]@, has the scrutinee type.
          checkedTail =
            case patternType (patternBelowScrutineeCast pattern') of
              Just ty -> Syn.PTc (Syn.PatternType (typePattern ty)) tailPattern
              Nothing -> tailPattern
       in [item, checkedTail]
    Syn.PUnboxedSum _ _ inner -> [inner]
    Syn.PTuple _ children -> children
    Syn.PLit _ literal
      | Syn.LitChar value source <- Syn.peelLiteralSourceSpan literal -> [Syn.PLit Syn.LiteralMatchFixed (Syn.LitCharHash value source)]
    _ -> []

patternConstructor :: Syn.Pattern -> ValueM AltCon
patternConstructor pattern' =
  case peelPattern pattern' of
    Syn.PCon name _ _ -> AltData <$> resolvedTermName name
    Syn.PInfix _ name _ -> AltData <$> resolvedTermName name
    Syn.PList _ [] -> AltData <$> primitiveName "GHC.Types" "[]" SortDataConstructor
    Syn.PList _ (_ : _) -> AltData <$> primitiveName "GHC.Types" ":" SortDataConstructor
    Syn.PUnboxedSum alternative arity _ ->
      AltData <$> primitiveName "GHC.Types" (unboxedSumDataConName (alternative + 1) arity) SortDataConstructor
    Syn.PTuple flavor fields ->
      let arity = length fields
          constructor = tupleConstructorText flavor arity
          moduleName' =
            case flavor of
              Syn.Boxed -> "GHC.Tuple"
              Syn.Unboxed -> "GHC.Types"
       in AltData <$> primitiveName moduleName' constructor SortDataConstructor
    Syn.PLit _ literal
      | isBoxedCharacterLiteral literal -> AltData <$> boxedCharConstructor
      | otherwise -> AltLit <$> patternLiteral literal
    Syn.PWildcard -> pure AltDefault
    Syn.PVar {} -> pure AltDefault
    unsupported -> failValue ("unsupported System FC pattern: " <> take 80 (show unsupported))

patternLiteral :: Syn.Literal -> ValueM Literal
patternLiteral literal = do
  kinds <- valueKinds
  case Syn.peelLiteralSourceSpan literal of
    Syn.LitInt value numericType _ -> LitInt <$> convertRuntimeRep (numericRepresentation kinds numericType) <*> pure value
    Syn.LitChar value _ -> LitChar <$> convertRuntimeRep (wordRep kinds) <*> pure value
    Syn.LitCharHash value _ -> LitChar <$> convertRuntimeRep (wordRep kinds) <*> pure value
    unsupported -> failValue ("unsupported System FC pattern literal: " <> show unsupported)

isBoxedCharacterLiteral :: Syn.Literal -> Bool
isBoxedCharacterLiteral literal =
  case Syn.peelLiteralSourceSpan literal of
    Syn.LitChar {} -> True
    _ -> False

patternFieldTypes :: Syn.Pattern -> [Syn.Pattern] -> ValueM [TcType]
patternFieldTypes parent children
  | Syn.PLit _ literal <- peelPattern parent,
    isBoxedCharacterLiteral literal =
      (: []) <$> boxedCharFieldType
  -- A nested GADT pattern can refine a child annotation. The parent
  -- alternative must bind the fields before that refinement takes effect.
  -- Its checked constructor type supplies the unrefined field types.
  | Just annotation <- patternAnnotation parent,
    let (_, body) = peelForAlls (tcAnnType annotation)
        (_, constructorType) = peelConstraints body
        (fields, _) = splitFunctionType constructorType,
    length fields == length children =
      pure fields
  -- A child with a cast has the cast target as its checked type. The field
  -- has the type that the constructor declares, and the match on the child
  -- casts the field to the target. A given equality can make the two types
  -- different: a tuple pattern can get @(Int, Wrap p)@ for the field type
  -- @(Int, Key p)@ when @Key p ~ Wrap p@ is a given.
  --
  -- The checked pattern type supplies the universal variables. The
  -- alternative binds the pattern type variables in the order of the
  -- existential variables, thus these supply the existential variables. The
  -- child types cannot supply them, because a child with a cast does not
  -- have the field type.
  | any (isJust . patternScrutineeCast) children = do
      maybeInfo <- patternDataCon parent
      useType <- requiredPatternType parent
      maybeUniversals <- maybe (pure Nothing) (`constructorSubstitution` useType) maybeInfo
      let typeVariables = patternTypeVariables parent
      case maybeInfo of
        Just info
          | length (dciFields info) == length children,
            length (dciExTyVars info) == length typeVariables,
            Just universals <- maybeUniversals -> do
              let existentials = Map.fromList (zip (map tvUnique (dciExTyVars info)) (map TcTyVar typeVariables))
                  substitution = Map.union universals existentials
              pure [applySubst substitution (dcfiType field) | field <- dciFields info]
        _ -> mapM requiredPatternType children
  | otherwise = mapM requiredPatternType children

freshPatternBinder :: Syn.Pattern -> TcType -> ValueM Binder
freshPatternBinder pattern' = freshBinder (fromMaybe "_pat" (barePatternName pattern'))

patternMatchBindings :: Syn.Pattern -> Binder -> TcType -> ValueM [(Entity, (Binder, TcType))]
patternMatchBindings pattern' binder ty =
  case pattern' of
    Syn.PSourceSpan _ inner -> patternMatchBindings inner binder ty
    Syn.PTc _ inner -> patternMatchBindings inner binder ty
    Syn.PParen inner -> patternMatchBindings inner binder ty
    Syn.PStrict inner -> patternMatchBindings inner binder ty
    Syn.PIrrefutable inner -> patternMatchBindings inner binder ty
    Syn.PTypeSig inner _ -> patternMatchBindings inner binder ty
    Syn.PVar name -> binderEntry name binder ty
    Syn.PAs name inner -> (<>) <$> binderEntry name binder ty <*> patternMatchBindings inner binder ty
    _ -> pure []

binderEntry :: Syn.UnqualifiedName -> Binder -> TcType -> ValueM [(Entity, (Binder, TcType))]
binderEntry name binder ty = do
  key <- requiredBinderKey name
  pure [(key, (binder, ty))]

-- | The constructor pattern under the wrappers of a pattern. A string literal
-- pattern peels to the list pattern of its characters.
peelPattern :: Syn.Pattern -> Syn.Pattern
peelPattern pattern' = go pattern'
  where
    go inner =
      case inner of
        _
          | Just view <- overloadedListView inner -> view
        Syn.PSourceSpan _ next -> go next
        Syn.PTc _ next -> go next
        Syn.PParen next -> go next
        Syn.PStrict next -> go next
        Syn.PIrrefutable next -> go next
        Syn.PAs _ next -> go next
        Syn.PTypeSig next _ -> go next
        Syn.PLit _ literal
          | Just expanded <- stringLiteralListPattern (patternType (patternBelowScrutineeCast pattern')) literal -> expanded
        _ -> inner

-- | Under OverloadedLists, the type checker gives the @toList@ name of a
-- list pattern its checked type, from the scrutinee type to the list type.
-- The pattern is then the view pattern @(toList -> [p1, ..., pn])@, as in
-- GHC. The view function is the method occurrence, with the cast that the
-- type checker put on the method name.
overloadedListView :: Syn.Pattern -> Maybe Syn.Pattern
overloadedListView pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> overloadedListView inner
    Syn.PTc _ inner -> overloadedListView inner
    Syn.PList (Just match) items
      | toList <- Syn.listMatchToList match,
        Just checked <- nameAnnotation toList,
        TcFunTy _ listType <- tcAnnType checked ->
          let method = maybe id (Syn.ETc . Syn.ExprCast) (Syn.nameCast toList) (Syn.EVar toList)
              listPattern = Syn.PTc (Syn.PatternType (typePattern listType)) (Syn.PList Nothing items)
           in Just (Syn.PView method listPattern)
    _ -> Nothing

-- | A string literal pattern as the list pattern of its characters. The
-- element type comes from the checked list type of the pattern, so every
-- character pattern carries the type that the match compiler needs.
stringLiteralListPattern :: Maybe TcType -> Syn.Literal -> Maybe Syn.Pattern
stringLiteralListPattern patternTy literal =
  case (Syn.peelLiteralSourceSpan literal, patternTy) of
    (Syn.LitString value source, Just (TcTyCon tyCon [elementType]))
      | tyConName tyCon == "[]" ->
          Just (Syn.PList Nothing [characterPattern elementType source char | char <- stringLiteralCharacters value source])
    _ -> Nothing
  where
    characterPattern elementType source char =
      Syn.PTc (Syn.PatternType (typePattern elementType)) (Syn.PLit Syn.LiteralMatchFixed (Syn.LitChar char source))

-- | The characters of a string literal, from its text and its source.
--
-- A 'Text' cannot hold a surrogate, thus the parser puts U+FFFD in its place.
-- A surrogate in a literal is always a numeric escape. Thus the source gives
-- the character for each U+FFFD of the text.
stringLiteralCharacters :: Text -> Text -> [Char]
stringLiteralCharacters value source
  | T.any (== '\xFFFD') value = restore (T.unpack value) (filter replaced (sourceCharacters (T.unpack source)))
  | otherwise = T.unpack value
  where
    replaced character = character == '\xFFFD' || isSurrogate character
    restore ('\xFFFD' : rest) (original : originals) = original : restore rest originals
    restore (character : rest) originals = character : restore rest originals
    restore [] _ = []
    sourceCharacters text =
      case text of
        [] -> []
        '\\' : '&' : rest -> sourceCharacters rest
        '\\' : space : rest | isSpace space -> sourceCharacters (drop 1 (dropWhile isSpace rest))
        character : rest ->
          case readLitChar text of
            (decoded, rest') : _ -> decoded : sourceCharacters rest'
            [] -> character : sourceCharacters rest

requiredPatternType :: Syn.Pattern -> ValueM TcType
requiredPatternType pattern' =
  case checkedType of
    Just ty
      | not (patternIsDefault pattern') -> pure (constructorResultType (length (patternChildren pattern')) ty)
      | otherwise -> pure ty
    Nothing -> failValue ("missing checked pattern type: " <> take 80 (show pattern'))
  where
    checkedType
      | patternIsDefault pattern' = patternType pattern'
      | otherwise = (tcAnnType <$> patternAnnotation (patternBelowScrutineeCast pattern')) <|> patternType pattern'

patternType :: Syn.Pattern -> Maybe TcType
patternType pattern' =
  case pattern' of
    Syn.PVar name -> nameTcType name
    Syn.PTc info inner -> (tcAnnType <$> patternInfoType info) <|> patternType inner
    Syn.PSourceSpan _ inner -> patternType inner
    Syn.PLit match literal -> literalType literal <|> (tcAnnType <$> literalMatchAnnotation match)
    Syn.PNegLit match literal -> literalType literal <|> (tcAnnType <$> literalMatchAnnotation match)
    Syn.PNPlusK _ name _ -> nameTcType name
    Syn.PParen inner -> patternType inner
    Syn.PStrict inner -> patternType inner
    Syn.PIrrefutable inner -> patternType inner
    Syn.PAs name inner -> nameTcType name <|> patternType inner
    Syn.PTypeSig inner _ -> patternType inner
    _ -> Nothing

literalType :: Syn.Literal -> Maybe TcType
literalType literal =
  case literal of
    Syn.LitTc info _ -> Just info
    Syn.LitSourceSpan _ inner -> literalType inner
    _ -> Nothing

-- | The kind vocabulary of the compiler that checked this module.
valueKinds :: ValueM TcKinds
valueKinds = gets (ceKinds . vsConvertEnv)

nameTcType :: Syn.UnqualifiedName -> Maybe TcType
nameTcType name =
  tcBinderAnnType <$> Syn.unqualifiedNameTc name

-- | Desugar a right-hand side with the checked result type. The failure
-- expression runs when each guard of a guarded right-hand side fails.
-- Without a failure expression, a failed guard ends in an empty case on its
-- own test value.
desugarRhsWithFailure :: TcType -> Maybe Expr -> Syn.Rhs Syn.Expr -> ValueM Expr
desugarRhsWithFailure resultType failure rhs = do
  body <- desugarRhsBodyWithFailure resultType failure rhs
  let infos = case rhs of
        Syn.UnguardedRhs _ items _ _ -> items
        Syn.GuardedRhss _ items _ _ -> items
      proofs = [proof | TcCastAnnotation (Just proof) _ <- infos]
  foldM (\expression proof -> withCoercion proof (pure . ExCast expression)) body proofs

desugarRhsBodyWithFailure :: TcType -> Maybe Expr -> Syn.Rhs Syn.Expr -> ValueM Expr
desugarRhsBodyWithFailure resultType failure rhs =
  case rhs of
    Syn.UnguardedRhs _ _ expression Nothing -> desugarExpr expression
    Syn.UnguardedRhs _ _ expression (Just declarations) ->
      desugarLocalDecls declarations (requiredExprType expression) (desugarExpr expression)
    Syn.GuardedRhss _ _ alternatives maybeDecls ->
      let body = desugarGuardedRhss resultType failure alternatives
       in case maybeDecls of
            Nothing -> body
            Just declarations -> desugarLocalDecls declarations (pure resultType) body

rhsHasGuards :: Syn.Rhs Syn.Expr -> Bool
rhsHasGuards rhs =
  case rhs of
    Syn.GuardedRhss {} -> True
    Syn.UnguardedRhs {} -> False

-- | The expression that the remaining equations give when every guard of
-- the current equation fails. An equation without guards does not need it.
matchFailure :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> Syn.Rhs Syn.Expr -> [MatchWork] -> ValueM (Maybe Expr)
matchFailure resultType fallback binders argumentTypes rhs rest
  | rhsHasGuards rhs && not (null rest) = Just <$> desugarMatchArguments resultType fallback binders argumentTypes rest
  | rhsHasGuards rhs = pure fallback
  | otherwise = pure Nothing

-- | Desugar guarded alternatives in order. A later alternative is the
-- failure expression of the alternative before it. Each guard of an
-- alternative names that failure expression.
desugarGuardedRhss :: TcType -> Maybe Expr -> [Syn.GuardedRhs Syn.Expr] -> ValueM Expr
desugarGuardedRhss resultType failure alternatives = do
  resultType' <- convertCheckedType resultType
  result <- foldr (step resultType') (pure failure) alternatives
  maybe (failValue "guarded right-hand side has no alternative") pure result
  where
    -- Each guard that can fail names the failure, so bind it once.
    step resultType' alternative rest = do
      next <- rest
      let guards = Syn.guardedRhsGuards alternative
      Just
        <$> shareFailure
          resultType
          next
          ( \shared ->
              desugarGuardQualifiers
                resultType
                resultType'
                shared
                guards
                (desugarExpr (Syn.guardedRhsBody alternative))
          )

desugarGuardQualifiers :: TcType -> Type -> Maybe Expr -> [Syn.GuardQualifier] -> ValueM Expr -> ValueM Expr
desugarGuardQualifiers resultType resultType' next qualifiers success =
  case qualifiers of
    [] -> success
    Syn.GuardSourceSpan span' (Syn.GuardExpr condition) : rest -> guardExpression (Just span') condition rest
    Syn.GuardSourceSpan _ inner : rest -> desugarGuardQualifiers resultType resultType' next (inner : rest) success
    Syn.GuardExpr condition : rest -> guardExpression Nothing condition rest
    Syn.GuardPat pattern' scrutinee : rest -> do
      scrutinee' <- desugarExpr scrutinee
      scrutineeType <- requiredExprType scrutinee
      binder <- freshBinder "_guard_pat" scrutineeType
      failure <- guardFailure resultType' next binder
      body <-
        desugarPatternWithFailure
          resultType
          binder
          scrutineeType
          pattern'
          (desugarGuardQualifiers resultType resultType' next rest success)
          (Just failure)
      pure (ExLet (Bind binder scrutinee') body)
    Syn.GuardLet declarations : rest ->
      desugarLocalDecls declarations (pure resultType) (desugarGuardQualifiers resultType resultType' next rest success)
  where
    -- The span of a guard is on the guard, and the condition can have no
    -- span of its own. The boxes of the guard use the span of the guard.
    guardExpression span' condition rest = do
      condition' <- desugarExpr condition
      (onTrue, onFalse) <- binaryTicks GuardBinBox span' condition
      conditionType <- requiredExprType condition
      binder <- freshBinder "_guard" conditionType
      trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
      falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
      body <- desugarGuardQualifiers resultType resultType' next rest success
      failure <- guardFailure resultType' next binder
      pure
        ( caseFromList
            condition'
            (Just binder)
            resultType'
            [ Alt (AltData trueName) [] [] (onTrue body),
              Alt (AltData falseName) [] [] (onFalse failure)
            ]
        )

-- | The expression that runs when a guard fails. Without a later
-- alternative, an empty case on the guard value reports the failure.
guardFailure :: Type -> Maybe Expr -> Binder -> ValueM Expr
guardFailure resultType' next binder =
  case next of
    Just failure -> pure failure
    Nothing -> do
      pure (ExAbsurd (ExVar (binderName binder)) resultType')

desugarExpr :: Syn.Expr -> ValueM Expr
desugarExpr expression =
  case expression of
    -- A given equality made the expression fit where it stands, so the
    -- proof it carries is the cast that keeps the Core well typed.
    Syn.ETc (Syn.ExprCast (TcCastAnnotation (Just proof) _)) inner ->
      do
        inner' <- desugarExpr inner
        withCoercion proof (pure . ExCast inner')
    Syn.ETc (Syn.ExprInst occurrence) inner -> desugarInstantiatedExpr occurrence inner
    Syn.ETc (Syn.ExprAbs abstraction) inner -> desugarAbstractedExpr abstraction inner
    Syn.ETc (Syn.ExprWrap wrapped) inner -> desugarWrappedExpr wrapped inner
    Syn.ETc _ inner -> desugarExpr inner
    Syn.EIf resultType (Just method) condition thenExpression elseExpression
      | Just _ <- syntaxResolved method ->
          case resultType of
            Just _ -> desugarRebindableIf method condition thenExpression elseExpression
            Nothing -> failValue "rebindable if expression is missing its checked result type"
    -- A lambda keeps its span on its first binder. The info table of its
    -- closure then gives the span.
    Syn.ESourceSpan span' inner
      | isLambdaSyntax inner,
        Just known <- Syn.knownSourceSpan span' -> do
          location <- sourceLocationOf known
          expressionBox span' inner . maybe id noteLambda location =<< withExprSpan (Just known) (desugarExpr inner)
      | otherwise -> expressionBox span' inner =<< withExprSpan (Syn.knownSourceSpan span') (desugarExpr inner)
    Syn.EVar name
      | Just key <- cmdBranchKey name -> do
          branch <- Map.lookup key <$> gets vsCmdBranches
          maybe (failValue "the branch of a case command is not in scope") snd branch
    Syn.EVar name -> desugarVariable (nameAnnotation name) name
    Syn.EApp function argument -> desugarApplication function argument
    Syn.EInfix left operator right -> do
      operator' <- desugarInfixOperator operator
      (applyDesugared . applyDesugared operator' <$> desugarExpr left) <*> desugarExpr right
    Syn.EParen inner -> desugarExpr inner
    -- The compiler ignores expression pragmas such as SCC.
    Syn.EPragma _ inner -> desugarExpr inner
    Syn.ETypeSig inner _ -> desugarExpr inner
    Syn.ETypeApp function _ -> desugarExpr function
    -- An overloaded list applies fromListN to its length and to the
    -- ordinary list. The list syntax name has the annotation of the
    -- ordinary list.
    Syn.EList (Just _) syntax (Just method) elements
      | Just _ <- syntaxResolved method -> do
          method' <- desugarCastMethod method
          listAnnotation <- requiredSyntaxAnnotation syntax
          kinds <- valueKinds
          representation <- convertRuntimeRep (intRep kinds)
          constructor <- primitiveName "GHC.Types" "I#" SortDataConstructor
          intHashType <- TyCon <$> primitiveName "GHC.Prim" "Int#" SortTypeConstructor
          let size = ExApp (ExVar constructor) (ExLit (LitInt representation (toInteger (length elements))) intHashType)
          ExApp (ExApp method' size) <$> desugarList listAnnotation elements
    Syn.EArithSeq (Just _) (Just method) arithSeq
      | Just _ <- syntaxResolved method -> do
          method' <- desugarCastMethod method
          ExApp method' <$> desugarArithSeq arithSeq
    Syn.EList (Just (toTcAnnotation -> annotation)) _ _ elements -> desugarList annotation elements
    Syn.EListComp (Just (toTcAnnotation -> annotation)) element statements -> desugarListComp annotation element statements
    Syn.EListCompParallel (Just (toTcAnnotation -> annotation)) element branches -> desugarListCompParallel annotation element branches
    Syn.EArithSeq (Just _) _ arithSeq -> desugarArithSeq arithSeq
    Syn.ETuple (Just (toTcAnnotation -> annotation)) _ flavor elements -> desugarTuple annotation flavor elements
    Syn.EUnboxedSum (Just (toTcAnnotation -> annotation)) alternative arity payload -> desugarUnboxedSum annotation alternative arity payload
    Syn.EInt (Just (toTcAnnotation -> annotation)) (Syn.LiteralSyntaxOverloaded _ conversion) value Syn.TInteger _
      | Just resolution <- syntaxResolved conversion ->
          desugarOverloadedInteger annotation resolution value
    Syn.EFloat (Just (toTcAnnotation -> annotation)) (Syn.LiteralSyntaxOverloaded _ conversion) value Syn.TFractional _
      | Just resolution <- syntaxResolved conversion ->
          desugarOverloadedRational annotation resolution (floatValueToRational value)
    Syn.EString (Just (toTcAnnotation -> annotation)) (Just conversion) value source
      | Just resolution <- syntaxResolved conversion ->
          desugarOverloadedString annotation resolution (stringLiteralCharacters value source)
    Syn.ENegate (Just _) method operand
      | Just resolution <- syntaxResolved method,
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "negate" -> do
          methodAnnotation <- requiredSyntaxAnnotation method
          primPackage <- gets (cePrimPackage . vsConvertEnv)
          case negatableIntegerLiteral operand of
            -- A literal fold keeps the type of the literal. Thus, a negation
            -- with a cast does not fold.
            Just (literalAnnotation, literalResolution, value)
              | Nothing <- nameCastProof method,
                negateFoldsIntoLiteral primPackage methodAnnotation resolution literalResolution ->
                  desugarOverloadedInteger literalAnnotation literalResolution (negate value)
            _ -> do
              method' <- desugarCastMethod method
              ExApp method' <$> desugarExpr operand
    -- A static form applies the staticForm syntax term to its site and to
    -- the operand. The site gives the key of the static pointer.
    Syn.EStatic (Just _) method operand
      | Just resolution <- syntaxResolved method,
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "staticForm" -> do
          method' <- desugarCastMethod method
          site <- desugarStaticSite (resolutionSpan resolution)
          ExApp (ExApp method' site) <$> desugarExpr operand
    -- An overloaded label #x is the fromLabel occurrence at the label "x".
    -- The type checker puts the type argument of the label on the name.
    Syn.EOverloadedLabel (Just _) method _ _
      | Just resolution <- syntaxResolved method,
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "fromLabel" -> do
          methodAnnotation <- requiredSyntaxAnnotation method
          desugarResolvedOccurrence methodAnnotation resolution
    Syn.EGetField (Just _) method record field
      | Just resolution <- syntaxResolved method,
        isGetFieldResolution resolution ->
          ExApp <$> desugarFieldSelection resolution field <*> desugarExpr record
    Syn.EGetFieldProjection (Just (toTcAnnotation -> annotation)) method fields
      | Just resolution <- syntaxResolved method,
        isGetFieldResolution resolution ->
          desugarGetFieldProjection annotation resolution fields
    Syn.EInt (Just (toTcAnnotation -> annotation)) _ value numericType _
      | numericType /= Syn.TInteger -> do
          kinds <- valueKinds
          representation <- convertRuntimeRep (numericRepresentation kinds numericType)
          ExLit (LitInt representation value) <$> convertCheckedType (tcAnnType annotation)
    Syn.EFloat (Just (toTcAnnotation -> annotation)) _ value floatType _
      | Just (representation, bits) <- primitiveFloatLiteral floatType value -> do
          kinds <- valueKinds
          representation' <- convertRuntimeRep (representation kinds)
          ExLit (LitInt representation' bits) <$> convertCheckedType (tcAnnType annotation)
    Syn.EChar (Just _) value _ -> do
      charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
      kinds <- valueKinds
      constructor <- boxedCharConstructor
      representation <- convertRuntimeRep (wordRep kinds)
      pure (ExApp (ExVar constructor) (ExLit (LitChar representation value) charHashType))
    Syn.ECharHash (Just (toTcAnnotation -> annotation)) _ value _ -> do
      kinds <- valueKinds
      representation <- convertRuntimeRep (wordRep kinds)
      ExLit (LitChar representation value) <$> convertCheckedType (tcAnnType annotation)
    Syn.EString (Just (toTcAnnotation -> annotation)) _ value source -> desugarString annotation (stringLiteralCharacters value source)
    _
      | isTemplateHaskellQuote expression,
        Just quoteType <- exprType expression ->
          desugarTemplateHaskellQuote quoteType
    Syn.EQuasiQuote (Just quoteType) _ _ -> desugarQuasiQuote quoteType
    Syn.EStringHash (Just (toTcAnnotation -> annotation)) _ value _ -> do
      kinds <- valueKinds
      representation <- convertRuntimeRep (addrRep kinds)
      ExLit (LitAddr representation (BS.pack (map (fromIntegral . fromEnum) (T.unpack value)))) <$> convertCheckedType (tcAnnType annotation)
    Syn.ESectionL (Just (toTcAnnotation -> annotation)) operand operator -> desugarSectionL annotation operand operator
    Syn.ESectionR (Just (toTcAnnotation -> annotation)) operator operand -> desugarSectionR annotation operator operand
    Syn.EImplicitParam (Just (toTcAnnotation -> annotation)) name ->
      case tcAnnEvidenceTerms annotation of
        [evidence] -> desugarEvidence evidence
        _ -> failValue ("implicit parameter " <> T.unpack name <> " does not have exactly one evidence term")
    Syn.ELambdaPats functionType patterns body -> withExprMatchContext "lambda" (desugarLambda functionType patterns body)
    Syn.ELambdaCase (Just functionType) alternatives -> withExprMatchContext "\\case" (desugarMatches functionType (map caseAlternativeMatch alternatives))
    Syn.ELambdaCase Nothing _ -> failValue "\\case expression does not have a checked type"
    Syn.ELambdaCases (Just functionType) alternatives -> withExprMatchContext "\\cases" (desugarMatches functionType (map lambdaCaseAltMatch alternatives))
    Syn.ELambdaCases Nothing _ -> failValue "\\cases expression does not have a checked type"
    Syn.EIf (Just resultType) _ condition thenExpression elseExpression ->
      desugarIf resultType condition thenExpression elseExpression
    Syn.EIf Nothing _ condition thenExpression elseExpression -> do
      resultType <- requiredExprType thenExpression
      desugarIf resultType condition thenExpression elseExpression
    -- A multi-way if is a guarded right-hand side. A failed last guard
    -- ends in an empty case on its own test value.
    Syn.EMultiWayIf (Just resultType) alternatives ->
      desugarGuardedRhss resultType Nothing alternatives
    Syn.ECase (Just resultType) scrutinee alternatives -> withExprMatchContext "case" (desugarCase resultType scrutinee alternatives)
    Syn.ECase Nothing _ _ -> failValue "case expression does not have a checked result type"
    Syn.EDo (Just resultType) statements _ -> desugarDo resultType statements
    Syn.EProc (Just checked) (Just methods) pattern' command -> desugarProc checked methods pattern' command
    Syn.EProc {} -> failValue "proc expression does not have its checked types and methods"
    Syn.ELetDecls declarations body ->
      desugarLocalDecls declarations (requiredExprType body) (desugarExpr body)
    unsupported -> failValue ("unsupported System FC expression: " <> take 80 (show unsupported))

-- | Desugar an expression that the type checker checked against a
-- polytype. The expression becomes a function of the type variables and
-- of the dictionaries that it is abstracted over.
desugarAbstractedExpr :: TcAbstraction -> Syn.Expr -> ValueM Expr
desugarAbstractedExpr abstraction inner = do
  let evidencePredicates = [predicate | Ev.EvGiven predicate <- tcAbsEvidenceBinders abstraction]
  evidenceBinders <- mapM freshDictionaryBinder evidencePredicates
  if null (tcAbsTypeBinders abstraction) && null evidenceBinders
    then -- With no binder, the wrapper only gives the type of the expression.
      desugarInstantiatedExpr (TcOccurrence (tcAbsType abstraction) [] [] 0) inner
    else do
      -- The body can use a type binder where the conversion must find
      -- it in scope: the kind argument of @Any@ in @(f :: tag a -> tag
      -- Any)@ is the kind variable that the signature quantifies.
      body <-
        withTypeVariables (tcAbsTypeBinders abstraction) $
          withAlternativeScope (not (null (tcAbsTypeBinders abstraction))) (zipWith Dictionary evidencePredicates evidenceBinders) $
            desugarExpr inner
      typeBinders <- convertTypeBinders (tcAbsTypeBinders abstraction)
      pure (foldr ExTyLam (foldr ExLam body evidenceBinders) typeBinders)

-- | Desugar an expression that stands where a different type is expected.
-- The wrapper of the type checker changes it to the expected type.
--
-- An eta expansion is @\x1 ... xn -> e (x1 \@ts1 ds1) ... (xn \@tsn
-- dsn)@. Each binder has its polytype, and the body applies it to its type
-- arguments and its evidence.
--
-- An instantiation in the result of a function type is @\x -> e x \@ts
-- ds@.
--
-- These wrappers bind no type variable and no dictionary around the
-- expression. Thus the expression is desugared first, outside the wrapper.
desugarWrappedExpr :: TcWrapped -> Syn.Expr -> ValueM Expr
desugarWrappedExpr wrapped inner = do
  inner' <- desugarExpr inner
  applyWrapper (tcWrappedWrapper wrapped) (pure inner')

-- | Apply a wrapper of the type checker to an expression. The action
-- gives the expression. It runs in the scope of the type variables and
-- the dictionaries that the wrapper binds around it.
--
-- Adjacent type lambdas and evidence lambdas are one abstraction:
-- @/\as. \gs -> e@. They have one evidence scope, as the abstraction of
-- an expression that is checked against a polytype has. Then the evidence
-- in @e@ can use the givens @gs@.
applyWrapper :: TcWrapper -> ValueM Expr -> ValueM Expr
applyWrapper = go . steps
  where
    -- The parts of a composition, with the part that is applied last
    -- first.
    steps wrapper = case wrapper of
      WpHole -> []
      WpCompose outer inner -> steps outer <> steps inner
      _ -> [wrapper]
    go items hole =
      case items of
        [] -> hole
        WpTyLam {} : _ -> abstraction items hole
        WpEvLam {} : _ -> abstraction items hole
        WpTyApp ty : rest -> do
          expression <- go rest hole
          ExTyApp expression <$> convertCheckedType ty
        WpEvApp term : rest -> do
          expression <- go rest hole
          ExApp expression <$> desugarEvidence term
        -- A cast with no proof changes nothing.
        WpCast (TcCastAnnotation Nothing _) : rest -> go rest hole
        WpCast (TcCastAnnotation (Just proof) _) : rest -> do
          expression <- go rest hole
          withCoercion proof (pure . ExCast expression)
        WpFun binderType argument result : rest -> do
          binder <- freshBinder "eta" binderType
          ExLam binder <$> applyWrapper result (ExApp <$> go rest hole <*> applyWrapper argument (pure (ExVar (binderName binder))))
        -- 'steps' gives no hole and no composition.
        WpHole : rest -> go rest hole
        WpCompose outer inner : rest -> go (steps outer <> steps inner <> rest) hole
    abstraction items hole = do
      let (typeLambdas, afterTypes) = span isTypeLambda items
          (evidenceLambdas, rest) = span isEvidenceLambda afterTypes
          typeBinders = [binder | WpTyLam binder <- typeLambdas]
          evidencePredicates = [predicate | WpEvLam (Ev.EvGiven predicate) <- evidenceLambdas]
      evidenceBinders <- mapM freshDictionaryBinder evidencePredicates
      body <-
        withTypeVariables typeBinders $
          withAlternativeScope (not (null typeBinders)) (zipWith Dictionary evidencePredicates evidenceBinders) $
            go rest hole
      typeBinders' <- convertTypeBinders typeBinders
      pure (foldr ExTyLam (foldr ExLam body evidenceBinders) typeBinders')
    isTypeLambda item = case item of
      WpTyLam {} -> True
      _ -> False
    isEvidenceLambda item = case item of
      WpEvLam {} -> True
      _ -> False

-- | Desugar an expression that the type checker instantiated: a variable,
-- an application, or an expression with a signature.
desugarInstantiatedExpr :: TcOccurrence -> Syn.Expr -> ValueM Expr
desugarInstantiatedExpr occurrence inner =
  case inner of
    expression
      | Just name <- annotatedVariable expression ->
          desugarVariable (Just annotation) name
    -- An expression signature that is a polytype desugars to a type
    -- lambda. The expression itself stands where a monotype is
    -- expected, so the annotation instantiates that polytype again.
    Syn.ETypeSig {}
      | instantiates -> instantiateAnnotated annotation inner
    -- An application with a polymorphic type is instantiated where it
    -- is applied. The annotation gives the type arguments and the
    -- evidence.
    _
      | isApplicationExpression inner,
        instantiates ->
          instantiateAnnotated annotation inner
    _ -> desugarExpr inner
  where
    annotation = toTcAnnotation occurrence
    instantiates = not (null (tcOccTypeArgs occurrence)) || not (null (tcOccEvidence occurrence))

-- | Apply the type arguments and the evidence of an annotation to the
-- expression it instantiates.
instantiateAnnotated :: TcAnnotation -> Syn.Expr -> ValueM Expr
instantiateAnnotated annotation inner = do
  inner' <- desugarExpr inner
  types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
  evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
  pure (foldl ExApp (foldl ExTyApp inner' types) evidence)

-- | A negated integer literal is one literal when 'negate' and
-- 'fromInteger' are the class methods at Integer or Int. The instances of
-- these two types give @negate (fromInteger n) == fromInteger (negate n)@,
-- also for the minimum Int. Other instances can break this law, so they
-- keep the call.
negateFoldsIntoLiteral :: PackageId -> TcAnnotation -> Resolved -> Resolved -> Bool
negateFoldsIntoLiteral primPackage annotation negateResolution literalResolution =
  primNumMethod primPackage "negate" negateResolution
    && primNumMethod primPackage "fromInteger" literalResolution
    && case knownLiteralType primPackage annotation of
      Just KnownInteger -> True
      Just KnownInt -> True
      _ -> False

-- | Whether a resolution is the method of the Num class of the primitive
-- package.
primNumMethod :: PackageId -> Text -> Resolved -> Bool
primNumMethod primPackage method resolution =
  case resolutionTarget resolution of
    EntityGlobal global ->
      globalNamePackage global == primPackage
        && globalNameModule global == "GHC.Prim.Num"
        && globalNameText global == method
    _ -> False

-- | A type that has an integer literal with a known value representation.
data KnownLiteralType = KnownInteger | KnownInt | KnownWord

-- | The known type of a Num method occurrence. The type checker gives the
-- class type as the one type argument of the method.
knownLiteralType :: PackageId -> TcAnnotation -> Maybe KnownLiteralType
knownLiteralType primPackage annotation =
  case tcAnnTypeArgs annotation of
    [TcTyCon tyCon []]
      | null (tcAnnTypeBinders annotation),
        null (tcAnnEvidenceBinders annotation),
        tyConPackageId tyCon == primPackage ->
          case (tyConModuleName tyCon, tyConName tyCon) of
            ("GHC.Prim.Integer", "Integer") -> Just KnownInteger
            ("GHC.Types", "Int") -> Just KnownInt
            ("GHC.Types", "Word") -> Just KnownWord
            _ -> Nothing
    _ -> Nothing

-- | The value of @fromInteger n@ at Integer, Int, or Word, without the
-- call. The instances of these types give @fromInteger n == n@ for each
-- value in the range of the type. A value out of the range keeps the call,
-- because the instance wraps it. Each other type keeps the call.
knownIntegerLiteral :: TcAnnotation -> Resolved -> Integer -> ValueM (Maybe Expr)
knownIntegerLiteral annotation resolution value = do
  primPackage <- gets (cePrimPackage . vsConvertEnv)
  kinds <- valueKinds
  let boxed constructorName hashName representation = do
        constructor <- primitiveName "GHC.Types" constructorName SortDataConstructor
        hashType <- TyCon <$> primitiveName "GHC.Prim" hashName SortTypeConstructor
        representation' <- convertRuntimeRep representation
        pure (Just (ExApp (ExVar constructor) (ExLit (LitInt representation' value) hashType)))
  if not (primNumMethod primPackage "fromInteger" resolution)
    then pure Nothing
    else case knownLiteralType primPackage annotation of
      Just KnownInteger -> Just <$> desugarIntegerLiteral value
      Just KnownInt
        | value >= -(2 ^ (63 :: Int)) && value < 2 ^ (63 :: Int) ->
            boxed "I#" "Int#" (intRep kinds)
      Just KnownWord
        | value >= 0 && value < 2 ^ (64 :: Int) ->
            boxed "W#" "Word#" (wordRep kinds)
      _ -> pure Nothing

-- | The checked overloaded integer literal that a negation applies to.
negatableIntegerLiteral :: Syn.Expr -> Maybe (TcAnnotation, Resolved, Integer)
negatableIntegerLiteral expression =
  case expression of
    Syn.EParen inner -> negatableIntegerLiteral inner
    Syn.EInt (Just (toTcAnnotation -> tcAnnotation)) (Syn.LiteralSyntaxOverloaded _ conversion) value Syn.TInteger _
      | Just resolution <- syntaxResolved conversion,
        null (tcAnnTypeBinders tcAnnotation),
        null (tcAnnEvidenceBinders tcAnnotation),
        resolutionNamespace resolution == ResolutionNamespaceTerm,
        resolutionIdentifier resolution == IdentifierNamed "fromInteger" ->
          Just (tcAnnotation, resolution, value)
    -- Source spans above the checked literal do not change it.
    Syn.ESourceSpan _ inner -> negatableIntegerLiteral inner
    _ -> Nothing

-- | The resolution of a syntax name, when the resolver found it.
syntaxResolved :: Syn.Name -> Maybe Resolved
syntaxResolved name = Syn.nameResolution name >>= resolvedOf

-- | The checked annotation of a syntax name. The type checker gives one
-- to each syntax name of a method that it checks.
requiredSyntaxAnnotation :: Syn.Name -> ValueM TcAnnotation
requiredSyntaxAnnotation name =
  maybe
    (failValue ("syntax name " <> T.unpack (Syn.nameText name) <> " has no checked type"))
    pure
    (nameAnnotation name)

-- | RebindableSyntax applies the checked ifThenElse method to the
-- condition and the two branches.
desugarRebindableIf :: Syn.Name -> Syn.Expr -> Syn.Expr -> Syn.Expr -> ValueM Expr
desugarRebindableIf methodName condition thenExpression elseExpression = do
  method <- desugarCastMethod methodName
  arguments <- mapM desugarExpr [condition, thenExpression, elseExpression]
  pure (foldl ExApp method arguments)

desugarIf :: TcType -> Syn.Expr -> Syn.Expr -> Syn.Expr -> ValueM Expr
desugarIf resultType condition thenExpression elseExpression = do
  condition' <- desugarExpr condition
  (onTrue, onFalse) <- binaryTicks CondBinBox Nothing condition
  conditionType <- requiredExprType condition
  binder <- freshBinder "_if" conditionType
  resultType' <- convertCheckedType resultType
  trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
  falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
  thenExpression' <- desugarExpr thenExpression
  elseExpression' <- desugarExpr elseExpression
  pure
    ( caseFromList
        condition'
        (Just binder)
        resultType'
        [ Alt (AltData trueName) [] [] (onTrue thenExpression'),
          Alt (AltData falseName) [] [] (onFalse elseExpression')
        ]
    )

annotatedVariable :: Syn.Expr -> Maybe Syn.Name
annotatedVariable expression =
  case expression of
    Syn.ESourceSpan _ inner -> annotatedVariable inner
    Syn.ETc _ inner -> annotatedVariable inner
    Syn.EParen inner -> annotatedVariable inner
    Syn.EPragma _ inner -> annotatedVariable inner
    Syn.EVar name -> Just name
    _ -> Nothing

-- | Preserve each checked binder kind at a type application.
convertOccurrenceTypeArguments :: Syn.Name -> [TcType] -> ValueM [Type]
convertOccurrenceTypeArguments _ [] = pure []
convertOccurrenceTypeArguments name arguments = do
  declaredType <- lookupBindingType =<< requiredNameTermKey name
  convertCheckedTypeArguments declaredType arguments

convertCheckedTypeArguments :: TcType -> [TcType] -> ValueM [Type]
convertCheckedTypeArguments declaredType arguments = convertArguments Map.empty declaredType arguments
  where
    -- The substitution applies only to the kinds of the variables. A
    -- substitution of the body at each argument walks each earlier
    -- argument again, and an argument can be a large type.
    convertArguments _ _ [] = pure []
    convertArguments substitution (TcForAllTy variable body) (argument : rest) = do
      converted <- convertNestedCached True (Just (applySubst substitution (tvKind variable))) argument
      (converted :) <$> convertArguments (Map.insert (tvUnique variable) argument substitution) body rest
    convertArguments _ _ remaining = mapM (convertNestedCached True Nothing) remaining

-- | A section operator can carry the cast that a given equality proves.
-- The type checker puts the cast on the operator name, because the
-- section has no expression node for the operator.
desugarInfixOperator :: Syn.Name -> ValueM Expr
desugarInfixOperator operator =
  case nameCastProof operator of
    Just proof -> do
      operator' <- desugarUncastInfixOperator operator
      withCoercion proof (pure . ExCast operator')
    Nothing -> desugarUncastInfixOperator operator

-- | An infix operator is a variable or a constructor. Thus it has the same
-- desugaring as a prefix occurrence. A data-family constructor then gets
-- the cast from its representation type to the family type.
desugarUncastInfixOperator :: Syn.Name -> ValueM Expr
desugarUncastInfixOperator operator = desugarVariable (nameAnnotation operator) operator

-- | The type checker records no argument type for a PostfixOperators
-- section. That section is the application of the operator to the operand.
desugarSectionL :: TcAnnotation -> Syn.Expr -> Syn.Name -> ValueM Expr
desugarSectionL annotation operand operator
  | null (tcAnnTermArgTypes annotation) =
      ExApp <$> desugarInfixOperator operator <*> desugarExpr operand
  | otherwise = do
      binder <- freshBinder "_section" =<< sectionArgumentType annotation
      operator' <- desugarInfixOperator operator
      operand' <- desugarExpr operand
      shareSectionOperand operand operand' (\shared -> ExLam binder (ExApp (ExApp operator' shared) (ExVar (binderName binder))))

-- | Whether a resolution names the getField syntax term of record dot
-- syntax.
isGetFieldResolution :: Resolved -> Bool
isGetFieldResolution resolution =
  resolutionNamespace resolution == ResolutionNamespaceTerm
    && resolutionIdentifier resolution == IdentifierNamed "getField"

-- | The getField occurrence that selects one field of record dot syntax.
-- The type checker puts the occurrence annotation and the cast on the field
-- name.
desugarFieldSelection :: Resolved -> Syn.Name -> ValueM Expr
desugarFieldSelection resolution field =
  case nameAnnotation field of
    Just annotation -> castByName field =<< desugarResolvedOccurrence annotation resolution
    Nothing -> failValue ("record dot field " <> T.unpack (Syn.nameText field) <> " has no checked getField occurrence")

-- | A record dot projection such as @(.x.y)@ is the function
-- @\\r -> getField \@"y" (getField \@"x" r)@.
desugarGetFieldProjection :: TcAnnotation -> Resolved -> [Syn.Name] -> ValueM Expr
desugarGetFieldProjection annotation resolution fields = do
  binder <- freshBinder "_record" =<< sectionArgumentType annotation
  selections <- mapM (desugarFieldSelection resolution) fields
  pure (ExLam binder (foldl (flip ExApp) (ExVar (binderName binder)) selections))

desugarSectionR :: TcAnnotation -> Syn.Name -> Syn.Expr -> ValueM Expr
desugarSectionR annotation operator operand = do
  binder <- freshBinder "_section" =<< sectionArgumentType annotation
  operator' <- desugarInfixOperator operator
  operand' <- desugarExpr operand
  shareSectionOperand operand operand' (ExLam binder . ExApp (ExApp operator' (ExVar (binderName binder))))

-- | Bind the operand of a section outside the lambda of the section, as
-- GHC does. Each application of the section then uses one value of the
-- operand, and does not evaluate the operand again.
shareSectionOperand :: Syn.Expr -> Expr -> (Expr -> Expr) -> ValueM Expr
shareSectionOperand operand operand' section
  | isAtom operand' = pure (section operand')
  | otherwise = do
      operandType <- requiredExprType operand
      fixed <- hasFixedRuntimeRep operandType
      if not fixed
        then pure (section operand')
        else do
          binder <- freshBinder "_operand" operandType
          pure (ExLet (Bind binder operand') (section (ExVar (binderName binder))))

sectionArgumentType :: TcAnnotation -> ValueM TcType
sectionArgumentType annotation =
  case tcAnnTermArgTypes annotation of
    [argumentType] -> pure argumentType
    argumentTypes -> failValue ("operator section has " <> show (length argumentTypes) <> " checked argument types")

desugarApplication :: Syn.Expr -> Syn.Expr -> ValueM Expr
desugarApplication function argument = do
  argument' <- desugarExpr argument
  applyDesugared <$> desugarExpr function <*> pure argument'

-- | Apply a desugared function to a desugared argument. As GHC does (see
-- its Note [Desugaring seq]), two applications get a direct form:
--
-- * @f $ x@ becomes @f x@. The library @($)@ is @($) f = f@.
--
-- * A saturated @seq a b@ becomes @case a of _ -> b@.
--
-- Thus @seq a $ b@ also becomes @case a of _ -> b@. Without these forms,
-- @b@ is the lazy argument of an unknown call. At -O0, no System FC pass
-- removes the call. Then @b@ is a thunk, and its evaluation is not a tail
-- call: each evaluation keeps an update frame on the stack. A loop in
-- continuation-passing style, such as the token parser of @parsec@
-- (@seq newpos $ seq newstate $ cok ...@), then uses stack in proportion to
-- its input.
--
-- With @--coverage@, a tick box can be around the operator. The direct
-- form then keeps the ticks of the operator around the result.
applyDesugared :: Expr -> Expr -> Expr
applyDesugared function argument =
  case function of
    ExApp (peelTicks -> (ticks, operator)) left
      | isLibraryDollar operator -> foldr withTick (applyDesugared left argument) ticks
    ExApp (peelTicks -> (ticks, ExLam first (ExLam second (peelTicks -> (innerTicks, ExCase (ExVar scrutinee) evaluated (Alt AltDefault [] [] (ExVar result) :| [])))))) value
      | scrutinee == binderName first,
        result == binderName second,
        nameText (binderName first) == "seq_first",
        nameText (binderName second) == "seq_second" ->
          foldr withTick (ExCase value evaluated (Alt AltDefault [] [] argument :| [])) (ticks <> innerTicks)
    _ -> ExApp function argument

-- | The tick calls around an expression, outermost first, and the
-- expression inside them.
peelTicks :: Expr -> ([Expr], Expr)
peelTicks expression =
  case expression of
    ExCase tick Nothing (Alt AltDefault [] [] inner :| [])
      | ExForeignCall call _ _ <- tick,
        nameText (foreignCallName call) == tickPrimitive ->
          let (ticks, rest) = peelTicks inner in (tick : ticks, rest)
    _ -> ([], expression)

-- | Whether the expression is a use of the library @($)@. Its type
-- arguments do not change it.
isLibraryDollar :: Expr -> Bool
isLibraryDollar expr =
  case expr of
    ExTyApp inner _ -> isLibraryDollar inner
    ExVar name
      | nameText name == "$",
        OriginTop _ moduleName' <- nameOrigin name ->
          moduleName' `elem` ["GHC.Base", "GHC.Internal.Base"]
    _ -> False

desugarVariable :: Maybe TcAnnotation -> Syn.Name -> ValueM Expr
desugarVariable maybeAnnotation name = do
  maybeFamily <- familyConstructorData name
  maybeNewtype <- newtypeConstructorData name
  maybeInfo <- constructorForName name
  needsWrapper <- maybe (pure False) constructorNeedsWrapper maybeInfo
  case (maybeFamily, maybeNewtype, needsWrapper, maybeInfo) of
    (Just info, _, _, _) -> do
      annotation <- constructorAnnotation
      desugarFamilyConstructor name annotation info
    (_, Just dataType, _, _) -> do
      annotation <- constructorAnnotation
      desugarNewtypeConstructor annotation dataType
    (_, _, True, Just info) -> do
      annotation <- constructorAnnotation
      desugarUnpackConstructor name annotation info Nothing
    _ -> do
      sourceVariable <- resolvedTermName name
      variable <- patSynBuilderName sourceVariable
      voidArgument <- patSynBuilderVoidArgument sourceVariable
      reference <- case maybeAnnotation of
        Nothing -> desugarTermReference variable [] [] []
        Just annotation -> do
          let inferredTypes = tcAnnTypeArgs annotation
          types <- convertOccurrenceTypeArguments name inferredTypes
          evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
          desugarTermReference variable types evidence (seqTermArgumentTypes annotation)
      pure (maybe reference (ExApp reference) voidArgument)
  where
    constructorAnnotation =
      case maybeAnnotation of
        Just value -> pure value
        Nothing -> do
          constructorType <- lookupBindingType =<< requiredNameTermKey name
          pure (typeAnnotation constructorType)

seqTermArgumentTypes :: TcAnnotation -> [TcType]
seqTermArgumentTypes annotation
  | null (tcAnnTermArgTypes annotation) =
      let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
          (_, bodyType) = peelConstraints afterForAlls
       in fst (peelFunctions 2 bodyType)
  | otherwise = tcAnnTermArgTypes annotation

-- | An expression use of a bidirectional pattern synonym refers to its
-- builder.
patSynBuilderName :: Name -> ValueM Name
patSynBuilderName variable =
  case nameOrigin variable of
    OriginTop package moduleName' -> do
      facts <- gets vsFacts
      pure $
        case patSynOf (GlobalTerm package moduleName' (nameText variable)) facts of
          Just info -> variable {nameText = patSynHelperName "$b" info, nameSort = SortValue}
          Nothing -> variable
    _ -> pure variable

-- | The unit that the builder of a pattern synonym with no arguments and
-- an unlifted type takes (see 'Aihc.Tc.Generate.Decl.tcPatSynDecl'). The
-- builder's own type gives the unit type, so the call follows the
-- declaration.
patSynBuilderVoidArgument :: Name -> ValueM (Maybe Expr)
patSynBuilderVoidArgument variable =
  case nameOrigin variable of
    OriginTop package moduleName' -> do
      facts <- gets vsFacts
      case patSynOf (GlobalTerm package moduleName' (nameText variable)) facts of
        Just info
          | psiArity info == 0 -> do
              builderType <- lookupBindingType (patSynHelperKey (psiOrigin info) "$b" info)
              let (_, qualified) = peelForAlls builderType
                  (_, body) = peelConstraints qualified
                  ForAll _ _ synonymBody = psiScheme info
              case body of
                TcFunTy (TcTyCon unitTyCon []) _
                  | not (isFunctionType synonymBody) ->
                      pure (Just (ExVar (Name (tupleConstructorText Syn.Boxed 0) SortDataConstructor (OriginTop (tyConPackageId unitTyCon) (tyConModuleName unitTyCon)))))
                _ -> pure Nothing
        _ -> pure Nothing
    _ -> pure Nothing
  where
    isFunctionType ty =
      case ty of
        TcFunTy {} -> True
        TcForAllTy _ inner -> isFunctionType inner
        TcQualTy _ inner -> isFunctionType inner
        _ -> False

desugarTermReference :: Name -> [Type] -> [Expr] -> [TcType] -> ValueM Expr
desugarTermReference variable types evidence termArgumentTypes = do
  magic <- isPrimitiveTerm variable "tagToEnum#"
  dataTag <- or <$> mapM (isPrimitiveTerm variable) ["dataToTagSmall#", "dataToTagLarge#", "aihcDataField#"]
  if magic
    then desugarTagToEnum types
    else
      if dataTag
        then desugarDataToTag variable types evidence termArgumentTypes
        else desugarOrdinaryTermReference variable types evidence termArgumentTypes

-- | Whether the occurrence is of the named term of the wired-in @GHC.Prim@.
isPrimitiveTerm :: Name -> Text -> ValueM Bool
isPrimitiveTerm variable text
  | nameText variable == text,
    OriginTop package moduleName' <- nameOrigin variable = do
      primitivePackage <- gets (cePrimPackage . vsConvertEnv)
      pure ((package, moduleName') == (primitivePackage, "GHC.Prim"))
  | otherwise = pure False

-- | @tagToEnum#@ builds the constructor of an enumeration type from its
-- tag. The tag is only known at run time, so the use becomes a case over
-- the tag with one alternative per constructor. The last constructor is
-- the default alternative: GHC leaves an out-of-range tag undefined, and
-- this keeps the case exhaustive without a failure branch.
--
-- An instance of a data family can be an enumeration type, as in GHC. Then
-- the case builds the constructors of the representation type, and a cast
-- with the family axiom gives the family type.
desugarTagToEnum :: [Type] -> ValueM Expr
desugarTagToEnum types =
  case types of
    [resultType] -> do
      Enumeration constructors arguments caseType coercion <- enumerationOf resultType
      package <- gets (cePrimPackage . vsConvertEnv)
      kinds <- valueKinds
      representation <- convertRuntimeRep (intRep kinds)
      tag <- freshBinder "_tagToEnum_tag" (TcTyCon (mkTyConWithOrigin package "GHC.Prim" "Int#" 0) [])
      scrutinee <- freshBinderFromType "_tagToEnum_scrut" (binderType tag)
      let build constructor =
            foldl
              ExTyApp
              (ExVar (Name (dciName constructor) SortDataConstructor (uncurry OriginTop (dciOrigin constructor))))
              arguments
          alternatives =
            [ Alt (AltLit (LitInt representation (toInteger index))) [] [] (build constructor)
            | (index, constructor) <- zip [0 :: Int ..] (init constructors)
            ]
              <> [Alt AltDefault [] [] (build (last constructors))]
          body = caseFromList (ExVar (binderName tag)) (Just scrutinee) caseType alternatives
      pure (ExLam tag (maybe body (ExCast body) coercion))
    _ -> failValue ("GHC.Prim.tagToEnum# has " <> show (length types) <> " type arguments")

-- | Return the zero-based constructor index after the argument is
-- evaluated. The primitive call reads the index of an evaluated value, so
-- the use evaluates the argument in a case first. @aihcDataField#@ also
-- reads an evaluated value, and it has one more argument.
desugarDataToTag :: Name -> [Type] -> [Expr] -> [TcType] -> ValueM Expr
desugarDataToTag variable types evidence termArgumentTypes = do
  reference <- desugarOrdinaryTermReference variable types evidence termArgumentTypes
  case lambdaBinders reference of
    (evaluated : others, body@(ExForeignCall call _ _)) -> do
      env <- gets vsTypeEnv
      instantiated <- instantiateForeignType variable (foreignCallType call) types
      let resultType = callResult env instantiated
      argument <- freshBinderFromType "_dataToTag_argument" (binderType evaluated)
      pure (foldr ExLam (caseFromList (ExVar (binderName argument)) (Just evaluated) resultType [Alt AltDefault [] [] body]) (argument : others))
    _ -> failValue ("GHC.Prim." <> T.unpack (nameText variable) <> " needs a term argument")
  where
    callResult env ty = maybe ty (\(_, _, _, result) -> callResult env result) (TypeOf.viewFun env ty)
    lambdaBinders expr =
      case expr of
        ExLam binder body -> let (binders, inner) = lambdaBinders body in (binder : binders, inner)
        _ -> ([], expr)

-- | The enumeration type that @tagToEnum#@ builds: its constructors, the
-- type arguments of each constructor, the type of the case that builds a
-- constructor, and the cast from that type to the result type.
data Enumeration = Enumeration ![DataConInfo] ![Type] !Type !(Maybe Coercion)

-- | The enumeration type of the result type of @tagToEnum#@. The result
-- type is a data type, or an instance of a data family.
enumerationOf :: Type -> ValueM Enumeration
enumerationOf resultType =
  case typeApplicationHead resultType of
    TyCon name
      | OriginTop package moduleName' <- nameOrigin name -> do
          facts <- gets vsFacts
          case tagDataTypeOf (package, moduleName', nameText name) facts of
            Just dataType
              | enumeration (dtiConstructors dataType) ->
                  pure (Enumeration (dtiConstructors dataType) (typeApplicationArguments resultType) resultType Nothing)
            Just _ -> unsupported
            Nothing -> do
              matches <- catMaybes <$> mapM familyInstance (familyInstancesOf (package, moduleName', nameText name) facts)
              case matches of
                [found] -> pure found
                _ -> unsupported
    _ -> unsupported
  where
    unsupported = failValue "GHC.Prim.tagToEnum# needs an enumeration result type"
    enumeration constructors = not (null constructors) && all (null . dciFields) constructors
    -- The instance of the family whose head matches the result type.
    familyInstance info
      | dfiiIsNewtype info || not (enumeration (dfiiConstructors info)) = pure Nothing
      | otherwise = do
          -- The variables of the instance are not in scope here. Each
          -- type is converted under a forall of the variables, and the
          -- binders of the result are the parameters. A kind variable of
          -- the instance, as @k@ of @P (a :: k) k@, thus has its binder.
          (binders, template) <- underInstanceForAll (dfiiFamilyType info)
          (_, representation) <- underInstanceForAll (TcTyCon (dfiiRepresentationTyCon info) (map TcTyVar (dfiiTyVars info)))
          let names = Set.fromList (map binderName binders)
          pure $ do
            substitution <- matchParameters names template resultType
            let caseType = TypeOf.substTypes substitution representation
                arguments = typeApplicationArguments caseType
            Just (Enumeration (dfiiConstructors info) arguments caseType (Just (CoSym (CoAxiom (familyAxiomName info) arguments))))
      where
        underInstanceForAll ty = peelBinders <$> convertCheckedType (foldr TcForAllTy ty (instanceBinders (dfiiTyVars info)))
        peelBinders ty =
          case ty of
            TyForAll binder body -> let (binders, inner) = peelBinders body in (binder : binders, inner)
            _ -> ([], ty)

-- | The variables of a data family instance and the variables of their
-- kinds, with each kind variable before the variables whose kinds use it.
-- The instance @Shape (a :: k)@ has the variable @a@ and the kind variable
-- @k@.
instanceBinders :: [TyVarId] -> [TyVarId]
instanceBinders = foldl add []
  where
    add bound variable
      | known bound variable = bound
      | otherwise = foldl add bound (kindVariables (tvKind variable)) <> [variable]
    known bound variable = tvUnique variable `elem` map tvUnique bound
    kindVariables ty =
      case ty of
        TcTyVar variable -> [variable]
        TcTyConApp _ kindArguments arguments -> concatMap kindVariables (kindArguments <> arguments)
        TcFunTy argument result -> kindVariables argument <> kindVariables result
        TcAppTy function argument -> kindVariables function <> kindVariables argument
        _ -> []

-- | Match a type with parameters against a type. Each parameter gets one
-- type.
matchParameters :: Set Name -> Type -> Type -> Maybe (Map Name Type)
matchParameters parameters = go Map.empty
  where
    go substitution template target =
      case (template, target) of
        (TyVar name, _)
          | Set.member name parameters ->
              case Map.lookup name substitution of
                Just bound
                  | bound == target -> Just substitution
                  | otherwise -> Nothing
                Nothing -> Just (Map.insert name target substitution)
        (TyApp function argument, TyApp function' argument') -> go substitution function function' >>= \next -> go next argument argument'
        _
          | template == target -> Just substitution
          | otherwise -> Nothing

-- | The head of a type application.
typeApplicationHead :: Type -> Type
typeApplicationHead ty =
  case ty of
    TyApp function _ -> typeApplicationHead function
    _ -> ty

-- | The arguments of a type application, in source order.
typeApplicationArguments :: Type -> [Type]
typeApplicationArguments = go []
  where
    go accumulated ty =
      case ty of
        TyApp function argument -> go (argument : accumulated) function
        _ -> accumulated

desugarOrdinaryTermReference :: Name -> [Type] -> [Expr] -> [TcType] -> ValueM Expr
desugarOrdinaryTermReference variable types evidence termArgumentTypes = do
  primitivePackage <- gets (cePrimPackage . vsConvertEnv)
  -- Only the entity GHC.Prim.seq is the built-in seq.
  -- A user function with the name seq is an ordinary function.
  case nameOrigin variable of
    OriginTop package moduleName'
      | nameText variable == "seq",
        (package, moduleName') == (primitivePackage, "GHC.Prim") -> do
          unless (null evidence) (failValue "GHC.Prim.seq has unexpected evidence arguments")
          desugarPrimitiveSeq termArgumentTypes
      | nameText variable == "coerce",
        (package, moduleName') == (primitivePackage, "GHC.Prim") ->
          desugarPrimitiveCoerce variable (GlobalTerm package moduleName' (nameText variable)) types
      | otherwise -> do
          ignoredAssert <- gets vsIgnoredAssert
          facts <- gets vsFacts
          case foreignImportOf (GlobalTerm package moduleName' (nameText variable)) facts of
            _
              | Just global <- ignoredAssert,
                (globalNamePackage global, globalNameModule global, globalNameText global) == (package, moduleName', nameText variable) ->
                  desugarIgnoredAssert (GlobalTerm package moduleName' (nameText variable)) types evidence
            Just info -> desugarForeignReference variable (GlobalTerm package moduleName' (nameText variable)) info types evidence
            Nothing -> pure ordinaryReference
    _ -> pure ordinaryReference
  where
    ordinaryReference = foldl ExApp (foldl ExTyApp (ExVar variable) types) evidence

-- | A use of @assert@ in a module that ignores assertions, as GHC does with
-- @-fignore-asserts@. The use becomes @\\_ x -> x@ at the types of the use.
-- Thus, the program does not examine the condition, and it does not build
-- the call stack of the use. A partial use, such as @assert c $ x@, also
-- gives @x@.
desugarIgnoredAssert :: Entity -> [Type] -> [Expr] -> ValueM Expr
desugarIgnoredAssert key types evidence = do
  assertType <- lookupBindingType key >>= convertCheckedType
  env <- gets vsTypeEnv
  let instantiate ty [] = Just ty
      instantiate ty (argument : rest) = do
        (binder, body) <- TypeOf.viewForAll env ty
        instantiate (TypeOf.substType (binderName binder) argument body) rest
      arguments ty count
        | count <= (0 :: Int) = Just []
        | otherwise = do
            (_, _, argument, result) <- TypeOf.viewFun env ty
            (argument :) <$> arguments result (count - 1)
  case instantiate assertType types >>= \ty -> arguments ty (length evidence + 2) of
    Just argumentTypes
      | [conditionType, valueType] <- drop (length evidence) argumentTypes -> do
          condition <- freshBinderFromType "_assert_condition" conditionType
          value <- freshBinderFromType "assert_value" valueType
          pure (ExLam condition (ExLam value (ExVar (binderName value))))
    _ -> failValue "assert needs its evidence, a condition, and a value"

-- | Desugar a use of @GHC.Prim.coerce@. Its argument can have any runtime
-- representation, and no function can bind such an argument. Thus, as GHC
-- does with a compulsory unfolding, each use becomes a saturated
-- @unsafeCoerce#@ under one lambda, at the representation of the use. The
-- run time does not need the 'Coercible' evidence, so the use drops it.
desugarPrimitiveCoerce :: Name -> Entity -> [Type] -> ValueM Expr
desugarPrimitiveCoerce variable key types = do
  coerceType <- lookupBindingType key >>= convertCheckedType
  case (coerceType, types) of
    (TyForAll repBinder (TyForAll sourceBinder (TyForAll targetBinder _)), [rep, source, target]) -> do
      sourceRepUnique <- freshUnique
      let repName = binderName repBinder
          sourceRepName = Name "q" SortTypeVariable (OriginLocal sourceRepUnique)
          renameRep ty =
            case ty of
              TyVar name | name == repName -> TyVar sourceRepName
              TyApp function argument -> TyApp (renameRep function) (renameRep argument)
              _ -> ty
          sourceName = binderName sourceBinder
          targetName = binderName targetBinder
          -- The type of @unsafeCoerce#@: two representations, then a value
          -- at each of them.
          unsafeCoerceType =
            TyForAll (Binder sourceRepName (binderType repBinder)) $
              TyForAll repBinder $
                TyForAll (Binder sourceName (renameRep (binderType sourceBinder))) $
                  TyForAll targetBinder $
                    TyFun (TyVar sourceRepName) (TyVar repName) (TyVar sourceName) (TyVar targetName)
          call =
            ForeignCall
              { foreignCallName = variable {nameText = "unsafeCoerce#"},
                foreignCallConvention = Prim,
                foreignCallDependencies = [],
                foreignCallType = unsafeCoerceType
              }
      value <- freshBinderFromType "coerce_value" source
      pure (ExLam value (ExForeignCall call [rep, rep, source, target] [ExVar (binderName value)]))
    _ -> failValue "GHC.Prim.coerce needs a representation, a source type, and a target type"

desugarPrimitiveSeq :: [TcType] -> ValueM Expr
desugarPrimitiveSeq termArgumentTypes =
  case termArgumentTypes of
    [firstType, secondType] -> do
      first <- freshBinder "seq_first" firstType
      second <- freshBinder "seq_second" secondType
      evaluated <- freshBinder "seq_evaluated" firstType
      resultType <- convertCheckedType secondType
      pure
        ( ExLam
            first
            ( ExLam
                second
                ( caseFromList
                    (ExVar (binderName first))
                    (Just evaluated)
                    resultType
                    [Alt AltDefault [] [] (ExVar (binderName second))]
                )
            )
        )
    argumentTypes -> failValue ("GHC.Prim.seq has " <> show (length argumentTypes) <> " checked term argument types")

-- | The data constructor a name denotes, when the name has an origin.
constructorForName :: Syn.Name -> ValueM (Maybe DataConInfo)
constructorForName name =
  case nameTermKey name of
    Just (GlobalTerm package moduleName' text) -> constructorInfo package moduleName' text
    _ -> pure Nothing

constructorInfoByName :: Name -> ValueM (Maybe DataConInfo)
constructorInfoByName name =
  case nameOrigin name of
    OriginTop package moduleName' -> constructorInfo package moduleName' (nameText name)
    _ -> pure Nothing

-- | The data constructor with one origin and name.
constructorInfo :: PackageId -> Text -> Text -> ValueM (Maybe DataConInfo)
constructorInfo package moduleName' name = do
  facts <- gets vsFacts
  pure (listToMaybe (constructorsAt (package, moduleName') name facts))

-- | Whether the field is one stored argument of the field type.
repIsStored :: FieldRep -> Bool
repIsStored rep =
  case rep of
    RepStored {} -> True
    _ -> False

-- | A wrapper is required when a field is unpacked, cast, or a strict lifted value.
constructorNeedsWrapper :: DataConInfo -> ValueM Bool
constructorNeedsWrapper info = do
  flags <- mapM (repNeedsWrapper . dcfiRep) (dciFields info)
  pure (or flags)

repNeedsWrapper :: FieldRep -> ValueM Bool
repNeedsWrapper rep =
  case rep of
    RepUnpack {} -> pure True
    RepCast {} -> pure True
    RepStored ty strict
      | not strict -> pure False
      | otherwise -> do
          kinds <- valueKinds
          kindEnv <- gets (ceKindLookup . vsConvertEnv)
          pure (not (Tc.isUnliftedTypeWith kinds kindEnv ty))

-- | Build a use of a data constructor that needs a wrapper. A data-family
-- constructor builds the wrapper body at the use, because its result is
-- cast with the family axiom of the use. Any other constructor calls the
-- one wrapper @$W@ that the declaring module makes.
-- 'resultCast' wraps a data-family result.
desugarUnpackConstructor :: Syn.Name -> TcAnnotation -> DataConInfo -> Maybe Coercion -> ValueM Expr
desugarUnpackConstructor name annotation info resultCast = do
  constructor <- resolvedTermName name
  types <- convertOccurrenceTypeArguments name (tcAnnTypeArgs annotation)
  evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
  case resultCast of
    Nothing ->
      pure (foldl ExApp (foldl ExTyApp (ExVar (constructorWrapperName constructor)) types) evidence)
    Just _ -> do
      let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
          (_, bodyType) = peelConstraints afterForAlls
      constructorWrapperBody constructor info bodyType types evidence resultCast

-- | Make one wrapper function @$W@ for each data constructor of the module
-- that needs a wrapper. Each saturated use calls the wrapper and does not
-- get a copy of its body. A data-family constructor has no wrapper.
desugarConstructorWrappers :: ValueM [Decl]
desugarConstructorWrappers = do
  moduleOrigin <- gets vsModuleOrigin
  facts <- gets vsFacts
  let (package, moduleName') = moduleOrigin
      -- The constructors of the module are facts of its unit.
      constructors =
        [ constructor
        | constructor <- concat (Map.elems (preparedConstructorInfos (valueFactsLocal facts))),
          dciOrigin constructor == moduleOrigin,
          isNothing (familyConstructorOf (GlobalTerm package moduleName' (dciName constructor)) facts)
        ]
  wrapped <- filterM constructorNeedsWrapper constructors
  mapM desugarConstructorWrapper wrapped

-- | The wrapper function of one data constructor. It has the checked type
-- of the constructor. A use of the constructor in another module calls the
-- wrapper, so the wrapper is public when the constructor is public.
desugarConstructorWrapper :: DataConInfo -> ValueM Decl
desugarConstructorWrapper info = do
  let (package, moduleName') = dciOrigin info
      constructor = Name (dciName info) SortDataConstructor (OriginTop package moduleName')
  constructorType <- lookupBindingType (GlobalTerm package moduleName' (dciName info))
  let (typeVariables, afterForAlls) = peelForAlls constructorType
      (predicates, bodyType) = peelConstraints afterForAlls
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    types <- mapM (convertCheckedType . TcTyVar) typeVariables
    dictionaries <- mapM freshDictionaryBinder predicates
    body <- constructorWrapperBody constructor info bodyType types (map (ExVar . binderName) dictionaries) Nothing
    wrapperType <- convertCheckedType constructorType
    env <- gets vsConvertEnv
    let visibilities = exportedVis env ResolutionNamespaceTerm (dciName info) : map (exportedFieldVis env) (mapMaybe dcfiLabel (dciFields info))
    pure
      ( DeclVal
          ValDecl
            { valVis = if Pub `elem` visibilities then Pub else Private,
              valInline = InlineDefault,
              valName = constructorWrapperName constructor,
              valType = wrapperType,
              valBody = foldr ExTyLam (foldr ExLam body dictionaries) typeBinders
            }
      )

-- | The body of a constructor wrapper, from its source fields.
-- The body forces each strict lifted leaf, matches each unpacked product,
-- and casts each newtype. It then applies the representation constructor.
constructorWrapperBody :: Name -> DataConInfo -> TcType -> [Type] -> [Expr] -> Maybe Coercion -> ValueM Expr
constructorWrapperBody constructor info bodyType types evidence resultCast = do
  let (fieldTypes, resultType) = splitFunctionType bodyType
  when (length fieldTypes /= length (dciFields info)) $
    failValue ("constructor " <> T.unpack (nameText constructor) <> " has an unexpected field count")
  substitution <- fromMaybe Map.empty <$> constructorSubstitution info resultType
  let reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
      labels = map dcfiLabel (dciFields info)
      names = leafNames "_unpack_leaf" (zip labels (map (length . repLeaves) reps))
  fields <- mapM bindSourceField (zip3 labels fieldTypes reps)
  convertedResult <- convertCheckedType resultType
  body <-
    lowerFields convertedResult (List.zip4 fields fieldTypes reps names) $ \leaves ->
      pure (buildWorker constructor types evidence leaves resultCast)
  pure (foldr ExLam body fields)

-- | A source field takes its record label. A field without a label keeps
-- the historical strict-wrapper name.
bindSourceField :: (Maybe Text, TcType, FieldRep) -> ValueM Binder
bindSourceField (label, fieldType, rep) =
  freshBinder (fromMaybe (if forcesField rep then "_strict_field" else "_field") (mfilter isIdentifierText label)) fieldType

forcesField :: FieldRep -> Bool
forcesField rep =
  case rep of
    RepStored _ strict -> strict
    RepUnpack {} -> True
    RepCast {} -> True

buildWorker :: Name -> [Type] -> [Expr] -> [Expr] -> Maybe Coercion -> Expr
buildWorker constructor types evidence leaves resultCast =
  let applied = foldl ExApp (foldl ExApp (foldl ExTyApp (ExVar constructor) types) evidence) leaves
   in case resultCast of
        Nothing -> applied
        Just coercion -> ExCast applied coercion

lowerFields :: Type -> [(Binder, TcType, FieldRep, [Text])] -> ([Expr] -> ValueM Expr) -> ValueM Expr
lowerFields _ [] continue = continue []
lowerFields result ((binder, fieldType, rep, names) : rest) continue =
  lowerRep result (ExVar (binderName binder)) fieldType rep names $ \leaves ->
    lowerFields result rest $ \more ->
      continue (leaves <> more)

-- | The names are the names of the representation leaves of the field.
lowerRep :: Type -> Expr -> TcType -> FieldRep -> [Text] -> ([Expr] -> ValueM Expr) -> ValueM Expr
lowerRep result source sourceType rep names continue =
  case rep of
    RepStored _ strict ->
      forceLifted result source sourceType strict (continue [source])
    RepUnpack key _ ->
      caseStoredProduct result source sourceType key rep names continue
    RepCast tyCon arguments inner -> do
      innerType <- newtypeFieldTypeOf tyCon arguments
      unwrapped <- castNewtype id tyCon arguments source
      lowerRep result unwrapped innerType inner names continue

forceLifted :: Type -> Expr -> TcType -> Bool -> ValueM Expr -> ValueM Expr
forceLifted result source sourceType strict inner
  | not strict = inner
  | otherwise = do
      kinds <- valueKinds
      kindEnv <- gets (ceKindLookup . vsConvertEnv)
      if Tc.isUnliftedTypeWith kinds kindEnv sourceType
        then inner
        else do
          evaluated <- freshBinder "_strict_forced" sourceType
          body <- inner
          pure (caseFromList source (Just evaluated) result [Alt AltDefault [] [] body])

caseStoredProduct :: Type -> Expr -> TcType -> (PackageId, Text, Text) -> FieldRep -> [Text] -> ([Expr] -> ValueM Expr) -> ValueM Expr
caseStoredProduct result source sourceType (package, moduleName', constructorName) rep names continue = do
  let types = map fst (repLeaves rep)
  binders <- zipWithM freshBinder names types
  body <- continue (map (ExVar . binderName) binders)
  scrutinee <- freshBinder "_unpack_scrut" sourceType
  let name = Name constructorName SortDataConstructor (OriginTop package moduleName')
  pure (caseFromList source (Just scrutinee) result [Alt (AltData name) [] binders body])

-- | The binders of the representation leaves of the fields of a
-- constructor. Each field has a name or no name. See 'leafNames'.
freshLeafBinders :: Text -> [(Maybe Text, FieldRep)] -> ValueM [[Binder]]
freshLeafBinders prefix fields =
  zipWithM
    (zipWithM freshBinder)
    (leafNames prefix [(name, length (repLeaves rep)) | (name, rep) <- fields])
    [map fst (repLeaves rep) | (_, rep) <- fields]

-- | The names of the representation leaves of the fields of a constructor,
-- from the name and the leaf count of each field. The leaves of a field
-- with a name take that name. When such a field has more than one leaf,
-- each leaf name also has the index of the leaf in the field. The leaves
-- of a field without a name take the prefix and an index. This index
-- counts over all such leaves of the constructor, so no two leaves of the
-- constructor get the same name.
leafNames :: Text -> [(Maybe Text, Int)] -> [[Text]]
leafNames prefix = go (0 :: Int)
  where
    go next fields =
      case fields of
        [] -> []
        (Just name, count) : rest
          | isIdentifierText name,
            count == 1 ->
              [name] : go next rest
          | isIdentifierText name ->
              [name <> T.pack (show index) | index <- [0 .. count - 1]] : go next rest
        (_, count) : rest ->
          [prefix <> T.pack (show index) | index <- [next .. next + count - 1]] : go (next + count) rest

-- | Rebuild one source field from its representation leaves.
-- An unpacked product uses the representation constructor, not the source wrapper.
rebuildField :: TcType -> FieldRep -> [Expr] -> ValueM Expr
rebuildField sourceType rep leaves =
  case rep of
    RepStored _ _ ->
      case leaves of
        [leaf] -> pure leaf
        _ -> failValue "a stored field does not have one representation argument"
    RepUnpack key _ ->
      applyWorker key sourceType leaves
    RepCast tyCon arguments inner -> do
      innerType <- newtypeFieldTypeOf tyCon arguments
      innerExpr <- rebuildField innerType inner leaves
      castNewtype CoSym tyCon arguments innerExpr

applyWorker :: (PackageId, Text, Text) -> TcType -> [Expr] -> ValueM Expr
applyWorker (package, moduleName', constructorName) resultType leaves = do
  (tyCon, arguments) <-
    case resultType of
      TcTyCon tyCon arguments -> pure (tyCon, arguments)
      _ -> failValue ("representation constructor result is not a type constructor: " <> show resultType)
  types <- convertTyConApplicationArguments tyCon arguments
  let name = Name constructorName SortDataConstructor (OriginTop package moduleName')
  pure (foldl ExApp (foldl ExTyApp (ExVar name) types) leaves)

castNewtype :: (Coercion -> Coercion) -> TyCon -> [TcType] -> Expr -> ValueM Expr
castNewtype direction tyCon arguments expr = do
  dataType <- lookupNewtypeTyCon tyCon
  converted <- convertNewtypeAxiomArguments dataType arguments
  let axiom = Name ("$ax$" <> tyConName tyCon) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
  pure (ExCast expr (direction (CoAxiom axiom converted)))

newtypeFieldTypeOf :: TyCon -> [TcType] -> ValueM TcType
newtypeFieldTypeOf tyCon arguments = do
  dataType <- lookupNewtypeTyCon tyCon
  case dtiConstructors dataType of
    [constructor]
      | [field] <- dciFields constructor ->
          instantiateStored constructor (TcTyCon tyCon arguments) (dcfiType field)
    _ -> failValue ("newtype " <> T.unpack (tyConName tyCon) <> " does not have one field")

lookupNewtypeTyCon :: TyCon -> ValueM DataTypeInfo
lookupNewtypeTyCon tyCon = do
  facts <- gets vsFacts
  case List.find (\dataType -> dtiTyCon dataType == tyCon) (newtypeOfTyCon tyCon facts) of
    Just dataType -> pure dataType
    Nothing -> failValue ("missing newtype " <> T.unpack (tyConName tyCon))

instantiateStored :: DataConInfo -> TcType -> TcType -> ValueM TcType
instantiateStored info useTy fieldTy =
  maybe fieldTy (`applySubst` fieldTy) <$> constructorSubstitution info useTy

-- | The arguments of the universal variables and of the kind variables of a
-- constructor at a use of its type.
constructorSubstitution :: DataConInfo -> TcType -> ValueM (Maybe (Map.Map Unique TcType))
constructorSubstitution info useType = do
  env <- gets vsConvertEnv
  pure (matchConstructorResult (ceKinds env) (ceKindLookup env) (dciUnivTyVars info) (dciResTy info) useType)

patternDataCon :: Syn.Pattern -> ValueM (Maybe DataConInfo)
patternDataCon pattern' = do
  constructor <- patternConstructor pattern'
  case constructor of
    AltData name -> constructorInfoByName name
    _ -> pure Nothing

-- | The type arguments of a constructor pattern. The checked pattern type is
-- the constructor result type that the type checker instantiated. Do not use
-- the scrutinee type. It can be an unreduced family application or a GADT
-- type that the constructor result type refines.
constructorPatternSubstitution :: Syn.Pattern -> DataConInfo -> ValueM (Map.Map Unique TcType)
constructorPatternSubstitution pattern' info = do
  useType <- requiredPatternType pattern'
  universals <- constructorSubstitution info useType
  case universals of
    Just substitution -> do
      existentials <- existentialPatternSubstitution pattern' info
      pure (Map.union substitution existentials)
    Nothing -> failValue ("constructor " <> T.unpack (dciName info) <> " does not match its checked pattern type: " <> show useType)

-- | The pattern type variables of the existentials of a constructor. The
-- result type does not mention an existential, so only the field types of
-- the checked pattern supply it. The alternative binds the pattern type
-- variables, and an unpacked leaf type must use them.
existentialPatternSubstitution :: Syn.Pattern -> DataConInfo -> ValueM (Map.Map Unique TcType)
existentialPatternSubstitution pattern' info
  | null (dciExTyVars info) = pure Map.empty
  | otherwise = do
      let children = patternChildren pattern'
      fieldTypes <- patternFieldTypes pattern' children
      let declared = map dcfiType (dciFields info)
          existentials = Set.fromList (map tvUnique (dciExTyVars info))
      pure $ case matchTypes declared fieldTypes of
        Just substitution -> Map.restrictKeys substitution existentials
        Nothing -> Map.empty

desugarUnpackedPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> Syn.Pattern -> DataConInfo -> ValueM Alt
desugarUnpackedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' info = do
  substitution <- constructorPatternSubstitution pattern' info
  let reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
      fieldTypes = [applySubst substitution (dcfiType field) | field <- dciFields info]
  canFlatten <- allRowsFlatten key fieldTypes reps works
  if canFlatten
    then desugarFlattenedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' fieldTypes reps
    else desugarRebuiltPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' reps

desugarFlattenedPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> Syn.Pattern -> [TcType] -> [FieldRep] -> ValueM Alt
desugarFlattenedPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' fieldTypes reps = do
  constructor <- patternConstructor pattern'
  flattened <- flattenChildren fieldTypes reps (patternChildren pattern')
  leaves <-
    case flattened of
      Just patterns' -> pure patterns'
      Nothing -> failValue ("unpacked pattern does not flatten: " <> T.unpack key)
  let leafTypes = concatMap (map fst . repLeaves) reps
      predicates = patternGivenPredicates pattern'
      typeVariables = patternTypeVariables pattern'
  when (length leaves /= length leafTypes) $
    failValue ("unpacked pattern leaf count does not match " <> T.unpack key)
  let annotated = zipWith annotatePattern leafTypes leaves
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    fields <- zipWithM freshPatternBinder annotated leafTypes
    dictionaries <- mapM freshDictionaryBinder predicates
    rooted <- mapM (extendMatchWork caseBinder scrutineeType) works
    expanded <- mapMaybeM (specializeFlattened key fieldTypes reps fields leafTypes) rooted
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        (desugarMatchArguments resultType fallback (fields <> remaining) (leafTypes <> restTypes) expanded)
    pure (Alt constructor typeBinders (dictionaries <> fields) body)

desugarRebuiltPatternGroup :: TcType -> Maybe Expr -> [Binder] -> [TcType] -> TcType -> Binder -> [MatchWork] -> Text -> Syn.Pattern -> [FieldRep] -> ValueM Alt
desugarRebuiltPatternGroup resultType fallback remaining restTypes scrutineeType caseBinder works key pattern' reps = do
  constructor <- patternConstructor pattern'
  let subpatterns = patternChildren pattern'
      predicates = patternGivenPredicates pattern'
      typeVariables = patternTypeVariables pattern'
  when (length subpatterns /= length reps) $
    failValue ("unpacked pattern field count does not match " <> T.unpack key)
  fieldTypes <- patternFieldTypes pattern' subpatterns
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    labels <- patternFieldLabels pattern'
    prepared <- prepareRebuiltFields (withFieldLabels subpatterns labels) fieldTypes reps
    let leafBinders = concatMap (\(leaves, _, _) -> leaves) prepared
        sourceBinders = map (\(_, source, _) -> source) prepared
        rebuilds = mapMaybe (\(_, _, binding) -> binding) prepared
    dictionaries <- mapM freshDictionaryBinder predicates
    rooted <- mapM (extendMatchWork caseBinder scrutineeType) works
    expanded <- mapMaybeM (specializeMatchWork key (length sourceBinders) sourceBinders fieldTypes) rooted
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        $ do
          inner <- desugarMatchArguments resultType fallback (sourceBinders <> remaining) (fieldTypes <> restTypes) expanded
          pure (foldr ExLet inner rebuilds)
    pure (Alt constructor typeBinders (dictionaries <> leafBinders) body)

-- | Whether a name is an identifier, and not an operator. Only an
-- identifier names a representation leaf.
isIdentifierText :: Text -> Bool
isIdentifierText name =
  case T.uncons name of
    Just (first, rest) -> (isAlpha first || first == '_') && T.all (\character -> isAlphaNum character || character `elem` ("_'" :: String)) rest
    Nothing -> False

-- | Each subpattern with the record label of its field, if the field has one.
withFieldLabels :: [Syn.Pattern] -> [Maybe Text] -> [(Syn.Pattern, Maybe Text)]
withFieldLabels patterns labels = zip patterns (labels <> repeat Nothing)

-- | The record labels of the fields of the constructor of a pattern.
patternFieldLabels :: Syn.Pattern -> ValueM [Maybe Text]
patternFieldLabels pattern' = maybe [] (map dcfiLabel . dciFields) <$> patternDataCon pattern'

-- | Prepare the fields of a constructor pattern. The representation leaves
-- of a field take the name of the variable that matches the field, else
-- the record label of the field. See 'leafNames'.
prepareRebuiltFields :: [(Syn.Pattern, Maybe Text)] -> [TcType] -> [FieldRep] -> ValueM [([Binder], Binder, Maybe Bind)]
prepareRebuiltFields patterns fieldTypes reps =
  sequence (List.zipWith4 prepareRebuiltField (map fst patterns) fieldTypes reps names)
  where
    names = leafNames "_unpack_leaf" [(barePatternName pattern' <|> label, length (repLeaves rep)) | ((pattern', label), rep) <- zip patterns reps]

prepareRebuiltField :: Syn.Pattern -> TcType -> FieldRep -> [Text] -> ValueM ([Binder], Binder, Maybe Bind)
prepareRebuiltField pattern' fieldType rep names
  | repIsStored rep = do
      binder <- freshPatternBinder pattern' fieldType
      pure ([binder], binder, Nothing)
  | otherwise = do
      let types = map fst (repLeaves rep)
      leaves <- zipWithM freshBinder names types
      source <- freshPatternBinder pattern' fieldType
      rebuilt <- rebuildField fieldType rep (map (ExVar . binderName) leaves)
      pure (leaves, source, Just (Bind source rebuilt))

allRowsFlatten :: Text -> [TcType] -> [FieldRep] -> [MatchWork] -> ValueM Bool
allRowsFlatten key fieldTypes reps works = do
  flags <- mapM (rowFlattens key fieldTypes reps) works
  pure (and flags)

rowFlattens :: Text -> [TcType] -> [FieldRep] -> MatchWork -> ValueM Bool
rowFlattens key fieldTypes reps (match, _) =
  case Syn.matchPats match of
    pattern' : _
      | patternIsDefault pattern' -> pure True
      | patternKey pattern' /= key -> pure True
      | otherwise -> isJust <$> flattenChildren fieldTypes reps (patternChildren pattern')
    _ -> pure True

flattenChildren :: [TcType] -> [FieldRep] -> [Syn.Pattern] -> ValueM (Maybe [Syn.Pattern])
flattenChildren fieldTypes reps patterns
  | length fieldTypes /= length reps || length reps /= length patterns = pure Nothing
  | otherwise = do
      parts <- sequence (zipWith3 flattenField fieldTypes reps patterns)
      pure (concat <$> sequence parts)

-- | The checked type of a nested constructor, or the type of its field.
-- A nested unboxed constructor often has no annotation of its own.
patternUseType :: Syn.Pattern -> TcType -> TcType
patternUseType pattern' fieldType =
  case patternType pattern' of
    Just ty -> constructorResultType (length (patternChildren pattern')) ty
    Nothing -> fieldType

flattenField :: TcType -> FieldRep -> Syn.Pattern -> ValueM (Maybe [Syn.Pattern])
flattenField fieldType rep pattern' =
  case rep of
    RepStored ty _ ->
      pure (Just [annotatePattern ty pattern'])
    RepUnpack key _ ->
      case peelUnpackPattern pattern' of
        Nothing -> pure Nothing
        Just inner -> do
          info <- constructorByKey key
          actual <- patternConstructor inner
          let (package, moduleName', constructorName) = key
              expected = Name constructorName SortDataConstructor (OriginTop package moduleName')
          if actual == AltData expected
            then do
              substitution <- fromMaybe Map.empty <$> constructorSubstitution info (patternUseType inner fieldType)
              let innerTypes = [applySubst substitution (dcfiType field) | field <- dciFields info]
                  innerReps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
              flattenChildren innerTypes innerReps (patternChildren inner)
            else pure Nothing
    RepCast tyCon arguments innerRep ->
      case peelUnpackPattern pattern' of
        Nothing -> pure Nothing
        Just inner -> do
          dataType <- lookupNewtypeTyCon tyCon
          case dtiConstructors dataType of
            [constructor] -> do
              let (package, moduleName') = dciOrigin constructor
                  expected = Name (dciName constructor) SortDataConstructor (OriginTop package moduleName')
              actual <- patternConstructor inner
              case (actual == AltData expected, patternChildren inner) of
                (True, [child]) -> do
                  innerType <- newtypeFieldTypeOf tyCon arguments
                  flattenField innerType innerRep child
                _ -> pure Nothing
            _ -> pure Nothing

-- | The constructor pattern under the wrappers of one subpattern.
-- 'Nothing' means the subpattern does not flatten, so the alternative
-- rebuilds the field and matches the subpattern against it.
peelUnpackPattern :: Syn.Pattern -> Maybe Syn.Pattern
peelUnpackPattern pattern' =
  case pattern' of
    Syn.PSourceSpan _ inner -> peelUnpackPattern inner
    Syn.PTc _ inner -> peelUnpackPattern inner
    Syn.PParen inner -> peelUnpackPattern inner
    Syn.PStrict inner -> peelUnpackPattern inner
    Syn.PTypeSig inner _ -> peelUnpackPattern inner
    Syn.PCon {} -> Just pattern'
    Syn.PInfix {} -> Just pattern'
    Syn.PTuple {} -> Just pattern'
    _ -> Nothing

annotatePattern :: TcType -> Syn.Pattern -> Syn.Pattern
annotatePattern ty pattern'
  | isJust (patternType pattern') = pattern'
  | otherwise = Syn.PTc (Syn.PatternType (typePattern ty)) pattern'

specializeFlattened :: Text -> [TcType] -> [FieldRep] -> [Binder] -> [TcType] -> MatchWork -> ValueM (Maybe MatchWork)
specializeFlattened key sourceTypes reps fields fieldTypes (match, locals) =
  case Syn.matchPats match of
    pattern' : rest
      | patternIsDefault pattern' ->
          let wildcards = map (`annotatePattern` Syn.PWildcard) fieldTypes
           in pure (Just (match {Syn.matchPats = wildcards <> rest}, locals))
      | patternKey pattern' == key -> do
          flattened <- flattenChildren sourceTypes reps (patternChildren pattern')
          case flattened of
            Nothing -> pure Nothing
            Just leaves -> do
              let annotated = zipWith annotatePattern fieldTypes leaves
              extra <-
                concat
                  <$> mapM
                    (\(child, field, fieldType) -> patternMatchBindings child field fieldType)
                    (zip3 annotated fields fieldTypes)
              pure (Just (match {Syn.matchPats = annotated <> rest}, locals <> matchBinderLocals extra))
      | otherwise -> pure Nothing
    [] -> pure Nothing

constructorByKey :: (PackageId, Text, Text) -> ValueM DataConInfo
constructorByKey (package, moduleName', name) = do
  maybeInfo <- constructorInfo package moduleName' name
  maybe (failValue ("missing constructor " <> T.unpack moduleName' <> "." <> T.unpack name)) pure maybeInfo

newtypeConstructorData :: Syn.Name -> ValueM (Maybe DataTypeInfo)
newtypeConstructorData name = do
  facts <- gets vsFacts
  pure (nameTermKey name >>= (`newtypeConstructorOf` facts))

familyConstructorData :: Syn.Name -> ValueM (Maybe DataFamilyInstanceInfo)
familyConstructorData name = do
  facts <- gets vsFacts
  pure (nameTermKey name >>= (`familyConstructorOf` facts))

-- | A data-family constructor builds the representation type. The source
-- program sees the family type. Cast the built value with the family axiom.
-- A newtype instance has no constructor in System FC. Cast its field with
-- the representation axiom and then with the family axiom.
desugarFamilyConstructor :: Syn.Name -> TcAnnotation -> DataFamilyInstanceInfo -> ValueM Expr
desugarFamilyConstructor name annotation info = do
  let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
      (_, bodyType) = peelConstraints afterForAlls
      (fieldTypes, resultType) = splitFunctionType bodyType
  instanceArguments <- familyInstanceArguments info resultType
  axiomArguments <- familyAxiomArguments info instanceArguments
  let familyCoercion = CoSym (CoAxiom (familyAxiomName info) axiomArguments)
  if dfiiIsNewtype info
    then do
      fields <- mapM (freshBinder "_field") fieldTypes
      body <-
        case fields of
          [field] ->
            pure (ExCast (ExVar (binderName field)) (CoTrans (CoSym (CoAxiom (familyRepresentationAxiomName info) axiomArguments)) familyCoercion))
          _ -> failValue ("newtype family constructor does not have one field: " <> T.unpack (Syn.nameText name))
      pure (foldr ExLam body fields)
    else do
      constructor <-
        case List.find (\item -> dciName item == Syn.nameText name) (dfiiConstructors info) of
          Just item -> pure item
          Nothing -> failValue ("missing data-family constructor " <> T.unpack (Syn.nameText name))
      desugarUnpackConstructor name annotation constructor (Just familyCoercion)

splitFunctionType :: TcType -> ([TcType], TcType)
splitFunctionType ty =
  case ty of
    TcFunTy argument result ->
      let (arguments, final) = splitFunctionType result
       in (argument : arguments, final)
    _ -> ([], ty)

-- | Match the instance head against a family type. The result gives the
-- instance type variables in declaration order.
familyInstanceArguments :: DataFamilyInstanceInfo -> TcType -> ValueM [TcType]
familyInstanceArguments info familyType =
  case matchTypes [dfiiFamilyType info] [familyType] of
    Nothing -> failValue ("data-family instance " <> T.unpack (dfiiFamilyName info) <> " does not match the type " <> show familyType)
    Just substitution ->
      mapM
        ( \tyVar ->
            maybe
              (failValue ("data-family instance " <> T.unpack (dfiiFamilyName info) <> " has an unbound type variable"))
              pure
              (Map.lookup (tvUnique tyVar) substitution)
        )
        (dfiiTyVars info)

-- | The type arguments of the family axiom and the representation axiom
-- of one instance. A kind-polymorphic instance, such as
-- @Vector (Const a b)@ with @b :: k@, binds the kind variables of its
-- representation type constructor before its own type variables. The
-- conversion of the representation type application infers those kind
-- arguments, so the axiom takes all the arguments of that application.
familyAxiomArguments :: DataFamilyInstanceInfo -> [TcType] -> ValueM [Type]
familyAxiomArguments info instanceArguments = do
  representationType <- convertCheckedType (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
  pure (typeApplicationArguments representationType)

familyAxiomName :: DataFamilyInstanceInfo -> Name
familyAxiomName info =
  let tyCon = dfiiRepresentationTyCon info
   in Name (dfiiAxiomName info) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))

familyRepresentationAxiomName :: DataFamilyInstanceInfo -> Name
familyRepresentationAxiomName info =
  let tyCon = dfiiRepresentationTyCon info
   in Name ("$ax$" <> T.drop 1 (tyConName tyCon)) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))

desugarNewtypeConstructor :: TcAnnotation -> DataTypeInfo -> ValueM Expr
desugarNewtypeConstructor annotation dataType = do
  let (_, afterForAlls) = peelForAlls (tcAnnType annotation)
      (_, bodyType) = peelConstraints afterForAlls
  (argumentType, resultType) <-
    case bodyType of
      TcFunTy argument result -> pure (argument, result)
      _ -> failValue ("newtype constructor does not have a function type: " <> T.unpack (dtiName dataType))
  argument <- freshBinder "_newtype" argumentType
  let resultArguments =
        case resultType of
          TcTyCon _ arguments -> arguments
          _ -> []
      tyCon = dtiTyCon dataType
      axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
  convertedArguments <- convertNewtypeAxiomArguments dataType resultArguments
  pure (ExLam argument (ExCast (ExVar (binderName argument)) (CoSym (CoAxiom axiom convertedArguments))))

-- | The type arguments of the newtype axiom of one wrap or unwrap. Each
-- visible argument is converted at the kind of its axiom binder. An
-- argument that nothing determines is @Any@ without a kind argument, and
-- the binder kind is what gives it one: a parameter of kind @Nat@ gets
-- @Any Nat@, not @Any Type@.
convertNewtypeAxiomArguments :: DataTypeInfo -> [TcType] -> ValueM [Type]
convertNewtypeAxiomArguments dataType arguments =
  if length arguments > length (dtiTyVars dataType)
    then mapM convertCheckedType arguments
    else convertTyConApplicationArguments (dtiTyCon dataType) arguments

-- | The invisible kind arguments and the visible arguments of one type
-- constructor application, each visible argument converted at the kind
-- that the constructor expects for it.
convertTyConApplicationArguments :: TyCon -> [TcType] -> ValueM [Type]
convertTyConApplicationArguments tyCon arguments = do
  env <- gets vsConvertEnv
  kinds <- liftEither (visibleArgumentKinds env tyCon arguments Nothing)
  visibleArguments <- zipWithM (convertNestedCached True . Just) kinds arguments
  liftEither (tyConArguments env tyCon (length arguments) (kindVarToType env tyCon arguments Nothing) visibleArguments)

-- | Desugar a lambda. Variable, wildcard, and as-patterns bind their
-- argument directly. Any other pattern turns the lambda into a single
-- function equation so the match desugarer emits the constructor cases.
-- The checked lambda type, when the annotation supplies it, provides the
-- result type; otherwise the body's own annotation does.
--
-- The type checker can put a cast before a pattern, for example when a
-- given equality changes the type of the argument. Then the pattern type is
-- the cast target, and the binder has the argument type of the checked
-- lambda type.
desugarLambda :: Maybe TcType -> [Syn.Pattern] -> Syn.Expr -> ValueM Expr
desugarLambda lambdaType patterns body = do
  let argumentTypes = map Just (maybe [] (fst . peelFunctions (length patterns)) lambdaType) ++ repeat Nothing
      binderType pattern' argumentType =
        case (patternScrutineeCast pattern', argumentType) of
          (Just _, Just ty) -> pure ty
          (Just _, Nothing) -> failValue "lambda pattern has a cast but the lambda has no checked argument type"
          -- A parameter of a polytype keeps the polytype. The pattern can
          -- match an instance of it, as the list pattern of @\[x] -> ..@
          -- against @forall b. C b => [b]@. The match then applies the
          -- parameter to the type arguments and the evidence that the type
          -- checker gives (see 'desugarMatchColumns').
          (Nothing, Just ty) | isSigmaType ty -> pure ty
          (Nothing, _) -> requiredPatternType pattern'
  types <- zipWithM binderType patterns argumentTypes
  binders <- zipWithM freshPatternBinder patterns types
  direct <- sequence <$> mapM (\(pattern', binder, ty) -> directPatternBindings pattern' binder ty) (zip3 patterns binders types)
  case direct of
    Just locals -> do
      body' <- withLocals (concat locals) (desugarExpr body)
      pure (foldr ExLam body' binders)
    Nothing -> do
      resultType <-
        case lambdaType of
          Just ty -> pure (snd (peelFunctions (length patterns) ty))
          Nothing -> requiredExprType body
      desugarMatches (foldr TcFunTy resultType types) [lambdaMatch]
  where
    lambdaMatch =
      Syn.Match
        { Syn.matchSourceSpan = noSourceSpan,
          Syn.matchArityCast = Nothing,
          Syn.matchHeadForm = Syn.MatchHeadPrefix,
          Syn.matchPats = patterns,
          Syn.matchRhs = Syn.UnguardedRhs noSourceSpan [] body Nothing
        }

-- | Read the length of the ordinary list inside an overloaded list.
desugarList :: TcAnnotation -> [Syn.Expr] -> ValueM Expr
desugarList annotation elements = do
  elementType <-
    case tcAnnTypeArgs annotation of
      [ty] -> pure ty
      types -> failValue ("list annotation has " <> show (length types) <> " element types")
  convertedType <- convertCheckedType elementType
  elements' <- mapM desugarExpr elements
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) convertedType
      cons = ExTyApp (ExVar consName) convertedType
  pure (foldr (ExApp . ExApp cons) nil elements')

desugarListComp :: TcAnnotation -> Syn.Expr -> [Syn.CompStmt] -> ValueM Expr
desugarListComp annotation expression statements = do
  elementType <- listElementType "list comprehension result" (tcAnnType annotation)
  convertedElementType <- convertCheckedType elementType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) convertedElementType
      cons = ExTyApp (ExVar consName) convertedElementType
  desugarListCompStatements elementType cons (desugarExpr expression) statements nil

-- | Desugar a parallel list comprehension as
--
-- > let go (vs1 : t1) (vs2 : t2) = e : go t1 t2
-- >     go _ _ = []
-- > in go [vs1 | quals1] [vs2 | quals2]
--
-- where @vsi@ is the tuple of the variables of branch @i@ in the order of
-- 'compStmtBinderNames'. The type checker gives the tuple annotation of
-- each branch, see 'inferListCompParallel'. The variables come out of the
-- tuples through lazy bindings, as in a @rec@ statement.
desugarListCompParallel :: TcAnnotation -> Syn.Expr -> [[Syn.CompStmt]] -> ValueM Expr
desugarListCompParallel annotation expression branches = do
  elementType <- listElementType "list comprehension result" (tcAnnType annotation)
  resultListType <- listTypeFromElement elementType
  resultType <- convertCheckedType resultListType
  convertedElementType <- convertCheckedType elementType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) convertedElementType
      cons = ExTyApp (ExVar consName) convertedElementType
  parts <- mapM desugarBranch branches
  let branchListTypes = [listType | (_, listType, _, _) <- parts]
  function <- freshBinder "_list_comp_zip" (foldr TcFunTy resultListType branchListTypes)
  arguments <- mapM (freshBinder "_list_comp_zip_list") branchListTypes
  tails <- mapM (freshBinder "_list_comp_zip_tail") branchListTypes
  let recursiveCall = foldl ExApp (ExVar (binderName function)) (map (ExVar . binderName) tails)
      -- Match the next element of each branch list. The first empty list
      -- ends the result.
      matchLists matched remaining =
        case remaining of
          [] -> do
            (bindsList, localsList) <- mapAndUnzipM (\(item, (tupleType, _, variables, _)) -> recTupleSelections item tupleType variables) matched
            body <- withLocals (concat localsList) (desugarExpr expression)
            pure (foldr ExLet (ExApp (ExApp cons body) recursiveCall) (concat bindsList))
          (argument, items, part@(tupleType, listType, _, _)) : rest -> do
            item <- freshBinder "_list_comp_zip_item" tupleType
            caseBinder <- freshBinder "_list_comp_zip_scrut" listType
            success <- matchLists (matched <> [(item, part)]) rest
            pure
              ( caseFromList
                  (ExVar (binderName argument))
                  (Just caseBinder)
                  resultType
                  [ Alt (AltData nilName) [] [] nil,
                    Alt (AltData consName) [] [item, items] success
                  ]
              )
  loop <- matchLists [] (zip3 arguments tails parts)
  let branchLists = [list | (_, _, _, list) <- parts]
  pure (ExRec [Bind function (foldr ExLam loop arguments)] (foldl ExApp (ExVar (binderName function)) branchLists))
  where
    desugarBranch statements = do
      tupleAnnotation <-
        case statements of
          statement : _
            | Just checked <- Syn.compStmtTc statement -> pure (toTcAnnotation checked)
          _ -> failValue "parallel list comprehension branch has no checked tuple annotation"
      let tupleType = tcAnnType tupleAnnotation
          binderTypes = tcAnnTypeArgs tupleAnnotation
      keys <- mapM requiredBinderKey (compStmtBinderNames statements)
      unless (length keys == length binderTypes) $
        failValue ("parallel list comprehension branch has " <> show (length keys) <> " variables and " <> show (length binderTypes) <> " types")
      listType <- listTypeFromElement tupleType
      convertedTupleType <- convertCheckedType tupleType
      nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
      consName <- primitiveName "GHC.Types" ":" SortDataConstructor
      let variables = zip keys binderTypes
          nil = ExTyApp (ExVar nilName) convertedTupleType
          cons = ExTyApp (ExVar consName) convertedTupleType
          tuple = do
            locals <- gets vsLocals
            values <-
              mapM
                ( \(key, _) -> case Map.lookup key locals of
                    Just (binder, _) -> pure (ExVar (binderName binder))
                    Nothing -> failValue ("parallel list comprehension variable is not in scope: " <> show key)
                )
                variables
            recTupleValue tupleType binderTypes values
      list <- desugarListCompStatements tupleType cons tuple statements nil
      pure (tupleType, listType, variables, list)

-- | Desugar the statements of a list comprehension. The body action gives
-- one element of the result, in the scope of the variables of the
-- statements.
desugarListCompStatements :: TcType -> Expr -> ValueM Expr -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompStatements resultElementType cons body statements rest
  | Just (prefix, annotation, transform, suffix) <- splitLastTransform statements =
      desugarListCompTransform resultElementType cons body prefix annotation transform suffix rest
  | otherwise = desugarListCompPlain resultElementType cons body statements rest

-- | Split the statements at the last TransformListComp statement. The
-- result has the statements before it, its checked tuple annotation, the
-- statement, and the statements after it.
splitLastTransform :: [Syn.CompStmt] -> Maybe ([Syn.CompStmt], TcAnnotation, Syn.CompStmt, [Syn.CompStmt])
splitLastTransform statements =
  case [index | (index, statement) <- zip [0 :: Int ..] statements, Just _ <- [transformStatement Nothing statement]] of
    [] -> Nothing
    indices -> do
      let index = last indices
      (prefix, statement, suffix) <-
        case splitAt index statements of
          (before, statement : after) -> Just (before, statement, after)
          _ -> Nothing
      (annotation, transform) <- transformStatement Nothing statement
      checked <- annotation
      pure (prefix, checked, transform, suffix)
  where
    transformStatement :: Maybe TcAnnotation -> Syn.CompStmt -> Maybe (Maybe TcAnnotation, Syn.CompStmt)
    transformStatement annotation statement =
      case statement of
        Syn.CompSourceSpan _ inner -> transformStatement annotation inner
        Syn.CompThen {} -> Just (own, statement)
        Syn.CompThenBy {} -> Just (own, statement)
        Syn.CompGroupUsing {} -> Just (own, statement)
        Syn.CompGroupByUsing {} -> Just (own, statement)
        _ -> Nothing
      where
        own = annotation <|> (toTcAnnotation <$> Syn.compStmtTc statement)

-- | Desugar a TransformListComp statement. Let @vs@ be the tuple of the
-- variables of the statements before it, and @t@ its type. The desugaring
-- of @[body | Q, then f by e, R]@ is
--
-- > [body | vs <- f (\vs -> e) [vs | Q], R]
--
-- A group statement gives a list of groups. After it, each variable is the
-- list of its values in the group:
--
-- > [body | group <- f (\vs -> e) [vs | Q], let v1 = map sel1 group, ..., R]
--
-- The type checker gives the tuple annotation, see 'inferCompQuals'.
desugarListCompTransform :: TcType -> Expr -> ValueM Expr -> [Syn.CompStmt] -> TcAnnotation -> Syn.CompStmt -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompTransform resultElementType cons body prefix annotation transform suffix rest = do
  let tupleType = tcAnnType annotation
      binderTypes = tcAnnTypeArgs annotation
  (isGroup, maybeKey, function) <-
    case transform of
      Syn.CompThen _ function' -> pure (False, Nothing, function')
      Syn.CompThenBy _ function' key -> pure (False, Just key, function')
      Syn.CompGroupUsing _ function' -> pure (True, Nothing, function')
      Syn.CompGroupByUsing _ key function' -> pure (True, Just key, function')
      _ -> failValue ("statement is not a transform statement: " <> take 80 (show transform))
  keys <- mapM requiredBinderKey (compStmtBinderNames prefix)
  unless (length keys == length binderTypes) $
    failValue ("transform statement has " <> show (length keys) <> " variables and " <> show (length binderTypes) <> " types")
  let variables = zip keys binderTypes
  tupleListType <- listTypeFromElement tupleType
  convertedTupleType <- convertCheckedType tupleType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let tupleNil = ExTyApp (ExVar nilName) convertedTupleType
      tupleCons = ExTyApp (ExVar consName) convertedTupleType
      tuple = do
        locals <- gets vsLocals
        values <-
          mapM
            ( \(key, _) -> case Map.lookup key locals of
                Just (binder, _) -> pure (ExVar (binderName binder))
                Nothing -> failValue ("transform statement variable is not in scope: " <> show key)
            )
            variables
        recTupleValue tupleType binderTypes values
  prefixList <- desugarListCompStatements tupleType tupleCons tuple prefix tupleNil
  keyFunctions <-
    case maybeKey of
      Nothing -> pure []
      Just key -> do
        argument <- freshBinder "_list_comp_key" tupleType
        (binds, locals) <- recTupleSelections argument tupleType variables
        key' <- withLocals locals (desugarExpr key)
        pure [ExLam argument (foldr ExLet key' binds)]
  function' <- desugarExpr function
  let transformed = foldl ExApp function' (keyFunctions <> [prefixList])
      itemType
        | isGroup = tupleListType
        | otherwise = tupleType
  transformedType <- listTypeFromElement itemType
  resultListType <- listTypeFromElement resultElementType
  resultType <- convertCheckedType resultListType
  loopFunction <- freshBinder "_list_comp" (TcFunTy transformedType resultListType)
  argument <- freshBinder "_list_comp_list" transformedType
  item <- freshBinder "_list_comp_item" itemType
  items <- freshBinder "_list_comp_tail" transformedType
  caseBinder <- freshBinder "_list_comp_scrut" transformedType
  let recursiveCall = ExApp (ExVar (binderName loopFunction)) (ExVar (binderName items))
  (binds, locals) <-
    if isGroup
      then mapAndUnzipM (groupVariable item tupleType variables) [0 .. length variables - 1]
      else recTupleSelections item tupleType variables
  success <- withLocals locals (desugarListCompStatements resultElementType cons body suffix recursiveCall)
  let loop =
        caseFromList
          (ExVar (binderName argument))
          (Just caseBinder)
          resultType
          [ Alt (AltData nilName) [] [] rest,
            Alt (AltData consName) [] [item, items] (foldr ExLet success binds)
          ]
  pure (ExRec [Bind loopFunction (ExLam argument loop)] (ExApp (ExVar (binderName loopFunction)) transformed))

-- | Bind one variable after a group statement to the list of its values in
-- the group: @v = map sel group@.
groupVariable :: Binder -> TcType -> [(Entity, TcType)] -> Int -> ValueM (Bind, (Entity, (Binder, TcType)))
groupVariable group tupleType variables index = do
  let (key, ty) = variables !! index
  tupleListType <- listTypeFromElement tupleType
  valueListType <- listTypeFromElement ty
  convertedType <- convertCheckedType ty
  convertedListType <- convertCheckedType valueListType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  mapFunction <- freshBinder "_list_comp_map" (TcFunTy tupleListType valueListType)
  argument <- freshBinder "_list_comp_group" tupleListType
  element <- freshBinder "_list_comp_element" tupleType
  elements <- freshBinder "_list_comp_elements" tupleListType
  caseBinder <- freshBinder "_list_comp_group_scrut" tupleListType
  (selectionBinds, selectionLocals) <- recTupleSelections element tupleType variables
  selected <-
    case lookup key selectionLocals of
      Just (binder, _) -> pure (foldr ExLet (ExVar (binderName binder)) selectionBinds)
      Nothing -> failValue ("group variable has no selection: " <> show key)
  let nil = ExTyApp (ExVar nilName) convertedType
      cons = ExTyApp (ExVar consName) convertedType
      recursiveCall = ExApp (ExVar (binderName mapFunction)) (ExVar (binderName elements))
      body =
        caseFromList
          (ExVar (binderName argument))
          (Just caseBinder)
          convertedListType
          [ Alt (AltData nilName) [] [] nil,
            Alt (AltData consName) [] [element, elements] (ExApp (ExApp cons selected) recursiveCall)
          ]
  variable <- freshBinder "_list_comp_var" valueListType
  let value = ExRec [Bind mapFunction (ExLam argument body)] (ExApp (ExVar (binderName mapFunction)) (ExVar (binderName group)))
  pure (Bind variable value, (key, (variable, valueListType)))

desugarListCompPlain :: TcType -> Expr -> ValueM Expr -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompPlain resultElementType cons body statements rest =
  case statements of
    [] -> do
      body' <- body
      pure (ExApp (ExApp cons body') rest)
    statement : remaining ->
      case statement of
        Syn.CompSourceSpan _ inner -> desugarListCompStatements resultElementType cons body (inner : remaining) rest
        Syn.CompGen _ pattern' source ->
          desugarListCompGenerator resultElementType cons body pattern' source remaining rest
        Syn.CompGuard _ guard -> do
          success <- desugarListCompStatements resultElementType cons body remaining rest
          desugarListCompGuard resultElementType guard success rest
        Syn.CompLetDecls _ declarations ->
          desugarLocalDecls declarations (listTypeFromElement resultElementType) (desugarListCompStatements resultElementType cons body remaining rest)
        unsupported -> failValue ("unsupported list comprehension statement: " <> take 80 (show unsupported))

desugarListCompGenerator :: TcType -> Expr -> ValueM Expr -> Syn.Pattern -> Syn.Expr -> [Syn.CompStmt] -> Expr -> ValueM Expr
desugarListCompGenerator resultElementType cons body pattern' source remaining rest = do
  sourceType <- requiredExprType source
  sourceElementType <- listElementType "list comprehension generator" sourceType
  resultListType <- listTypeFromElement resultElementType
  function <- freshBinder "_list_comp" (TcFunTy sourceType resultListType)
  argument <- freshBinder "_list_comp_list" sourceType
  item <- freshPatternBinder pattern' sourceElementType
  items <- freshBinder "_list_comp_tail" sourceType
  caseBinder <- freshBinder "_list_comp_scrut" sourceType
  resultType <- convertCheckedType resultListType
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let recursiveCall = ExApp (ExVar (binderName function)) (ExVar (binderName items))
  -- A generator matches its pattern like any other pattern. An element
  -- that does not match goes on to the rest of the list.
  success <-
    desugarPatternWithFailure
      resultListType
      item
      sourceElementType
      pattern'
      (desugarListCompStatements resultElementType cons body remaining recursiveCall)
      (Just recursiveCall)
  source' <- desugarExpr source
  let loop =
        caseFromList
          (ExVar (binderName argument))
          (Just caseBinder)
          resultType
          [ Alt (AltData nilName) [] [] rest,
            Alt (AltData consName) [] [item, items] success
          ]
  pure (ExRec [Bind function (ExLam argument loop)] (ExApp (ExVar (binderName function)) source'))

desugarListCompGuard :: TcType -> Syn.Expr -> Expr -> Expr -> ValueM Expr
desugarListCompGuard resultElementType guard success failure = do
  guard' <- desugarExpr guard
  guardType <- requiredExprType guard
  binder <- freshBinder "_list_comp_guard" guardType
  resultType <- convertCheckedType =<< listTypeFromElement resultElementType
  trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
  falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
  pure
    ( caseFromList
        guard'
        (Just binder)
        resultType
        [ Alt (AltData trueName) [] [] success,
          Alt (AltData falseName) [] [] failure
        ]
    )

listElementType :: String -> TcType -> ValueM TcType
listElementType label ty =
  case ty of
    TcTyCon tyCon [elementType]
      | tyConName tyCon == "[]" -> pure elementType
    _ -> failValue (label <> " does not have a checked list type: " <> show ty)

listTypeFromElement :: TcType -> ValueM TcType
listTypeFromElement elementType = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (TcTyCon (mkTyConWithOrigin package "GHC.Types" "[]" 1) [elementType])

-- | An arithmetic sequence applies its checked enumeration method to its
-- items. The type checker puts the checked type on the method name.
desugarArithSeq :: Syn.ArithSeq -> ValueM Expr
desugarArithSeq arithSeq =
  case Syn.arithSeqMethod arithSeq of
    Just method | Just _ <- syntaxResolved method -> do
      method' <- desugarCastMethod method
      arguments <- mapM desugarExpr (arithSeqArguments arithSeq)
      pure (foldl ExApp method' arguments)
    _ -> failValue "arithmetic sequence is missing its resolved method"

arithSeqArguments :: Syn.ArithSeq -> [Syn.Expr]
arithSeqArguments arithSeq =
  case arithSeq of
    Syn.ArithSeqSourceSpan _ inner -> arithSeqArguments inner
    Syn.ArithSeqFrom _ from -> [from]
    Syn.ArithSeqFromThen _ from thenExpression -> [from, thenExpression]
    Syn.ArithSeqFromTo _ from to -> [from, to]
    Syn.ArithSeqFromThenTo _ from thenExpression to -> [from, thenExpression, to]

-- | A Template Haskell quote such as @[| e |]@, @[t| ty |]@, or @'name@.
isTemplateHaskellQuote :: Syn.Expr -> Bool
isTemplateHaskellQuote expression =
  case expression of
    Syn.ETHExpQuote {} -> True
    Syn.ETHTypedQuote {} -> True
    Syn.ETHDeclQuote {} -> True
    Syn.ETHTypeQuote {} -> True
    Syn.ETHPatQuote {} -> True
    Syn.ETHNameQuote {} -> True
    Syn.ETHTypeNameQuote {} -> True
    _ -> False

-- | Template Haskell is not supported. A quote compiles to a call of
-- @raise#@ with a message, so code that only defines quotes still
-- compiles.
desugarTemplateHaskellQuote :: TcType -> ValueM Expr
desugarTemplateHaskellQuote quoteType = raiseErrorValue quoteType "TH is unsupported"

-- | Quasi-quotes are not supported. A quasi-quote expression compiles to
-- a call of @raise#@ with a message, so code that only defines
-- quasi-quotes still compiles.
desugarQuasiQuote :: TcType -> ValueM Expr
desugarQuasiQuote quoteType = raiseErrorValue quoteType "quasi-quoting is unsupported"

-- | @raise# \@rep \@String \@ty message@: a value of any type that throws
-- when it is forced.
raiseErrorValue :: TcType -> Text -> ValueM Expr
raiseErrorValue resultType message = do
  convertedResult <- convertCheckedType resultType
  representation <- checkedRuntimeRep resultType
  raiseName <- primitiveName "GHC.Prim" "raise#" SortValue
  listName <- primitiveName "GHC.Types" "[]" SortTypeConstructor
  charName <- primitiveName "GHC.Types" "Char" SortTypeConstructor
  messageValue <- desugarStringValue message
  let stringType = TyApp (TyCon listName) (TyCon charName)
      raise = foldl ExTyApp (ExVar raiseName) [representation, stringType, convertedResult]
  pure (ExApp raise messageValue)

desugarString :: TcAnnotation -> [Char] -> ValueM Expr
desugarString annotation value = do
  charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
  elementType <-
    case tcAnnType annotation of
      TcTyCon tyCon [ty]
        | tyConName tyCon == "[]" -> pure ty
      ty -> failValue ("string literal has non-list type " <> show ty)
  primPackage <- gets (cePrimPackage . vsConvertEnv)
  case elementType of
    TcTyCon tyCon []
      | tyConPackageId tyCon == primPackage,
        tyConModuleName tyCon == "GHC.Types",
        tyConName tyCon == "Char" ->
          desugarStringCharacters value
    _ -> do
      -- Spell the list out when the type checker recorded some other element
      -- type, so the desugared term keeps that type.
      kinds <- valueKinds
      convertedType <- convertCheckedType elementType
      charConstructor <- boxedCharConstructor
      representation <- convertRuntimeRep (wordRep kinds)
      nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
      consName <- primitiveName "GHC.Types" ":" SortDataConstructor
      let nil = ExTyApp (ExVar nilName) convertedType
          cons = ExTyApp (ExVar consName) convertedType
          boxedChar character = ExApp (ExVar charConstructor) (ExLit (LitChar representation character) charHashType)
      pure (foldr (ExApp . ExApp cons . boxedChar) nil value)

desugarUnboxedSum :: TcAnnotation -> Int -> Int -> Syn.Expr -> ValueM Expr
desugarUnboxedSum annotation alternative arity payload = do
  let types = tcAnnTypeArgs annotation
  unless (length types == arity) $
    failValue "unboxed sum annotation has an invalid alternative count"
  representations <- mapM checkedRuntimeRep types
  converted <- mapM convertCheckedType types
  constructor <- primitiveName "GHC.Types" (unboxedSumDataConName (alternative + 1) arity) SortDataConstructor
  argument <- desugarExpr payload
  pure (ExApp (foldl ExTyApp (ExVar constructor) (representations <> converted)) argument)

desugarTuple :: TcAnnotation -> Syn.TupleFlavor -> [Maybe Syn.Expr] -> ValueM Expr
desugarTuple annotation flavor elements = do
  let elementTypes = tcAnnTypeArgs annotation
  unless (length elementTypes == length elements) $
    failValue ("tuple annotation has " <> show (length elementTypes) <> " element types for " <> show (length elements) <> " fields")
  convertedTypes <- mapM convertCheckedType elementTypes
  convertedElements <- zipWithM desugarTupleElement elementTypes elements
  representationTypes <-
    case flavor of
      Syn.Boxed -> pure []
      Syn.Unboxed -> mapM checkedRuntimeRep elementTypes
  let arity = length elements
  constructorName <- tupleConstructorName annotation flavor arity
  let constructor = ExVar constructorName
      applied = foldl ExApp (foldl ExTyApp constructor (representationTypes <> convertedTypes)) (map fst convertedElements)
  pure (foldr ExLam applied (concatMap snd convertedElements))

checkedRuntimeRep :: TcType -> ValueM Type
checkedRuntimeRep ty = do
  kinds <- valueKinds
  kindEnv <- gets (ceKindLookup . vsConvertEnv)
  liftEither (Tc.runtimeRepOfTypeWith kinds kindEnv ty) >>= convertRuntimeRep

desugarTupleElement :: TcType -> Maybe Syn.Expr -> ValueM (Expr, [Binder])
desugarTupleElement _ (Just expression) = (,[]) <$> desugarExpr expression
desugarTupleElement ty Nothing = do
  binder <- freshBinder "_tuple_section" ty
  pure (ExVar (binderName binder), [binder])

tupleConstructorName :: TcAnnotation -> Syn.TupleFlavor -> Int -> ValueM Name
tupleConstructorName annotation flavor arity = do
  primPackage <- gets (cePrimPackage . vsConvertEnv)
  pure (Name constructorText SortDataConstructor (origin primPackage))
  where
    constructorText = tupleConstructorText flavor arity
    origin primPackage =
      case sectionResultType (tcAnnType annotation) of
        TcTyCon tyCon _ -> OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)
        _ ->
          case flavor of
            Syn.Boxed -> OriginTop (PackageId "") "GHC.Tuple"
            Syn.Unboxed -> OriginTop primPackage "GHC.Types"
    -- A tuple section has a function type whose result is the tuple.
    sectionResultType ty =
      case ty of
        TcFunTy _ result -> sectionResultType result
        _ -> ty

-- | The facts of one @proc@ expression that the desugaring of its command
-- uses.
data ArrowEnv = ArrowEnv
  { -- | The arrow type @a@.
    arrowType :: !TcType,
    arrowUnitType :: !TcType,
    arrowPairTyCon :: !TyCon,
    -- | The checked methods. Each one is a function of the type variables
    -- of its polytype.
    arrowArr :: !Expr,
    arrowCompose :: !Expr,
    arrowFirst :: !Expr,
    arrowApp :: !(Maybe Expr),
    arrowLoop :: !(Maybe Expr),
    -- | The @|||@ method, the @Left@ constructor, the @Right@ constructor,
    -- and the type constructor @Either@.
    arrowChoice :: !(Maybe (Expr, Expr, Expr, TyCon)),
    -- | The local variables in scope outside the @proc@ expression. The
    -- other local variables are the variables of the command.
    arrowOuterLocals :: !(Set Entity)
  }

-- | A variable that the pattern or the command of a @proc@ expression
-- binds: its key, its name, and its type.
type CmdVariable = (Entity, Text, TcType)

-- | Desugar @proc pat -> cmd@ as
--
-- > arr (\x -> case x of pat -> (env, ())) >>> cmd'
--
-- The value of the arrow @cmd'@ cannot depend on the variables of the
-- pattern, because an arrow is a value and not a function of its input.
-- Thus the variables go through the arrows as a value: the environment.
-- For the arrow type @a@, a command with the environment type @env@, the
-- stack type @stk@, and the result type @c@ becomes an arrow of the type
-- @a (env, stk) c@. Each expression of the command becomes a function of
-- the environment.
--
-- The environment has all the variables of the command that are in scope,
-- as nested pairs that end in a unit value. GHC keeps only the variables
-- that the subsequent commands use.
desugarProc :: Syn.TcProc -> Syn.ProcMethods -> Syn.Pattern -> Syn.Cmd -> ValueM Expr
desugarProc checked methods pattern' command = do
  outer <- Map.keysSet <$> gets vsLocals
  env <- arrowEnv outer (Syn.tcProcArrow checked) (Syn.tcProcUnit checked) (Syn.tcProcPair checked) (Syn.tcProcEither checked) methods
  inputType <- requiredPatternType pattern'
  resultType <- cmdResultType command
  input <- freshPatternBinder pattern' inputType
  specs <- patternBinderSpecs pattern'
  withCmdVariables specs $ do
    variables <- cmdVariables env
    let commandInput = cmdInputType env variables (arrowUnitType env)
    entry <-
      desugarDoPattern commandInput input inputType pattern' $ do
        environment <- cmdEnvironmentValue env variables
        unit <- arrowUnitValue env
        arrowPairValue env (environment, cmdEnvironmentType env variables) (unit, arrowUnitType env)
    entryArrow <- arrowArrValue env inputType commandInput (ExLam input entry)
    command' <- desugarCmd env command
    arrowComposeValue env inputType commandInput resultType entryArrow command'

-- | Desugar the checked methods of one arrow type.
arrowEnv :: Set Entity -> TcType -> TcType -> TyCon -> Maybe TyCon -> Syn.ProcMethods -> ValueM ArrowEnv
arrowEnv outer arrowTy unitTy pairTyCon eitherTyCon methods = do
  arr <- desugarExpr (Syn.procArr methods)
  compose <- desugarExpr (Syn.procCompose methods)
  first <- desugarExpr (Syn.procFirst methods)
  app <- traverse desugarExpr (Syn.procApp methods)
  loop <- traverse desugarExpr (Syn.procLoop methods)
  choice <-
    case (Syn.procChoice methods, eitherTyCon) of
      (Just (Syn.ProcChoice method left right), Just tyCon) ->
        Just <$> ((,,,tyCon) <$> desugarExpr method <*> desugarExpr left <*> desugarExpr right)
      _ -> pure Nothing
  pure
    ArrowEnv
      { arrowType = arrowTy,
        arrowUnitType = unitTy,
        arrowPairTyCon = pairTyCon,
        arrowArr = arr,
        arrowCompose = compose,
        arrowFirst = first,
        arrowApp = app,
        arrowLoop = loop,
        arrowChoice = choice,
        arrowOuterLocals = outer
      }

-- | The type @(left, right)@.
arrowPairType :: ArrowEnv -> TcType -> TcType -> TcType
arrowPairType env left right = TcTyCon (arrowPairTyCon env) [left, right]

-- | The type @a input output@.
arrowOfType :: ArrowEnv -> TcType -> TcType -> TcType
arrowOfType env input = Tc.mkAppTy (Tc.mkAppTy (arrowType env) input)

arrowPairValue :: ArrowEnv -> (Expr, TcType) -> (Expr, TcType) -> ValueM Expr
arrowPairValue env (left, leftType) (right, rightType) =
  recTupleValue (arrowPairType env leftType rightType) [leftType, rightType] [left, right]

arrowUnitValue :: ArrowEnv -> ValueM Expr
arrowUnitValue env = ExVar <$> recTupleConstructor (arrowUnitType env) 0

-- | Match a binder of a pair type. The function gets the binders of the
-- two fields and gives the body of the match.
arrowPairMatch :: ArrowEnv -> Binder -> (Text, TcType) -> (Text, TcType) -> TcType -> (Binder -> Binder -> ValueM Expr) -> ValueM Expr
arrowPairMatch env scrutinee (leftName, leftType) (rightName, rightType) resultType body = do
  let pairType = arrowPairType env leftType rightType
  constructor <- recTupleConstructor pairType 2
  pairType' <- convertCheckedType pairType
  resultType' <- convertCheckedType resultType
  left <- freshBinder leftName leftType
  right <- freshBinder rightName rightType
  caseBinder <- freshBinderFromType "_cmd_case" pairType'
  body' <- body left right
  pure (caseFromList (ExVar (binderName scrutinee)) (Just caseBinder) resultType' [Alt (AltData constructor) [] [left, right] body'])

-- | Apply a checked method to the types of one use.
arrowMethod :: Expr -> [TcType] -> ValueM Expr
arrowMethod method types = foldl ExTyApp method <$> mapM convertCheckedType types

-- | @arr f@ for @f :: input -> output@.
arrowArrValue :: ArrowEnv -> TcType -> TcType -> Expr -> ValueM Expr
arrowArrValue env input output function = do
  method <- arrowMethod (arrowArr env) [input, output]
  pure (ExApp method function)

-- | @left >>> right@ for @left :: a input middle@ and @right :: a middle output@.
arrowComposeValue :: ArrowEnv -> TcType -> TcType -> TcType -> Expr -> Expr -> ValueM Expr
arrowComposeValue env input middle output left right = do
  method <- arrowMethod (arrowCompose env) [input, middle, output]
  pure (ExApp (ExApp method left) right)

-- | @first arrow@ for @arrow :: a input output@ beside a value of the type
-- @other@.
arrowFirstValue :: ArrowEnv -> TcType -> TcType -> TcType -> Expr -> ValueM Expr
arrowFirstValue env input output other arrow = do
  method <- arrowMethod (arrowFirst env) [input, output, other]
  pure (ExApp method arrow)

-- | The variables of the command that are in scope, in the order of the
-- environment.
cmdVariables :: ArrowEnv -> ValueM [CmdVariable]
cmdVariables env = do
  locals <- gets vsLocals
  pure
    [ (key, nameText (binderName binder), ty)
    | (key, (binder, ty)) <- Map.toAscList locals,
      not (Set.member key (arrowOuterLocals env))
    ]

-- | Put variables of a command in scope for the code that makes the arrows
-- after their binder. That code is not in the scope of the binder itself.
-- Thus each function of the environment binds the variables again, and no
-- expression uses the binders that this function makes.
withCmdVariables :: [CmdVariable] -> ValueM a -> ValueM a
withCmdVariables specs action = do
  locals <- mapM (\(key, name, ty) -> (\binder -> (key, (binder, ty))) <$> freshBinder name ty) specs
  withLocals locals action

-- | The type of the environment: nested pairs that end in the unit type.
cmdEnvironmentType :: ArrowEnv -> [CmdVariable] -> TcType
cmdEnvironmentType env =
  foldr (\(_, _, ty) rest -> arrowPairType env ty rest) (arrowUnitType env)

-- | The type @(env, stk)@ of the input of the arrow of a command.
cmdInputType :: ArrowEnv -> [CmdVariable] -> TcType -> TcType
cmdInputType env variables = arrowPairType env (cmdEnvironmentType env variables)

-- | The environment value of the variables, from the binders in scope.
cmdEnvironmentValue :: ArrowEnv -> [CmdVariable] -> ValueM Expr
cmdEnvironmentValue env variables =
  case variables of
    [] -> arrowUnitValue env
    (key, name, ty) : rest -> do
      (binder, _) <- lookupLocal key name
      rest' <- cmdEnvironmentValue env rest
      arrowPairValue env (ExVar (binderName binder), ty) (rest', cmdEnvironmentType env rest)

-- | Bind the variables of an environment value for a body of the given
-- type.
withCmdEnvironment :: ArrowEnv -> [CmdVariable] -> Binder -> TcType -> ValueM Expr -> ValueM Expr
withCmdEnvironment env variables environment resultType body =
  case variables of
    [] -> body
    (key, name, ty) : rest ->
      arrowPairMatch env environment (name, ty) ("_cmd_env", cmdEnvironmentType env rest) resultType $ \binder restBinder ->
        withLocals [(key, (binder, ty))] (withCmdEnvironment env rest restBinder resultType body)

-- | The function @\(env, stk) -> body@ of the input of a command. The body
-- sees the variables of the environment, and it gets the binder of the
-- input and the binder of the stack.
cmdFunction :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> (Binder -> Binder -> ValueM Expr) -> ValueM Expr
cmdFunction env variables stackType resultType body = do
  let environmentType = cmdEnvironmentType env variables
  input <- freshBinder "_cmd_input" (arrowPairType env environmentType stackType)
  matched <-
    arrowPairMatch env input ("_cmd_env", environmentType) ("_cmd_stack", stackType) resultType $ \environment stack ->
      withCmdEnvironment env variables environment resultType (body input stack)
  pure (ExLam input matched)

-- | The checked types of a command.
cmdChecked :: Syn.Cmd -> ValueM (Syn.TcCmd, Syn.Cmd)
cmdChecked command =
  case command of
    Syn.CmdSourceSpan _ inner -> cmdChecked inner
    Syn.CmdTop _ inner -> cmdChecked inner
    Syn.CmdTc checked inner -> pure (checked, inner)
    _ -> failValue "arrow command does not have its checked types"

cmdResultType :: Syn.Cmd -> ValueM TcType
cmdResultType command = Syn.tcCmdResult . fst <$> cmdChecked command

-- | Desugar a command to an arrow of the type @a (env, stk) c@. The
-- environment has the variables of the command that are in scope.
desugarCmd :: ArrowEnv -> Syn.Cmd -> ValueM Expr
desugarCmd env command =
  case command of
    Syn.CmdSourceSpan _ inner -> desugarCmd env inner
    -- An operand of a control operator has the methods of its arrow type.
    Syn.CmdTop (Syn.TcCmdTop arrowTy methods eitherTyCon) inner -> do
      operandEnv <- arrowEnv (arrowOuterLocals env) arrowTy (arrowUnitType env) (arrowPairTyCon env) eitherTyCon methods
      desugarCmd operandEnv inner
    _ -> desugarCheckedCmd env command

desugarCheckedCmd :: ArrowEnv -> Syn.Cmd -> ValueM Expr
desugarCheckedCmd env command = do
  (Syn.TcCmd stackType resultType, inner) <- cmdChecked command
  variables <- cmdVariables env
  let inputType = cmdInputType env variables stackType
  case inner of
    Syn.CmdPar body -> desugarCmd env body
    -- > arr (\(env, _) -> argument) >>> arrow
    Syn.CmdArrApp arrow Syn.HsFirstOrderApp argument -> do
      argumentType <- requiredExprType argument
      function <- cmdFunction env variables stackType argumentType (\_ _ -> desugarExpr argument)
      argumentArrow <- arrowArrValue env inputType argumentType function
      arrow' <- desugarExpr arrow
      arrowComposeValue env inputType argumentType resultType argumentArrow arrow'
    -- > arr (\(env, _) -> (arrow, argument)) >>> app
    Syn.CmdArrApp arrow Syn.HsHigherOrderApp argument -> do
      app <- maybe (failValue "arrow application with -<< does not have its checked app method") pure (arrowApp env)
      argumentType <- requiredExprType argument
      let arrowValueType = arrowOfType env argumentType resultType
          pairType = arrowPairType env arrowValueType argumentType
      function <-
        cmdFunction env variables stackType pairType $ \_ _ -> do
          arrow' <- desugarExpr arrow
          argument' <- desugarExpr argument
          arrowPairValue env (arrow', arrowValueType) (argument', argumentType)
      pairArrow <- arrowArrValue env inputType pairType function
      app' <- arrowMethod app [argumentType, resultType]
      arrowComposeValue env inputType pairType resultType pairArrow app'
    Syn.CmdLet declarations body ->
      desugarCmdLet env variables stackType resultType declarations (desugarCmd env body)
    Syn.CmdDo statements -> desugarCmdStatements env resultType Nothing statements
    -- > arr (\input@(env, _) -> if condition then Left input else Right input) >>> (then' ||| else')
    Syn.CmdIf condition thenCommand elseCommand -> do
      thenCommand' <- desugarCmd env thenCommand
      elseCommand' <- desugarCmd env elseCommand
      (sumType, injections, branches) <- cmdChoice env resultType [(inputType, thenCommand'), (inputType, elseCommand')]
      (injectThen, injectElse) <-
        case injections of
          [injectThen, injectElse] -> pure (injectThen, injectElse)
          _ -> failValue "the choice of an if command does not have two branches"
      function <-
        cmdFunction env variables stackType sumType $ \input _ -> do
          condition' <- desugarExpr condition
          conditionType <- requiredExprType condition
          binder <- freshBinder "_if" conditionType
          sumType' <- convertCheckedType sumType
          trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
          falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
          thenInput <- injectThen (ExVar (binderName input))
          elseInput <- injectElse (ExVar (binderName input))
          pure (caseFromList condition' (Just binder) sumType' [Alt (AltData trueName) [] [] thenInput, Alt (AltData falseName) [] [] elseInput])
      choiceArrow <- arrowArrValue env inputType sumType function
      arrowComposeValue env inputType sumType resultType choiceArrow branches
    Syn.CmdCase scrutinee alternatives -> desugarCmdCase env variables stackType resultType scrutinee alternatives
    -- > arr (\(env, stk) -> (env, (argument, stk))) >>> inner'
    Syn.CmdApp body argument -> do
      argumentType <- requiredExprType argument
      let bodyStackType = arrowPairType env argumentType stackType
          bodyInputType = cmdInputType env variables bodyStackType
      function <-
        cmdFunction env variables stackType bodyInputType $ \_ stack -> do
          argument' <- desugarExpr argument
          environment <- cmdEnvironmentValue env variables
          bodyStack <- arrowPairValue env (argument', argumentType) (ExVar (binderName stack), stackType)
          arrowPairValue env (environment, cmdEnvironmentType env variables) (bodyStack, bodyStackType)
      pushArrow <- arrowArrValue env inputType bodyInputType function
      body' <- desugarCmd env body
      arrowComposeValue env inputType bodyInputType resultType pushArrow body'
    Syn.CmdLam patterns body -> desugarCmdLambda env variables stackType resultType patterns body
    -- The operator gets the arrow of each operand. Each operand has the
    -- environment of the command, so the operator gets that type.
    Syn.CmdInfix left operator right -> do
      operator' <- desugarExpr operator
      environmentType <- convertCheckedType (cmdEnvironmentType env variables)
      left' <- desugarCmd env left
      right' <- desugarCmd env right
      pure (ExApp (ExApp (ExTyApp operator' environmentType) left') right')
    unsupported -> failValue ("unsupported System FC arrow command: " <> take 80 (show unsupported))

-- | Desugar a command lambda. Each pattern takes one argument from the
-- stack:
--
-- > arr (\(env, (x, stk)) -> case x of pat -> (env', stk)) >>> body'
--
-- The environment @env'@ also has the variables of the pattern.
desugarCmdLambda :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> [Syn.Pattern] -> Syn.Cmd -> ValueM Expr
desugarCmdLambda env variables stackType resultType patterns body =
  case patterns of
    [] -> desugarCmd env body
    pattern' : rest -> do
      (argumentType, restType) <-
        case stackType of
          TcTyCon _ [argumentType, restType] -> pure (argumentType, restType)
          _ -> failValue ("command lambda does not have an argument on its stack: " <> show stackType)
      specs <- patternBinderSpecs pattern'
      withCmdVariables specs $ do
        variables' <- cmdVariables env
        let inputType = cmdInputType env variables stackType
            outputType = cmdInputType env variables' restType
        function <-
          cmdFunction env variables stackType outputType $ \_ stack ->
            arrowPairMatch env stack ("_cmd_argument", argumentType) ("_cmd_stack", restType) outputType $ \argument restStack ->
              desugarDoPattern outputType argument argumentType pattern' $ do
                environment <- cmdEnvironmentValue env variables'
                arrowPairValue env (environment, cmdEnvironmentType env variables') (ExVar (binderName restStack), restType)
        bindArrow <- arrowArrValue env inputType outputType function
        rest' <- desugarCmdLambda env variables' restType resultType rest body
        arrowComposeValue env inputType outputType resultType bindArrow rest'

-- | Join the arrows of the branches of a choice. Each branch has the type
-- of its input and its arrow. The result has the type of the input of the
-- joined arrow, the function that sends an input to each branch, and the
-- joined arrow:
--
-- > branch1 ||| (branch2 ||| branch3)
--
-- The input of that arrow has the type @Either input1 (Either input2 input3)@.
cmdChoice :: ArrowEnv -> TcType -> [(TcType, Expr)] -> ValueM (TcType, [Expr -> ValueM Expr], Expr)
cmdChoice env resultType branches =
  case branches of
    [] -> failValue "the choice of an arrow command has no branch"
    [(inputType, arrow)] -> pure (inputType, [pure], arrow)
    (inputType, arrow) : rest -> do
      (method, left, right, eitherTyCon) <-
        maybe (failValue "arrow command with a choice does not have its checked choice method") pure (arrowChoice env)
      (restType, restInjections, restArrow) <- cmdChoice env resultType rest
      method' <- arrowMethod method [inputType, restType, resultType]
      left' <- arrowMethod left [inputType, restType]
      right' <- arrowMethod right [inputType, restType]
      pure
        ( TcTyCon eitherTyCon [inputType, restType],
          (pure . ExApp left') : map (\inject value -> ExApp right' <$> inject value) restInjections,
          ExApp (ExApp method' arrow) restArrow
        )

-- | Desugar a case command as
--
-- > arr (\(env, stk) -> case scrutinee of pat1 -> In1 (env1, stk); ..) >>> (cmd1 ||| ..)
--
-- Each command of the alternatives is one branch. The variables of the
-- pattern, of the guards, and of the local declarations of a branch are
-- in its environment. The function @In@ of a branch makes the value of
-- the type @Either@ that selects the branch.
--
-- The match compiler makes the case expression. In the alternatives that
-- it gets, a variable stands for each command. See 'vsCmdBranches'.
desugarCmdCase :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> Syn.Expr -> [Syn.CaseAlt Syn.Cmd] -> ValueM Expr
desugarCmdCase env variables stackType resultType scrutinee alternatives = do
  results <- mapM alternativeBranches alternatives
  let alternatives' = map fst results
      leaves = concatMap snd results
      inputType = cmdInputType env variables stackType
  case leaves of
    -- With no command, the case expression gives the result.
    [] -> do
      function <- cmdFunction env variables stackType resultType (\_ _ -> desugarCase resultType scrutinee alternatives')
      arrowArrValue env inputType resultType function
    _ -> do
      branches <-
        mapM
          ( \(key, specs, command) ->
              withCmdVariables specs $ do
                branchVariables <- cmdVariables env
                command' <- desugarCmd env command
                pure (key, branchVariables, command')
          )
          leaves
      (sumType, injections, joined) <-
        cmdChoice env resultType [(cmdInputType env branchVariables stackType, command') | (_, branchVariables, command') <- branches]
      function <-
        cmdFunction env variables stackType sumType $ \_ stack -> do
          let branchValue (_, branchVariables, _) inject = do
                environment <- cmdEnvironmentValue env branchVariables
                input <- arrowPairValue env (environment, cmdEnvironmentType env branchVariables) (ExVar (binderName stack), stackType)
                inject input
              additions = Map.fromList [(key, (sumType, branchValue entry inject)) | (entry@(key, _, _), inject) <- zip branches injections]
          previous <- gets vsCmdBranches
          modify' (\state -> state {vsCmdBranches = Map.union additions previous})
          body <- desugarCase sumType scrutinee alternatives'
          modify' (\state -> state {vsCmdBranches = previous})
          pure body
      choiceArrow <- arrowArrValue env inputType sumType function
      arrowComposeValue env inputType sumType resultType choiceArrow joined
  where
    alternativeBranches (Syn.CaseAlt annotations pattern' rhs) = do
      patternSpecs <- patternBinderSpecs pattern'
      (rhs', leaves) <-
        case rhs of
          Syn.UnguardedRhs span' infos command maybeDecls -> do
            declSpecs <- maybe (pure []) localDeclSpecs maybeDecls
            (placeholder, leaf) <- branch (patternSpecs <> declSpecs) command
            pure (Syn.UnguardedRhs span' infos placeholder maybeDecls, [leaf])
          Syn.GuardedRhss span' infos guardedRhss maybeDecls -> do
            declSpecs <- maybe (pure []) localDeclSpecs maybeDecls
            guarded <-
              mapM
                ( \guardedRhs -> do
                    guardSpecs <- concat <$> mapM guardQualifierSpecs (Syn.guardedRhsGuards guardedRhs)
                    (placeholder, leaf) <- branch (patternSpecs <> declSpecs <> guardSpecs) (Syn.guardedRhsBody guardedRhs)
                    pure (guardedRhs {Syn.guardedRhsBody = placeholder}, leaf)
                )
                guardedRhss
            pure (Syn.GuardedRhss span' infos (map fst guarded) maybeDecls, map snd guarded)
      pure (Syn.CaseAlt annotations pattern' rhs', leaves)
    branch specs command = do
      Unique unique <- freshUnique
      let key = cmdBranchPrefix <> T.pack (show unique)
      pure (Syn.EVar (Syn.Name Nothing Syn.NameVarId key noSourceSpan Nothing Nothing Nothing), (key, specs, command))
    guardQualifierSpecs qualifier =
      case qualifier of
        Syn.GuardSourceSpan _ inner -> guardQualifierSpecs inner
        Syn.GuardExpr _ -> pure []
        Syn.GuardPat pattern' _ -> patternBinderSpecs pattern'
        Syn.GuardLet declarations -> localDeclSpecs declarations

-- | The prefix of the name of a variable that stands for the command of a
-- branch of a case command. A source name cannot start with this prefix.
cmdBranchPrefix :: Text
cmdBranchPrefix = "$cmd_branch$"

-- | The key of the branch of a case command, when a name stands for one.
cmdBranchKey :: Syn.Name -> Maybe Text
cmdBranchKey name
  | isNothing (Syn.nameResolution name), cmdBranchPrefix `T.isPrefixOf` Syn.nameText name = Just (Syn.nameText name)
  | otherwise = Nothing

-- | The variables that local declarations bind.
localDeclSpecs :: [Syn.Decl] -> ValueM [CmdVariable]
localDeclSpecs declarations = do
  groups <- groupLocalValues declarations
  concat <$> mapM localGroupSpecs groups
  where
    localGroupSpecs group =
      case group of
        LocalNamedGroup named -> pure [(groupKey named, groupName named, groupType named)]
        LocalForcedGroup named _ -> pure [(groupKey named, groupName named, groupType named)]
        LocalPatternGroup pattern' _ _ _ -> patternBinderSchemes pattern'
        LocalImplicitParamGroup {} -> pure []

-- | Desugar local declarations before a command as
--
-- > arr (\(env, stk) -> let decls in (env', stk)) >>> rest
--
-- where @env'@ also has the variables of the declarations.
desugarCmdLet :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> [Syn.Decl] -> ValueM Expr -> ValueM Expr
desugarCmdLet env variables stackType resultType declarations rest = do
  specs <- localDeclSpecs declarations
  withCmdVariables specs $ do
    variables' <- cmdVariables env
    let inputType = cmdInputType env variables stackType
        outputType = cmdInputType env variables' stackType
    function <-
      cmdFunction env variables stackType outputType $ \_ stack ->
        desugarLocalDecls declarations (pure outputType) $ do
          environment <- cmdEnvironmentValue env variables'
          arrowPairValue env (environment, cmdEnvironmentType env variables') (ExVar (binderName stack), stackType)
    bindArrow <- arrowArrValue env inputType outputType function
    rest' <- rest
    arrowComposeValue env inputType outputType resultType bindArrow rest'

-- | Desugar the statements of a do command. The stack of a do command is
-- empty.
--
-- Without an end, the last statement gives the result. With an end, the
-- end gives the arrow that comes after the last statement. Its input has
-- the environment of that point. A @rec@ statement uses the end.
desugarCmdStatements :: ArrowEnv -> TcType -> Maybe (ValueM Expr) -> [Syn.DoStmt Syn.Cmd] -> ValueM Expr
desugarCmdStatements env resultType end statements =
  case (statements, end) of
    ([], Just finish) -> finish
    ([], Nothing) -> failValue "do command has no statements"
    ([statement], Nothing) ->
      case peelDoStatement statement of
        Syn.DoExpr _ body -> desugarCmd env body
        other -> failValue ("invalid final statement of a do command: " <> take 80 (show other))
    (statement : rest, _) -> do
      let continue = desugarCmdStatements env resultType end rest
      case peelDoStatement statement of
        Syn.DoLetDecls declarations -> do
          variables <- cmdVariables env
          desugarCmdLet env variables (arrowUnitType env) resultType declarations continue
        Syn.DoExpr _ body -> desugarCmdBind env resultType Nothing body continue
        Syn.DoBind _ pattern' body -> desugarCmdBind env resultType (Just pattern') body continue
        Syn.DoRecStmt _ _ inner -> desugarCmdRec env resultType inner continue
        other -> failValue ("unsupported statement of a do command: " <> take 80 (show other))

-- | Desugar a @rec@ statement of a do command as
--
-- > loop (arr (\((env, ()), ~knot) -> (env', ())) >>> stmts' >>> arr (\input@(env', ()) -> (input, knot))) >>> rest
--
-- The environment @env'@ also has the variables of the group. The value
-- @knot@ has the variables of the group. The @loop@ method gives the knot
-- of the end back to the start. The first arrow takes each variable from
-- the knot through a lazy binding, so it does not force the knot.
desugarCmdRec :: ArrowEnv -> TcType -> [Syn.DoStmt Syn.Cmd] -> ValueM Expr -> ValueM Expr
desugarCmdRec env resultType inner rest = do
  loop <- maybe (failValue "rec statement of a do command does not have its checked loop method") pure (arrowLoop env)
  variables <- cmdVariables env
  specs <- List.nubBy (\(left, _, _) (right, _, _) -> left == right) <$> cmdRecSpecs inner
  let unitType = arrowUnitType env
      environmentType = cmdEnvironmentType env variables
      inputType = cmdInputType env variables unitType
      groupKeys = Set.fromList [key | (key, _, _) <- specs]
  withCmdVariables specs $ do
    groupVariables <- cmdVariables env
    let knotVariables = [variable | variable@(key, _, _) <- groupVariables, Set.member key groupKeys]
        knotType = cmdEnvironmentType env knotVariables
        groupInput = cmdInputType env groupVariables unitType
        loopInput = arrowPairType env inputType knotType
        loopOutput = arrowPairType env groupInput knotType
        groupInputValue = do
          environment <- cmdEnvironmentValue env groupVariables
          unit <- arrowUnitValue env
          arrowPairValue env (environment, cmdEnvironmentType env groupVariables) (unit, unitType)
    entry <- do
      loopBinder <- freshBinder "_rec_input" loopInput
      matched <-
        arrowPairMatch env loopBinder ("_cmd_input", inputType) ("_rec_knot", knotType) groupInput $ \input knot ->
          arrowPairMatch env input ("_cmd_env", environmentType) ("_cmd_stack", unitType) groupInput $ \environment _ ->
            withCmdEnvironment env variables environment groupInput $ do
              (binds, locals) <- cmdKnotSelections env knot knotVariables
              value <- withLocals locals groupInputValue
              pure (foldr ExLet value binds)
      pure (ExLam loopBinder matched)
    entryArrow <- arrowArrValue env loopInput groupInput entry
    let finish = do
          function <-
            cmdFunction env groupVariables unitType loopOutput $ \input _ -> do
              knot <- cmdEnvironmentValue env knotVariables
              arrowPairValue env (ExVar (binderName input), groupInput) (knot, knotType)
          arrowArrValue env groupInput loopOutput function
    body <- desugarCmdStatements env loopOutput (Just finish) inner
    looped <- arrowComposeValue env loopInput groupInput loopOutput entryArrow body
    loop' <- arrowMethod loop [inputType, groupInput, knotType]
    rest' <- rest
    arrowComposeValue env inputType groupInput resultType (ExApp loop' looped) rest'

-- | The variables that the statements of a @rec@ statement bind.
cmdRecSpecs :: [Syn.DoStmt Syn.Cmd] -> ValueM [CmdVariable]
cmdRecSpecs statements = concat <$> mapM statementSpecs statements
  where
    statementSpecs statement =
      case peelDoStatement statement of
        Syn.DoBind _ pattern' _ -> patternBinderSpecs pattern'
        Syn.DoLetDecls declarations -> localDeclSpecs declarations
        Syn.DoRecStmt _ _ inner -> cmdRecSpecs inner
        _ -> pure []

-- | Bind each variable of a knot lazily to its field of the knot value.
-- The knot value has the type of an environment of the variables.
cmdKnotSelections :: ArrowEnv -> Binder -> [CmdVariable] -> ValueM ([Bind], [(Entity, (Binder, TcType))])
cmdKnotSelections env knot variables =
  case variables of
    [] -> pure ([], [])
    (key, name, ty) : rest -> do
      let restType = cmdEnvironmentType env rest
          select resultType field = arrowPairMatch env knot (name, ty) ("_rec_knot", restType) resultType (\value restKnot -> pure (ExVar (binderName (field value restKnot))))
      variable <- freshBinder name ty
      restKnot <- freshBinder "_rec_knot" restType
      variableValue <- select ty const
      restValue <- select restType (\_ second -> second)
      (binds, locals) <- cmdKnotSelections env restKnot rest
      pure (Bind variable variableValue : Bind restKnot restValue : binds, (key, (variable, ty)) : locals)

-- | Desugar a bind statement or an expression statement of a do command as
--
-- > arr (\input@(env, ()) -> (input, env))
-- >   >>> first cmd'
-- >   >>> arr (\(value, env) -> case value of pat -> (env', ()))
-- >   >>> rest
--
-- The first arrow keeps a copy of the environment beside the input of the
-- command. The third arrow binds the pattern and makes the environment
-- @env'@, which also has the variables of the pattern.
desugarCmdBind :: ArrowEnv -> TcType -> Maybe Syn.Pattern -> Syn.Cmd -> ValueM Expr -> ValueM Expr
desugarCmdBind env resultType pattern' body rest = do
  variables <- cmdVariables env
  itemType <- cmdResultType body
  let unitType = arrowUnitType env
      environmentType = cmdEnvironmentType env variables
      inputType = cmdInputType env variables unitType
      keptType = arrowPairType env inputType environmentType
      boundType = arrowPairType env itemType environmentType
  keep <- do
    input <- freshBinder "_cmd_input" inputType
    matched <-
      arrowPairMatch env input ("_cmd_env", environmentType) ("_cmd_stack", unitType) keptType $ \environment _ ->
        arrowPairValue env (ExVar (binderName input), inputType) (ExVar (binderName environment), environmentType)
    pure (ExLam input matched)
  keepArrow <- arrowArrValue env inputType keptType keep
  body' <- desugarCmd env body
  bodyArrow <- arrowFirstValue env inputType itemType environmentType body'
  specs <- maybe (pure []) patternBinderSpecs pattern'
  withCmdVariables specs $ do
    variables' <- cmdVariables env
    let outputType = cmdInputType env variables' unitType
    bind <- do
      bound <- freshBinder "_cmd_bound" boundType
      matched <-
        arrowPairMatch env bound ("_cmd_value", itemType) ("_cmd_env", environmentType) outputType $ \value environment ->
          withCmdEnvironment env variables environment outputType $ do
            let output = do
                  environment' <- cmdEnvironmentValue env variables'
                  unit <- arrowUnitValue env
                  arrowPairValue env (environment', cmdEnvironmentType env variables') (unit, unitType)
            case pattern' of
              Just bindPattern -> desugarDoPattern outputType value itemType bindPattern output
              Nothing -> output
      pure (ExLam bound matched)
    bindArrow <- arrowArrValue env boundType outputType bind
    rest' <- rest
    afterBody <- arrowComposeValue env boundType outputType resultType bindArrow rest'
    afterKeep <- arrowComposeValue env keptType boundType resultType bodyArrow afterBody
    arrowComposeValue env inputType keptType resultType keepArrow afterKeep

-- | Desugar the statements of a @do@ block whose type the type checker
-- annotated on the block. The type of the block is the type of every
-- statement suffix, so a @let@ statement takes it as the type of its body.
-- Inferring that type from the final statement instead would look up locals
-- that later statements bind and that are not in scope yet.
desugarDo :: TcType -> [Syn.DoStmt Syn.Expr] -> ValueM Expr
desugarDo resultType = desugarDoStatements resultType Nothing

-- | Desugar do statements. When the end is given, the statements are the
-- body of a recursive group and the end follows the last statement.
desugarDoStatements :: TcType -> Maybe (ValueM Expr) -> [Syn.DoStmt Syn.Expr] -> ValueM Expr
desugarDoStatements resultType end statements =
  case (statements, end) of
    ([], Just finish) -> finish
    ([], Nothing) -> failValue "do block has no statements"
    ([statement], Nothing) ->
      case peelDoStatement statement of
        Syn.DoExpr _ body -> desugarExpr body
        other -> failValue ("invalid final do statement: " <> take 80 (show other))
    (statement : rest, _) ->
      case peelDoStatement statement of
        Syn.DoLetDecls declarations -> do
          desugarLocalDecls declarations (pure resultType) continue
        Syn.DoBind methods pattern' action -> do
          Syn.DoBindMethods methodName failName <- maybe (failValue "bind statement has no checked >>= method") pure methods
          annotation <- requiredSyntaxAnnotation methodName
          bind <- desugarCastMethod methodName
          action' <- desugarExpr action
          failure <- doBindFailure statement pattern' failName
          continuation <- desugarDoPatternContinuation methodName annotation pattern' failure continue
          pure (ExApp (ExApp bind action') continuation)
        Syn.DoExpr maybeMethod action -> do
          methodName <- maybe (failValue "expression statement has no checked >> method") pure maybeMethod
          method <- desugarCastMethod methodName
          action' <- desugarExpr action
          ExApp (ExApp method action') <$> continue
        Syn.DoRecStmt _ methods inner -> desugarRecStmt statement methods inner continue
        Syn.DoSourceSpan {} -> failValue "do statement keeps an annotation after peeling"
        Syn.DoRecKnot {} -> failValue "do statement keeps an annotation after peeling"
      where
        continue = desugarDoStatements resultType end rest

-- | The continuation of a bind statement. The failure expression, when the
-- type checker gives one, is the default alternative of the pattern match.
--
-- The lambda binder has the argument type of the continuation that the
-- method takes. The type checker can put a cast before the pattern, for
-- example when a given equality changes the type of the bound value. Then
-- the pattern type is the cast target. The pattern type is also not always
-- the type of the value: in @~P{ f = x } <- m@ with a record pattern
-- synonym @P@, the lazy pattern has the type of the builder of @P@.
desugarDoPatternContinuation :: Syn.Name -> TcAnnotation -> Syn.Pattern -> Maybe Expr -> ValueM Expr -> ValueM Expr
desugarDoPatternContinuation methodName annotation pattern' failure rest = do
  ty <- doBindArgumentType methodName annotation
  binder <- freshPatternBinder pattern' ty
  locals <- directPatternBindings pattern' binder ty
  case locals of
    Just bindings -> ExLam binder <$> withLocals bindings rest
    Nothing -> do
      resultType <- doBindResultType annotation
      body <- desugarPatternWithFailure resultType binder ty pattern' rest failure
      pure (ExLam binder body)

-- | The call of @fail@ that a bind statement makes when its pattern does
-- not match, when the type checker kept the method. The message has the
-- text and the span of GHC 9.2 and later: the span of the pattern, or else
-- the span of the statement.
doBindFailure :: Syn.DoStmt Syn.Expr -> Syn.Pattern -> Maybe Syn.Name -> ValueM (Maybe Expr)
doBindFailure statement pattern' failName =
  case failName of
    Just name
      | Just _ <- nameAnnotation name,
        Just _ <- syntaxResolved name -> do
          method' <- desugarCastMethod name
          location <- renderSpan (patternSourceSpan pattern' <|> doStmtSourceSpan statement)
          message <- desugarStringValue ("Pattern match failure in 'do' block" <> maybe "" (" at " <>) location)
          pure (Just (ExApp method' message))
    _ -> pure Nothing

patternSourceSpan :: Syn.Pattern -> Maybe Syn.SourceSpan
patternSourceSpan pattern' =
  case pattern' of
    Syn.PSourceSpan span' _ -> Syn.knownSourceSpan span'
    _ -> Nothing

doStmtSourceSpan :: Syn.DoStmt body -> Maybe Syn.SourceSpan
doStmtSourceSpan statement =
  case statement of
    Syn.DoSourceSpan annotation inner -> Syn.knownSourceSpan annotation <|> doStmtSourceSpan inner
    Syn.DoRecKnot _ inner -> doStmtSourceSpan inner
    _ -> Nothing

-- | A span as GHC prints it: @file:line:col-col@ on one line, and
-- @file:(line,col)-(line,col)@ otherwise. The end column of a span is the
-- column after the last character, but GHC prints the column of the last
-- character.
renderSpan :: Maybe Syn.SourceSpan -> ValueM (Maybe Text)
renderSpan span' = do
  source <- gets vsModuleSource
  pure (renderLocation <$> (span' >>= spanLocation source))

renderLocation :: Source.SourceLocation -> Text
renderLocation (Source.SourceLocation file startLine startCol endLine endCol) =
  file <> ":" <> position
  where
    showText :: Int -> Text
    showText = T.pack . show
    lastCol = if endCol == 0 then endCol else endCol - 1
    position
      | startLine == endLine && endCol - startCol <= 1 = showText startLine <> ":" <> showText startCol
      | startLine == endLine = showText startLine <> ":" <> showText startCol <> "-" <> showText lastCol
      | otherwise = "(" <> showText startLine <> "," <> showText startCol <> ")-(" <> showText endLine <> "," <> showText lastCol <> ")"

-- | Desugar a @rec@ statement as
--
-- > mfix (\knot -> let vs = knot in do { stmts; return vs }) >>= \result -> let vs = result in rest
--
-- where @vs@ are the knot variables in the order of 'recStmtBinderNames'.
-- The knot variables are all the group variables, but a
-- 'RecKnotVariables' annotation can give fewer.
-- The type checker gives the checked methods and a tuple annotation, see
-- 'inferRecStmt'. The variables come out of the tuple through lazy
-- bindings, so the knot is not forced before a variable is used. A let
-- statement can generalize a variable. Then @return vs@ applies it to the
-- types and the evidence of its knot occurrence.
desugarRecStmt :: Syn.DoStmt Syn.Expr -> Maybe Syn.DoRecMethods -> [Syn.DoStmt Syn.Expr] -> ValueM Expr -> ValueM Expr
desugarRecStmt statement methods inner rest = do
  let (maybeTuple, knotOccurrences) = recStmtAnnotations statement
  tupleAnnotation <- maybe (failValue "rec statement has no checked tuple annotation") pure maybeTuple
  Syn.DoRecMethods mfixName returnName bindName <- maybe (failValue "rec statement has no checked methods") pure methods
  mfix <- desugarCastMethod mfixName
  returnMethod <- desugarCastMethod returnName
  bind <- desugarCastMethod bindName
  innerType <-
    case tcAnnTermArgTypes tupleAnnotation of
      [ty] -> pure ty
      _ -> failValue "rec statement tuple annotation has no block type"
  let tupleType = tcAnnType tupleAnnotation
      binderTypes = tcAnnTypeArgs tupleAnnotation
  groupKeys <- mapM requiredBinderKey (recStmtBinderNames inner)
  let keys = maybe groupKeys (\knotKeys -> filter (`Set.member` knotKeys) groupKeys) (recStmtKnotVariables statement)
  unless (length keys == length binderTypes) $
    failValue ("rec statement has " <> show (length keys) <> " variables and " <> show (length binderTypes) <> " types")
  let variables = zip keys binderTypes
      finish = do
        locals <- gets vsLocals
        values <-
          mapM
            ( \(key, _) -> case Map.lookup key locals of
                Just (binder, _) -> case lookup key knotOccurrences of
                  Nothing -> pure (ExVar (binderName binder))
                  Just annotation -> do
                    types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
                    evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
                    desugarTermReference (binderName binder) types evidence (seqTermArgumentTypes annotation)
                Nothing -> failValue ("rec statement variable is not in scope: " <> show key)
            )
            variables
        tuple <- recTupleValue tupleType binderTypes values
        pure (ExApp returnMethod tuple)
  knot <- freshBinder "_rec_knot" tupleType
  (knotBinds, knotLocals) <- recTupleSelections knot tupleType variables
  body <- withLocals knotLocals (desugarDoStatements innerType (Just finish) inner)
  result <- freshBinder "_rec_result" tupleType
  (resultBinds, resultLocals) <- recTupleSelections result tupleType variables
  continuation <- withLocals resultLocals rest
  let knotFunction = ExLam knot (foldr ExLet body knotBinds)
      resultFunction = ExLam result (foldr ExLet continuation resultBinds)
  pure (ExApp (ExApp bind (ExApp mfix knotFunction)) resultFunction)

-- | The tuple annotation of a @rec@ statement, and the knot occurrence of
-- each generalized group variable.
recStmtAnnotations :: Syn.DoStmt Syn.Expr -> (Maybe TcAnnotation, [(Entity, TcAnnotation)])
recStmtAnnotations statement =
  case Syn.peelDoStmtSourceSpan statement of
    Syn.DoRecStmt (Just checked) _ _ ->
      (Just (toTcAnnotation (tcRecTuple checked)), [(key, toTcAnnotation occurrence) | (key, occurrence) <- tcRecKnotOccurrences checked])
    _ -> (Nothing, [])

-- | The knot variables that a 'RecKnotVariables' annotation of a @rec@
-- statement gives.
recStmtKnotVariables :: Syn.DoStmt Syn.Expr -> Maybe (Set.Set Entity)
recStmtKnotVariables statement =
  case statement of
    Syn.DoRecKnot (RecKnotVariables variables) _ -> Just variables
    Syn.DoSourceSpan _ inner -> recStmtKnotVariables inner
    _ -> Nothing

-- | Bind each group variable lazily to its field of a knot value. A group
-- with one variable binds the variable to the knot value itself.
recTupleSelections :: Binder -> TcType -> [(Entity, TcType)] -> ValueM ([Bind], [(Entity, (Binder, TcType))])
recTupleSelections knot tupleType variables =
  case variables of
    [(key, ty)] -> pure ([], [(key, (knot, ty))])
    _ -> do
      constructor <- recTupleConstructor tupleType (length variables)
      tupleType' <- convertCheckedType tupleType
      fields <- mapM (freshBinder "_rec_field" . snd) variables
      selections <-
        mapM
          ( \((key, ty), field) -> do
              variable <- freshBinder "_rec_var" ty
              caseBinder <- freshBinderFromType "_rec_case" tupleType'
              let selection = caseFromList (ExVar (binderName knot)) (Just caseBinder) (binderType field) [Alt (AltData constructor) [] fields (ExVar (binderName field))]
              pure (Bind variable selection, (key, (variable, ty)))
          )
          (zip variables fields)
      pure (map fst selections, map snd selections)

-- | The tuple of the group variables. A group with one variable uses the
-- variable itself.
recTupleValue :: TcType -> [TcType] -> [Expr] -> ValueM Expr
recTupleValue tupleType types values =
  case values of
    [value] -> pure value
    _ -> do
      constructor <- recTupleConstructor tupleType (length values)
      converted <- mapM convertCheckedType types
      pure (foldl ExApp (foldl ExTyApp (ExVar constructor) converted) values)

recTupleConstructor :: TcType -> Int -> ValueM Name
recTupleConstructor tupleType arity =
  case tupleType of
    TcTyCon tyCon _ ->
      pure (Name (tupleConstructorText Syn.Boxed arity) SortDataConstructor (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)))
    _ -> failValue ("rec statement tuple has an invalid type: " <> show tupleType)

desugarDoPattern :: TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> ValueM Expr
desugarDoPattern resultType binder ty pattern' success =
  desugarPatternWithFailure resultType binder ty pattern' success Nothing

-- | Match the right-hand side of a pattern binding. A failed match raises
-- 'PatternMatchFail' with the span of the binding, as in GHC.
desugarBindingPattern :: Maybe Syn.SourceSpan -> TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> ValueM Expr
desugarBindingPattern span' resultType binder ty pattern' success = do
  failure <- withMatchContext "pattern binding" span' (takeMatchFallback resultType)
  desugarPatternWithFailure resultType binder ty pattern' success failure

-- | The span of a pattern binding: from its pattern to its right-hand side.
patternBindingSpan :: Syn.Pattern -> Syn.Rhs Syn.Expr -> Maybe Syn.SourceSpan
patternBindingSpan pattern' rhs =
  coveringSpan (mapMaybe Syn.knownSourceSpan (patternSpans pattern' <> [rhsSourceSpan rhs]))
  where
    patternSpans current =
      case current of
        Syn.PSourceSpan span' _ -> [span']
        Syn.PTc _ inner -> patternSpans inner
        Syn.PParen inner -> patternSpans inner
        Syn.PStrict inner -> patternSpans inner
        _ -> []

-- | The span from the first start to the last end of the spans.
coveringSpan :: [Syn.SourceSpan] -> Maybe Syn.SourceSpan
coveringSpan spans =
  case spans of
    [] -> Nothing
    _ ->
      Just
        ( mergeSourceSpans
            (minimumBy (comparing sourceSpanStartOffset) spans)
            (maximumBy (comparing sourceSpanEndOffset) spans)
        )

-- | Give a match context to the next match that the action starts. The
-- context is the location, a @|@, and the kind of the match, as the
-- run-time error functions of GHC take it.
withMatchContext :: Text -> Maybe Syn.SourceSpan -> ValueM a -> ValueM a
withMatchContext detail span' action = do
  previous <- gets vsMatchContext
  location <- renderSpan span'
  modify' $ \state -> state {vsMatchContext = Just (fromMaybe "<unknown>" location <> "|" <> detail)}
  result <- action
  modify' $ \state -> state {vsMatchContext = previous}
  pure result

-- | Give a match context with the span of the current expression.
withExprMatchContext :: Text -> ValueM a -> ValueM a
withExprMatchContext detail action = do
  span' <- gets vsExprSpan
  withMatchContext detail span' action

-- | Give the context of the equations of a function. The span goes from
-- the first equation to the last equation.
withFunctionMatchContext :: Text -> [Syn.Match] -> ValueM a -> ValueM a
withFunctionMatchContext name matches =
  withMatchContext ("function " <> name) (coveringSpan (mapMaybe (Syn.knownSourceSpan . Syn.matchSourceSpan) matches))

-- | Record the span of the current expression for the action.
withExprSpan :: Maybe Syn.SourceSpan -> ValueM a -> ValueM a
withExprSpan Nothing action = action
withExprSpan span' action = do
  previous <- gets vsExprSpan
  modify' $ \state -> state {vsExprSpan = span'}
  result <- action
  modify' $ \state -> state {vsExprSpan = previous}
  pure result

-- | Put an expression box on the desugared expression of a span, with
-- @--coverage@. A span directly around a different span gets no box of
-- its own: the inner span gets the box, as a parenthesis does in GHC.
expressionBox :: Syn.SourceSpan -> Syn.Expr -> Expr -> ValueM Expr
expressionBox span' inner desugared
  | spannedDirectly inner = pure desugared
  | otherwise = tickExpr (Syn.knownSourceSpan span') (ExpBox False) desugared
  where
    spannedDirectly expression =
      case expression of
        Syn.ESourceSpan {} -> True
        Syn.EParen next -> spannedDirectly next
        Syn.ETc _ next -> spannedDirectly next
        _ -> False

-- | Count each evaluation of an expression in a new box, with
-- @--coverage@. The box of a function counts the calls: the tick goes
-- below the lambdas. A span that 'Nothing' or the module does not know
-- gets no box.
tickExpr :: Maybe Syn.SourceSpan -> BoxLabel -> Expr -> ValueM Expr
tickExpr maybeSpan label expression = do
  tick <- newTick maybeSpan label
  pure (maybe expression (`underLambdas` expression) tick)
  where
    underLambdas tick expr =
      case expr of
        ExLam binder body -> ExLam binder (underLambdas tick body)
        ExTyLam binder body -> ExTyLam binder (underLambdas tick body)
        _ -> withTick tick expr

-- | Evaluate the tick, then the expression.
withTick :: Expr -> Expr -> Expr
withTick tick expression = ExCase tick Nothing (Alt AltDefault [] [] expression :| [])

-- | A new box and the tick call that counts it, with @--coverage@. The
-- hash and the count of the call are 0 here. 'finishCoverage' gives them
-- their values when the module is complete.
newTick :: Maybe Syn.SourceSpan -> BoxLabel -> ValueM (Maybe Expr)
newTick maybeSpan label = do
  coverage <- gets vsCoverage
  source <- gets vsModuleSource
  case (coverage, maybeSpan >>= spanLocation source) of
    (Just state, Just (Source.SourceLocation _ startLine startColumn endLine endColumn))
      | coverageActive state -> do
          let index = coverageCount state
              box =
                CoverageBox
                  { boxStartLine = startLine,
                    boxStartColumn = startColumn,
                    boxEndLine = endLine,
                    -- The end column of a span is the column after the
                    -- part. The end column of a box is the last column of
                    -- the part.
                    boxEndColumn = max 1 (endColumn - 1),
                    boxLabel = label
                  }
          modify' $ \current -> current {vsCoverage = Just state {coverageBoxesRev = box : coverageBoxesRev state, coverageCount = index + 1}}
          package <- gets (cePrimPackage . vsConvertEnv)
          kinds <- valueKinds
          addrRepresentation <- convertRuntimeRep (addrRep kinds)
          intRepresentation <- convertRuntimeRep (intRep kinds)
          let primType name = TcTyCon (mkTyConWithOrigin package "GHC.Prim" name 0) []
              intType = primType "Int#"
          callType <- convertCheckedType (TcFunTy (primType "Addr#") (TcFunTy intType (TcFunTy intType (TcFunTy intType intType))))
          addrType <- convertCheckedType (primType "Addr#")
          intType' <- convertCheckedType intType
          let name = Name tickPrimitive SortValue (OriginTop package "GHC.Prim")
              moduleName' = BS.pack (map (fromIntegral . fromEnum) (T.unpack (coverageModule state)))
              int value = ExLit (LitInt intRepresentation value) intType'
          pure (Just (ExForeignCall (ForeignCall name Prim [] callType) [] [ExLit (LitAddr addrRepresentation moduleName') addrType, int 0, int 0, int (toInteger index)]))
    _ -> pure Nothing

-- | Make no boxes in the action.
withoutCoverage :: ValueM a -> ValueM a
withoutCoverage action = do
  previous <- gets vsCoverage
  case previous of
    Nothing -> action
    Just state -> do
      modify' $ \current -> current {vsCoverage = Just state {coverageActive = False}}
      result <- action
      modify' $ \current -> current {vsCoverage = (\now -> now {coverageActive = coverageActive state}) <$> vsCoverage current}
      pure result

-- | The two boxes of a Boolean test: one counts the results 'True', and
-- one counts the results 'False'. A test that is the name @otherwise@ or
-- the constructor 'True' cannot give 'False', so it gets no boxes. The
-- boxes have the given span, or else the span of the condition.
binaryTicks :: CondBox -> Maybe Syn.SourceSpan -> Syn.Expr -> ValueM (Expr -> Expr, Expr -> Expr)
binaryTicks kind given condition
  | alwaysTrue condition = pure (id, id)
  | otherwise = do
      let span' = (given >>= Syn.knownSourceSpan) <|> exprSourceSpan condition
      onTrue <- newTick span' (BinBox kind True)
      onFalse <- newTick span' (BinBox kind False)
      pure (maybe id withTick onTrue, maybe id withTick onFalse)
  where
    alwaysTrue expression =
      case expression of
        Syn.ESourceSpan _ inner -> alwaysTrue inner
        Syn.EParen inner -> alwaysTrue inner
        Syn.ETc _ inner -> alwaysTrue inner
        Syn.EVar name -> Syn.nameText name `elem` ["otherwise", "True"]
        _ -> False

-- | The span of an expression: the first span around it. An operator
-- application and a function application can have no span of their own.
-- Their span then goes from the span of the first part to the span of
-- the last part.
exprSourceSpan :: Syn.Expr -> Maybe Syn.SourceSpan
exprSourceSpan expression =
  case expression of
    Syn.ESourceSpan span' inner -> Syn.knownSourceSpan span' <|> exprSourceSpan inner
    Syn.EParen inner -> exprSourceSpan inner
    Syn.ETc _ inner -> exprSourceSpan inner
    Syn.EInfix left _ right -> joined left right
    Syn.EApp function argument -> joined function argument
    _ -> Nothing
  where
    joined first lastPart =
      case (exprSourceSpan first, exprSourceSpan lastPart) of
        (Just start, Just end) -> Just (mergeSourceSpans start end)
        (start, end) -> start <|> end

-- | Take the match context and give the expression that a failed match
-- gives: a call of @patError@ with the context. The matches inside the
-- current match do not see the context, so each match takes only its own.
-- Without a context or the function, or for a result that is not a lifted
-- type, the result is 'Nothing', and a failed match stops the program.
takeMatchFallback :: TcType -> ValueM (Maybe Expr)
takeMatchFallback resultType = do
  context <- gets vsMatchContext
  modify' $ \state -> state {vsMatchContext = Nothing}
  function <- gets (patternErrorFunction . vsRuntimeErrors)
  case (context, function) of
    (Just text, Just global) -> runtimeErrorCall global resultType text
    _ -> pure Nothing

-- | A call of a run-time error function of type @forall a. Addr# -> a@ at
-- the result type. The result type must be a lifted type with no
-- quantifier, because the function has one lifted type variable.
runtimeErrorCall :: GlobalName -> TcType -> Text -> ValueM (Maybe Expr)
runtimeErrorCall global resultType text = do
  kinds <- valueKinds
  kindEnv <- gets (ceKindLookup . vsConvertEnv)
  let lifted = Tc.runtimeRepOfTypeWith kinds kindEnv resultType == Right (Tc.liftedRep kinds)
      quantified =
        case resultType of
          TcForAllTy {} -> True
          TcQualTy {} -> True
          _ -> False
  if not lifted || quantified
    then pure Nothing
    else do
      resultType' <- convertCheckedType resultType
      coded <- desugarUtf8AddrLiteral text
      pure (Just (ExApp (ExTyApp (ExVar (globalFcName global)) resultType') coded))

-- | Match one binder against a pattern. The failure expression, when given,
-- is the default alternative of each constructor case.
desugarPatternWithFailure :: TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarPatternWithFailure resultType binder ty pattern' success failure = do
  (expanded, locals) <- expandLazyPattern binder ty pattern'
  withMatchLocals locals (desugarExpandedPatternWithFailure resultType binder ty expanded success failure)

-- | Expand lazy patterns before constructor and literal checks. Their
-- selectors force the scrutinee only when the body uses a bound variable.
desugarExpandedPatternWithFailure :: TcType -> Binder -> TcType -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarExpandedPatternWithFailure resultType binder ty pattern' success failure =
  case pattern' of
    _
      | Just view <- overloadedListView pattern' ->
          desugarExpandedPatternWithFailure resultType binder ty view success failure
    _
      | Just name <- nPlusKPatternBinder pattern' -> do
          resultType' <- convertCheckedType resultType
          let failure' = fromMaybe (ExAbsurd (ExVar (binderName binder)) resultType') failure
          desugarNPlusKPattern resultType binder ty name pattern' failure' (`withLocals` success)
      | isOverloadedLiteralPattern pattern' -> do
          -- An overloaded literal compares with the equality
          -- method of its type, as in a function equation.
          test <- desugarOverloadedLiteralPatternTest (ExVar (binderName binder)) pattern'
          testBinder <- literalTestBinder "_literal_guard" pattern'
          resultType' <- convertCheckedType resultType
          trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
          falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
          -- An as-pattern around the literal, as @flag\@1@, binds the
          -- scrutinee.
          extra <- patternMatchBindings pattern' binder ty
          success' <- withMatchLocals (matchBinderLocals extra) success
          failure' <-
            case failure of
              Just failureExpression -> pure failureExpression
              Nothing -> do
                pure (ExAbsurd (ExVar (binderName binder)) resultType')
          pure
            ( caseFromList
                test
                (Just testBinder)
                resultType'
                [ Alt (AltData trueName) [] [] success',
                  Alt (AltData falseName) [] [] failure'
                ]
            )
    Syn.PTc (Syn.PatternType _) _
      | isJust (patternConstructorSourceName pattern') -> do
          -- A pattern synonym use keeps its own annotation, which has the
          -- type arguments of the use, even when it binds no type variables
          -- or evidence.
          maybePatSyn <- patternPatSyn pattern'
          case maybePatSyn of
            Just (info, checkedSynonym) -> desugarPatSynWithFailure resultType binder pattern' info checkedSynonym success failure
            -- A constructor keeps its annotation, which has the constructor
            -- result type. The scrutinee type can be an unreduced family
            -- application, and its arguments are not the arguments of a
            -- newtype axiom.
            Nothing -> desugarDoConstructorPattern resultType binder pattern' success failure
    -- The type checker can put a cast before a constructor pattern, for
    -- example when a given equality changes the scrutinee type. The match
    -- uses the cast target, as 'desugarDataPatterns' does.
    Syn.PTc (Syn.PatternCast (TcCastAnnotation (Just proof) target)) inner -> do
      casted <- freshBinder "_cast_scrut" target
      body <- desugarPatternWithFailure resultType casted target inner success failure
      withCoercion proof (\coercion -> pure (ExLet (Bind casted (ExCast (ExVar (binderName binder)) coercion)) body))
    Syn.PSourceSpan _ inner -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PTc _ inner -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PParen inner -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PStrict inner -> do
      body <- desugarPatternWithFailure resultType binder ty inner success failure
      forceDefaultPattern resultType binder inner body
    Syn.PTypeSig inner _ -> desugarPatternWithFailure resultType binder ty inner success failure
    Syn.PVar name -> do
      locals <- binderEntry name binder ty
      withLocals locals success
    Syn.PWildcard -> success
    Syn.PAs name inner -> do
      locals <- binderEntry name binder ty
      withLocals locals (desugarPatternWithFailure resultType binder ty inner success failure)
    Syn.PView viewFunction inner -> do
      (applied, innerType) <- desugarViewApplication viewFunction binder
      viewBinder <- freshPatternBinder inner innerType
      body <- desugarPatternWithFailure resultType viewBinder innerType inner success failure
      pure (ExLet (Bind viewBinder applied) body)
    _ -> do
      -- The wrappers above are peeled off, so the pattern can have lost
      -- its checked type. A list pattern needs it for its synthesized
      -- tail.
      let typed =
            case patternType pattern' of
              Just _ -> pattern'
              Nothing -> Syn.PTc (Syn.PatternType (typePattern ty)) pattern'
      maybePatSyn <- patternPatSyn typed
      case maybePatSyn of
        Just (info, annotation) -> desugarPatSynWithFailure resultType binder typed info annotation success failure
        Nothing -> desugarDoConstructorPattern resultType binder typed success failure

desugarDoConstructorPattern :: TcType -> Binder -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoConstructorPattern resultType binder pattern' success failure = do
  maybeFamily <- doPatternFamily pattern'
  maybeNewtype <- doPatternNewtype pattern'
  case (maybeFamily, maybeNewtype) of
    (Just info, _) -> desugarDoFamilyPattern resultType binder pattern' info success failure
    (_, Just dataType) -> desugarDoNewtypePattern resultType binder pattern' dataType success failure
    _ -> desugarDoDataPattern resultType binder pattern' success failure

-- | A data-family pattern in a @do@ bind matches the representation type,
-- as in 'desugarFamilyPatterns': cast the bound value with the family
-- axiom, and for a newtype instance also with the representation axiom.
desugarDoFamilyPattern :: TcType -> Binder -> Syn.Pattern -> DataFamilyInstanceInfo -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoFamilyPattern resultType binder pattern' info success failure = do
  instanceType <- requiredPatternType pattern'
  instanceArguments <- familyInstanceArguments info instanceType
  axiomArguments <- familyAxiomArguments info instanceArguments
  let familyCoercion = CoAxiom (familyAxiomName info) axiomArguments
      scrutinee = ExVar (binderName binder)
  if dfiiIsNewtype info
    then do
      child <-
        case patternChildren pattern' of
          [fieldPattern] -> pure fieldPattern
          _ -> failValue ("newtype family do pattern does not have one field: " <> T.unpack (dfiiFamilyName info))
      childType <- requiredPatternType child
      field <- freshPatternBinder child childType
      let unwrapped = ExCast scrutinee (CoTrans familyCoercion (CoAxiom (familyRepresentationAxiomName info) axiomArguments))
      body <- desugarPatternWithFailure resultType field childType child success failure
      pure (ExLet (Bind field unwrapped) body)
    else do
      representationType <- convertCheckedType (TcTyCon (dfiiRepresentationTyCon info) instanceArguments)
      representation <- freshBinderFromType "_do_family" representationType
      body <- desugarDoDataPattern resultType representation pattern' success failure
      pure (ExLet (Bind representation (ExCast scrutinee familyCoercion)) body)

desugarDoDataPattern :: TcType -> Binder -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoDataPattern resultType binder pattern' success failure = do
  maybeInfo <- patternDataCon pattern'
  case maybeInfo of
    Just info
      | not (all (repIsStored . dcfiRep) (dciFields info)) ->
          desugarDoUnpackedPattern resultType binder pattern' info success failure
    _ -> desugarDoStoredPattern resultType binder pattern' success failure

-- | A constructor pattern in a @do@ bind or a pattern binding, where a
-- field is unpacked or cast. The alternative binds the representation
-- leaves, rebuilds each source field from them, and matches the subpatterns
-- against the rebuilt fields, as 'desugarRebuiltPatternGroup' does.
desugarDoUnpackedPattern :: TcType -> Binder -> Syn.Pattern -> DataConInfo -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoUnpackedPattern resultType binder pattern' info success failure = do
  substitution <- constructorPatternSubstitution pattern' info
  let reps = [applySubstRep substitution (dcfiRep field) | field <- dciFields info]
      children = patternChildren pattern'
      predicates = patternGivenPredicates pattern'
      typeVariables = patternTypeVariables pattern'
  when (length children /= length reps) $
    failValue ("unpacked do pattern field count does not match " <> T.unpack (dciName info))
  fieldTypes <- patternFieldTypes pattern' children
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    prepared <- prepareRebuiltFields (withFieldLabels children (map dcfiLabel (dciFields info))) fieldTypes reps
    let leafBinders = concatMap (\(leaves, _, _) -> leaves) prepared
        sourceBinders = map (\(_, source, _) -> source) prepared
        rebuilds = mapMaybe (\(_, _, binding) -> binding) prepared
    dictionaries <- mapM freshDictionaryBinder predicates
    constructor <- patternConstructor pattern'
    resultType' <- convertCheckedType resultType
    caseBinder <- freshBinderFromType "_do_scrut" (binderType binder)
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        $ do
          inner <- desugarDoChildPatterns resultType (zip3 sourceBinders fieldTypes children) success failure
          pure (foldr ExLet inner rebuilds)
    let defaultAlternatives = [Alt AltDefault [] [] failureExpression | Just failureExpression <- [failure]]
    pure (caseFromList (ExVar (binderName binder)) (Just caseBinder) resultType' (Alt constructor typeBinders (dictionaries <> leafBinders) body : defaultAlternatives))

desugarDoStoredPattern :: TcType -> Binder -> Syn.Pattern -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoStoredPattern resultType binder pattern' success failure = do
  let children = patternChildren pattern'
      predicates = patternGivenPredicates pattern'
  let typeVariables = patternTypeVariables pattern'
  withTypeVariables typeVariables $ do
    typeBinders <- convertTypeBinders typeVariables
    fieldTypes <- patternFieldTypes pattern' children
    fields <- zipWithM freshPatternBinder children fieldTypes
    dictionaries <- mapM freshDictionaryBinder predicates
    constructor <- patternConstructor pattern'
    resultType' <- convertCheckedType resultType
    caseBinder <- freshBinderFromType "_do_scrut" (binderType binder)
    body <-
      withAlternativeScope
        (not (null typeBinders))
        (zipWith Dictionary predicates dictionaries)
        (desugarDoChildPatterns resultType (zip3 fields fieldTypes children) success failure)
    let defaultAlternatives = [Alt AltDefault [] [] failureExpression | Just failureExpression <- [failure]]
    pure (caseFromList (ExVar (binderName binder)) (Just caseBinder) resultType' (Alt constructor typeBinders (dictionaries <> fields) body : defaultAlternatives))

desugarDoChildPatterns :: TcType -> [(Binder, TcType, Syn.Pattern)] -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoChildPatterns resultType children success failure =
  case children of
    [] -> success
    (binder, ty, pattern') : rest ->
      desugarPatternWithFailure resultType binder ty pattern' (desugarDoChildPatterns resultType rest success failure) failure

doPatternFamily :: Syn.Pattern -> ValueM (Maybe DataFamilyInstanceInfo)
doPatternFamily pattern' =
  case patternConstructorSourceName pattern' of
    Just name -> familyConstructorData name
    Nothing -> pure Nothing

doPatternNewtype :: Syn.Pattern -> ValueM (Maybe DataTypeInfo)
doPatternNewtype pattern' = do
  facts <- gets vsFacts
  pure $ do
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    newtypeConstructorOf key facts

desugarDoNewtypePattern :: TcType -> Binder -> Syn.Pattern -> DataTypeInfo -> ValueM Expr -> Maybe Expr -> ValueM Expr
desugarDoNewtypePattern resultType binder pattern' dataType success failure = do
  child <-
    case patternChildren pattern' of
      [fieldPattern] -> pure fieldPattern
      _ -> failValue ("newtype do pattern does not have one field: " <> T.unpack (dtiName dataType))
  childType <- requiredPatternType child
  field <- freshPatternBinder child childType
  typeArguments <- newtypePatternArguments pattern'
  convertedArguments <- convertNewtypeAxiomArguments dataType typeArguments
  let tyCon = dtiTyCon dataType
      axiom = Name ("$ax$" <> dtiName dataType) SortAxiom (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon))
      unwrapped = ExCast (ExVar (binderName binder)) (CoAxiom axiom convertedArguments)
  body <- desugarPatternWithFailure resultType field childType child success failure
  pure (ExLet (Bind field unwrapped) body)

-- | Force the value of a binder for a strict pattern. A refutable pattern
-- makes its own case, which forces the value. A default pattern makes no
-- case, so a case with one default alternative forces the value. This is
-- the same form that the match compiler makes for a strict lambda pattern.
forceDefaultPattern :: TcType -> Binder -> Syn.Pattern -> Expr -> ValueM Expr
forceDefaultPattern resultType binder pattern' body
  | not (patternIsDefault pattern') = pure body
  | otherwise = do
      resultType' <- convertCheckedType resultType
      caseBinder <- freshBinderFromType "_strict_scrut" (binderType binder)
      pure (caseFromList (ExVar (binderName binder)) (Just caseBinder) resultType' [Alt AltDefault [] [] body])

directPatternBindings :: Syn.Pattern -> Binder -> TcType -> ValueM (Maybe [(Entity, (Binder, TcType))])
directPatternBindings pattern' binder ty =
  case pattern' of
    Syn.PSourceSpan _ inner -> directPatternBindings inner binder ty
    Syn.PTc _ inner -> directPatternBindings inner binder ty
    Syn.PParen inner -> directPatternBindings inner binder ty
    Syn.PIrrefutable inner -> directPatternBindings inner binder ty
    Syn.PTypeSig inner _ -> directPatternBindings inner binder ty
    Syn.PVar name -> Just <$> binderEntry name binder ty
    Syn.PWildcard -> pure (Just [])
    Syn.PAs name inner -> do
      outer <- binderEntry name binder ty
      innerResult <- directPatternBindings inner binder ty
      pure ((outer <>) <$> innerResult)
    _ -> pure Nothing

-- | A checked syntax method, cast onto the type that the syntax uses it at
-- when a given equality made it fit. The type checker puts the cast on the
-- method name. Examples are the methods of a @do@ statement and the
-- @fromListN@ method of an overloaded list.
desugarCastMethod :: Syn.Name -> ValueM Expr
desugarCastMethod name = do
  annotation <- requiredSyntaxAnnotation name
  resolution <- maybe (failValue ("syntax method " <> T.unpack (Syn.nameText name) <> " has no resolution")) pure (syntaxResolved name)
  castByName name =<< desugarResolvedOccurrence annotation resolution

-- | Cast an expression with the cast of a name, if the name has a cast that
-- needs a proof.
castByName :: Syn.Name -> Expr -> ValueM Expr
castByName name expression =
  case nameCastProof name of
    Just proof -> withCoercion proof (pure . ExCast expression)
    Nothing -> pure expression

peelDoStatement :: Syn.DoStmt body -> Syn.DoStmt body
peelDoStatement statement =
  case statement of
    Syn.DoSourceSpan _ inner -> peelDoStatement inner
    Syn.DoRecKnot _ inner -> peelDoStatement inner
    _ -> statement

-- | The argument type of the continuation of a checked @>>=@ method. When a
-- given equality made the method fit, the method name has a cast, and the
-- cast target has the type that the statement uses.
doBindArgumentType :: Syn.Name -> TcAnnotation -> ValueM TcType
doBindArgumentType methodName annotation =
  case Syn.nameCast methodName of
    Just (TcCastAnnotation (Just _) target) -> argumentOf target
    _ -> argumentOf (tcAnnType annotation)
  where
    argumentOf ty =
      case ty of
        TcFunTy _ (TcFunTy (TcFunTy argument _) _) -> pure argument
        _ -> failValue ("invalid checked >>= type: " <> show ty)

doBindResultType :: TcAnnotation -> ValueM TcType
doBindResultType annotation =
  case tcAnnType annotation of
    TcFunTy _ (TcFunTy (TcFunTy _ resultType) _) -> pure resultType
    ty -> failValue ("invalid checked >>= result type: " <> show ty)

desugarCase :: TcType -> Syn.Expr -> [Syn.CaseAlt Syn.Expr] -> ValueM Expr
desugarCase resultType scrutinee alternatives = do
  -- Take the context first: the scrutinee can have matches of its own.
  fallback <- takeMatchFallback resultType
  scrutinee' <- desugarExpr scrutinee
  scrutineeType <- requiredExprType scrutinee
  convertedType <- convertCheckedType scrutineeType
  case alternatives of
    [] -> do
      missingField <- missingFieldCall resultType scrutinee
      case missingField of
        Just call -> pure call
        Nothing -> do
          resultType' <- convertCheckedType resultType
          pure (ExAbsurd scrutinee' resultType')
    _ -> do
      let matches = map caseAlternativeMatch alternatives
      case scrutinee' of
        ExVar name -> desugarMatchArguments resultType fallback [Binder name convertedType] [scrutineeType] (map emptyMatchWork matches)
        _ -> do
          binder <- freshBinder "_case" scrutineeType
          body <- desugarMatchArguments resultType fallback [binder] [scrutineeType] (map emptyMatchWork matches)
          pure (ExLet (Bind binder scrutinee') body)

-- | The value of a field that a record construction leaves out. The type
-- checker gives it as an empty case on the character @\\0@, and the source
-- text of the character is the name of the field. A character literal of a
-- program always has a source text that starts with a quote. As in GHC, the
-- value calls @recConError@ with the location of the construction and the
-- name of the field.
missingFieldCall :: TcType -> Syn.Expr -> ValueM (Maybe Expr)
missingFieldCall resultType scrutinee =
  case peel scrutinee of
    Syn.EChar _ '\0' label
      | not ("'" `T.isPrefixOf` label) -> do
          function <- gets (recordConstructionErrorFunction . vsRuntimeErrors)
          location <- renderSpan =<< gets vsExprSpan
          case function of
            Just global -> runtimeErrorCall global resultType (fromMaybe "<unknown>" location <> "|" <> label)
            Nothing -> pure Nothing
    _ -> pure Nothing
  where
    peel expr =
      case expr of
        Syn.ESourceSpan _ inner -> peel inner
        Syn.ETc _ inner -> peel inner
        Syn.EParen inner -> peel inner
        _ -> expr

caseAlternativeMatch :: Syn.CaseAlt Syn.Expr -> Syn.Match
caseAlternativeMatch alternative =
  case alternative of
    Syn.CaseAlt annotations pattern' rhs ->
      (emptyMatch rhs)
        { Syn.matchSourceSpan = annotations,
          Syn.matchPats = [pattern']
        }

lambdaCaseAltMatch :: Syn.LambdaCaseAlt -> Syn.Match
lambdaCaseAltMatch alternative =
  (emptyMatch (Syn.lambdaCaseAltRhs alternative))
    { Syn.matchSourceSpan = Syn.lambdaCaseAltSourceSpan alternative,
      Syn.matchPats = Syn.lambdaCaseAltPats alternative
    }

desugarLocalDecls :: [Syn.Decl] -> ValueM TcType -> ValueM Expr -> ValueM Expr
desugarLocalDecls declarations bodyType body = do
  groups <- groupLocalValues declarations
  allocated <- mapM allocateLocal groups
  if all isImplicitParamAllocation allocated && not (null allocated)
    then desugarImplicitParamDecls allocated body
    else withLocals (concatMap allocationLocals allocated) $ do
      resultType <- bodyType
      bindGroups <- mapM desugarLocal allocated
      unlifted <- mapM allocationHasUnliftedBinder allocated
      forcedBody <- foldr (forceStrictPattern resultType) body allocated
      components <- liftEither (localBindingComponents (zip bindGroups unlifted))
      foldr wrapComponent (pure forcedBody) components
  where
    -- The span of the binder of each local binding without arguments.
    nameSpans =
      Map.fromList
        [ (Syn.unqualifiedNameText name, span')
        | declaration <- declarations,
          Syn.DeclValue (Syn.PatternBind _ pattern' _) <- [Syn.peelDeclSourceSpan declaration],
          Just name <- [barePatternBinder pattern'],
          Just span' <- [Syn.knownSourceSpan (Syn.unqualifiedNameSourceSpan name)]
        ]
    isImplicitParamAllocation allocation =
      case allocation of
        LocalImplicitParamAllocation {} -> True
        _ -> False
    wrapComponent component inner = do
      innerExpression <- inner
      case component of
        LocalRecursiveBinds binds -> pure (ExRec binds innerExpression)
        LocalLazyBinds binds -> pure (foldr ExLet innerExpression binds)
        LocalStrictBinds binds -> pure (foldr ExLet innerExpression binds)
    allocationHasUnliftedBinder allocation = do
      kinds <- valueKinds
      kindEnv <- gets (ceKindLookup . vsConvertEnv)
      let types =
            case allocation of
              LocalNamedAllocation _ _ ty _ _ -> [ty]
              LocalPatternAllocation _ _ _ rhsType binders _ -> rhsType : [ty | (_, _, ty) <- binders]
              LocalImplicitParamAllocation _ _ _ ty -> [ty]
      pure (any (Tc.isUnliftedTypeWith kinds kindEnv) types)
    allocateLocal (LocalNamedGroup group) = do
      let key = groupKey group
          name = groupName group
          ty = groupType group
      binder <- noteBinder (valueGroupSpans nameSpans group) =<< freshBinder name ty
      pure (LocalNamedAllocation key binder ty group Nothing)
    allocateLocal (LocalForcedGroup group force) = do
      binder <- noteBinder (valueGroupSpans nameSpans group) =<< freshBinder (groupName group) (groupType group)
      pure (LocalNamedAllocation (groupKey group) binder (groupType group) group (Just force))
    allocateLocal (LocalPatternGroup pattern' rhs rhsType strict) = do
      rhsBinder <- noteBinder (maybeToList (Syn.knownSourceSpan (rhsSourceSpan rhs))) =<< freshBinder "_pat_rhs" rhsType
      specs <- patternBinderSchemes pattern'
      binders <- mapM (\(key, name, ty) -> (key,,ty) <$> freshBinder name ty) specs
      pure (LocalPatternAllocation pattern' rhs rhsBinder rhsType binders strict)
    allocateLocal (LocalImplicitParamGroup name rhs rhsType) = do
      binder <- freshBinder ("$ip" <> T.drop 1 name) rhsType
      pure (LocalImplicitParamAllocation name rhs binder rhsType)
    desugarLocal (LocalNamedAllocation _ binder ty group _) = do
      rhs <-
        case group of
          FunctionGroup _ name matches _ -> withFunctionMatchContext name matches (desugarMatches ty matches)
          PatternGroup _ name sourceRhs _ -> withMatchContext ("function " <> name) (Syn.knownSourceSpan (rhsSourceSpan sourceRhs)) (desugarMatches ty [emptyMatch sourceRhs])
      pure [Bind binder rhs]
    desugarLocal (LocalPatternAllocation pattern' sourceRhs rhsBinder rhsType binders _) = do
      rhs <- desugarMatches rhsType [emptyMatch sourceRhs]
      selectors <-
        case peelForAlls rhsType of
          ([], _) -> mapM (desugarPatternSelector sourceRhs pattern' rhsBinder rhsType) binders
          (rhsTyVars, rhsBodyType) -> do
            specs <- patternBinderSpecs pattern'
            concat <$> mapM (polymorphicPatternSelector sourceRhs pattern' rhsBinder rhsTyVars rhsBodyType specs) binders
      pure (Bind rhsBinder rhs : selectors)
    desugarLocal (LocalImplicitParamAllocation name _ _ _) =
      failValue ("implicit parameter binding " <> T.unpack name <> " in a mixed local group")
    -- A binder of a generalized pattern binding selects through a local
    -- function that is generic in the type variables of the right-hand
    -- side, as at the top level.
    polymorphicPatternSelector sourceRhs pattern' rhsBinder rhsTyVars rhsBodyType specs (key, binder, _) = do
      spec <- case [spec | spec@(specKey, _, _) <- specs, specKey == key] of
        spec : _ -> pure spec
        [] -> failValue ("pattern binding selector " <> T.unpack (nameText (binderName binder)) <> " is not a binder of its pattern")
      let (_, name, _) = spec
      selector <- patternSelector (patternBindingSpan pattern' sourceRhs) pattern' rhsTyVars rhsBodyType spec
      selectBinder <- freshBinder ("$patsel$" <> name) (selectorType selector)
      pure
        [ Bind selectBinder (selectorExpr selector),
          Bind binder (selectorUse selector (ExVar (binderName selectBinder)) (ExVar (binderName rhsBinder)))
        ]
    desugarPatternSelector sourceRhs pattern' rhsBinder rhsType (key, binder, ty) = do
      selector <- desugarBindingPattern (patternBindingSpan pattern' sourceRhs) ty rhsBinder rhsType pattern' $ do
        (field, _) <- lookupLocal key (nameText (binderName binder))
        pure (ExVar (binderName field))
      pure (Bind binder selector)
    forceStrictPattern resultType allocation success =
      case allocation of
        LocalPatternAllocation pattern' sourceRhs rhsBinder rhsType binders (StrictPattern forceArgs) -> do
          -- The selector of an unlifted binder matches the whole pattern
          -- when it is bound, because a value of an unlifted type is not
          -- lazy. Then a second match before the body does nothing, but
          -- it keeps the right-hand side live up to the body. In the 64
          -- rounds of @let !(R a b c d e f g h) = step# ...@ of
          -- @ppad-sha256@, each round then kept its 8 words live, and at
          -- -O0 a continuation frame became larger than a stack chunk.
          kinds <- valueKinds
          kindEnv <- gets (ceKindLookup . vsConvertEnv)
          if any (\(_, _, ty) -> Tc.isUnliftedTypeWith kinds kindEnv ty) binders
            then success
            else case peelForAlls rhsType of
              ([], _) -> desugarBindingPattern (patternBindingSpan pattern' sourceRhs) resultType rhsBinder rhsType pattern' success
              (rhsTyVars, rhsBodyType) -> do
                -- The body uses the polymorphic binders, not the fields of
                -- this match, thus it is not in the scope of the match.
                body' <- success
                typeBinders <- convertTypeBinders rhsTyVars
                matched <- withTypeVariables rhsTyVars $ do
                  types <- mapM (convertCheckedType . TcTyVar) rhsTyVars
                  value <- freshBinder "_strict_value" rhsBodyType
                  match <- desugarBindingPattern (patternBindingSpan pattern' sourceRhs) resultType value rhsBodyType pattern' (pure body')
                  pure (ExLet (Bind value (foldl ExTyApp (ExVar (binderName rhsBinder)) types)) match)
                arguments <- convertCheckedTypeArguments rhsType forceArgs
                pure (foldl ExTyApp (foldr ExTyLam matched typeBinders) arguments)
        LocalNamedAllocation _ binder _ _ (Just force) -> do
          -- Apply the binder to the instance of its signature, then force
          -- the value of that instance.
          types <- mapM convertCheckedType (tcAnnTypeArgs force)
          evidence <- mapM desugarEvidence (tcAnnEvidenceTerms force)
          forced <- freshBinder "_strict_value" (tcAnnType force)
          let applied = foldl ExApp (foldl ExTyApp (ExVar (binderName binder)) types) evidence
          forcedValue <- forceDefaultPattern resultType forced Syn.PWildcard =<< success
          pure (ExLet (Bind forced applied) forcedValue)
        _ -> success

-- | The spans of the equations of a local binding, or of the binder and
-- the right-hand side of a binding without arguments. The map gives the
-- span of the binder of each binding without arguments.
valueGroupSpans :: Map Text Syn.SourceSpan -> ValueGroup -> [Syn.SourceSpan]
valueGroupSpans nameSpans group =
  case group of
    FunctionGroup _ _ matches _ -> mapMaybe (Syn.knownSourceSpan . Syn.matchSourceSpan) matches
    PatternGroup _ name rhs _ -> maybeToList (Map.lookup name nameSpans) <> maybeToList (Syn.knownSourceSpan (rhsSourceSpan rhs))

rhsSourceSpan :: Syn.Rhs Syn.Expr -> Syn.SourceSpan
rhsSourceSpan rhs =
  case rhs of
    Syn.UnguardedRhs span' _ _ _ -> span'
    Syn.GuardedRhss span' _ _ _ -> span'

-- | Give a local binder the place in the source that covers the spans. A
-- binder without a known span keeps no place.
noteBinder :: [Syn.SourceSpan] -> Binder -> ValueM Binder
noteBinder spans binder = do
  locations <- catMaybes <$> mapM sourceLocationOf spans
  pure $ case locations of
    [] -> binder
    _ -> binder {binderSource = SourceNote (Just (foldr1 joinSourceLocations locations))}

-- | Whether an expression is a lambda below its wrappers.
isLambdaSyntax :: Syn.Expr -> Bool
isLambdaSyntax expression =
  case expression of
    Syn.ELambdaPats {} -> True
    Syn.ELambdaCase {} -> True
    Syn.ELambdaCases {} -> True
    Syn.ETc _ inner -> isLambdaSyntax inner
    Syn.EParen inner -> isLambdaSyntax inner
    Syn.ESourceSpan _ inner -> isLambdaSyntax inner
    _ -> False

-- | Give the first value binder of a desugared lambda a place in the
-- source, if it has none. An inner span of the same lambda is more exact,
-- so it stays.
noteLambda :: SourceLocation -> Expr -> Expr
noteLambda location expression =
  case expression of
    ExTyLam binder body -> ExTyLam binder (noteLambda location body)
    ExCast inner coercion -> ExCast (noteLambda location inner) coercion
    ExPack package witness inner -> ExPack package witness (noteLambda location inner)
    ExLam binder body
      | Nothing <- sourceNoteLocation (binderSource binder) ->
          ExLam binder {binderSource = SourceNote (Just location)} body
    _ -> expression

-- | The place in the source of a span in the module that desugaring works
-- on.
sourceLocationOf :: Syn.SourceSpan -> ValueM (Maybe SourceLocation)
sourceLocationOf span' = do
  (_, moduleName') <- gets vsModuleOrigin
  source <- gets vsModuleSource
  pure (spanSourceLocation moduleName' source span')

-- | The place in the source of a span in a module. The file is the path
-- below the source directory. Thus the build output does not depend on the
-- directory of the build.
spanSourceLocation :: Text -> ModuleSource -> Syn.SourceSpan -> Maybe SourceLocation
spanSourceLocation moduleName' source span' = do
  Source.SourceLocation file startLine startColumn endLine endColumn <- spanLocation source span'
  pure (SourceLocation (moduleRelativeFile file) startLine startColumn endLine endColumn)
  where
    moduleRelativeFile file =
      let modulePath = T.replace "." "/" moduleName'
          suffixes = [modulePath <> extension | extension <- [".hs", ".lhs", ".hsig", ".hs-boot"]]
       in case [suffix | suffix <- suffixes, suffix `T.isSuffixOf` file] of
            suffix : _ -> suffix
            [] -> snd (T.breakOnEnd "/" file)

-- | The smallest place that covers two places in one file.
joinSourceLocations :: SourceLocation -> SourceLocation -> SourceLocation
joinSourceLocations new old
  | (locationStartLine new, locationStartColumn new) < (locationStartLine old, locationStartColumn old) =
      new {locationEndLine = max (locationEndLine new) (locationEndLine old), locationEndColumn = endColumn}
  | otherwise = old {locationEndLine = max (locationEndLine new) (locationEndLine old), locationEndColumn = endColumn}
  where
    endColumn
      | locationEndLine new > locationEndLine old = locationEndColumn new
      | locationEndLine new < locationEndLine old = locationEndColumn old
      | otherwise = max (locationEndColumn new) (locationEndColumn old)

-- | One dependency component of a local binding group.
data LocalBindingComponent
  = -- | Lifted bindings that can refer to each other.
    LocalRecursiveBinds [Bind]
  | -- | Lifted bindings of which each refers only to the ones before it.
    -- They are lazy but not recursive, so each gets a plain let: the
    -- inliner substitutes and drops a plain let, and GRIN allocates it in
    -- place, where a recursive group hides its right-hand side from both.
    LocalLazyBinds [Bind]
  | -- | Bindings with an unlifted binder. They are strict and not recursive.
    LocalStrictBinds [Bind]

-- | Order local bindings by their dependencies. The result lists the
-- bindings that other bindings use first. A binding group with an unlifted
-- binder must not be recursive.
localBindingComponents :: [([Bind], Bool)] -> Either String [LocalBindingComponent]
localBindingComponents groups =
  mapM component (Graph.stronglyConnComp nodes)
  where
    indexed = zip [0 :: Int ..] groups
    definitions =
      Map.fromList
        [ (binderName (bindBinder bind), index)
        | (index, (binds, _)) <- indexed,
          bind <- binds
        ]
    -- A binding group lists its own binders in order, so a reference to an
    -- earlier binder of the same group is not a dependency cycle.
    nodes =
      [ (group, index, filter (/= index) (Set.toList (Set.fromList (concatMap dependencies binds))))
      | (index, group@(binds, _)) <- indexed
      ]
    dependencies bind = mapMaybe (`Map.lookup` definitions) (Set.toList (expressionFreeNames (bindRhs bind)))
    component scc =
      case scc of
        Graph.AcyclicSCC (binds, unlifted)
          | unlifted -> Right (LocalStrictBinds binds)
          | refersOnlyBackwards binds -> Right (LocalLazyBinds binds)
          | otherwise -> Right (LocalRecursiveBinds binds)
        Graph.CyclicSCC members
          | any snd members -> Left ("System FC does not accept a recursive local binding with an unlifted binder: " <> show [binderName (bindBinder bind) | (binds, _) <- members, bind <- binds])
          | otherwise -> Right (LocalRecursiveBinds (concatMap fst members))

-- | Whether each binding of a group refers to no binder of the group but
-- the ones listed before it, so that a chain of plain lets in the listed
-- order scopes every reference.
refersOnlyBackwards :: [Bind] -> Bool
refersOnlyBackwards binds = go Set.empty binds
  where
    names = Set.fromList (map (binderName . bindBinder) binds)
    go earlier remaining =
      case remaining of
        [] -> True
        bind : rest ->
          Set.null ((expressionFreeNames (bindRhs bind) `Set.intersection` names) `Set.difference` earlier)
            && go (Set.insert (binderName (bindBinder bind)) earlier) rest

-- | The free value names of a System FC expression.
expressionFreeNames :: Expr -> Set Name
expressionFreeNames expression =
  case expression of
    ExVar name -> Set.singleton name
    ExLit _ _ -> Set.empty
    ExApp function argument -> expressionFreeNames function <> expressionFreeNames argument
    ExTyApp function _ -> expressionFreeNames function
    ExLam binder inner -> Set.delete (binderName binder) (expressionFreeNames inner)
    ExTyLam _ inner -> expressionFreeNames inner
    ExLet binding inner -> expressionFreeNames (bindRhs binding) <> Set.delete (binderName (bindBinder binding)) (expressionFreeNames inner)
    ExRec bindings inner ->
      let names = Set.fromList (map (binderName . bindBinder) bindings)
       in (foldMap (expressionFreeNames . bindRhs) bindings <> expressionFreeNames inner) `Set.difference` names
    ExCase scrutinee binder (NE.toList -> alternatives) ->
      expressionFreeNames scrutinee
        <> (foldMap alternativeFreeNames alternatives `Set.difference` foldMap (Set.singleton . binderName) binder)
    ExCoercion _ -> Set.empty
    ExAbsurd scrutinee _ -> expressionFreeNames scrutinee
    ExCast inner _ -> expressionFreeNames inner
    ExPack _ _ inner -> expressionFreeNames inner
    ExUnpack _ binder package inner -> expressionFreeNames package <> Set.delete (binderName binder) (expressionFreeNames inner)
    ExForeignCall _ _ arguments -> foldMap expressionFreeNames arguments
  where
    alternativeFreeNames alternative =
      expressionFreeNames (altRhs alternative)
        `Set.difference` Set.fromList (map binderName (altBinders alternative))

allocationLocals :: LocalAllocation -> [(Entity, (Binder, TcType))]
allocationLocals allocation =
  case allocation of
    LocalNamedAllocation key binder ty _ _ -> [(key, (binder, ty))]
    LocalPatternAllocation _ _ _ _ binders _ -> [(key, (binder, ty)) | (key, binder, ty) <- binders]
    LocalImplicitParamAllocation {} -> []

-- | Desugar a group of implicit-parameter bindings.
--
-- Each right-hand side sees only the enclosing bindings, so the group is a
-- chain of non-recursive lets. The body sees each new binding as the
-- evidence for its implicit parameter.
desugarImplicitParamDecls :: [LocalAllocation] -> ValueM Expr -> ValueM Expr
desugarImplicitParamDecls allocated body = do
  binds <- mapM desugarBinding allocated
  let dictionaries = [Dictionary (IParamPred name ty) binder | LocalImplicitParamAllocation name _ binder ty <- allocated]
  body' <- withDictionaryScope dictionaries body
  pure (foldr ExLet body' binds)
  where
    desugarBinding allocation =
      case allocation of
        LocalImplicitParamAllocation _ sourceRhs binder rhsType -> do
          rhs <- desugarMatches rhsType [emptyMatch sourceRhs]
          pure (Bind binder rhs)
        _ -> failValue "implicit-parameter group contains another binding"

desugarEvidence :: Ev.EvTerm -> ValueM Expr
desugarEvidence evidence =
  case evidence of
    Ev.EvVarTerm variable -> failValue ("unresolved evidence variable: " <> show variable)
    Ev.EvGiven predicate -> do
      dictionaries <- gets vsDictionaries
      kinds <- valueKinds
      case Map.lookup (predicateKey kinds predicate) dictionaries of
        Just binder -> pure (ExVar (binderName binder))
        Nothing -> failValue ("missing given dictionary for " <> show predicate)
    Ev.EvDict origin dictionaryName types subEvidence -> do
      let (packageName, moduleName') = origin
          package = PackageId packageName
          name = Name dictionaryName SortValue (OriginTop package moduleName')
      declaredType <- lookupBindingType (GlobalTerm package moduleName' dictionaryName)
      let build = do
            convertedTypes <- convertCheckedTypeArguments declaredType types
            evidenceArguments <- mapM desugarEvidence subEvidence
            pure (foldl ExApp (foldl ExTyApp (ExVar name) convertedTypes) evidenceArguments)
      -- A dictionary function applied to dictionaries builds a new
      -- dictionary each time the application runs. Each occurrence of a
      -- class method has its own evidence term, so a module builds the
      -- same dictionary at many sites. A dictionary without sub-evidence
      -- is a global already.
      case instantiatedDictionaryType declaredType types subEvidence of
        Just dictionaryType -> shareDictionary evidence dictionaryType build
        Nothing -> build
    Ev.EvCoercible constructor left right -> do
      -- The class can be kind-polymorphic, as @~@ is, so the constructor
      -- takes the kind arguments before the two types.
      arguments <- convertTyConApplicationArguments constructor [left, right]
      pure (foldl ExTyApp (ExVar (classDictConName constructor)) arguments)
    Ev.EvWithDict adapter arguments fieldType target targetArguments proof -> withoutEvidenceScope $ do
      let (variables, methodBody) = peelForAlls fieldType
          (argumentTypes, _) = peelFunctions 2 methodBody
      withTypeVariables variables $ do
        typeBinders <- convertTypeBinders variables
        binders <- mapM (freshBinder "$with_dict") argumentTypes
        case binders of
          [value, continuation] -> do
            targetTypes <- convertTyConApplicationArguments target targetArguments
            valueExpression <- withCoercion proof (pure . ExCast (ExVar (binderName value)))
            dictionary <- buildDictionary target targetTypes [valueExpression]
            let body = ExApp (ExVar (binderName continuation)) dictionary
                method = foldr ExTyLam (foldr ExLam body binders) typeBinders
            adapterTypes <- convertTyConApplicationArguments adapter arguments
            buildDictionary adapter adapterTypes [method]
          _ -> failValue "invalid checked dictionary adapter type"
    Ev.EvEqualityDict constructor left right proof -> do
      arguments <- convertTyConApplicationArguments constructor [left, right]
      withCoercion proof $ \coercion ->
        pure (ExApp (foldl ExTyApp (ExVar (classDictConName constructor)) arguments) (ExCoercion coercion))
    Ev.EvCoercion coercion -> withCoercion coercion (pure . ExCoercion)
    Ev.EvSuperClass _ _ sourcePredicate fieldTypes fieldIndex -> do
      resultType <- superClassResultType sourcePredicate fieldTypes fieldIndex
      shareSuperClass evidence resultType (desugarSuperClass evidence)
    Ev.EvCast inner coercion -> do
      expression <- desugarEvidence inner
      withCoercion coercion (pure . ExCast expression)
    Ev.EvTypeable origin ty constructor kindArguments arguments -> desugarTypeableEvidence origin ty constructor kindArguments arguments
    Ev.EvTypeableLiteral origin ty helperOrigin helper singleton -> desugarTypeableLiteral origin ty helperOrigin helper singleton
    Ev.EvTypeableApp origin function argument functionEvidence argumentEvidence -> desugarTypeableApp origin function argument functionEvidence argumentEvidence
    Ev.EvTypeLit origin ty literal -> desugarTypeLitEvidence origin ty literal
    Ev.EvTypeLam variable body ->
      withoutEvidenceScope (ExTyLam <$> convertTypeBinder variable <*> desugarEvidence body)
    Ev.EvDictLam predicate _ body -> withoutEvidenceScope $ do
      binder <- freshDictionaryBinder predicate
      body' <- withDictionaries [Dictionary predicate binder] (desugarEvidence body)
      pure (ExLam binder body')
    Ev.EvTypeApp function argument ->
      ExTyApp <$> desugarEvidence function <*> convertCheckedType argument
    Ev.EvDictApp function argument ->
      ExApp <$> desugarEvidence function <*> desugarEvidence argument
    Ev.EvCallStackPush (packageName, moduleName') function site parent -> desugarCallStackPush (packageName, moduleName') function site parent
    Ev.EvCallStackEmpty origin -> desugarCallStackEmpty origin
    Ev.EvExceptionContextEmpty (packageName, moduleName') ->
      pure (ExVar (Name "emptyExceptionContext" SortValue (OriginTop (PackageId packageName) moduleName')))
    Ev.EvHasField classTyCon classArguments recordType fieldType label constructorKeys -> withoutEvidenceScope $ do
      -- The dictionary of the one-method class holds a function that
      -- selects the field from the record.
      facts <- gets vsFacts
      let constructors =
            [ constructor
            | (package, moduleName', name) <- constructorKeys,
              constructor <- constructorsAt (PackageId package, moduleName') name facts
            ]
      argument <- freshBinder "$record" recordType
      selection <- desugarRecordSelection (length constructors) label recordType fieldType argument constructors
      classTypes <- convertTyConApplicationArguments classTyCon classArguments
      buildDictionary classTyCon classTypes [ExLam argument selection]
    Ev.EvRecursive predicate dictionaryType body -> withoutEvidenceScope $ do
      -- The body names the dictionary as a given of its own predicate.
      binder <- freshEvidenceBinder dictionaryType
      body' <- withDictionaries [Dictionary predicate binder] (desugarEvidence body)
      pure (ExRec [Bind binder body'] (ExVar (binderName binder)))
    Ev.EvRecursiveGroup bindings body -> withoutEvidenceScope $ do
      -- Each binding and the body name the dictionaries of the group as
      -- givens of their predicates.
      binders <- mapM (\(_, dictionaryType, _) -> freshEvidenceBinder dictionaryType) bindings
      withDictionaries (zipWith (\(predicate, _, _) binder -> Dictionary predicate binder) bindings binders) $ do
        dictionaries <- mapM (\(_, _, dictionary) -> desugarEvidence dictionary) bindings
        body' <- desugarEvidence body
        pure (ExRec (zipWith Bind binders dictionaries) body')

-- | Build the case chain that selects one superclass field.
desugarSuperClass :: Ev.EvTerm -> ValueM Expr
desugarSuperClass evidence =
  case evidence of
    Ev.EvSuperClass source _ sourcePredicate fieldTypes fieldIndex -> do
      sourceExpression <- desugarEvidence source
      classTyCon <-
        case sourcePredicate of
          ClassPred classTyCon _ -> pure classTyCon
          EqPred {} -> failValue "cannot select a superclass from equality evidence"
          QuantifiedPred {} -> failValue "cannot select a superclass from quantified evidence before application"
          IParamPred {} -> failValue "cannot select a superclass from implicit-parameter evidence"
          IrredPred constraint
            | (TcTyCon constructor _, _) <- Tc.collectTypeApplications constraint -> pure constructor
          IrredPred {} -> failValue "cannot select a superclass from an irreducible constraint before it reduces"
      sourceBinder <- freshDictionaryBinder sourcePredicate
      fieldBinders <- freshDictionaryFields classTyCon fieldTypes
      selected <-
        case drop fieldIndex fieldBinders of
          field : _ -> pure field
          [] -> failValue "superclass field index is outside the dictionary layout"
      resultType <- superClassResultType sourcePredicate fieldTypes fieldIndex
      pure
        ( caseFromList
            sourceExpression
            (Just sourceBinder)
            resultType
            [Alt (AltData (classDictConName classTyCon)) [] fieldBinders (ExVar (binderName selected))]
        )
    _ -> failValue "superclass projection expects superclass evidence"

-- | The type of the superclass field that a projection selects.
superClassResultType :: Pred -> [TcType] -> Int -> ValueM Type
superClassResultType sourcePredicate fieldTypes fieldIndex = do
  fields <-
    case sourcePredicate of
      ClassPred classTyCon _ -> dictionaryFieldTypes classTyCon fieldTypes
      _ -> mapM convertCheckedType fieldTypes
  case drop fieldIndex fields of
    fieldType : _ -> pure fieldType
    [] -> failValue "superclass field type index is outside the dictionary layout"

-- | The System FC types of the fields of a class dictionary.
--
-- A superclass that the class declares as an equality, such as @a ~ b@ in
-- @class (a ~ b) => C a b@, is a bare proof. A superclass that the class
-- declares in a different form, such as @c1@ of the constraint tuple
-- @(c1, c2)@, is a lifted value of the type that the class argument
-- gives. When that argument is @a ~ b@, the field is the dictionary of the
-- class @~@, and not the proof itself.
dictionaryFieldTypes :: TyCon -> [TcType] -> ValueM [Type]
dictionaryFieldTypes classTyCon fieldTypes = do
  declared <- gets (classSuperClassesOf (Tc.tyConKey classTyCon) . vsFacts)
  env <- gets vsConvertEnv
  let isEquality ty =
        case Tc.collectTypeApplications ty of
          (TcTyCon tyCon _, _) -> Tc.isEqualityTyCon (ceKinds env) tyCon
          _ -> False
      convert (Just declaredType) fieldType
        | not (isEquality declaredType) =
            case convertNestedType env fieldType of
              Left message -> failValue (message <> " while converting " <> show fieldType)
              Right converted -> pure converted
      convert _ fieldType = convertCheckedType fieldType
  zipWithM convert (map Just declared <> repeat Nothing) fieldTypes

-- | Whether the dictionary of a class is a newtype of its one method. See
-- 'classHasNewtypeDictionary'. The facts of the class must be known: a
-- wrong guess makes a dictionary that the other modules read wrongly.
dictionaryIsNewtype :: TyCon -> ValueM Bool
dictionaryIsNewtype classTyCon = do
  facts <- gets vsFacts
  kinds <- valueKinds
  let key = Tc.tyConKey classTyCon
  case factOf preparedClassMethods (globalOrigin key) key facts of
    Just methods -> pure (classHasNewtypeDictionary kinds classTyCon (length (classSuperClassesOf key facts)) (length methods))
    Nothing -> failValue ("missing class facts for the dictionary of " <> T.unpack (Tc.tyConName classTyCon))

-- | Build a class dictionary from the type arguments of the class and the
-- fields. A newtype dictionary is its one field, cast to the dictionary
-- type.
buildDictionary :: TyCon -> [Type] -> [Expr] -> ValueM Expr
buildDictionary classTyCon typeArguments fields = do
  isNewtype <- dictionaryIsNewtype classTyCon
  pure $ case fields of
    [field]
      | isNewtype -> ExCast field (CoSym (CoAxiom (classDictAxiomName classTyCon) typeArguments))
    _ -> foldl ExApp (foldl ExTyApp (ExVar (classDictConName classTyCon)) typeArguments) fields

-- | Bind the fields of a class dictionary in the body. The case binder has
-- the dictionary type. A newtype dictionary is not evaluated: its field is
-- the dictionary, cast to the field type, as in GHC.
matchDictionary :: TyCon -> Expr -> Binder -> Type -> [Binder] -> Expr -> ValueM Expr
matchDictionary classTyCon scrutinee caseBinder resultType fields body = do
  isNewtype <- dictionaryIsNewtype classTyCon
  case fields of
    [field]
      | isNewtype ->
          case dictionaryTypeArguments (binderType caseBinder) of
            Just typeArguments ->
              pure (ExLet (Bind field (ExCast scrutinee (CoAxiom (classDictAxiomName classTyCon) typeArguments))) body)
            Nothing -> failValue ("the dictionary of " <> T.unpack (Tc.tyConName classTyCon) <> " does not have its class type")
    _ -> pure (caseFromList scrutinee (Just caseBinder) resultType [Alt (AltData (classDictConName classTyCon)) [] fields body])
  where
    dictionaryTypeArguments = go []
      where
        go arguments ty =
          case ty of
            TyApp function argument -> go (argument : arguments) function
            TyCon name
              | name == classDictTypeName classTyCon -> Just arguments
            _ -> Nothing

-- | One entry of the call stack of an occurrence with @HasCallStack@. The
-- site is two literals, and the pushCallSite# function of
-- @GHC.Internal.Stack.Types@ reads them. The occurrences of a module share
-- the second literal. A program has many occurrences, so an expression that
-- makes the location here would be a large part of its code.
desugarCallStackPush :: (Text, Text) -> Text -> Ev.CallSite -> Ev.EvTerm -> ValueM Expr
desugarCallStackPush (packageName, moduleName') function site parent = do
  parent' <- desugarEvidence parent
  (currentPackage, currentModule) <- gets vsModuleOrigin
  let number select = T.pack (show (select site))
  siteLiteral <- desugarUtf8AddrLiteral (T.intercalate "\n" [function, number Ev.callSiteStartLine, number Ev.callSiteStartColumn, number Ev.callSiteEndLine, number Ev.callSiteEndColumn])
  fileLiteral <- desugarUtf8AddrLiteral (T.intercalate "\n" [packageIdText currentPackage, currentModule, Ev.callSiteFile site])
  pure (foldl ExApp (ExVar (Name "pushCallSite#" SortValue (OriginTop (PackageId packageName) moduleName'))) [siteLiteral, fileLiteral, parent'])

-- | The call stack of an occurrence that starts a new stack.
desugarCallStackEmpty :: (Text, Text) -> ValueM Expr
desugarCallStackEmpty (packageName, moduleName') =
  pure (ExVar (Name "emptyCallStack" SortValue (OriginTop (PackageId packageName) moduleName')))

-- | A boxed string literal, for source literals and compiler-generated code
-- alike.
--
-- Like GHC, a literal of at most one character is a spelled-out list, and a
-- longer literal is unpacked at run time from a NUL-terminated @Addr#@
-- literal. A literal made only of characters between @\\1@ and @\\127@ is
-- stored as Latin-1; any other literal is stored as modified UTF-8, where
-- the NUL character is encoded as the overlong two-byte sequence
-- @0xC0 0x80@ so that it never terminates the string.
desugarStringValue :: Text -> ValueM Expr
desugarStringValue = desugarStringCharacters . T.unpack

-- | As 'desugarStringValue', for characters that can be surrogates.
desugarStringCharacters :: [Char] -> ValueM Expr
desugarStringCharacters value = do
  charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
  kinds <- valueKinds
  case value of
    _ : _ : _ -> desugarPackedString value Nothing
    _ -> do
      charName <- primitiveName "GHC.Types" "Char" SortTypeConstructor
      charConstructor <- boxedCharConstructor
      representation <- convertRuntimeRep (wordRep kinds)
      desugarFcList
        (TyCon charName)
        [ExApp (ExVar charConstructor) (ExLit (LitChar representation character) charHashType) | character <- value]

-- | The site of a static form, as an @Addr#@ literal with four lines: the
-- unit, the module, the line, and the column. The staticForm function of
-- @GHC.StaticPtr.Internal@ reads it. A process that runs the same program
-- gets the same site, thus the static pointer gets the same key.
desugarStaticSite :: Maybe Syn.SourceSpan -> ValueM Expr
desugarStaticSite span' = do
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  representation <- convertRuntimeRep (addrRep kinds)
  (currentPackage, currentModule) <- gets vsModuleOrigin
  source <- gets vsModuleSource
  let (line, column) = maybe (0, 0) (\at -> (Source.locationStartLine at, Source.locationStartCol at)) (span' >>= spanLocation source)
      site = T.intercalate "\n" [packageIdText currentPackage, currentModule, T.pack (show line), T.pack (show column)]
      bytes = BS.pack (map (fromIntegral . fromEnum) (T.unpack site))
  pure (ExLit (LitAddr representation bytes) addrHashType)

-- | Encode a string literal, with an optional list suffix that stays lazy.
desugarPackedString :: [Char] -> Maybe Expr -> ValueM Expr
desugarPackedString characters suffix = do
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  let (encoding, bytes)
        | all latin1Safe characters = ("", BS.pack (map (fromIntegral . fromEnum) characters))
        | otherwise = ("Utf8", BS.concat (map modifiedUtf8 characters))
      prefix = if isJust suffix then "unpackAppendCString" else "unpackCString"
  unpackName <- primitiveName "GHC.CString" (prefix <> encoding <> "#") SortValue
  representation <- convertRuntimeRep (addrRep kinds)
  let unpacked = ExApp (ExVar unpackName) (ExLit (LitAddr representation bytes) addrHashType)
  pure (maybe unpacked (ExApp unpacked) suffix)
  where
    latin1Safe character = character >= '\1' && character <= '\127'
    modifiedUtf8 '\0' = BS.pack [0xC0, 0x80]
    -- A 'Text' cannot hold a surrogate, thus encode its three bytes here.
    modifiedUtf8 character
      | isSurrogate character = BS.pack [0xED, 0x80 + fromIntegral (code `div` 64 `mod` 64), 0x80 + fromIntegral (code `mod` 64)]
      | otherwise = TE.encodeUtf8 (T.singleton character)
      where
        code = fromEnum character

isSurrogate :: Char -> Bool
isSurrogate character = character >= '\xD800' && character <= '\xDFFF'

-- | Compact constant character prefixes, including the lists from derived Show.
-- Keep empty and single-character prefixes as constructors, as for source literals.
-- Inspect each complete prefix before its children, so one literal contains the whole prefix.
compactStringValues :: [Decl] -> ValueM [Decl]
compactStringValues declarations = do
  package <- gets (cePrimPackage . vsConvertEnv)
  let name text sort = Name text sort (OriginTop package "GHC.Types")
      charType = TyCon (name "Char" SortTypeConstructor)
      cons = ExTyApp (ExVar (name ":" SortDataConstructor)) charType
      nil = ExTyApp (ExVar (name "[]" SortDataConstructor)) charType
      charConstructor = name "C#" SortDataConstructor
      wordRepresentation = TyCon (name "WordRep" SortDataConstructor)
      stringPrefix expression =
        case expression of
          ExApp (ExApp constructor (ExApp (ExVar boxed) (ExLit (LitChar representation character) _))) rest
            | constructor == cons,
              boxed == charConstructor,
              representation == wordRepresentation ->
                let (characters, suffix) = stringPrefix rest
                 in (character : characters, suffix)
          _ -> ([], expression)
      compact expression
        | (characters@(_ : _ : _), rest) <- stringPrefix expression = do
            suffix <- if rest == nil then pure Nothing else Just <$> compact rest
            desugarPackedString characters suffix
        | otherwise =
            case expression of
              ExApp function argument -> ExApp <$> compact function <*> compact argument
              ExTyApp function argument -> (`ExTyApp` argument) <$> compact function
              ExLam binder body -> ExLam binder <$> compact body
              ExTyLam binder body -> ExTyLam binder <$> compact body
              ExLet binding body -> ExLet <$> compactBind binding <*> compact body
              ExRec bindings body -> ExRec <$> mapM compactBind bindings <*> compact body
              ExCase scrutinee binder alternatives ->
                ExCase <$> compact scrutinee <*> pure binder <*> mapM compactAlt alternatives
              ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> compact scrutinee
              ExCast body coercion -> (`ExCast` coercion) <$> compact body
              ExPack packageType witness body -> ExPack packageType witness <$> compact body
              ExUnpack typeBinder binder packed body -> ExUnpack typeBinder binder <$> compact packed <*> compact body
              ExForeignCall call types arguments -> ExForeignCall call types <$> mapM compact arguments
              _ -> pure expression
      compactBind binding = do
        rhs <- compact (bindRhs binding)
        pure binding {bindRhs = rhs}
      compactAlt alternative = do
        rhs <- compact (altRhs alternative)
        pure alternative {altRhs = rhs}
      compactDecl declaration =
        case declaration of
          DeclVal value -> do
            body <- compact (valBody value)
            pure (DeclVal value {valBody = body})
          _ -> pure declaration
  mapM compactDecl declarations

-- | The dictionary of a @KnownNat@, @KnownSymbol@, or @KnownChar@
-- constraint.
--
-- The class has one field, which is the literal's value, so the dictionary
-- is its constructor applied to the literal type and that value. A natural
-- goes through the 'Integer' builder, which already spells a value past
-- @maxWord@, and then through the primitive conversion.
desugarTypeLitEvidence :: Maybe (Text, Text) -> TcType -> Tc.TyLit -> ValueM Expr
desugarTypeLitEvidence origin ty literal = do
  charHashType <- TyCon <$> primitiveName "GHC.Prim" "Char#" SortTypeConstructor
  (className, value) <-
    case literal of
      Tc.TyLitNat natural -> do
        integer <- desugarIntegerLiteral natural
        convert <- primitiveName "GHC.Prim.Natural" "naturalFromInteger#" SortValue
        pure ("KnownNat", ExApp (ExVar convert) integer)
      Tc.TyLitSymbol symbol -> ("KnownSymbol",) <$> desugarStringValue symbol
      Tc.TyLitChar character -> do
        kinds <- valueKinds
        constructor <- boxedCharConstructor
        representation <- convertRuntimeRep (wordRep kinds)
        pure ("KnownChar", ExApp (ExVar constructor) (ExLit (LitChar representation character) charHashType))
  classOrigin <-
    case origin of
      Just (packageName, moduleName') -> pure (PackageId packageName, moduleName')
      Nothing -> failValue ("type-literal evidence has no origin for " <> T.unpack className)
  let (package, moduleName') = classOrigin
      classTyCon = mkTyConWithOrigin package moduleName' className 1
  typeArguments <- convertTyConApplicationArguments classTyCon [ty]
  buildDictionary classTyCon typeArguments [value]

desugarTypeableLiteral :: Maybe (Text, Text) -> TcType -> Maybe (Text, Text) -> Text -> Ev.EvTerm -> ValueM Expr
desugarTypeableLiteral origin ty helperOrigin helper evidence = do
  singleton <- desugarEvidence evidence
  function <- case helperOrigin of
    Just (packageName, moduleName') -> pure (Name helper SortValue (OriginTop (PackageId packageName) moduleName'))
    Nothing -> typeableName origin "Type.Reflection.Literal" helper SortValue
  argument <- convertCheckedType ty
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  typeArguments <- typeableTypeArguments className ty
  let representation = ExApp (ExTyApp (ExVar function) argument) singleton
  typeableDictionary className typeArguments representation

-- | The representation of @f x@ is @mkTrApp@ of the representations of
-- @f@ and @x@.
desugarTypeableApp :: Maybe (Text, Text) -> TcType -> TcType -> Ev.EvTerm -> Ev.EvTerm -> ValueM Expr
desugarTypeableApp origin function argument functionEvidence argumentEvidence = do
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  selector <- typeableName origin "Type.Reflection" "typeRep#" SortValue
  application <- typeableName origin "Type.Reflection" "mkTrApp" SortValue
  let ty = Tc.mkAppTy function argument
  functionArguments <- typeableTypeArguments className function
  argumentArguments <- typeableTypeArguments className argument
  resultArguments <- typeableTypeArguments className ty
  case (functionArguments, argumentArguments, resultArguments) of
    ([_, functionType], [argumentKind, argumentType], [resultKind, _]) -> do
      functionDictionary <- desugarEvidence functionEvidence
      argumentDictionary <- desugarEvidence argumentEvidence
      let functionRep = ExApp (foldl ExTyApp (ExVar selector) functionArguments) functionDictionary
          argumentRep = ExApp (foldl ExTyApp (ExVar selector) argumentArguments) argumentDictionary
          representation =
            ExApp (ExApp (foldl ExTyApp (ExVar application) [argumentKind, resultKind, functionType, argumentType]) functionRep) argumentRep
      typeableDictionary className resultArguments representation
    _ -> failValue "Typeable evidence for an application has no kind arguments"

desugarTypeableEvidence :: Maybe (Text, Text) -> TcType -> Ev.TypeableTyCon -> [(TcType, Ev.EvTerm)] -> [Ev.EvTerm] -> ValueM Expr
desugarTypeableEvidence origin rawTy constructor kindArguments argumentEvidence = do
  let ty = kindedTypeableType rawTy kindArguments
  (_, _, _, argumentTypes) <- typeableTypeView ty
  unless (length argumentTypes == length argumentEvidence) (failValue "Typeable evidence argument count does not match its type")
  argumentRepresentations <- zipWithM (desugarTypeableArgument origin) argumentTypes argumentEvidence
  kindRepresentations <- mapM (uncurry (desugarTypeableArgument origin)) kindArguments
  representation <- desugarTypeRepresentation origin ty constructor kindRepresentations argumentRepresentations
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  typeArguments <- typeableTypeArguments className ty
  typeableDictionary className typeArguments representation

desugarTypeableArgument :: Maybe (Text, Text) -> TcType -> Ev.EvTerm -> ValueM Expr
desugarTypeableArgument origin rawTy evidence = do
  dictionary <- desugarEvidence evidence
  selector <- typeableName origin "Type.Reflection" "typeRep#" SortValue
  className <- typeableName origin "Type.Reflection" "Typeable" SortTypeConstructor
  someTypeRepConstructor <- typeableName origin "Type.Reflection" "SomeTypeRep" SortDataConstructor
  let ty = case evidence of
        Ev.EvTypeable _ _ _ kindArguments _ -> kindedTypeableType rawTy kindArguments
        _ -> rawTy
  typeArguments <- typeableTypeArguments className ty
  let typeRepValue = ExApp (foldl ExTyApp (ExVar selector) typeArguments) dictionary
  pure (ExApp (foldl ExTyApp (ExVar someTypeRepConstructor) typeArguments) typeRepValue)

-- | A type constructor application with the kind arguments that the
-- @Typeable@ evidence of the application records. A saturated application
-- has no kind arguments of its own. Its argument types do not always fix
-- them: in @Location (Tok "base")@ with @data family Tok (arg :: Symbol) ::
-- k@, only the position of @Tok "base"@ fixes @k@. The type checker records
-- that kind in the evidence.
kindedTypeableType :: TcType -> [(TcType, Ev.EvTerm)] -> TcType
kindedTypeableType ty kindArguments =
  case Tc.collectTypeApplications ty of
    (TcTyCon tyCon arguments, appliedArguments)
      | not (null kindArguments) ->
          foldl TcAppTy (TcKindedTyCon tyCon (map fst kindArguments)) (arguments <> appliedArguments)
    _ -> ty

desugarTypeRepresentation :: Maybe (Text, Text) -> TcType -> Ev.TypeableTyCon -> [Expr] -> [Expr] -> ValueM Expr
desugarTypeRepresentation origin ty constructor kindRepresentations arguments = do
  someTypeRepName <- typeableName origin "Type.Reflection" "SomeTypeRep" SortTypeConstructor
  typeRepConstructor <- typeableName origin "Type.Reflection" "TypeRep" SortDataConstructor
  tyCon <- desugarTypeableTyCon constructor
  argumentList <- desugarFcList (TyCon someTypeRepName) arguments
  typeArguments <- typeableTypeArguments typeRepConstructor ty
  kindArguments <- desugarFcList (TyCon someTypeRepName) kindRepresentations
  pure (ExApp (ExApp (ExApp (foldl ExTyApp (ExVar typeRepConstructor) typeArguments) tyCon) kindArguments) argumentList)

-- | Convert the checked constructor metadata into runtime values.
desugarTypeableTyCon :: Ev.TypeableTyCon -> ValueM Expr
desugarTypeableTyCon (Ev.TypeableTyCon constructor arity kind) = do
  tyConConstructor <- primitiveName "GHC.Types" "TyCon" SortDataConstructor
  moduleConstructor <- primitiveName "GHC.Types" "Module" SortDataConstructor
  packageName <- desugarTrName (packageIdText (tyConPackageId constructor))
  moduleValue <- desugarTrName (tyConModuleName constructor)
  nameValue <- desugarTrName (tyConName constructor)
  kindArgs <- desugarTypeableIntHash arity
  kindRep <- desugarTypeableKind kind
  word64Type <- TyCon <$> primitiveName "GHC.Prim" "Word64#" SortTypeConstructor
  word64Representation <- convertRuntimeRep . word64Rep =<< valueKinds
  let modul = foldl ExApp (ExVar moduleConstructor) [packageName, moduleValue]
      word value = ExLit (LitInt word64Representation (toInteger value)) word64Type
      (high, low) = typeableFingerprint constructor
  pure (foldl ExApp (ExVar tyConConstructor) [word high, word low, modul, nameValue, kindArgs, kindRep])

-- | The fingerprint of a type constructor. It must be the same as the
-- fingerprint that @mkTyCon@ of @Type.Reflection.Unsafe@ makes at run time:
-- the hash of @GHC.Fingerprint@ on the UTF-8 text of the three names, with a
-- NUL between them. The hash is FNV-1a from two offset bases.
typeableFingerprint :: Tc.TyCon -> (Word64, Word64)
typeableFingerprint constructor = (lane offsetBasis, lane (offsetBasis `xor` 0x9e3779b97f4a7c15))
  where
    bytes = TE.encodeUtf8 (T.intercalate "\NUL" [packageIdText (tyConPackageId constructor), tyConModuleName constructor, tyConName constructor])
    lane basis = BS.foldl' (\hash byte -> (hash `xor` fromIntegral byte) * 0x100000001b3) basis bytes
    offsetBasis = 0xcbf29ce484222325

desugarTypeableInt :: Int -> ValueM Expr
desugarTypeableInt value = do
  constructor <- primitiveName "GHC.Types" "I#" SortDataConstructor
  ExApp (ExVar constructor) <$> desugarTypeableIntHash value

desugarTypeableIntHash :: Int -> ValueM Expr
desugarTypeableIntHash value = do
  intHashType <- TyCon <$> primitiveName "GHC.Prim" "Int#" SortTypeConstructor
  kinds <- valueKinds
  representation <- convertRuntimeRep (intRep kinds)
  pure (ExLit (LitInt representation (fromIntegral value)) intHashType)

desugarTypeableKind :: Ev.TypeableKind -> ValueM Expr
desugarTypeableKind kind =
  case kind of
    Ev.TypeableKindVar index -> do
      -- The field of 'KindRepVar' is a strict 'Int', which aihc-tc can
      -- unpack. The argument then is the 'Int#' itself.
      constructor <- primitiveName "GHC.Types" "KindRepVar" SortDataConstructor
      info <- constructorInfoByName constructor
      argument <- case info of
        Just constructorInfo' | not (all (repIsStored . dcfiRep) (dciFields constructorInfo')) -> desugarTypeableIntHash index
        _ -> desugarTypeableInt index
      pure (ExApp (ExVar constructor) argument)
    Ev.TypeableKindType representation -> construct "KindRepTYPE" . (: []) =<< runtimeValue representation
    Ev.TypeableKindFun argument result -> do
      left <- desugarTypeableKind argument
      right <- desugarTypeableKind result
      construct "KindRepFun" [left, right]
    Ev.TypeableKindApp function argument -> do
      left <- desugarTypeableKind function
      right <- desugarTypeableKind argument
      construct "KindRepApp" [left, right]
    Ev.TypeableKindCon constructor arguments -> do
      con <- desugarTypeableTyCon constructor
      args <- mapM desugarTypeableKind arguments
      kindName <- primitiveName "GHC.Types" "KindRep" SortTypeConstructor
      argList <- desugarFcList (TyCon kindName) args
      construct "KindRepTyConApp" [con, argList]
    Ev.TypeableKindLit literal -> do
      -- The text is the source text of the literal.
      let (sort, text) = case literal of
            Tc.TyLitNat natural -> ("TypeLitNat", show natural)
            Tc.TyLitSymbol symbol -> ("TypeLitSymbol", show (T.unpack symbol))
            Tc.TyLitChar character -> ("TypeLitChar", show character)
      sortValue <- construct sort []
      textValue <- desugarStringValue (T.pack text)
      construct "KindRepTypeLitD" [sortValue, textValue]
  where
    construct name arguments = do
      constructor <- primitiveName "GHC.Types" name SortDataConstructor
      pure (foldl ExApp (ExVar constructor) arguments)
    runtimeValue (TcTyCon constructor arguments) = do
      values <- mapM runtimeValue arguments
      construct (tyConName constructor) values
    runtimeValue ty = failValue ("runtime representation is not concrete: " <> show ty)

-- | A @GHC.Types.TrName@ holding a name. A name of ASCII characters other
-- than NUL is a static C string, thus a Typeable comparison reads its bytes
-- and allocates no list. Any other name uses the dynamic form with a list,
-- which is what 'desugarStringValue' builds.
desugarTrName :: Text -> ValueM Expr
desugarTrName value
  | T.all (\character -> character >= '\1' && character <= '\127') value = do
      constructor <- primitiveName "GHC.Types" "TrNameS" SortDataConstructor
      addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
      representation <- convertRuntimeRep . addrRep =<< valueKinds
      let bytes = BS.pack (map (fromIntegral . fromEnum) (T.unpack value))
      pure (ExApp (ExVar constructor) (ExLit (LitAddr representation bytes) addrHashType))
  | otherwise = do
      constructor <- primitiveName "GHC.Types" "TrNameD" SortDataConstructor
      ExApp (ExVar constructor) <$> desugarStringValue value

desugarFcList :: Type -> [Expr] -> ValueM Expr
desugarFcList elementType elements = do
  nilName <- primitiveName "GHC.Types" "[]" SortDataConstructor
  consName <- primitiveName "GHC.Types" ":" SortDataConstructor
  let nil = ExTyApp (ExVar nilName) elementType
      cons item = ExApp (ExApp (ExTyApp (ExVar consName) elementType) item)
  pure (foldr cons nil elements)

-- | A name of the Typeable machinery, in the module that the evidence came
-- from or in the fallback module.
--
-- A name reached this way does not go through the export list of the module
-- that defines it, so the module has to keep it public.
typeableName :: Maybe (Text, Text) -> Text -> Text -> Sort -> ValueM Name
typeableName origin fallbackModule name sort =
  case origin of
    Just (packageName, moduleName') ->
      let selectedModule = if fallbackModule == "Type.Reflection" then moduleName' else fallbackModule
       in pure (Name name sort (OriginTop (PackageId packageName) selectedModule))
    Nothing -> failValue ("Typeable evidence has no origin for " <> T.unpack name)

-- | The @Typeable@ dictionary of a type representation.
typeableDictionary :: Name -> [Type] -> Expr -> ValueM Expr
typeableDictionary className typeArguments representation = case nameOrigin className of
  OriginTop package moduleName' ->
    buildDictionary (mkTyConWithOrigin package moduleName' (nameText className) 1) typeArguments [representation]
  _ -> failValue "Typeable class has no module origin"

-- | Use the checked kind scheme of a Typeable support type.
typeableTypeArguments :: Name -> TcType -> ValueM [Type]
typeableTypeArguments name argument = case nameOrigin name of
  OriginTop package moduleName' ->
    convertTyConApplicationArguments (mkTyConWithOrigin package moduleName' (nameText name) 1) [argument]
  _ -> failValue "Typeable support type has no module origin"

-- | The type constructor of a type and its arguments, with the package and
-- the module that name the constructor.
typeableTypeView :: TcType -> ValueM (Text, Text, Text, [TcType])
typeableTypeView ty =
  case Tc.collectTypeApplications ty of
    (TcTyCon tyCon arguments, appliedArguments) ->
      pure (packageIdText (tyConPackageId tyCon), tyConModuleName tyCon, tyConName tyCon, arguments <> appliedArguments)
    -- The evidence contains the kind arguments of a partial application.
    (TcKindedTyCon tyCon _, arguments) ->
      pure (packageIdText (tyConPackageId tyCon), tyConModuleName tyCon, tyConName tyCon, arguments)
    (TcFunTy argument result, []) -> do
      package <- gets (cePrimPackage . vsConvertEnv)
      pure (packageIdText package, "GHC.Types", "(->)", [argument, result])
    -- The bare arrow, or the arrow applied to its argument type only.
    (TcArrowTy, arguments) -> do
      package <- gets (cePrimPackage . vsConvertEnv)
      pure (packageIdText package, "GHC.Types", "(->)", arguments)
    _ -> failValue ("cannot construct Typeable evidence for " <> show ty)

desugarResolvedOccurrence :: TcAnnotation -> Resolved -> ValueM Expr
desugarResolvedOccurrence annotation resolution = do
  name <- resolvedAnnotationName resolution
  types <- mapM convertCheckedType (tcAnnTypeArgs annotation)
  evidence <- mapM desugarEvidence (tcAnnEvidenceTerms annotation)
  desugarTermReference name types evidence (seqTermArgumentTypes annotation)

resolvedAnnotationName :: Resolved -> ValueM Name
resolvedAnnotationName resolution =
  case resolutionTarget resolution of
    EntityGlobal global -> pure (globalFcName global)
    local@EntityLocal {} ->
      binderName . fst <$> lookupLocal local (displayIdentifier (resolutionIdentifier resolution))
    EntitySyntax -> failValue ("syntax identifier reached ordinary occurrence " <> T.unpack (displayIdentifier (resolutionIdentifier resolution)))

desugarOverloadedInteger :: TcAnnotation -> Resolved -> Integer -> ValueM Expr
desugarOverloadedInteger annotation resolution value = do
  known <- knownIntegerLiteral annotation resolution value
  case known of
    Just literal -> pure literal
    Nothing -> do
      fromIntegerExpression <- desugarResolvedOccurrence annotation resolution
      integer <- desugarIntegerLiteral value
      pure (ExApp fromIntegerExpression integer)

-- | An overloaded fractional literal applies fromRational to a Rational.
--
-- The Rational is the ratio of the numerator and the denominator of the
-- literal. Both are Integer literals.
-- | An overloaded string literal applies fromString to a String.
--
-- The argument type is the String of the method, so the literal is the
-- ordinary [Char] desugaring.
desugarOverloadedString :: TcAnnotation -> Resolved -> [Char] -> ValueM Expr
desugarOverloadedString annotation resolution value = do
  fromStringExpression <- desugarResolvedOccurrence annotation resolution
  string <- desugarStringCharacters value
  pure (ExApp fromStringExpression string)

desugarOverloadedRational :: TcAnnotation -> Resolved -> Rational -> ValueM Expr
desugarOverloadedRational annotation resolution value = do
  fromRationalExpression <- desugarResolvedOccurrence annotation resolution
  rational <- desugarRationalLiteral value
  pure (ExApp fromRationalExpression rational)

desugarRationalLiteral :: Rational -> ValueM Expr
desugarRationalLiteral value = do
  constructor <- primitiveName "GHC.Prim.Real" ":%" SortDataConstructor
  package <- gets (cePrimPackage . vsConvertEnv)
  integerType <- convertCheckedType (TcTyCon (mkTyConWithOrigin package "GHC.Prim.Integer" "Integer" 0) [])
  numeratorExpression <- desugarIntegerLiteral (numerator value)
  denominatorExpression <- desugarIntegerLiteral (denominator value)
  pure (ExApp (ExApp (ExTyApp (ExVar constructor) integerType) numeratorExpression) denominatorExpression)

desugarIntegerLiteral :: Integer -> ValueM Expr
desugarIntegerLiteral value = do
  intHashType <- TyCon <$> primitiveName "GHC.Prim" "Int#" SortTypeConstructor
  wordHashType <- TyCon <$> primitiveName "GHC.Prim" "Word#" SortTypeConstructor
  constructor <- primitiveName "GHC.Prim.Integer" "IS" SortDataConstructor
  addrHashType <- TyCon <$> primitiveName "GHC.Prim" "Addr#" SortTypeConstructor
  kinds <- valueKinds
  intRepresentation <- convertRuntimeRep (intRep kinds)
  wordRepresentation <- convertRuntimeRep (wordRep kinds)
  addrRepresentation <- convertRuntimeRep (addrRep kinds)
  let small integer = ExApp (ExVar constructor) (ExLit (LitInt intRepresentation integer) intHashType)
      int integer = ExLit (LitInt intRepresentation integer) intHashType
      coreName text = Name text SortValue (nameOrigin constructor)
      apply name = foldl ExApp (ExVar (coreName name))
      word integer = ExLit (LitInt wordRepresentation integer) wordHashType
      sign = if value < 0 then 0 else 1
      magnitude = abs value
      limbs = magnitudeLimbs magnitude
      -- A literal above two words is static data and one call, not code for each limb.
      limbBytes = BS.pack (concatMap limbLittleEndianBytes limbs)
  pure
    ( if value >= minInt && value <= maxInt
        then small value
        else
          if magnitude <= maxWord
            then apply "integerFromTwoWords#" [int sign, word 0, word magnitude]
            else
              apply
                "integerFromLimbs#"
                [ int sign,
                  ExLit (LitAddr addrRepresentation limbBytes) addrHashType,
                  int (fromIntegral (length limbs))
                ]
    )
  where
    wordBase = 18446744073709551616
    maxWord = wordBase - 1
    magnitudeLimbs 0 = []
    magnitudeLimbs integer =
      let (high, low) = integer `quotRem` wordBase
       in low : magnitudeLimbs high
    limbLittleEndianBytes limb =
      [fromIntegral ((limb `div` (256 ^ index)) `mod` 256) | index <- [0 .. 7 :: Int]]
    maxInt = 9223372036854775807
    minInt = -9223372036854775808

-- | Give dictionary evidence a local binder before the cast.
withCoercion :: Ev.Coercion -> (Coercion -> ValueM Expr) -> ValueM Expr
withCoercion proof use = do
  (converted, bindings) <- convertCoercion proof
  body <- use converted
  pure (foldr ExLet body bindings)

convertCoercion :: Ev.Coercion -> ValueM (Coercion, [Bind])
convertCoercion = convertCoercionWithExpectedKind Nothing

-- | Convert a coercion at the kind of its two sides. When the place of the
-- coercion does not give the kind, a side of the coercion gives it. The
-- kind arguments of a partial application such as @M1 (K1 a)@ need it:
-- the arguments alone do not determine them.
convertCoercionWithExpectedKind :: Maybe TcType -> Ev.Coercion -> ValueM (Coercion, [Bind])
convertCoercionWithExpectedKind expectedKind coercion = do
  sideKind <- coercionKind coercion
  convertCoercionAtKind (expectedKind <|> sideKind) coercion

-- | The kind of the two sides of a coercion, when a side gives it. A kind
-- that contains a kind variable of a constructor in the side is not
-- determined, and it is no kind.
coercionKind :: Ev.Coercion -> ValueM (Maybe TcType)
coercionKind coercion = do
  env <- gets vsConvertEnv
  pure $ do
    side <- coercionSideType coercion
    kind <- either (const Nothing) Just (typeKindInEnv env side)
    let open = Tc.argumentKindVariablesWith (ceKindLookup env) side
    if any (`elem` open) (typeVariableUniques kind) then Nothing else Just kind

convertCoercionAtKind :: Maybe TcType -> Ev.Coercion -> ValueM (Coercion, [Bind])
convertCoercionAtKind expectedKind coercion =
  case coercion of
    Ev.EvidenceCo predicate evidence -> do
      expression <- desugarEvidence evidence
      binder <- freshDictionaryBinder predicate
      pure (CoVar (binderName binder), [Bind binder expression])
    Ev.GivenCo predicate -> do
      dictionaries <- gets vsDictionaries
      kinds <- valueKinds
      case Map.lookup (predicateKey kinds predicate) dictionaries of
        Just binder -> pure (CoVar (binderName binder), [])
        Nothing -> failValue ("missing given equality for " <> show predicate)
    Ev.CoVar (Ev.EvVar unique) -> pure (CoVar (Name "c" SortValue (OriginLocal unique)), [])
    -- A coercion relates types, not contexts. Thus an equality in the
    -- type is the dictionary type of the class @~@, as in an argument of
    -- a constraint tuple, and not the type of a bare proof.
    Ev.Refl ty -> (,[]) . CoRefl <$> convertNestedCached True expectedKind ty
    Ev.Sym inner -> unary CoSym inner
    Ev.Trans left right -> binary CoTrans left right
    -- A projection, an application, and an arrow have parts whose kinds
    -- are not the kind of the whole. Each part gets its own kind.
    Ev.NthCo index proof -> part (CoNth index) proof
    Ev.LeftCo proof -> part CoLeft proof
    Ev.RightCo proof -> part CoRight proof
    Ev.KindCo proof -> part CoKind proof
    -- The function of an application has an arrow kind from the kind of
    -- the argument to the kind of the application.
    Ev.AppCo function argument -> do
      argumentKind <- coercionKind argument
      let functionKind = Tc.KFun <$> argumentKind <*> expectedKind
      -- The argument proof gives a visible dependent binder at its
      -- position. See 'convertApplicationFunction'.
      (functionProof, functionBindings) <- case function of
        Ev.Refl ty -> do
          env <- gets vsConvertEnv
          (,[]) . CoRefl <$> liftEither (convertApplicationFunction env functionKind ty)
        _ -> convertCoercionWithExpectedKind functionKind function
      (argumentProof, argumentBindings) <- convertCoercionWithExpectedKind argumentKind argument
      pure (CoApp functionProof argumentProof, functionBindings <> argumentBindings)
    Ev.FunCo domain range -> do
      (domainProof, domainBindings) <- convertCoercion domain
      (rangeProof, rangeBindings) <- convertCoercion range
      pure (CoFun domainProof rangeProof, domainBindings <> rangeBindings)
    Ev.ForAllCo tyVar body ->
      withTypeVariables [tyVar] $ do
        binder <- convertTypeBinder tyVar
        (converted, bindings) <- convertCoercion body
        pure (CoForAll binder converted, bindings)
    Ev.TyConAppCo tyCon types arguments kindProofs -> do
      env <- gets vsConvertEnv
      argumentKinds <- liftEither (visibleArgumentKinds env tyCon types expectedKind)
      converted <- zipWithM convertCoercionWithExpectedKind (map Just argumentKinds <> repeat Nothing) arguments
      -- The type checker gives a proof for each kind argument when the two
      -- sides have different kind arguments, and when the application keeps
      -- kind arguments that the visible arguments do not give, as the
      -- promoted @'Custom \@t s@. Otherwise the arguments give the kinds.
      -- The proofs include one for each visible dependent binder, as the
      -- @k@ of @data V k (a :: k)@. The proof of the visible argument
      -- replaces it.
      ordered <-
        if null kindProofs
          then liftEither (tyConArguments env tyCon (length types) (\variable -> (\kind -> (CoRefl kind, [])) <$> kindVarToType env tyCon types expectedKind variable) converted)
          else do
            variables <- liftEither (extraKindVarsCovering env tyCon 0 [])
            if length kindProofs == length variables
              then do
                proofsConverted <- mapM convertCoercion kindProofs
                let byVariable = Map.fromList (zip (map tvUnique variables) proofsConverted)
                    kindProof variable = maybe (Left ("no kind argument proof for " <> T.unpack (tyConName tyCon))) Right (Map.lookup (tvUnique variable) byVariable)
                liftEither (tyConArguments env tyCon (length types) kindProof converted)
              else failValue ("kind argument proofs do not match the kind arguments of " <> T.unpack (tyConName tyCon))
      typeEnv <- gets vsTypeEnv
      let name = tyConNameFc env tyCon
          proofs = map fst ordered
          headerArity header = case TypeOf.viewForAll typeEnv header of
            Just (_, body) -> 1 + headerArity body
            Nothing -> case TypeOf.viewFun typeEnv header of
              Just (_, _, _, result) -> 1 + headerArity result
              Nothing -> 0
          arity = maybe (length proofs) headerArity (TypeOf.lookupHeaderType typeEnv name)
          proof
            | length types < Tc.tyConArity tyCon || length proofs < arity = foldl CoApp (CoRefl (TyCon name)) proofs
            | otherwise = CoTyConApp name proofs
      pure (proof, concatMap snd ordered)
    Ev.AxiomInstCo key arguments -> do
      let name = lookupAxiomName key
      facts <- gets vsFacts
      let axiomNewtype =
            case (name, T.stripPrefix "$ax$" (nameText name)) of
              (Name _ SortAxiom (OriginTop package moduleName'), Just typeName) -> newtypeOfAxiom package moduleName' typeName facts
              _ -> Nothing
      converted <- case axiomNewtype of
        Just info -> do
          env <- gets vsConvertEnv
          variables <- liftEither (telescopeTyVars env (dtiTyCon info) (dtiTyVars info))
          let result = TcTyCon (dtiTyCon info) (map TcTyVar (dtiTyVars info))
          convertCheckedTypeArguments (foldr TcForAllTy result variables) arguments
        Nothing -> mapM convertCheckedType arguments
      pure (CoAxiom name converted, [])
  where
    part constructor proof = do
      (converted, bindings) <- convertCoercion proof
      pure (constructor converted, bindings)
    unary constructor proof = do
      (converted, bindings) <- convertCoercionWithExpectedKind expectedKind proof
      pure (constructor converted, bindings)
    binary constructor left right = do
      (leftProof, leftBindings) <- convertCoercionWithExpectedKind expectedKind left
      (rightProof, rightBindings) <- convertCoercionWithExpectedKind expectedKind right
      pure (constructor leftProof rightProof, leftBindings <> rightBindings)

-- | The type on one side of a coercion, when the coercion tells it
-- without a solver. The two sides of a coercion have the same kind, thus
-- either side gives the kind of the coercion.
coercionSideType :: Ev.Coercion -> Maybe TcType
coercionSideType coercion =
  case coercion of
    Ev.Refl ty -> Just ty
    Ev.GivenCo (EqPred left _) -> Just left
    Ev.EvidenceCo (EqPred left _) _ -> Just left
    Ev.Sym inner -> coercionSideType inner
    Ev.Trans left right -> coercionSideType left <|> coercionSideType right
    Ev.TyConAppCo tyCon types _ _ -> Just (TcTyCon tyCon types)
    -- An application of a type constructor stays one application, because
    -- a later argument can determine the kind of an earlier one.
    Ev.AppCo function argument -> applyType <$> coercionSideType function <*> coercionSideType argument
    Ev.FunCo domain range -> TcFunTy <$> coercionSideType domain <*> coercionSideType range
    _ -> Nothing
  where
    applyType function argument =
      case function of
        TcKindedTyCon {} -> TcAppTy function argument
        TcTyConApp tyCon kindArguments arguments -> TcTyConApp tyCon kindArguments (arguments <> [argument])
        _ -> TcAppTy function argument

resolvedTermName :: Syn.Name -> ValueM Name
resolvedTermName sourceName =
  case Syn.termResolved sourceName of
    Just resolution ->
      case resolutionTarget resolution of
        EntityGlobal global -> pure (globalFcName global)
        EntitySyntax -> failValue ("syntax identifier reached ordinary term " <> T.unpack (Syn.nameText sourceName))
        local@EntityLocal {} ->
          binderName . fst <$> lookupLocal local (Syn.nameText sourceName)
    Nothing -> failValue ("missing resolved value " <> T.unpack (Syn.nameText sourceName))

-- | The System FC name of a top-level entity.
globalFcName :: GlobalName -> Name
globalFcName global =
  Name
    (globalNameText global)
    (spelledSort (globalNameText global))
    (OriginTop (globalNamePackage global) (globalNameModule global))

-- | The sort of a name, from its spelling: a data constructor starts with
-- an upper-case letter, a colon, or the bracket of a built-in constructor.
spelledSort :: Text -> Sort
spelledSort text =
  case T.uncons text of
    Just (first, _)
      | first == ':' || first == '[' || first == '(' || isUpper first -> SortDataConstructor
    _ -> SortValue

topName :: (PackageId, Text) -> Text -> Name
topName (package, moduleName') name = Name name SortValue (OriginTop package moduleName')

primitiveName :: Text -> Text -> Sort -> ValueM Name
primitiveName moduleName' name sort = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (Name name sort (OriginTop package moduleName'))

boxedCharConstructor :: ValueM Name
boxedCharConstructor = primitiveName "GHC.Types" "C#" SortDataConstructor

boxedCharFieldType :: ValueM TcType
boxedCharFieldType = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (TcTyCon (mkTyConWithOrigin package "GHC.Prim" "Char#" 0) [])

freshArgument :: Int -> TcType -> ValueM Binder
freshArgument index = freshBinder (argumentName index)

argumentName :: Int -> Text
argumentName index
  | index < 3 = T.singleton (['x', 'y', 'z'] !! index)
  | otherwise = "x" <> T.pack (show (index - 2))

-- | A binder of the evidence for a predicate. See 'evidenceBinderText'.
freshDictionaryBinder :: Pred -> ValueM Binder
freshDictionaryBinder predicate = do
  unique <- freshUnique
  env <- gets vsConvertEnv
  ty <- liftEither (convertPred env predicate)
  pure (Binder (Name (evidenceBinderText ty) SortValue (OriginLocal unique)) ty)

-- | A binder of evidence that has the checked type. See 'evidenceBinderText'.
freshEvidenceBinder :: TcType -> ValueM Binder
freshEvidenceBinder ty = do
  unique <- freshUnique
  converted <- convertCheckedType ty
  pure (Binder (Name (evidenceBinderText converted) SortValue (OriginLocal unique)) converted)

-- | The name of a binder of evidence, from its System FC type. All
-- evidence binders use this one scheme. A class dictionary is @$d@ and
-- the class name, such as @$dOrd@. An equality proof is @$co@. Other
-- evidence is @$d@. A quantified constraint takes the name of its head.
evidenceBinderText :: Type -> Text
evidenceBinderText ty =
  case ty of
    TyForAll _ body -> evidenceBinderText body
    TyFun _ _ _ result -> evidenceBinderText result
    TyEq {} -> "$co"
    _
      | Just name <- TypeOf.typeHead ty,
        Just className <- T.stripPrefix "$Dict$" (nameText name) ->
          "$d" <> className
      | otherwise -> "$d"

-- | The binders of the fields of a class dictionary in a dictionary match.
-- A superclass field is evidence, see 'evidenceBinderText'. A method
-- field is @$c@ and the method name, such as @$ccompare@. This is the
-- method name in the name of an instance method, such as @$fOrdInt$ccompare@.
freshDictionaryFields :: TyCon -> [TcType] -> ValueM [Binder]
freshDictionaryFields classTyCon fieldTypes = do
  methods <- gets (classMethodsOf (Tc.tyConKey classTyCon) . vsFacts)
  let superClassCount = length fieldTypes - length methods
      methodNames
        | superClassCount >= 0 = replicate superClassCount Nothing <> map Just methods
        | otherwise = map (const Nothing) fieldTypes
  convertedTypes <- dictionaryFieldTypes classTyCon fieldTypes
  zipWithM field [0 :: Int ..] (zip convertedTypes methodNames)
  where
    field index (converted, methodName) = do
      unique <- freshUnique
      let text =
            case methodName of
              Just name -> "$c" <> name
              Nothing
                | isEvidenceType converted -> evidenceBinderText converted
                | otherwise -> "$c" <> T.pack (show index)
      pure (Binder (Name text SortValue (OriginLocal unique)) converted)
    isEvidenceType converted = evidenceBinderText converted /= "$d" || isDictionaryHead converted
    isDictionaryHead converted = maybe False (T.isPrefixOf "$Dict$" . nameText) (TypeOf.typeHead converted)

freshBinder :: Text -> TcType -> ValueM Binder
freshBinder name ty = do
  unique <- freshUnique
  converted <- convertCheckedType ty
  pure (Binder (Name name SortValue (OriginLocal unique)) converted)

freshBinderFromType :: Text -> Type -> ValueM Binder
freshBinderFromType name ty = do
  unique <- freshUnique
  pure (Binder (Name name SortValue (OriginLocal unique)) ty)

freshUnique :: ValueM Unique
freshUnique = do
  next <- gets vsNextUnique
  modify' (\state -> state {vsNextUnique = next + 1})
  pure (Unique next)

requiredBinderKey :: Syn.UnqualifiedName -> ValueM Entity
requiredBinderKey name =
  maybe (failValue ("missing resolved binder " <> T.unpack (Syn.unqualifiedNameText name))) pure (binderTermKey name)

-- | Whether an expression is an application, whose type the type checker
-- can instantiate at an enclosing application.
isApplicationExpression :: Syn.Expr -> Bool
isApplicationExpression expression =
  case expression of
    Syn.ESourceSpan _ inner -> isApplicationExpression inner
    Syn.ETc _ inner -> isApplicationExpression inner
    Syn.EParen inner -> isApplicationExpression inner
    Syn.EPragma _ inner -> isApplicationExpression inner
    Syn.EApp {} -> True
    Syn.EInfix {} -> True
    _ -> False

requiredNameTermKey :: Syn.Name -> ValueM Entity
requiredNameTermKey sourceName =
  maybe (failValue ("missing resolved term " <> T.unpack (Syn.nameText sourceName))) pure (nameTermKey sourceName)

binderTermKey :: Syn.UnqualifiedName -> Maybe Entity
binderTermKey name = do
  resolution <- unqualifiedTermResolution name
  resolutionTermKey resolution

nameTermKey :: Syn.Name -> Maybe Entity
nameTermKey sourceName = do
  resolution <- Syn.termResolved sourceName
  resolutionTermKey resolution

unqualifiedTermResolution :: Syn.UnqualifiedName -> Maybe Resolved
unqualifiedTermResolution = mfilter ((== ResolutionNamespaceTerm) . resolutionNamespace) . Syn.binderResolved

-- | Built-in syntax denotes a wired constructor rather than a binder, so
-- it has no term key; an occurrence of one is desugared from its shape.
resolutionTermKey :: Resolved -> Maybe Entity
resolutionTermKey resolution =
  case resolutionTarget resolution of
    local@EntityLocal {} -> Just local
    global@EntityGlobal {} -> Just global
    EntitySyntax -> Nothing

lookupLocal :: Entity -> Text -> ValueM (Binder, TcType)
lookupLocal key displayName = do
  local <- Map.lookup key <$> gets vsLocals
  case local of
    Just entry -> pure entry
    Nothing -> failValue ("missing local value " <> T.unpack displayName)

lookupBindingType :: Entity -> ValueM TcType
lookupBindingType key = do
  local <- Map.lookup key <$> gets vsLocals
  case local of
    Just (_, ty) -> pure ty
    Nothing -> do
      types <- gets vsBindingTypes
      facts <- gets vsFacts
      case Map.lookup key types <|> importedBindingType key facts of
        Just ty -> pure ty
        Nothing -> failValue ("missing checked type for " <> show key)

-- | The checked type of a named binding, with the source name in the error.
lookupNamedBindingType :: Syn.Name -> ValueM TcType
lookupNamedBindingType name = do
  key <- requiredNameTermKey name
  local <- Map.lookup key <$> gets vsLocals
  types <- gets vsBindingTypes
  facts <- gets vsFacts
  case (snd <$> local) <|> Map.lookup key types <|> importedBindingType key facts of
    Just ty -> pure ty
    Nothing -> failValue ("missing checked type for " <> T.unpack (Syn.nameText name) <> " (" <> show key <> ")")

-- | The checked types of the binders a local declaration group introduces.
localGroupBinderTypes :: LocalValueGroup -> ValueM [(Entity, TcType)]
localGroupBinderTypes group =
  case group of
    LocalNamedGroup named -> pure [(groupKey named, groupType named)]
    LocalForcedGroup named _ -> pure [(groupKey named, groupType named)]
    LocalPatternGroup pattern' _ _ _ -> map (\(key, _, ty) -> (key, ty)) <$> patternBinderSchemes pattern'
    LocalImplicitParamGroup {} -> pure []

-- | Run an action with the checked types of more bindings in scope, for
-- type inference over an expression that is not being desugared.
withBindingTypes :: [(Entity, TcType)] -> ValueM a -> ValueM a
withBindingTypes additions action = do
  previous <- gets vsBindingTypes
  modify' (\state -> state {vsBindingTypes = foldr (uncurry Map.insert) previous additions})
  result <- action
  modify' (\state -> state {vsBindingTypes = previous})
  pure result

requiredExprType :: Syn.Expr -> ValueM TcType
requiredExprType expression =
  case exprType expression of
    Just ty -> pure ty
    Nothing -> inferExprType expression

inferExprType :: Syn.Expr -> ValueM TcType
inferExprType expression =
  case expression of
    Syn.ETc (Syn.ExprCast (TcCastAnnotation _ target)) _ -> pure target
    Syn.ETc _ inner -> inferExprType inner
    Syn.ESourceSpan _ inner -> inferExprType inner
    Syn.EVar name
      | Just key <- cmdBranchKey name -> do
          branch <- Map.lookup key <$> gets vsCmdBranches
          maybe (failValue "the branch of a case command is not in scope") (pure . fst) branch
    Syn.EVar name -> lookupNamedBindingType name
    Syn.EApp function _ -> do
      functionType <- inferExprType function
      case applicationResultType functionType of
        Just result -> pure result
        Nothing -> failValue ("application head is not a checked function: " <> show functionType)
    Syn.EInfix _ operator _ -> do
      operatorType <-
        maybe
          (lookupBindingType =<< requiredNameTermKey operator)
          (pure . tcAnnType)
          (nameAnnotation operator)
      case applicationResultType operatorType >>= applicationResultType of
        Just result -> pure result
        Nothing -> failValue ("infix operator is not a checked binary function: " <> show operatorType)
    Syn.EParen inner -> inferExprType inner
    Syn.EPragma _ inner -> inferExprType inner
    Syn.ETypeSig inner _ -> inferExprType inner
    Syn.ETypeApp inner _ -> inferExprType inner
    -- A let expression has the type of its body, which may apply one of
    -- the let's own binders, so their checked types are in scope for it.
    Syn.ELetDecls declarations body -> do
      groups <- groupLocalValues declarations
      types <- concat <$> mapM localGroupBinderTypes groups
      withBindingTypes types (inferExprType body)
    -- An if expression has the type of its branches.
    Syn.EIf _ _ _ thenExpression _ -> inferExprType thenExpression
    unsupported -> failValue ("missing checked expression type: " <> take 80 (show unsupported))

exprType :: Syn.Expr -> Maybe TcType
exprType expression =
  case expression of
    Syn.ETc info inner -> infoExprType info <|> exprType inner
    Syn.ESourceSpan _ inner -> exprType inner
    Syn.EApp function _ -> exprType function >>= applicationResultType
    Syn.EParen inner -> exprType inner
    Syn.EPragma _ inner -> exprType inner
    Syn.ELetDecls _ body -> exprType body
    Syn.EIf resultType _ _ thenExpression _ -> resultType <|> exprType thenExpression
    Syn.EMultiWayIf resultType _ -> resultType
    Syn.ELambdaPats functionType _ _ -> functionType
    Syn.ELambdaCase functionType _ -> functionType
    Syn.ELambdaCases functionType _ -> functionType
    Syn.ECase resultType _ _ -> resultType
    Syn.EDo resultType _ _ -> resultType
    Syn.EProc checked _ _ _ -> Syn.tcProcType <$> checked
    Syn.EArithSeq resultType _ _ -> resultType
    Syn.EVar name -> tcAnnType <$> nameAnnotation name
    Syn.EList annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EInt annotation _ _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EFloat annotation _ _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EChar annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ECharHash annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EString annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EStringHash annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EImplicitParam annotation _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EQuasiQuote quoteType _ _ -> quoteType
    Syn.ETHExpQuote quoteType _ -> quoteType
    Syn.ETHTypedQuote quoteType _ -> quoteType
    Syn.ETHDeclQuote quoteType _ -> quoteType
    Syn.ETHTypeQuote quoteType _ -> quoteType
    Syn.ETHPatQuote quoteType _ -> quoteType
    Syn.ETHNameQuote quoteType _ -> quoteType
    Syn.ETHTypeNameQuote quoteType _ -> quoteType
    Syn.ENegate resultType _ _ -> resultType
    Syn.EStatic resultType _ _ -> resultType
    Syn.EGetField resultType _ _ _ -> resultType
    Syn.EOverloadedLabel resultType _ _ _ -> resultType
    Syn.EGetFieldProjection annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ESectionL annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ESectionR annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ETuple annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EUnboxedSum annotation _ _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EListComp annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.EListCompParallel annotation _ _ -> tcAnnType . toTcAnnotation <$> annotation
    Syn.ETypeSig inner _ -> exprType inner
    Syn.ETypeApp inner _ -> exprType inner
    _ -> Nothing

-- | The type that an item of expression information gives. A cast gives the type
-- after the cast, so a function whose type is a family application has
-- the arrow type that the type checker proved for it.
infoExprType :: Syn.ExprTc -> Maybe TcType
infoExprType info =
  case info of
    Syn.ExprCast (TcCastAnnotation _ target) -> Just target
    Syn.ExprInst annotation -> Just (tcOccType annotation)
    Syn.ExprAbs annotation -> Just (tcAbsType annotation)
    Syn.ExprWrap wrapped -> Just (tcWrappedType wrapped)

applicationResultType :: TcType -> Maybe TcType
applicationResultType ty =
  case ty of
    TcForAllTy _ body -> applicationResultType body
    TcQualTy _ body -> applicationResultType body
    TcFunTy _ result -> Just result
    _ -> Nothing

convertCheckedType :: TcType -> ValueM Type
convertCheckedType ty =
  convertCached False Nothing ty (\env -> convertType env ty) (\message -> message <> " while converting " <> show ty)

-- | 'convertNestedTypeWithExpectedKind' with the table of closed types.
-- The first argument is 'True'. It tells the table that the conversion is
-- the nested one.
convertNestedCached :: Bool -> Maybe TcType -> TcType -> ValueM Type
convertNestedCached nested expectedKind ty =
  convertCached nested expectedKind ty (\env -> convertNestedTypeWithExpectedKind env expectedKind ty) id

-- | A conversion of a type. When the type and the expected kind are
-- closed, the conversion goes into 'vsClosedTypes', and the next
-- conversion of an equal type reads it there. Only the type variables, the
-- unresolved kind variables, and the given kinds of the environment can
-- change in a module. A closed type has no variable, so these parts of the
-- environment do not change its conversion when they are empty. Thus the
-- table is used only when the unresolved kind variables and the given
-- kinds are empty.
--
-- An application of a type constructor converts each argument through the
-- table. An open type, as @(f :+: g) p@ in a derived 'Generic', can have
-- large closed arguments. The desugarer meets each of these arguments
-- again as the type of a smaller part.
convertCached :: Bool -> Maybe TcType -> TcType -> (ConvertEnv -> Either String Type) -> (String -> String) -> ValueM Type
convertCached nested expectedKind ty convert describe = do
  env <- gets vsConvertEnv
  let usable = Map.null (ceUnresolvedKindVars env) && Map.null (ceGivenKinds env)
      key = (nested, Tc.Exact <$> expectedKind, Tc.Exact ty)
      run =
        case convert env of
          Left message -> failValue (describe message)
          Right converted -> pure converted
      runShared =
        case plainTyConApplication env ty of
          Just (tyCon, arguments) -> mapStateT (either (Left . describe) Right) $ do
            kinds <- liftEither (visibleArgumentKinds env tyCon arguments expectedKind)
            converted <- zipWithM (convertNestedCached True) (map Just kinds <> repeat Nothing) arguments
            liftEither (applyConvertedArguments env expectedKind tyCon arguments converted)
          Nothing -> run
  if not usable
    then run
    else do
      known <- gets (Map.lookup key . vsClosedTypes)
      case known of
        Just converted -> pure converted
        Nothing -> do
          converted <- runShared
          when (closedType ty && all closedType expectedKind) $
            modify' (\state -> state {vsClosedTypes = Map.insert key converted (vsClosedTypes state)})
          pure converted

-- | Whether a type has no type variable, no meta variable, no quantifier,
-- and no context, also in its kind arguments.
closedType :: TcType -> Bool
closedType ty =
  case ty of
    Tc.TcTyVar {} -> False
    Tc.TcMetaTv {} -> False
    Tc.TcTyConApp _ kindArguments arguments -> all closedType kindArguments && all closedType arguments
    Tc.TcArrowTy -> True
    Tc.TcTyLit {} -> True
    Tc.TcFunTy argument result -> closedType argument && closedType result
    Tc.TcAppTy function argument -> closedType function && closedType argument
    Tc.TcForAllTy {} -> False
    Tc.TcQualTy {} -> False

convertTypeBinder :: TyVarId -> ValueM Binder
convertTypeBinder tyVar = do
  env <- gets vsConvertEnv
  liftEither (tyVarBinder env tyVar)

convertTypeBinders :: [TyVarId] -> ValueM [Binder]
convertTypeBinders variables =
  withTypeVariables variables (mapM convertTypeBinder variables)

convertRuntimeRep :: TcType -> ValueM Type
convertRuntimeRep runtimeRep = do
  env <- gets vsConvertEnv
  liftEither (convertRep env runtimeRep)

-- | The representation and the IEEE 754 bits of a 'Float#' or 'Double#'
-- literal. A floating-point literal holds its bits, as the GRIN literals
-- do. The value rounds to the nearest float, as in GHC.
primitiveFloatLiteral :: Syn.FloatType -> Syn.FloatValue -> Maybe (TcKinds -> TcType, Integer)
primitiveFloatLiteral floatType value =
  case floatType of
    Syn.TFractional -> Nothing
    Syn.TFloatHash -> Just (floatRep, toInteger (castFloatToWord32 (fromRational (floatValueToRational value))))
    Syn.TDoubleHash -> Just (doubleRep, toInteger (castDoubleToWord64 (fromRational (floatValueToRational value))))

numericRepresentation :: TcKinds -> Syn.NumericType -> TcType
numericRepresentation kinds numericType =
  case numericType of
    Syn.TInteger -> intRep kinds
    Syn.TIntHash -> intRep kinds
    Syn.TWordHash -> wordRep kinds
    Syn.TInt8Hash -> int8Rep kinds
    Syn.TInt16Hash -> int16Rep kinds
    Syn.TInt32Hash -> int32Rep kinds
    Syn.TInt64Hash -> int64Rep kinds
    Syn.TWord8Hash -> word8Rep kinds
    Syn.TWord16Hash -> word16Rep kinds
    Syn.TWord32Hash -> word32Rep kinds
    Syn.TWord64Hash -> word64Rep kinds

withLocals :: [(Entity, (Binder, TcType))] -> ValueM a -> ValueM a
withLocals additions action = do
  previous <- gets vsLocals
  modify' (\state -> state {vsLocals = foldr (uncurry Map.insert) previous additions})
  result <- action
  modify' (\state -> state {vsLocals = previous})
  pure result

-- | Run an action with more dictionaries in scope and bind the superclass
-- projections that it shares inside its result.
--
-- The new dictionaries are in scope only inside the result, so the action
-- gets a scope of its own. A projection that names one of them then stays
-- inside the result.
withDictionaryScope :: [Dictionary] -> ValueM Expr -> ValueM Expr
withDictionaryScope additions action = withDictionaries additions (evidenceScope action)

-- | Run the body of a case alternative, or of another construct that can
-- bind evidence.
--
-- The body gets a scope of its own only when the construct binds something
-- that an evidence term can name: a dictionary, or a type variable. Most
-- alternatives bind neither, and then the body keeps the scope of the
-- enclosing binding. A projection in an alternative can therefore share the
-- binding that the body around the case already has.
withAlternativeScope :: Bool -> [Dictionary] -> ValueM Expr -> ValueM Expr
withAlternativeScope bindsTypeVariables additions action
  | not bindsTypeVariables && null additions = action
  | otherwise = withDictionaryScope additions action

-- | Give an expression its own evidence scope. A superclass projection that
-- the expression selects more than once becomes one @let@ around it.
evidenceScope :: ValueM Expr -> ValueM Expr
evidenceScope action = do
  previous <- gets vsEvidenceScope
  modify' (\state -> state {vsEvidenceScope = Just (EvidenceScope Map.empty [])})
  result <- action
  binds <- gets (maybe [] (reverse . evidenceBindsRev) . vsEvidenceScope)
  modify' (\state -> state {vsEvidenceScope = previous})
  pure (bindSharedEvidence binds result)

-- | Bind the shared projections around a body.
--
-- A projection is a short case chain, and a binding for it costs a closure.
-- A name therefore pays only from the second use, so put a projection back
-- where it stands when the body names it once, and drop it when the body
-- does not name it at all.
--
-- A later binding can name an earlier one. 'foldr' decides the innermost
-- binding first, so each decision counts the uses in every binding that
-- stays inside it.
bindSharedEvidence :: [Bind] -> Expr -> Expr
bindSharedEvidence binds result = foldr step result binds
  where
    step binding body =
      let name = binderName (bindBinder binding)
       in case countUses name body of
            0 -> body
            1 -> substituteVar name (bindRhs binding) body
            _ -> ExLet binding body

-- | Run an action with evidence sharing off. A binder inside an evidence
-- term has no place outside that term, so a projection under it stays where
-- the type checker put it.
withoutEvidenceScope :: ValueM a -> ValueM a
withoutEvidenceScope action = do
  previous <- gets vsEvidenceScope
  modify' (\state -> state {vsEvidenceScope = Nothing})
  result <- action
  modify' (\state -> state {vsEvidenceScope = previous})
  pure result

-- | The type of the dictionary that a dictionary function builds from the
-- given type arguments and sub-evidence. There is no type when the
-- application has no sub-evidence, or when the declared type does not
-- take exactly these arguments.
instantiatedDictionaryType :: TcType -> [TcType] -> [Ev.EvTerm] -> Maybe TcType
instantiatedDictionaryType declaredType types subEvidence
  | null subEvidence = Nothing
  | otherwise = instantiate declaredType types
  where
    instantiate (TcForAllTy variable body) (argument : rest) =
      instantiate (applySubst (Map.singleton (tvUnique variable) argument) body) rest
    instantiate TcForAllTy {} [] = Nothing
    instantiate _ (_ : _) = Nothing
    instantiate ty [] =
      case peelConstraints ty of
        (predicates, result)
          | length predicates == length subEvidence,
            not (isQuantified result) ->
              Just result
        _ -> Nothing
    isQuantified ty =
      case ty of
        TcForAllTy {} -> True
        TcQualTy {} -> True
        _ -> False

-- | Give a closed dictionary application a name.
--
-- A dictionary that names no local variable and no type variable is the
-- same value everywhere in the module. It becomes one private top-level
-- value, as GHC does at @-O0@, and each occurrence names that value. The
-- dictionary is built once for the whole program run. The value is
-- @INLINE@: the optimizer puts the application back at each use before it
-- decides anything, see 'Aihc.Fc.Inline.expandDictionaries'. Any other
-- dictionary stays where the type checker put it.
--
-- The build runs without an evidence scope. Then the sub-evidence of the
-- dictionary is a top-level value or a global, not a local binding of the
-- scope.
shareDictionary :: Ev.EvTerm -> TcType -> ValueM Expr -> ValueM Expr
shareDictionary evidence dictionaryType build
  | not (closedEvidence evidence) = build
  | otherwise = do
      known <- gets (Map.lookup (evidence, Exact dictionaryType) . vsModuleDictionaries)
      case known of
        Just name -> pure (ExVar name)
        Nothing -> do
          expression <- withoutEvidenceScope build
          if closedDictionary expression
            then do
              converted <- convertCheckedType dictionaryType
              origin <- gets vsModuleOrigin
              count <- gets (Map.size . vsModuleDictionaries)
              let name = topName origin (evidenceBinderText converted <> "$" <> T.pack (show (count + 1)))
                  declaration = ValDecl Private name converted expression (InlineAlways AlwaysActive)
              modify' $ \state ->
                state
                  { vsModuleDictionaries = Map.insert (evidence, Exact dictionaryType) name (vsModuleDictionaries state),
                    vsModuleDictionaryDeclsRev = declaration : vsModuleDictionaryDeclsRev state
                  }
              pure (ExVar name)
            else pure expression

-- | Whether an evidence term is a dictionary application of closed types
-- and closed sub-dictionaries only. A type form that this does not know
-- counts as open.
closedEvidence :: Ev.EvTerm -> Bool
closedEvidence evidence =
  case evidence of
    Ev.EvDict _ _ types subEvidence -> all closedEvidenceType types && all closedEvidence subEvidence
    _ -> False
  where
    closedEvidenceType ty =
      case ty of
        TcTyCon _ arguments -> all closedEvidenceType arguments
        TcArrowTy -> True
        TcFunTy argument result -> closedEvidenceType argument && closedEvidenceType result
        TcAppTy function argument -> closedEvidenceType function && closedEvidenceType argument
        TcTyLit _ -> True
        _ -> False

-- | Whether a dictionary expression is an application of globals to
-- closed types and closed dictionaries only.
closedDictionary :: Expr -> Bool
closedDictionary expression =
  case expression of
    ExVar name -> isTopName name
    ExApp function argument -> closedDictionary function && closedDictionary argument
    ExTyApp function argument -> closedDictionary function && closedFcType argument
    _ -> False
  where
    isTopName name =
      case nameOrigin name of
        OriginTop {} -> True
        OriginLocal {} -> False
    closedFcType ty =
      case ty of
        TyVar _ -> False
        TyCon name -> isTopName name
        TyApp function argument -> closedFcType function && closedFcType argument
        TyFun r1 r2 argument result -> all closedFcType [r1, r2, argument, result]
        TyEq left right -> closedFcType left && closedFcType right
        TyLit {} -> True
        _ -> False

-- | Give a superclass projection a name, and reuse the name when the same
-- projection appears again in the same scope.
shareSuperClass :: Ev.EvTerm -> Type -> ValueM Expr -> ValueM Expr
shareSuperClass evidence resultType build = do
  scope <- gets vsEvidenceScope
  case scope of
    Nothing -> build
    Just current ->
      case Map.lookup (evidence, resultType) (evidenceCache current) of
        Just binder -> pure (ExVar (binderName binder))
        Nothing -> do
          expression <- build
          unique <- freshUnique
          let binder = Binder (Name (evidenceBinderText resultType) SortValue (OriginLocal unique)) resultType
          -- The build step can open and close scopes of its own, so read the
          -- scope again rather than extending the one from before.
          modify' $ \state ->
            state
              { vsEvidenceScope =
                  fmap
                    ( \latest ->
                        latest
                          { evidenceCache = Map.insert (evidence, resultType) binder (evidenceCache latest),
                            evidenceBindsRev = Bind binder expression : evidenceBindsRev latest
                          }
                    )
                    (vsEvidenceScope state)
              }
          pure (ExVar (binderName binder))

withDictionaries :: [Dictionary] -> ValueM a -> ValueM a
withDictionaries additions action = do
  previous <- gets vsDictionaries
  previousEqualities <- gets vsGivenEqualities
  kinds <- valueKinds
  let updated = foldr (insertDictionary kinds) previous additions
      equalities =
        [ (left, right, dictionaryBinder dictionary)
        | dictionary <- additions,
          EqPred left right <- [dictionaryPredicate dictionary]
        ]
  previousGivenKinds <- gets (ceGivenKinds . vsConvertEnv)
  -- A given kind equality can give a runtime representation to a type
  -- whose kind is a variable (see 'withGivenKindEqualities').
  modify' $ \state ->
    state
      { vsDictionaries = updated,
        vsGivenEqualities = equalities <> previousEqualities,
        vsConvertEnv = withGivenKindEqualities [(left, right) | (left, right, _) <- equalities] (vsConvertEnv state)
      }
  result <- action
  modify' $ \state ->
    state
      { vsDictionaries = previous,
        vsGivenEqualities = previousEqualities,
        vsConvertEnv = (vsConvertEnv state) {ceGivenKinds = previousGivenKinds}
      }
  pure result
  where
    insertDictionary kinds dictionary =
      Map.insert (predicateKey kinds (dictionaryPredicate dictionary)) (dictionaryBinder dictionary)

-- | The key of a given dictionary or equality in the scope. Two keys are
-- equal when their types are equal with all kind arguments ('Exact').
-- An implicit parameter is identified by its name alone.
data DictionaryKey
  = -- | The package, the module, and the name of the class, then its
    -- arguments.
    DictionaryClass !PackageId !Text !Text ![Exact TcType]
  | DictionaryEquality !(Exact TcType) !(Exact TcType)
  | DictionaryQuantified !(Exact Pred)
  | DictionaryImplicit !Text
  | DictionaryIrreducible !(Exact TcType)
  deriving (Eq, Ord)

predicateKey :: TcKinds -> Pred -> DictionaryKey
predicateKey kinds predicate =
  case predicate of
    -- The class constraint @IP "x" a@ is the implicit parameter @?x :: a@.
    ClassPred classTyCon arguments
      | Just implicitParam <- Tc.implicitParamClassPred kinds classTyCon arguments -> predicateKey kinds implicitParam
    ClassPred classTyCon arguments -> DictionaryClass (tyConPackageId classTyCon) (tyConModuleName classTyCon) (tyConName classTyCon) (map Exact arguments)
    EqPred left right -> DictionaryEquality (Exact left) (Exact right)
    QuantifiedPred {} -> DictionaryQuantified (Exact predicate)
    -- The name alone identifies an implicit parameter.
    IParamPred name _ -> DictionaryImplicit name
    -- A stuck constraint is identified by the whole constraint type: its
    -- head names a family, not a class, so two of them differ exactly when
    -- their arguments do.
    IrredPred constraint -> DictionaryIrreducible (Exact constraint)

peelForAlls :: TcType -> ([TyVarId], TcType)
peelForAlls ty =
  case ty of
    TcForAllTy tyVar body ->
      let (tyVars, result) = peelForAlls body
       in (tyVar : tyVars, result)
    _ -> ([], ty)

peelConstraints :: TcType -> ([Pred], TcType)
peelConstraints ty =
  case ty of
    TcQualTy predicates body -> (predicates, body)
    _ -> ([], ty)

peelFunctions :: Int -> TcType -> ([TcType], TcType)
peelFunctions count ty
  | count <= 0 = ([], ty)
peelFunctions count (TcFunTy argument result) =
  let (arguments, finalResult) = peelFunctions (count - 1) result
   in (argument : arguments, finalResult)
peelFunctions _ ty = ([], ty)

liftEither :: Either String a -> ValueM a
liftEither = either failValue pure

failValue :: String -> ValueM a
failValue = lift . Left

-- | The name the type checker gives one tuple data constructor. An unboxed
-- one carries the name of its type constructor, @Tuple2#@ and so on, because
-- the comma spelling cannot tell the empty tuple from the one-element one.
tupleConstructorText :: Syn.TupleFlavor -> Int -> Text
tupleConstructorText flavor arity =
  case flavor of
    Syn.Boxed -> "(" <> T.replicate (max 0 (arity - 1)) "," <> ")"
    Syn.Unboxed -> "Tuple" <> T.pack (show arity) <> "#"
