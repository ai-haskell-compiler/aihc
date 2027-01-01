{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The monad of the value desugarer, its facts and its scopes, and the
-- conversion of checked types and names.
module Aihc.Fc.Desugar.Value.Monad
  ( RuntimeErrorFunctions (..),
    noRuntimeErrorFunctions,
    ValueState (..),
    CoverageState (..),
    PreparedValueInterface (..),
    ValueFacts (..),
    factOf,
    entityOrigin,
    globalOrigin,
    newtypeConstructorOf,
    newtypeOfTyCon,
    newtypeOfAxiom,
    familyConstructorOf,
    patSynOf,
    foreignImportOf,
    familyInstancesOf,
    tagDataTypeOf,
    classMethodsOf,
    classSuperClassesOf,
    constructorsAt,
    constructorsNamed,
    ValueM,
    Dictionary (..),
    EvidenceScope (..),
    prepareValueInterface,
    instantiateForeignType,
    withTypeVariables,
    valueKinds,
    convertCheckedTypeArguments,
    typeApplicationHead,
    typeApplicationArguments,
    constructorInfoByName,
    constructorInfo,
    lookupNewtypeTyCon,
    constructorByKey,
    splitFunctionType,
    convertTyConApplicationArguments,
    checkedRuntimeRep,
    renderSpan,
    spanSourceLocation,
    joinSourceLocations,
    resolvedTermName,
    globalFcName,
    topName,
    primitiveName,
    boolCase,
    boxedCharConstructor,
    freshArgument,
    freshBinder,
    freshBinderFromType,
    freshUnique,
    requiredBinderKey,
    requiredNameTermKey,
    binderTermKey,
    nameTermKey,
    listCase,
    listConstructors,
    listExpr,
    lookupLocal,
    lookupBindingType,
    lookupNamedBindingType,
    withBindingTypes,
    applicationResultType,
    convertCheckedType,
    convertNestedCached,
    convertTypeBinder,
    convertTypeBinders,
    convertRuntimeRep,
    withLocals,
    predicateKey,
    peelForAlls,
    peelConstraints,
    peelFunctions,
    liftEither,
    failValue,
    tupleConstructorText,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf qualified as TypeOf
import Aihc.Resolve (Entity (..), GlobalName (..), ModuleSource, PackageId (..), ResolutionNamespace (..), Resolved (..), spanLocation)
import Aihc.Resolve.Location qualified as Source
import Aihc.Tc (ClassInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), InstanceInfo (..), PatSynInfo (..), TcInterface (..), TyConFlavor (..), patSynKey, tcInterfaceClasses, tcInterfaceDataFamilyInstances, tcInterfaceDataTypes, tcInterfaceForeignImports, tcInterfaceInstances, tcInterfacePatSyns, tcInterfaceTerms)
import Aihc.Tc.Annotations
  ( TcForeignImportInfo (..),
  )
import Aihc.Fc.Coverage (CoverageBox (..))
import Aihc.Tc.Evidence qualified as Ev
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (Exact (..), Pred (..), TcKinds, TcModuleIdentity (..), TcType (..), TyCon, TyVarId, TypeScheme (..), Unique (..), applySubst, tvKind, tvUnique, tyConModuleName, tyConName, tyConPackageId)
import Aihc.Tc.Types qualified as Tc
import Control.Applicative ((<|>))
import Control.Monad (mfilter, when, zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, gets, mapStateT, modify')
import Data.Char (isUpper)
import Data.List qualified as List
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, maybeToList)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T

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
    vsModuleOrigin :: !TcModuleIdentity,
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

factOf :: (Ord key) => (PreparedValueInterface -> Map key value) -> Maybe TcModuleIdentity -> key -> ValueFacts -> Maybe value
factOf select origin key facts =
  Map.lookup key (select (valueFactsLocal facts))
    <|> (origin >>= \(TcModuleIdentity package moduleName') -> Map.lookup (moduleName', package) (valueFactsModules facts) >>= Map.lookup key . select)
    <|> Map.lookup key (select (valueFactsExtra facts))

entityOrigin :: Entity -> Maybe TcModuleIdentity
entityOrigin key =
  case key of
    GlobalTerm package moduleName' _ -> Just (TcModuleIdentity package moduleName')
    _ -> Nothing

globalOrigin :: GlobalName -> Maybe TcModuleIdentity
globalOrigin global = Just (Tc.globalNameModuleIdentity global)

importedBindingType :: Entity -> ValueFacts -> Maybe TcType
importedBindingType key = factOf preparedTypes (entityOrigin key) key

newtypeConstructorOf :: Entity -> ValueFacts -> Maybe DataTypeInfo
newtypeConstructorOf key = factOf preparedNewtypeConstructors (entityOrigin key) key

newtypeOfTyCon :: TyCon -> ValueFacts -> Maybe DataTypeInfo
newtypeOfTyCon tyCon = factOf preparedNewtypeTyCons (globalOrigin (Tc.tyConKey tyCon)) (Tc.tyConKey tyCon)

newtypeOfAxiom :: PackageId -> Text -> Text -> ValueFacts -> Maybe DataTypeInfo
newtypeOfAxiom package moduleName' name = factOf preparedNewtypeAxioms (Just (TcModuleIdentity package moduleName')) (package, moduleName', name)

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
tagDataTypeOf key@(package, moduleName', _) = factOf preparedTagDataTypes (Just (TcModuleIdentity package moduleName')) key

classMethodsOf :: GlobalName -> ValueFacts -> [Text]
classMethodsOf key = fromMaybe [] . factOf preparedClassMethods (globalOrigin key) key

classSuperClassesOf :: GlobalName -> ValueFacts -> [TcType]
classSuperClassesOf key = fromMaybe [] . factOf preparedClassSuperClasses (globalOrigin key) key

-- | The constructors with the given origin and name.
constructorsAt :: TcModuleIdentity -> Text -> ValueFacts -> [DataConInfo]
constructorsAt origin@(TcModuleIdentity package moduleName') name facts =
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
            <> [ (GlobalTerm package moduleName' (iiDictName info), iiDictType info)
               | info <- tcInterfaceInstances interface,
                 let TcModuleIdentity package moduleName' = iiDictOrigin info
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
          let TcModuleIdentity package moduleName' = dciOrigin constructor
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

withTypeVariables :: [TyVarId] -> ValueM a -> ValueM a
withTypeVariables variables action = do
  previous <- gets vsConvertEnv
  modify' $ \state -> state {vsConvertEnv = withTyVars variables previous}
  result <- action
  modify' $ \state -> state {vsConvertEnv = previous}
  pure result

-- | The kind vocabulary of the compiler that checked this module.
valueKinds :: ValueM TcKinds
valueKinds = gets (ceKinds . vsConvertEnv)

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

constructorInfoByName :: Name -> ValueM (Maybe DataConInfo)
constructorInfoByName name =
  case nameOrigin name of
    OriginTop package moduleName' -> constructorInfo package moduleName' (nameText name)
    _ -> pure Nothing

-- | The data constructor with one origin and name.
constructorInfo :: PackageId -> Text -> Text -> ValueM (Maybe DataConInfo)
constructorInfo package moduleName' name = do
  facts <- gets vsFacts
  pure (listToMaybe (constructorsAt (TcModuleIdentity package moduleName') name facts))

lookupNewtypeTyCon :: TyCon -> ValueM DataTypeInfo
lookupNewtypeTyCon tyCon = do
  facts <- gets vsFacts
  case List.find (\dataType -> dtiTyCon dataType == tyCon) (newtypeOfTyCon tyCon facts) of
    Just dataType -> pure dataType
    Nothing -> failValue ("missing newtype " <> T.unpack (tyConName tyCon))

constructorByKey :: (PackageId, Text, Text) -> ValueM DataConInfo
constructorByKey (package, moduleName', name) = do
  maybeInfo <- constructorInfo package moduleName' name
  maybe (failValue ("missing constructor " <> T.unpack moduleName' <> "." <> T.unpack name)) pure maybeInfo

splitFunctionType :: TcType -> ([TcType], TcType)
splitFunctionType ty =
  case ty of
    TcFunTy argument result ->
      let (arguments, final) = splitFunctionType result
       in (argument : arguments, final)
    _ -> ([], ty)

-- | The invisible kind arguments and the visible arguments of one type
-- constructor application, each visible argument converted at the kind
-- that the constructor expects for it.
convertTyConApplicationArguments :: TyCon -> [TcType] -> ValueM [Type]
convertTyConApplicationArguments tyCon arguments = do
  env <- gets vsConvertEnv
  kinds <- liftEither (visibleArgumentKinds env tyCon arguments Nothing)
  visibleArguments <- zipWithM (convertNestedCached True . Just) kinds arguments
  liftEither (tyConArguments env tyCon (length arguments) (kindVarToType env tyCon arguments Nothing) visibleArguments)

checkedRuntimeRep :: TcType -> ValueM Type
checkedRuntimeRep ty = do
  kinds <- valueKinds
  kindEnv <- gets (ceKindLookup . vsConvertEnv)
  liftEither (Tc.runtimeRepOfTypeWith kinds kindEnv ty) >>= convertRuntimeRep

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

topName :: TcModuleIdentity -> Text -> Name
topName (TcModuleIdentity package moduleName') name = Name name SortValue (OriginTop package moduleName')

primitiveName :: Text -> Text -> Sort -> ValueM Name
primitiveName moduleName' name sort = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (Name name sort (OriginTop package moduleName'))

-- | A case on a @Bool@, with the alternatives for @True@ and for @False@.
boolCase :: Expr -> Binder -> Type -> Expr -> Expr -> ValueM Expr
boolCase scrutinee binder resultType onTrue onFalse = do
  trueName <- primitiveName "GHC.Types" "True" SortDataConstructor
  falseName <- primitiveName "GHC.Types" "False" SortDataConstructor
  pure (caseFromList scrutinee (Just binder) resultType [Alt (AltData trueName) [] [] onTrue, Alt (AltData falseName) [] [] onFalse])

-- | A case on a list variable: the result for the empty list, the binders of
-- a cons, and the result for it.
listCase :: Binder -> Binder -> Type -> Expr -> Binder -> Binder -> Expr -> ValueM Expr
listCase argument caseBinder resultType onNil item items onCons = do
  (nilName, consName) <- listConstructorNames
  pure (caseFromList (ExVar (binderName argument)) (Just caseBinder) resultType [Alt (AltData nilName) [] [] onNil, Alt (AltData consName) [] [item, items] onCons])

-- | The names of the empty list and of the cons constructor.
listConstructorNames :: ValueM (Name, Name)
listConstructorNames =
  (,) <$> primitiveName "GHC.Types" "[]" SortDataConstructor <*> primitiveName "GHC.Types" ":" SortDataConstructor

-- | The empty list and the cons constructor at an element type.
listConstructors :: Type -> ValueM (Expr, Expr)
listConstructors elementType = do
  (nilName, consName) <- listConstructorNames
  pure (ExTyApp (ExVar nilName) elementType, ExTyApp (ExVar consName) elementType)

-- | The list of some elements at their type.
listExpr :: Type -> [Expr] -> ValueM Expr
listExpr elementType elements = do
  (nil, cons) <- listConstructors elementType
  pure (foldr (ExApp . ExApp cons) nil elements)

boxedCharConstructor :: ValueM Name
boxedCharConstructor = primitiveName "GHC.Types" "C#" SortDataConstructor

freshArgument :: Int -> TcType -> ValueM Binder
freshArgument index = freshBinder (argumentName index)

argumentName :: Int -> Text
argumentName index
  | index < 3 = T.singleton (['x', 'y', 'z'] !! index)
  | otherwise = "x" <> T.pack (show (index - 2))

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

-- | Run an action with the checked types of more bindings in scope, for
-- type inference over an expression that is not being desugared.
withBindingTypes :: [(Entity, TcType)] -> ValueM a -> ValueM a
withBindingTypes additions action = do
  previous <- gets vsBindingTypes
  modify' (\state -> state {vsBindingTypes = foldr (uncurry Map.insert) previous additions})
  result <- action
  modify' (\state -> state {vsBindingTypes = previous})
  pure result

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

withLocals :: [(Entity, (Binder, TcType))] -> ValueM a -> ValueM a
withLocals additions action = do
  previous <- gets vsLocals
  modify' (\state -> state {vsLocals = foldr (uncurry Map.insert) previous additions})
  result <- action
  modify' (\state -> state {vsLocals = previous})
  pure result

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
