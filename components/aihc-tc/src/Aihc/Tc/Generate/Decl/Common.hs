{-# LANGUAGE OverloadedStrings #-}

-- | Names, results and small views of declarations that more than one phase
-- of "Aihc.Tc.Generate.Decl" uses.
module Aihc.Tc.Generate.Decl.Common
  ( peelDeclSpan,
    TcBindingResult (..),
    CheckedSig (..),
    workingSyntax,
    dataConNames,
    atDecl,
    registerCheckedSig,
    PendingModule (..),
    closeKindVariables,
    uniqueKindVariables,
    freeKindVariables,
    typeKindArguments,
    TcDeclGroupResult (..),
    valueDeclBinderNames,
    lookupDataFamilyInstanceInfo,
    unqualifiedNameSpan,
    missingTypeInfo,
    classDeclMethodNames,
    valueDeclBinderName,
    defaultMethodName,
    orderTyVarsByKind,
    resolveInstanceTyVars,
    makeInstanceTyVarEnv,
    checkInstanceHeadTypes,
    patternBindingResultName,
    patSynRecordFields,
    patSynBinderSpan,
    zonkPredWithDefaultKinds,
    resolvedTypeKey,
    isForeignImport,
    classDeclTypeFamilies,
    instanceDeclTypeFamilyInsts,
    typeFamilyInstName,
    associatedDefaultAxiomName,
    predType,
    allocateInstanceDictName,
    lookupInstanceDictName,
    bootInstanceDictName,
    dataFamilyInstanceTag,
    dataFamilyInstHeadTyCon,
    typeFamilyHeadName,
    sourceTypeFamilyAxiomName,
    sourceTypeFamilyAxiomNames,
    sourceTypeKey,
    hasExplicitKindArguments,
    dataDeclArity,
    newtypeDeclArity,
    visibleHeadParams,
    mkDeclaredTyCon,
    newTyConInfo,
    patternBindingName,
    patternSpan,
  )
where

import Aihc.Resolve (PackageId (..), Resolved (..), ResolvedModule (..))
import Aihc.Tc.Annotations
  ( TcAnnotated (..),
  )
import Aihc.Tc.Deriving.Context (typeTyVars)
import Aihc.Tc.Env (AssociatedTypeInfo (..), DataFamilyInstanceInfo (..), InstanceInfo (..), TyConFlavor, TyConInfo (..), dataFamilyAxiomKey, dataFamilyAxiomName, instanceIsForClass)
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.KindGeneralize (GeneralizedKindMetas (..), generalizeKindMetas, generalizeMetasOfKinds)
import Aihc.Tc.Kind (ParamInfo (..), TvKindEnv, checkClassArguments, freeTypeVars, freshKindMeta, makeParamEnv, tcTypeKind)
import Aihc.Tc.Match (matchTypes)
import Aihc.Tc.Monad
import Aihc.Tc.Solve.KindMatch (matchVariableKinds)
import Aihc.Tc.Syntax
  ( SourceSpan,
    ClassDecl (..),
    ClassDeclItem (..),
    DataConDecl (..),
    DataDecl (..),
    DataFamilyInst (..),
    Decl (..),
    ForallTelescope (..),
    ForallVis (..),
    ForeignDecl (..),
    ForeignDirection (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    Module (..),
    Name (..),
    NewtypeDecl (..),
    PatSynArgs (..),
    Pattern (..),
    TupleFlavor (..),
    TyVarBVisibility (..),
    TyVarBinder (..),
    Type (..),
    TypeFamilyDecl (..),
    TypeFamilyInst (..),
    TypeLiteral (..),
    UnqualifiedName (..),
    ValueDecl (..),
    knownSourceSpan,
    binderHeadParams,
    binderResolved,
    nameResolved,
    nameText,
    peelClassDeclItemSourceSpan,
    peelTypeHead,
    unqualifiedNameSourceSpan,
  )
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.Syntax.FromResolved (fromResolved)
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring (..))
import Aihc.Tc.Zonk (defaultTyVarKinds, zonkPred, zonkType)
import Control.Applicative ((<|>))
import Control.Monad (filterM)
import Data.Char (isAlphaNum, ord)
import Data.Containers.ListUtils (nubOrdOn)
import Data.List (find, nub, partition, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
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

-- | The syntax of a resolved module in the tree that the type checker
-- works on, with the source of its spans.
workingSyntax :: ResolvedModule -> Module
workingSyntax resolved = (fromResolved (resolvedModuleSyntax resolved)) {moduleSource = resolvedModuleSource resolved}

dataConNames :: DataConDecl -> TcM [Text]
dataConNames declaration = do
  wiring <- getWiring
  pure (map (dataConIdentityName wiring) (dataConIdentities declaration))

-- | Check a declaration with its span as the ambient span, so a diagnostic
-- the check emits without a span of its own reports at the declaration.
atDecl :: (Decl -> TcM a) -> Decl -> TcM a
atDecl check declaration = resetFunDepFuel >> withAmbientSpan (peelDeclSpan declaration) (check declaration)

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

closeKindVariables :: [TyVarId] -> [TyVarId]
closeKindVariables variables =
  uniqueKindVariables (concatMap (\variable -> freeKindVariables (tvKind variable) <> [variable]) variables)

uniqueKindVariables :: [TyVarId] -> [TyVarId]
uniqueKindVariables = nubOrdOn tvUnique

freeKindVariables :: TcType -> [TyVarId]
freeKindVariables ty = case ty of
  TcTyVar variable -> freeKindVariables (tvKind variable) <> [variable]
  TcForAllTy variable body -> filter (/= variable) (freeKindVariables body)
  _ -> foldMapTypeParts (const mempty) freeKindVariables ty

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

valueDeclBinderNames :: ValueDecl -> [Text]
valueDeclBinderNames valueDecl =
  case valueDecl of
    FunctionBind binder _ -> [unqualifiedNameText binder]
    PatternBind _ pat _ -> patternBinders pat

-- | The registered metadata of a data family instance of this module.
lookupDataFamilyInstanceInfo :: TcModuleIdentity -> DataFamilyInst -> TcM (Maybe DataFamilyInstanceInfo)
lookupDataFamilyInstanceInfo origin@(TcModuleIdentity packageName moduleName') familyInst = do
  parent <- dataFamilyInstHeadTyCon familyInst
  constructorNames <- concat <$> mapM dataConNames (dataFamilyInstConstructors familyInst)
  familyInstances <- getDataFamilyInstances
  let instanceTag = dataFamilyInstanceTag origin familyInst constructorNames
      expectedKey = TcAxiomKey packageName moduleName' (dataFamilyAxiomName (tyConName parent) instanceTag)
  pure (find ((== expectedKey) . dataFamilyAxiomKey) familyInstances)

unqualifiedNameSpan :: UnqualifiedName -> Maybe SourceSpan
unqualifiedNameSpan =
  knownSourceSpan . unqualifiedNameSourceSpan

missingTypeInfo :: String -> TcM a
missingTypeInfo msg =
  abortTc ("internal type annotation error: missing " <> msg)

classDeclMethodNames :: ClassDecl -> [Text]
classDeclMethodNames classDecl = concatMap classItemMethodNames (classDeclItems classDecl)

classItemMethodNames :: ClassDeclItem -> [Text]
classItemMethodNames item =
  case peelClassDeclItemSourceSpan item of
    ClassItemTypeSig names _ -> map unqualifiedNameText names
    _ -> []

valueDeclBinderName :: ValueDecl -> Maybe (Text, Text)
valueDeclBinderName valueDecl =
  case valueDecl of
    FunctionBind name _ -> Just (binderBindingName name)
    PatternBind _ pat _ -> patternBindingName pat

defaultMethodName :: Text -> Text
defaultMethodName methodName = "$dm" <> T.concatMap encodeCharacter methodName
  where
    encodeCharacter character
      | isAlphaNum character || character `elem` ("_$#'" :: String) = T.singleton character
      | otherwise = "$" <> T.pack (show (ord character)) <> "$"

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
resolveInstanceTyVars :: TcModuleIdentity -> [TyVarId] -> [TcType] -> TcM [TyVarId]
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

patternBinders :: Pattern -> [Text]
patternBinders = map unqualifiedNameText . patternBinderNames

-- | The binding-result name that carries the type of the right-hand side
-- of a top-level pattern binding with several binders.
patternBindingResultName :: Pattern -> Text
patternBindingResultName pat = "<pattern " <> T.unwords (patternBinders pat) <> ">"

-- | The field labels of a record pattern synonym. Other forms have none.
patSynRecordFields :: PatSynArgs -> [Text]
patSynRecordFields args =
  case args of
    PatSynRecordArgs fields -> fields
    _ -> []

-- | The span of a pattern synonym binder. The resolver gives the name its
-- definition span.
patSynBinderSpan :: UnqualifiedName -> Maybe SourceSpan
patSynBinderSpan binder =
  unqualifiedNameSpan binder
    <|> (resolutionSpan =<< binderResolved binder)

-- | Zonk a predicate, and give each kind that is still open in a binder of a
-- quantified predicate its default.
zonkPredWithDefaultKinds :: Pred -> TcM Pred
zonkPredWithDefaultKinds predicate =
  case predicate of
    QuantifiedPred variables antecedents consequent ->
      QuantifiedPred <$> mapM defaultTyVarKinds variables <*> mapM zonkPredWithDefaultKinds antecedents <*> zonkPredWithDefaultKinds consequent
    _ -> zonkPred predicate

resolvedTypeKey :: UnqualifiedName -> Maybe GlobalName
resolvedTypeKey name = do
  Resolved {resolutionNamespace = namespace, resolutionTarget = EntityGlobal global} <- binderResolved name
  pure global {globalNameNamespace = namespace}

isForeignImport :: ForeignDecl -> Bool
isForeignImport foreignDecl =
  foreignDirection foreignDecl == ForeignImport

-- | The associated type families that a class declares.
classDeclTypeFamilies :: ClassDecl -> [TypeFamilyDecl]
classDeclTypeFamilies classDecl = mapMaybe familyItem (classDeclItems classDecl)
  where
    familyItem item =
      case peelClassDeclItemSourceSpan item of
        ClassItemTypeFamilyDecl familyDecl -> Just familyDecl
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

allocateInstanceDictName :: TcModuleIdentity -> Text -> [TcType] -> TcM Text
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
lookupInstanceDictName :: TcModuleIdentity -> Maybe SourceSpan -> TyCon -> [TcType] -> TcM Text
lookupInstanceDictName origin place classTyCon headTys = do
  instances <- getModuleInstancesForHead origin classTyCon headTys
  let matches info =
        instanceIsForClass classTyCon info
          -- Both directions preserve type structure and permit fresh type variables.
          && isJust (matchTypes (iiHead info) headTys)
          && isJust (matchTypes headTys (iiHead info))
  matched <- filterM (fmap (== Just []) . sameKindsAfter headTys . iiHead) (filter matches instances)
  atPlace <- case matched of
    _ : _ : _ | isJust place -> filterM (fmap (== place) . getInstanceSpan origin . iiDictName) matched
    _ -> pure []
  case listToMaybe (atPlace <> matched) of
    Just info -> pure (iiDictName info)
    Nothing ->
      bootInstanceDictName origin classTyCon headTys
        >>= maybe (allocateInstanceDictName origin (tyConName classTyCon) headTys) pure

-- | The kind metas that must get a kind before two instance heads that match
-- each other have the same kinds. There is no result if the kinds differ:
-- @R (a :: Type)@ and @R (a :: k)@ are two instances.
sameKindsAfter :: [TcType] -> [TcType] -> TcM (Maybe [(Unique, TcType)])
sameKindsAfter left right = do
  forward <- matchedVariableKinds left right
  backward <- matchedVariableKinds right left
  pure ((<>) <$> forward <*> backward)
  where
    matchedVariableKinds patterns targets = case matchTypes patterns targets of
      Nothing -> pure Nothing
      Just substitution -> fmap snd <$> matchVariableKinds pure (concatMap typeTyVars patterns) substitution

-- | The dictionary name of the boot instance with the same class and the
-- same head, up to the names of the type variables, but with the kinds of
-- the type variables. An importer of the boot file uses that name, thus
-- another instance with the same head types must not get it. GHC also gives the
-- real instance the name of the boot instance.
bootInstanceDictName :: TcModuleIdentity -> TyCon -> [TcType] -> TcM (Maybe Text)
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
  open <- mapM (\info -> (,iiDictName info) <$> sameKindsAfter realHead (map eraseKindArguments (iiHead info))) (filter matches bootInstances)
  pure (listToMaybe ([name | (Just [], name) <- open] <> [name | (Just _, name) <- open]))

typeConstructorModule :: TcType -> Maybe Text
typeConstructorModule ty =
  case ty of
    TcTyCon tyCon _ -> Just (tyConModuleName tyCon)
    TcKindedTyCon tyCon _ -> Just (tyConModuleName tyCon)
    _ -> Nothing

-- | Use the first constructor for an inhabited instance. An empty instance
-- uses its source head because it has no constructor to identify it.
dataFamilyInstanceTag :: TcModuleIdentity -> DataFamilyInst -> [Text] -> Text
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
sourceTypeFamilyAxiomName :: TcModuleIdentity -> Type -> Text
sourceTypeFamilyAxiomName home ty = "$ax$" <> sourceTypeKey home ty

-- | The axiom names that an open family instance can have, in the order
-- that a lookup tries them. A second instance with the same left side
-- adds the dictionary name of its class instance, or the key of its right
-- side if it is not in a class instance (see 'registerTypeFamilyEquationWith').
sourceTypeFamilyAxiomNames :: TcModuleIdentity -> Maybe Text -> Type -> Type -> [Text]
sourceTypeFamilyAxiomNames home maybeDictName lhs rhs =
  [name <> "$" <> fromMaybe (sourceTypeKey home rhs) maybeDictName, name]
  where
    name = sourceTypeFamilyAxiomName home lhs

sourceTypeKey :: TcModuleIdentity -> Type -> Text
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
typeConKey :: TcModuleIdentity -> Name -> Text
typeConKey home name =
  case binderResolved (unqualifiedFromResolvedName name) of
    Just Resolved {resolutionTarget = EntityGlobal global}
      | globalNameModuleIdentity global /= home ->
          packageIdText (globalNamePackage global) <> ":" <> globalNameModule global <> "." <> globalNameText global
    _ -> nameText name

-- | Whether the head of a family application has explicit kind arguments.
hasExplicitKindArguments :: TcType -> Bool
hasExplicitKindArguments ty =
  case ty of
    TcKindedTyCon {} -> True
    TcAppTy function _ -> hasExplicitKindArguments function
    _ -> False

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

-- | The visible binders of a declaration head. An invisible binder, as
-- @k@ in @type T \@k = ...@, is not a parameter. See 'invisibleHeadBinders'.
visibleHeadParams :: [TyVarBinder] -> [TyVarBinder]
visibleHeadParams = filter ((== TyVarBVisible) . tyVarBinderVisibility)

-- | The identity of a declared type constructor. The wiring may give a
-- declaration another identity than the one its head spells; see
-- 'wiredDeclarationIdentity'.
mkDeclaredTyCon :: UnqualifiedName -> Text -> Int -> TcM TyCon
mkDeclaredTyCon binder name arity =
  case binderResolved binder of
    Just Resolved {resolutionTarget = EntityGlobal global} ->
      wiredDeclarationIdentity (mkTyConWithOrigin (globalNamePackage global) (globalNameModule global) name arity)
    _ -> abortTc ("type declaration has no package or module identity: " <> T.unpack name)

-- | The facts of a type constructor that is not a synonym and has no
-- injectivity annotation. The name is that of the declaration. The type
-- constructor of the list type can have a different one, see
-- 'wiredDeclarationIdentity'.
newTyConInfo :: Text -> TyCon -> TyConFlavor -> TypeScheme -> TyConInfo
newTyConInfo name tyCon flavor scheme =
  TyConInfo
    { tciName = name,
      tciArity = tyConArity tyCon,
      tciTyCon = tyCon,
      tciKindScheme = scheme,
      tciFlavor = flavor,
      tciTypeSynonym = Nothing,
      tciInjectivity = Nothing
    }

patternBindingName :: Pattern -> Maybe (Text, Text)
patternBindingName pat =
  binderBindingName <$> patternBinderName pat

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
