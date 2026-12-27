-- | Share equal parts of a unit's new interface facts.
--
-- Apply this pass before the merge with imported facts and the export
-- projection. Each module then retains the same objects for imported
-- facts. A new copy of those facts would increase both time and memory.
-- The result of 'shareTcInterface' equals the input. Only the heap layout
-- changes. 'publishTcInterface' also gives the uniques new numbers.
module Aihc.Tc.Share
  ( shareTcInterface,
    PublishedInterface (..),
    publishTcInterface,
    renumberTcInterface,
  )
where

import Aihc.Tc.Annotations (TcForeignImportAnnotation (..), TcForeignImportInfo (..), TcForeignMarshal (..), TcForeignTarget (..))
import Aihc.Tc.Env
import Aihc.Tc.Interface
import Aihc.Tc.Types
import Control.Monad (mapAndUnzipM)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text (Text)

-- | Share equal parts of the facts that one unit declares.
shareTcInterface :: TcInterface -> TcInterface
shareTcInterface interface =
  case runShare (shareInterface interface) (emptyState (tcInterfaceTyConMap interface)) of
    Result shared _ -> shared

-- | The facts that a unit gives to the modules above it.
data PublishedInterface = PublishedInterface
  { -- | The facts that each module above can read.
    publishedPublic :: !TcInterface,
    -- | The types and the calling conventions of the private values. Only
    -- the result of a splice can name such a value in a module above.
    publishedPrivate :: !TcInterface
  }

-- | Divide the facts of a unit, and give the uniques in them new numbers.
--
-- The checker starts its unique supply above each unique of the facts that
-- it imports. Thus its uniques change when a module below declares one
-- variable more. The new numbers are the order of the variables in the
-- facts, from the given number up. The private values come last. Thus the
-- public facts depend only on the public declarations of the unit.
--
-- A substitution into a type does not rename the bound variables of the
-- type. Thus two units must not give one number to two variables, and the
-- caller must give each unit a different range.
publishTcInterface :: Int -> (Entity -> Bool) -> TcInterface -> PublishedInterface
publishTcInterface base isPrivate interface =
  case runShare publish (emptyState (tcInterfaceTyConMap interface)) {stateNumbers = Just (Numbers Map.empty base)} of
    Result published _ -> published
  where
    publish = do
      public <- shareInterface interface {tcInterfaceTermMap = publicTerms, tcInterfaceForeignImportMap = publicImports, tcInterfaceRequiredArgumentMap = publicRequired} >>= withBound
      private <- shareInterface emptyTcInterface {tcInterfaceTermMap = privateTerms, tcInterfaceForeignImportMap = privateImports, tcInterfaceRequiredArgumentMap = privateRequired} >>= withBound
      pure (PublishedInterface public private)
    (privateTerms, publicTerms) = Map.partitionWithKey (\key _ -> isPrivate key) (tcInterfaceTermMap interface)
    (privateImports, publicImports) = Map.partitionWithKey (\key _ -> isPrivate key) (tcInterfaceForeignImportMap interface)
    (privateRequired, publicRequired) = Map.partitionWithKey (\key _ -> isPrivate key) (tcInterfaceRequiredArgumentMap interface)
    withBound shared = Share (\state -> Result shared {tcInterfaceUniqueBound = maybe base numbersNext (stateNumbers state)} state)

-- | Give the uniques of an interface the numbers from 0 up.
renumberTcInterface :: TcInterface -> TcInterface
renumberTcInterface = publishedPublic . publishTcInterface 0 (const False)

-- The tables of the parts seen so far. A part is looked up after its own
-- parts are shared, and each shared part has an identity. So a table is
-- keyed by the constructor of a part and the identities of its parts: a
-- lookup compares a few integers and never walks a type. Each distinct
-- part ends up in a table once, and the tables die with the pass.
data ShareState = ShareState
  { -- | The declarations of the unit, by the key of their constructor.
    stateDeclared :: !(Map GlobalName TyConInfo),
    stateTyCons :: !(Map (TyCon, Bool) (Int, TyCon)),
    stateTyVars :: !(Map TyVarKey (Int, TyVarId)),
    stateTypes :: !(Map TypeKey (Int, TcType)),
    statePreds :: !(Map PredKey (Int, Pred)),
    stateSchemes :: !(Map SchemeKey TypeScheme),
    -- | The kind 'Type' that the pass met last, and its shared object. The
    -- checker makes this kind once for a unit, and most type variables
    -- have it. Thus a comparison of two pointers replaces seven lookups.
    stateLiftedKind :: !(Maybe (LiftedKind, (Int, TcType))),
    -- | The object of each type variable that the pass met last, by its
    -- unique, and its shared object. A declaration often has one object
    -- for all occurrences of a variable. Thus a comparison of two pointers
    -- replaces the walk of the kind.
    stateSeenTyVars :: !(IntMap SeenTyVar),
    -- | The new numbers of the uniques, when the pass gives new numbers.
    stateNumbers :: !(Maybe Numbers),
    stateNextId :: !Int
  }

-- | The number of each unique, and the next free number.
data Numbers = Numbers
  { _numbersKnown :: !(Map Unique Unique),
    numbersNext :: !Int
  }

-- | One heap object of the kind 'Type'.
newtype LiftedKind = LiftedKind TcType

-- | One heap object of a type variable, with its identity and its shared
-- object.
data SeenTyVar = SeenTyVar !TyVarId !(Int, TyVarId)

-- | A type variable as its unique, the identity of its kind, and its name.
-- The unique comes first, because it is the cheapest part to compare.
data TyVarKey = TyVarKey !Unique !Int !Text !Bool
  deriving (Eq, Ord)

-- | A type as its constructor and the identities of its shared parts. Two
-- types are equal exactly when their keys are equal, because equal parts
-- are already one object with one identity.
data TypeKey
  = KeyTyVar !Int
  | KeyMetaTv !Unique
  | KeyTyCon !Int ![Int] ![Int]
  | KeyArrow
  | KeyFun !Int !Int
  | KeyForAll !Int !Int
  | KeyQual ![Int] !Int
  | KeyApp !Int !Int
  | KeyLit !TyLit
  deriving (Eq, Ord)

-- | A predicate as its constructor and the identities of its shared parts.
data PredKey
  = KeyClass !Int ![Int] ![Int]
  | KeyEq !Int !Int
  | KeyQuantified ![Int] ![Int] !Int
  | KeyIParam !Text !Int
  | KeyIrred !Int
  deriving (Eq, Ord)

-- | A scheme as the identities of its inferred binders, specified binders,
-- predicates, and body.
data SchemeKey = SchemeKey ![Int] ![Int] ![Int] ![Int] !Int
  deriving (Eq, Ord)

emptyState :: Map GlobalName TyConInfo -> ShareState
emptyState declared = ShareState declared Map.empty Map.empty Map.empty Map.empty Map.empty Nothing IntMap.empty Nothing 0

-- | A strict state monad: every result is evaluated as it is produced, so
-- the rebuilt interface holds no thunk that could keep a table alive.
newtype Share a = Share {runShare :: ShareState -> Result a}

data Result a = Result !a !ShareState

instance Functor Share where
  fmap f (Share run) =
    Share
      ( \state ->
          case run state of
            Result value state' -> Result (f value) state'
      )

instance Applicative Share where
  pure value = Share (Result value)
  Share runF <*> Share runX =
    Share
      ( \state ->
          case runF state of
            Result f state' ->
              case runX state' of
                Result x state'' -> Result (f x) state''
      )

instance Monad Share where
  Share run >>= continue =
    Share
      ( \state ->
          case run state of
            Result value state' -> runShare (continue value) state'
      )

-- | The one object for a part and its identity: the table's, or this one
-- once recorded with a new identity.
intern :: (Ord key) => (ShareState -> Map key (Int, part)) -> (Map key (Int, part) -> ShareState -> ShareState) -> key -> part -> Share (Int, part)
intern select store key part =
  Share
    ( \state ->
        case Map.lookup key (select state) of
          Just known -> Result known state
          Nothing ->
            let identity = stateNextId state
                recorded = (identity, part)
             in Result recorded ((store (Map.insert key recorded (select state)) state) {stateNextId = identity + 1})
    )

-- | The new number of a unique. A pass that only shares keeps the unique.
shareUnique :: Unique -> Share Unique
shareUnique unique =
  Share
    ( \state ->
        case stateNumbers state of
          Nothing -> Result unique state
          Just (Numbers known next)
            | Just number <- Map.lookup unique known -> Result number state
            | otherwise ->
                let number = Unique next
                 in Result number state {stateNumbers = Just (Numbers (Map.insert unique number known) (next + 1))}
    )

-- Sharing of the parts, bottom up.

shareTyCon :: TyCon -> Share TyCon
shareTyCon tyCon = snd <$> shareTyConKeyed tyCon

-- | The key also has the flag that tells whether the applications of the
-- constructor keep their kind arguments. 'TyCon' equality does not read
-- this flag. Without it in the key, each use of a constructor gets the
-- flag of the first use that the pass finds, which is often the
-- 'tciTyCon' of the constructor without the flag. The congruence graph
-- reads the flag (see 'KindedShape'), so the same type then has two
-- shapes.
--
-- The declarations are final now. Thus the shared object of a constructor
-- of the unit gets the facts of its declaration, and a module that imports
-- the constructor does not look them up (see 'tyConIsGenerative').
shareTyConKeyed :: TyCon -> Share (Int, TyCon)
shareTyConKeyed tyCon =
  Share
    ( \state ->
        let declared = maybe tyCon (`withDeclaredFacts` tyCon) (Map.lookup (tyConKey tyCon) (stateDeclared state))
         in runShare (intern stateTyCons (\table state' -> state' {stateTyCons = table}) (tyCon, tyConKeepsKindArguments tyCon) declared) state
    )

withDeclaredFacts :: TyConInfo -> TyCon -> TyCon
withDeclaredFacts info =
  setTyConDeclaredFacts
    (tciFlavor info `notElem` [TypeFamilyTyCon, SynonymTyCon] && isNothing (tciTypeSynonym info))
    (null (schemeVariables (tciKindScheme info)))
  where
    schemeVariables (ForAll variables _ _) = variables

shareTyVar :: TyVarId -> Share TyVarId
shareTyVar variable = snd <$> shareTyVarKeyed variable

shareTyVarKeyed :: TyVarId -> Share (Int, TyVarId)
shareTyVarKeyed variable =
  Share
    ( \state ->
        case IntMap.lookup key (stateSeenTyVars state) of
          Just (SeenTyVar seen known)
            | sameObject seen variable -> Result known state
          _ ->
            case runShare (shareTyVarParts variable) state of
              Result known state' ->
                Result known state' {stateSeenTyVars = IntMap.insert key (SeenTyVar variable known) (stateSeenTyVars state')}
    )
  where
    Unique key = tvUnique variable

shareTyVarParts :: TyVarId -> Share (Int, TyVarId)
shareTyVarParts variable = do
  (kindId, kind) <- shareTypeKeyed (tvKind variable)
  unique <- shareUnique (tvUnique variable)
  let name = tvName variable
      visible = tvVisible variable
  intern stateTyVars (\table state -> state {stateTyVars = table}) (TyVarKey unique kindId name visible) (setTyVarVisible visible (mkTyVarId name unique kind))

shareType :: TcType -> Share TcType
shareType ty = snd <$> shareTypeKeyed ty

shareTypeKeyed :: TcType -> Share (Int, TcType)
shareTypeKeyed ty =
  case ty of
    KType ->
      Share
        ( \state ->
            case stateLiftedKind state of
              Just (LiftedKind lifted, known)
                | sameObject lifted ty -> Result known state
              _ ->
                case runShare (shareTypeParts ty) state of
                  Result known state' -> Result known state' {stateLiftedKind = Just (LiftedKind ty, known)}
        )
    _ -> shareTypeParts ty

shareTypeParts :: TcType -> Share (Int, TcType)
shareTypeParts ty =
  case ty of
    TcTyVar variable -> do
      (v, variable') <- shareTyVarKeyed variable
      record (KeyTyVar v) (TcTyVar variable')
    TcMetaTv unique -> do
      number <- shareUnique unique
      record (KeyMetaTv number) (TcMetaTv number)
    TcTyConApp tyCon kindArguments arguments -> do
      (c, tyCon') <- shareTyConKeyed tyCon
      (ks, kindArguments') <- mapAndUnzipM shareTypeKeyed kindArguments
      (as, arguments') <- mapAndUnzipM shareTypeKeyed arguments
      record (KeyTyCon c ks as) (TcTyConApp tyCon' kindArguments' arguments')
    TcArrowTy -> record KeyArrow ty
    TcTyLit literal -> record (KeyLit literal) ty
    TcFunTy argument result -> do
      (a, argument') <- shareTypeKeyed argument
      (r, result') <- shareTypeKeyed result
      record (KeyFun a r) (TcFunTy argument' result')
    TcForAllTy variable body -> do
      (v, variable') <- shareTyVarKeyed variable
      (b, body') <- shareTypeKeyed body
      record (KeyForAll v b) (TcForAllTy variable' body')
    TcQualTy predicates body -> do
      (ps, predicates') <- mapAndUnzipM sharePredKeyed predicates
      (b, body') <- shareTypeKeyed body
      record (KeyQual ps b) (TcQualTy predicates' body')
    TcAppTy function argument -> do
      (f, function') <- shareTypeKeyed function
      (a, argument') <- shareTypeKeyed argument
      record (KeyApp f a) (TcAppTy function' argument')
  where
    record = intern stateTypes (\table state -> state {stateTypes = table})

sharePred :: Pred -> Share Pred
sharePred predicate = snd <$> sharePredKeyed predicate

sharePredKeyed :: Pred -> Share (Int, Pred)
sharePredKeyed predicate =
  case predicate of
    ClassPredApp tyCon kindArguments arguments -> do
      (c, tyCon') <- shareTyConKeyed tyCon
      (ks, kindArguments') <- mapAndUnzipM shareTypeKeyed kindArguments
      (as, arguments') <- mapAndUnzipM shareTypeKeyed arguments
      record (KeyClass c ks as) (ClassPredApp tyCon' kindArguments' arguments')
    EqPred left right -> do
      (l, left') <- shareTypeKeyed left
      (r, right') <- shareTypeKeyed right
      record (KeyEq l r) (EqPred left' right')
    QuantifiedPred variables antecedents consequent -> do
      (vs, variables') <- mapAndUnzipM shareTyVarKeyed variables
      (as, antecedents') <- mapAndUnzipM sharePredKeyed antecedents
      (c, consequent') <- sharePredKeyed consequent
      record (KeyQuantified vs as c) (QuantifiedPred variables' antecedents' consequent')
    IParamPred name payload -> do
      (p, payload') <- shareTypeKeyed payload
      record (KeyIParam name p) (IParamPred name payload')
    IrredPred constraint -> do
      (c, constraint') <- shareTypeKeyed constraint
      record (KeyIrred c) (IrredPred constraint')
  where
    record = intern statePreds (\table state -> state {statePreds = table})

shareScheme :: TypeScheme -> Share TypeScheme
shareScheme scheme@(Scheme inferred specified predicates body) = do
  (is, inferred') <- mapAndUnzipM shareTyVarKeyed inferred
  (ss, specified') <- mapAndUnzipM shareTyVarKeyed specified
  (ps, predicates') <- mapAndUnzipM sharePredKeyed predicates
  (b, body') <- shareTypeKeyed body
  let key = SchemeKey (schemePredDepths scheme) is ss ps b
      rebuilt = keepPredDepths scheme (Scheme inferred' specified' predicates' body')
  Share
    ( \state ->
        case Map.lookup key (stateSchemes state) of
          Just known -> Result known state
          Nothing -> Result rebuilt state {stateSchemes = Map.insert key rebuilt (stateSchemes state)}
    )

-- The interface and its facts.

shareInterface :: TcInterface -> Share TcInterface
shareInterface interface =
  TcInterface
    <$> traverse shareScheme (tcInterfaceTermMap interface)
    <*> traverse shareTyConInfo (tcInterfaceTyConMap interface)
    <*> traverse shareDataTypeInfo (tcInterfaceDataTypeMap interface)
    <*> traverse shareClassInfo (tcInterfaceClassMap interface)
    <*> traverse shareInstanceInfo (tcInterfaceInstanceMap interface)
    <*> traverse shareDataFamilyInstanceInfo (tcInterfaceDataFamilyInstanceMap interface)
    <*> traverse shareTypeFamilyInstanceInfo (tcInterfaceTypeFamilyInstanceMap interface)
    <*> traverse sharePatSynInfo (tcInterfacePatSynMap interface)
    <*> traverse shareForeignImportInfo (tcInterfaceForeignImportMap interface)
    <*> pure (tcInterfaceRequiredArgumentMap interface)
    <*> pure (tcInterfaceCompleteSets interface)
    <*> pure (tcInterfaceUniqueBound interface)

shareTyConInfo :: TyConInfo -> Share TyConInfo
shareTyConInfo info = do
  tyCon <- shareTyCon (tciTyCon info)
  kindScheme <- shareScheme (tciKindScheme info)
  synonym <- traverse shareTypeSynonymInfo (tciTypeSynonym info)
  pure info {tciTyCon = tyCon, tciKindScheme = kindScheme, tciTypeSynonym = synonym}

shareTypeSynonymInfo :: TypeSynonymInfo -> Share TypeSynonymInfo
shareTypeSynonymInfo info =
  TypeSynonymInfo <$> mapM shareTyVar (tsiParams info) <*> traverse shareType (tsiBody info)

shareDataTypeInfo :: DataTypeInfo -> Share DataTypeInfo
shareDataTypeInfo info = do
  tyCon <- shareTyCon (dtiTyCon info)
  tyVars <- mapM shareTyVar (dtiTyVars info)
  resultKind <- shareType (dtiResultKind info)
  constructors <- mapM shareDataConInfo (dtiConstructors info)
  pure info {dtiTyCon = tyCon, dtiTyVars = tyVars, dtiResultKind = resultKind, dtiConstructors = constructors}

shareDataConInfo :: DataConInfo -> Share DataConInfo
shareDataConInfo info = do
  univTyVars <- mapM shareTyVar (dciUnivTyVars info)
  exTyVars <- mapM shareTyVar (dciExTyVars info)
  visibleTyVars <- traverse (mapM shareTyVar) (dciVisibleTyVars info)
  theta <- mapM sharePred (dciTheta info)
  fields <- mapM shareField (dciFields info)
  resTy <- shareType (dciResTy info)
  pure info {dciUnivTyVars = univTyVars, dciExTyVars = exTyVars, dciVisibleTyVars = visibleTyVars, dciTheta = theta, dciFields = fields, dciResTy = resTy}
  where
    shareField field = do
      ty <- shareType (dcfiType field)
      rep <- shareFieldRep (dcfiRep field)
      pure field {dcfiType = ty, dcfiRep = rep}
    shareFieldRep rep =
      case rep of
        RepStored ty strict -> RepStored <$> shareType ty <*> pure strict
        RepUnpack key leaves -> RepUnpack key <$> mapM shareFieldRep leaves
        RepCast tyCon arguments inner ->
          RepCast <$> shareTyCon tyCon <*> mapM shareType arguments <*> shareFieldRep inner

shareClassInfo :: ClassInfo -> Share ClassInfo
shareClassInfo info = do
  tyCon <- shareTyCon (ciTyCon info)
  kindTyVars <- mapM shareTyVar (ciKindTyVars info)
  tyVars <- mapM shareTyVar (ciTyVars info)
  superClassTypes <- mapM shareType (ciSuperClassTypes info)
  methods <- mapM shareNamedScheme (ciMethods info)
  defaultSignatures <- mapM shareNamedScheme (ciDefaultSignatures info)
  associatedTypes <- mapM shareAssociatedTypeInfo (ciAssociatedTypes info)
  pure
    info
      { ciTyCon = tyCon,
        ciKindTyVars = kindTyVars,
        ciTyVars = tyVars,
        ciSuperClassTypes = superClassTypes,
        ciMethods = methods,
        ciDefaultSignatures = defaultSignatures,
        ciAssociatedTypes = associatedTypes
      }
  where
    shareNamedScheme (name, scheme) = (,) name <$> shareScheme scheme

shareAssociatedTypeInfo :: AssociatedTypeInfo -> Share AssociatedTypeInfo
shareAssociatedTypeInfo info = do
  tyCon <- shareTyCon (atiTyCon info)
  defaultEquation <- traverse shareTypeFamilyInstanceInfo (atiDefault info)
  pure info {atiTyCon = tyCon, atiDefault = defaultEquation}

shareInstanceInfo :: InstanceInfo -> Share InstanceInfo
shareInstanceInfo info = do
  classTyCon <- shareTyCon (iiClass info)
  dictType <- shareType (iiDictType info)
  tyVars <- mapM shareTyVar (iiTyVars info)
  context <- mapM sharePred (iiContext info)
  headTypes <- mapM shareType (iiHead info)
  synonyms <- mapM (traverse shareTyCon) (iiHeadSynonyms info)
  pure info {iiClass = classTyCon, iiDictType = dictType, iiTyVars = tyVars, iiContext = context, iiHead = headTypes, iiHeadSynonyms = synonyms}

shareDataFamilyInstanceInfo :: DataFamilyInstanceInfo -> Share DataFamilyInstanceInfo
shareDataFamilyInstanceInfo info = do
  familyType <- shareType (dfiiFamilyType info)
  tyVars <- mapM shareTyVar (dfiiTyVars info)
  representation <- shareTyCon (dfiiRepresentationTyCon info)
  constructors <- mapM shareDataConInfo (dfiiConstructors info)
  pure info {dfiiFamilyType = familyType, dfiiTyVars = tyVars, dfiiRepresentationTyCon = representation, dfiiConstructors = constructors}

shareTypeFamilyInstanceInfo :: TypeFamilyInstanceInfo -> Share TypeFamilyInstanceInfo
shareTypeFamilyInstanceInfo info = do
  tyVars <- mapM shareTyVar (tfiiTyVars info)
  left <- shareType (tfiiLeft info)
  right <- shareType (tfiiRight info)
  pure info {tfiiTyVars = tyVars, tfiiLeft = left, tfiiRight = right}

sharePatSynInfo :: PatSynInfo -> Share PatSynInfo
sharePatSynInfo info = do
  scheme <- shareScheme (psiScheme info)
  reqTheta <- mapM sharePred (psiReqTheta info)
  provTheta <- mapM sharePred (psiProvTheta info)
  pure info {psiScheme = scheme, psiReqTheta = reqTheta, psiProvTheta = provTheta}

shareForeignImportInfo :: TcForeignImportInfo -> Share TcForeignImportInfo
shareForeignImportInfo info =
  case info of
    TcForeignPrimImport entity -> pure (TcForeignPrimImport entity)
    TcForeignCCallImport safety plan -> do
      arguments <- mapM shareMarshal (tcForeignArguments plan)
      result <- shareMarshal (tcForeignResult plan)
      target <- case tcForeignTarget plan of
        TcForeignWrapper pointer -> TcForeignWrapper <$> shareMarshal pointer
        TcForeignFunctionAddress pointer -> TcForeignFunctionAddress <$> shareMarshal pointer
        other -> pure other
      pure (TcForeignCCallImport safety plan {tcForeignArguments = arguments, tcForeignResult = result, tcForeignTarget = target})
  where
    shareMarshal marshal = do
      sourceType <- shareType (tcForeignSourceType marshal)
      primitiveType <- shareType (tcForeignPrimitiveType marshal)
      pure marshal {tcForeignSourceType = sourceType, tcForeignPrimitiveType = primitiveType}
