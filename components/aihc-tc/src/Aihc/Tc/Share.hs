-- | Share equal parts of a unit's new interface facts.
--
-- Apply this pass before the merge with imported facts and the export
-- projection. Each module then retains the same objects for imported
-- facts. A new copy of those facts would increase both time and memory.
-- The result equals the input. Only the heap layout changes.
module Aihc.Tc.Share
  ( shareTcInterface,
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
import Data.Maybe (fromMaybe)
import Data.Text (Text)

-- | Share equal parts of the facts that one unit declares.
shareTcInterface :: TcInterface -> TcInterface
shareTcInterface interface =
  case runShare (shareInterface interface) emptyState of
    Result shared _ -> shared

-- The tables of the parts seen so far. A part is looked up after its own
-- parts are shared, and each shared part has an identity. So a table is
-- keyed by the constructor of a part and the identities of its parts: a
-- lookup reads a few integers and never walks a type. Each distinct
-- part ends up in a table once, and the tables die with the pass.
data ShareState = ShareState
  { stateTyCons :: !(Map (TyCon, Bool) (Int, TyCon)),
    -- | The type variables by unique and then by the identity of the kind.
    -- Nearly all variables with one unique have one name, so the names are
    -- in a list.
    stateTyVars :: !(IntMap (IntMap [(Int, TyVarId)])),
    stateTypes :: !(Trie (Int, TcType)),
    statePreds :: !(Trie (Int, Pred)),
    stateSchemes :: !(Trie TypeScheme),
    stateLiterals :: !(Map TyLit Int),
    stateNames :: !(Map Text Int),
    stateNextId :: !Int
  }

-- | A table with a list of integers as its key. The key of a part is the
-- number of its constructor and the identities of its shared parts. A
-- constructor with more than one list gives the lengths of the lists
-- first. Thus two parts have equal keys exactly when they are equal,
-- because equal parts are already one object with one identity.
data Trie part = Trie !(Maybe part) !(IntMap (Trie part))

emptyTrie :: Trie part
emptyTrie = Trie Nothing IntMap.empty

lookupTrie :: [Int] -> Trie part -> Maybe part
lookupTrie [] (Trie part _) = part
lookupTrie (step : steps) (Trie _ branches) =
  case IntMap.lookup step branches of
    Just branch -> lookupTrie steps branch
    Nothing -> Nothing

insertTrie :: [Int] -> part -> Trie part -> Trie part
insertTrie [] part (Trie _ branches) = Trie (Just part) branches
insertTrie (step : steps) part (Trie value branches) =
  Trie value (IntMap.insert step branch branches)
  where
    branch = insertTrie steps part (fromMaybe emptyTrie (IntMap.lookup step branches))

emptyState :: ShareState
emptyState = ShareState Map.empty IntMap.empty emptyTrie emptyTrie emptyTrie Map.empty Map.empty 0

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
intern :: (ShareState -> Trie (Int, part)) -> (Trie (Int, part) -> ShareState -> ShareState) -> [Int] -> part -> Share (Int, part)
intern select store key part =
  Share
    ( \state ->
        case lookupTrie key (select state) of
          Just known -> Result known state
          Nothing ->
            let identity = stateNextId state
                recorded = (identity, part)
             in Result recorded ((store (insertTrie key recorded (select state)) state) {stateNextId = identity + 1})
    )

-- | The identity of a value that is not a part with an object of its own.
identify :: (Ord value) => (ShareState -> Map value Int) -> (Map value Int -> ShareState -> ShareState) -> value -> Share Int
identify select store value =
  Share
    ( \state ->
        case Map.lookup value (select state) of
          Just known -> Result known state
          Nothing ->
            let identity = stateNextId state
             in Result identity ((store (Map.insert value identity (select state)) state) {stateNextId = identity + 1})
    )

-- Sharing of the parts, bottom up.

shareTyCon :: TyCon -> Share TyCon
shareTyCon tyCon = snd <$> shareTyConKeyed tyCon

-- | The key also has the flag that tells whether the applications of the
-- constructor keep their kind arguments. 'TyCon' equality does not read
-- this flag. Without it in the key, each use of a constructor gets the
-- flag of the first use that the pass finds, which is often the
-- 'tciTyCon' of the constructor without the flag. The congruence graph
-- reads the flag (see 'kindedTypeShape'), so the same type then has two
-- shapes.
shareTyConKeyed :: TyCon -> Share (Int, TyCon)
shareTyConKeyed tyCon =
  Share
    ( \state ->
        case Map.lookup key (stateTyCons state) of
          Just known -> Result known state
          Nothing ->
            let identity = stateNextId state
                recorded = (identity, tyCon)
             in Result recorded state {stateTyCons = Map.insert key recorded (stateTyCons state), stateNextId = identity + 1}
    )
  where
    key = (tyCon, tyConKeepsKindArguments tyCon)

shareTyVar :: TyVarId -> Share TyVarId
shareTyVar variable = snd <$> shareTyVarKeyed variable

shareTyVarKeyed :: TyVarId -> Share (Int, TyVarId)
shareTyVarKeyed variable = do
  (kindId, kind) <- shareTypeKeyed (tvKind variable)
  let unique@(Unique uniqueId) = tvUnique variable
      name = tvName variable
  Share
    ( \state ->
        let byKind = fromMaybe IntMap.empty (IntMap.lookup uniqueId (stateTyVars state))
            named = fromMaybe [] (IntMap.lookup kindId byKind)
         in case [entry | entry@(_, known) <- named, tvName known == name] of
              known : _ -> Result known state
              [] ->
                let identity = stateNextId state
                    recorded = (identity, mkTyVarId name unique kind)
                    table = IntMap.insert uniqueId (IntMap.insert kindId (recorded : named) byKind) (stateTyVars state)
                 in Result recorded state {stateTyVars = table, stateNextId = identity + 1}
    )

shareType :: TcType -> Share TcType
shareType ty = snd <$> shareTypeKeyed ty

shareTypeKeyed :: TcType -> Share (Int, TcType)
shareTypeKeyed ty =
  case ty of
    TcTyVar variable -> do
      (v, variable') <- shareTyVarKeyed variable
      record [0, v] (TcTyVar variable')
    TcMetaTv (Unique unique) -> record [1, unique] ty
    TcTyConApp tyCon kindArguments arguments -> do
      (c, tyCon') <- shareTyConKeyed tyCon
      (ks, kindArguments') <- mapAndUnzipM shareTypeKeyed kindArguments
      (as, arguments') <- mapAndUnzipM shareTypeKeyed arguments
      record (2 : c : length ks : ks <> as) (TcTyConApp tyCon' kindArguments' arguments')
    TcArrowTy -> record [3] ty
    TcTyLit literal -> do
      l <- identify stateLiterals (\table state -> state {stateLiterals = table}) literal
      record [8, l] ty
    TcFunTy argument result -> do
      (a, argument') <- shareTypeKeyed argument
      (r, result') <- shareTypeKeyed result
      record [4, a, r] (TcFunTy argument' result')
    TcForAllTy variable body -> do
      (v, variable') <- shareTyVarKeyed variable
      (b, body') <- shareTypeKeyed body
      record [5, v, b] (TcForAllTy variable' body')
    TcQualTy predicates body -> do
      (ps, predicates') <- mapAndUnzipM sharePredKeyed predicates
      (b, body') <- shareTypeKeyed body
      record (6 : b : ps) (TcQualTy predicates' body')
    TcAppTy function argument -> do
      (f, function') <- shareTypeKeyed function
      (a, argument') <- shareTypeKeyed argument
      record [7, f, a] (TcAppTy function' argument')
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
      record (0 : c : length ks : ks <> as) (ClassPredApp tyCon' kindArguments' arguments')
    EqPred left right -> do
      (l, left') <- shareTypeKeyed left
      (r, right') <- shareTypeKeyed right
      record [1, l, r] (EqPred left' right')
    QuantifiedPred variables antecedents consequent -> do
      (vs, variables') <- mapAndUnzipM shareTyVarKeyed variables
      (as, antecedents') <- mapAndUnzipM sharePredKeyed antecedents
      (c, consequent') <- sharePredKeyed consequent
      record (2 : c : length vs : vs <> as) (QuantifiedPred variables' antecedents' consequent')
    IParamPred name payload -> do
      (p, payload') <- shareTypeKeyed payload
      n <- identify stateNames (\table state -> state {stateNames = table}) name
      record [3, n, p] (IParamPred name payload')
    IrredPred constraint -> do
      (c, constraint') <- shareTypeKeyed constraint
      record [4, c] (IrredPred constraint')
  where
    record = intern statePreds (\table state -> state {statePreds = table})

shareScheme :: TypeScheme -> Share TypeScheme
shareScheme (Scheme inferred specified predicates body) = do
  (is, inferred') <- mapAndUnzipM shareTyVarKeyed inferred
  (ss, specified') <- mapAndUnzipM shareTyVarKeyed specified
  (ps, predicates') <- mapAndUnzipM sharePredKeyed predicates
  (b, body') <- shareTypeKeyed body
  let key = b : length is : length ss : is <> ss <> ps
      rebuilt = Scheme inferred' specified' predicates' body'
  Share
    ( \state ->
        case lookupTrie key (stateSchemes state) of
          Just known -> Result known state
          Nothing -> Result rebuilt state {stateSchemes = insertTrie key rebuilt (stateSchemes state)}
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
  pure info {iiClass = classTyCon, iiDictType = dictType, iiTyVars = tyVars, iiContext = context, iiHead = headTypes}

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
