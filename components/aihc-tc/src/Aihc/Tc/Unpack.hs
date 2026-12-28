-- | Decide the heap layout of constructor fields.
--
-- The defining module decides each layout once, after its constructors are
-- registered. An importer reads the stored layout.
--
-- A constructor that a boot file declares has no unpacked field. An importer
-- of the boot file and the real module must use the same layout, but the
-- importer does not see each type of the real module. Thus the layout must
-- come from the declaration of the constructor only. GHC gives an error when
-- the two layouts are different.
module Aihc.Tc.Unpack
  ( decideConstructorRepresentations,
    unpackableConstructor,
  )
where

import Aihc.Resolve (GlobalName)
import Aihc.Tc.Env
  ( DataConFieldInfo (..),
    DataConFieldUnpack (..),
    DataConInfo (..),
    DataConInfoKey,
    DataConSourceForm (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    FieldRep (..),
    TyConFlavor (..),
    applySubstRep,
    dataConInfoKey,
    repLeaves,
  )
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Kind (expandTcTypeSynonyms)
import Aihc.Tc.Match (matchConstructorResult)
import Aihc.Tc.Monad (TcDeclarations (..), TcM, emitWarning, getKindLookup, getKinds, getsDeclarations, isUnboxStrictFieldsEnabled, lookupDataType, modifyDeclarations)
import Aihc.Tc.Types
  ( TcAxiomKey,
    TcType (..),
    TyCon,
    Unique,
    applySubst,
  )
import Aihc.Tc.Zonk (defaultTypeKinds, zonkType)
import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict qualified as Memo
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | The memo for one unpack decision.
type MemoM a = Memo.StateT (Map DataConInfoKey [FieldRep]) TcM a

data KnownCon = KnownCon
  { knownNewtype :: !Bool,
    knownLocal :: !Bool,
    knownInfo :: !DataConInfo
  }

data TypeHead
  = HeadOther
  | HeadNewtype !DataConInfo !TyCon ![TcType] !TcType
  | HeadProduct !DataConInfo

-- | Fill 'dcfiRep' for every constructor this component declares.
--
-- The two maps are the data types and the data-family instances that were
-- already present before the component. This pass does not change them.
decideConstructorRepresentations :: Map GlobalName DataTypeInfo -> Map TcAxiomKey DataFamilyInstanceInfo -> TcM ()
decideConstructorRepresentations previousTypes previousFamilies = do
  state <- getsDeclarations id
  let bootConstructors = tcsBootConstructors state
      localTypes = Map.difference (tcsDataTypes state) previousTypes
      localFamilies = Map.difference (tcsDataFamilyInstances state) previousFamilies
  -- A component without a constructor of its own has nothing to decide.
  -- The pass reads every known type when it decides, and an imported
  -- interface can hold them as facts that decode on demand, so it must
  -- not read them for nothing.
  unless (Map.null localTypes && Map.null localFamilies) $ do
    let -- A constructor of a boot file keeps the stored fields of its
        -- registration, thus the walks see it as an imported one.
        declaredInBoot key item = key `Set.member` bootConstructors && not (knownNewtype item)
        (fromBoot, local) = Map.partitionWithKey declaredInBoot (typeConstructors True localTypes <> familyConstructors True localFamilies)
        known = local <> typeConstructors False (tcsDataTypes state) <> familyConstructors False (tcsDataFamilyInstances state)
    forM_ fromBoot $ \item ->
      forM_ (dciFields (knownInfo item)) $ \field ->
        when (dcfiUnpack field == UnpackField) $
          warnUnusedUnpack (knownInfo item) "the boot file of the module declares the constructor"
    decided <- Memo.evalStateT (mapM (\(key, item) -> (,) key <$> decideCon known (knownInfo item)) (Map.toList local)) Map.empty
    let reps = Map.fromList decided
        rewrite info =
          case Map.lookup (dataConInfoKey info) reps of
            Just fieldReps -> info {dciFields = zipWith (\field rep -> field {dcfiRep = rep}) (dciFields info) fieldReps}
            Nothing -> info
    -- Only the local constructors get a representation, so only the
    -- local entries change.
    modifyDeclarations $ \current ->
      current
        { tcsDataTypes = Map.map (\info -> info {dtiConstructors = map rewrite (dtiConstructors info)}) localTypes `Map.union` tcsDataTypes current,
          tcsDataFamilyInstances = Map.map (\info -> info {dfiiConstructors = map rewrite (dfiiConstructors info)}) localFamilies `Map.union` tcsDataFamilyInstances current
        }

typeConstructors :: Bool -> Map GlobalName DataTypeInfo -> Map DataConInfoKey KnownCon
typeConstructors local types =
  Map.fromList
    [ (dataConInfoKey info, KnownCon (dtiFlavor dataType == NewtypeTyCon) local info)
    | dataType <- Map.elems types,
      info <- dtiConstructors dataType
    ]

familyConstructors :: Bool -> Map TcAxiomKey DataFamilyInstanceInfo -> Map DataConInfoKey KnownCon
familyConstructors local families =
  Map.fromList
    [ (dataConInfoKey info, KnownCon (dfiiIsNewtype family) local info)
    | family <- Map.elems families,
      info <- dfiiConstructors family
    ]

-- | The field layouts of one constructor. A constructor from an earlier
-- component keeps its stored layouts. The map has the constructors of the
-- module group, thus a constructor that is not in the map is an imported
-- one, and it also keeps its stored layouts.
decideCon :: Map DataConInfoKey KnownCon -> DataConInfo -> MemoM [FieldRep]
decideCon known info = do
  let key = dataConInfoKey info
  memo <- Memo.get
  case (Map.lookup key memo, Map.lookup key known) of
    (Just reps, _) -> pure reps
    (Nothing, Nothing) -> pure (map dcfiRep (dciFields info))
    (Nothing, Just item)
      | not (knownLocal item) -> pure (map dcfiRep (dciFields (knownInfo item)))
      | otherwise -> do
          reps <- mapM (decideField known item) (dciFields (knownInfo item))
          Memo.modify' (Map.insert key reps)
          pure reps

storedField :: DataConFieldInfo -> FieldRep
storedField field = RepStored (dcfiType field) (dcfiStrict field)

-- | Whether the field has an UNPACK pragma and is strict. GHC ignores an
-- UNPACK pragma on a lazy field. With StrictData, a field without a tilde
-- is strict.
unpackRequested :: DataConFieldInfo -> Bool
unpackRequested field = dcfiUnpack field == UnpackField && dcfiStrict field

-- | Whether the field can be unpacked: it is strict and has no NOUNPACK
-- pragma.
unpackCandidate :: DataConFieldInfo -> Bool
unpackCandidate field = dcfiStrict field && dcfiUnpack field /= NoUnpackField

-- | The layout of one field.
--
-- A field with an UNPACK pragma is unpacked when it can be, and a warning
-- tells why when it cannot. A strict field without a pragma is unpacked
-- when it can be, if the module that declares the constructor has the GHC
-- option @-funbox-strict-fields@. Without the option, it is unpacked only
-- when its unpacked layout is one word, as with the GHC option
-- @-funbox-small-strict-fields@. Thus a field such as @!Int@ stores its
-- @Int#@, and the program does not allocate an @I#@ box for each new
-- value of the field. Each heap slot is one word on every target, so one
-- leaf is one word. Without the option and without a pragma, a field with
-- a layout of no leaf stays one pointer.
decideField :: Map DataConInfoKey KnownCon -> KnownCon -> DataConFieldInfo -> MemoM FieldRep
decideField known item field =
  case dcfiUnpack field of
    UnpackField
      | knownNewtype item -> keep "a newtype has no heap field"
      | not (dcfiStrict field) -> keep "the field is not strict"
      | otherwise -> unpacked unpackRequested >>= either keep pure
    NoFieldUnpack
      | dcfiStrict field && not (knownNewtype item) -> do
          rep <- unpacked unpackCandidate
          let (_, moduleName, _) = dataConInfoKey (knownInfo item)
          unboxAll <- lift (isUnboxStrictFieldsEnabled moduleName)
          pure $ case rep of
            Right layout | unboxAll || length (repLeaves layout) == 1 -> layout
            _ -> storedField field
    _ -> pure (storedField field)
  where
    -- The walk for a pragma follows only the other pragmas, as it did
    -- before the small fields. The walk without a pragma also follows
    -- the fields that can unpack without a pragma, because each such
    -- field decides its layout with the same rule.
    unpacked follow = do
      acyclic <- lift (acyclicUnpack follow known Set.empty (dcfiType field))
      if not acyclic
        then pure (Left "the field type is recursive")
        else maybe (Left "the field type is not one product") Right <$> representationOf known (dcfiType field)
    keep reason = do
      lift (warnUnusedUnpack (knownInfo item) reason)
      pure (storedField field)

warnUnusedUnpack :: DataConInfo -> String -> TcM ()
warnUnusedUnpack info reason =
  emitWarning Nothing Nothing (OtherError ("The UNPACK pragma on " <> T.unpack (dciName info) <> " has no effect because " <> reason <> "."))

-- | Whether the unpack walk from one type meets no constructor twice.
--
-- The walk goes through each newtype and into each unpacked field of a
-- local product. A constructor from an earlier component cannot name a
-- local type, so the walk stops there. A walk that meets a constructor
-- again marks a recursive field, which stays one pointer as in GHC.
acyclicUnpack :: (DataConFieldInfo -> Bool) -> Map DataConInfoKey KnownCon -> Set DataConInfoKey -> TcType -> TcM Bool
acyclicUnpack follow known seen ty = do
  (_, classified) <- classifyType ty
  case classified of
    HeadOther -> pure True
    HeadNewtype info _ _ inner -> continue info [inner]
    HeadProduct info
      | maybe False knownLocal (Map.lookup (dataConInfoKey info) known) ->
          continue info [dcfiType field | field <- dciFields info, follow field]
      | otherwise -> pure True
  where
    continue info types
      | dataConInfoKey info `Set.member` seen = pure False
      | otherwise = and <$> mapM (acyclicUnpack follow known (Set.insert (dataConInfoKey info) seen)) types

-- | The layout of one unpacked field type. 'Nothing' means the type is not
-- one product after newtype erasure. The walk must be acyclic.
representationOf :: Map DataConInfoKey KnownCon -> TcType -> MemoM (Maybe FieldRep)
representationOf known ty = do
  (prepared, classified) <- lift (classifyType ty)
  case classified of
    HeadOther -> pure Nothing
    HeadNewtype _ tyCon arguments inner ->
      fmap (RepCast tyCon arguments) <$> representationOf known inner
    HeadProduct info -> do
      reps <- decideCon known info
      substitution <- lift (fromMaybe Map.empty <$> matchResult info prepared)
      let leaves = concatMap (repLeaves . applySubstRep substitution) reps
      -- The outer case binds these arguments, so each leaf is stored.
      pure (Just (RepUnpack (dataConInfoKey info) [RepStored leafType strict | (leafType, strict) <- leaves]))

classifyType :: TcType -> TcM (TcType, TypeHead)
classifyType ty = do
  prepared <- prepareType ty
  case splitTyCon prepared of
    Nothing -> pure (prepared, HeadOther)
    Just (tyCon, arguments) -> do
      maybeType <- lookupDataType tyCon
      (,) prepared <$> typeHead tyCon arguments maybeType

typeHead :: TyCon -> [TcType] -> Maybe DataTypeInfo -> TcM TypeHead
typeHead tyCon arguments maybeType =
  case maybeType of
    Just dataType
      | dtiFlavor dataType == NewtypeTyCon,
        [info] <- dtiConstructors dataType,
        [field] <- dciFields info,
        null (dciExTyVars info),
        null (dciTheta info) ->
          HeadNewtype info tyCon arguments <$> instantiate info (TcTyCon tyCon arguments) (dcfiType field)
    Just dataType
      | Just info <- unpackableConstructor dataType ->
          pure (HeadProduct info)
    _ -> pure HeadOther

-- | The constructor that a strict field with an UNPACK pragma can unpack.
-- Only a data type with one constructor has one. The field can be in
-- any module, also when the export list hides this constructor.
unpackableConstructor :: DataTypeInfo -> Maybe DataConInfo
unpackableConstructor dataType
  | dtiFlavor dataType == DataTyCon,
    [info] <- dtiConstructors dataType,
    unpackableProduct info =
      Just info
  | otherwise = Nothing

unpackableProduct :: DataConInfo -> Bool
unpackableProduct info =
  null (dciExTyVars info) && null (dciTheta info) && heapConstructor info

instantiate :: DataConInfo -> TcType -> TcType -> TcM TcType
instantiate info useTy fieldTy = maybe fieldTy (`applySubst` fieldTy) <$> matchResult info useTy

matchResult :: DataConInfo -> TcType -> TcM (Maybe (Map Unique TcType))
matchResult info useTy = do
  kinds <- getKinds
  lookupKind <- getKindLookup
  pure (matchConstructorResult kinds lookupKind (dciUnivTyVars info) (dciResTy info) useTy)

splitTyCon :: TcType -> Maybe (TyCon, [TcType])
splitTyCon ty =
  case ty of
    TcTyCon tyCon arguments -> Just (tyCon, arguments)
    TcKindedTyCon tyCon _ -> Just (tyCon, [])
    TcAppTy function argument ->
      case splitTyCon function of
        Just (tyCon, arguments) -> Just (tyCon, arguments <> [argument])
        Nothing -> Nothing
    _ -> Nothing

prepareType :: TcType -> TcM TcType
prepareType ty = do
  zonked <- zonkType ty
  expanded <- expandTcTypeSynonyms Set.empty zonked
  defaultTypeKinds expanded

heapConstructor :: DataConInfo -> Bool
heapConstructor info =
  case dciSourceForm info of
    UnboxedTupleDataCon -> False
    UnboxedSumDataCon {} -> False
    _ -> True
