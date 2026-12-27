{-# LANGUAGE OverloadedStrings #-}

module Aihc.Cli.TypeArtifact
  ( TypeArtifact (..),
    decodeTypeArtifact,
    encodeTypeArtifactParts,
    encodeTypeInterfaceBody,
    decodeTypeInterfaceBody,
    putTyConDefinition,
    getTyConDefinition,
    putTyConFlavor,
    getTyConFlavor,
    putTermKey,
    getTermKey,
    putRequiredTypeArguments,
    getRequiredTypeArguments,
  )
where

import Aihc.Cbor (cborArray, cborInt, cborText, cborWord, getArrayLength, getInt, getText, getWord, (<*!>))
import Aihc.Cli.InterfaceParts (InterfacePart (..), PartIndex (..), interfaceParts)
import Aihc.Cli.InterfaceTyCons (interfaceTyCons)
import Aihc.Resolve (GlobalName (..), LocalId (..), PackageId (..), ResolutionNamespace (..))
import Aihc.Tc
  ( CompleteSet (..),
    AssociatedTypeInfo (..),
    ClassInfo (..),
    DataConFieldInfo (..),
    DataConFieldUnpack (..),
    DataConInfo (..),
    DataConSourceForm (..),
    DataFamilyInstanceInfo (..),
    DataTypeInfo (..),
    Entity (..),
    FieldRep (..),
    FunDep (..),
    RequiredTypeArgument (..),
    InstanceInfo (..),
    Pred (..),
    TcInterface (..),
    TcType (..),
    TyCon,
    TyConFlavor (..),
    TyConInfo (..),
    TyVarId (..),
    TypeFamilyInstanceInfo (..),
    TypeScheme (..),
    Unique (..),
    tcInterfaceClasses,
    tcInterfaceDataFamilyInstances,
    tcInterfaceDataTypes,
    tcInterfaceForeignImports,
    tcInterfaceFromLists,
    tcInterfaceInstances,
    tcInterfacePatSyns,
    tcInterfaceTerms,
    tcInterfaceTyCons,
    tcInterfaceTypeFamilyInstances,
    tvKind,
    tyConArity,
    tyConName,
  )
import Aihc.Tc.Annotations (TcForeignAbiType (..), TcForeignCApi (..), TcForeignCApiKind (..), TcForeignEffect (..), TcForeignImportAnnotation (..), TcForeignImportInfo (..), TcForeignMarshal (..), TcForeignSafety (..), TcForeignTarget (..))
import Aihc.Tc.Env (CType (..), PatSynDirection (..), PatSynInfo (..), Role (..), TypeSynonymInfo (..))
import Aihc.Tc.Types (Exact (..), TyLit (..), schemePredDepths, withPredDepths, mkTyConWithNamespace, mkTyVarId, setTyConDeclaredFacts, setTyVarVisible, tvVisible, setTyConKeepsKindArguments, tyConIsGenerative, tyConIsMonokinded, tyConKeepsKindArguments, tyConModuleName, tyConNamespace, tyConPackageId)
import Control.Monad (replicateM, unless, when, (<$!>))
import Data.Array (Array, listArray, (!))
import Data.Binary.Get qualified as Get
import Data.Bits (testBit)
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)

data TypeArtifact = TypeArtifact
  { typeArtifactModuleName :: !Text,
    typeArtifactInstanceProviders :: !(Map Text [(PackageId, Text)]),
    -- | The modules of other module groups that the module group of this
    -- module imports, each with its package. The facts of this module can
    -- refer to the facts of these modules and of the modules below them.
    typeArtifactImports :: ![(PackageId, Text)],
    -- | The modules of this package that the module group imports only with
    -- a SOURCE pragma, also through a boot file. The facts of this module
    -- can refer to their types, but they are not below this module.
    typeArtifactBoots :: ![Text],
    -- | The other modules of the module group of this module.
    typeArtifactSiblings :: ![Text],
    -- | The first unique of the facts. Each module group has its own
    -- range of uniques, see 'Aihc.Tc.Share.publishTcInterface'. The bytes
    -- of the facts have the difference from this number.
    typeArtifactUniqueBase :: !Int,
    -- | The facts that the module declares. Each fact is in the artifact
    -- of one module only.
    typeArtifactInterface :: TcInterface
  }
  deriving (Show)

-- | What a decoder resolves a reference against: the type constructors of
-- the artifact and the parts numbered before the one being read.
data PartTable = PartTable
  { tableTyCons :: !(Array Int TyCon),
    tableParts :: !(IntMap InterfacePart)
  }

-- | The bytes of an artifact, and the bytes of its facts for a digest.
encodeTypeArtifactParts :: TypeArtifact -> (BL.ByteString, BL.ByteString)
encodeTypeArtifactParts artifact =
  ( Builder.toLazyByteString $
      cborArray 9
        <> cborText "aihc-type"
        <> cborText (typeArtifactModuleName artifact)
        <> encodeList encodeModuleProviders (Map.toAscList (typeArtifactInstanceProviders artifact))
        <> encodeList encodeProvider (typeArtifactImports artifact)
        <> encodeList cborText (typeArtifactBoots artifact)
        <> encodeList cborText (typeArtifactSiblings artifact)
        <> cborInt (typeArtifactUniqueBase artifact)
        <> Builder.lazyByteString interfaceBytes,
    interfaceBytes
  )
  where
    interfaceBytes = encodeTypeInterface (typeArtifactUniqueBase artifact) (typeArtifactInterface artifact)
    encodeModuleProviders (name, providers) = cborArray 2 <> cborText name <> encodeList encodeProvider providers
    encodeProvider (packageId, moduleName) = cborArray 2 <> putPackageId packageId <> cborText moduleName

encodeTypeInterface :: Int -> TcInterface -> BL.ByteString
encodeTypeInterface base interface =
  let tyCons = Set.toAscList (interfaceTyCons interface)
      tyConTable = Map.fromList (zip tyCons [0 ..])
   in Builder.toLazyByteString
        ( encodeList putTyConDefinition tyCons
            <> putInterfaceBody base tyConTable interface
        )

-- | The parts and the facts of an interface, against a table of type
-- constructors the caller writes on its own. Every type constructor of
-- the interface must be in the table.
encodeTypeInterfaceBody :: Map TyCon Word64 -> TcInterface -> Builder.Builder
encodeTypeInterfaceBody = putInterfaceBody 0

-- | The body of an interface. The bytes have each unique as its difference
-- from the given number.
putInterfaceBody :: Int -> Map TyCon Word64 -> TcInterface -> Builder.Builder
putInterfaceBody base tyConTable interface =
  let (parts, index) = interfaceParts tyConTable interface
   in encodeList (putPart base index) parts <> putInterface base index interface

-- | The inverse of 'encodeTypeInterfaceBody', against the type
-- constructor table of the caller.
decodeTypeInterfaceBody :: Array Int TyCon -> BL.ByteString -> Either String TcInterface
decodeTypeInterfaceBody = runInterface 0

decodeTypeArtifact :: BL.ByteString -> Either String TypeArtifact
decodeTypeArtifact bytes =
  case Get.runGetOrFail getArtifact bytes of
    Left (_, _, message) -> Left message
    Right (remaining, _, artifact)
      | BL.null remaining -> Right artifact
      | otherwise -> Left "invalid trailing data"

getArtifact :: Get.Get TypeArtifact
getArtifact = do
  expectArray 9
  expectText "aihc-type"
  typeArtifactModuleName <- getText
  typeArtifactInstanceProviders <- Map.fromList <$!> getList getModuleProviders
  typeArtifactImports <- getList getProvider
  typeArtifactBoots <- getList getText
  typeArtifactSiblings <- getList getText
  typeArtifactUniqueBase <- getInt
  tyCons <- getList getTyConDefinition
  let tyConTable = listArray (0, length tyCons - 1) tyCons
  interfaceBytes <- Get.getRemainingLazyByteString
  typeArtifactInterface <- either fail pure (runInterface typeArtifactUniqueBase tyConTable interfaceBytes)
  pure TypeArtifact {typeArtifactModuleName, typeArtifactInstanceProviders, typeArtifactImports, typeArtifactBoots, typeArtifactSiblings, typeArtifactUniqueBase, typeArtifactInterface}
  where
    getModuleProviders = expectArray 2 >> ((,) <$!> getText <*!> getList getProvider)
    getProvider = expectArray 2 >> ((,) <$!> getPackageId <*!> getText)

-- | The interface part of an artifact. It is decoded on its own because the
-- type constructor table comes before it.
runInterface :: Int -> Array Int TyCon -> BL.ByteString -> Either String TcInterface
runInterface base tyCons bytes =
  case Get.runGetOrFail (getPartTable base tyCons >>= getInterface base) bytes of
    Left (_, _, message) -> Left message
    Right (_, _, interface) -> Right interface

putInterface :: Int -> PartIndex -> TcInterface -> Builder.Builder
putInterface base table interface =
  cborArray 12
    <> encodeList (putTerm table) (tcInterfaceTerms interface)
    <> encodeList (putTyConInfo table) (tcInterfaceTyCons interface)
    <> encodeList (putDataTypeInfo table) (tcInterfaceDataTypes interface)
    <> encodeList (putClassInfo table) (tcInterfaceClasses interface)
    <> encodeList (putInstanceInfo table) (tcInterfaceInstances interface)
    <> encodeList (putDataFamilyInstanceInfo table) (tcInterfaceDataFamilyInstances interface)
    <> encodeList (putTypeFamilyInstanceInfo table) (tcInterfaceTypeFamilyInstances interface)
    <> encodeList (putPatSynInfo table) (tcInterfacePatSyns interface)
    <> encodeList (putForeignImport table) (tcInterfaceForeignImports interface)
    <> encodeList putCompleteSet (Set.toList (tcInterfaceCompleteSets interface))
    <> cborInt (tcInterfaceUniqueBound interface - base)
    <> encodeList putRequiredTypeArguments (Map.toList (tcInterfaceRequiredArgumentMap interface))

getInterface :: Int -> PartTable -> Get.Get TcInterface
getInterface base table = do
  length' <- getArrayLength
  terms <- getList (getTerm table)
  tyCons <- getList (getTyConInfo table)
  dataTypes <- getList (getDataTypeInfo table)
  classes <- getList (getClassInfo table)
  instances <- getList (getInstanceInfo table)
  dataFamilyInstances <- getList (getDataFamilyInstanceInfo table)
  typeFamilyInstances <-
    if length' >= 7
      then getList (getTypeFamilyInstanceInfo table)
      else pure []
  patSyns <-
    if length' >= 8
      then getList (getPatSynInfo table)
      else pure []
  foreignImports <-
    if length' >= 9
      then getList (getForeignImport table)
      else pure []
  completeSets <-
    if length' >= 11
      then getList getCompleteSet
      else pure []
  uniqueBound <-
    if length' >= 10
      then (base +) <$!> getInt
      else pure 0
  requiredArguments <-
    if length' >= 12
      then getList getRequiredTypeArguments
      else pure []
  when (length' < 6 || length' > 12) $
    fail ("unsupported type interface array length: " <> show length')
  pure (tcInterfaceFromLists uniqueBound terms tyCons dataTypes classes instances dataFamilyInstances typeFamilyInstances patSyns foreignImports requiredArguments completeSets)

-- | Write the required type arguments of one function.
putRequiredTypeArguments :: (Entity, [RequiredTypeArgument]) -> Builder.Builder
putRequiredTypeArguments (key, arguments) = cborArray 2 <> putTermKey key <> encodeList putArgument arguments
  where
    putArgument argument = cborArray 2 <> cborInt (requiredArgumentPosition argument) <> cborInt (requiredArgumentTypeIndex argument)

getRequiredTypeArguments :: Get.Get (Entity, [RequiredTypeArgument])
getRequiredTypeArguments = expectArray 2 >> ((,) <$!> getTermKey <*!> getList getArgument)
  where
    getArgument = expectArray 2 >> (RequiredTypeArgument <$!> getInt <*!> getInt)

putCompleteSet :: CompleteSet -> Builder.Builder
putCompleteSet set =
  cborArray 3
    <> putOrigin (completeSetOrigin set)
    <> encodeList putTermKey (completeSetMembers set)
    <> putMaybe (putTermKey . EntityGlobal) (completeSetType set)

getCompleteSet :: Get.Get CompleteSet
getCompleteSet = expectArray 3 >> (CompleteSet <$!> getOrigin <*!> getList getTermKey <*!> getMaybe getGlobalKey)
  where
    getGlobalKey = do
      key <- getTermKey
      case key of
        EntityGlobal global -> pure global
        _ -> fail "the type of a COMPLETE pragma is not global"

putForeignImport :: PartIndex -> (Entity, TcForeignImportInfo) -> Builder.Builder
putForeignImport table (key, info) = cborArray 2 <> putTermKey key <> putForeignImportInfo table info

getForeignImport :: PartTable -> Get.Get (Entity, TcForeignImportInfo)
getForeignImport table = expectArray 2 >> ((,) <$!> getTermKey <*!> getForeignImportInfo table)

putForeignImportInfo :: PartIndex -> TcForeignImportInfo -> Builder.Builder
putForeignImportInfo table info =
  case info of
    TcForeignPrimImport Nothing -> cborArray 1 <> cborWord 0
    TcForeignPrimImport (Just entity) -> cborArray 2 <> cborWord 0 <> cborText entity
    TcForeignCCallImport safety plan ->
      cborArray 3 <> cborWord 1 <> putForeignSafety safety <> putForeignPlan table plan

getForeignImportInfo :: PartTable -> Get.Get TcForeignImportInfo
getForeignImportInfo table = do
  length' <- getArrayLength
  tag <- getWord
  case (length', tag) of
    (1, 0) -> pure (TcForeignPrimImport Nothing)
    (2, 0) -> TcForeignPrimImport . Just <$!> getText
    (3, 1) -> TcForeignCCallImport <$!> getForeignSafety <*!> getForeignPlan table
    _ -> fail "unsupported foreign import info"

putForeignSafety :: TcForeignSafety -> Builder.Builder
putForeignSafety safety =
  cborWord $
    case safety of
      TcForeignSafe -> 0
      TcForeignUnsafe -> 1
      TcForeignInterruptible -> 2

getForeignSafety :: Get.Get TcForeignSafety
getForeignSafety = do
  tag <- getWord
  case tag of
    0 -> pure TcForeignSafe
    1 -> pure TcForeignUnsafe
    2 -> pure TcForeignInterruptible
    _ -> fail "unsupported foreign safety"

putForeignPlan :: PartIndex -> TcForeignImportAnnotation -> Builder.Builder
putForeignPlan table plan =
  cborArray 6
    <> encodeList (putForeignMarshal table) (tcForeignArguments plan)
    <> putForeignMarshal table (tcForeignResult plan)
    <> putForeignEffect (tcForeignEffect plan)
    <> cborText (tcForeignSymbol plan)
    <> putForeignTarget table (tcForeignTarget plan)
    <> encodeList putForeignCApi (maybeToList (tcForeignCApi plan))

getForeignPlan :: PartTable -> Get.Get TcForeignImportAnnotation
getForeignPlan table = do
  expectArray 6
  tcForeignArguments <- getList (getForeignMarshal table)
  tcForeignResult <- getForeignMarshal table
  tcForeignEffect <- getForeignEffect
  tcForeignSymbol <- getText
  tcForeignTarget <- getForeignTarget table
  tcForeignCApi <- listToMaybe <$!> getList getForeignCApi
  pure TcForeignImportAnnotation {tcForeignArguments, tcForeignResult, tcForeignEffect, tcForeignSymbol, tcForeignTarget, tcForeignCApi}

-- | How a @capi@ import reaches its entity.  The header is encoded as a list
-- so that an absent header needs no separate tag.
putForeignCApi :: TcForeignCApi -> Builder.Builder
putForeignCApi capi =
  cborArray 2
    <> encodeList cborText (maybeToList (tcForeignCApiHeader capi))
    <> cborWord (case tcForeignCApiKind capi of TcForeignCApiFunction -> 0; TcForeignCApiValue -> 1)

getForeignCApi :: Get.Get TcForeignCApi
getForeignCApi = do
  expectArray 2
  tcForeignCApiHeader <- listToMaybe <$!> getList getText
  tag <- getWord
  tcForeignCApiKind <-
    case tag of
      0 -> pure TcForeignCApiFunction
      1 -> pure TcForeignCApiValue
      _ -> fail "unsupported capi foreign import kind"
  pure TcForeignCApi {tcForeignCApiHeader, tcForeignCApiKind}

putForeignMarshal :: PartIndex -> TcForeignMarshal -> Builder.Builder
putForeignMarshal table marshal =
  cborArray 5
    <> putType table (tcForeignSourceType marshal)
    <> putType table (tcForeignPrimitiveType marshal)
    <> encodeList cborText (tcForeignConstructors marshal)
    <> putForeignAbiType (tcForeignAbiType marshal)
    <> putMaybe putCType (tcForeignCType marshal)

getForeignMarshal :: PartTable -> Get.Get TcForeignMarshal
getForeignMarshal table = do
  expectArray 5
  tcForeignSourceType <- getType table
  tcForeignPrimitiveType <- getType table
  tcForeignConstructors <- getList getText
  tcForeignAbiType <- getForeignAbiType
  tcForeignCType <- getMaybe getCType
  pure TcForeignMarshal {tcForeignSourceType, tcForeignPrimitiveType, tcForeignConstructors, tcForeignAbiType, tcForeignCType}

putCType :: CType -> Builder.Builder
putCType cType = cborArray 2 <> putMaybe cborText (cTypeHeader cType) <> cborText (cTypeName cType)

getCType :: Get.Get CType
getCType = expectArray 2 >> (CType <$!> getMaybe getText <*!> getText)

putForeignEffect :: TcForeignEffect -> Builder.Builder
putForeignEffect effect =
  cborWord $
    case effect of
      TcForeignPure -> 0
      TcForeignRealWorld -> 1

getForeignEffect :: Get.Get TcForeignEffect
getForeignEffect = do
  tag <- getWord
  case tag of
    0 -> pure TcForeignPure
    1 -> pure TcForeignRealWorld
    _ -> fail "unsupported foreign effect"

putForeignTarget :: PartIndex -> TcForeignTarget -> Builder.Builder
putForeignTarget table target = case target of
  TcForeignCall -> cborWord 0
  TcForeignAddress -> cborWord 1
  TcForeignDynamic -> cborWord 2
  TcForeignWrapper pointer -> cborArray 2 <> cborWord 3 <> putForeignMarshal table pointer
  TcForeignFunctionAddress pointer -> cborArray 2 <> cborWord 4 <> putForeignMarshal table pointer

getForeignTarget :: PartTable -> Get.Get TcForeignTarget
getForeignTarget table = do
  initial <- Get.lookAhead Get.getWord8
  if initial == 0x82
    then do
      expectArray 2
      tag <- getWord
      case tag of
        3 -> TcForeignWrapper <$> getForeignMarshal table
        4 -> TcForeignFunctionAddress <$> getForeignMarshal table
        _ -> fail "unsupported foreign target"
    else do
      tag <- getWord
      case tag of
        0 -> pure TcForeignCall
        1 -> pure TcForeignAddress
        2 -> pure TcForeignDynamic
        _ -> fail "unsupported foreign target"

putForeignAbiType :: TcForeignAbiType -> Builder.Builder
putForeignAbiType abiType =
  cborWord $
    case abiType of
      TcForeignInt -> 0
      TcForeignInt8 -> 1
      TcForeignInt16 -> 2
      TcForeignInt32 -> 3
      TcForeignInt64 -> 4
      TcForeignWord -> 5
      TcForeignWord8 -> 6
      TcForeignWord16 -> 7
      TcForeignWord32 -> 8
      TcForeignWord64 -> 9
      TcForeignAddr -> 10
      TcForeignVoid -> 11
      TcForeignFloat -> 12
      TcForeignDouble -> 13
      TcForeignHeapObject -> 14

getForeignAbiType :: Get.Get TcForeignAbiType
getForeignAbiType = do
  tag <- getWord
  case tag of
    0 -> pure TcForeignInt
    1 -> pure TcForeignInt8
    2 -> pure TcForeignInt16
    3 -> pure TcForeignInt32
    4 -> pure TcForeignInt64
    5 -> pure TcForeignWord
    6 -> pure TcForeignWord8
    7 -> pure TcForeignWord16
    8 -> pure TcForeignWord32
    9 -> pure TcForeignWord64
    10 -> pure TcForeignAddr
    11 -> pure TcForeignVoid
    12 -> pure TcForeignFloat
    13 -> pure TcForeignDouble
    14 -> pure TcForeignHeapObject
    _ -> fail "unsupported foreign ABI type"

putPatSynInfo :: PartIndex -> PatSynInfo -> Builder.Builder
putPatSynInfo table info =
  cborArray 9
    <> cborText (psiName info)
    <> putOrigin (psiOrigin info)
    <> cborWord (fromIntegral (psiArity info))
    <> encodeList cborText (psiFields info)
    <> putPatSynDirection (psiDirection info)
    <> putTypeScheme table (psiScheme info)
    <> encodeList (putPred table) (psiReqTheta info)
    <> encodeList (putPred table) (psiProvTheta info)
    <> encodeList (putMaybe putTermKey) (psiCompleteAt info)

getPatSynInfo :: PartTable -> Get.Get PatSynInfo
getPatSynInfo table = do
  expectArray 9
  psiName <- getText
  psiOrigin <- getOrigin
  psiArity <- fromIntegral <$!> getWord
  psiFields <- getList getText
  psiDirection <- getPatSynDirection
  psiScheme <- getTypeScheme table
  psiReqTheta <- getList (getPred table)
  psiProvTheta <- getList (getPred table)
  psiCompleteAt <- getList (getMaybe getTermKey)
  pure PatSynInfo {psiName, psiOrigin, psiArity, psiFields, psiDirection, psiScheme, psiReqTheta, psiProvTheta, psiCompleteAt}

putPatSynDirection :: PatSynDirection -> Builder.Builder
putPatSynDirection direction =
  cborWord $
    case direction of
      PatSynUnidirectionalInfo -> 0
      PatSynImplicitBidirectionalInfo -> 1
      PatSynExplicitBidirectionalInfo -> 2

getPatSynDirection :: Get.Get PatSynDirection
getPatSynDirection = do
  tag <- getWord
  case tag of
    0 -> pure PatSynUnidirectionalInfo
    1 -> pure PatSynImplicitBidirectionalInfo
    2 -> pure PatSynExplicitBidirectionalInfo
    _ -> fail "unsupported pattern synonym direction"

putTerm :: PartIndex -> (Entity, TypeScheme) -> Builder.Builder
putTerm table (key, scheme) = cborArray 2 <> putTermKey key <> putTypeScheme table scheme

getTerm :: PartTable -> Get.Get (Entity, TypeScheme)
getTerm table = expectArray 2 >> ((,) <$!> getTermKey <*!> getTypeScheme table)

putTermKey :: Entity -> Builder.Builder
putTermKey key = case key of
  EntityLocal (LocalId unique) -> cborArray 2 <> cborWord 0 <> cborInt unique
  EntityGlobal (GlobalName identifier (PackageId packageId) moduleName namespace) ->
    cborArray 5 <> cborWord 1 <> cborText packageId <> cborText moduleName <> cborText identifier <> putResolutionNamespace namespace
  EntitySyntax -> cborArray 1 <> cborWord 2

getTermKey :: Get.Get Entity
getTermKey = do
  length' <- getArrayLength
  tag <- getWord
  case (length', tag) of
    (2, 0) -> EntityLocal . LocalId <$!> getInt
    (5, 1) -> do
      packageId <- PackageId <$!> getText
      moduleName <- getText
      identifier <- getText
      EntityGlobal . GlobalName identifier packageId moduleName <$!> getResolutionNamespace
    (1, 2) -> pure EntitySyntax
    _ -> fail "unsupported term key"

putTypeScheme :: PartIndex -> TypeScheme -> Builder.Builder
putTypeScheme index scheme = putNumber "type scheme" (Map.lookup (Exact scheme) (partIndexSchemes index))

getTypeScheme :: PartTable -> Get.Get TypeScheme
getTypeScheme table = getWord >>= partScheme (tableParts table)

putTyVar :: PartIndex -> TyVarId -> Builder.Builder
putTyVar index variable = putNumber "type variable" (Map.lookup (Exact variable) (partIndexTyVars index))

getTyVar :: PartTable -> Get.Get TyVarId
getTyVar table = getWord >>= partTyVar (tableParts table)

putUnique :: Int -> Unique -> Builder.Builder
putUnique base (Unique value) = cborInt (value - base)

getUnique :: Int -> Get.Get Unique
getUnique base = Unique . (base +) <$!> getInt

putTyConDefinition :: TyCon -> Builder.Builder
putTyConDefinition tyCon =
  cborArray 6
    <> putPackageId (tyConPackageId tyCon)
    <> cborText (tyConModuleName tyCon)
    <> putResolutionNamespace (tyConNamespace tyCon)
    <> cborText (tyConName tyCon)
    <> cborInt (tyConArity tyCon)
    <> cborWord (sum [bit' | (bit', True) <- zip [1, 2, 4] [tyConKeepsKindArguments tyCon, tyConIsGenerative tyCon, tyConIsMonokinded tyCon]])

getTyConDefinition :: Get.Get TyCon
getTyConDefinition = do
  expectArray 6
  packageId <- getPackageId
  moduleName <- getText
  namespace <- getResolutionNamespace
  tyCon <- mkTyConWithNamespace namespace packageId moduleName <$!> getText <*!> getInt
  flags <- getWord
  pure $! setTyConDeclaredFacts (testBit flags 1) (testBit flags 2) (setTyConKeepsKindArguments (testBit flags 0) tyCon)

putTyCon :: PartIndex -> TyCon -> Builder.Builder
putTyCon index tyCon = putNumber "type constructor" (Map.lookup tyCon (partIndexTyCons index))

getTyCon :: PartTable -> Get.Get TyCon
getTyCon table = (tableTyCons table !) . fromIntegral <$!> getWord

putResolutionNamespace :: ResolutionNamespace -> Builder.Builder
putResolutionNamespace namespace =
  cborWord $
    case namespace of
      ResolutionNamespaceTerm -> 0
      ResolutionNamespaceType -> 1
      ResolutionNamespaceModule -> 2

getResolutionNamespace :: Get.Get ResolutionNamespace
getResolutionNamespace = do
  tag <- getWord
  case tag of
    0 -> pure ResolutionNamespaceTerm
    1 -> pure ResolutionNamespaceType
    2 -> pure ResolutionNamespaceModule
    _ -> fail "unsupported resolution namespace"

putPackageId :: PackageId -> Builder.Builder
putPackageId (PackageId identity) = cborText identity

getPackageId :: Get.Get PackageId
getPackageId = PackageId <$!> getText

putType :: PartIndex -> TcType -> Builder.Builder
putType index ty = putNumber "type" (Map.lookup (Exact ty) (partIndexTypes index))

getType :: PartTable -> Get.Get TcType
getType table = getWord >>= partType (tableParts table)

putPred :: PartIndex -> Pred -> Builder.Builder
putPred index predicate = putNumber "predicate" (Map.lookup (Exact predicate) (partIndexPreds index))

getPred :: PartTable -> Get.Get Pred
getPred table = getWord >>= partPred (tableParts table)

-- | The number of a part, as the encoder writes it in place of the part.
-- Every part an interface holds is numbered before the body is written,
-- so a missing number means the numbering pass in
-- "Aihc.Cli.InterfaceParts" no longer reaches a field that this module
-- writes.
putNumber :: String -> Maybe Word64 -> Builder.Builder
putNumber what = maybe (error ("missing interface " <> what <> " number")) cborWord

-- | The table of parts: each is built from the parts before it, so one
-- pass over the table is enough to read it.
putPart :: Int -> PartIndex -> InterfacePart -> Builder.Builder
putPart base index part = case part of
  -- The binder of a visible @forall@ has a form of its own.
  PartTyVar variable ->
    cborArray (if tvVisible variable then 5 else 4) <> cborWord 0 <> cborText (tvName variable) <> putUnique base (tvUnique variable) <> putType index (tvKind variable) <> (if tvVisible variable then cborWord 1 else mempty)
  PartType ty -> case ty of
    TcTyVar variable -> sum1 1 (putTyVar index variable)
    TcMetaTv unique -> sum1 2 (putUnique base unique)
    -- An application that keeps its kind arguments has a form of its own.
    TcTyConApp tyCon [] arguments -> sum2 3 (putTyCon index tyCon) (encodeList (putType index) arguments)
    TcTyConApp tyCon kindArguments arguments ->
      cborArray 4 <> cborWord 17 <> putTyCon index tyCon <> encodeList (putType index) kindArguments <> encodeList (putType index) arguments
    TcFunTy argument result -> sum2 4 (putType index argument) (putType index result)
    TcForAllTy variable body -> sum2 5 (putTyVar index variable) (putType index body)
    TcQualTy predicates body -> sum2 6 (encodeList (putPred index) predicates) (putType index body)
    TcAppTy function argument -> sum2 7 (putType index function) (putType index argument)
    TcArrowTy -> cborArray 1 <> cborWord 8
    -- A literal is written as its sort and its value in text. A natural
    -- has no bound, so decimal text carries it where a CBOR integer
    -- could not.
    TcTyLit literal -> sum2 15 (cborWord (tyLitSortTag literal)) (cborText (tyLitPayload literal))
  PartPred predicate -> case predicate of
    -- A class constraint without kind arguments keeps the form of earlier
    -- interfaces. One with kind arguments has a form of its own.
    ClassPredApp tyCon [] arguments -> sum2 9 (putTyCon index tyCon) (encodeList (putType index) arguments)
    ClassPredApp tyCon kindArguments arguments ->
      cborArray 4 <> cborWord 18 <> putTyCon index tyCon <> encodeList (putType index) kindArguments <> encodeList (putType index) arguments
    EqPred left right -> sum2 10 (putType index left) (putType index right)
    QuantifiedPred variables antecedents consequent ->
      cborArray 4 <> cborWord 11 <> encodeList (putTyVar index) variables <> encodeList (putPred index) antecedents <> putPred index consequent
    IParamPred name payload -> sum2 12 (cborText name) (putType index payload)
    IrredPred constraint -> sum1 14 (putType index constraint)
  -- A scheme where each predicate depth is zero keeps the form of earlier
  -- interfaces. One with a depth has a form of its own.
  PartScheme scheme@(Scheme inferred specified predicates body)
    | all (== 0) (schemePredDepths scheme) ->
        cborArray 5 <> cborWord 13 <> encodeList (putTyVar index) inferred <> encodeList (putTyVar index) specified <> encodeList (putPred index) predicates <> putType index body
    | otherwise ->
        cborArray 6 <> cborWord 19 <> encodeList cborInt (schemePredDepths scheme) <> encodeList (putTyVar index) inferred <> encodeList (putTyVar index) specified <> encodeList (putPred index) predicates <> putType index body

-- | Which sort of literal, and its value as text. A natural is decimal.
tyLitSortTag :: TyLit -> Word64
tyLitSortTag literal =
  case literal of
    TyLitNat {} -> 0
    TyLitSymbol {} -> 1
    TyLitChar {} -> 2

tyLitPayload :: TyLit -> Text
tyLitPayload literal =
  case literal of
    TyLitNat value -> T.pack (show value)
    TyLitSymbol value -> value
    TyLitChar value -> T.singleton value

getTyLit :: Word64 -> Get.Get TyLit
getTyLit sort = do
  payload <- getText
  case sort of
    0 -> case reads (T.unpack payload) of
      [(value, "")] -> pure $! TyLitNat value
      _ -> fail "malformed type-level natural literal"
    1 -> pure $! TyLitSymbol payload
    2 -> case T.unpack payload of
      [value] -> pure $! TyLitChar value
      _ -> fail "malformed type-level character literal"
    _ -> fail "unsupported type-level literal sort"

getPartTable :: Int -> Array Int TyCon -> Get.Get PartTable
getPartTable base tyCons = do
  count <- getArrayLength
  PartTable tyCons <$!> readParts 0 count IntMap.empty
  where
    readParts position count parts
      | position >= count = pure parts
      | otherwise = do
          part <- getPart base tyCons parts
          readParts (position + 1) count (IntMap.insert position part parts)

getPart :: Int -> Array Int TyCon -> IntMap InterfacePart -> Get.Get InterfacePart
getPart base tyCons parts = do
  length' <- getArrayLength
  tag <- getWord
  case (length', tag) of
    (4, 0) -> PartTyVar <$!> tyVarFields
    (5, 0) -> do
      variable <- tyVarFields
      visible <- getWord
      pure $! PartTyVar (setTyVarVisible (visible == 1) variable)
    (2, 1) -> typePart (TcTyVar <$!> refTyVar)
    (2, 2) -> typePart (TcMetaTv <$!> getUnique base)
    (3, 3) -> typePart (TcTyCon <$!> refTyCon <*!> getList refType)
    (3, 4) -> typePart (TcFunTy <$!> refType <*!> refType)
    (3, 5) -> typePart (TcForAllTy <$!> refTyVar <*!> refType)
    (3, 6) -> typePart (TcQualTy <$!> getList refPred <*!> refType)
    (3, 7) -> typePart (TcAppTy <$!> refType <*!> refType)
    (1, 8) -> pure (PartType TcArrowTy)
    (3, 9) -> predPart (ClassPred <$!> refTyCon <*!> getList refType)
    (4, 18) -> predPart (ClassPredApp <$!> refTyCon <*!> getList refType <*!> getList refType)
    (3, 10) -> predPart (EqPred <$!> refType <*!> refType)
    (4, 11) -> predPart (QuantifiedPred <$!> getList refTyVar <*!> getList refPred <*!> refPred)
    (3, 12) -> predPart (IParamPred <$!> getText <*!> refType)
    (2, 14) -> predPart (IrredPred <$!> refType)
    (3, 15) -> typePart (TcTyLit <$!> (getWord >>= getTyLit))
    (4, 17) -> typePart (TcTyConApp <$!> refTyCon <*!> getList refType <*!> getList refType)
    (5, 13) -> PartScheme <$!> (Scheme <$!> getList refTyVar <*!> getList refTyVar <*!> getList refPred <*!> refType)
    (6, 19) -> do
      depths <- getList getInt
      PartScheme . withPredDepths depths <$!> (Scheme <$!> getList refTyVar <*!> getList refTyVar <*!> getList refPred <*!> refType)
    _ -> fail "unsupported interface part"
  where
    typePart getValue = PartType <$!> getValue
    predPart getValue = PartPred <$!> getValue
    tyVarFields = mkTyVarId <$!> getText <*!> getUnique base <*!> refType
    refType = getWord >>= partType parts
    refTyVar = getWord >>= partTyVar parts
    refPred = getWord >>= partPred parts
    refTyCon = (tyCons !) . fromIntegral <$!> getWord

partType :: IntMap InterfacePart -> Word64 -> Get.Get TcType
partType parts number = case IntMap.lookup (fromIntegral number) parts of
  Just (PartType ty) -> pure ty
  _ -> fail "invalid interface type reference"

partTyVar :: IntMap InterfacePart -> Word64 -> Get.Get TyVarId
partTyVar parts number = case IntMap.lookup (fromIntegral number) parts of
  Just (PartTyVar variable) -> pure variable
  _ -> fail "invalid interface type variable reference"

partPred :: IntMap InterfacePart -> Word64 -> Get.Get Pred
partPred parts number = case IntMap.lookup (fromIntegral number) parts of
  Just (PartPred predicate) -> pure predicate
  _ -> fail "invalid interface predicate reference"

partScheme :: IntMap InterfacePart -> Word64 -> Get.Get TypeScheme
partScheme parts number = case IntMap.lookup (fromIntegral number) parts of
  Just (PartScheme scheme) -> pure scheme
  _ -> fail "invalid interface type scheme reference"

putTyConInfo :: PartIndex -> TyConInfo -> Builder.Builder
putTyConInfo table info = cborArray 7 <> cborText (tciName info) <> cborInt (tciArity info) <> putTyCon table (tciTyCon info) <> putTypeScheme table (tciKindScheme info) <> putTyConFlavor (tciFlavor info) <> putMaybe (putTypeSynonymInfo table) (tciTypeSynonym info) <> putMaybe (encodeList cborInt) (tciInjectivity info)

getTyConInfo :: PartTable -> Get.Get TyConInfo
getTyConInfo table = do
  expectArray 7
  tciName <- getText
  tciArity <- getInt
  tciTyCon <- getTyCon table
  tciKindScheme <- getTypeScheme table
  tciFlavor <- getTyConFlavor
  tciTypeSynonym <- getMaybe (getTypeSynonymInfo table)
  tciInjectivity <- getMaybe (getList getInt)
  pure TyConInfo {tciName, tciArity, tciTyCon, tciKindScheme, tciFlavor, tciTypeSynonym, tciInjectivity}

putTypeSynonymInfo :: PartIndex -> TypeSynonymInfo -> Builder.Builder
putTypeSynonymInfo table info = cborArray 2 <> encodeList (putTyVar table) (tsiParams info) <> putMaybe (putType table) (tsiBody info)

getTypeSynonymInfo :: PartTable -> Get.Get TypeSynonymInfo
getTypeSynonymInfo table = expectArray 2 >> (TypeSynonymInfo <$!> getList (getTyVar table) <*!> getMaybe (getType table))

putDataTypeInfo :: PartIndex -> DataTypeInfo -> Builder.Builder
putDataTypeInfo table info = cborArray 9 <> cborText (dtiName info) <> putTyCon table (dtiTyCon info) <> encodeList (putTyVar table) (dtiTyVars info) <> putType table (dtiResultKind info) <> putTyConFlavor (dtiFlavor info) <> encodeList (putDataConInfo table) (dtiConstructors info) <> encodeList (putMaybe putRole) (dtiAnnotatedRoles info) <> putMaybe putCType (dtiCType info) <> putBool (dtiTypeData info)

getDataTypeInfo :: PartTable -> Get.Get DataTypeInfo
getDataTypeInfo table = do
  expectArray 9
  dtiName <- getText
  dtiTyCon <- getTyCon table
  dtiTyVars <- getList (getTyVar table)
  dtiResultKind <- getType table
  dtiFlavor <- getTyConFlavor
  dtiConstructors <- getList (getDataConInfo table)
  dtiAnnotatedRoles <- getList (getMaybe getRole)
  dtiCType <- getMaybe getCType
  dtiTypeData <- getBool
  pure DataTypeInfo {dtiName, dtiTyCon, dtiTyVars, dtiResultKind, dtiFlavor, dtiConstructors, dtiAnnotatedRoles, dtiCType, dtiTypeData}

putDataConInfo :: PartIndex -> DataConInfo -> Builder.Builder
putDataConInfo table info =
  cborArray 10
    <> cborText (dciName info)
    <> putOrigin (dciOrigin info)
    <> encodeList (putTyVar table) (dciUnivTyVars info)
    <> encodeList (putTyVar table) (dciExTyVars info)
    <> putMaybe (encodeList (putTyVar table)) (dciVisibleTyVars info)
    <> encodeList (putPred table) (dciTheta info)
    <> encodeList (putDataConFieldInfo table) (dciFields info)
    <> putType table (dciResTy info)
    <> putDataConSourceForm (dciSourceForm info)
    <> putBool (dciGadtSyntax info)

getDataConInfo :: PartTable -> Get.Get DataConInfo
getDataConInfo table = do
  -- An artifact of an older compiler has 9 fields and no GADT syntax
  -- flag. The released aihc that builds the test suites writes them.
  length' <- getArrayLength
  unless (length' == 9 || length' == 10) (fail "unexpected CBOR array length")
  dciName <- getText
  dciOrigin <- getOrigin
  dciUnivTyVars <- getList (getTyVar table)
  dciExTyVars <- getList (getTyVar table)
  dciVisibleTyVars <- getMaybe (getList (getTyVar table))
  dciTheta <- getList (getPred table)
  dciFields <- getList (getDataConFieldInfo table)
  dciResTy <- getType table
  dciSourceForm <- getDataConSourceForm
  dciGadtSyntax <- if length' >= 10 then getBool else pure False
  pure DataConInfo {dciName, dciOrigin, dciUnivTyVars, dciExTyVars, dciVisibleTyVars, dciTheta, dciFields, dciResTy, dciSourceForm, dciGadtSyntax}

putDataConFieldInfo :: PartIndex -> DataConFieldInfo -> Builder.Builder
putDataConFieldInfo table info =
  cborArray 7
    <> putMaybe cborText (dcfiLabel info)
    <> putType table (dcfiType info)
    <> putBool (dcfiStrict info)
    <> putBool (dcfiLazy info)
    <> putDataConFieldUnpack (dcfiUnpack info)
    <> putFieldRep table (dcfiRep info)
    <> putBool (dcfiBang info)

getDataConFieldInfo :: PartTable -> Get.Get DataConFieldInfo
getDataConFieldInfo table = do
  length' <- getArrayLength
  unless (length' == 6 || length' == 7) (fail "unexpected CBOR array length")
  dcfiLabel <- getMaybe getText
  dcfiType <- getType table
  dcfiStrict <- getBool
  dcfiLazy <- getBool
  dcfiUnpack <- getDataConFieldUnpack
  dcfiRep <- getFieldRep table
  -- An artifact of an older compiler has 6 items and no bang flag. Then
  -- the strictness of the field is its bang.
  dcfiBang <- if length' >= 7 then getBool else pure dcfiStrict
  pure DataConFieldInfo {dcfiLabel, dcfiType, dcfiStrict, dcfiBang, dcfiLazy, dcfiUnpack, dcfiRep}

-- | One field layout. The tag selects the node.
-- A stored field is tag 0. An unpacked product is tag 1. A newtype cast is tag 2.
putFieldRep :: PartIndex -> FieldRep -> Builder.Builder
putFieldRep table rep =
  case rep of
    RepStored ty strict ->
      cborArray 3 <> cborWord 0 <> putType table ty <> putBool strict
    RepUnpack (packageId, moduleName, name) leaves ->
      cborArray 5 <> cborWord 1 <> putPackageId packageId <> cborText moduleName <> cborText name <> encodeList (putFieldRep table) leaves
    RepCast tyCon arguments inner ->
      cborArray 4 <> cborWord 2 <> putTyCon table tyCon <> encodeList (putType table) arguments <> putFieldRep table inner

getFieldRep :: PartTable -> Get.Get FieldRep
getFieldRep table = do
  length' <- getArrayLength
  tag <- getWord
  case (length', tag) of
    (3, 0) -> RepStored <$!> getType table <*!> getBool
    (5, 1) -> RepUnpack <$!> ((,,) <$!> getPackageId <*!> getText <*!> getText) <*!> getList (getFieldRep table)
    (4, 2) -> RepCast <$!> getTyCon table <*!> getList (getType table) <*!> getFieldRep table
    _ -> fail "unsupported field representation"

putClassInfo :: PartIndex -> ClassInfo -> Builder.Builder
putClassInfo table info =
  cborArray 12
    <> cborText (ciName info)
    <> putTyCon table (ciTyCon info)
    <> putMaybe putTextOrigin (ciOrigin info)
    <> encodeList (putTyVar table) (ciKindTyVars info)
    <> encodeList (putTyVar table) (ciTyVars info)
    <> encodeList (putType table) (ciSuperClassTypes info)
    <> encodeList (putNamedScheme table) (ciMethods info)
    <> encodeList cborText (ciDefaultMethods info)
    <> encodeList (putNamedScheme table) (ciDefaultSignatures info)
    <> encodeList (putAssociatedTypeInfo table) (ciAssociatedTypes info)
    <> encodeList putFunDep (ciFunDeps info)
    <> encodeList putBool (ciRepresentationalRoles info)

putFunDep :: FunDep -> Builder.Builder
putFunDep dependency =
  cborArray 2
    <> encodeList cborInt (fdDeterminers dependency)
    <> encodeList cborInt (fdDetermined dependency)

getFunDep :: Get.Get FunDep
getFunDep = do
  expectArray 2
  fdDeterminers <- getList getInt
  fdDetermined <- getList getInt
  pure FunDep {fdDeterminers, fdDetermined}

putAssociatedTypeInfo :: PartIndex -> AssociatedTypeInfo -> Builder.Builder
putAssociatedTypeInfo table info =
  cborArray 3
    <> putTyCon table (atiTyCon info)
    <> encodeList (putMaybe cborInt) (atiClassParams info)
    <> putMaybe (putTypeFamilyInstanceInfo table) (atiDefault info)

getAssociatedTypeInfo :: PartTable -> Get.Get AssociatedTypeInfo
getAssociatedTypeInfo table = do
  expectArray 3
  atiTyCon <- getTyCon table
  atiClassParams <- getList (getMaybe getInt)
  atiDefault <- getMaybe (getTypeFamilyInstanceInfo table)
  pure AssociatedTypeInfo {atiTyCon, atiClassParams, atiDefault}

getClassInfo :: PartTable -> Get.Get ClassInfo
getClassInfo table = do
  expectArray 12
  ciName <- getText
  ciTyCon <- getTyCon table
  ciOrigin <- getMaybe getTextOrigin
  ciKindTyVars <- getList (getTyVar table)
  ciTyVars <- getList (getTyVar table)
  ciSuperClassTypes <- getList (getType table)
  ciMethods <- getList (getNamedScheme table)
  ciDefaultMethods <- getList getText
  ciDefaultSignatures <- getList (getNamedScheme table)
  ciAssociatedTypes <- getList (getAssociatedTypeInfo table)
  ciFunDeps <- getList getFunDep
  ciRepresentationalRoles <- getList getBool
  pure ClassInfo {ciName, ciTyCon, ciOrigin, ciKindTyVars, ciTyVars, ciSuperClassTypes, ciMethods, ciDefaultMethods, ciDefaultSignatures, ciAssociatedTypes, ciFunDeps, ciRepresentationalRoles}

putInstanceInfo :: PartIndex -> InstanceInfo -> Builder.Builder
putInstanceInfo table info =
  cborArray 9
    <> putTyCon table (iiClass info)
    <> cborText (iiDictName info)
    <> putTextOrigin (iiDictOrigin info)
    <> putType table (iiDictType info)
    <> encodeList (putTyVar table) (iiTyVars info)
    <> encodeList (putPred table) (iiContext info)
    <> encodeList (putType table) (iiHead info)
    <> encodeList (putMaybe (putTyCon table)) (iiHeadSynonyms info)
    <> putBool (iiIncoherent info)

getInstanceInfo :: PartTable -> Get.Get InstanceInfo
getInstanceInfo table = do
  expectArray 9
  iiClass <- getTyCon table
  iiDictName <- getText
  iiDictOrigin <- getTextOrigin
  iiDictType <- getType table
  iiTyVars <- getList (getTyVar table)
  iiContext <- getList (getPred table)
  iiHead <- getList (getType table)
  iiHeadSynonyms <- getList (getMaybe (getTyCon table))
  iiIncoherent <- getBool
  pure InstanceInfo {iiClass, iiDictName, iiDictOrigin, iiDictType, iiTyVars, iiContext, iiHead, iiHeadSynonyms, iiIncoherent}

putDataFamilyInstanceInfo :: PartIndex -> DataFamilyInstanceInfo -> Builder.Builder
putDataFamilyInstanceInfo table info =
  cborArray 8
    <> cborText (dfiiFamilyName info)
    <> putType table (dfiiFamilyType info)
    <> encodeList (putTyVar table) (dfiiTyVars info)
    <> putTyCon table (dfiiRepresentationTyCon info)
    <> cborText (dfiiAxiomName info)
    <> encodeList cborText (dfiiConstructorNames info)
    <> encodeList (putDataConInfo table) (dfiiConstructors info)
    <> putBool (dfiiIsNewtype info)

getDataFamilyInstanceInfo :: PartTable -> Get.Get DataFamilyInstanceInfo
getDataFamilyInstanceInfo table = do
  expectArray 8
  dfiiFamilyName <- getText
  dfiiFamilyType <- getType table
  dfiiTyVars <- getList (getTyVar table)
  dfiiRepresentationTyCon <- getTyCon table
  dfiiAxiomName <- getText
  dfiiConstructorNames <- getList getText
  dfiiConstructors <- getList (getDataConInfo table)
  dfiiIsNewtype <- getBool
  pure DataFamilyInstanceInfo {dfiiFamilyName, dfiiFamilyType, dfiiTyVars, dfiiRepresentationTyCon, dfiiAxiomName, dfiiConstructorNames, dfiiConstructors, dfiiIsNewtype}

putTypeFamilyInstanceInfo :: PartIndex -> TypeFamilyInstanceInfo -> Builder.Builder
putTypeFamilyInstanceInfo table info =
  cborArray 7
    <> cborText (tfiiFamilyName info)
    <> cborText (tfiiAxiomName info)
    <> putOrigin (tfiiOrigin info)
    <> encodeList (putTyVar table) (tfiiTyVars info)
    <> putType table (tfiiLeft info)
    <> putType table (tfiiRight info)
    <> putBool (tfiiClosed info)

getTypeFamilyInstanceInfo :: PartTable -> Get.Get TypeFamilyInstanceInfo
getTypeFamilyInstanceInfo table = do
  expectArray 7
  tfiiFamilyName <- getText
  tfiiAxiomName <- getText
  tfiiOrigin <- getOrigin
  tfiiTyVars <- getList (getTyVar table)
  tfiiLeft <- getType table
  tfiiRight <- getType table
  tfiiClosed <- getBool
  pure TypeFamilyInstanceInfo {tfiiFamilyName, tfiiAxiomName, tfiiOrigin, tfiiTyVars, tfiiLeft, tfiiRight, tfiiClosed}

putOrigin :: (PackageId, Text) -> Builder.Builder
putOrigin (packageId, moduleName) = cborArray 2 <> putPackageId packageId <> cborText moduleName

getOrigin :: Get.Get (PackageId, Text)
getOrigin = expectArray 2 >> ((,) <$!> getPackageId <*!> getText)

putTextOrigin :: (Text, Text) -> Builder.Builder
putTextOrigin (packageId, moduleName) = cborArray 2 <> cborText packageId <> cborText moduleName

getTextOrigin :: Get.Get (Text, Text)
getTextOrigin = expectArray 2 >> ((,) <$!> getText <*!> getText)

putNamedScheme :: PartIndex -> (Text, TypeScheme) -> Builder.Builder
putNamedScheme table (name, scheme) = cborArray 2 <> cborText name <> putTypeScheme table scheme

getNamedScheme :: PartTable -> Get.Get (Text, TypeScheme)
getNamedScheme table = expectArray 2 >> ((,) <$!> getText <*!> getTypeScheme table)

encodeList :: (value -> Builder.Builder) -> [value] -> Builder.Builder
encodeList encode values = cborArray (length values) <> foldMap encode values

getList :: Get.Get value -> Get.Get [value]
getList getValue = getArrayLength >>= (`replicateM` getValue)

putMaybe :: (value -> Builder.Builder) -> Maybe value -> Builder.Builder
putMaybe encode value = case value of
  Nothing -> cborArray 1 <> cborWord 0
  Just item -> cborArray 2 <> cborWord 1 <> encode item

getMaybe :: Get.Get value -> Get.Get (Maybe value)
getMaybe getValue = do
  length' <- getArrayLength
  tag <- getWord
  case (length', tag) of
    (1, 0) -> pure Nothing
    (2, 1) -> Just <$!> getValue
    _ -> fail "unsupported optional value"

putBool :: Bool -> Builder.Builder
putBool value = cborWord (if value then 1 else 0)

getBool :: Get.Get Bool
getBool = do
  value <- getWord
  case value of
    0 -> pure False
    1 -> pure True
    _ -> fail "unsupported Boolean value"

putTyConFlavor :: TyConFlavor -> Builder.Builder
putTyConFlavor flavor = cborWord $ case flavor of
  ClassTyCon -> 0
  DataTyCon -> 1
  DataFamilyTyCon -> 2
  NewtypeTyCon -> 3
  SynonymTyCon -> 4
  TypeFamilyTyCon -> 5

putRole :: Role -> Builder.Builder
putRole role = cborWord $ case role of
  NominalRole -> 0
  RepresentationalRole -> 1
  PhantomRole -> 2

getRole :: Get.Get Role
getRole = getTagged "role" [(0, NominalRole), (1, RepresentationalRole), (2, PhantomRole)]

getTyConFlavor :: Get.Get TyConFlavor
getTyConFlavor = getTagged "type constructor flavor" [(0, ClassTyCon), (1, DataTyCon), (2, DataFamilyTyCon), (3, NewtypeTyCon), (4, SynonymTyCon), (5, TypeFamilyTyCon)]

putDataConSourceForm :: DataConSourceForm -> Builder.Builder
putDataConSourceForm sourceForm = case sourceForm of
  PrefixDataCon -> cborArray 1 <> cborWord 0
  InfixDataCon -> cborArray 1 <> cborWord 1
  RecordDataCon -> cborArray 1 <> cborWord 2
  SyntaxDataCon -> cborArray 1 <> cborWord 3
  UnboxedTupleDataCon -> cborArray 1 <> cborWord 4
  UnboxedSumDataCon alternative arity -> cborArray 3 <> cborWord 5 <> cborInt alternative <> cborInt arity

getDataConSourceForm :: Get.Get DataConSourceForm
getDataConSourceForm = do
  size <- getArrayLength
  tag <- getWord
  case (size, tag) of
    (1, 0) -> pure PrefixDataCon
    (1, 1) -> pure InfixDataCon
    (1, 2) -> pure RecordDataCon
    (1, 3) -> pure SyntaxDataCon
    (1, 4) -> pure UnboxedTupleDataCon
    (3, 5) -> UnboxedSumDataCon <$> getInt <*> getInt
    _ -> fail "unsupported constructor source form"

putDataConFieldUnpack :: DataConFieldUnpack -> Builder.Builder
putDataConFieldUnpack unpack = cborWord $ case unpack of
  NoFieldUnpack -> 0
  UnpackField -> 1
  NoUnpackField -> 2

getDataConFieldUnpack :: Get.Get DataConFieldUnpack
getDataConFieldUnpack = getTagged "field unpack mode" [(0, NoFieldUnpack), (1, UnpackField), (2, NoUnpackField)]

getTagged :: String -> [(Word64, value)] -> Get.Get value
getTagged label values = do
  tag <- getWord
  case lookup tag values of
    Just value -> pure value
    Nothing -> fail ("unsupported " <> label)

sum1 :: Word64 -> Builder.Builder -> Builder.Builder
sum1 tag first = cborArray 2 <> cborWord tag <> first

sum2 :: Word64 -> Builder.Builder -> Builder.Builder -> Builder.Builder
sum2 tag first second = cborArray 3 <> cborWord tag <> first <> second

expectArray :: Int -> Get.Get ()
expectArray expected = do
  actual <- getArrayLength
  unless (actual == expected) (fail "unexpected CBOR array length")

expectText :: Text -> Get.Get ()
expectText expected = do
  actual <- getText
  unless (actual == expected) (fail "unexpected artifact kind")
