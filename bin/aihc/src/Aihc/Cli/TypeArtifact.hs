{-# LANGUAGE OverloadedStrings #-}

-- | The type artifact of a module: the facts of the module that the type
-- check of a consumer needs, and the modules that the facts refer to.
--
-- A consumer can see hundreds of modules, and it uses a few facts of each.
-- Thus the decoder makes a fact when the consumer looks it up. The maps of
-- a decoded interface have the keys of the facts, and each value is a
-- thunk. The decoder makes the keys of one map when the consumer first
-- reads that map.
--
-- The artifact has a header section and a section with the facts. See
-- "Aihc.Cli.InterfaceBytes" for the layout of a section.
module Aihc.Cli.TypeArtifact
  ( TypeArtifact (..),
    decodeTypeArtifact,
    encodeTypeArtifactParts,
    encodeTypeInterface,
    decodeTypeInterface,

    -- * Parts of other files
    putOrigin,
    getOrigin,
    sectionAt,
  )
where

import Aihc.Cli.InterfaceBytes
import Aihc.Parser.Syntax (FixityAssoc (..))
import Aihc.Resolve (GlobalName (..), LocalId (..), OperatorFixity (..), PackageId (..), ResolutionNamespace (..))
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
    InstanceInfo (..),
    Pred (..),
    TcInterface (..),
    TcModuleIdentity (..),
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
    tcInterfaceInstances,
    tcInterfacePatSyns,
    tcInterfaceTerms,
    tcInterfaceTyCons,
    tcInterfaceTypeFamilyInstances,
    dataFamilyAxiomKey,
    patSynKey,
    typeFamilyAxiomKey,
    tvKind,
    tyConArity,
    tyConName,
  )
import Aihc.Tc.Annotations (TcForeignAbiType (..), TcForeignCApi (..), TcForeignCApiKind (..), TcForeignEffect (..), TcForeignImportAnnotation (..), TcForeignImportInfo (..), TcForeignMarshal (..), TcForeignSafety (..), TcForeignTarget (..))
import Aihc.Tc.Env (CType (..), PatSynDirection (..), PatSynInfo (..), Role (..), TypeSynonymInfo (..))
import Aihc.Tc.Types (Exact (..), TcAxiomKey (..), TyLit (..), schemePredDepths, withPredDepths, tyConKey, mkTyConWithNamespace, mkTyVarId, setTyConDeclaredFacts, setTyVarRequiredSlot, tvRequiredSlot, setTyConKeepsKindArguments, tyConIsGenerative, tyConIsMonokinded, tyConKeepsKindArguments, tyConModuleName, tyConNamespace, tyConPackageId)
import Control.Monad.ST (ST)
import Data.Array.Byte (ByteArray)
import Data.Bits (shiftL, shiftR, testBit)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, maybeToList)
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)

data TypeArtifact = TypeArtifact
  { typeArtifactModuleName :: !Text,
    -- | The modules of other module groups that the module group of this
    -- module imports, each with its package. The facts of this module can
    -- refer to the facts of these modules and of the modules below them.
    --
    -- This field and the next fields are lazy. Most consumers of a file use
    -- only the facts.
    typeArtifactImports :: [TcModuleIdentity],
    -- | The modules that only the result of a splice of the module group
    -- names. The facts of this module can also refer to their facts, but the
    -- module group does not see their instances.
    typeArtifactNamed :: [TcModuleIdentity],
    -- | The modules of this package that the module group imports only with
    -- a SOURCE pragma, also through a boot file. The facts of this module
    -- can refer to their types, but they are not below this module.
    typeArtifactBoots :: [Text],
    -- | The other modules of the module group of this module.
    typeArtifactSiblings :: [Text],
    -- | The modules of the module group that declare an instance. The
    -- instances that a module sees are those of its module group and of each
    -- module group below it, thus no artifact has the full list.
    typeArtifactProviders :: [TcModuleIdentity],
    -- | The first unique of the facts. Each module group has its own
    -- range of uniques, see 'Aihc.Tc.Share.publishTcInterface'. The bytes
    -- of the facts have the difference from this number.
    typeArtifactUniqueBase :: !Int,
    -- | The facts that the module declares. Each fact is in the artifact
    -- of one module only.
    typeArtifactInterface :: TcInterface
  }
  deriving (Show)

-- | One entry of the table of parts. A fact refers to a type variable, a
-- type, a predicate or a type scheme by its number in this table.
data InterfacePart
  = PartTyVar !TyVarId
  | PartType !TcType
  | PartPred !Pred
  | PartScheme !TypeScheme

-- | What a decoder resolves a reference against: the type constructors and
-- the parts of the artifact. The decoder makes an entry of these tables when
-- a fact first refers to it, and all facts share the entry.
data PartTable = PartTable
  { tableTyCons :: EntryArray TyCon,
    tableParts :: EntryArray InterfacePart
  }

-- | The first bytes of each file. The last character is the version of the
-- format. Change it when the layout changes.
artifactMagic :: BS.ByteString
artifactMagic = "aihctyp4"

-- | The bytes of an artifact, and the bytes of its facts for a digest.
--
-- After the magic bytes, the file has the size of the header section and
-- the size of the section with the facts, and then the two sections.
encodeTypeArtifactParts :: TypeArtifact -> (BL.ByteString, BL.ByteString)
encodeTypeArtifactParts artifact =
  ( BL.fromChunks [artifactMagic, sizeBytes (BS.length header), sizeBytes (BS.length interfaceBytes), header, interfaceBytes],
    BL.fromStrict interfaceBytes
  )
  where
    interfaceBytes = encodeTypeInterface (typeArtifactUniqueBase artifact) (typeArtifactInterface artifact)
    header =
      encodeSection
        [ [ putText (typeArtifactModuleName artifact)
              <> putInt (typeArtifactUniqueBase artifact)
              <> putOriginGroups (typeArtifactImports artifact)
              <> putOriginGroups (typeArtifactNamed artifact)
              <> putList putText (typeArtifactBoots artifact)
              <> putList putText (typeArtifactSiblings artifact)
              <> putOriginGroups (typeArtifactProviders artifact)
          ]
        ]

-- | A size in the start of a file: 32 bits, the least significant byte
-- first.
sizeBytes :: Int -> BS.ByteString
sizeBytes size = BS.pack [fromIntegral (size `shiftR` (8 * byte)) | byte <- [0 .. 3]]

-- | The size at a position. The bytes after the end count as zero.
sizeAt :: BS.ByteString -> Int -> Int
sizeAt bytes position = sum [maybe 0 fromIntegral (BS.indexMaybe bytes (position + byte)) `shiftL` (8 * byte) | byte <- [0 .. 3]]

-- | Decode an artifact. The function finds an incomplete file and a file
-- of a different format. It does not read the facts.
--
-- The result has the tables of each section, but not their entries. Thus
-- the reader of the file makes the tables, and not the first threads that
-- need a fact.
decodeTypeArtifact :: BS.ByteString -> Either String TypeArtifact
decodeTypeArtifact bytes
  | BS.take magicSize bytes /= artifactMagic = Left "the file does not have the format of this compiler"
  | BS.length bytes < sectionsStart || BS.length bytes /= sectionsStart + headerSize + interfaceSize = Left "the file is not complete"
  | otherwise = do
      let array = sectionBytes bytes
          interfaceStart = sectionsStart + headerSize
      header <- sectionAt 1 array sectionsStart interfaceStart
      facts <- sectionAt 13 array interfaceStart (interfaceStart + interfaceSize)
      let !artifact = readEntry header 0 getMain 0
          getMain = do
            name <- getText
            uniqueBase <- getInt
            Later group <- later ((,,,,) <$> getOriginGroups <*> getOriginGroups <*> getList getText <*> getList getText <*> getOriginGroups)
            let (imports, named, boots, siblings, providers) = group
            let !interface = readInterface uniqueBase facts
            pure
              TypeArtifact
                { typeArtifactModuleName = name,
                  typeArtifactImports = imports,
                  typeArtifactNamed = named,
                  typeArtifactBoots = boots,
                  typeArtifactSiblings = siblings,
                  typeArtifactProviders = providers,
                  typeArtifactUniqueBase = uniqueBase,
                  typeArtifactInterface = interface
                }
      Right artifact
  where
    magicSize = BS.length artifactMagic
    sectionsStart = magicSize + 8
    headerSize = sizeAt bytes magicSize
    interfaceSize = sizeAt bytes (magicSize + 4)

-- | The section with the facts of an interface. The bytes have each unique
-- as its difference from the given number.
encodeTypeInterface :: Int -> TcInterface -> BS.ByteString
encodeTypeInterface base interface =
  encodeSectionWith $ \entries -> do
    writer <- newPartWriter base entries
    pure
      [ TableOf [putInt (tcInterfaceUniqueBound interface - base)],
        TableAfter (map putTyConDefinition <$> writtenTyCons writer),
        TableAppended,
        TableOf (map (putTerm writer) (tcInterfaceTerms interface)),
        TableOf (map (putTyConInfo writer) (tcInterfaceTyCons interface)),
        TableOf (map (putDataTypeInfo writer) (tcInterfaceDataTypes interface)),
        TableOf (map (putClassInfo writer) (tcInterfaceClasses interface)),
        TableOf (map (putInstanceInfo writer) (tcInterfaceInstances interface)),
        TableOf (map (putDataFamilyInstanceInfo writer) (tcInterfaceDataFamilyInstances interface)),
        TableOf (map (\info -> putAxiomKey (typeFamilyAxiomKey info) <> putTypeFamilyInstanceInfo writer info) (tcInterfaceTypeFamilyInstances interface)),
        TableOf (map (\info -> putTermKey (patSynKey info) <> putPatSynInfo writer info) (tcInterfacePatSyns interface)),
        TableOf (map (putForeignImport writer) (tcInterfaceForeignImports interface)),
        TableOf (map putCompleteSet (Set.toList (tcInterfaceCompleteSets interface)))
      ]

-- | The inverse of 'encodeTypeInterface'. The function finds bytes that are
-- not complete. It does not read the facts.
decodeTypeInterface :: Int -> BS.ByteString -> Either String TcInterface
decodeTypeInterface base bytes = readInterface base <$> sectionAt 13 (sectionBytes bytes) 0 (BS.length bytes)

-- | The section with the given number of tables between two positions.
sectionAt :: Int -> ByteArray -> Int -> Int -> Either String Section
sectionAt tables array start end = do
  section <- openSection tables array start
  if sectionEnd section == end then Right section else Left "a section has the wrong size"

-- | The interface of a section.
readInterface :: Int -> Section -> TcInterface
readInterface base section =
  tableTyCons table `seq` tableParts table `seq` TcInterface
    { tcInterfaceTermMap = tableMap section 3 (keyedEntry getTermKey (\_ -> getTypeScheme table)),
      tcInterfaceTyConMap = tableMap section 4 (byTyCon (getTyConInfo table)),
      tcInterfaceDataTypeMap = tableMap section 5 (byTyCon (getDataTypeInfo table)),
      tcInterfaceClassMap = tableMap section 6 (byTyCon (getClassInfo table)),
      tcInterfaceInstanceMap = tableMap section 7 (keyedEntry ((,) <$> getOrigin <*> getText) (getInstanceInfo table)),
      tcInterfaceDataFamilyInstanceMap = tableMap section 8 (keyedEntry getAxiomKey (\_ -> getDataFamilyInstanceInfo table)),
      tcInterfaceTypeFamilyInstanceMap = tableMap section 9 (keyedEntry getAxiomKey (\_ -> getTypeFamilyInstanceInfo later table)),
      tcInterfacePatSynMap = tableMap section 10 (keyedEntry getTermKey (\_ -> getPatSynInfo table)),
      tcInterfaceForeignImportMap = tableMap section 11 (keyedEntry getTermKey (\_ -> getForeignImportInfo table)),
      tcInterfaceCompleteSets = Set.fromDistinctAscList (tableList section 12 getCompleteSet),
      tcInterfaceUniqueBound = base + readEntry section 0 getInt 0
    }
  where
    table = PartTable {tableTyCons = tableArray section 1 getTyConDefinition, tableParts = tableArray section 2 (getPart base table)}
    -- The key of the fact is the global name of its type constructor.
    byTyCon getInfo = keyedEntry (getTyCon table) getInfo >>= \(tyCon, info) -> pure (tyConKey tyCon, info)

putCompleteSet :: CompleteSet -> Put s
putCompleteSet set =
  putOrigin (completeSetOrigin set)
    <> putList putTermKey (completeSetMembers set)
    <> putMaybe (putTermKey . EntityGlobal) (completeSetType set)

getCompleteSet :: Reader CompleteSet
getCompleteSet = CompleteSet <$> getOrigin <*> getList getTermKey <*> getMaybe getGlobalKey
  where
    getGlobalKey = do
      key <- getTermKey
      case key of
        EntityGlobal global -> pure global
        _ -> corrupt "the type of a COMPLETE pragma is not global"

putForeignImport :: PartWriter s -> (Entity, TcForeignImportInfo) -> Put s
putForeignImport table (key, info) = putTermKey key <> putForeignImportInfo table info

putForeignImportInfo :: PartWriter s -> TcForeignImportInfo -> Put s
putForeignImportInfo table info =
  case info of
    TcForeignPrimImport Nothing -> putWord 0
    TcForeignPrimImport (Just entity) -> putWord 1 <> putText entity
    TcForeignCCallImport safety plan -> putWord 2 <> putForeignSafety safety <> putForeignPlan table plan

getForeignImportInfo :: PartTable -> Reader TcForeignImportInfo
getForeignImportInfo table = do
  tag <- getWord
  case tag of
    0 -> pure (TcForeignPrimImport Nothing)
    1 -> TcForeignPrimImport . Just <$> getText
    2 -> TcForeignCCallImport <$> getForeignSafety <*> getForeignPlan table
    _ -> corrupt "unsupported foreign import info"

putForeignSafety :: TcForeignSafety -> Put s
putForeignSafety safety =
  putWord $
    case safety of
      TcForeignSafe -> 0
      TcForeignUnsafe -> 1
      TcForeignInterruptible -> 2

getForeignSafety :: Reader TcForeignSafety
getForeignSafety = getTagged "foreign safety" [(0, TcForeignSafe), (1, TcForeignUnsafe), (2, TcForeignInterruptible)]

putForeignPlan :: PartWriter s -> TcForeignImportAnnotation -> Put s
putForeignPlan table plan =
  putList (putForeignMarshal table) (tcForeignArguments plan)
    <> putForeignMarshal table (tcForeignResult plan)
    <> putForeignEffect (tcForeignEffect plan)
    <> putText (tcForeignSymbol plan)
    <> putForeignTarget table (tcForeignTarget plan)
    <> putList putForeignCApi (maybeToList (tcForeignCApi plan))

getForeignPlan :: PartTable -> Reader TcForeignImportAnnotation
getForeignPlan table = do
  tcForeignArguments <- getList (getForeignMarshal table)
  tcForeignResult <- getForeignMarshal table
  tcForeignEffect <- getForeignEffect
  tcForeignSymbol <- getText
  tcForeignTarget <- getForeignTarget table
  tcForeignCApi <- listToMaybe <$> getList getForeignCApi
  pure TcForeignImportAnnotation {tcForeignArguments, tcForeignResult, tcForeignEffect, tcForeignSymbol, tcForeignTarget, tcForeignCApi}

-- | How a @capi@ import reaches its entity.  The header is encoded as a list
-- so that an absent header needs no separate tag.
putForeignCApi :: TcForeignCApi -> Put s
putForeignCApi capi =
  putList putText (maybeToList (tcForeignCApiHeader capi))
    <> putWord (case tcForeignCApiKind capi of TcForeignCApiFunction -> 0; TcForeignCApiValue -> 1)

getForeignCApi :: Reader TcForeignCApi
getForeignCApi = do
  tcForeignCApiHeader <- listToMaybe <$> getList getText
  tcForeignCApiKind <- getTagged "capi foreign import kind" [(0, TcForeignCApiFunction), (1, TcForeignCApiValue)]
  pure TcForeignCApi {tcForeignCApiHeader, tcForeignCApiKind}

putForeignMarshal :: PartWriter s -> TcForeignMarshal -> Put s
putForeignMarshal table marshal =
  putType table (tcForeignSourceType marshal)
    <> putType table (tcForeignPrimitiveType marshal)
    <> putList putText (tcForeignConstructors marshal)
    <> putForeignAbiType (tcForeignAbiType marshal)
    <> putMaybe putCType (tcForeignCType marshal)

getForeignMarshal :: PartTable -> Reader TcForeignMarshal
getForeignMarshal table = do
  tcForeignSourceType <- getType table
  tcForeignPrimitiveType <- getType table
  tcForeignConstructors <- getList getText
  tcForeignAbiType <- getForeignAbiType
  tcForeignCType <- getMaybe getCType
  pure TcForeignMarshal {tcForeignSourceType, tcForeignPrimitiveType, tcForeignConstructors, tcForeignAbiType, tcForeignCType}

putCType :: CType -> Put s
putCType cType = putMaybe putText (cTypeHeader cType) <> putText (cTypeName cType)

getCType :: Reader CType
getCType = CType <$> getMaybe getText <*> getText

putForeignEffect :: TcForeignEffect -> Put s
putForeignEffect effect =
  putWord $
    case effect of
      TcForeignPure -> 0
      TcForeignRealWorld -> 1

getForeignEffect :: Reader TcForeignEffect
getForeignEffect = getTagged "foreign effect" [(0, TcForeignPure), (1, TcForeignRealWorld)]

putForeignTarget :: PartWriter s -> TcForeignTarget -> Put s
putForeignTarget table target = case target of
  TcForeignCall -> putWord 0
  TcForeignAddress -> putWord 1
  TcForeignDynamic -> putWord 2
  TcForeignWrapper pointer -> putWord 3 <> putForeignMarshal table pointer
  TcForeignFunctionAddress pointer -> putWord 4 <> putForeignMarshal table pointer

getForeignTarget :: PartTable -> Reader TcForeignTarget
getForeignTarget table = do
  tag <- getWord
  case tag of
    0 -> pure TcForeignCall
    1 -> pure TcForeignAddress
    2 -> pure TcForeignDynamic
    3 -> TcForeignWrapper <$> getForeignMarshal table
    4 -> TcForeignFunctionAddress <$> getForeignMarshal table
    _ -> corrupt "unsupported foreign target"

putForeignAbiType :: TcForeignAbiType -> Put s
putForeignAbiType abiType =
  putWord $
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

getForeignAbiType :: Reader TcForeignAbiType
getForeignAbiType =
  getTagged
    "foreign ABI type"
    [ (0, TcForeignInt),
      (1, TcForeignInt8),
      (2, TcForeignInt16),
      (3, TcForeignInt32),
      (4, TcForeignInt64),
      (5, TcForeignWord),
      (6, TcForeignWord8),
      (7, TcForeignWord16),
      (8, TcForeignWord32),
      (9, TcForeignWord64),
      (10, TcForeignAddr),
      (11, TcForeignVoid),
      (12, TcForeignFloat),
      (13, TcForeignDouble),
      (14, TcForeignHeapObject)
    ]

putPatSynInfo :: PartWriter s -> PatSynInfo -> Put s
putPatSynInfo table info =
  putText (psiName info)
    <> putOrigin (psiOrigin info)
    <> putWord (fromIntegral (psiArity info))
    <> putList putText (psiFields info)
    <> putPatSynDirection (psiDirection info)
    <> putTypeScheme table (psiScheme info)
    <> putList (putPred table) (psiReqTheta info)
    <> putList (putPred table) (psiProvTheta info)
    <> putList (putMaybe putTermKey) (psiCompleteAt info)

getPatSynInfo :: PartTable -> Reader PatSynInfo
getPatSynInfo table = do
  psiName <- getText
  psiOrigin <- getOrigin
  psiArity <- fromIntegral <$> getWord
  psiFields <- getList getText
  psiDirection <- getPatSynDirection
  psiScheme <- getTypeScheme table
  psiReqTheta <- getList (getPred table)
  psiProvTheta <- getList (getPred table)
  psiCompleteAt <- getList (getMaybe getTermKey)
  pure PatSynInfo {psiName, psiOrigin, psiArity, psiFields, psiDirection, psiScheme, psiReqTheta, psiProvTheta, psiCompleteAt}

putPatSynDirection :: PatSynDirection -> Put s
putPatSynDirection direction =
  putWord $
    case direction of
      PatSynUnidirectionalInfo -> 0
      PatSynImplicitBidirectionalInfo -> 1
      PatSynExplicitBidirectionalInfo -> 2

getPatSynDirection :: Reader PatSynDirection
getPatSynDirection =
  getTagged
    "pattern synonym direction"
    [ (0, PatSynUnidirectionalInfo),
      (1, PatSynImplicitBidirectionalInfo),
      (2, PatSynExplicitBidirectionalInfo)
    ]

putTerm :: PartWriter s -> (Entity, TypeScheme) -> Put s
putTerm table (key, scheme) = putTermKey key <> putTypeScheme table scheme

putTermKey :: Entity -> Put s
putTermKey key = case key of
  EntityLocal (LocalId unique) -> putWord 0 <> putInt unique
  EntityGlobal (GlobalName identifier (PackageId packageId) moduleName namespace) ->
    putWord 1 <> putText packageId <> putText moduleName <> putText identifier <> putResolutionNamespace namespace
  EntitySyntax -> putWord 2

getTermKey :: Reader Entity
getTermKey = do
  tag <- getWord
  case tag of
    0 -> EntityLocal . LocalId <$> getInt
    1 -> do
      packageId <- PackageId <$> getText
      moduleName <- getText
      identifier <- getText
      EntityGlobal . GlobalName identifier packageId moduleName <$> getResolutionNamespace
    2 -> pure EntitySyntax
    _ -> corrupt "unsupported term key"

putTypeScheme :: PartWriter s -> TypeScheme -> Put s
putTypeScheme writer = putNumberOf . schemeNumber writer

getTypeScheme :: PartTable -> Reader TypeScheme
getTypeScheme table = do
  part <- getPartReference table
  case part of
    PartScheme scheme -> pure scheme
    _ -> corrupt "invalid interface type scheme reference"

putTyVar :: PartWriter s -> TyVarId -> Put s
putTyVar writer = putNumberOf . tyVarNumber writer

getTyVar :: PartTable -> Reader TyVarId
getTyVar table = do
  part <- getPartReference table
  case part of
    PartTyVar variable -> pure variable
    _ -> corrupt "invalid interface type variable reference"

putUnique :: Int -> Unique -> Put s
putUnique base (Unique value) = putInt (value - base)

getUnique :: Int -> Reader Unique
getUnique base = Unique . (base +) <$> getInt

putTyConDefinition :: TyCon -> Put s
putTyConDefinition tyCon =
  putPackageId (tyConPackageId tyCon)
    <> putText (tyConModuleName tyCon)
    <> putResolutionNamespace (tyConNamespace tyCon)
    <> putText (tyConName tyCon)
    <> putInt (tyConArity tyCon)
    <> putWord (sum [bit' | (bit', True) <- zip [1, 2, 4] [tyConKeepsKindArguments tyCon, tyConIsGenerative tyCon, tyConIsMonokinded tyCon]])

getTyConDefinition :: Reader TyCon
getTyConDefinition = do
  packageId <- getPackageId
  moduleName <- getText
  namespace <- getResolutionNamespace
  tyCon <- mkTyConWithNamespace namespace packageId moduleName <$> getText <*> getInt
  (\flags -> setTyConDeclaredFacts (testBit flags 1) (testBit flags 2) (setTyConKeepsKindArguments (testBit flags 0) tyCon)) <$> getWord

putTyCon :: PartWriter s -> TyCon -> Put s
putTyCon writer = putNumberOf . tyConNumber writer

getTyCon :: PartTable -> Reader TyCon
getTyCon table = arrayEntry (tableTyCons table) <$> getWord

putResolutionNamespace :: ResolutionNamespace -> Put s
putResolutionNamespace namespace =
  putWord $
    case namespace of
      ResolutionNamespaceTerm -> 0
      ResolutionNamespaceType -> 1
      ResolutionNamespaceModule -> 2

getResolutionNamespace :: Reader ResolutionNamespace
getResolutionNamespace = do
  tag <- getWord
  case tag of
    0 -> pure ResolutionNamespaceTerm
    1 -> pure ResolutionNamespaceType
    2 -> pure ResolutionNamespaceModule
    _ -> corrupt "unsupported resolution namespace"

putPackageId :: PackageId -> Put s
putPackageId (PackageId identity) = putRepeatedText identity

getPackageId :: Reader PackageId
getPackageId = PackageId <$> getText

putType :: PartWriter s -> TcType -> Put s
putType writer = putNumberOf . typeNumber writer

getType :: PartTable -> Reader TcType
getType table = do
  part <- getPartReference table
  case part of
    PartType ty -> pure ty
    _ -> corrupt "invalid interface type reference"

putPred :: PartWriter s -> Pred -> Put s
putPred writer = putNumberOf . predNumber writer

getPred :: PartTable -> Reader Pred
getPred table = do
  part <- getPartReference table
  case part of
    PartPred predicate -> pure predicate
    _ -> corrupt "invalid interface predicate reference"

-- | The part that the next number refers to.
getPartReference :: PartTable -> Reader InterfacePart
getPartReference table = arrayEntry (tableParts table) <$> getWord

-- | The parts that the encoder wrote, with their numbers. The encoder writes
-- the facts, and when it first meets a part, it writes the entry of the part.
-- Thus one walk of the facts is sufficient.
data PartWriter s = PartWriter
  { -- | See 'typeArtifactUniqueBase'.
    writerUniqueBase :: !Int,
    writerEntries :: !(Entries s),
    -- | The key of a type variable is its unique. Most uniques have one
    -- variable.
    writerTyVars :: !(STRef s (IntMap [(TyVarId, Int)])),
    writerTypes :: !(STRef s (Map (Exact TcType) Int)),
    writerPreds :: !(STRef s (Map (Exact Pred) Int)),
    writerSchemes :: !(STRef s (Map (Exact TypeScheme) Int)),
    writerTyCons :: !(STRef s (Map TyCon (Int, TyCon)))
  }

newPartWriter :: Int -> Entries s -> ST s (PartWriter s)
newPartWriter base entries = PartWriter base entries <$> newSTRef IntMap.empty <*> newSTRef Map.empty <*> newSTRef Map.empty <*> newSTRef Map.empty <*> newSTRef Map.empty

-- | The type constructors that the facts refer to, in the order of their
-- numbers.
writtenTyCons :: PartWriter s -> ST s [TyCon]
writtenTyCons writer = IntMap.elems . IntMap.fromList . Map.elems <$> readSTRef (writerTyCons writer)

-- | The number of a type constructor. A constructor whose applications keep
-- their kind arguments replaces the same constructor without the flag, and
-- the flag is not lost: 'TyCon' equality does not read it.
tyConNumber :: PartWriter s -> TyCon -> ST s Int
tyConNumber writer tyCon = do
  known <- readSTRef (writerTyCons writer)
  let store number = number <$ (writeSTRef (writerTyCons writer) $! Map.insert tyCon (number, tyCon) known)
  case Map.lookup tyCon known of
    Nothing -> store (Map.size known)
    Just (number, before)
      | tyConKeepsKindArguments tyCon && not (tyConKeepsKindArguments before) -> store number
      | otherwise -> pure number

-- | The number of a part. A new part gets its number after the parts that it
-- refers to. The last argument gets the numbers of these parts and gives the
-- entry.
partNumber :: (Ord part) => STRef s (Map part Int) -> PartWriter s -> part -> ST s (Put s) -> ST s Int
partNumber table writer part makeEntry = do
  known <- Map.lookup part <$> readSTRef table
  case known of
    Just number -> pure number
    Nothing -> do
      number <- makeEntry >>= appendEntry (writerEntries writer)
      before <- readSTRef table
      writeSTRef table $! Map.insert part number before
      pure number
{-# INLINE partNumber #-}

-- | The binder of a visible @forall@ has a form of its own. The last field is
-- the slot of the binder.
tyVarNumber :: PartWriter s -> TyVarId -> ST s Int
tyVarNumber writer variable = do
  sameUnique <- IntMap.findWithDefault [] key <$> readSTRef table
  case [number | (known, number) <- sameUnique, Exact known == Exact variable] of
    number : _ -> pure number
    [] -> do
      kind <- typeNumber writer (tvKind variable)
      number <-
        appendEntry (writerEntries writer) $
          putWord (maybe 0 (const 16) slot) <> putText (tvName variable) <> putUnique (writerUniqueBase writer) (tvUnique variable) <> putReference kind <> maybe mempty putInt slot
      before <- readSTRef table
      writeSTRef table $! IntMap.insertWith (<>) key [(variable, number)] before
      pure number
  where
    table = writerTyVars writer
    slot = tvRequiredSlot variable
    Unique key = tvUnique variable

typeNumber :: PartWriter s -> TcType -> ST s Int
typeNumber writer ty = partNumber (writerTypes writer) writer (Exact ty) $ case ty of
  TcTyVar variable -> part1 1 <$> tyVarNumber writer variable
  TcMetaTv unique -> pure (putWord 2 <> putUnique (writerUniqueBase writer) unique)
  -- An application that keeps its kind arguments has a form of its own.
  TcTyConApp tyCon [] arguments -> partList 3 <$> tyConNumber writer tyCon <*> types arguments
  TcTyConApp tyCon kindArguments arguments -> partLists 17 <$> tyConNumber writer tyCon <*> types kindArguments <*> types arguments
  TcFunTy argument result -> part2 4 <$> typeNumber writer argument <*> typeNumber writer result
  TcForAllTy variable body -> part2 5 <$> tyVarNumber writer variable <*> typeNumber writer body
  TcQualTy predicates body -> (\context result -> putWord 6 <> putReferences context <> putReference result) <$> mapM (predNumber writer) predicates <*> typeNumber writer body
  TcAppTy function argument -> part2 7 <$> typeNumber writer function <*> typeNumber writer argument
  TcArrowTy -> pure (putWord 8)
  -- A literal is written as its sort and its value in text. A natural has no
  -- bound, so decimal text carries it where a number could not.
  TcTyLit literal -> pure (putWord 15 <> putWord (tyLitSortTag literal) <> putText (tyLitPayload literal))
  where
    types = mapM (typeNumber writer)

predNumber :: PartWriter s -> Pred -> ST s Int
predNumber writer predicate = partNumber (writerPreds writer) writer (Exact predicate) $ case predicate of
  -- A class constraint without kind arguments keeps the form of earlier
  -- interfaces. One with kind arguments has a form of its own.
  ClassPredApp tyCon [] arguments -> partList 9 <$> tyConNumber writer tyCon <*> types arguments
  ClassPredApp tyCon kindArguments arguments -> partLists 18 <$> tyConNumber writer tyCon <*> types kindArguments <*> types arguments
  EqPred left right -> part2 10 <$> typeNumber writer left <*> typeNumber writer right
  QuantifiedPred variables antecedents consequent ->
    (\binders context result -> putWord 11 <> putReferences binders <> putReferences context <> putReference result)
      <$> mapM (tyVarNumber writer) variables
      <*> mapM (predNumber writer) antecedents
      <*> predNumber writer consequent
  IParamPred name payload -> (\number -> putWord 12 <> putText name <> putReference number) <$> typeNumber writer payload
  IrredPred constraint -> part1 14 <$> typeNumber writer constraint
  where
    types = mapM (typeNumber writer)

-- | Most schemes have only predicates of depth zero. A scheme with a
-- different depth has a form of its own.
schemeNumber :: PartWriter s -> TypeScheme -> ST s Int
schemeNumber writer scheme@(Scheme inferred specified predicates body) =
  partNumber (writerSchemes writer) writer (Exact scheme) $
    (\inferredNumbers specifiedNumbers context result -> form <> putReferences inferredNumbers <> putReferences specifiedNumbers <> putReferences context <> putReference result)
      <$> mapM (tyVarNumber writer) inferred
      <*> mapM (tyVarNumber writer) specified
      <*> mapM (predNumber writer) predicates
      <*> typeNumber writer body
  where
    form
      | all (== 0) (schemePredDepths scheme) = putWord 13
      | otherwise = putWord 19 <> putList putInt (schemePredDepths scheme)

-- | The number of a part or of a type constructor.
putReference :: Int -> Put s
putReference = putWord . fromIntegral

putReferences :: [Int] -> Put s
putReferences = putList putReference

part1 :: Word64 -> Int -> Put s
part1 tag number = putWord tag <> putReference number

part2 :: Word64 -> Int -> Int -> Put s
part2 tag left right = putWord tag <> putReference left <> putReference right

partList :: Word64 -> Int -> [Int] -> Put s
partList tag first rest = putWord tag <> putReference first <> putReferences rest

partLists :: Word64 -> Int -> [Int] -> [Int] -> Put s
partLists tag first middle rest = putWord tag <> putReference first <> putReferences middle <> putReferences rest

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
    TyLitNat value -> T.show value
    TyLitSymbol value -> value
    TyLitChar value -> T.singleton value

getTyLit :: Int -> Reader TyLit
getTyLit sort = do
  payload <- getText
  case sort of
    0 -> case reads (T.unpack payload) of
      [(value, "")] -> pure $! TyLitNat value
      _ -> corrupt "malformed type-level natural literal"
    1 -> pure $! TyLitSymbol payload
    2 -> case T.unpack payload of
      [value] -> pure $! TyLitChar value
      _ -> corrupt "malformed type-level character literal"
    _ -> corrupt "unsupported type-level literal sort"

getPart :: Int -> PartTable -> Reader InterfacePart
getPart base table = do
  tag <- getWord
  case tag of
    0 -> PartTyVar <$> tyVarFields
    16 -> do
      variable <- tyVarFields
      slot <- getInt
      pure (PartTyVar (setTyVarRequiredSlot (Just slot) variable))
    1 -> typePart (TcTyVar <$> getTyVar table)
    2 -> typePart (TcMetaTv <$> getUnique base)
    3 -> typePart (TcTyCon <$> getTyCon table <*> getList (getType table))
    4 -> typePart (TcFunTy <$> getType table <*> getType table)
    5 -> typePart (TcForAllTy <$> getTyVar table <*> getType table)
    6 -> typePart (TcQualTy <$> getList (getPred table) <*> getType table)
    7 -> typePart (TcAppTy <$> getType table <*> getType table)
    8 -> pure (PartType TcArrowTy)
    9 -> predPart (ClassPred <$> getTyCon table <*> getList (getType table))
    18 -> predPart (ClassPredApp <$> getTyCon table <*> getList (getType table) <*> getList (getType table))
    10 -> predPart (EqPred <$> getType table <*> getType table)
    11 -> predPart (QuantifiedPred <$> getList (getTyVar table) <*> getList (getPred table) <*> getPred table)
    12 -> predPart (IParamPred <$> getText <*> getType table)
    14 -> predPart (IrredPred <$> getType table)
    15 -> typePart (TcTyLit <$> (getWord >>= getTyLit))
    17 -> typePart (TcTyConApp <$> getTyCon table <*> getList (getType table) <*> getList (getType table))
    13 -> PartScheme <$> schemeFields
    19 -> do
      depths <- getList getInt
      PartScheme . withPredDepths depths <$> schemeFields
    _ -> corrupt "unsupported interface part"
  where
    typePart getValue = PartType <$> getValue
    predPart getValue = PartPred <$> getValue
    tyVarFields = mkTyVarId <$> getText <*> getUnique base <*> getType table
    schemeFields = Scheme <$> getList (getTyVar table) <*> getList (getTyVar table) <*> getList (getPred table) <*> getType table

putTyConInfo :: PartWriter s -> TyConInfo -> Put s
putTyConInfo table info = putTyCon table (tciTyCon info) <> putText (tciName info) <> putInt (tciArity info) <> putTypeScheme table (tciKindScheme info) <> putTyConFlavor (tciFlavor info) <> putMaybe (putTypeSynonymInfo table) (tciTypeSynonym info) <> putMaybe (putList putInt) (tciInjectivity info)

getTyConInfo :: PartTable -> TyCon -> Reader TyConInfo
getTyConInfo table tciTyCon = do
  tciName <- getText
  tciArity <- getInt
  tciKindScheme <- getTypeScheme table
  tciFlavor <- getTyConFlavor
  tciTypeSynonym <- getMaybe (getTypeSynonymInfo table)
  tciInjectivity <- getMaybe (getList getInt)
  pure TyConInfo {tciName, tciArity, tciTyCon, tciKindScheme, tciFlavor, tciTypeSynonym, tciInjectivity}

putTypeSynonymInfo :: PartWriter s -> TypeSynonymInfo -> Put s
putTypeSynonymInfo table info = putList (putTyVar table) (tsiParams info) <> putMaybe (putType table) (tsiBody info)

getTypeSynonymInfo :: PartTable -> Reader TypeSynonymInfo
getTypeSynonymInfo table = TypeSynonymInfo <$> getList (getTyVar table) <*> getMaybe (getType table)

putDataTypeInfo :: PartWriter s -> DataTypeInfo -> Put s
putDataTypeInfo table info = putTyCon table (dtiTyCon info) <> putText (dtiName info) <> putList (putTyVar table) (dtiTyVars info) <> putType table (dtiResultKind info) <> putTyConFlavor (dtiFlavor info) <> putList (putDataConInfo table) (dtiConstructors info) <> putList (putMaybe putRole) (dtiAnnotatedRoles info) <> putMaybe putCType (dtiCType info) <> putBool (dtiTypeData info)

getDataTypeInfo :: PartTable -> TyCon -> Reader DataTypeInfo
getDataTypeInfo table dtiTyCon = do
  dtiName <- getText
  dtiTyVars <- getList (getTyVar table)
  dtiResultKind <- getType table
  dtiFlavor <- getTyConFlavor
  dtiConstructors <- getList (getDataConInfo table)
  dtiAnnotatedRoles <- getList (getMaybe getRole)
  dtiCType <- getMaybe getCType
  dtiTypeData <- getBool
  pure DataTypeInfo {dtiName, dtiTyCon, dtiTyVars, dtiResultKind, dtiFlavor, dtiConstructors, dtiAnnotatedRoles, dtiCType, dtiTypeData}

putDataConInfo :: PartWriter s -> DataConInfo -> Put s
putDataConInfo table info =
  putText (dciName info)
    <> putOrigin (dciOrigin info)
    <> putList (putTyVar table) (dciUnivTyVars info)
    <> putList (putTyVar table) (dciExTyVars info)
    <> putMaybe (putList (putTyVar table)) (dciVisibleTyVars info)
    <> putList (putPred table) (dciTheta info)
    <> putList (putDataConFieldInfo table) (dciFields info)
    <> putType table (dciResTy info)
    <> putDataConSourceForm (dciSourceForm info)
    <> putBool (dciGadtSyntax info)

getDataConInfo :: PartTable -> Reader DataConInfo
getDataConInfo table = do
  dciName <- getText
  dciOrigin <- getOrigin
  dciUnivTyVars <- getList (getTyVar table)
  dciExTyVars <- getList (getTyVar table)
  dciVisibleTyVars <- getMaybe (getList (getTyVar table))
  dciTheta <- getList (getPred table)
  dciFields <- getList (getDataConFieldInfo table)
  dciResTy <- getType table
  dciSourceForm <- getDataConSourceForm
  dciGadtSyntax <- getBool
  pure DataConInfo {dciName, dciOrigin, dciUnivTyVars, dciExTyVars, dciVisibleTyVars, dciTheta, dciFields, dciResTy, dciSourceForm, dciGadtSyntax}

putDataConFieldInfo :: PartWriter s -> DataConFieldInfo -> Put s
putDataConFieldInfo table info =
  putMaybe putText (dcfiLabel info)
    <> putType table (dcfiType info)
    <> putBool (dcfiStrict info)
    <> putBool (dcfiLazy info)
    <> putDataConFieldUnpack (dcfiUnpack info)
    <> putFieldRep table (dcfiRep info)
    <> putBool (dcfiBang info)

getDataConFieldInfo :: PartTable -> Reader DataConFieldInfo
getDataConFieldInfo table = do
  dcfiLabel <- getMaybe getText
  dcfiType <- getType table
  dcfiStrict <- getBool
  dcfiLazy <- getBool
  dcfiUnpack <- getDataConFieldUnpack
  dcfiRep <- getFieldRep table
  dcfiBang <- getBool
  pure DataConFieldInfo {dcfiLabel, dcfiType, dcfiStrict, dcfiBang, dcfiLazy, dcfiUnpack, dcfiRep}

-- | One field layout. The tag selects the node.
-- A stored field is tag 0. An unpacked product is tag 1. A newtype cast is tag 2.
putFieldRep :: PartWriter s -> FieldRep -> Put s
putFieldRep table rep =
  case rep of
    RepStored ty strict ->
      putWord 0 <> putType table ty <> putBool strict
    RepUnpack (packageId, moduleName, name) leaves ->
      putWord 1 <> putPackageId packageId <> putText moduleName <> putText name <> putList (putFieldRep table) leaves
    RepCast tyCon arguments inner ->
      putWord 2 <> putTyCon table tyCon <> putList (putType table) arguments <> putFieldRep table inner

getFieldRep :: PartTable -> Reader FieldRep
getFieldRep table = do
  tag <- getWord
  case tag of
    0 -> RepStored <$> getType table <*> getBool
    1 -> RepUnpack <$> ((,,) <$> getPackageId <*> getText <*> getText) <*> getList (getFieldRep table)
    2 -> RepCast <$> getTyCon table <*> getList (getType table) <*> getFieldRep table
    _ -> corrupt "unsupported field representation"

putClassInfo :: PartWriter s -> ClassInfo -> Put s
putClassInfo table info =
  putTyCon table (ciTyCon info)
    <> putText (ciName info)
    <> putMaybe putOrigin (ciOrigin info)
    <> putList (putTyVar table) (ciKindTyVars info)
    <> putList (putTyVar table) (ciTyVars info)
    <> putList (putType table) (ciSuperClassTypes info)
    <> putList (putNamedScheme table) (ciMethods info)
    <> putList putText (ciDefaultMethods info)
    <> putList (putNamedScheme table) (ciDefaultSignatures info)
    <> putList (putAssociatedTypeInfo table) (ciAssociatedTypes info)
    <> putList putFunDep (ciFunDeps info)
    <> putList putBool (ciRepresentationalRoles info)

putFunDep :: FunDep -> Put s
putFunDep dependency =
  putList putInt (fdDeterminers dependency)
    <> putList putInt (fdDetermined dependency)

getFunDep :: Reader FunDep
getFunDep = do
  fdDeterminers <- getList getInt
  fdDetermined <- getList getInt
  pure FunDep {fdDeterminers, fdDetermined}

putAssociatedTypeInfo :: PartWriter s -> AssociatedTypeInfo -> Put s
putAssociatedTypeInfo table info =
  putTyCon table (atiTyCon info)
    <> putList (putMaybe putInt) (atiClassParams info)
    <> putMaybe (putTypeFamilyInstanceInfo table) (atiDefault info)

getAssociatedTypeInfo :: PartTable -> Reader AssociatedTypeInfo
getAssociatedTypeInfo table = do
  atiTyCon <- getTyCon table
  atiClassParams <- getList (getMaybe getInt)
  atiDefault <- getMaybe (getTypeFamilyInstanceInfo (fmap Later) table)
  pure AssociatedTypeInfo {atiTyCon, atiClassParams, atiDefault}

getClassInfo :: PartTable -> TyCon -> Reader ClassInfo
getClassInfo table ciTyCon = do
  ciName <- getText
  ciOrigin <- getMaybe getOrigin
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

-- | The entry starts with the fields that the group of the instances by
-- class needs. The reader makes the other fields on request, because an
-- instance search uses few of the visible instances.
putInstanceInfo :: PartWriter s -> InstanceInfo -> Put s
putInstanceInfo table info =
  putOrigin (iiDictOrigin info)
    <> putText (iiDictName info)
    <> putTyCon table (iiClass info)
    <> putList (putMaybe (putTyCon table)) (iiHeadSynonyms info)
    <> putBool (iiIncoherent info)
    <> putType table (iiDictType info)
    <> putList (putTyVar table) (iiTyVars info)
    <> putList (putPred table) (iiContext info)
    <> putList (putType table) (iiHead info)

getInstanceInfo :: PartTable -> (TcModuleIdentity, Text) -> Reader InstanceInfo
getInstanceInfo table (iiDictOrigin, iiDictName) = do
  iiClass <- getTyCon table
  iiHeadSynonyms <- getList (getMaybe (getTyCon table))
  iiIncoherent <- getBool
  Later types <- later ((,,,) <$> getType table <*> getList (getTyVar table) <*> getList (getPred table) <*> getList (getType table))
  let (iiDictType, iiTyVars, iiContext, iiHead) = types
  pure InstanceInfo {iiClass, iiDictName, iiDictOrigin, iiDictType, iiTyVars, iiContext, iiHead, iiHeadSynonyms, iiIncoherent}

-- | The entry starts with the fields that the family indexes need. The
-- reader makes the other fields on request.
putDataFamilyInstanceInfo :: PartWriter s -> DataFamilyInstanceInfo -> Put s
putDataFamilyInstanceInfo table info =
  putAxiomKey (dataFamilyAxiomKey info)
    <> putText (dfiiFamilyName info)
    <> putType table (dfiiFamilyType info)
    <> putTyCon table (dfiiRepresentationTyCon info)
    <> putText (dfiiAxiomName info)
    <> putBool (dfiiIsNewtype info)
    <> putList (putTyVar table) (dfiiTyVars info)
    <> putList putText (dfiiConstructorNames info)
    <> putList (putDataConInfo table) (dfiiConstructors info)

getDataFamilyInstanceInfo :: PartTable -> Reader DataFamilyInstanceInfo
getDataFamilyInstanceInfo table = do
  dfiiFamilyName <- getText
  dfiiFamilyType <- getType table
  dfiiRepresentationTyCon <- getTyCon table
  dfiiAxiomName <- getText
  dfiiIsNewtype <- getBool
  Later constructors <- later ((,,) <$> getList (getTyVar table) <*> getList getText <*> getList (getDataConInfo table))
  let (dfiiTyVars, dfiiConstructorNames, dfiiConstructors) = constructors
  pure DataFamilyInstanceInfo {dfiiFamilyName, dfiiFamilyType, dfiiTyVars, dfiiRepresentationTyCon, dfiiAxiomName, dfiiConstructorNames, dfiiConstructors, dfiiIsNewtype}

putTypeFamilyInstanceInfo :: PartWriter s -> TypeFamilyInstanceInfo -> Put s
putTypeFamilyInstanceInfo table info =
  putText (tfiiFamilyName info)
    <> putText (tfiiAxiomName info)
    <> putOrigin (tfiiOrigin info)
    <> putBool (tfiiClosed info)
    <> putType table (tfiiLeft info)
    <> putList (putTyVar table) (tfiiTyVars info)
    <> putType table (tfiiRight info)

-- | The first argument reads the last fields. It is 'later' for an entry of a
-- table. An equation in the entry of a class is not the last part of the
-- entry, thus its reader reads all the fields.
getTypeFamilyInstanceInfo :: (Reader ([TyVarId], TcType) -> Reader (Later ([TyVarId], TcType))) -> PartTable -> Reader TypeFamilyInstanceInfo
getTypeFamilyInstanceInfo readLast table = do
  tfiiFamilyName <- getText
  tfiiAxiomName <- getText
  tfiiOrigin <- getOrigin
  tfiiClosed <- getBool
  tfiiLeft <- getType table
  Later types <- readLast ((,) <$> getList (getTyVar table) <*> getType table)
  let (tfiiTyVars, tfiiRight) = types
  pure TypeFamilyInstanceInfo {tfiiFamilyName, tfiiAxiomName, tfiiOrigin, tfiiTyVars, tfiiLeft, tfiiRight, tfiiClosed}

putAxiomKey :: TcAxiomKey -> Put s
putAxiomKey (TcAxiomKey package moduleName name) = putPackageId package <> putText moduleName <> putText name

getAxiomKey :: Reader TcAxiomKey
getAxiomKey = TcAxiomKey <$> getPackageId <*> getText <*> getText

putOrigin :: TcModuleIdentity -> Put s
putOrigin (TcModuleIdentity packageId moduleName) = putPackageId packageId <> putText moduleName

getOrigin :: Reader TcModuleIdentity
getOrigin = TcModuleIdentity <$> getPackageId <*> getText

-- | A list of modules, with one text for the names of adjacent modules of
-- one package. One text for each name costs more than the names. A module
-- name has no line end.
putOriginGroups :: [TcModuleIdentity] -> Put s
putOriginGroups origins = putList putGroup (NonEmpty.groupWith moduleIdentityPackage origins)
  where
    putGroup group@(origin :| _) = putPackageId (moduleIdentityPackage origin) <> putText (T.intercalate "\n" (map moduleIdentityName (NonEmpty.toList group)))

getOriginGroups :: Reader [TcModuleIdentity]
getOriginGroups = concatMap (\(TcModuleIdentity packageId names) -> map (TcModuleIdentity packageId) (T.splitOn "\n" names)) <$> getList getOrigin

putNamedScheme :: PartWriter s -> (Text, TypeScheme) -> Put s
putNamedScheme table (name, scheme) = putText name <> putTypeScheme table scheme

getNamedScheme :: PartTable -> Reader (Text, TypeScheme)
getNamedScheme table = (,) <$> getText <*> getTypeScheme table

putTyConFlavor :: TyConFlavor -> Put s
putTyConFlavor flavor = putWord $ case flavor of
  ClassTyCon -> 0
  DataTyCon -> 1
  DataFamilyTyCon -> 2
  NewtypeTyCon -> 3
  SynonymTyCon -> 4
  TypeFamilyTyCon -> 5

putRole :: Role -> Put s
putRole role = putWord $ case role of
  NominalRole -> 0
  RepresentationalRole -> 1
  PhantomRole -> 2

getRole :: Reader Role
getRole = getTagged "role" [(0, NominalRole), (1, RepresentationalRole), (2, PhantomRole)]

getTyConFlavor :: Reader TyConFlavor
getTyConFlavor = getTagged "type constructor flavor" [(0, ClassTyCon), (1, DataTyCon), (2, DataFamilyTyCon), (3, NewtypeTyCon), (4, SynonymTyCon), (5, TypeFamilyTyCon)]

putDataConSourceForm :: DataConSourceForm -> Put s
putDataConSourceForm sourceForm = case sourceForm of
  PrefixDataCon -> putWord 0
  InfixDataCon (OperatorFixity assoc precedence) -> putWord 1 <> putFixityAssoc assoc <> putInt precedence
  RecordDataCon -> putWord 2
  SyntaxDataCon -> putWord 3
  UnboxedTupleDataCon -> putWord 4
  UnboxedSumDataCon alternative arity -> putWord 5 <> putInt alternative <> putInt arity

getDataConSourceForm :: Reader DataConSourceForm
getDataConSourceForm = do
  tag <- getWord
  case tag of
    0 -> pure PrefixDataCon
    1 -> InfixDataCon <$> (OperatorFixity <$> getFixityAssoc <*> getInt)
    2 -> pure RecordDataCon
    3 -> pure SyntaxDataCon
    4 -> pure UnboxedTupleDataCon
    5 -> UnboxedSumDataCon <$> getInt <*> getInt
    _ -> corrupt "unsupported constructor source form"

putFixityAssoc :: FixityAssoc -> Put s
putFixityAssoc assoc = putWord $ case assoc of
  Infix -> 0
  InfixL -> 1
  InfixR -> 2

getFixityAssoc :: Reader FixityAssoc
getFixityAssoc = getTagged "fixity associativity" [(0, Infix), (1, InfixL), (2, InfixR)]

putDataConFieldUnpack :: DataConFieldUnpack -> Put s
putDataConFieldUnpack unpack = putWord $ case unpack of
  NoFieldUnpack -> 0
  UnpackField -> 1
  NoUnpackField -> 2

getDataConFieldUnpack :: Reader DataConFieldUnpack
getDataConFieldUnpack = getTagged "field unpack mode" [(0, NoFieldUnpack), (1, UnpackField), (2, NoUnpackField)]

getTagged :: String -> [(Int, value)] -> Reader value
getTagged label values = do
  tag <- getWord
  case lookup tag values of
    Just value -> pure value
    Nothing -> corrupt ("unsupported " <> label)

