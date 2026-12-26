{-# LANGUAGE OverloadedStrings #-}

-- | The type index of a package: one file with the import graph of the
-- modules and with the instance facts of the package.
--
-- A consumer sees hundreds of modules in a few packages. It needs the
-- imports of each module, and it looks for the instances of a few classes.
-- Without the index, it reads two files for each module, and it reads each
-- instance to find its class. With the index, it reads one file for each
-- package. It opens the type artifact of a module only when it needs a fact
-- of that module.
--
-- After the magic bytes and the size of the header, the file has a section
-- with the header. Then it has the facts of the units, as the facts
-- artifacts of the units have them. See "Aihc.Cli.InterfaceBytes" for the
-- layout of a section.
module Aihc.Cli.PackageTypes
  ( PackageTypes (..),
    ModuleTypes (..),
    packageTypesPath,
    writePackageTypes,
    readPackageTypes,
  )
where

import Aihc.Cli.InterfaceBytes
import Aihc.Cli.TypeArtifact
import Aihc.Resolve (Entity (..), GlobalName, PackageId (..))
import Aihc.Tc (TcInterface (..), TyCon, emptyTcInterface)
import Aihc.Tc.Env (InstanceInfo, familyEquations, instanceIndexFromGroups, instanceIndexFromMap, instanceIndexGroups)
import Aihc.Tc.Interface (InstanceFacts (..))
import Control.Monad (forM, unless)
import Data.Bits (shiftL, testBit)
import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

-- | What a consumer takes from the type index of a package.
data PackageTypes = PackageTypes
  { packageTypesModules :: Map Text ModuleTypes,
    -- | The packages of the modules that the modules of this package import.
    packageTypesPackages :: [PackageId],
    -- | The instance facts of the units of the given modules. The function
    -- decodes an instance when a consumer looks up its class.
    packageTypesInstances :: [Text] -> InstanceFacts
  }

-- | A module of the package without its facts. See the fields of
-- 'TypeArtifact'.
data ModuleTypes = ModuleTypes
  { moduleTypesImports :: ![(PackageId, Text)],
    moduleTypesBoots :: ![Text],
    moduleTypesSiblings :: ![Text],
    -- | A number above each unique in the facts of the module.
    moduleTypesUniqueBound :: !Int,
    -- | The facts that the module declares. The first use reads the type
    -- artifact of the module.
    moduleTypesInterface :: TcInterface
  }

-- | The instance facts of one unit.
data UnitTypes = UnitTypes
  { unitTypesUniqueBound :: !Int,
    -- | A bit for each map of the interface that is not empty.
    unitTypesMaps :: !Int,
    unitTypesInterface :: TcInterface
  }

packageTypesPath :: FilePath -> FilePath
packageTypesPath packageRoot = packageRoot </> "types.cbor"

magic :: BS.ByteString
magic = "aihcpkg1"

-- | Write the index of a package from its artifacts. The arguments are the
-- directory of the package, and for each module the paths of its type
-- artifact and of the facts artifact of its unit. The paths are relative to
-- the directory.
writePackageTypes :: FilePath -> [(Text, FilePath, FilePath)] -> IO ()
writePackageTypes packageRoot sources = do
  modules <- forM sources $ \(name, path, _) -> (,) name <$> readArtifact path
  units <- forM unitPaths readUnit
  BS.writeFile (packageTypesPath packageRoot) (encodePackageTypes [(name, unitNumber path, artifact) | ((name, _, path), (_, artifact)) <- zip sources modules] units)
  where
    unitPaths = Set.toAscList (Set.fromList [path | (_, _, path) <- sources])
    unitNumber path = Set.findIndex path (Set.fromDistinctAscList unitPaths)
    readUnit path = do
      bytes <- BS.readFile (packageRoot </> path)
      (,) (typeInterfaceBytes bytes) <$> decoded path bytes
    readArtifact path = BS.readFile (packageRoot </> path) >>= decoded path
    decoded path = either (invalid path) pure . decodeTypeArtifact
    invalid path message = ioError (userError ("Invalid type artifact " <> packageRoot </> path <> ": " <> message))

encodePackageTypes :: [(Text, Int, TypeArtifact)] -> [(BS.ByteString, TypeArtifact)] -> BS.ByteString
encodePackageTypes modules units = BS.concat (magic : sizeBytes (BS.length header) : header : map fst units)
  where
    interfaces = zip [0 :: Int ..] (map (typeArtifactInterface . snd) units)
    header =
      encodeSection
        [ [putModule name unit artifact | (name, (unit, artifact)) <- Map.toAscList (Map.fromList [(name, (unit, artifact)) | (name, unit, artifact) <- modules])],
          zipWith putUnit (scanl (+) 0 (map (BS.length . fst) units)) (map snd units),
          [ putTermKey (EntityGlobal key) <> putList (\(headKey, entries) -> putMaybe (putTermKey . EntityGlobal) headKey <> putList putEntry entries) (Map.toAscList groups)
          | (key, groups) <- Map.toAscList classes
          ],
          [putTyConDefinition family <> putList putEntry entries | (family, entries) <- Map.toAscList families],
          map (putText . packageIdText) (Set.toAscList (Set.fromList [package | (_, _, artifact) <- modules, (package, _) <- typeArtifactImports artifact]))
        ]
    putModule name unit artifact =
      putText name
        <> putInt unit
        <> putInt (tcInterfaceUniqueBound (typeArtifactInterface artifact))
        <> putList putOrigin (typeArtifactImports artifact)
        <> putList putText (typeArtifactBoots artifact)
        <> putList putText (typeArtifactSiblings artifact)
    putUnit offset artifact =
      putInt offset
        <> putInt (typeArtifactUniqueBase artifact)
        <> putInt (tcInterfaceUniqueBound (typeArtifactInterface artifact))
        <> putInt (sum [1 `shiftL` bit | (bit, True) <- zip [0 ..] (interfaceMaps (typeArtifactInterface artifact))])
    -- An entry is the number of a unit and the position of the fact in the
    -- map of that unit.
    putEntry (unit, position) = putInt unit <> putInt position
    classes =
      Map.fromListWith
        (Map.unionWith (flip (<>)))
        [ (key, Map.fromList [(headKey, [(unit, Map.findIndex entry instances) | entry <- entries]) | (headKey, entries) <- groups])
        | (unit, interface) <- interfaces,
          let instances = tcInterfaceInstanceMap interface,
          (key, groups) <- instanceIndexGroups (instanceIndexFromMap instances)
        ]
    families =
      Map.fromListWith
        (flip (<>))
        [ (family, [(unit, Map.findIndex key instances) | key <- Map.keys equations])
        | (unit, interface) <- interfaces,
          let instances = tcInterfaceTypeFamilyInstanceMap interface,
          (family, equations) <- Map.toAscList (familyEquations instances)
        ]

-- | Whether each map of an interface has facts. The order is the order of
-- the bits in 'unitTypesMaps'.
interfaceMaps :: TcInterface -> [Bool]
interfaceMaps interface =
  [ facts tcInterfaceTermMap,
    facts tcInterfaceTyConMap,
    facts tcInterfaceDataTypeMap,
    facts tcInterfaceClassMap,
    facts tcInterfaceInstanceMap,
    facts tcInterfaceDataFamilyInstanceMap,
    facts tcInterfaceTypeFamilyInstanceMap,
    facts tcInterfacePatSynMap,
    facts tcInterfaceForeignImportMap,
    facts tcInterfaceRequiredArgumentMap,
    not (Set.null (tcInterfaceCompleteSets interface))
  ]
  where
    facts :: (TcInterface -> Map key value) -> Bool
    facts select = not (Map.null (select interface))

-- | Read the index of a package. The second argument reads the facts of a
-- module. The files of the package must not change while a consumer uses the
-- result, because the read of the facts waits until a consumer needs them.
readPackageTypes :: PackageId -> (Text -> IO TcInterface) -> FilePath -> IO PackageTypes
readPackageTypes identity readModule packageRoot = do
  bytes <- BS.readFile path
  either (ioError . userError . (("Invalid type index " <> path <> ": ") <>)) pure (decodePackageTypes identity (unsafePerformIO . readModule) bytes)
  where
    path = packageTypesPath packageRoot

decodePackageTypes :: PackageId -> (Text -> TcInterface) -> BS.ByteString -> Either String PackageTypes
decodePackageTypes identity interfaceOf bytes
  | BS.take magicSize bytes /= magic = Left "the file does not have the format of this compiler"
  | BS.length bytes < headerStart || BS.length bytes < factsStart = Left "the file is not complete"
  | otherwise = do
      let array = sectionBytes bytes
      header <- openSection 5 array headerStart
      unless (sectionEnd header == factsStart) $
        Left "the file is not complete"
      let getUnit = do
            offset <- getInt
            base <- getInt
            bound <- getInt
            maps <- getInt
            pure (UnitTypes bound maps (readInterfaceAt base array (factsStart + offset)))
          !units = tableArray header 1 getUnit
          entries = tableMap header 0 (keyedEntry getText getModule)
          getModule name = do
            unit <- getInt
            bound <- getInt
            imports <- getList getOrigin
            boots <- getList getText
            siblings <- getList getText
            pure (unit, ModuleTypes imports boots siblings bound (interfaceOf name))
          classes = tableList header 2 (keyedEntry getGlobalName (\_ -> getList ((,) <$> getMaybe getGlobalName <*> getList getEntry)))
          families = tableList header 3 (keyedEntry getTyConDefinition (\_ -> getList getEntry))
          getEntry = (,) <$> getInt <*> getInt
      Right
        PackageTypes
          { packageTypesModules = LazyMap.map snd entries,
            packageTypesPackages = tableList header 4 (PackageId <$> getText),
            packageTypesInstances = \names -> instancesOf identity (arrayEntry units) classes families (IntSet.fromList (mapMaybe (\name -> fst <$> Map.lookup name entries) names))
          }
  where
    magicSize = BS.length magic
    headerStart = magicSize + 4
    factsStart = headerStart + sizeAt bytes magicSize

-- | The instance facts of the units with the given numbers.
instancesOf :: PackageId -> (Int -> UnitTypes) -> [(GlobalName, [(Maybe GlobalName, [(Int, Int)])])] -> [(TyCon, [(Int, Int)])] -> IntSet.IntSet -> InstanceFacts
instancesOf identity unitAt classes families visible =
  InstanceFacts
    { instanceFactsInterface =
        emptyTcInterface
          { tcInterfaceTermMap = merged 0 tcInterfaceTermMap,
            tcInterfaceTyConMap = merged 1 tcInterfaceTyConMap,
            tcInterfaceDataTypeMap = merged 2 tcInterfaceDataTypeMap,
            tcInterfaceClassMap = merged 3 tcInterfaceClassMap,
            tcInterfaceInstanceMap = instances,
            tcInterfaceDataFamilyInstanceMap = merged 5 tcInterfaceDataFamilyInstanceMap,
            tcInterfaceTypeFamilyInstanceMap = merged 6 tcInterfaceTypeFamilyInstanceMap,
            tcInterfacePatSynMap = merged 7 tcInterfacePatSynMap,
            tcInterfaceForeignImportMap = merged 8 tcInterfaceForeignImportMap,
            tcInterfaceRequiredArgumentMap = merged 9 tcInterfaceRequiredArgumentMap,
            tcInterfaceCompleteSets = Set.unions (with 10 tcInterfaceCompleteSets),
            tcInterfaceUniqueBound = foldl' (\bound unit -> max bound (unitTypesUniqueBound unit)) 0 units
          },
      instanceFactsIndex = instanceIndexFromGroups [(key, [(headKey, map instanceAt (filter isVisible entries)) | (headKey, entries) <- groups]) | (key, groups) <- classes],
      instanceFactsPackages = LazyMap.singleton (packageIdText identity) instances,
      instanceFactsEquations =
        LazyMap.fromDistinctAscList
          [(family, Map.fromList (map (factAt tcInterfaceTypeFamilyInstanceMap) (filter isVisible entries))) | (family, entries) <- families]
    }
  where
    units = map unitAt (IntSet.toAscList visible)
    instances = merged 4 tcInterfaceInstanceMap
    merged :: (Ord key) => Int -> (TcInterface -> Map key value) -> Map key value
    merged bit select = Map.unions (with bit select)
    with :: Int -> (TcInterface -> facts) -> [facts]
    with bit select = [select (unitTypesInterface unit) | unit <- units, testBit (unitTypesMaps unit) bit]
    isVisible (unit, _) = unit `IntSet.member` visible
    instanceAt :: (Int, Int) -> InstanceInfo
    instanceAt = snd . factAt tcInterfaceInstanceMap
    factAt :: (TcInterface -> Map key value) -> (Int, Int) -> (key, value)
    factAt select (unit, position) = Map.elemAt position (select (unitTypesInterface (unitAt unit)))

getGlobalName :: Reader GlobalName
getGlobalName = do
  key <- getTermKey
  case key of
    EntityGlobal global -> pure global
    _ -> corrupt "a key of an instance table is not global"
