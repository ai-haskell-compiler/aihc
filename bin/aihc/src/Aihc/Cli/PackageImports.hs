{-# LANGUAGE OverloadedStrings #-}

-- | The two files of a package that a consumer reads before it uses a fact
-- of the package.
--
-- The file with the imports has an entry for each module group: the modules
-- that it imports, and the modules of the group that declare an instance. A
-- consumer follows the imports to all modules below it, and it then uses the
-- facts of a few of them. With this file, it reads no type artifact before it
-- uses a fact of the module.
--
-- The file with the instances has the facts artifacts of the module groups
-- that declare an instance, one after the other. The file with the imports
-- has the place of each artifact. A consumer needs the instances of most of
-- the module groups below it. Thus it reads one file, and not one file for
-- each module group.
module Aihc.Cli.PackageImports
  ( GroupRecord (..),
    groupRecord,
    encodePackageImports,
    decodeGroupRecords,
    PackageImports (..),
    ImportGroup (..),
    decodePackageImports,
  )
where

import Aihc.Cli.InterfaceBytes
import Aihc.Cli.TypeArtifact (TypeArtifact (..), getOrigin, putOrigin, sectionAt)
import Aihc.Resolve (PackageId)
import Aihc.Tc (TcInterface (..), TcModuleIdentity (..))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IntMap.Lazy qualified as LazyIntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)

-- | What the files have for one module group.
data GroupRecord = GroupRecord
  { -- | The modules of the group, each with a number above each unique in the
    -- facts of the module.
    recordMembers :: ![(Text, Int)],
    -- | See 'typeArtifactImports'.
    recordImports :: ![TcModuleIdentity],
    -- | See 'typeArtifactNamed'.
    recordNamed :: ![TcModuleIdentity],
    -- | See 'typeArtifactBoots'.
    recordBoots :: ![Text],
    -- | See 'typeArtifactProviders'.
    recordProviders :: ![TcModuleIdentity],
    -- | The facts artifact of the group. It is empty for a group that
    -- declares no instance.
    recordInstances :: !BS.ByteString
  }

-- | The record of a module group from the type artifacts of its modules and
-- the bytes of its facts artifact.
groupRecord :: [TypeArtifact] -> BS.ByteString -> GroupRecord
groupRecord artifacts instances =
  GroupRecord
    { recordMembers = [(typeArtifactModuleName artifact, tcInterfaceUniqueBound (typeArtifactInterface artifact)) | artifact <- artifacts],
      recordImports = ofGroup typeArtifactImports,
      recordNamed = ofGroup typeArtifactNamed,
      recordBoots = ofGroup typeArtifactBoots,
      recordProviders = ofGroup typeArtifactProviders,
      recordInstances = instances
    }
  where
    -- Each artifact of a group has the same lists.
    ofGroup field = concatMap field (take 1 artifacts)

-- | The file with the imports and the file with the instances of a package.
encodePackageImports :: PackageId -> [GroupRecord] -> (BL.ByteString, BL.ByteString)
encodePackageImports package records =
  ( BL.fromChunks
      [ importsMagic,
        encodeSection
          [ [putText name <> putInt group | (name, group) <- Map.toAscList moduleGroups],
            map putOrigin (Set.toAscList externals),
            zipWith3 putGroup records (reducedImports imports) offsets,
            map putAllImports imports
          ]
      ],
    BL.fromChunks (map recordInstances records)
  )
  where
    offsets = scanl (+) 0 (map (BS.length . recordInstances) records)
    moduleGroups = Map.fromList [(name, group) | (group, record) <- zip [0 ..] records, (name, _) <- recordMembers record]
    externals = Set.fromList (concatMap (\record -> recordNamed record <> filter isExternal (recordImports record)) records)
    isExternal = (/= package) . moduleIdentityPackage
    externalNumber origin = Set.findIndex origin externals
    -- The modules of this package that each group imports, by their place in
    -- the table of the modules, and the modules of other packages.
    imports =
      [ (mapMaybe ((`Map.lookupIndex` moduleGroups) . moduleIdentityName) own, map externalNumber other)
      | record <- records,
        let (other, own) = partition isExternal (recordImports record)
      ]
    putAllImports (own, other) = putList putInt own <> putList putInt other
    groupOf place = snd (Map.elemAt place moduleGroups)
    reducedImports = reduceImports . map (\(own, other) -> (IntSet.fromList (map groupOf own), IntSet.fromList other))
    putGroup record (local, external) offset =
      putList (\(name, bound) -> putText name <> putInt bound) (recordMembers record)
        <> putList putInt (IntSet.toAscList local)
        <> putList putInt (IntSet.toAscList external)
        <> putList putInt (map externalNumber (recordNamed record))
        <> putList putText (recordBoots record)
        <> putList putOrigin (recordProviders record)
        <> putInt offset
        <> putInt (BS.length (recordInstances record))

-- | Remove each import of a group that a group below it also gives. An
-- element of the list has the groups and the modules of other packages that
-- the group with that number imports.
--
-- A consumer needs all modules below a module, and not the imports
-- themselves. Most imports of a module are also below a different import.
reduceImports :: [(IntSet, IntSet)] -> [(IntSet, IntSet)]
reduceImports groups = [(IntSet.difference local localBelow, IntSet.difference external externalBelow) | ((local, external), (localBelow, externalBelow)) <- zip groups (LazyIntMap.elems below)]
  where
    table = LazyIntMap.fromDistinctAscList (zip [0 ..] groups)
    -- What the imported groups have below them.
    below = LazyIntMap.map (unions . map reached . IntSet.toList . fst) table
    reached group =
      let (local, external) = table LazyIntMap.! group
          (localBelow, externalBelow) = below LazyIntMap.! group
       in (IntSet.union local localBelow, IntSet.union external externalBelow)
    unions sets = (IntSet.unions (map fst sets), IntSet.unions (map snd sets))

-- | The files of a package, as a consumer uses them. The decoder makes the
-- value of a group when a consumer first needs the group.
data PackageImports group = PackageImports
  { -- | The number of the module group of a module.
    packageImportsModule :: Text -> Maybe Int,
    packageImportsGroups :: !(EntryArray group)
  }

-- | The entry of a module group in the file with the imports.
data ImportGroup external = ImportGroup
  { -- | See 'recordMembers'.
    importGroupMembers :: ![(Text, Int)],
    -- | The module groups of this package that the group imports, by number.
    -- A group that is below a different group of the list is not in the list.
    importGroupLocal :: ![Int],
    -- | The modules of other packages that the group imports. A module that a
    -- group below also imports is not in the list.
    importGroupExternal :: ![external],
    -- | See 'typeArtifactNamed'.
    importGroupNamed :: ![external],
    -- | See 'typeArtifactBoots'.
    importGroupBoots :: ![Text],
    -- | See 'typeArtifactProviders'.
    importGroupProviders :: ![TcModuleIdentity],
    -- | The place of the facts artifact of the group in the file with the
    -- instances: the first byte and the number of bytes.
    importGroupInstances :: !(Int, Int)
  }

-- | Decode the file with the imports. The first function makes one value for
-- each module of a different package, and all groups share this value.
decodePackageImports :: (TcModuleIdentity -> external) -> (ImportGroup external -> group) -> BS.ByteString -> Either String (PackageImports group)
decodePackageImports makeExternal makeGroup bytes = do
  section <- importsSection bytes
  let externals = tableArray section 1 (makeExternal <$> getOrigin)
  Right
    PackageImports
      { packageImportsModule = tableLookup section 0 (keyedEntry getText (const getInt)),
        packageImportsGroups = tableArray section 2 (makeGroup <$> getImportGroup (arrayEntry externals))
      }

importsSection :: BS.ByteString -> Either String Section
importsSection bytes
  | BS.take magicSize bytes /= importsMagic = Left "the file does not have the format of this compiler"
  | otherwise = sectionAt 4 (sectionBytes bytes) magicSize (BS.length bytes)
  where
    magicSize = BS.length importsMagic

-- | The reader of a group must not evaluate a value of the function: it can
-- need a different group or a different package.
getImportGroup :: (Int -> external) -> Reader (ImportGroup external)
getImportGroup external =
  ImportGroup
    <$> getList ((,) <$> getText <*> getInt)
    <*> getList getInt
    <*> (map external <$> getList getInt)
    <*> (map external <$> getList getInt)
    <*> getList getText
    <*> getList getOrigin
    <*> ((,) <$> getInt <*> getInt)

-- | The record of the module group of each module, from the file with the
-- imports and the file with the instances.
decodeGroupRecords :: PackageId -> BS.ByteString -> BS.ByteString -> Either String (Map Text GroupRecord)
decodeGroupRecords package bytes instances = do
  section <- importsSection bytes
  let externals = tableArray section 1 getOrigin
      modules = tableArray section 0 getText
      allImports = tableList section 3 $ do
        own <- getList getInt
        other <- getList getInt
        pure (map (TcModuleIdentity package . arrayEntry modules) own <> map (arrayEntry externals) other)
      record imports group =
        let (offset, size) = importGroupInstances group
         in GroupRecord
              { recordMembers = importGroupMembers group,
                recordImports = imports,
                recordNamed = importGroupNamed group,
                recordBoots = importGroupBoots group,
                recordProviders = importGroupProviders group,
                recordInstances = BS.take size (BS.drop offset instances)
              }
  Right (Map.fromList [(name, found) | found <- zipWith record allImports (tableList section 2 (getImportGroup (arrayEntry externals))), (name, _) <- recordMembers found])

-- | The first bytes of the file with the imports. The last character is the
-- version of the format. Change it when the layout changes.
importsMagic :: BS.ByteString
importsMagic = "aihcimp2"
