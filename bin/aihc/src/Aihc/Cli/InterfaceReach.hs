{-# LANGUAGE OverloadedStrings #-}

-- | The parts of the optimizer interfaces that a unit can use, so that a
-- change to another part of an interface does not compile the unit again.
--
-- A unit reads the optimizer interfaces of the modules below it, and it
-- uses only a small part of each one. The search that finds the interfaces
-- gives the names that the unit reaches, see 'Fc.interfaceReach'. The unit
-- then drops all the other parts of the interfaces before its passes run,
-- see 'Fc.restrictInterface'. Thus its objects depend only on the parts
-- that stay.
--
-- A module of a local package writes 'InterfaceDigests' next to its
-- interface: the digest of each part, and the values that bring the part
-- into a unit. A unit writes its 'UnitReach': the values that it reached,
-- and one digest for each interface that it read. When an interface
-- changed, the build calculates the digest of the unit again from the
-- recorded values and the new 'InterfaceDigests'. An equal digest proves
-- that the parts that the unit can use did not change.
--
-- The unit records each value that it reached, also a value for which no
-- interface has a body, a rule, or strict parameters. Thus a later offer
-- for such a value changes the digest.
--
-- The digests do not cover the locations of the source. An object has
-- locations only in a build with @--info-table-map@, and such a build
-- does not use these digests.
module Aihc.Cli.InterfaceReach
  ( InterfaceDigests,
    interfaceDigests,
    InterfacePartIndex,
    indexFileDigest,
    interfacePartIndex,
    ReachedValues,
    reachedValues,
    reachDigest,
    UnitReach (..),
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborBytes, cborText, expectArray, getArrayLength, getBytes, getText, (<*!>))
import Aihc.Fc qualified as Fc
import Control.Monad (replicateM, (<$!>))
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Array (Array, listArray, (!))
import Data.ByteString qualified as BS
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Values by the name of their module. The keys have no package and no
-- sort of the name. Two values with one key are then in use together, and
-- the digest covers more than is necessary.
type ReachedValues = Map.Map Text (Set Text)

-- | The digest of each part of an interface, in the order of the parts,
-- and the digest of the interface file that they describe. A build that
-- does not write this record can replace the interface file. A reader
-- compares the digest of the file, so it does not use an old record.
data InterfaceDigests = InterfaceDigests !Text [PartDigest]

data PartDigest = PartDigest
  { -- | The values that bring the part into a unit, by module, or nothing
    -- for a part that each unit has.
    partValues :: !(Maybe ReachedValues),
    partDigest :: !BS.ByteString
  }

-- | The digests of the parts of an interface. The text is the digest of the
-- interface file, as a file stamp has it.
interfaceDigests :: Text -> Fc.Program -> InterfaceDigests
interfaceDigests fileDigest program =
  InterfaceDigests
    fileDigest
    [ PartDigest
        { partValues = Fc.partTriggers part >>= triggerNames,
          partDigest = SHA256.hashlazy (Fc.encodeProgramWithoutLocations (Fc.partProgram part))
        }
    | part <- Fc.interfaceParts program
    ]
  where
    -- A name that is not a top-level name has no key, so each unit then
    -- has the part.
    triggerNames names
      | all isTop names = Just (reachedValues (Set.fromList names))
      | otherwise = Nothing
    isTop name =
      case Fc.nameOrigin name of
        Fc.OriginTop {} -> True
        Fc.OriginLocal {} -> False

-- | The top-level names of a set as 'ReachedValues'.
reachedValues :: Set Fc.Name -> ReachedValues
reachedValues names =
  Map.fromListWith
    (<>)
    [ (moduleName, Set.singleton (Fc.nameText name))
    | name <- Set.toList names,
      Fc.OriginTop _ moduleName <- [Fc.nameOrigin name]
    ]

-- | The digests of an interface, with an index of the parts by the values
-- that bring them into a unit.
data InterfacePartIndex = InterfacePartIndex
  { -- | The digest of the interface file that the parts describe.
    indexFileDigest :: !Text,
    indexDigests :: !(Array Int BS.ByteString),
    -- | The parts that each unit has.
    indexAlways :: !IntSet.IntSet,
    indexValues :: !(Map.Map Text (Map.Map Text IntSet.IntSet))
  }

interfacePartIndex :: InterfaceDigests -> InterfacePartIndex
interfacePartIndex (InterfaceDigests fileDigest parts) =
  InterfacePartIndex
    { indexFileDigest = fileDigest,
      indexDigests = listArray (0, length parts - 1) (map partDigest parts),
      indexAlways = IntSet.fromList [number | (number, PartDigest Nothing _) <- numbered],
      indexValues =
        Map.fromListWith
          (Map.unionWith (<>))
          [ (moduleName, Map.fromSet (const (IntSet.singleton number)) names)
          | (number, PartDigest (Just values) _) <- numbered,
            (moduleName, names) <- Map.toList values
          ]
    }
  where
    numbered = zip [0 ..] parts

-- | The digest of the parts of an interface that a unit can use.
reachDigest :: ReachedValues -> InterfacePartIndex -> BS.ByteString
reachDigest reached index =
  SHA256.hash (BS.concat [indexDigests index ! number | number <- IntSet.toAscList used])
  where
    used = IntSet.unions (indexAlways index : concat (Map.elems (Map.intersectionWith inModule (indexValues index) reached)))
    inModule parts names = Map.elems (Map.restrictKeys parts names)

-- | What a unit used of the interfaces that it read.
data UnitReach = UnitReach
  { unitReachedValues :: !ReachedValues,
    -- | The digest of each interface with 'InterfaceDigests', by the base
    -- and the path of its file stamp.
    unitReachDigests :: !(Map.Map (Text, Text) BS.ByteString)
  }

instance Cbor InterfaceDigests where
  toCbor (InterfaceDigests fileDigest parts) =
    cborArray 3 <> cborText "aihc-interfacedigests-2" <> cborText fileDigest <> (cborArray (length parts) <> foldMap encodePart parts)
    where
      encodePart part = cborArray 2 <> toCbor (fmap valueList (partValues part)) <> cborBytes (partDigest part)
  fromCbor = do
    expectArray 3
    "aihc-interfacedigests-2" <- getText
    fileDigest <- getText
    count <- getArrayLength
    InterfaceDigests fileDigest <$!> replicateM count (expectArray 2 >> (PartDigest . fmap fromValueList <$!> fromCbor <*!> getBytes))

instance Cbor UnitReach where
  toCbor (UnitReach values digests) =
    cborArray 3
      <> cborText "aihc-unitreach-1"
      <> toCbor (valueList values)
      <> (cborArray (Map.size digests) <> foldMap encodeDigest (Map.toAscList digests))
    where
      encodeDigest (file, digest) = cborArray 2 <> toCbor file <> cborBytes digest
  fromCbor = do
    expectArray 3
    "aihc-unitreach-1" <- getText
    values <- fromValueList <$!> fromCbor
    count <- getArrayLength
    digests <- replicateM count (expectArray 2 >> ((,) <$!> fromCbor <*!> getBytes))
    pure (UnitReach values (Map.fromList digests))

valueList :: ReachedValues -> [(Text, [Text])]
valueList = Map.toAscList . Map.map Set.toAscList

fromValueList :: [(Text, [Text])] -> ReachedValues
fromValueList = Map.fromList . map (fmap Set.fromList)
