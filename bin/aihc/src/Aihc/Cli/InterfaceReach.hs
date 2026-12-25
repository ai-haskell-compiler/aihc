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
-- An interface also has facts, such as a type, for each name that its
-- bodies use. Thus many interfaces have the facts of one name. For each
-- name, the first copy counts, so a second equal copy has no effect. When
-- all copies of a name are equal, the interfaces that have a copy are not
-- in the digest of the unit. Without this rule, a body that comes or goes
-- compiles each unit that uses a name of the body. When two copies are
-- different, the digest has the interface of each copy, because an
-- interface comes into a program with its own copy.
--
-- The interfaces of store packages have no digests. When such an interface
-- has the facts of a name, the unit does not compare the copies of that
-- name, and each interface counts by itself.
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
    recordReach,
    reachDigest,
    reachedFactsDigest,
    UnitReach (..),
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborBytes, cborText, encodeCbor, expectArray, getArrayLength, getBytes, getText, (<*!>))
import Aihc.Fc qualified as Fc
import Control.Monad (replicateM, (<$!>))
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Array (Array, listArray, (!))
import Data.ByteString qualified as BS
import Data.Foldable (fold)
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Values by the name of their module. The keys have no package and no
-- sort of the name. Two values with one key are then in use together, and
-- the digest covers more than is necessary.
type ReachedValues = MonoidMap Text (Set Text)

-- | The digest of each part of an interface, in the order of the parts,
-- and the digest of the interface file that they describe. A build that
-- does not write this record can replace the interface file. A reader
-- compares the digest of the file, so it does not use an old record.
data InterfaceDigests = InterfaceDigests !Text [PartDigest]

data PartDigest = PartDigest
  { -- | The values that bring the part into a unit, by module, or nothing
    -- for a part that each unit has.
    partValues :: !(Maybe ReachedValues),
    -- | Whether the part has the facts of one name.
    partFact :: !Bool,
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
          partFact = Fc.partIsFact part,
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
  MonoidMap.fromList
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
    -- | The declarations and the axioms.
    indexValues :: !(MonoidMap Text (MonoidMap Text IntSet.IntSet)),
    -- | The facts of each name.
    indexFacts :: !(MonoidMap Text (MonoidMap Text IntSet.IntSet))
  }

interfacePartIndex :: InterfaceDigests -> InterfacePartIndex
interfacePartIndex (InterfaceDigests fileDigest parts) =
  InterfacePartIndex
    { indexFileDigest = fileDigest,
      indexDigests = listArray (0, length parts - 1) (map partDigest parts),
      indexAlways = IntSet.fromList [number | (number, PartDigest Nothing _ _) <- numbered],
      indexValues = partsBy False,
      indexFacts = partsBy True
    }
  where
    partsBy isFact =
      mconcat
        [ MonoidMap.map (MonoidMap.fromSet (const (IntSet.singleton number))) values
        | (number, PartDigest (Just values) fact _) <- numbered,
          fact == isFact
        ]
    numbered = zip [0 ..] parts

-- | The parts of an index that the reached values bring into a unit.
restrictTo ::
  ReachedValues ->
  MonoidMap Text (MonoidMap Text IntSet.IntSet) ->
  MonoidMap Text (MonoidMap Text IntSet.IntSet)
restrictTo = MonoidMap.intersectionWith MonoidMap.nullifyKeysNotIn

-- | The digest of the parts of an interface that a unit can use, without
-- the facts that 'reachedFactsDigest' covers.
reachDigest :: UnitReach -> InterfacePartIndex -> BS.ByteString
reachDigest reach index =
  SHA256.hash (BS.concat [indexDigests index ! number | number <- IntSet.toAscList used])
  where
    used =
      indexAlways index
        <> chosen (indexValues index) (unitReachedValues reach)
        <> chosen (indexValues index) (unitReachedStore reach)
        <> chosen (indexFacts index) (unitReachedStore reach)
    chosen parts names = foldMap fold (restrictTo names parts)

-- | The digest of the facts of the names in 'unitReachedValues', over all
-- the interfaces with digests that a unit read, in their order. The text
-- is the name of the interface.
reachedFactsDigest :: UnitReach -> [(Text, InterfacePartIndex)] -> BS.ByteString
reachedFactsDigest reach interfaces =
  SHA256.hashlazy (encodeCbor pairs)
  where
    pairs =
      [ ((moduleName, name), copies facts)
      | (moduleName, names) <- MonoidMap.toList found,
        (name, facts) <- MonoidMap.toList names
      ]
    found =
      mconcat
        [ MonoidMap.fromList
            [ ( moduleName,
                MonoidMap.fromList
                  [ (name, copy interface index numbers)
                  | (name, numbers) <- MonoidMap.toList names
                  ]
              )
            | (moduleName, names) <- MonoidMap.toList (restrictTo (unitReachedValues reach) (indexFacts index))
            ]
        | (interface, index) <- interfaces
        ]
    copy interface index numbers =
      [(interface, [Bytes (indexDigests index ! number) | number <- IntSet.toAscList numbers])]
    copies facts =
      case facts of
        (_, first) : rest
          | all ((== first) . snd) rest -> [("", first)]
        _ -> facts

newtype Bytes = Bytes BS.ByteString
  deriving (Eq)

instance Cbor Bytes where
  toCbor (Bytes bytes) = cborBytes bytes
  fromCbor = Bytes <$!> getBytes

-- | The base and the path of a file stamp.
type FileKey = (Text, Text)

-- | What a unit used of the interfaces that it read.
data UnitReach = UnitReach
  { unitReachedValues :: !ReachedValues,
    -- | The reached names for which an interface without digests has facts.
    unitReachedStore :: !ReachedValues,
    -- | See 'reachedFactsDigest'.
    unitReachFacts :: !BS.ByteString,
    -- | The digest of each interface with 'InterfaceDigests', by the base
    -- and the path of its file stamp.
    unitReachDigests :: !(Map.Map FileKey BS.ByteString)
  }

-- | The record of a unit that reached the given names and that read the
-- given interfaces, in their order. An interface without digests has the
-- names of its facts.
recordReach :: Set Fc.Name -> [(FileKey, Either (Set Fc.Name) InterfacePartIndex)] -> UnitReach
recordReach names interfaces =
  reach
    { unitReachFacts = reachedFactsDigest reach [(snd file, index) | (file, index) <- indexes],
      unitReachDigests = Map.fromList [(file, reachDigest reach index) | (file, index) <- indexes]
    }
  where
    indexes = [(file, index) | (file, Right index) <- interfaces]
    (store, values) = Set.partition (`Set.member` Set.unions [facts | (_, Left facts) <- interfaces]) names
    reach = UnitReach (reachedValues values) (reachedValues store) BS.empty Map.empty

instance Cbor InterfaceDigests where
  toCbor (InterfaceDigests fileDigest parts) =
    cborArray 3 <> cborText "aihc-interfacedigests-3" <> cborText fileDigest <> (cborArray (length parts) <> foldMap encodePart parts)
    where
      encodePart part = cborArray 3 <> toCbor (fmap valueList (partValues part)) <> toCbor (partFact part) <> cborBytes (partDigest part)
  fromCbor = do
    expectArray 3
    "aihc-interfacedigests-3" <- getText
    fileDigest <- getText
    count <- getArrayLength
    InterfaceDigests fileDigest <$!> replicateM count (expectArray 3 >> (PartDigest . fmap fromValueList <$!> fromCbor <*!> fromCbor <*!> getBytes))

instance Cbor UnitReach where
  toCbor (UnitReach values store facts digests) =
    cborArray 5
      <> cborText "aihc-unitreach-2"
      <> toCbor (valueList values)
      <> toCbor (valueList store)
      <> cborBytes facts
      <> (cborArray (Map.size digests) <> foldMap encodeDigest (Map.toAscList digests))
    where
      encodeDigest (file, digest) = cborArray 2 <> toCbor file <> cborBytes digest
  fromCbor = do
    expectArray 5
    "aihc-unitreach-2" <- getText
    values <- fromValueList <$!> fromCbor
    store <- fromValueList <$!> fromCbor
    facts <- getBytes
    count <- getArrayLength
    digests <- replicateM count (expectArray 2 >> ((,) <$!> fromCbor <*!> getBytes))
    pure (UnitReach values store facts (Map.fromList digests))

valueList :: ReachedValues -> [(Text, [Text])]
valueList = MonoidMap.toList . MonoidMap.map Set.toAscList

fromValueList :: [(Text, [Text])] -> ReachedValues
fromValueList = MonoidMap.fromList . map (fmap Set.fromList)
