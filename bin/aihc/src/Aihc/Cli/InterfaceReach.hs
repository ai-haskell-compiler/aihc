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
-- The interfaces of store packages have no digests. The unit compares their
-- facts with the facts of the other interfaces, see 'interfaceFacts'. The
-- build calculates these digests from the interface when it needs them. The
-- file of such an interface must stay the same. Thus a name that has all its
-- copies in such interfaces needs no comparison, and an equal copy that
-- comes or goes in a different interface has no effect.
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
    indexFacts,
    InterfaceFacts,
    interfaceFacts,
    FactSource (..),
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
    -- | The kind of the facts, when the part has facts of one name.
    partFactKind :: !(Maybe Text),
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
          partFactKind = Fc.partFactKind part,
          partDigest = digestPart part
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

digestPart :: Fc.InterfacePart -> BS.ByteString
digestPart = SHA256.hashlazy . Fc.encodeProgramWithoutLocations . Fc.partProgram

-- | The top-level names of a set as 'ReachedValues'.
reachedValues :: Set Fc.Name -> ReachedValues
reachedValues names =
  MonoidMap.fromList
    [ (moduleName, Set.singleton (Fc.nameText name))
    | name <- Set.toList names,
      Fc.OriginTop _ moduleName <- [Fc.nameOrigin name]
    ]

-- | The digests of the facts of an interface, by module, by name, and by
-- kind. The digests are lazy.
type InterfaceFacts = MonoidMap Text (MonoidMap Text (MonoidMap Text [BS.ByteString]))

-- | The facts of an interface without 'InterfaceDigests'. A digest is
-- calculated only when a unit compares it, because a unit compares only a
-- small part of the facts of a store package.
interfaceFacts :: Fc.Program -> InterfaceFacts
interfaceFacts program =
  MonoidMap.fromList
    [ (moduleName, MonoidMap.singleton (Fc.nameText name) (MonoidMap.singleton kind [digestPart part]))
    | part <- Fc.interfaceParts program,
      Just kind <- [Fc.partFactKind part],
      name <- concat (Fc.partTriggers part),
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
    indexFacts :: !InterfaceFacts
  }

interfacePartIndex :: InterfaceDigests -> InterfacePartIndex
interfacePartIndex (InterfaceDigests fileDigest parts) =
  InterfacePartIndex
    { indexFileDigest = fileDigest,
      indexDigests = listArray (0, length parts - 1) (map partDigest parts),
      indexAlways = IntSet.fromList [number | (number, PartDigest Nothing _ _) <- numbered],
      indexValues = mconcat [byName values (IntSet.singleton number) | (number, PartDigest (Just values) Nothing _) <- numbered],
      indexFacts = mconcat [byName values (MonoidMap.singleton kind [digest]) | PartDigest (Just values) (Just kind) digest <- parts]
    }
  where
    byName values content = MonoidMap.map (MonoidMap.fromSet (const content)) values
    numbered = zip [0 ..] parts

-- | The digest of the parts of an interface that a unit can use, without
-- the facts that 'reachedFactsDigest' covers.
reachDigest :: UnitReach -> InterfacePartIndex -> BS.ByteString
reachDigest reach index =
  SHA256.hash (BS.concat [indexDigests index ! number | number <- IntSet.toAscList used])
  where
    used =
      indexAlways index
        <> foldMap fold (MonoidMap.intersectionWith MonoidMap.nullifyKeysNotIn (unitReachedValues reach) (indexValues index))

-- | The facts of one interface that a unit read.
data FactSource
  = -- | An interface whose file must stay the same for the unit.
    FixedFacts InterfaceFacts
  | -- | An interface with 'InterfaceDigests'.
    ChangingFacts InterfaceFacts

-- | The digest of the facts of the names in 'unitReachedValues', over all
-- the interfaces that a unit read, in their order. The text is the name of
-- the interface.
--
-- A fact that only fixed interfaces have is not in the digest. A copy in
-- one more interface that is equal to all these copies has no effect, so
-- that fact is also not in the digest.
reachedFactsDigest :: UnitReach -> [(Text, FactSource)] -> BS.ByteString
reachedFactsDigest reach sources =
  SHA256.hashlazy (encodeCbor pairs)
  where
    pairs =
      [ ((moduleName, (name, kind)), compared)
      | (moduleName, names) <- MonoidMap.toList (mconcat (map copies sources)),
        (name, kinds) <- MonoidMap.toList names,
        (kind, facts) <- MonoidMap.toList kinds,
        Just compared <- [compareCopies facts]
      ]
    -- The names that at least one changing interface has.
    changing =
      MonoidMap.map
        MonoidMap.nonNullKeys
        (mconcat [restrictFacts (unitReachedValues reach) facts | (_, ChangingFacts facts) <- sources])
    copies (interface, source) =
      case source of
        FixedFacts facts -> copy True interface (restrictFacts changing facts)
        ChangingFacts facts -> copy False interface (restrictFacts changing facts)
    copy fixed interface = MonoidMap.map (MonoidMap.map (MonoidMap.map (\digests -> [(fixed, interface, map Bytes digests)])))
    restrictFacts = MonoidMap.intersectionWith MonoidMap.nullifyKeysNotIn
    compareCopies facts
      | all isFixed facts = Nothing
      | (_, _, first) : rest <- facts,
        all (\(_, _, digests) -> digests == first) rest =
          if any isFixed facts then Nothing else Just [("", first)]
      | otherwise = Just [(interface, digests) | (_, interface, digests) <- facts]
    isFixed (fixed, _, _) = fixed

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
    -- | See 'reachedFactsDigest'.
    unitReachFacts :: !BS.ByteString,
    -- | The digest of each interface with 'InterfaceDigests', by the base
    -- and the path of its file stamp.
    unitReachDigests :: !(Map.Map FileKey BS.ByteString)
  }

-- | The record of a unit that reached the given names and that read the
-- given interfaces, in their order. An interface without digests has its
-- facts.
recordReach :: Set Fc.Name -> [(FileKey, Either InterfaceFacts InterfacePartIndex)] -> UnitReach
recordReach names interfaces =
  reach
    { unitReachFacts = reachedFactsDigest reach [(snd file, either FixedFacts (ChangingFacts . indexFacts) facts) | (file, facts) <- interfaces],
      unitReachDigests = Map.fromList [(file, reachDigest reach index) | (file, Right index) <- interfaces]
    }
  where
    reach = UnitReach (reachedValues names) BS.empty Map.empty

instance Cbor InterfaceDigests where
  toCbor (InterfaceDigests fileDigest parts) =
    cborArray 3 <> cborText "aihc-interfacedigests-4" <> cborText fileDigest <> (cborArray (length parts) <> foldMap encodePart parts)
    where
      encodePart part = cborArray 3 <> toCbor (fmap valueList (partValues part)) <> toCbor (partFactKind part) <> cborBytes (partDigest part)
  fromCbor = do
    expectArray 3
    "aihc-interfacedigests-4" <- getText
    fileDigest <- getText
    count <- getArrayLength
    InterfaceDigests fileDigest <$!> replicateM count (expectArray 3 >> (PartDigest . fmap fromValueList <$!> fromCbor <*!> fromCbor <*!> getBytes))

instance Cbor UnitReach where
  toCbor (UnitReach values facts digests) =
    cborArray 4
      <> cborText "aihc-unitreach-3"
      <> toCbor (valueList values)
      <> cborBytes facts
      <> (cborArray (Map.size digests) <> foldMap encodeDigest (Map.toAscList digests))
    where
      encodeDigest (file, digest) = cborArray 2 <> toCbor file <> cborBytes digest
  fromCbor = do
    expectArray 4
    "aihc-unitreach-3" <- getText
    values <- fromValueList <$!> fromCbor
    facts <- getBytes
    count <- getArrayLength
    digests <- replicateM count (expectArray 2 >> ((,) <$!> fromCbor <*!> getBytes))
    pure (UnitReach values facts (Map.fromList digests))

valueList :: ReachedValues -> [(Text, [Text])]
valueList = MonoidMap.toList . MonoidMap.map Set.toAscList

fromValueList :: [(Text, [Text])] -> ReachedValues
fromValueList = MonoidMap.fromList . map (fmap Set.fromList)
