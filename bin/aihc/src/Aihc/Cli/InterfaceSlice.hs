{-# LANGUAGE OverloadedStrings #-}

-- | The part of the optimizer interfaces that a unit compiles from.
--
-- A unit reads the optimizer interfaces of the modules below it, and it
-- uses only a small part of each one. Thus the backend of a unit has two
-- steps, and each step is a function of its inputs:
--
-- 1. The selection makes the slice of the unit, see 'Fc.interfaceSlice'. Its
--    inputs are the 'Fc.InterfaceRoots' of the unit and the interfaces.
-- 2. The compilation makes the objects. Its inputs are the System FC of the
--    unit and the slice. It gets no interface.
--
-- The stamp of a unit has the digest of the slice. When an interface
-- changed, the build does the selection again. An equal digest shows that
-- the inputs of the compilation did not change, so the build keeps the
-- objects.
--
-- A unit of a local package keeps its roots in a file, because a unit that
-- did not change has no System FC in memory. The roots come only from the
-- System FC of the unit.
module Aihc.Cli.InterfaceSlice
  ( UnitRoots (..),
    sliceDigest,
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborText, expectArray, getText)
import Aihc.Cli.BuildStamp (bytesDigest)
import Aihc.Fc qualified as Fc
import Aihc.Resolve (PackageId (..))
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | The digest of a slice. The locations of the source are in the digest
-- when the slice has them.
sliceDigest :: Fc.Program -> Text
sliceDigest = bytesDigest . Fc.encodeProgram

-- | The record of the roots of a unit.
newtype UnitRoots = UnitRoots Fc.InterfaceRoots

instance Cbor UnitRoots where
  toCbor (UnitRoots roots) =
    cborArray 5
      <> cborText "aihc-unitroots-1"
      <> toCbor (nameTable (Fc.rootsOwn roots))
      <> toCbor (nameTable (Fc.rootsValues roots))
      <> toCbor (nameTable (Fc.rootsReferences roots))
      <> toCbor (nameTable (Fc.rootsImported roots))
  fromCbor = do
    expectArray 5
    "aihc-unitroots-1" <- getText
    own <- fromCbor
    values <- fromCbor
    references <- fromCbor
    UnitRoots . Fc.InterfaceRoots (tableNames own) (tableNames values) (tableNames references) . tableNames <$> fromCbor

-- | Top-level names by package unit, module, and sort. The names of one
-- module are together, so the record has the name of the module one time.
type NameTable = [((Text, (Text, Int)), [Text])]

nameTable :: Set Fc.Name -> NameTable
nameTable names =
  Map.toAscList $
    Map.fromListWith
      (flip (<>))
      [ ((packageIdText package, (moduleName, fromEnum (Fc.nameSort name))), [Fc.nameText name])
      | name <- Set.toAscList names,
        Fc.OriginTop package moduleName <- [Fc.nameOrigin name]
      ]

tableNames :: NameTable -> Set Fc.Name
tableNames table =
  Set.fromList
    [ Fc.Name text (toEnum sort) (Fc.OriginTop (PackageId package) moduleName)
    | ((package, (moduleName, sort)), texts) <- table,
      text <- texts
    ]
