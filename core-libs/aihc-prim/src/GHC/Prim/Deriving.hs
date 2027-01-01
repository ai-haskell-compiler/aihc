{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeAbstractions #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Derived 'Eq', 'Ord', and 'Show' instances as data.
--
-- A derived instance can be a table that describes the constructors of the
-- datatype. The functions of this module read the table. Without the
-- table, each instance has its own code for each field of each constructor,
-- and that code was more than half of the machine code of a large program
-- at @-O0@.
--
-- The plan of the optimization level selects the instances that are
-- tables. At @-O0@, each instance is a table if its datatype permits it. At
-- @-O1@, only the instance of a datatype with many fields is a table,
-- because the code for a small datatype is faster than a walk of a table.
--
-- The results, the order of the evaluations, and the laziness are the ones
-- of the code that the type checker writes without a table.
--
-- A table has only the constructors that need an entry. It is a binary
-- search tree with the constructor index as the key. The program makes a
-- table one time.
--
-- An instance with a context makes its fields again for each dictionary of
-- the context. Thus it has a function from the constructor index to the
-- fields in place of a table. A use makes the fields of one constructor only.
module GHC.Prim.Deriving
  ( EqFields (..),
    EqTable (..),
    eqByIndex,
    eqByTable,
    eqByFields,
    OrdFields (..),
    OrdTable (..),
    compareByIndex,
    compareByTable,
    compareByFields,
    ShowPieces (..),
    ShowTable (..),
    showsPrecByTable,
    ShowOutput (..),
    showsPrecByOutput,
  )
where

import GHC.CString (unpackAppendCString#)
import GHC.Classes (Eq (..), Ord (..))
import GHC.Prim (Addr#, Int#, aihcDataField#, dataToTagLarge#, (+#), (<#))
import GHC.Prim.Base (String)
import GHC.Prim.Show (Show (..), ShowS)
import GHC.Types (Bool (..), Char (..), Int (..), List (..), Ordering (..))

-- | The instances of the fields of one constructor, in order.
data EqFields
  = EqEnd
  | forall a. (Eq a) => EqField EqFields

-- | The constructors with fields.
data EqTable
  = EqNone
  | EqConstructor Int# EqFields EqTable EqTable

-- | Compare two values of an enumeration type.
eqByIndex :: a -> a -> Bool
eqByIndex left right =
  case dataToTagLarge# left of
    leftIndex ->
      case dataToTagLarge# right of
        rightIndex ->
          case leftIndex <# rightIndex of
            0# ->
              case rightIndex <# leftIndex of
                0# -> True
                _ -> False
            _ -> False

-- | Compare the constructors of two values, then the fields.
eqByTable :: EqTable -> a -> a -> Bool
eqByTable table left right =
  case dataToTagLarge# left of
    leftIndex ->
      case dataToTagLarge# right of
        rightIndex ->
          case leftIndex <# rightIndex of
            0# ->
              case rightIndex <# leftIndex of
                0# -> eqConstructor table leftIndex left right
                _ -> False
            _ -> False

-- | Compare the constructors of two values, then the fields that the
-- function gives for the constructor index.
eqByFields :: (Int# -> EqFields) -> a -> a -> Bool
eqByFields fields left right =
  case dataToTagLarge# left of
    leftIndex ->
      case dataToTagLarge# right of
        rightIndex ->
          case leftIndex <# rightIndex of
            0# ->
              case rightIndex <# leftIndex of
                0# -> eqFields (fields leftIndex) 0# left right
                _ -> False
            _ -> False

eqConstructor :: EqTable -> Int# -> a -> a -> Bool
eqConstructor EqNone _ _ _ = True
eqConstructor (EqConstructor key fields lower higher) index left right =
  case index <# key of
    0# ->
      case key <# index of
        0# -> eqFields fields 0# left right
        _ -> eqConstructor higher index left right
    _ -> eqConstructor lower index left right

eqFields :: EqFields -> Int# -> a -> a -> Bool
eqFields EqEnd _ _ _ = True
eqFields (EqField @field rest) index left right =
  case aihcDataField# left index of
    (# leftField #) ->
      case aihcDataField# right index of
        (# rightField #) ->
          case rest of
            -- The comparison of the last field is a tail call.
            EqEnd -> (leftField :: field) == rightField
            _ ->
              case (leftField :: field) == rightField of
                True -> eqFields rest (index +# 1#) left right
                False -> False

-- | The instances of the fields of one constructor, in order.
data OrdFields
  = OrdEnd
  | forall a. (Ord a) => OrdField OrdFields

-- | The constructors with fields.
data OrdTable
  = OrdNone
  | OrdConstructor Int# OrdFields OrdTable OrdTable

-- | Compare two values of an enumeration type.
compareByIndex :: a -> a -> Ordering
compareByIndex left right =
  case dataToTagLarge# left of
    leftIndex ->
      case dataToTagLarge# right of
        rightIndex ->
          case leftIndex <# rightIndex of
            0# ->
              case rightIndex <# leftIndex of
                0# -> EQ
                _ -> GT
            _ -> LT

-- | Compare the constructors of two values, then the fields.
compareByTable :: OrdTable -> a -> a -> Ordering
compareByTable table left right =
  case dataToTagLarge# left of
    leftIndex ->
      case dataToTagLarge# right of
        rightIndex ->
          case leftIndex <# rightIndex of
            0# ->
              case rightIndex <# leftIndex of
                0# -> compareConstructor table leftIndex left right
                _ -> GT
            _ -> LT

-- | Compare the constructors of two values, then the fields that the
-- function gives for the constructor index.
compareByFields :: (Int# -> OrdFields) -> a -> a -> Ordering
compareByFields fields left right =
  case dataToTagLarge# left of
    leftIndex ->
      case dataToTagLarge# right of
        rightIndex ->
          case leftIndex <# rightIndex of
            0# ->
              case rightIndex <# leftIndex of
                0# -> compareFields (fields leftIndex) 0# left right
                _ -> GT
            _ -> LT

compareConstructor :: OrdTable -> Int# -> a -> a -> Ordering
compareConstructor OrdNone _ _ _ = EQ
compareConstructor (OrdConstructor key fields lower higher) index left right =
  case index <# key of
    0# ->
      case key <# index of
        0# -> compareFields fields 0# left right
        _ -> compareConstructor higher index left right
    _ -> compareConstructor lower index left right

compareFields :: OrdFields -> Int# -> a -> a -> Ordering
compareFields OrdEnd _ _ _ = EQ
compareFields (OrdField @field rest) index left right =
  case aihcDataField# left index of
    (# leftField #) ->
      case aihcDataField# right index of
        (# rightField #) ->
          case rest of
            -- The comparison of the last field is a tail call.
            OrdEnd -> compare (leftField :: field) rightField
            _ ->
              case compare (leftField :: field) rightField of
                EQ -> compareFields rest (index +# 1#) left right
                different -> different

-- | The output of one constructor. A field has its precedence.
data ShowPieces
  = ShowEnd
  | ShowText Addr# ShowPieces
  | forall a. (Show a) => ShowField Int# ShowPieces

-- | All the constructors. 'ShowConstructor' has the precedence from which
-- the output needs parentheses. 'ShowName' is a constructor without fields.
data ShowTable
  = ShowNone
  | ShowName Int# Addr# ShowTable ShowTable
  | ShowConstructor Int# Int# ShowPieces ShowTable ShowTable

-- | Show one value.
showsPrecByTable :: ShowTable -> Int -> a -> ShowS
showsPrecByTable table precedence value =
  showConstructor table (dataToTagLarge# value) precedence value

showConstructor :: ShowTable -> Int# -> Int -> a -> ShowS
showConstructor ShowNone _ _ _ = \suffix -> suffix
showConstructor (ShowName key name lower higher) index precedence value =
  case index <# key of
    0# ->
      case key <# index of
        0# -> unpackAppendCString# name
        _ -> showConstructor higher index precedence value
    _ -> showConstructor lower index precedence value
showConstructor (ShowConstructor key limit pieces lower higher) index precedence value =
  case index <# key of
    0# ->
      case key <# index of
        0# -> showPieces limit pieces precedence value
        _ -> showConstructor higher index precedence value
    _ -> showConstructor lower index precedence value

-- | The output of one constructor. 'ShowOutput' has the precedence from
-- which the output needs parentheses.
data ShowOutput
  = ShowOnlyName Addr#
  | ShowOutput Int# ShowPieces

-- | Show one value. The function gives the output for the constructor
-- index.
showsPrecByOutput :: (Int# -> ShowOutput) -> Int -> a -> ShowS
showsPrecByOutput output precedence value =
  case dataToTagLarge# value of
    index ->
      case output index of
        ShowOnlyName name -> unpackAppendCString# name
        ShowOutput limit pieces -> showPieces limit pieces precedence value

showPieces :: Int# -> ShowPieces -> Int -> a -> ShowS
showPieces limit pieces precedence value = \suffix ->
  case precedence of
    I# context ->
      case context <# limit of
        0# ->
          case linkPieces pieces 0# value (C# ')'# : suffix) of
            (# output #) -> C# '('# : output
        _ ->
          case linkPieces pieces 0# value suffix of
            (# output #) -> output

-- | The output of the pieces in front of a string. The unboxed tuple gives
-- a lazy string. The output of each piece refers only to its field and to
-- the output of the next piece. Thus the collector can free a field when
-- the program used its output.
linkPieces :: ShowPieces -> Int# -> a -> String -> (# String #)
linkPieces ShowEnd _ _ suffix = (# suffix #)
linkPieces (ShowText text rest) index value suffix =
  case linkPieces rest index value suffix of
    (# next #) -> (# unpackAppendCString# text next #)
linkPieces (ShowField @field precedence rest) index value suffix =
  case aihcDataField# value index of
    (# content #) ->
      case linkPieces rest (index +# 1#) value suffix of
        (# next #) -> (# showsPrec (I# precedence) (content :: field) next #)
