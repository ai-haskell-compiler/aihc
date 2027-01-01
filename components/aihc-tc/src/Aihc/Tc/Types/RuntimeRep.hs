{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | The patterns that recognise a kind or a runtime representation.
module Aihc.Tc.Types.RuntimeRep
  ( pattern KTYPE,
    pattern KConstraint,
    pattern KRuntimeRep,
    pattern KLevity,
    pattern KVecCount,
    pattern KVecElem,
    pattern KType,
    pattern KFun,
    pattern KMeta,
    pattern BoxedRep,
    pattern TupleRep,
    pattern SumRep,
    pattern VecRep,
    pattern Lifted,
    pattern Unlifted,
    pattern IntRep,
    pattern Int8Rep,
    pattern Int16Rep,
    pattern Int32Rep,
    pattern Int64Rep,
    pattern WordRep,
    pattern Word8Rep,
    pattern Word16Rep,
    pattern Word32Rep,
    pattern Word64Rep,
    pattern AddrRep,
    pattern FloatRep,
    pattern DoubleRep,
    matchesLiftedRuntimeRep,
    runtimeRepFromKind,
    isFixedRuntimeRep,
  )
where

import Aihc.Resolve (ResolutionNamespace (..))
import Aihc.Tc.Types.Core (TcType (..), TyCon (..), Unique (..), tyConModuleName, tyConNamespace)
import Data.Text (Text)

-- The kind patterns recognise a kind by its namespace and its name, so
-- that a kind built here and a kind resolved from an interface match each
-- other. They only match: a kind is built from a 'TcKinds'.
pattern KTYPE :: TcType -> TcType
pattern KTYPE representation <- (matchTYPEKind -> Just representation)

pattern KConstraint, KRuntimeRep, KLevity, KVecCount, KVecElem, KType :: TcType
pattern KConstraint <- (matchesNullary ResolutionNamespaceType "Constraint" -> True)
pattern KRuntimeRep <- (matchesNullary ResolutionNamespaceType "RuntimeRep" -> True)
pattern KLevity <- (matchesNullary ResolutionNamespaceType "Levity" -> True)
pattern KVecCount <- (matchesNullary ResolutionNamespaceType "VecCount" -> True)
pattern KVecElem <- (matchesNullary ResolutionNamespaceType "VecElem" -> True)
pattern KType <- (matchesLiftedTypeKind -> True)

pattern KFun :: TcType -> TcType -> TcType
pattern KFun argument result = TcFunTy argument result

pattern KMeta :: Unique -> TcType
pattern KMeta unique = TcMetaTv unique

pattern BoxedRep :: TcType -> TcType
pattern BoxedRep levity <- (matchUnaryRep "BoxedRep" -> Just levity)

pattern TupleRep :: [TcType] -> TcType
pattern TupleRep fields <- (matchListRep "TupleRep" -> Just fields)

pattern SumRep :: [TcType] -> TcType
pattern SumRep fields <- (matchListRep "SumRep" -> Just fields)

pattern VecRep :: TcType -> TcType -> TcType
pattern VecRep count element <- (matchBinaryRep "VecRep" -> Just (count, element))

pattern Lifted, Unlifted :: TcType
pattern Lifted <- (matchesNullary ResolutionNamespaceTerm "Lifted" -> True)
pattern Unlifted <- (matchesNullary ResolutionNamespaceTerm "Unlifted" -> True)

pattern IntRep, Int8Rep, Int16Rep, Int32Rep, Int64Rep :: TcType

pattern WordRep, Word8Rep, Word16Rep, Word32Rep, Word64Rep :: TcType

pattern AddrRep, FloatRep, DoubleRep :: TcType

pattern IntRep <- (matchesNullary ResolutionNamespaceTerm "IntRep" -> True)

pattern Int8Rep <- (matchesNullary ResolutionNamespaceTerm "Int8Rep" -> True)

pattern Int16Rep <- (matchesNullary ResolutionNamespaceTerm "Int16Rep" -> True)

pattern Int32Rep <- (matchesNullary ResolutionNamespaceTerm "Int32Rep" -> True)

pattern Int64Rep <- (matchesNullary ResolutionNamespaceTerm "Int64Rep" -> True)

pattern WordRep <- (matchesNullary ResolutionNamespaceTerm "WordRep" -> True)

pattern Word8Rep <- (matchesNullary ResolutionNamespaceTerm "Word8Rep" -> True)

pattern Word16Rep <- (matchesNullary ResolutionNamespaceTerm "Word16Rep" -> True)

pattern Word32Rep <- (matchesNullary ResolutionNamespaceTerm "Word32Rep" -> True)

pattern Word64Rep <- (matchesNullary ResolutionNamespaceTerm "Word64Rep" -> True)

pattern AddrRep <- (matchesNullary ResolutionNamespaceTerm "AddrRep" -> True)

pattern FloatRep <- (matchesNullary ResolutionNamespaceTerm "FloatRep" -> True)

pattern DoubleRep <- (matchesNullary ResolutionNamespaceTerm "DoubleRep" -> True)

matchTYPEKind :: TcType -> Maybe TcType
matchTYPEKind kind =
  case kind of
    TcTyCon tyCon [representation]
      | tyConName tyCon == "TYPE" -> Just representation
    _ -> Nothing

matchesLiftedTypeKind :: TcType -> Bool
matchesLiftedTypeKind = maybe False matchesLiftedRuntimeRep . matchTYPEKind

matchesLiftedRuntimeRep :: TcType -> Bool
matchesLiftedRuntimeRep representation =
  case representation of
    TcTyCon boxed [TcTyCon levity []] ->
      tyConNamespace boxed == ResolutionNamespaceTerm
        && tyConName boxed == "BoxedRep"
        && tyConNamespace levity == ResolutionNamespaceTerm
        && tyConName levity == "Lifted"
    _ -> False

matchUnaryRep :: Text -> TcType -> Maybe TcType
matchUnaryRep expected (TcTyCon tyCon [argument])
  | tyConNamespace tyCon == ResolutionNamespaceTerm,
    tyConName tyCon == expected =
      Just argument
matchUnaryRep _ _ = Nothing

matchBinaryRep :: Text -> TcType -> Maybe (TcType, TcType)
matchBinaryRep expected (TcTyCon tyCon [left, right])
  | tyConNamespace tyCon == ResolutionNamespaceTerm,
    tyConName tyCon == expected =
      Just (left, right)
matchBinaryRep _ _ = Nothing

matchListRep :: Text -> TcType -> Maybe [TcType]
matchListRep expected (TcTyCon tyCon [listType])
  | tyConNamespace tyCon == ResolutionNamespaceTerm,
    tyConName tyCon == expected =
      decodeDataConstructorList listType
matchListRep _ _ = Nothing

decodeDataConstructorList :: TcType -> Maybe [TcType]
decodeDataConstructorList ty =
  case ty of
    TcTyCon tyCon []
      | isNil tyCon -> Just []
    -- The empty list can keep its element kind as a kind argument.
    TcKindedTyCon tyCon _
      | isNil tyCon -> Just []
    TcTyCon tyCon [field, rest]
      | tyConNamespace tyCon == ResolutionNamespaceTerm,
        tyConName tyCon == ":" ->
          (field :) <$> decodeDataConstructorList rest
    _ -> Nothing
  where
    isNil tyCon = tyConNamespace tyCon == ResolutionNamespaceTerm && tyConName tyCon == "[]"

-- The kind vocabulary is declared in GHC.Types. A type of another module
-- can have the same name, such as a user type @Constraint@, and it is not
-- a kind.
matchesNullary :: ResolutionNamespace -> Text -> TcType -> Bool
matchesNullary namespace expected (TcTyCon tyCon []) =
  tyConNamespace tyCon == namespace && tyConName tyCon == expected && tyConModuleName tyCon == "GHC.Types"
matchesNullary _ _ _ = False

runtimeRepFromKind :: TcType -> Either String TcType
runtimeRepFromKind kind =
  case kind of
    TcTyCon tyCon [representation]
      | tyConName tyCon == "TYPE" -> Right representation
    _ -> Left ("type does not have a runtime representation: " <> show kind)

-- | Test whether a runtime representation has a fixed machine layout.
isFixedRuntimeRep :: TcType -> Bool
isFixedRuntimeRep representation =
  case representation of
    BoxedRep levity -> promotedConstructorIsOneOf ["Lifted", "Unlifted"] levity
    TupleRep fields -> all isFixedRuntimeRep fields
    SumRep fields -> all isFixedRuntimeRep fields
    VecRep count element ->
      promotedConstructorIsOneOf ["Vec2", "Vec4", "Vec8", "Vec16", "Vec32", "Vec64"] count
        && promotedConstructorIsOneOf
          [ "Int8ElemRep",
            "Int16ElemRep",
            "Int32ElemRep",
            "Int64ElemRep",
            "Word8ElemRep",
            "Word16ElemRep",
            "Word32ElemRep",
            "Word64ElemRep",
            "FloatElemRep",
            "DoubleElemRep"
          ]
          element
    IntRep -> True
    Int8Rep -> True
    Int16Rep -> True
    Int32Rep -> True
    Int64Rep -> True
    WordRep -> True
    Word8Rep -> True
    Word16Rep -> True
    Word32Rep -> True
    Word64Rep -> True
    AddrRep -> True
    FloatRep -> True
    DoubleRep -> True
    _ -> False
  where
    -- The representation matchers this function is built from compare a
    -- namespace and a name. Recognise a promoted constructor the same way,
    -- so that the whole function reads one identity the same way.
    promotedConstructorIsOneOf names ty =
      case ty of
        TcTyCon tyCon [] ->
          tyConNamespace tyCon == ResolutionNamespaceTerm
            && tyConName tyCon `elem` names
        _ -> False
