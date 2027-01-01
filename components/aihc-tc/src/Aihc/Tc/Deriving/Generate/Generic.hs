{-# LANGUAGE OverloadedStrings #-}

-- | The derived methods and the representation types of Generic and
-- Generic1.
module Aihc.Tc.Deriving.Generate.Generic
  ( genericItems,
    GenericMode (..),
  )
where

import Aihc.Resolve (OperatorFixity (..), PackageId (..))
import Aihc.Tc.Annotations (TcDerivingPlan (..))
import Aihc.Tc.Deriving.Context (GenericField (..), generic1FieldShapes, stockFieldTypes)
import Aihc.Tc.Deriving.Generate.Header (datatypeKindVariables, genericKindBinders)
import Aihc.Tc.Deriving.Generate.Syntax
  ( Gen (..),
    applyN,
    applyTypes,
    atPattern,
    caseOf,
    constructorExpr,
    constructorPattern,
    fieldLocals,
    freshLocal,
    lambda,
    localExpr,
    methodBind,
    natLiteral,
    referenceExpr,
    referenceSyntax,
    simpleMatch,
    surfaceType,
    symbolLiteral,
    tyConNameSyntax,
  )
import Aihc.Tc.Deriving.References
import Aihc.Tc.Env
  ( AssociatedTypeInfo (..),
    ClassInfo (..),
    DataConFieldInfo (..),
    DataConFieldUnpack (..),
    DataConInfo (..),
    DataConSourceForm (..),
    DataTypeInfo (..),
    TyConFlavor (..),
    repHasUnpack,
  )
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( Expr (..),
    FixityAssoc (..),
    InstanceDeclItem (..),
    Match (..),
    Pattern (..),
    Type (..),
    TypeFamilyInst (..),
    TypeHeadForm (..),
    TypePromotion (..),
  )
import Aihc.Tc.Types
import Control.Monad (forM, zipWithM)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- * Generic

-- | The @Rep@ equation and the @from@ and @to@ bodies of a datatype.
--
-- The representation is the shape of the datatype spelled out as a type:
-- a balanced sum of its constructors, each a balanced product of its
-- fields, with a metadata node around the datatype, around every
-- constructor and around every field. @from@ and @to@ walk that shape.
--
-- The balance matches GHC's, so that a representation aihc derives and one
-- GHC derives are the same type rather than two spellings of one datatype.
--
-- A derived @Generic1@ instance has the same shape. Only the fields are
-- different: a field that uses the last parameter of the datatype is a
-- @Par1@, a @Rec1@ or a composition, and not a @Rec0@.
genericItems :: Gen -> GenericMode -> DataTypeInfo -> TcM (Maybe [InstanceDeclItem])
genericItems gen mode dataType =
  case genericFieldShapes mode plan of
    Left message -> failWith message
    Right fieldShapes -> do
      maybeRepTyCon <- genericRepTyCon gen
      let surfaceHeads = mapM (surfaceType (genSpan gen)) (tcDerivingHeadTypes plan)
          surfaceFields = mapM (mapM (genericFieldRep gen)) fieldShapes
      case (maybeRepTyCon, surfaceHeads, surfaceFields) of
        (Nothing, _, _) -> failWith ("stock " <> className <> " deriving requires the representation associated type of the class")
        (_, Nothing, _) -> failWith ("stock " <> className <> " deriving cannot express the datatype as source syntax")
        (_, _, Nothing) -> failWith ("stock " <> className <> " deriving cannot express a constructor field as source syntax")
        (Just repTyCon, Just headTypes, Just fieldSyntax) -> do
          let constructors =
                [ (constructor, zip (dciFields constructor) fields)
                | (constructor, fields) <- zip (dtiConstructors dataType) fieldSyntax
                ]
              -- A poly-kinded datatype names its kind variables in the
              -- equation, so that the equation does not fix them.
              equationBinders
                | null (datatypeKindVariables dataType) = []
                | otherwise = fromMaybe [] (genericKindBinders gen dataType)
              equation =
                InstanceItemTypeFamilyInst
                  ( TypeFamilyInst
                      equationBinders
                      TypeHeadPrefix
                      (applyTypes (TCon (tyConNameSyntax (genSpan gen) repTyCon) Unpromoted) headTypes)
                      (genericRepType gen dataType constructors)
                      Nothing
                  )
          fromMatches <-
            if null constructors
              then do
                -- An empty datatype has no constructor to match. As in GHC,
                -- @from@ takes its argument apart with an empty case.
                value <- freshLocal gen "x"
                pure [simpleMatch gen [atPattern gen (PVar value)] (applyN gen (genericExpr gen genericM1) [caseOf gen (localExpr gen value) []])]
              else genericFromMatches gen constructors
          toItem <- genericToItem gen (genericMethodName mode "to") constructors
          pure (Just [equation, methodBind gen (genericMethodName mode "from") fromMatches, toItem])
  where
    plan = genPlan gen
    className = T.unpack (tcDerivingClassName plan)
    failWith message = do
      emitError (genSpan gen) (OtherError message)
      pure Nothing

-- | Which of the two generic classes a plan derives.
data GenericMode
  = -- | @Generic@: every field is a @Rec0@.
    GenericMode
  | -- | @Generic1@: the representation is over the last parameter of the
    -- datatype, which the instance head leaves out.
    Generic1Mode
  deriving (Eq, Show)

-- | A method name of the class, @from@ or @from1@ for example.
genericMethodName :: GenericMode -> Text -> Text
genericMethodName mode name =
  case mode of
    GenericMode -> name
    Generic1Mode -> name <> "1"

-- | The fields of every constructor, as the representation sees them.
genericFieldShapes :: GenericMode -> TcDerivingPlan -> Either String [[GenericField]]
genericFieldShapes mode plan =
  case mode of
    GenericMode -> map (map GenericConstant) <$> stockFieldTypes plan
    Generic1Mode -> generic1FieldShapes plan

-- | One field of a representation: its type in the representation, and
-- the conversions of a field value to and from that type.
data GenericFieldRep = GenericFieldRep
  { genericFieldType :: !Type,
    genericFieldFrom :: !(Expr -> TcM Expr),
    genericFieldTo :: !(Expr -> TcM Expr)
  }

-- | The representation of one field, or 'Nothing' when a type in it has no
-- source syntax.
genericFieldRep :: Gen -> GenericField -> Maybe GenericFieldRep
genericFieldRep gen field =
  case field of
    GenericConstant ty -> do
      surface <- surfaceType (genSpan gen) ty
      pure (wrapped (TApp (genericType gen genericRec0Type) surface) genericK1 genericUnK1)
    GenericParameter -> pure (wrapped (genericType gen genericPar1Type) genericPar1 genericUnPar1)
    _ -> genericContainerRep gen field
  where
    wrapped ty wrap unwrap =
      GenericFieldRep
        { genericFieldType = ty,
          genericFieldFrom = \value -> pure (applyN gen (genericExpr gen wrap) [value]),
          genericFieldTo = \value -> pure (applyN gen (genericExpr gen unwrap) [value])
        }

-- | The representation of a field that is a type applied to a use of the
-- parameter.
genericContainerRep :: Gen -> GenericField -> Maybe GenericFieldRep
genericContainerRep gen field =
  case field of
    GenericApplied function -> do
      surface <- surfaceType (genSpan gen) function
      pure
        GenericFieldRep
          { genericFieldType = TApp (genericType gen genericRec1Type) surface,
            genericFieldFrom = \value -> pure (applyN gen (genericExpr gen genericRec1) [value]),
            genericFieldTo = \value -> pure (applyN gen (genericExpr gen genericUnRec1) [value])
          }
    GenericComposed function inner -> do
      surface <- surfaceType (genSpan gen) function
      innerRep <- genericContainerRep gen inner
      pure
        GenericFieldRep
          { genericFieldType = typeOperator gen genericCompType surface (genericFieldType innerRep),
            genericFieldFrom = \value -> do
              converted <- mapped (genericFieldFrom innerRep) value
              pure (applyN gen (genericExpr gen genericComp1) [converted]),
            genericFieldTo = \value ->
              mapped (genericFieldTo innerRep) (applyN gen (genericExpr gen genericUnComp1) [value])
          }
    _ -> Nothing
  where
    mapped convert value = do
      element <- freshLocal gen "y"
      body <- convert (localExpr gen element)
      pure (applyN gen (referenceExpr gen derivingFmap) [lambda gen element body, value])

-- | The @Rep@ family of the class being derived.
genericRepTyCon :: Gen -> TcM (Maybe TyCon)
genericRepTyCon gen = do
  info <- lookupClass (tcDerivingClassTyCon (genPlan gen))
  pure $ case info of
    Just classInfo
      | [associated] <- ciAssociatedTypes classInfo -> Just (atiTyCon associated)
    _ -> Nothing

-- | The representation type of a datatype whose constructors are paired
-- with their fields and the surface syntax of each field type.
genericRepType :: Gen -> DataTypeInfo -> [(DataConInfo, [(DataConFieldInfo, GenericFieldRep)])] -> Type
genericRepType gen dataType constructors =
  applyTypes (genericType gen genericD1Type) [genericMetaDataType gen dataType, sum']
  where
    -- A datatype without constructors would be V1. Stock deriving refuses
    -- one before reaching here, so the default only says what the shape is.
    sum' =
      maybe
        (genericType gen genericV1Type)
        (foldRepTree (typeOperator gen genericSumType) constructorType)
        (repTree constructors)
    constructorType (constructor, fields) =
      applyTypes (genericType gen genericC1Type) [genericMetaConsType gen constructor, product']
      where
        product' =
          maybe
            (genericType gen genericU1Type)
            (foldRepTree (typeOperator gen genericProductType) fieldType)
            (repTree fields)
    fieldType (field, fieldRep) =
      applyTypes
        (genericType gen genericS1Type)
        [genericMetaSelType gen field, genericFieldType fieldRep]

-- | @'MetaData' name module package isNewtype@. The package is the unit
-- that declares the datatype, as in GHC.
genericMetaDataType :: Gen -> DataTypeInfo -> Type
genericMetaDataType gen dataType =
  applyTypes
    (genericPromoted gen genericMetaData)
    [ symbolLiteral (dtiName dataType),
      symbolLiteral (tyConModuleName (dtiTyCon dataType)),
      symbolLiteral (packageIdText (tyConPackageId (dtiTyCon dataType))),
      promotedBool gen (dtiFlavor dataType == NewtypeTyCon)
    ]

-- | @'MetaCons' name fixity isRecord@.
genericMetaConsType :: Gen -> DataConInfo -> Type
genericMetaConsType gen constructor =
  applyTypes (genericPromoted gen genericMetaCons) [symbolLiteral (dciName constructor), fixity, promotedBool gen isRecord]
  where
    isRecord = dciSourceForm constructor == RecordDataCon
    fixity =
      case dciSourceForm constructor of
        InfixDataCon (OperatorFixity assoc precedence) ->
          applyTypes (genericPromoted gen genericInfixI) [genericPromoted gen (associativity assoc), natLiteral (toInteger precedence)]
        _ -> genericPromoted gen genericPrefixI
    associativity assoc =
      case assoc of
        Infix -> genericNotAssociative
        InfixL -> genericLeftAssociative
        InfixR -> genericRightAssociative

-- | @'MetaSel' label unpackedness strictness decided@. The label is
-- @'Just@ the field name of a record field and @'Nothing@ otherwise.
genericMetaSelType :: Gen -> DataConFieldInfo -> Type
genericMetaSelType gen field =
  applyTypes (genericPromoted gen genericMetaSel) [label, unpackedness, strictness, decided]
  where
    label =
      case dcfiLabel field of
        Just name -> TApp (TCon (referenceSyntax gen derivingJust) Promoted) (symbolLiteral name)
        Nothing -> TCon (referenceSyntax gen derivingNothing) Promoted
    unpackedness =
      genericPromoted gen $ case dcfiUnpack field of
        NoFieldUnpack -> genericNoSourceUnpackedness
        UnpackField -> genericSourceUnpack
        NoUnpackField -> genericSourceNoUnpack
    strictness
      | dcfiBang field = genericPromoted gen genericSourceStrict
      | dcfiLazy field = genericPromoted gen genericSourceLazy
      | otherwise = genericPromoted gen genericNoSourceStrictness
    -- DecidedUnpack records a real unpacked product. A pragma that stays
    -- one pointer is only strict.
    decided
      | repHasUnpack (dcfiRep field) = genericPromoted gen genericDecidedUnpack
      | dcfiStrict field = genericPromoted gen genericDecidedStrict
      | otherwise = genericPromoted gen genericDecidedLazy

-- | The number of constructors from which @from@ and @to@ use the erased
-- form of the representation.
--
-- In the typed form, each sum node has the type of its subtree, with the
-- metadata of each constructor and field below it. The type check, the
-- desugarer and the optimizer then walk each part of the representation
-- one time for each level of the sum, and more than one time in each pass.
-- An erased term does not name these types, so its size for a constructor
-- does not depend on the size of the representation.
--
-- The optimizer cannot match a constructor through the coercion of the
-- erased form. Thus a small datatype keeps the typed form, whose methods
-- the optimizer can copy to a use and reduce there.
genericErasedThreshold :: Int
genericErasedThreshold = 8

usesErasedForm :: [constructor] -> Bool
usesErasedForm constructors = length constructors >= genericErasedThreshold

-- | The @from@ equations of a datatype with constructors, one for each
-- constructor.
--
-- The erased form is one case below a coercion. The metadata nodes are
-- newtypes, so they have no runtime form, and the erased term leaves them
-- out. Each alternative gives a sum of its own type. A coercion gives all
-- alternatives one type that no other part fixes. The outer coercion is
-- the only part that names the representation.
genericFromMatches :: Gen -> [(DataConInfo, [(DataConFieldInfo, GenericFieldRep)])] -> TcM [Match]
genericFromMatches gen constructors
  | usesErasedForm constructors = do
      value <- freshLocal gen "x"
      alternatives <- forM (repTreePaths constructors) $ \((constructor, fieldReps), path) -> do
        (pattern', product') <- genericFromProduct gen id constructor fieldReps
        pure (pattern', coerced gen (foldr inject product' path))
      pure [simpleMatch gen [atPattern gen (PVar value)] (coerced gen (caseOf gen (localExpr gen value) alternatives))]
  | otherwise =
      forM (repTreePaths constructors) $ \((constructor, fieldReps), path) -> do
        (pattern', product') <- genericFromProduct gen metadata constructor fieldReps
        pure (simpleMatch gen [pattern'] (metadata (foldr inject (metadata product') path)))
  where
    inject side inner = applyN gen (referenceExpr gen (sideConstructor side)) [inner]
    metadata inner = applyN gen (genericExpr gen genericM1) [inner]

-- | @unsafeCoerce# value@, between a representation and its erased form.
-- The coercion evaluates the value.
coerced :: Gen -> Expr -> Expr
coerced gen value = applyN gen (referenceExpr gen derivingUnsafeCoerce) [value]

-- | The pattern of one constructor with its fields, and the product of the
-- fields. The function adds the metadata to each field.
genericFromProduct :: Gen -> (Expr -> Expr) -> DataConInfo -> [(DataConFieldInfo, GenericFieldRep)] -> TcM (Pattern, Expr)
genericFromProduct gen metadata constructor fieldReps = do
  fields <- fieldLocals gen "a" constructor
  fieldExprs <- zipWithM (\(_, fieldRep) field -> genericFieldFrom fieldRep (localExpr gen field)) fieldReps fields
  let product' =
        maybe
          (genericExpr gen genericU1)
          (foldRepTree (\left right -> applyN gen (genericExpr gen genericProduct) [left, right]) metadata)
          (repTree fieldExprs)
  pure (constructorPattern gen constructor (map Just fields), product')

-- | The @to@ equation: a tree of cases that follows the sum to the leaf of
-- each constructor, and a case there that takes the fields out of the
-- product. Each node of the sum has one case with two alternatives. One
-- nested sum pattern for each constructor would repeat the upper nodes of
-- the sum in each pattern.
--
-- The metadata nodes are stripped with @unM1@ rather than matched. A
-- pattern would be the shorter code, but the argument has the type family
-- @Rep (T a) x@ rather than a saturated application of the newtype, and
-- the desugarer reads the arguments of a newtype pattern's axiom off its
-- checked type.
--
-- The erased form has no metadata nodes. Each node of the sum coerces its
-- scrutinee, so that the type of the node does not have the types of the
-- nodes below it. A case evaluates its scrutinee, and thus the coercion
-- does not change the evaluation. A leaf without a case has no coercion.
genericToItem :: Gen -> Text -> [(DataConInfo, [(DataConFieldInfo, GenericFieldRep)])] -> TcM InstanceDeclItem
genericToItem gen methodName constructors = do
  representation <- freshLocal gen "r"
  body <-
    case repTree constructors of
      Nothing -> pure (caseOf gen (unwrap (localExpr gen representation)) [])
      Just tree -> node tree (unwrap (localExpr gen representation))
  pure (methodBind gen methodName [simpleMatch gen [atPattern gen (PVar representation)] body])
  where
    erased = usesErasedForm constructors
    unwrap expr
      | erased = expr
      | otherwise = applyN gen (genericExpr gen genericUnM1) [expr]
    untyped expr
      | erased = coerced gen expr
      | otherwise = expr
    node tree scrutinee =
      case tree of
        RepLeaf constructor -> leaf constructor scrutinee
        RepBranch left right -> do
          leftNode <- freshLocal gen "c"
          rightNode <- freshLocal gen "c"
          leftBody <- node left (localExpr gen leftNode)
          rightBody <- node right (localExpr gen rightNode)
          pure
            ( caseOf
                gen
                (untyped scrutinee)
                [ (sidePattern RepLeft leftNode, leftBody),
                  (sidePattern RepRight rightNode, rightBody)
                ]
            )
    sidePattern side local =
      atPattern gen (PCon (referenceSyntax gen (sideConstructor side)) [] [atPattern gen (PVar local)])
    leaf (constructor, fieldReps) scrutinee = do
      fields <- fieldLocals gen "a" constructor
      fieldValues <- zipWithM (\(_, fieldRep) local -> genericFieldTo fieldRep (unwrap (localExpr gen local))) fieldReps fields
      let fieldPattern =
            maybe
              (atPattern gen PWildcard)
              (foldRepTree pairPattern (atPattern gen . PVar))
              (repTree fields)
          pairPattern left right = atPattern gen (PCon (referenceSyntax gen (genericProduct . derivingGeneric)) [] [left, right])
      pure
        ( caseOf
            gen
            (unwrap scrutinee)
            [(fieldPattern, applyN gen (constructorExpr gen constructor) fieldValues)]
        )

sideConstructor :: RepSide -> (DerivingReferences -> DerivingReference)
sideConstructor side =
  case side of
    RepLeft -> genericL1 . derivingGeneric
    RepRight -> genericR1 . derivingGeneric

-- | Which half of a sum a leaf of the representation sits in.
data RepSide = RepLeft | RepRight
  deriving (Eq, Show)

-- | The balanced tree that a sum or a product of a representation takes.
data RepTree a
  = RepLeaf a
  | RepBranch (RepTree a) (RepTree a)

-- | The balanced tree of a list, or 'Nothing' when it is empty. The split
-- is GHC's, so a representation aihc derives has the shape GHC gives it.
repTree :: [a] -> Maybe (RepTree a)
repTree items = go (length items) items
  where
    go _ [] = Nothing
    go 1 (item : _) = Just (RepLeaf item)
    go count items' =
      let half = count `div` 2
          (left, right) = splitAt half items'
       in RepBranch <$> go half left <*> go (count - half) right

foldRepTree :: (b -> b -> b) -> (a -> b) -> RepTree a -> b
foldRepTree branch leaf tree =
  case tree of
    RepLeaf item -> leaf item
    RepBranch left right -> branch (foldRepTree branch leaf left) (foldRepTree branch leaf right)

-- | Each item of a list with the path to its leaf of the balanced tree.
repTreePaths :: [a] -> [(a, [RepSide])]
repTreePaths items =
  maybe [] go (repTree items)
  where
    go tree =
      case tree of
        RepLeaf item -> [(item, [])]
        RepBranch left right ->
          [(item, RepLeft : path) | (item, path) <- go left]
            <> [(item, RepRight : path) | (item, path) <- go right]

-- | A type of @GHC.Generics@, as source syntax.
genericType :: Gen -> (GenericReferences -> DerivingReference) -> Type
genericType gen select = TCon (referenceSyntax gen (select . derivingGeneric)) Unpromoted

-- | A type operator of @GHC.Generics@, as the prefix application it is
-- built up with.
typeOperator :: Gen -> (GenericReferences -> DerivingReference) -> Type -> Type -> Type
typeOperator gen select left right = applyTypes (genericType gen select) [left, right]

-- | A promoted constructor of @GHC.Generics@, as source syntax.
genericPromoted :: Gen -> (GenericReferences -> DerivingReference) -> Type
genericPromoted gen select = TCon (referenceSyntax gen (select . derivingGeneric)) Promoted

promotedBool :: Gen -> Bool -> Type
promotedBool gen value = TCon (referenceSyntax gen (if value then derivingTrue else derivingFalse)) Promoted

genericExpr :: Gen -> (GenericReferences -> DerivingReference) -> Expr
genericExpr gen select = referenceExpr gen (select . derivingGeneric)
