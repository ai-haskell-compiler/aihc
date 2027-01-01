{-# LANGUAGE OverloadedStrings #-}

-- | The derived methods that read the fields of a constructor from a
-- table.
module Aihc.Tc.Deriving.Generate.Table
  ( tableConstructors,
    eqTableItems,
    ordTableItems,
    showTableItems,
    unliftedFieldOperators,
    showParts,
  )
where

import Aihc.Resolve (OperatorFixity (..), ResolutionNamespace (..))
import Aihc.Tc.Annotations (TcDerivingContext (..), TcDerivingPlan (..))
import Aihc.Tc.Deriving.Generate.Syntax
  ( Gen (..),
    applyN,
    at,
    atPattern,
    caseOf,
    fieldLabelText,
    freshLocal,
    infixConstructorText,
    intHashLiteral,
    intHashPattern,
    lambda,
    localExpr,
    methodBind,
    prefixConstructorText,
    referenceExpr,
    referenceSyntax,
    simpleMatch,
    surfaceType,
  )
import Aihc.Tc.Deriving.References
import Aihc.Tc.Env (DataConFieldInfo (..), DataConInfo (..), DataConSourceForm (..), DataTypeInfo (..), TyConFlavor (..), repHasUnpack)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax (Expr (..), InstanceDeclItem (..), Pattern (..), Type (..))
import Aihc.Tc.Types
import Control.Monad (forM, guard)
import Data.Char (isAscii)
import Data.Foldable (find)
import Data.List qualified as List
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- * Tables

-- | The constructors of a datatype with the types of their fields as source
-- syntax, if the instance uses "GHC.Prim.Deriving". The selector gives the
-- limit of the class. See 'DerivingTables'.
--
-- The library functions read a field by its position. Thus each field is
-- one boxed word of the constructor, and a constructor has no evidence.
tableConstructors :: Gen -> (DerivingTables -> Maybe Int) -> [(DataConInfo, [TcType])] -> Maybe [(DataConInfo, [Type])]
tableConstructors gen select constructors = do
  limit <- select (genTables gen)
  guard (sum [length fieldTypes * length fieldTypes | (_, fieldTypes) <- constructors] >= limit)
  guard (not (null constructors))
  dataType <- tcDerivingDataType (genPlan gen)
  guard (dtiFlavor dataType /= NewtypeTyCon)
  forM constructors $ \(constructor, fieldTypes) -> do
    guard (null (dciExTyVars constructor) && null (dciTheta constructor))
    guard (not (any (repHasUnpack . dcfiRep) (dciFields constructor)))
    -- A primitive string literal holds bytes, thus the names are ASCII.
    guard (T.all isAscii (T.concat (dciName constructor : mapMaybe dcfiLabel (dciFields constructor))))
    surfaceTypes <- forM fieldTypes $ \fieldType -> do
      guard (isNothing (unliftedFieldOperators gen fieldType))
      guard (not (losesKindArguments fieldType))
      surfaceType (genSpan gen) fieldType
    pure (constructor, surfaceTypes)

-- | Whether a type has a kind argument, which its source syntax loses.
-- 'surfaceType' writes the type @W ('M \@Bool b)@ of a field as @W ('M b)@,
-- and the check of the generated method then finds a different kind. The
-- methods without a table get the type from the pattern, thus they do not
-- write it.
losesKindArguments :: TcType -> Bool
losesKindArguments ty =
  case ty of
    -- The first element gives the kind of the empty list at the end.
    TcTyConApp cons _ [element, TcKindedTyCon nil _]
      | isWiredData cons ":", isWiredData nil "[]" -> losesKindArguments element
    TcKindedTyCon {} -> True
    TcTyConApp _ kindArguments arguments -> not (null kindArguments) || any losesKindArguments arguments
    TcAppTy function argument -> losesKindArguments function || losesKindArguments argument
    TcFunTy argument result -> losesKindArguments argument || losesKindArguments result
    _ -> False
  where
    isWiredData tyCon name =
      tyConName tyCon == name
        && tyConNamespace tyCon == ResolutionNamespaceTerm
        && not (tyConKeepsKindArguments tyCon)

-- | Whether all uses of the instance share one table. An instance with a
-- context makes a value again for each dictionary of the context.
sharesTable :: Gen -> Bool
sharesTable gen =
  case tcDerivingContext (genPlan gen) of
    TcDerivingExplicitContext [] -> True
    _ -> False

-- | A name of "GHC.Prim.Deriving", applied to arguments.
tableApp :: Gen -> (TableReferences -> DerivingReference) -> [Expr] -> Expr
tableApp gen select = applyN gen (referenceExpr gen (select . derivingTables))

-- | A binary search tree of the entries, which are in the order of their
-- keys.
tableTree :: Expr -> (entry -> Expr -> Expr -> Expr) -> [entry] -> Expr
tableTree empty branch = go
  where
    go entries =
      case splitAt (length entries `div` 2) entries of
        (lower, entry : higher) -> branch entry (go lower) (go higher)
        _ -> empty

-- | A function from the constructor index. The last expression is the
-- result for each index without an entry.
indexFunction :: Gen -> [(Integer, Expr)] -> Maybe Expr -> TcM Expr
indexFunction gen entries other = do
  index <- freshLocal gen "i"
  let alternatives =
        case (other, reverse entries) of
          (Nothing, (_, final) : earlier) -> map literal (reverse earlier) <> [(atPattern gen PWildcard, final)]
          _ -> map literal entries <> [(atPattern gen PWildcard, result) | Just result <- [other]]
      literal (key, result) = (intHashPattern gen key, result)
  pure (lambda gen index (caseOf gen (localExpr gen index) alternatives))

-- | The names of "GHC.Prim.Deriving" that a derived @Eq@ or @Ord@ uses.
data FieldTable = FieldTable
  { fieldTableNone :: TableReferences -> DerivingReference,
    fieldTableNode :: TableReferences -> DerivingReference,
    fieldTableEnd :: TableReferences -> DerivingReference,
    fieldTableField :: TableReferences -> DerivingReference,
    fieldTableByIndex :: TableReferences -> DerivingReference,
    fieldTableByTable :: TableReferences -> DerivingReference,
    fieldTableByFields :: TableReferences -> DerivingReference
  }

-- | The method of a derived @Eq@ or @Ord@. The entries are the constructors
-- with fields.
fieldTableMethod :: Gen -> FieldTable -> [(DataConInfo, [Type])] -> TcM Expr
fieldTableMethod gen names constructors
  | null entries = pure (tableApp gen (fieldTableByIndex names) [])
  | sharesTable gen = pure (tableApp gen (fieldTableByTable names) [tableTree (tableApp gen (fieldTableNone names) []) branch entries])
  | otherwise = do
      function <- indexFunction gen entries (if length entries == length constructors then Nothing else Just end)
      pure (tableApp gen (fieldTableByFields names) [function])
  where
    entries = [(index, foldr fieldEntry end fieldTypes) | (index, (_, fieldTypes)) <- zip [0 ..] constructors, not (null fieldTypes)]
    end = tableApp gen (fieldTableEnd names) []
    branch (index, fields) lower higher = tableApp gen (fieldTableNode names) [intHashLiteral gen index, fields, lower, higher]
    fieldEntry fieldType rest = applyN gen (at gen (ETypeApp (tableApp gen (fieldTableField names) []) fieldType)) [rest]

eqTableItems :: Gen -> [(DataConInfo, [Type])] -> TcM [InstanceDeclItem]
eqTableItems gen constructors = do
  body <- fieldTableMethod gen (FieldTable tableEqNone tableEqConstructor tableEqEnd tableEqField tableEqByIndex tableEqByTable tableEqByFields) constructors
  pure [methodBind gen "==" [simpleMatch gen [] body]]

ordTableItems :: Gen -> [(DataConInfo, [Type])] -> TcM [InstanceDeclItem]
ordTableItems gen constructors = do
  body <- fieldTableMethod gen (FieldTable tableOrdNone tableOrdConstructor tableOrdEnd tableOrdField tableCompareByIndex tableCompareByTable tableCompareByFields) constructors
  pure [methodBind gen "compare" [simpleMatch gen [] body]]

showTableItems :: Gen -> [(DataConInfo, [Type])] -> TcM [InstanceDeclItem]
showTableItems gen constructors = do
  body <-
    if sharesTable gen
      then pure (tableApp gen tableShowsPrecByTable [tableTree (tableApp gen tableShowNone []) branch entries])
      else (\function -> tableApp gen tableShowsPrecByOutput [function]) <$> indexFunction gen [(index, output entry) | (index, entry) <- entries] Nothing
  pure [methodBind gen "showsPrec" [simpleMatch gen [] body]]
  where
    entries = zip [0 ..] constructors
    output (constructor, fieldTypes)
      | null fieldTypes = tableApp gen tableShowOnlyName [text (prefixConstructorText constructor)]
      | otherwise = tableApp gen tableShowOutput (constructorOutput constructor fieldTypes)
    branch (index, (constructor, fieldTypes)) lower higher
      | null fieldTypes = tableApp gen tableShowName [intHashLiteral gen index, text (prefixConstructorText constructor), lower, higher]
      | otherwise = tableApp gen tableShowConstructor ([intHashLiteral gen index] <> constructorOutput constructor fieldTypes <> [lower, higher])
    constructorOutput constructor fieldTypes =
      let (precedence, parts) = showParts constructor fieldTypes
       in [intHashLiteral gen precedence, foldr piece (tableApp gen tableShowEnd []) parts]
    piece part rest =
      case part of
        Left value -> tableApp gen tableShowText [text value, rest]
        Right (precedence, fieldType) -> applyN gen (at gen (ETypeApp (tableApp gen tableShowField []) fieldType)) [intHashLiteral gen precedence, rest]
    text value = at gen (EStringHash Nothing (referenceSyntax gen (tableAddr . derivingTables)) value (T.pack (show (T.unpack value)) <> "#"))

-- | The primitive comparison operators of an unlifted field type, or
-- 'Nothing' for a field whose class instance compares it.
unliftedFieldOperators :: Gen -> TcType -> Maybe UnliftedFieldReferences
unliftedFieldOperators gen fieldType =
  case fieldType of
    TcTyCon tyCon [] ->
      snd <$> find ((== (tyConPackageId tyCon, tyConModuleName tyCon, tyConName tyCon)) . fst) (genUnliftedFields gen)
    _ -> Nothing

-- | The precedence from which the output of a constructor with fields needs
-- parentheses, and the parts of the output: a text, or a field with the
-- precedence of its context.
showParts :: DataConInfo -> [field] -> (Integer, [Either Text (Integer, field)])
showParts constructor fields =
  case dciSourceForm constructor of
    RecordDataCon ->
      ( 11,
        Left (prefixConstructorText constructor <> " {")
          : concat
            [ [Left (separator <> fieldLabelText label <> " = "), Right (0, field)]
            | (index, (label, field)) <- zip [0 :: Int ..] (zip (map dcfiLabel (dciFields constructor)) fields),
              let separator = if index == 0 then "" else ", "
            ]
            <> [Left "}"]
      )
    InfixDataCon fixity
      | [left, right] <- fields ->
          -- The two fields have the same context, whatever the
          -- associativity is, as in the Haskell 2010 report.
          let context = toInteger (operatorFixityPrecedence fixity) + 1
           in ( context,
                [Right (context, left), Left (" " <> infixConstructorText constructor <> " "), Right (context, right)]
              )
    _ ->
      ( 11,
        Left (prefixConstructorText constructor <> " ") : List.intersperse (Left " ") [Right (11, field) | field <- fields]
      )
