{-# LANGUAGE OverloadedStrings #-}

-- | Record syntax support. The type checker expands record construction,
-- record update, and record patterns into positional constructor syntax
-- before it checks them. GHC does the same expansion in its type checker.
--
-- The head of the syntax is a data constructor or a record pattern
-- synonym. Both expand the same way, because a bidirectional pattern
-- synonym binds its builder under its own name and matches through a
-- constructor pattern, so only the field order differs.
module Aihc.Tc.Generate.Record
  ( lookupRecordHead,
    orderRecordFields,
    recordUpdateHeads,
    synthesizedRecordLocal,
    recordFieldLabel,
    recordHeadNameSyntax,
  )
where

import Aihc.Resolve (Entity (..), GlobalName (..), Identifier (..), ResolutionNamespace (..), Resolved (..), fieldOnlyName, fieldSelectorName, globalTerm)
import Aihc.Tc.Env (DataConFieldInfo (..), DataConInfo (..), DataFamilyInstanceInfo (..), DataTypeInfo (..), RecordHead (..), TyConFlavor (..), dataConRecordHead, patSynRecordHead)
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( noSourceSpan, Name (..),
    NameType (..),
    RecordField (..),
    ResolutionResult (..),
    SourceSpan,
    UnqualifiedName (..),
    nameText,
    resolvedNameEntity,
  )
import Aihc.Tc.Types
import Control.Monad (zipWithM)
import Data.List (nub, nubBy)
import Data.Maybe (catMaybes, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | The field label of a record field occurrence. A qualifier such as
-- @IO.bufR@ names the module, not the label.
recordFieldLabel :: RecordField a -> Text
recordFieldLabel = nameText . recordFieldName

-- | The head of a resolved record occurrence. A data constructor comes
-- first: a pattern synonym never shares a name with one in scope.
lookupRecordHead :: Name -> TcM RecordHead
lookupRecordHead conSyntax = do
  target <- resolvedTermTarget conSyntax
  case target of
    EntityGlobal global -> do
      let conName = globalNameText global
          origin = globalNameModuleIdentity global
      -- A constructor is in a data type of its own module.
      dataTypes <- getModuleDataTypes (globalNameModule global, globalNamePackage global)
      familyInstances <- getDataFamilyInstances
      let matches =
            [ con
            | con <- concatMap dtiConstructors dataTypes <> concatMap dfiiConstructors familyInstances,
              dciName con == conName,
              dciOrigin con == origin
            ]
      case matches of
        con : _ -> pure (dataConRecordHead con)
        [] -> do
          mPatSyn <- lookupPatSynTarget target
          case mPatSyn of
            Just info -> pure (patSynRecordHead info)
            Nothing -> abortTc ("record constructor missing from type environment: " <> show conName <> " resolved as " <> show target)
    _ -> abortTc ("record constructor is not a top-level name: " <> show (nameText conSyntax) <> " resolved as " <> show target)

-- | Put the record fields of one occurrence in declaration order. A field
-- that the occurrence does not name gets the default value, which is told
-- the label it stands for and whether the field is strict.
orderRecordFields :: Maybe SourceSpan -> RecordHead -> [RecordField a] -> (Maybe Text -> Bool -> TcM a) -> TcM [a]
orderRecordFields sp head' fields defaultValue = do
  let declared = rhFields head'
      labels = catMaybes declared
      unknown = filter (`notElem` labels) (map recordFieldLabel fields)
      duplicates = duplicateLabels (map recordFieldLabel fields)
  case unknown of
    label : _ ->
      abortTc (T.unpack (rhName head') <> " has no field named " <> show label <> " at " <> show sp)
    [] -> pure ()
  case duplicates of
    label : _ ->
      abortTc ("record field " <> show label <> " occurs more than once at " <> show sp)
    [] -> pure ()
  zipWithM pick declared (rhStrictFields head' <> repeat False)
  where
    pick label strict =
      case [recordFieldValue occurrence | occurrence <- fields, Just (recordFieldLabel occurrence) == label] of
        value : _ -> pure value
        [] -> defaultValue label strict

duplicateLabels :: [Text] -> [Text]
duplicateLabels labels = nub [label | (index, label) <- zip [0 :: Int ..] labels, label `elem` take index labels]

-- | The heads that a record update can rebuild. The data type comes from
-- the scrutinee type when it is known, and otherwise from the field
-- labels. Each head in the result has every updated field. A record
-- pattern synonym is the head when no data constructor owns the labels:
-- its fields do not belong to the scrutinee's own data type, so the
-- scrutinee type cannot select it. A data constructor head comes with its
-- constructor information.
recordUpdateHeads :: Maybe SourceSpan -> Maybe TcType -> [RecordField a] -> TcM [(RecordHead, Maybe DataConInfo)]
recordUpdateHeads sp scrutineeType fields = do
  -- A selector and the constructors of its data type are in one module. Thus
  -- one selector gives the only module to read.
  ordinaryTypes <-
    case selectors of
      (_, TcModuleIdentity packageId moduleName', _) : _ -> getModuleDataTypes (moduleName', packageId)
      [] -> getDataTypes
  familyInstances <- getDataFamilyInstances
  kinds <- getKinds
  let familyTypes =
        [ DataTypeInfo (dfiiFamilyName info) (dfiiRepresentationTyCon info) (dfiiTyVars info) (typeKind kinds) DataTyCon (dfiiConstructors info) [] Nothing False
        | info <- familyInstances
        ]
      dataTypes = ordinaryTypes <> familyTypes
  -- The declarations of the module and the facts of the imports can each
  -- give the same data type. One data type is one candidate.
  let byLabel = nubBy (\left right -> dtiTyCon left == dtiTyCon right) (filter (\dataType -> any hasAllLabels (dtiConstructors dataType) && ownsSelectors dataType) dataTypes)
  candidates <-
    case scrutineeType of
      Just (TcTyCon tyCon _) -> do
        maybeDataType <- lookupDataType tyCon
        pure (maybe byLabel (filter (any hasAllLabels . dtiConstructors) . pure) maybeDataType)
      _ -> pure byLabel
  case candidates of
    [dataType] ->
      pure [(dataConRecordHead con, Just con) | con <- dtiConstructors dataType, hasAllLabels con]
    [] -> do
      patSyns <- filter hasAllFields <$> recordPatSynHeads
      case patSyns of
        [head'] -> pure [(head', Nothing)]
        [] -> abortTc ("no record type has the fields " <> show labels <> " at " <> show sp)
        _ -> abortTc ("record update with the fields " <> show labels <> " is ambiguous between the pattern synonyms " <> show (map rhName patSyns) <> " at " <> show sp)
    _ -> abortTc ("record update with the fields " <> show labels <> " is ambiguous between " <> show (map dtiName candidates) <> " at " <> show sp)
  where
    labels = map recordFieldLabel fields
    -- The resolver resolves each label of a record update to its field
    -- selector. The data type that declares the selector is the only
    -- candidate, which separates two data types that share a field name. A
    -- label without a resolution, for example one that names a local binder
    -- of the same name, gives no selector and then the label alone selects.
    --
    -- Two data types of one module can share a field name. The selector
    -- of each then has a name from 'fieldSelectorName' or 'fieldOnlyName'
    -- and the first constructor of its declaration. A qualifier can select
    -- one of them, as @A.x@ after @import T qualified as A (A (..))@. Thus
    -- the name of the selector also selects the data type.
    selectors =
      [ (label, globalNameModuleIdentity global, globalNameText global)
      | field <- fields,
        let label = recordFieldLabel field,
        Just (EntityGlobal global) <- [resolvedNameEntity (recordFieldName field)]
      ]
    ownsSelectors dataType =
      all
        ( \(label, origin, selector) ->
            any ((origin ==) . dciOrigin) (dtiConstructors dataType)
              && selector `elem` (label : concat [[fieldSelectorName label (dciName first), fieldOnlyName label (dciName first)] | first <- take 1 (dtiConstructors dataType)])
        )
        selectors
    hasAllLabels con =
      all (`elem` mapMaybe dcfiLabel (dciFields con)) labels
    hasAllFields head' =
      all ((`elem` rhFields head') . Just) labels

-- | A local binder that the type checker makes for a record expansion. The
-- negative unique does not collide with a resolver local or with the fixed
-- binders of a pattern synonym expansion.
synthesizedRecordLocal :: Text -> TcM UnqualifiedName
synthesizedRecordLocal text = do
  Unique key <- freshUnique
  let unique = negate (1000 + key)
  pure
    ( UnqualifiedName
        NameVarId
        text
        noSourceSpan
        (Just (ResolutionOk (Resolved Nothing (IdentifierNamed text) ResolutionNamespaceTerm (EntityLocal (LocalId unique)))))
        Nothing
    )

-- | A resolved occurrence of a record head. The pattern and the expression
-- of a record update expansion use it.
recordHeadNameSyntax :: RecordHead -> Name
recordHeadNameSyntax head' =
  Name (Just moduleName') nameType' text noSourceSpan (Just (ResolutionOk (Resolved Nothing (IdentifierNamed text) ResolutionNamespaceTerm (globalTerm packageId moduleName' text)))) Nothing Nothing
  where
    TcModuleIdentity packageId moduleName' = rhOrigin head'
    text = rhName head'
    nameType' =
      case T.uncons text of
        Just (first, _) | first == ':' -> NameConSym
        _ -> NameConId
