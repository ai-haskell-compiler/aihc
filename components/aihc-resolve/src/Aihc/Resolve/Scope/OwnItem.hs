
-- | The exports of a module that exports only names that it declares.
module Aihc.Resolve.Scope.OwnItem
  ( ownItems,
    isOwnSpelling,
  )
where

import Aihc.Parser.Syntax (ExportSpec (..), Module (..), Name (..))
import Aihc.Resolve.Scope.Member (isTermNamespace)
import Aihc.Resolve.Scope.ModuleExports (moduleKey)
import Aihc.Resolve.Scope.ModuleScopes (ModuleScopes (..))
import Aihc.Resolve.Scope.Names (Scope (..), emptyScope)
import Aihc.Resolve.Scope.SeparateMember (withPatternSynonymFields, withSeparatelyExportedFields)
import Aihc.Resolve.Types
import Control.Monad (foldM)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Text (Text)

-- | The terms, the types, the constructors and the record fields that some
-- items of an export list give, if each item names a declaration of the
-- module.
data OwnItems = OwnItems !(Map.Map Text Entity) !(Map.Map Text Entity) !(Map.Map Text [Text]) !(Map.Map Text [Text])

-- | Most modules export only names that they declare, and most modules
-- declare no class. Then one walk of the items gives the exports. The
-- result is the same as from 'exportItemScopes' and the steps after it.
-- The result is 'Nothing' if an item needs these steps.
ownItems :: ModuleScopes -> [ExportSpec] -> Maybe Scope
ownItems ModuleScopes {scopesModule = modu, scopesOwn = ownScope, scopesInCycle = inCycle, scopesPlainOwn = plainOwn} specs
  | plainOwn && not inCycle = ownItemsScope <$> foldM addOwnItem (OwnItems Map.empty Map.empty Map.empty Map.empty) specs
  | otherwise = Nothing
  where
    ownItemsScope (OwnItems terms types constructors recordFields)
      -- Each constructor with fields is in the exports with all its fields.
      | Map.size recordFields == Map.size (scopeRecordFields ownScope) = exported
      -- The items can give a field without its constructor.
      | otherwise = withPatternSynonymFields [(ownScope, terms)] (withSeparatelyExportedFields [(ownScope, types)] exported)
      where
        exported =
          emptyScope
            { scopeTerms = terms,
              scopeTypes = types,
              scopeConstructors = constructors,
              scopeRecordFields = recordFields,
              scopeFixities = fixitiesOf terms (scopeFixities ownScope),
              scopeTypeFixities = fixitiesOf types (scopeTypeFixities ownScope)
            }
    addOwnItem found spec =
      case spec of
        ExportSourceSpan _ inner -> addOwnItem found inner
        ExportVar _ _ name -> addOwnTerm found name
        ExportAbs _ (Just namespace) name
          | isTermNamespace namespace -> addOwnTerm found name
        ExportAbs _ _ name -> addOwnType found name
        ExportAll _ _ name -> addOwnType found name >>= (`addOwnConstructors` nameOccurrence name)
        _ -> Nothing
    addOwnTerm (OwnItems terms types constructors recordFields) name
      | isOwnSpelling modu name,
        Just entity <- Map.lookup (nameOccurrence name) (scopeTerms ownScope) =
          Just (OwnItems (Map.insert (nameOccurrence name) entity terms) types constructors recordFields)
      | otherwise = Nothing
    addOwnType (OwnItems terms types constructors recordFields) name
      | isOwnSpelling modu name,
        Just entity <- Map.lookup (nameOccurrence name) (scopeTypes ownScope) =
          Just (OwnItems terms (Map.insert (nameOccurrence name) entity types) constructors recordFields)
      | otherwise = Nothing
    addOwnConstructors found@(OwnItems terms types constructors recordFields) name =
      case Map.lookup name (scopeConstructors ownScope) of
        -- A type synonym has no constructors.
        Nothing -> Just found
        Just names
          | Map.member name constructors -> Nothing
          | otherwise ->
              Just (List.foldl' addOwnConstructor (OwnItems terms types (Map.insert name names constructors) recordFields) names)
    addOwnConstructor (OwnItems terms types constructors recordFields) constructor =
      case Map.lookup constructor (scopeRecordFields ownScope) of
        Nothing -> OwnItems (addMember terms constructor) types constructors recordFields
        Just labels -> OwnItems (List.foldl' addMember (addMember terms constructor) labels) types constructors (Map.insert constructor labels recordFields)
    addMember terms name = maybe terms (\entity -> Map.insert name entity terms) (Map.lookup name (scopeTerms ownScope))

-- | The fixities of the names in the map.
fixitiesOf :: Map.Map Text Entity -> Map.Map Text fixity -> Map.Map Text fixity
fixitiesOf names fixities
  | Map.null fixities = Map.empty
  | otherwise = Map.intersection fixities names

-- | Whether an item can name a declaration of the module.
isOwnSpelling :: Module -> Name -> Bool
isOwnSpelling modu name = maybe True (== moduleKey modu) (nameQualifier name)
