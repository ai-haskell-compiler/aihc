-- | The members that an export list gives as items of their own.
module Aihc.Resolve.Scope.SeparateMember
  ( anyEntry,
    withSeparatelyExportedMethods,
    withSeparatelyExportedAssociatedTypes,
    withSeparatelyExportedFields,
    withPatternSynonymFields,
  )
where

import Aihc.Resolve.Scope.Member (repeatsName)
import Aihc.Resolve.Scope.Names (Scope (..), mergeNames)
import Aihc.Resolve.Types
import Data.Containers.ListUtils (nubOrd)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)

-- | Whether the two maps give a name the same entity. The function walks
-- the second map.
anyEntry :: Map.Map Text Entity -> Map.Map Text Entity -> Bool
anyEntry others = Map.foldrWithKey (\name entity rest -> Map.lookup name others == Just entity || rest) False

-- | The members of each exported name in one source. The result has only
-- the names that the source gives the same entity. It does not have the
-- names whose members are all in the known lists. A class can declare a
-- method two times, and the merge of the lists removes the second one.
sourceMembers :: (Scope -> Map.Map Text Entity) -> (Scope -> Map.Map Text [Text]) -> Map.Map Text [Text] -> (Scope, Map.Map Text Entity) -> [(Text, [Text])]
sourceMembers entries memberLists known (source, names) =
  [ (name, members)
  | (name, (members, resolved)) <- Map.toList (Map.intersectionWith (,) (memberLists source) names),
    Map.lookup name known /= Just members || repeatsName members,
    Map.lookup name (entries source) == Just resolved
  ]

-- | The members that the scope exports as separate items, for each owner
-- in the sources. The first argument gives the entities of the owners,
-- the second the members of each owner, and the third the entities of
-- the members.
separateMembers :: (Scope -> Map.Map Text Entity) -> (Scope -> Map.Map Text [Text]) -> (Scope -> Map.Map Text Entity) -> [(Scope, Map.Map Text Entity)] -> Scope -> [(Text, [Text])]
separateMembers owners memberLists members sources scope =
  [ (owner, exported)
  | source@(candidate, _) <- sources,
    (owner, names) <- sourceMembers owners memberLists (memberLists scope) source,
    let exported = exportedNames members candidate scope names,
    not (null exported)
  ]

-- | The names that the candidate and the exports give the same entity.
exportedNames :: (Scope -> Map.Map Text Entity) -> Scope -> Scope -> [Text] -> [Text]
exportedNames entries candidate scope names =
  [ name
  | name <- names,
    Just resolved <- [Map.lookup name (entries scope)],
    Map.lookup name (entries candidate) == Just resolved
  ]

-- | A class item without members exports the class alone, but a
-- separate item can export a method of it. The method stays a method
-- of the class: an import item @C(..)@ names it (Haskell 2010 5.3.1),
-- and an instance of the class can bind it.
withSeparatelyExportedMethods :: [(Scope, Map.Map Text Entity)] -> Scope -> Scope
withSeparatelyExportedMethods sources scope =
  scope {scopeMethods = Map.unionWith mergeNames (scopeMethods scope) (Map.fromList (separateMembers scopeTypes scopeMethods scopeTerms sources scope))}

-- | A class item without members exports the class alone, but a
-- separate item can export an associated type of it, as @module Styles
-- (HasStyleName, StyleName)@ of pandoc does. The type stays an
-- associated type of the class: an item @C(..)@ in a module that
-- imports both names it, as in GHC.
withSeparatelyExportedAssociatedTypes :: [(Scope, Map.Map Text Entity)] -> Scope -> Scope
withSeparatelyExportedAssociatedTypes sources scope =
  scope {scopeAssociatedTypes = Map.unionWith mergeNames (scopeAssociatedTypes scope) (Map.fromList (separateMembers scopeTypes scopeAssociatedTypes scopeTypes sources scope))}

-- | A type item without members exports the type alone, but a separate
-- item can export a record field of it. The field stays a field of the
-- type: an import item @T(..)@ names it (Haskell 2010 5.3.1). The
-- constructor becomes a member of the type again only so that the field
-- has an owner. The constructor term stays hidden.
withSeparatelyExportedFields :: [(Scope, Map.Map Text Entity)] -> Scope -> Scope
withSeparatelyExportedFields sources scope =
  scope
    { scopeConstructors = Map.unionWith mergeNames (scopeConstructors scope) (Map.fromListWith (<>) [(typeName, [constructor]) | (typeName, constructor, _) <- separateFields]),
      scopeRecordFields = Map.unionWith mergeNames (scopeRecordFields scope) (Map.fromListWith (<>) [(constructor, fields) | (_, constructor, fields) <- separateFields])
    }
  where
    -- The sort keeps the order of the sources for each type.
    separateFields =
      nubOrd
        ( List.sortOn
            (\(typeName, _, _) -> typeName)
            [ (typeName, constructor, exportedFields)
            | source@(candidate, _) <- sources,
              not (Map.null (scopeRecordFields candidate)),
              (typeName, constructors) <- sourceMembers scopeTypes scopeConstructors Map.empty source,
              constructor <- constructors,
              Just fields <- [Map.lookup constructor (scopeRecordFields candidate)],
              Map.lookup constructor (scopeRecordFields scope) /= Just fields,
              let exportedFields = separateNames constructor (exportedNames scopeTerms candidate scope fields),
              not (null exportedFields)
            ]
        )
    separateNames constructor fields =
      case Map.lookup constructor (scopeRecordFields scope) of
        Nothing -> fields
        Just bundled
          | bundled == fields -> []
          | otherwise -> filter (`Set.notMember` Set.fromList bundled) fields

-- | A record pattern synonym that no type bundles has no type that owns
-- its fields, and the export list gives the synonym and its fields as
-- separate items. The fields stay fields of the synonym: a record
-- wildcard @P{..}@ in an importing module names them, as in GHC.
withPatternSynonymFields :: [(Scope, Map.Map Text Entity)] -> Scope -> Scope
withPatternSynonymFields sources scope =
  scope {scopeRecordFields = Map.unionWith mergeNames (scopeRecordFields scope) (Map.fromListWith (<>) (separateMembers scopeTerms scopeRecordFields scopeTerms sources scope))}
