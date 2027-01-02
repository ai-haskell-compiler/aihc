-- | The names that a @module X@ export item gives.
module Aihc.Resolve.Scope.Reexport
  ( reexportedModuleScope,
    scopeOfNamed,
  )
where

import Aihc.Resolve.Scope.Names (Scope (..), filterScopeByNames)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

-- | The part of a qualified scope that a @module X@ export item names: the
-- entries that the unqualified scope resolves to the same entity. A name
-- that the qualifier brought in but that no unqualified import made visible
-- is not re-exported, and neither is one that some other entity shadows
-- unqualified.
reexportedModuleScope :: Scope -> [Scope] -> Scope
reexportedModuleScope qualified availableScopes =
  (filterScopeByNames reexported qualified) {scopeQualifiedModules = Map.empty}
  where
    reexported name =
      any
        ( \available ->
            sameEntity (Map.lookup name (scopeTerms qualified)) (Map.lookup name (scopeTerms available))
              || sameEntity (Map.lookup name (scopeTypes qualified)) (Map.lookup name (scopeTypes available))
        )
        availableScopes
    sameEntity (Just qualifiedName) (Just availableName) = qualifiedName == availableName
    sameEntity _ _ = False

-- | The result of 'reexportedModuleScope' for a scope that is one of the
-- unqualified scopes: all the terms and types, and the facts about them.
scopeOfNamed :: Scope -> Scope
scopeOfNamed scope =
  scope
    { scopeConstructors = named (scopeConstructors scope),
      scopeRecordFields = named (scopeRecordFields scope),
      scopeMethods = named (scopeMethods scope),
      scopeAssociatedTypes = named (scopeAssociatedTypes scope),
      scopeFixities = named (scopeFixities scope),
      scopeTypeFixities = named (scopeTypeFixities scope),
      scopeQualifiedModules = Map.empty
    }
  where
    named :: Map.Map Text value -> Map.Map Text value
    named = Map.filterWithKey (\name _ -> Map.member name (scopeTerms scope) || Map.member name (scopeTypes scope))
