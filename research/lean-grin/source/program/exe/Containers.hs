-- | The maps and the sets that a test case needs. Each function is at one key
-- type, so the Lean tests need no dictionary.
module Containers
  ( textMap,
    functionMap,
    varMap,
    pointerMap,
    functionSet,
    varSet,
    varSetElements,
  )
where

import Aihc.Grin.Syntax (FunctionName, GrinVar)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

textMap :: [(Text, a)] -> Map Text a
textMap = Map.fromList

functionMap :: [(FunctionName, a)] -> Map FunctionName a
functionMap = Map.fromList

varMap :: [(GrinVar, a)] -> Map GrinVar a
varMap = Map.fromList

pointerMap :: [((Text, [GrinVar]), a)] -> Map (Text, [GrinVar]) a
pointerMap = Map.fromList

functionSet :: [FunctionName] -> Set FunctionName
functionSet = Set.fromList

varSet :: [GrinVar] -> Set GrinVar
varSet = Set.fromList

varSetElements :: Set GrinVar -> [GrinVar]
varSetElements = Set.toList
