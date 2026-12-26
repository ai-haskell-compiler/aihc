-- | Remove the parameters of functions that no code needs.
--
-- The lowering lifts each join point and each local function to a function
-- of the program, and the free values become parameters. The rewrites of
-- the points-to analysis then change an application into a direct call, and
-- the simplifier selects the alternatives of known cases. A parameter that
-- one of these functions needed before can have no use after that. The
-- callers still build the argument. When the argument is a thunk or a
-- closure, each call allocates an object that no code reads.
--
-- The pass finds the variables that the program needs. It starts from the
-- operands of the operations and the results. These uses need a variable
-- only when something else needs their target:
--
-- * An argument of a call needs its variable only when the function needs
--   the parameter at that position.
--
-- * A field of a node needs its variable only when the program needs the
--   pointer of the node. For a thunk node or a closure node, the function
--   must also need the parameter at that position.
--
-- * A fetch needs its pointer only when the program needs one of its
--   results. A result of a fetch from a closure node or a thunk node is the
--   value of a parameter, so it needs that parameter.
--
-- The pass assumes first that nothing is necessary. Thus it also removes a
-- parameter that a loop only gives to its next iteration.
--
-- A function keeps the parameters that code outside the pass supplies: all
-- the parameters of an exported function and of a function that a global
-- names, and the parameters of a closure node that an application
-- supplies.
--
-- The pass also removes each store and each fetch that has no necessary
-- result, because such an operation can name a variable that is gone. A
-- call or an evaluation without a necessary result stays.
module Aihc.Grin.UnusedParameters (removeUnusedParameters) where

import Aihc.Grin.Syntax
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | A variable of a function. Two functions can use the same variable.
data Key = Key !FunctionName !GrinVar
  deriving (Eq, Ord)

-- | What a necessary variable needs.
data Need
  = Need !Key
  | -- | The second variable, but only when the first is also necessary.
    When !Key !Key

-- | The variables that are always necessary, and what each necessary
-- variable needs.
data Uses = Uses ![Key] ![(Key, [Need])]

instance Semigroup Uses where
  Uses roots edges <> Uses roots' edges' = Uses (roots <> roots') (edges <> edges')

instance Monoid Uses where
  mempty = Uses [] []

removeUnusedParameters :: GrinProgram -> GrinProgram
removeUnusedParameters program
  | all (null . unusedPositions) (grinFunctions program) = program
  | otherwise = program {grinFunctions = map rewriteFunction (grinFunctions program)}
  where
    functions = Map.fromList [(grinFunctionName function, function) | function <- grinFunctions program]
    parameterKeys = Map.map (\function -> map (Key (grinFunctionName function)) (grinFunctionParameters function)) functions
    keysOf name = Map.findWithDefault [] name parameterKeys
    necessary = reachable (Map.fromListWith (<>) edges) (outside <> roots)
    Uses roots edges = foldMap functionUses (grinFunctions program)
    outside = concatMap keysOf (grinExportedFunctions program <> concatMap (grinNodeFunctionNames . grinGlobalNode) (grinGlobals program))
    functionUses function = expressionUses (grinFunctionName function) keysOf (grinFunctionBody function)
    unusedPositions function =
      [ position
      | (position, var) <- zip [0 :: Int ..] (grinFunctionParameters function),
        Set.notMember (Key (grinFunctionName function) var) necessary
      ]
    unused = Map.filter (not . Set.null) (Map.map (Set.fromList . unusedPositions) functions)
    keep name values =
      case Map.lookup name unused of
        Nothing -> values
        Just positions -> [value | (position, value) <- zip [0 ..] values, Set.notMember position positions]
    rewriteFunction function =
      function
        { grinFunctionParameters = keep (grinFunctionName function) (grinFunctionParameters function),
          grinFunctionBody = rewrite (grinFunctionBody function)
        }
      where
        needed var = Set.member (Key (grinFunctionName function) var) necessary
        rewrite expression =
          case expression of
            GrinBind vars value body
              | removable value, not (any needed vars) -> rewrite body
            GrinBind vars (GrinFetch tag pointer) body -> GrinBind (keepFields tag vars) (GrinFetch tag pointer) (rewrite body)
            GrinBind vars value body -> GrinBind vars (rewrite value) (rewrite body)
            GrinCall resultRep callee arguments -> GrinCall resultRep callee (keep callee arguments)
            GrinStore node -> GrinStore (rewriteNode node)
            GrinStoreUnchecked node -> GrinStoreUnchecked (rewriteNode node)
            GrinStoreRec bindings body -> rewriteGroup GrinStoreRec bindings body
            GrinStoreRecUnchecked bindings body -> rewriteGroup GrinStoreRecUnchecked bindings body
            GrinIfWhnf value ready slow -> GrinIfWhnf value (rewrite ready) (rewrite slow)
            GrinCase value binder alternatives ->
              GrinCase value binder [alternative {grinAltRhs = rewrite (grinAltRhs alternative)} | alternative <- alternatives]
            _ -> expression
        rewriteGroup rebuild bindings body =
          case [(var, rewriteNode node) | (var, node) <- bindings, needed var] of
            [] -> rewrite body
            kept -> rebuild kept (rewrite body)
    rewriteNode node = node {grinNodeFields = keepFields (grinNodeTag node) (grinNodeFields node)}
    keepFields tag fields = maybe fields (`keep` fields) (tagFunction tag)

-- | Whether an operation does nothing except give its result.
removable :: GrinExpr -> Bool
removable expression =
  case expression of
    GrinStore {} -> True
    GrinStoreUnchecked {} -> True
    GrinFetch {} -> True
    _ -> False

-- | The function that gives its parameters to the fields of a node.
tagFunction :: GrinNodeTag -> Maybe FunctionName
tagFunction tag =
  case tag of
    GrinClosure name _ -> Just name
    GrinThunk name -> Just name
    GrinConstructor {} -> Nothing

-- | The uses of the variables in the body of a function. The second
-- argument gives the parameters of a function of the program, and no
-- parameters for a function of another unit.
expressionUses :: FunctionName -> (FunctionName -> [Key]) -> GrinExpr -> Uses
expressionUses self parametersOf = go
  where
    go expression =
      case expression of
        GrinBind [var] (GrinStore node) body -> nodeUses var node <> go body
        GrinBind [var] (GrinStoreUnchecked node) body -> nodeUses var node <> go body
        GrinBind vars (GrinFetch tag pointer) body ->
          Uses [] ([(Key self var, map Need (valueKeys pointer)) | var <- vars] <> fieldEdges tag vars) <> go body
        GrinBind _ value body -> go value <> go body
        GrinCall _ callee arguments -> supplied callee arguments
        GrinStore node -> resultNodeUses node
        GrinStoreUnchecked node -> resultNodeUses node
        GrinStoreRec bindings body -> foldMap (uncurry nodeUses) bindings <> go body
        GrinStoreRecUnchecked bindings body -> foldMap (uncurry nodeUses) bindings <> go body
        GrinIfWhnf value ready slow -> operands [value] <> go ready <> go slow
        GrinCase value _ alternatives -> operands [value] <> foldMap (go . grinAltRhs) alternatives
        GrinConstant values -> operands values
        GrinEnsureHeap size values -> operands (size : values)
        GrinAllocate size pinned values -> operands (size : pinned : values)
        GrinSafepoint top values -> operands (maybe values (: values) top)
        GrinUpdate pointer value -> operands [pointer, value]
        GrinUpdateBlackhole pointer value -> operands [pointer, value]
        GrinCpsUpdate _ place node -> operands place <> resultNodeUses node
        GrinEval _ _ value -> operands [value]
        GrinCpsEval _ _ value continuation -> operands [value, continuation]
        GrinFetch tag pointer -> operands [pointer] <> Uses (maybe [] parametersOf (tagFunction tag)) []
        GrinPrimitiveCall _ _ arguments -> operands arguments
        GrinCpsPrimitiveCall _ _ arguments continuation -> operands (continuation : arguments)
        GrinApply _ function groups -> operands (function : concat groups)
        GrinForward -> mempty
        GrinCpsApply _ function groups continuation -> operands (function : continuation : concat groups)
        GrinContinue continuation values -> operands (continuation : values)
        GrinCpsRaise exception continuation -> operands [exception, continuation]
        GrinHalt values -> operands values
        GrinExit status -> operands [status]
        GrinThrow exception -> operands [exception]
        GrinCatch _ action handler state -> operands (action : handler : state)
        GrinForeignCallExpr _ arguments -> operands arguments
    operands values = Uses (concatMap valueKeys values) []
    valueKeys value =
      case value of
        GrinVarValue var -> [Key self var]
        _ -> []
    -- A function of another unit needs each argument.
    supplied callee arguments =
      case parametersOf callee of
        [] -> operands arguments
        parameters -> supplies parameters arguments
    supplies parameters arguments =
      Uses [] [(parameter, map Need (valueKeys argument)) | (parameter, argument) <- zip parameters arguments]
    nodeUses var node = Uses [] [(Key self var, nodeNeeds node)]
    -- An application supplies the parameters after the fields.
    nodeNeeds node =
      case maybe [] parametersOf (tagFunction (grinNodeTag node)) of
        [] -> map Need (concatMap valueKeys fields)
        parameters ->
          [When parameter key | (parameter, field) <- zip parameters fields, key <- valueKeys field]
            <> map Need (drop (length fields) parameters)
      where
        fields = grinNodeFields node
    -- The node is the result of the expression.
    resultNodeUses node =
      case maybe [] parametersOf (tagFunction (grinNodeTag node)) of
        [] -> operands fields
        parameters -> supplies parameters fields <> Uses (drop (length fields) parameters) []
      where
        fields = grinNodeFields node
    fieldEdges tag vars =
      case tagFunction tag of
        Just name -> [(Key self var, [Need parameter]) | (var, parameter) <- zip vars (parametersOf name)]
        Nothing -> []

-- | The first variables, and the variables that they need.
reachable :: Map Key [Need] -> [Key] -> Set Key
reachable = go Set.empty
  where
    go found edges pending =
      case pending of
        [] -> found
        key : rest
          | Set.member key found -> go found edges rest
          | otherwise ->
              let found' = Set.insert key found
                  (edges', rest') = List.foldl' (follow found') (edges, rest) (Map.findWithDefault [] key edges)
               in go found' edges' rest'
    follow found (edges, pending) need =
      case need of
        Need key -> (edges, key : pending)
        When condition key
          | Set.member condition found -> (edges, key : pending)
          | otherwise -> (Map.insertWith (<>) condition [Need key] edges, pending)
