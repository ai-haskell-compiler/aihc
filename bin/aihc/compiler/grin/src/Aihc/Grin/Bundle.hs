-- | Give a function the pointer of a node in place of fields of that node.
--
-- The lowering lifts a local function to a function of the program, and the
-- free values of the local function become parameters. A local function in
-- a closure entry often has the fields of the environment node of the
-- closure as free values. Each call then gives each field, and each
-- continuation of the function keeps each field. On a target with few
-- argument registers, the fields go to the stack at each call.
--
-- A node with a constructor tag or a closure tag never changes after it is
-- stored. Thus when each call site gives fields of one such node at the
-- same parameter positions, the function can take the pointer of the node
-- and fetch the fields again at its entry. A call of the function from its
-- own body that gives the parameters at their own positions gives the
-- pointer that the function took. The pass changes only a function that no
-- other unit can call and that only direct calls name.
module Aihc.Grin.Bundle (bundleFetchedArguments) where

import Aihc.Grin.Analysis (maximumProgramVarUnique)
import Aihc.Grin.Syntax
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | Where the value of one argument comes from.
data Origin
  = -- | Field number @index@ of a fetch of a node with the tag: the tag, the
    -- pointer, the index, and all the variables that the fetch binds.
    Fetched !GrinNodeTag !GrinVar !Int ![GrinVar]
  | -- | Parameter number @position@ of the function that the call is in.
    Own !Int
  | Other

-- | The fields of one node that a function takes in place of the pointer:
-- the tag, the pointer that the first call gives, the variables that the
-- fetch of that call binds, and the pairs of a parameter position and a
-- field index, in the order of the positions.
data Group = Group
  { groupTag :: !GrinNodeTag,
    groupBinders :: ![GrinVar],
    -- | The position of the first field, where the pointer goes.
    groupFirst :: !Int,
    groupFields :: ![(Int, Int)]
  }

-- | What the pass does to one function: each group with the new parameter
-- that takes the pointer, and the variables of the fetch at the entry.
data Plan = Plan
  { planGroups :: ![(Group, GrinVar, [GrinVar])]
  }

bundleFetchedArguments :: GrinProgram -> GrinProgram
bundleFetchedArguments program
  | Map.null plans = program
  | otherwise = program {grinFunctions = map rewriteFunction (grinFunctions program)}
  where
    functions = grinFunctions program
    -- A function that another unit calls, that a node names, or that only
    -- has a definition keeps its parameters.
    excluded =
      Set.fromList (grinExportedFunctions program)
        <> Set.fromList (concatMap (grinNodeFunctionNames . grinGlobalNode) (grinGlobals program))
        <> Set.fromList (concatMap (nodeNames . grinFunctionBody) functions)
    candidates = Set.fromList [grinFunctionName f | f <- functions, length (grinFunctionParameters f) >= 2] `Set.difference` excluded
    sites = Map.fromListWith (<>) [(callee, [(grinFunctionName f, origins)]) | f <- functions, (callee, origins) <- callSites candidates f]
    plans = snd (Map.mapAccumWithKey planFunction (maximumProgramVarUnique program + 1) planned)
    planned = Map.filter (not . null) (Map.mapWithKey groupsFor sites)
    groupsFor name calls =
      case [origins | (caller, origins) <- calls, caller /= name] of
        [] -> []
        first : _ ->
          let fieldsByNode =
                Map.fromListWith
                  (flip (<>))
                  [ ((tag, pointer), [(position, index)])
                  | (position, Fetched tag pointer index _) <- zip [0 ..] first
                  ]
              bindersByNode =
                Map.fromList
                  [ ((tag, pointer), binders)
                  | Fetched tag pointer _ binders <- first
                  ]
           in [ Group tag binders firstPosition fields
              | ((tag, pointer), unsorted) <- Map.toList fieldsByNode,
                fields@((firstPosition, _) : _) <- [List.sortOn fst unsorted],
                binders <- maybe [] pure (Map.lookup (tag, pointer) bindersByNode),
                length fields >= 2,
                distinct (map snd fields),
                all (agrees name tag fields) calls
              ]
    -- Each call gives the fields of one node at the positions of the group,
    -- or the call is in the function and gives its own parameters there.
    agrees name tag fields (caller, origins) =
      let at position = origins !! position
          fetched = [(pointer, index') | (position, index) <- fields, Fetched tag' pointer index' _ <- [at position], tag' == tag, index' == index]
          own = [() | (position, _) <- fields, Own position' <- [at position], caller == name, position' == position]
       in (length fetched == length fields && allSame (map fst fetched)) || length own == length fields
    planFunction unique _ groups =
      let step next group =
            let pointerVar = GrinVar "bundle" next (BoxedRep Lifted)
                fieldVars = [GrinVar (grinVarName binder) (next + 1 + index) (grinVarRuntimeRep binder) | (index, binder) <- zip [0 ..] (groupBinders group)]
             in (next + 2 + length (groupBinders group), (group, pointerVar, fieldVars))
          (unique', planned') = List.mapAccumL step unique groups
       in (unique', Plan planned')
    rewriteFunction function =
      let name = grinFunctionName function
          parameters = grinFunctionParameters function
          body = rewriteCalls plans function (grinFunctionBody function)
       in case Map.lookup name plans of
            Nothing -> function {grinFunctionBody = body}
            Just plan ->
              let -- Each field that the function took keeps its variable. The
                  -- other fields get fresh variables.
                  entryFetch (group, pointerVar, fieldVars) rest =
                    let taken = Map.fromList [(index, parameters !! position) | (position, index) <- groupFields group]
                        binders = [Map.findWithDefault fresh index taken | (index, fresh) <- zip [0 ..] fieldVars]
                     in GrinBind binders (GrinFetch (groupTag group) (GrinVarValue pointerVar)) rest
               in function
                    { grinFunctionParameters = bundleValues plan parameters (\(_, pointerVar, _) -> pointerVar),
                      grinFunctionBody = foldr entryFetch body (planGroups plan)
                    }

-- | The values of a call or the parameters of a function after the pass:
-- the pointer of each group takes the position of the first field of the
-- group, and the other fields of the group go.
bundleValues :: Plan -> [a] -> ((Group, GrinVar, [GrinVar]) -> a) -> [a]
bundleValues plan values pointerOf =
  [ value
  | (position, original) <- zip [0 ..] values,
    value <- case lookup position firsts of
      Just entry -> [pointerOf entry]
      Nothing
        | Set.member position removed -> []
        | otherwise -> [original]
  ]
  where
    firsts = [(groupFirst group, entry) | entry@(group, _, _) <- planGroups plan]
    removed = Set.fromList [position | (group, _, _) <- planGroups plan, (position, _) <- groupFields group]

-- | Change each call of a planned function in the body of a function.
rewriteCalls :: Map FunctionName Plan -> GrinFunction -> GrinExpr -> GrinExpr
rewriteCalls plans function = go Map.empty
  where
    name = grinFunctionName function
    parameters = Map.fromList (zip (grinFunctionParameters function) [0 :: Int ..])
    go env expression =
      case expression of
        GrinBind vars value body -> GrinBind vars (go env value) (go (bindFetch vars value env) body)
        GrinCall resultRep callee arguments
          | Just plan <- Map.lookup callee plans ->
              let pointerOf (group, pointerVar, _) =
                    case origin name parameters env callee (arguments !! groupFirst group) of
                      Fetched _ pointer _ _ -> GrinVarValue pointer
                      _ -> GrinVarValue pointerVar
               in GrinCall resultRep callee (bundleValues plan arguments pointerOf)
        GrinStoreRec bindings body -> GrinStoreRec bindings (go env body)
        GrinStoreRecUnchecked bindings body -> GrinStoreRecUnchecked bindings (go env body)
        GrinIfWhnf value ready slow -> GrinIfWhnf value (go env ready) (go env slow)
        GrinCase value binder alternatives -> GrinCase value binder [alternative {grinAltRhs = go env (grinAltRhs alternative)} | alternative <- alternatives]
        _ -> expression

-- | The calls of candidates in the body of a function, with the origin of
-- each argument.
callSites :: Set FunctionName -> GrinFunction -> [(FunctionName, [Origin])]
callSites candidates function = go Map.empty (grinFunctionBody function)
  where
    name = grinFunctionName function
    parameters = Map.fromList (zip (grinFunctionParameters function) [0 :: Int ..])
    go env expression =
      case expression of
        GrinBind vars value body -> go env value <> go (bindFetch vars value env) body
        GrinCall _ callee arguments
          | Set.member callee candidates -> [(callee, map (origin name parameters env callee) arguments)]
        GrinStoreRec _ body -> go env body
        GrinStoreRecUnchecked _ body -> go env body
        GrinIfWhnf _ ready slow -> go env ready <> go env slow
        GrinCase _ _ alternatives -> concatMap (go env . grinAltRhs) alternatives
        _ -> []

type FetchEnv = Map GrinVar (GrinNodeTag, GrinVar, Int, [GrinVar])

-- | Record the variables of a fetch of a node that never changes.
bindFetch :: [GrinVar] -> GrinExpr -> FetchEnv -> FetchEnv
bindFetch vars value env =
  case value of
    GrinFetch tag (GrinVarValue pointer)
      | immutable tag -> foldr (\(index, var) -> Map.insert var (tag, pointer, index, vars)) env (zip [0 ..] vars)
    _ -> env
  where
    immutable tag =
      case tag of
        GrinConstructor {} -> True
        GrinClosure {} -> True
        GrinThunk {} -> False

origin :: FunctionName -> Map GrinVar Int -> FetchEnv -> FunctionName -> GrinValue -> Origin
origin name parameters env callee value =
  case value of
    GrinVarValue var
      | Just (tag, pointer, index, binders) <- Map.lookup var env -> Fetched tag pointer index binders
      | callee == name, Just position <- Map.lookup var parameters -> Own position
    _ -> Other

-- | The functions that the nodes of an expression name: the entry of each
-- closure and thunk that it stores, and the tag of each fetch.
nodeNames :: GrinExpr -> [FunctionName]
nodeNames expression =
  case expression of
    GrinBind _ value body -> nodeNames value <> nodeNames body
    GrinStore node -> grinNodeFunctionNames node
    GrinStoreUnchecked node -> grinNodeFunctionNames node
    GrinFetch tag _ -> grinNodeFunctionNames (GrinNode tag [])
    GrinStoreRec bindings body -> concatMap (grinNodeFunctionNames . snd) bindings <> nodeNames body
    GrinStoreRecUnchecked bindings body -> concatMap (grinNodeFunctionNames . snd) bindings <> nodeNames body
    GrinIfWhnf _ ready slow -> nodeNames ready <> nodeNames slow
    GrinCase _ _ alternatives -> concatMap (nodeNames . grinAltRhs) alternatives
    _ -> []

distinct :: (Ord a) => [a] -> Bool
distinct values = Set.size (Set.fromList values) == length values

allSame :: (Eq a) => [a] -> Bool
allSame values =
  case values of
    [] -> True
    first : rest -> all (== first) rest
