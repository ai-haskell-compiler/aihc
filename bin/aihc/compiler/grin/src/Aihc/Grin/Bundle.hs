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
-- and fetch the fields again at its entry. A call can also give parameters
-- of the function that it is in, when that function takes the pointer of a
-- node of the same tag in place of those parameters. Then the call gives
-- that pointer. Thus a group of functions that call each other can all
-- take the pointer.
--
-- A thunk node gives its fields to the parameters of its function. Thus
-- the store of a thunk node is a site of its function, as a call is. A
-- thunk that keeps the pointer is smaller, because the pointer replaces
-- two or more fields. A loop over an array makes a thunk for each element
-- and a thunk for each tail of the list, and each of them took the four
-- fields of the array. A thunk can stay alive for a long time, and the
-- pointer keeps all the fields of the node alive. Thus a function that a
-- thunk node names takes the pointer only when its parameters hold each
-- pointer field of the node. Then the thunk keeps no other value alive.
--
-- The pass changes only a function that no other unit can call, and that
-- only direct calls and the stores of thunk nodes name.
module Aihc.Grin.Bundle (bundleFetchedArguments) where

import Aihc.Grin.Analysis (maximumProgramVarUnique)
import Aihc.Grin.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | Where the value of one argument comes from.
data Origin
  = -- | Field number @index@ of a fetch of a node with the tag: the tag, the
    -- pointer, the index, and all the variables that the fetch binds.
    Fetched !GrinNodeTag !GrinVar !Int ![GrinVar]
  | -- | Parameter number @position@ of the function that the site is in.
    Param !Int
  | Other

isFetched :: Origin -> Bool
isFetched value =
  case value of
    Fetched {} -> True
    _ -> False

-- | A call of a function, or a store of a thunk node that names the
-- function: the function that the site is in, and the origin of each
-- argument.
data Site = Site !FunctionName ![Origin]

-- | The fields of one node that a function takes in place of the pointer:
-- the tag, the variables that a fetch of such a node binds, and the pairs
-- of a parameter position and a field index, in the order of the positions.
data Group = Group
  { groupTag :: !GrinNodeTag,
    groupBinders :: ![GrinVar],
    groupFields :: ![(Int, Int)]
  }

-- | The position of the first field of a group, where the pointer goes.
groupFirst :: Group -> Int
groupFirst group =
  case groupFields group of
    (position, _) : _ -> position
    [] -> error "Aihc.Grin.Bundle.groupFirst: a group without fields"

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
    parameterCounts = Map.fromList [(grinFunctionName f, length (grinFunctionParameters f)) | f <- functions]
    -- The number of times that the nodes of the program name each function.
    named :: MonoidMap FunctionName (Sum Int)
    named =
      Occurrences.count [name | f <- functions, name <- nodeNames (grinFunctionBody f)]
    -- The stores of thunk nodes that name each function with one field for
    -- each parameter.
    thunkStores :: MonoidMap FunctionName (Sum Int)
    thunkStores =
      Occurrences.count [name | f <- functions, name <- thunkStoreNames parameterCounts (grinFunctionBody f)]
    -- A function that another unit calls, or that a global node names,
    -- keeps its parameters. So does a function that a node names, unless
    -- each such node is a thunk node that a site can change.
    excluded =
      Set.fromList (grinExportedFunctions program)
        <> Set.fromList (concatMap (grinNodeFunctionNames . grinGlobalNode) (grinGlobals program))
    thunkFunctions =
      Set.fromList [name | (name, count) <- MonoidMap.toList named, MonoidMap.get name thunkStores == count]
    candidates =
      Set.fromList
        [ name
        | f <- functions,
          let name = grinFunctionName f,
          length (grinFunctionParameters f) >= 2,
          MonoidMap.nullKey name named || Set.member name thunkFunctions
        ]
        `Set.difference` excluded
    sites = Map.fromListWith (flip (<>)) [(callee, [site]) | f <- functions, (callee, site) <- functionSites candidates thunkFunctions f]
    initial = Map.filter (not . null) (Map.mapWithKey fetchedGroups sites)
    -- The groups that the fetched fields of the first site of each function
    -- give, before the check of the other sites. A site in a function that
    -- the pass can also change gives parameters, so the first site with
    -- fetched fields counts.
    fetchedGroups name calls =
      case [origins | Site caller origins <- calls, caller /= name, any isFetched origins] of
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
           in [ Group tag binders fields
              | ((tag, pointer), unsorted) <- Map.toList fieldsByNode,
                let fields = List.sortOn fst unsorted,
                binders <- maybe [] pure (Map.lookup (tag, pointer) bindersByNode),
                acceptable name (Group tag binders fields)
              ]
    -- A group has two or more distinct fields. A group of a function that a
    -- thunk node names holds each pointer field of the node.
    acceptable name group =
      length (groupFields group) >= 2
        && distinct (map snd (groupFields group))
        && (Set.notMember name thunkFunctions || holdsPointers group)
    holdsPointers group =
      let indices = Set.fromList (map snd (groupFields group))
       in and [Set.member index indices | (index, binder) <- zip [0 ..] (groupBinders group), isPointerRuntimeRep (grinVarRuntimeRep binder)]
    -- A site that gives the parameters of a group of its function gives the
    -- callee a group of the same node. The groups only grow, and a position
    -- takes at most one group, so the iteration stops.
    propagated = fixpoint propagate initial
    propagate current =
      Map.foldlWithKey' addFrom current sites
    addFrom current callee calls =
      List.foldl' (addSite callee) current calls
    addSite callee current (Site caller origins) =
      List.foldl' (addGroup callee origins) current (Map.findWithDefault [] caller current)
    addGroup callee origins current group =
      let fields = [(position, index) | (position, Param parameter) <- zip [0 ..] origins, Just index <- [lookup parameter (groupFields group)]]
          candidate = Group (groupTag group) (groupBinders group) fields
          existing = Map.findWithDefault [] callee current
          taken = Set.fromList [position | other <- existing, (position, _) <- groupFields other]
       in if acceptable callee candidate && all ((`Set.notMember` taken) . fst) fields
            then Map.insert callee (existing <> [candidate]) current
            else current
    -- Each site of a function must agree with each group of the function. A
    -- group that one site does not agree with goes, and this can make other
    -- sites disagree, so the check repeats.
    checked = fixpoint check propagated
    check current = Map.filter (not . null) (Map.mapWithKey (\name groups -> filter (\group -> all (agrees current group) (Map.findWithDefault [] name sites)) groups) current)
    agrees current group (Site caller origins) =
      let fields = groupFields group
          at position = if position < length origins then origins !! position else Other
          fetched = [(pointer, index') | (position, index) <- fields, Fetched tag' pointer index' _ <- [at position], tag' == groupTag group, index' == index]
          parameters = [(parameter, index) | (position, index) <- fields, Param parameter <- [at position]]
          callerGroups = [other | other <- Map.findWithDefault [] caller current, groupTag other == groupTag group]
          fromCaller = any (\other -> all (`elem` groupFields other) parameters) callerGroups
       in (length fetched == length fields && allSame (map fst fetched))
            || (length parameters == length fields && fromCaller)
    plans = snd (Map.mapAccum planFunction (maximumProgramVarUnique program + 1) checked)
    planFunction unique groups =
      let step next group =
            let pointerVar = GrinVar "bundle" next (BoxedRep Lifted)
                fieldVars = [GrinVar (grinVarName binder) (next + 1 + index) (grinVarRuntimeRep binder) | (index, binder) <- zip [0 ..] (groupBinders group)]
             in (next + 2 + length (groupBinders group), (group, pointerVar, fieldVars))
          (unique', planned') = List.mapAccumL step unique groups
       in (unique', Plan planned')
    rewriteFunction function =
      let name = grinFunctionName function
          parameters = grinFunctionParameters function
          body = rewriteSites plans thunkFunctions function (grinFunctionBody function)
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

-- | Apply a step until the result does not change in size.
fixpoint :: (Map FunctionName [Group] -> Map FunctionName [Group]) -> Map FunctionName [Group] -> Map FunctionName [Group]
fixpoint step current
  | size next == size current = current
  | otherwise = fixpoint step next
  where
    next = step current
    size = sum . map (sum . map (length . groupFields)) . Map.elems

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

-- | Change each call of a planned function and each store of a thunk node
-- that names one in the body of a function.
rewriteSites :: Map FunctionName Plan -> Set FunctionName -> GrinFunction -> GrinExpr -> GrinExpr
rewriteSites plans thunkFunctions function = go Map.empty
  where
    parameters = Map.fromList (zip (grinFunctionParameters function) [0 :: Int ..])
    ownGroups = maybe [] planGroups (Map.lookup (grinFunctionName function) plans)
    arguments' env plan arguments =
      let pointerOf (group, _, _) =
            case origin parameters env (arguments !! groupFirst group) of
              Fetched _ pointer _ _ -> GrinVarValue pointer
              Param parameter
                | (_, pointerVar, _) : _ <- [entry | entry@(own, _, _) <- ownGroups, parameter `elem` map fst (groupFields own)] ->
                    GrinVarValue pointerVar
              _ -> error "Aihc.Grin.Bundle.rewriteSites: a site that does not agree with its plan"
       in bundleValues plan arguments pointerOf
    go env expression =
      case expression of
        GrinBind vars value body -> GrinBind vars (go env value) (go (bindFetch vars value env) body)
        GrinCall resultRep callee arguments
          | Just plan <- Map.lookup callee plans ->
              GrinCall resultRep callee (arguments' env plan arguments)
        GrinStore node
          | Just plan <- thunkPlan node -> GrinStore node {grinNodeFields = arguments' env plan (grinNodeFields node)}
        GrinStoreUnchecked node
          | Just plan <- thunkPlan node -> GrinStoreUnchecked node {grinNodeFields = arguments' env plan (grinNodeFields node)}
        GrinStoreRec bindings body -> GrinStoreRec bindings (go env body)
        GrinStoreRecUnchecked bindings body -> GrinStoreRecUnchecked bindings (go env body)
        GrinIfWhnf value ready slow -> GrinIfWhnf value (go env ready) (go env slow)
        GrinCase value binder alternatives -> GrinCase value binder [alternative {grinAltRhs = go env (grinAltRhs alternative)} | alternative <- alternatives]
        _ -> expression
    thunkPlan node =
      case grinNodeTag node of
        GrinThunk callee
          | Set.member callee thunkFunctions,
            Just plan <- Map.lookup callee plans ->
              Just plan
        _ -> Nothing

-- | The sites of candidates in the body of a function, with the origin of
-- each argument.
functionSites :: Set FunctionName -> Set FunctionName -> GrinFunction -> [(FunctionName, Site)]
functionSites candidates thunkFunctions function = go Map.empty (grinFunctionBody function)
  where
    name = grinFunctionName function
    parameters = Map.fromList (zip (grinFunctionParameters function) [0 :: Int ..])
    site env callee values = (callee, Site name (map (origin parameters env) values))
    go env expression =
      case expression of
        GrinBind vars value body -> go env value <> go (bindFetch vars value env) body
        GrinCall _ callee arguments
          | Set.member callee candidates -> [site env callee arguments]
        GrinStore node -> storeSite env node
        GrinStoreUnchecked node -> storeSite env node
        GrinStoreRec _ body -> go env body
        GrinStoreRecUnchecked _ body -> go env body
        GrinIfWhnf _ ready slow -> go env ready <> go env slow
        GrinCase _ _ alternatives -> concatMap (go env . grinAltRhs) alternatives
        _ -> []
    storeSite env node =
      case grinNodeTag node of
        GrinThunk callee
          | Set.member callee candidates,
            Set.member callee thunkFunctions ->
              [site env callee (grinNodeFields node)]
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

origin :: Map GrinVar Int -> FetchEnv -> GrinValue -> Origin
origin parameters env value =
  case value of
    GrinVarValue var
      | Just (tag, pointer, index, binders) <- Map.lookup var env -> Fetched tag pointer index binders
      | Just position <- Map.lookup var parameters -> Param position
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

-- | The functions that the stores of thunk nodes in an expression name,
-- when the node has one field for each parameter of the function.
thunkStoreNames :: Map FunctionName Int -> GrinExpr -> [FunctionName]
thunkStoreNames counts = go
  where
    go expression =
      case expression of
        GrinBind _ value body -> go value <> go body
        GrinStore node -> thunk node
        GrinStoreUnchecked node -> thunk node
        GrinStoreRec _ body -> go body
        GrinStoreRecUnchecked _ body -> go body
        GrinIfWhnf _ ready slow -> go ready <> go slow
        GrinCase _ _ alternatives -> concatMap (go . grinAltRhs) alternatives
        _ -> []
    thunk node =
      case grinNodeTag node of
        GrinThunk name
          | Map.lookup name counts == Just (length (grinNodeFields node)) -> [name]
        _ -> []

distinct :: (Ord a) => [a] -> Bool
distinct values = Set.size (Set.fromList values) == length values

allSame :: (Eq a) => [a] -> Bool
allSame values =
  case values of
    [] -> True
    first : rest -> all (== first) rest
