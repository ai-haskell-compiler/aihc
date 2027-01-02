-- | The choice of the functions that become copies or groups.
module Aihc.Lir.Lower.Copies
  ( Weighted (..),
    splitGroups,
    Copies (..),
    copiedContinuations,
    grinExprSizeOf,
    tailCallCallers,
    tailCallGroups,
  )
where

import Aihc.Grin.Cps (Enumeration (..))
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (ModuleSettings (..))
import Aihc.Lir.Lower.Env (LowerEnv (..))
import Aihc.Lir.Lower.Monad (LowerM, envSettings)
import Aihc.Lir.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Control.DeepSeq (NFData (..))
import Control.Monad (when)
import Data.Char (ord)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Monoid (Sum (..))
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | An action with the name and the GRIN size of its function group.
data Weighted = Weighted
  { weightedName :: !Symbol,
    weightedSize :: !Int,
    weightedAction :: LowerM ()
  }

-- | Divide the function groups in order into parts. A part ends after a
-- group whose name has a hash of zero, when the part has the least size. It
-- also ends when it has two times the least size.
--
-- Thus the end of a part does not depend on the size of the parts before
-- it. A change in one function changes its own part, and the parts after it
-- until the next common end. The least size is a power of two, so it stays
-- the same for almost each change of the module. Each part has its size.
--
-- A module gets fewer than 32 parts. A large program gets between 32 and 128
-- parts. With fewer parts, one capability has the last part when the others
-- have no more work.
splitGroups :: [Weighted] -> [(Int, [LowerM ()])]
splitGroups weighted = go 0 [] weighted
  where
    least = last (takeWhile (<= wanted) (iterate (* 2) 2048))
    wanted = maximum [2048, min 8192 (total `div` 16), total `div` 64]
    total = sum (map weightedSize weighted)
    go size part [] = [(size, reverse part) | not (null part)]
    go size part (group : rest)
      | size' >= 2 * least || (size' >= least && endsPart (weightedName group)) = (size', reverse part') : go 0 [] rest
      | otherwise = go size' part' rest
      where
        !size' = size + weightedSize group
        part' = weightedAction group : part
    endsPart (Symbol name) = T.foldl' (\hash char -> (hash * 31 + ord char) `mod` 1000003) 7 name `mod` 32 == 0

-- | The functions that a merge group copies, and the GRIN size of the group
-- with the copies.
data Copies = Copies ![GrinFunction] !Int

-- | The functions of the program are already evaluated.
instance NFData Copies where
  rnf (Copies functions _) = foldr seq () functions

-- | The small continuations that a merge group reaches by tail calls, and
-- that the lowering copies into the group. A continuation that is called
-- directly is the fast path of an evaluation: the value was already in
-- weak head normal form. Other functions and the runtime also enter the
-- continuation, so the original stays. In the copy, the register allocator
-- sees the caller and the continuation as one function. A loop through a
-- continuation then keeps its values in the same registers, and a tail call
-- does not move them to the argument registers of the continuation.
--
-- A copy can call more continuations, which can also be copied. The limits
-- keep the code that the copies add small.
copiedContinuations :: LowerEnv -> Map FunctionName GrinFunction -> Set FunctionName -> [FunctionName] -> [GrinFunction]
copiedContinuations env byName grouped group
  | not (moduleCopyContinuations (envSettings env)) = []
  | otherwise = go (Set.fromList group) 0 (concatMap callees group) []
  where
    go seen total pending copies = case pending of
      [] -> reverse copies
      name : rest
        | Set.member name seen -> go seen total rest copies
        | Just function <- Map.lookup name byName,
          copyable name,
          size <- grinExprSizeOf (grinFunctionBody function),
          size <= continuationCopyLimit,
          total + size <= groupCopyLimit ->
            go (Set.insert name seen) (total + size) (rest <> callees name) (function : copies)
        | otherwise -> go (Set.insert name seen) total rest copies
    -- A function that another group absorbs has no symbol of its own, so
    -- a copy cannot call it.
    copyable name =
      ( Set.member name (envContinuationFunctions env)
          || not
            ( Set.member name (envExportedFunctions env)
                || Map.member name (envFrameEntries env)
                || Map.member name (envThunkEntries env)
            )
      )
        && Set.notMember name (envForwardingFunctions env)
        && all (\callee -> Set.notMember callee grouped || callee `elem` group) (callees name)
    callees name = maybe [] (tailCallees . grinFunctionBody) (Map.lookup name byName)

-- | The largest continuation, in GRIN expression nodes, that a merge group
-- copies.
continuationCopyLimit :: Int
continuationCopyLimit = 24

-- | The largest sum of the sizes of the continuations that one merge group
-- copies.
groupCopyLimit :: Int
groupCopyLimit = 48

-- | The number of expression nodes in a GRIN expression.
grinExprSizeOf :: GrinExpr -> Int
grinExprSizeOf expression = 1 + sum (map grinExprSizeOf (nestedExprs expression))

-- | The functions that an expression calls in tail position.
tailCallees :: GrinExpr -> [FunctionName]
tailCallees expression =
  case expression of
    GrinCall _ name _ -> [name]
    GrinBind _ _ body -> tailCallees body
    GrinStoreRec _ body -> tailCallees body
    GrinStoreRecUnchecked _ body -> tailCallees body
    GrinIfWhnf _ ready slow -> tailCallees ready <> tailCallees slow
    GrinCase _ _ alternatives -> concatMap (tailCallees . grinAltRhs) alternatives
    _ -> []

-- | The functions that one other function reaches only by tail calls, each
-- with that caller. A function qualifies when each place that names it in
-- the program is a direct call in tail position of the same other function.
-- Then the lowering can merge it into the Lir function of its caller (see
-- 'lowerFunctionGroup'). A function that the runtime or another unit can
-- name does not qualify: an exported function, a continuation, a forwarding
-- function, and an entry of a frame or a thunk.
tailCallCallers :: LowerEnv -> GrinProgram -> Map FunctionName FunctionName
tailCallCallers env program =
  Map.fromList
        [ (callee, caller)
        | (callee, (caller, calls)) <- Map.toList candidates,
          MonoidMap.get callee occurrences == Sum calls
        ]
  where
    functions = grinFunctions program
    -- The functions that enter the objects of a program call many functions.
    -- One Lir function with all of them would be too large.
    dispatchers = foldMap (\enumeration -> Set.fromList (enumerationThunks enumeration : Map.elems (enumerationClosures enumeration))) (envEnumeration env)
    -- The functions that only one other function calls in tail position,
    -- each with that caller and the number of the calls.
    candidates = Map.mapMaybeWithKey candidate tailCalls
    candidate callee callers = case callers of
      caller : _
        | all (== caller) callers,
          caller /= callee,
          Set.notMember caller (envForwardingFunctions env),
          Set.notMember caller dispatchers,
          eligible callee ->
            Just (caller, length callers)
      _ -> Nothing
    -- Only the occurrences of the candidates are necessary, and most of the
    -- functions are not candidates.
    occurrences =
      Occurrences.countST $ \yield -> do
        let count name = when (Map.member name candidates) (yield name)
        for_ functions (mapM_ count . grinExprFunctionNames . grinFunctionBody)
        for_ (grinGlobals program) (mapM_ count . grinNodeFunctionNames . grinGlobalNode)
    tailCalls = Map.fromListWith (<>) [(callee, [grinFunctionName function]) | function <- functions, callee <- tailCallees (grinFunctionBody function)]
    eligible name =
      not
        ( Set.member name (envExportedFunctions env)
            || Set.member name (envContinuationFunctions env)
            || Set.member name (envForwardingFunctions env)
            || Map.member name (envFrameEntries env)
            || Map.member name (envThunkEntries env)
        )

-- | The members of each merge group, by the root of the group, in program
-- order. The root of a function is the first caller on its chain of callers
-- that is not itself a member. A chain that returns to itself names no
-- function outside of it, so the program cannot reach it, and its
-- functions stay apart.
tailCallGroups :: Map FunctionName FunctionName -> [FunctionName] -> Map FunctionName [FunctionName]
tailCallGroups callers names =
  Map.fromListWith (flip (<>)) [(root, [name]) | name <- names, Map.member name callers, Just root <- [rootOf Set.empty name]]
  where
    rootOf seen name
      | Set.member name seen = Nothing
      | otherwise = case Map.lookup name callers of
          Just caller -> rootOf (Set.insert name seen) caller
          Nothing -> Just name
