{-# LANGUAGE OverloadedStrings #-}

-- | An experiment: explicit reference counts in strict GRIN.
--
-- 'insertRefCounts' changes a GRIN function so that each counted variable is
-- owned, and each path consumes each owned reference exactly one time. The
-- pass runs before CPS conversion. The interpreter obeys the operations and
-- frees each object whose count gets to zero. No compiler pass uses this
-- module.
--
-- The operations are primitive calls with these names:
--
-- * @aihcDup#@ adds one reference for each argument.
-- * @aihcDrop#@ removes one reference for each argument.
-- * @aihcOpen#@ consumes its first argument, a node that a case or a fetch
--   took apart. The other arguments are the fields that the program uses. If
--   the node is unique, its fields move out. If not, the used fields get a
--   reference and the node loses one.
-- * @aihcFetch#@ consumes a node and gives all its fields. It replaces a fetch
--   in tail position.
-- * @aihcFrame#@ comes directly before a bind. Its arguments are the
--   references that the continuation of the bind owns. An exception that
--   passes the bind drops them.
--
-- A primitive and a foreign call borrow their arguments, except the arguments
-- that 'primitiveConsumes' names.
module Aihc.Grin.RefCount
  ( insertRefCounts,
    primitiveConsumes,
    dupPrimitive,
    dropPrimitive,
    openPrimitive,
    fetchPrimitive,
    framePrimitive,
  )
where

import Aihc.Grin.Syntax
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

dupPrimitive, dropPrimitive, openPrimitive, fetchPrimitive, framePrimitive :: Text
dupPrimitive = "aihcDup#"
dropPrimitive = "aihcDrop#"
openPrimitive = "aihcOpen#"
fetchPrimitive = "aihcFetch#"
framePrimitive = "aihcFrame#"

-- | Whether a primitive consumes each of its arguments.
primitiveConsumes :: Text -> [Bool]
primitiveConsumes name
  | name `elem` controlPrimitives = repeat True
  | name == "newMutVar#" = [True]
  | name `elem` ["writeMutVar#", "putMVar#", "tryPutMVar#"] = [False, True]
  | name `elem` ["writeArray#", "writeSmallArray#", "casMutVar#"] = [False, False, True]
  | name `elem` ["casArray#", "casSmallArray#"] = [False, False, False, True]
  | otherwise = repeat False

-- | The primitives that transfer control to one of their arguments.
controlPrimitives :: [Text]
controlPrimitives =
  [ "fork#",
    "prompt#",
    "aihcControl0#",
    "aihcResume#",
    "maskAsyncExceptions#",
    "maskUninterruptible#",
    "unmaskAsyncExceptions#",
    "killThread#",
    "raise#",
    "raiseIO#"
  ]

insertRefCounts :: GrinFunction -> GrinFunction
insertRefCounts function =
  function {grinFunctionBody = buildOwned (count (grinFunctionBody function)) (countedVars (grinFunctionParameters function))}

-- | An expression, its free counted variables, and the expression with
-- operations when it owns a given set of variables. The set of free variables
-- can hold globals. An owned set never holds one, and no operation names one.
data Counted = Counted
  { countedFree :: Set GrinVar,
    -- | The owned set must be a subset of the free variables.
    countedBuild :: Set GrinVar -> GrinExpr
  }

-- | Drop the owned variables that the expression does not use, then run it.
buildOwned :: Counted -> Set GrinVar -> GrinExpr
buildOwned counted owned =
  operation dropPrimitive (Set.toList (owned `Set.difference` countedFree counted)) $
    countedBuild counted (owned `Set.intersection` countedFree counted)

operation :: Text -> [GrinVar] -> GrinExpr -> GrinExpr
operation name vars body
  | null vars = body
  | otherwise = GrinBind [] (GrinPrimitiveCall (TupleRep []) name (map GrinVarValue vars)) body

isCounted :: GrinVar -> Bool
isCounted var =
  case grinVarRuntimeRep var of
    BoxedRep _ -> True
    SumRep _ -> True
    TupleRep (_ : _) -> True
    _ -> False

countedVars :: [GrinVar] -> Set GrinVar
countedVars = Set.fromList . filter isCounted

-- | The counted variables of the values, one entry for each occurrence.
occurrences :: [GrinValue] -> [GrinVar]
occurrences values = [var | GrinVarValue var <- values, isCounted var]

-- | One duplicate for each occurrence after the first one. A variable that
-- stays live after the uses gets a duplicate for the first one too.
extraReferences :: Set GrinVar -> Set GrinVar -> [GrinVar] -> [GrinVar]
extraReferences owned live used =
  concat
    [ replicate (if Set.member var live then uses else uses - 1) var
    | (var, uses) <- Map.toList (Map.fromListWith (+) [(var, 1 :: Int) | var <- used]),
      Set.member var owned
    ]

-- | An expression that consumes each occurrence of its operands.
consuming :: [GrinValue] -> GrinExpr -> Counted
consuming values expression =
  Counted (Set.fromList used) $ \owned ->
    operation dupPrimitive (extraReferences owned Set.empty used) expression
  where
    used = occurrences values

count :: GrinExpr -> Counted
count expression =
  case expression of
    GrinConstant values -> consuming values expression
    GrinStore node -> consuming (grinNodeFields node) expression
    GrinEval _ _ value -> consuming [value] expression
    GrinCall _ _ arguments -> consuming arguments expression
    GrinApply _ function arguments -> consuming (function : concat arguments) expression
    GrinThrow exception -> consuming [exception] expression
    GrinCatch _ action handler state -> consuming (action : handler : state) expression
    GrinPrimitiveCall _ name arguments
      | and (zipWith const (primitiveConsumes name) arguments) -> consuming arguments expression
    -- An operation in tail position that borrows gets names for its results,
    -- so that the drops can come after it.
    GrinPrimitiveCall rep _ _ -> count (nameResults rep expression)
    GrinForeignCallExpr foreignCall _ ->
      count (nameResults (TupleRep (grinForeignCallResultReps (grinForeignCallSignature foreignCall))) expression)
    GrinFetch _ value -> consuming [value] (GrinPrimitiveCall (TupleRep []) fetchPrimitive [value])
    -- The interpreter drops the frame when the abstract result arrives.
    GrinBind [] value body
      | Just owners <- forwardedResultUses body ->
          countBind [] value (Counted (Set.fromList (occurrences owners)) (const body))
    GrinBind vars value body
      | Just used <- borrowedOperands value -> countBorrowing vars value used (count body)
    GrinBind vars value body -> countBind vars value (count body)
    GrinStoreRec bindings body -> countStoreRec bindings (count body)
    GrinCase scrutinee binder alternatives -> countCase scrutinee binder alternatives
    -- Lowering makes no update before CPS conversion. The interpreter reports
    -- this call as unsupported.
    GrinUpdate pointer value -> count (GrinPrimitiveCall (TupleRep []) "update" [pointer, value])
    _ -> Counted Set.empty (const expression)

-- | The operands of an operation that runs in one step and does not transfer
-- control, and whether the operation consumes each one.
borrowedOperands :: GrinExpr -> Maybe [(GrinValue, Bool)]
borrowedOperands expression =
  case expression of
    GrinPrimitiveCall _ name arguments
      | name `notElem` controlPrimitives -> Just (zip arguments (primitiveConsumes name))
    GrinForeignCallExpr _ arguments -> Just [(argument, False) | argument <- arguments]
    GrinFetch _ value -> Just [(value, False)]
    _ -> Nothing

nameResults :: GrinRep -> GrinExpr -> GrinExpr
nameResults rep expression = GrinBind vars expression (GrinConstant (map GrinVarValue vars))
  where
    vars = [GrinVar "rc_result" index component | (index, component) <- zip [-3000000001, -3000000002 ..] (runtimeRepComponents rep)]

-- | Bind the results of an operation that borrows. The body owns the borrowed
-- operands too, so it drops the ones that are dead.
countBorrowing :: [GrinVar] -> GrinExpr -> [(GrinValue, Bool)] -> Counted -> Counted
countBorrowing vars value operands body =
  Counted (Set.fromList (borrowed <> consumed) <> bodyFree) build
  where
    borrowed = occurrences [operand | (operand, False) <- operands]
    consumed = occurrences [operand | (operand, True) <- operands]
    bodyFree = countedFree body `Set.difference` Set.fromList vars
    results = countedVars vars
    build owned =
      frame $ case (value, borrowed) of
        (GrinFetch {}, [node])
          | Set.member node owned -> GrinBind vars value (openNode node)
        _ -> GrinBind vars value (buildOwned body (kept <> results))
      where
        live = Set.fromList borrowed <> bodyFree
        kept = owned `Set.intersection` live
        -- putMVar# and takeMVar# can suspend the thread, and a primitive
        -- can raise.
        frame expression = operation dupPrimitive (extraReferences owned live consumed) $
          case value of
            GrinPrimitiveCall _ name _
              | name `elem` suspendingPrimitives -> operation framePrimitive (Set.toList kept) expression
            _ -> expression
        openNode node
          | Set.member node bodyFree =
              operation dupPrimitive used (buildOwned body (kept <> Set.fromList used))
          | otherwise =
              operation openPrimitive (node : used) (buildOwned body (Set.delete node kept <> Set.fromList used))
        used = Set.toList (results `Set.intersection` countedFree body)

suspendingPrimitives :: [Text]
suspendingPrimitives = ["takeMVar#", "readMVar#", "putMVar#", "yield#", "awaitIO#"]

countBind :: [GrinVar] -> GrinExpr -> Counted -> Counted
countBind vars value body =
  Counted (countedFree first <> bodyFree) $ \owned ->
    let kept = owned `Set.intersection` bodyFree
        given = owned `Set.intersection` countedFree first
        frame
          | isAllocation value = id
          | otherwise = operation framePrimitive (Set.toList kept)
     in operation dupPrimitive (Set.toList (kept `Set.intersection` given)) $
          frame $
            GrinBind vars (countedBuild first given) $
              buildOwned body (kept <> countedVars vars)
  where
    first = count value
    bodyFree = countedFree body `Set.difference` Set.fromList vars
    isAllocation expression =
      case expression of
        GrinConstant _ -> True
        GrinStore _ -> True
        _ -> False

-- | The allocation gives each member one reference for the body, and it adds
-- the references inside the group.
countStoreRec :: [(GrinVar, GrinNode)] -> Counted -> Counted
countStoreRec bindings body =
  Counted ((Set.fromList used <> countedFree body) `Set.difference` members) $ \owned ->
    operation dupPrimitive (extraReferences owned (countedFree body) used) $
      GrinStoreRec bindings $
        buildOwned body ((owned `Set.intersection` countedFree body) <> members)
  where
    members = Set.fromList (map fst bindings)
    used = filter (`Set.notMember` members) (occurrences (concatMap (grinNodeFields . snd) bindings))

-- | The case binder and the binder of a default alternative name the
-- scrutinee, so each of them needs its own reference only when more than one
-- of the names is live.
countCase :: GrinValue -> GrinVar -> [GrinAlt] -> Counted
countCase scrutinee binder alternatives =
  Counted (Set.fromList scrutineeVars <> foldMap alternativeFree counted) $ \owned ->
    GrinCase scrutinee binder [alternative {grinAltRhs = build owned alternative rhs} | (alternative, rhs) <- counted]
  where
    scrutineeVars = occurrences [scrutinee]
    counted = [(alternative, count (grinAltRhs alternative)) | alternative <- alternatives]
    alternativeFree (alternative, rhs) = countedFree rhs `Set.difference` Set.fromList (binder : grinAltBinders alternative)
    build owned alternative rhs =
      case scrutineeVars of
        [var]
          | Set.member var owned ->
              case filter (`Set.member` countedFree rhs) (List.nub (var : aliases)) of
                [] -> operation openPrimitive (var : used) (buildOwned rhs (others <> Set.fromList used))
                first : rest ->
                  -- The dup names the scrutinee, because each name has the
                  -- same value.
                  operation dupPrimitive (map (const var) rest <> used) (buildOwned rhs (others <> Set.fromList (first : rest) <> Set.fromList used))
          | otherwise -> borrowedScrutinee
        _ -> borrowedScrutinee
      where
        others = owned `Set.difference` Set.fromList scrutineeVars
        (fieldBinders, defaultBinders) =
          case grinAltCon alternative of
            GrinDefaultAlt -> ([], grinAltBinders alternative)
            _ -> (grinAltBinders alternative, [])
        aliases = filter isCounted (binder : defaultBinders)
        used = Set.toList (countedVars fieldBinders `Set.intersection` countedFree rhs)
        -- A global or a literal. Each name that the alternative uses gets a
        -- reference of its own.
        borrowedScrutinee =
          let names = used <> filter (`Set.member` countedFree rhs) (List.nub aliases)
           in operation dupPrimitive names (buildOwned rhs (owned <> Set.fromList names))
