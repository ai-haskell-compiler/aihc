{-# LANGUAGE OverloadedStrings #-}

-- | The entries of the thunks of a program whose thunks update themselves.
-- See 'Aihc.Grin.Cps.ThunkUpdates'.
module Aihc.Grin.ThunkEntry
  ( separateThunkEntries,
  )
where

import Aihc.Grin.Analysis (maximumProgramVarUnique)
import Aihc.Grin.Cps (grinExprSize, returnedNode, updateNodeWords)
import Aihc.Grin.Simplify (freshGrinVar, renameBody)
import Aihc.Grin.Syntax
import Control.Monad.Trans.State.Strict (evalState)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set

-- | Give each thunk an entry that only thunks use. When a call or a closure
-- also uses the entry, or the entry is in another unit, the thunk gets a new
-- entry. The new entry is a copy of a small function that returns a new
-- node, because the node can then replace the thunk. Otherwise it calls the
-- function. The result has the entries of all thunks.
separateThunkEntries :: GrinProgram -> (GrinProgram, Set FunctionName)
separateThunkEntries program =
  ( program
      { grinFunctions = [function {grinFunctionBody = mapExprNodes rename (grinFunctionBody function)} | function <- functions] <> wrappers,
        grinGlobals = [global {grinGlobalNode = rename (grinGlobalNode global)} | global <- grinGlobals program]
      },
    (thunks `Set.difference` Map.keysSet replacements) <> Set.fromList (Map.elems replacements)
  )
  where
    functions = grinFunctions program
    nodes = map grinGlobalNode (grinGlobals program) <> concatMap (grinExprNodes . grinFunctionBody) functions
    thunks = Set.fromList [name | GrinNode (GrinThunk name) _ <- nodes]
    used =
      Set.fromList ([name | GrinNode (GrinClosure name _) _ <- nodes] <> grinExportedFunctions program)
        <> foldMap (calledFunctions . grinFunctionBody) functions
    signatures =
      Map.fromList
        ( [(grinFunctionName function, (map grinVarRuntimeRep (grinFunctionParameters function), grinFunctionResultRep function)) | function <- functions]
            <> [(grinExternName extern, (grinExternParameters extern, grinExternResultRep extern)) | extern <- grinExternFunctions program]
        )
    definitions = Map.fromList [(grinFunctionName function, function) | function <- functions]
    shared = Set.filter (\name -> Set.member name used || Map.notMember name definitions) thunks
    (_, replacements) = Set.foldl' replace (functionNamesFrom (Map.keysSet signatures), Map.empty) shared
    replace (names, known) name =
      let (candidate, names') = claimFunctionName (unFunctionName name <> "_thunk") names
       in (names', Map.insert name candidate known)
    wrappers =
      [ GrinFunction
          { grinFunctionName = wrapper,
            grinFunctionParameters = parameters,
            grinFunctionResultRep = resultRep,
            grinFunctionBody = body
          }
      | (wrapper, resultRep, parameters, body) <- evalState (traverse entry (Map.toList replacements)) (1 + maximumProgramVarUnique program)
      ]
    entry (name, wrapper) = case Map.lookup name definitions of
      Just function
        | returnsNode (grinFunctionBody function),
          grinExprSize (grinFunctionBody function) <= thunkEntryCopyLimit -> do
            parameters <- traverse freshGrinVar (grinFunctionParameters function)
            body <- renameBody (Map.fromList (zip (grinFunctionParameters function) parameters)) (grinFunctionBody function)
            pure (wrapper, grinFunctionResultRep function, parameters, mapExprNodes rename body)
      _ -> do
        let (reps, resultRep) = Map.findWithDefault ([], ResultRep (BoxedRep Lifted)) name signatures
        parameters <- traverse (freshGrinVar . GrinVar "$thunk_field" 0) reps
        pure (wrapper, resultRep, parameters, GrinCall resultRep name (map GrinVarValue parameters))
    rename node =
      case grinNodeTag node of
        GrinThunk name -> node {grinNodeTag = GrinThunk (Map.findWithDefault name name replacements)}
        _ -> node

calledFunctions :: GrinExpr -> Set FunctionName
calledFunctions expression =
  case expression of
    GrinCall _ name _ -> Set.singleton name
    GrinBind _ value body -> calledFunctions value <> calledFunctions body
    GrinStoreRec _ body -> calledFunctions body
    GrinCase _ _ alternatives -> foldMap (calledFunctions . grinAltRhs) alternatives
    _ -> Set.empty

-- | Whether a path of an expression ends in a new node that can replace a
-- thunk.
returnsNode :: GrinExpr -> Bool
returnsNode expression
  | isJust (returnedNode expression >>= updateNodeWords) = True
  | otherwise = case expression of
      GrinBind _ _ body -> returnsNode body
      GrinStoreRec _ body -> returnsNode body
      GrinCase _ _ alternatives -> any (returnsNode . grinAltRhs) alternatives
      _ -> False

-- | The largest function, in the nodes of 'grinExprSize', that a thunk entry
-- copies.
thunkEntryCopyLimit :: Int
thunkEntryCopyLimit = 80
