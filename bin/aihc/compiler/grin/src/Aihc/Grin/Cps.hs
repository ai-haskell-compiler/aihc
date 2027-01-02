{-# LANGUAGE OverloadedStrings #-}

-- | Convert direct-style GRIN into explicit continuation-passing style.
--
-- Computation entries receive an ordinary heap closure as their hidden final
-- parameter. Generated continuation entries consume one logical result and
-- never return. Consequently every potentially transferring operation is in
-- tail position and the runtime never needs a continuation stack.
module Aihc.Grin.Cps
  ( CpsGrinProgram,
    CpsGrinError (..),
    ContinuationFrameKind (..),
    continuationFrameKindCode,
    cpsContinuationFrames,
    cpsContinuationFunctions,
    cpsFunctionContinuations,
    cpsGrinProgram,
    cpsUpdatingThunks,
    cpsEnumeration,
    ThunkUpdate (..),
    EvalDispatch (..),
    Enumeration (..),
    mapEnumeration,
    SlotClass (..),
    slotClass,
    toCpsGrin,
    toCpsGrinWith,
    restrictDispatch,
    returnedNode,
    updateNodeWords,
    grinExprSize,
  )
where

import Aihc.Grin.Analysis (NodeHolders, freeExprVars, freeNodeVars, freeValueVars, holdsPointer, immutableTag, keepsNoOtherField, maximumProgramVarUnique, nodeHolders)
import Aihc.Grin.Anf (normalizeGrinProgram)
import Aihc.Grin.Dce (dceGrinProgram)
import Aihc.Grin.Syntax
import Aihc.Util.Occurrences qualified as Occurrences
import Control.Monad (foldM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalState, evalStateT, get, gets, modify', put, runStateT)
import Data.Foldable (for_)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, maybeToList)
import Data.Monoid (Sum)
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | A GRIN program whose computation entries and control transfers obey the
-- CPS calling convention. The metadata distinguishes computation entries from
-- continuation entries without polluting direct GRIN syntax.
data CpsGrinProgram = CpsGrinProgram
  { cpsGrinProgram :: !GrinProgram,
    cpsContinuationFunctions :: !(Set FunctionName),
    cpsContinuationFrames :: !(Map FunctionName ContinuationFrameKind),
    cpsFunctionContinuations :: !(Map FunctionName GrinVar),
    -- | The entries of the thunks that update themselves. Such an entry
    -- takes the pointer of its thunk after the fields, and then the hidden
    -- continuation. See 'toCpsGrinWith'.
    cpsUpdatingThunks :: !(Set FunctionName),
    -- | The functions that enter the thunks and the closures of the program
    -- for the runtime. See 'Enumeration'.
    cpsEnumeration :: !(Maybe Enumeration)
  }
  deriving (Eq, Show, Read)

-- | Runtime-visible kinds of continuation frame. Field zero of every such
-- closure is its parent continuation. The explicit kind lets exception
-- unwinding inspect frames without relying on backend labels or code pointers.
data ContinuationFrameKind
  = ContinuationFrameNormal
  | ContinuationFrameCatch
  | ContinuationFrameUpdate
  | ContinuationFrameStop
  | -- | The delimiter of @prompt#@: @[parent, tag]@. Exception unwinding
    -- passes through it like a normal frame; @control0#@ captures up to it.
    ContinuationFramePrompt
  | -- | Pass an abstract result to the parent without a read of the result.
    ContinuationFrameForward
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Stable value stored in the shared runtime info-table ABI. Zero is reserved
-- for closures that are not continuation frames. The C runtime reserves code 4
-- for a restore-mask frame. GRIN does not make that frame, thus code 4 is
-- absent here.
continuationFrameKindCode :: Maybe ContinuationFrameKind -> Int
continuationFrameKindCode frameKind =
  case frameKind of
    Nothing -> 0
    Just ContinuationFrameNormal -> 1
    Just ContinuationFrameCatch -> 2
    Just ContinuationFrameUpdate -> 3
    Just ContinuationFrameStop -> 5
    Just ContinuationFramePrompt -> 6
    Just ContinuationFrameForward -> 7

data CpsGrinError
  = CpsGrinAlreadyTransformed !FunctionName
  | CpsGrinInvalidContinuationParent !FunctionName
  | -- | A function with a forwarded result placed a value in tail position.
    -- Only a call or an explicit forward can end such a function. The linter checks this rule before CPS.
    CpsGrinForwardedDirectResult !FunctionName
  deriving (Eq, Show)

data CpsState = CpsState
  { cpsNextVarUnique :: !Int,
    cpsUsedFunctionNames :: !FunctionNames,
    cpsGeneratedFunctionsRev :: ![GrinFunction],
    cpsContinuationFramesState :: !(Map FunctionName ContinuationFrameKind),
    cpsComputationContinuations :: !(Map FunctionName GrinVar),
    -- | The position of each parameter of the function that the pass
    -- transforms, with its continuation after the parameters. See
    -- 'orderCaptures'.
    cpsParameterOrder :: !(Map GrinVar Int),
    -- | The variables of the function that a fetch from a constructor or
    -- a closure bound, or an alternative of a constructor: the tag, the
    -- pointer, and every variable of that fetch or alternative. See
    -- 'rematerialize'.
    cpsFetchedFields :: !(Map GrinVar (GrinNodeTag, GrinVar, [GrinVar])),
    -- | The constructors whose index the program knows. A fetch needs the
    -- index for the tag of the pointer.
    cpsKnownConstructors :: !(Set Text),
    -- | The evaluated value of a variable, for each evaluation that writes
    -- its result back. See 'harmlessValue'.
    cpsEvaluated :: !(Map GrinVar [GrinVar]),
    -- | The variables of each fetch from a pointer. See 'harmlessValue'.
    cpsFetchedFrom :: !(Map GrinVar [[GrinVar]]),
    -- | The fields that keep their own node alive. See 'nodeHolders'.
    cpsNodeHolders :: !NodeHolders,
    -- | The functions that never return. See 'neverReturns'.
    cpsDiverging :: !(Set FunctionName),
    -- | The entries of the thunks that update themselves.
    cpsSelfUpdating :: !(Set FunctionName),
    -- | The entries of the thunks that one evaluation at most enters. They
    -- are in 'cpsSelfUpdating' too, because they have the same parameters.
    cpsSingleEntry :: !(Set FunctionName),
    -- | The function that enters all thunks, if the thunks are enumerated.
    cpsEvalEntry :: !(Maybe FunctionName),
    -- | The continuation variables that are update frames, or a forward
    -- frame of the stack in front of one, with the entry of the thunk.
    cpsUpdateFrames :: !(Map GrinVar FunctionName),
    -- | The words of the largest node that replaces a thunk of an entry.
    cpsUpdateWords :: !(Map FunctionName Int)
  }

-- | The functions that select the function of an object by the tag of the
-- object, and call it. The program has no indirect call of a thunk or of a
-- closure when it has these functions.
data Enumeration = Enumeration
  { -- | Takes an object and a continuation, and calls the entry of the
    -- object if the object is a thunk of the program.
    enumerationThunks :: !FunctionName,
    -- | Takes a closure that needs one more argument group, the values of
    -- the group, and a continuation. There is one function for each layout
    -- of the last group of a closure of the program.
    enumerationClosures :: !(Map [SlotClass] FunctionName)
  }
  deriving (Eq, Show, Read)

mapEnumeration :: (FunctionName -> FunctionName) -> Enumeration -> Enumeration
mapEnumeration rename enumeration =
  Enumeration
    { enumerationThunks = rename (enumerationThunks enumeration),
      enumerationClosures = Map.map rename (enumerationClosures enumeration)
    }

-- | The kinds of argument that an application distinguishes.
data SlotClass
  = SlotObject
  | SlotAddress
  | SlotWord
  deriving (Eq, Ord, Show, Read)

slotClass :: GrinRep -> SlotClass
slotClass runtimeRep =
  case runtimeRep of
    BoxedRep _ -> SlotObject
    AddrRep -> SlotAddress
    _ -> SlotWord

-- | The thunks of a program and the functions that enter them. See
-- 'Aihc.Grin.Enumerate.enumerateEvalApply'.
data EvalDispatch = EvalDispatch
  { -- | The entries of all thunks. Only thunks use them.
    dispatchThunks :: !(Set FunctionName),
    -- | The entries of the thunks that one evaluation at most enters. Such a
    -- thunk does not update itself.
    dispatchSingleEntry :: !(Set FunctionName),
    -- | The thunks that each function of an 'EvalEnter' can get.
    dispatchEvals :: !(Map FunctionName (Set FunctionName)),
    -- | The name of the function for all thunks.
    dispatchAll :: !FunctionName
  }
  deriving (Eq, Show)

-- | The dispatch data without the thunks that the program does not have.
restrictDispatch :: GrinProgram -> EvalDispatch -> EvalDispatch
restrictDispatch program dispatch =
  dispatch
    { dispatchThunks = Set.intersection defined (dispatchThunks dispatch),
      dispatchEvals = Map.map (Set.intersection defined) (dispatchEvals dispatch)
    }
  where
    defined = Set.fromList (map grinFunctionName (grinFunctions program))

-- | How a program writes the result of a thunk into the thunk.
data ThunkUpdate
  = -- | Each evaluation pushes an update frame, and the thunk becomes an
    -- indirection to its result.
    EvaluationUpdates
  | -- | Each thunk updates itself. The entry of a thunk gets the pointer of
    -- the thunk. When the entry makes a new node, the node replaces the
    -- thunk. This needs the whole program: a thunk of another unit does
    -- not update itself, and no evaluation does it. Each evaluation selects
    -- the entry of its thunk by the tag of the thunk.
    ThunkUpdates !EvalDispatch
  deriving (Eq, Show)

type CpsM = StateT CpsState (Either CpsGrinError)

toCpsGrin :: GrinProgram -> Either CpsGrinError CpsGrinProgram
toCpsGrin = toCpsGrinWith EvaluationUpdates

toCpsGrinWith :: ThunkUpdate -> GrinProgram -> Either CpsGrinError CpsGrinProgram
toCpsGrinWith thunkUpdate sourceProgram = do
  (functions, finalState) <- runStateT (mapM transformFunction sourceFunctions) initialState
  let continuationFrames = cpsContinuationFramesState finalState
      (joined, joinedContinuations) =
        mergeFrameContinuations
          (Map.keysSet continuationFrames)
          (grinGlobals program)
          (functions <> reverse (cpsGeneratedFunctionsRev finalState))
          (cpsComputationContinuations finalState)
      pad = padThunkNode (cpsUpdateWords finalState)
  (dispatchers, enumeration) <- case thunkUpdate of
    EvaluationUpdates -> pure ([], Nothing)
    ThunkUpdates dispatch -> evalStateT (dispatchFunctions dispatch program (Map.keysSet continuationFrames) joined) finalState
  let merged = joined <> map fst dispatchers
      continuations = Map.fromList [(grinFunctionName function, continuation) | (function, continuation) <- dispatchers] <> joinedContinuations
  pure
    CpsGrinProgram
      { cpsGrinProgram =
          program
            { grinFunctions = [function {grinFunctionBody = mapExprNodes pad (grinFunctionBody function)} | function <- merged],
              grinGlobals = [global {grinGlobalNode = pad (grinGlobalNode global)} | global <- grinGlobals program],
              -- An extern function is a computation entry of its own unit,
              -- so it takes the continuation as its last parameter too.
              grinExternFunctions =
                [ extern {grinExternParameters = grinExternParameters extern <> [liftedGrinRep]}
                | extern <- grinExternFunctions program
                ]
            },
        cpsContinuationFunctions = Map.keysSet continuationFrames,
        cpsContinuationFrames = continuationFrames,
        cpsFunctionContinuations = continuations,
        cpsUpdatingThunks = updatingThunks,
        cpsEnumeration = enumeration
      }
  where
    (program, updatingThunks) =
      case thunkUpdate of
        EvaluationUpdates -> (dropDeadCode (normalizeGrinProgram sourceProgram), Set.empty)
        ThunkUpdates dispatch -> (dropDeadCode (normalizeGrinProgram sourceProgram), dispatchThunks dispatch)
    sourceFunctions = grinFunctions program
    (dispatchNames, evalEntry) =
      case thunkUpdate of
        EvaluationUpdates -> (Set.empty, Nothing)
        ThunkUpdates dispatch -> (Set.insert (dispatchAll dispatch) (Map.keysSet (dispatchEvals dispatch)), Just (dispatchAll dispatch))
    initialState =
      CpsState
        { cpsNextVarUnique = 1 + maximumProgramVarUnique program,
          cpsUsedFunctionNames = functionNamesFrom (dispatchNames <> Set.fromList (map grinFunctionName sourceFunctions <> map grinExternName (grinExternFunctions program))),
          cpsGeneratedFunctionsRev = [],
          cpsContinuationFramesState = Map.fromList [(grinUpdateFrameFunction, ContinuationFrameUpdate) | thunkUpdate /= EvaluationUpdates],
          cpsComputationContinuations = Map.empty,
          cpsParameterOrder = Map.empty,
          cpsFetchedFields = Map.empty,
          cpsKnownConstructors = Set.fromList (map grinConstructorName (grinConstructors program)) <> Map.keysSet (grinImportedConstructors program),
          cpsEvaluated = Map.empty,
          cpsFetchedFrom = Map.empty,
          cpsNodeHolders = nodeHolders program,
          cpsDiverging = neverReturns sourceFunctions,
          cpsSelfUpdating = updatingThunks,
          cpsSingleEntry = case thunkUpdate of
            EvaluationUpdates -> Set.empty
            ThunkUpdates dispatch -> dispatchSingleEntry dispatch,
          cpsEvalEntry = evalEntry,
          cpsUpdateFrames = Map.empty,
          cpsUpdateWords = Map.empty
        }

-- | The functions that enter the thunks and the closures of a program, with
-- their continuation parameters. See 'Enumeration'.
dispatchFunctions :: EvalDispatch -> GrinProgram -> Set FunctionName -> [GrinFunction] -> CpsM ([(GrinFunction, GrinVar)], Maybe Enumeration)
dispatchFunctions dispatch program frames functions = do
  evals <- traverse (uncurry enterThunks) (Map.toList (Map.insert (dispatchAll dispatch) (dispatchThunks dispatch) (dispatchEvals dispatch)))
  closures <- Map.traverseWithKey enterClosures lastGroups
  pure
    ( evals <> Map.elems closures,
      Just
        Enumeration
          { enumerationThunks = dispatchAll dispatch,
            enumerationClosures = Map.map (grinFunctionName . fst) closures
          }
    )
  where
    parameters =
      Map.fromList
        ( [(grinFunctionName function, grinFunctionParameters function) | function <- functions]
            <> [ (grinExternName extern, [GrinVar "$extern" index rep | (index, rep) <- zip [0 ..] (grinExternParameters extern)] <> [GrinVar "$extern_return" 0 liftedGrinRep])
               | extern <- grinExternFunctions program
               ]
        )
    nodes = map grinGlobalNode (grinGlobals program) <> concatMap (grinExprNodes . grinFunctionBody) functions
    -- The closures of the program by the layout of their last group.
    lastGroups =
      Map.fromListWith
        (<>)
        [ (map slotClass (last layouts), Map.singleton name (last layouts))
        | GrinNode (GrinClosure name layouts@(_ : _)) _ <- nodes,
          Set.notMember name frames
        ]
    copy var = freshVar (grinVarName var) (grinVarRuntimeRep var)
    enterThunks name thunks = do
      object <- freshVar "$thunk" liftedGrinRep
      binder <- freshVar "$thunk" liftedGrinRep
      continuation <- freshVar "$cps_return" liftedGrinRep
      alternatives <- mapM (thunkAlternative object continuation) [(thunk, vars) | thunk <- Set.toAscList thunks, Just vars <- [Map.lookup thunk parameters]]
      let other = GrinAlt GrinDefaultAlt [] (GrinCpsEval EvalUpdate liftedGrinRep (GrinVarValue object) (GrinVarValue continuation))
      pure (dispatcher name [object] continuation (GrinCase (GrinVarValue object) binder (alternatives <> [other])))
    -- The entry of a thunk takes the thunk and the continuation after the
    -- fields.
    thunkAlternative object continuation (thunk, vars) = do
      fields <- mapM copy (take (length vars - 2) vars)
      pure (GrinAlt (GrinTagAlt (GrinThunk thunk)) fields (GrinCall (ResultRep cpsResultRep) thunk (map GrinVarValue (fields <> [object, continuation]))))
    enterClosures shape members = do
      name <- freshFunctionName "$enter_closure"
      function <- freshVar "$function" liftedGrinRep
      binder <- freshVar "$function" liftedGrinRep
      arguments <- mapM (freshVar "$argument" . classRep) shape
      continuation <- freshVar "$cps_return" liftedGrinRep
      alternatives <- mapM (closureAlternative arguments continuation) [(member, layout, vars) | (member, layout) <- Map.toAscList members, Just vars <- [Map.lookup member parameters]]
      let other = GrinAlt GrinDefaultAlt [] (GrinCase (GrinVarValue function) binder [])
      pure (dispatcher name (function : arguments) continuation (GrinCase (GrinVarValue function) binder (alternatives <> [other])))
    closureAlternative arguments continuation (member, layout, vars) = do
      fields <- mapM copy (take (length vars - length layout - 1) vars)
      pure (GrinAlt (GrinTagAlt (GrinClosure member [layout])) fields (GrinCall (ResultRep cpsResultRep) member (map GrinVarValue (fields <> arguments <> [continuation]))))
    dispatcher name arguments continuation body =
      ( GrinFunction
          { grinFunctionName = name,
            grinFunctionParameters = arguments <> [continuation],
            grinFunctionResultRep = ResultRep cpsResultRep,
            grinFunctionBody = body
          },
        continuation
      )
    classRep slot =
      case slot of
        SlotObject -> liftedGrinRep
        SlotAddress -> AddrRep
        SlotWord -> WordRep

-- | Put the body of a continuation function in the entry of its frame,
-- when the body of that entry is only a call of the function and nothing
-- else names the function.
--
-- The entry of a frame reads the values the frame saved, and its body
-- calls the function of the code after the call with them. A frame of a
-- loop with many live values, such as the state of @processFile@ in
-- @aihc-cpp@, then moved each value two times: from the frame into the
-- argument registers and the stack slots of the call, and from there to
-- the registers of the function. With the body in the entry, each value
-- goes from the frame where the code needs it.
--
-- The parameters of the function are bound to the arguments of the call,
-- and the entry takes the continuation of the function, when the function
-- has one. Each name is unique, so the body needs no new names.
mergeFrameContinuations :: Set FunctionName -> [GrinGlobal] -> [GrinFunction] -> Map FunctionName GrinVar -> ([GrinFunction], Map FunctionName GrinVar)
mergeFrameContinuations frames globals functions continuations =
  ( [ maybe function (\(target, arguments) -> function {grinFunctionBody = GrinBind (grinFunctionParameters target) (GrinConstant arguments) (grinFunctionBody target)}) (Map.lookup (grinFunctionName function) merges)
    | function <- functions,
      Set.notMember (grinFunctionName function) moved
    ],
    List.foldl' moveContinuation continuations (Map.toList merges)
  )
  where
    byName = Map.fromList [(grinFunctionName function, function) | function <- functions]
    references :: MonoidMap FunctionName (Sum Int)
    references =
      Occurrences.count
        ( [name | function <- functions, name <- grinExprFunctionNames (grinFunctionBody function)]
            <> [name | global <- globals, name <- grinNodeFunctionNames (grinGlobalNode global)]
        )
    merges =
      Map.fromList
        [ (grinFunctionName function, (target, arguments))
        | function <- functions,
          Set.member (grinFunctionName function) frames,
          GrinCall rep callee arguments <- [grinFunctionBody function],
          callee /= grinFunctionName function,
          Set.notMember callee frames,
          MonoidMap.get callee references == 1,
          Just target <- [Map.lookup callee byName],
          grinFunctionResultRep target == rep,
          grinFunctionResultRep function == rep,
          length (grinFunctionParameters target) == length arguments
        ]
    moved = Set.fromList [grinFunctionName target | (target, _) <- Map.elems merges]
    moveContinuation current (frame, (target, _)) =
      case Map.lookup (grinFunctionName target) current of
        Just continuation -> Map.insert frame continuation (Map.delete (grinFunctionName target) current)
        Nothing -> current

-- | Make a thunk large enough for the nodes that can replace it. The new
-- fields are zero, and the entry of the thunk does not read them.
padThunkNode :: Map FunctionName Int -> GrinNode -> GrinNode
padThunkNode updateWords node =
  case grinNodeTag node of
    GrinThunk name
      | Just required <- Map.lookup name updateWords ->
          -- A thunk has a header before its fields. Its first field also holds
          -- the owner and the value. See 'Aihc.Grin.Gc.ThunkLayout'.
          node {grinNodeFields = fields <> replicate (required - 1 - length fields) (GrinLitValue (GrinLitInt IntRep 0))}
    _ -> node
  where
    fields = grinNodeFields node

-- | The words of a node that can replace a thunk: a saturated constructor or
-- a function closure of a moderate size. A larger node would make each
-- thunk of the entry too large.
updateNodeWords :: GrinNode -> Maybe Int
updateNodeWords node =
  case grinNodeTag node of
    GrinConstructor _ 0 | fits -> Just nodeSize
    GrinClosure _ (_ : _) | fits -> Just nodeSize
    _ -> Nothing
  where
    nodeSize = 1 + length (grinNodeFields node)
    fits = nodeSize > 1 && nodeSize <= updateNodeLimit

updateNodeLimit :: Int
updateNodeLimit = 8

-- | End a thunk with a new node. See 'GrinCpsUpdate'.
updateWithNode :: FunctionName -> [GrinValue] -> GrinNode -> Int -> CpsM GrinExpr
updateWithNode entry place node nodeSize = do
  modify' (\state -> state {cpsUpdateWords = Map.insertWith max entry nodeSize (cpsUpdateWords state)})
  pure (GrinCpsUpdate entry place node)

-- | The new node that an expression returns, if it does nothing else.
returnedNode :: GrinExpr -> Maybe GrinNode
returnedNode expression =
  case expression of
    GrinStore node -> Just node
    GrinBind [var] (GrinStore node) (GrinConstant [GrinVarValue result]) | result == var -> Just node
    _ -> Nothing

-- | Transform the body of a thunk that updates itself. The body needs no
-- update frame while it runs only direct code. Each path that ends in a new
-- node replaces the thunk and continues. Another path pushes an update frame
-- at the first operation that is not direct.
--
-- A safe foreign call also needs the update frame. Other threads can run
-- during the call, and the runtime claims the thunk of each update frame
-- before that. Without the frame, a different thread starts the thunk again,
-- and the call runs two times.
transformThunk :: FunctionName -> GrinVar -> Set GrinVar -> GrinResultRep -> GrinValue -> GrinExpr -> CpsM GrinExpr
transformThunk entry thunk bound resultRep continuation expression =
  case expression of
    _
      | Just node <- returnedNode expression,
        Just nodeSize <- updateNodeWords node ->
          updateWithNode entry [GrinVarValue thunk, continuation] node nodeSize
    GrinBind resultVars valueExpression body
      | isDirectExpression valueExpression,
        not (isSafeForeignCall valueExpression) -> do
          recordFetch resultVars valueExpression
          GrinBind resultVars valueExpression <$> transformThunk entry thunk (bound <> Set.fromList resultVars) resultRep continuation body
    GrinStoreRec bindings body ->
      GrinStoreRec bindings <$> transformThunk entry thunk (bound <> Set.fromList (map fst bindings)) resultRep continuation body
    GrinCase scrutinee binder alternatives ->
      GrinCase scrutinee binder <$> mapM transformAlternative alternatives
      where
        transformAlternative alternative = do
          rhs <-
            withAlternativeFacts scrutinee binder alternative $
              transformThunk entry thunk (bound <> Set.fromList (binder : grinAltBinders alternative)) resultRep continuation (grinAltRhs alternative)
          pure alternative {grinAltRhs = rhs}
    _ -> do
      frame <- freshVar "$cps_update" liftedGrinRep
      modify' (\state -> state {cpsUpdateFrames = Map.insert frame entry (cpsUpdateFrames state)})
      body <- transformTail entry (Set.insert frame bound) resultRep (GrinVarValue frame) expression
      pure (GrinBind [frame] (GrinStore (GrinNode (GrinClosure grinUpdateFrameFunction [[liftedGrinRep]]) [continuation, GrinVarValue thunk])) body)

-- | The fields of one object, in addition to the known fields.
fetchedFields :: GrinNodeTag -> GrinVar -> [GrinVar] -> Map GrinVar (GrinNodeTag, GrinVar, [GrinVar]) -> Map GrinVar (GrinNodeTag, GrinVar, [GrinVar])
fetchedFields tag pointer fields known =
  List.foldl' (\current var -> Map.insert var (tag, pointer, fields) current) known fields

-- | Remember the fields that a fetch read. See 'rematerialize'.
recordFetch :: [GrinVar] -> GrinExpr -> CpsM ()
recordFetch resultVars valueExpression =
  case valueExpression of
    GrinFetch tag (GrinVarValue pointer)
      | immutableTag tag ->
          modify' $ \state ->
            state
              { cpsFetchedFields = fetchedFields tag pointer resultVars (cpsFetchedFields state),
                cpsFetchedFrom = Map.insertWith (<>) pointer [resultVars] (cpsFetchedFrom state)
              }
    _ -> pure ()

transformFunction :: GrinFunction -> CpsM GrinFunction
transformFunction function = do
  continuation <- freshVar "$cps_return" liftedGrinRep
  updating <- gets (Set.member (grinFunctionName function) . cpsSelfUpdating)
  single <- gets (Set.member (grinFunctionName function) . cpsSingleEntry)
  thunk <- if updating then Just <$> freshVar "$cps_thunk" liftedGrinRep else pure Nothing
  let -- Nothing reads the value of a single-entry thunk from the thunk. Thus
      -- its body gives the value directly to the continuation.
      updated = if single then Nothing else thunk
      parameters = grinFunctionParameters function <> maybeToList thunk
      bound = Set.fromList (continuation : parameters)
  modify' (\state -> state {cpsParameterOrder = Map.fromList (zip (parameters <> [continuation]) [0 ..]), cpsFetchedFields = Map.empty, cpsEvaluated = Map.empty, cpsFetchedFrom = Map.empty})
  body <-
    maybe (transformTail (grinFunctionName function)) (transformThunk (grinFunctionName function)) updated
      bound
      (grinFunctionResultRep function)
      (GrinVarValue continuation)
      (grinFunctionBody function)
  modify' $ \state ->
    state
      { cpsComputationContinuations =
          Map.insert (grinFunctionName function) continuation (cpsComputationContinuations state)
      }
  pure
    function
      { grinFunctionParameters = parameters <> [continuation],
        grinFunctionBody = body
      }

transformTail :: FunctionName -> Set GrinVar -> GrinResultRep -> GrinValue -> GrinExpr -> CpsM GrinExpr
transformTail parent bound resultRep continuation expression = do
  updateFrames <- gets cpsUpdateFrames
  evalEntry <- gets cpsEvalEntry
  case expression of
    _
      | GrinVarValue frame <- continuation,
        Just entry <- Map.lookup frame updateFrames,
        Just node <- returnedNode expression,
        Just nodeSize <- updateNodeWords node ->
          updateWithNode entry [continuation] node nodeSize
    GrinConstant values -> pure (GrinContinue continuation values)
    GrinBind resultVars (GrinCase scrutinee binder alternatives) body -> do
      -- The continuation of the bind runs after every alternative. Copying
      -- it into each one is what would make the size of a term multiply
      -- through nested cases, so it is copied only while a copy costs no
      -- more than the call that shares it.
      afterCase <- if worthSharing then shareBody else pure body
      GrinCase scrutinee binder <$> mapM (transformBoundAlternative afterCase) alternatives
      where
        transformBoundAlternative afterCase alternative = do
          let alternativeBound = bound <> Set.fromList (binder : grinAltBinders alternative)
          rhs <-
            withAlternativeFacts scrutinee binder alternative $
              transformTail
                parent
                alternativeBound
                resultRep
                continuation
                (bindAtTail resultVars (grinAltRhs alternative) afterCase)
          pure alternative {grinAltRhs = rhs}
        -- A join point takes the pointer of an object in place of two or
        -- more of its fields, as a continuation does. Its body fetches the
        -- fields again, so the continuations in the body can also capture
        -- the pointer in place of the fields.
        shareBody = do
          (joinBody, joinCaptures) <- rematerialize bound Set.empty Nothing body
          ordered <- orderCaptures (Set.toAscList joinCaptures)
          joinName <- liftJoinPoint parent resultRep continuation ordered resultVars joinBody
          pure (GrinCall resultRep joinName (map GrinVarValue (ordered <> resultVars)))
        -- What the shared body needs from the scope around the case. The
        -- results of the bind are not in that scope; they are the other
        -- parameters of the join point.
        captures = Set.toAscList (freeExprVars body `Set.intersection` bound)
        worthSharing = sharesBody (bodyCopies alternatives) (joinCallSize (length captures) resultVars) (grinExprSize body)
    GrinBind resultVars valueExpression body
      | isDirectExpression valueExpression -> do
          recordFetch resultVars valueExpression
          transformedBody <-
            transformTail
              parent
              (bound <> Set.fromList resultVars)
              resultRep
              continuation
              body
          pure (GrinBind resultVars valueExpression transformedBody)
      -- A call of a function that never returns gets the continuation of
      -- the bind as it is, and the code after the call goes. The call
      -- pushes no frame, and the code after it needs no continuation
      -- function. The error of a bounds check is such a call: its
      -- continuation named the join points after it, so the Lir lowering
      -- could not merge them into their function. An exception still
      -- finds each frame below, because the call pushes none of its own.
      | GrinCall _ functionName arguments <- valueExpression -> do
          diverging <- gets cpsDiverging
          if Set.member functionName diverging
            then pure (GrinCall (ResultRep cpsResultRep) functionName (arguments <> [continuation]))
            else reified
      | otherwise -> reified
      where
        reified = do
          -- With an enumeration, a variable takes a global value first. The
          -- test then binds the variable to the value of a static thunk that
          -- is evaluated, and it pushes no frame.
          named <- case valueExpression of
            GrinEval update runtimeRep value@(GrinGlobalValue _)
              | isJust evalEntry -> do
                  var <- freshVar "$static" liftedGrinRep
                  pure (Just (var, value, GrinEval update runtimeRep (GrinVarValue var)))
            _ -> pure Nothing
          let evaluation = maybe valueExpression (\(_, _, renamed) -> renamed) named
          next <-
            reifyContinuation
              parent
              bound
              resultRep
              continuation
              resultVars
              ( case valueExpression of
                  GrinEval EvalUpdate _ (GrinVarValue var) -> Just var
                  GrinEval (EvalEnter _) _ (GrinVarValue var) -> Just var
                  _ -> Nothing
              )
              body
          let nextVar = reifiedPointer next
          transformedValue <-
            transformTail
              parent
              (Set.insert nextVar bound)
              (ResultRep (varsRuntimeRep resultVars))
              (GrinVarValue nextVar)
              evaluation
          let slow = GrinBind [nextVar] (GrinStore (reifiedNode next)) transformedValue
          pure . maybe id (\(var, value, _) -> GrinBind [var] (GrinConstant [value])) named $ case evaluation of
            GrinEval _ _ value ->
              GrinIfWhnf
                value
                (GrinCall (ResultRep cpsResultRep) (reifiedEntry next) (reifiedCaptures next <> [value]))
                slow
            _ -> slow
    GrinStore node -> continuePlaced (GrinStore node)
    GrinEnsureHeap requiredWords roots -> continuePlaced (GrinEnsureHeap requiredWords roots)
    GrinAllocate requiredWords pinned roots -> continuePlaced (GrinAllocate requiredWords pinned roots)
    GrinSafepoint top roots -> continuePlaced (GrinSafepoint top roots)
    GrinStoreUnchecked {} -> alreadyTransformed
    GrinStoreRec bindings body -> do
      let recursiveVars = Set.fromList (map fst bindings)
      GrinStoreRec bindings
        <$> transformTail parent (bound <> recursiveVars) resultRep continuation body
    GrinStoreRecUnchecked {} -> alreadyTransformed
    GrinUpdate pointer value ->
      continueDirect (grinValueRuntimeRep value) continuation (GrinUpdate pointer value)
    GrinUpdateBlackhole pointer value ->
      continueDirect (grinValueRuntimeRep value) continuation (GrinUpdateBlackhole pointer value)
    GrinEval update runtimeRep value -> pure (GrinCpsEval (evalMode evalEntry update) runtimeRep value continuation)
    GrinIfWhnf {} -> alreadyTransformed
    GrinCpsEval {} -> alreadyTransformed
    GrinCpsUpdate {} -> alreadyTransformed
    GrinCall _ functionName arguments ->
      pure (GrinCall (ResultRep cpsResultRep) functionName (arguments <> [continuation]))
    GrinPrimitiveCall runtimeRep name [tag, action]
      | name == "prompt#" -> do
          (promptVar, promptNode) <- makePromptContinuation parent runtimeRep continuation tag
          evaluatedAction <- freshVar "$cps_prompt_action" (grinValueRuntimeRep action)
          delimitedAction <-
            transformTail
              parent
              (Set.insert promptVar bound)
              (ResultRep runtimeRep)
              (GrinVarValue promptVar)
              ( GrinBind
                  [evaluatedAction]
                  (GrinEval EvalUpdate (grinValueRuntimeRep action) action)
                  (GrinApply (ResultRep runtimeRep) (GrinVarValue evaluatedAction) [[]])
              )
          pure (GrinBind [promptVar] (GrinStore promptNode) delimitedAction)
    -- The runtime applies the action of fork# and of the mask primitives,
    -- and it does not evaluate it. A wrapper closure evaluates the action
    -- first.
    GrinPrimitiveCall runtimeRep name [action]
      | name `elem` ["fork#", "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#"] -> do
          entry <- forkActionEntry parent
          wrapper <- freshVar "$cps_fork_action" liftedGrinRep
          pure
            ( GrinBind
                [wrapper]
                (GrinStore (GrinNode (GrinClosure entry [[]]) [action]))
                (GrinCpsPrimitiveCall runtimeRep name [GrinVarValue wrapper] continuation)
            )
    GrinPrimitiveCall runtimeRep name arguments
      | isControlPrimitive name ->
          pure (GrinCpsPrimitiveCall runtimeRep name arguments continuation)
      | otherwise ->
          continueDirect runtimeRep continuation (GrinPrimitiveCall runtimeRep name arguments)
    GrinCpsPrimitiveCall {} -> alreadyTransformed
    GrinForward -> pure GrinForward
    GrinApply runtimeRep function arguments ->
      pure (GrinCpsApply runtimeRep function arguments continuation)
    GrinCpsApply {} -> alreadyTransformed
    GrinContinue {} -> alreadyTransformed
    GrinCpsRaise {} -> alreadyTransformed
    GrinHalt {} -> alreadyTransformed
    GrinExit status -> pure (GrinExit status)
    GrinCase scrutinee binder alternatives ->
      GrinCase scrutinee binder <$> mapM transformAlternative alternatives
      where
        transformAlternative alternative = do
          let alternativeBound = bound <> Set.fromList (binder : grinAltBinders alternative)
          rhs <-
            withAlternativeFacts scrutinee binder alternative $
              transformTail
                parent
                alternativeBound
                resultRep
                continuation
                (grinAltRhs alternative)
          pure alternative {grinAltRhs = rhs}
    GrinThrow exception -> pure (GrinCpsRaise exception continuation)
    GrinCatch runtimeRep action handler state -> do
      (catchVar, catchNode) <- makeCatchContinuation parent runtimeRep continuation handler
      evaluatedAction <- freshVar "$cps_catch_action" (grinValueRuntimeRep action)
      protectedAction <-
        transformTail
          parent
          (Set.insert catchVar bound)
          (ResultRep runtimeRep)
          (GrinVarValue catchVar)
          ( GrinBind
              [evaluatedAction]
              (GrinEval EvalUpdate (grinValueRuntimeRep action) action)
              (GrinApply (ResultRep runtimeRep) (GrinVarValue evaluatedAction) [state])
          )
      pure
        ( GrinBind
            [catchVar]
            (GrinStore catchNode)
            protectedAction
        )
    GrinForeignCallExpr foreignCall arguments ->
      continuePlaced (GrinForeignCallExpr foreignCall arguments)
    GrinFetch tag value -> continuePlaced (GrinFetch tag value)
  where
    alreadyTransformed = lift (Left (CpsGrinAlreadyTransformed parent))
    -- A direct expression in tail position places the function's result,
    -- so the function must have a layout for it.
    continuePlaced directExpression =
      case resultRep of
        ResultRep runtimeRep -> continueDirect runtimeRep continuation directExpression
        ResultForwarded -> lift (Left (CpsGrinForwardedDirectResult parent))

-- | Bind the result of an alternative where the alternative makes it: at the
-- end of its bind spine. ANF does not flatten a bind into the alternatives of
-- a case, so the alternative can itself be a bind spine. A bind whose value
-- is a spine is not direct, and it would reify the rest of the alternative as
-- a continuation frame. Then each iteration of a loop that has such a case
-- would allocate a frame and return through the runtime.
--
-- The 'GrinVar' uniques make the scope extension of the spine binders safe,
-- as in "Aihc.Grin.Anf".
bindAtTail :: [GrinVar] -> GrinExpr -> GrinExpr -> GrinExpr
bindAtTail resultVars expression body =
  case expression of
    GrinBind vars valueExpression rest -> GrinBind vars valueExpression (bindAtTail resultVars rest body)
    GrinStoreRec bindings rest -> GrinStoreRec bindings (bindAtTail resultVars rest body)
    _ -> GrinBind resultVars expression body

-- | Lift the continuation of a case in bind position into one computation
-- entry that every alternative calls.
--
-- The entry takes what the body needs from the scope around the case, then
-- the results the bind binds, then the hidden continuation that every
-- computation entry takes. Each alternative ends in a call to it, and a
-- call in tail position passes the continuation of the case along, so the
-- body returns to exactly where it returned to before.
--
-- This is a join point, not a continuation frame: it is called rather than
-- transferred to, so it needs no closure on the heap. 'reifyContinuation'
-- describes both a frame and a direct entry. Evaluation selects the direct
-- entry when its argument is already in WHNF.
liftJoinPoint :: FunctionName -> GrinResultRep -> GrinValue -> [GrinVar] -> [GrinVar] -> GrinExpr -> CpsM FunctionName
liftJoinPoint parent resultRep outerContinuation captures resultVars body = do
  joinName <- freshFunctionName (unFunctionName parent <> "_join")
  joinContinuation <- freshVar "$cps_join" liftedGrinRep
  case outerContinuation of
    GrinVarValue outer -> modify' (\state -> state {cpsUpdateFrames = maybe id (Map.insert joinContinuation) (Map.lookup outer (cpsUpdateFrames state)) (cpsUpdateFrames state)})
    _ -> pure ()
  let parameters = captures <> resultVars <> [joinContinuation]
  transformedBody <-
    transformTail
      parent
      (Set.fromList parameters)
      resultRep
      (GrinVarValue joinContinuation)
      body
  addComputationFunction
    GrinFunction
      { grinFunctionName = joinName,
        grinFunctionParameters = parameters,
        grinFunctionResultRep = resultRep,
        grinFunctionBody = transformedBody
      }
    joinContinuation
  pure joinName

-- | Make the entry that a new thread starts in. The action of @fork#@ is a
-- lifted value, and it can be a thunk. The runtime applies the closure that
-- it gets, so this entry evaluates the action and then applies it. The
-- evaluation occurs in the new thread, as in GHC.
forkActionEntry :: FunctionName -> CpsM FunctionName
forkActionEntry parent = do
  entryName <- freshFunctionName (unFunctionName parent <> "_fork")
  action <- freshVar "$cps_fork_capture" liftedGrinRep
  evaluated <- freshVar "$cps_fork_evaluated" liftedGrinRep
  entryContinuation <- freshVar "$cps_fork_return" liftedGrinRep
  let parameters = [action, entryContinuation]
  body <-
    transformTail
      parent
      (Set.fromList parameters)
      liftedResultRep
      (GrinVarValue entryContinuation)
      ( GrinBind
          [evaluated]
          (GrinEval EvalUpdate liftedGrinRep (GrinVarValue action))
          (GrinApply liftedResultRep (GrinVarValue evaluated) [[]])
      )
  addComputationFunction
    GrinFunction
      { grinFunctionName = entryName,
        grinFunctionParameters = parameters,
        grinFunctionResultRep = liftedResultRep,
        grinFunctionBody = body
      }
    entryContinuation
  pure entryName

-- | The size of an expression after the CPS transformation, used only to
-- weigh a copy of a continuation against a call of it.
--
-- Each node counts as one. A bind whose value is not direct also reifies
-- the rest of its body as a continuation, and a copy of the body copies
-- that continuation as a whole: 'reifyContinuation' makes a new function
-- and a new frame for each copy. Thus such a bind also counts the entry of
-- a function, the store of its frame, and the load of each capture from
-- that frame. An evaluation also has the direct entry path, which is a
-- WHNF check and a call with the captures and the results.
--
-- The rest of a body after a case in bind position counts one time for each
-- copy that 'transformTail' makes of it. Without this, each case in a chain
-- of small cases looks cheap to copy, and a chain of @n@ cases makes @2^n@
-- copies of its end.
grinExprSize :: GrinExpr -> Int
grinExprSize = fst . sizeAndFreeVars
  where
    sizeAndFreeVars expression =
      case expression of
        GrinBind resultVars valueExpression body ->
          let (valueSize, valueFree) = sizeAndFreeVars valueExpression
              (bodySize, bodyFree) = sizeAndFreeVars body
              restFree = bodyFree `Set.difference` Set.fromList resultVars
           in ( 1 + valueSize + restSize resultVars valueExpression restFree bodySize + reifiedSize resultVars valueExpression restFree,
                valueFree <> restFree
              )
        GrinIfWhnf value ready slow ->
          let (readySize, readyFree) = sizeAndFreeVars ready
              (slowSize, slowFree) = sizeAndFreeVars slow
           in (1 + readySize + slowSize, freeValueVars value <> readyFree <> slowFree)
        GrinCase scrutinee binder alternatives ->
          let alternativeSize alternative =
                let (rhsSize, rhsFree) = sizeAndFreeVars (grinAltRhs alternative)
                 in (1 + rhsSize, rhsFree `Set.difference` Set.fromList (binder : grinAltBinders alternative))
              (sizes, frees) = unzip (map alternativeSize alternatives)
           in (1 + sum sizes, freeValueVars scrutinee <> mconcat frees)
        GrinStoreRec bindings body -> storeRecSize bindings body
        GrinStoreRecUnchecked bindings body -> storeRecSize bindings body
        _ -> (1, freeExprVars expression)
    storeRecSize bindings body =
      let (bodySize, bodyFree) = sizeAndFreeVars body
          nodeFree = foldMap (freeNodeVars . snd) bindings
       in (1 + bodySize, (nodeFree <> bodyFree) `Set.difference` Set.fromList (map fst bindings))
    -- The body after a case in bind position, as 'transformTail' makes it.
    restSize resultVars valueExpression restFree bodySize =
      case valueExpression of
        GrinCase _ _ alternatives
          | sharesBody copies callSize bodySize -> bodySize + copies * callSize
          | otherwise -> max 1 copies * bodySize
          where
            copies = bodyCopies alternatives
            callSize = joinCallSize (Set.size restFree) resultVars
        _ -> bodySize
    -- A case in bind position is shared or copied by its own decision in
    -- 'transformTail', so it reifies no continuation.
    reifiedSize resultVars valueExpression restFree
      | isDirectExpression valueExpression = 0
      | GrinCase {} <- valueExpression = 0
      | otherwise =
          -- The captures are the parent continuation and the free
          -- variables of the rest of the body.
          let captures = 1 + Set.size restFree
              frameSize = 1 + captures
              directEntrySize = case valueExpression of
                GrinEval {} -> 1 + 1 + captures + length resultVars
                _ -> 0
           in functionEntrySize + frameSize + captures + directEntrySize

-- | The alternatives that run the body after a case in bind position. A
-- match failure does not run the body, so it needs no copy.
bodyCopies :: [GrinAlt] -> Int
bodyCopies = length . filter (not . isMatchFailure . grinAltRhs)

-- | The size of a call of a join point with its captures and the results of
-- the bind.
joinCallSize :: Int -> [GrinVar] -> Int
joinCallSize captures resultVars = 1 + captures + length resultVars

-- | Whether the alternatives of a case call one shared body, and do not
-- each get a copy. One copy of the body already stands where the call would
-- stand, so sharing pays for itself once the copies the other alternatives
-- need cost more than the calls that would replace them.
sharesBody :: Int -> Int -> Int -> Bool
sharesBody copies callSize bodySize =
  copies > 1 && (copies - 1) * bodySize > copies * callSize

-- | The size of the entry of a generated function, in expression nodes:
-- the symbol, the header that the collector reads, and the prologue and
-- epilogue of the machine code.
functionEntrySize :: Int
functionEntrySize = 8

reifyContinuation :: FunctionName -> Set GrinVar -> GrinResultRep -> GrinValue -> [GrinVar] -> Maybe GrinVar -> GrinExpr -> CpsM ReifiedContinuation
reifyContinuation parent bound resultRep outerContinuation resultVars evaluated body = do
  for_ evaluated $ \var -> modify' (\state -> state {cpsEvaluated = Map.insertWith (<>) var resultVars (cpsEvaluated state)})
  transformedBody <-
    transformTail
      parent
      (bound <> Set.fromList resultVars)
      resultRep
      outerContinuation
      body
  continuationName <- freshContinuationName parent
  pointer <- freshVar "$cps_continuation" liftedGrinRep
  parentContinuation <- continuationVariable parent outerContinuation
  (rematerializedBody, freeCaptures) <- rematerialize bound (Set.singleton parentContinuation) evaluated transformedBody
  let others = Set.toAscList (Set.delete parentContinuation freeCaptures)
      -- The frame keeps the parent continuation in field zero, as the
      -- runtime requires. The direct entry of an evaluation takes the
      -- captures in the same order as the frame. Thus the function is also
      -- the entry of its frame, and the pass makes no second function that
      -- only puts the fields in a different order. Such an entry was in
      -- each frame of an evaluation that captures a parameter, which was
      -- about a third of the functions of a whole program. The direct entry
      -- then moves some registers. The fgl-queries and string-metrics
      -- benchmarks did not run more instructions because of these moves.
      captures = parentContinuation : others
      frameKind = case forwardedResultUses rematerializedBody of
        Just _ -> ContinuationFrameForward
        Nothing -> ContinuationFrameNormal
  addContinuationFunction
    frameKind
    GrinFunction
      { grinFunctionName = continuationName,
        grinFunctionParameters = captures <> resultVars,
        grinFunctionResultRep = resultRep,
        grinFunctionBody = rematerializedBody
      }
  let continuationNode =
        GrinNode
          (GrinClosure continuationName [map grinVarRuntimeRep resultVars])
          (map GrinVarValue captures)
  pure (ReifiedContinuation pointer continuationName (map GrinVarValue captures) continuationNode)

-- | The body of a continuation, and the values that it captures from the
-- scope around it.
--
-- A value that a fetch read from a constructor or a closure is a field of
-- an object that never changes. The same is true for a value that an
-- alternative of a constructor gives. When the continuation captures two or
-- more such fields of one object, or the object itself too, it can capture
-- the pointer instead and fetch the fields again at its start. A frame
-- then holds one word in place of the fields, and the fields cost one
-- load each where they are used.
--
-- The pointer keeps each pointer field of the object alive. Thus a
-- continuation that does not capture the object itself takes the pointer
-- only when that keeps no other field alive. See 'keepsNoOtherField'.
rematerialize :: Set GrinVar -> Set GrinVar -> Maybe GrinVar -> GrinExpr -> CpsM (GrinExpr, Set GrinVar)
rematerialize bound kept evaluated body = do
  fetched <- cpsFetchedFields <$> get
  holders <- cpsNodeHolders <$> get
  values <- cpsEvaluated <$> get
  fetches <- cpsFetchedFrom <$> get
  let free = freeExprVars body `Set.intersection` bound
      byFetch =
        Map.fromListWith
          (<>)
          [ ((pointer, tag, fields), [var])
          | var <- Set.toList free,
            Set.notMember var kept,
            Just (tag, pointer, fields) <- [Map.lookup var fetched],
            Set.member pointer bound
          ]
      chosen = Map.filterWithKey (\(pointer, tag, fields) vars -> Set.member pointer free || (length vars >= 2 && keepsNoOtherField holders tag fields vars (\field -> Just field == evaluated || harmlessValue bound free values fetches field))) byFetch
      dropped = Set.fromList (concat (Map.elems chosen))
      captures = (free `Set.difference` dropped) <> Set.fromList [pointer | (pointer, _, _) <- Map.keys chosen]
  rebuilt <-
    foldM
      ( \rest ((pointer, tag, fields), vars) -> do
          let needed = Set.fromList vars
          binders <- mapM (\field -> if Set.member field needed then pure field else freshVar (grinVarName field) (grinVarRuntimeRep field)) fields
          pure (GrinBind binders (GrinFetch tag (GrinVarValue pointer)) rest)
      )
      body
      (Map.toList chosen)
  pure (rebuilt, captures)

-- | Transform an alternative with the facts that its pattern gives. The
-- binder of the case is the scrutinee, and a constructor pattern tells its
-- fields. The facts are true only in the alternative, so the transformation
-- of the other alternatives does not see them.
withAlternativeFacts :: GrinValue -> GrinVar -> GrinAlt -> CpsM a -> CpsM a
withAlternativeFacts scrutinee binder alternative action = do
  values <- gets cpsEvaluated
  fetches <- gets cpsFetchedFrom
  constructors <- gets cpsKnownConstructors
  for_ [name | GrinDataAlt name _ <- [grinAltCon alternative], Set.member name constructors] $ \name ->
    modify' (\state -> state {cpsFetchedFields = fetchedFields (GrinConstructor name 0) binder (grinAltBinders alternative) (cpsFetchedFields state)})
  let withBinder = case scrutinee of
        GrinVarValue var -> Map.insertWith (<>) var [binder] values
        _ -> values
      withFields = case grinAltCon alternative of
        GrinTagAlt (GrinClosure _ _) -> Map.insertWith (<>) binder [grinAltBinders alternative] fetches
        GrinDataAlt {} -> Map.insertWith (<>) binder [grinAltBinders alternative] fetches
        _ -> fetches
  modify' (\state -> state {cpsEvaluated = withBinder, cpsFetchedFrom = withFields})
  result <- action
  modify' (\state -> state {cpsEvaluated = values, cpsFetchedFrom = fetches})
  pure result

-- | Whether a variable keeps nothing alive except the captured variables
-- and nodes of a fixed size.
--
-- After an evaluation that writes its result back, the variable keeps only
-- the result alive. A value whose fields are known keeps only its fields
-- alive. The variables of the evaluation and of the fields must be in
-- scope, because the fact is true only in the code after them.
--
-- The rule for an evaluation needs a property of the runtime. A thunk under
-- evaluation must not keep its free variables alive, and an evaluated thunk
-- must become an indirection to its result. The collector clears the free
-- variables of a claimed thunk in @aihc_drop_free_variables@.
--
-- A join point fetches fields again, so a pointer can have many lists of
-- fields with the same variables. The walk keeps the result of each
-- variable, so it examines each variable one time. A case binder can have
-- the name of its scrutinee. Thus the result of a variable is false until
-- the walk of that variable ends, and the walk always stops.
harmlessValue :: Set GrinVar -> Set GrinVar -> Map GrinVar [GrinVar] -> Map GrinVar [[GrinVar]] -> GrinVar -> Bool
harmlessValue bound captured values fetches start = evalState (go start) Map.empty
  where
    go var = do
      known <- gets (Map.lookup var)
      case known of
        Just result -> pure result
        Nothing -> do
          modify' (Map.insert var False)
          result <-
            if Set.member var captured
              then pure True
              else
                firstM go (filter (`Set.member` bound) (Map.findWithDefault [] var values))
                  `orM` firstM (allM go . filter holdsPointer) (filter (all (`Set.member` bound)) (Map.findWithDefault [] var fetches))
          modify' (Map.insert var result)
          pure result
    orM left right = left >>= \result -> if result then pure True else right
    firstM check = foldr (orM . check) (pure False)
    allM check = foldr (\item rest -> check item >>= \result -> if result then rest else pure False) (pure True)

-- | Put the captured values of a continuation or a join point in the order
-- of the parameters of the function that the pass transforms, and the
-- other values after them in the order of their uniques. The calling
-- convention gives each parameter position its own register, so a value
-- that keeps its position keeps its register and needs no move.
orderCaptures :: [GrinVar] -> CpsM [GrinVar]
orderCaptures vars = do
  order <- cpsParameterOrder <$> get
  let key var = case Map.lookup var order of
        Just position -> (0 :: Int, position)
        Nothing -> (1, grinVarUnique var)
  pure (map snd (List.sortOn fst [(key var, var) | var <- vars]))

-- | One body with two entry paths: direct arguments or a heap frame.
data ReifiedContinuation = ReifiedContinuation
  { reifiedPointer :: !GrinVar,
    reifiedEntry :: !FunctionName,
    reifiedCaptures :: ![GrinValue],
    reifiedNode :: !GrinNode
  }

-- | An evaluation of a program with enumerated thunks names a function that
-- enters them. An evaluation without a function of its own uses the function
-- for all thunks.
evalMode :: Maybe FunctionName -> GrinEvalUpdate -> GrinEvalUpdate
evalMode evalEntry update =
  case (evalEntry, update) of
    (Nothing, _) -> update
    (Just _, EvalEnter _) -> update
    (Just entry, _) -> EvalEnter entry

continueDirect :: GrinRep -> GrinValue -> GrinExpr -> CpsM GrinExpr
continueDirect runtimeRep continuation directExpression = do
  resultVars <- mapM (freshVar "$cps_result") (runtimeRepComponents runtimeRep)
  pure
    ( GrinBind
        resultVars
        directExpression
        (GrinContinue continuation (map GrinVarValue resultVars))
    )

-- | The variable of the continuation that a new frame has as its parent.
continuationVariable :: FunctionName -> GrinValue -> CpsM GrinVar
continuationVariable parent continuation =
  case continuation of
    GrinVarValue var -> pure var
    GrinGlobalValue {} -> lift (Left (CpsGrinInvalidContinuationParent parent))
    GrinLitValue {} -> lift (Left (CpsGrinInvalidContinuationParent parent))

makeCatchContinuation :: FunctionName -> GrinRep -> GrinValue -> GrinValue -> CpsM (GrinVar, GrinNode)
makeCatchContinuation parent resultRep outerContinuation handler = do
  parentContinuation <- continuationVariable parent outerContinuation
  catchName <- freshContinuationName parent
  pointer <- freshVar "$cps_catch" liftedGrinRep
  capturedHandler <- freshVar "$cps_handler" (grinValueRuntimeRep handler)
  resultVars <- mapM (freshVar "$cps_catch_result") (runtimeRepComponents resultRep)
  let catchFunction =
        GrinFunction
          { grinFunctionName = catchName,
            grinFunctionParameters = parentContinuation : capturedHandler : resultVars,
            grinFunctionResultRep = ResultRep resultRep,
            grinFunctionBody = GrinContinue (GrinVarValue parentContinuation) (map GrinVarValue resultVars)
          }
      catchNode =
        GrinNode
          (GrinClosure catchName [runtimeRepComponents resultRep])
          [outerContinuation, handler]
  addContinuationFunction ContinuationFrameCatch catchFunction
  pure (pointer, catchNode)

-- | The prompt frame of @prompt# tag action@. Like a catch frame it forwards
-- the action's result to its parent; the tag in field one is what
-- @control0#@ compares when it walks the chain.
makePromptContinuation :: FunctionName -> GrinRep -> GrinValue -> GrinValue -> CpsM (GrinVar, GrinNode)
makePromptContinuation parent resultRep outerContinuation tag = do
  parentContinuation <- continuationVariable parent outerContinuation
  promptName <- freshContinuationName parent
  pointer <- freshVar "$cps_prompt" liftedGrinRep
  capturedTag <- freshVar "$cps_prompt_tag" (grinValueRuntimeRep tag)
  resultVars <- mapM (freshVar "$cps_prompt_result") (runtimeRepComponents resultRep)
  let promptFunction =
        GrinFunction
          { grinFunctionName = promptName,
            grinFunctionParameters = parentContinuation : capturedTag : resultVars,
            grinFunctionResultRep = ResultRep resultRep,
            grinFunctionBody = GrinContinue (GrinVarValue parentContinuation) (map GrinVarValue resultVars)
          }
      promptNode =
        GrinNode
          (GrinClosure promptName [runtimeRepComponents resultRep])
          [outerContinuation, tag]
  addContinuationFunction ContinuationFramePrompt promptFunction
  pure (pointer, promptNode)

cpsResultRep :: GrinRep
cpsResultRep = TupleRep []

isDirectExpression :: GrinExpr -> Bool
isDirectExpression expression =
  case expression of
    GrinConstant {} -> True
    GrinStore {} -> True
    GrinEnsureHeap {} -> True
    GrinAllocate {} -> True
    GrinUpdate {} -> True
    GrinUpdateBlackhole {} -> True
    GrinPrimitiveCall _ name _ -> not (isControlPrimitive name)
    GrinCpsPrimitiveCall {} -> False
    GrinForeignCallExpr {} -> True
    GrinFetch {} -> True
    _ -> False

-- | A foreign call that can run other threads of the program before it
-- returns.
isSafeForeignCall :: GrinExpr -> Bool
isSafeForeignCall expression =
  case expression of
    GrinForeignCallExpr call _ -> grinForeignCallTarget call `elem` [GrinForeignFunction, GrinForeignDynamic]
    _ -> False

-- | Name a continuation after the function that needs it, so that a reader
-- can find the code that the continuation returns to.
freshContinuationName :: FunctionName -> CpsM FunctionName
freshContinuationName parent =
  freshFunctionName (unFunctionName parent <> "_cont")

freshFunctionName :: T.Text -> CpsM FunctionName
freshFunctionName base = do
  state <- get
  let (candidate, names) = claimFunctionName base (cpsUsedFunctionNames state)
  put state {cpsUsedFunctionNames = names}
  pure candidate

freshVar :: T.Text -> GrinRep -> CpsM GrinVar
freshVar name runtimeRep = do
  state <- get
  let unique = cpsNextVarUnique state
  put state {cpsNextVarUnique = unique + 1}
  pure (GrinVar name unique runtimeRep)

-- | Add a generated computation entry. Unlike a continuation frame it is
-- called, so it is not a frame kind; its hidden continuation parameter is
-- recorded so that the lint and the collector know the entry has one.
addComputationFunction :: GrinFunction -> GrinVar -> CpsM ()
addComputationFunction function continuation =
  modify' $ \state ->
    state
      { cpsGeneratedFunctionsRev = function : cpsGeneratedFunctionsRev state,
        cpsComputationContinuations =
          Map.insert (grinFunctionName function) continuation (cpsComputationContinuations state)
      }

addContinuationFunction :: ContinuationFrameKind -> GrinFunction -> CpsM ()
addContinuationFunction frameKind function = do
  modify' $ \state ->
    state
      { cpsGeneratedFunctionsRev = function : cpsGeneratedFunctionsRev state
      }
  modify' $ \state ->
    state
      { cpsContinuationFramesState =
          Map.insert (grinFunctionName function) frameKind (cpsContinuationFramesState state)
      }

varsRuntimeRep :: [GrinVar] -> GrinRep
varsRuntimeRep vars =
  case map grinVarRuntimeRep vars of
    [runtimeRep] -> runtimeRep
    runtimeReps -> TupleRep runtimeReps

isControlPrimitive :: T.Text -> Bool
isControlPrimitive name =
  name `elem` ["awaitIO#", "fork#", "newMVar#", "putMVar#", "readMVar#", "takeMVar#", "yield#", "noDuplicate#", "prompt#", "aihcControl0#", "aihcResume#", "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#", "killThread#"]

-- | The functions that never return: each path throws, exits, fails to
-- match, or calls such a function.
neverReturns :: [GrinFunction] -> Set FunctionName
neverReturns functions = grow Set.empty
  where
    grow known =
      let known' = Set.fromList [grinFunctionName function | function <- functions, diverges known (grinFunctionBody function)]
       in if known' == known then known else grow (known' <> known)

-- | Whether an expression never returns, given the functions that never
-- return.
diverges :: Set FunctionName -> GrinExpr -> Bool
diverges known expression =
  case expression of
    GrinThrow {} -> True
    GrinExit {} -> True
    GrinCall _ name _ -> Set.member name known
    GrinBind _ value body -> diverges known value || diverges known body
    GrinStoreRec _ body -> diverges known body
    GrinCase _ _ alternatives -> all (diverges known . grinAltRhs) alternatives
    _ -> False

-- | Drop the code after an expression that never returns, and then the
-- definitions that only this code named. A static object of a literal is
-- such a definition. The sweep of 'Aihc.Grin.Dce' ran before this pass, so
-- it kept them, and the backends emitted data that no code names.
--
-- The expression takes the place of its bind, so its result can have a
-- layout that is not the one of the function. The CPS transform does not
-- read the layout of an expression that never returns.
dropDeadCode :: GrinProgram -> GrinProgram
dropDeadCode program
  | functions == grinFunctions program = program
  | otherwise = dceGrinProgram program {grinFunctions = functions}
  where
    functions = [function {grinFunctionBody = live (grinFunctionBody function)} | function <- grinFunctions program]
    diverging = neverReturns (grinFunctions program)
    live expression =
      case expression of
        GrinBind vars value body
          | diverges diverging value -> live value
          | otherwise -> GrinBind vars (live value) (live body)
        GrinStoreRec bindings body -> GrinStoreRec bindings (live body)
        GrinCase scrutinee binder alternatives ->
          GrinCase scrutinee binder [alternative {grinAltRhs = live (grinAltRhs alternative)} | alternative <- alternatives]
        _ -> expression
