-- | Structural validation for GRIN programs.
module Aihc.Grin.Lint
  ( GrinLintError (..),
    lintProgram,
    lintCpsProgram,
    lintGcProgram,
    lintNodeArities,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind (..), CpsGrinProgram, cpsContinuationFrames, cpsFunctionContinuations, cpsGrinProgram, cpsUpdatingThunks)
import Aihc.Grin.Gc (GcGrinProgram, dynamicReservation, gcContinuationFrames, gcContinuationFunctions, gcFunctionContinuations, gcGrinProgram, gcThunkLayout, gcUpdatingThunks, nodeWords, ThunkLayout)
import Aihc.Grin.Primitive (primitiveAllocates, primitiveHeapWords, primitiveInitializes, uncheckedByteArrayLimit, uncheckedByteArrayPrimitive, uncheckedByteArrayWords)
import Aihc.Grin.Syntax
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

data GrinLintError
  = GrinLintDuplicateFunction !FunctionName
  | GrinLintDuplicateGlobal !Text
  | GrinLintInvalidForward
  | GrinLintUnboundVariable !GrinVar
  | GrinLintUnknownFunction !FunctionName
  | GrinLintUnknownPrimitive !Text
  | GrinLintFunctionArity !FunctionName !Int !Int
  | GrinLintSaturatedClosure !FunctionName
  | GrinLintContinuationParameter !FunctionName
  | GrinLintThunkResult !FunctionName !GrinResultRep
  | GrinLintRepresentationMismatch !String !GrinRep !GrinRep
  | GrinLintResultLayout !String ![GrinRep] ![GrinRep]
  | -- | A forwarded result reached a position that places a value: a bind,
    -- or the tail of a function that has a layout for its result.
    GrinLintForwardedResultPlaced !String
  | -- | A function with a forwarded result placed a value in tail position
    -- instead of handing its continuation to a callee.
    GrinLintForwardedFunctionPlaces ![GrinRep]
  | -- | A call expects a result the callee does not declare. A callee with
    -- a forwarded result serves every call site.
    GrinLintCallResult !FunctionName !GrinResultRep !GrinResultRep
  | GrinLintEvalNonLifted !GrinRep
  | GrinLintUpdateNonLifted !GrinRep
  | GrinLintForeignArity !Text !Int !Int
  | GrinLintUnknownForeignCall !Text
  | GrinLintForeignCallDescriptorMismatch !Text
  | GrinLintConstructorLayout !Text ![GrinRep] ![GrinRep]
  | -- | A data alternative gives a constructor index that is not the index
    -- that the program declares for the constructor: the constructor, the
    -- declared index, and the index of the alternative.
    GrinLintConstructorIndex !Text !Int !Int
  | -- | An application supplies no argument group, or more groups than
    -- 'grinApplyGroupLimit' permits.
    GrinLintApplyGroupCount !Int
  | -- | A fetch names a tag whose fields the program does not declare, and
    -- that is not a constructor of another unit.
    GrinLintFetchTag !GrinNodeTag
  | GrinLintFetchNonPointer !GrinRep
  | GrinLintNurseryReservation !Integer !Integer
  | GrinLintUnloweredAllocation !Text
  | GrinLintInitializationWithoutAllocation !Text
  | GrinLintUninitializedAllocation
  | GrinLintInvalidNurseryReservation !Integer
  deriving (Eq, Show)

data LintEnv = LintEnv
  { lintFunctionArities :: !(Map FunctionName Int),
    lintFunctionNodeArities :: !(Map FunctionName Int),
    lintFunctionResults :: !(Map FunctionName GrinResultRep),
    lintFunctionParameterReps :: !(Map FunctionName [GrinRep]),
    lintPrimitiveArities :: !(Map Text Int),
    lintConstructorLayouts :: !(Map Text [[GrinRep]]),
    lintConstructorIndices :: !(Map Text Int),
    lintImportedConstructors :: !(Set Text),
    lintForeignCalls :: !(Map Text GrinForeignCall),
    lintUpdatingThunks :: !(Set FunctionName),
    lintForwardedResult :: !Bool
  }

-- | Validate direct GRIN. No function has a hidden continuation parameter.
lintProgram :: GrinProgram -> [GrinLintError]
lintProgram = lintProgramWith 0 Set.empty Map.empty Map.empty

-- | Validate CPS-GRIN. The program metadata gives the hidden continuation
-- parameter of every computation entry.
lintCpsProgram :: CpsGrinProgram -> [GrinLintError]
lintCpsProgram cps = lintProgramWith 1 (cpsUpdatingThunks cps) (cpsFunctionContinuations cps) (cpsContinuationFrames cps) (cpsGrinProgram cps)

-- | Validate GC-GRIN. The GC phase keeps the CPS metadata unchanged.
lintGcProgram :: GcGrinProgram -> [GrinLintError]
lintGcProgram gc =
  lintProgramWith 1 (gcUpdatingThunks gc) (gcFunctionContinuations gc) (gcContinuationFrames gc) (gcGrinProgram gc)
    <> concatMap (lintHeapReservations (gcThunkLayout gc) (gcContinuationFunctions gc) . grinFunctionBody) (grinFunctions (gcGrinProgram gc))

-- | Nursery checks grant a word budget. Dynamic allocation returns an address.
-- Initialization must consume that address before another safepoint.
lintHeapReservations :: ThunkLayout -> Set FunctionName -> GrinExpr -> [GrinLintError]
lintHeapReservations layout frames expression =
  let (errors, (_, pending)) = check (Just 0, Set.empty) expression
   in errors <> uninitialized pending
  where
    uninitialized pending = [GrinLintUninitializedAllocation | not (Set.null pending)]
    check budget@(available, pending) expr = case expr of
      GrinBind (memory : _) allocation@GrinAllocate {} body ->
        let (errors, _) = check budget allocation
            (bodyErrors, final) = check (Just 0, Set.singleton memory) body
         in (errors <> bodyErrors, final)
      GrinBind _ value body ->
        let (valueErrors, remaining) = check budget value
            (bodyErrors, final) = check remaining body
         in (valueErrors <> bodyErrors, final)
      GrinEnsureHeap (GrinLitValue (GrinLitInt _ words')) _ ->
        (uninitialized pending <> [GrinLintInvalidNurseryReservation words' | words' < 0 || words' > (2 ^ (61 :: Int) - 1)], (Just (max 0 words'), Set.empty))
      GrinEnsureHeap {} -> (uninitialized pending, (Nothing, Set.empty))
      GrinAllocate {} -> barrier
      GrinSafepoint {} -> barrier
      GrinStoreUnchecked node -> consume (allocationWords node) budget
      GrinCpsUpdate _ _ node -> consume (allocationWords node) budget
      GrinStoreRecUnchecked bindings body ->
        let (errors, remaining) = consume (sum (map (allocationWords . snd) bindings)) budget
            (bodyErrors, final) = check remaining body
         in (errors <> bodyErrors, final)
      GrinPrimitiveCall _ name arguments -> primitive name arguments
      GrinCpsPrimitiveCall _ name arguments _ -> primitive name arguments
      GrinIfWhnf _ ready slow -> branches [ready, slow]
      GrinCase _ _ alternatives -> branches (map grinAltRhs alternatives)
      GrinCall {} -> barrier
      GrinCpsEval {} -> barrier
      GrinCpsApply {} -> barrier
      GrinForeignCallExpr {} -> barrier
      _ -> ([], budget)
      where
        barrier = (uninitialized pending, (Just 0, Set.empty))
        primitive name arguments
          | primitiveInitializes name = case arguments of
              GrinVarValue memory : _ | memory `Set.member` pending -> ([], (available, Set.delete memory pending))
              _ -> ([GrinLintInitializationWithoutAllocation name], budget)
          | name == uncheckedByteArrayPrimitive = case arguments of
              [GrinLitValue (GrinLitInt _ bytes)]
                | bytes >= 0 && bytes <= uncheckedByteArrayLimit -> consume (uncheckedByteArrayWords bytes) budget
              _ -> ([GrinLintUnloweredAllocation name], budget)
          | Just _ <- dynamicReservation name arguments =
              (GrinLintUnloweredAllocation name : uninitialized pending, (Just 0, Set.empty))
          | Just words' <- primitiveHeapWords name =
              let (errors, _) = consume (toInteger words') budget
               in (errors, (Just 0, pending))
          | primitiveAllocates name = barrier
          | otherwise = ([], budget)
        branches expressions =
          let results = map (check budget) expressions
              remaining = map snd results
           in (concatMap fst results, (minimum <$> sequence (available : map fst remaining), Set.unions (map snd remaining)))
    consume required (available, pending) =
      ([GrinLintNurseryReservation required words' | Just words' <- [available], required > words'], (fmap (max 0 . subtract required) available, pending))
    allocationWords node = case grinNodeTag node of
      GrinClosure name _ | name `Set.member` frames -> 0
      _ -> toInteger (nodeWords layout node)

-- | The thunk and closure nodes of a direct GRIN program whose fields do
-- not fit the parameters of their function. A thunk supplies every
-- parameter, and a closure supplies the parameters that its remaining
-- arguments do not. A node of a function the program does not define is
-- not this check's concern.
--
-- Lowering runs this on every program it finishes. A pass upstream that
-- loses an operand of a saturated call then fails here, with the function
-- named, and not in a backend where the entry stub of the node finds one
-- stored field too few.
lintNodeArities :: GrinProgram -> [GrinLintError]
lintNodeArities program = concatMap checkNode nodes
  where
    arities =
      Map.fromList
        [ (grinFunctionName function, length (grinFunctionParameters function))
        | function <- grinFunctions program
        ]
    nodes =
      map grinGlobalNode (grinGlobals program)
        <> concatMap (grinExprNodes . grinFunctionBody) (grinFunctions program)
    checkNode node =
      case grinNodeTag node of
        GrinThunk functionName -> checkArity functionName (length (grinNodeFields node))
        GrinClosure functionName layouts -> checkArity functionName (length (grinNodeFields node) + length (concat layouts))
        GrinConstructor {} -> []
    checkArity functionName actual =
      case Map.lookup functionName arities of
        Just expected
          | expected /= actual -> [GrinLintFunctionArity functionName expected actual]
        _ -> []

-- | Validate one GRIN program. The first argument gives the number of
-- hidden continuation parameters of each extern function: 1 after the CPS
-- transformation, and 0 before it. The second argument gives the hidden
-- continuation parameter of each computation entry. The CPS transformation
-- adds that parameter to the entry, but it does not add a field to the thunk
-- and closure nodes that name the entry. A node therefore supplies one value
-- less than the entry has parameters.
lintProgramWith :: Int -> Set FunctionName -> Map FunctionName GrinVar -> Map FunctionName ContinuationFrameKind -> GrinProgram -> [GrinLintError]
lintProgramWith externHiddenParameters updating continuations frames program =
  duplicateFunctionErrors
    <> duplicateGlobalErrors
    <> continuationParameterErrors
    <> [GrinLintUnknownFunction name | name <- grinExportedFunctions program, name `notElem` functionNames]
    <> concatMap (lintGlobal env) (grinGlobals program)
    <> concatMap lintFunctionFrame (grinFunctions program)
  where
    lintFunctionFrame function =
      let isForward = Map.lookup (grinFunctionName function) frames == Just ContinuationFrameForward
       in [GrinLintInvalidForward | isForward, isNothing (forwardedResultUses (grinFunctionBody function))]
            <> lintFunction (env {lintForwardedResult = isForward}) function
    functions = grinFunctions program
    externs = grinExternFunctions program
    globals = grinGlobals program
    functionNames = map grinFunctionName functions
    globalNames = map grinGlobalName globals
    duplicateFunctionErrors = map GrinLintDuplicateFunction (duplicates functionNames)
    duplicateGlobalErrors = map GrinLintDuplicateGlobal (duplicates globalNames)
    env =
      LintEnv
        { lintForwardedResult = False,
          lintUpdatingThunks = updating,
          lintFunctionArities =
            Map.fromList
              ( [ (grinFunctionName function, length (grinFunctionParameters function))
                | function <- functions
                ]
                  <> [(grinExternName extern, length (grinExternParameters extern)) | extern <- externs]
              ),
          lintFunctionResults =
            Map.fromList
              ( [(grinFunctionName function, grinFunctionResultRep function) | function <- functions]
                  <> [(grinExternName extern, grinExternResultRep extern) | extern <- externs]
              ),
          lintFunctionParameterReps =
            Map.fromList
              ( [(grinFunctionName function, map grinVarRuntimeRep (grinFunctionParameters function)) | function <- functions]
                  <> [(grinExternName extern, grinExternParameters extern) | extern <- externs]
              ),
          lintFunctionNodeArities =
            Map.fromList
              ( [ (grinFunctionName function, semanticFunctionArity function)
                | function <- functions
                ]
                  <> [(grinExternName extern, length (grinExternParameters extern) - externHiddenParameters) | extern <- externs]
              ),
          lintPrimitiveArities = Map.fromList [(grinVarName var, arity) | (var, arity) <- grinPrimitives program],
          lintConstructorLayouts = Map.fromList [(grinConstructorName c, grinConstructorLayouts c) | c <- grinConstructors program],
          lintConstructorIndices = Map.fromList [(grinConstructorName c, grinConstructorIndex c) | c <- grinConstructors program],
          lintImportedConstructors = Map.keysSet (grinImportedConstructors program),
          lintForeignCalls = Map.fromList [(grinForeignCallName call, call) | call <- grinForeignCalls program]
        }
    -- The number of values that a thunk or closure node must supply.
    semanticFunctionArity function =
      length (grinFunctionParameters function) - hiddenParameterCount function
    hiddenParameterCount function
      | Map.member (grinFunctionName function) continuations = 1
      | otherwise = 0
    -- A recorded continuation must be the last parameter of its entry.
    -- Nothing else keeps the node arities and the calling convention in step.
    continuationParameterErrors =
      [ GrinLintContinuationParameter (grinFunctionName function)
      | function <- functions,
        Just continuation <- [Map.lookup (grinFunctionName function) continuations],
        lastParameter function /= Just continuation
      ]
    lastParameter function =
      case reverse (grinFunctionParameters function) of
        parameter : _ -> Just parameter
        [] -> Nothing

lintGlobal :: LintEnv -> GrinGlobal -> [GrinLintError]
lintGlobal env global = lintNode env Set.empty (grinGlobalNode global)

lintFunction :: LintEnv -> GrinFunction -> [GrinLintError]
lintFunction env function =
  resultErrors
    <> lintFunctionResult env (grinFunctionResultRep function) (grinFunctionBody function)
    <> lintExpr env bound (grinFunctionBody function)
  where
    bound = Set.fromList (grinFunctionParameters function)
    results = exprResults env (grinFunctionBody function)
    resultErrors =
      case grinFunctionResultRep function of
        ResultRep runtimeRep ->
          let expected = runtimeRepComponents runtimeRep
           in [GrinLintResultLayout "function result" expected actual | Placed actual <- results, actual /= expected]
                <> [GrinLintForwardedResultPlaced "function result" | Forwarded <- results]
        ResultForwarded -> [GrinLintForwardedFunctionPlaces actual | Placed actual <- results]

lintFunctionResult :: LintEnv -> GrinResultRep -> GrinExpr -> [GrinLintError]
lintFunctionResult env resultRep expr =
  case expr of
    GrinBind _ _ body -> lintFunctionResult env resultRep body
    GrinStore (GrinNode (GrinClosure functionName []) _) ->
      [ GrinLintSaturatedClosure functionName
      | Map.lookup functionName (lintFunctionResults env) == Just resultRep
      ]
    GrinStore {} -> []
    GrinEnsureHeap {} -> []
    GrinAllocate {} -> []
    GrinSafepoint {} -> []
    GrinStoreUnchecked (GrinNode (GrinClosure functionName []) _) ->
      [ GrinLintSaturatedClosure functionName
      | Map.lookup functionName (lintFunctionResults env) == Just resultRep
      ]
    GrinStoreUnchecked {} -> []
    GrinStoreRec _ body -> lintFunctionResult env resultRep body
    GrinStoreRecUnchecked _ body -> lintFunctionResult env resultRep body
    GrinIfWhnf _ ready slow -> lintFunctionResult env resultRep ready <> lintFunctionResult env resultRep slow
    GrinCase _ _ alternatives -> concatMap (lintFunctionResult env resultRep . grinAltRhs) alternatives
    _ -> []

lintExpr :: LintEnv -> Set GrinVar -> GrinExpr -> [GrinLintError]
lintExpr env bound expr =
  case expr of
    GrinConstant values -> concatMap (lintValue bound) values
    GrinBind [] valueExpr body
      | let results = exprResults env valueExpr,
        not (null results),
        all (== Forwarded) results,
        Just _ <- forwardedResultUses body ->
          lintExpr (env {lintForwardedResult = False}) bound valueExpr
            <> lintExpr (env {lintForwardedResult = True}) bound body
    GrinBind vars valueExpr body ->
      bindRepresentationErrors env vars valueExpr
        <> lintExpr env bound valueExpr
        <> lintExpr env (Set.fromList vars <> bound) body
    GrinStore node -> lintNode env bound node
    GrinEnsureHeap requiredWords roots -> lintValue bound requiredWords <> concatMap (lintValue bound) roots
    GrinAllocate requiredWords pinned roots -> lintValue bound requiredWords <> lintValue bound pinned <> concatMap (lintValue bound) roots
    GrinSafepoint top roots -> concatMap (lintValue bound) (maybe roots (: roots) top)
    GrinStoreUnchecked node -> lintNode env bound node
    GrinCpsUpdate name place node ->
      [GrinLintUnknownFunction name | name `Set.notMember` lintUpdatingThunks env]
        <> concatMap (lintValue bound) place
        <> lintNode env bound node
    GrinStoreRec bindings body ->
      let recursiveBound = Set.fromList (map fst bindings) <> bound
       in concatMap (lintNode env recursiveBound . snd) bindings
            <> lintExpr env recursiveBound body
    GrinStoreRecUnchecked bindings body ->
      let recursiveBound = Set.fromList (map fst bindings) <> bound
       in concatMap (lintNode env recursiveBound . snd) bindings
            <> lintExpr env recursiveBound body
    GrinUpdate pointer value ->
      [GrinLintUpdateNonLifted runtimeRep | let runtimeRep = grinValueRuntimeRep value, not (isLiftedRuntimeRep runtimeRep)]
        <> lintValue bound pointer
        <> lintValue bound value
    GrinUpdateBlackhole pointer value ->
      [GrinLintUpdateNonLifted runtimeRep | let runtimeRep = grinValueRuntimeRep value, not (isLiftedRuntimeRep runtimeRep)]
        <> lintValue bound pointer
        <> lintValue bound value
    GrinEval _ _ value ->
      [GrinLintEvalNonLifted runtimeRep | let runtimeRep = grinValueRuntimeRep value, runtimeRep /= liftedGrinRep]
        <> lintValue bound value
    GrinCpsEval update _ value continuation ->
      [GrinLintUnknownFunction name | EvalEnter name <- [update], Map.notMember name (lintFunctionArities env)]
        <> [GrinLintEvalNonLifted runtimeRep | let runtimeRep = grinValueRuntimeRep value, runtimeRep /= liftedGrinRep]
        <> lintValue bound value
        <> lintValue bound continuation
    GrinFetch tag value ->
      [GrinLintFetchNonPointer runtimeRep | let runtimeRep = grinValueRuntimeRep value, not (isPointerRuntimeRep runtimeRep)]
        <> [GrinLintFetchTag tag | isNothing (fetchFieldReps env tag), not (importedTag env tag)]
        <> lintValue bound value
    GrinCall resultRep functionName arguments ->
      lintKnownCall env bound resultRep functionName arguments
    GrinPrimitiveCall _ name arguments ->
      [GrinLintUnknownPrimitive name | name `Map.notMember` lintPrimitiveArities env]
        <> concatMap (lintValue bound) arguments
    GrinCpsPrimitiveCall _ name arguments continuation ->
      [GrinLintUnknownPrimitive name | name `Map.notMember` lintPrimitiveArities env]
        <> concatMap (lintValue bound) arguments
        <> lintValue bound continuation
    GrinApply _ function arguments -> lintValue bound function <> lintArgumentGroups bound arguments
    GrinForward -> [GrinLintInvalidForward | not (lintForwardedResult env)]
    GrinCpsApply _ function arguments continuation ->
      lintValue bound function
        <> lintArgumentGroups bound arguments
        <> lintValue bound continuation
    GrinContinue continuation values ->
      lintValue bound continuation <> concatMap (lintValue bound) values
    GrinCpsRaise exception continuation ->
      lintValue bound exception <> lintValue bound continuation
    GrinHalt values -> concatMap (lintValue bound) values
    GrinExit status ->
      [GrinLintRepresentationMismatch "exit status" (grinValueRuntimeRep status) IntRep | grinValueRuntimeRep status /= IntRep]
        <> lintValue bound status
    GrinIfWhnf value ready slow ->
      [GrinLintEvalNonLifted runtimeRep | let runtimeRep = grinValueRuntimeRep value, runtimeRep /= liftedGrinRep]
        <> lintValue bound value
        <> lintExpr env bound ready
        <> lintExpr env bound slow
    GrinCase scrutinee binder alternatives ->
      lintValue bound scrutinee
        <> concatMap (lintAlt env (Set.insert binder bound)) alternatives
    GrinThrow exception -> lintValue bound exception
    GrinCatch _ action handler state ->
      lintValue bound action
        <> lintValue bound handler
        <> concatMap (lintValue bound) state
    GrinForeignCallExpr foreignCall arguments ->
      let expectedReps = grinForeignOperandReps (grinForeignCallSignature foreignCall)
          actualReps = map grinValueRuntimeRep arguments
          descriptorErrors =
            case Map.lookup (grinForeignCallName foreignCall) (lintForeignCalls env) of
              Nothing -> [GrinLintUnknownForeignCall (grinForeignCallName foreignCall)]
              Just declared
                | declared /= foreignCall -> [GrinLintForeignCallDescriptorMismatch (grinForeignCallName foreignCall)]
                | otherwise -> []
       in descriptorErrors
            <> [ GrinLintForeignArity (grinForeignCallName foreignCall) (length expectedReps) (length actualReps)
               | length expectedReps /= length actualReps
               ]
            <> [ GrinLintRepresentationMismatch "foreign call argument" expected actual
               | (expected, actual) <- zip expectedReps actualReps,
                 expected /= actual
               ]
            <> concatMap (lintValue bound) arguments

lintKnownCall :: LintEnv -> Set GrinVar -> GrinResultRep -> FunctionName -> [GrinValue] -> [GrinLintError]
lintKnownCall env bound resultRep functionName arguments =
  functionErrors <> resultErrors <> concatMap (lintValue bound) arguments
  where
    functionErrors =
      case Map.lookup functionName (lintFunctionArities env) of
        Nothing -> [GrinLintUnknownFunction functionName]
        Just expected
          | expected /= length arguments -> [GrinLintFunctionArity functionName expected (length arguments)]
        Just _ -> []
    -- A callee that forwards its result serves a call site of any layout:
    -- the value goes to the continuation the call site reified. A callee
    -- with a layout must be called for that layout. After the CPS pass a
    -- call never returns, and its empty result says so.
    resultErrors =
      case Map.lookup functionName (lintFunctionResults env) of
        Just declared
          | declared /= ResultForwarded,
            declared /= resultRep,
            resultRep /= ResultRep cpsCallResultRep ->
              [GrinLintCallResult functionName declared resultRep]
        _ -> []

-- | The result of every call after the CPS pass, which hands the callee a
-- continuation and never returns.
cpsCallResultRep :: GrinRep
cpsCallResultRep = TupleRep []

bindRepresentationErrors :: LintEnv -> [GrinVar] -> GrinExpr -> [GrinLintError]
bindRepresentationErrors env vars valueExpr =
  [GrinLintResultLayout "bind" expected actual | Placed actual <- results, actual /= expected]
    <> [GrinLintForwardedResultPlaced "bind" | Forwarded <- results]
  where
    results = exprResults env valueExpr
    expected = map grinVarRuntimeRep vars

lintAlt :: LintEnv -> Set GrinVar -> GrinAlt -> [GrinLintError]
lintAlt env bound alt =
  indexErrors <> lintExpr env (Set.fromList (grinAltBinders alt) <> bound) (grinAltRhs alt)
  where
    -- An imported constructor has no declaration in the program, and its
    -- index comes from the imports.
    indexErrors =
      case grinAltCon alt of
        GrinDataAlt name index
          | Just declared <- Map.lookup name (lintConstructorIndices env),
            declared /= index ->
              [GrinLintConstructorIndex name declared index]
        GrinTagAlt (GrinThunk name) -> [GrinLintUnknownFunction name | Map.notMember name (lintFunctionArities env)]
        GrinTagAlt (GrinClosure name _) -> [GrinLintUnknownFunction name | Map.notMember name (lintFunctionArities env)]
        _ -> []

lintArgumentGroups :: Set GrinVar -> [[GrinValue]] -> [GrinLintError]
lintArgumentGroups bound groups =
  [GrinLintApplyGroupCount count | count < 1 || count > grinApplyGroupLimit]
    <> concatMap (lintValue bound) (concat groups)
  where
    count = length groups

lintValue :: Set GrinVar -> GrinValue -> [GrinLintError]
lintValue bound value =
  case value of
    GrinVarValue var
      | var `Set.member` bound -> []
      | otherwise -> [GrinLintUnboundVariable var]
    GrinGlobalValue _ -> []
    GrinLitValue _ -> []

lintNode :: LintEnv -> Set GrinVar -> GrinNode -> [GrinLintError]
lintNode env bound node =
  concatMap (lintValue bound) (grinNodeFields node)
    <> lintNodeFunction env node
    <> lintConstructorFields env node

lintConstructorFields :: LintEnv -> GrinNode -> [GrinLintError]
lintConstructorFields env node =
  case grinNodeTag node of
    GrinConstructor name remaining ->
      case Map.lookup name (lintConstructorLayouts env) of
        Just layouts
          | let suppliedCount = length layouts - remaining,
            suppliedCount < 0
              || actual /= concat (take suppliedCount layouts) ->
              [GrinLintConstructorLayout name (concat layouts) actual]
        _ -> []
    _ -> []
  where
    actual = map grinValueRuntimeRep (grinNodeFields node)

lintNodeFunction :: LintEnv -> GrinNode -> [GrinLintError]
lintNodeFunction env node =
  case grinNodeTag node of
    -- A thunk that updates itself also gives its own pointer to its entry.
    -- Its node can have more fields, which make room for the result.
    GrinThunk functionName
      | functionName `Set.member` lintUpdatingThunks env,
        Just expected <- Map.lookup functionName (lintFunctionNodeArities env) ->
          [GrinLintFunctionArity functionName expected (fieldCount + 1) | fieldCount + 1 < expected] <> checkThunkResult functionName
      | otherwise -> checkFunctionArity functionName fieldCount <> checkThunkResult functionName
    GrinClosure functionName _ | functionName == grinUpdateFrameFunction -> []
    GrinClosure functionName argumentLayouts -> checkClosureArity functionName argumentLayouts
    _ -> []
  where
    fieldCount = length (grinNodeFields node)
    checkFunctionArity functionName actual =
      case Map.lookup functionName (lintFunctionNodeArities env) of
        Nothing -> [GrinLintUnknownFunction functionName]
        Just expected
          | expected == actual -> []
          | otherwise -> [GrinLintFunctionArity functionName expected actual]
    checkClosureArity functionName argumentLayouts =
      checkFunctionArity functionName (fieldCount + length (concat argumentLayouts))
    -- A thunk's result is placed by the update, so it has a layout, and a
    -- lifted one.
    checkThunkResult functionName =
      case Map.lookup functionName (lintFunctionResults env) of
        Just (ResultRep runtimeRep)
          | isLiftedRuntimeRep runtimeRep -> []
        Just resultRep -> [GrinLintThunkResult functionName resultRep]
        Nothing -> []

duplicates :: (Ord a) => [a] -> [a]
duplicates = go Set.empty Set.empty
  where
    go _ repeated [] = Set.toAscList repeated
    go seen repeated (value : rest)
      | value `Set.member` seen = go seen (Set.insert value repeated) rest
      | otherwise = go (Set.insert value seen) repeated rest

-- | What one exit of an expression produces: values of a layout, or a
-- result a callee forwards to the continuation of the enclosing function.
data ExprResult
  = Placed ![GrinRep]
  | Forwarded
  deriving (Eq)

-- | Each returning case alternative contributes its own result.
-- Control transfers do not produce a result at this expression.
exprResults :: LintEnv -> GrinExpr -> [ExprResult]
exprResults env expr =
  case expr of
    GrinConstant values -> [Placed (map grinValueRuntimeRep values)]
    GrinBind _ _ body -> exprResults env body
    GrinStore {} -> [Placed [liftedGrinRep]]
    GrinEnsureHeap _ roots -> [Placed (map grinValueRuntimeRep roots)]
    GrinAllocate _ _ roots -> [Placed (AddrRep : map grinValueRuntimeRep roots)]
    GrinSafepoint _ roots -> [Placed (map grinValueRuntimeRep roots)]
    GrinStoreUnchecked {} -> [Placed [liftedGrinRep]]
    GrinStoreRec _ body -> exprResults env body
    GrinStoreRecUnchecked _ body -> exprResults env body
    GrinUpdate _ value -> [Placed [grinValueRuntimeRep value]]
    GrinUpdateBlackhole _ value -> [Placed [grinValueRuntimeRep value]]
    GrinEval _ runtimeRep _ -> [Placed (runtimeRepComponents runtimeRep)]
    GrinCpsEval {} -> []
    -- An unknown tag is its own error, so it places nothing here.
    GrinFetch tag _ -> maybe [] (pure . Placed) (fetchFieldReps env tag)
    GrinCall resultRep _ _ ->
      case resultRepComponents resultRep of
        Nothing -> [Forwarded]
        Just [] -> []
        Just components -> [Placed components]
    GrinPrimitiveCall runtimeRep _ _ -> [Placed (runtimeRepComponents runtimeRep)]
    GrinCpsPrimitiveCall {} -> []
    GrinApply resultRep _ _ -> maybe [Forwarded] (pure . Placed) (resultRepComponents resultRep)
    GrinForward -> [Forwarded]
    GrinCpsApply {} -> []
    GrinContinue {} -> []
    GrinCpsUpdate {} -> []
    GrinCpsRaise {} -> []
    GrinHalt {} -> []
    GrinExit {} -> []
    GrinIfWhnf _ ready slow -> exprResults env ready <> exprResults env slow
    GrinCase _ _ alternatives ->
      concatMap (exprResults env . grinAltRhs) alternatives
    GrinThrow {} -> []
    GrinCatch runtimeRep _ _ _ -> [Placed (runtimeRepComponents runtimeRep)]
    GrinForeignCallExpr foreignCall _ ->
      [Placed (grinForeignCallResultReps (grinForeignCallSignature foreignCall))]

-- | Whether a tag is a saturated constructor of another unit. The program
-- does not declare the layout of such a constructor.
importedTag :: LintEnv -> GrinNodeTag -> Bool
importedTag env tag =
  case tag of
    GrinConstructor name 0 -> Set.member name (lintImportedConstructors env)
    _ -> False

-- | The runtime layout of the fields of a node with the given tag. A
-- constructor declares its layout. A closure or a thunk stores the leading
-- parameters of its function: all of them but the ones the remaining
-- arguments supply.
fetchFieldReps :: LintEnv -> GrinNodeTag -> Maybe [GrinRep]
fetchFieldReps env tag =
  case tag of
    GrinConstructor name remaining -> do
      layouts <- Map.lookup name (lintConstructorLayouts env)
      let supplied = length layouts - remaining
      if supplied < 0 then Nothing else Just (concat (take supplied layouts))
    GrinClosure functionName layouts -> storedParameters functionName (length (concat layouts))
    GrinThunk functionName -> storedParameters functionName 0
  where
    storedParameters functionName suppliedLater = do
      parameters <- Map.lookup functionName (lintFunctionParameterReps env)
      nodeArity <- Map.lookup functionName (lintFunctionNodeArities env)
      let stored = nodeArity - suppliedLater
      if stored < 0 then Nothing else Just (take stored parameters)
