{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Reference interpreter for strict GRIN programs.
module Aihc.Grin.Interpret
  ( InterpretError (..),
    ProgramStreams (..),
    RuntimeValue (..),
    RefCountReport (..),
    interpretProgramBinding,
    interpretProgramIoBinding,
    interpretRefCounted,
    evalLiteralPrimitive,
  )
where

import Aihc.Fc.Fold (depositBits, extractBits, reverseBits)
import Aihc.Grin.RefCount (dropPrimitive, dupPrimitive, fetchPrimitive, framePrimitive, insertRefCounts, openPrimitive, openSeparator)
import Aihc.Grin.Syntax
import Aihc.Testing.ForeignCall (Arg, RetType, argCDouble, argCFloat, argInt16, argInt32, argInt64, argInt8, argPtr, argWord16, argWord32, argWord64, argWord8, callFFI, retCDouble, retCFloat, retInt16, retInt32, retInt64, retInt8, retPtr, retVoid, retWord16, retWord32, retWord64, retWord8)
import Control.Concurrent qualified as Host
import Control.Exception (SomeException, bracket, displayException, fromException, mask_, onException, try)
import Control.Monad (foldM, unless, void, when, zipWithM, zipWithM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, catchE, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT, gets, modify', runStateT)
import Data.Bits (complement, countLeadingZeros, countTrailingZeros, popCount, shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.Char qualified as Char
import Data.Foldable qualified as Foldable
import Data.Graph qualified as Graph
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int16, Int32, Int64, Int8)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq, ViewL (..), (|>))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Typeable (cast)
import Data.Word (Word16, Word32, Word64, Word8)
import Foreign.C.Error (Errno (..), getErrno, resetErrno)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Array (newArray0, peekArray, pokeArray, withArray0)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (FunPtr, IntPtr (..), Ptr, alignPtr, castFunPtrToPtr, castPtr, intPtrToPtr, minusPtr, nullPtr, plusPtr, ptrToIntPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import GHC.Clock qualified as Host
import GHC.Exts (Double (D#), Float (F#), fmaddDouble#, fmaddFloat#)
import GHC.Float (castDoubleToWord64, castFloatToWord32, castWord32ToFloat, castWord64ToDouble, double2Float, expm1, float2Double, log1p)
import GHC.IO.FD qualified as HostFD
import GHC.IO.Handle.FD qualified as HandleFD
import GHC.IO.Handle.Internals qualified as HostHandle
import GHC.IO.Handle.Types qualified as HostHandle
import System.IO (Handle, IOMode (..), hClose, hFlush, hWaitForInput, openBinaryFile, stderr, stdin, stdout)
import System.IO.Error (isEOFError)
import System.Mem.StableName qualified as Host
import System.Posix.DynamicLinker (DL (Default), dlsym)
import System.Posix.Internals qualified as Posix

data InterpretError
  = InterpretUnboundVariable !GrinVar
  | InterpretMissingBinding !Text
  | InterpretUnknownFunction !FunctionName
  | InterpretFunctionArity !FunctionName !Int !Int
  | InterpretConstructorArity !Text !Int !Int
  | InterpretApplyNonFunction !RuntimeValue
  | InterpretNoMatchingAlternative !RuntimeValue
  | InterpretPrimitiveArity !Text !Int
  | InterpretPrimitiveTypeError !Text !RuntimeValue
  | InterpretForeignArity !Text !Int !Int
  | InterpretForeignTypeError !Text !RuntimeValue
  | InterpretForeignLookupError !Text !Text
  | InterpretInvalidArrayIndex !Text !Integer !Int
  | InterpretInvalidByteArrayRange !Text !Integer !Integer !Int
  | InterpretResultArity !Int !Int
  | InterpretInvalidThunkResult ![RuntimeValue]
  | InterpretInvalidThunkResultRep !FunctionName !GrinResultRep
  | InterpretInvalidUpdateValue !RuntimeValue
  | InterpretExpectedLocation !RuntimeValue
  | InterpretInvalidLocation !Int
  | InterpretBlackhole !Int
  | -- | An evaluation reached a thunk that a single-entry evaluation had
    -- already entered. The analysis that chose the single entry was wrong.
    InterpretSingleEntryReentered !Int
  | -- | A thunk that a single-entry evaluation entered gave a value that is
    -- not in weak-head normal form. Without an update frame, nothing
    -- evaluates that value further.
    InterpretSingleEntryResult !FunctionName !RuntimeValue
  | -- | A fetch found a node with a different tag.
    InterpretFetchTag !GrinNodeTag !RuntimeValue
  | InterpretNoRunnableThreads
  | -- | control0# found no prompt with its tag in the current state thread.
    InterpretNoMatchingPrompt
  | -- | control0# would have captured the evaluation of the thunk at the
    -- location: an update entry lay between the call and its prompt.
    InterpretCaptureAcrossThunk !Int
  | -- | The control stack did not hold the entry a return expected.
    InterpretControlStack !Text
  | InterpretForeignCallbackUnsupported
  | -- | A foreign call takes or gives an unlifted heap object, such as a
    -- ThreadId#. The interpreter keeps heap objects in Haskell, so C cannot
    -- read them.
    InterpretForeignHeapObjectUnsupported !Text
  | InterpretCpsExpression !GrinExpr
  | InterpretProcessExit !Integer
  | InterpretRaisedException !Text
  | -- | The run with reference counts found an operation on an object that is
    -- already free.
    InterpretRefCountFreed !Text !Int
  | -- | The run with reference counts does not support the primitive.
    InterpretRefCountUnsupported !Text
  deriving (Eq, Show)

data RuntimeValue
  = RuntimeLit !GrinLiteral
  | RuntimeAddress !(Ptr ())
  | RuntimeArray !GrinArray
  | RuntimeByteArray !GrinByteArray
  | RuntimeCompact !GrinCompact
  | RuntimeIOError !Integer
  | RuntimeIOHandle !GrinIOHandle
  | RuntimeIORequest !GrinIORequest
  | RuntimeMVar !Int
  | RuntimeNode !GrinNodeTag ![RuntimeValue]
  | RuntimeLocation !Int
  | RuntimeMutVar !GrinMutVar
  | RuntimeStableName !GrinStableName
  | RuntimePromptTag !Int
  | RuntimeContinuation !GrinContinuation
  | RuntimeStateToken
  deriving (Eq, Show)

-- | The part of a computation that control0# captured: the control entries
-- between the call and the prompt, top first, and the interpreter
-- continuation of the call. The number identifies the capture. See
-- 'raiseScheduled' for the control stack.
data GrinContinuation = GrinContinuation !Int ![ControlEntry] !ScheduledContinuation

instance Eq GrinContinuation where
  GrinContinuation left _ _ == GrinContinuation right _ _ = left == right

instance Show GrinContinuation where
  show _ = "<continuation>"

-- | A mutable variable and its object number.
data GrinMutVar = GrinMutVar !Int !(IORef RuntimeValue)

data GrinStableName
  = forall a. GrinStableName !(Host.StableName a)
  | GrinLocationName !Int
  | -- | The stable name of a byte array is the address of its contents.
    -- Each byte array has its own buffer, and the machine frees the
    -- buffers only at its end. A host stable name of a field of the
    -- array is not stable, because the host can make a new box for the
    -- field at each use.
    GrinByteArrayName !(Ptr ())

instance Eq GrinStableName where
  GrinStableName left == GrinStableName right = Host.eqStableName left right
  GrinLocationName left == GrinLocationName right = left == right
  GrinByteArrayName left == GrinByteArrayName right = left == right
  _ == _ = False

instance Show GrinStableName where
  show _ = "<stable-name>"

data GrinCompact = GrinCompact !(IORef CompactBlocks)
  deriving (Eq)

instance Show GrinCompact where
  show _ = "<compact>"

data CompactBlocks = CompactBlocks !Integer !Integer !Integer !Integer

-- | An array and its object number.
data GrinArray = GrinArray !Int !(IORef [RuntimeValue]) !(IORef Bool) !(Maybe GrinCompact)

newGrinArray :: Bool -> Maybe GrinCompact -> [RuntimeValue] -> EvalM GrinArray
newGrinArray frozen owner elements = do
  number <- freshObjectNumber
  liftEvalIO (GrinArray number <$> newIORef elements <*> newIORef frozen <*> pure owner)

instance Eq GrinArray where
  GrinArray left _ _ _ == GrinArray right _ _ _ = left == right

instance Show GrinArray where
  show _ = "<array>"

instance Eq GrinMutVar where
  GrinMutVar left _ == GrinMutVar right _ = left == right

instance Show GrinMutVar where
  show _ = "<mutvar>"

data GrinByteArray = GrinByteArray
  { grinByteArrayNumber :: !Int,
    grinByteArraySize :: !(IORef Int),
    grinByteArrayContents :: !(Ptr ()),
    grinByteArrayPinned :: !Bool,
    grinByteArrayFrozen :: !(IORef Bool),
    grinByteArrayCompact :: !(Maybe GrinCompact),
    grinByteArrayAlignment :: !Int
  }

instance Eq GrinByteArray where
  left == right = grinByteArraySize left == grinByteArraySize right

instance Show GrinByteArray where
  show _ = "<byte-array>"

data GrinIOHandle = GrinIOHandle !Int !Handle

instance Eq GrinIOHandle where
  GrinIOHandle left _ == GrinIOHandle right _ = left == right

instance Show GrinIOHandle where
  show _ = "<io-handle>"

data GrinIOOperation
  = GrinRead !GrinIOHandle !(Ptr ()) !Int !Int
  | GrinWrite !GrinIOHandle !(Ptr ()) !Int !Int
  | GrinOpen !Text !Integer
  | -- | A wait until the handle is ready for input ('False') or output
    -- ('True'), or until the given number of milliseconds passes. A negative
    -- number waits with no limit.
    GrinWaitReady !GrinIOHandle !Bool !Int
  | GrinWaitUntil !Word64
  | -- | A transaction wait while other threads can run. Another thread can
    -- commit, so the waiting thread yields and then runs its transaction
    -- again. The native runtime parks the thread until a commit or a timer.
    GrinWaitYield
  deriving (Eq, Show)

data GrinIOResult
  = GrinIOInt !Integer
  | GrinIOOpenResult !(Either Integer GrinIOHandle)
  deriving (Eq, Show)

data GrinIOState
  = GrinIOSubmitted !GrinIOOperation
  | GrinIOCompleted !GrinIOResult
  | GrinIOConsumed
  deriving (Eq, Show)

newtype GrinIORequest = GrinIORequest (IORef GrinIOState)

instance Eq GrinIORequest where
  GrinIORequest left == GrinIORequest right = left == right

instance Show GrinIORequest where
  show _ = "<io-request>"

type Env = Map GrinVar RuntimeValue

data HeapCell
  = HeapSuspended !FunctionName ![RuntimeValue]
  | HeapValue !RuntimeValue
  | HeapRaised !RuntimeValue
  | HeapBlackhole
  | -- | A thunk that a single-entry evaluation entered. The native runtime
    -- leaves such a thunk as it was. The interpreter marks it, so that a
    -- second evaluation, which the analysis promised cannot occur, fails.
    HeapEntered
  | -- | A green thread, which carries the number that identifies it.
    HeapThread !Word64

data Machine = Machine
  { machineFunctions :: !(Map FunctionName GrinFunction),
    -- | The index of each constructor in its data declaration.
    machineConstructorIndices :: !(Map Text Int),
    machineGlobals :: !(Map Text RuntimeValue),
    machineHeap :: !(IntMap HeapCell),
    -- | The next location of a cell. The other counted objects take their
    -- numbers from the same sequence.
    machineNextLocation :: !Int,
    -- | The reference counts, in a run that has them.
    machineRefCounts :: !(Maybe RefCounts),
    machineCompactLocations :: !(IntMap GrinCompact),
    machineMVars :: !(IntMap GrinMVarState),
    -- | The next number for a prompt tag or a capture.
    machineNextPromptNumber :: !Int,
    -- | The control stack of the thread that runs now, top first. See
    -- 'raiseScheduled'.
    machineControlStack :: ![ControlEntry],
    machineTimers :: ![(Word64, GrinMutVar, RuntimeValue)],
    machineTransactions :: ![[(GrinMutVar, RuntimeValue)]],
    machineRunQueue :: !(Seq ThreadAction),
    -- | The threads that yielded in a transaction wait after the last commit
    -- or timer. Only another thread can then wake them. See 'GrinWaitYield'.
    machineWaitingThreads :: ![RuntimeValue],
    -- | The thread that runs now. The value is the location of its cell.
    machineCurrentThread :: !RuntimeValue,
    machineNextThreadId :: !Word64,
    -- | The numbers of the forked threads that ended.
    machineFinishedThreads :: !(Set Word64),
    machineStreams :: !ProgramStreams,
    machineAllocations :: !(IORef [Ptr ()])
  }

-- | The standard streams of the interpreted program.
--
-- The caller gives the handles. The interpreter does not use the 'System.IO.stdout'
-- handle of the host on its own. A host, for example a test runner, writes its own
-- messages to that handle from other threads. A test can then give a handle on
-- file descriptor 1, redirect the descriptor, and get only the output of the program.
data ProgramStreams = ProgramStreams
  { programStdin :: !Handle,
    programStdout :: !Handle,
    programStderr :: !Handle
  }

data EvalFailure
  = EvalInterpret !InterpretError
  | EvalRaised !RuntimeValue

type EvalM = ExceptT EvalFailure (StateT Machine IO)

-- | A suspended direct-style continuation. Keeping the continuation as an
-- interpreter action lets yield# switch threads without relying on the host
-- call stack to represent the resumed computation.
-- | A suspended thread: the location of its cell, its control stack, and how
-- it continues.
data ThreadAction = ThreadAction !RuntimeValue ![ControlEntry] !(EvalM [RuntimeValue])

-- | One entry of a thread's control stack: what a raise, a return, or a
-- capture finds between the running code and the rest of the program.
--
-- The interpreter's continuations are host closures, so a catch handler or
-- a prompt kept on the host stack would be lost as soon as a capture
-- unwound past it. Instead every catch, prompt, and thunk under evaluation
-- pushes an entry, and returns, raises, and captures pop them: the same
-- discipline as the native continuation chain, whose frame kinds these
-- entries mirror.
data ControlEntry
  = -- | The handler of a catch, the state it is applied with, and where the
    -- catch returns to.
    ControlCatch !RuntimeValue ![RuntimeValue] !ScheduledContinuation
  | -- | A prompt with the numbered tag, and where it returns to.
    ControlPrompt !Int !ScheduledContinuation
  | -- | A thunk under evaluation: its location and the cell to restore if
    -- the evaluation raises.
    ControlUpdate !Int !HeapCell
  | -- | Where a resumed capture returns to when its body reaches the return
    -- of the prompt it was captured up to. A raise and a capture both pass
    -- through it, since a resume installs no prompt.
    ControlResume !ScheduledContinuation
  | -- | An action that runs with the masking state, numbered as
    -- getMaskingState# numbers it, and where the action returns to. The
    -- nearest mask entry gives the state of the thread.
    ControlMask !Integer !ScheduledContinuation
  | -- | The references that a suspended bind owns, in a run with reference
    -- counts. The return pops the entry, and a raise drops the references.
    ControlFrame ![RuntimeValue]

newtype MVarValueWaiter = MVarValueWaiter (RuntimeValue -> ThreadAction)

data GrinMVarState = GrinMVarState
  { grinMVarValue :: !(Maybe RuntimeValue),
    grinMVarReaders :: !(Seq MVarValueWaiter),
    grinMVarTakers :: !(Seq MVarValueWaiter),
    grinMVarPutters :: !(Seq (RuntimeValue, ThreadAction))
  }

type ScheduledContinuation = [RuntimeValue] -> EvalM [RuntimeValue]

-- | Interpret and render a named top-level binding using the raw constructor
-- representation shared by the compiler pipeline evaluation fixtures.
interpretProgramBinding :: ProgramStreams -> Text -> GrinProgram -> IO (Either InterpretError Text)
interpretProgramBinding = interpretProgramBindingWith pure

-- | Interpret a named top-level binding and explicitly run its value as an IO
-- action. The caller, rather than GRIN, owns the decision to use this entry
-- point.
interpretProgramIoBinding :: ProgramStreams -> Text -> GrinProgram -> IO (Either InterpretError Text)
interpretProgramIoBinding = interpretProgramBindingWith runIOValue

-- | Insert reference counts into the program and interpret it, as
-- 'interpretProgramBinding' does, or as 'interpretProgramIoBinding' does when
-- the flag is set. Each object goes away when its count gets to zero.
interpretRefCounted :: Bool -> ProgramStreams -> Text -> GrinProgram -> IO (Either InterpretError (Either Text Text, RefCountReport))
interpretRefCounted runsAction streams name program = withMachine streams program $ \initial -> do
  let machine =
        initial
          { -- The map is lazy, so the pass changes only the functions that run.
            machineFunctions = LazyMap.map insertRefCounts (machineFunctions initial),
            machineRefCounts = Just (emptyRefCounts (machineNextLocation initial))
          }
  evaluateBinding (action `catchE` raised) machine
  where
    action = do
      value <- lookupBinding name
      forced <- forceValue value
      result <- if runsAction then runIOValue forced else pure forced
      finish Right result
    raised failure =
      case failure of
        EvalRaised exception -> finish Left exception
        EvalInterpret _ -> throwE failure
    finish wrap result = do
      -- An exception of a field replaces the result, which loses its reference.
      rendered <- renderRawValueM result `catchE` \failure -> releaseValues [result] >> throwE failure
      pending <- maybe [] refPending <$> getsMachine machineRefCounts
      releaseValues (result : pending)
      report <- refCountReport
      pure (wrap rendered, report)

interpretProgramBindingWith :: (RuntimeValue -> EvalM RuntimeValue) -> ProgramStreams -> Text -> GrinProgram -> IO (Either InterpretError Text)
interpretProgramBindingWith enterValue streams name program =
  withMachine streams program (evaluateBinding action)
  where
    action = do
      value <- lookupBinding name
      forced <- forceValue value
      result <- enterValue forced
      renderRawValueM result

lookupBinding :: Text -> EvalM RuntimeValue
lookupBinding name = do
  globals <- getsMachine machineGlobals
  case Map.lookup name globals of
    Just binding -> pure binding
    Nothing -> throwInterpret (InterpretMissingBinding name)

evaluateBinding :: EvalM result -> Machine -> IO (Either InterpretError result)
evaluateBinding action machine = do
  (result, finalMachine) <- runStateT (runExceptT action) machine
  case result of
    Right rendered -> pure (Right rendered)
    Left (EvalInterpret err) -> pure (Left err)
    Left (EvalRaised exception) -> do
      (renderResult, _) <- runStateT (runExceptT (renderRawValueM exception)) finalMachine
      pure $
        case renderResult of
          Right rendered -> Left (InterpretRaisedException rendered)
          Left _ -> Left (InterpretRaisedException (T.pack (show exception)))

-- | Run one primitive on literal arguments in a machine with no program.
-- This defines the value of a primitive for the compile-time folding of
-- 'Aihc.Fc.Fold', which the test suite checks against it. A primitive
-- that gives anything but literals is a type error here.
evalLiteralPrimitive :: Text -> [GrinLiteral] -> IO (Either InterpretError [GrinLiteral])
evalLiteralPrimitive name arguments =
  withMachine streams (GrinProgram [] [] [] [] [] [] [] Map.empty) $ \machine -> do
    (result, _) <- runStateT (runExceptT action) machine
    pure $ case result of
      Right literals -> Right literals
      Left (EvalInterpret err) -> Left err
      Left (EvalRaised exception) -> Left (InterpretPrimitiveTypeError name exception)
  where
    streams = ProgramStreams {programStdin = stdin, programStdout = stdout, programStderr = stderr}
    action = evalPrimitive name (map RuntimeLit arguments) >>= mapM literal
    literal value =
      case value of
        RuntimeLit lit -> pure lit
        other -> throwInterpret (InterpretPrimitiveTypeError name other)

-- | Retain raw allocation owners until the result or exception is rendered.
-- An address can refer to an interior byte, so the scope frees only raw owners.
withMachine :: ProgramStreams -> GrinProgram -> (Machine -> IO value) -> IO value
withMachine streams program action =
  bracket (newIORef []) release $ \allocations ->
    action (initialMachine streams program allocations)
  where
    release allocations = readIORef allocations >>= mapM_ free

initialMachine :: ProgramStreams -> GrinProgram -> IORef [Ptr ()] -> Machine
initialMachine streams program allocations =
  Machine
    { machineStreams = streams,
      machineAllocations = allocations,
      machineFunctions =
        Map.fromList
          [ (grinFunctionName function, function)
          | function <- grinFunctions program
          ],
      machineConstructorIndices =
        Map.fromList
          [ (grinConstructorName declaration, grinConstructorIndex declaration)
          | declaration <- grinConstructors program
          ],
      machineGlobals = globals,
      machineHeap =
        IntMap.insert mainThreadLocation (HeapThread mainThreadId) $
          IntMap.fromList
            [ (location, storedCell (staticNode node))
            | ((_, node), location) <- zip globalNodes [0 ..]
            ],
      machineNextLocation = length globalNodes + 1,
      machineRefCounts = Nothing,
      machineCompactLocations = IntMap.empty,
      machineMVars = IntMap.empty,
      machineNextPromptNumber = 0,
      machineControlStack = [],
      machineTransactions = [],
      machineTimers = [],
      machineRunQueue = Seq.empty,
      machineWaitingThreads = [],
      -- The program starts on the main thread, which has the first number.
      machineCurrentThread = RuntimeLocation mainThreadLocation,
      machineNextThreadId = mainThreadId + 1,
      machineFinishedThreads = Set.empty
    }
  where
    mainThreadLocation = length globalNodes
    mainThreadId = 1
    globalNodes = Map.toAscList globalNodeMap
    globalNodeMap =
      Map.unions
        [ Map.fromList [(grinGlobalName global, grinGlobalNode global) | global <- grinGlobals program],
          Map.fromList
            [ (constructor, GrinNode (GrinConstructor constructor 0) [])
            | declaration <- grinConstructors program,
              let constructor = grinConstructorName declaration,
              null (grinConstructorLayouts declaration)
            ]
        ]
    globals =
      Map.fromList
        [ (name, RuntimeLocation location)
        | ((name, _), location) <- zip globalNodes [0 ..]
        ]
    staticNode (GrinNode tag fields) = RuntimeNode tag (map staticValue fields)
    staticValue value =
      case value of
        GrinVarValue var ->
          case Map.lookup (grinVarName var) globals of
            Just runtimeValue -> runtimeValue
            Nothing -> error ("GRIN interpreter found an unbound static global " <> T.unpack (grinVarName var))
        GrinGlobalValue name ->
          case Map.lookup name globals of
            Just runtimeValue -> runtimeValue
            Nothing -> error ("GRIN interpreter found an external static global " <> T.unpack name)
        GrinLitValue literal -> RuntimeLit literal

evalScheduledExpr :: Env -> GrinExpr -> ScheduledContinuation -> EvalM [RuntimeValue]
evalScheduledExpr env expr continue =
  case expr of
    GrinConstant values -> continue =<< mapM (materializeValue env) values
    GrinBind [] (GrinPrimitiveCall _ frame owned) (GrinBind vars valueExpr body)
      | frame == framePrimitive -> do
          pushControl . ControlFrame =<< mapM (materializeValue env) owned
          evalScheduledExpr env valueExpr $ \values -> do
            references <- popFrame
            case forwardedResultUses body of
              Just _ | null vars -> releaseValues references >> continue values
              _
                | length vars == length values ->
                    evalScheduledExpr (Map.fromList (zip vars values) `Map.union` env) body continue
                | otherwise -> throwInterpret (InterpretResultArity (length vars) (length values))
    GrinBind [] valueExpr body
      | Just owners <- forwardedResultUses body ->
          evalScheduledExpr env valueExpr $ \values -> do
            mapM_ (materializeValue env) owners
            continue values
    GrinBind vars valueExpr body ->
      evalScheduledExpr env valueExpr $ \values ->
        if length vars == length values
          then evalScheduledExpr (Map.fromList (zip vars values) `Map.union` env) body continue
          else throwInterpret (InterpretResultArity (length vars) (length values))
    GrinStore node -> do
      value <- materializeNode env node >>= allocateCell . storedCell
      whenRefCounted (registerObject False value)
      continue [value]
    GrinEnsureHeap _ roots -> continue =<< mapM (materializeValue env) roots
    GrinAllocate {} -> rejectCpsExpression
    GrinSafepoint _ roots -> continue =<< mapM (materializeValue env) roots
    GrinStoreUnchecked node -> do
      value <- materializeNode env node >>= allocateCell . storedCell
      continue [value]
    GrinStoreRec bindings body -> do
      locations <- mapM (const (allocateLocation HeapBlackhole)) bindings
      let recursiveBindings = zip (map fst bindings) (map RuntimeLocation locations)
          recursiveEnv = Map.fromList recursiveBindings `Map.union` env
      runtimeNodes <- mapM (materializeNode recursiveEnv . snd) bindings
      mapM_ (uncurry writeCell) (zip locations (map storedCell runtimeNodes))
      whenRefCounted (registerGroup (zip locations runtimeNodes))
      evalScheduledExpr recursiveEnv body continue
    GrinStoreRecUnchecked bindings body -> do
      locations <- mapM (const (allocateLocation HeapBlackhole)) bindings
      let recursiveBindings = zip (map fst bindings) (map RuntimeLocation locations)
          recursiveEnv = Map.fromList recursiveBindings `Map.union` env
      runtimeNodes <- mapM (materializeNode recursiveEnv . snd) bindings
      mapM_ (uncurry writeCell) (zip locations (map storedCell runtimeNodes))
      evalScheduledExpr recursiveEnv body continue
    GrinUpdate pointer value -> do
      pointerValue <- materializeValue env pointer
      updatedValue <- materializeValue env value
      result <- updateValue pointerValue updatedValue
      continue [result]
    GrinUpdateBlackhole {} -> rejectCpsExpression
    GrinEval EvalUpdate _ value -> do
      runtimeValue <- materializeValue env value
      forceScheduledValue runtimeValue (continue . (: []))
    GrinEval EvalSingleEntry _ value -> do
      runtimeValue <- materializeValue env value
      forceSingleEntryValue runtimeValue (continue . (: []))
    GrinFetch tag value -> do
      runtimeValue <- materializeValue env value
      continue =<< fetchFields tag runtimeValue
    GrinCpsEval {} -> rejectCpsExpression
    GrinIfWhnf {} -> rejectCpsExpression
    GrinCall _ functionName arguments -> do
      argumentValues <- mapM (materializeValue env) arguments
      callScheduledFunction functionName argumentValues continue
    GrinPrimitiveCall _ name arguments -> do
      argumentValues <- mapM (materializeValue env) arguments
      evalScheduledPrimitive name argumentValues continue
    GrinCpsPrimitiveCall {} -> rejectCpsExpression
    GrinApply _ function arguments -> do
      functionValue <- materializeValue env function
      argumentValues <- mapM (mapM (materializeValue env)) arguments
      applyScheduledGroups functionValue argumentValues continue
    GrinForward -> rejectCpsExpression
    GrinCpsApply {} -> rejectCpsExpression
    GrinContinue {} -> rejectCpsExpression
    GrinCpsRaise {} -> rejectCpsExpression
    GrinHalt {} -> rejectCpsExpression
    GrinExit status -> do
      statusValue <- materializeValue env status
      throwInterpret . InterpretProcessExit =<< expectIntPrimitiveArgument "exit" statusValue
    GrinCase scrutinee binder alternatives -> do
      value <- materializeValue env scrutinee
      matchScheduledAlternative (Map.insert binder value env) value alternatives continue
    GrinThrow exception -> do
      exceptionValue <- materializeValue env exception
      raiseScheduled exceptionValue
    GrinCatch runtimeRep action handler state -> do
      actionValue <- materializeValue env action
      handlerValue <- materializeValue env handler
      stateValues <- mapM (materializeValue env) state
      let receive results = do
            let expectedCount = length (runtimeRepComponents runtimeRep)
            case length results - expectedCount of
              0 -> continue results
              1 -> continue (drop 1 results)
              _ -> throwInterpret (InterpretResultArity expectedCount (length results))
      pushControl (ControlCatch handlerValue stateValues receive)
      forceScheduledValue actionValue (\forcedAction -> applyScheduledValue forcedAction stateValues returnThroughControl)
    GrinForeignCallExpr foreignCall arguments -> do
      argumentValues <- mapM (materializeValue env) arguments
      continue =<< executeForeignCall foreignCall argumentValues
  where
    rejectCpsExpression = throwInterpret (InterpretCpsExpression expr)

evalScheduledPrimitive :: Text -> [RuntimeValue] -> ScheduledContinuation -> EvalM [RuntimeValue]
evalScheduledPrimitive name arguments continue = do
  counted <- isRefCounted
  if counted
    then evalRefCountedPrimitive name arguments continue
    else evalTransferPrimitive name arguments continue

-- | A primitive that can transfer control, or an ordinary primitive.
evalTransferPrimitive :: Text -> [RuntimeValue] -> ScheduledContinuation -> EvalM [RuntimeValue]
evalTransferPrimitive "fork#" [action] continue = do
  threadId <- allocateThread
  -- A new thread starts with an empty control stack and the masking state
  -- of its parent, as in GHC.
  state <- currentMaskState
  pushThread $
    ThreadAction
      threadId
      (ControlFrame [action] : [ControlMask state (const scheduleNextThread) | state /= unmasked])
      ( -- The child thread enters its own closure. Forking a thunk is legal, and
        -- an already forced action may sit behind an indirection, so neither is
        -- a value 'applyScheduledValue' can consume directly.
        (popFrame >> forceScheduledValue action (\entered -> applyScheduledValue entered [] (\results -> releaseValues results >> endChild)))
          `catchE` finishChild
      )
  continue [threadId]
evalTransferPrimitive "yield#" [] continue = do
  enqueueThread (continue [])
  scheduleNextThread
evalTransferPrimitive "awaitIO#" [RuntimeIORequest request@(GrinIORequest reference)] continue = do
  state <- liftEvalIO (readIORef reference)
  case state of
    GrinIOSubmitted GrinWaitYield -> do
      liftEvalIO (writeIORef reference (GrinIOCompleted (GrinIOInt 1)))
      enqueueThread (continue [])
      scheduleNextThread
    _ -> do
      completeIORequest request
      continue []
evalTransferPrimitive "newMVar#" [] continue = do
  identifier <- freshObjectNumber
  let mvar =
        GrinMVarState
          { grinMVarValue = Nothing,
            grinMVarReaders = Seq.empty,
            grinMVarTakers = Seq.empty,
            grinMVarPutters = Seq.empty
          }
  modifyMachine $ \machine ->
    machine
      { machineMVars = IntMap.insert identifier mvar (machineMVars machine)
      }
  whenRefCounted (registerObject True (RuntimeMVar identifier))
  continue [RuntimeMVar identifier]
evalTransferPrimitive "readMVar#" [mvarValue] continue = do
  (identifier, mvar) <- expectMVarPrimitiveArgument "readMVar#" mvarValue
  case grinMVarValue mvar of
    Just value -> duplicateValues [value] >> continue [value]
    Nothing -> do
      owner <- getsMachine machineCurrentThread
      stack <- getsMachine machineControlStack
      let waiter = valueWaiter owner stack continue
      writeMVarState identifier mvar {grinMVarReaders = grinMVarReaders mvar |> waiter}
      scheduleNextThread
evalTransferPrimitive "takeMVar#" [mvarValue] continue = do
  (identifier, mvar) <- expectMVarPrimitiveArgument "takeMVar#" mvarValue
  case grinMVarValue mvar of
    Nothing -> do
      owner <- getsMachine machineCurrentThread
      stack <- getsMachine machineControlStack
      let waiter = valueWaiter owner stack continue
      writeMVarState identifier mvar {grinMVarTakers = grinMVarTakers mvar |> waiter}
      scheduleNextThread
    Just value -> do
      case Seq.viewl (grinMVarPutters mvar) of
        EmptyL -> writeMVarState identifier mvar {grinMVarValue = Nothing}
        (nextValue, putter) :< remaining -> do
          writeMVarState
            identifier
            mvar
              { grinMVarValue = Just nextValue,
                grinMVarPutters = remaining
              }
          pushThread putter
      continue [value]
evalTransferPrimitive "putMVar#" [mvarValue, value] continue = do
  (identifier, mvar) <- expectMVarPrimitiveArgument "putMVar#" mvarValue
  case grinMVarValue mvar of
    Just _ -> do
      owner <- getsMachine machineCurrentThread
      stack <- getsMachine machineControlStack
      let putter = ThreadAction owner stack (continue [])
      writeMVarState identifier mvar {grinMVarPutters = grinMVarPutters mvar |> (value, putter)}
      scheduleNextThread
    Nothing -> do
      mapM_ (\reader -> duplicateValues [value] >> enqueueValueWaiter value reader) (grinMVarReaders mvar)
      case Seq.viewl (grinMVarTakers mvar) of
        EmptyL ->
          writeMVarState
            identifier
            mvar
              { grinMVarValue = Just value,
                grinMVarReaders = Seq.empty
              }
        taker :< remaining -> do
          enqueueValueWaiter value taker
          writeMVarState
            identifier
            mvar
              { grinMVarReaders = Seq.empty,
                grinMVarTakers = remaining
              }
      continue []
evalTransferPrimitive "newPromptTag#" [] continue = do
  number <- freshPromptNumber
  continue [RuntimePromptTag number]
evalTransferPrimitive "prompt#" [tagValue, action] continue = do
  tag <- expectPromptTagPrimitiveArgument "prompt#" tagValue
  pushControl (ControlPrompt tag continue)
  forceScheduledValue action (\entered -> applyScheduledValue entered [] returnThroughControl)
evalTransferPrimitive "aihcControl0#" [tagValue, function] continue = do
  tag <- expectPromptTagPrimitiveArgument "aihcControl0#" tagValue
  (entries, promptContinue) <- captureControl tag []
  number <- freshObjectNumber
  let captured = RuntimeContinuation (GrinContinuation number entries continue)
  whenRefCounted (registerObject False captured)
  -- The prompt is popped with the entries above it, so the function runs
  -- where the prompt returned to.
  applyScheduledValue function [captured] promptContinue
evalTransferPrimitive "maskAsyncExceptions#" [action] continue = runWithMask maskedInterruptible action continue
evalTransferPrimitive "maskUninterruptible#" [action] continue = runWithMask maskedUninterruptible action continue
evalTransferPrimitive "unmaskAsyncExceptions#" [action] continue = runWithMask unmasked action continue
-- The interpreter runs one thread at a time and has no delivery points, so
-- only a throwTo to the running thread is supported. It raises at once.
evalTransferPrimitive "killThread#" [thread, exception] _ = do
  current <- getsMachine machineCurrentThread
  case (current, thread) of
    (RuntimeLocation currentLocation, RuntimeLocation targetLocation)
      | currentLocation == targetLocation -> raiseScheduled exception
    _ ->
      throwInterpret (InterpretControlStack "the GRIN interpreter supports a throwTo only to the running thread")
evalTransferPrimitive "aihcResume#" [capturedValue, action] continue = do
  GrinContinuation _ entries body <- expectContinuationPrimitiveArgument "aihcResume#" capturedValue
  whenRefCounted (void (openObject capturedValue))
  modifyMachine $ \machine ->
    machine {machineControlStack = entries <> (ControlResume continue : machineControlStack machine)}
  forceScheduledValue action (\entered -> applyScheduledValue entered [] body)
evalTransferPrimitive name arguments continue =
  continue =<< evalPrimitive name arguments

-- | The masking states, numbered as getMaskingState# numbers them.
unmasked, maskedUninterruptible, maskedInterruptible :: Integer
unmasked = 0
maskedUninterruptible = 1
maskedInterruptible = 2

-- | The masking state of the running thread: the state of the nearest mask
-- entry on its control stack.
currentMaskState :: EvalM Integer
currentMaskState = do
  stack <- getsMachine machineControlStack
  pure $ case [state | ControlMask state _ <- stack] of
    state : _ -> state
    [] -> unmasked

runWithMask :: Integer -> RuntimeValue -> ScheduledContinuation -> EvalM [RuntimeValue]
runWithMask state action continue = do
  pushControl (ControlMask state continue)
  forceScheduledValue action (\entered -> applyScheduledValue entered [] returnThroughControl)

pushControl :: ControlEntry -> EvalM ()
pushControl entry =
  modifyMachine $ \machine -> machine {machineControlStack = entry : machineControlStack machine}

-- | Pop the references of the bind that gets its result now.
popFrame :: EvalM [RuntimeValue]
popFrame = do
  entry <- popControl
  case entry of
    Just (ControlFrame references) -> pure references
    _ -> throwInterpret (InterpretControlStack "a bind returned without its frame on top")

popControl :: EvalM (Maybe ControlEntry)
popControl = do
  stack <- getsMachine machineControlStack
  case stack of
    [] -> pure Nothing
    entry : rest -> do
      modifyMachine $ \machine -> machine {machineControlStack = rest}
      pure (Just entry)

-- | Raise an exception to the nearest catch on the control stack. The catch
-- entry is popped before its handler runs, so an exception the handler
-- raises reaches the next catch out. A prompt and a resume are passed
-- through, and a thunk under evaluation gets its cell back. With no catch
-- left the exception leaves the thread.
raiseScheduled :: RuntimeValue -> EvalM [RuntimeValue]
raiseScheduled exception = do
  entry <- popControl
  case entry of
    Nothing -> throwE (EvalRaised exception)
    Just (ControlCatch handler state continue) -> do
      -- The handler runs masked interruptibly, or masked uninterruptibly
      -- when the thread was.
      current <- currentMaskState
      let masked = if current == maskedUninterruptible then current else maskedInterruptible
      pushControl (ControlMask masked continue)
      applyScheduledValue handler (exception : state) returnThroughControl
    Just (ControlMask {}) -> raiseScheduled exception
    Just (ControlPrompt {}) -> raiseScheduled exception
    Just (ControlResume {}) -> raiseScheduled exception
    Just (ControlFrame references) -> releaseValues references >> raiseScheduled exception
    Just (ControlUpdate location cell) -> do
      counted <- isRefCounted
      if counted
        then do
          -- The free variables of the thunk are gone, so the thunk keeps the
          -- exception.
          duplicateValues [exception]
          writeCell location (HeapRaised exception)
          releaseValues [RuntimeLocation location]
        else writeCell location cell
      raiseScheduled exception

-- | Return normally through the entry on top of the control stack: the
-- catch, prompt, or resume whose body has just produced these values.
returnThroughControl :: ScheduledContinuation
returnThroughControl results = do
  entry <- popControl
  case entry of
    Just (ControlCatch handler state continue) -> releaseValues (handler : state) >> continue results
    Just (ControlPrompt _ continue) -> continue results
    Just (ControlResume continue) -> continue results
    Just (ControlMask _ continue) -> continue results
    Just (ControlUpdate {}) -> throwInterpret (InterpretControlStack "a body returned through a thunk update")
    Just (ControlFrame _) -> throwInterpret (InterpretControlStack "a body returned through a frame")
    Nothing -> throwInterpret (InterpretControlStack "a body returned through an empty control stack")

-- | Pop the control stack down to and including the nearest prompt with the
-- tag. The entries above it are the captured part, top first; the prompt's
-- continuation is where the capturing function runs.
captureControl :: Int -> [ControlEntry] -> EvalM ([ControlEntry], ScheduledContinuation)
captureControl tag captured = do
  entry <- popControl
  case entry of
    Nothing -> throwInterpret InterpretNoMatchingPrompt
    Just (ControlPrompt promptTag continue)
      | promptTag == tag -> pure (reverse captured, continue)
    Just (ControlUpdate location _) -> throwInterpret (InterpretCaptureAcrossThunk location)
    Just other -> captureControl tag (other : captured)

freshPromptNumber :: EvalM Int
freshPromptNumber = do
  number <- getsMachine machineNextPromptNumber
  modifyMachine $ \machine -> machine {machineNextPromptNumber = number + 1}
  pure number

expectPromptTagPrimitiveArgument :: Text -> RuntimeValue -> EvalM Int
expectPromptTagPrimitiveArgument name value =
  case value of
    RuntimePromptTag number -> pure number
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

expectContinuationPrimitiveArgument :: Text -> RuntimeValue -> EvalM GrinContinuation
expectContinuationPrimitiveArgument name value =
  case value of
    RuntimeContinuation captured -> pure captured
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

-- | The value field a failed try-take or try-read hands back. The caller must
-- not look at it, and GHC leaves it undefined for the same reason.
emptyMVarPlaceholder :: RuntimeValue
emptyMVarPlaceholder = intRuntimeValue 0

enqueueThreadAction :: ThreadAction -> EvalM ()
enqueueThreadAction = pushThread

-- | A thread that waits for the value of an MVar. The frame owns the value
-- from its delivery until the thread runs.
valueWaiter :: RuntimeValue -> [ControlEntry] -> ScheduledContinuation -> MVarValueWaiter
valueWaiter owner stack continue =
  MVarValueWaiter (\value -> ThreadAction owner (ControlFrame [value] : stack) (popFrame >>= continue))

enqueueValueWaiter :: RuntimeValue -> MVarValueWaiter -> EvalM ()
enqueueValueWaiter value (MVarValueWaiter resume) = pushThread (resume value)

-- | The number of the thread a value names.
expectThreadPrimitiveArgument :: Text -> RuntimeValue -> EvalM Word64
expectThreadPrimitiveArgument name value =
  case value of
    RuntimeLocation location -> do
      cell <- readCell location
      case cell of
        HeapThread threadId -> pure threadId
        _ -> throwInterpret (InterpretPrimitiveTypeError name value)
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

expectMVarPrimitiveArgument :: Text -> RuntimeValue -> EvalM (Int, GrinMVarState)
expectMVarPrimitiveArgument name value =
  case value of
    RuntimeMVar identifier -> do
      mvars <- getsMachine machineMVars
      case IntMap.lookup identifier mvars of
        Just mvar -> pure (identifier, mvar)
        Nothing -> throwInterpret (InterpretPrimitiveTypeError name value)
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

writeMVarState :: Int -> GrinMVarState -> EvalM ()
writeMVarState identifier mvar =
  modifyMachine $ \machine -> machine {machineMVars = IntMap.insert identifier mvar (machineMVars machine)}

finishChild :: EvalFailure -> EvalM [RuntimeValue]
finishChild failure =
  case failure of
    -- An uncaught Haskell exception terminates only the forked thread.
    EvalRaised exception -> releaseValues [exception] >> endChild
    EvalInterpret _ -> throwE failure

-- | Record that the forked thread that runs now ended, and run the next
-- thread.
endChild :: EvalM [RuntimeValue]
endChild = do
  current <- getsMachine machineCurrentThread
  threadId <- expectThreadPrimitiveArgument "fork#" current
  modifyMachine $ \machine ->
    machine {machineFinishedThreads = Set.insert threadId (machineFinishedThreads machine)}
  scheduleNextThread

-- | Suspend the thread that runs now, and keep its identity and its control
-- stack.
enqueueThread :: EvalM [RuntimeValue] -> EvalM ()
enqueueThread action = do
  owner <- getsMachine machineCurrentThread
  stack <- getsMachine machineControlStack
  pushThread (ThreadAction owner stack action)

pushThread :: ThreadAction -> EvalM ()
pushThread thread =
  modifyMachine $ \machine ->
    machine {machineRunQueue = machineRunQueue machine |> thread}

-- | Make a cell for a new thread, and give it the next number.
allocateThread :: EvalM RuntimeValue
allocateThread = do
  threadId <- getsMachine machineNextThreadId
  modifyMachine $ \machine -> machine {machineNextThreadId = threadId + 1}
  allocateCell (HeapThread threadId)

scheduleNextThread :: EvalM [RuntimeValue]
scheduleNextThread = do
  queue <- getsMachine machineRunQueue
  case Seq.viewl queue of
    EmptyL -> throwInterpret InterpretNoRunnableThreads
    ThreadAction owner stack action :< remaining -> do
      modifyMachine $ \machine ->
        machine {machineRunQueue = remaining, machineCurrentThread = owner, machineControlStack = stack}
      action

callScheduledFunction :: FunctionName -> [RuntimeValue] -> ScheduledContinuation -> EvalM [RuntimeValue]
callScheduledFunction functionName arguments continue = do
  function <- lookupFunction functionName
  let parameters = grinFunctionParameters function
  if length parameters == length arguments
    then evalScheduledExpr (Map.fromList (zip parameters arguments)) (grinFunctionBody function) continue
    else throwInterpret (InterpretFunctionArity functionName (length parameters) (length arguments))

applyScheduledValue :: RuntimeValue -> [RuntimeValue] -> ScheduledContinuation -> EvalM [RuntimeValue]
applyScheduledValue function arguments = applyScheduledGroups function [arguments]

-- | Apply argument groups to a function value. The function takes as many
-- groups as it has arguments left, in one step. When the function takes all
-- its arguments before the groups end, the result gets the other groups.
applyScheduledGroups :: RuntimeValue -> [[RuntimeValue]] -> ScheduledContinuation -> EvalM [RuntimeValue]
applyScheduledGroups function groups continue = do
  (tag, fields) <- appliedNode function
  whenRefCounted (void (openObject function))
  case tag of
    GrinClosure functionName remainingLayouts
      | null remainingLayouts -> throwInterpret (InterpretFunctionArity functionName 0 1)
      | otherwise ->
          let (layouts, rest) = splitAt (length groups) remainingLayouts
              (supplied, extra) = splitAt (length remainingLayouts) groups
              normalize layout arguments
                | layout == [BoxedRep Lifted], null arguments = [RuntimeStateToken]
                | otherwise = arguments
              appliedFields = fields <> concat (zipWith normalize layouts supplied)
           in case rest of
                []
                  | null extra -> callScheduledFunction functionName appliedFields continue
                  | otherwise -> do
                      counted <- isRefCounted
                      when counted (pushControl (ControlFrame (concat extra)))
                      callScheduledFunction functionName appliedFields $ \results -> do
                        when counted (void popFrame)
                        applyResult extra results
                _ -> do
                  applied <- allocateCell (HeapValue (RuntimeNode (GrinClosure functionName rest) appliedFields))
                  whenRefCounted (registerObject False applied)
                  continue [applied]
    GrinConstructor name remaining
      | remaining >= length groups -> do
          applied <- allocateCell (HeapValue (RuntimeNode (GrinConstructor name (remaining - length groups)) (fields <> concat groups)))
          whenRefCounted (registerObject False applied)
          continue [applied]
      | otherwise -> throwInterpret (InterpretConstructorArity name remaining (length groups))
    GrinThunk _ -> throwInterpret (InterpretApplyNonFunction function)
  where
    -- A function that returns a lifted value returns it in weak-head normal
    -- form, so the result takes the other groups without evaluation.
    applyResult extra results =
      case results of
        [result] -> applyScheduledGroups result extra continue
        _ -> throwInterpret (InterpretApplyNonFunction function)

forceScheduledValue :: RuntimeValue -> (RuntimeValue -> EvalM [RuntimeValue]) -> EvalM [RuntimeValue]
forceScheduledValue value continue =
  case value of
    RuntimeLocation location -> forceScheduledLocation location continue
    _ -> continue value

forceScheduledLocation :: Int -> (RuntimeValue -> EvalM [RuntimeValue]) -> EvalM [RuntimeValue]
forceScheduledLocation location continue = do
  counted <- isRefCounted
  if counted
    then forceCountedLocation False location continue
    else forceUncountedLocation location continue

forceUncountedLocation :: Int -> (RuntimeValue -> EvalM [RuntimeValue]) -> EvalM [RuntimeValue]
forceUncountedLocation location continue = do
  cell <- readCell location
  case cell of
    HeapSuspended functionName fields -> do
      function <- lookupFunction functionName
      case grinFunctionResultRep function of
        ResultRep resultRep | isLiftedRuntimeRep resultRep -> pure ()
        resultRep -> throwInterpret (InterpretInvalidThunkResultRep functionName resultRep)
      writeCell location HeapBlackhole
      -- The entry restores the cell if the evaluation raises, and refuses a
      -- capture that would cross it.
      pushControl (ControlUpdate location cell)
      callScheduledFunction functionName fields (updateThunk cell)
    HeapValue (RuntimeLocation target) -> forceScheduledLocation target continue
    HeapValue _ -> continue (RuntimeLocation location)
    HeapRaised exception -> raiseScheduled exception
    HeapBlackhole -> throwInterpret (InterpretBlackhole location)
    HeapEntered -> throwInterpret (InterpretSingleEntryReentered location)
    HeapThread _ -> continue (RuntimeLocation location)
  where
    updateThunk original values = do
      entry <- popControl
      case entry of
        Just (ControlUpdate updated _) | updated == location -> pure ()
        _ -> throwInterpret (InterpretControlStack "a thunk finished without its update entry on top")
      case values of
        [value] -> do
          writeCell location (HeapValue value)
          forceScheduledLocation location continue
        _ -> do
          writeCell location original
          throwInterpret (InterpretInvalidThunkResult values)

-- | Evaluate a value without an update frame. The thunk that this enters
-- gets the mark 'HeapEntered' in place of an update, and its result goes to
-- the continuation as it is: the native runtime does not evaluate it again.
forceSingleEntryValue :: RuntimeValue -> (RuntimeValue -> EvalM [RuntimeValue]) -> EvalM [RuntimeValue]
forceSingleEntryValue value continue =
  case value of
    RuntimeLocation location -> do
      counted <- isRefCounted
      cell <- readCell location
      case cell of
        _ | counted -> forceCountedLocation True location continue
        HeapSuspended functionName fields -> do
          writeCell location HeapEntered
          callScheduledFunction functionName fields $ \values ->
            case values of
              [result] -> do
                evaluated <- isWhnfValue result
                if evaluated
                  then continue result
                  else throwInterpret (InterpretSingleEntryResult functionName result)
              _ -> throwInterpret (InterpretInvalidThunkResult values)
        _ -> forceScheduledLocation location continue
    _ -> continue value

-- | Whether a value is in weak-head normal form and not behind an
-- indirection. The native code gives such a value to a continuation without
-- another evaluation.
isWhnfValue :: RuntimeValue -> EvalM Bool
isWhnfValue value =
  case value of
    RuntimeLocation location -> do
      cell <- readCell location
      pure $ case cell of
        HeapValue (RuntimeLocation _) -> False
        HeapValue _ -> True
        HeapThread _ -> True
        _ -> False
    _ -> pure True

-- | The fields of the node that a value points at. The node must have the
-- tag that the fetch names.
fetchFields :: GrinNodeTag -> RuntimeValue -> EvalM [RuntimeValue]
fetchFields tag value = do
  node <- fetchValue value
  case node of
    RuntimeNode actual fields
      | sameTag actual -> pure fields
    _ -> throwInterpret (InterpretFetchTag tag node)
  where
    sameTag actual =
      case (tag, actual) of
        (GrinConstructor expected expectedRemaining, GrinConstructor name remaining) -> expected == name && expectedRemaining == remaining
        (GrinClosure expected expectedLayouts, GrinClosure name layouts) -> expected == name && expectedLayouts == layouts
        (GrinThunk expected, GrinThunk name) -> expected == name
        _ -> False

matchScheduledAlternative :: Env -> RuntimeValue -> [GrinAlt] -> ScheduledContinuation -> EvalM [RuntimeValue]
matchScheduledAlternative env value alternatives continue = do
  inspected <- inspectCaseValue value
  go inspected alternatives
  where
    go _ [] = throwInterpret (InterpretNoMatchingAlternative value)
    go inspected (alt : rest) =
      case matchAlt value inspected alt of
        Just bindings -> evalScheduledExpr (bindings `Map.union` env) (grinAltRhs alt) continue
        Nothing -> go inspected rest

handleRaised :: RuntimeValue -> [RuntimeValue] -> EvalFailure -> EvalM [RuntimeValue]
handleRaised handler state failure =
  case failure of
    EvalRaised exception -> applyValue handler (exception : state)
    _ -> throwE failure

-- | Resolve an atomic GRIN value into its runtime representation. This only
-- captures variables and constructs nodes; it never forces a heap location or
-- enters a thunk.
materializeValue :: Env -> GrinValue -> EvalM RuntimeValue
materializeValue env value =
  case value of
    GrinVarValue var ->
      case Map.lookup var env of
        Just runtimeValue -> pure runtimeValue
        Nothing -> do
          globals <- getsMachine machineGlobals
          case Map.lookup (grinVarName var) globals of
            Just runtimeValue -> pure runtimeValue
            Nothing -> throwInterpret (InterpretUnboundVariable var)
    GrinGlobalValue name -> do
      globals <- getsMachine machineGlobals
      case Map.lookup name globals of
        Just runtimeValue -> pure runtimeValue
        Nothing -> throwInterpret (InterpretMissingBinding name)
    GrinLitValue literal -> pure (RuntimeLit literal)

materializeNode :: Env -> GrinNode -> EvalM RuntimeValue
materializeNode env node =
  RuntimeNode (grinNodeTag node) <$> mapM (materializeValue env) (grinNodeFields node)

storedCell :: RuntimeValue -> HeapCell
storedCell value =
  case value of
    RuntimeNode (GrinThunk functionName) fields -> HeapSuspended functionName fields
    _ -> HeapValue value

-- | The next number of the sequence that cells and other objects share.
freshObjectNumber :: EvalM Int
freshObjectNumber = do
  number <- getsMachine machineNextLocation
  modifyMachine $ \machine -> machine {machineNextLocation = number + 1}
  pure number

allocateCell :: HeapCell -> EvalM RuntimeValue
allocateCell cell = RuntimeLocation <$> allocateLocation cell

allocateLocation :: HeapCell -> EvalM Int
allocateLocation cell = do
  location <- getsMachine machineNextLocation
  modifyMachine $ \machine ->
    machine
      { machineHeap = IntMap.insert location cell (machineHeap machine),
        machineNextLocation = location + 1
      }
  pure location

readCell :: Int -> EvalM HeapCell
readCell location = do
  heap <- getsMachine machineHeap
  case IntMap.lookup location heap of
    Just cell -> pure cell
    Nothing -> throwInterpret (InterpretInvalidLocation location)

writeCell :: Int -> HeapCell -> EvalM ()
writeCell location cell = do
  heap <- getsMachine machineHeap
  if IntMap.member location heap
    then modifyMachine $ \machine -> machine {machineHeap = IntMap.insert location cell heap}
    else throwInterpret (InterpretInvalidLocation location)

fetchValue :: RuntimeValue -> EvalM RuntimeValue
fetchValue value =
  case value of
    RuntimeLocation location -> do
      cell <- readCell location
      case cell of
        HeapSuspended functionName fields -> pure (RuntimeNode (GrinThunk functionName) fields)
        HeapValue result -> pure result
        HeapRaised exception -> throwE (EvalRaised exception)
        HeapBlackhole -> throwInterpret (InterpretBlackhole location)
        HeapEntered -> throwInterpret (InterpretSingleEntryReentered location)
        HeapThread _ -> pure (RuntimeLocation location)
    other -> throwInterpret (InterpretExpectedLocation other)

updateValue :: RuntimeValue -> RuntimeValue -> EvalM RuntimeValue
updateValue pointer value =
  if isLiftedRuntimeValue value
    then case pointer of
      RuntimeLocation location -> writeCell location (HeapValue value) >> pure value
      other -> throwInterpret (InterpretExpectedLocation other)
    else throwInterpret (InterpretInvalidUpdateValue value)

forceValue :: RuntimeValue -> EvalM RuntimeValue
forceValue value = expectSingle =<< forceScheduledValue value (pure . (: []))

applyValue :: RuntimeValue -> [RuntimeValue] -> EvalM [RuntimeValue]
applyValue function arguments = applyScheduledValue function arguments pure

appliedNode :: RuntimeValue -> EvalM (GrinNodeTag, [RuntimeValue])
appliedNode function =
  case function of
    RuntimeLocation location -> do
      cell <- readCell location
      case cell of
        HeapValue (RuntimeNode tag fields) -> pure (tag, fields)
        _ -> throwInterpret (InterpretApplyNonFunction function)
    _ -> throwInterpret (InterpretApplyNonFunction function)

lookupFunction :: FunctionName -> EvalM GrinFunction
lookupFunction functionName = do
  functions <- getsMachine machineFunctions
  case Map.lookup functionName functions of
    Nothing -> throwInterpret (InterpretUnknownFunction functionName)
    Just function -> pure function

isLiftedRuntimeValue :: RuntimeValue -> Bool
isLiftedRuntimeValue value =
  case value of
    RuntimeLit literal -> isLiftedRuntimeRep (grinValueRuntimeRep (GrinLitValue literal))
    RuntimeAddress {} -> False
    RuntimeArray {} -> False
    RuntimeIOHandle {} -> False
    RuntimeByteArray {} -> False
    RuntimeCompact {} -> False
    RuntimeIOError {} -> False
    RuntimeIORequest {} -> False
    RuntimeMVar {} -> False
    RuntimeNode {} -> True
    RuntimeLocation {} -> True
    RuntimeMutVar {} -> False
    RuntimeStableName {} -> False
    RuntimePromptTag {} -> False
    RuntimeContinuation {} -> False
    RuntimeStateToken -> False

evalPrimitive :: Text -> [RuntimeValue] -> EvalM [RuntimeValue]
evalPrimitive name arguments
  | Just (symbol, operands, result) <- lookup name runtimeIoPrimitives =
      executeForeignCall
        ( GrinForeignCall
            name
            symbol
            GrinForeignFunction
            (GrinForeignSignature operands result GrinForeignRealWorld)
        )
        arguments
evalPrimitive "+#" [left, right] = evalIntPrimitive "+#" (+) left right
evalPrimitive "-#" [left, right] = evalIntPrimitive "-#" (-) left right
evalPrimitive "*#" [left, right] = evalIntPrimitive "*#" (*) left right
evalPrimitive "quotInt#" [left, right] = evalIntPrimitive "quotInt#" quot left right
evalPrimitive "remInt#" [left, right] = evalIntPrimitive "remInt#" rem left right
evalPrimitive "divInt#" [left, right] = evalIntPrimitive "divInt#" div left right
evalPrimitive "negateInt#" [value] = do
  int <- expectIntPrimitiveArgument "negateInt#" value
  pure [intRuntimeValue (negate int)]
evalPrimitive "addIntC#" [left, right] = evalIntCarryPrimitive "addIntC#" (+) left right
evalPrimitive "subIntC#" [left, right] = evalIntCarryPrimitive "subIntC#" (-) left right
evalPrimitive "plusWord#" [left, right] = evalWordPrimitive "plusWord#" (+) left right
evalPrimitive "minusWord#" [left, right] = evalWordPrimitive "minusWord#" (-) left right
evalPrimitive "timesWord#" [left, right] = evalWordPrimitive "timesWord#" (*) left right
evalPrimitive "addWordC#" [left, right] = evalWordCarryPrimitive "addWordC#" left right
evalPrimitive "subWordC#" [left, right] = evalWordBorrowPrimitive "subWordC#" left right
evalPrimitive "timesInt2#" [left, right] = do
  leftInt <- expectIntPrimitiveArgument "timesInt2#" left
  rightInt <- expectIntPrimitiveArgument "timesInt2#" right
  let doubleWord = leftInt * rightInt
      low = normalizeInt doubleWord
      high = normalizeInt (shiftR doubleWord wordBits)
      highNeeded = if high == shiftR low (wordBits - 1) then 0 else 1
  pure [intRuntimeValue highNeeded, intRuntimeValue high, intRuntimeValue low]
evalPrimitive "timesWord2#" [left, right] = do
  leftWord <- expectWordPrimitiveArgument "timesWord2#" left
  rightWord <- expectWordPrimitiveArgument "timesWord2#" right
  let productValue = leftWord * rightWord
  pure [wordRuntimeValue (productValue `shiftR` wordBits), wordRuntimeValue productValue]
evalPrimitive "quotWord#" [left, right] = evalWordPrimitive "quotWord#" quot left right
evalPrimitive "remWord#" [left, right] = evalWordPrimitive "remWord#" rem left right
evalPrimitive "quotRemWord#" [left, right] = do
  leftWord <- expectWordPrimitiveArgument "quotRemWord#" left
  rightWord <- expectWordPrimitiveArgument "quotRemWord#" right
  let (quotient, remainder) = leftWord `quotRem` rightWord
  pure [wordRuntimeValue quotient, wordRuntimeValue remainder]
evalPrimitive "quotRemWord2#" [high, low, divisor] = do
  highWord <- expectWordPrimitiveArgument "quotRemWord2#" high
  lowWord <- expectWordPrimitiveArgument "quotRemWord2#" low
  divisorWord <- expectWordPrimitiveArgument "quotRemWord2#" divisor
  let dividend = highWord `shiftL` wordBits .|. lowWord
      (quotient, remainder) = dividend `quotRem` divisorWord
  pure [wordRuntimeValue quotient, wordRuntimeValue remainder]
evalPrimitive "and#" [left, right] = evalWordPrimitive "and#" (.&.) left right
evalPrimitive "or#" [left, right] = evalWordPrimitive "or#" (.|.) left right
evalPrimitive "xor#" [left, right] = evalWordPrimitive "xor#" xor left right
evalPrimitive "andI#" [left, right] = evalIntPrimitive "andI#" (.&.) left right
evalPrimitive "orI#" [left, right] = evalIntPrimitive "orI#" (.|.) left right
evalPrimitive "xorI#" [left, right] = evalIntPrimitive "xorI#" xor left right
evalPrimitive "plusWord2#" [left, right] = do
  leftWord <- expectWordPrimitiveArgument "plusWord2#" left
  rightWord <- expectWordPrimitiveArgument "plusWord2#" right
  let exactResult = leftWord + rightWord
  pure [wordRuntimeValue (if exactResult >= wordModulus then 1 else 0), wordRuntimeValue exactResult]
evalPrimitive "plusWord64#" [left, right] = evalSizedWordArithmetic "plusWord64#" Word64Rep 64 (+) left right
evalPrimitive "subWord64#" [left, right] = evalSizedWordArithmetic "subWord64#" Word64Rep 64 (-) left right
evalPrimitive "timesWord64#" [left, right] = evalSizedWordArithmetic "timesWord64#" Word64Rep 64 (*) left right
evalPrimitive "quotWord64#" [left, right] = evalSizedWordArithmetic "quotWord64#" Word64Rep 64 quot left right
evalPrimitive "remWord64#" [left, right] = evalSizedWordArithmetic "remWord64#" Word64Rep 64 rem left right
evalPrimitive "plusInt64#" [left, right] = evalSizedIntArithmetic "plusInt64#" Int64Rep 64 (+) left right
evalPrimitive "subInt64#" [left, right] = evalSizedIntArithmetic "subInt64#" Int64Rep 64 (-) left right
evalPrimitive "timesInt64#" [left, right] = evalSizedIntArithmetic "timesInt64#" Int64Rep 64 (*) left right
evalPrimitive "quotInt64#" [left, right] = evalSizedIntArithmetic "quotInt64#" Int64Rep 64 quot left right
evalPrimitive "remInt64#" [left, right] = evalSizedIntArithmetic "remInt64#" Int64Rep 64 rem left right
evalPrimitive "negateInt64#" [value] = do
  int <- expectRuntimeRepPrimitiveArgument "negateInt64#" Int64Rep value
  pure [RuntimeLit (GrinLitInt Int64Rep (normalizeInt (negate int)))]
evalPrimitive "uncheckedIShiftL64#" [value, amount] = evalInt64Shift "uncheckedIShiftL64#" shiftL value amount
evalPrimitive "uncheckedIShiftRA64#" [value, amount] = evalInt64Shift "uncheckedIShiftRA64#" shiftR value amount
evalPrimitive "uncheckedIShiftRL64#" [value, amount] =
  evalInt64Shift "uncheckedIShiftRL64#" (\int count -> normalizeWord int `shiftR` count) value amount
evalPrimitive "eqInt64#" [left, right] = evalInt64Comparison "eqInt64#" (==) left right
evalPrimitive "neInt64#" [left, right] = evalInt64Comparison "neInt64#" (/=) left right
evalPrimitive "ltInt64#" [left, right] = evalInt64Comparison "ltInt64#" (<) left right
evalPrimitive "leInt64#" [left, right] = evalInt64Comparison "leInt64#" (<=) left right
evalPrimitive "gtInt64#" [left, right] = evalInt64Comparison "gtInt64#" (>) left right
evalPrimitive "geInt64#" [left, right] = evalInt64Comparison "geInt64#" (>=) left right
evalPrimitive "bitReverse64#" [value] = do
  word <- expectRuntimeRepPrimitiveArgument "bitReverse64#" Word64Rep value
  pure [RuntimeLit (GrinLitInt Word64Rep (reverseBits word))]
evalPrimitive "and64#" [left, right] = evalSizedWordPrimitive "and64#" Word64Rep (.&.) left right
evalPrimitive "or64#" [left, right] = evalSizedWordPrimitive "or64#" Word64Rep (.|.) left right
evalPrimitive "xor64#" [left, right] = evalSizedWordPrimitive "xor64#" Word64Rep xor left right
evalPrimitive "not64#" [value] = do
  word <- expectRuntimeRepPrimitiveArgument "not64#" Word64Rep value
  pure [RuntimeLit (GrinLitInt Word64Rep (word `xor` (shiftL 1 64 - 1)))]
evalPrimitive "notWord8#" [value] = evalSizedWordNot "notWord8#" Word8Rep 8 value
evalPrimitive "notWord16#" [value] = evalSizedWordNot "notWord16#" Word16Rep 16 value
evalPrimitive "notWord32#" [value] = evalSizedWordNot "notWord32#" Word32Rep 32 value
evalPrimitive "uncheckedShiftLWord8#" [value, amount] =
  evalSizedWordShift "uncheckedShiftLWord8#" Word8Rep 0xff shiftL value amount
evalPrimitive "uncheckedShiftRLWord8#" [value, amount] =
  evalSizedWordShift "uncheckedShiftRLWord8#" Word8Rep 0xff shiftR value amount
evalPrimitive "plusWord8#" [left, right] = evalSizedWordArithmetic "plusWord8#" Word8Rep 8 (+) left right
evalPrimitive "subWord8#" [left, right] = evalSizedWordArithmetic "subWord8#" Word8Rep 8 (-) left right
evalPrimitive "timesWord8#" [left, right] = evalSizedWordArithmetic "timesWord8#" Word8Rep 8 (*) left right
evalPrimitive "plusWord16#" [left, right] = evalSizedWordArithmetic "plusWord16#" Word16Rep 16 (+) left right
evalPrimitive "subWord16#" [left, right] = evalSizedWordArithmetic "subWord16#" Word16Rep 16 (-) left right
evalPrimitive "timesWord16#" [left, right] = evalSizedWordArithmetic "timesWord16#" Word16Rep 16 (*) left right
evalPrimitive "plusWord32#" [left, right] = evalSizedWordArithmetic "plusWord32#" Word32Rep 32 (+) left right
evalPrimitive "subWord32#" [left, right] = evalSizedWordArithmetic "subWord32#" Word32Rep 32 (-) left right
evalPrimitive "timesWord32#" [left, right] = evalSizedWordArithmetic "timesWord32#" Word32Rep 32 (*) left right
evalPrimitive "plusInt8#" [left, right] = evalSizedIntArithmetic "plusInt8#" Int8Rep 8 (+) left right
evalPrimitive "subInt8#" [left, right] = evalSizedIntArithmetic "subInt8#" Int8Rep 8 (-) left right
evalPrimitive "timesInt8#" [left, right] = evalSizedIntArithmetic "timesInt8#" Int8Rep 8 (*) left right
evalPrimitive "plusInt16#" [left, right] = evalSizedIntArithmetic "plusInt16#" Int16Rep 16 (+) left right
evalPrimitive "subInt16#" [left, right] = evalSizedIntArithmetic "subInt16#" Int16Rep 16 (-) left right
evalPrimitive "timesInt16#" [left, right] = evalSizedIntArithmetic "timesInt16#" Int16Rep 16 (*) left right
evalPrimitive "plusInt32#" [left, right] = evalSizedIntArithmetic "plusInt32#" Int32Rep 32 (+) left right
evalPrimitive "subInt32#" [left, right] = evalSizedIntArithmetic "subInt32#" Int32Rep 32 (-) left right
evalPrimitive "timesInt32#" [left, right] = evalSizedIntArithmetic "timesInt32#" Int32Rep 32 (*) left right
evalPrimitive "word8ToInt8#" [value] = evalSizedSignCast "word8ToInt8#" Word8Rep Int8Rep 8 True value
evalPrimitive "int8ToWord8#" [value] = evalSizedSignCast "int8ToWord8#" Int8Rep Word8Rep 8 False value
evalPrimitive "word16ToInt16#" [value] = evalSizedSignCast "word16ToInt16#" Word16Rep Int16Rep 16 True value
evalPrimitive "int16ToWord16#" [value] = evalSizedSignCast "int16ToWord16#" Int16Rep Word16Rep 16 False value
evalPrimitive "word32ToInt32#" [value] = evalSizedSignCast "word32ToInt32#" Word32Rep Int32Rep 32 True value
evalPrimitive "int32ToWord32#" [value] = evalSizedSignCast "int32ToWord32#" Int32Rep Word32Rep 32 False value
evalPrimitive "word64ToInt64#" [value] = do
  word <- expectRuntimeRepPrimitiveArgument "word64ToInt64#" Word64Rep value
  pure [RuntimeLit (GrinLitInt Int64Rep (normalizeInt word))]
evalPrimitive "int64ToWord64#" [value] = do
  int <- expectRuntimeRepPrimitiveArgument "int64ToWord64#" Int64Rep value
  pure [RuntimeLit (GrinLitInt Word64Rep (normalizeWord int))]
evalPrimitive "andWord8#" [left, right] = evalSizedWordPrimitive "andWord8#" Word8Rep (.&.) left right
evalPrimitive "orWord8#" [left, right] = evalSizedWordPrimitive "orWord8#" Word8Rep (.|.) left right
evalPrimitive "xorWord8#" [left, right] = evalSizedWordPrimitive "xorWord8#" Word8Rep xor left right
evalPrimitive "andWord16#" [left, right] = evalSizedWordPrimitive "andWord16#" Word16Rep (.&.) left right
evalPrimitive "orWord16#" [left, right] = evalSizedWordPrimitive "orWord16#" Word16Rep (.|.) left right
evalPrimitive "xorWord16#" [left, right] = evalSizedWordPrimitive "xorWord16#" Word16Rep xor left right
evalPrimitive "andWord32#" [left, right] = evalSizedWordPrimitive "andWord32#" Word32Rep (.&.) left right
evalPrimitive "orWord32#" [left, right] = evalSizedWordPrimitive "orWord32#" Word32Rep (.|.) left right
evalPrimitive "xorWord32#" [left, right] = evalSizedWordPrimitive "xorWord32#" Word32Rep xor left right
evalPrimitive "not#" [value] = do
  word <- expectWordPrimitiveArgument "not#" value
  pure [wordRuntimeValue (complement word)]
evalPrimitive "notI#" [value] = do
  int <- expectIntPrimitiveArgument "notI#" value
  pure [intRuntimeValue (complement int)]
evalPrimitive "bitReverse#" [value] = do
  word <- expectWordPrimitiveArgument "bitReverse#" value
  pure [wordRuntimeValue (reverseBits word)]
evalPrimitive "pdep#" [source, mask] = evalWordPrimitive "pdep#" depositBits source mask
evalPrimitive "pext#" [source, mask] = evalWordPrimitive "pext#" extractBits source mask
evalPrimitive "uncheckedShiftL#" [value, amount] = evalWordShift "uncheckedShiftL#" shiftL value amount
evalPrimitive "uncheckedShiftRL#" [value, amount] = evalWordShift "uncheckedShiftRL#" shiftR value amount
evalPrimitive "uncheckedIShiftL#" [value, amount] = evalIntShift "uncheckedIShiftL#" shiftL value amount
evalPrimitive "uncheckedIShiftRA#" [value, amount] = evalIntShift "uncheckedIShiftRA#" shiftR value amount
evalPrimitive "uncheckedIShiftRL#" [value, amount] =
  evalIntShift "uncheckedIShiftRL#" (\int count -> normalizeWord int `shiftR` count) value amount
evalPrimitive "uncheckedShiftLWord16#" [value, amount] =
  evalSizedWordShift "uncheckedShiftLWord16#" Word16Rep 0xffff shiftL value amount
evalPrimitive "uncheckedShiftRLWord16#" [value, amount] =
  evalSizedWordShift "uncheckedShiftRLWord16#" Word16Rep 0xffff shiftR value amount
evalPrimitive "uncheckedShiftLWord32#" [value, amount] =
  evalSizedWordShift "uncheckedShiftLWord32#" Word32Rep 0xffffffff shiftL value amount
evalPrimitive "uncheckedShiftRLWord32#" [value, amount] =
  evalSizedWordShift "uncheckedShiftRLWord32#" Word32Rep 0xffffffff shiftR value amount
evalPrimitive "uncheckedShiftL64#" [value, amount] =
  evalSizedWordShift "uncheckedShiftL64#" Word64Rep wordMask shiftL value amount
evalPrimitive "uncheckedShiftRL64#" [value, amount] =
  evalSizedWordShift "uncheckedShiftRL64#" Word64Rep wordMask shiftR value amount
evalPrimitive "int2Word#" [value] = do
  int <- expectIntPrimitiveArgument "int2Word#" value
  pure [wordRuntimeValue int]
evalPrimitive "word2Int#" [value] = do
  word <- expectWordPrimitiveArgument "word2Int#" value
  pure [intRuntimeValue word]
evalPrimitive "word8ToWord#" [value] =
  (: []) . wordRuntimeValue <$> expectRuntimeRepPrimitiveArgument "word8ToWord#" Word8Rep value
evalPrimitive "word32ToWord#" [value] =
  (: []) . wordRuntimeValue <$> expectRuntimeRepPrimitiveArgument "word32ToWord#" Word32Rep value
evalPrimitive "word64ToWord#" [value] =
  (: []) . wordRuntimeValue <$> expectRuntimeRepPrimitiveArgument "word64ToWord#" Word64Rep value
evalPrimitive "eqWord#" [left, right] = evalWordComparison "eqWord#" (==) left right
evalPrimitive "neWord#" [left, right] = evalWordComparison "neWord#" (/=) left right
evalPrimitive "ltWord#" [left, right] = evalWordComparison "ltWord#" (<) left right
evalPrimitive "leWord#" [left, right] = evalWordComparison "leWord#" (<=) left right
evalPrimitive "gtWord#" [left, right] = evalWordComparison "gtWord#" (>) left right
evalPrimitive "geWord#" [left, right] = evalWordComparison "geWord#" (>=) left right
evalPrimitive "eqChar#" [left, right] = evalCharComparison "eqChar#" (==) left right
evalPrimitive "neChar#" [left, right] = evalCharComparison "neChar#" (/=) left right
evalPrimitive "ltChar#" [left, right] = evalCharComparison "ltChar#" (<) left right
evalPrimitive "leChar#" [left, right] = evalCharComparison "leChar#" (<=) left right
evalPrimitive "gtChar#" [left, right] = evalCharComparison "gtChar#" (>) left right
evalPrimitive "geChar#" [left, right] = evalCharComparison "geChar#" (>=) left right
evalPrimitive "clz#" [value] = evalWordCount "clz#" countLeadingZeros value
evalPrimitive "intToInt8#" [value] = evalIntNarrow "intToInt8#" Int8Rep 8 value
evalPrimitive "intToInt16#" [value] = evalIntNarrow "intToInt16#" Int16Rep 16 value
evalPrimitive "intToInt32#" [value] = evalIntNarrow "intToInt32#" Int32Rep 32 value
evalPrimitive "intToInt64#" [value] = evalIntNarrow "intToInt64#" Int64Rep 64 value
evalPrimitive "int8ToInt#" [value] =
  (: []) . intRuntimeValue <$> expectRuntimeRepPrimitiveArgument "int8ToInt#" Int8Rep value
evalPrimitive "int16ToInt#" [value] =
  (: []) . intRuntimeValue <$> expectRuntimeRepPrimitiveArgument "int16ToInt#" Int16Rep value
evalPrimitive "int32ToInt#" [value] =
  (: []) . intRuntimeValue <$> expectRuntimeRepPrimitiveArgument "int32ToInt#" Int32Rep value
evalPrimitive "int64ToInt#" [value] =
  (: []) . intRuntimeValue <$> expectRuntimeRepPrimitiveArgument "int64ToInt#" Int64Rep value
evalPrimitive "plusFloat#" [left, right] = evalFloatBinary "plusFloat#" (+) left right
evalPrimitive "minusFloat#" [left, right] = evalFloatBinary "minusFloat#" (-) left right
evalPrimitive "timesFloat#" [left, right] = evalFloatBinary "timesFloat#" (*) left right
evalPrimitive "negateFloat#" [value] = evalFloatUnary "negateFloat#" negate value
evalPrimitive "fabsFloat#" [value] = evalFloatUnary "fabsFloat#" abs value
evalPrimitive "int2Float#" [value] = do
  int <- expectIntPrimitiveArgument "int2Float#" value
  pure [floatRuntimeValue (fromInteger int)]
evalPrimitive "float2Int#" [value] = do
  float <- expectFloatPrimitiveArgument "float2Int#" value
  pure [intRuntimeValue (truncate float)]
evalPrimitive "gtFloat#" [left, right] = evalFloatComparison "gtFloat#" (>) left right
evalPrimitive "ltFloat#" [left, right] = evalFloatComparison "ltFloat#" (<) left right
evalPrimitive "eqFloat#" [left, right] = evalFloatComparison "eqFloat#" (==) left right
evalPrimitive "geFloat#" [left, right] = evalFloatComparison "geFloat#" (>=) left right
evalPrimitive "leFloat#" [left, right] = evalFloatComparison "leFloat#" (<=) left right
evalPrimitive "neFloat#" [left, right] = evalFloatComparison "neFloat#" (/=) left right
evalPrimitive "+##" [left, right] = evalDoubleBinary "+##" (+) left right
evalPrimitive "-##" [left, right] = evalDoubleBinary "-##" (-) left right
evalPrimitive "*##" [left, right] = evalDoubleBinary "*##" (*) left right
evalPrimitive "negateDouble#" [value] = evalDoubleUnary "negateDouble#" negate value
evalPrimitive "fabsDouble#" [value] = evalDoubleUnary "fabsDouble#" abs value
evalPrimitive "sqrtDouble#" [value] = evalDoubleUnary "sqrtDouble#" sqrt value
evalPrimitive "expDouble#" [value] = evalDoubleUnary "expDouble#" exp value
evalPrimitive "logDouble#" [value] = evalDoubleUnary "logDouble#" log value
evalPrimitive "sinDouble#" [value] = evalDoubleUnary "sinDouble#" sin value
evalPrimitive "cosDouble#" [value] = evalDoubleUnary "cosDouble#" cos value
evalPrimitive "tanDouble#" [value] = evalDoubleUnary "tanDouble#" tan value
evalPrimitive "asinDouble#" [value] = evalDoubleUnary "asinDouble#" asin value
evalPrimitive "acosDouble#" [value] = evalDoubleUnary "acosDouble#" acos value
evalPrimitive "atanDouble#" [value] = evalDoubleUnary "atanDouble#" atan value
evalPrimitive "sinhDouble#" [value] = evalDoubleUnary "sinhDouble#" sinh value
evalPrimitive "coshDouble#" [value] = evalDoubleUnary "coshDouble#" cosh value
evalPrimitive "tanhDouble#" [value] = evalDoubleUnary "tanhDouble#" tanh value
evalPrimitive "asinhDouble#" [value] = evalDoubleUnary "asinhDouble#" asinh value
evalPrimitive "expm1Double#" [value] = evalDoubleUnary "expm1Double#" expm1 value
evalPrimitive "log1pDouble#" [value] = evalDoubleUnary "log1pDouble#" log1p value
evalPrimitive "acoshDouble#" [value] = evalDoubleUnary "acoshDouble#" acosh value
evalPrimitive "atanhDouble#" [value] = evalDoubleUnary "atanhDouble#" atanh value
evalPrimitive "/##" [left, right] = evalDoubleBinary "/##" (/) left right
evalPrimitive "**##" [left, right] = evalDoubleBinary "**##" (**) left right
evalPrimitive "fmaddFloat#" [left, right, addend] = evalFloatMulAdd "fmaddFloat#" False False left right addend
evalPrimitive "fmsubFloat#" [left, right, addend] = evalFloatMulAdd "fmsubFloat#" False True left right addend
evalPrimitive "fnmaddFloat#" [left, right, addend] = evalFloatMulAdd "fnmaddFloat#" True False left right addend
evalPrimitive "fnmsubFloat#" [left, right, addend] = evalFloatMulAdd "fnmsubFloat#" True True left right addend
evalPrimitive "fmaddDouble#" [left, right, addend] = evalDoubleMulAdd "fmaddDouble#" False False left right addend
evalPrimitive "fmsubDouble#" [left, right, addend] = evalDoubleMulAdd "fmsubDouble#" False True left right addend
evalPrimitive "fnmaddDouble#" [left, right, addend] = evalDoubleMulAdd "fnmaddDouble#" True False left right addend
evalPrimitive "fnmsubDouble#" [left, right, addend] = evalDoubleMulAdd "fnmsubDouble#" True True left right addend
evalPrimitive "sqrtFloat#" [value] = evalFloatUnary "sqrtFloat#" sqrt value
evalPrimitive "expFloat#" [value] = evalFloatUnary "expFloat#" exp value
evalPrimitive "logFloat#" [value] = evalFloatUnary "logFloat#" log value
evalPrimitive "sinFloat#" [value] = evalFloatUnary "sinFloat#" sin value
evalPrimitive "cosFloat#" [value] = evalFloatUnary "cosFloat#" cos value
evalPrimitive "tanFloat#" [value] = evalFloatUnary "tanFloat#" tan value
evalPrimitive "asinFloat#" [value] = evalFloatUnary "asinFloat#" asin value
evalPrimitive "acosFloat#" [value] = evalFloatUnary "acosFloat#" acos value
evalPrimitive "atanFloat#" [value] = evalFloatUnary "atanFloat#" atan value
evalPrimitive "sinhFloat#" [value] = evalFloatUnary "sinhFloat#" sinh value
evalPrimitive "coshFloat#" [value] = evalFloatUnary "coshFloat#" cosh value
evalPrimitive "tanhFloat#" [value] = evalFloatUnary "tanhFloat#" tanh value
evalPrimitive "asinhFloat#" [value] = evalFloatUnary "asinhFloat#" asinh value
evalPrimitive "expm1Float#" [value] = evalFloatUnary "expm1Float#" expm1 value
evalPrimitive "log1pFloat#" [value] = evalFloatUnary "log1pFloat#" log1p value
evalPrimitive "acoshFloat#" [value] = evalFloatUnary "acoshFloat#" acosh value
evalPrimitive "atanhFloat#" [value] = evalFloatUnary "atanhFloat#" atanh value
evalPrimitive "divideFloat#" [left, right] = evalFloatBinary "divideFloat#" (/) left right
evalPrimitive "powerFloat#" [left, right] = evalFloatBinary "powerFloat#" (**) left right
evalPrimitive "int2Double#" [value] = do
  int <- expectIntPrimitiveArgument "int2Double#" value
  pure [doubleRuntimeValue (fromInteger int)]
evalPrimitive "double2Int#" [value] = do
  double <- expectDoublePrimitiveArgument "double2Int#" value
  pure [intRuntimeValue (truncate double)]
evalPrimitive "float2Double#" [value] = do
  float <- expectFloatPrimitiveArgument "float2Double#" value
  pure [doubleRuntimeValue (float2Double float)]
evalPrimitive "double2Float#" [value] = do
  double <- expectDoublePrimitiveArgument "double2Float#" value
  pure [floatRuntimeValue (double2Float double)]
evalPrimitive "castFloatToWord32#" [value] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> expectRuntimeRepPrimitiveArgument "castFloatToWord32#" FloatRep value
evalPrimitive "castWord32ToFloat#" [value] =
  (: []) . RuntimeLit . GrinLitInt FloatRep <$> expectRuntimeRepPrimitiveArgument "castWord32ToFloat#" Word32Rep value
evalPrimitive "castDoubleToWord64#" [value] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> expectRuntimeRepPrimitiveArgument "castDoubleToWord64#" DoubleRep value
evalPrimitive "castWord64ToDouble#" [value] =
  (: []) . RuntimeLit . GrinLitInt DoubleRep <$> expectRuntimeRepPrimitiveArgument "castWord64ToDouble#" Word64Rep value
evalPrimitive ">##" [left, right] = evalDoubleComparison ">##" (>) left right
evalPrimitive "<##" [left, right] = evalDoubleComparison "<##" (<) left right
evalPrimitive "==##" [left, right] = evalDoubleComparison "==##" (==) left right
evalPrimitive ">=##" [left, right] = evalDoubleComparison ">=##" (>=) left right
evalPrimitive "<=##" [left, right] = evalDoubleComparison "<=##" (<=) left right
evalPrimitive "/=##" [left, right] = evalDoubleComparison "/=##" (/=) left right
evalPrimitive "ctz#" [value] = evalWordCount "ctz#" countTrailingZeros value
evalPrimitive "popCnt#" [value] = evalWordCount "popCnt#" popCount value
evalPrimitive "popCnt8#" [value] = evalSizedWordCount "popCnt8#" WordRep 8 sizedPopCount value
evalPrimitive "popCnt16#" [value] = evalSizedWordCount "popCnt16#" WordRep 16 sizedPopCount value
evalPrimitive "popCnt32#" [value] = evalSizedWordCount "popCnt32#" WordRep 32 sizedPopCount value
evalPrimitive "popCnt64#" [value] = evalSizedWordCount "popCnt64#" Word64Rep 64 sizedPopCount value
evalPrimitive "clz8#" [value] = evalSizedWordCount "clz8#" WordRep 8 sizedLeadingZeros value
evalPrimitive "clz16#" [value] = evalSizedWordCount "clz16#" WordRep 16 sizedLeadingZeros value
evalPrimitive "clz32#" [value] = evalSizedWordCount "clz32#" WordRep 32 sizedLeadingZeros value
evalPrimitive "clz64#" [value] = evalSizedWordCount "clz64#" Word64Rep 64 sizedLeadingZeros value
evalPrimitive "ctz8#" [value] = evalSizedWordCount "ctz8#" WordRep 8 sizedTrailingZeros value
evalPrimitive "ctz16#" [value] = evalSizedWordCount "ctz16#" WordRep 16 sizedTrailingZeros value
evalPrimitive "ctz32#" [value] = evalSizedWordCount "ctz32#" WordRep 32 sizedTrailingZeros value
evalPrimitive "ctz64#" [value] = evalSizedWordCount "ctz64#" Word64Rep 64 sizedTrailingZeros value
evalPrimitive "byteSwap16#" [value] = evalByteSwap "byteSwap16#" WordRep 2 value
evalPrimitive "byteSwap32#" [value] = evalByteSwap "byteSwap32#" WordRep 4 value
evalPrimitive "byteSwap64#" [value] = evalByteSwap "byteSwap64#" Word64Rep 8 value
evalPrimitive "byteSwap#" [value] = evalByteSwap "byteSwap#" WordRep 8 value
evalPrimitive "compareInt#" [left, right] = evalIntPrimitive "compareInt#" compareInts left right
evalPrimitive "<#" [left, right] =
  evalIntPrimitive "<#" (\leftInt rightInt -> if leftInt < rightInt then 1 else 0) left right
evalPrimitive "==#" [left, right] =
  evalIntPrimitive "==#" (\leftInt rightInt -> if leftInt == rightInt then 1 else 0) left right
evalPrimitive ">#" [left, right] =
  evalIntPrimitive ">#" (\leftInt rightInt -> if leftInt > rightInt then 1 else 0) left right
evalPrimitive ">=#" [left, right] =
  evalIntPrimitive ">=#" (\leftInt rightInt -> if leftInt >= rightInt then 1 else 0) left right
evalPrimitive "<=#" [left, right] =
  evalIntPrimitive "<=#" (\leftInt rightInt -> if leftInt <= rightInt then 1 else 0) left right
evalPrimitive "/=#" [left, right] =
  evalIntPrimitive "/=#" (\leftInt rightInt -> if leftInt /= rightInt then 1 else 0) left right
evalPrimitive name [left, right]
  | Just (rep, comparison) <- sizedWordComparison name = evalSizedWordComparison name rep comparison left right
evalPrimitive "eqWord64#" [left, right] = evalWord64Comparison "eqWord64#" (==) left right
evalPrimitive "neWord64#" [left, right] = evalWord64Comparison "neWord64#" (/=) left right
evalPrimitive "ltWord64#" [left, right] = evalWord64Comparison "ltWord64#" (<) left right
evalPrimitive "leWord64#" [left, right] = evalWord64Comparison "leWord64#" (<=) left right
evalPrimitive "gtWord64#" [left, right] = evalWord64Comparison "gtWord64#" (>) left right
evalPrimitive "geWord64#" [left, right] = evalWord64Comparison "geWord64#" (>=) left right
evalPrimitive "wordToWord8#" [value] = evalWordNarrow "wordToWord8#" Word8Rep 0xff value
evalPrimitive "wordToWord16#" [value] = evalWordNarrow "wordToWord16#" Word16Rep 0xffff value
evalPrimitive "wordToWord32#" [value] = evalWordNarrow "wordToWord32#" Word32Rep 0xffffffff value
evalPrimitive "wordToWord64#" [value] = evalWordNarrow "wordToWord64#" Word64Rep wordMask value
evalPrimitive "word16ToWord#" [value] =
  (: []) . wordRuntimeValue <$> expectRuntimeRepPrimitiveArgument "word16ToWord#" Word16Rep value
evalPrimitive "touch#" [_] = pure []
-- The interpreter runs one thread at a time, so a memory barrier of the
-- atomic-primops package has no effect.
evalPrimitive name []
  | name `elem` ["hs_atomic_primops_store_load_barrier", "hs_atomic_primops_load_load_barrier", "hs_atomic_primops_write_barrier"] = pure []
evalPrimitive "ord#" [value] = do
  charValue <- expectCharPrimitiveArgument "ord#" value
  pure [RuntimeLit (GrinLitInt IntRep (fromIntegral (Char.ord charValue)))]
evalPrimitive "chr#" [value] = do
  intValue <- expectIntPrimitiveArgument "chr#" value
  if intValue >= 0 && intValue <= 0x10ffff
    then pure [RuntimeLit (GrinLitChar WordRep (Char.chr (fromIntegral intValue)))]
    else throwInterpret (InterpretPrimitiveTypeError "chr#" (RuntimeLit (GrinLitInt IntRep intValue)))
evalPrimitive "realWorld#" [] = pure []
evalPrimitive "noDuplicate#" [] = pure []
evalPrimitive "compactNew#" [size] = do
  bytes <- expectIntPrimitiveArgument "compactNew#" size
  let header = 128
      capacity = compactCapacity bytes header
  reference <- liftEvalIO (newIORef (CompactBlocks capacity capacity capacity header))
  pure [RuntimeCompact (GrinCompact reference)]
evalPrimitive "compactResize#" [RuntimeCompact (GrinCompact reference), size] = do
  bytes <- expectIntPrimitiveArgument "compactResize#" size
  let capacity = compactCapacity bytes compactBlockHeader
  liftEvalIO (modifyIORef' reference (\(CompactBlocks total _ _ _) -> CompactBlocks (total + capacity) capacity capacity compactBlockHeader))
  pure []
evalPrimitive "compactSize#" [RuntimeCompact (GrinCompact reference)] = do
  CompactBlocks total _ _ _ <- liftEvalIO (readIORef reference)
  pure [RuntimeLit (GrinLitInt WordRep total)]
evalPrimitive "compactContains#" [RuntimeCompact owner, value] = do
  member <- compactOwner value
  pure [intRuntimeValue (if member == Just owner then 1 else 0)]
evalPrimitive "compactContainsAny#" [value] = do
  member <- compactOwner value
  pure [intRuntimeValue (if member == Nothing then 0 else 1)]
-- The interpreter has no info tables, thus no info table map.
evalPrimitive "aihcInfoSource#" [_] = pure [RuntimeAddress nullPtr]
evalPrimitive "aihcCompactCanCopy#" [value] = do
  node <- compactNode value
  allowed <- case node of
    RuntimeNode (GrinConstructor _ 0) _ -> pure True
    RuntimeArray (GrinArray _ _ frozen _) -> liftEvalIO (readIORef frozen)
    RuntimeByteArray array
      | not (grinByteArrayPinned array) -> liftEvalIO (readIORef (grinByteArrayFrozen array))
    _ -> pure False
  pure [intRuntimeValue (if allowed then 1 else 0)]
evalPrimitive "aihcCompactNextPointer#" [value, startValue] = do
  start <- expectIntPrimitiveArgument "aihcCompactNextPointer#" startValue
  node <- compactNode value
  next <- case node of
    RuntimeNode _ fields -> pure (nextCompactField start (drop (fromInteger start) fields))
    RuntimeArray (GrinArray _ reference _ _) -> do
      count <- length <$> liftEvalIO (readIORef reference)
      let field = max start 1
      pure (if field <= toInteger count then field else -1)
    _ -> pure (-1)
  pure [intRuntimeValue next]
evalPrimitive "aihcCompactGetPointer#" [value, index] = do
  field <- expectIntPrimitiveArgument "aihcCompactGetPointer#" index
  node <- compactNode value
  case node of
    RuntimeNode _ fields -> pure [fields !! fromInteger field]
    RuntimeArray array -> (: []) <$> readArrayElement "aihcCompactGetPointer#" array (field - 1)
    _ -> throwInterpret (InterpretPrimitiveTypeError "aihcCompactGetPointer#" value)
evalPrimitive "aihcCompactSetPointer#" [copy, index, child] = do
  field <- expectIntPrimitiveArgument "aihcCompactSetPointer#" index
  case copy of
    RuntimeLocation location -> do
      node <- compactNode copy
      case node of
        RuntimeNode tag fields -> do
          let (prefix, suffix) = splitAt (fromInteger field) fields
          writeCell location (HeapValue (RuntimeNode tag (prefix <> [child] <> drop 1 suffix)))
        _ -> throwInterpret (InterpretPrimitiveTypeError "aihcCompactSetPointer#" copy)
    RuntimeArray array -> writeArrayElement "aihcCompactSetPointer#" array (field - 1) child
    _ -> throwInterpret (InterpretPrimitiveTypeError "aihcCompactSetPointer#" copy)
  pure []
evalPrimitive "aihcCompactClone#" [RuntimeCompact owner, value] = do
  node <- compactNode value
  case node of
    RuntimeNode tag fields -> do
      chargeCompact owner (8 * (1 + toInteger (length fields)))
      location <- allocateLocation (HeapValue (RuntimeNode tag (map clearCompactPointer fields)))
      modifyMachine $ \machine ->
        machine {machineCompactLocations = IntMap.insert location owner (machineCompactLocations machine)}
      pure [RuntimeLocation location]
    RuntimeArray (GrinArray _ reference _ _) -> do
      fields <- liftEvalIO (readIORef reference)
      chargeCompact owner (8 * (2 + toInteger (length fields)))
      array <- newGrinArray True (Just owner) (map (const RuntimeStateToken) fields)
      pure [RuntimeArray array]
    RuntimeByteArray source -> do
      size <- liftEvalIO (readIORef (grinByteArraySize source))
      chargeCompact owner (16 + 8 * ((max 1 (toInteger size) + 7) `div` 8))
      copy <- resizeByteArray "aihcCompactClone#" source (toInteger size)
      liftEvalIO (writeIORef (grinByteArrayFrozen copy) True)
      pure [RuntimeByteArray copy {grinByteArrayCompact = Just owner}]
    _ -> throwInterpret (InterpretPrimitiveTypeError "aihcCompactClone#" value)
evalPrimitive "makeStableName#" [value] = do
  name <- case value of
    RuntimeLocation location -> pure (GrinLocationName location)
    RuntimeArray (GrinArray _ reference _ _) -> GrinStableName <$> liftEvalIO (Host.makeStableName reference)
    RuntimeByteArray array -> pure (GrinByteArrayName (grinByteArrayContents array))
    _ -> GrinStableName <$> liftEvalIO (Host.makeStableName value)
  pure [RuntimeStableName name]
-- The interpreter has no collector, so a weak object never dies on its own.
-- A weak object is an array of four elements: the state, the value, the
-- finalizer, and the foreign finalizers. The states agree with the
-- AIHC_WEAK_ states of the native runtime. Only finalizeWeak# changes the
-- state, and the finalizer queue is always empty. The interpreter has one
-- thread, thus no other thread changes the foreign finalizers, and the
-- expected foreign finalizers of a kill or a change are not compared.
evalPrimitive "aihcWeakNew#" [_key, value, finalizer, foreignFinalizers, _hasFinalizer] = do
  weak <- newGrinArray False Nothing [weakStateValue 0, value, finalizer, foreignFinalizers]
  pure [RuntimeArray weak]
evalPrimitive "aihcWeakState#" [weak] = do
  array <- expectArrayPrimitiveArgument "aihcWeakState#" weak
  state <- readArrayElement "aihcWeakState#" array 0
  pure [state]
evalPrimitive "aihcWeakRead#" [weak, field] = do
  array <- expectArrayPrimitiveArgument "aihcWeakRead#" weak
  index <- expectIntPrimitiveArgument "aihcWeakRead#" field
  value <- readArrayElement "aihcWeakRead#" array (index + 1)
  pure [value]
evalPrimitive "aihcWeakKill#" [weak, _foreignFinalizers] = do
  array <- expectArrayPrimitiveArgument "aihcWeakKill#" weak
  state <- readArrayElement "aihcWeakKill#" array 0
  writeArrayElement "aihcWeakKill#" array 0 (weakStateValue 2)
  pure [state]
evalPrimitive "aihcWeakSetForeignFinalizers#" [weak, _expected, foreignFinalizers] = do
  array <- expectArrayPrimitiveArgument "aihcWeakSetForeignFinalizers#" weak
  state <- readArrayElement "aihcWeakSetForeignFinalizers#" array 0
  if state == weakStateValue 0
    then do
      writeArrayElement "aihcWeakSetForeignFinalizers#" array 3 foreignFinalizers
      pure [RuntimeLit (GrinLitInt IntRep 1)]
    else pure [RuntimeLit (GrinLitInt IntRep 0)]
evalPrimitive "aihcWeakSetDispatch#" [_] =
  pure [RuntimeLit (GrinLitInt IntRep 1)]
evalPrimitive "aihcWeakPending#" [] =
  pure [RuntimeLit (GrinLitInt IntRep 0)]
evalPrimitive "getMaskingState#" [] = do
  state <- currentMaskState
  pure [RuntimeLit (GrinLitInt IntRep state)]
-- The interpreter has no signals, so it keeps no dispatch action. The
-- result zero says so, as on a host without signals.
evalPrimitive "aihcSetSignalDispatch#" [_] =
  pure [RuntimeLit (GrinLitInt IntRep 0)]
-- The interpreter does not raise BlockedIndefinitelyOnMVar, so it keeps no
-- deadlock exception. The result zero says that it ignores the value.
evalPrimitive "aihcSetDeadlockException#" [_] =
  pure [RuntimeLit (GrinLitInt IntRep 0)]
evalPrimitive "myThreadId#" [] = do
  thread <- getsMachine machineCurrentThread
  pure [thread]
-- The values agree with the AIHC_BLOCKED_ values of the native runtime.
-- The interpreter blocks a thread on an MVar. A thread in an STM retry
-- yields in a loop, and machineWaitingThreads names it.
evalPrimitive "aihcThreadStatus#" [thread] = do
  threadId <- expectThreadPrimitiveArgument "aihcThreadStatus#" thread
  current <- getsMachine machineCurrentThread
  runnable <- getsMachine machineRunQueue
  finished <- getsMachine machineFinishedThreads
  waiting <- getsMachine machineWaitingThreads
  let status :: Integer
      status
        | Set.member threadId finished = 6
        | thread == current = 0
        | thread `elem` waiting = 4
        | thread `elem` [owner | ThreadAction owner _ _ <- Foldable.toList runnable] = 0
        | otherwise = 1
  pure [intRuntimeValue status]
-- The interpreter has no OS threads, so it binds no thread. The result zero
-- says so, as on a host without threads.
evalPrimitive "aihcBindThread#" [_] =
  pure [RuntimeLit (GrinLitInt IntRep 0)]
evalPrimitive "aihcThreadBound#" [_] =
  pure [RuntimeLit (GrinLitInt IntRep 0)]
evalPrimitive "aihcThreadIdNumber#" [thread] = do
  threadId <- expectThreadPrimitiveArgument "aihcThreadIdNumber#" thread
  pure [RuntimeLit (GrinLitInt Word64Rep (toInteger threadId))]
evalPrimitive "stableNameToInt#" [name] = do
  stableName <- expectStableNamePrimitiveArgument "stableNameToInt#" name
  let hash = case stableName of
        GrinLocationName location -> toInteger location
        GrinStableName reference -> negate (1 + toInteger (Host.hashStableName reference))
        GrinByteArrayName contents -> toInteger (contents `minusPtr` nullPtr)
  pure [intRuntimeValue hash]
evalPrimitive "eqStableName#" [left, right] = do
  leftName <- expectStableNamePrimitiveArgument "eqStableName#" left
  rightName <- expectStableNamePrimitiveArgument "eqStableName#" right
  pure [intRuntimeValue (if leftName == rightName then 1 else 0)]
evalPrimitive "raise#" [exception] =
  throwE (EvalRaised exception)
evalPrimitive "raiseIO#" [exception] =
  throwE (EvalRaised exception)
evalPrimitive "catch#" [action, handler] =
  applyValue action [] `catchE` handleRaised handler []
evalPrimitive "runRW#" [action] =
  applyValue action []
evalPrimitive "keepAlive#" [_kept, continuation] =
  applyValue continuation []
evalPrimitive "seq#" [value] =
  (: []) <$> forceValue value
evalPrimitive "newTVar#" arguments = evalPrimitive "newMutVar#" arguments
evalPrimitive "readTVar#" arguments = evalPrimitive "readTVarIO#" arguments
evalPrimitive "readTVarIO#" arguments = do
  transactions <- lift (gets machineTransactions)
  when (null transactions) expireTransactionTimers
  evalPrimitive "readMutVar#" arguments
evalPrimitive "sameTVar#" arguments = evalPrimitive "sameMutVar#" arguments
evalPrimitive "stmBegin#" [] = do
  transactions <- lift (gets machineTransactions)
  when (null transactions) expireTransactionTimers
  lift $ modify' (\machine -> machine {machineTransactions = [] : machineTransactions machine})
  pure []
evalPrimitive "newDelayTVar#" [delayValue, initialValue, finalValue] = do
  delay <- expectIntPrimitiveArgument "newDelayTVar#" delayValue
  number <- freshObjectNumber
  reference <- GrinMutVar number <$> liftEvalIO (newIORef (if delay <= 0 then finalValue else initialValue))
  when (delay > 0) $ do
    now <- liftEvalIO Host.getMonotonicTimeNSec
    let deadline = fromInteger (min (toInteger (maxBound :: Word64)) (toInteger now + delay * 1000))
    lift $ modify' (\machine -> machine {machineTimers = (deadline, reference, finalValue) : machineTimers machine})
  pure [RuntimeMutVar reference]
evalPrimitive "submitIOOpen#" [pathValue, lengthValue, modeValue] = do
  pathLength <- expectForeignInt "submitIOOpen#" lengthValue
  modeNumber <- expectForeignInt "submitIOOpen#" modeValue
  if pathLength < 0 || pathLength > toInteger (maxBound :: Int)
    then (: []) <$> completedOpenRequest (Left 22)
    else do
      bytes <- readAddressBytes "submitIOOpen#" (fromInteger pathLength) pathValue
      case TE.decodeUtf8' bytes of
        Left _ -> (: []) <$> completedOpenRequest (Left 84)
        Right path ->
          (: []) . RuntimeIORequest . GrinIORequest
            <$> liftEvalIO (newIORef (GrinIOSubmitted (GrinOpen path modeNumber)))
evalPrimitive "submitIORead#" [handleValue, bufferValue, offsetValue, lengthValue] = do
  handle <- expectIOHandle "submitIORead#" handleValue
  buffer <- expectAddress "submitIORead#" bufferValue
  offset <- expectForeignInt "submitIORead#" offsetValue
  byteCount <- expectForeignInt "submitIORead#" lengthValue
  (checkedOffset, checkedLength) <- checkedAddressRange "submitIORead#" offset byteCount
  (: []) . RuntimeIORequest . GrinIORequest <$> liftEvalIO (newIORef (GrinIOSubmitted (GrinRead handle buffer checkedOffset checkedLength)))
evalPrimitive "submitIOWrite#" [handleValue, bufferValue, offsetValue, lengthValue] = do
  handle <- expectIOHandle "submitIOWrite#" handleValue
  buffer <- expectAddress "submitIOWrite#" bufferValue
  offset <- expectForeignInt "submitIOWrite#" offsetValue
  byteCount <- expectForeignInt "submitIOWrite#" lengthValue
  (checkedOffset, checkedLength) <- checkedAddressRange "submitIOWrite#" offset byteCount
  (: []) . RuntimeIORequest . GrinIORequest <$> liftEvalIO (newIORef (GrinIOSubmitted (GrinWrite handle buffer checkedOffset checkedLength)))
evalPrimitive "submitIOWait#" [handleValue, outputValue, millisecondsValue] = do
  handle <- expectIOHandle "submitIOWait#" handleValue
  output <- expectForeignInt "submitIOWait#" outputValue
  milliseconds <- expectForeignInt "submitIOWait#" millisecondsValue
  let limit = fromInteger (max (-1) (min (toInteger (maxBound :: Int)) milliseconds))
      state = case output of
        0 -> GrinIOSubmitted (GrinWaitReady handle False limit)
        1 -> GrinIOSubmitted (GrinWaitReady handle True limit)
        _ -> GrinIOCompleted (GrinIOInt (-23))
  (: []) . RuntimeIORequest . GrinIORequest <$> liftEvalIO (newIORef state)
evalPrimitive "stmWaitRequest#" [] = do
  timers <- lift (gets machineTimers)
  runnable <- lift (gets machineRunQueue)
  current <- lift (gets machineCurrentThread)
  waiting <- lift (gets machineWaitingThreads)
  let canWake = any (`notElem` (current : waiting)) [thread | ThreadAction thread _ _ <- Foldable.toList runnable]
  when canWake $
    lift $
      modify' (\machine -> machine {machineWaitingThreads = current : waiting})
  let state
        | canWake = GrinIOSubmitted GrinWaitYield
        | otherwise = case timers of
            [] -> GrinIOCompleted (GrinIOInt 0)
            _ -> GrinIOSubmitted (GrinWaitUntil (minimum [time | (time, _, _) <- timers]))
  (: []) . RuntimeIORequest . GrinIORequest <$> liftEvalIO (newIORef state)
evalPrimitive "stmWaitResult#" [request] = do
  result <- takeIOResult "stmWaitResult#" request
  expireTransactionTimers
  pure [result]
evalPrimitive "stmActive#" [] = do
  transactions <- lift (gets machineTransactions)
  pure [intRuntimeValue (if null transactions then 0 else 1)]
evalPrimitive "stmAbort#" [] = do
  transactions <- lift (gets machineTransactions)
  case transactions of
    writes : parents -> do
      mapM_ (\(GrinMutVar _ reference, previous) -> liftEvalIO (writeIORef reference previous)) writes
      lift $ modify' (\machine -> machine {machineTransactions = parents})
      -- The interpreter runs one thread at a time and writes in place, so
      -- the reads of a transaction always hold.
      pure [intRuntimeValue 1]
    [] -> throwInterpret (InterpretPrimitiveArity "stmAbort#" 0)
evalPrimitive "stmCommit#" [] = do
  transactions <- lift (gets machineTransactions)
  case transactions of
    writes : parent : parents -> do
      lift $ modify' (\machine -> machine {machineTransactions = (writes <> parent) : parents})
      pure [intRuntimeValue 1]
    [writes] -> do
      lift $ modify' (\machine -> machine {machineTransactions = []})
      unless (null writes) (lift $ modify' (\machine -> machine {machineWaitingThreads = []}))
      pure [intRuntimeValue 1]
    [] -> throwInterpret (InterpretPrimitiveArity "stmCommit#" 0)
evalPrimitive "writeTVar#" [variable, value] = do
  reference@(GrinMutVar _ cell) <- expectMutVarPrimitiveArgument "writeTVar#" variable
  previous <- liftEvalIO (readIORef cell)
  transactions <- lift (gets machineTransactions)
  case transactions of
    writes : parents -> do
      lift $ modify' (\machine -> machine {machineTransactions = ((reference, previous) : writes) : parents})
      liftEvalIO (writeIORef cell value)
      pure []
    [] -> throwInterpret (InterpretPrimitiveArity "writeTVar#" 2)
evalPrimitive "newMutVar#" [initialValue] = do
  number <- freshObjectNumber
  mutVar <- GrinMutVar number <$> liftEvalIO (newIORef initialValue)
  pure [RuntimeMutVar mutVar]
evalPrimitive "readMutVar#" [mutVar] = do
  GrinMutVar _ reference <- expectMutVarPrimitiveArgument "readMutVar#" mutVar
  value <- liftEvalIO (readIORef reference)
  pure [value]
evalPrimitive "writeMutVar#" [mutVar, value] = do
  GrinMutVar _ reference <- expectMutVarPrimitiveArgument "writeMutVar#" mutVar
  liftEvalIO (writeIORef reference value)
  pure []
evalPrimitive "casMutVar#" [mutVar, expected, replacement] = do
  GrinMutVar _ reference <- expectMutVarPrimitiveArgument "casMutVar#" mutVar
  current <- liftEvalIO (readIORef reference)
  let succeeded = current == expected
  when succeeded (liftEvalIO (writeIORef reference replacement))
  pure [intRuntimeValue (if succeeded then 0 else 1), if succeeded then replacement else current]
evalPrimitive name [value]
  | name `elem` ["dataToTagSmall#", "dataToTagLarge#"] = do
      inspected <- inspectCaseValue value
      indices <- lift (gets machineConstructorIndices)
      case inspected of
        RuntimeNode (GrinConstructor constructor _) _
          | Just index <- Map.lookup constructor indices -> pure [intRuntimeValue (toInteger index)]
        _ -> throwInterpret (InterpretPrimitiveTypeError name value)
evalPrimitive "reallyUnsafePtrEquality#" [left, right] =
  pure [intRuntimeValue (if left == right then 1 else 0)]
evalPrimitive "sameMutVar#" [left, right] = do
  leftReference <- expectMutVarPrimitiveArgument "sameMutVar#" left
  rightReference <- expectMutVarPrimitiveArgument "sameMutVar#" right
  pure [intRuntimeValue (if leftReference == rightReference then 1 else 0)]
-- The non-blocking MVar primitives never suspend the calling thread, so they
-- are ordinary primitives rather than scheduled ones. Each one shares the
-- queue handling of its blocking counterpart above.
evalPrimitive "sameMVar#" [left, right] = do
  (leftIdentifier, _) <- expectMVarPrimitiveArgument "sameMVar#" left
  (rightIdentifier, _) <- expectMVarPrimitiveArgument "sameMVar#" right
  pure [intRuntimeValue (if leftIdentifier == rightIdentifier then 1 else 0)]
evalPrimitive "isEmptyMVar#" [mvarValue] = do
  (_, mvar) <- expectMVarPrimitiveArgument "isEmptyMVar#" mvarValue
  pure [intRuntimeValue (maybe 1 (const 0) (grinMVarValue mvar))]
evalPrimitive "tryReadMVar#" [mvarValue] = do
  (_, mvar) <- expectMVarPrimitiveArgument "tryReadMVar#" mvarValue
  pure $ case grinMVarValue mvar of
    Nothing -> [intRuntimeValue 0, emptyMVarPlaceholder]
    Just value -> [intRuntimeValue 1, value]
evalPrimitive "tryTakeMVar#" [mvarValue] = do
  (identifier, mvar) <- expectMVarPrimitiveArgument "tryTakeMVar#" mvarValue
  case grinMVarValue mvar of
    Nothing -> pure [intRuntimeValue 0, emptyMVarPlaceholder]
    Just value -> do
      -- A queued putter fills the variable again, exactly as takeMVar# does.
      case Seq.viewl (grinMVarPutters mvar) of
        EmptyL -> writeMVarState identifier mvar {grinMVarValue = Nothing}
        (nextValue, putter) :< remaining -> do
          writeMVarState identifier mvar {grinMVarValue = Just nextValue, grinMVarPutters = remaining}
          enqueueThreadAction putter
      pure [intRuntimeValue 1, value]
evalPrimitive "tryPutMVar#" [mvarValue, value] = do
  (identifier, mvar) <- expectMVarPrimitiveArgument "tryPutMVar#" mvarValue
  case grinMVarValue mvar of
    Just _ -> pure [intRuntimeValue 0]
    Nothing -> do
      mapM_ (\reader -> duplicateValues [value] >> enqueueValueWaiter value reader) (grinMVarReaders mvar)
      case Seq.viewl (grinMVarTakers mvar) of
        EmptyL ->
          writeMVarState identifier mvar {grinMVarValue = Just value, grinMVarReaders = Seq.empty}
        taker :< remaining -> do
          enqueueValueWaiter value taker
          writeMVarState identifier mvar {grinMVarReaders = Seq.empty, grinMVarTakers = remaining}
      pure [intRuntimeValue 1]
evalPrimitive name [size, initialValue]
  | name `elem` ["newArray#", "newSmallArray#"] = do
      count <- checkedArraySize name =<< expectIntPrimitiveArgument name size
      array <- newGrinArray False Nothing (replicate count initialValue)
      pure [RuntimeArray array]
evalPrimitive name [arrayValue, indexValue]
  | name `elem` ["indexArray#", "readArray#", "indexSmallArray#", "readSmallArray#"] = do
      array <- expectArrayPrimitiveArgument name arrayValue
      index <- expectIntPrimitiveArgument name indexValue
      (: []) <$> readArrayElement name array index
evalPrimitive name [arrayValue, indexValue, value]
  | name `elem` ["writeArray#", "writeSmallArray#"] = do
      array <- expectArrayPrimitiveArgument name arrayValue
      index <- expectIntPrimitiveArgument name indexValue
      writeArrayElement name array index value
      pure []
evalPrimitive name [arrayValue, indexValue, expected, replacement]
  | name `elem` ["casArray#", "casSmallArray#"] = do
      array <- expectArrayPrimitiveArgument name arrayValue
      index <- expectIntPrimitiveArgument name indexValue
      current <- readArrayElement name array index
      let succeeded = current == expected
      when succeeded (writeArrayElement name array index replacement)
      pure [intRuntimeValue (if succeeded then 0 else 1), if succeeded then replacement else current]
evalPrimitive name [arrayValue]
  | name `elem` boxedArrayIdentityPrimitives = do
      array@(GrinArray _ _ frozen _) <- expectArrayPrimitiveArgument name arrayValue
      liftEvalIO (writeIORef frozen (name `elem` ["unsafeFreezeArray#", "unsafeFreezeSmallArray#"]))
      pure [RuntimeArray array]
evalPrimitive name [value]
  | name `elem` boxedArraySizePrimitives = do
      elements <- readBoxedArray name value
      pure [intRuntimeValue (toInteger (length elements))]
evalPrimitive name [left, right]
  | name `elem` ["sameMutableArray#", "sameSmallMutableArray#"] = do
      leftArray <- expectArrayPrimitiveArgument name left
      rightArray <- expectArrayPrimitiveArgument name right
      pure [intRuntimeValue (if leftArray == rightArray then 1 else 0)]
-- Copy a run of elements between two boxed arrays. The source and the
-- destination can be the same array, so the run is read out before it is
-- written back.
evalPrimitive name [sourceValue, sourceOffset, targetValue, targetOffset, lengthValue]
  | name `elem` boxedArrayCopyPrimitives = do
      elements <- boxedArraySlice name sourceValue sourceOffset lengthValue
      target <- expectArrayPrimitiveArgument name targetValue
      start <- expectIntPrimitiveArgument name targetOffset
      zipWithM_ (writeArrayElement name target) [start ..] elements
      pure []
-- Freeze, thaw, and clone all copy a run into a fresh array; the result only
-- differs in the type the caller gives it.
evalPrimitive name [arrayValue, offsetValue, lengthValue]
  | name `elem` boxedArrayClonePrimitives = do
      elements <- boxedArraySlice name arrayValue offsetValue lengthValue
      array <- newGrinArray (name `elem` ["cloneArray#", "cloneSmallArray#", "freezeArray#", "freezeSmallArray#"]) Nothing elements
      pure [RuntimeArray array]
evalPrimitive "shrinkSmallMutableArray#" [arrayValue, sizeValue] = do
  GrinArray _ reference _ _ <- expectArrayPrimitiveArgument "shrinkSmallMutableArray#" arrayValue
  elements <- liftEvalIO (readIORef reference)
  count <- checkedArraySize "shrinkSmallMutableArray#" =<< expectIntPrimitiveArgument "shrinkSmallMutableArray#" sizeValue
  if count > length elements
    then throwInterpret (InterpretInvalidArrayIndex "shrinkSmallMutableArray#" (toInteger count) (length elements))
    else liftEvalIO (writeIORef reference (take count elements))
  pure []
evalPrimitive "resizeSmallMutableArray#" [arrayValue, sizeValue, initialValue] = do
  elements <- readBoxedArray "resizeSmallMutableArray#" arrayValue
  count <- checkedArraySize "resizeSmallMutableArray#" =<< expectIntPrimitiveArgument "resizeSmallMutableArray#" sizeValue
  let resized = take count (elements <> replicate count initialValue)
  array <- newGrinArray False Nothing resized
  pure [RuntimeArray array]
evalPrimitive "newByteArray#" [size] = do
  byteArray <- allocateByteArray "newByteArray#" False 8 =<< expectIntPrimitiveArgument "newByteArray#" size
  pure [RuntimeByteArray byteArray]
evalPrimitive "newPinnedByteArray#" [size] = do
  byteArray <- allocateByteArray "newPinnedByteArray#" True 8 =<< expectIntPrimitiveArgument "newPinnedByteArray#" size
  pure [RuntimeByteArray byteArray]
evalPrimitive "newAlignedPinnedByteArray#" [size, alignment] = do
  byteCount <- expectIntPrimitiveArgument "newAlignedPinnedByteArray#" size
  byteAlignment <- expectIntPrimitiveArgument "newAlignedPinnedByteArray#" alignment
  checkedAlignment <- checkedByteArrayAlignment "newAlignedPinnedByteArray#" byteAlignment
  byteArray <- allocateByteArray "newAlignedPinnedByteArray#" True checkedAlignment byteCount
  pure [RuntimeByteArray byteArray]
evalPrimitive "isMutableByteArrayPinned#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "isMutableByteArrayPinned#" value
  pure [RuntimeLit (GrinLitInt IntRep (if grinByteArrayPinned byteArray then 1 else 0))]
evalPrimitive "isByteArrayPinned#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "isByteArrayPinned#" value
  pure [RuntimeLit (GrinLitInt IntRep (if grinByteArrayPinned byteArray then 1 else 0))]
evalPrimitive "byteArrayContents#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "byteArrayContents#" value
  pure [RuntimeAddress (grinByteArrayContents byteArray)]
evalPrimitive "mutableByteArrayContents#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "mutableByteArrayContents#" value
  pure [RuntimeAddress (grinByteArrayContents byteArray)]
evalPrimitive "shrinkMutableByteArray#" [value, newSize] = do
  byteArray <- expectByteArrayPrimitiveArgument "shrinkMutableByteArray#" value
  byteCount <- checkedByteArraySize "shrinkMutableByteArray#" =<< expectIntPrimitiveArgument "shrinkMutableByteArray#" newSize
  oldSize <- liftEvalIO (readIORef (grinByteArraySize byteArray))
  if byteCount > oldSize
    then throwInterpret (InterpretInvalidByteArrayRange "shrinkMutableByteArray#" 0 (toInteger byteCount) oldSize)
    else liftEvalIO (writeIORef (grinByteArraySize byteArray) byteCount)
  pure []
evalPrimitive "resizeMutableByteArray#" [value, newSize] = do
  byteArray <- expectByteArrayPrimitiveArgument "resizeMutableByteArray#" value
  byteCount <- expectIntPrimitiveArgument "resizeMutableByteArray#" newSize
  resized <- resizeByteArray "resizeMutableByteArray#" byteArray byteCount
  pure [RuntimeByteArray resized]
evalPrimitive "unsafeFreezeByteArray#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "unsafeFreezeByteArray#" value
  liftEvalIO (writeIORef (grinByteArrayFrozen byteArray) True)
  pure [RuntimeByteArray byteArray]
evalPrimitive "unsafeThawByteArray#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "unsafeThawByteArray#" value
  liftEvalIO (writeIORef (grinByteArrayFrozen byteArray) False)
  pure [RuntimeByteArray byteArray]
evalPrimitive "sizeofByteArray#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "sizeofByteArray#" value
  size <- liftEvalIO (readIORef (grinByteArraySize byteArray))
  pure [RuntimeLit (GrinLitInt IntRep (toInteger size))]
evalPrimitive "getSizeofMutableByteArray#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "getSizeofMutableByteArray#" value
  size <- liftEvalIO (readIORef (grinByteArraySize byteArray))
  pure [RuntimeLit (GrinLitInt IntRep (toInteger size))]
evalPrimitive "sizeofMutableByteArray#" [value] = do
  byteArray <- expectByteArrayPrimitiveArgument "sizeofMutableByteArray#" value
  size <- liftEvalIO (readIORef (grinByteArraySize byteArray))
  pure [RuntimeLit (GrinLitInt IntRep (toInteger size))]
evalPrimitive "indexInt8OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int8Rep <$> indexAddressPrimitive "indexInt8OffAddr#" 1 readAddressInt8 address index
evalPrimitive "readInt8OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int8Rep <$> indexAddressPrimitive "readInt8OffAddr#" 1 readAddressInt8 address index
evalPrimitive "writeInt8OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeInt8OffAddr#" 1 Int8Rep writeAddressWord8 address index value
evalPrimitive "indexInt16OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int16Rep <$> indexAddressPrimitive "indexInt16OffAddr#" 2 readAddressInt16 address index
evalPrimitive "readInt16OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int16Rep <$> indexAddressPrimitive "readInt16OffAddr#" 2 readAddressInt16 address index
evalPrimitive "writeInt16OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeInt16OffAddr#" 2 Int16Rep writeAddressWord16 address index value
evalPrimitive "indexInt32OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int32Rep <$> indexAddressPrimitive "indexInt32OffAddr#" 4 readAddressInt32 address index
evalPrimitive "readInt32OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int32Rep <$> indexAddressPrimitive "readInt32OffAddr#" 4 readAddressInt32 address index
evalPrimitive "writeInt32OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeInt32OffAddr#" 4 Int32Rep writeAddressWord32 address index value
evalPrimitive "indexInt64OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int64Rep <$> indexAddressPrimitive "indexInt64OffAddr#" 8 readAddressInt64 address index
evalPrimitive "readInt64OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Int64Rep <$> indexAddressPrimitive "readInt64OffAddr#" 8 readAddressInt64 address index
evalPrimitive "writeInt64OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeInt64OffAddr#" 8 Int64Rep writeAddressWord64 address index value
evalPrimitive "indexIntOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt IntRep <$> indexAddressPrimitive "indexIntOffAddr#" 8 readAddressInt64 address index
evalPrimitive "readIntOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt IntRep <$> indexAddressPrimitive "readIntOffAddr#" 8 readAddressInt64 address index
evalPrimitive "writeIntOffAddr#" [address, index, value] =
  writeAddressPrimitive "writeIntOffAddr#" 8 IntRep writeAddressWord64 address index value
evalPrimitive "indexWordOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt WordRep <$> indexAddressPrimitive "indexWordOffAddr#" 8 readAddressWord64 address index
evalPrimitive "readWordOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt WordRep <$> indexAddressPrimitive "readWordOffAddr#" 8 readAddressWord64 address index
evalPrimitive "writeWordOffAddr#" [address, index, value] =
  writeAddressPrimitive "writeWordOffAddr#" 8 WordRep writeAddressWord64 address index value
evalPrimitive "fetchAddWordAddr#" [address, value] = do
  operand <- expectRuntimeRepPrimitiveArgument "fetchAddWordAddr#" WordRep value
  pointer <- expectAddress "fetchAddWordAddr#" address
  old <- liftEvalIO (readAddressWord64 pointer 0)
  liftEvalIO (writeAddressWord64 pointer 0 (normalizeWord (old + operand)))
  pure [RuntimeLit (GrinLitInt WordRep old)]
evalPrimitive "indexFloatOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt FloatRep <$> indexAddressPrimitive "indexFloatOffAddr#" 4 readAddressWord32 address index
evalPrimitive "readFloatOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt FloatRep <$> indexAddressPrimitive "readFloatOffAddr#" 4 readAddressWord32 address index
evalPrimitive "writeFloatOffAddr#" [address, index, value] =
  writeAddressPrimitive "writeFloatOffAddr#" 4 FloatRep writeAddressWord32 address index value
evalPrimitive "indexDoubleOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt DoubleRep <$> indexAddressPrimitive "indexDoubleOffAddr#" 8 readAddressWord64 address index
evalPrimitive "readDoubleOffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt DoubleRep <$> indexAddressPrimitive "readDoubleOffAddr#" 8 readAddressWord64 address index
evalPrimitive "writeDoubleOffAddr#" [address, index, value] =
  writeAddressPrimitive "writeDoubleOffAddr#" 8 DoubleRep writeAddressWord64 address index value
evalPrimitive "indexWideCharOffAddr#" [address, index] = do
  code <- indexAddressPrimitive "indexWideCharOffAddr#" 4 readAddressWord32 address index
  pure [RuntimeLit (GrinLitChar WordRep (Char.chr (fromInteger code)))]
evalPrimitive "readWideCharOffAddr#" [address, index] = do
  code <- indexAddressPrimitive "readWideCharOffAddr#" 4 readAddressWord32 address index
  pure [RuntimeLit (GrinLitChar WordRep (Char.chr (fromInteger code)))]
evalPrimitive "writeWideCharOffAddr#" [address, index, value] = do
  character <- expectCharPrimitiveArgument "writeWideCharOffAddr#" value
  elementIndex <- expectIntPrimitiveArgument "writeWideCharOffAddr#" index
  pointer <- expectAddress "writeWideCharOffAddr#" address
  liftEvalIO (writeAddressWord32 pointer (fromInteger (elementIndex * 4)) (toInteger (Char.ord character)))
  pure []
evalPrimitive "indexAddrOffAddr#" [address, index] =
  (: []) . RuntimeAddress . intPtrToPtr . IntPtr . fromInteger <$> indexAddressPrimitive "indexAddrOffAddr#" 8 readAddressWord64 address index
evalPrimitive "readAddrOffAddr#" [address, index] =
  (: []) . RuntimeAddress . intPtrToPtr . IntPtr . fromInteger <$> indexAddressPrimitive "readAddrOffAddr#" 8 readAddressWord64 address index
evalPrimitive "writeAddrOffAddr#" [address, index, value] = do
  stored <- expectAddress "writeAddrOffAddr#" value
  elementIndex <- expectIntPrimitiveArgument "writeAddrOffAddr#" index
  pointer <- expectAddress "writeAddrOffAddr#" address
  liftEvalIO (writeAddressWord64 pointer (fromInteger (elementIndex * 8)) (addressOrdinal stored))
  pure []
evalPrimitive "readCharArray#" [value, index] = do
  byte <- readByteArrayElement "readCharArray#" 1 1 readAddressWord8 value index
  pure [RuntimeLit (GrinLitChar WordRep (Char.chr (fromInteger byte)))]
evalPrimitive "writeCharArray#" [value, index, element] = do
  character <- expectCharPrimitiveArgument "writeCharArray#" element
  writeByteArrayElement "writeCharArray#" 1 1 WordRep writeAddressWord8 value index (RuntimeLit (GrinLitInt WordRep (toInteger (Char.ord character))))
evalPrimitive "indexWord8OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word8Rep <$> indexAddressPrimitive "indexWord8OffAddr#" 1 readAddressWord8 address index
evalPrimitive "indexWord32OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> indexAddressPrimitive "indexWord32OffAddr#" 4 readAddressWord32 address index
evalPrimitive "indexWord64OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> indexAddressPrimitive "indexWord64OffAddr#" 8 readAddressWord64 address index
evalPrimitive "indexWord16OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> indexAddressPrimitive "indexWord16OffAddr#" 2 readAddressWord16 address index
evalPrimitive "readWord8OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word8Rep <$> indexAddressPrimitive "readWord8OffAddr#" 1 readAddressWord8 address index
evalPrimitive "readWord16OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> indexAddressPrimitive "readWord16OffAddr#" 2 readAddressWord16 address index
evalPrimitive "readWord32OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> indexAddressPrimitive "readWord32OffAddr#" 4 readAddressWord32 address index
evalPrimitive "readWord64OffAddr#" [address, index] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> indexAddressPrimitive "readWord64OffAddr#" 8 readAddressWord64 address index
evalPrimitive "indexWord8OffAddrAsWord16#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> readAddressPrimitive "indexWord8OffAddrAsWord16#" 1 2 readAddressWord16 address offset
evalPrimitive "indexWord8OffAddrAsWord32#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> readAddressPrimitive "indexWord8OffAddrAsWord32#" 1 4 readAddressWord32 address offset
evalPrimitive "indexWord8OffAddrAsWord64#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> readAddressPrimitive "indexWord8OffAddrAsWord64#" 1 8 readAddressWord64 address offset
evalPrimitive "indexWord8OffAddrAsInt64#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Int64Rep <$> readAddressPrimitive "indexWord8OffAddrAsInt64#" 1 8 readAddressInt64 address offset
evalPrimitive "readWord8OffAddrAsInt64#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Int64Rep <$> readAddressPrimitive "readWord8OffAddrAsInt64#" 1 8 readAddressInt64 address offset
evalPrimitive "readWord8OffAddrAsWord16#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> readAddressPrimitive "readWord8OffAddrAsWord16#" 1 2 readAddressWord16 address offset
evalPrimitive "readWord8OffAddrAsWord32#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> readAddressPrimitive "readWord8OffAddrAsWord32#" 1 4 readAddressWord32 address offset
evalPrimitive "readWord8OffAddrAsWord64#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> readAddressPrimitive "readWord8OffAddrAsWord64#" 1 8 readAddressWord64 address offset
evalPrimitive "indexWord8OffAddrAsFloat#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt FloatRep <$> readAddressPrimitive "indexWord8OffAddrAsFloat#" 1 4 readAddressWord32 address offset
evalPrimitive "indexWord8OffAddrAsDouble#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt DoubleRep <$> readAddressPrimitive "indexWord8OffAddrAsDouble#" 1 8 readAddressWord64 address offset
evalPrimitive "readWord8OffAddrAsFloat#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt FloatRep <$> readAddressPrimitive "readWord8OffAddrAsFloat#" 1 4 readAddressWord32 address offset
evalPrimitive "readWord8OffAddrAsDouble#" [address, offset] =
  (: []) . RuntimeLit . GrinLitInt DoubleRep <$> readAddressPrimitive "readWord8OffAddrAsDouble#" 1 8 readAddressWord64 address offset
evalPrimitive "writeWord8OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeWord8OffAddr#" 1 Word8Rep writeAddressWord8 address index value
evalPrimitive "writeWord16OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeWord16OffAddr#" 2 Word16Rep writeAddressWord16 address index value
evalPrimitive "writeWord32OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeWord32OffAddr#" 4 Word32Rep writeAddressWord32 address index value
evalPrimitive "writeWord64OffAddr#" [address, index, value] =
  writeAddressPrimitive "writeWord64OffAddr#" 8 Word64Rep writeAddressWord64 address index value
evalPrimitive "writeWord8OffAddrAsWord16#" [address, offset, value] =
  writeAddressPrimitive "writeWord8OffAddrAsWord16#" 1 Word16Rep writeAddressWord16 address offset value
evalPrimitive "writeWord8OffAddrAsWord32#" [address, offset, value] =
  writeAddressPrimitive "writeWord8OffAddrAsWord32#" 1 Word32Rep writeAddressWord32 address offset value
evalPrimitive "writeWord8OffAddrAsWord64#" [address, offset, value] =
  writeAddressPrimitive "writeWord8OffAddrAsWord64#" 1 Word64Rep writeAddressWord64 address offset value
evalPrimitive "writeWord8OffAddrAsInt64#" [address, offset, value] =
  writeAddressPrimitive "writeWord8OffAddrAsInt64#" 1 Int64Rep writeAddressWord64 address offset value
evalPrimitive "writeWord8OffAddrAsFloat#" [address, offset, value] =
  writeAddressPrimitive "writeWord8OffAddrAsFloat#" 1 FloatRep writeAddressWord32 address offset value
evalPrimitive "writeWord8OffAddrAsDouble#" [address, offset, value] =
  writeAddressPrimitive "writeWord8OffAddrAsDouble#" 1 DoubleRep writeAddressWord64 address offset value
evalPrimitive "nullAddr#" [] = pure [RuntimeAddress nullPtr]
evalPrimitive "plusAddr#" [address, offset] = do
  byteOffset <- expectIntPrimitiveArgument "plusAddr#" offset
  (: []) <$> addressPlus "plusAddr#" address byteOffset
evalPrimitive "minusAddr#" [left, right] = do
  leftPointer <- expectAddress "minusAddr#" left
  rightPointer <- expectAddress "minusAddr#" right
  pure [intRuntimeValue (toInteger (leftPointer `minusPtr` rightPointer))]
evalPrimitive "remAddr#" [address, divisor] = do
  pointer <- expectAddress "remAddr#" address
  modulus <- expectIntPrimitiveArgument "remAddr#" divisor
  pure [intRuntimeValue (addressOrdinal pointer `rem` modulus)]
evalPrimitive "eqAddr#" [left, right] = evalAddressComparison "eqAddr#" (==) left right
evalPrimitive "neAddr#" [left, right] = evalAddressComparison "neAddr#" (/=) left right
evalPrimitive "ltAddr#" [left, right] = evalAddressComparison "ltAddr#" (<) left right
evalPrimitive "leAddr#" [left, right] = evalAddressComparison "leAddr#" (<=) left right
evalPrimitive "gtAddr#" [left, right] = evalAddressComparison "gtAddr#" (>) left right
evalPrimitive "geAddr#" [left, right] = evalAddressComparison "geAddr#" (>=) left right
evalPrimitive "addr2Int#" [address] = do
  pointer <- expectAddress "addr2Int#" address
  pure [intRuntimeValue (addressOrdinal pointer)]
evalPrimitive "int2Addr#" [value] = do
  ordinal <- expectIntPrimitiveArgument "int2Addr#" value
  pure [RuntimeAddress (intPtrToPtr (IntPtr (fromInteger ordinal)))]
evalPrimitive "cstringLength#" [address] =
  case address of
    RuntimeLit (GrinLitAddr bytes) -> pure [intRuntimeValue (toInteger (BS.length (BS.takeWhile (/= 0) bytes)))]
    RuntimeAddress pointer -> do
      bytes <- liftEvalIO (BS.packCString (castPtr pointer))
      pure [intRuntimeValue (toInteger (BS.length bytes))]
    other -> throwInterpret (InterpretForeignTypeError "cstringLength#" other)
evalPrimitive "indexWordArray#" [value, index] = do
  byteArray <- expectByteArrayPrimitiveArgument "indexWordArray#" value
  wordIndex <- expectIntPrimitiveArgument "indexWordArray#" index
  byteOffset <- checkedWordArrayIndex "indexWordArray#" byteArray wordIndex
  word <- liftEvalIO (peekByteOff (grinByteArrayContents byteArray) byteOffset :: IO Word64)
  pure [wordRuntimeValue (toInteger word)]
evalPrimitive name [value, index]
  | name `elem` ["indexIntArray#", "readIntArray#", "atomicReadIntArray#"] = do
      byteArray <- expectByteArrayPrimitiveArgument name value
      wordIndex <- expectIntPrimitiveArgument name index
      byteOffset <- checkedWordArrayIndex name byteArray wordIndex
      contents <- liftEvalIO (readAddressWord64 (grinByteArrayContents byteArray) byteOffset)
      pure [intRuntimeValue contents]
evalPrimitive name [value, index, element]
  | name `elem` ["writeIntArray#", "atomicWriteIntArray#"] =
      writeByteArrayElement name 8 8 IntRep writeAddressWord64 value index element
evalPrimitive name [value, index, element]
  | Just combine <- lookup name intArrayFetchPrimitives = do
      byteArray <- expectByteArrayPrimitiveArgument name value
      wordIndex <- expectIntPrimitiveArgument name index
      operand <- expectRuntimeRepPrimitiveArgument name IntRep element
      byteOffset <- checkedWordArrayIndex name byteArray wordIndex
      let contents = grinByteArrayContents byteArray
      old <- liftEvalIO (readAddressWord64 contents byteOffset)
      liftEvalIO (writeAddressWord64 contents byteOffset (combine (normalizeInt old) operand))
      pure [intRuntimeValue old]
evalPrimitive "casIntArray#" [value, index, expected, replacement] = do
  byteArray <- expectByteArrayPrimitiveArgument "casIntArray#" value
  wordIndex <- expectIntPrimitiveArgument "casIntArray#" index
  expectedValue <- expectRuntimeRepPrimitiveArgument "casIntArray#" IntRep expected
  replacementValue <- expectRuntimeRepPrimitiveArgument "casIntArray#" IntRep replacement
  byteOffset <- checkedWordArrayIndex "casIntArray#" byteArray wordIndex
  let contents = grinByteArrayContents byteArray
  old <- normalizeInt <$> liftEvalIO (readAddressWord64 contents byteOffset)
  when (old == expectedValue) (liftEvalIO (writeAddressWord64 contents byteOffset replacementValue))
  pure [intRuntimeValue old]
evalPrimitive "readWordArray#" [value, index] = do
  byteArray <- expectByteArrayPrimitiveArgument "readWordArray#" value
  wordIndex <- expectIntPrimitiveArgument "readWordArray#" index
  byteOffset <- checkedWordArrayIndex "readWordArray#" byteArray wordIndex
  word <- liftEvalIO (peekByteOff (grinByteArrayContents byteArray) byteOffset :: IO Word64)
  pure [wordRuntimeValue (toInteger word)]
evalPrimitive "indexCharArray#" [value, index] = do
  byte <- readByteArrayElement "indexCharArray#" 1 1 readAddressWord8 value index
  pure [RuntimeLit (GrinLitChar WordRep (Char.chr (fromInteger byte)))]
evalPrimitive name [value, offset]
  | Just (rep, size, readElement) <- lookup name unalignedByteArrayReads =
      (: []) . RuntimeLit . GrinLitInt rep <$> readByteArrayElement name 1 size readElement value offset
evalPrimitive name [value, offset, element]
  | Just (rep, size, writeElement) <- lookup name unalignedByteArrayWrites =
      writeByteArrayElement name 1 size rep writeElement value offset element
evalPrimitive name [address, offset]
  | Just (rep, size, readElement) <- lookup name unalignedAddressReads =
      (: []) . RuntimeLit . GrinLitInt rep <$> readAddressPrimitive name 1 size readElement address offset
evalPrimitive name [address, offset, element]
  | Just (rep, writeElement) <- lookup name unalignedAddressWrites =
      writeAddressPrimitive name 1 rep writeElement address offset element
evalPrimitive name [base, offset]
  | Just (family, (size, readElement, _, decode, _)) <- lookup name unalignedCodedReads = do
      code <- case family of
        UnalignedByteArray -> readByteArrayElement name 1 size readElement base offset
        UnalignedAddress -> readAddressPrimitive name 1 size readElement base offset
      pure [decode code]
evalPrimitive name [base, offset, element]
  | Just (family, (size, _, writeElement, _, encode)) <- lookup name unalignedCodedWrites = do
      code <- encode name element
      let word = RuntimeLit (GrinLitInt WordRep code)
      case family of
        UnalignedByteArray -> writeByteArrayElement name 1 size WordRep writeElement base offset word
        UnalignedAddress -> writeAddressPrimitive name 1 WordRep writeElement base offset word
evalPrimitive "indexWord8ArrayAsWord16#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> readByteArrayElement "indexWord8ArrayAsWord16#" 1 2 readAddressWord16 value offset
evalPrimitive "indexWord8ArrayAsWord32#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> readByteArrayElement "indexWord8ArrayAsWord32#" 1 4 readAddressWord32 value offset
evalPrimitive "indexWord8ArrayAsWord64#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> readByteArrayElement "indexWord8ArrayAsWord64#" 1 8 readAddressWord64 value offset
evalPrimitive "indexWord8ArrayAsInt64#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Int64Rep <$> readByteArrayElement "indexWord8ArrayAsInt64#" 1 8 readAddressInt64 value offset
evalPrimitive "readWord8ArrayAsInt64#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Int64Rep <$> readByteArrayElement "readWord8ArrayAsInt64#" 1 8 readAddressInt64 value offset
evalPrimitive "readWord8ArrayAsWord16#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> readByteArrayElement "readWord8ArrayAsWord16#" 1 2 readAddressWord16 value offset
evalPrimitive "readWord8ArrayAsWord32#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> readByteArrayElement "readWord8ArrayAsWord32#" 1 4 readAddressWord32 value offset
evalPrimitive "readWord8ArrayAsWord64#" [value, offset] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> readByteArrayElement "readWord8ArrayAsWord64#" 1 8 readAddressWord64 value offset
evalPrimitive "writeWord8ArrayAsWord16#" [value, offset, element] =
  writeByteArrayElement "writeWord8ArrayAsWord16#" 1 2 Word16Rep writeAddressWord16 value offset element
evalPrimitive "writeWord8ArrayAsWord32#" [value, offset, element] =
  writeByteArrayElement "writeWord8ArrayAsWord32#" 1 4 Word32Rep writeAddressWord32 value offset element
evalPrimitive "writeWord8ArrayAsWord64#" [value, offset, element] =
  writeByteArrayElement "writeWord8ArrayAsWord64#" 1 8 Word64Rep writeAddressWord64 value offset element
evalPrimitive "writeWord8ArrayAsInt64#" [value, offset, element] =
  writeByteArrayElement "writeWord8ArrayAsInt64#" 1 8 Int64Rep writeAddressWord64 value offset element
evalPrimitive "indexWord8Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word8Rep <$> readByteArrayElement "indexWord8Array#" 1 1 readAddressWord8 value index
evalPrimitive "indexWord16Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> readByteArrayElement "indexWord16Array#" 2 2 readAddressWord16 value index
evalPrimitive "indexWord32Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> readByteArrayElement "indexWord32Array#" 4 4 readAddressWord32 value index
evalPrimitive "indexWord64Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> readByteArrayElement "indexWord64Array#" 8 8 readAddressWord64 value index
evalPrimitive "readWord8Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word8Rep <$> readByteArrayElement "readWord8Array#" 1 1 readAddressWord8 value index
evalPrimitive "readWord16Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word16Rep <$> readByteArrayElement "readWord16Array#" 2 2 readAddressWord16 value index
evalPrimitive "readWord32Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word32Rep <$> readByteArrayElement "readWord32Array#" 4 4 readAddressWord32 value index
evalPrimitive "readWord64Array#" [value, index] =
  (: []) . RuntimeLit . GrinLitInt Word64Rep <$> readByteArrayElement "readWord64Array#" 8 8 readAddressWord64 value index
evalPrimitive "writeWord8Array#" [value, index, element] =
  writeByteArrayElement "writeWord8Array#" 1 1 Word8Rep writeAddressWord8 value index element
evalPrimitive "writeWord16Array#" [value, index, element] =
  writeByteArrayElement "writeWord16Array#" 2 2 Word16Rep writeAddressWord16 value index element
evalPrimitive "writeWord32Array#" [value, index, element] =
  writeByteArrayElement "writeWord32Array#" 4 4 Word32Rep writeAddressWord32 value index element
evalPrimitive "writeWord64Array#" [value, index, element] =
  writeByteArrayElement "writeWord64Array#" 8 8 Word64Rep writeAddressWord64 value index element
evalPrimitive name [destinationValue, destinationIndex, sourceValue, sourceIndex, countValue, multiplierValue]
  | Just kernel <- lookup name limbKernels = do
      destination <- expectByteArrayPrimitiveArgument name destinationValue
      source <- expectByteArrayPrimitiveArgument name sourceValue
      destinationLimb <- expectIntPrimitiveArgument name destinationIndex
      sourceLimb <- expectIntPrimitiveArgument name sourceIndex
      count <- expectIntPrimitiveArgument name countValue
      multiplier <- expectWordPrimitiveArgument name multiplierValue
      (destinationStart, _) <- checkedByteArrayRange name destination (destinationLimb * 8) (count * 8)
      (sourceStart, _) <- checkedByteArrayRange name source (sourceLimb * 8) (count * 8)
      let destinationContents = grinByteArrayContents destination `plusPtr` destinationStart
          sourceContents = grinByteArrayContents source `plusPtr` sourceStart
          step carry index = do
            limb <- peekByteOff sourceContents (index * 8) :: IO Word64
            existing <- peekByteOff destinationContents (index * 8) :: IO Word64
            let (result, next) = kernel (toInteger existing) (toInteger limb * multiplier + carry)
            pokeByteOff destinationContents (index * 8) (fromInteger result :: Word64)
            pure next
      carry <- liftEvalIO (foldM step 0 [0 .. fromInteger count - 1])
      pure [wordRuntimeValue carry]
-- The kernel writes the square of the source limbs, as aihc_limbs_square
-- does. The result has two times the limbs of the source.
evalPrimitive "aihcLimbsSquare#" [resultValue, sourceValue, sizeValue] = do
  let name = "aihcLimbsSquare#"
  result <- expectByteArrayPrimitiveArgument name resultValue
  source <- expectByteArrayPrimitiveArgument name sourceValue
  size <- expectIntPrimitiveArgument name sizeValue
  _ <- checkedByteArrayRange name result 0 (size * 16)
  _ <- checkedByteArrayRange name source 0 (size * 8)
  limbs <- liftEvalIO (mapM (\index -> toInteger <$> (peekByteOff (grinByteArrayContents source) (index * 8) :: IO Word64)) [0 .. fromInteger size - 1])
  let value = foldr (\limb accumulated -> accumulated * 2 ^ (64 :: Int) + limb) 0 limbs
      square = value * value
  liftEvalIO (mapM_ (\index -> pokeByteOff (grinByteArrayContents result) (index * 8) (fromInteger (shiftR square (index * 64) .&. 0xffffffffffffffff) :: Word64)) [0 .. 2 * fromInteger size - 1])
  pure []
-- The kernel gives the remainder in the low divisor limbs and zero above
-- them, as aihc_limbs_divide does.
evalPrimitive "aihcLimbsDivide#" [quotientValue, dividendValue, topValue, divisorValue, sizeValue, _, wantValue] = do
  let name = "aihcLimbsDivide#"
  quotientArray <- expectByteArrayPrimitiveArgument name quotientValue
  dividend <- expectByteArrayPrimitiveArgument name dividendValue
  divisor <- expectByteArrayPrimitiveArgument name divisorValue
  top <- expectIntPrimitiveArgument name topValue
  divisorSize <- expectIntPrimitiveArgument name sizeValue
  want <- expectIntPrimitiveArgument name wantValue
  let dividendSize = top + divisorSize + 1
  _ <- checkedByteArrayRange name dividend 0 (dividendSize * 8)
  _ <- checkedByteArrayRange name divisor 0 (divisorSize * 8)
  when (want /= 0) (void (checkedByteArrayRange name quotientArray 0 ((top + 1) * 8)))
  let readLimbs array count = liftEvalIO (mapM (\index -> toInteger <$> (peekByteOff (grinByteArrayContents array) (index * 8) :: IO Word64)) [0 .. fromInteger count - 1])
      writeLimbs array count value = liftEvalIO (mapM_ (\index -> pokeByteOff (grinByteArrayContents array) (index * 8) (fromInteger (shiftR value (index * 64) .&. 0xffffffffffffffff) :: Word64)) [0 .. fromInteger count - 1])
      fromLimbs = foldr (\limb accumulated -> accumulated * 2 ^ (64 :: Int) + limb) 0
  numerator <- fromLimbs <$> readLimbs dividend dividendSize
  denominator <- fromLimbs <$> readLimbs divisor divisorSize
  let (quotientInteger, remainderInteger) = quotRem numerator denominator
  writeLimbs dividend dividendSize remainderInteger
  when (want /= 0) (writeLimbs quotientArray (top + 1) quotientInteger)
  pure []
evalPrimitive "setByteArray#" [value, offset, byteCount, byteValue] = do
  byteArray <- expectByteArrayPrimitiveArgument "setByteArray#" value
  checkedOffset <- expectIntPrimitiveArgument "setByteArray#" offset
  checkedLength <- expectIntPrimitiveArgument "setByteArray#" byteCount
  element <- expectIntPrimitiveArgument "setByteArray#" byteValue
  (start, byteLength) <- checkedByteArrayRange "setByteArray#" byteArray checkedOffset checkedLength
  liftEvalIO (fillBytes (grinByteArrayContents byteArray `plusPtr` start) (fromInteger (element .&. 0xff)) byteLength)
  pure []
evalPrimitive "writeWordArray#" [value, index, wordValue] = do
  byteArray <- expectByteArrayPrimitiveArgument "writeWordArray#" value
  wordIndex <- expectIntPrimitiveArgument "writeWordArray#" index
  word <- expectWordPrimitiveArgument "writeWordArray#" wordValue
  byteOffset <- checkedWordArrayIndex "writeWordArray#" byteArray wordIndex
  liftEvalIO (pokeByteOff (grinByteArrayContents byteArray) byteOffset (fromInteger word :: Word64))
  pure []
evalPrimitive "copyByteArray#" [sourceValue, sourceOffset, destinationValue, destinationOffset, byteCount] = do
  source <- expectByteArrayPrimitiveArgument "copyByteArray#" sourceValue
  destination <- expectByteArrayPrimitiveArgument "copyByteArray#" destinationValue
  checkedSourceOffset <- expectIntPrimitiveArgument "copyByteArray#" sourceOffset
  checkedDestinationOffset <- expectIntPrimitiveArgument "copyByteArray#" destinationOffset
  checkedLength <- expectIntPrimitiveArgument "copyByteArray#" byteCount
  (sourceStart, sourceLength) <- checkedByteArrayRange "copyByteArray#" source checkedSourceOffset checkedLength
  (destinationStart, destinationLength) <- checkedByteArrayRange "copyByteArray#" destination checkedDestinationOffset checkedLength
  liftEvalIO
    ( copyBytes
        (grinByteArrayContents destination `plusPtr` destinationStart)
        (grinByteArrayContents source `plusPtr` sourceStart)
        (min sourceLength destinationLength)
    )
  pure []
evalPrimitive "copyMutableByteArray#" arguments = evalPrimitive "copyByteArray#" arguments
evalPrimitive "copyMutableByteArrayNonOverlapping#" arguments = evalPrimitive "copyByteArray#" arguments
evalPrimitive "copyMutableByteArrayToAddr#" arguments = evalPrimitive "copyByteArrayToAddr#" arguments
evalPrimitive "copyByteArrayToAddr#" [value, offset, destination, byteCount] = do
  byteArray <- expectByteArrayPrimitiveArgument "copyByteArrayToAddr#" value
  checkedOffset <- expectIntPrimitiveArgument "copyByteArrayToAddr#" offset
  checkedLength <- expectIntPrimitiveArgument "copyByteArrayToAddr#" byteCount
  (sourceOffset, sourceLength) <- checkedByteArrayRange "copyByteArrayToAddr#" byteArray checkedOffset checkedLength
  pointer <- expectAddress "copyByteArrayToAddr#" destination
  liftEvalIO (copyBytes pointer (grinByteArrayContents byteArray `plusPtr` sourceOffset) sourceLength)
  pure []
evalPrimitive "compareByteArrays#" [leftValue, leftOffset, rightValue, rightOffset, byteCount] = do
  left <- expectByteArrayPrimitiveArgument "compareByteArrays#" leftValue
  right <- expectByteArrayPrimitiveArgument "compareByteArrays#" rightValue
  checkedLeftOffset <- expectIntPrimitiveArgument "compareByteArrays#" leftOffset
  checkedRightOffset <- expectIntPrimitiveArgument "compareByteArrays#" rightOffset
  checkedLength <- expectIntPrimitiveArgument "compareByteArrays#" byteCount
  (leftStart, leftLength) <- checkedByteArrayRange "compareByteArrays#" left checkedLeftOffset checkedLength
  (rightStart, rightLength) <- checkedByteArrayRange "compareByteArrays#" right checkedRightOffset checkedLength
  leftBytes <- liftEvalIO (peekArray leftLength (castPtr (grinByteArrayContents left `plusPtr` leftStart)) :: IO [Word8])
  rightBytes <- liftEvalIO (peekArray rightLength (castPtr (grinByteArrayContents right `plusPtr` rightStart)) :: IO [Word8])
  pure [intRuntimeValue (compareOrdinal (compare leftBytes rightBytes))]
evalPrimitive "copyAddrToByteArray#" [source, value, offset, byteCount] = do
  byteArray <- expectByteArrayPrimitiveArgument "copyAddrToByteArray#" value
  checkedOffset <- expectIntPrimitiveArgument "copyAddrToByteArray#" offset
  checkedLength <- expectIntPrimitiveArgument "copyAddrToByteArray#" byteCount
  (destinationOffset, destinationLength) <- checkedByteArrayRange "copyAddrToByteArray#" byteArray checkedOffset checkedLength
  sourceBytes <- readAddressBytes "copyAddrToByteArray#" destinationLength source
  liftEvalIO (pokeArray (castPtr (grinByteArrayContents byteArray `plusPtr` destinationOffset)) (BS.unpack sourceBytes))
  pure []
evalPrimitive name arguments =
  throwInterpret (InterpretPrimitiveArity name (length arguments))

-- | Register each allocation before an asynchronous exception can reach it.
allocateOwnedBuffer :: IO (Ptr value) -> EvalM (Ptr value)
allocateOwnedBuffer allocate = do
  allocations <- getsMachine machineAllocations
  liftEvalIO $ mask_ $ do
    pointer <- allocate
    modifyIORef' allocations (castPtr pointer :) `onException` free pointer
    pure pointer

allocateByteArray :: Text -> Bool -> Int -> Integer -> EvalM GrinByteArray
allocateByteArray symbol pinned alignment requestedSize = do
  size <- checkedByteArraySize symbol requestedSize
  raw <- allocateOwnedBuffer (mallocBytes (max 1 size + alignment - 1))
  let contents = alignPtr raw alignment
  liftEvalIO (fillBytes contents 0 size)
  sizeReference <- liftEvalIO (newIORef size)
  frozen <- liftEvalIO (newIORef False)
  number <- freshObjectNumber
  pure
    GrinByteArray
      { grinByteArrayNumber = number,
        grinByteArraySize = sizeReference,
        grinByteArrayContents = contents,
        grinByteArrayPinned = pinned,
        grinByteArrayFrozen = frozen,
        grinByteArrayCompact = Nothing,
        grinByteArrayAlignment = alignment
      }

resizeByteArray :: Text -> GrinByteArray -> Integer -> EvalM GrinByteArray
resizeByteArray symbol byteArray requestedSize = do
  resized <- allocateByteArray symbol (grinByteArrayPinned byteArray) (grinByteArrayAlignment byteArray) requestedSize
  oldSize <- liftEvalIO (readIORef (grinByteArraySize byteArray))
  newSize <- liftEvalIO (readIORef (grinByteArraySize resized))
  liftEvalIO (copyBytes (grinByteArrayContents resized) (grinByteArrayContents byteArray) (min oldSize newSize))
  pure resized

checkedByteArraySize :: Text -> Integer -> EvalM Int
checkedByteArraySize symbol size
  | size < 0 || size > toInteger (maxBound :: Int) =
      throwInterpret (InterpretInvalidByteArrayRange symbol 0 size 0)
  | otherwise = pure (fromInteger size)

compactBlockHeader :: Integer
compactBlockHeader = 80

compactCapacity :: Integer -> Integer -> Integer
compactCapacity bytes header = min (1024 * 1024) (roundCompactBytes (bytes + header))

roundCompactBytes :: Integer -> Integer
roundCompactBytes bytes = ((bytes + 65535) `div` 65536) * 65536

chargeCompact :: GrinCompact -> Integer -> EvalM ()
chargeCompact (GrinCompact reference) bytes =
  liftEvalIO $ modifyIORef' reference $ \(CompactBlocks total preferred capacity used) ->
    if bytes <= capacity - used
      then CompactBlocks total preferred capacity (used + bytes)
      else
        let next = max preferred (roundCompactBytes (compactBlockHeader + bytes))
         in CompactBlocks (total + next) preferred next (compactBlockHeader + bytes)

compactOwner :: RuntimeValue -> EvalM (Maybe GrinCompact)
compactOwner (RuntimeLocation location) = getsMachine (IntMap.lookup location . machineCompactLocations)
compactOwner (RuntimeArray (GrinArray _ _ _ owner)) = pure owner
compactOwner (RuntimeByteArray array) = pure (grinByteArrayCompact array)
compactOwner _ = pure Nothing

compactNode :: RuntimeValue -> EvalM RuntimeValue
compactNode value@(RuntimeLocation location) = do
  cell <- readCell location
  case cell of
    HeapValue node -> pure node
    _ -> pure value
compactNode value = pure value

nextCompactField :: Integer -> [RuntimeValue] -> Integer
nextCompactField _ [] = -1
nextCompactField index (field : rest)
  | isCompactPointer field = index
  | otherwise = nextCompactField (index + 1) rest

clearCompactPointer :: RuntimeValue -> RuntimeValue
clearCompactPointer value
  | isCompactPointer value = RuntimeStateToken
  | otherwise = value

isCompactPointer :: RuntimeValue -> Bool
isCompactPointer RuntimeLit {} = False
isCompactPointer RuntimeAddress {} = False
isCompactPointer RuntimeStateToken = False
isCompactPointer _ = True

checkedArraySize :: Text -> Integer -> EvalM Int
checkedArraySize name size
  | size < 0 || size > toInteger (maxBound :: Int) =
      throwInterpret (InterpretInvalidArrayIndex name size 0)
  | otherwise = pure (fromInteger size)

-- | Primitives that hand back the very array they were given. Freezing and
-- thawing only change the type the caller sees, and the small-array family
-- shares the boxed-array representation.
boxedArrayIdentityPrimitives :: [Text]
boxedArrayIdentityPrimitives =
  ["unsafeFreezeArray#", "unsafeThawArray#", "unsafeFreezeSmallArray#", "unsafeThawSmallArray#"]

boxedArraySizePrimitives :: [Text]
boxedArraySizePrimitives =
  [ "sizeofArray#",
    "sizeofMutableArray#",
    "sizeofSmallArray#",
    "sizeofSmallMutableArray#",
    "getSizeofSmallMutableArray#"
  ]

boxedArrayCopyPrimitives :: [Text]
boxedArrayCopyPrimitives =
  ["copyArray#", "copyMutableArray#", "copySmallArray#", "copySmallMutableArray#"]

boxedArrayClonePrimitives :: [Text]
boxedArrayClonePrimitives =
  [ "cloneArray#",
    "cloneMutableArray#",
    "freezeArray#",
    "thawArray#",
    "cloneSmallArray#",
    "cloneSmallMutableArray#",
    "freezeSmallArray#",
    "thawSmallArray#"
  ]

readBoxedArray :: Text -> RuntimeValue -> EvalM [RuntimeValue]
readBoxedArray name value = do
  GrinArray _ reference _ _ <- expectArrayPrimitiveArgument name value
  liftEvalIO (readIORef reference)

-- | The @length@ elements of an array that start at @offset@.
boxedArraySlice :: Text -> RuntimeValue -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
boxedArraySlice name arrayValue offsetValue lengthValue = do
  elements <- readBoxedArray name arrayValue
  offset <- expectIntPrimitiveArgument name offsetValue
  count <- expectIntPrimitiveArgument name lengthValue
  let available = toInteger (length elements)
  if offset < 0 || count < 0 || offset + count > available
    then throwInterpret (InterpretInvalidArrayIndex name (offset + count) (length elements))
    else pure (take (fromInteger count) (drop (fromInteger offset) elements))

weakStateValue :: Integer -> RuntimeValue
weakStateValue state = RuntimeLit (GrinLitInt IntRep state)

expectArrayPrimitiveArgument :: Text -> RuntimeValue -> EvalM GrinArray
expectArrayPrimitiveArgument name value =
  case value of
    RuntimeArray array -> pure array
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

readArrayElement :: Text -> GrinArray -> Integer -> EvalM RuntimeValue
readArrayElement name (GrinArray _ reference _ _) index = do
  values <- liftEvalIO (readIORef reference)
  case listElement index values of
    Just value -> pure value
    Nothing -> throwInterpret (InterpretInvalidArrayIndex name index (length values))

writeArrayElement :: Text -> GrinArray -> Integer -> RuntimeValue -> EvalM ()
writeArrayElement name (GrinArray _ reference _ _) index value = do
  values <- liftEvalIO (readIORef reference)
  case replaceListElement index value values of
    Just updated -> liftEvalIO (writeIORef reference updated)
    Nothing -> throwInterpret (InterpretInvalidArrayIndex name index (length values))

listElement :: Integer -> [a] -> Maybe a
listElement index _ | index < 0 = Nothing
listElement _ [] = Nothing
listElement 0 (value : _) = Just value
listElement index (_ : values) = listElement (index - 1) values

replaceListElement :: Integer -> a -> [a] -> Maybe [a]
replaceListElement index _ _ | index < 0 = Nothing
replaceListElement _ _ [] = Nothing
replaceListElement 0 value (_ : values) = Just (value : values)
replaceListElement index value (current : values) =
  (current :) <$> replaceListElement (index - 1) value values

checkedByteArrayAlignment :: Text -> Integer -> EvalM Int
checkedByteArrayAlignment symbol alignment
  | alignment <= 0 || alignment > toInteger (maxBound :: Int) || alignment .&. (alignment - 1) /= 0 =
      throwInterpret (InterpretInvalidByteArrayRange symbol 0 alignment 0)
  | otherwise = pure (fromInteger alignment)

-- | The limb kernels of Integer arithmetic. Each kernel takes the existing
-- destination limb and the product plus the carry, and gives the new limb
-- and the next carry.
limbKernels :: [(Text, Integer -> Integer -> (Integer, Integer))]
limbKernels =
  [ ("aihcLimbsMul#", \_ term -> splitLimb term),
    ("aihcLimbsMulAdd#", \existing term -> splitLimb (existing + term))
  ]
  where
    limbBase = 2 ^ (64 :: Int)
    splitLimb value = (mod value limbBase, div value limbBase)

expectByteArrayPrimitiveArgument :: Text -> RuntimeValue -> EvalM GrinByteArray
expectByteArrayPrimitiveArgument name value =
  case value of
    RuntimeByteArray byteArray -> pure byteArray
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

checkedByteArrayRange :: Text -> GrinByteArray -> Integer -> Integer -> EvalM (Int, Int)
checkedByteArrayRange symbol byteArray offset byteCount = do
  size <- liftEvalIO (readIORef (grinByteArraySize byteArray))
  if offset < 0 || byteCount < 0 || offset > toInteger size || byteCount > toInteger size - offset
    then throwInterpret (InterpretInvalidByteArrayRange symbol offset byteCount size)
    else pure (fromInteger offset, fromInteger byteCount)

-- | Reverse the low bytes of a word and clear the bytes above them.
evalByteSwap :: Text -> GrinRep -> Int -> RuntimeValue -> EvalM [RuntimeValue]
evalByteSwap symbol rep byteCount value = do
  word <- expectRuntimeRepPrimitiveArgument symbol rep value
  pure [RuntimeLit (GrinLitInt rep (swapBytes byteCount word))]

swapBytes :: Int -> Integer -> Integer
swapBytes byteCount value = go byteCount 0
  where
    go 0 accumulated = accumulated
    go remaining accumulated =
      go (remaining - 1) (shiftL accumulated 8 .|. (shiftR value ((byteCount - remaining) * 8) .&. 0xff))

-- | Read one element of a byte array at a scaled offset with a bounds check.
readByteArrayElement :: Text -> Int -> Int -> (Ptr () -> Int -> IO Integer) -> RuntimeValue -> RuntimeValue -> EvalM Integer
readByteArrayElement symbol stride elementSize readElement value indexValue = do
  byteArray <- expectByteArrayPrimitiveArgument symbol value
  index <- expectIntPrimitiveArgument symbol indexValue
  (byteOffset, _) <- checkedByteArrayRange symbol byteArray (index * toInteger stride) (toInteger elementSize)
  liftEvalIO (readElement (grinByteArrayContents byteArray) byteOffset)

-- | Write one element of a byte array at a scaled offset with a bounds check.
writeByteArrayElement :: Text -> Int -> Int -> GrinRep -> (Ptr () -> Int -> Integer -> IO ()) -> RuntimeValue -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
writeByteArrayElement symbol stride elementSize valueRep writeElement value indexValue elementValue = do
  byteArray <- expectByteArrayPrimitiveArgument symbol value
  index <- expectIntPrimitiveArgument symbol indexValue
  element <- expectRuntimeRepPrimitiveArgument symbol valueRep elementValue
  (byteOffset, _) <- checkedByteArrayRange symbol byteArray (index * toInteger stride) (toInteger elementSize)
  liftEvalIO (writeElement (grinByteArrayContents byteArray) byteOffset element)
  pure []

checkedWordArrayIndex :: Text -> GrinByteArray -> Integer -> EvalM Int
checkedWordArrayIndex symbol byteArray index = do
  (offset, _) <- checkedByteArrayRange symbol byteArray (index * 8) 8
  pure offset

evalIntPrimitive :: Text -> (Integer -> Integer -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalIntPrimitive name operation left right = do
  leftInt <- expectIntPrimitiveArgument name left
  rightInt <- expectIntPrimitiveArgument name right
  pure [intRuntimeValue (operation leftInt rightInt)]

evalIntCarryPrimitive :: Text -> (Integer -> Integer -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalIntCarryPrimitive name operation left right = do
  leftInt <- expectIntPrimitiveArgument name left
  rightInt <- expectIntPrimitiveArgument name right
  let exactResult = operation (normalizeInt leftInt) (normalizeInt rightInt)
      overflow = exactResult < intMin || exactResult > intMax
  pure [intRuntimeValue exactResult, intRuntimeValue (if overflow then 1 else 0)]

evalWordPrimitive :: Text -> (Integer -> Integer -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalWordPrimitive name operation left right = do
  leftWord <- expectWordPrimitiveArgument name left
  rightWord <- expectWordPrimitiveArgument name right
  pure [wordRuntimeValue (operation leftWord rightWord)]

evalWordCarryPrimitive :: Text -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalWordCarryPrimitive name left right = do
  leftWord <- expectWordPrimitiveArgument name left
  rightWord <- expectWordPrimitiveArgument name right
  let exactResult = leftWord + rightWord
  pure [wordRuntimeValue exactResult, intRuntimeValue (if exactResult >= wordModulus then 1 else 0)]

evalWordBorrowPrimitive :: Text -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalWordBorrowPrimitive name left right = do
  leftWord <- expectWordPrimitiveArgument name left
  rightWord <- expectWordPrimitiveArgument name right
  pure [wordRuntimeValue (leftWord - rightWord), intRuntimeValue (if leftWord < rightWord then 1 else 0)]

evalWordComparison :: Text -> (Integer -> Integer -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalWordComparison name comparison left right = do
  leftWord <- expectWordPrimitiveArgument name left
  rightWord <- expectWordPrimitiveArgument name right
  pure [intRuntimeValue (if comparison leftWord rightWord then 1 else 0)]

evalCharComparison :: Text -> (Char -> Char -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalCharComparison name comparison left right = do
  leftChar <- expectCharPrimitiveArgument name left
  rightChar <- expectCharPrimitiveArgument name right
  pure [intRuntimeValue (if comparison leftChar rightChar then 1 else 0)]

-- | A bitwise operation on a pair of sized words. Both operands already
-- hold only the bits of their width, so the result does too.
evalSizedWordPrimitive ::
  Text -> GrinRep -> (Integer -> Integer -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedWordPrimitive name rep operation left right = do
  leftWord <- expectRuntimeRepPrimitiveArgument name rep left
  rightWord <- expectRuntimeRepPrimitiveArgument name rep right
  pure [RuntimeLit (GrinLitInt rep (operation leftWord rightWord))]

-- | Arithmetic on a pair of sized words. The result keeps only the bits of
-- its width, which is how a sized addition wraps.
evalSizedWordArithmetic ::
  Text -> GrinRep -> Int -> (Integer -> Integer -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedWordArithmetic name rep bits operation left right = do
  leftWord <- expectRuntimeRepPrimitiveArgument name rep left
  rightWord <- expectRuntimeRepPrimitiveArgument name rep right
  pure [RuntimeLit (GrinLitInt rep (operation leftWord rightWord .&. (shiftL 1 bits - 1)))]

-- | Arithmetic on a pair of sized ints. The result keeps only the bits of
-- its width and gets the sign of its top bit, which is how a sized addition
-- wraps.
evalSizedIntArithmetic ::
  Text -> GrinRep -> Int -> (Integer -> Integer -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedIntArithmetic name rep bits operation left right = do
  leftInt <- expectRuntimeRepPrimitiveArgument name rep left
  rightInt <- expectRuntimeRepPrimitiveArgument name rep right
  let modulus = shiftL 1 bits
      low = operation leftInt rightInt .&. (modulus - 1)
      signed = if low >= shiftL 1 (bits - 1) then low - modulus else low
  pure [RuntimeLit (GrinLitInt rep signed)]

-- | A shift of a sized word. The result keeps only the bits of its width,
-- which is how a left shift of a 'Word16#' or 'Word32#' wraps.
evalSizedWordShift ::
  Text -> GrinRep -> Integer -> (Integer -> Int -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedWordShift name rep mask operation value amount = do
  word <- expectRuntimeRepPrimitiveArgument name rep value
  shiftAmount <- expectIntPrimitiveArgument name amount
  pure [RuntimeLit (GrinLitInt rep (operation word (fromInteger shiftAmount) .&. mask))]

evalWordShift :: Text -> (Integer -> Int -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalWordShift name operation value amount = do
  word <- expectWordPrimitiveArgument name value
  shiftAmount <- expectIntPrimitiveArgument name amount
  pure [wordRuntimeValue (operation word (fromInteger shiftAmount))]

-- | Shift a signed int. @uncheckedIShiftRA#@ replicates the sign bit, which is
-- what 'shiftR' on an 'Integer' does, while @uncheckedIShiftRL#@ passes an
-- operation that first takes the unsigned bit pattern so it fills with zeros.
evalIntShift :: Text -> (Integer -> Int -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalIntShift name operation value amount = do
  int <- expectIntPrimitiveArgument name value
  shiftAmount <- expectIntPrimitiveArgument name amount
  pure [intRuntimeValue (operation int (fromInteger shiftAmount))]

-- | Keep the low bits of an int as a sized signed value.
evalIntNarrow :: Text -> GrinRep -> Int -> RuntimeValue -> EvalM [RuntimeValue]
evalIntNarrow name rep bits value = do
  int <- expectIntPrimitiveArgument name value
  let modulus = shiftL 1 bits
      low = int .&. (modulus - 1)
      signed = if low >= shiftL 1 (bits - 1) then low - modulus else low
  pure [RuntimeLit (GrinLitInt rep signed)]

-- | A float value is its IEEE bit pattern in a 'FloatRep' literal.
floatRuntimeValue :: Float -> RuntimeValue
floatRuntimeValue = RuntimeLit . GrinLitInt FloatRep . toInteger . castFloatToWord32

expectFloatPrimitiveArgument :: Text -> RuntimeValue -> EvalM Float
expectFloatPrimitiveArgument name value =
  castWord32ToFloat . fromInteger <$> expectRuntimeRepPrimitiveArgument name FloatRep value

evalFloatBinary :: Text -> (Float -> Float -> Float) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalFloatBinary name operation left right = do
  leftFloat <- expectFloatPrimitiveArgument name left
  rightFloat <- expectFloatPrimitiveArgument name right
  pure [floatRuntimeValue (operation leftFloat rightFloat)]

-- | A fused multiply-add: @a * b + c@ with one rounding. The two flags
-- negate the product and the addend.
evalFloatMulAdd :: Text -> Bool -> Bool -> RuntimeValue -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalFloatMulAdd name negateProduct negateAddend left right addend = do
  F# a <- signed negateProduct <$> expectFloatPrimitiveArgument name left
  F# b <- expectFloatPrimitiveArgument name right
  F# c <- signed negateAddend <$> expectFloatPrimitiveArgument name addend
  pure [floatRuntimeValue (F# (fmaddFloat# a b c))]
  where
    signed negated value = if negated then negate value else value

-- | A fused multiply-add: @a * b + c@ with one rounding. The two flags
-- negate the product and the addend.
evalDoubleMulAdd :: Text -> Bool -> Bool -> RuntimeValue -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalDoubleMulAdd name negateProduct negateAddend left right addend = do
  D# a <- signed negateProduct <$> expectDoublePrimitiveArgument name left
  D# b <- expectDoublePrimitiveArgument name right
  D# c <- signed negateAddend <$> expectDoublePrimitiveArgument name addend
  pure [doubleRuntimeValue (D# (fmaddDouble# a b c))]
  where
    signed negated value = if negated then negate value else value

evalFloatUnary :: Text -> (Float -> Float) -> RuntimeValue -> EvalM [RuntimeValue]
evalFloatUnary name operation value = do
  float <- expectFloatPrimitiveArgument name value
  pure [floatRuntimeValue (operation float)]

evalFloatComparison :: Text -> (Float -> Float -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalFloatComparison name operation left right = do
  leftFloat <- expectFloatPrimitiveArgument name left
  rightFloat <- expectFloatPrimitiveArgument name right
  pure [intRuntimeValue (if operation leftFloat rightFloat then 1 else 0)]

-- | A double value is its IEEE bit pattern in a 'DoubleRep' literal.
doubleRuntimeValue :: Double -> RuntimeValue
doubleRuntimeValue = RuntimeLit . GrinLitInt DoubleRep . toInteger . castDoubleToWord64

expectDoublePrimitiveArgument :: Text -> RuntimeValue -> EvalM Double
expectDoublePrimitiveArgument name value =
  castWord64ToDouble . fromInteger <$> expectRuntimeRepPrimitiveArgument name DoubleRep value

evalDoubleBinary :: Text -> (Double -> Double -> Double) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalDoubleBinary name operation left right = do
  leftDouble <- expectDoublePrimitiveArgument name left
  rightDouble <- expectDoublePrimitiveArgument name right
  pure [doubleRuntimeValue (operation leftDouble rightDouble)]

evalDoubleUnary :: Text -> (Double -> Double) -> RuntimeValue -> EvalM [RuntimeValue]
evalDoubleUnary name operation value = do
  double <- expectDoublePrimitiveArgument name value
  pure [doubleRuntimeValue (operation double)]

evalDoubleComparison :: Text -> (Double -> Double -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalDoubleComparison name operation left right = do
  leftDouble <- expectDoublePrimitiveArgument name left
  rightDouble <- expectDoublePrimitiveArgument name right
  pure [intRuntimeValue (if operation leftDouble rightDouble then 1 else 0)]

evalWordCount :: Text -> (Word64 -> Int) -> RuntimeValue -> EvalM [RuntimeValue]
evalWordCount name operation value = do
  word <- expectWordPrimitiveArgument name value
  pure [wordRuntimeValue (toInteger (operation (fromInteger word)))]

-- | A bit count of the low @bits@ bits of a word. The argument is a
-- @Word#@ for the widths below 64 and a @Word64#@ for width 64.
evalSizedWordCount :: Text -> GrinRep -> Int -> (Int -> Word64 -> Int) -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedWordCount name rep bits operation value = do
  word <- normalizeWord <$> expectRuntimeRepPrimitiveArgument name rep value
  pure [wordRuntimeValue (toInteger (operation bits (fromInteger word)))]

sizedPopCount :: Int -> Word64 -> Int
sizedPopCount bits value = popCount (lowBits bits value)

sizedLeadingZeros :: Int -> Word64 -> Int
sizedLeadingZeros bits value = countLeadingZeros (lowBits bits value) - (64 - bits)

sizedTrailingZeros :: Int -> Word64 -> Int
sizedTrailingZeros bits value = min bits (countTrailingZeros (lowBits bits value))

lowBits :: Int -> Word64 -> Word64
lowBits bits value = if bits == 64 then value else value .&. (shiftL 1 bits - 1)

wordRuntimeValue :: Integer -> RuntimeValue
wordRuntimeValue = RuntimeLit . GrinLitInt WordRep . normalizeWord

expectRuntimeRepPrimitiveArgument :: Text -> GrinRep -> RuntimeValue -> EvalM Integer
expectRuntimeRepPrimitiveArgument name expectedRep value =
  case value of
    RuntimeLit (GrinLitInt actualRep intValue)
      | actualRep == expectedRep -> pure intValue
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

-- | The unaligned reads and writes of a numeric element at a byte offset.
-- Each entry gives the representation of the element, its size in bytes,
-- and the memory access. The element types are those of GHC that have no
-- clause of their own.
unalignedNumericElements :: [(Text, GrinRep, Int, Ptr () -> Int -> IO Integer, Ptr () -> Int -> Integer -> IO ())]
unalignedNumericElements =
  [ ("Int", IntRep, 8, readAddressInt64, writeAddressWord64),
    ("Word", WordRep, 8, readAddressWord64, writeAddressWord64),
    ("Int16", Int16Rep, 2, readAddressInt16, writeAddressWord16),
    ("Int32", Int32Rep, 4, readAddressInt32, writeAddressWord32)
  ]

unalignedByteArrayReads, unalignedAddressReads :: [(Text, (GrinRep, Int, Ptr () -> Int -> IO Integer))]
unalignedByteArrayReads =
  [ (prefix <> "Word8ArrayAs" <> suffix <> "#", (rep, size, readElement))
  | (suffix, rep, size, readElement, _) <- unalignedNumericElements <> unalignedFloatingElements,
    prefix <- ["index", "read"]
  ]
unalignedAddressReads =
  [ (prefix <> "Word8OffAddrAs" <> suffix <> "#", (rep, size, readElement))
  | (suffix, rep, size, readElement, _) <- unalignedNumericElements,
    prefix <- ["index", "read"]
  ]

unalignedByteArrayWrites :: [(Text, (GrinRep, Int, Ptr () -> Int -> Integer -> IO ()))]
unalignedByteArrayWrites =
  [ ("writeWord8ArrayAs" <> suffix <> "#", (rep, size, writeElement))
  | (suffix, rep, size, _, writeElement) <- unalignedNumericElements <> unalignedFloatingElements
  ]

unalignedAddressWrites :: [(Text, (GrinRep, Ptr () -> Int -> Integer -> IO ()))]
unalignedAddressWrites =
  [ ("writeWord8OffAddrAs" <> suffix <> "#", (rep, writeElement))
  | (suffix, rep, _, _, writeElement) <- unalignedNumericElements
  ]

-- | The memory that an unaligned access of a coded element uses.
data UnalignedFamily = UnalignedByteArray | UnalignedAddress

-- | An element that memory keeps as an integer code: a character or an
-- address. Each entry gives the size in bytes, the memory access, and the
-- conversions between the code and the runtime value.
type UnalignedCoded =
  ( Int,
    Ptr () -> Int -> IO Integer,
    Ptr () -> Int -> Integer -> IO (),
    Integer -> RuntimeValue,
    Text -> RuntimeValue -> EvalM Integer
  )

unalignedCodedElements :: [(Text, UnalignedCoded)]
unalignedCodedElements =
  [ ("Char", (1, readAddressWord8, writeAddressWord8, characterValue, characterCode)),
    ("WideChar", (4, readAddressWord32, writeAddressWord32, characterValue, characterCode)),
    ("Addr", (8, readAddressWord64, writeAddressWord64, RuntimeAddress . intPtrToPtr . IntPtr . fromInteger, addressCode))
  ]
  where
    characterValue code = RuntimeLit (GrinLitChar WordRep (Char.chr (fromInteger code)))
    characterCode symbol value = toInteger . Char.ord <$> expectCharPrimitiveArgument symbol value
    addressCode symbol value = addressOrdinal <$> expectAddress symbol value

unalignedFamilies :: [(Text, UnalignedFamily)]
unalignedFamilies = [("Word8ArrayAs", UnalignedByteArray), ("Word8OffAddrAs", UnalignedAddress)]

unalignedCodedReads, unalignedCodedWrites :: [(Text, (UnalignedFamily, UnalignedCoded))]
unalignedCodedReads =
  [ (prefix <> middle <> suffix <> "#", (family, element))
  | (middle, family) <- unalignedFamilies,
    (suffix, element) <- unalignedCodedElements,
    prefix <- ["index", "read"]
  ]
unalignedCodedWrites =
  [ ("write" <> middle <> suffix <> "#", (family, element))
  | (middle, family) <- unalignedFamilies,
    (suffix, element) <- unalignedCodedElements
  ]

-- | The floating point elements. The address family has its own clauses
-- for them.
unalignedFloatingElements :: [(Text, GrinRep, Int, Ptr () -> Int -> IO Integer, Ptr () -> Int -> Integer -> IO ())]
unalignedFloatingElements =
  [ ("Float", FloatRep, 4, readAddressWord32, writeAddressWord32),
    ("Double", DoubleRep, 8, readAddressWord64, writeAddressWord64)
  ]

-- | The combining operations of the fetch-and-modify Int# array
-- primitives, each taking the value the element holds and the operand.
intArrayFetchPrimitives :: [(Text, Integer -> Integer -> Integer)]
intArrayFetchPrimitives =
  [ ("fetchAddIntArray#", (+)),
    ("fetchSubIntArray#", (-)),
    ("fetchAndIntArray#", (.&.)),
    ("fetchNandIntArray#", \contents operand -> complement (contents .&. operand)),
    ("fetchOrIntArray#", (.|.)),
    ("fetchXorIntArray#", xor)
  ]

intRuntimeValue :: Integer -> RuntimeValue
intRuntimeValue = RuntimeLit . GrinLitInt IntRep . normalizeInt

wordBits :: Int
wordBits = 64

wordModulus :: Integer
wordModulus = 1 `shiftL` wordBits

wordMask :: Integer
wordMask = wordModulus - 1

intMin :: Integer
intMin = negate (1 `shiftL` (wordBits - 1))

intMax :: Integer
intMax = (1 `shiftL` (wordBits - 1)) - 1

normalizeWord :: Integer -> Integer
normalizeWord value = value .&. wordMask

normalizeInt :: Integer -> Integer
normalizeInt value =
  let word = normalizeWord value
   in if word > intMax then word - wordModulus else word

expectIntPrimitiveArgument :: Text -> RuntimeValue -> EvalM Integer
expectIntPrimitiveArgument name value =
  case value of
    RuntimeLit (GrinLitInt _ intValue) -> pure intValue
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

expectWordPrimitiveArgument :: Text -> RuntimeValue -> EvalM Integer
expectWordPrimitiveArgument name value = normalizeWord <$> expectIntPrimitiveArgument name value

expectCharPrimitiveArgument :: Text -> RuntimeValue -> EvalM Char
expectCharPrimitiveArgument name value =
  case value of
    RuntimeLit (GrinLitChar _ charValue) -> pure charValue
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

expectMutVarPrimitiveArgument :: Text -> RuntimeValue -> EvalM GrinMutVar
expectMutVarPrimitiveArgument name value =
  case value of
    RuntimeMutVar mutVar -> pure mutVar
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

expectStableNamePrimitiveArgument :: Text -> RuntimeValue -> EvalM GrinStableName
expectStableNamePrimitiveArgument name value =
  case value of
    RuntimeStableName stableName -> pure stableName
    other -> throwInterpret (InterpretPrimitiveTypeError name other)

compareInts :: Integer -> Integer -> Integer
compareInts left right =
  case compare left right of
    LT -> -1
    EQ -> 0
    GT -> 1

executeForeignCall :: GrinForeignCall -> [RuntimeValue] -> EvalM [RuntimeValue]
executeForeignCall foreignCall arguments
  | actualArity /= expectedArity = throwInterpret (InterpretForeignArity name expectedArity actualArity)
  | otherwise =
      callForeign foreignCall arguments
  where
    name = grinForeignCallName foreignCall
    signature = grinForeignCallSignature foreignCall
    actualArity = length arguments
    expectedArity = length (grinForeignOperandReps signature)

runtimeIoPrimitives :: [(Text, (Text, [GrinForeignType], GrinForeignType))]
runtimeIoPrimitives =
  [ ("stdinIOHandle#", ("aihc_io_stdin", [], GrinForeignAddr)),
    ("stdoutIOHandle#", ("aihc_io_stdout", [], GrinForeignAddr)),
    ("stderrIOHandle#", ("aihc_io_stderr", [], GrinForeignAddr)),
    ("adoptIOHandle#", ("aihc_io_adopt", [GrinForeignInt, GrinForeignInt], GrinForeignAddr)),
    ("closeIOHandle#", ("aihc_io_close", [GrinForeignAddr], GrinForeignInt)),
    ("ioHandleDescriptor#", ("aihc_io_handle_descriptor", [GrinForeignAddr], GrinForeignInt)),
    ("ioHandlePosition#", ("aihc_io_handle_position", [GrinForeignAddr], GrinForeignInt)),
    ("ioHandleSetPosition#", ("aihc_io_handle_set_position", [GrinForeignAddr, GrinForeignInt], GrinForeignInt)),
    ("ioHandleSize#", ("aihc_io_handle_size", [GrinForeignAddr], GrinForeignInt)),
    ("ioOpenResultError#", ("aihc_io_open_result_error", [GrinForeignAddr], GrinForeignInt)),
    ("takeIOResult#", ("aihc_io_take_result", [GrinForeignAddr], GrinForeignInt)),
    ("takeIOOpenResult#", ("aihc_io_take_open_result", [GrinForeignAddr], GrinForeignAddr))
  ]

-- | Whether the foreign call gives the address of a symbol.
isAddressTarget :: GrinForeignTarget -> Bool
isAddressTarget target =
  case target of
    GrinForeignAddress -> True
    GrinForeignFunctionAddress _ -> True
    _ -> False

callForeign :: GrinForeignCall -> [RuntimeValue] -> EvalM [RuntimeValue]
callForeign foreignCall arguments
  -- An address import names static data; its value is the symbol address.
  | GrinForeignWrapper _ <- grinForeignCallTarget foreignCall =
      throwInterpret InterpretForeignCallbackUnsupported
  | grinForeignCallTarget foreignCall `elem` [GrinForeignDynamic, GrinForeignUnsafeDynamic] =
      throwInterpret InterpretForeignCallbackUnsupported
  | isAddressTarget (grinForeignCallTarget foreignCall) =
      (: []) . RuntimeAddress . castFunPtrToPtr <$> lookupForeignFunction foreignCall
  -- The interpreter keeps a thread in Haskell, so it reads the number of
  -- the thread as the C runtime does.
  | symbol == "rts_getThreadId",
    [thread] <- arguments = do
      threadId <- expectThreadPrimitiveArgument symbol thread
      let resultRep = foreignTypeRuntimeRep (grinForeignResultType (grinForeignCallSignature foreignCall))
      pure [RuntimeLit (GrinLitInt resultRep (toInteger threadId))]
  | symbol == "aihc_io_stdin",
    [] <- arguments =
      (: []) . RuntimeIOHandle . GrinIOHandle 0 . programStdin <$> getsMachine machineStreams
  | symbol == "aihc_io_stdout",
    [] <- arguments =
      (: []) . RuntimeIOHandle . GrinIOHandle 1 . programStdout <$> getsMachine machineStreams
  | symbol == "aihc_io_stderr",
    [] <- arguments =
      (: []) . RuntimeIOHandle . GrinIOHandle 2 . programStderr <$> getsMachine machineStreams
  -- The interpreter runs a foreign call in its own process, so the errno of
  -- that process is the one the call set. Only a reset ever reaches here,
  -- because that is all Foreign.C.Error asks for; base has no general setter.
  -- The clock of the interpreter process is a monotonic clock too.
  | symbol == "aihc_clock_monotonic_ns",
    [] <- arguments = do
      now <- liftEvalIO Host.getMonotonicTimeNSec
      pure [RuntimeLit (GrinLitInt Word64Rep (toInteger now))]
  -- No C code of the interpreted program can call hs_free_stable_ptr. Thus
  -- the record of freed stable pointers is always empty.
  | symbol == "aihc_take_freed_stable_ptr",
    [] <- arguments =
      pure [RuntimeLit (GrinLitInt IntRep 0)]
  -- No C code of the interpreted program can call getStablePtr. Thus no
  -- stable pointer has a copy.
  | symbol == "aihc_stable_ptr_remove_copy",
    [_] <- arguments =
      pure [RuntimeLit (GrinLitInt IntRep 0)]
  -- The interpreter runs every thread on one capability.
  | symbol == "aihc_capability_count",
    [] <- arguments =
      pure [RuntimeLit (GrinLitInt IntRep 1)]
  -- The interpreter has no OS threads, so it has no bound threads.
  -- Base reads the result as an Int64.
  | symbol == "aihc_rts_supports_bound_threads",
    [] <- arguments =
      pure [RuntimeLit (GrinLitInt Int64Rep 0)]
  -- The interpreter gives one processor, so that a result does not depend
  -- on the host machine.
  | symbol == "aihc_processor_count",
    [] <- arguments =
      pure [RuntimeLit (GrinLitInt IntRep 1)]
  | symbol == "aihc_errno_get",
    [] <- arguments = do
      Errno current <- liftEvalIO getErrno
      pure [RuntimeLit (GrinLitInt IntRep (toInteger current))]
  | symbol == "aihc_errno_set",
    [value] <- arguments = do
      requested <- expectForeignInt symbol value
      Errno previous <- liftEvalIO getErrno
      if requested == 0
        then liftEvalIO resetErrno
        else throwInterpret (InterpretForeignTypeError symbol value)
      pure [RuntimeLit (GrinLitInt IntRep (toInteger previous))]
  | symbol == "aihc_memory_write_byte",
    [bufferValue, offsetValue, byteValue] <- arguments = do
      buffer <- expectAddress symbol bufferValue
      offset <- expectForeignInt symbol offsetValue
      byte <- expectForeignInt symbol byteValue
      if offset < 0 || offset > toInteger (maxBound :: Int) || byte < 0 || byte > 255
        then pure [RuntimeLit (GrinLitInt IntRep (-23))]
        else do
          liftEvalIO (pokeArray (castPtr (buffer `plusPtr` fromInteger offset)) [fromInteger byte :: Word8])
          pure [RuntimeLit (GrinLitInt IntRep 0)]

  -- The program's standard descriptors are its own streams, which are the
  -- ones the three calls above hand out and not the interpreter's. Any other
  -- descriptor is one of the interpreter's process, and base turns it into a
  -- Handle the way the runtime would; a descriptor that is not open is the
  -- only failure either call reports, so both answer with EBADF.
  | symbol == "aihc_io_descriptor_mode",
    [descriptorValue] <- arguments = do
      descriptor <- expectForeignInt symbol descriptorValue
      case standardDescriptorMode descriptor of
        Just mode -> pure [RuntimeLit (GrinLitInt IntRep (toInteger (ioModeNumber mode)))]
        Nothing -> do
          mode <- liftEvalIO (tryForeign (Posix.fdGetMode (fromInteger descriptor)))
          pure [RuntimeLit (GrinLitInt IntRep (either (const badDescriptorResult) (toInteger . ioModeNumber) mode))]
  | symbol == "aihc_io_adopt",
    [descriptorValue, modeValue] <- arguments = do
      descriptor <- expectForeignInt symbol descriptorValue
      modeNumber <- expectForeignInt symbol modeValue
      streams <- getsMachine machineStreams
      case standardStream streams descriptor of
        Just handle -> pure [RuntimeIOHandle (GrinIOHandle (fromInteger descriptor) handle)]
        Nothing -> do
          adopted <-
            liftEvalIO
              ( tryForeign
                  (HandleFD.fdToHandle' (fromInteger descriptor) Nothing False "<file descriptor>" (hostIOMode modeNumber) True)
              )
          pure [either (const (RuntimeIOError badDescriptorErrno)) (RuntimeIOHandle . GrinIOHandle 3) adopted]
  | symbol == "aihc_io_open_result_error",
    [openResult] <- arguments =
      case openResult of
        RuntimeIOError errorNumber -> pure [RuntimeLit (GrinLitInt IntRep errorNumber)]
        RuntimeIOHandle {} -> pure [RuntimeLit (GrinLitInt IntRep 0)]
        _ -> throwInterpret (InterpretForeignTypeError symbol openResult)
  | symbol == "aihc_io_handle_descriptor",
    [handleValue] <- arguments = do
      GrinIOHandle identity handle <- expectIOHandle symbol handleValue
      descriptor <-
        if identity < 3
          then pure (toInteger identity)
          else liftEvalIO $
            HostHandle.withHandle_ "aihc_io_handle_descriptor" handle $ \HostHandle.Handle__ {HostHandle.haDevice = device} ->
              pure (maybe (-1) (toInteger . HostFD.fdFD) (cast device))
      pure [RuntimeLit (GrinLitInt IntRep descriptor)]
  -- The interpreter reads a file through a host handle, whose descriptor
  -- keeps the position, so no handle keeps one of its own.
  | symbol == "aihc_io_handle_position",
    [_] <- arguments =
      pure [RuntimeLit (GrinLitInt IntRep (-1))]
  | symbol == "aihc_io_handle_set_position",
    [_, _] <- arguments =
      pure [RuntimeLit (GrinLitInt IntRep (-1))]
  | symbol == "aihc_io_handle_size",
    [_] <- arguments =
      pure [RuntimeLit (GrinLitInt IntRep (-1))]
  | symbol == "aihc_io_close",
    [handleValue] <- arguments = do
      GrinIOHandle _ handle <- expectIOHandle symbol handleValue
      result <- liftEvalIO (tryForeign (hClose handle))
      case result of
        Left _ -> pure [RuntimeLit (GrinLitInt IntRep (-6))]
        Right () -> pure [RuntimeLit (GrinLitInt IntRep 0)]
  | symbol == "aihc_io_raise_error",
    [errorValue] <- arguments = do
      errorNumber <- expectForeignInt symbol errorValue
      throwInterpret (InterpretRaisedException (T.pack (show errorNumber)))
  | symbol == "aihc_io_take_result",
    [request] <- arguments =
      (: []) <$> takeIOResult symbol request
  | symbol == "aihc_io_take_open_result",
    [request] <- arguments =
      (: []) <$> takeOpenIOResult symbol request
  | otherwise = do
      marshalledArguments <-
        zipWithM
          (marshalForeignArgument (grinForeignCallSymbol foreignCall))
          (grinForeignArgumentTypes (grinForeignCallSignature foreignCall))
          arguments
      functionPointer <- lookupForeignFunction foreignCall
      let resultType = grinForeignResultType (grinForeignCallSignature foreignCall)
          integerResult :: (Integral result) => RetType result -> EvalM [RuntimeValue]
          integerResult returnType = do
            result <- liftEvalIO (callFFI functionPointer returnType marshalledArguments)
            pure [RuntimeLit (GrinLitInt (foreignTypeRuntimeRep resultType) (toInteger result))]
      case resultType of
        GrinForeignInt -> integerResult retInt64
        GrinForeignInt8 -> integerResult retInt8
        GrinForeignInt16 -> integerResult retInt16
        GrinForeignInt32 -> integerResult retInt32
        GrinForeignInt64 -> integerResult retInt64
        GrinForeignWord -> integerResult retWord64
        GrinForeignWord8 -> integerResult retWord8
        GrinForeignWord16 -> integerResult retWord16
        GrinForeignWord32 -> integerResult retWord32
        GrinForeignWord64 -> integerResult retWord64
        GrinForeignFloat ->
          (: []) . RuntimeLit . GrinLitInt FloatRep . toInteger . castFloatToWord32 . realToFrac
            <$> liftEvalIO (callFFI functionPointer retCFloat marshalledArguments)
        GrinForeignDouble ->
          (: []) . RuntimeLit . GrinLitInt DoubleRep . toInteger . castDoubleToWord64 . realToFrac
            <$> liftEvalIO (callFFI functionPointer retCDouble marshalledArguments)
        GrinForeignAddr ->
          (: []) . RuntimeAddress <$> liftEvalIO (callFFI functionPointer retPtr marshalledArguments)
        GrinForeignClosure -> throwInterpret InterpretForeignCallbackUnsupported
        GrinForeignHeapObject -> throwInterpret (InterpretForeignHeapObjectUnsupported symbol)
        GrinForeignVoid -> do
          liftEvalIO (callFFI functionPointer retVoid marshalledArguments)
          pure []
  where
    symbol = grinForeignCallSymbol foreignCall

-- | The stream a standard descriptor of the program names.
standardStream :: ProgramStreams -> Integer -> Maybe Handle
standardStream streams descriptor =
  case descriptor of
    0 -> Just (programStdin streams)
    1 -> Just (programStdout streams)
    2 -> Just (programStderr streams)
    _ -> Nothing

-- | The mode a standard descriptor of the program was opened with.
standardDescriptorMode :: Integer -> Maybe IOMode
standardDescriptorMode descriptor =
  case descriptor of
    0 -> Just ReadMode
    1 -> Just WriteMode
    2 -> Just WriteMode
    _ -> Nothing

-- | The error a call that was handed a descriptor the process does not have
-- reports, in the two shapes the runtime ABI has for an error.
badDescriptorErrno :: Integer
badDescriptorErrno = 9

badDescriptorResult :: Integer
badDescriptorResult = negate badDescriptorErrno - 1

-- | The number an open request gives an 'IOMode', which is what
-- @aihc_io_descriptor_mode@ answers with.
ioModeNumber :: IOMode -> Int
ioModeNumber mode =
  case mode of
    ReadMode -> 0
    WriteMode -> 1
    AppendMode -> 2
    ReadWriteMode -> 3

hostIOMode :: Integer -> IOMode
hostIOMode mode =
  case mode of
    0 -> ReadMode
    1 -> WriteMode
    2 -> AppendMode
    _ -> ReadWriteMode

expectIOHandle :: Text -> RuntimeValue -> EvalM GrinIOHandle
expectIOHandle symbol value =
  case value of
    RuntimeIOHandle handle -> pure handle
    _ -> throwInterpret (InterpretForeignTypeError symbol value)

expectAddress :: Text -> RuntimeValue -> EvalM (Ptr ())
expectAddress symbol value =
  case value of
    RuntimeAddress address -> pure address
    _ -> throwInterpret (InterpretForeignTypeError symbol value)

checkedAddressRange :: Text -> Integer -> Integer -> EvalM (Int, Int)
checkedAddressRange symbol offset byteCount =
  if offset < 0 || byteCount < 0 || offset > intLimit || byteCount > intLimit - offset
    then throwInterpret (InterpretInvalidByteArrayRange symbol offset byteCount 0)
    else pure (fromInteger offset, fromInteger byteCount)
  where
    intLimit = toInteger (maxBound :: Int)

indexAddressPrimitive :: Text -> Int -> (Ptr () -> Int -> IO Integer) -> RuntimeValue -> RuntimeValue -> EvalM Integer
indexAddressPrimitive symbol elementSize = readAddressPrimitive symbol elementSize elementSize

-- | Read one element at a scaled index. Literal addresses stay bounds
-- checked, counting the NUL terminator that native code stores after the
-- bytes of the literal. Runtime addresses trust the program in the same way
-- as native code.
readAddressPrimitive :: Text -> Int -> Int -> (Ptr () -> Int -> IO Integer) -> RuntimeValue -> RuntimeValue -> EvalM Integer
readAddressPrimitive symbol stride elementSize readElement address indexValue = do
  index <- expectIntPrimitiveArgument symbol indexValue
  (byteOffset, _) <- checkedAddressRange symbol (index * toInteger stride) (toInteger elementSize)
  case address of
    RuntimeLit (GrinLitAddr bytes)
      | byteOffset + elementSize <= BS.length bytes + 1 ->
          liftEvalIO (BS.useAsCString bytes (\pointer -> readElement (castPtr pointer) byteOffset))
      | otherwise ->
          throwInterpret (InterpretInvalidByteArrayRange symbol (toInteger byteOffset) (toInteger elementSize) (BS.length bytes + 1))
    RuntimeAddress pointer -> liftEvalIO (readElement pointer byteOffset)
    other -> throwInterpret (InterpretPrimitiveTypeError symbol other)

writeAddressPrimitive :: Text -> Int -> GrinRep -> (Ptr () -> Int -> Integer -> IO ()) -> RuntimeValue -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
writeAddressPrimitive symbol stride valueRep writeElement address indexValue value = do
  index <- expectIntPrimitiveArgument symbol indexValue
  element <- expectRuntimeRepPrimitiveArgument symbol valueRep value
  pointer <- expectAddress symbol address
  liftEvalIO (writeElement pointer (fromInteger (index * toInteger stride)) element)
  pure []

addressPlus :: Text -> RuntimeValue -> Integer -> EvalM RuntimeValue
addressPlus symbol address byteOffset =
  case address of
    RuntimeAddress pointer -> pure (RuntimeAddress (pointer `plusPtr` fromInteger byteOffset))
    RuntimeLit (GrinLitAddr bytes)
      | byteOffset >= 0 && byteOffset <= toInteger (BS.length bytes) ->
          pure (RuntimeLit (GrinLitAddr (BS.drop (fromInteger byteOffset) bytes)))
      | otherwise ->
          throwInterpret (InterpretInvalidByteArrayRange symbol byteOffset 0 (BS.length bytes))
    other -> throwInterpret (InterpretForeignTypeError symbol other)

evalAddressComparison :: Text -> (Integer -> Integer -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalAddressComparison symbol comparison left right =
  case (left, right) of
    (RuntimeLit (GrinLitAddr leftBytes), RuntimeLit (GrinLitAddr rightBytes)) ->
      -- Literal addresses have no runtime location. Their bytes give a
      -- consistent order for the comparison.
      pure [intRuntimeValue (if comparison 0 (compareOrdinal (compare rightBytes leftBytes)) then 1 else 0)]
    _ -> do
      leftPointer <- expectAddress symbol left
      rightPointer <- expectAddress symbol right
      pure [intRuntimeValue (if comparison (addressOrdinal leftPointer) (addressOrdinal rightPointer) then 1 else 0)]

addressOrdinal :: Ptr () -> Integer
addressOrdinal pointer =
  case ptrToIntPtr pointer of
    IntPtr value -> toInteger value

compareOrdinal :: Ordering -> Integer
compareOrdinal ordering =
  case ordering of
    LT -> -1
    EQ -> 0
    GT -> 1

-- | The comparisons of the 8-bit, 16-bit and 32-bit words and integers,
-- with the representation of their operands. A sized integer literal keeps
-- its sign, thus the same comparison applies to words and integers.
sizedWordComparison :: Text -> Maybe (GrinRep, Integer -> Integer -> Bool)
sizedWordComparison name = do
  (prefix, width) <- Just (T.splitAt 2 name)
  rep <-
    lookup
      width
      [ ("Word8#", Word8Rep),
        ("Word16#", Word16Rep),
        ("Word32#", Word32Rep),
        ("Int8#", Int8Rep),
        ("Int16#", Int16Rep),
        ("Int32#", Int32Rep)
      ]
  comparison <- lookup prefix [("eq", (==)), ("ne", (/=)), ("lt", (<)), ("le", (<=)), ("gt", (>)), ("ge", (>=))]
  Just (rep, comparison)

evalSizedWordComparison :: Text -> GrinRep -> (Integer -> Integer -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedWordComparison name rep comparison left right = do
  leftWord <- expectRuntimeRepPrimitiveArgument name rep left
  rightWord <- expectRuntimeRepPrimitiveArgument name rep right
  pure [intRuntimeValue (if comparison leftWord rightWord then 1 else 0)]

-- | The complement of a sized word. The result keeps only the bits of its
-- width.
evalSizedWordNot :: Text -> GrinRep -> Int -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedWordNot name rep bits value = do
  word <- expectRuntimeRepPrimitiveArgument name rep value
  pure [RuntimeLit (GrinLitInt rep (word `xor` (shiftL 1 bits - 1)))]

-- | A comparison of two 'Int64#' values. The result is an 'Int#'.
evalInt64Comparison :: Text -> (Integer -> Integer -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalInt64Comparison name comparison left right = do
  leftInt <- expectRuntimeRepPrimitiveArgument name Int64Rep left
  rightInt <- expectRuntimeRepPrimitiveArgument name Int64Rep right
  pure [intRuntimeValue (if comparison leftInt rightInt then 1 else 0)]

-- | A shift of an 'Int64#' by an 'Int#'. The result wraps to 64 bits.
evalInt64Shift :: Text -> (Integer -> Int -> Integer) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalInt64Shift name operation value amount = do
  int <- expectRuntimeRepPrimitiveArgument name Int64Rep value
  shiftAmount <- expectIntPrimitiveArgument name amount
  pure [RuntimeLit (GrinLitInt Int64Rep (normalizeInt (operation int (fromInteger shiftAmount))))]

evalWord64Comparison :: Text -> (Integer -> Integer -> Bool) -> RuntimeValue -> RuntimeValue -> EvalM [RuntimeValue]
evalWord64Comparison name comparison left right = do
  leftWord <- expectRuntimeRepPrimitiveArgument name Word64Rep left
  rightWord <- expectRuntimeRepPrimitiveArgument name Word64Rep right
  pure [intRuntimeValue (if comparison leftWord rightWord then 1 else 0)]

-- | Give the bits of a narrow value a new sign. The result is signed when
-- the flag is 'True'.
evalSizedSignCast :: Text -> GrinRep -> GrinRep -> Int -> Bool -> RuntimeValue -> EvalM [RuntimeValue]
evalSizedSignCast name fromRep toRep bits toSigned value = do
  input <- expectRuntimeRepPrimitiveArgument name fromRep value
  let modulus = shiftL 1 bits
      low = input .&. (modulus - 1)
      result = if toSigned && low >= shiftL 1 (bits - 1) then low - modulus else low
  pure [RuntimeLit (GrinLitInt toRep result)]

evalWordNarrow :: Text -> GrinRep -> Integer -> RuntimeValue -> EvalM [RuntimeValue]
evalWordNarrow name resultRep mask value = do
  word <- expectWordPrimitiveArgument name value
  pure [RuntimeLit (GrinLitInt resultRep (word .&. mask))]

readAddressWord8 :: Ptr () -> Int -> IO Integer
readAddressWord8 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Word8)

readAddressWord16 :: Ptr () -> Int -> IO Integer
readAddressWord16 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Word16)

writeAddressWord8 :: Ptr () -> Int -> Integer -> IO ()
writeAddressWord8 pointer offset value = pokeByteOff pointer offset (fromInteger value :: Word8)

writeAddressWord16 :: Ptr () -> Int -> Integer -> IO ()
writeAddressWord16 pointer offset value = pokeByteOff pointer offset (fromInteger value :: Word16)

writeAddressWord32 :: Ptr () -> Int -> Integer -> IO ()
writeAddressWord32 pointer offset value = pokeByteOff pointer offset (fromInteger value :: Word32)

writeAddressWord64 :: Ptr () -> Int -> Integer -> IO ()
writeAddressWord64 pointer offset value = pokeByteOff pointer offset (fromInteger value :: Word64)

readAddressWord32 :: Ptr () -> Int -> IO Integer
readAddressWord32 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Word32)

readAddressInt8 :: Ptr () -> Int -> IO Integer
readAddressInt8 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Int8)

readAddressInt16 :: Ptr () -> Int -> IO Integer
readAddressInt16 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Int16)

readAddressInt32 :: Ptr () -> Int -> IO Integer
readAddressInt32 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Int32)

readAddressInt64 :: Ptr () -> Int -> IO Integer
readAddressInt64 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Int64)

readAddressWord64 :: Ptr () -> Int -> IO Integer
readAddressWord64 pointer offset = toInteger <$> (peekByteOff pointer offset :: IO Word64)

readAddressBytes :: Text -> Int -> RuntimeValue -> EvalM BS.ByteString
readAddressBytes symbol byteCount value =
  case value of
    RuntimeLit (GrinLitAddr bytes) ->
      liftEvalIO (withArray0 0 (BS.unpack bytes) (fmap BS.pack . peekArray byteCount))
    RuntimeAddress pointer -> liftEvalIO (BS.pack <$> peekArray byteCount (castPtr pointer))
    other -> throwInterpret (InterpretForeignTypeError symbol other)

completeIORequest :: GrinIORequest -> EvalM ()
completeIORequest (GrinIORequest reference) = do
  state <- liftEvalIO (readIORef reference)
  case state of
    GrinIOSubmitted operation -> do
      result <- performIOOperation operation
      liftEvalIO (writeIORef reference (GrinIOCompleted result))
    GrinIOCompleted {} -> pure ()
    GrinIOConsumed -> throwInterpret (InterpretPrimitiveTypeError "awaitIO#" (RuntimeIORequest (GrinIORequest reference)))

performIOOperation :: GrinIOOperation -> EvalM GrinIOResult
performIOOperation operation =
  case operation of
    GrinWaitUntil deadline -> do
      now <- liftEvalIO Host.getMonotonicTimeNSec
      when (deadline > now) (liftEvalIO (Host.threadDelay (fromIntegral ((deadline - now) `div` 1000 + 1))))
      pure (GrinIOInt 1)
    GrinWaitYield -> pure (GrinIOInt 1)
    -- The host handle buffers its output, so it is always ready for output.
    GrinWaitReady _ True _ -> pure (GrinIOInt 1)
    GrinWaitReady (GrinIOHandle _ handle) False milliseconds -> do
      result <- liftEvalIO (tryForeign (hWaitForInput handle milliseconds))
      pure $ case result of
        Right True -> GrinIOInt 1
        Right False -> GrinIOInt 0
        -- At the end of the input, a read gives zero bytes at once.
        Left exception | Just ioException <- fromException exception, isEOFError ioException -> GrinIOInt 1
        Left _ -> GrinIOInt (-6)
    GrinRead (GrinIOHandle _ handle) buffer offset byteCount -> do
      result <- liftEvalIO (tryForeign (BS.hGet handle byteCount))
      case result of
        Left _ -> pure (GrinIOInt (-6))
        Right input -> do
          liftEvalIO (pokeArray (castPtr (buffer `plusPtr` offset)) (BS.unpack input))
          pure (GrinIOInt (toInteger (BS.length input)))
    GrinWrite (GrinIOHandle _ handle) buffer offset byteCount -> do
      bytes <- liftEvalIO (BS.pack <$> peekArray byteCount (castPtr (buffer `plusPtr` offset)))
      result <- liftEvalIO (tryForeign (BS.hPut handle bytes >> hFlush handle))
      case result of
        Left _ -> pure (GrinIOInt (-6))
        Right () -> pure (GrinIOInt (toInteger byteCount))
    GrinOpen path modeNumber -> do
      result <- liftEvalIO (tryForeign (openBinaryFile (T.unpack path) (hostIOMode modeNumber)))
      pure
        ( GrinIOOpenResult
            ( case result of
                Left _ -> Left 5
                Right handle -> Right (GrinIOHandle 3 handle)
            )
        )

takeIOResult :: Text -> RuntimeValue -> EvalM RuntimeValue
takeIOResult symbol value =
  case value of
    RuntimeIORequest (GrinIORequest reference) -> do
      state <- liftEvalIO (readIORef reference)
      case state of
        GrinIOCompleted (GrinIOInt result) -> do
          liftEvalIO (writeIORef reference GrinIOConsumed)
          pure (RuntimeLit (GrinLitInt IntRep result))
        _ -> throwInterpret (InterpretForeignTypeError symbol value)
    _ -> throwInterpret (InterpretForeignTypeError symbol value)

takeOpenIOResult :: Text -> RuntimeValue -> EvalM RuntimeValue
takeOpenIOResult symbol value =
  case value of
    RuntimeIORequest (GrinIORequest reference) -> do
      state <- liftEvalIO (readIORef reference)
      case state of
        GrinIOCompleted (GrinIOOpenResult result) -> do
          liftEvalIO (writeIORef reference GrinIOConsumed)
          pure (either RuntimeIOError RuntimeIOHandle result)
        _ -> throwInterpret (InterpretForeignTypeError symbol value)
    _ -> throwInterpret (InterpretForeignTypeError symbol value)

completedOpenRequest :: Either Integer GrinIOHandle -> EvalM RuntimeValue
completedOpenRequest result =
  RuntimeIORequest . GrinIORequest
    <$> liftEvalIO (newIORef (GrinIOCompleted (GrinIOOpenResult result)))

marshalForeignArgument :: Text -> GrinForeignType -> RuntimeValue -> EvalM Arg
marshalForeignArgument symbol foreignType argument =
  case foreignType of
    GrinForeignInt -> integerArgument (argInt64 . fromInteger)
    GrinForeignInt8 -> integerArgument (argInt8 . fromInteger)
    GrinForeignInt16 -> integerArgument (argInt16 . fromInteger)
    GrinForeignInt32 -> integerArgument (argInt32 . fromInteger)
    GrinForeignInt64 -> integerArgument (argInt64 . fromInteger)
    GrinForeignWord -> integerArgument (argWord64 . fromInteger)
    GrinForeignWord8 -> integerArgument (argWord8 . fromInteger)
    GrinForeignWord16 -> integerArgument (argWord16 . fromInteger)
    GrinForeignWord32 -> integerArgument (argWord32 . fromInteger)
    GrinForeignWord64 -> integerArgument (argWord64 . fromInteger)
    GrinForeignFloat -> integerArgument (argCFloat . realToFrac . castWord32ToFloat . fromInteger)
    GrinForeignDouble -> integerArgument (argCDouble . realToFrac . castWord64ToDouble . fromInteger)
    GrinForeignAddr ->
      case argument of
        RuntimeLit (GrinLitAddr value) -> do
          pointer <- allocateOwnedBuffer (newArray0 0 (BS.unpack value))
          pure (argPtr pointer)
        RuntimeAddress pointer -> pure (argPtr pointer)
        other -> throwInterpret (InterpretForeignTypeError symbol other)
    GrinForeignClosure -> throwInterpret (InterpretForeignTypeError symbol argument)
    GrinForeignHeapObject -> throwInterpret (InterpretForeignHeapObjectUnsupported symbol)
    GrinForeignVoid -> throwInterpret (InterpretForeignTypeError symbol argument)
  where
    integerArgument make = make <$> expectForeignLiteral symbol (foreignTypeRuntimeRep foreignType) argument

-- | An integer literal of the runtime representation that the C ABI expects.
expectForeignLiteral :: Text -> GrinRep -> RuntimeValue -> EvalM Integer
expectForeignLiteral symbol expectedRep value =
  case value of
    RuntimeLit (GrinLitInt actualRep intValue) | actualRep == expectedRep -> pure intValue
    other -> throwInterpret (InterpretForeignTypeError symbol other)

lookupForeignFunction :: GrinForeignCall -> EvalM (FunPtr ())
lookupForeignFunction foreignCall = do
  lookupResults <- liftEvalIO (mapM (tryForeign . dlsym Default . T.unpack) (symbol : cFunction))
  case ([pointer | Right pointer <- lookupResults], lookupResults) of
    (pointer : _, _) -> pure pointer
    ([], results) ->
      throwInterpret
        (InterpretForeignLookupError symbol (T.intercalate " " [T.pack (displayException err) | Left err <- take 1 results]))
  where
    symbol = grinForeignCallSymbol foreignCall
    -- A whole program calls the C wrappers of the capi imports of aihc-base,
    -- which the interpreter does not link. The import of each function in
    -- this list has the C type of the function, so a direct call is correct.
    -- For all other wrappers, the C type is not known here.
    cFunction =
      case T.breakOnEnd "_c__" symbol of
        (prefix, function)
          | "aihc_capi_aihc_mbase_" `T.isPrefixOf` prefix,
            function `elem` ["dup", "dup2", "ftruncate", "isatty", "lseek"] ->
              [function]
        _ -> []

tryForeign :: IO value -> IO (Either SomeException value)
tryForeign = try

expectForeignInt :: Text -> RuntimeValue -> EvalM Integer
expectForeignInt symbol value =
  case value of
    RuntimeLit (GrinLitInt IntRep intValue) -> pure intValue
    other -> throwInterpret (InterpretForeignTypeError symbol other)

runIOValue :: RuntimeValue -> EvalM RuntimeValue
runIOValue action = do
  results <- applyValue action []
  case results of
    [ioResult] -> pure ioResult
    _ -> throwInterpret (InterpretResultArity 1 (length results))

inspectCaseValue :: RuntimeValue -> EvalM RuntimeValue
inspectCaseValue value =
  case value of
    RuntimeLocation location -> do
      cell <- readCell location
      case cell of
        HeapValue node@RuntimeNode {} -> pure node
        _ -> throwInterpret (InterpretNoMatchingAlternative value)
    _ -> pure value

matchAlt :: RuntimeValue -> RuntimeValue -> GrinAlt -> Maybe Env
matchAlt original inspected alt =
  case (grinAltCon alt, inspected) of
    (GrinDefaultAlt, _) ->
      Just (Map.fromList [(var, original) | var <- grinAltBinders alt])
    (GrinLitAlt expected, RuntimeLit actual)
      | expected == actual -> Just Map.empty
    (GrinDataAlt expected _, RuntimeNode (GrinConstructor actual 0) fields)
      | expected == actual,
        length fields == length (grinAltBinders alt) ->
          Just (Map.fromList (zip (grinAltBinders alt) fields))
    _ -> Nothing

expectSingle :: [RuntimeValue] -> EvalM RuntimeValue
expectSingle values =
  case values of
    [value] -> pure value
    _ -> throwInterpret (InterpretResultArity 1 (length values))

renderRawValueM :: RuntimeValue -> EvalM Text
renderRawValueM value = do
  exposed <- exposeWhnfValue value
  case exposed of
    RuntimeLit literal -> pure (renderLiteral literal)
    RuntimeAddress address -> pure (T.pack (show address))
    RuntimeArray {} -> pure "<array>"
    RuntimeIOHandle {} -> pure "<io-handle>"
    RuntimeByteArray {} -> pure "<byte-array>"
    RuntimeCompact {} -> pure "<compact>"
    RuntimeIOError {} -> pure "<io-error>"
    RuntimeIORequest {} -> pure "<io-request>"
    RuntimeMVar {} -> pure "<mvar>"
    RuntimeNode (GrinConstructor name 0) [char]
      | constructorDisplayName name == "C#" -> renderBoxedChar char
    RuntimeNode (GrinConstructor name 0) [] -> pure (constructorDisplayName name)
    RuntimeNode (GrinConstructor name 0) arguments
      | isTupleConstructor (constructorDisplayName name) (length arguments) -> do
          renderedArguments <- mapM renderRawArgument arguments
          pure ("(" <> T.intercalate "," renderedArguments <> ")")
    RuntimeNode (GrinConstructor name 0) arguments -> do
      renderedArguments <- mapM renderRawArgument arguments
      pure (T.unwords (constructorDisplayName name : renderedArguments))
    RuntimeNode GrinConstructor {} _ -> pure "<function>"
    RuntimeNode GrinClosure {} _ -> pure "<function>"
    RuntimeNode GrinThunk {} _ -> pure "<thunk>"
    RuntimeLocation location -> throwInterpret (InterpretInvalidLocation location)
    RuntimeMutVar {} -> pure "<mutvar>"
    RuntimeStableName {} -> pure "<stable-name>"
    RuntimePromptTag {} -> pure "<prompt-tag>"
    RuntimeContinuation {} -> pure "<continuation>"
    RuntimeStateToken -> pure "<state>"

renderRawArgument :: RuntimeValue -> EvalM Text
renderRawArgument value = do
  exposed <- exposeWhnfValue value
  rendered <- renderRawValueM exposed
  pure $
    case exposed of
      RuntimeNode (GrinConstructor name 0) arguments
        | isTupleConstructor (constructorDisplayName name) (length arguments) -> rendered
      RuntimeNode (GrinConstructor name 0) [_]
        | constructorDisplayName name == "C#" -> rendered
      RuntimeNode (GrinConstructor _ 0) (_ : _) -> "(" <> rendered <> ")"
      _ -> rendered

exposeWhnfValue :: RuntimeValue -> EvalM RuntimeValue
exposeWhnfValue value = do
  -- The evaluation consumes a reference, and the caller does not own one.
  duplicateValues [value]
  forced <- forceValue value
  keepPending forced
  case forced of
    RuntimeLocation _ -> fetchValue forced
    _ -> pure forced

renderLiteral :: GrinLiteral -> Text
renderLiteral literal =
  case literal of
    GrinLitInt _ value -> T.pack (show value)
    GrinLitChar _ value -> T.pack (show value) <> "#"
    GrinLitAddr value -> T.pack (show (map (Char.chr . fromIntegral) (BS.unpack value))) <> "#"

renderBoxedChar :: RuntimeValue -> EvalM Text
renderBoxedChar value = do
  forced <- forceValue value
  case forced of
    RuntimeLit (GrinLitChar _ charValue) -> pure (T.pack (show charValue))
    other -> throwInterpret (InterpretPrimitiveTypeError "C#" other)

-- | Whether a constructor prints as a tuple. A boxed tuple carries its source
-- spelling and an unboxed one the name of its type constructor.
isTupleConstructor :: Text -> Int -> Bool
isTupleConstructor name arity =
  arity >= 2
    && ( name == "(" <> T.replicate (arity - 1) "," <> ")"
           || name == "Tuple" <> T.pack (show arity) <> "#"
       )

-- | The name to show for one constructor. A tag names its package and its
-- module, and neither belongs in a printed value.
constructorDisplayName :: Text -> Text
constructorDisplayName name = maybe name snd (grinNameScope name)

-- | The reference counts of a run. Only 'interpretRefCounted' has them.
data RefCounts = RefCounts
  { refTable :: !(IntMap RefSlot),
    -- | A cell below this number is static. It has no count, and it lives to
    -- the end of the run.
    refStaticLimit :: !Int,
    refCounters :: !(IntMap Int),
    refLiveObjects :: !Int,
    refLiveWords :: !Int,
    refPeakObjects :: !Int,
    refPeakWords :: !Int,
    -- | The references that the rendering of the result made.
    refPending :: ![RuntimeValue]
  }

data RefSlot
  = RefSlot
      { slotCount :: !Int,
        -- | Whether the object can be in a cycle, as the allocation saw it.
        slotCyclic :: !Bool,
        slotWords :: !Int,
        -- | Whether the count is the shared count of a group. The count does
        -- not include the references inside the group, also when the group
        -- has one member.
        slotGroup :: !Bool,
        -- | The object, or each member of a group with one shared count.
        slotObjects :: ![RuntimeValue]
      }
  | -- | A member of the group whose count is at the given number.
    RefMember !Int

data RefCounter
  = AllocatedObjects
  | AllocatedWords
  | AllocatedThunks
  | AllocatedCyclic
  | AllocatedGroupMembers
  | FreedObjects
  | FreedWords
  | DupOperations
  | DropOperations
  | ChildDrops
  | StaticOperations
  | OpenedUnique
  | OpenedShared
  | EvaluatedValues
  | EvaluatedIndirections
  | EnteredUnique
  | EnteredShared
  | EnteredStatic
  | EnteredOnceShared
  | UpdatesOfUnique
  | CyclicDecrements
  deriving (Bounded, Enum, Eq, Show)

-- | The numbers of a run, in the order to print them.
newtype RefCountReport = RefCountReport [(Text, Int)]
  deriving (Eq, Show)

emptyRefCounts :: Int -> RefCounts
emptyRefCounts limit =
  RefCounts
    { refTable = IntMap.empty,
      refStaticLimit = limit,
      refCounters = IntMap.empty,
      refLiveObjects = 0,
      refLiveWords = 0,
      refPeakObjects = 0,
      refPeakWords = 0,
      refPending = []
    }

isRefCounted :: EvalM Bool
isRefCounted = maybe False (const True) <$> getsMachine machineRefCounts

whenRefCounted :: EvalM () -> EvalM ()
whenRefCounted action = isRefCounted >>= \counted -> when counted action

modifyRefCounts :: (RefCounts -> RefCounts) -> EvalM ()
modifyRefCounts change =
  modifyMachine $ \machine -> machine {machineRefCounts = change <$> machineRefCounts machine}

countEvent :: RefCounter -> Int -> EvalM ()
countEvent counter amount =
  modifyRefCounts $ \counts -> counts {refCounters = IntMap.insertWith (+) (fromEnum counter) amount (refCounters counts)}

keepPending :: RuntimeValue -> EvalM ()
keepPending value = modifyRefCounts $ \counts -> counts {refPending = value : refPending counts}

-- | The number of an object that can have a count.
objectNumber :: RuntimeValue -> Maybe Int
objectNumber value =
  case value of
    RuntimeLocation location -> Just location
    RuntimeMutVar (GrinMutVar number _) -> Just number
    RuntimeArray (GrinArray number _ _ _) -> Just number
    RuntimeByteArray array -> Just (grinByteArrayNumber array)
    RuntimeMVar number -> Just number
    RuntimeContinuation (GrinContinuation number _ _) -> Just number
    _ -> Nothing

-- | Find the count of a value: its own, or the one of its group. A value
-- without a count is static, a thread, or a new object of a primitive.
lookupSlot :: RuntimeValue -> EvalM (Maybe (Int, RefSlot))
lookupSlot value =
  case objectNumber value of
    Nothing -> pure Nothing
    Just number -> do
      table <- maybe IntMap.empty refTable <$> getsMachine machineRefCounts
      pure $ case IntMap.lookup number table of
        Just (RefMember leader) -> (,) leader <$> IntMap.lookup leader table
        Just slot -> Just (number, slot)
        Nothing -> Nothing

-- | Whether a value without a count can live forever: a static cell, a
-- thread, or a value that is not an object.
isImmortal :: RuntimeValue -> EvalM Bool
isImmortal value =
  case objectNumber value of
    Nothing -> pure True
    Just number -> do
      limit <- maybe 0 refStaticLimit <$> getsMachine machineRefCounts
      heap <- getsMachine machineHeap
      pure $
        number < limit || case (value, IntMap.lookup number heap) of
          (RuntimeLocation _, Just (HeapThread _)) -> True
          _ -> False

checkImmortal :: Text -> RuntimeValue -> EvalM ()
checkImmortal operation value = do
  immortal <- isImmortal value
  unless immortal $ throwInterpret (InterpretRefCountFreed operation (maybe 0 id (objectNumber value)))
  countEvent StaticOperations (maybe 0 (const 1) (objectNumber value))

writeSlot :: Int -> RefSlot -> EvalM ()
writeSlot number slot =
  modifyRefCounts $ \counts -> counts {refTable = IntMap.insert number slot (refTable counts)}

-- | Add one reference for each value. Several references to one object are
-- one operation. A run without counts does nothing.
duplicateValues :: [RuntimeValue] -> EvalM ()
duplicateValues values =
  whenRefCounted $
    mapM_ add (IntMap.elems (IntMap.fromListWith merge [(number, (value, 1 :: Int)) | value <- values, Just number <- [objectNumber value]]))
  where
    merge (value, left) (_, right) = (value, left + right)
    add (value, amount) = do
      slot <- lookupSlot value
      case slot of
        Just (number, entry) -> do
          countEvent DupOperations 1
          writeSlot number entry {slotCount = slotCount entry + amount}
        Nothing -> checkImmortal "dup" value

-- | Remove one reference for each value, and free each object that has no
-- reference left. A run without counts does nothing.
releaseValues :: [RuntimeValue] -> EvalM ()
releaseValues = releaseAs DropOperations

releaseAs :: RefCounter -> [RuntimeValue] -> EvalM ()
releaseAs counter values = whenRefCounted (go [(counter, value) | value <- values])
  where
    go [] = pure ()
    go ((kind, value) : rest) = do
      slot <- lookupSlot value
      case slot of
        Nothing -> checkImmortal "drop" value >> go rest
        Just (number, entry) -> do
          countEvent kind 1
          if slotCount entry > 1
            then do
              when (slotCyclic entry) (countEvent CyclicDecrements 1)
              writeSlot number entry {slotCount = slotCount entry - 1}
              go rest
            else do
              children <- slotChildren number entry
              forgetObject number entry
              go (map ((,) ChildDrops) children <> rest)

-- | The references that an object holds. A reference inside a group with one
-- count is not in the list.
slotChildren :: Int -> RefSlot -> EvalM [RuntimeValue]
slotChildren leader slot =
  case slot of
    RefMember _ -> pure []
    RefSlot {slotGroup = False, slotObjects = objects} -> concat <$> mapM objectChildren objects
    RefSlot {slotObjects = objects} -> do
      let members = Set.fromList (leader : [number | Just number <- map objectNumber objects])
          outside value = maybe True (`Set.notMember` members) (objectNumber value)
      filter outside . concat <$> mapM objectChildren objects

objectChildren :: RuntimeValue -> EvalM [RuntimeValue]
objectChildren value =
  case value of
    RuntimeLocation location -> do
      cell <- readCell location
      pure $ case cell of
        HeapSuspended _ fields -> fields
        HeapValue (RuntimeNode _ fields) -> fields
        HeapValue target -> [target]
        HeapRaised exception -> [exception]
        HeapBlackhole -> []
        HeapEntered -> []
        HeapThread _ -> []
    RuntimeMutVar (GrinMutVar _ reference) -> (: []) <$> liftEvalIO (readIORef reference)
    RuntimeArray (GrinArray _ reference _ _) -> liftEvalIO (readIORef reference)
    RuntimeMVar number -> do
      mvars <- getsMachine machineMVars
      pure $ case IntMap.lookup number mvars of
        Nothing -> []
        Just mvar ->
          Foldable.toList (grinMVarValue mvar)
            <> concat [stored : threadReferences thread | (stored, thread) <- Foldable.toList (grinMVarPutters mvar)]
            <> concat [threadReferences (resume RuntimeStateToken) | MVarValueWaiter resume <- Foldable.toList (grinMVarReaders mvar <> grinMVarTakers mvar)]
    RuntimeContinuation (GrinContinuation _ entries _) -> pure (concatMap entryReferences entries)
    _ -> pure []

threadReferences :: ThreadAction -> [RuntimeValue]
threadReferences (ThreadAction _ stack _) = concatMap entryReferences stack

entryReferences :: ControlEntry -> [RuntimeValue]
entryReferences entry =
  case entry of
    ControlFrame references -> references
    ControlCatch handler state _ -> handler : state
    ControlUpdate location _ -> [RuntimeLocation location]
    ControlPrompt {} -> []
    ControlResume {} -> []
    ControlMask {} -> []

-- | Take an object out of the heap. The caller owns its children after that.
forgetObject :: Int -> RefSlot -> EvalM ()
forgetObject number slot =
  case slot of
    RefMember _ -> pure ()
    RefSlot {slotWords = size, slotObjects = objects} -> do
      countEvent FreedObjects (length objects)
      countEvent FreedWords size
      let numbers = number : [member | Just member <- map objectNumber objects]
      modifyRefCounts $ \counts ->
        counts
          { refTable = foldr IntMap.delete (refTable counts) numbers,
            refLiveObjects = refLiveObjects counts - length objects,
            refLiveWords = refLiveWords counts - size
          }
      mapM_ clear objects
  where
    clear object =
      case object of
        RuntimeLocation location ->
          modifyMachine $ \machine -> machine {machineHeap = IntMap.delete location (machineHeap machine)}
        RuntimeMVar identifier ->
          modifyMachine $ \machine -> machine {machineMVars = IntMap.delete identifier (machineMVars machine)}
        RuntimeMutVar (GrinMutVar _ reference) -> liftEvalIO (writeIORef reference RuntimeStateToken)
        RuntimeArray (GrinArray _ reference _ _) -> liftEvalIO (writeIORef reference [])
        _ -> pure ()

-- | The size of an object in words: the header, the fields, and the owner
-- word of a thunk. The count itself is not included.
objectWords :: RuntimeValue -> EvalM Int
objectWords value =
  case value of
    RuntimeLocation location -> do
      cell <- readCell location
      pure $ case cell of
        HeapSuspended _ fields -> 2 + length fields
        HeapValue (RuntimeNode _ fields) -> 1 + length fields
        _ -> 2
    RuntimeByteArray array -> (\size -> 2 + (size + 7) `div` 8) <$> liftEvalIO (readIORef (grinByteArraySize array))
    RuntimeMutVar _ -> pure 2
    RuntimeMVar _ -> pure 4
    _ -> (1 +) . length <$> objectChildren value

isCyclicValue :: RuntimeValue -> EvalM Bool
isCyclicValue value = maybe False (slotCyclic . snd) <$> lookupSlot value

-- | Give a new object one reference. The object owns its children. A mutable
-- object can always be in a cycle, and an object with such a child too.
registerObject :: Bool -> RuntimeValue -> EvalM ()
registerObject mutable value = do
  cyclic <- if mutable then pure True else or <$> (mapM isCyclicValue =<< objectChildren value)
  registerObjects False 1 cyclic [value]

registerObjects :: Bool -> Int -> Bool -> [RuntimeValue] -> EvalM ()
registerObjects group amount cyclic objects = do
  size <- sum <$> mapM objectWords objects
  thunks <- length . filter id <$> mapM isThunk objects
  countEvent AllocatedObjects (length objects)
  countEvent AllocatedWords size
  countEvent AllocatedThunks thunks
  when cyclic (countEvent AllocatedCyclic (length objects))
  case [number | Just number <- map objectNumber objects] of
    [] -> pure ()
    leader : members -> do
      writeSlot leader (RefSlot amount cyclic size group objects)
      mapM_ (\member -> writeSlot member (RefMember leader)) members
  modifyRefCounts $ \counts ->
    let live = refLiveObjects counts + length objects
        liveWords = refLiveWords counts + size
     in counts
          { refLiveObjects = live,
            refLiveWords = liveWords,
            refPeakObjects = max live (refPeakObjects counts),
            refPeakWords = max liveWords (refPeakWords counts)
          }
  where
    isThunk object =
      case object of
        RuntimeLocation location -> do
          cell <- readCell location
          pure $ case cell of
            HeapSuspended {} -> True
            _ -> False
        _ -> pure False

-- | Register a @store-rec@. The body owns one reference to each member. A
-- group without a thunk never changes, so it has one count, and the count
-- does not include the references inside the group. A group with a thunk has
-- ordinary counts, and each member can be in a cycle.
registerGroup :: [(Int, RuntimeValue)] -> EvalM ()
registerGroup bindings
  | null inside = mapM_ (registerObject False . RuntimeLocation . fst) bindings
  | any (isThunkNode . snd) bindings = do
      mapM_ (\(location, _) -> registerObjects False (1 + length (filter (== location) inside)) True [RuntimeLocation location]) bindings
  | otherwise = do
      let outside = [field | field <- fields, maybe True (`Set.notMember` members) (objectNumber field)]
      cyclic <- or <$> mapM isCyclicValue outside
      countEvent AllocatedGroupMembers (length bindings)
      registerObjects True (length bindings) cyclic (map (RuntimeLocation . fst) bindings)
  where
    members = Set.fromList (map fst bindings)
    fields = concat [nodeFields | (_, RuntimeNode _ nodeFields) <- bindings]
    inside = [location | RuntimeLocation location <- fields, Set.member location members]
    isThunkNode node =
      case node of
        RuntimeNode (GrinThunk _) _ -> True
        _ -> False

-- | Consume a reference to an object, and own its children.
openObject :: RuntimeValue -> EvalM [RuntimeValue]
openObject value = do
  children <- objectChildren value
  openWith value children
  pure children

-- | Consume a reference to an object, and own the given children of it.
openWith :: RuntimeValue -> [RuntimeValue] -> EvalM ()
openWith value used = do
  slot <- lookupSlot value
  case slot of
    Just (number, entry@RefSlot {slotCount = 1, slotGroup = False}) -> do
      children <- slotChildren number entry
      countEvent OpenedUnique 1
      forgetObject number entry
      releaseAs ChildDrops (withoutValues used children)
    Just _ -> do
      countEvent OpenedShared 1
      duplicateValues used
      releaseValues [value]
    Nothing -> checkImmortal "open" value >> duplicateValues used

-- | The values without one occurrence of each given object.
withoutValues :: [RuntimeValue] -> [RuntimeValue] -> [RuntimeValue]
withoutValues used = go (IntMap.fromListWith (+) [(number, 1 :: Int) | Just number <- map objectNumber used])
  where
    go _ [] = []
    go counts (value : rest) =
      case objectNumber value of
        Nothing -> go counts rest
        Just number
          | IntMap.findWithDefault 0 number counts > 0 -> go (IntMap.adjust (subtract 1) number counts) rest
          | otherwise -> value : go counts rest

-- | Evaluate a cell and consume the reference to it. The continuation owns
-- the result. A unique thunk needs no update: nothing else can see its value.
forceCountedLocation :: Bool -> Int -> (RuntimeValue -> EvalM [RuntimeValue]) -> EvalM [RuntimeValue]
forceCountedLocation once location continue = do
  cell <- readCell location
  slot <- lookupSlot self
  let unique = isUnique slot
  case cell of
    HeapSuspended functionName fields
      | unique -> do
          countEvent EnteredUnique 1
          forget slot
          callScheduledFunction functionName fields single
      | once -> do
          countEvent EnteredOnceShared 1
          writeCell location HeapEntered
          releaseValues [self]
          callScheduledFunction functionName fields single
      | otherwise -> do
          countEvent (maybe EnteredStatic (const EnteredShared) slot) 1
          writeCell location HeapBlackhole
          pushControl (ControlUpdate location cell)
          callScheduledFunction functionName fields update
    HeapValue target@(RuntimeLocation _) -> do
      countEvent EvaluatedIndirections 1
      if unique
        then forget slot
        else duplicateValues [target] >> releaseValues [self]
      forceScheduledValue target continue
    HeapRaised exception -> do
      duplicateValues [exception]
      releaseValues [self]
      raiseScheduled exception
    HeapValue _ -> countEvent EvaluatedValues 1 >> continue self
    HeapThread _ -> continue self
    HeapBlackhole -> throwInterpret (InterpretBlackhole location)
    HeapEntered -> throwInterpret (InterpretSingleEntryReentered location)
  where
    self = RuntimeLocation location
    isUnique slot =
      case slot of
        Just (_, RefSlot {slotCount = 1, slotGroup = False}) -> True
        _ -> False
    forget = mapM_ (uncurry forgetObject)
    single values =
      case values of
        [value] -> finish value
        _ -> throwInterpret (InterpretInvalidThunkResult values)
    finish value = do
      evaluated <- isWhnfValue value
      if evaluated then continue value else forceScheduledValue value continue
    update values = do
      entry <- popControl
      case entry of
        Just (ControlUpdate updated _) | updated == location -> pure ()
        _ -> throwInterpret (InterpretControlStack "a thunk finished without its update entry on top")
      case values of
        [value] -> do
          slot <- lookupSlot self
          if isUnique slot
            then countEvent UpdatesOfUnique 1 >> forget slot
            else do
              writeCell location (HeapValue value)
              duplicateValues [value]
              releaseValues [self]
          finish value
        _ -> throwInterpret (InterpretInvalidThunkResult values)

-- | Whether a value is the 'openSeparator' and not an empty pointer slot of an
-- unboxed sum, which is a literal too.
isSeparator :: RuntimeValue -> Bool
isSeparator value =
  case value of
    RuntimeLit literal -> GrinLitValue literal == openSeparator
    _ -> False

-- | Run one primitive with reference counts. The pass gives the arguments
-- that each primitive consumes. All other arguments are borrowed.
evalRefCountedPrimitive :: Text -> [RuntimeValue] -> ScheduledContinuation -> EvalM [RuntimeValue]
evalRefCountedPrimitive name arguments continue
  | name == dupPrimitive = duplicateValues arguments >> continue []
  | name == dropPrimitive = releaseValues arguments >> continue []
  | name == openPrimitive,
    node : fields <- arguments =
      openWith node (takeWhile (not . isSeparator) fields) >> continue []
  | name == fetchPrimitive,
    [node] <- arguments =
      openObject node >>= continue
  | name `elem` ["raise#", "raiseIO#"],
    [exception] <- arguments =
      raiseScheduled exception
  | name `elem` ["fork#", "yield#", "awaitIO#", "newMVar#", "readMVar#", "takeMVar#", "putMVar#", "newPromptTag#", "prompt#", "aihcControl0#", "maskAsyncExceptions#", "maskUninterruptible#", "unmaskAsyncExceptions#", "killThread#", "aihcResume#"] =
      evalTransferPrimitive name arguments continue
  | name `elem` ["catch#", "runRW#", "keepAlive#", "seq#", "newDelayTVar#", "update"]
      || any (`T.isInfixOf` name) ["ompact", "stm", "TVar", "aihcWeak"] =
      throwInterpret (InterpretRefCountUnsupported name)
  | otherwise = do
      results <- case (name, arguments) of
        ("newMutVar#", _) -> do
          results <- evalPrimitive name arguments
          mapM_ (registerObject True) results
          pure results
        ("tryTakeMVar#", _) -> evalPrimitive name arguments
        ("tryPutMVar#", [_, value]) -> do
          results <- evalPrimitive name arguments
          when (results == [intRuntimeValue 0]) (releaseValues [value])
          pure results
        ("writeMutVar#", [container, _]) -> replacing container
        ("casMutVar#", [_, _, replacement]) -> comparing replacement
        _
          | name `elem` ["writeArray#", "writeSmallArray#"],
            array : _ <- arguments ->
              replacing array
          | name `elem` ["casArray#", "casSmallArray#"],
            [_, _, _, replacement] <- arguments ->
              comparing replacement
          | name `elem` boxedArrayCopyPrimitives,
            [_, _, target, _, _] <- arguments ->
              copying target
          | name == "shrinkSmallMutableArray#",
            target : _ <- arguments ->
              copying target
          | otherwise -> do
              results <- evalPrimitive name arguments
              mapM_ ownResult results
              pure results
      continue results
  where
    -- The object takes the reference of the new value and loses the old one.
    -- For an array, only the element that the index names can differ.
    replacing container = do
      before <- oldValue container
      results <- evalPrimitive name arguments
      releaseValues before
      pure results
    oldValue container =
      case (container, arguments) of
        (RuntimeArray array, [_, index, _]) -> do
          position <- expectIntPrimitiveArgument name index
          (: []) <$> readArrayElement name array position
        _ -> objectChildren container
    -- The caller expects a value that the cell holds, so a success replaces
    -- it.
    comparing replacement = do
      before <- case (arguments, reverse arguments) of
        ([RuntimeArray array, index, _, _], _) -> do
          position <- expectIntPrimitiveArgument name index
          (: []) <$> readArrayElement name array position
        (container : _, _) -> objectChildren container
        _ -> pure []
      results <- evalPrimitive name arguments
      case results of
        [status, value] -> do
          duplicateValues [value]
          releaseValues (if status == intRuntimeValue 0 then before else [replacement])
        _ -> pure ()
      pure results
    copying target = do
      before <- objectChildren target
      results <- evalPrimitive name arguments
      after <- objectChildren target
      duplicateValues (withoutValues before after)
      releaseValues (withoutValues after before)
      pure results

-- | Give the caller a reference to the result of a primitive. An object that
-- exists gets one more reference. A new object gets its first one, and it
-- gets references to its children, because the primitive borrowed them.
ownResult :: RuntimeValue -> EvalM ()
ownResult value = do
  slot <- lookupSlot value
  immortal <- isImmortal value
  case slot of
    Just _ -> duplicateValues [value]
    Nothing
      | immortal -> pure ()
      | otherwise -> do
          duplicateValues =<< objectChildren value
          registerObject (isMutable value) value
  where
    isMutable object =
      case object of
        RuntimeArray _ -> True
        RuntimeMutVar _ -> True
        _ -> False

-- | Check the heap at the end of a run, and give the numbers of the run.
--
-- The program holds no reference now, so the count of each object must be the
-- number of references from other objects, static cells, and suspended
-- threads. An object that these roots do not reach is a leak: a cycle, or an
-- object that a cycle holds.
refCountReport :: EvalM RefCountReport
refCountReport = do
  counts <- maybe (emptyRefCounts 0) id <$> getsMachine machineRefCounts
  static <- concat <$> mapM (objectChildren . RuntimeLocation) [0 .. refStaticLimit counts - 1]
  threads <- concatMap threadReferences <$> getsMachine machineRunQueue
  stack <- concatMap entryReferences <$> getsMachine machineControlStack
  let slots = [(number, slot) | (number, slot@RefSlot {}) <- IntMap.toList (refTable counts)]
      roots = static <> threads <> stack
      leaderOf value =
        objectNumber value >>= \number ->
          case IntMap.lookup number (refTable counts) of
            Just (RefMember leader) -> Just leader
            Just RefSlot {} -> Just number
            Nothing -> Nothing
  edges <- IntMap.fromList <$> mapM (\(number, slot) -> (,) number . mapMaybeValues leaderOf <$> slotChildren number slot) slots
  let rootNumbers = mapMaybeValues leaderOf roots
      incoming = IntMap.fromListWith (+) [(number, 1 :: Int) | number <- rootNumbers <> concat (IntMap.elems edges)]
      wrong = [number | (number, slot) <- slots, IntMap.findWithDefault 0 number incoming /= slotCount slot]
      reachable = reach edges Set.empty rootNumbers
      leaked = [slot | (number, slot) <- slots, Set.notMember number reachable]
      -- The members of the cycles, which a leak can only hold.
      cycles =
        [ slot
        | Graph.CyclicSCC members <- Graph.stronglyConnComp [(slot, number, IntMap.findWithDefault [] number edges) | (number, slot) <- slots, Set.notMember number reachable],
          slot <- members
        ]
      event :: RefCounter -> Int
      event counter = IntMap.findWithDefault 0 (fromEnum counter) (refCounters counts)
  pure $
    RefCountReport
      ( [(T.pack (show counter), event counter) | counter <- [minBound .. maxBound :: RefCounter]]
          <> [ ("PeakObjects", refPeakObjects counts),
               ("PeakWords", refPeakWords counts),
               ("FinalObjects", refLiveObjects counts),
               ("LeakedObjects", sum (map (length . slotObjects) leaked)),
               ("LeakedWords", sum (map slotWords leaked)),
               ("LeakedInCycles", length cycles),
               ("InCyclesWithoutBit", length (filter (not . slotCyclic) cycles)),
               ("WrongCounts", length wrong)
             ]
      )
  where
    mapMaybeValues function values = [result | Just result <- map function values]
    reach _ seen [] = seen
    reach edges seen (number : rest)
      | Set.member number seen = reach edges seen rest
      | otherwise = reach edges (Set.insert number seen) (IntMap.findWithDefault [] number edges <> rest)

throwInterpret :: InterpretError -> EvalM value
throwInterpret = throwE . EvalInterpret

liftEvalIO :: IO value -> EvalM value
liftEvalIO = lift . lift

getsMachine :: (Machine -> value) -> EvalM value
getsMachine = lift . gets

modifyMachine :: (Machine -> Machine) -> EvalM ()
modifyMachine = lift . modify'

expireTransactionTimers :: EvalM ()
expireTransactionTimers = do
  now <- liftEvalIO Host.getMonotonicTimeNSec
  timers <- lift (gets machineTimers)
  mapM_ (expire now) timers
  let pending = filter (\(deadline, _, _) -> deadline > now) timers
  lift $ modify' (\machine -> machine {machineTimers = pending})
  unless (length pending == length timers) (lift $ modify' (\machine -> machine {machineWaitingThreads = []}))
  where
    expire now (deadline, GrinMutVar _ reference, value) =
      when (deadline <= now) (liftEvalIO (writeIORef reference value))
