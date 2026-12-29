{-# LANGUAGE OverloadedStrings #-}

-- | Lower GC-GRIN to Lir.
--
-- Every GRIN function becomes a Lir function with the @aihc@ convention. The
-- first four parameters are the context of the running thread: the heap
-- pointer, the heap limit, the stack pointer, and the stack limit.
-- The stack chunk header gives the capability pointer before each C call.
-- A pointer representation becomes @ptr@, an
-- address becomes @ptr@, and every other scalar becomes @i64@. Floats travel
-- as their bit patterns, like in the native runtime ABI.
--
-- Control transfer is explicit: a CPS transfer is a @tailcall@, a runtime
-- helper is a @call@ of an extern C function, and dynamic entries go through
-- the @backend_entry@ field of an info table. That field has the signature
-- @(ptr, ptr, ptr, ptr, ptr, ptr, T...) -> ()@ with the context, the
-- object, the continuation, and the supplied values. The
-- runtime defines fixed helpers and common argument shapes. Other shapes
-- remain in the module.
--
-- The context lives in values, not in the capability. The capability holds a copy
-- only around a C call that can read or change it. See 'Context'.
module Aihc.Lir.Lower
  ( LowerError (..),
    LowerOptions (..),
    ModuleSettings (..),
    defaultModuleSettings,
    heapErasCArguments,
    runtimeLirUnit,
    runtimeShapeItems,
    LowerTarget (..),
    FrameWord (..),
    HostKind (..),
    UnitKind (..),
    posixTarget64,
    amd64Target,
    objectCArguments,
    appleArm64Target,
    wasip3Target,
    lowerEntry,
    lowerEntryFor,
    EntryCalls (..),
    indirectEntryItems,
    indirectEntryUnit,
    lowerModule,
    lowerModuleTo,
    LowerPartUses,
    partitionedModuleSize,
    lowerModulePartsTo,
    lowerPartitionable,
    lowerProgramWith,

    -- * Building blocks for harnesses
    LowerM,
    Typed (..),
    Context (..),
    contextOperands,
    freshContext,
    capabilityOperand,
    loadContext,
    storeContext,
    ContinuationSpec (..),
    runLower,
    lowerUnitItems,
    continuationInfoItems,
    functionSymbol,
    threadDoneContinuation,
    allocateContinuation,
    constructorInfoSymbol,
    repType,
    beginBlock,
    emit,
    terminate,
    fresh,
    finishFunction,
    requireExtern,
    requireExternData,
    requireHelper,
    Helper (..),
    helperSymbol,
    runtimeCallSignature,
    loadSlot,
    storeSlot,
  )
where

import Aihc.Fc.Fold (isCheapPrimitive)
import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Cps (ContinuationFrameKind (..), Enumeration (..), SlotClass (..), continuationFrameKindCode)
import Aihc.Grin.Gc (GcGrinProgram, entryGcProgram, gcContinuationFrames, gcContinuationFunctions, gcEnumeration, gcFunctionContinuations, gcGrinProgram, gcThunkLayout, gcUpdatingThunks, nodeWords, thunkOwnerWords, ThunkLayout (..))
import Aihc.Grin.Primitive (uncheckedByteArrayPrimitive, uncheckedByteArrayWords)
import Aihc.Grin.Srt
import Aihc.Grin.Syntax
import Aihc.Lir.Inline (mergeTailCallees)
import Aihc.Lir.Resolve (mergeDeclarations, renderLoadError)
import Aihc.Lir.Simplify (eliminateRedundantBlockParameters, simplifyFunction)
import Aihc.Lir.Syntax
import Aihc.Native
  ( NativeCpsCall (..),
    NativeCpsTransfer (..),
    NativeRuntimeCall (..),
    buildAddrLiteralPool,
    executableEntryName,
    nativeCpsPrimitiveCall,
    nativeRuntimePrimitiveCall,
    renderLinkedConstructorInfoSymbol,
    renderLinkedFunctionSymbol,
    renderLinkedGlobalSymbol,
    renderLinkedPartialConstructorInfoSymbol,
  )
import Aihc.Util.Occurrences qualified as Occurrences
import Control.Applicative ((<|>))
import Control.Monad (foldM, forM, forM_, mfilter, unless, void, when, zipWithM)
import Control.Monad.ST (ST)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify', put, runStateT)
import Data.Bits (bit, countTrailingZeros, popCount, shiftR, xor, (.&.))
import Data.ByteString qualified as BS
import Data.Char (isDigit, ord)
import Data.Foldable (for_)
import Data.Functor.Const (Const (..))
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Monoid (Sum (..))
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array qualified as TA
import Data.Text.Encoding qualified as TE
import Data.Text.Internal qualified as TI
import Data.Word (Word64, Word8)

data LowerError
  = LowerMissingFunction !FunctionName
  | LowerUnsupportedExpression !Text
  | LowerUnsupportedValue !Text
  | LowerUnsupportedRuntimeRep !GrinRep
  | LowerUnsupportedPrimitive !Text
  | LowerCpsError !Text
  deriving (Eq, Show)

data UnitKind
  = -- | A library module.
    LibraryUnit
  | -- | The executable entry unit with @main@.
    ExecutableUnit
  deriving (Eq, Show)

-- | The host that starts the program and owns the IO loop.
data HostKind
  = -- | A POSIX process. The entry unit defines @main@.
    PosixHost
  | -- | A WASI P3 component. The entry unit exports the start and resume
    -- functions that the P3 driver calls.
    Wasip3Host
  deriving (Eq, Show)

-- | The properties of the target that the lowering depends on. Heap slots
-- are 8 bytes on every target; the word size decides the layout of the
-- info tables, the static reference tables, and the resume records.
data LowerTarget = LowerTarget
  { lowerWordSize :: !Int,
    lowerHost :: !HostKind,
    -- | Apple ARM64 packs narrow C stack arguments without integer promotion.
    lowerPackedCStack :: !Bool,
    -- | Each pointer to a saturated constructor, a function closure, or a
    -- partial application has a tag in its low three bits. See
    -- 'constructorPointerTag' and 'closurePointerTag', and "Pointer tags" in
    -- docs/native-runtime-objects.md.
    lowerPointerTags :: !Bool,
    -- | The bytes of the pad before each static object. The symbol of the
    -- object names the pad, so each use of the symbol adds this number. A
    -- Mach-O linker can divide a section at the address of a symbol. The
    -- symbol has the pointer tag, and an address in the header would divide
    -- the relocated word of the header.
    lowerStaticPad :: !Integer,
    -- | What the first word of a stack frame is.
    lowerFrameWord :: !FrameWord,
    -- | The types of the values that fill the argument registers of the
    -- @aihc@ convention after the context and a frame. With 'FrameWordCode',
    -- the code of a forward frame has these parameters, so it keeps values of
    -- each shape. A value after them is in the C stack, and the code does not
    -- touch it.
    lowerForwardedValues :: ![Type]
  }
  deriving (Eq, Show)

-- | The first word of a stack frame. See "Stack frames" in docs/lir.md.
data FrameWord
  = -- | The address of the code of the frame. The offset of the info table is
    -- in the four bytes before the code. A return is one load and one jump.
    FrameWordCode
  | -- | The address of the info table, for a target that cannot have the offset
    -- before the code. A return loads the code from the table.
    FrameWordInfo
  deriving (Eq, Show)

-- | A 64-bit POSIX target with promoted narrow C arguments. This is the target
-- of the LLVM backend. LLVM can put data before a function, but its linker
-- stops with a segmentation fault when it divides a program with such data into
-- partitions. See 'Aihc.Native.llvmLtoPartitionArguments'. Thus the frames hold
-- the address of the info table.
posixTarget64 :: LowerTarget
posixTarget64 =
  LowerTarget
    { lowerWordSize = 8,
      lowerHost = PosixHost,
      lowerPackedCStack = False,
      lowerPointerTags = False,
      lowerStaticPad = 0,
      lowerFrameWord = FrameWordInfo,
      lowerForwardedValues = []
    }

-- | Linux AMD64 with the native backend.
amd64Target :: LowerTarget
amd64Target = posixTarget64 {lowerPointerTags = True, lowerFrameWord = FrameWordCode, lowerForwardedValues = replicate 9 I64}

-- | Apple ARM64 with the native backend.
appleArm64Target :: LowerTarget
appleArm64Target = posixTarget64 {lowerPackedCStack = True, lowerPointerTags = True, lowerStaticPad = 8, lowerFrameWord = FrameWordCode, lowerForwardedValues = replicate 20 I64}

-- | The 32-bit WASI P3 target.
wasip3Target :: LowerTarget
wasip3Target = LowerTarget {lowerWordSize = 4, lowerHost = Wasip3Host, lowerPackedCStack = False, lowerPointerTags = False, lowerStaticPad = 0, lowerFrameWord = FrameWordInfo, lowerForwardedValues = []}

data LowerOptions = LowerOptions
  { lowerUnitKind :: !UnitKind,
    -- | Export every function symbol and every constructor table. Test
    -- harnesses use the symbols.
    lowerExposeFunctions :: !Bool,
    lowerTarget :: !LowerTarget,
    -- | Check the index of every array primitive against the length, as
    -- GHC does under @-fcheck-prim-bounds@. Off, an access is an unchecked
    -- load or store, as in GHC by default.
    lowerCheckPrimBounds :: !Bool,
    -- | Count the heap objects that the code allocates, by info table, for
    -- the allocation profile of the runtime statistics. A library unit
    -- defines the counters and their names, and the executable entry
    -- registers them with the runtime. Only a whole program can ask for
    -- it, because the counters of two units would have the same symbols.
    lowerProfileAllocations :: !Bool,
    -- | Count the entries of each function, in one counter row for each
    -- capability. Each unit defines its own table, and its code registers
    -- the table with the runtime at the first count. See 'countTickyEntry'.
    lowerTicky :: !Bool,
    -- | Count the control-flow edges of the code, for @aihc fuzz@. The code
    -- counts at the entry of each function and at each alternative of a
    -- case with more than one alternative. See 'countFuzzEdge'.
    lowerFuzz :: !Bool,
    -- | Give each function a late cost centre: a descriptor with its name,
    -- which the function stores in the capability at its entry, after it
    -- stores its continuation. The info table of each function object also
    -- names the descriptor, so the cost-centre profiler of the runtime can
    -- name each continuation frame on the stack. A continuation counts as
    -- the function that it continues. The table of a saturated constructor
    -- names a descriptor with the name of the constructor, so the heap
    -- profile by info table can name constructor objects. The stores do
    -- not change the other code, so a unit with cost centres keeps the
    -- code of an optimized unit. Each unit holds its own descriptors, so
    -- the units do not need a whole-program build.
    lowerProfileCostCentres :: !Bool,
    -- | Give the unit a table of the source of each of its info tables,
    -- and put the address of the table in the registry section. The
    -- runtime reads the registry for 'GHC.InfoProv.whereFrom', the heap
    -- profile by info table, and the eventlog. The table does not change
    -- the code. See 'lowerInfoSources'.
    lowerInfoTableMap :: !Bool,
    -- | Copy small continuations into the functions that call them by
    -- tail calls. See 'copiedContinuations'. The copies make the code
    -- faster and larger.
    lowerCopyContinuations :: !Bool,
    -- | Copy the fast paths of an evaluation into each force site: the walk
    -- through indirections and evaluated thunks, and the direct entry of a
    -- thunk that no thread claimed. Off, a force site only tests whether
    -- the object is a value, and the force helper does the rest. See
    -- 'compileIfWhnfWith' and 'compileForce'. The copies make the code
    -- faster and larger, and they make the native stage slower.
    lowerInlineForce :: !Bool,
    -- | Give each heap object one more word after its other words: the era
    -- of its allocation, for the heap census by era. A build with
    -- @--profile@ asks for it in each unit and in the runtime, because the
    -- runtime reads the size of each object. See 'storeEra' and
    -- docs/aihc-manual/src/developers/heap-eras.md.
    lowerHeapEras :: !Bool,
    -- | Run the Lir simplifier on each function. See
    -- 'Aihc.Lir.Simplify.simplifyFunction'. Its passes make the code
    -- faster and smaller. No later step needs them. A build at @-O0@ does
    -- not ask for them, because they are about a fifth of the time of the
    -- lowering.
    lowerSimplify :: !Bool
  }
  deriving (Eq, Show)

-- | What a build asks of the lowering of a module.
data ModuleSettings = ModuleSettings
  { -- | See 'lowerCheckPrimBounds'.
    moduleCheckPrimBounds :: !Bool,
    -- | See 'lowerProfileAllocations'.
    moduleProfileAllocations :: !Bool,
    -- | See 'lowerTicky'.
    moduleTicky :: !Bool,
    -- | See 'lowerProfileCostCentres'.
    moduleProfileCostCentres :: !Bool,
    -- | See 'lowerInfoTableMap'.
    moduleInfoTableMap :: !Bool,
    -- | See 'lowerCopyContinuations'.
    moduleCopyContinuations :: !Bool,
    -- | See 'lowerInlineForce'.
    moduleInlineForce :: !Bool,
    -- | Give each private function a named symbol in the object, so that a
    -- profiler such as @perf@ can name it. The lowering does not read this
    -- setting. The object writers read it.
    moduleDebugSymbols :: !Bool,
    -- | See 'lowerHeapEras'.
    moduleHeapEras :: !Bool,
    -- | See 'lowerSimplify'.
    moduleSimplify :: !Bool,
    -- | See 'lowerFuzz'.
    moduleFuzz :: !Bool
  }
  deriving (Eq, Show)

-- | No bounds checks, no profile, copies of continuations and of the fast
-- paths of evaluation, the Lir simplifier, and no debug symbols.
defaultModuleSettings :: ModuleSettings
defaultModuleSettings = ModuleSettings {moduleCheckPrimBounds = False, moduleProfileAllocations = False, moduleTicky = False, moduleProfileCostCentres = False, moduleInfoTableMap = False, moduleCopyContinuations = True, moduleInlineForce = True, moduleDebugSymbols = False, moduleHeapEras = False, moduleSimplify = True, moduleFuzz = False}

libraryOptions :: LowerTarget -> ModuleSettings -> LowerOptions
libraryOptions target settings =
  LowerOptions
    { lowerUnitKind = LibraryUnit,
      lowerExposeFunctions = False,
      lowerTarget = target,
      lowerCheckPrimBounds = moduleCheckPrimBounds settings,
      lowerProfileAllocations = moduleProfileAllocations settings,
      lowerTicky = moduleTicky settings,
      lowerFuzz = moduleFuzz settings,
      lowerProfileCostCentres = moduleProfileCostCentres settings,
      lowerInfoTableMap = moduleInfoTableMap settings,
      lowerCopyContinuations = moduleCopyContinuations settings,
      lowerInlineForce = moduleInlineForce settings,
      lowerHeapEras = moduleHeapEras settings,
      lowerSimplify = moduleSimplify settings
    }

-- | Lower one library module with the settings of the build.
lowerModule :: LowerTarget -> ModuleSettings -> GcGrinProgram -> Either LowerError Module
lowerModule target settings =
  lowerProgramWith (libraryOptions target settings)

-- | Lower the fixed executable entry unit. With the flag, @main@ starts
-- the cost-centre profiler of the runtime. The entry has no allocation
-- counters: each unit with counters registers its own table. The list
-- holds the default RTS options of the executable,
-- one option in each element. The @main@ of a POSIX host gives them to the
-- runtime before the arguments. The WASI P3 entry does not use them: its
-- driver gives the arguments to the runtime before the entry starts.
-- The entry has no functions and allocates no heap object, so it needs no
-- era words. See 'lowerHeapEras'.
lowerEntry :: LowerTarget -> Bool -> [Text] -> Either LowerError Module
lowerEntry = lowerEntryFor IndirectEntries

-- | How the runtime enters the thunks and the closures of a program.
data EntryCalls
  = -- | The program defines the entry functions. See
    -- 'Aihc.Grin.Enumerate.enumerateEvalApply'.
    DirectEntries
  | -- | The entry unit defines the entry functions. They read the entry of
    -- the object from its info table.
    IndirectEntries
  deriving (Eq, Show)

lowerEntryFor :: EntryCalls -> LowerTarget -> Bool -> [Text] -> Either LowerError Module
lowerEntryFor calls target profileCostCentres runtimeOptions = do
  gcProgram <- either (Left . LowerCpsError . T.pack . show) Right entryGcProgram
  lowerProgramWithEntry calls LowerOptions {lowerUnitKind = ExecutableUnit, lowerExposeFunctions = False, lowerTarget = target, lowerCheckPrimBounds = False, lowerProfileAllocations = False, lowerTicky = False, lowerFuzz = False, lowerProfileCostCentres = profileCostCentres, lowerInfoTableMap = False, lowerCopyContinuations = False, lowerInlineForce = True, lowerHeapEras = False, lowerSimplify = True} runtimeOptions gcProgram

lowerProgramWith :: LowerOptions -> GcGrinProgram -> Either LowerError Module
lowerProgramWith options = lowerProgramWithEntry IndirectEntries options []

-- | 'lowerProgramWith' with the default RTS options of an executable unit.
lowerProgramWithEntry :: EntryCalls -> LowerOptions -> [Text] -> GcGrinProgram -> Either LowerError Module
lowerProgramWithEntry calls options runtimeOptions gcProgram =
  Module . snd <$> runLower options gcProgram (lowerProgramItems calls options runtimeOptions gcProgram)

-- | Supply each complete item to the consumer before conversion proceeds.
lowerModuleTo :: (Monad m) => LowerTarget -> ModuleSettings -> (Map Symbol Signature -> Item -> m ()) -> GcGrinProgram -> m (Either LowerError ())
lowerModuleTo target settings output gcProgram =
  fmap (const ()) <$> consumeActions True env output (initialLowerState options env gcProgram) (lowerUnitActions env (gcGrinProgram gcProgram))
  where
    options = libraryOptions target settings
    env = lowerEnvironment options gcProgram

-- | Run the actions in order, and give each item to the consumer when its
-- action ends. Then generate the helpers that the actions need, and give
-- the extern declarations. The result is the final state. The flag is false
-- for a part of a module, which only records the helpers that it needs. See
-- 'lowerModulePartsTo'.
consumeActions :: (Monad m) => Bool -> LowerEnv -> (Map Symbol Signature -> Item -> m ()) -> LowerState -> [LowerM ()] -> m (Either LowerError LowerState)
consumeActions helpers env output = consume Set.empty
  where
    consume done state actions = case actions of
      action : rest -> case runStateT action state of
        Left err -> pure (Left err)
        Right ((), next) -> do
          mapM_ (output (unitCallSignatures (stateUnit next))) (reverse (stateItemsRev next))
          consume done next {stateItemsRev = []} rest
      [] ->
        let pending = if helpers then unitHelpers (stateUnit state) `Set.difference` done else Set.empty
         in if Set.null pending
              then mapM_ (output (unitCallSignatures (stateUnit state))) (externItems (stateUnit state)) >> pure (Right state)
              else consume (done <> pending) state (map (generateHelper env) (Set.toAscList pending))

-- | The items that the code of one part names and that the module emits one
-- time for all its parts: the static reference tables and the helpers. See
-- 'lowerModulePartsTo'.
data LowerPartUses = LowerPartUses !(Set Symbol) !(Set Helper)

-- | Whether 'lowerModulePartsTo' can lower a module with these settings.
-- The profiles, the ticky counters, and the info table map keep one table
-- for the whole unit, and each part would make its own table. Thus a unit
-- with one of them is lowered in one part.
lowerPartitionable :: ModuleSettings -> Bool
lowerPartitionable settings =
  not (moduleProfileAllocations settings || moduleTicky settings || moduleProfileCostCentres settings || moduleInfoTableMap settings)

-- | Lower one large module in parts that are independent of each other, thus
-- they can run at the same time. A module with less GRIN code than the given
-- size gives 'Nothing', and the consumer lowers it with 'lowerModuleTo'. See
-- 'partitionedModuleSize'.
--
-- The first list holds the parts. Each part has its own state. The first
-- part holds the static objects, the info tables, and the other items that
-- are not functions. It takes more time than each other part, so it starts
-- first. The function groups of the module go to the other parts in order.
-- See 'splitGroups'. Only the GRIN code sets the parts. Thus the parts, and
-- the object that a consumer makes from them, do not depend on the number
-- of capabilities that run them.
--
-- The second function lowers the static reference tables and the helpers. It
-- runs after all the parts, because it emits only the items that the parts
-- name.
--
-- A part names a function, a table, a helper, or a static object of another
-- part by its symbol. Two parts can make their own pointer bitmaps and
-- replay info tables with the same names. Thus the consumer must keep the
-- private symbols of each part apart, and must let a part name a private
-- symbol of another part. See
-- 'Aihc.Native.Object.mergeImages'.
lowerModulePartsTo :: (Monad m) => Int -> LowerTarget -> ModuleSettings -> GcGrinProgram -> Maybe ([(Map Symbol Signature -> Item -> m ()) -> m (Either LowerError LowerPartUses)], [LowerPartUses] -> (Map Symbol Signature -> Item -> m ()) -> m (Either LowerError ()))
lowerModulePartsTo leastSize target settings gcProgram
  -- The test reads only the program. The environment and the actions have a
  -- cost, and 'lowerModuleTo' makes them again for a small module.
  | sum (map (grinExprSizeOf . grinFunctionBody) (grinFunctions (gcGrinProgram gcProgram))) < leastSize = Nothing
  | otherwise = Just (map runPart ((unitChecks actions <> unitObjects actions <> unitLiterals actions) : splitGroups (unitGroups actions)), runTables)
  where
    options = libraryOptions target settings
    env = lowerEnvironment options gcProgram
    actions = unitActions env (gcGrinProgram gcProgram)
    initial = initialLowerState options env gcProgram
    runPart part output = fmap (partUses . stateUnit) <$> consumeActions False env output initial part
    partUses unit = LowerPartUses (unitSrtUses unit) (unitHelpers unit)
    runTables uses output =
      fmap (const ()) <$> consumeActions True env output initial {stateUnit = tablesUnit uses} [unitTables actions]
    tablesUnit uses =
      (stateUnit initial)
        { unitSrtUses = Set.unions [names | LowerPartUses names _ <- uses],
          unitHelpers = Set.unions [helpers | LowerPartUses _ helpers <- uses]
        }

-- | The least GRIN code of a module that is lowered in parts, as
-- 'grinExprSizeOf' counts it.
partitionedModuleSize :: Int
partitionedModuleSize = 32768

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
-- the same for almost each change of the module. It gives fewer than 32
-- parts.
splitGroups :: [Weighted] -> [[LowerM ()]]
splitGroups weighted = go 0 [] weighted
  where
    least = last (takeWhile (<= max 2048 (sum (map weightedSize weighted) `div` 16)) (iterate (* 2) 2048))
    go _ part [] = [reverse part | not (null part)]
    go size part (group : rest)
      | size' >= 2 * least || (size' >= least && endsPart (weightedName group)) = reverse part' : go 0 [] rest
      | otherwise = go size' part' rest
      where
        size' = size + weightedSize group
        part' = weightedAction group : part
    endsPart (Symbol name) = T.foldl' (\hash char -> (hash * 31 + ord char) `mod` 1000003) 7 name `mod` 32 == 0

lowerProgramItems :: EntryCalls -> LowerOptions -> [Text] -> GcGrinProgram -> LowerUnit -> LowerM ()
lowerProgramItems calls options runtimeOptions gcProgram env = do
  lowerUnitItems env
  when (lowerUnitKind options == ExecutableUnit) $ do
    when (calls == IndirectEntries) indirectEntryItems
    case lowerHost (lowerTarget options) of
      PosixHost -> lowerExecutableMain runtimeOptions gcProgram
      Wasip3Host -> lowerWasip3Entry gcProgram

-- Types

-- | The Lir type of one runtime representation.
repType :: GrinRep -> Type
repType runtimeRep =
  case runtimeRep of
    BoxedRep _ -> Ptr
    AddrRep -> Ptr
    _ -> I64

-- | An operand together with its Lir type.
data Typed = Typed
  { typedOperand :: !Operand,
    typedType :: !Type
  }
  deriving (Eq, Show)

-- Environment

-- | Which of the two info tables of one constructor an object uses. A
-- constructor that still wants arguments shares a single info table across
-- every stage and records how much it holds in the object itself, so the
-- number of arguments outstanding is not part of its identity here.
data ConstructorStage
  = SaturatedConstructor
  | PartialConstructor
  deriving (Eq, Ord, Show)

data RuntimeInfoKey
  = ConstructorRuntimeInfo !Text !ConstructorStage
  | ClosureRuntimeInfo !FunctionName ![GrinRep] ![[GrinRep]]
  | ThunkRuntimeInfo !FunctionName ![GrinRep]
  deriving (Eq, Ord, Show)

-- | The stage a node tag names. GRIN counts the arguments a constructor still
-- wants; zero of them means the constructor is finished.
constructorStage :: Int -> ConstructorStage
constructorStage remaining
  | remaining == 0 = SaturatedConstructor
  | otherwise = PartialConstructor

data RuntimeEnter = RuntimeEnter
  { enterTarget :: !Symbol,
    -- | The stored fields start after this many words of the payload: one
    -- for a thunk that has an owner word, and zero otherwise.
    enterStoredOffset :: !Int,
    enterStored :: ![Type],
    -- | The pointer tag of the object that the entry gets.
    enterObjectTag :: !Integer,
    enterSupplied :: ![Type],
    enterTargetParameters :: ![Type],
    enterTargetPositions :: !(Maybe ParameterPositions),
    -- | The target takes the object after the stored values: a thunk that
    -- updates itself.
    enterPassesObject :: !Bool,
    enterPassesContinuation :: !Bool,
    -- | The target loads its fields from the frame.
    enterDirect :: !Bool,
    -- | The stub goes directly before the target. The function group of the
    -- target emits it, and not the info table. Each part of a module makes
    -- this decision from the unit alone. See 'envEnterStubs'.
    enterPlaced :: !Bool
  }

data RuntimeInfo = RuntimeInfo
  { infoSymbol :: !Symbol,
    infoLinkage :: !Linkage,
    infoIdentity :: !DataField,
    infoFields :: ![GrinRep],
    -- | The slots of the object once it wants no more arguments: the stored
    -- fields, then each slot that an application can still supply. The
    -- pointer bitmap describes all of them, so the runtime finds the kind of
    -- an arriving slot in the table of the object that takes it, and the
    -- last stage needs no table of its own.
    infoLayout :: ![GrinRep],
    infoRemainingArity :: !Int,
    infoNext :: !(Maybe Symbol),
    -- | The word that the table has in place of an entry: the tag word of its
    -- objects. See 'headerTagWord'.
    infoDispatch :: !(Maybe Integer),
    infoEnter :: !(Maybe RuntimeEnter),
    infoFrameKind :: !(Maybe ContinuationFrameKind),
    infoObjectKind :: !Int,
    infoSrt :: !(Maybe Symbol),
    -- | The index of a constructor in its data declaration, and zero for
    -- every other object.
    infoConstructorIndex :: !Int,
    -- | The function or constructor whose cost centre the table names when
    -- the unit has cost centres. See 'lowerProfileCostCentres'.
    infoCostCentre :: !(Maybe FunctionName),
    -- | The source of the table, for the info table map. See
    -- 'lowerInfoTableMap'.
    infoSource :: !(Maybe InfoSource)
  }

-- | The source of an info table: the source binding or the constructor,
-- and the GRIN function of the code. CPS conversion makes a continuation
-- function for a binding, and the continuation has the binding as its
-- source. A constructor table has the constructor as both.
data InfoSource = InfoSource
  { sourceBinding :: !FunctionName,
    sourceLabel :: !FunctionName,
    -- | The location of the binding or the constructor in its source
    -- file, if the compiler knows it.
    sourceLocation :: !(Maybe GrinSourceLocation)
  }

-- | Function bodies are separate from the shared conversion metadata.
data LowerUnit = LowerUnit !LowerEnv !GrinProgram

data LowerEnv = LowerEnv
  { envOptions :: !LowerOptions,
    envFunctionSymbols :: !(Map FunctionName Symbol),
    envFunctionParameters :: !(Map FunctionName [Type]),
    -- | See 'privateParameterPositions'.
    envParameterPositions :: !(Map FunctionName ParameterPositions),
    envContinuationFunctions :: !(Set FunctionName),
    -- | The field count of each body that accepts a frame directly.
    envFrameEntries :: !(Map FunctionName Int),
    -- | The stored field count of each thunk body that takes its thunk
    -- directly.
    envThunkEntries :: !(Map FunctionName Int),
    -- | The entries of the thunks that update themselves, with the info
    -- table and the words of the thunk.
    envUpdatingThunks :: !(Map FunctionName (Symbol, Int)),
    -- | The entries of 'envUpdatingThunks' that do not use the pointer of
    -- their thunk. One evaluation at most enters such a thunk. No update
    -- frame names it, thus no thread claims it.
    envUnclaimedThunks :: !(Set FunctionName),
    -- | The static thunks of the unit. The symbol of such an object is an
    -- address without a pointer tag. The symbol of a static constructor can
    -- contain the tag.
    envStaticThunks :: !(Set Symbol),
    envThunkLayout :: !ThunkLayout,
    -- | The continuation parameter of each function that takes one.
    envFunctionContinuations :: !(Map FunctionName GrinVar),
    envForwardingFunctions :: !(Set FunctionName),
    -- | The functions that another unit calls directly. Their symbols are
    -- exported.
    envExportedFunctions :: !(Set FunctionName),
    -- | The functions that enter all thunks and closures of the program. A
    -- program with these functions has no indirect call of a thunk or of a
    -- closure.
    envEnumeration :: !(Maybe Enumeration),
    -- | The info tables of the thunks of a function, and of its closures
    -- that need the given number of argument groups.
    envTagInfos :: !(Map (FunctionName, Maybe Int) [Symbol]),
    -- | The tag word of each info table of the program, in a program with
    -- an enumeration. It is the header of a new object of the table. See
    -- 'headerTagWord'.
    envHeaderWords :: !(Map Symbol Integer),
    -- | The code of each frame whose entry is not a stub, by its info table.
    envFrameTargets :: !(Map Symbol Symbol),
    -- | The info tables of the tag words, in the order of their numbers.
    envNumberedInfos :: !(Map Integer Symbol),
    envInfoSymbols :: !(Map RuntimeInfoKey Symbol),
    -- | The index of each constructor that the unit names, also of a
    -- constructor of another unit.
    envConstructorIndices :: !(Map Text Int),
    envInfos :: ![RuntimeInfo],
    -- | The stub that goes directly before each function. A native backend
    -- then lets the stub run into the function. A function with more than
    -- one stub gets the first one here, and the info tables emit the
    -- others.
    envEnterStubs :: !(Map Symbol (Symbol, RuntimeEnter)),
    envStaticReferences :: !StaticReferences,
    envSrtSymbols :: !(Map FunctionName Symbol),
    envAddrLiterals :: !(Map BS.ByteString Symbol)
  }

-- | Shared functions that lowered code tail-calls.
data Helper
  = HelperEval
  | -- | The runtime takes an object that the code of an enumeration cannot
    -- finish: a claimed thunk, an interrupted evaluation, or any object when
    -- the thread must stop or its stack chunk is full.
    HelperEvalSlow
  | -- | The end of an evaluation of an object that is not a thunk of the
    -- program. See 'compileEvaluated'.
    HelperEvaluated
  | -- | Evaluation without an update frame, for a single-entry thunk.
    HelperEvalSingleEntry
  | -- | The update of a thunk with a value, for the continuation of its
    -- evaluation.
    HelperCpsUpdate
  | HelperResume
  | HelperExit
  | HelperCStringLength
  | HelperContinue ![Type]
  | -- | Apply one to 'grinApplyGroupLimit' argument groups to a function.
    -- Each argument says whether it is a root. See 'ApplyShape'.
    HelperApply ![ApplyShape]
  | -- | The code of the frame that an over-saturated application pushes: it
    -- applies the function that arrives to the argument groups the frame
    -- holds.
    HelperApplyFrame ![ApplyShape]
  | -- | Continue with one value that arrives as a raw slot: the runtime
    -- does not know whether it is a pointer, so the info table decides.
    HelperContinueSlot
  | HelperApplySlot
  | -- | Collect for a reservation of a function whose code before the
    -- reservation has no effect, then enter that function again with its
    -- relocated arguments. The arguments have the types of
    -- 'helperShape'. The replay info table that it takes says which
    -- arguments are roots. See 'Replay'.
    HelperCollectReplay ![Type]
  | -- | Enter a function with the arguments in the replay slots of the
    -- capability. The collection helper goes there after a collection. The
    -- runtime Lir unit goes there from the entry of a replay closure: the
    -- state of a function that a context switch or an asynchronous
    -- exception interrupted at its replay reservation. See 'Replay'.
    HelperReplayEntry ![Type]
  | -- | The entry of each replay closure. It puts the code and the
    -- arguments of the closure into the replay slots.
    HelperReplayClosure
  | -- | Push the frame of a continuation and evaluate a value. A program
    -- with an enumeration uses it when the frame does not fit in the stack
    -- chunk, or when the thread must stop.
    HelperPushEval ![Type]
  | -- | The slow branch of a WHNF test that pushes the frame of a
    -- continuation and evaluates the value. It takes the value, the info
    -- table of the frame, and the fields of the frame, which have these
    -- types of 'helperShape'. See 'compileForce'.
    HelperForce !GrinEvalUpdate ![Type]
  deriving (Eq, Ord, Show)

helperSymbol :: Helper -> Symbol
helperSymbol helper =
  Symbol $ case helper of
    HelperEval -> "aihc_lir_eval"
    HelperEvalSlow -> "aihc_lir_eval_slow"
    HelperEvaluated -> "aihc_lir_evaluated"
    HelperEvalSingleEntry -> "aihc_lir_eval_single_entry"
    HelperCpsUpdate -> "aihc_lir_cps_update"
    HelperResume -> "aihc_lir_resume"
    HelperExit -> "aihc_lir_exit"
    HelperCStringLength -> "aihc_lir_cstring_length"
    HelperContinue shape -> "aihc_lir_continue_" <> shapeName shape
    HelperApply groups -> "aihc_lir_apply_" <> groupsName groups
    HelperApplyFrame groups -> "aihc_lir_apply_frame_" <> groupsName groups
    HelperContinueSlot -> "aihc_lir_continue_slot"
    HelperApplySlot -> "aihc_lir_apply_slot"
    HelperCollectReplay shape -> "aihc_lir_collect_replay_" <> wordsName shape
    HelperReplayEntry shape -> "aihc_lir_replay_entry_" <> wordsName shape
    HelperReplayClosure -> "aihc_lir_replay_enter"
    HelperForce update shape ->
      "aihc_lir_force_"
        <> (case update of EvalUpdate -> ""; _ -> "single_")
        <> wordsName shape
    HelperPushEval shape -> "aihc_lir_push_eval_" <> wordsName shape
  where
    wordsName shape = replayShapeName [(ty, True) | ty <- shape]

shapeName :: [Type] -> Text
shapeName = T.pack . map letter
  where
    letter ty = if ty == Ptr then 'p' else 'i'

-- | A root is @p@, another pointer is @a@, a code address is @c@, and
-- every other type has its own letter.
replayShapeName :: [(Type, Bool)] -> Text
replayShapeName shape = if null shape then "v" else T.pack (map letter shape)
  where
    letter (ty, root) = case ty of
      Ptr -> if root then 'p' else 'a'
      Code -> 'c'
      I1 -> 'b'
      I8 -> 'h'
      I16 -> 's'
      I32 -> 'w'
      I64 -> 'i'
      F32 -> 'f'
      F64 -> 'd'

-- | The arguments of one group of an apply helper. Each argument has its
-- Lir type and says whether it is a root of the collector. An @Addr#@ has
-- the type 'Ptr', but it is not a root: it can point into a pinned byte
-- array or outside the heap. The frame that an over-saturated application
-- pushes holds the arguments of the other groups, and its pointer map comes
-- from these flags.
type ApplyShape = [(Type, Bool)]

-- | The shape of one group of an application.
applyShape :: [GrinRep] -> ApplyShape
applyShape reps = [(repType rep, isPointerRuntimeRep rep) | rep <- reps]

-- | A root is @p@, another pointer is @a@, and every other type is @i@.
applyShapeName :: ApplyShape -> Text
applyShapeName = T.pack . map letter
  where
    letter (ty, root)
      | ty /= Ptr = 'i'
      | root = 'p'
      | otherwise = 'a'

-- | One group keeps the name of its shape. Several groups separate their
-- shapes with underscores and name an empty group @v@, so the two forms
-- cannot give the same name.
groupsName :: [ApplyShape] -> Text
groupsName groups =
  case groups of
    [shape] -> applyShapeName shape
    _ -> T.intercalate "_" (map groupName groups)
  where
    groupName shape = if null shape then "v" else applyShapeName shape

-- | The info table of the frame an over-saturated application pushes for
-- the given argument groups.
applyFrameInfoSymbol :: [ApplyShape] -> Symbol
applyFrameInfoSymbol groups = Symbol ("aihc_lir_apply_frame_" <> groupsName groups <> "_info")

-- | An open block under construction.
data OpenBlock = OpenBlock
  { openLabel :: !Label,
    openParameters :: ![(Var, Type)],
    openInstructionsRev :: ![Instruction],
    openCold :: !Bool
  }

-- | The state of the lowering. The code of a function changes the fields of
-- this record for each value, each instruction, and each block. Each change
-- copies the record, so the fields that change rarely are in 'UnitState'.
data LowerState = LowerState
  { stateUnit :: !UnitState,
    stateNext :: !Int,
    -- | Items of the current conversion action. The consumer drains this list.
    stateItemsRev :: ![Item],
    stateBlocksRev :: ![Block],
    stateOpen :: !(Maybe OpenBlock),
    -- | The context of the code under construction, when it has one.
    stateContext :: !(Maybe Context),
    -- | The store safepoint whose store comes next. See 'beginSafepoint'.
    stateSafepoint :: !(Maybe Safepoint),
    -- | How to run the function again from its entry, while the code so far
    -- has no effect. See 'Replay'.
    stateReplay :: !(Maybe Replay),
    -- | The words of the frames that the code after the next reservation
    -- pushes. See 'pushedFrameWords'.
    stateStackWanted :: !Int,
    -- | The bytes above the stack pointer that a check found in the stack
    -- chunk. A push of a frame that fits needs no check of its own.
    stateStackRoom :: !Integer,
    -- | Each heap pointer after the first object of a reservation, as a
    -- distance from the heap pointer before that object. Only a target with
    -- pointer tags fills it. Code reads an object through its pointer with
    -- the tag, so the address without the tag needs no register: the stores
    -- into the new object use the distance. The end of a function clears it.
    -- See 'bumpAllocate'.
    stateHeapPlaces :: !(Map Var (Operand, Integer))
  }

-- | The settings of the unit and the tables that its items fill.
data UnitState = UnitState
  { unitTarget :: !LowerTarget,
    -- | See 'lowerProfileAllocations'.
    unitProfileAllocations :: !Bool,
    -- | See 'lowerProfileCostCentres'.
    unitProfileCostCentres :: !Bool,
    -- | See 'lowerHeapEras'.
    unitHeapEras :: !Bool,
    -- | See 'lowerSimplify'.
    unitSimplify :: !Bool,
    -- | The descriptor of each cost centre so far, by the name of the
    -- function that the cost centre names.
    unitCostCentres :: !(Map FunctionName Symbol),
    -- | See 'lowerInfoTableMap'.
    unitInfoTableMap :: !Bool,
    -- | Whether the program has an enumeration of its thunks and closures.
    unitEnumerated :: !Bool,
    -- | Each info table of the unit so far with its source, latest first.
    -- See 'lowerInfoSources'.
    unitInfoSources :: ![(Symbol, InfoSource)],
    -- | The allocation counter of each info table so far: its index and
    -- the name the profile shows.
    unitProfileSites :: !(Map Symbol (Int, Text)),
    -- | The info table of the frames of each function that is the entry of a
    -- frame.
    unitFrameTables :: !(Map Symbol Symbol),
    -- | The ticky counter of each function so far: its index in the row.
    -- See 'countTickyEntry'.
    unitTickyFunctions :: !(Map FunctionName Int),
    -- | The number of places in the function so far that count an edge.
    -- See 'countFuzzEdge'.
    unitFuzzPlaces :: !Int,
    -- | The coverage modules of the unit so far, by the name of the
    -- module: the number of their table, their hash, and their number of
    -- boxes. See 'countCoverageTick'.
    unitCoverageModules :: !(Map BS.ByteString (Int, Integer, Integer)),
    unitExterns :: !(Map Symbol Signature),
    unitExternData :: !(Set Symbol),
    -- | The symbol of each global that the unit named so far. Each symbol
    -- is also in 'unitExternData'. See 'referenceGlobal'.
    unitGlobalSymbols :: !(Map Text Symbol),
    -- | The symbol of each constructor info table of another unit that the
    -- unit named so far. Each symbol is also in 'unitExternData'. See
    -- 'referenceConstructorInfo'.
    unitConstructorSymbols :: !(Map RuntimeInfoKey Symbol),
    unitHelpers :: !(Set Helper),
    -- | The pointer-bitmap array emitted for each distinct bitmap so far.
    unitBitmaps :: !(Map BS.ByteString Symbol),
    unitDefined :: !(Set Symbol),
    unitSignatures :: !(Map Symbol Signature),
    -- | The signatures and the externs in one map, with the signatures
    -- first. The consumer of each item reads the conventions of the calls
    -- from it, so it is kept up to date instead of made for each item.
    unitCallSignatures :: !(Map Symbol Signature),
    -- | The static reference tables that a function of the unit passes to
    -- the runtime. See 'lowerStaticReferenceTables'.
    unitSrtUses :: !(Set Symbol)
  }

-- | The entry of the function under construction and its arguments. While
-- the code since the entry only reads values, running the function again
-- from its entry with the same arguments gives the same result. Thus a
-- reservation there does not need its own collection path: the cold path
-- gives the arguments to a shared helper, which collects with the arguments
-- as roots and enters the function again with the relocated arguments. The
-- function then makes the reservation again. The relocated arguments name
-- the same values, so the code before the reservation reads the same values
-- again. A read from a frame that the entry popped is not such a read,
-- because a collection does not relocate the slots of that frame.
-- The fields are the code of the function, each argument with its type and
-- whether it is a root, and for a body that takes its frame directly, the
-- frame and its size. Such a body runs after the entry popped its frame, so
-- the collection pushes the frame again: the stack pointer goes back above
-- the frame, and the frame is a root. The collection then relocates the
-- slots of the frame, and the body loads them again.
data Replay = Replay !Symbol ![(Operand, Type, Bool)] !(Maybe (Operand, Integer))

-- | The block at a store safepoint and the roots it binds. When the barrier
-- of the store asks for a collection, the cold path spills the roots,
-- collects, and jumps back to the block with the relocated roots, so the
-- store runs again.
data Safepoint = Safepoint
  { safepointLabel :: !Label,
    safepointRoots :: ![Operand],
    -- | The top frame of the thread, when GC lowering knows it.
    safepointTop :: !(Maybe Operand)
  }

-- | The heap and stack context of the running thread. Every function of the
-- aihc convention that runs Haskell code receives it first, and gives it to
-- each function it transfers control to. Thus the register
-- allocator keeps it in registers.
--
-- The context is the heap pointer, the stack pointer, and the capability.
-- The two limits are fields of the capability, as in GHC. A heap check and
-- a stack check load the limit from the capability. Thus another thread
-- can change a limit, and the next check of the running code sees it.
--
-- The capability holds a copy of the heap pointer and the stack pointer only
-- while a C function can read them: the code stores them before such a
-- call. Lir code never changes the two limits. After a C call that can
-- allocate or collect, the code loads the heap pointer again. The stack
-- pointer changes only at a push and at the entry of a frame, and a C call
-- made from compiled code does not change it.
--
-- A stack chunk is 'stackChunkBytes' long and has that alignment. The stack
-- limit is the end of the chunk that holds the last pushed byte, and the
-- runtime changes it when the stack pointer goes into another chunk. A push
-- fits when the new stack pointer is not above the limit.
data Context = Context
  { contextHeap :: !Operand,
    contextStack :: !Operand,
    contextBase :: !Operand
  }
  deriving (Eq, Show)

-- | The context values in the order of the parameters.
contextOperands :: Context -> [Operand]
contextOperands context = [contextHeap context, contextStack context, contextBase context]

-- | The types of the context parameters.
contextTypes :: [Type]
contextTypes = [Ptr, Ptr, Ptr]

type LowerM = StateT LowerState (Either LowerError)

failWith :: LowerError -> LowerM value
failWith = lift . Left

-- | Run a lowering action for one program and collect the emitted items, the
-- shared helpers, and the extern declarations.
runLower :: LowerOptions -> GcGrinProgram -> (LowerUnit -> LowerM value) -> Either LowerError (value, [Item])
runLower options gcProgram action = do
  let env = lowerEnvironment options gcProgram
  (value, final) <- runStateT (action (LowerUnit env (gcGrinProgram gcProgram)) <* generateHelpers env Set.empty) (initialLowerState options env gcProgram)
  pure (value, externItems (stateUnit final) <> reverse (stateItemsRev final))

-- | The state before the first action. The symbols of the functions and
-- the externs come from the environment, which rendered each one once.
initialLowerState :: LowerOptions -> LowerEnv -> GcGrinProgram -> LowerState
initialLowerState options env gcProgram =
  LowerState
    { stateUnit =
        UnitState
          { unitTarget = lowerTarget options,
            unitProfileAllocations = lowerProfileAllocations options,
            unitProfileCostCentres = lowerProfileCostCentres options,
            unitHeapEras = lowerHeapEras options,
            unitSimplify = lowerSimplify options,
            unitCostCentres = Map.empty,
            unitInfoTableMap = lowerInfoTableMap options,
            unitEnumerated = isJust (envEnumeration env),
            unitInfoSources = [],
            unitProfileSites = Map.empty,
            unitFrameTables = Map.fromList [(frameCode env (infoSymbol info), infoSymbol info) | lowerFrameWord (lowerTarget options) == FrameWordCode, info <- envInfos env, isJust (infoFrameKind info)],
            unitTickyFunctions = Map.empty,
            unitFuzzPlaces = 0,
            unitCoverageModules = Map.empty,
            -- An extern function of the program is an entry of another unit.
            unitExterns = externs,
            unitExternData = Set.empty,
            unitGlobalSymbols = Map.empty,
            unitConstructorSymbols = Map.empty,
            unitHelpers = Set.empty,
            unitBitmaps = Map.empty,
            unitDefined = Set.empty,
            unitSignatures = signatures,
            unitCallSignatures = Map.union signatures externs,
            unitSrtUses = Set.empty
          },
      stateNext = 0,
      stateItemsRev = [],
      stateBlocksRev = [],
      stateOpen = Nothing,
      stateContext = Nothing,
      stateSafepoint = Nothing,
      stateReplay = Nothing,
      stateStackWanted = 0,
      stateStackRoom = 0,
      stateHeapPlaces = Map.empty
    }
  where
    externs =
      Map.fromList
        [ (envSymbol env (grinExternName extern), Signature (contextTypes <> map repType (grinExternParameters extern)) [] AihcConvention)
        | extern <- grinExternFunctions (gcGrinProgram gcProgram)
        ]
    signatures = Map.fromList [(envSymbol env (grinFunctionName function), Signature (contextTypes <> inParameterOrder env (grinFunctionName function) (map (repType . grinVarRuntimeRep) (grinFunctionParameters function))) [] AihcConvention) | function <- grinFunctions (gcGrinProgram gcProgram)]

-- | The symbol of a function of the program, rendered once by the
-- environment.
envSymbol :: LowerEnv -> FunctionName -> Symbol
envSymbol env name = Map.findWithDefault (functionSymbol name) name (envFunctionSymbols env)

externItems :: UnitState -> [Item]
externItems unit =
  [ItemExternFunction (ExternFunction symbol signature) | (symbol, signature) <- Map.toAscList (unitExterns unit), symbol `Set.notMember` unitDefined unit]
    <> [ItemExternData symbol | symbol <- Set.toAscList (unitExternData unit), symbol `Set.notMember` unitDefined unit]

lowerEnvironment :: LowerOptions -> GcGrinProgram -> LowerEnv
lowerEnvironment options gcProgram =
  LowerEnv
    { envOptions = options,
      envFunctionSymbols = functionSymbols,
      envFunctionParameters = functionParameters,
      envParameterPositions = parameterPositions,
      envContinuationFunctions = continuationFunctions,
      envFrameEntries = frameEntries,
      envThunkEntries = thunkEntries,
      envUpdatingThunks = Map.fromList [(name, (symbol, nodeWords thunkLayout (GrinNode (GrinThunk name) [GrinLitValue (GrinLitInt rep 0) | rep <- fields]))) | (ThunkRuntimeInfo name fields, symbol) <- Map.toList infoSymbols, Set.member name updatingThunks],
      envUnclaimedThunks =
        Set.fromList
          [ grinFunctionName function
          | function <- grinFunctions program,
            Set.member (grinFunctionName function) updatingThunks,
            _ : self : _ <- [reverse (grinFunctionParameters function)],
            Set.notMember self (freeExprVars (grinFunctionBody function))
          ],
      envThunkLayout = thunkLayout,
      envStaticThunks = Set.fromList [globalSymbol (grinGlobalName global) | global <- grinGlobals program, GrinNode (GrinThunk _) _ <- [grinGlobalNode global]],
      envFunctionContinuations = gcFunctionContinuations gcProgram,
      envForwardingFunctions = forwardingFunctions,
      envExportedFunctions = exportedFunctions,
      envEnumeration = enumeration,
      envTagInfos = tagInfos,
      envHeaderWords = headerWords,
      envFrameTargets = Map.fromList [(infoSymbol info, enterTarget enter) | (_, info) <- functionEntries, isJust (infoFrameKind info), Just enter <- [infoEnter info], enterDirect enter],
      envNumberedInfos = Map.fromList [(number, symbol) | (symbol, number) <- Map.toList infoNumbers],
      envInfoSymbols = Map.fromList [(key, infoSymbol info) | (key, info) <- infoEntries],
      envConstructorIndices = constructorIndices <> grinImportedConstructors program,
      envInfos = map (placeEnter . numberInfo . snd) infoEntries,
      envEnterStubs = enterStubs,
      envStaticReferences = staticReferences,
      envSrtSymbols = srtSymbols,
      envAddrLiterals = Map.fromList [(bytes, Symbol ("aihc_lir_addr_" <> T.pack (show index))) | (index, (bytes, _)) <- zip [0 :: Int ..] (buildAddrLiteralPool program)]
    }
  where
    program = gcGrinProgram gcProgram
    updatingThunks = gcUpdatingThunks gcProgram
    thunkLayout = gcThunkLayout gcProgram
    enumeration = gcEnumeration gcProgram
    tagInfos =
      Map.fromListWith
        (flip (<>))
        [ ((name, groups), [symbol])
        | (key, symbol) <- Map.toAscList infoSymbols,
          (name, groups) <- case key of
            ThunkRuntimeInfo name _ -> [(name, Nothing)]
            ClosureRuntimeInfo name _ layouts -> [(name, Just (length layouts)) | not (null layouts), Set.notMember name continuationFunctions]
            ConstructorRuntimeInfo {} -> []
        ]
    infoEntries = constructorEntries <> functionEntries
    -- The thunks and the closures have the first numbers, because a branch
    -- table has one entry for each number between its first and its last. For
    -- the same reason, the tags of one case stay together. See 'tagPlaces'. The
    -- low three bits of the number of a constructor are the tag of its
    -- pointers. Thus the numbers of the constructors have gaps. The
    -- constructors of one type that have the tag seven stay together, because
    -- a case selects its alternative from the other bits of their numbers.
    infoNumbers
      | isNothing enumeration = Map.empty
      | otherwise = Map.fromList (zip entered [1 ..] <> constructorNumbers)
      where
        entered = concatMap snd (List.sortOn (place . fst) (Map.toAscList tagInfos))
        place tag = Map.findWithDefault [maxBound] tag places
        places = tagPlaces program
        firstGroup = toInteger (length entered) `div` 8 + 1
        constructorNumbers =
          [ (symbol, 8 * group + tag)
          | (tag, symbols) <- Map.toList (Map.fromListWith (flip (<>)) [(infoPointerTag info, [infoSymbol info]) | (_, info) <- constructorEntries]),
            (group, symbol) <- zip [firstGroup ..] symbols
          ]
    infoPointerTag info
      | infoObjectKind info == runtimeObjectNode = constructorPointerTag (infoConstructorIndex info)
      | otherwise = 0
    headerWords = Map.fromList [(infoSymbol info, headerTagWord info number) | (_, info) <- infoEntries, Just number <- [Map.lookup (infoSymbol info) infoNumbers]]
    numberInfo info = info {infoDispatch = Map.lookup (infoSymbol info) headerWords}
    -- An extern function has no code in this unit, so its stub stays with
    -- the info table.
    ownFunctions = Set.fromList [Map.findWithDefault (functionSymbol name) name functionSymbols | name <- map grinFunctionName (grinFunctions program)]
    enterStubs =
      Map.fromListWith
        (\_ first -> first)
        [ (enterTarget enter, (enterStubSymbol (infoSymbol info), enter))
        | (_, info) <- functionEntries,
          Just enter <- [infoEnter info],
          not (enterDirect enter),
          Set.member (enterTarget enter) ownFunctions
        ]
    placeEnter info = info {infoEnter = place <$> infoEnter info}
      where
        place enter = enter {enterPlaced = fmap fst (Map.lookup (enterTarget enter) enterStubs) == Just (enterStubSymbol (infoSymbol info))}
    -- The nodes of the program, found once for the tables that read them.
    nodes = programNodes program
    continuationFunctions = gcContinuationFunctions gcProgram
    continuationFrames = gcContinuationFrames gcProgram
    forwardingFunctions = Map.keysSet (Map.filter (== ContinuationFrameForward) continuationFrames)
    functionSymbols = Map.fromList [(name, functionSymbol name) | name <- map grinFunctionName (grinFunctions program) <> map grinExternName (grinExternFunctions program)]
    functionParameters =
      Map.fromList
        ( [(grinFunctionName function, map (repType . grinVarRuntimeRep) (grinFunctionParameters function)) | function <- grinFunctions program]
            <> [(grinExternName extern, map repType (grinExternParameters extern)) | extern <- grinExternFunctions program]
        )
    staticReferences = programStaticReferences program
    -- A function whose table was removed uses the symbol of the table
    -- that replaces it. See 'staticReferenceShared'.
    ownSrtSymbols =
      Map.fromList
        [ (name, Symbol ("aihc_lir_srt_" <> T.pack (show index)))
        | (index, name) <- zip [0 :: Int ..] (Map.keys (staticReferenceTables staticReferences))
        ]
    srtSymbols =
      ownSrtSymbols
        <> Map.mapMaybe (`Map.lookup` ownSrtSymbols) (staticReferenceShared staticReferences)
    constructorLayouts =
      [ (grinConstructorName constructor, grinConstructorLayouts constructor)
      | constructor <- grinConstructors program
      ]
    constructorIndices =
      Map.fromList
        [ (grinConstructorName constructor, grinConstructorIndex constructor)
        | constructor <- grinConstructors program
        ]
    -- Only another unit that can name a constructor needs its tables by
    -- name. A whole program makes every constructor private.
    constructorLinkage =
      Map.fromList
        [ (grinConstructorName constructor, if grinConstructorVis constructor == GrinPub || lowerExposeFunctions options then Export else Internal)
        | constructor <- grinConstructors program
        ]
    -- The program that declares a constructor defines its info tables even
    -- when it builds no node of its own: another module that builds one has
    -- only this program to link its node against.
    requiredConstructorInfos =
      Set.fromList
        ( concatMap declaredConstructorInfos constructorLayouts
            <> concatMap (requiredNodeConstructorInfos . staticObjectNode) (programStaticObjects program)
            <> concatMap requiredNodeConstructorInfos nodes
            <> [ConstructorRuntimeInfo name SaturatedConstructor | not (lowerPointerTags (lowerTarget options)), name <- programIdentityCaseConstructors program]
        )
    -- A constructor that another unit can name keeps its tables. A
    -- constructor that no other unit can name gets a table only from the
    -- items of this unit that name it: a node, a static object, and a case
    -- that compares the identity of a table. A case that selects its
    -- alternative from the pointer tag or from the constructor index names
    -- no table.
    declaredConstructorInfos (name, layouts)
      | Map.lookup name constructorLinkage == Just Internal = []
      | null layouts = [ConstructorRuntimeInfo name SaturatedConstructor]
      | otherwise = [ConstructorRuntimeInfo name SaturatedConstructor, ConstructorRuntimeInfo name PartialConstructor]
    -- One constructor needs at most two info tables: the saturated object,
    -- and one shared by every stage that still wants arguments. The partial
    -- table carries the saturated one as its next stage, which is where the
    -- runtime reads the full width from. Both tables have the pointer map of
    -- the full width.
    constructorEntries =
      [ ( key,
          RuntimeInfo
            { infoSymbol = symbol,
              infoLinkage = Map.findWithDefault Export name constructorLinkage,
              infoIdentity = DataSymbol saturated 0,
              -- Both tables describe the saturated slots. A partial object
              -- has filled a prefix of them.
              infoFields = concat layouts,
              infoLayout = concat layouts,
              -- The arity byte is for closures only. Every stage of a
              -- partial constructor shares this table, so the object keeps
              -- its applied count, and the saturated table gives the width.
              -- A class dictionary can have more than 255 fields, and the
              -- byte cannot hold that width.
              infoRemainingArity = 0,
              infoNext = if stage == SaturatedConstructor then Nothing else Just saturated,
              infoDispatch = Nothing,
              infoEnter = Nothing,
              infoFrameKind = Nothing,
              infoObjectKind = runtimeInfoKeyObjectKind key,
              infoSrt = Nothing,
              infoConstructorIndex = Map.findWithDefault 0 name constructorIndices,
              -- With cost centres, the saturated table names a descriptor
              -- with the name of the constructor, so a heap profile by info
              -- table can name its objects. The partial table has its next
              -- stage in that word.
              infoCostCentre = if stage == SaturatedConstructor then Just (FunctionName name) else Nothing,
              infoSource = Just (InfoSource (FunctionName name) (FunctionName name) (Map.lookup name (grinSourceLocations program)))
            }
        )
      | (name, layouts) <- constructorLayouts,
        let saturated = constructorStageSymbol name SaturatedConstructor,
        stage <- [SaturatedConstructor, PartialConstructor],
        let key = ConstructorRuntimeInfo name stage,
        let symbol = if stage == SaturatedConstructor then saturated else constructorStageSymbol name stage,
        key `Set.member` requiredConstructorInfos
      ]
    infoKeys =
      [ key
      | key <- Set.toAscList (Set.fromList (concatMap runtimeInfoKeyStages nodes)),
        Just name <- [runtimeInfoFunctionName key],
        name `Map.member` functionSymbols
      ]
    -- The tables of the frame entries and of the thunk entries.
    shapes = Map.fromListWith (<>) [(name, [key]) | key <- infoKeys, Just name <- [runtimeInfoFunctionName key]]
    called = calledFunctions program
    infoSymbols = Map.fromList [(key, Symbol ("aihc_lir_info_" <> T.pack (show index))) | (index, key) <- zip [0 :: Int ..] infoKeys]
    functionEntries =
      [ ( key,
          RuntimeInfo
            { infoSymbol = symbol,
              infoLinkage = Internal,
              infoIdentity = DataCode (if name `Set.member` forwardingFunctions then Nothing else Just target),
              infoFields = runtimeInfoKeyFields thunkLayout key,
              infoLayout = runtimeInfoKeyLayout thunkLayout key,
              infoRemainingArity = case key of
                ThunkRuntimeInfo {} | Set.member name updatingThunks -> selfUpdatingThunkArity
                _ -> runtimeInfoKeyRemainingArity key,
              infoNext = runtimeInfoKeyNext key >>= (`Map.lookup` infoSymbols),
              infoDispatch = Nothing,
              infoEnter = if name `Set.member` forwardingFunctions || Map.member symbol infoNumbers then Nothing else runtimeEnter target name key,
              infoFrameKind = Map.lookup name continuationFrames,
              infoObjectKind = runtimeInfoKeyObjectKind key,
              infoSrt = Map.lookup name srtSymbols,
              infoConstructorIndex = 0,
              infoCostCentre = if name `Set.member` forwardingFunctions then Nothing else Just (costCentreFunction continuationFunctions name),
              infoSource =
                let binding = costCentreFunction continuationFunctions name
                 in Just (InfoSource binding name (Map.lookup (unFunctionName binding) (grinSourceLocations program)))
            }
        )
      | (key, symbol) <- Map.toAscList infoSymbols,
        Just name <- [runtimeInfoFunctionName key],
        Just target <- [Map.lookup name functionSymbols]
      ]
    frameEntries
      | lowerExposeFunctions options = Map.empty
      | otherwise = directFrameEntries continuationFunctions forwardingFunctions functionParameters shapes called
    thunkEntries
      | lowerExposeFunctions options = Map.empty
      | otherwise = directThunkEntries (isJust enumeration) updatingThunks functionParameters shapes called program
    parameterPositions
      | lowerExposeFunctions options = Map.empty
      | otherwise = privateParameterPositions exportedFunctions continuationFunctions (frameEntries <> thunkEntries) shapes called program
    exportedFunctions = Set.fromList (grinExportedFunctions program)
    targetParameters name = Map.findWithDefault [] name functionParameters
    -- A closure stage takes all its remaining groups in one entry. An
    -- application supplies at most 'grinApplyGroupLimit' groups, so a stage
    -- that wants more has no entry: an apply helper never enters it.
    runtimeEnter target name key =
      case key of
        ClosureRuntimeInfo _ fields layouts
          | not (null layouts),
            length layouts <= grinApplyGroupLimit ->
              Just
                RuntimeEnter
                  { enterTarget = target,
                    enterStoredOffset = 0,
                    enterStored = map repType fields,
                    enterObjectTag = if lowerPointerTags (lowerTarget options) && name `Set.notMember` continuationFunctions then closurePointerTag (length layouts) else 0,
                    enterSupplied = map repType (concat layouts),
                    enterTargetParameters = targetParameters name,
                    enterTargetPositions = Map.lookup name parameterPositions,
                    enterPassesObject = False,
                    enterPassesContinuation = name `Set.notMember` continuationFunctions,
                    enterDirect = Map.member name frameEntries,
                    enterPlaced = False
                  }
        ThunkRuntimeInfo _ fields ->
          Just
            RuntimeEnter
              { enterTarget = target,
                enterStoredOffset = thunkOwnerWords thunkLayout (length fields),
                enterStored = thunkEntryFields updatingThunks functionParameters name fields,
                enterObjectTag = 0,
                enterSupplied = [],
                enterTargetParameters = targetParameters name,
                enterTargetPositions = Map.lookup name parameterPositions,
                enterPassesObject = Set.member name updatingThunks,
                enterPassesContinuation = True,
                enterDirect = Map.member name thunkEntries,
                enterPlaced = False
              }
        _ -> Nothing

-- | A frame can enter its body when no direct call needs the original ABI.
-- A body with a reservation replays through its frame: see 'Replay'.
directFrameEntries :: Set FunctionName -> Set FunctionName -> Map FunctionName [Type] -> Map FunctionName [RuntimeInfoKey] -> Set FunctionName -> Map FunctionName Int
directFrameEntries frames forwards parameters shapes called =
  Map.fromList
    [ (name, length fields)
    | (name, [ClosureRuntimeInfo _ fields layouts]) <- Map.toList shapes,
      Set.member name frames,
      Set.notMember name forwards,
      Set.notMember name called,
      not (null layouts),
      length layouts <= grinApplyGroupLimit,
      Map.lookup name parameters == Just (map repType (fields <> concat layouts))
    ]

-- | The functions that a direct call of the program names. The call of the
-- entry of a thunk from the case that selects it is not such a call, because
-- that case has the thunk. See 'thunkEntryCall'.
calledFunctions :: GrinProgram -> Set FunctionName
calledFunctions program = foldl' (\names function -> calls names (grinFunctionBody function)) Set.empty (grinFunctions program)
  where
    calls names expression = case expression of
      GrinCall _ name _ -> Set.insert name names
      GrinCase scrutinee _ alternatives -> foldl' calls names [grinAltRhs alternative | alternative <- alternatives, isNothing (thunkEntryCall scrutinee alternative)]
      _ -> foldl' calls names (grinSubexpressions expression)

-- | A key for each tag of a thunk or of a closure in a case. The order of the
-- keys keeps the tags of one case together: first the tags of the largest
-- case, and in them the tags of the next one. A key is the ascending list of
-- the ranks of the cases with the tag. Each list has a last element that is
-- larger than each rank, thus a tag of more cases comes first.
tagPlaces :: GrinProgram -> Map (FunctionName, Maybe Int) [Int]
tagPlaces program =
  Map.map
    (<> [maxBound])
    (Map.fromListWith (flip (<>)) [(tag, [rank]) | (rank, tags) <- zip [0 ..] ranked, tag <- Set.toAscList tags])
  where
    ranked = List.sortOn (negate . Set.size) (Set.toAscList (foldl' cases Set.empty (map grinFunctionBody (grinFunctions program))))
    cases known expression = foldl' cases (known' expression) (grinSubexpressions expression)
      where
        known' (GrinCase _ _ alternatives)
          | tags <- Set.fromList [tag | GrinTagAlt node <- map grinAltCon alternatives, Just tag <- [tagOf node]],
            Set.size tags > tableCompareLimit =
              Set.insert tags known
        known' _ = known
    tagOf node = case node of
      GrinThunk name -> Just (name, Nothing)
      GrinClosure name layouts -> Just (name, Just (length layouts))
      GrinConstructor {} -> Nothing

-- | The entry that an alternative calls when it only enters the thunk of the
-- case: the arguments are the fields of the thunk, the thunk, and the
-- continuation. The result also has the last two arguments.
thunkEntryCall :: GrinValue -> GrinAlt -> Maybe (FunctionName, [GrinValue])
thunkEntryCall scrutinee alternative =
  case (grinAltCon alternative, grinAltRhs alternative) of
    (GrinTagAlt (GrinThunk name), GrinCall _ callee arguments)
      | callee == name,
        (fields, supplied@[object, _]) <- splitAt (length arguments - 2) arguments,
        fields == map GrinVarValue (grinAltBinders alternative),
        object == scrutinee ->
          Just (name, supplied)
    _ -> Nothing

-- | The expressions directly in an expression.
grinSubexpressions :: GrinExpr -> [GrinExpr]
grinSubexpressions expression = case expression of
  GrinBind _ value body -> [value, body]
  GrinStoreRec _ body -> [body]
  GrinStoreRecUnchecked _ body -> [body]
  GrinIfWhnf _ ready slow -> [ready, slow]
  GrinCase _ _ alternatives -> map grinAltRhs alternatives
  _ -> []

-- | The Lir position of each GRIN parameter of a function, after the
-- context: a permutation of the positions.
type ParameterPositions = [Int]

-- | Values in the order of the GRIN parameters, put in the order of the Lir
-- parameters.
inPositions :: ParameterPositions -> [a] -> [a]
inPositions positions values = map snd (List.sortOn fst (zip positions values))

-- | The arguments or the parameters of a function in the order of its Lir
-- parameters. The definition, a replay, a direct call, and the enter stub
-- all use this order.
inParameterOrder :: LowerEnv -> FunctionName -> [a] -> [a]
inParameterOrder env name = maybe id inPositions (Map.lookup name (envParameterPositions env))

-- | The parameter positions of the private functions that do not take their
-- parameters in the order of GRIN. The calling convention gives each
-- position its own register, so a value that has the same position in a
-- function and in the function that it calls needs no move.
--
-- The first call of a private function gives the positions: an argument that
-- is a parameter of the caller keeps its position. A reservation gives new
-- names to the live values, and they keep the positions too. A function that
-- only an enter stub calls takes the supplied values where the stub receives
-- them.
--
-- Most jumps go to the continuation of an evaluation. The ready branch of the
-- WHNF test calls it with the parameters of the caller, and the enter stub of
-- its frame can load the captures into any registers.
--
-- Another unit can call an exported function, and the runtime enters the
-- functions of the direct entries, so these functions keep the order of GRIN.
privateParameterPositions :: Set FunctionName -> Set FunctionName -> Map FunctionName Int -> Map FunctionName [RuntimeInfoKey] -> Set FunctionName -> GrinProgram -> Map FunctionName ParameterPositions
privateParameterPositions exported frames directEntries shapes called program =
  Map.filter (\positions -> positions /= grinOrder (length positions)) (foldl' visitRoot Map.empty (roots <> others))
  where
    functions = Map.fromList [(grinFunctionName function, function) | function <- grinFunctions program]
    -- A caller comes before the functions that it calls.
    (others, roots) = List.partition ((`Set.member` called) . grinFunctionName) (grinFunctions program)
    fixed name = Set.member name exported || Map.member name directEntries
    grinOrder count = [0 .. count - 1]
    visitRoot known function
      | Map.member name known = known
      | otherwise = visit (Map.insert name positions known) function positions
      where
        name = grinFunctionName function
        count = length (grinFunctionParameters function)
        positions
          | fixed name = grinOrder count
          | otherwise = case Map.lookup name shapes of
              -- The stub receives the object, the continuation if it takes
              -- one, and the supplied values.
              Just (ClosureRuntimeInfo _ fields layouts : _)
                | length fields + length (concat layouts) + (if Set.member name frames then 0 else 1) /= count -> grinOrder count
                | Set.member name frames -> place (stored <> map Just [1 .. supplied])
                | otherwise -> place (stored <> map Just [2 .. supplied + 1] <> [Just 1])
                where
                  stored = map (const Nothing) fields
                  supplied = length (concat layouts)
              _ -> grinOrder count
    visit known function positions = calls initial known (grinFunctionBody function)
      where
        -- A direct entry receives the object first, and it loads the stored
        -- values.
        initial = Map.fromList $ case Map.lookup (grinFunctionName function) directEntries of
          Just stored -> zip (drop stored (grinFunctionParameters function)) [1 ..]
          Nothing -> zip (grinFunctionParameters function) positions
        calls places current expression = case expression of
          GrinBind vars bound body
            | renamed@(_ : _) <- renamedRoots vars bound ->
                let moved = Map.fromList [(var, position) | (var, root) <- renamed, Just position <- [wanted places root]]
                 in calls (Map.union moved places) current body
          GrinCall _ callee arguments
            | Map.notMember callee current,
              not (fixed callee),
              Just target <- Map.lookup callee functions ->
                let chosen = place (map (wanted places) arguments)
                 in visit (Map.insert callee chosen current) target chosen
          _ -> foldl' (calls places) current (grinSubexpressions expression)
        wanted places argument = case argument of
          GrinVarValue var -> Map.lookup var places
          _ -> Nothing
    -- A collection can move the live values, so these operations give each
    -- live value a new name.
    renamedRoots vars bound = case bound of
      GrinEnsureHeap _ live -> zip vars live
      GrinSafepoint _ live -> zip vars live
      GrinAllocate _ _ live -> zip (drop 1 vars) live
      _ -> []
    -- Each value gets the position that it wants, if the function has that
    -- position and no earlier value has it. The other values take the free
    -- positions in their order.
    place :: [Maybe Int] -> ParameterPositions
    place wants = fill 0 wants
      where
        count = length wants
        owners = Map.fromListWith (\_ first -> first) [(position, index) | (index, Just position) <- zip [0 :: Int ..] wants, position < count]
        fill = go [position | position <- [0 .. count - 1], Map.notMember position owners]
        go free index rest = case rest of
          [] -> []
          Just position : more
            | Map.lookup position owners == Just index -> position : go free (index + 1) more
          _ : more -> case free of
            position : others' -> position : go others' (index + 1) more
            [] -> []

-- | A thunk can enter its body directly when no direct call needs the
-- original ABI and the body has no reservation. The body then takes the
-- thunk and the continuation, and loads the free variables itself. Each
-- frame push of the body checks the stack, because the body has no replay. A
-- body with a reservation keeps its stub: a replay could not load the free
-- variables again, because another capability can update the thunk in the
-- meantime, and the collector does not scan the free variables of an
-- evaluated thunk. In a program with an enumeration, the replay evaluates
-- the thunk again, thus each body can load the free variables. See
-- 'enterThunkSymbol'.
directThunkEntries :: Bool -> Set FunctionName -> Map FunctionName [Type] -> Map FunctionName [RuntimeInfoKey] -> Set FunctionName -> GrinProgram -> Map FunctionName Int
directThunkEntries enumerated updating parameters shapes called program =
  Map.fromList
    [ (name, length stored)
    | (name, [ThunkRuntimeInfo _ fields]) <- Map.toList shapes,
      Set.notMember name called,
      enumerated || Set.notMember name reserved,
      let stored = thunkEntryFields updating parameters name fields,
      Map.lookup name parameters == Just (stored <> [Ptr | Set.member name updating] <> [Ptr])
    ]
  where
    reserved = Set.fromList [grinFunctionName function | function <- grinFunctions program, reservation (grinFunctionBody function)]
    reservation expression = case expression of
      GrinEnsureHeap {} -> True
      GrinAllocate {} -> True
      GrinSafepoint {} -> True
      _ -> any reservation (grinSubexpressions expression)

-- | The fields of a thunk that its entry reads. A thunk that updates itself
-- can have more fields, which only make it large enough for its result. The
-- entry of such a thunk takes the thunk and the continuation after the
-- fields.
thunkEntryFields :: Set FunctionName -> Map FunctionName [Type] -> FunctionName -> [GrinRep] -> [Type]
thunkEntryFields updating parameters name fields
  | Set.member name updating = take (length (Map.findWithDefault [] name parameters) - 2) types
  | otherwise = types
  where
    types = map repType fields

-- | The remaining_arity byte of the info table of a thunk that updates
-- itself. An evaluation in the runtime then pushes no update frame. The
-- runtime has the same value in @AIHC_THUNK_SELF_UPDATING@.
selfUpdatingThunkArity :: Int
selfUpdatingThunkArity = 1

-- | The Lir symbol of one GRIN function.
functionSymbol :: FunctionName -> Symbol
functionSymbol (FunctionName name) = Symbol ("aihc_f_" <> renderLinkedFunctionSymbol name)

constructorInfoSymbol :: Text -> Int -> Symbol
constructorInfoSymbol name remaining = Symbol (renderLinkedConstructorInfoSymbol name remaining)

constructorStageSymbol :: Text -> ConstructorStage -> Symbol
constructorStageSymbol name stage =
  case stage of
    SaturatedConstructor -> constructorInfoSymbol name 0
    PartialConstructor -> Symbol (renderLinkedPartialConstructorInfoSymbol name)

globalSymbol :: Text -> Symbol
globalSymbol = Symbol . renderLinkedGlobalSymbol

-- State helpers

getsUnit :: (UnitState -> value) -> LowerM value
getsUnit field = gets (field . stateUnit)

modifyUnit :: (UnitState -> UnitState) -> LowerM ()
modifyUnit change = modify' (\state -> state {stateUnit = change (stateUnit state)})

fresh :: Text -> LowerM Var
fresh base = Var <$> freshName base

freshLabel :: Text -> LowerM Label
freshLabel base = Label <$> freshName base

-- | The name is evaluated here, because a thunk of the name would keep the
-- old state alive.
freshName :: Text -> LowerM Text
freshName base = do
  state <- get
  put state {stateNext = stateNext state + 1}
  pure $! numberedName base (stateNext state)

-- | A base name, an underscore, and a number in decimal. The lowering makes
-- a name for each value and each label, so the name goes into one buffer of
-- its size, with no string and no intermediate text between.
numberedName :: Text -> Int -> Text
numberedName base@(TI.Text array offset len) number
  | number < 0 = base <> "_" <> T.pack (show number)
  | otherwise = TI.Text (TA.run fill) 0 size
  where
    digits = decimalWidth number
    size = len + 1 + digits
    fill :: ST s (TA.MArray s)
    fill = do
      target <- TA.new size
      TA.copyI len target 0 array offset
      TA.unsafeWrite target len 95
      writeDigits target (size - 1) number
      pure target
    writeDigits :: TA.MArray s -> Int -> Int -> ST s ()
    writeDigits target index value = do
      TA.unsafeWrite target index (fromIntegral (48 + value `rem` 10))
      when (value >= 10) (writeDigits target (index - 1) (value `quot` 10))

-- | The count of decimal digits of a number that is not negative.
decimalWidth :: Int -> Int
decimalWidth = go 1
  where
    go width value
      | value < 10 = width
      | otherwise = go (width + 1) (value `quot` 10)

requireExtern :: Symbol -> [Type] -> [Type] -> LowerM ()
requireExtern symbol parameters results =
  modifyUnit $ \unit ->
    let signature = Signature parameters results CConvention
     in unit
          { unitExterns = Map.insertWith (\_ old -> old) symbol signature (unitExterns unit),
            unitCallSignatures = Map.insertWith (\_ old -> old) symbol signature (unitCallSignatures unit)
          }

requireExternData :: Symbol -> LowerM ()
requireExternData symbol = modifyUnit $ \unit -> unit {unitExternData = Set.insert symbol (unitExternData unit)}

-- | The symbol of a global that the unit names. The unit records the
-- symbol as external data. A unit names the same global many times, so the
-- unit renders the symbol one time and keeps it.
referenceGlobal :: Text -> LowerM Symbol
referenceGlobal name = do
  known <- getsUnit (Map.lookup name . unitGlobalSymbols)
  case known of
    Just symbol -> pure symbol
    Nothing -> do
      let symbol = globalSymbol name
      requireExternData symbol
      modifyUnit $ \unit -> unit {unitGlobalSymbols = Map.insert name symbol (unitGlobalSymbols unit)}
      pure symbol

-- | A data field with the pointer to the static object of a symbol. See
-- 'lowerStaticPad'.
staticPointerField :: LowerTarget -> Symbol -> DataField
staticPointerField target symbol = DataSymbol symbol (lowerStaticPad target)

-- | The pointer to the static object of a symbol. See 'lowerStaticPad'.
staticPointer :: Symbol -> LowerM Operand
staticPointer symbol = do
  pad <- lowerStaticPad <$> targetM
  if pad == 0
    then pure (OperandLiteral (LitSymbol symbol))
    else typedOperand <$> emitValue "static" Ptr (PtrAdd (OperandLiteral (LitSymbol symbol)) (OperandLiteral (LitInt pad)))

-- | The symbol of a constructor info table that the unit names and does not
-- define. The unit renders the symbol one time, as 'referenceGlobal' does.
referenceConstructorInfo :: Text -> ConstructorStage -> LowerM Symbol
referenceConstructorInfo name stage = do
  let key = ConstructorRuntimeInfo name stage
  known <- getsUnit (Map.lookup key . unitConstructorSymbols)
  case known of
    Just symbol -> pure symbol
    Nothing -> do
      let symbol = constructorStageSymbol name stage
      requireExternData symbol
      modifyUnit $ \unit -> unit {unitConstructorSymbols = Map.insert key symbol (unitConstructorSymbols unit)}
      pure symbol

requireHelper :: Helper -> LowerM Symbol
requireHelper helper = do
  let symbol = helperSymbol helper
  target <- targetM
  enumerated <- getsUnit unitEnumerated
  case if enumerated && not (sharedWithEnumeration helper) then Nothing else sharedHelperSignature target helper of
    Just signature ->
      modifyUnit $ \unit ->
        unit
          { unitExterns = Map.insert symbol signature (unitExterns unit),
            -- A signature of the unit comes before an extern.
            unitCallSignatures = if Map.member symbol (unitSignatures unit) then unitCallSignatures unit else Map.insert symbol signature (unitCallSignatures unit)
          }
    Nothing ->
      modifyUnit $ \unit ->
        unit
          { unitHelpers = Set.insert helper (unitHelpers unit),
            unitSignatures = Map.insert symbol (helperSignature target helper) (unitSignatures unit),
            unitCallSignatures = Map.insert symbol (helperSignature target helper) (unitCallSignatures unit)
          }
  pure symbol

-- | A helper that runs Haskell code takes the context first. The resumption
-- of the scheduler takes the capability and its resumption. The exit
-- function takes no parameter.
helperSignature :: LowerTarget -> Helper -> Signature
helperSignature target helper = case helper of
  HelperEval -> running [Ptr, Ptr]
  HelperEvalSlow -> running [Ptr, Ptr]
  HelperEvaluated -> running [Ptr, Ptr]
  HelperEvalSingleEntry -> running [Ptr, Ptr]
  HelperCpsUpdate -> running [Ptr, Ptr, Ptr]
  HelperResume -> signature [Ptr, Ptr] []
  HelperContinue shape -> running (Ptr : shape)
  HelperApply groups -> running (Ptr : Ptr : map fst (concat groups))
  -- The frame stores its parent and the values of the groups. The applied
  -- function arrives after them.
  HelperApplyFrame groups -> running (Ptr : map fst (concat groups) <> [Ptr])
  HelperExit -> signature [] []
  HelperContinueSlot -> running [Ptr, I64]
  HelperApplySlot -> running [Ptr, Ptr, I64]
  -- The arguments of the function come first, so they can stay where the
  -- function received them. The code of the function, its static reference
  -- table, the words, and the replay info table follow them.
  HelperCollectReplay shape -> running (shape <> [Code, Ptr, I64, Ptr])
  HelperReplayEntry _ -> running []
  HelperReplayClosure -> running [Ptr, Ptr]
  HelperForce _ shape -> running (Ptr : firstWordType target : shape)
  HelperPushEval shape -> running (Ptr : firstWordType target : shape)
  HelperCStringLength -> Signature [Ptr] [I64] CConvention
  where
    signature parameters results = Signature parameters results AihcConvention
    running parameters = signature (contextTypes <> parameters) []

-- | The runtime Lir unit defines these fixed signatures.
sharedHelperSignature :: LowerTarget -> Helper -> Maybe Signature
sharedHelperSignature target helper =
  case helper of
    HelperExit -> Nothing
    HelperContinue shape | not (common shape) -> Nothing
    HelperApply [shape] | commonApply shape -> Just (helperSignature target helper)
    HelperApply _ -> shaped
    HelperApplyFrame _ -> Nothing
    HelperCollectReplay _ -> shaped
    HelperReplayEntry _ -> shaped
    HelperForce _ _ -> shaped
    HelperPushEval _ -> Nothing
    HelperEvaluated -> Nothing
    _ -> Just (helperSignature target helper)
  where
    common shape = shape `elem` [[], [Ptr], [I64]]
    commonApply shape = shape `elem` [[], [(Ptr, True)], [(I64, False)]]
    shaped
      | helper `Set.member` runtimeShapeHelpers = Just (helperSignature target helper)
      | otherwise = Nothing

-- | Whether a program with an enumeration uses the copy of the runtime unit.
-- An application there enters a closure through the functions of the program,
-- and the runtime unit has no enumeration. Thus the program has its own copy
-- of the applications in 'runtimeApplyGroups'.
sharedWithEnumeration :: Helper -> Bool
sharedWithEnumeration helper = case helper of
  HelperApply _ -> helper `Set.notMember` runtimeShapeHelpers
  _ -> True

-- | The helpers that push a frame or replay a function with a usual number
-- of words, and the frequent applications. The runtime unit has the only copy
-- of each of them, and
-- 'runtimeLirUnit' makes the code. Each word has the type 'Ptr'. A helper of
-- another shape stays in the module that uses it. A target with 64-bit
-- pointers needs the local copies only above the limit, because
-- 'helperShape' gives each word the type 'Ptr' there.
runtimeShapeHelpers :: Set Helper
runtimeShapeHelpers =
  Set.fromList $
    [make (replicate count Ptr) | count <- [0 .. runtimeShapeLimit], make <- [HelperForce EvalUpdate, HelperCollectReplay, HelperReplayEntry]]
      <> map HelperApply runtimeApplyGroups

-- | The argument groups of the frequent applications. Each argument is a
-- root, or the first arguments are addresses, as in an application of a
-- function to a string literal. The runtime files give the applications to
-- no argument, one root, and one integer. The frames that these helpers push
-- are private to the runtime unit. A module with its own apply helper has
-- its own frames.
runtimeApplyGroups :: [[ApplyShape]]
runtimeApplyGroups =
  [replicate count root | count <- [2 .. grinApplyGroupLimit]]
    <> [replicate addresses address <> replicate roots root | addresses <- [1, 2], roots <- [0, 1]]
  where
    root = [(Ptr, True)]
    address = [(Ptr, False)]

-- | The most words of a helper that the runtime unit has. In the @aihc@
-- program at @-O1@, 97% of the code of these helpers is within this limit.
runtimeShapeLimit :: Int
runtimeShapeLimit = 48

-- | The types that a helper of 'runtimeShapeHelpers' uses for values of the
-- given types. A pointer and an integer of 64 bits use the same registers and
-- the same slots on a target with 64-bit pointers. Thus one helper serves
-- each mix of them, and the callers convert the integers. See 'helperWord'.
-- WebAssembly checks the types of a call and has pointers of 32 bits, so
-- the types stay as they are there. Only the shapes without an integer then
-- use the copy of the runtime unit.
helperShape :: LowerTarget -> [Type] -> [Type]
helperShape target
  | lowerWordSize target == 8 = map (\ty -> if ty == I64 then Ptr else ty)
  | otherwise = id

-- | A value as an argument of a helper with a 'helperShape'.
helperWord :: LowerTarget -> Typed -> LowerM Operand
helperWord target value
  | typedType value == I64, helperShape target [I64] == [Ptr] = typedOperand <$> emitValue "word" Ptr (PtrFromInt (typedOperand value))
  | otherwise = pure (typedOperand value)

emitItem :: Item -> LowerM ()
emitItem item = do
  state <- get
  let unit = stateUnit state
      next = case item of
        ItemFunction function ->
          unit
            { unitDefined = Set.insert (functionName function) (unitDefined unit),
              unitSignatures = Map.insert (functionName function) (functionSignature function) (unitSignatures unit),
              unitCallSignatures = Map.insert (functionName function) (functionSignature function) (unitCallSignatures unit)
            }
        ItemData value -> unit {unitDefined = Set.insert (dataName value) (unitDefined unit)}
        _ -> unit
  put state {stateUnit = next, stateItemsRev = item : stateItemsRev state}

beginBlock :: Label -> [(Var, Type)] -> LowerM ()
beginBlock = beginBlockWith False

-- | Open a slow-path block that runs rarely, such as a collection.
beginColdBlock :: Label -> [(Var, Type)] -> LowerM ()
beginColdBlock = beginBlockWith True

beginBlockWith :: Bool -> Label -> [(Var, Type)] -> LowerM ()
beginBlockWith cold label parameters = do
  state <- get
  case stateOpen state of
    Just _ -> failWith (LowerUnsupportedExpression "internal: block opened inside another block")
    Nothing -> put state {stateOpen = Just (OpenBlock label parameters [] cold)}

emit :: [Var] -> Operation -> LowerM ()
emit results operation = do
  state <- get
  case stateOpen state of
    Nothing -> failWith (LowerUnsupportedExpression "internal: instruction outside a block")
    Just open -> put state {stateOpen = Just open {openInstructionsRev = Instruction results operation : openInstructionsRev open}}

-- | Emit an operation with one fresh result.
emitValue :: Text -> Type -> Operation -> LowerM Typed
emitValue base ty operation = do
  var <- fresh base
  emit [var] operation
  pure (Typed (OperandVar var) ty)

terminate :: Terminator -> LowerM ()
terminate terminator = do
  state <- get
  case stateOpen state of
    Nothing -> failWith (LowerUnsupportedExpression "internal: terminator outside a block")
    Just open ->
      put
        state
          { stateOpen = Nothing,
            stateBlocksRev = Block (openLabel open) (openParameters open) (reverse (openInstructionsRev open)) terminator (openCold open) : stateBlocksRev state
          }

-- | Collect the blocks emitted since the last function into a function item.
finishFunction :: Symbol -> Linkage -> [(Var, Type)] -> [Type] -> CallingConvention -> LowerM ()
finishFunction symbol linkage parameters results convention = do
  simplify <- getsUnit unitSimplify
  finishFunctionWith (if simplify then simplifyFunction else id) symbol linkage parameters results convention

-- | 'finishFunction' with the given passes.
finishFunctionWith :: (Function -> Function) -> Symbol -> Linkage -> [(Var, Type)] -> [Type] -> CallingConvention -> LowerM ()
finishFunctionWith passes symbol linkage parameters results convention = do
  state <- get
  when (isJust (stateOpen state)) $ failWith (LowerUnsupportedExpression "internal: function finished with an open block")
  put state {stateBlocksRev = [], stateHeapPlaces = Map.empty}
  frames <- getsUnit unitFrameTables
  emitItem
    ( ItemFunction $
        passes
          Function
            { functionName = symbol,
              functionLinkage = linkage,
              functionParameters = parameters,
              functionResults = results,
              functionConvention = convention,
              functionBlocks = reverse (stateBlocksRev state),
              functionInfo = Map.lookup symbol frames
            }
    )

-- Target layout

targetM :: LowerM LowerTarget
targetM = getsUnit unitTarget

-- | The integer type with the width of a capability word.
wordType :: LowerTarget -> Type
wordType target = if lowerWordSize target == 8 then I64 else I32

-- | A slot is 8 bytes on every target. A pointer that lives in a slot
-- travels through @i64@ on a 32-bit target, so the high bytes of the slot
-- are always zero. The region says whether the slot is a field of a heap
-- object or a slot of a frame on the stack of a thread. A slot that can be
-- either, such as the stored field an enter stub of a shared shape loads,
-- is in no region.
loadSlot :: Region -> Text -> Type -> Operand -> Integer -> LowerM Typed
loadSlot region base ty object offset = do
  target <- targetM
  if lowerWordSize target == 8 || ty `notElem` [Ptr, Code]
    then emitValue base ty (Load ty (slotAddress region object offset) (byteAlignment 8))
    else do
      word <- emitValue base I64 (Load I64 (slotAddress region object offset) (byteAlignment 8))
      emitValue base ty (PtrFromInt (typedOperand word))

-- | Load the field of an object that has the given representation. A
-- 'Word32Rep' field is a 32-bit load that is zero-extended. The store wrote
-- the whole slot with zero high bits, so the result is the same as a 64-bit
-- load. The extension shows the zero high bits to the Lir passes. Then
-- 'Aihc.Lir.Simplify.simplifyRotations' can replace shifts of the value with
-- a rotate.
loadField :: Region -> Text -> GrinRep -> Operand -> Integer -> LowerM Typed
loadField region base runtimeRep object offset =
  case runtimeRep of
    Word32Rep -> do
      narrow <- loadSlot region base I32 object offset
      emitValue base I64 (Convert ZExt I32 (typedOperand narrow) I64)
    _ -> loadSlot region base (repType runtimeRep) object offset

-- | A slot load that orders each later load through its result: the
-- header and field zero of an object that another capability can update.
-- See "Memory model" in docs/multi-threaded-rts-design.md.
loadSlotDependent :: Region -> Text -> Type -> Operand -> Integer -> LowerM Typed
loadSlotDependent region base ty object offset = do
  target <- targetM
  if lowerWordSize target == 8 || ty `notElem` [Ptr, Code]
    then emitValue base ty (LoadDependent ty (slotAddress region object offset))
    else do
      word <- emitValue base I64 (LoadDependent I64 (slotAddress region object offset))
      emitValue base ty (PtrFromInt (typedOperand word))

storeSlot :: Region -> Type -> Operand -> Operand -> Integer -> LowerM ()
storeSlot region ty value pointer distance = do
  target <- targetM
  (object, start) <- heapPlace pointer
  let offset = start + distance
  if lowerWordSize target == 8 || ty `notElem` [Ptr, Code]
    then emit [] (Store ty value (slotAddress region object offset) (byteAlignment 8))
    else do
      word <- emitValue "slot" I64 (PtrToInt value)
      emit [] (Store I64 (typedOperand word) (slotAddress region object offset) (byteAlignment 8))

-- | The address of a slot in the given region.
slotAddress :: Region -> Operand -> Integer -> Address
slotAddress region object offset = inRegion region (byteAddress object offset)

-- | The address of a field of a heap object.
heapAddress :: Operand -> Integer -> Address
heapAddress = slotAddress HeapRegion

-- | Thunk headers carry evaluation and waiter bits in their low two bits.
-- Every info table has at least four-byte alignment, including on wasm32.
loadObjectInfo :: Region -> Operand -> LowerM Typed
loadObjectInfo StackRegion object = do
  target <- targetM
  case lowerFrameWord target of
    FrameWordInfo -> snd <$> loadObjectHeader StackRegion object
    FrameWordCode -> do
      -- A pause sets a bit in the word of a frame. See AIHC_FRAME_PROCESSED.
      word <- loadSlot StackRegion "header_word" I64 object 0
      codeWord <- emitValue "code_word" I64 (Binary And I64 (typedOperand word) (OperandLiteral (LitInt (-8))))
      code <- emitValue "code_address" Ptr (PtrFromInt (typedOperand codeWord))
      narrow <- emitValue "info_offset" I32 (LoadInvariant I32 (byteAddress (typedOperand code) (-4)) (byteAlignment 4))
      offset <- emitValue "info_offset" I64 (Convert SExt I32 (typedOperand narrow) I64)
      emitValue "header" Ptr (PtrAdd (typedOperand code) (typedOperand offset))
loadObjectInfo region object = snd <$> loadObjectHeader region object

-- | The header word of an object, with its two low bits, and its info table.
-- The region is the one of the object: a frame is on the stack.
loadObjectHeader :: Region -> Operand -> LowerM (Typed, Typed)
loadObjectHeader region object = loadSlot region "header_word" I64 object 0 >>= headerTable

-- | The header word and the info table of an object that another capability
-- can claim or update. The load does not order the load of field zero after
-- it, because that address does not depend on the header word. The inline
-- evaluation check therefore has an acquire fence before it reads field
-- zero.
loadObjectHeaderDependent :: Region -> Operand -> LowerM (Typed, Typed)
loadObjectHeaderDependent region object = loadSlotDependent region "header_word" I64 object 0 >>= headerTable

-- | The info table of an evaluated constructor. Only a thunk header carries
-- the two low bits, so the header of a constructor or a closure needs no
-- mask. The pointer has the given tag.
loadConstructorInfo :: Integer -> Operand -> LowerM Typed
loadConstructorInfo tag object = do
  header <- loadSlot HeapRegion "header_word" I64 object (negate tag)
  emitValue "header" Ptr (PtrFromInt (typedOperand header))

-- | The info table of a header word of a heap object. In a program with an
-- enumeration, the header can be a tag word, and then the array of the program
-- gives the table. See 'headerTagWord'.
heapInfoTable :: LowerEnv -> Operand -> LowerM Typed
heapInfoTable env word
  | isNothing (envEnumeration env) = snd <$> headerTable (Typed word I64)
  | otherwise = do
      target <- targetM
      numberedLabel <- freshLabel "info_numbered"
      addressLabel <- freshLabel "info_address"
      doneLabel <- freshLabel "info_done"
      isTagWord <- headerIsTagWord word
      terminate (Branch isTagWord (Target numberedLabel []) (Target addressLabel []))
      beginBlock numberedLabel []
      number <- headerNumber word
      offset <- emitValue "info_offset" I64 (Binary Mul I64 (typedOperand number) (OperandLiteral (LitInt (toInteger (lowerWordSize target)))))
      requireExternData programInfosSymbol
      place <- emitValue "info_place" Ptr (PtrAdd (OperandLiteral (LitSymbol programInfosSymbol)) (typedOperand offset))
      numbered <- emitValue "header" Ptr (LoadInvariant Ptr (byteAddress (typedOperand place) 0) (wordAlignment 1))
      terminate (Jump (Target doneLabel [typedOperand numbered]))
      beginBlock addressLabel []
      (_, address) <- headerTable (Typed word I64)
      terminate (Jump (Target doneLabel [typedOperand address]))
      result <- fresh "header"
      beginBlock doneLabel [(result, Ptr)]
      pure (Typed (OperandVar result) Ptr)

-- | The number of the info table in a tag word. The high half of the tag word
-- of a thunk has the place of its entry.
headerNumber :: Operand -> LowerM Typed
headerNumber word = do
  shifted <- emitValue "info_shifted" I64 (Binary ShrU I64 word (OperandLiteral (LitInt (toInteger headerNumberShift))))
  emitValue "info_number" I64 (Binary And I64 (typedOperand shifted) (OperandLiteral (LitInt (2 ^ (17 :: Int) - 1))))

headerIsTagWord :: Operand -> LowerM Operand
headerIsTagWord word = do
  bit' <- emitValue "tag_word_bit" I64 (Binary And I64 word (OperandLiteral (LitInt headerTagBit)))
  typedOperand <$> emitValue "tag_word" I1 (Compare Ne I64 (typedOperand bit') (OperandLiteral (LitInt 0)))

-- | The number of the constructor of an evaluated value in its data
-- declaration. The object is behind a pointer with the given tag, and the
-- pointer does not give the number.
loadConstructorIndex :: LowerEnv -> Integer -> Operand -> LowerM Typed
loadConstructorIndex env tag object
  | isNothing (envEnumeration env) = loadConstructorInfo tag object >>= loadInfoConstructorIndex . typedOperand
  | otherwise = do
      header <- loadSlot HeapRegion "header_word" I64 object (negate tag)
      heapInfoTable env (typedOperand header) >>= loadInfoConstructorIndex . typedOperand

headerTable :: Typed -> LowerM (Typed, Typed)
headerTable header = do
  info <- emitValue "info_word" I64 (Binary And I64 (typedOperand header) (OperandLiteral (LitInt (-4))))
  table <- emitValue "header" Ptr (PtrFromInt (typedOperand info))
  pure (header, table)

-- | Byte field @index@ of an info table as an @i64@. The byte fields follow
-- the word fields. An info table never changes, so the loads of its fields
-- are invariant loads. The header word of the object is not: an update
-- rewrites it.
loadInfoByte :: Text -> Operand -> Int -> LowerM Typed
loadInfoByte base header index = do
  target <- targetM
  let offset = toInteger (lowerWordSize target * infoWordFieldCount + index)
  value <- emitValue base I8 (LoadInvariant I8 (byteAddress header offset) (byteAlignment 1))
  emitValue base I64 (Convert ZExt I8 (typedOperand value) I64)

-- | A 16-bit field of an info table, at a byte offset after the word fields.
loadInfoHalf :: Text -> Operand -> Int -> LowerM Typed
loadInfoHalf base header index = do
  target <- targetM
  let offset = toInteger (lowerWordSize target * infoWordFieldCount + index)
  value <- emitValue base I16 (LoadInvariant I16 (byteAddress header offset) (byteAlignment 2))
  emitValue base I64 (Convert ZExt I16 (typedOperand value) I64)

-- | The field count of an info table.
loadInfoFieldCount :: Text -> Operand -> LowerM Typed
loadInfoFieldCount base header = loadInfoHalf base header infoFieldCountOffset

-- | The constructor index of an info table. It follows the byte fields.
loadInfoConstructorIndex :: Operand -> LowerM Typed
loadInfoConstructorIndex header = loadInfoHalf "constructor_index" header infoConstructorIndexOffset

-- | A @code@ field of an info table.
loadInfoCode :: Text -> Operand -> Int -> LowerM Typed
loadInfoCode base header index = do
  target <- targetM
  let width = lowerWordSize target
  emitValue base Code (LoadInvariant Code (byteAddress header (toInteger (width * index))) (wordAlignment 1))

-- | A word-sized integer field of a data object.
wordField :: LowerTarget -> Integer -> DataField
wordField target = DataInt (wordType target)

-- | A pointer stored in an 8-byte slot of a static object.
slotPointerFields :: LowerTarget -> DataField -> [DataField]
slotPointerFields target field
  | lowerWordSize target == 8 = [field]
  | otherwise = [field, DataInt I32 0]

-- | The exit-code field follows the machine pointer.
capabilityExitCodeOffset :: LowerTarget -> Integer
capabilityExitCodeOffset = toInteger . lowerWordSize

-- | The bump pointer of the heap, the field after the exit code. A pointer
-- field, so its offset follows the target word size.
capabilityHeapNextOffset :: LowerTarget -> Integer
capabilityHeapNextOffset target = capabilityExitCodeOffset target + toInteger (lowerWordSize target)

-- | The end of the space the bump pointer runs into, the field after it. A
-- reservation compares the two itself and only calls the runtime when the
-- words it wants do not fit.
capabilityHeapLimitOffset :: LowerTarget -> Integer
capabilityHeapLimitOffset target = capabilityHeapNextOffset target + toInteger (lowerWordSize target)

-- | The first free byte of the stack of the running thread, the field after
-- the end of the space. The field holds the stack pointer only while a C
-- call can read it. See 'Context'.
capabilityStackNextOffset :: LowerTarget -> Integer
capabilityStackNextOffset target = capabilityHeapLimitOffset target + toInteger (lowerWordSize target)

-- | The top frame of a promotion, after the nursery size. See
-- 'storePauseTop'.
capabilityPauseTopOffset :: LowerTarget -> Integer
capabilityPauseTopOffset target = 6 * toInteger (lowerWordSize target) + 16

-- | The code of the function that started last, after the top frame of a
-- promotion. Only a unit with cost centres stores it: the descriptor of the
-- cost centre. See 'storeCostCentreEntry'.
capabilityProfileCodeOffset :: LowerTarget -> Integer
capabilityProfileCodeOffset target = capabilityPauseTopOffset target + toInteger (lowerWordSize target)

-- | The continuation of the function that started last, after its code.
capabilityProfileFrameOffset :: LowerTarget -> Integer
capabilityProfileFrameOffset target = capabilityProfileCodeOffset target + toInteger (lowerWordSize target)

-- | The end of the stack chunk of the running thread, after the continuation
-- of the profile. A push compares the new stack pointer with it. See
-- 'Context'.
capabilityStackLimitOffset :: LowerTarget -> Integer
capabilityStackLimitOffset target = capabilityProfileFrameOffset target + toInteger (lowerWordSize target)

-- | The position of the capability in the array of the machine, after the
-- end of the stack chunk. The ticky counters read it. See 'countTickyEntry'.
capabilityIndexOffset :: LowerTarget -> Integer
capabilityIndexOffset target = capabilityStackLimitOffset target + toInteger (lowerWordSize target)

-- | The replay slots, after the position of the capability: the code of a
-- function and its arguments. See 'HelperCollectReplay'.
capabilityReplaySlotsOffset :: LowerTarget -> Integer
capabilityReplaySlotsOffset target = capabilityIndexOffset target + 8

-- | The most arguments of a function that can run again from its entry. The
-- capability has a slot for each of them and for the code. See
-- AIHC_REPLAY_ARGUMENT_LIMIT in the runtime.
replayArgumentLimit :: Int
replayArgumentLimit = 128

-- | The nursery base follows the stack pointer.
capabilityHeapStartOffset :: LowerTarget -> Integer
capabilityHeapStartOffset target = 5 * toInteger (lowerWordSize target)

-- | The nursery size follows seven pointer fields, with 8-byte alignment.
capabilityNurseryBytesOffset :: LowerTarget -> Integer
capabilityNurseryBytesOffset target = 6 * toInteger (lowerWordSize target) + 8

-- | The size and the alignment of a thread stack chunk. See
-- @aihc_runtime_internal.h@.
stackChunkBytes :: Integer
stackChunkBytes = 4096

-- | The forward frame that the slow path of a push puts at the start of a
-- new chunk: a header and the parent in the chunk below. Must agree with
-- @AIHC_STACK_CHUNK_FORWARD_BYTES@.
stackChunkForwardBytes :: Integer
stackChunkForwardBytes = 16

-- Context

-- | The capability of the running thread, a parameter of the context.
capabilityOperand :: Context -> LowerM Operand
capabilityOperand = pure . contextBase

-- | Load the heap limit from the capability. A remote store to the field
-- makes the next heap check fail.
loadHeapLimit :: Context -> LowerM Operand
loadHeapLimit context = do
  target <- targetM
  typedOperand <$> emitValue "hp_limit" Ptr (Load Ptr (byteAddress (contextBase context) (capabilityHeapLimitOffset target)) (wordAlignment 1))

-- | Load the stack limit from the capability.
loadStackLimit :: Context -> LowerM Operand
loadStackLimit context = do
  target <- targetM
  typedOperand <$> emitValue "sp_limit" Ptr (Load Ptr (byteAddress (contextBase context) (capabilityStackLimitOffset target)) (wordAlignment 1))

currentCapability :: LowerM Operand
currentCapability = currentContext >>= capabilityOperand

-- | The write barrier before a pointer store into an existing object.
-- A store into the local nursery needs no runtime call.
-- Its aligned base and size come from the capability of the stack chunk.
-- The call allocates nothing and reads no context, so it needs no sync.
-- | The write barrier of a store into an object. The cold call also takes
-- the value that the site stores, so the runtime can count an escape.
emitWriteBarrier :: FunctionCtx -> Operand -> Operand -> LowerM Operand
emitWriteBarrier ctx object = emitBarrier ctx object Nothing

-- | The write barrier of a store into a boxed array. The cold call takes
-- the index of the element: a large array keeps a card for each run of
-- elements, and the runtime marks the card of the store.
emitWriteBarrierAt :: FunctionCtx -> Operand -> Operand -> Operand -> LowerM Operand
emitWriteBarrierAt ctx object index = emitBarrier ctx object (Just index)

-- | The result is the value to store: the value, or its global copy when
-- the store is an escape. When the promotion of the value needs a
-- collection, the cold path collects at the safepoint of the store and
-- runs the store again.
emitBarrier :: FunctionCtx -> Operand -> Maybe Operand -> Operand -> LowerM Operand
emitBarrier ctx object index value = do
  target <- targetM
  capability <- currentCapability
  objectWord <- emitValue "object_word" I64 (PtrToInt object)
  start <- emitValue "nursery_start" Ptr (Load Ptr (byteAddress capability (capabilityHeapStartOffset target)) (wordAlignment 1))
  startWord <- emitValue "nursery_start_word" I64 (PtrToInt (typedOperand start))
  offset <- emitValue "nursery_offset" I64 (Binary Xor I64 (typedOperand objectWord) (typedOperand startWord))
  bytes <- emitValue "nursery_bytes" I64 (Load I64 (byteAddress capability (capabilityNurseryBytesOffset target)) (byteAlignment 8))
  young <- emitValue "young" I1 (Compare LtU I64 (typedOperand offset) (typedOperand bytes))
  old <- freshLabel "barrier_old"
  done <- freshLabel "barrier_done"
  terminate (Branch (typedOperand young) (Target done [value]) (Target old []))
  beginColdBlock old []
  storePauseTop capability
  stored <- case index of
    Nothing -> callRuntime "aihc_write_barrier_store" [Ptr, Ptr, I64] [I64] [capability, object, value]
    Just element -> callRuntime "aihc_write_barrier_store_at" [Ptr, Ptr, I64, I64] [I64] [capability, object, element, value]
  collect <- emitValue "barrier_escape" I1 (Compare Eq I64 stored (OperandLiteral (LitInt 1)))
  escapeCollectWhen ctx collect
  -- The cold path lowers the heap limit when the barrier work reaches its
  -- budget, so the next reservation collects. The reservation loads the
  -- limit from the capability. See "Remembered set and mark buffer" in
  -- docs/multi-threaded-rts-design.md.
  terminate (Jump (Target done [stored]))
  storedVar <- fresh "stored"
  beginBlock done [(storedVar, I64)]
  pure (OperandVar storedVar)

-- | The block of a store safepoint. Its parameters are the live roots and
-- the heap context, and the store follows it. See 'Safepoint'.
beginSafepoint :: FunctionCtx -> ValueEnv -> [GrinVar] -> Maybe GrinValue -> [GrinValue] -> LowerM ValueEnv
beginSafepoint ctx env vars top roots = do
  rootOperands <- mapM (pointerValue ctx env) roots
  -- A frame does not move, so the operand stays valid after a collection.
  topOperand <- traverse (pointerValue ctx env) top
  context <- currentContext
  label <- freshLabel "safepoint"
  parameters <- mapM (fresh . varBase) vars
  heap <- fresh "hp"
  terminate (Jump (Target label (rootOperands <> [contextHeap context])))
  beginBlock label ([(parameter, Ptr) | parameter <- parameters] <> [(heap, Ptr)])
  setContext context {contextHeap = OperandVar heap}
  modify' (\state -> state {stateSafepoint = Just (Safepoint label (map OperandVar parameters) topOperand)})
  pure (Map.fromList [(var, Typed (OperandVar parameter) Ptr) | (var, parameter) <- zip vars parameters] `Map.union` env)

-- | Give the capability the top frame of the thread before a call whose
-- promotion runs the pause walk from it. A null top frame makes the
-- promotion collect for a young thunk.
storePauseTop :: Operand -> LowerM ()
storePauseTop capability = do
  target <- targetM
  top <- gets (maybe Nothing safepointTop . stateSafepoint)
  emit [] (Store Ptr (fromMaybe (OperandLiteral LitNull) top) (byteAddress capability (capabilityPauseTopOffset target)) (wordAlignment 1))

-- | When the flag is set, collect at the safepoint of the store: spill its
-- roots, run the collection that moves every young survivor into gen2,
-- and run the store again from the safepoint with the relocated roots.
escapeCollectWhen :: FunctionCtx -> Typed -> LowerM ()
escapeCollectWhen ctx flag = do
  safepoint <- gets stateSafepoint >>= maybe (failWith (LowerUnsupportedExpression "internal: an escaping store without a safepoint")) pure
  context <- currentContext
  collect <- freshLabel "escape_collect"
  continue <- freshLabel "escape_done"
  terminate (Branch (typedOperand flag) (Target collect []) (Target continue []))
  beginColdBlock collect []
  let roots = safepointRoots safepoint
  array <-
    case (roots, ctxRoots ctx) of
      ([], _) -> pure (OperandLiteral LitNull)
      (_, Just array) -> pure array
      _ -> failWith (LowerUnsupportedExpression "internal: roots without a root array")
  forM_ (zip [0 :: Int ..] roots) $ \(index, root) ->
    storeSlot AnyRegion Ptr root array (toInteger (8 * index))
  capability <- capabilityOperand context
  storeContext capability context
  srt <- useSrt ctx
  _ <- callRuntime "aihc_escape_collect" [Ptr, I64, Ptr, Ptr] [] [capability, OperandLiteral (LitInt (toInteger (length roots))), array, srt]
  relocated <- forM (zip [0 :: Int ..] roots) $ \(index, _) ->
    loadSlot AnyRegion "root" Ptr array (toInteger (8 * index))
  collected <- loadHeapContext capability context
  terminate (Jump (Target (safepointLabel safepoint) (map typedOperand relocated <> [contextHeap collected])))
  beginBlock continue []
  modify' (\state -> state {stateSafepoint = Nothing})

-- | Fresh parameters for a context.
freshContext :: LowerM (Context, [(Var, Type)])
freshContext = do
  vars <- mapM fresh ["hp", "sp", "base"]
  case map OperandVar vars of
    [heap, stack, base] -> pure (Context heap stack base, zip vars contextTypes)
    _ -> failWith (LowerUnsupportedExpression "internal: context arity")

-- | The context of the code under construction.
currentContext :: LowerM Context
currentContext = gets stateContext >>= maybe (failWith (LowerUnsupportedExpression "internal: code without a context")) pure

-- | Set the context of the code under construction.
-- The room above the stack pointer is known only for the stack pointer that
-- the check read, so a new stack pointer has no known room.
setContext :: Context -> LowerM ()
setContext context = modify' $ \state ->
  state
    { stateContext = Just context,
      stateStackRoom = if fmap contextStack (stateContext state) == Just (contextStack context) then stateStackRoom state else 0
    }

-- | Compile one branch. The next branch starts with the context this branch
-- started with.
branchWith :: LowerM value -> LowerM value
branchWith action = do
  context <- gets stateContext
  replay <- gets stateReplay
  room <- gets stateStackRoom
  result <- action
  modify' (\state -> state {stateContext = context, stateReplay = replay, stateStackRoom = room})
  pure result

-- | The code under construction can have an effect from here on, so the
-- function cannot run again from its entry. See 'Replay'.
endReplay :: LowerM ()
endReplay = modify' (\state -> state {stateReplay = Nothing})

-- | Give the capability the heap pointer and the stack pointer before a C call
-- that can read them.
storeContext :: Operand -> Context -> LowerM ()
storeContext capability context = do
  target <- targetM
  emit [] (Store Ptr (contextHeap context) (byteAddress capability (capabilityHeapNextOffset target)) (wordAlignment 1))
  emit [] (Store Ptr (contextStack context) (byteAddress capability (capabilityStackNextOffset target)) (wordAlignment 1))

-- | Load the heap pointer of the capability after a C call that can
-- allocate or collect.
loadHeapContext :: Operand -> Context -> LowerM Context
loadHeapContext capability context = do
  target <- targetM
  heap <- emitValue "hp" Ptr (Load Ptr (byteAddress capability (capabilityHeapNextOffset target)) (wordAlignment 1))
  pure context {contextHeap = typedOperand heap}

-- | Load the whole context of the capability, where C code gives control to
-- Haskell code. The runtime keeps the stack limit of the capability.
loadContext :: Operand -> LowerM Context
loadContext capability = do
  target <- targetM
  stack <- emitValue "sp" Ptr (Load Ptr (byteAddress capability (capabilityStackNextOffset target)) (wordAlignment 1))
  loadHeapContext capability (Context (OperandLiteral LitNull) (typedOperand stack) capability)

-- | The end of the stack chunk that holds an address.
chunkEnd :: Operand -> LowerM Operand
chunkEnd address = do
  word <- emitValue "chunk_word" I64 (PtrToInt address)
  last' <- emitValue "chunk_last" I64 (Binary Or I64 (typedOperand word) (OperandLiteral (LitInt (stackChunkBytes - 1))))
  end <- emitValue "chunk_end" I64 (Binary Add I64 (typedOperand last') (OperandLiteral (LitInt 1)))
  typedOperand <$> emitValue "sp_limit" Ptr (PtrFromInt (typedOperand end))

-- | Store the context of the code under construction to the capability.
syncCapability :: Operand -> LowerM ()
syncCapability capability = currentContext >>= storeContext capability

-- | Load the heap pointer into the context of the code under construction.
reloadHeap :: Operand -> LowerM ()
reloadHeap capability = currentContext >>= loadHeapContext capability >>= setContext

-- | A C call that can allocate, collect, or read the stack pointer. The
-- capability gets the context before the call, and the heap pointer comes
-- back after it. A C call without the capability cannot see
-- the context, so it needs neither step.
callSynced :: Operand -> Text -> [Type] -> [Type] -> [Operand] -> LowerM Operand
callSynced capability name parameters results arguments = do
  syncCapability capability
  result <- callRuntime name parameters results arguments
  reloadHeap capability
  pure result

-- | The context, the first arguments of each transfer to Haskell code.
runningArguments :: LowerM [Operand]
runningArguments = contextOperands <$> currentContext

-- Coercion

-- | Convert a typed operand to a type. Pointers and words convert both ways.
-- Narrow C integers widen with sign extension and narrow with truncation.
coerce :: Type -> Typed -> LowerM Operand
coerce ty (Typed operand actual)
  | ty == actual = pure operand
  | otherwise =
      case (actual, ty) of
        (Ptr, I64) -> result (PtrToInt operand)
        (I64, Ptr) -> result (PtrFromInt operand)
        (I64, I8) -> result (Convert Trunc I64 operand I8)
        (I64, I16) -> result (Convert Trunc I64 operand I16)
        (I64, I32) -> result (Convert Trunc I64 operand I32)
        (I32, I64) -> result (Convert SExt I32 operand I64)
        (Ptr, I32) -> do
          word <- result (PtrToInt operand)
          result (Convert Trunc I64 word I32)
        (I32, Ptr) -> do
          word <- result (Convert SExt I32 operand I64)
          result (PtrFromInt word)
        -- A Float# value travels as its bit pattern in the low 32 bits of an
        -- integer slot, and a Double# value as its 64-bit pattern, so the C
        -- ABI reads them as floats rather than converting the number.
        (I64, F64) -> result (Convert Bitcast I64 operand F64)
        (I64, F32) -> do
          narrow <- typedOperand <$> emitValue "coerced" I32 (Convert Trunc I64 operand I32)
          result (Convert Bitcast I32 narrow F32)
        _ -> failWith (LowerUnsupportedValue ("cannot convert " <> T.pack (show actual) <> " to " <> T.pack (show ty)))
  where
    result operation = typedOperand <$> emitValue "coerced" ty operation

coerceTo :: Type -> Typed -> LowerM Typed
coerceTo ty typed = (`Typed` ty) <$> coerce ty typed

-- Unit lowering

-- | Lower the functions, the static objects, the info tables, the enter
-- stubs, the static reference tables, and the address literals of the
-- program.
lowerUnitItems :: LowerUnit -> LowerM ()
lowerUnitItems (LowerUnit env program) = sequence_ (lowerUnitActions env program)

-- | Each action produces one function or data item, or an info table and stub.
lowerUnitActions :: LowerEnv -> GrinProgram -> [LowerM ()]
lowerUnitActions env program =
  unitChecks actions
    <> map weightedAction (unitGroups actions)
    <> unitObjects actions
    <> [unitTables actions]
    <> unitLiterals actions
    <> [lowerAllocationProfile | lowerProfileAllocations (envOptions env), lowerUnitKind (envOptions env) == LibraryUnit]
    <> [lowerTickyTable | lowerTicky (envOptions env), lowerUnitKind (envOptions env) == LibraryUnit]
    <> [lowerCoverageTables]
    <> [lowerCostCentres | lowerProfileCostCentres (envOptions env), lowerUnitKind (envOptions env) == LibraryUnit]
    <> [lowerInfoSources | lowerInfoTableMap (envOptions env), lowerUnitKind (envOptions env) == LibraryUnit]
  where
    actions = unitActions env program

-- | The conversion actions of one unit, by kind. See 'lowerUnitActions'.
data UnitActions = UnitActions
  { unitChecks :: ![LowerM ()],
    -- | Each function group, with the size of its GRIN code.
    unitGroups :: ![Weighted],
    -- | The static objects, the info tables, the callback pools, and the
    -- entries of the foreign exports.
    unitObjects :: ![LowerM ()],
    unitTables :: !(LowerM ()),
    -- | The @Addr#@ literals.
    unitLiterals :: ![LowerM ()]
  }

unitActions :: LowerEnv -> GrinProgram -> UnitActions
unitActions env program@(GrinProgram _ _ _ _ functions _ _ _ _) =
  UnitActions
    { unitChecks = [mapM_ failWith (programRepError program)],
      unitGroups =
        [ Weighted (envSymbol env (grinFunctionName function)) (sum (map (grinExprSizeOf . grinFunctionBody) (function : members function <> copies))) (lowerFunctionGroup env function (members function) copies)
        | function <- functions,
          grinFunctionName function `Set.notMember` envForwardingFunctions env,
          grinFunctionName function `Set.notMember` grouped,
          let copies = copiedContinuations env byName grouped (grinFunctionName function : map grinFunctionName (members function))
        ],
      unitObjects =
        map (lowerStaticObject env) (programStaticObjects program)
          <> map lowerInfo (envInfos env)
          <> [lowerCallbackPool call signature | call <- grinForeignCalls program, GrinForeignWrapper signature <- [grinForeignCallTarget call]]
          <> [lowerEnumerationEntries env enumeration | Just enumeration <- [envEnumeration env], lowerUnitKind (envOptions env) == LibraryUnit]
          <> [lowerForeignExportEntry call | call <- grinForeignCalls program, GrinForeignExport <- [grinForeignCallTarget call]],
      unitTables = lowerStaticReferenceTables env,
      unitLiterals = [emitItem (ItemData (DataItem symbol Internal False 1 0 [DataBytes bytes, DataInt I8 0])) | (bytes, symbol) <- Map.toAscList (envAddrLiterals env)]
    }
  where
    absorbed = tailCallCallers env program
    byName = Map.fromList [(grinFunctionName function, function) | function <- functions]
    groups = tailCallGroups absorbed [grinFunctionName function | function <- functions]
    grouped = Set.fromList (concat (Map.elems groups))
    members function = [byName Map.! member | member <- Map.findWithDefault [] (grinFunctionName function) groups]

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
  | not (lowerCopyContinuations (envOptions env)) = []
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
grinExprSizeOf expression =
  1 + case expression of
    GrinBind _ value body -> grinExprSizeOf value + grinExprSizeOf body
    GrinStoreRec _ body -> grinExprSizeOf body
    GrinStoreRecUnchecked _ body -> grinExprSizeOf body
    GrinIfWhnf _ ready slow -> grinExprSizeOf ready + grinExprSizeOf slow
    GrinCase _ _ alternatives -> sum (map (grinExprSizeOf . grinAltRhs) alternatives)
    _ -> 0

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

-- | Lower a function together with the functions that only it reaches by
-- tail calls, and merge their Lir functions into one. See
-- 'mergeTailCallees'. When the merge is not possible, the functions stay
-- apart. A function without such callees still gets its tail calls of
-- itself as the jump of a loop. The merged blocks pass on many values that
-- do not change, thus 'eliminateRedundantBlockParameters' removes those
-- parameters. The object writer compiles each item as the lowering emits
-- it, without 'Aihc.Lir.Inline.prepareModule', thus the pass runs here.
--
-- The merge examines only the items that this group emits. Only the group
-- names its members (see 'tailCallCallers'), so the items of other groups
-- do not change the result. A lowering of a full module keeps all of its
-- items until the end. If the merge examined all of them, the time to lower
-- a module would be quadratic in the number of its functions.
lowerFunctionGroup :: LowerEnv -> GrinFunction -> [GrinFunction] -> [GrinFunction] -> LowerM ()
lowerFunctionGroup env root members copies = do
  before <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = []})
  lowerFunctionGroupItems env root members copies
  items <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = []})
  forM_ (reverse items) $ \item -> do
    case item of
      ItemFunction function -> mapM_ (uncurry lowerEnterStub) (Map.lookup (functionName function) (envEnterStubs env))
      _ -> pure ()
    modify' (\state -> state {stateItemsRev = item : stateItemsRev state})
  modify' (\state -> state {stateItemsRev = stateItemsRev state <> before})

-- | The work of 'lowerFunctionGroup' on a state that holds only the items of
-- the group.
lowerFunctionGroupItems :: LowerEnv -> GrinFunction -> [GrinFunction] -> [GrinFunction] -> LowerM ()
lowerFunctionGroupItems env root members copies = do
  mapM_ (lowerFunction env) (root : members)
  copyFunctions <- if null copies then pure [] else lowerCopies env copies
  items <- gets stateItemsRev
  let rootSymbol = envSymbol env (grinFunctionName root)
      memberSymbols = map (envSymbol env . grinFunctionName) members
      memberSet = Set.fromList memberSymbols
      emitted = Map.fromList [(functionName function, function) | ItemFunction function <- items]
      grouped item = case item of
        ItemFunction function -> functionName function == rootSymbol || Set.member (functionName function) memberSet
        _ -> False
      namesMember item = not (Set.null (Set.intersection memberSet (itemSymbols item)))
      merged = do
        rootFunction <- Map.lookup rootSymbol emitted
        memberFunctions <- mapM (`Map.lookup` emitted) memberSymbols
        if any namesMember (filter (not . grouped) items)
          then Nothing
          else
            (if null copyFunctions then Nothing else mergeTailCallees rootFunction (memberFunctions <> copyFunctions))
              <|> mergeTailCallees rootFunction memberFunctions
  case merged of
    Nothing -> pure ()
    Just function ->
      modify' $ \state ->
        state
          { stateItemsRev =
              [ if isRoot item then ItemFunction (eliminateRedundantBlockParameters function) else item
              | item <- stateItemsRev state,
                not (isMember item)
              ]
          }
      where
        isRoot item = case item of
          ItemFunction candidate -> functionName candidate == rootSymbol
          _ -> False
        isMember item = case item of
          ItemFunction candidate -> Set.member (functionName candidate) memberSet
          _ -> False
  where
    itemSymbols item = case item of
      ItemFunction function ->
        Set.fromList
          ( concat
              [ [named | instruction <- blockInstructions block, Call named _ <- [instructionOperation instruction]]
                  <> [named | TailCall named _ <- [blockTerminator block]]
                  <> [named | OperandLiteral (LitSymbol named) <- blockOperands block]
              | block <- functionBlocks function
              ]
          )
      ItemData value -> Set.fromList [named | DataSymbol named _ <- dataFields value]
      _ -> Set.empty
    blockOperands block =
      concatMap (getConst . forOperationOperands (\value -> Const [value]) . instructionOperation) (blockInstructions block)
        <> getConst (forTerminatorOperands (\value -> Const [value]) (blockTerminator block))

-- | Aggregate representations describe results, never individual slots.
-- | A slot holds one scalar.
slotRepError :: GrinRep -> Maybe LowerError
slotRepError representation =
  case representation of
    SumRep {} -> Just (LowerUnsupportedRuntimeRep representation)
    TupleRep {} -> Just (LowerUnsupportedRuntimeRep representation)
    _ -> runtimeRepError representation

runtimeRepError :: GrinRep -> Maybe LowerError
runtimeRepError runtimeRep =
  case runtimeRep of
    VecRep {} -> Just (LowerUnsupportedRuntimeRep runtimeRep)
    TupleRep reps -> firstError runtimeRepError reps
    SumRep reps -> firstError runtimeRepError reps
    _ -> Nothing

-- | The header of an object of an info table in a program with an
-- enumeration. The word has the facts that the collector and the compiled
-- code read most, so they do not read the info table. AIHC_HEADER_TAG_WORD in
-- @aihc_runtime.h@ gives the layout.
headerTagWord :: RuntimeInfo -> Integer -> Integer
headerTagWord info number =
  headerTagBit
    + (if isJust (infoSrt info) then 8 else 0)
    + 2 ^ headerKindShift * toInteger kind
    + 2 ^ (6 :: Int) * shape
    + 2 ^ headerNumberShift * number
    + (if kind == runtimeObjectThunk then 2 ^ headerEntryShift * (0x5a000000 + number) else 0)
  where
    kind = infoObjectKind info
    fields = infoFields info
    -- A partial constructor keeps its field count in field zero.
    shape
      | length fields > 8 || kind == runtimeObjectPartialConstructor = 0
      | otherwise = foldr (\field rest -> 2 * rest + (if isPointerRuntimeRep field then 1 else 0)) 1 fields

-- | The bit that is one in a tag word and zero in the address of an info
-- table.
headerTagBit :: Integer
headerTagBit = 4

-- | The place of the high half of a tag word. For a thunk, it is the distance
-- from 'programInfosSymbol' to the entry. The compiler writes a mark and the
-- number of the table, and a script puts the distance into the program.
headerEntryShift :: Int
headerEntryShift = 32

headerKindShift, headerNumberShift :: Int
headerKindShift = 4
headerNumberShift = 15

-- | The header of a new object of an info table: the tag word, or the address
-- of the table.
infoHeader :: LowerEnv -> Symbol -> Typed
infoHeader env symbol = case Map.lookup symbol (envHeaderWords env) of
  Just word -> Typed (OperandLiteral (LitInt word)) I64
  Nothing -> Typed (OperandLiteral (LitSymbol symbol)) Ptr

-- | The low half of a tag word. It is different for each table.
lowHeader :: Typed -> Typed
lowHeader header = case header of
  Typed (OperandLiteral (LitInt word)) I64 -> Typed (OperandLiteral (LitInt (word `mod` 2 ^ headerEntryShift))) I32
  _ -> header

-- | The pointer bitmap one info table describes.
infoBitmap :: RuntimeInfo -> BS.ByteString
infoBitmap info = BS.pack [if isPointerRuntimeRep field then 1 else 0 | field <- infoLayout info]

-- | The array holding one pointer bitmap, emitted once per distinct bitmap.
--
-- Info tables share an array whenever their bitmaps agree, which is often:
-- the application stages of an arity-n constructor ask between them for every
-- prefix of one layout, and those prefixes repeat across every constructor
-- built the same way. Naming the arrays after the info tables that wanted
-- them would keep one array per stage, and each such name spells out the
-- mangled constructor name -- hundreds of bytes for a wide tuple, where the
-- symbol costs far more than the handful of bytes it points at.
internBitmap :: BS.ByteString -> LowerM (Maybe Symbol)
internBitmap bytes
  | BS.null bytes = pure Nothing
  | otherwise = do
      known <- getsUnit unitBitmaps
      case Map.lookup bytes known of
        Just symbol -> pure (Just symbol)
        Nothing -> do
          let symbol = Symbol ("aihc_lir_bitmap_" <> T.pack (show (Map.size known)))
          modifyUnit (\unit -> unit {unitBitmaps = Map.insert bytes symbol (unitBitmaps unit)})
          emitItem (ItemData (DataItem symbol Internal False 1 0 [DataBytes bytes]))
          pure (Just symbol)

lowerInfo :: RuntimeInfo -> LowerM ()
lowerInfo info = do
  target <- targetM
  let fields = infoFields info
      byte = DataInt I8 . toInteger
  when (length fields > infoFieldCountLimit) $
    failWith (LowerUnsupportedValue ("an object with more than 65535 fields: " <> unSymbol (infoSymbol info) <> T.pack (" (" <> show (length fields) <> " fields)") <> maybe "" ((" for " <>) . unSymbol . enterTarget) (infoEnter info)))
  when (infoRemainingArity info > infoByteFieldLimit) $
    failWith (LowerUnsupportedValue ("a function with more than 255 arguments: " <> unSymbol (infoSymbol info)))
  when (infoConstructorIndex info > infoConstructorIndexLimit) $
    failWith (LowerUnsupportedValue ("a data type with more than 65535 constructors: " <> unSymbol (infoSymbol info)))
  let hasNext = infoHasNext (infoObjectKind info) (infoRemainingArity info)
  when (maybe False (>= 2 ^ (8 * lowerWordSize target)) (infoDispatch info)) $
    failWith (LowerUnsupportedValue ("a program with too many info tables: " <> unSymbol (infoSymbol info)))
  when (isJust (infoNext info) && not hasNext) $
    failWith (LowerUnsupportedValue ("an info table with a next stage that its kind does not allow: " <> unSymbol (infoSymbol info)))
  bitmap <- internBitmap (infoBitmap info)
  entry <- case infoEnter info of
    Nothing | infoFrameKind info == Just ContinuationFrameForward, lowerFrameWord target == FrameWordCode -> Just <$> lowerForwardStub (infoSymbol info)
    enter -> traverse (enterFunction (infoSymbol info)) enter
  mapping <- getsUnit unitInfoTableMap
  forM_ (infoSource info) $ \source ->
    when mapping $
      modifyUnit (\unit -> unit {unitInfoSources = (infoSymbol info, source) : unitInfoSources unit})
  profiling <- getsUnit unitProfileCostCentres
  costCentre <- case infoCostCentre info of
    Just name | profiling, not hasNext -> Just <$> costCentreSymbol name
    _ -> pure Nothing
  emitItem
    ( ItemData
        DataItem
          { dataName = infoSymbol info,
            dataLinkage = infoLinkage info,
            dataMutable = False,
            dataAlignment = infoAlignment,
            dataTag = 0,
            dataFields =
              [ infoIdentity info,
                maybe DataNull (`DataSymbol` 0) bitmap,
                maybe (DataCode entry) (wordField target) (infoDispatch info),
                maybe DataNull (`DataSymbol` 0) (infoSrt info),
                DataInt I16 (toInteger (length fields)),
                byte (infoRemainingArity info),
                byte (continuationFrameKindCode (infoFrameKind info)),
                DataInt I8 (objectKindNeedsEval (infoObjectKind info)),
                byte (infoObjectKind info),
                DataInt I16 (infoConstructorIndexField (infoObjectKind info) (infoConstructorIndex info))
              ]
                <> [maybe DataNull (`DataSymbol` 0) (infoNext info) | hasNext]
                <> [DataSymbol symbol 0 | Just symbol <- [costCentre]]
          }
    )

-- | The alignment of an info table on each target. Bit two of the address of
-- a table is thus zero. A one there tells the runtime that a header is a tag
-- word. See 'headerTagWord'.
infoAlignment :: Integer
infoAlignment = 8

-- | The function that enters one object: the code itself when the code
-- takes the object directly, and otherwise a stub of its own. The stub loads
-- the stored fields and calls the code directly. Thus an entry through the
-- info table is one indirect call, and each kind of object has its own
-- branch history.
enterFunction :: Symbol -> RuntimeEnter -> LowerM Symbol
enterFunction _ enter | enterDirect enter = pure (enterTarget enter)
enterFunction info enter = do
  let stub = enterStubSymbol info
  unless (enterPlaced enter) (lowerEnterStub stub enter)
  pure stub

-- | The code of a forward frame: it gives its values to the parent frame. The
-- parent is in the same stack chunk, because a chunk starts with a forward
-- frame of the runtime. See 'lowerForwardedValues'.
lowerForwardStub :: Symbol -> LowerM Symbol
lowerForwardStub info = do
  target <- targetM
  (context, contextParameters) <- freshContext
  frame <- fresh "frame"
  values <- forM (lowerForwardedValues target) $ \ty -> (`Typed` ty) . OperandVar <$> fresh "value"
  beginBlock (Label "entry") []
  parent <- loadSlot StackRegion "parent" Ptr (OperandVar frame) 8
  enterParentFrame context (typedOperand parent) values
  finishFunction stub Internal (contextParameters <> [(frame, Ptr)] <> [(var, ty) | Typed (OperandVar var) ty <- values]) [] AihcConvention
  pure stub
  where
    stub = enterStubSymbol info

enterStubSymbol :: Symbol -> Symbol
enterStubSymbol info = Symbol (unSymbol info <> "_e")

-- | The dynamic entry of one enterable object. It loads the stored fields,
-- takes the supplied values as parameters, and tail-calls the code.
lowerEnterStub :: Symbol -> RuntimeEnter -> LowerM ()
lowerEnterStub stub enter = do
  (context, contextParameters) <- freshContext
  object <- fresh "object"
  continuation <- fresh "continuation"
  supplied <- forM (enterSupplied enter) $ \ty -> (,ty) <$> fresh "supplied"
  beginBlock (Label "entry") []
  stored <- forM (zip [0 :: Int ..] (enterStored enter)) $ \(index, ty) ->
    loadSlot AnyRegion "stored" ty (OperandVar object) (toInteger (8 * (index + 1 + enterStoredOffset enter)) - enterObjectTag enter)
  let values = stored <> [Typed (OperandVar object) Ptr | enterPassesObject enter] <> [Typed (OperandVar var) ty | (var, ty) <- supplied] <> [Typed (OperandVar continuation) Ptr | enterPassesContinuation enter]
      parameters = enterTargetParameters enter
  when (length parameters /= length values) $
    failWith (LowerUnsupportedExpression ("enter stub arity mismatch for " <> unSymbol (enterTarget enter) <> T.pack (": " <> show (length parameters) <> " parameters, " <> show (length (enterStored enter)) <> " stored, " <> show (length (enterSupplied enter)) <> " supplied, continuation " <> show (enterPassesContinuation enter))))
  arguments <- zipWithM coerce parameters values
  terminate (TailCall (enterTarget enter) (contextOperands context <> maybe id inPositions (enterTargetPositions enter) arguments))
  -- Frame entries need only the frame and the supplied values after the context.
  -- Without a conversion, the stub has only loads and one tail call, and the
  -- Lir passes find nothing to change.
  let finish = if parameters == map typedType values then finishFunctionWith id else finishFunction
  finish stub Internal (contextParameters <> [(object, Ptr)] <> [(continuation, Ptr) | enterPassesContinuation enter] <> supplied) [] AihcConvention

-- | A continuation object kind for an entry or a harness: the info table,
-- and the stub that enters the target function with the stored fields and
-- the supplied values. The target is always a function that the lowering
-- writes in Lir, not a GRIN function. Thus it has no 'ParameterPositions'.
data ContinuationSpec = ContinuationSpec
  { continuationInfo :: !Symbol,
    continuationTarget :: !Symbol,
    -- | Each stored field says whether it is a root.
    continuationStored :: ![(Type, Bool)],
    continuationSupplied :: ![Type],
    continuationFrame :: !ContinuationFrameKind
  }

continuationInfoItems :: ContinuationSpec -> LowerM ()
continuationInfoItems spec = do
  target <- targetM
  when (lowerFrameWord target == FrameWordCode) $
    modifyUnit (\unit -> unit {unitFrameTables = Map.insert (enterStubSymbol (continuationInfo spec)) (continuationInfo spec) (unitFrameTables unit)})
  lowerInfo info
  where
    storedTypes = map fst (continuationStored spec)
    stored = map storedRep (continuationStored spec)
    supplied = map typeRep (continuationSupplied spec)
    info =
      RuntimeInfo
        { infoSymbol = continuationInfo spec,
          infoLinkage = Internal,
          infoIdentity = DataCode (Just (continuationTarget spec)),
          infoFields = stored,
          infoLayout = stored <> supplied,
          infoRemainingArity = 1,
          infoNext = Nothing,
          infoDispatch = Nothing,
          infoEnter =
            Just
              RuntimeEnter
                { enterTarget = continuationTarget spec,
                  enterStoredOffset = 0,
                  enterStored = storedTypes,
                  enterObjectTag = 0,
                  enterSupplied = continuationSupplied spec,
                  enterTargetParameters = storedTypes <> continuationSupplied spec,
                  enterTargetPositions = Nothing,
                  enterPassesObject = False,
                  enterPassesContinuation = False,
                  enterDirect = False,
                  enterPlaced = False
                },
          infoFrameKind = Just (continuationFrame spec),
          infoObjectKind = runtimeObjectClosure,
          infoSrt = Nothing,
          infoConstructorIndex = 0,
          infoCostCentre = Nothing,
          infoSource = Nothing
        }
    -- Info tables carry pointer bitmaps, so recover a representation from
    -- the Lir type.
    typeRep ty = if ty == Ptr then BoxedRep Lifted else IntRep
    -- A stored Ptr that is not a root is an Addr#. The collector must not
    -- follow it.
    storedRep (ty, root)
      | root = BoxedRep Lifted
      | ty == Ptr = AddrRep
      | otherwise = IntRep

-- | A static object has the layout of a heap object: an 8-byte header slot
-- and 8-byte field slots. A pointer occupies the low bytes of its slot.
lowerStaticObject :: LowerEnv -> StaticObject -> LowerM ()
lowerStaticObject env object = do
  target <- targetM
  info <- nodeInfoSymbol env node
  let header = maybe (slotPointerFields target (DataSymbol info 0)) ((: []) . DataInt I64) (Map.lookup info (envHeaderWords env))
  fields <- concat <$> mapM (staticField target) (grinNodeFields node)
  tag <- nodePointerTag env node
  let applied = [DataInt I64 (toInteger (length (grinNodeFields node))) | isPartialConstructorNode node]
      -- An owner word of a static thunk starts as zero.
      owner = [DataZero (8 * toInteger ownerWords) | isThunk, let ownerWords = thunkOwnerWords (envThunkLayout env) (length (grinNodeFields node)), ownerWords /= 0]
      pad = [DataZero (lowerStaticPad target) | lowerStaticPad target /= 0]
  emitItem (ItemData (DataItem (globalSymbol (staticObjectName object)) linkage True 8 tag (pad <> header <> applied <> owner <> fields)))
  where
    node = staticObjectNode object
    -- A private object is named only from inside this object file, so give
    -- it internal linkage and let the assembler and the linker see that.
    linkage = case staticObjectVis object of
      GrinPub -> Export
      GrinPrivate -> Internal
    isThunk = case grinNodeTag node of
      GrinThunk {} -> True
      _ -> False
    staticField target value =
      case value of
        GrinVarValue var -> globalField target (grinVarName var)
        GrinGlobalValue name -> globalField target name
        GrinLitValue literal ->
          case literal of
            GrinLitAddr bytes -> do
              symbol <- addrLiteralSymbol env bytes
              pure (slotPointerFields target (DataSymbol symbol 0))
            _ -> maybe (failWith (LowerUnsupportedValue "string literal")) (pure . (: []) . DataInt I64) (normalizedLiteralInteger literal)
    globalField target name = do
      symbol <- referenceGlobal name
      pure (slotPointerFields target (staticPointerField target symbol))

nodeInfoSymbol :: LowerEnv -> GrinNode -> LowerM Symbol
nodeInfoSymbol env node =
  case grinNodeTag node of
    GrinConstructor name remaining -> lookupInfo (ConstructorRuntimeInfo name (constructorStage remaining))
    GrinClosure name _
      | name == grinUpdateFrameFunction -> updateFrameInfo <$ requireUpdateFrame
    GrinClosure name layouts -> lookupInfo (ClosureRuntimeInfo name fields layouts)
    GrinThunk name -> lookupInfo (ThunkRuntimeInfo name fields)
  where
    fields = map grinValueRuntimeRep (grinNodeFields node)
    lookupInfo key =
      case Map.lookup key (envInfoSymbols env) of
        Just symbol -> pure symbol
        Nothing ->
          case key of
            ConstructorRuntimeInfo name stage -> referenceConstructorInfo name stage
            ClosureRuntimeInfo name _ _ -> failWith (LowerMissingFunction name)
            ThunkRuntimeInfo name _ -> failWith (LowerMissingFunction name)

-- | The type of the first word of a frame.
firstWordType :: LowerTarget -> Type
firstWordType target = case lowerFrameWord target of
  FrameWordCode -> Code
  FrameWordInfo -> Ptr

-- | The first word of a frame, from its info table and its code.
frameWord :: LowerTarget -> Symbol -> Symbol -> Typed
frameWord target info code = case lowerFrameWord target of
  FrameWordCode -> Typed (OperandLiteral (LitSymbol code)) Code
  FrameWordInfo -> Typed (OperandLiteral (LitSymbol info)) Ptr

-- | The first word of a frame of the program with the given info table.
programFrameWord :: LowerEnv -> Symbol -> Typed
programFrameWord env info = frameWord (lowerTarget (envOptions env)) info (frameCode env info)

-- | The first word of an update frame, which the runtime defines.
updateFrameWord :: LowerM Typed
updateFrameWord = do
  target <- targetM
  requireUpdateFrame
  pure (frameWord target updateFrameInfo updateFrameEntry)

-- | The code of the frames with the given info table.
frameCode :: LowerEnv -> Symbol -> Symbol
frameCode env info
  | info == updateFrameInfo = updateFrameEntry
  | otherwise = Map.findWithDefault (enterStubSymbol info) info (envFrameTargets env)

updateFrameEntry :: Symbol
updateFrameEntry = Symbol "aihc_lir_cps_update_entry"

requireUpdateFrame :: LowerM ()
requireUpdateFrame = do
  target <- targetM
  case lowerFrameWord target of
    FrameWordInfo -> requireExternData updateFrameInfo
    FrameWordCode -> modifyUnit $ \unit ->
      let signature = Signature (contextTypes <> [Ptr, Ptr]) [] AihcConvention
          add = Map.insertWith (\_ old -> old) updateFrameEntry signature
       in unit {unitExterns = add (unitExterns unit), unitCallSignatures = add (unitCallSignatures unit)}

-- | The info table of an update frame, which the runtime defines.
updateFrameInfo :: Symbol
updateFrameInfo = Symbol "aihc_lir_cps_update_info"

addrLiteralSymbol :: LowerEnv -> BS.ByteString -> LowerM Symbol
addrLiteralSymbol env bytes =
  maybe (failWith (LowerUnsupportedValue "unregistered Addr# literal")) pure (Map.lookup bytes (envAddrLiterals env))

-- | The table of the running function, which the code passes to the
-- runtime. Only a table that something names is emitted.
useSrt :: FunctionCtx -> LowerM Operand
useSrt ctx = do
  case ctxSrt ctx of
    OperandLiteral (LitSymbol symbol) -> modifyUnit (\unit -> unit {unitSrtUses = Set.insert symbol (unitSrtUses unit)})
    _ -> pure ()
  pure (ctxSrt ctx)

-- | Emit the static reference tables that the unit names: the table of an
-- info table, the table that a function passes to the runtime, and the
-- children of these tables. A function that only another unit calls, and
-- that never passes its table to the runtime, needs no table: the caller
-- names the public value of the function instead.
lowerStaticReferenceTables :: LowerEnv -> LowerM ()
lowerStaticReferenceTables env = do
  target <- targetM
  uses <- getsUnit unitSrtUses
  let tables = staticReferenceTables (envStaticReferences env)
      symbolTables = Map.fromList [(symbol, table) | (name, table) <- Map.toList tables, Just symbol <- [Map.lookup name (envSrtSymbols env)]]
      tableChildren table = [child | name' <- srtChildren table, Just child <- [Map.lookup name' (envSrtSymbols env)]]
      named = close Set.empty (Set.toList uses <> mapMaybe infoSrt (envInfos env))
      close seen pending =
        case pending of
          [] -> seen
          symbol : rest
            | Set.member symbol seen -> close seen rest
            | otherwise -> close (Set.insert symbol seen) (foldMap tableChildren (Map.lookup symbol symbolTables) <> rest)
  forM_ (Map.toList tables) $ \(name, table) ->
    forM_ (mfilter (`Set.member` named) (Map.lookup name (envSrtSymbols env))) $ \symbol -> do
      let children = [child | name' <- srtChildren table, Just child <- [Map.lookup name' (envSrtSymbols env)]]
      objects <- mapM referenceGlobal (srtObjects table)
      emitItem
        ( ItemData
            ( DataItem
                symbol
                Internal
                True
                (toInteger (lowerWordSize target))
                0
                -- The two counts are 32 bits wide, so they use one word on a
                -- 64-bit target. See struct AihcSrt in the runtime.
                ( [wordField target 0, DataInt I32 (toInteger (length objects)), DataInt I32 (toInteger (length children))]
                    <> map (staticPointerField target) objects
                    <> [DataSymbol child 0 | child <- children]
                )
            )
        )

-- Functions

data FunctionCtx = FunctionCtx
  { ctxEnv :: !LowerEnv,
    ctxFunctionName :: !FunctionName,
    -- | The function's static reference table, or null when its code reaches
    -- no traced static object. A running function has no heap object to
    -- carry its table, so its safepoints pass it to the collector.
    ctxSrt :: !Operand,
    ctxCodeSlot :: !(Maybe Operand),
    ctxCompactResult :: !(Maybe Operand),
    ctxForeignFrame :: !(Maybe Operand),
    ctxRoots :: !(Maybe Operand)
  }

type ValueEnv = Map GrinVar Typed

-- | Lower functions that also stay apart, and return their Lir functions.
-- The items keep only the other items that the lowering emits, such as the
-- bitmaps that it emits first: the original functions are emitted by their
-- own lowering.
lowerCopies :: LowerEnv -> [GrinFunction] -> LowerM [Function]
lowerCopies env functions = do
  before <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = []})
  mapM_ (lowerFunction env) functions
  added <- gets stateItemsRev
  modify' (\state -> state {stateItemsRev = [item | item <- added, not (isFunction item)] <> before})
  pure (reverse [function | ItemFunction function <- added])
  where
    isFunction item = case item of
      ItemFunction _ -> True
      _ -> False

lowerFunction :: LowerEnv -> GrinFunction -> LowerM ()
lowerFunction env function = do
  let symbol = envSymbol env (grinFunctionName function)
  (context, contextParameters) <- freshContext
  setContext context
  originalParameters <- forM (grinFunctionParameters function) $ \var -> do
    lirVar <- fresh (varBase var)
    pure (var, lirVar, repType (grinVarRuntimeRep var))
  let direct = Map.lookup (grinFunctionName function) (envFrameEntries env)
      thunk = Map.lookup (grinFunctionName function) (envThunkEntries env)
  (entryParameters, parameters, frameReplay) <- case (direct, thunk) of
    (Nothing, Just count) -> do
      object <- fresh "thunk"
      beginBlock (Label "entry") []
      let (stored, rest) = splitAt count originalParameters
      loaded <- forM (zip [0 :: Int ..] stored) $ \(index, (var, _, ty)) -> do
        value <- loadSlot HeapRegion "stored" ty (OperandVar object) (toInteger (8 * (index + 1 + thunkOwnerWords (envThunkLayout env) count)))
        case typedOperand value of
          OperandVar name -> pure (var, name, ty)
          _ -> failWith (LowerUnsupportedExpression "thunk field has no variable")
      -- A thunk that updates itself also has its pointer as a parameter.
      let (self, supplied)
            | Map.member (grinFunctionName function) (envUpdatingThunks env),
              (var, _, ty) : others <- rest =
                ([(var, object, ty)], others)
            | otherwise = ([], rest)
      pure ((object, Ptr) : [(lirVar, ty) | (_, lirVar, ty) <- supplied], loaded <> self <> supplied, Nothing)
    (Nothing, Nothing) -> do
      beginBlock (Label "entry") []
      let ordered = inParameterOrder env (grinFunctionName function) originalParameters
      pure ([(lirVar, ty) | (_, lirVar, ty) <- ordered], ordered, Nothing)
    (Just count, _) -> do
      object <- fresh "frame"
      beginBlock (Label "entry") []
      let (stored, supplied) = splitAt count originalParameters
      loaded <- forM (zip [1 :: Int ..] stored) $ \(index, (var, _, ty)) -> do
        value <- loadSlot StackRegion "stored" ty (OperandVar object) (toInteger (8 * index))
        case typedOperand value of
          OperandVar name -> pure (var, name, ty)
          _ -> failWith (LowerUnsupportedExpression "frame field has no variable")
      let replayArguments =
            (OperandVar object, Ptr, True)
              : [(OperandVar lirVar, ty, isPointerRuntimeRep (grinVarRuntimeRep var)) | (var, lirVar, ty) <- supplied]
      pure
        ( (object, Ptr) : [(lirVar, ty) | (_, lirVar, ty) <- supplied],
          loaded <> supplied,
          Just (Replay symbol replayArguments (Just (OperandVar object, toInteger (8 * (count + 1)))))
        )
  when (lowerProfileCostCentres (envOptions env)) $
    storeCostCentreEntry (costCentreFunction (envContinuationFunctions env) (grinFunctionName function)) (profileContinuation env function [(var, lirVar) | (var, lirVar, _) <- parameters])
  let srt = maybe (OperandLiteral LitNull) (OperandLiteral . LitSymbol) (Map.lookup (grinFunctionName function) (envSrtSymbols env))
  roots <-
    case maximumRoots (grinFunctionBody function) of
      0 -> pure Nothing
      count -> Just . typedOperand <$> emitValue "roots" Ptr (StackAlloc (toInteger (8 * count)) (byteAlignment 8))
  foreignFrame <- if hasForeignCall needsForeignFrame (grinFunctionBody function) then Just . typedOperand <$> emitValue "foreign_frame" Ptr (StackAlloc 40 (byteAlignment 8)) else pure Nothing
  codeSlot <- if hasForeignCall needsCodeSlot (grinFunctionBody function) then Just . typedOperand <$> emitValue "function_pointer" Ptr (StackAlloc 8 (byteAlignment 8)) else pure Nothing
  compactResult <- if hasExpression isCompactResult (grinFunctionBody function) then Just . typedOperand <$> emitValue "compact_result" Ptr (StackAlloc 8 (byteAlignment 8)) else pure Nothing
  -- The count branches, and a backend needs each stack allocation in the
  -- entry block, so it comes after them.
  when (lowerTicky (envOptions env) && lowerUnitKind (envOptions env) == LibraryUnit) $
    countTickyEntry (grinFunctionName function)
  case (thunk, entryParameters, reverse entryParameters) of
    (Just count, (object, _) : _, (continuation, _) : _)
      | any ((`Set.member` freeExprVars (grinFunctionBody function)) . fst) (take count originalFields) ->
          checkThunkFields env (grinFunctionName function) (OperandVar object) $ do
            staleLabel <- freshLabel "thunk_stale"
            pure (staleLabel, beginColdBlock staleLabel [] >> evalWith HelperEvalSlow (OperandVar object) (OperandVar continuation))
      where
        originalFields = [(var, lirVar) | (var, lirVar, _) <- parameters]
    _ -> pure ()
  modifyUnit (\unit -> unit {unitFuzzPlaces = 0})
  countFuzzEdge env (grinFunctionName function)
  let ctx = FunctionCtx {ctxEnv = env, ctxFunctionName = grinFunctionName function, ctxSrt = srt, ctxRoots = roots, ctxCodeSlot = codeSlot, ctxCompactResult = compactResult, ctxForeignFrame = foreignFrame}
      valueEnv = Map.fromList [(var, Typed (OperandVar lirVar) ty) | (var, lirVar, ty) <- parameters]
      -- The fields of the thunk can go before the replay. An evaluation of
      -- the thunk by another capability or by the collector then gives the
      -- value.
      replay
        | Just _ <- thunk,
          isJust (envEnumeration env) =
            Replay enterThunkSymbol [(OperandVar lirVar, ty, True) | (lirVar, ty) <- entryParameters] Nothing
        | otherwise = Replay symbol [(OperandVar lirVar, ty, isPointerRuntimeRep (grinVarRuntimeRep var)) | (var, lirVar, ty) <- parameters] Nothing
      -- Without an enumeration, a body that takes its thunk directly cannot
      -- run again. See 'directThunkEntries'.
      replays = not (lowerFuzz (envOptions env)) && (isNothing thunk || isJust (envEnumeration env))
  -- A replay would count the edges of the function again, and the time of a
  -- collection would then change the counts. Thus code that counts edges
  -- continues after the collection.
  -- The capability has a limited number of slots for the arguments.
  let replayable current@(Replay _ arguments _) = if length arguments <= replayArgumentLimit then Just current else Nothing
  modify' (\state -> state {stateStackRoom = 0, stateReplay = if replays then replayable (fromMaybe replay frameReplay) else Nothing})
  compileExpr ctx valueEnv (grinFunctionBody function)
  modify' (\state -> state {stateContext = Nothing, stateReplay = Nothing, stateStackRoom = 0})
  finishFunction
    symbol
    (if lowerExposeFunctions (envOptions env) || grinFunctionName function `Set.member` envExportedFunctions env then Export else Internal)
    (contextParameters <> entryParameters)
    []
    AihcConvention

-- | The continuation of a function as the profilers see it: the hidden
-- continuation parameter of a computation, or the parent of a
-- continuation. The CPS pass gives the parent of a continuation the name of
-- the hidden parameter of its function, and a continuation can take it at
-- any position. See 'lowerProfileCostCentres'.
profileContinuation :: LowerEnv -> GrinFunction -> [(GrinVar, Var)] -> Maybe Var
profileContinuation env function parameters =
  case Map.lookup name (envFunctionContinuations env) of
    Just continuation -> lookup continuation parameters
    Nothing
      | name `Set.member` envContinuationFunctions env ->
          listToMaybe [parameter | (var, parameter) <- parameters, grinVarName var == "$cps_return"]
      | otherwise -> Nothing
  where
    name = grinFunctionName function

-- | Give the capability the continuation of the function that starts, if
-- the function has one, and then the descriptor of its cost centre. The
-- profiler reads the two fields when it takes a sample. A function without
-- a continuation keeps the continuation of the code before it. See
-- 'lowerProfileCostCentres'.
storeCostCentreEntry :: FunctionName -> Maybe Var -> LowerM ()
storeCostCentreEntry name continuation = do
  target <- targetM
  capability <- currentCapability
  forM_ continuation $ \var ->
    emit [] (Store Ptr (OperandVar var) (byteAddress capability (capabilityProfileFrameOffset target)) (wordAlignment 1))
  descriptor <- costCentreSymbol name
  emit [] (Store Ptr (OperandLiteral (LitSymbol descriptor)) (byteAddress capability (capabilityProfileCodeOffset target)) (wordAlignment 1))

-- | The function whose cost centre a function uses. A continuation that the
-- CPS pass made has the name of its function with @_cont@ and an optional
-- number, and it uses the cost centre of that function. The frame entry of
-- a continuation has the name of the continuation with @_frame@. Each other
-- function has its own cost centre.
costCentreFunction :: Set FunctionName -> FunctionName -> FunctionName
costCentreFunction continuations name
  | name `Set.member` continuations = FunctionName (stripContinuation (dropFrame (unFunctionName name)))
  | otherwise = name
  where
    dropFrame text = fromMaybe text (T.stripSuffix "_frame" text)
    stripContinuation text =
      case T.stripSuffix "_cont" text of
        Just parent -> parent
        Nothing ->
          let (base, digits) = T.breakOnEnd "_cont_" text
           in case T.stripSuffix "_cont_" base of
                Just parent | not (T.null digits), T.all isDigit digits -> parent
                _ -> text

-- | The descriptor of the cost centre of a function. The first use makes
-- the symbol, and 'lowerCostCentres' emits the data at the end of the unit.
costCentreSymbol :: FunctionName -> LowerM Symbol
costCentreSymbol name = do
  known <- getsUnit unitCostCentres
  case Map.lookup name known of
    Just symbol -> pure symbol
    Nothing -> do
      let symbol = Symbol ("aihc_cost_centre_" <> T.pack (show (Map.size known)))
      modifyUnit (\unit -> unit {unitCostCentres = Map.insert name symbol known})
      pure symbol

-- | The value in the first word of each cost-centre descriptor. The
-- profiler of the runtime reads a descriptor only when this word is in it,
-- because a stale frame can name an info table without a descriptor. The
-- runtime has the same value in @AIHC_COST_CENTRE_MAGIC@.
costCentreMagic :: Integer
costCentreMagic = 0x6169686363637631

-- | The cost-centre descriptors of a unit: the magic word, then the name,
-- the module, and the package of the function, each a C string. See
-- @AihcCostCentre@ in the runtime.
lowerCostCentres :: LowerM ()
lowerCostCentres = do
  centres <- getsUnit (List.sortOn snd . Map.toList . unitCostCentres)
  let (scopes, bases) = unzip [functionNameParts name | (name, _) <- centres]
      texts = Map.fromList (zip (List.nub (concat [[moduleName, packageName] | (packageName, moduleName) <- scopes] <> bases)) [0 :: Int ..])
      textSymbol text = Symbol ("aihc_cost_centre_text_" <> T.pack (show (texts Map.! text)))
  forM_ (List.sortOn snd (Map.toList texts)) $ \(text, _) ->
    emitItem (ItemData (DataItem (textSymbol text) Internal False 1 0 [DataBytes (TE.encodeUtf8 text), DataInt I8 0]))
  forM_ (zip centres (zip scopes bases)) $ \((_, symbol), ((packageName, moduleName), base)) ->
    emitItem (ItemData (DataItem symbol Internal False 8 0 [DataInt I64 costCentreMagic, DataSymbol (textSymbol base) 0, DataSymbol (textSymbol moduleName) 0, DataSymbol (textSymbol packageName) 0]))

-- | The package, the module, and the name of a GRIN function or
-- constructor, as the profiles show them. A name without a scope has an
-- empty package and module.
functionNameParts :: FunctionName -> ((Text, Text), Text)
functionNameParts name =
  case grinNameScope (unFunctionName name) of
    Just (GrinScope packageName moduleName, base) -> ((printable packageName, printable moduleName), printable (dropSigil base))
    Nothing -> (("", ""), printable (dropSigil (unFunctionName name)))
  where
    -- A GRIN function of a value has the name of the value after a sigil.
    dropSigil text = fromMaybe text (T.stripPrefix "$" text)
    printable = T.map (\c -> if c < ' ' then ':' else c)

-- | The value in the first word of the table of info table sources of a
-- unit. The runtime reads a table only when this word is in it. The
-- runtime has the same value in @AIHC_INFO_SOURCES_MAGIC@.
infoSourcesMagic :: Integer
infoSourcesMagic = 0x6169686369737631

-- | The table of info table sources of a unit, and its entry in the
-- registry section. See @AihcInfoSources@ in the runtime. The table holds
-- the magic word, the number of entries, and the address of the strings of
-- the unit. Each entry then holds the address of its info table and the
-- offsets of its texts in the strings: the name, the label, the module,
-- the package, and the file. The span follows: the start line, the end
-- line, the start column, and the end column. Offset zero is the empty
-- text. A label that is the same as the name is empty, and a span that
-- the compiler does not know is zero. Each text is in the strings once.
lowerInfoSources :: LowerM ()
lowerInfoSources = do
  sources <- getsUnit (reverse . unitInfoSources)
  unless (null sources) $ do
    let rows = [(symbol, infoSourceTexts source, sourceLocation source) | (symbol, source) <- sources]
        texts =
          uniqueTexts
            ( ""
                : concat
                  [ [name, label, moduleName, packageName] <> maybe [] (pure . grinLocationFile) location
                  | (_, (name, label, moduleName, packageName), location) <- rows
                  ]
            )
        offsets = Map.fromList (zip texts (scanl (\position text -> position + BS.length (TE.encodeUtf8 text) + 1) 0 texts))
        offset text = DataInt I32 (toInteger (offsets Map.! text))
        entry (symbol, (name, label, moduleName, packageName), location) =
          [ DataSymbol symbol 0,
            offset name,
            offset label,
            offset moduleName,
            offset packageName,
            offset (maybe "" grinLocationFile location),
            DataInt I32 (spanField 32 grinLocationStartLine location),
            DataInt I32 (spanField 32 grinLocationEndLine location),
            DataInt I16 (spanField 16 grinLocationStartColumn location),
            DataInt I16 (spanField 16 grinLocationEndColumn location)
          ]
        -- A field that does not fit in its word is zero, which is the
        -- value of an unknown span.
        spanField :: Int -> (GrinSourceLocation -> Int) -> Maybe GrinSourceLocation -> Integer
        spanField bits select location =
          case toInteger . select <$> location of
            Just value | value > 0 && value < 2 ^ bits -> value
            _ -> 0
    emitItem (ItemData (DataItem infoSourcesStringsSymbol Internal False 1 0 [DataBytes (BS.concat [TE.encodeUtf8 text <> BS.singleton 0 | text <- texts])]))
    emitItem
      ( ItemData
          ( DataItem
              infoSourcesSymbol
              Internal
              False
              8
              0
              ([DataInt I64 infoSourcesMagic, DataInt I64 (toInteger (length rows)), DataSymbol infoSourcesStringsSymbol 0] <> concatMap entry rows)
          )
      )
    emitItem (ItemInfoSources infoSourcesSymbol)
  where
    -- Each text once, in the order of its first use.
    uniqueTexts = go Set.empty
      where
        go _ [] = []
        go seen (text : rest)
          | text `Set.member` seen = go seen rest
          | otherwise = text : go (Set.insert text seen) rest
    infoSourceTexts source =
      let ((packageName, moduleName), name) = functionNameParts (sourceBinding source)
          (_, label) = functionNameParts (sourceLabel source)
       in (name, if label == name then "" else label, moduleName, packageName)

-- | The symbols of the table and its strings. The table symbol must not be
-- the name of the registry section: an assembler makes a symbol with the
-- name of each ELF section.
infoSourcesSymbol, infoSourcesStringsSymbol :: Symbol
infoSourcesSymbol = Symbol "aihc_info_sources_table"
infoSourcesStringsSymbol = Symbol "aihc_info_sources_strings"

varBase :: GrinVar -> Text
varBase var
  -- Most names have no such character, and they need no copy.
  | T.any special name = T.filter (not . special) name
  | otherwise = name
  where
    name = grinVarName var
    special character = character == '"' || character == '\\'

-- | The largest root list of a reservation in the expression.
maximumRoots :: GrinExpr -> Int
maximumRoots expression =
  case expression of
    GrinBind _ (GrinEnsureHeap _ roots) body -> max (length roots) (maximumRoots body)
    GrinBind _ (GrinAllocate _ _ roots) body -> max (length roots) (maximumRoots body)
    GrinBind _ (GrinSafepoint _ roots) body -> max (length roots) (maximumRoots body)
    GrinBind _ (GrinForeignCallExpr call _) body
      | needsForeignFrame (grinForeignCallTarget call) -> max (Set.size (Set.filter (isPointerRuntimeRep . grinVarRuntimeRep) (freeExprVars expression))) (maximumRoots body)
    GrinBind _ value body -> max (maximumRoots value) (maximumRoots body)
    GrinStoreRec _ body -> maximumRoots body
    GrinStoreRecUnchecked _ body -> maximumRoots body
    GrinIfWhnf _ ready slow -> max (maximumRoots ready) (maximumRoots slow)
    GrinCase _ _ alternatives -> maximum (0 : map (maximumRoots . grinAltRhs) alternatives)
    GrinEnsureHeap _ roots -> length roots
    GrinAllocate _ _ roots -> length roots
    _ -> 0

-- | A function pointer passes through a stack slot between a data pointer
-- and a code pointer, which are distinct Lir types.
needsCodeSlot :: GrinForeignTarget -> Bool
needsCodeSlot target = case target of
  GrinForeignDynamic -> True
  GrinForeignUnsafeDynamic -> True
  GrinForeignFunctionAddress _ -> True
  _ -> False

needsForeignFrame :: GrinForeignTarget -> Bool
needsForeignFrame target = case target of
  GrinForeignAddress -> False
  GrinForeignFunctionAddress _ -> False
  GrinForeignWrapper _ -> False
  GrinForeignUnsafeFunction -> False
  _ -> True

hasForeignCall :: (GrinForeignTarget -> Bool) -> GrinExpr -> Bool
hasForeignCall predicate = hasExpression $ \expression -> case expression of
  GrinForeignCallExpr call _ -> predicate (grinForeignCallTarget call)
  _ -> False

hasExpression :: (GrinExpr -> Bool) -> GrinExpr -> Bool
hasExpression predicate expression =
  predicate expression || case expression of
    GrinBind _ value body -> descend value || descend body
    GrinStoreRecUnchecked _ body -> descend body
    GrinIfWhnf _ ready slow -> descend ready || descend slow
    GrinCase _ _ alternatives -> any (descend . grinAltRhs) alternatives
    _ -> False
  where
    descend = hasExpression predicate

-- | Evaluate a value with a helper of the runtime.
evalWith :: Helper -> Operand -> Operand -> LowerM ()
evalWith helper value continuation = do
  eval <- requireHelper helper
  running <- runningArguments
  terminate (TailCall eval (running <> [value, continuation]))

-- | Give a pointer with a tag, which is a value, to a continuation. Another
-- pointer goes to the block with the given label.
continueTagged :: Operand -> Operand -> Label -> LowerM ()
continueTagged value continuation otherLabel = do
  valueLabel <- freshLabel "eval_value"
  tag <- loadPointerTag value
  tagged <- emitValue "tagged" I1 (Compare Ne I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
  terminate (Branch (typedOperand tagged) (Target valueLabel []) (Target otherLabel []))
  beginBlock valueLabel []
  branchWith (continueTransfer continuation [Typed value Ptr])

-- | The end of an evaluation of an object that is not a thunk of the
-- program. An evaluated thunk and an indirection give their value, and a
-- constructor that replaced a thunk gets its tag. The states of a thunk and
-- the fence are as in 'compileIfWhnfWith'. Each other object goes to the
-- runtime: the evaluation must wait for the owner of a claimed thunk, or
-- continue an interrupted evaluation. The functions that enter thunks share
-- this code, because each of them needs it. An evaluation calls such a
-- function only with a pointer without a tag, so this code does not test it.
compileEvaluated :: Operand -> Operand -> LowerM ()
compileEvaluated value continuation = do
  headerWord <- loadSlotDependent HeapRegion "header_word" I64 value 0
  form <- headerFormOf headerWord
  evaluatedChecks headerWord form value continuation

-- | The bits of the state and the kind of a header word, and the bit of a tag
-- word.
headerFormOf :: Typed -> LowerM Typed
headerFormOf headerWord = emitValue "header_form" I64 (Binary And I64 (typedOperand headerWord) (OperandLiteral (LitInt (headerForm 3 3))))

headerForm :: Integer -> Int -> Integer
headerForm state kind = headerTagBit + state + 2 ^ headerKindShift * toInteger kind

-- | 'compileEvaluated' for an object with the given header word and its
-- 'headerFormOf'.
evaluatedChecks :: Typed -> Typed -> Operand -> Operand -> LowerM ()
evaluatedChecks headerWord form value continuation = do
  followLabel <- freshLabel "eval_follow"
  plainLabel <- freshLabel "eval_plain"
  retagLabel <- freshLabel "eval_retag"
  otherLabel <- freshLabel "eval_other"
  addressLabel <- freshLabel "eval_address"
  tableLabel <- freshLabel "eval_table"
  evaluated <- emitValue "evaluated" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 1 runtimeObjectThunk))))
  terminate (Branch (typedOperand evaluated) (Target followLabel []) (Target plainLabel []))
  beginBlock followLabel []
  emit [] (Fence Acquire)
  word <- loadSlotDependent HeapRegion "word" Ptr value 8
  continueTagged (typedOperand word) continuation otherLabel
  beginBlock plainLabel []
  plain <- emitValue "plain" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 0 runtimeObjectNode))))
  terminate (Branch (typedOperand plain) (Target retagLabel []) (Target addressLabel []))
  beginBlock retagLabel []
  shifted <- emitValue "tag_shifted" I64 (Binary ShrU I64 (typedOperand headerWord) (OperandLiteral (LitInt (toInteger headerNumberShift))))
  tag <- emitValue "tag" I64 (Binary And I64 (typedOperand shifted) (OperandLiteral (LitInt headerPointerTag)))
  retagged <- emitValue "tagged" Ptr (PtrAdd value (typedOperand tag))
  branchWith (continueTransfer continuation [retagged])
  -- An indirection has the address of its info table.
  beginBlock addressLabel []
  isTagWord <- headerIsTagWord (typedOperand headerWord)
  terminate (Branch isTagWord (Target otherLabel []) (Target tableLabel []))
  beginBlock tableLabel []
  header <- emitValue "header" Ptr (PtrFromInt (typedOperand headerWord))
  needsEval <- loadInfoByte "needs_eval" (typedOperand header) infoNeedsEvalByte
  follows <- emitValue "follows" I1 (Compare Eq I64 (typedOperand needsEval) (OperandLiteral (LitInt needsEvalFollow)))
  terminate (Branch (typedOperand follows) (Target followLabel []) (Target otherLabel []))
  beginColdBlock otherLabel []
  evalWith HelperEvalSlow value continuation

-- | The function that enters the closures of the program that need one more
-- argument group of the given shape. See 'Enumeration'.
enumeratedEntry :: LowerEnv -> ApplyShape -> Maybe FunctionName
enumeratedEntry env shape = envEnumeration env >>= Map.lookup (map argumentClass shape) . enumerationClosures
  where
    argumentClass (ty, root)
      | ty /= Ptr = SlotWord
      | root = SlotObject
      | otherwise = SlotAddress

-- | Call the function of 'enumeratedEntry'.
enterClosure :: LowerEnv -> Context -> FunctionName -> Operand -> Operand -> [Operand] -> LowerM ()
enterClosure env context entry function continuation arguments = do
  target <- functionTarget env entry
  terminate (TailCall target (contextOperands context <> inParameterOrder env entry (function : arguments <> [continuation])))

isCompactResult :: GrinExpr -> Bool
isCompactResult expression = case expression of
  GrinPrimitiveCall _ name _ ->
    name `elem` ["compactGetFirstBlock#", "compactGetNextBlock#", "compactFixupPointers#"]
  _ -> False

compileExpr :: FunctionCtx -> ValueEnv -> GrinExpr -> LowerM ()
compileExpr ctx env expression =
  case expression of
    GrinBind vars value body -> do
      let liveEnv = case value of
            GrinForeignCallExpr {} -> Map.restrictKeys env (freeExprVars expression)
            _ -> env
          -- A reservation ends the replay itself, after its check.
          onlyReads = case value of
            GrinConstant {} -> True
            GrinEnsureHeap {} -> True
            -- A second run of such a primitive gives the same result.
            GrinPrimitiveCall _ name _ -> isCheapPrimitive name
            GrinFetch tag _ -> not (isFrameNode (ctxEnv ctx) (GrinNode tag []))
            _ -> False
      unless onlyReads $ do
        reserveStack ctx expression
        endReplay
      -- Only a replay reservation reads the words. The scan reads all the code
      -- after the reservation, so the other reservations do not do it.
      case value of
        GrinEnsureHeap {} -> modify' (\state -> state {stateStackWanted = if isJust (stateReplay state) then pushedFrameWords (ctxEnv ctx) body else 0})
        _ -> pure ()
      env' <- compileBinding ctx liveEnv vars value
      compileExpr ctx env' body
    GrinStoreRec {} -> unsupported "store-rec without a heap reservation"
    GrinStoreRecUnchecked bindings body -> do
      when (any (isFrameNode (ctxEnv ctx) . snd) bindings) $
        unsupported "continuation frame in a recursive store group"
      endReplay
      allocated <- forM bindings $ \(var, node) -> do
        (object, _) <- allocateNode ctx env node
        tagged <- nodePointerTag (ctxEnv ctx) node >>= (`tagPointer` object)
        pure (var, object, tagged)
      let env' = Map.fromList [(var, tagged) | (var, _, tagged) <- allocated] `Map.union` env
      forM_ allocated $ \(var, object, _) ->
        for_ (lookup var bindings) (initializeFields ctx env' object Nothing)
      compileExpr ctx env' body
    GrinCpsEval update _ value continuation -> do
      valueOperand <- pointerValue ctx env value
      continuationOperand <- pointerValue ctx env continuation
      case update of
        -- With an enumeration, only the default alternative of a function
        -- that enters thunks has this mode.
        EvalUpdate
          | isJust (envEnumeration (ctxEnv ctx)) -> evalWith HelperEvaluated valueOperand continuationOperand
          | otherwise -> evalWith HelperEval valueOperand continuationOperand
        EvalSingleEntry -> evalWith HelperEvalSingleEntry valueOperand continuationOperand
        EvalEnter entry -> do
          enter <- functionTarget (ctxEnv ctx) entry
          context <- currentContext
          objectLabel <- freshLabel "eval_object"
          continueTagged valueOperand continuationOperand objectLabel
          beginBlock objectLabel []
          terminate (TailCall enter (contextOperands context <> inParameterOrder (ctxEnv ctx) entry [valueOperand, continuationOperand]))
    GrinCall _ name arguments -> do
      target <- functionTarget (ctxEnv ctx) name
      parameters <- maybe (failWith (LowerMissingFunction name)) pure (Map.lookup name (envFunctionParameters (ctxEnv ctx)))
      when (length parameters /= length arguments) $ failWith (LowerUnsupportedExpression ("call arity mismatch for " <> unFunctionName name))
      values <- mapM (materialize ctx env) arguments
      operands <- zipWithM coerce parameters values
      running <- runningArguments
      terminate (TailCall target (running <> inParameterOrder (ctxEnv ctx) name operands))
    GrinCpsPrimitiveCall runtimeRep name arguments continuation -> compileCpsPrimitive ctx env runtimeRep name arguments continuation
    GrinCpsApply _ function groups continuation -> do
      when (null groups || length groups > grinApplyGroupLimit) $
        unsupported "an application with no argument group or with too many argument groups"
      functionOperand <- pointerValue ctx env function
      continuationOperand <- pointerValue ctx env continuation
      values <- mapM (mapM (materialize ctx env)) groups
      let argumentShape value typed = (typedType typed, isPointerRuntimeRep (grinValueRuntimeRep value))
      let shapes = zipWith (zipWith argumentShape) groups values
          direct = case shapes of
            [shape] -> enumeratedEntry (ctxEnv ctx) shape
            _ -> Nothing
      apply <- requireHelper (HelperApply shapes)
      context <- currentContext
      -- A closure that takes exactly these groups is entered here, with one
      -- indirect call, so the call site has its own branch history. Any
      -- other function goes to the apply helper of the shape.
      tags <- pointerTagsM
      let arguments = contextOperands context <> (functionOperand : continuationOperand : map typedOperand (concat values))
          exactTag = closurePointerTag (length groups)
          callHelper = terminate (TailCall apply arguments)
          enter fast enterHeader = do
            enterLabel <- freshLabel "apply_enter"
            helperLabel <- freshLabel "apply_helper"
            terminate (Branch (typedOperand fast) (Target enterLabel []) (Target helperLabel []))
            beginColdBlock helperLabel []
            callHelper
            beginBlock enterLabel []
            case direct of
              Just entry -> enterClosure (ctxEnv ctx) context entry functionOperand continuationOperand (map typedOperand (concat values))
              Nothing -> do
                header <- enterHeader
                entry <- loadInfoCode "entry" (typedOperand header) infoBackendEntryIndex
                terminate
                  ( TailCallIndirect
                      (typedOperand entry)
                      arguments
                      (Signature (contextTypes <> (Ptr : Ptr : map typedType (concat values))) [] AihcConvention)
                  )
      if isJust (envEnumeration (ctxEnv ctx)) && isNothing direct
        then callHelper
        else if tags
        then
          -- A tag below seven on a function is the remaining arity of a
          -- closure. Thus the tag is sufficient for the test, and the enter
          -- block reads the header only for the entry. Tag seven has more
          -- than one meaning, so an application that needs it goes to the
          -- helper. 'grinApplyGroupLimit' permits no such application now.
          if exactTag < headerPointerTag
            then do
              tag <- loadPointerTag functionOperand
              fast <- emitValue "fast" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt exactTag)))
              enter fast (loadConstructorInfo exactTag functionOperand)
            else callHelper
        else do
          headerWord <- loadSlot AnyRegion "header_word" I64 functionOperand 0
          header <- heapInfoTable (ctxEnv ctx) (typedOperand headerWord)
          kind <- loadInfoByte "kind" (typedOperand header) infoObjectKindByte
          arity <- loadInfoByte "arity" (typedOperand header) infoRemainingArityByte
          closure <- emitValue "closure" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectClosure))))
          saturated <- emitValue "saturated" I1 (Compare Eq I64 (typedOperand arity) (OperandLiteral (LitInt (toInteger (length groups)))))
          fast <- emitValue "fast" I1 (Binary And I1 (typedOperand closure) (typedOperand saturated))
          enter fast (pure header)
    GrinContinue continuation values -> do
      continuationOperand <- pointerValue ctx env continuation
      typedValues <- mapM (materialize ctx env) values
      continueTransfer continuationOperand typedValues
    GrinCpsRaise exception continuation -> do
      exceptionOperand <- pointerValue ctx env exception
      continuationOperand <- pointerValue ctx env continuation
      capability <- currentCapability
      syncCapability capability
      resume <- callRuntime "aihc_raise" [Ptr, Ptr, Ptr] [Ptr] [capability, exceptionOperand, continuationOperand]
      resumeTransfer capability resume
    -- The exit function and the statistics read the context of the capability.
    GrinHalt _ -> do
      capability <- currentCapability
      syncCapability capability
      entry <- callRuntime "aihc_halt" [Ptr] [Code] [capability]
      terminate (TailCallIndirect entry [] (Signature [] [] AihcConvention))
    -- A POSIX process exits at once. A WASI P3 component records the
    -- status and halts, so the driver reports it when the capability returns.
    GrinExit status -> do
      statusOperand <- materialize ctx env status >>= coerce I64
      target <- targetM
      capability <- currentCapability
      syncCapability capability
      case lowerHost target of
        PosixHost -> do
          _ <- callRuntime "aihc_exit_process" [I64] [] [statusOperand]
          terminate (Trap "unreachable")
        Wasip3Host -> do
          _ <- callRuntime "aihc_set_exit_status" [Ptr, I64] [] [capability, statusOperand]
          entry <- callRuntime "aihc_halt" [Ptr] [Code] [capability]
          terminate (TailCallIndirect entry [] (Signature [] [] AihcConvention))
    GrinIfWhnf (GrinVarValue var) ready (GrinBind [frame] (GrinStoreUnchecked node) (GrinCpsEval update _ (GrinVarValue evaluated) (GrinVarValue continuation)))
      | isFrameNode (ctxEnv ctx) node,
        evaluated == var,
        continuation == frame ->
          compileForce ctx env var update node ready
    GrinCpsUpdate entry place node -> compileCpsUpdate ctx env entry place node
    GrinIfWhnf value ready slow -> compileIfWhnf ctx env value ready slow
    GrinCase scrutinee binder alternatives -> compileCase ctx env scrutinee binder alternatives
    GrinConstant {} -> unsupported "direct-style constant return after CPS"
    GrinStore {} -> unsupported "direct-style store return after CPS"
    GrinEnsureHeap {} -> unsupported "unbound heap reservation"
    GrinAllocate {} -> unsupported "unbound dynamic allocation"
    GrinSafepoint {} -> unsupported "unbound store safepoint"
    GrinStoreUnchecked {} -> unsupported "unbound unchecked store"
    GrinUpdate {} -> unsupported "direct-style update after CPS"
    GrinUpdateBlackhole {} -> unsupported "unbound blackhole update"
    GrinEval {} -> unsupported "direct-style eval after CPS"
    GrinFetch {} -> unsupported "unbound fetch after CPS"
    GrinPrimitiveCall {} -> unsupported "unbound primitive call after CPS"
    GrinApply {} -> unsupported "direct-style apply after CPS"
    GrinForward -> unsupported "forward outside a forwarding continuation"
    GrinThrow {} -> unsupported "throw"
    GrinCatch {} -> unsupported "catch"
    GrinForeignCallExpr {} -> unsupported "unbound foreign call after CPS"
  where
    unsupported = failWith . LowerUnsupportedExpression

-- | The needs_eval byte of the info table is zero for a value. Thus the
-- ready branch needs one load and one branch after the header. The
-- info-table address removes the evaluation bits of the header, and a
-- thunk under evaluation keeps its thunk table. Thus that thunk goes to
-- the slow branch. An evaluated thunk keeps its thunk table with bit
-- zero, and field zero is its value. A claimed thunk has bit zero too,
-- and field zero names its owner: a thread record or a blackhole queue.
-- A collection makes an indirection of neither, and it follows both
-- kinds of object. The check follows the indirections and the evaluated
-- thunks of a variable to their target, so the ready branch gets the
-- value and no continuation is allocated. That test is only on the path
-- of an object that is not a value.
-- The blocks of that test are cold, so a native backend puts them after
-- the hot code and the ready branch follows the check directly.
compileIfWhnf :: FunctionCtx -> ValueEnv -> GrinValue -> GrinExpr -> GrinExpr -> LowerM ()
compileIfWhnf ctx env value ready slow = compileIfWhnfWith ctx env value ready (\env' _ -> compileExpr ctx env' slow)

-- | A WHNF test whose slow branch the given action compiles, with the
-- variable of the value bound to its target. The slow branch also gets an
-- action that gives the header word and the info table of the value.
compileIfWhnfWith :: FunctionCtx -> ValueEnv -> GrinValue -> GrinExpr -> (ValueEnv -> LowerM (Typed, Typed) -> LowerM ()) -> LowerM ()
compileIfWhnfWith ctx env value ready slow = do
  object <- pointerValue ctx env value
  case (value, object) of
    (GrinVarValue var, OperandLiteral (LitSymbol symbol))
      | isJust (envEnumeration (ctxEnv ctx)), Set.member symbol (envStaticThunks (ctxEnv ctx)) -> compileStaticIfWhnf ctx env var object ready slow
    _ -> compileObjectIfWhnf ctx env value object ready slow

-- | The WHNF test of a static thunk in a program with an enumeration. The
-- address has no pointer tag, so the test reads the header. An evaluated
-- thunk gives its value here, and the code pushes no frame. The states of a
-- thunk and the fence are as in 'compileObjectIfWhnf'.
compileStaticIfWhnf :: FunctionCtx -> ValueEnv -> GrinVar -> Operand -> GrinExpr -> (ValueEnv -> LowerM (Typed, Typed) -> LowerM ()) -> LowerM ()
compileStaticIfWhnf ctx env var object ready slow = do
  ownerLabel <- freshLabel "eval_owner"
  readyLabel <- freshLabel "eval_ready"
  slowLabel <- freshLabel "eval_slow"
  headerWord <- loadSlotDependent HeapRegion "header_word" I64 object 0
  state <- emitValue "state" I64 (Binary And I64 (typedOperand headerWord) (OperandLiteral (LitInt 3)))
  claimed <- emitValue "claimed" I1 (Compare Eq I64 (typedOperand state) (OperandLiteral (LitInt 1)))
  terminate (Branch (typedOperand claimed) (Target ownerLabel []) (Target slowLabel []))
  beginBlock ownerLabel []
  emit [] (Fence Acquire)
  word <- loadSlotDependent HeapRegion "word" Ptr object 8
  tag <- loadPointerTag (typedOperand word)
  tagged <- emitValue "tagged" I1 (Compare Ne I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
  terminate (Branch (typedOperand tagged) (Target readyLabel []) (Target slowLabel []))
  beginBlock readyLabel []
  branchWith (compileExpr ctx (Map.insert var word env) ready)
  beginColdBlock slowLabel []
  branchWith (slow env (loadObjectHeaderDependent HeapRegion object))

-- | The WHNF test of any other value. See 'compileIfWhnfWith'.
compileObjectIfWhnf :: FunctionCtx -> ValueEnv -> GrinValue -> Operand -> GrinExpr -> (ValueEnv -> LowerM (Typed, Typed) -> LowerM ()) -> LowerM ()
compileObjectIfWhnf ctx env value object ready slow = do
  checkLabel <- freshLabel "eval_check"
  readyLabel <- freshLabel "eval_ready"
  slowLabel <- freshLabel "eval_slow"
  tags <- pointerTagsM
  -- Only a variable can take the target. Another value keeps the slow
  -- branch for an indirection. Without the fast paths of evaluation, a
  -- variable keeps the slow branch too. See 'lowerInlineForce'. With an
  -- enumeration, the slow branch calls a function that enters thunks, and
  -- that function also gives the target of an indirection.
  let follows = case value of
        GrinVarValue var | lowerInlineForce (envOptions (ctxEnv ctx)), isNothing (envEnumeration (ctxEnv ctx)) -> Just var
        _ -> Nothing
      direct = tags && isNothing follows
  -- A check that follows no target has one entry, so it needs no block. The
  -- parameter of the block would cost a copy of the pointer.
  current <-
    if direct
      then pure object
      else do
        parameter <- fresh "current"
        terminate (Jump (Target checkLabel [object]))
        beginBlock checkLabel [(parameter, Ptr)]
        pure (OperandVar parameter)
  -- The check reads the needs_eval byte through the header word without a
  -- mask. Only a thunk header carries the two low bits, and then the load
  -- reads a later byte of the thunk table, which is not zero. See
  -- 'infoConstructorIndexField'. Thus a header that passes the check has
  -- no bits, and the slow branch removes the bits itself.
  --
  -- With pointer tags, a pointer to a constructor or a function always has a
  -- tag, so the check reads no memory. A pointer without a tag goes to the
  -- cold blocks. The slow branch is also correct for the few runtime objects
  -- that are values and have no tag.
  (notValue, checkedHeader) <-
    if tags
      then do
        tag <- loadPointerTag current
        notValue <- emitValue "not_value" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
        pure (notValue, Nothing)
      else do
        headerWord <- loadSlotDependent HeapRegion "header_word" I64 current 0
        -- The table of a thunk has the byte of a thunk, with and without a
        -- claim.
        rawHeader <-
          if isJust (envEnumeration (ctxEnv ctx))
            then heapInfoTable (ctxEnv ctx) (typedOperand headerWord)
            else emitValue "header" Ptr (PtrFromInt (typedOperand headerWord))
        needsEval <- loadInfoByte "needs_eval" (typedOperand rawHeader) infoNeedsEvalByte
        notValue <- emitValue "not_value" I1 (Compare Ne I64 (typedOperand needsEval) (OperandLiteral (LitInt 0)))
        pure (notValue, Just headerWord)
  let env' = maybe env (\var -> Map.insert var (Typed current Ptr) env) follows
  case follows of
    Nothing -> case checkedHeader of
      Just headerWord -> terminate (Branch (typedOperand notValue) (Target slowLabel [typedOperand headerWord]) (Target readyLabel []))
      Nothing -> terminate (Branch (typedOperand notValue) (Target slowLabel []) (Target readyLabel []))
    Just _ -> do
      notValueLabel <- freshLabel "eval_not_value"
      followLabel <- freshLabel "eval_follow"
      terminate (Branch (typedOperand notValue) (Target notValueLabel []) (Target readyLabel []))
      thunkLabel <- freshLabel "eval_thunk"
      ownerLabel <- freshLabel "eval_owner"
      beginColdBlock notValueLabel []
      -- The cold blocks load the header again. A value of the check that
      -- a cold block reads stays live through the hot code after the
      -- check, and on a wide function that pushes other values to the
      -- stack. Another capability can only claim or update the thunk
      -- between the two loads, so the second load is also a correct state.
      (coldHeaderWord, coldHeader) <- loadObjectHeaderDependent HeapRegion current
      coldNeedsEval <- loadInfoByte "needs_eval" (typedOperand coldHeader) infoNeedsEvalByte
      isIndirection <- emitValue "indirection" I1 (Compare Eq I64 (typedOperand coldNeedsEval) (OperandLiteral (LitInt needsEvalFollow)))
      terminate (Branch (typedOperand isIndirection) (Target followLabel []) (Target thunkLabel []))
      beginColdBlock thunkLabel []
      tag <- emitValue "tag" I64 (Binary And I64 (typedOperand coldHeaderWord) (OperandLiteral (LitInt 3)))
      claimed <- emitValue "claimed" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 1)))
      let slowTarget = Target slowLabel [typedOperand coldHeaderWord]
      terminate (Branch (typedOperand claimed) (Target ownerLabel []) slowTarget)
      beginColdBlock ownerLabel []
      -- Another capability updates a thunk with release stores of field
      -- zero and then the header. The address of field zero does not depend
      -- on the header word, so the dependent load of the header does not
      -- order the load of field zero after it, and AArch64 can then give an
      -- older field zero. The acquire fence gives the order. Only a claimed
      -- or an evaluated thunk takes this block.
      emit [] (Fence Acquire)
      word <- loadSlotDependent HeapRegion "word" Ptr current 8
      when tags $ do
        wordTag <- loadPointerTag (typedOperand word)
        wordTagged <- emitValue "word_tagged" I1 (Compare Ne I64 (typedOperand wordTag) (OperandLiteral (LitInt 0)))
        wordLabel <- freshLabel "eval_word"
        terminate (Branch (typedOperand wordTagged) (Target checkLabel [typedOperand word]) (Target wordLabel []))
        beginColdBlock wordLabel []
      (_, wordInfo) <- loadObjectHeaderDependent HeapRegion (typedOperand word)
      wordKind <- loadInfoByte "word_kind" (typedOperand wordInfo) infoObjectKindByte
      isThread <- emitValue "thread" I1 (Compare Eq I64 (typedOperand wordKind) (OperandLiteral (LitInt runtimeObjectThread)))
      isQueue <- emitValue "queue" I1 (Compare Eq I64 (typedOperand wordKind) (OperandLiteral (LitInt runtimeObjectBlackholeQueue)))
      owned <- emitValue "owned" I1 (Binary Or I1 (typedOperand isThread) (typedOperand isQueue))
      terminate (Branch (typedOperand owned) slowTarget (Target checkLabel [typedOperand word]))
      beginColdBlock followLabel []
      next <- loadSlotDependent HeapRegion "next" Ptr current 8
      terminate (Jump (Target checkLabel [typedOperand next]))
  beginBlock readyLabel []
  branchWith (compileExpr ctx env' ready)
  if direct
    then do
      beginBlock slowLabel []
      branchWith (slow env' (loadObjectHeaderDependent HeapRegion current))
    else do
      slowHeaderWord <- fresh "header_word"
      beginBlock slowLabel [(slowHeaderWord, I64)]
      slowHeader <- headerTable (Typed (OperandVar slowHeaderWord) I64)
      branchWith (slow env' (pure slowHeader))

-- | The end of a thunk that updates itself with a new node. When the thunk is
-- in the nursery of this capability and no thread claimed it, the node
-- replaces the thunk, and the code allocates nothing. The header of the
-- thunk is then exactly the info table. Another evaluation can also have
-- replaced the thunk, and then the header is a different table. In each
-- other case the node is a new object, and the runtime updates the thunk.
compileCpsUpdate :: FunctionCtx -> ValueEnv -> FunctionName -> [GrinValue] -> GrinNode -> LowerM ()
compileCpsUpdate ctx env entry place node = do
  eras <- eraWords
  let thunkInfo = if eras == 0 then Map.lookup entry (envUpdatingThunks (ctxEnv ctx)) else Nothing
  tag <- nodePointerTag (ctxEnv ctx) node
  info <- nodeInfoSymbol (ctxEnv ctx) node
  let allocated = do
        (object, parent) <- allocateNode ctx env node
        initializeFields ctx env object parent node
        tagPointer tag object
      replace thunk continuation otherLabel = case thunkInfo of
        Nothing -> terminate (Jump (Target otherLabel []))
        Just (symbol, thunkWords) -> do
          target <- targetM
          youngLabel <- freshLabel "update_young"
          placeLabel <- freshLabel "update_place"
          let Typed own ty = lowHeader (infoHeader (ctxEnv ctx) symbol)
          header <- loadSlot HeapRegion "thunk_header" ty thunk 0
          unclaimed <- emitValue "unclaimed" I1 (Compare Eq ty (typedOperand header) own)
          terminate (Branch (typedOperand unclaimed) (Target youngLabel []) (Target otherLabel []))
          beginBlock youngLabel []
          capability <- currentCapability
          thunkWord <- emitValue "thunk_word" I64 (PtrToInt thunk)
          start <- emitValue "nursery_start" Ptr (Load Ptr (byteAddress capability (capabilityHeapStartOffset target)) (wordAlignment 1))
          startWord <- emitValue "nursery_start_word" I64 (PtrToInt (typedOperand start))
          offset <- emitValue "nursery_offset" I64 (Binary Xor I64 (typedOperand thunkWord) (typedOperand startWord))
          bytes <- emitValue "nursery_bytes" I64 (Load I64 (byteAddress capability (capabilityNurseryBytesOffset target)) (byteAlignment 8))
          young <- emitValue "young" I1 (Compare LtU I64 (typedOperand offset) (typedOperand bytes))
          terminate (Branch (typedOperand young) (Target placeLabel []) (Target otherLabel []))
          beginBlock placeLabel []
          branchWith $ do
            let Typed header' headerType = infoHeader (ctxEnv ctx) info
            storeSlot HeapRegion headerType header' thunk 0
            initializeFields ctx env (Typed thunk Ptr) Nothing node
            -- The rest of the thunk becomes zero words, as in aihc_update. A
            -- walk of the nursery reads each other word as a header.
            forM_ [nodeWords (envThunkLayout (ctxEnv ctx)) node .. thunkWords - 1] $ \index ->
              storeSlot HeapRegion I64 (OperandLiteral (LitInt 0)) thunk (toInteger (8 * index))
            tagged <- tagPointer tag (Typed thunk Ptr)
            continueTransfer continuation [tagged]
  otherLabel <- freshLabel "update_other"
  case place of
    [thunkValue, continuationValue] -> do
      thunk <- pointerValue ctx env thunkValue
      continuation <- pointerValue ctx env continuationValue
      replace thunk continuation otherLabel
      beginColdBlock otherLabel []
      result <- allocated
      update <- requireHelper HelperCpsUpdate
      context <- currentContext
      terminate (TailCall update (contextOperands context <> [continuation, thunk, typedOperand result]))
    [frameValue] -> do
      frame <- pointerValue ctx env frameValue
      -- The first frame of a stack chunk is a forward frame, which names
      -- the update frame.
      updateLabel <- freshLabel "update_frame"
      Typed updateWord updateType <- updateFrameWord
      -- The code address of a frame that a pause processed is different. The
      -- other branch is correct for each frame.
      word <- if updateType == Code then loadSlot StackRegion "code" Code frame 0 else loadObjectInfo StackRegion frame
      isUpdate <- emitValue "update" I1 (Compare Eq updateType (typedOperand word) updateWord)
      terminate (Branch (typedOperand isUpdate) (Target updateLabel []) (Target otherLabel []))
      beginBlock updateLabel []
      continuation <- loadSlot StackRegion "parent" Ptr frame 8
      thunk <- loadSlot StackRegion "thunk" Ptr frame 16
      replace (typedOperand thunk) (typedOperand continuation) otherLabel
      beginColdBlock otherLabel []
      result <- allocated
      continueTransfer frame [result]
    _ -> failWith (LowerUnsupportedExpression "internal: the place of an update has one or two values")

-- | A WHNF test whose slow branch pushes the frame of a continuation and
-- evaluates the value. The test and the ready branch stay in the function,
-- as 'compileIfWhnf' compiles them. When the value is a thunk that no
-- thread claimed and the frames fit in the stack chunk, the slow branch
-- pushes the frame of the continuation and the update frame, and enters
-- the thunk with one indirect call. Thus each force site has its own branch
-- history for the entry of the thunk. Any other value, and a push that
-- needs a new chunk, goes to a shared helper of the shape of the fields,
-- which pushes the frame and evaluates the value. Without
-- 'lowerInlineForce', each object of the slow branch goes to that helper.
compileForce :: FunctionCtx -> ValueEnv -> GrinVar -> GrinEvalUpdate -> GrinNode -> GrinExpr -> LowerM ()
compileForce ctx env var update node ready =
  compileIfWhnfWith ctx env (GrinVarValue var) ready $ \env' loadHeader -> do
    object <- pointerValue ctx env' (GrinVarValue var)
    -- The fields have the types that 'initializeFields' stores them with.
    fields <- mapM (materialize ctx env') (grinNodeFields node)
    info <- programFrameWord (ctxEnv ctx) <$> nodeInfoSymbol (ctxEnv ctx) node
    target <- targetM
    let shape = helperShape target (map typedType fields)
    helper <- requireHelper $ case update of
      EvalEnter _ -> HelperPushEval shape
      _ -> HelperForce update shape
    context <- currentContext
    -- Without the fast paths of evaluation, the helper does all the work.
    -- See 'lowerInlineForce'.
    case update of
      EvalEnter entry -> compileForceDispatch ctx entry context object info helper fields
      _ | lowerInlineForce (envOptions (ctxEnv ctx)) -> loadHeader >>= compileForceEntry update context object info helper fields
        | otherwise -> do
            words' <- mapM (helperWord target) fields
            terminate (TailCall helper (contextOperands context <> (object : typedOperand info : words')))

-- | The slow branch of 'compileForce' in a program with an enumeration. It
-- pushes the frame of the continuation and calls the function that enters
-- the thunks of the evaluation.
compileForceDispatch :: FunctionCtx -> FunctionName -> Context -> Operand -> Typed -> Symbol -> [Typed] -> LowerM ()
compileForceDispatch ctx entry context object info helper fields = do
  enter <- functionTarget (ctxEnv ctx) entry
  enterLabel <- freshLabel "force_enter"
  helperLabel <- freshLabel "force_helper"
  (end, fits) <- forcedFramesFit (EvalEnter entry) context (length fields)
  terminate (Branch (typedOperand fits) (Target enterLabel []) (Target helperLabel []))
  beginColdBlock helperLabel []
  target <- targetM
  words' <- mapM (helperWord target) fields
  terminate (TailCall helper (contextOperands context <> (object : typedOperand info : words')))
  beginBlock enterLabel []
  let stack = contextStack context
  storeSlot StackRegion (typedType info) (typedOperand info) stack 0
  forM_ (zip [1 :: Int ..] fields) $ \(index, field) ->
    storeSlot StackRegion (typedType field) (typedOperand field) stack (toInteger (8 * index))
  terminate (TailCall enter (contextOperands context {contextStack = typedOperand end} <> inParameterOrder (ctxEnv ctx) entry [object, stack]))

-- | The slow branch of 'compileForce' with the fast paths of evaluation:
-- the direct entry of a thunk that no thread claimed, and the helper for
-- any other object.
compileForceEntry :: GrinEvalUpdate -> Context -> Operand -> Typed -> Symbol -> [Typed] -> (Typed, Typed) -> LowerM ()
compileForceEntry update context object info helper fields (headerWord, header) = do
  thunkLabel <- freshLabel "force_thunk"
  stackLabel <- freshLabel "force_stack"
  enterLabel <- freshLabel "force_enter"
  helperLabel <- freshLabel "force_helper"
  -- A heap forwarding header has bit one alone, but no mutator sees it.
  -- Both claim states set bit zero. The object-kind check follows this test.
  tag <- emitValue "tag" I64 (Binary And I64 (typedOperand headerWord) (OperandLiteral (LitInt 1)))
  unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
  terminate (Branch (typedOperand unclaimed) (Target thunkLabel []) (Target helperLabel []))
  beginBlock thunkLabel []
  kind <- loadInfoByte "kind" (typedOperand header) infoObjectKindByte
  isThunk <- emitValue "thunk" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectThunk))))
  terminate (Branch (typedOperand isThunk) (Target stackLabel []) (Target helperLabel []))
  beginBlock stackLabel []
  (end, fits) <- forcedFramesFit update context (length fields)
  terminate (Branch (typedOperand fits) (Target enterLabel []) (Target helperLabel []))
  beginColdBlock helperLabel []
  target <- targetM
  words' <- mapM (helperWord target) fields
  terminate (TailCall helper (contextOperands context <> (object : typedOperand info : words')))
  beginBlock enterLabel []
  enterForced update context object info fields header (typedOperand end)

-- | One check for the frame of a continuation with the given number of
-- fields and the update frame. The results are the stack pointer after the two
-- frames, and whether they fit in the stack chunk and the heap pointer is not
-- above the heap limit.
forcedFramesFit :: GrinEvalUpdate -> Context -> Int -> LowerM (Typed, Typed)
forcedFramesFit update context fieldCount = do
  let updateWords = case update of
        EvalUpdate -> 3
        EvalSingleEntry -> 0
        EvalEnter _ -> 0
  end <- emitValue "sp" Ptr (PtrAdd (contextStack context) (OperandLiteral (LitInt (8 * toInteger (1 + fieldCount + updateWords)))))
  stackLimit <- loadStackLimit context
  stackFits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
  -- The entry of a thunk is a safepoint, as in GHC. A tick or an
  -- interrupt stores zero to the heap limit, and the helper then reaches
  -- the entry check of the evaluation helper, where the thread can
  -- switch or take an asynchronous exception and continue later. A function
  -- that enters thunks has this test. See 'enterThunkChecks'.
  case update of
    EvalEnter _ -> pure (end, stackFits)
    _ -> do
      heapLimit <- loadHeapLimit context
      heapFits <- emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
      fits <- emitValue "fits" I1 (Binary And I1 (typedOperand stackFits) (typedOperand heapFits))
      pure (end, fits)

-- | Push the frame of a continuation with the given first word and fields,
-- push the update frame, and enter a thunk that no thread claimed. The frames
-- fit, and the last operand is the stack pointer after them. See
-- 'forcedFramesFit'.
enterForced :: GrinEvalUpdate -> Context -> Operand -> Typed -> [Typed] -> Typed -> Operand -> LowerM ()
enterForced update context object info fields header end = do
  let frameWords = 1 + length fields
      stack = contextStack context
  storeSlot StackRegion (typedType info) (typedOperand info) stack 0
  forM_ (zip [0 :: Int ..] fields) $ \(index, field) ->
    storeSlot StackRegion (typedType field) (typedOperand field) stack (toInteger (8 * (index + 1)))
  continuation <- case update of
    EvalSingleEntry -> pure stack
    EvalEnter _ -> pure stack
    EvalUpdate -> do
      Typed updateWord updateType <- updateFrameWord
      frame <- typedOperand <$> emitValue "update" Ptr (PtrAdd stack (OperandLiteral (LitInt (8 * toInteger frameWords))))
      storeSlot StackRegion updateType updateWord frame 0
      storeSlot StackRegion Ptr stack frame 8
      storeSlot StackRegion Ptr object frame 16
      pure frame
  entry <- loadInfoCode "entry" (typedOperand header) infoBackendEntryIndex
  terminate
    ( TailCallIndirect
        (typedOperand entry)
        (contextOperands context {contextStack = end} <> [object, continuation])
        (Signature (contextTypes <> [Ptr, Ptr]) [] AihcConvention)
    )

-- | The order of two byte ranges of one length, as minus one, zero, or one,
-- with the sign of @memcmp@. The loop compares eight bytes at a time while
-- eight or more remain, so it never reads past either range, and then one
-- byte at a time. At the first word that differs, the lowest set bit of the
-- difference gives the first byte that differs, because the loads are
-- little endian.
compareBytesInline :: Operand -> Operand -> Operand -> LowerM Operand
compareBytesInline left right count = do
  wordLoop <- freshLabel "compare_words"
  wordBody <- freshLabel "compare_word"
  wordNext <- freshLabel "compare_word_next"
  wordDiff <- freshLabel "compare_word_diff"
  byteLoop <- freshLabel "compare_bytes"
  byteBody <- freshLabel "compare_byte"
  byteNext <- freshLabel "compare_byte_next"
  byteDiff <- freshLabel "compare_byte_diff"
  done <- freshLabel "compare_done"
  let int value = OperandLiteral (LitInt value)
      at base index = do
        address <- emitValue "address" Ptr (PtrAdd base index)
        pure (byteAddress (typedOperand address) 0)
  terminate (Jump (Target wordLoop [int 0]))
  wordIndex <- fresh "index"
  beginBlock wordLoop [(wordIndex, I64)]
  remaining <- emitValue "remaining" I64 (Binary Sub I64 count (OperandVar wordIndex))
  wide <- emitValue "wide" I1 (Compare GeU I64 (typedOperand remaining) (int 8))
  terminate (Branch (typedOperand wide) (Target wordBody []) (Target byteLoop [OperandVar wordIndex]))
  beginBlock wordBody []
  leftAddress <- at left (OperandVar wordIndex)
  rightAddress <- at right (OperandVar wordIndex)
  leftWord <- emitValue "left_word" I64 (Load I64 leftAddress (byteAlignment 1))
  rightWord <- emitValue "right_word" I64 (Load I64 rightAddress (byteAlignment 1))
  sameWord <- emitValue "same_word" I1 (Compare Eq I64 (typedOperand leftWord) (typedOperand rightWord))
  terminate (Branch (typedOperand sameWord) (Target wordNext []) (Target wordDiff []))
  beginBlock wordNext []
  nextWord <- emitValue "index" I64 (Binary Add I64 (OperandVar wordIndex) (int 8))
  terminate (Jump (Target wordLoop [typedOperand nextWord]))
  beginBlock wordDiff []
  difference <- emitValue "difference" I64 (Binary Xor I64 (typedOperand leftWord) (typedOperand rightWord))
  lowest <- emitValue "lowest" I64 (Unary Ctz I64 (typedOperand difference))
  shift <- emitValue "shift" I64 (Binary And I64 (typedOperand lowest) (int (-8)))
  leftShifted <- emitValue "left_shifted" I64 (Binary ShrU I64 (typedOperand leftWord) (typedOperand shift))
  rightShifted <- emitValue "right_shifted" I64 (Binary ShrU I64 (typedOperand rightWord) (typedOperand shift))
  leftDiffByte <- emitValue "left_byte" I64 (Binary And I64 (typedOperand leftShifted) (int 255))
  rightDiffByte <- emitValue "right_byte" I64 (Binary And I64 (typedOperand rightShifted) (int 255))
  wordLess <- emitValue "less" I1 (Compare LtU I64 (typedOperand leftDiffByte) (typedOperand rightDiffByte))
  wordOrder <- emitValue "order" I64 (Select I64 (typedOperand wordLess) (int (-1)) (int 1))
  terminate (Jump (Target done [typedOperand wordOrder]))
  byteIndex <- fresh "index"
  beginBlock byteLoop [(byteIndex, I64)]
  finished <- emitValue "finished" I1 (Compare Eq I64 (OperandVar byteIndex) count)
  terminate (Branch (typedOperand finished) (Target done [int 0]) (Target byteBody []))
  beginBlock byteBody []
  leftByteAddress <- at left (OperandVar byteIndex)
  rightByteAddress <- at right (OperandVar byteIndex)
  leftByte <- emitValue "left_byte" I8 (Load I8 leftByteAddress (byteAlignment 1))
  rightByte <- emitValue "right_byte" I8 (Load I8 rightByteAddress (byteAlignment 1))
  sameByte <- emitValue "same_byte" I1 (Compare Eq I8 (typedOperand leftByte) (typedOperand rightByte))
  terminate (Branch (typedOperand sameByte) (Target byteNext []) (Target byteDiff []))
  beginBlock byteNext []
  nextByte <- emitValue "index" I64 (Binary Add I64 (OperandVar byteIndex) (int 1))
  terminate (Jump (Target byteLoop [typedOperand nextByte]))
  beginBlock byteDiff []
  byteLess <- emitValue "less" I1 (Compare LtU I8 (typedOperand leftByte) (typedOperand rightByte))
  byteOrder <- emitValue "order" I64 (Select I64 (typedOperand byteLess) (int (-1)) (int 1))
  terminate (Jump (Target done [typedOperand byteOrder]))
  order <- fresh "order"
  beginBlock done [(order, I64)]
  pure (OperandVar order)

functionTarget :: LowerEnv -> FunctionName -> LowerM Symbol
functionTarget env name = maybe (failWith (LowerMissingFunction name)) pure (Map.lookup name (envFunctionSymbols env))

-- | The single result of one extern C call.
-- | The largest copy or fill of a byte array, in bytes, that runs as a
-- loop in place. A larger one calls the memory helper of the C runtime.
-- A C call makes every live value move to a preserved register or to the
-- stack, and the C library chooses its method at run time, so the loop is
-- faster for the small arrays of most programs, such as the 'STUArray' of
-- a regex-tdfa match.
smallByteArrayLimit :: Integer
smallByteArrayLimit = 128

-- | Copy the bytes of one byte array range to another. A small copy runs
-- as a loop of words and then a loop of bytes. A move whose destination is
-- after its source can overlap it, so it calls the helper, which copies
-- such a range from its end.
smallByteArrayCopy :: Bool -> Text -> Operand -> Operand -> Operand -> LowerM ()
smallByteArrayCopy overlaps helper to from bytes = do
  directionLabel <- freshLabel "copy_direction"
  callLabel <- freshLabel "copy_call"
  wordLabel <- freshLabel "copy_word"
  wordBodyLabel <- freshLabel "copy_word_body"
  byteLabel <- freshLabel "copy_byte"
  byteBodyLabel <- freshLabel "copy_byte_body"
  doneLabel <- freshLabel "copy_done"
  small <- emitValue "copy_small" I1 (Compare LeU I64 bytes (OperandLiteral (LitInt smallByteArrayLimit)))
  terminate (Branch (typedOperand small) (Target directionLabel []) (Target callLabel []))
  beginBlock directionLabel []
  if overlaps
    then do
      toWord <- emitValue "copy_to" I64 (PtrToInt to)
      fromWord <- emitValue "copy_from" I64 (PtrToInt from)
      forward <- emitValue "copy_forward" I1 (Compare LeU I64 (typedOperand toWord) (typedOperand fromWord))
      terminate (Branch (typedOperand forward) (Target wordLabel [zero]) (Target callLabel []))
    else terminate (Jump (Target wordLabel [zero]))
  beginColdBlock callLabel []
  _ <- callRuntime helper [Ptr, Ptr, I64] [] [to, from, bytes]
  terminate (Jump (Target doneLabel []))
  index <- fresh "copy_index"
  beginBlock wordLabel [(index, I64)]
  next <- emitValue "copy_next" I64 (Binary Add I64 (OperandVar index) (OperandLiteral (LitInt 8)))
  fits <- emitValue "copy_fits" I1 (Compare LeU I64 (typedOperand next) bytes)
  terminate (Branch (typedOperand fits) (Target wordBodyLabel []) (Target byteLabel [OperandVar index]))
  beginBlock wordBodyLabel []
  wordFrom <- at from (OperandVar index)
  wordTo <- at to (OperandVar index)
  value <- emitValue "copy_value" I64 (Load I64 wordFrom (byteAlignment 1))
  emit [] (Store I64 (typedOperand value) wordTo (byteAlignment 1))
  terminate (Jump (Target wordLabel [typedOperand next]))
  byteIndex <- fresh "copy_byte_index"
  beginBlock byteLabel [(byteIndex, I64)]
  more <- emitValue "copy_more" I1 (Compare LtU I64 (OperandVar byteIndex) bytes)
  terminate (Branch (typedOperand more) (Target byteBodyLabel []) (Target doneLabel []))
  beginBlock byteBodyLabel []
  byteFrom <- at from (OperandVar byteIndex)
  byteTo <- at to (OperandVar byteIndex)
  byte <- emitValue "copy_byte" I8 (Load I8 byteFrom (byteAlignment 1))
  emit [] (Store I8 (typedOperand byte) byteTo (byteAlignment 1))
  nextByte <- emitValue "copy_next_byte" I64 (Binary Add I64 (OperandVar byteIndex) (OperandLiteral (LitInt 1)))
  terminate (Jump (Target byteLabel [typedOperand nextByte]))
  beginBlock doneLabel []
  where
    zero = OperandLiteral (LitInt 0)
    at base offset = do
      pointer <- emitValue "byte_address" Ptr (PtrAdd base offset)
      pure (Address (typedOperand pointer) 0 0 [] HeapRegion)

-- | Fill a byte array range with one byte. A small fill stores words of
-- the byte and then single bytes. See 'smallByteArrayCopy'.
smallByteArraySet :: Operand -> Operand -> Operand -> LowerM ()
smallByteArraySet to byte bytes = do
  loopLabel <- freshLabel "fill_loop"
  callLabel <- freshLabel "fill_call"
  wordLabel <- freshLabel "fill_word"
  wordBodyLabel <- freshLabel "fill_word_body"
  byteLabel <- freshLabel "fill_byte"
  byteBodyLabel <- freshLabel "fill_byte_body"
  doneLabel <- freshLabel "fill_done"
  small <- emitValue "fill_small" I1 (Compare LeU I64 bytes (OperandLiteral (LitInt smallByteArrayLimit)))
  terminate (Branch (typedOperand small) (Target loopLabel []) (Target callLabel []))
  beginColdBlock callLabel []
  _ <- callRuntime "aihc_memory_set" [Ptr, I64, I64] [] [to, byte, bytes]
  terminate (Jump (Target doneLabel []))
  beginBlock loopLabel []
  -- The word and the byte of a fixed fill value are literals.
  (repeated, narrow) <- case byte of
    OperandLiteral (LitInt value) ->
      let low = value `mod` 256
          wordFill = low * 0x0101010101010101
          signed bits wide = if wide >= 2 ^ (bits - 1 :: Int) then wide - 2 ^ bits else wide
       in pure (OperandLiteral (LitInt (signed 64 wordFill)), OperandLiteral (LitInt (signed 8 low)))
    _ -> do
      low <- emitValue "fill_low" I64 (Binary And I64 byte (OperandLiteral (LitInt 255)))
      wordFill <- emitValue "fill_pattern" I64 (Binary Mul I64 (typedOperand low) (OperandLiteral (LitInt 0x0101010101010101)))
      narrow <- emitValue "fill_narrow" I8 (Convert Trunc I64 (typedOperand low) I8)
      pure (typedOperand wordFill, typedOperand narrow)
  terminate (Jump (Target wordLabel [zero]))
  index <- fresh "fill_index"
  beginBlock wordLabel [(index, I64)]
  next <- emitValue "fill_next" I64 (Binary Add I64 (OperandVar index) (OperandLiteral (LitInt 8)))
  fits <- emitValue "fill_fits" I1 (Compare LeU I64 (typedOperand next) bytes)
  terminate (Branch (typedOperand fits) (Target wordBodyLabel []) (Target byteLabel [OperandVar index]))
  beginBlock wordBodyLabel []
  wordTo <- at to (OperandVar index)
  emit [] (Store I64 repeated wordTo (byteAlignment 1))
  terminate (Jump (Target wordLabel [typedOperand next]))
  byteIndex <- fresh "fill_byte_index"
  beginBlock byteLabel [(byteIndex, I64)]
  more <- emitValue "fill_more" I1 (Compare LtU I64 (OperandVar byteIndex) bytes)
  terminate (Branch (typedOperand more) (Target byteBodyLabel []) (Target doneLabel []))
  beginBlock byteBodyLabel []
  byteTo <- at to (OperandVar byteIndex)
  emit [] (Store I8 narrow byteTo (byteAlignment 1))
  nextByte <- emitValue "fill_next_byte" I64 (Binary Add I64 (OperandVar byteIndex) (OperandLiteral (LitInt 1)))
  terminate (Jump (Target byteLabel [typedOperand nextByte]))
  beginBlock doneLabel []
  where
    zero = OperandLiteral (LitInt 0)
    at base offset = do
      pointer <- emitValue "byte_address" Ptr (PtrAdd base offset)
      pure (Address (typedOperand pointer) 0 0 [] HeapRegion)

callRuntime :: Text -> [Type] -> [Type] -> [Operand] -> LowerM Operand
callRuntime name parameters results arguments = do
  let symbol = Symbol name
      signature = Signature parameters results CConvention
  requireExtern symbol parameters results
  -- A unit declares a symbol with one signature. Two foreign imports can
  -- give one C function different types: network declares memset with no
  -- result, and regex-posix uses its result. A call with a different
  -- signature goes through the address of the symbol with its own
  -- signature. A direct call would use the signature of the extern, and
  -- the backend would then not write the result.
  declared <- getsUnit (Map.lookup symbol . unitCallSignatures)
  let operation
        | declared == Just signature = Call symbol arguments
        | otherwise = CallIndirect (OperandLiteral (LitSymbol symbol)) arguments signature
  case results of
    [ty] -> typedOperand <$> emitValue "result" ty operation
    _ -> do
      vars <- mapM (const (fresh "result")) results
      emit vars operation
      pure (OperandLiteral LitNull)

-- | Give values to a continuation frame. The usual frame has an entry and is
-- in the chunk of the stack pointer, and the code enters it here with one
-- indirect call: this return site then has its own branch history. A
-- forward frame, or a frame in a lower chunk, goes to the continue helper in
-- a cold block.
continueTransfer :: Operand -> [Typed] -> LowerM ()
continueTransfer continuation values = do
  target <- targetM
  context <- currentContext
  when (lowerFrameWord target == FrameWordInfo) $ do
    continue <- requireHelper (HelperContinue (map typedType values))
    header <- typedOperand <$> loadObjectInfo StackRegion continuation
    entry <- loadInfoCode "entry" header infoBackendEntryIndex
    slow <- freshLabel "continue_slow"
    enter <- freshLabel "continue_enter"
    -- A forward frame has no entry and goes to the helper. The helper follows
    -- it, sets the stack limit of the entered chunk, and makes the chunk
    -- young again.
    isForward <- emitValue "forward" I1 (Compare Eq Code (typedOperand entry) (OperandLiteral LitNull))
    terminate (Branch (typedOperand isForward) (Target slow []) (Target enter []))
    beginColdBlock slow []
    terminate (TailCall continue (contextOperands context <> (continuation : map typedOperand values)))
    beginBlock enter []
    jumpToFrame (typedOperand entry) context continuation values
  -- The code of a forward frame does the work of the helper.
  when (lowerFrameWord target == FrameWordCode) $
    enterParentFrame context continuation values

-- | Give values to a frame whose first word is the address of its code. The
-- frame is in the chunk of the stack pointer: a chunk boundary has a forward
-- frame, whose code enters the lower chunk.
enterParentFrame :: Context -> Operand -> [Typed] -> LowerM ()
enterParentFrame context frame values = do
  entry <- loadSlot StackRegion "entry" Code frame 0
  jumpToFrame (typedOperand entry) context frame values

-- | Enter the code of a frame. The entry pops the frame and every frame above
-- it: the frame is the new stack pointer.
jumpToFrame :: Operand -> Context -> Operand -> [Typed] -> LowerM ()
jumpToFrame entry context frame values =
  terminate
    ( TailCallIndirect
        entry
        (contextOperands context {contextStack = frame} <> (frame : map typedOperand values))
        (Signature (contextTypes <> (Ptr : map typedType values)) [] AihcConvention)
    )

-- | Give control to the scheduler. The C call that selected the resumption
-- had the context of the capability, and the resumption loads the context of
-- the thread it runs.
resumeTransfer :: Operand -> Operand -> LowerM ()
resumeTransfer capability resume = do
  helper <- requireHelper HelperResume
  terminate (TailCall helper [capability, resume])

-- | The slot of the first argument in a replay closure. The slots before it
-- hold the header, the index of the continuation, the code, and the static
-- reference table. @AIHC_REPLAY_FIRST_ARGUMENT@ in the runtime is the same
-- slot as a field index, so it is one less.
replayArgumentSlot :: Int
replayArgumentSlot = 4

-- | The runtime marker that a replay info table holds in place of a static
-- reference table. The collector then reads the table of the object from
-- its third slot. See @aihc_object_srt@ in the runtime.
replaySrtMarker :: Symbol
replaySrtMarker = Symbol "aihc_replay_srt"

-- | The replay info table of an argument shape: a closure table whose fields
-- are the index of the continuation, the code, the static reference table,
-- and the arguments of the function. One table serves every function of the
-- shape in the unit. The closure keeps the code and the static objects of the
-- function alive while its thread does not run. No function owns the table, so
-- its identity is the helper that enters a function with the arguments in the
-- replay slots. The entry of the closure goes there. See
-- @aihc_lir_replay_enter@ in the runtime.
replayInfo :: [(Type, Bool)] -> LowerM Operand
replayInfo shape = do
  target <- targetM
  let symbol = Symbol ("aihc_lir_replay_info_" <> replayShapeName shape)
      byte = DataInt I8 . toInteger
  defined <- getsUnit unitDefined
  unless (Set.member symbol defined) $ do
    enter <- requireHelper (HelperReplayEntry (helperShape target (map fst shape)))
    entry <- requireHelper HelperReplayClosure
    requireExternData replaySrtMarker
    bitmap <- internBitmap (BS.pack (replicate (replayArgumentSlot - 1) 0 <> [if root then 1 else 0 | (_, root) <- shape]))
    emitItem
      ( ItemData
          DataItem
            { dataName = symbol,
              dataLinkage = Internal,
              dataMutable = False,
              dataAlignment = infoAlignment,
              dataTag = 0,
              dataFields =
                [ DataCode (Just enter),
                  maybe DataNull (`DataSymbol` 0) bitmap,
                  DataCode (Just entry),
                  DataSymbol replaySrtMarker 0,
                  DataInt I16 (toInteger (replayArgumentSlot - 1 + length shape)),
                  byte (1 :: Int),
                  byte (0 :: Int),
                  DataInt I8 (objectKindNeedsEval runtimeObjectClosure),
                  byte runtimeObjectClosure,
                  DataInt I16 (infoConstructorIndexField runtimeObjectClosure 0)
                ]
            }
      )
  pure (OperandLiteral (LitSymbol symbol))

-- | Call the collector, and then run the given action before the test of
-- an interrupt. The action reads the relocated roots from the root array
-- and the heap context. Its loads only read memory, and the path of an
-- interrupt does not use their results. Thus only the block of the call
-- reads the root array, which is a stack allocation, and the native backend
-- can give that block a frame of its own. A read of the array in the next
-- block made a frame for the full function, and each entry of the function
-- then built and removed that frame.
callHeapCollect :: Operand -> [Operand] -> LowerM a -> LowerM a
callHeapCollect capability arguments afterCall = do
  resume <- callRuntime "aihc_heap_collect" [Ptr, I64, I64, Ptr, Ptr] [Ptr] (capability : arguments)
  result <- afterCall
  interrupted <- emitValue "interrupted" I1 (Compare Ne Ptr resume (OperandLiteral LitNull))
  deliver <- freshLabel "interrupt"
  collected <- freshLabel "collected"
  terminate (Branch (typedOperand interrupted) (Target deliver []) (Target collected []))
  beginColdBlock deliver []
  resumeTransfer capability resume
  beginBlock collected []
  pure result

compileCpsPrimitive :: FunctionCtx -> ValueEnv -> GrinRep -> Text -> [GrinValue] -> GrinValue -> LowerM ()
compileCpsPrimitive ctx env runtimeRep name arguments continuation =
  case nativeCpsPrimitiveCall name of
    Just runtimeCall | nativeCpsCallOperandCount runtimeCall == length arguments -> do
      continuationOperand <- pointerValue ctx env continuation
      values <- mapM (materialize ctx env) arguments
      let (parameterTypes, resultType) = cpsCallSignature name
      operands <- zipWithM coerce parameterTypes values
      capability <- currentCapability
      let symbol = nativeCpsCallSymbol runtimeCall
          callArguments = capability : operands <> [continuationOperand | nativeCpsCallPassContinuation runtimeCall]
          callParameters = Ptr : parameterTypes <> [Ptr | nativeCpsCallPassContinuation runtimeCall]
      -- A CPS runtime call may collect, and it does so without the calling
      -- function's static reference table: the only code that runs after the
      -- call is the transfer below, which passes heap objects and touches no
      -- static object of this function. Keep it that way.
      syncCapability capability
      result <- callRuntime symbol callParameters [resultType] callArguments
      case nativeCpsCallTransfer runtimeCall of
        NativeCpsEnterContinuation -> do
          reloadHeap capability
          let resultRep = case runtimeRepComponents runtimeRep of
                rep : _ -> rep
                [] -> IntRep
          value <- coerceTo (repType resultRep) (Typed result resultType)
          continueTransfer continuationOperand [value]
        NativeCpsResumeScheduler -> resumeTransfer capability result
    _ -> failWith (LowerUnsupportedExpression ("CPS primitive call " <> name))

-- | The C parameter types after the capability, and the C result type, of each
-- CPS runtime call.
cpsCallSignature :: Text -> ([Type], Type)
cpsCallSignature name =
  case name of
    "fork#" -> ([Ptr], I64)
    "newMVar#" -> ([], Ptr)
    "putMVar#" -> ([Ptr, I64], Ptr)
    "readMVar#" -> ([Ptr], Ptr)
    "takeMVar#" -> ([Ptr], Ptr)
    "yield#" -> ([], Ptr)
    "noDuplicate#" -> ([], Ptr)
    "aihcControl0#" -> ([Ptr, Ptr], Ptr)
    "aihcResume#" -> ([Ptr, Ptr], Ptr)
    "killThread#" -> ([Ptr, Ptr], Ptr)
    _ -> ([Ptr], Ptr)

compileBinding :: FunctionCtx -> ValueEnv -> [GrinVar] -> GrinExpr -> LowerM ValueEnv
compileBinding ctx env vars expression =
  case expression of
    GrinConstant values
      | length vars == length values -> do
          bound <- forM (zip vars values) $ \(var, value) -> do
            typed <- materialize ctx env value >>= coerceTo (repType (grinVarRuntimeRep var))
            pure (var, typed)
          pure (Map.fromList bound `Map.union` env)
    GrinStore {} -> failWith (LowerUnsupportedExpression "store without a heap reservation")
    GrinStoreUnchecked node -> do
      (object, parent) <- allocateNode ctx env node
      initializeFields ctx env object parent node
      tag <- nodePointerTag (ctxEnv ctx) node
      tagged <- tagPointer tag object
      bindResults [tagged]
    GrinEnsureHeap requiredWords roots
      | length vars == length roots -> do
          words' <- materialize ctx env requiredWords >>= coerce I64
          rootOperands <- mapM (pointerValue ctx env) roots
          array <- rootArray roots
          reserveHeap ctx env vars requiredWords words' roots rootOperands array
      | otherwise -> failWith (LowerUnsupportedExpression "heap reservation result arity")
    GrinAllocate requiredWords pinned roots -> case vars of
      memory : relocated | length relocated == length roots -> do
        words' <- materialize ctx env requiredWords >>= coerce I64
        pinned' <- materialize ctx env pinned >>= coerce I64
        rootOperands <- mapM (pointerValue ctx env) roots
        array <- rootArray roots
        context <- currentContext
        let runtimeAllocation = do
              forM_ (zip [0 :: Int ..] rootOperands) $ \(index, root) ->
                storeSlot AnyRegion Ptr root array (toInteger (8 * index))
              capability <- capabilityOperand context
              storeContext capability context
              srt <- useSrt ctx
              address <- callRuntime "aihc_heap_allocate" [Ptr, I64, I64, I64, Ptr, Ptr] [Ptr] [capability, words', pinned', OperandLiteral (LitInt (toInteger (length roots))), array, srt]
              moved <- forM (zip [0 :: Int ..] relocated) $ \(index, var) ->
                loadSlot AnyRegion (varBase var) Ptr array (toInteger (8 * index))
              collected <- loadHeapContext capability context
              pure (address, moved, collected)
        case pinned of
          -- A small movable object that fits in the nursery starts at the
          -- heap pointer, as the object of a fixed reservation does. Thus
          -- the usual allocation is a compare and an add, and it keeps
          -- each root and the context in its register. The runtime makes
          -- each other allocation: a large object gets regions of its own,
          -- and a full nursery needs a collection. See 'reserveHeap' for
          -- the compare of the room.
          GrinLitValue (GrinLitInt _ 0) -> do
            heapLimit <- loadHeapLimit context
            nextWord <- emitValue "heap_word" I64 (PtrToInt (contextHeap context))
            limitWord <- emitValue "heap_end_word" I64 (PtrToInt heapLimit)
            below <- emitValue "heap_below_limit" I1 (Compare LeU I64 (typedOperand nextWord) (typedOperand limitWord))
            room <- emitValue "heap_room" I64 (Binary Sub I64 (typedOperand limitWord) (typedOperand nextWord))
            roomWords <- emitValue "heap_room_words" I64 (Binary ShrU I64 (typedOperand room) (OperandLiteral (LitInt 3)))
            -- With 'lowerHeapEras', the object has one more word, its
            -- era word. The runtime path adds it itself.
            eras <- eraWords
            objectWords <- if eras /= 0 then typedOperand <$> emitValue "heap_object_words" I64 (Binary Add I64 words' (OperandLiteral (LitInt eras))) else pure words'
            enough <- emitValue "heap_enough" I1 (Compare GeU I64 (typedOperand roomWords) objectWords)
            small <- emitValue "heap_small" I1 (Compare LeU I64 words' (OperandLiteral (LitInt inlineAllocationWords)))
            nursery <- emitValue "heap_nursery" I1 (Binary And I1 (typedOperand below) (typedOperand enough))
            fits <- emitValue "heap_fits" I1 (Binary And I1 (typedOperand small) (typedOperand nursery))
            bytes <- emitValue "heap_bytes" I64 (Binary Shl I64 words' (OperandLiteral (LitInt 3)))
            objectBytes <- if eras /= 0 then typedOperand <$> emitValue "heap_object_bytes" I64 (Binary Shl I64 objectWords (OperandLiteral (LitInt 3))) else pure (typedOperand bytes)
            end <- emitValue "hp" Ptr (PtrAdd (contextHeap context) objectBytes)
            runtime <- freshLabel "allocate_runtime"
            allocated <- freshLabel "allocated"
            object <- fresh "memory"
            parameters <- forM relocated $ \var -> (var,) <$> fresh (varBase var)
            heap <- fresh "hp"
            let inline = Target allocated (contextHeap context : rootOperands <> [typedOperand end])
            if eras /= 0
              then do
                stamp <- freshLabel "allocate_era"
                terminate (Branch (typedOperand fits) (Target stamp []) (Target runtime []))
                beginBlock stamp []
                storeEra (contextHeap context) (typedOperand bytes)
                terminate (Jump inline)
              else terminate (Branch (typedOperand fits) inline (Target runtime []))
            beginColdBlock runtime []
            (address, moved, collected) <- runtimeAllocation
            terminate (Jump (Target allocated (address : map typedOperand moved <> [contextHeap collected])))
            beginBlock allocated ((object, Ptr) : [(parameter, Ptr) | (_, parameter) <- parameters] <> [(heap, Ptr)])
            setContext context {contextHeap = OperandVar heap}
            pure (Map.fromList ((memory, Typed (OperandVar object) Ptr) : [(var, Typed (OperandVar parameter) Ptr) | (var, parameter) <- parameters]) `Map.union` env)
          _ -> do
            (address, moved, collected) <- runtimeAllocation
            setContext collected
            pure (Map.fromList ((memory, Typed address Ptr) : zip relocated moved) `Map.union` env)
      _ -> failWith (LowerUnsupportedExpression "dynamic allocation result arity")
    GrinSafepoint top roots
      | length vars == length roots -> beginSafepoint ctx env vars top roots
      | otherwise -> failWith (LowerUnsupportedExpression "store safepoint result arity")
    GrinUpdate pointer value -> update "aihc_update" pointer value
    GrinUpdateBlackhole pointer value -> update "aihc_update_blackhole" pointer value
    GrinPrimitiveCall runtimeRep name arguments -> compilePrimitive ctx env vars runtimeRep name arguments
    GrinForeignCallExpr foreignCall arguments -> do
      (results, relocated) <- protectedForeignCall ctx env foreignCall arguments
      bindVars relocated vars results
    GrinFetch tag value -> do
      object <- pointerValue ctx env value
      -- The fields start where 'initializeFields' writes them.
      let payloadShift = nodePayloadShift (envThunkLayout (ctxEnv ctx)) tag (length vars)
      pointerTag <- nodePointerTag (ctxEnv ctx) (GrinNode tag [])
      fields <- forM (zip [0 :: Int ..] vars) $ \(index, var) -> do
        typed <- loadField (nodeRegion (ctxEnv ctx) (GrinNode tag [])) (varBase var) (grinVarRuntimeRep var) object (toInteger (8 * (index + 1 + payloadShift)) - pointerTag)
        pure (var, typed)
      pure (Map.fromList fields `Map.union` env)
    _ -> failWith (LowerUnsupportedExpression "non-direct expression remained in a CPS bind")
  where
    -- An update neither allocates nor reads the stack pointer, so the
    -- capability does not need the context for it. The update gives null
    -- when it is an escape whose promotion needs a collection.
    update symbol pointer value = do
      capability <- currentCapability
      pointerOperand <- pointerValue ctx env pointer
      valueTyped <- materialize ctx env value
      valueOperand <- coerce Ptr valueTyped
      let arguments = [capability, pointerOperand, valueOperand]
      storePauseTop capability
      stored <- callRuntime symbol (map (const Ptr) arguments) [Ptr] arguments
      failed <- emitValue "update_escape" I1 (Compare Eq Ptr stored (OperandLiteral LitNull))
      escapeCollectWhen ctx failed
      bindResults [valueTyped]
    rootArray roots = case (roots, ctxRoots ctx) of
      ([], _) -> pure (OperandLiteral LitNull)
      (_, Just array) -> pure array
      _ -> failWith (LowerUnsupportedExpression "internal: roots without a root array")
    bindResults = bindVars env vars

-- | Take the words of a reservation from the current space. The fast path is
-- the compare of the heap pointer against the heap limit and the branch
-- alone: it keeps every root and the context in the registers they already
-- sit in, so a safepoint that does not collect costs the same whatever is
-- live across it. Only the slow path spills the roots to the root array,
-- gives the capability the context, calls the collector, and reloads the roots
-- it moved and the heap context. The two paths meet at a block whose
-- parameters carry the roots and the heap context, which are the names the
-- body uses.
reserveHeap ::
  FunctionCtx ->
  ValueEnv ->
  [GrinVar] ->
  GrinValue ->
  Operand ->
  [GrinValue] ->
  [Operand] ->
  Operand ->
  LowerM ValueEnv
reserveHeap ctx env vars requiredWords words' roots rootOperands array = do
  context <- currentContext
  heapLimit <- loadHeapLimit context
  fits <- case requiredWords of
    -- A reservation of zero words is only a safepoint. It fails when a
    -- stack growth put the heap limit below the heap pointer.
    GrinLitValue (GrinLitInt _ 0) ->
      emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
    -- A fixed size is small, so the end of the reservation cannot wrap, and
    -- the reservation fits when that end is not above the heap limit.
    GrinLitValue (GrinLitInt _ requested) -> do
      reserved <- reservedWords requested
      end <- emitValue "heap_end" Ptr (PtrAdd (contextHeap context) (OperandLiteral (LitInt (8 * reserved))))
      emitValue "heap_fits" I1 (Compare LeU Ptr (typedOperand end) heapLimit)
    _ -> do
      nextWord <- emitValue "heap_word" I64 (PtrToInt (contextHeap context))
      limitWord <- emitValue "heap_end_word" I64 (PtrToInt heapLimit)
      -- A large allocation lowers the heap limit, and the stores of an
      -- earlier reservation can then pass it, so the room is valid only
      -- when the limit is not below the heap pointer.
      below <- emitValue "heap_below_limit" I1 (Compare LeU I64 (typedOperand nextWord) (typedOperand limitWord))
      room <- emitValue "heap_room" I64 (Binary Sub I64 (typedOperand limitWord) (typedOperand nextWord))
      -- A dynamic size brings the room down to words rather than the words up
      -- to bytes: a reservation the address space cannot hold then fails the
      -- compare instead of wrapping past it into the unchecked store behind.
      roomWords <- emitValue "heap_room_words" I64 (Binary ShrU I64 (typedOperand room) (OperandLiteral (LitInt 3)))
      eras <- eraWords
      -- The words are below the address space, so the double does not wrap.
      needed <- if eras /= 0 then typedOperand <$> emitValue "heap_reserved_words" I64 (Binary Shl I64 words' (OperandLiteral (LitInt 1))) else pure words'
      enough <- emitValue "heap_enough" I1 (Compare GeU I64 (typedOperand roomWords) needed)
      emitValue "heap_fits" I1 (Binary And I1 (typedOperand below) (typedOperand enough))
  collect <- freshLabel "gc_collect"
  reserved <- freshLabel "gc_reserved"
  replay <- gets stateReplay
  case replay of
    -- The code before the reservation only read values, so the function
    -- can run again from its entry after the collection. See 'Replay'.
    -- The cold path does not come back to the reserved block, so the
    -- block keeps the names of the roots and the heap context. New names
    -- there would get other registers than the names before the
    -- reservation, because the cold path also reads those, and each entry
    -- of the function would then move every root to its new register.
    Just replayed -> do
      wanted <- gets stateStackWanted
      -- The frames that the code pushes after the reservation need room in
      -- the stack chunk. The two checks share one cold path.
      let (stackWords, packedWords) = case requiredWords of
            GrinLitValue (GrinLitInt _ requested)
              | Just packedStack <- packStackWords replayed wanted -> (wanted, OperandLiteral (LitInt (requested + packedStack)))
            _ -> (0, words')
      if stackWords == 0
        then terminate (Branch (typedOperand fits) (Target reserved []) (Target collect []))
        else do
          stackCheck <- freshLabel "stack_check"
          terminate (Branch (typedOperand fits) (Target stackCheck []) (Target collect []))
          beginBlock stackCheck []
          branchStackFits context stackWords reserved collect
      collectAndReplay ctx context replayed collect packedWords
      beginBlock reserved []
      modify' (\state -> state {stateStackRoom = 8 * toInteger stackWords})
      pure (Map.fromList [(var, Typed root Ptr) | (var, root) <- zip vars rootOperands] `Map.union` env)
    Nothing -> do
      parameters <- forM vars $ \var -> do
        parameter <- fresh (varBase var)
        pure (var, parameter)
      heap <- fresh "hp"
      let heapArguments current = [contextHeap current]
      terminate (Branch (typedOperand fits) (Target reserved (rootOperands <> heapArguments context)) (Target collect []))
      beginColdBlock collect []
      endReplay
      forM_ (zip [0 :: Int ..] rootOperands) $ \(index, root) ->
        storeSlot AnyRegion Ptr root array (toInteger (8 * index))
      -- The compare above is the reservation, so this is the collector rather
      -- than a second reservation that would repeat it. The function's table
      -- travels as an argument: this is the only place a collection runs on
      -- behalf of a running compiled function.
      capability <- capabilityOperand context
      storeContext capability context
      srt <- useSrt ctx
      (relocated, collected) <- callHeapCollect capability [words', OperandLiteral (LitInt (toInteger (length roots))), array, srt] $ do
        relocated <- forM (zip [0 :: Int ..] vars) $ \(index, var) ->
          loadSlot AnyRegion (varBase var) Ptr array (toInteger (8 * index))
        collected <- loadHeapContext capability context
        pure (relocated, collected)
      terminate (Jump (Target reserved (map typedOperand relocated <> heapArguments collected)))
      beginBlock reserved ([(parameter, Ptr) | (_, parameter) <- parameters] <> [(heap, Ptr)])
      setContext context {contextHeap = OperandVar heap}
      -- A store safepoint before the reservation must take the new names
      -- of its roots. A collection on the cold path above moves the roots,
      -- so the old names can point to objects that moved. The old names
      -- also stay live to each escape collection of the store, and with
      -- the new names they would double the values that are live there.
      let renamed = Map.fromList (zip rootOperands [OperandVar parameter | (_, parameter) <- parameters])
          rename safepoint = safepoint {safepointRoots = map (\root -> Map.findWithDefault root root renamed) (safepointRoots safepoint)}
      modify' (\state -> state {stateSafepoint = rename <$> stateSafepoint state})
      pure (Map.fromList [(var, Typed (OperandVar parameter) Ptr) | (var, parameter) <- parameters] `Map.union` env)

-- | The words of the frames that the code after a check pushes, in the form
-- that the collection gets. When the runtime continues the stack in the next
-- chunk, it copies the own frame of the function there. The room thus
-- contains that frame. There is no check when the code pushes no frame or too
-- many words.
packStackWords :: Replay -> Int -> Maybe Integer
packStackWords (Replay _ _ repush) wanted
  | wanted > 0 && ownWords + toInteger wanted <= stackCheckWordLimit = Just ((2 * toInteger wanted + ownBit) * 2 ^ (48 :: Int))
  | otherwise = Nothing
  where
    ownWords = maybe 0 ((`div` 8) . snd) repush
    ownBit = if ownWords > 0 then 1 else 0

-- | Go to the first label if the stack chunk has room for the given words.
-- Otherwise go to the second label.
branchStackFits :: Context -> Int -> Label -> Label -> LowerM ()
branchStackFits context stackWords fits full = do
  end <- emitValue "sp_end" Ptr (PtrAdd (contextStack context) (OperandLiteral (LitInt (8 * toInteger stackWords))))
  stackLimit <- loadStackLimit context
  stackFits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
  terminate (Branch (typedOperand stackFits) (Target fits []) (Target full []))

-- | The cold block of a check: collect, and run the function again from its
-- entry.
collectAndReplay :: FunctionCtx -> Context -> Replay -> Label -> Operand -> LowerM ()
collectAndReplay ctx context (Replay code arguments repush) collect packedWords = do
  beginColdBlock collect []
  endReplay
  -- The function runs again from its entry and counts its entry again.
  when (lowerTicky (envOptions (ctxEnv ctx)) && lowerUnitKind (envOptions (ctxEnv ctx)) == LibraryUnit) $
    adjustTickyEntry (ctxFunctionName ctx) (-1)
  target <- targetM
  helper <- requireHelper (HelperCollectReplay (helperShape target [ty | (_, ty, _) <- arguments]))
  info <- replayInfo [(ty, root) | (_, ty, root) <- arguments]
  replayContext <- case repush of
    Nothing -> pure context
    Just (frame, bytes) -> do
      stack <- emitValue "sp" Ptr (PtrAdd frame (OperandLiteral (LitInt bytes)))
      pure context {contextStack = typedOperand stack}
  srt <- useSrt ctx
  values <- mapM (\(operand, ty, _) -> helperWord target (Typed operand ty)) arguments
  terminate (TailCall helper (contextOperands replayContext <> values <> [OperandLiteral (LitSymbol code), srt, packedWords, info]))

-- | Check the stack chunk one time for all frames that an expression pushes,
-- while the function can still run again from its entry. Without this check,
-- each push has a check and a cold path of its own. The check also gives a
-- recursion that does not allocate a place to collect: a stack growth charges
-- the nursery, and the cold path collects when the charges used it.
--
-- The check comes at the end of the code that can run again. When this code
-- ends in a branch, the check is in the branch. When an effect comes before
-- the branches, the check comes before the effect, also when only one branch
-- pushes a frame.
reserveStack :: FunctionCtx -> GrinExpr -> LowerM ()
reserveStack ctx expression = do
  replay <- gets stateReplay
  case replay of
    Just replayed
      | pushesFrame expression,
        Just packedStack <- packStackWords replayed wanted -> do
          context <- currentContext
          full <- freshLabel "stack_full"
          reserved <- freshLabel "stack_reserved"
          branchStackFits context wanted reserved full
          collectAndReplay ctx context replayed full (OperandLiteral (LitInt packedStack))
          beginBlock reserved []
          modify' (\state -> state {stateStackRoom = 8 * toInteger wanted})
    _ -> pure ()
  where
    wanted = pushedFrameWords (ctxEnv ctx) expression
    -- Whether a path through the expression pushes a frame. A frame only
    -- for an evaluation, and the update frame of a thunk, are often the one
    -- push of a function. The plain growth of the stack is then the faster
    -- cold path, and the evaluation is a safepoint.
    pushesFrame current =
      case current of
        GrinBind [frame] (GrinStoreUnchecked _) (GrinCpsEval _ _ _ (GrinVarValue continuation)) | frame == continuation -> False
        GrinBind _ (GrinStoreUnchecked (GrinNode (GrinClosure name _) _)) body | name == grinUpdateFrameFunction -> pushesFrame body
        GrinBind _ (GrinStoreUnchecked node) _ | isFrameNode (ctxEnv ctx) node -> True
        GrinBind _ _ body -> pushesFrame body
        GrinStoreRecUnchecked _ body -> pushesFrame body
        GrinIfWhnf _ ready slow -> pushesFrame ready || pushesFrame slow
        GrinCase _ _ alternatives -> any (pushesFrame . grinAltRhs) alternatives
        _ -> False

-- | Bind the result variables of a direct expression, converting each value
-- to the representation of its variable.
bindVars :: ValueEnv -> [GrinVar] -> [Typed] -> LowerM ValueEnv
bindVars env vars values
  | length vars /= length values = failWith (LowerUnsupportedExpression "direct expression result arity")
  | otherwise = do
      bound <- forM (zip vars values) $ \(var, value) -> do
        typed <- coerceTo (repType (grinVarRuntimeRep var)) value
        pure (var, typed)
      pure (Map.fromList bound `Map.union` env)

-- | One object of a reservation the code before it has already made, or a
-- continuation frame, which goes on the stack of the thread and needs no
-- reservation.
-- For a frame, the result also gives the parent to store in field zero: the
-- first field of the node, or the forward frame of a new chunk when the
-- push started one. See 'pushStackFrame'.
allocateNode :: FunctionCtx -> ValueEnv -> GrinNode -> LowerM (Typed, Maybe Operand)
allocateNode ctx env node = do
  info <- nodeInfoSymbol (ctxEnv ctx) node
  let region = nodeRegion (ctxEnv ctx) node
  (object, parent) <-
    if isFrameNode (ctxEnv ctx) node
      then do
        -- Field zero of every continuation frame is its parent continuation.
        given <- case grinNodeFields node of
          field : _ -> pointerValue ctx env field
          [] -> pure (OperandLiteral LitNull)
        (frame, parent) <- pushFrame (nodeWords (envThunkLayout (ctxEnv ctx)) node) given
        pure (frame, Just parent)
      else do
        profiling <- getsUnit unitProfileAllocations
        when profiling (countAllocation info (grinNodeTag node) (nodeWords (envThunkLayout (ctxEnv ctx)) node))
        object <- bumpAllocate (nodeWords (envThunkLayout (ctxEnv ctx)) node)
        pure (object, Nothing)
  let Typed header headerType
        | region == StackRegion = programFrameWord (ctxEnv ctx) info
        | otherwise = infoHeader (ctxEnv ctx) info
  storeSlot region headerType header (typedOperand object) 0
  -- The shared info table of an unsaturated constructor does not say how wide
  -- this stage is, so the object records the count itself.
  when (isPartialConstructorNode node) $
    storeSlot region I64 (OperandLiteral (LitInt (toInteger (length (grinNodeFields node))))) (typedOperand object) 8
  pure (object, parent)

-- | Add one object of the given words to the allocation counter of an info
-- table. The counters are pairs of words, the objects and the words, in the
-- order the info tables first occur. See 'lowerProfileAllocations'.
countAllocation :: Symbol -> GrinNodeTag -> Int -> LowerM ()
countAllocation info tag words' = do
  sites <- getsUnit unitProfileSites
  index <- case Map.lookup info sites of
    Just (index, _) -> pure index
    Nothing -> do
      let index = Map.size sites
      modifyUnit (\unit -> unit {unitProfileSites = Map.insert info (index, profileName tag) sites})
      pure index
  let counters = OperandLiteral (LitSymbol allocationCountsSymbol)
      offset = toInteger (16 * index)
  objects <- loadSlot AnyRegion "objects" I64 counters offset
  objects' <- emitValue "objects" I64 (Binary Add I64 (typedOperand objects) (OperandLiteral (LitInt 1)))
  storeSlot AnyRegion I64 (typedOperand objects') counters offset
  allocated <- loadSlot AnyRegion "words" I64 counters (offset + 8)
  allocated' <- emitValue "words" I64 (Binary Add I64 (typedOperand allocated) (OperandLiteral (LitInt (toInteger words'))))
  storeSlot AnyRegion I64 (typedOperand allocated') counters (offset + 8)
  -- The first object of a counter registers the table of the unit with
  -- the runtime. A unit that counts nothing stays out of the report.
  first <- emitValue "first_object" I1 (Compare Eq I64 (typedOperand objects) (OperandLiteral (LitInt 0)))
  register <- freshLabel "profile_register"
  counted <- freshLabel "profile_counted"
  terminate (Branch (typedOperand first) (Target register []) (Target counted []))
  beginColdBlock register []
  _ <- callRuntime "aihc_allocation_profile_register" [Ptr] [] [OperandLiteral (LitSymbol allocationTableSymbol)]
  terminate (Jump (Target counted []))
  beginBlock counted []
  where
    -- A linked name separates its package, module and name with control
    -- characters, which a C string cannot hold.
    profileName current =
      T.map (\c -> if c < ' ' then ':' else c) $
        case current of
          GrinConstructor name remaining -> "C " <> name <> (if remaining == 0 then "" else "/" <> T.pack (show remaining))
          GrinClosure name layouts -> "P " <> unFunctionName name <> "/" <> T.pack (show (length layouts))
          GrinThunk name -> "F " <> unFunctionName name

-- | The symbols of the allocation profile of a unit: the counters, the
-- names, and the table that the unit gives the runtime. Each unit has its
-- own, so the symbols are internal.
allocationCountsSymbol, allocationNamesSymbol, allocationTableSymbol :: Symbol
allocationCountsSymbol = Symbol "aihc_allocation_profile_counts"
allocationNamesSymbol = Symbol "aihc_allocation_profile_names"
allocationTableSymbol = Symbol "aihc_allocation_profile_table"

-- | The data of the allocation profile of a unit, after its code: the
-- zeroed counters, the name of each, and the table of the runtime with
-- their number. See @AihcAllocationTable@ in the runtime. The runtime
-- writes the link and the registered flag of the table.
lowerAllocationProfile :: LowerM ()
lowerAllocationProfile = do
  target <- targetM
  sites <- getsUnit (List.sortOn fst . Map.elems . unitProfileSites)
  names <- forM sites $ \(index, name) -> do
    let symbol = Symbol ("aihc_allocation_profile_name_" <> T.pack (show index))
    emitItem (ItemData (DataItem symbol Internal False 1 0 [DataBytes (TE.encodeUtf8 name), DataInt I8 0]))
    pure symbol
  emitItem (ItemData (DataItem allocationCountsSymbol Internal True 8 0 (if null sites then [DataInt I64 0] else concat [[DataInt I64 0, DataInt I64 0] | _ <- sites])))
  emitItem (ItemData (DataItem allocationNamesSymbol Internal False (toInteger (lowerWordSize target)) 0 (if null names then [DataNull] else [DataSymbol symbol 0 | symbol <- names])))
  emitItem (ItemData (DataItem allocationTableSymbol Internal True 8 0 [DataInt I64 (toInteger (length sites)), DataInt I64 0, DataSymbol allocationNamesSymbol 0, DataSymbol allocationCountsSymbol 0, DataNull]))

-- | Add one to the entry counter of a function, in the counter row of the
-- capability. The table of the unit holds the rows and the bytes of one
-- row. A table without rows gets them from the runtime first: the first
-- count of each function and capability tests it. See 'lowerTicky' and
-- @AihcTickyTable@ in the runtime.
countTickyEntry :: FunctionName -> LowerM ()
countTickyEntry name = do
  capability <- currentCapability
  let table = OperandLiteral (LitSymbol tickyTableSymbol)
  given <- loadSlot AnyRegion "ticky_counts" Ptr table tickyTableCountsOffset
  missing <- emitValue "ticky_missing" I1 (Compare Eq Ptr (typedOperand given) (OperandLiteral LitNull))
  register <- freshLabel "ticky_register"
  counted <- freshLabel "ticky_rows"
  terminate (Branch (typedOperand missing) (Target register []) (Target counted [typedOperand given]))
  beginColdBlock register []
  registered <- callRuntime "aihc_ticky_register" [Ptr, Ptr] [Ptr] [capability, table]
  terminate (Jump (Target counted [registered]))
  counts <- fresh "ticky_counts"
  beginBlock counted [(counts, Ptr)]
  addTickyEntry name (OperandVar counts) 1

-- | Add a value to the entry counter of a function whose unit already has
-- its rows. A collection that runs the function again from its entry
-- subtracts one. The thread can then continue on a different capability,
-- so one row can go below zero, but the sum of the rows stays exact.
adjustTickyEntry :: FunctionName -> Integer -> LowerM ()
adjustTickyEntry name delta = do
  counts <- loadSlot AnyRegion "ticky_counts" Ptr (OperandLiteral (LitSymbol tickyTableSymbol)) tickyTableCountsOffset
  addTickyEntry name (typedOperand counts) delta

-- | Add a value to the entry counter of a function, in the row of the
-- capability. Each function of the unit has one counter, in the order of
-- its first count.
addTickyEntry :: FunctionName -> Operand -> Integer -> LowerM ()
addTickyEntry name counts delta = do
  target <- targetM
  known <- getsUnit unitTickyFunctions
  index <- case Map.lookup name known of
    Just index -> pure index
    Nothing -> do
      let index = Map.size known
      modifyUnit (\unit -> unit {unitTickyFunctions = Map.insert name index known})
      pure index
  capability <- currentCapability
  row <- loadSlot AnyRegion "ticky_row" I64 capability (capabilityIndexOffset target)
  rowBytes <- loadSlot AnyRegion "ticky_row_bytes" I64 (OperandLiteral (LitSymbol tickyTableSymbol)) 8
  offset <- emitValue "ticky_offset" I64 (Binary Mul I64 (typedOperand row) (typedOperand rowBytes))
  base <- emitValue "ticky_base" Ptr (PtrAdd counts (typedOperand offset))
  entries <- loadSlot AnyRegion "entries" I64 (typedOperand base) (toInteger (8 * index))
  entries' <- emitValue "entries" I64 (Binary Add I64 (typedOperand entries) (OperandLiteral (LitInt delta)))
  storeSlot AnyRegion I64 (typedOperand entries') (typedOperand base) (toInteger (8 * index))

-- | Count the control-flow edge from the last counted place to this place,
-- in a unit with 'lowerFuzz'. This is the edge coverage of AFL. Each place
-- has a fixed number. The number of the edge is the exclusive or of the
-- number of this place and the half of the number of the last place. The
-- half keeps the edge from A to B apart from the edge from B to A.
--
-- The counter is one byte. After 255 it goes to 1 and not to 0, so an edge
-- that ran never looks like an edge that did not run. The runtime owns the
-- counters. See @aihc_fuzz.c@ in the runtime.
--
-- The number of a place comes from the name of its function and its
-- position in the function. Thus it is the same in each build of the same
-- code, and a copy of a function has the numbers of the original.
countFuzzEdge :: LowerEnv -> FunctionName -> LowerM ()
countFuzzEdge env name =
  when (lowerFuzz (envOptions env)) $ do
    position <- getsUnit unitFuzzPlaces
    modifyUnit (\unit -> unit {unitFuzzPlaces = position + 1})
    requireExternData fuzzMapSymbol
    requireExternData fuzzPreviousSymbol
    let place = fuzzPlace name position
        previousPlace = OperandLiteral (LitSymbol fuzzPreviousSymbol)
        counters = OperandLiteral (LitSymbol fuzzMapSymbol)
        binary base operation left right = typedOperand <$> emitValue base I64 (Binary operation I64 left (OperandLiteral (LitInt right)))
    previous <- loadSlot AnyRegion "fuzz_previous" I64 previousPlace 0
    edge <- binary "fuzz_edge" Xor (typedOperand previous) place
    counter <- typedOperand <$> emitValue "fuzz_counter" Ptr (PtrAdd counters edge)
    count <- emitValue "fuzz_count" I8 (Load I8 (byteAddress counter 0) (byteAlignment 1))
    wide <- typedOperand <$> emitValue "fuzz_count" I64 (Convert ZExt I8 (typedOperand count) I64)
    next <- binary "fuzz_count" Add wide 1
    carry <- binary "fuzz_carry" ShrU next 8
    kept <- typedOperand <$> emitValue "fuzz_count" I64 (Binary Add I64 next carry)
    narrow <- emitValue "fuzz_count" I8 (Convert Trunc I64 kept I8)
    emit [] (Store I8 (typedOperand narrow) (byteAddress counter 0) (byteAlignment 1))
    storeSlot AnyRegion I64 (OperandLiteral (LitInt (place `div` 2))) previousPlace 0

-- | The counters of the edges, and the half of the number of the last
-- place.
fuzzMapSymbol, fuzzPreviousSymbol :: Symbol
fuzzMapSymbol = Symbol "aihc_fuzz_map"
fuzzPreviousSymbol = Symbol "aihc_fuzz_previous"

-- | The number of a place: the low 20 bits of a hash of the name of the
-- function and the position. The map of the runtime has
-- @AIHC_FUZZ_MAP_BYTES@ counters, which is two to the power of 20.
--
-- The hash is the 64-bit FNV-1a hash and then the last step of SplitMix64.
-- The last byte of an FNV-1a hash changes only a few bits. Without the last
-- step, the places of one function get the same number.
fuzzPlace :: FunctionName -> Int -> Integer
fuzzPlace (FunctionName name) position =
  toInteger (mix (BS.foldl' step 14695981039346656037 (TE.encodeUtf8 name) + fromIntegral position) .&. 0xfffff)
  where
    step :: Word64 -> Word8 -> Word64
    step hash byte = (hash `xor` fromIntegral byte) * 1099511628211
    mix word0 = word2 `xor` (word2 `shiftR` 31)
      where
        word1 = (word0 `xor` (word0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
        word2 = (word1 `xor` (word1 `shiftR` 27)) * 0x94d049bb133111eb

-- | Add one to the counter of a tick box. The coverage table of the module
-- of the box has the layout of @HpcModuleInfo@ of the runtime of GHC, followed by
-- one word that tells whether the runtime has the table. The first tick of
-- the module gives the table to the runtime. The counters are not atomic,
-- as in GHC: two capabilities that add to one counter at the same time
-- can lose a count, but a counter that is not zero stays not zero. See
-- @aihc_hpc.c@ in the runtime.
countCoverageTick :: BS.ByteString -> Integer -> Integer -> Integer -> LowerM ()
countCoverageTick moduleName hash count index = do
  known <- getsUnit unitCoverageModules
  number <- case Map.lookup moduleName known of
    Just (number, _, _) -> pure number
    Nothing -> do
      let number = Map.size known
      modifyUnit (\unit -> unit {unitCoverageModules = Map.insert moduleName (number, hash, count) known})
      pure number
  let table = OperandLiteral (LitSymbol (coverageModuleSymbol number))
      counters = OperandLiteral (LitSymbol (coverageCountersSymbol number))
  registered <- loadSlot AnyRegion "hpc_registered" I64 table coverageRegisteredOffset
  missing <- emitValue "hpc_missing" I1 (Compare Eq I64 (typedOperand registered) (OperandLiteral (LitInt 0)))
  register <- freshLabel "hpc_register"
  counted <- freshLabel "hpc_count"
  terminate (Branch (typedOperand missing) (Target register []) (Target counted []))
  beginColdBlock register []
  _ <- callRuntime "aihc_hpc_register" [Ptr] [] [table]
  terminate (Jump (Target counted []))
  beginBlock counted []
  ticks <- loadSlot AnyRegion "hpc_ticks" I64 counters (8 * index)
  ticks' <- emitValue "hpc_ticks" I64 (Binary Add I64 (typedOperand ticks) (OperandLiteral (LitInt 1)))
  storeSlot AnyRegion I64 (typedOperand ticks') counters (8 * index)

-- | The symbols of the coverage table and of the counters of the module
-- with the given number in the unit.
coverageModuleSymbol, coverageCountersSymbol, coverageNameSymbol :: Int -> Symbol
coverageModuleSymbol number = Symbol ("aihc_hpc_module_" <> T.pack (show number))
coverageCountersSymbol number = Symbol ("aihc_hpc_tix_" <> T.pack (show number))
coverageNameSymbol number = Symbol ("aihc_hpc_name_" <> T.pack (show number))

-- | The offset of the word after the fields of @HpcModuleInfo@: the name,
-- the count and the hash, the counters, the @from_file@ flag, and the
-- next table.
coverageRegisteredOffset :: Integer
coverageRegisteredOffset = 40

-- | The coverage tables of the modules of the unit, after its code. A unit
-- without tick boxes gets none.
lowerCoverageTables :: LowerM ()
lowerCoverageTables = do
  modules <- getsUnit (Map.toList . unitCoverageModules)
  forM_ modules $ \(moduleName, (number, hash, count)) -> do
    emitItem (ItemData (DataItem (coverageNameSymbol number) Internal False 1 0 [DataBytes moduleName, DataInt I8 0]))
    emitItem (ItemData (DataItem (coverageCountersSymbol number) Internal True 8 0 [DataZero (8 * max 1 count)]))
    emitItem
      ( ItemData
          ( DataItem
              (coverageModuleSymbol number)
              Internal
              True
              8
              0
              [ DataSymbol (coverageNameSymbol number) 0,
                DataInt I32 (signed32 count),
                DataInt I32 (signed32 hash),
                DataSymbol (coverageCountersSymbol number) 0,
                DataInt I64 0,
                DataNull,
                DataInt I64 0
              ]
          )
      )

-- | A 32-bit word as a signed integer of the same bits.
signed32 :: Integer -> Integer
signed32 value
  | value >= 2 ^ (31 :: Int) = value - 2 ^ (32 :: Int)
  | otherwise = value

-- | The symbols of the ticky table of a unit, of the names of its
-- functions, and the offset of the rows in the table: after four words of
-- 64 bits on each target.
tickyTableSymbol, tickyNamesSymbol :: Symbol
tickyTableSymbol = Symbol "aihc_ticky_table"
tickyNamesSymbol = Symbol "aihc_ticky_names"

tickyTableCountsOffset :: Integer
tickyTableCountsOffset = 32

-- | The cache line of the Apple M-series cores. Each counter row starts on
-- its own line, so two capabilities do not write the same line.
tickyLineBytes :: Integer
tickyLineBytes = 128

-- | The ticky table of a unit, after its code: the number of counters, the
-- bytes of one row, the name of each counter, and the fields that the
-- runtime writes. See @AihcTickyTable@ in the runtime.
lowerTickyTable :: LowerM ()
lowerTickyTable = do
  target <- targetM
  functions <- getsUnit (List.sortOn snd . Map.toList . unitTickyFunctions)
  names <- forM functions $ \(name, index) -> do
    let symbol = Symbol ("aihc_ticky_name_" <> T.pack (show index))
    emitItem (ItemData (DataItem symbol Internal False 1 0 [DataBytes (TE.encodeUtf8 (profileFunctionName name)), DataInt I8 0]))
    pure symbol
  let size = toInteger (length functions)
      rowBytes = max tickyLineBytes (((8 * size + tickyLineBytes - 1) `quot` tickyLineBytes) * tickyLineBytes)
  emitItem (ItemData (DataItem tickyNamesSymbol Internal False (toInteger (lowerWordSize target)) 0 (if null names then [DataNull] else [DataSymbol symbol 0 | symbol <- names])))
  emitItem (ItemData (DataItem tickyTableSymbol Internal True 8 0 [DataInt I64 size, DataInt I64 rowBytes, DataInt I64 0, DataInt I64 0, DataNull, DataSymbol tickyNamesSymbol 0, DataNull]))

-- | The name of a function in a profile. A linked name separates its
-- package, module and name with control characters, which a C string
-- cannot hold.
profileFunctionName :: FunctionName -> Text
profileFunctionName = T.map (\c -> if c < ' ' then ':' else c) . unFunctionName
-- | Take the given words from heap that a reservation has already made: the
-- object starts at the heap pointer, and the heap pointer advances past it.
-- The caller writes the header and every field, so nothing zeroes the slots.
--
-- With 'lowerHeapEras', the object takes one more word after the given
-- words, and the era goes into that word.
bumpAllocate :: Int -> LowerM Typed
bumpAllocate words' = do
  context <- currentContext
  eras <- eraWords
  tags <- pointerTagsM
  (base, distance) <- heapPlace (contextHeap context)
  let end = distance + 8 * (toInteger words' + eras)
  next <- emitValue "hp" Ptr (PtrAdd base (OperandLiteral (LitInt end)))
  case typedOperand next of
    -- A distance of more than one signed byte makes each store longer, so
    -- the next object then starts a new base.
    OperandVar var | tags, end <= 96 -> modify' (\state -> state {stateHeapPlaces = Map.insert var (base, end) (stateHeapPlaces state)})
    _ -> pure ()
  setContext context {contextHeap = typedOperand next}
  when (eras /= 0) $
    storeEra (contextHeap context) (OperandLiteral (LitInt (8 * toInteger words')))
  pure (Typed (contextHeap context) Ptr)

-- | The base of a pointer and its distance from the base. See
-- 'stateHeapPlaces'.
heapPlace :: Operand -> LowerM (Operand, Integer)
heapPlace operand = case operand of
  OperandVar var -> gets (Map.findWithDefault (operand, 0) var . stateHeapPlaces)
  _ -> pure (operand, 0)

-- | The C arguments of the runtime of a build with 'lowerHeapEras'. The
-- runtime then gives each heap object its era word. See
-- core-libs/aihc-rts/native/aihc_runtime_internal.h.
heapErasCArguments :: [String]
heapErasCArguments = ["-DAIHC_HEAP_ERAS"]

-- | A Lir unit of the runtime as a build compiles it, from the unit that the
-- source files give. The flag is 'lowerHeapEras'. The unit with the
-- evaluation helpers also gets the 'runtimeShapeHelpers'.
runtimeLirUnit :: LowerTarget -> Bool -> Module -> Either LowerError Module
runtimeLirUnit target heapEras lirModule
  | definesEval lirModule = do
      helpers <- runtimeShapeItems target heapEras
      let Module items = unit'
      Module <$> either (Left . LowerUnsupportedExpression . T.pack . renderLoadError) Right (mergeDeclarations (items <> helpers))
  | otherwise = pure unit'
  where
    unit' = frameWordRuntimeUnit target . pointerTagsRuntimeUnit target $ (if heapEras then heapErasRuntimeUnit lirModule else lirModule)
    definesEval (Module items) = helperSymbol HelperEval `elem` [functionName function | ItemFunction function <- items]

-- | The code of the 'runtimeShapeHelpers' with the declarations that it
-- needs. The flag is 'lowerHeapEras'.
runtimeShapeItems :: LowerTarget -> Bool -> Either LowerError [Item]
runtimeShapeItems target heapEras = do
  gcProgram <- either (Left . LowerCpsError . T.pack . show) Right entryGcProgram
  let options = libraryOptions target defaultModuleSettings {moduleHeapEras = heapEras}
  snd <$> runLower options gcProgram (\(LowerUnit env _) -> mapM_ (generateHelper env) (Set.toAscList runtimeShapeHelpers))

-- | A runtime Lir unit of a build with 'lowerHeapEras'. Its constant
-- @AIHC_ERA_WORDS@ becomes one, so the runtime units give each heap object
-- its era word, as the C runtime and the compiled code do. See
-- core-libs/aihc-rts/native/aihc_constants.lir.
heapErasRuntimeUnit :: Module -> Module
heapErasRuntimeUnit (Module items) = Module (map withEraWord items)
  where
    withEraWord item = case item of
      ItemConstant constant
        | constantName constant == Symbol "AIHC_ERA_WORDS" -> ItemConstant constant {constantValue = ConstantInt 1}
      _ -> item

-- | A runtime Lir unit with the frames of the target. The source has the
-- frames of 'FrameWordCode', but @AIHC_FRAME_CODE@ is zero there.
--
-- With 'FrameWordCode', the constant becomes one, and the code of the forward
-- frame gets the 'lowerForwardedValues'. With 'FrameWordInfo', no function
-- names its info table, and the unit has no code for the forward frame.
frameWordRuntimeUnit :: LowerTarget -> Module -> Module
frameWordRuntimeUnit target (Module items) = Module $ case lowerFrameWord target of
  FrameWordCode -> map withCode items
  FrameWordInfo -> mapMaybe withInfo items
  where
    forwardEntry = Symbol "aihc_lir_chunk_forward_entry"
    withCode item = case item of
      ItemConstant constant
        | constantName constant == Symbol "AIHC_FRAME_CODE" -> ItemConstant constant {constantValue = ConstantInt 1}
      ItemFunction function
        | functionName function == forwardEntry ->
            ItemFunction
              function
                { functionParameters = functionParameters function <> forwarded,
                  functionBlocks = [block {blockTerminator = forward (blockTerminator block)} | block <- functionBlocks function]
                }
      _ -> item
    withInfo item = case item of
      ItemFunction function
        | functionName function == forwardEntry -> Nothing
        | otherwise -> Just (ItemFunction function {functionInfo = Nothing})
      ItemData object -> Just (ItemData object {dataFields = [if field == DataCode (Just forwardEntry) then DataCode Nothing else field | field <- dataFields object]})
      _ -> Just item
    forwarded = [(Var ("value_" <> T.pack (show index)), ty) | (index, ty) <- zip [1 :: Int ..] (lowerForwardedValues target)]
    forward terminator = case terminator of
      TailCallIndirect code arguments signature ->
        TailCallIndirect code (arguments <> map (OperandVar . fst) forwarded) signature {signatureParameters = signatureParameters signature <> map snd forwarded}
      _ -> terminator

-- | A runtime Lir unit of a target with pointer tags. See
-- core-libs/aihc-rts/native/aihc_constants.lir.
pointerTagsRuntimeUnit :: LowerTarget -> Module -> Module
pointerTagsRuntimeUnit target lirModule@(Module items)
  | lowerPointerTags target = Module (map withTags items)
  | otherwise = lirModule
  where
    withTags item = case item of
      ItemConstant constant
        | constantName constant == Symbol "AIHC_POINTER_TAG_BITS" -> ItemConstant constant {constantValue = ConstantInt headerPointerTag}
        | constantName constant == Symbol "AIHC_POINTER_ADDRESS_BITS" -> ItemConstant constant {constantValue = ConstantInt (negate (headerPointerTag + 1))}
      _ -> item

-- | The era words of each heap object: one with 'lowerHeapEras', and zero
-- otherwise.
eraWords :: LowerM Integer
eraWords = getsUnit (\unit -> if unitHeapEras unit then 1 else 0)

-- | Store the era of the runtime in the era word of a new heap object. The
-- era word is at the given byte offset of the object. See
-- 'lowerHeapEras'.
storeEra :: Operand -> Operand -> LowerM ()
storeEra object offset = do
  let era = Symbol "aihc_heap_era"
  requireExternData era
  value <- loadSlot AnyRegion "era" I64 (OperandLiteral (LitSymbol era)) 0
  slot <- emitValue "era_slot" Ptr (PtrAdd object offset)
  storeSlot HeapRegion I64 (typedOperand value) (typedOperand slot) 0

-- | The words that a reservation compares with the room of the nursery.
-- With 'lowerHeapEras', each object of the reservation has one more word.
-- Each object has one word or more, so twice the words are enough. The
-- runtime takes the words of the reservation and doubles them in the same
-- way. See aihc_reservation_bytes.
reservedWords :: Integer -> LowerM Integer
reservedWords words' = do
  eras <- eraWords
  pure (if eras /= 0 then 2 * words' else words')

-- | Whether a node is a continuation frame: a closure of a function that the
-- CPS pass made a continuation.
isFrameNode :: LowerEnv -> GrinNode -> Bool
isFrameNode env node =
  case grinNodeTag node of
    GrinClosure name _ -> name `Set.member` envContinuationFunctions env
    _ -> False

-- | The region of the slots of a node: a continuation frame is on the
-- stack of the thread, and every other node is a heap object.
nodeRegion :: LowerEnv -> GrinNode -> Region
nodeRegion env node = if isFrameNode env node then StackRegion else HeapRegion

-- | Push the given words on the stack of the running thread and give back
-- the frame and the parent to store in its field zero. The frame fits in the
-- current chunk when the new stack pointer is not above the stack limit, and
-- the parent is the given one. Otherwise the runtime continues the stack in
-- the next chunk, which starts with a forward frame whose parent is the
-- given one; the parent is then that forward frame, and the stack limit
-- becomes the end of the new chunk. Neither path collects, so no root
-- moves. The runtime charges a new young chunk to the nursery, so the heap
-- limit can go down on the second path. That charge reads the capability
-- copy of the heap pointer, which the second path stores before the call.
-- The caller writes the header and every field.
pushFrame :: Int -> Operand -> LowerM (Typed, Operand)
pushFrame words' parent = do
  context <- currentContext
  room <- gets stateStackRoom
  let bytes = 8 * toInteger words'
  if bytes <= room
    then do
      end <- emitValue "sp" Ptr (PtrAdd (contextStack context) (OperandLiteral (LitInt bytes)))
      setContext context {contextStack = typedOperand end}
      modify' (\state -> state {stateStackRoom = room - bytes})
      pure (Typed (contextStack context) Ptr, parent)
    else do
      (frame, parent', pushed) <- pushStackFrame context words' parent
      setContext pushed
      pure (Typed frame Ptr, parent')

-- | The most words of frames that a reservation can check, with the frame
-- that the function takes. A function with more words checks each push. The
-- words must fit in the high bits of the word that the collection gets, and
-- in an empty stack chunk.
stackCheckWordLimit :: Integer
stackCheckWordLimit = 200

-- | The words of the frames that an expression pushes on its longest path.
-- A frame that a force helper pushes does not count.
pushedFrameWords :: LowerEnv -> GrinExpr -> Int
pushedFrameWords env = go
  where
    go expression = case expression of
      GrinBind _ (GrinStoreUnchecked node) body
        | isFrameNode env node -> nodeWords (envThunkLayout env) node + go body
      GrinBind _ _ body -> go body
      GrinStoreRecUnchecked _ body -> go body
      GrinIfWhnf (GrinVarValue var) ready (GrinBind [frame] (GrinStoreUnchecked node) (GrinCpsEval _ _ (GrinVarValue evaluated) (GrinVarValue continuation)))
        | isFrameNode env node, evaluated == var, continuation == frame -> go ready
      GrinIfWhnf _ ready slow -> max (go ready) (go slow)
      GrinCase _ _ alternatives -> maximum (0 : map (go . grinAltRhs) alternatives)
      _ -> 0

-- | Push a frame on a stack with the stack pointer of the given context.
-- Give back the frame, the parent to store in its field zero, and the
-- context after the push. See 'pushFrame'.
pushStackFrame :: Context -> Int -> Operand -> LowerM (Operand, Operand, Context)
pushStackFrame context words' parent = do
  target <- targetM
  let bytes = 8 * toInteger words'
      stack = contextStack context
  end <- emitValue "sp" Ptr (PtrAdd stack (OperandLiteral (LitInt bytes)))
  stackLimit <- loadStackLimit context
  fits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
  growLabel <- freshLabel "stack_grow"
  pushedLabel <- freshLabel "stack_pushed"
  terminate (Branch (typedOperand fits) (Target pushedLabel [stack, typedOperand end, parent]) (Target growLabel []))
  beginColdBlock growLabel []
  capability <- capabilityOperand context
  -- The charge of the new chunk compares the heap limit with the capability
  -- copy of the heap pointer, so that copy is stored first. Without the
  -- store the charge reads a pointer below the one this code holds, finds
  -- room that is not there, and leaves the limit above the charge. The
  -- thread then allocates past its nursery budget. The runtime gives the
  -- stack pointer back, so only the heap pointer goes out. The runtime also
  -- sets the stack limit to the end of the new chunk. See
  -- aihc_charge_fixed and the same store in aihc_lir_eval.
  emit [] (Store Ptr (contextHeap context) (byteAddress capability (capabilityHeapNextOffset target)) (wordAlignment 1))
  grown <- callRuntime "aihc_stack_grow" [Ptr, Ptr, I64, Ptr] [Ptr] [capability, stack, OperandLiteral (LitInt (toInteger words')), parent]
  grownEnd <- emitValue "sp" Ptr (PtrAdd grown (OperandLiteral (LitInt bytes)))
  -- The runtime puts a forward frame at the start of the chunk and gives
  -- the frame after it, so the rest of the chunk follows the frame, and the
  -- forward frame is the parent of the frame.
  grownParent <- emitValue "parent" Ptr (PtrAdd grown (OperandLiteral (LitInt (negate stackChunkForwardBytes))))
  terminate (Jump (Target pushedLabel [grown, typedOperand grownEnd, typedOperand grownParent]))
  pushed <- fresh "frame"
  pushedStack <- fresh "sp"
  pushedParent <- fresh "parent"
  beginBlock pushedLabel [(pushed, Ptr), (pushedStack, Ptr), (pushedParent, Ptr)]
  pure
    ( OperandVar pushed,
      OperandVar pushedParent,
      context {contextStack = OperandVar pushedStack}
    )

-- | The words before the first field of a node. An unsaturated constructor
-- spends field zero on its applied count. A thunk with an owner word spends
-- it on that word. The payload of each of them starts one slot later.
nodePayloadShift :: ThunkLayout -> GrinNodeTag -> Int -> Int
nodePayloadShift layout tag fields
  | isPartialConstructorNode (GrinNode tag []) = 1
  | GrinThunk {} <- tag = thunkOwnerWords layout fields
  | otherwise = 0

-- | An unsaturated constructor spends field zero on its applied count, so its
-- payload starts one slot later than every other object's.
isPartialConstructorNode :: GrinNode -> Bool
isPartialConstructorNode node =
  case grinNodeTag node of
    GrinConstructor _ remaining -> constructorStage remaining == PartialConstructor
    _ -> False

-- The parent of a frame replaces its first field: see 'allocateNode'.
initializeFields :: FunctionCtx -> ValueEnv -> Typed -> Maybe Operand -> GrinNode -> LowerM ()
initializeFields ctx env object parent node =
  forM_ (zip [0 :: Int ..] (grinNodeFields node)) $ \(index, field) -> do
    typed <- case parent of
      Just operand | index == 0 -> pure (Typed operand Ptr)
      -- A collection before a replay can follow a finished thunk to its
      -- value. The runtime needs the address of the object in an update
      -- frame.
      _ | index == 1, isUpdateFrame -> (`Typed` Ptr) <$> (pointerValue ctx env field >>= pointerAddress)
      _ -> materialize ctx env field
    storeSlot (nodeRegion (ctxEnv ctx) node) (typedType typed) (typedOperand typed) (typedOperand object) (toInteger (8 * (index + 1 + payloadShift)))
  where
    payloadShift = nodePayloadShift (envThunkLayout (ctxEnv ctx)) (grinNodeTag node) (length (grinNodeFields node))
    isUpdateFrame = case grinNodeTag node of
      GrinClosure name _ -> name == grinUpdateFrameFunction
      _ -> False

-- | The tag of a pointer to a saturated constructor: the index plus one, or
-- seven for an index of six or more. The reader of a seven reads the header.
constructorPointerTag :: Int -> Integer
constructorPointerTag index = min headerPointerTag (toInteger index + 1)

-- | The tag of a pointer to a function closure: the remaining arity in
-- argument groups, or seven for more. A closure always wants one group or
-- more: 'nodePointerTag' refuses one that wants none.
closurePointerTag :: Int -> Integer
closurePointerTag arity = min headerPointerTag (toInteger arity)

-- | The tag that says only that the object is a value. A pointer to a
-- partial application of a constructor always has it.
headerPointerTag :: Integer
headerPointerTag = 7

-- | The C arguments that tell the runtime about the objects of a target: its
-- pointer tags and the first word of its frames.
objectCArguments :: LowerTarget -> [String]
objectCArguments target = ["-DAIHC_POINTER_TAGS" | lowerPointerTags target] <> ["-DAIHC_FRAME_CODE" | lowerFrameWord target == FrameWordCode]

pointerTagsM :: LowerM Bool
pointerTagsM = lowerPointerTags <$> targetM

-- | The tag of each pointer to an object of a node. A thunk and a frame
-- have zero.
nodePointerTag :: LowerEnv -> GrinNode -> LowerM Integer
nodePointerTag env node = do
  tags <- pointerTagsM
  if not tags || isFrameNode env node
    then pure 0
    else case grinNodeTag node of
      GrinThunk {} -> pure 0
      GrinClosure (FunctionName name) [] -> failWith (LowerUnsupportedExpression ("a function closure wants no argument group: " <> name))
      GrinClosure _ layouts -> pure (closurePointerTag (length layouts))
      GrinConstructor name remaining
        | constructorStage remaining == PartialConstructor -> pure headerPointerTag
        | otherwise -> case Map.lookup name (envConstructorIndices env) of
            Just index -> pure (constructorPointerTag index)
            Nothing -> failWith (LowerUnsupportedExpression ("the unit does not know the index of the constructor " <> name))

-- | A pointer to a new object with its tag.
tagPointer :: Integer -> Typed -> LowerM Typed
tagPointer tag object
  | tag == 0 = pure object
  | otherwise = do
      (base, distance) <- heapPlace (typedOperand object)
      emitValue "tagged" Ptr (PtrAdd base (OperandLiteral (LitInt (distance + tag))))

-- | The tag of a pointer as a word.
loadPointerTag :: Operand -> LowerM Typed
loadPointerTag object = maskPointer "pointer_tag" headerPointerTag object

maskPointer :: Text -> Integer -> Operand -> LowerM Typed
maskPointer base mask object = do
  word <- emitValue "pointer_word" I64 (PtrToInt object)
  emitValue base I64 (Binary And I64 (typedOperand word) (OperandLiteral (LitInt mask)))

-- | The address of an object behind a pointer with a tag that the code does
-- not know.
pointerAddress :: Operand -> LowerM Operand
pointerAddress object = do
  tags <- pointerTagsM
  if tags
    then do
      word <- maskPointer "address_word" (negate (headerPointerTag + 1)) object
      typedOperand <$> emitValue "address" Ptr (PtrFromInt (typedOperand word))
    else pure object

-- | A GRIN value as a typed Lir operand.
materialize :: FunctionCtx -> ValueEnv -> GrinValue -> LowerM Typed
materialize ctx env value =
  case value of
    GrinVarValue var ->
      case Map.lookup var env of
        Just typed -> pure typed
        Nothing -> globalReference (grinVarName var)
    GrinGlobalValue name -> globalReference name
    GrinLitValue literal ->
      case literal of
        GrinLitAddr bytes -> do
          symbol <- addrLiteralSymbol (ctxEnv ctx) bytes
          pure (Typed (OperandLiteral (LitSymbol symbol)) Ptr)
        -- The filler of an unused pointer slot of an unboxed sum. It has
        -- the pointer type: on wasm32 a pointer is narrower than an
        -- integer, and the type of a call or a continuation must match the
        -- type that the receiver expects.
        GrinLitInt runtimeRep 0
          | isPointerRuntimeRep runtimeRep -> pure (Typed (OperandLiteral LitNull) Ptr)
        _ -> case normalizedLiteralInteger literal of
          Just integer -> pure (Typed (OperandLiteral (LitInt integer)) I64)
          Nothing -> failWith (LowerUnsupportedValue "string literal")
  where
    globalReference name = do
      symbol <- referenceGlobal name
      (`Typed` Ptr) <$> staticPointer symbol

pointerValue :: FunctionCtx -> ValueEnv -> GrinValue -> LowerM Operand
pointerValue ctx env value = materialize ctx env value >>= coerce Ptr

-- | A foreign call gives one value, or none for a C procedure.
compileForeignCall :: FunctionCtx -> ValueEnv -> GrinForeignCall -> [GrinValue] -> LowerM [Typed]
compileForeignCall ctx env foreignCall arguments =
  case grinForeignCallTarget foreignCall of
    GrinForeignExport -> failWith (LowerUnsupportedExpression "a foreign export is not called")
    -- An address import materializes the symbol address instead of calling it.
    GrinForeignAddress
      | null arguments -> do
          let symbol = Symbol (grinForeignCallSymbol foreignCall)
          requireExternData symbol
          pure [Typed (OperandLiteral (LitSymbol symbol)) Ptr]
      | otherwise -> failWith (LowerUnsupportedExpression "address foreign import with arguments")
    -- The function is declared with its own signature, because a target
    -- such as wasm tells a function from data when it links.
    GrinForeignFunctionAddress pointee
      | null arguments -> do
          target <- targetM
          let symbol = Symbol (grinForeignCallSymbol foreignCall)
              (parameters, results) = runtimeCallSignatureFor target False pointee
          requireExtern symbol parameters results
          slot <- maybe (failWith (LowerUnsupportedExpression "function address has no code slot")) pure (ctxCodeSlot ctx)
          emit [] (Store Code (OperandLiteral (LitSymbol symbol)) (byteAddress slot 0) (wordAlignment 1))
          address <- emitValue "function_address" Ptr (Load Ptr (byteAddress slot 0) (wordAlignment 1))
          pure [Typed (typedOperand address) Ptr]
      | otherwise -> failWith (LowerUnsupportedExpression "address foreign import with arguments")
    GrinForeignFunction -> compileCCall ctx env False foreignCall arguments
    GrinForeignUnsafeFunction -> compileCCall ctx env False foreignCall arguments
    GrinForeignDynamic -> compileCCall ctx env False foreignCall arguments
    GrinForeignUnsafeDynamic -> compileCCall ctx env False foreignCall arguments
    -- A callback registration neither allocates nor reads the stack
    -- pointer.
    GrinForeignWrapper _ -> case arguments of
      [closure] -> do
        operand <- pointerValue ctx env closure
        capability <- currentCapability
        result <-
          callRuntime
            "aihc_callback_create"
            [Ptr, Ptr, Ptr, I64]
            [Ptr]
            [capability, operand, OperandLiteral (LitSymbol (callbackPoolSymbol foreignCall)), OperandLiteral (LitInt callbackPoolSize)]
        pure [Typed result Ptr]
      _ -> failWith (LowerUnsupportedExpression "callback creation requires one closure")

-- | Spill live heap pointers while C can call Haskell and collect.
--
-- An unsafe call of a named C function is a plain C call. It cannot call
-- Haskell, so it cannot collect, and it keeps the capability, so no other
-- capability collects while it runs. Thus it needs no root spill and no
-- foreign frame. An unsafe dynamic call keeps the frame: a function pointer
-- can be a Haskell callback, and the frame lets the runtime refuse to enter
-- it.
protectedForeignCall :: FunctionCtx -> ValueEnv -> GrinForeignCall -> [GrinValue] -> LowerM ([Typed], ValueEnv)
protectedForeignCall ctx env call arguments = case grinForeignCallTarget call of
  GrinForeignAddress -> (,env) <$> compileForeignCall ctx env call arguments
  GrinForeignFunctionAddress _ -> (,env) <$> compileForeignCall ctx env call arguments
  GrinForeignWrapper _ -> (,env) <$> compileForeignCall ctx env call arguments
  GrinForeignUnsafeFunction -> (,env) <$> compileForeignCall ctx env call arguments
  target -> do
    let roots = [(var, value) | (var, value) <- Map.toAscList env, isPointerRuntimeRep (grinVarRuntimeRep var)]
        allowed = target `notElem` [GrinForeignUnsafeFunction, GrinForeignUnsafeDynamic]
    array <- case (roots, ctxRoots ctx) of
      ([], _) -> pure (OperandLiteral LitNull)
      (_, Just array) -> pure array
      _ -> failWith (LowerUnsupportedExpression "foreign call has no root array")
    mapM_ (\(index, (_, value)) -> storeSlot AnyRegion Ptr (typedOperand value) array (8 * index)) (zip [0 ..] roots)
    frame <- maybe (failWith (LowerUnsupportedExpression "foreign call has no stack frame")) pure (ctxForeignFrame ctx)
    -- A callback runs Haskell code on the stack of this thread, above the
    -- stack pointer, and it can allocate and collect. It gives the stack
    -- back as it found it, so only the heap context comes back.
    capability <- currentCapability
    syncCapability capability
    srt <- useSrt ctx
    _ <-
      callRuntime
        "aihc_foreign_enter"
        [Ptr, Ptr, Ptr, I64, Ptr, I64]
        []
        [capability, frame, array, OperandLiteral (LitInt (toInteger (length roots))), srt, OperandLiteral (LitInt (if allowed then 1 else 0))]
    results <- compileForeignCall ctx env call arguments
    _ <- callRuntime "aihc_foreign_leave" [Ptr, Ptr] [] [capability, frame]
    reloadHeap capability
    relocated <- mapM (\(index, (var, _)) -> (var,) <$> loadSlot AnyRegion "foreign_root" Ptr array (8 * index)) (zip [0 ..] roots)
    pure (results, Map.fromList relocated `Map.union` env)

-- | Code and data pointers have the same ABI width, but distinct Lir types.
addressAsCode :: FunctionCtx -> Operand -> LowerM Operand
addressAsCode ctx pointer = do
  slot <- maybe (failWith (LowerUnsupportedExpression "dynamic call has no code slot")) pure (ctxCodeSlot ctx)
  emit [] (Store Ptr pointer (byteAddress slot 0) (wordAlignment 1))
  typedOperand <$> emitValue "function_code" Code (Load Code (byteAddress slot 0) (wordAlignment 1))

callbackPoolSize :: Integer
callbackPoolSize = 64

callbackPoolSymbol :: GrinForeignCall -> Symbol
callbackPoolSymbol call = Symbol ("aihc_callbacks_" <> renderLinkedFunctionSymbol (grinForeignCallName call))

-- | Each entry has a distinct address and a slot with a protected closure.
lowerCallbackPool :: GrinForeignCall -> GrinForeignSignature -> LowerM ()
lowerCallbackPool call signature = do
  let Symbol pool = callbackPoolSymbol call
      stop = Symbol (pool <> "_stop")
      info = Symbol (pool <> "_info")
      entries = [Symbol (pool <> "_" <> T.pack (show index)) | index <- [0 .. callbackPoolSize - 1]]
  target <- targetM
  emitItem (ItemData (DataItem (Symbol pool) Internal True (toInteger (lowerWordSize target)) 0 (concatMap (\entry -> [DataCode (Just entry), DataNull, DataNull, DataNull]) entries)))
  callbackStopFunction info stop signature
  forM_ entries $ \entry ->
    callbackEntryFunction entry Internal signature $ \frame ->
      () <$ callRuntime "aihc_callback_enter" [Ptr, Code, Ptr] [] [frame, OperandLiteral (LitSymbol entry), OperandLiteral (LitSymbol info)]

-- | The C function of a foreign export. Its name is the symbol of the
-- export. It applies the closure in the public global that the name of the
-- call names, as a callback entry applies the closure of its slot.
lowerForeignExportEntry :: GrinForeignCall -> LowerM ()
lowerForeignExportEntry call = do
  let symbol = grinForeignCallSymbol call
      signature = grinForeignCallSignature call
      stop = Symbol ("aihc_export_" <> symbol <> "_stop")
      info = Symbol ("aihc_export_" <> symbol <> "_info")
      closure = globalSymbol (grinForeignCallName call)
  requireExternData closure
  callbackStopFunction info stop signature
  callbackEntryFunction (Symbol symbol) Export signature $ \frame -> do
    function <- staticPointer closure
    () <$ callRuntime "aihc_callback_export_enter" [Ptr, Ptr, Ptr] [] [frame, function, OperandLiteral (LitSymbol info)]

-- | The stop frame of a callback gives the context back to the capability:
-- the foreign call that ran the callback loads the heap context from there.
--
-- The stop frame goes above the frames of the thread that made the foreign
-- call, in the same stack chunk. A collector walks the frames of a chunk
-- through their parent fields, and it records that it scanned all frames
-- below the first frame it walked. Thus the stop frame has one pointer
-- field: the top frame of that thread, or null. The runtime fills it.
callbackStopFunction :: Symbol -> Symbol -> GrinForeignSignature -> LowerM ()
callbackStopFunction info stop signature = do
  let resultTypes = map repType (grinForeignCallResultReps signature)
  continuationInfoItems (ContinuationSpec info stop [(Ptr, True)] resultTypes ContinuationFrameStop)
  (context, contextParameters) <- freshContext
  parent <- fresh "parent"
  values <- mapM (\ty -> (,ty) <$> fresh "result") resultTypes
  beginBlock (Label "entry") []
  result <- case values of
    [(value, ty)] -> coerce I64 (Typed (OperandVar value) ty)
    [] -> pure (OperandLiteral (LitInt 0))
    _ -> failWith (LowerUnsupportedExpression "a callback has too many results")
  capability <- capabilityOperand context
  storeContext capability context
  _ <- callRuntime "aihc_callback_return" [Ptr, I64] [] [capability, result]
  terminate (Return [])
  finishFunction stop Internal (contextParameters <> ((parent, Ptr) : values)) [] AihcConvention

-- | A C function that runs a Haskell callback. The enter action fills the
-- callback frame: the capability, the closure, and the stop frame.
callbackEntryFunction :: Symbol -> Linkage -> GrinForeignSignature -> (Operand -> LowerM ()) -> LowerM ()
callbackEntryFunction entry linkage signature enter = do
  target <- targetM
  let rawShape = applyShape (grinForeignOperandReps signature)
      (parameters, results) = runtimeCallSignatureFor target False signature
  arguments <- mapM (\ty -> (,ty) <$> fresh "argument") parameters
  beginBlock (Label "entry") []
  frame <- typedOperand <$> emitValue "callback_frame" Ptr (StackAlloc 64 (byteAlignment 8))
  enter frame
  capability <- callRuntime "aihc_callback_machine" [Ptr] [Ptr] [frame]
  closure <- callRuntime "aihc_callback_closure" [Ptr] [Ptr] [frame]
  continuation <- callRuntime "aihc_callback_continuation" [Ptr] [Ptr] [frame]
  converted <- zipWithM (\foreignTy (value, ty) -> extendForeignResult foreignTy (Typed (OperandVar value) ty)) (grinForeignArgumentTypes signature) arguments
  apply <- requireHelper (HelperApply [rawShape])
  context <- loadContext capability
  emit [] (Call apply (contextOperands context <> (closure : continuation : map typedOperand converted)))
  result <- callRuntime "aihc_callback_leave" [Ptr] [I64] [frame]
  returned <- mapM (\ty -> coerce ty (Typed result I64)) results
  terminate (Return returned)
  finishFunction entry linkage arguments results CConvention

compileRuntimeCall :: FunctionCtx -> ValueEnv -> NativeRuntimeCall -> [GrinValue] -> LowerM Typed
compileRuntimeCall ctx env runtimeCall arguments = do
  results <- compileCCall ctx env (nativeRuntimeCallPassMachine runtimeCall) (nativeRuntimeCallForeignCall runtimeCall) arguments
  case results of
    [result] -> pure result
    _ -> failWith (LowerUnsupportedExpression "runtime call without a result")

compileCCall :: FunctionCtx -> ValueEnv -> Bool -> GrinForeignCall -> [GrinValue] -> LowerM [Typed]
compileCCall ctx env passMachine foreignCall arguments = do
  target <- targetM
  let signature = grinForeignCallSignature foreignCall
      dynamic = grinForeignCallTarget foreignCall `elem` [GrinForeignDynamic, GrinForeignUnsafeDynamic]
      (parameters, results) =
        if dynamic
          then
            let (parameters', results') = runtimeCallSignatureFor target False signature {grinForeignArgumentTypes = drop 1 (grinForeignArgumentTypes signature)}
             in (Ptr : parameters', results')
          else runtimeCallSignatureFor target passMachine signature
  when (length arguments /= length (grinForeignArgumentTypes signature)) $ failWith (LowerUnsupportedExpression "foreign call arity mismatch")
  values <- mapM (materialize ctx env) arguments
  operands <- zipWithM coerce (drop (fromEnum passMachine) parameters) values
  resultOperand <-
    if grinForeignCallTarget foreignCall `elem` [GrinForeignDynamic, GrinForeignUnsafeDynamic]
      then case operands of
        pointer : rest -> do
          code <- addressAsCode ctx pointer
          case results of
            [] -> emit [] (CallIndirect code rest (Signature (drop 1 parameters) results CConvention)) >> pure (OperandLiteral (LitInt 0))
            [resultType] -> typedOperand <$> emitValue "dynamic_result" resultType (CallIndirect code rest (Signature (drop 1 parameters) results CConvention))
            _ -> failWith (LowerUnsupportedExpression "a dynamic call has too many results")
        _ -> failWith (LowerUnsupportedExpression "a dynamic call requires a function pointer")
      else do
        capability <- if passMachine then currentCapability else pure (OperandLiteral LitNull)
        if passMachine && grinForeignCallSymbol foreignCall `Set.notMember` contextFreeRuntimeCalls
          then callSynced capability (grinForeignCallSymbol foreignCall) parameters results (capability : operands)
          else callRuntime (grinForeignCallSymbol foreignCall) parameters results ([capability | passMachine] <> operands)
  case results of
    [result] -> (: []) <$> extendForeignResult (grinForeignResultType signature) (Typed resultOperand result)
    _ -> pure []

-- | The runtime calls that take the capability but neither allocate nor read
-- the stack pointer. The capability does not need the context for them.
contextFreeRuntimeCalls :: Set Text
contextFreeRuntimeCalls = Set.fromList ["aihc_my_thread_id", "aihc_array_copy"]

-- | The Lir signature of a C runtime or foreign function.
runtimeCallSignature :: Bool -> GrinForeignSignature -> ([Type], [Type])
runtimeCallSignature = runtimeCallSignatureFor posixTarget64

runtimeCallSignatureFor :: LowerTarget -> Bool -> GrinForeignSignature -> ([Type], [Type])
runtimeCallSignatureFor target passMachine signature =
  ([Ptr | passMachine] <> argumentTypes (fromEnum passMachine) (grinForeignArgumentTypes signature), maybeToList (foreignResultType (grinForeignResultType signature)))
  where
    argumentTypes _ [] = []
    argumentTypes integers (ty : rest) =
      let ordinary = foreignType ty
          next = integers + if isFloatType ordinary then 0 else 1
          actual
            | lowerPackedCStack target && integers >= 8 = case ty of
                GrinForeignInt8 -> I8
                GrinForeignWord8 -> I8
                GrinForeignInt16 -> I16
                GrinForeignWord16 -> I16
                _ -> ordinary
            | otherwise = ordinary
       in actual : argumentTypes next rest

-- | Narrow C register arguments use extension to 32 bits. GRIN stores them
-- with extension to 64 bits, so their low 32 bits hold the C value.
-- Apple ARM64 stack arguments retain their original width instead.
foreignType :: GrinForeignType -> Type
foreignType ty =
  case ty of
    GrinForeignInt -> I64
    GrinForeignInt8 -> I32
    GrinForeignInt16 -> I32
    GrinForeignInt32 -> I32
    GrinForeignInt64 -> I64
    GrinForeignWord -> I64
    GrinForeignWord8 -> I32
    GrinForeignWord16 -> I32
    GrinForeignWord32 -> I32
    GrinForeignWord64 -> I64
    GrinForeignFloat -> F32
    GrinForeignDouble -> F64
    GrinForeignAddr -> Ptr
    GrinForeignHeapObject -> Ptr
    GrinForeignClosure -> Ptr
    GrinForeignVoid -> I32

foreignResultType :: GrinForeignType -> Maybe Type
foreignResultType ty =
  case ty of
    GrinForeignVoid -> Nothing
    _ -> Just (foreignType ty)

-- | Extend a narrow C result to 64 bits from its own width, because the high
-- bits of a narrow result register are unspecified.
extendForeignResult :: GrinForeignType -> Typed -> LowerM Typed
extendForeignResult foreignTy (Typed operand actual) =
  case (foreignTy, actual) of
    (GrinForeignInt8, I8) -> emitValue "foreign_result" I64 (Convert SExt I8 operand I64)
    (GrinForeignInt16, I16) -> emitValue "foreign_result" I64 (Convert SExt I16 operand I64)
    (GrinForeignWord8, I8) -> emitValue "foreign_result" I64 (Convert ZExt I8 operand I64)
    (GrinForeignWord16, I16) -> emitValue "foreign_result" I64 (Convert ZExt I16 operand I64)
    (GrinForeignInt8, I32) -> extend SExt I8
    (GrinForeignInt16, I32) -> extend SExt I16
    (GrinForeignInt32, I32) -> emitValue "foreign_result" I64 (Convert SExt I32 operand I64)
    (GrinForeignWord8, I32) -> extend ZExt I8
    (GrinForeignWord16, I32) -> extend ZExt I16
    (GrinForeignWord32, I32) -> emitValue "foreign_result" I64 (Convert ZExt I32 operand I64)
    -- The float result returns to the integer slot it came from.
    (GrinForeignDouble, F64) -> emitValue "foreign_result" I64 (Convert Bitcast F64 operand I64)
    (GrinForeignFloat, F32) -> do
      bits <- emitValue "foreign_bits" I32 (Convert Bitcast F32 operand I32)
      emitValue "foreign_result" I64 (Convert ZExt I32 (typedOperand bits) I64)
    _ -> pure (Typed operand actual)
  where
    extend op narrowTy = do
      narrowed <- emitValue "foreign_narrow" narrowTy (Convert Trunc I32 operand narrowTy)
      emitValue "foreign_result" I64 (Convert op narrowTy (typedOperand narrowed) I64)

-- Primitives

compilePrimitive :: FunctionCtx -> ValueEnv -> [GrinVar] -> GrinRep -> Text -> [GrinValue] -> LowerM ValueEnv
compilePrimitive ctx env vars runtimeRep name arguments =
  case (name, arguments) of
    ("compactGetFirstBlock#", [owner]) ->
      compactBlockResult "aihc_compact_get_first_block" [owner]
    ("compactGetNextBlock#", [owner, previous]) ->
      compactBlockResult "aihc_compact_get_next_block" [owner, previous]
    ("compactFixupPointers#", [first, oldRoot]) -> do
      firstAddress <- pointerValue ctx env first
      oldAddress <- pointerValue ctx env oldRoot
      slot <- compactResultSlot
      capability <- currentCapability
      owner <- callSynced capability "aihc_compact_fixup_pointers" [Ptr, Ptr, Ptr, Ptr] [Ptr] [capability, firstAddress, oldAddress, slot]
      newAddress <- loadSlot AnyRegion "compact_root" Ptr slot 0
      bind [Typed owner Ptr, newAddress]
    -- A reservation before the call covers the array, so the array starts
    -- at the heap pointer. The header has the same two slots that
    -- aihc_byte_array_initialize writes: the info table and the size. The
    -- payload follows the header, and it stays uninitialized.
    (_, [GrinLitValue (GrinLitInt _ size)])
      | name == uncheckedByteArrayPrimitive -> do
          let words' = uncheckedByteArrayWords size
          array <- bumpAllocate (fromInteger words')
          let object = typedOperand array
              literal = OperandLiteral . LitInt
              info = Symbol "aihc_byte_array_info"
          requireExternData info
          storeSlot HeapRegion Ptr (OperandLiteral (LitSymbol info)) object 0
          storeSlot HeapRegion I64 (literal size) object byteArraySizeOffset
          bind [array]
    -- The charge of a movable byte array with the alignment of a word is
    -- two header slots and the payload, which has one byte or more. A small
    -- size needs no check, thus the code computes the charge itself. The
    -- runtime checks each other size, and it fails for a negative size,
    -- which is a large unsigned number here.
    ("aihcByteArrayWords#", [size, GrinLitValue (GrinLitInt _ 0), GrinLitValue (GrinLitInt _ 8)]) -> do
      bytes <- word size
      let literal = OperandLiteral . LitInt
      rounded <- emitValue "rounded" I64 (Binary Add I64 bytes (literal 23))
      slots <- emitValue "slots" I64 (Binary ShrU I64 (typedOperand rounded) (literal 3))
      empty <- emitValue "empty" I1 (Compare Eq I64 bytes (literal 0))
      charge <- emitValue "charge" I64 (Select I64 (typedOperand empty) (literal (uncheckedByteArrayWords 0)) (typedOperand slots))
      plain <- emitValue "plain" I1 (Compare LeU I64 bytes (literal (8 * inlineAllocationWords)))
      checked <- freshLabel "byte_array_checked"
      charged <- freshLabel "byte_array_charged"
      result <- fresh "words"
      terminate (Branch (typedOperand plain) (Target charged [typedOperand charge]) (Target checked []))
      beginColdBlock checked []
      checkedCharge <- callRuntime "aihc_byte_array_words" [I64, I64, I64] [I64] [bytes, literal 0, literal 8]
      terminate (Jump (Target charged [checkedCharge]))
      beginBlock charged [(result, I64)]
      bind [Typed (OperandVar result) I64]
    -- The header of a movable byte array is the info table and the size.
    -- The helper before the allocation has checked the size.
    ("aihcInitByteArray#", [memory, size, GrinLitValue (GrinLitInt _ 0), _]) -> do
      object <- pointerValue ctx env memory
      bytes <- word size
      let info = Symbol "aihc_byte_array_info"
      requireExternData info
      storeSlot HeapRegion Ptr (OperandLiteral (LitSymbol info)) object 0
      storeSlot HeapRegion I64 bytes object byteArraySizeOffset
      bind [Typed object Ptr]
    -- A shrink keeps the array where it is. A shrink to the current size
    -- changes nothing. For a smaller size, the words that the array gives
    -- up become zero, which a heap walk skips, and then a release store
    -- publishes the new size. The runtime reports a size above the current
    -- size. A negative size is a large unsigned number, thus the same
    -- compare finds it.
    ("shrinkMutableByteArray#", [array, size])
      | null vars -> do
          object <- pointerValue ctx env array
          bytes <- word size
          let literal = OperandLiteral . LitInt
              -- The bytes of the object: the header and the payload, which
              -- has one byte or more, up to the end of its last word.
              objectBytes base occupied = do
                empty <- emitValue (base <> "_empty") I1 (Compare Eq I64 occupied (literal 0))
                extra <- emitValue (base <> "_extra") I64 (Convert ZExt I1 (typedOperand empty) I64)
                payload <- emitValue (base <> "_payload") I64 (Binary Add I64 occupied (typedOperand extra))
                unrounded <- emitValue (base <> "_unrounded") I64 (Binary Add I64 (typedOperand payload) (literal 23))
                emitValue (base <> "_bytes") I64 (Binary And I64 (typedOperand unrounded) (literal (-8)))
          current <- emitValue "size" I64 (Load I64 (heapAddress object byteArraySizeOffset) (byteAlignment 8))
          same <- emitValue "same" I1 (Compare Eq I64 bytes (typedOperand current))
          smaller <- freshLabel "shrink_smaller"
          invalid <- freshLabel "shrink_invalid"
          valid <- freshLabel "shrink_valid"
          done <- freshLabel "shrink_done"
          terminate (Branch (typedOperand same) (Target done []) (Target smaller []))
          beginBlock smaller []
          grows <- emitValue "grows" I1 (Compare GtU I64 bytes (typedOperand current))
          terminate (Branch (typedOperand grows) (Target invalid []) (Target valid []))
          beginColdBlock invalid []
          _ <- callRuntime "aihc_byte_array_shrink" [Ptr, I64] [I64] [object, bytes]
          terminate (Trap "invalid byte array shrink")
          beginBlock valid []
          oldBytes <- objectBytes "old" (typedOperand current)
          newBytes <- objectBytes "new" bytes
          freed <- emitValue "freed" I64 (Binary Sub I64 (typedOperand oldBytes) (typedOperand newBytes))
          end <- emitValue "freed_start" Ptr (PtrAdd object (typedOperand newBytes))
          -- With 'lowerHeapEras', the era word follows the payload. It
          -- moves to the new end, and the old era word becomes zero, as in
          -- aihc_byte_array_shrink.
          eras <- eraWords
          if eras /= 0
            then do
              oldEnd <- emitValue "old_end" Ptr (PtrAdd object (typedOperand oldBytes))
              era <- loadSlot HeapRegion "era" I64 (typedOperand oldEnd) 0
              smallByteArraySet (typedOperand end) (literal 0) (typedOperand freed)
              storeSlot HeapRegion I64 (literal 0) (typedOperand oldEnd) 0
              storeSlot HeapRegion I64 (typedOperand era) (typedOperand end) 0
            else smallByteArraySet (typedOperand end) (literal 0) (typedOperand freed)
          emit [] (StoreAtomic Release I64 bytes (heapAddress object byteArraySizeOffset))
          terminate (Jump (Target done []))
          beginBlock done []
          pure env
    -- An arithmetic shift rounds down.
    ("divInt#", [left, GrinLitValue (GrinLitInt _ divisor)])
      | divisor > 0,
        divisor < 2 ^ (63 :: Int),
        popCount divisor == 1 -> do
          leftOperand <- word left
          result <- emitValue "result" I64 (Binary ShrS I64 leftOperand (OperandLiteral (LitInt (toInteger (countTrailingZeros (fromInteger divisor :: Word64))))))
          bind [result]
    -- For a positive divisor, @x `div` d@ is @s xor ((x xor s) `quot` d)@,
    -- where @s@ is 0, or -1 when @x@ is negative. The dividend @x xor s@ is
    -- not negative, so its quotient needs no correction.
    ("divInt#", [left, GrinLitValue (GrinLitInt _ divisor)])
      | divisor > 0,
        divisor < 2 ^ (63 :: Int) -> do
          leftOperand <- word left
          sign <- emitValue "sign" I64 (Binary ShrS I64 leftOperand (OperandLiteral (LitInt 63)))
          magnitude <- emitValue "magnitude" I64 (Binary Xor I64 leftOperand (typedOperand sign))
          quotient <- emitValue "quotient" I64 (Binary DivS I64 (typedOperand magnitude) (OperandLiteral (LitInt divisor)))
          result <- emitValue "result" I64 (Binary Xor I64 (typedOperand quotient) (typedOperand sign))
          bind [result]
    ("divInt#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      quotient <- emitValue "quotient" I64 (Binary DivS I64 leftOperand rightOperand)
      -- The multiplication is much faster than a second division
      -- instruction.
      multiple <- emitValue "multiple" I64 (Binary Mul I64 (typedOperand quotient) rightOperand)
      remainder <- emitValue "remainder" I64 (Binary Sub I64 leftOperand (typedOperand multiple))
      signs <- emitValue "signs" I64 (Binary Xor I64 leftOperand rightOperand)
      opposite <- emitValue "opposite" I1 (Compare LtS I64 (typedOperand signs) (OperandLiteral (LitInt 0)))
      nonzero <- emitValue "nonzero" I1 (Compare Ne I64 (typedOperand remainder) (OperandLiteral (LitInt 0)))
      adjust <- emitValue "adjust" I1 (Binary And I1 (typedOperand opposite) (typedOperand nonzero))
      rounded <- emitValue "rounded" I64 (Binary Sub I64 (typedOperand quotient) (OperandLiteral (LitInt 1)))
      result <- emitValue "result" I64 (Select I64 (typedOperand adjust) (typedOperand rounded) (typedOperand quotient))
      bind [result]
    (_, [left, right])
      | Just op <- lookup name binaryPrimitives -> do
          leftOperand <- word left
          rightOperand <- word right
          result <- emitValue "result" I64 (Binary op I64 leftOperand rightOperand)
          bind [result]
      | Just (op, ty, extend) <- lookup name narrowBinaryPrimitives -> do
          leftOperand <- word left
          rightOperand <- word right
          if keepsWidth op extend
            then do
              result <- emitValue "result" I64 (Binary op I64 leftOperand rightOperand)
              bind [result]
            else do
              wide <- emitValue "wide" I64 (Binary op I64 leftOperand rightOperand)
              narrow <- emitValue "narrow" ty (Convert Trunc I64 (typedOperand wide) ty)
              result <- emitValue "result" I64 (Convert extend ty (typedOperand narrow) I64)
              bind [result]
      | Just op <- lookup name comparisonPrimitives -> do
          leftOperand <- word left
          rightOperand <- word right
          flag <- emitValue "flag" I1 (Compare op I64 leftOperand rightOperand)
          result <- widen flag
          bind [result]
      | Just op <- lookup name addressComparisonPrimitives -> do
          leftOperand <- pointerValue ctx env left
          rightOperand <- pointerValue ctx env right
          flag <- emitValue "flag" I1 (Compare op Ptr leftOperand rightOperand)
          result <- widen flag
          bind [result]
      | Just (op, ty) <- lookup name floatBinaryPrimitives -> do
          leftOperand <- floatOperand ty left
          rightOperand <- floatOperand ty right
          result <- emitValue "result" ty (FloatBinary op ty leftOperand rightOperand)
          bits <- floatBits ty result
          bind [bits]
      | Just (op, ty) <- lookup name floatComparisonPrimitives -> do
          leftOperand <- floatOperand ty left
          rightOperand <- floatOperand ty right
          flag <- emitValue "flag" I1 (Compare op ty leftOperand rightOperand)
          result <- widen flag
          bind [result]
    ("compareByteArrays#", [left, leftOffset, right, rightOffset, count])
      | not checkPrimBounds -> do
          leftArray <- pointerValue ctx env left
          rightArray <- pointerValue ctx env right
          leftContents <- byteArrayPayload "left_contents" leftArray
          rightContents <- byteArrayPayload "right_contents" rightArray
          leftIndex <- word leftOffset
          rightIndex <- word rightOffset
          leftBytes <- emitValue "left_bytes" Ptr (PtrAdd (typedOperand leftContents) leftIndex)
          rightBytes <- emitValue "right_bytes" Ptr (PtrAdd (typedOperand rightContents) rightIndex)
          lengthOperand <- word count
          result <- compareBytesInline (typedOperand leftBytes) (typedOperand rightBytes) lengthOperand
          bind [Typed result I64]
    ("compareInt#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      less <- emitValue "less" I1 (Compare LtS I64 leftOperand rightOperand) >>= widen
      greater <- emitValue "greater" I1 (Compare GtS I64 leftOperand rightOperand) >>= widen
      result <- emitValue "result" I64 (Binary Sub I64 (typedOperand greater) (typedOperand less))
      bind [result]
    (_, [value])
      | Just mask <- lookup name narrowNotPrimitives -> do
          operand <- word value
          result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt mask)))
          bind [result]
    -- The argument is an evaluated value, so its info table is the one of
    -- its constructor, and the table holds the constructor index.
    (_, [value])
      | name `elem` ["dataToTagSmall#", "dataToTagLarge#"] -> do
          tags <- pointerTagsM
          pointer <- pointerValue ctx env value
          if tags && isJust (envEnumeration (ctxEnv ctx))
            then do
              -- The tag gives each index below six, and the info table
              -- each other index.
              largeLabel <- freshLabel "large_index"
              indexLabel <- freshLabel "index"
              tag <- loadPointerTag pointer
              small <- emitValue "small_index" I64 (Binary Sub I64 (typedOperand tag) (OperandLiteral (LitInt 1)))
              large <- emitValue "large" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt headerPointerTag)))
              terminate (Branch (typedOperand large) (Target largeLabel []) (Target indexLabel [typedOperand small]))
              beginBlock largeLabel []
              stored <- loadConstructorIndex (ctxEnv ctx) headerPointerTag pointer
              terminate (Jump (Target indexLabel [typedOperand stored]))
              index <- fresh "constructor_index"
              beginBlock indexLabel [(index, I64)]
              bind [Typed (OperandVar index) I64]
            else do
              object <- pointerAddress pointer
              index <- loadConstructorIndex (ctxEnv ctx) 0 object
              bind [index]
    -- The first argument is an evaluated value of a constructor with boxed
    -- fields only. The fields start after the header word.
    ("aihcDataField#", [value, position]) -> do
      object <- pointerValue ctx env value >>= pointerAddress
      offset <- word position >>= \index -> emitValue "field_offset" I64 (Binary Mul I64 index (OperandLiteral (LitInt 8)))
      slot <- emitValue "field_slot" Ptr (PtrAdd object (typedOperand offset))
      field <- loadSlot HeapRegion "field" I64 (typedOperand slot) 8
      bind [field]
    ("not#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt (-1))))
      bind [result]
    ("not64#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt (-1))))
      bind [result]
    ("notI#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Xor I64 operand (OperandLiteral (LitInt (-1))))
      bind [result]
    -- A bit reversal is a byte swap that continues down to single bits.
    (_, [value]) | name == "bitReverse#" || name == "bitReverse64#" -> do
      operand <- word value
      result <- foldM swapStage operand [32, 16, 8, 4, 2, 1]
      bind [Typed result I64]
    ("negateInt64#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Sub I64 (OperandLiteral (LitInt 0)) operand)
      bind [result]
    ("negateInt#", [value]) -> do
      operand <- word value
      result <- emitValue "result" I64 (Binary Sub I64 (OperandLiteral (LitInt 0)) operand)
      bind [result]
    ("addIntC#", [left, right]) -> signedCarry Add left right
    ("subIntC#", [left, right]) -> signedCarry Sub left right
    ("addWordC#", [left, right]) -> unsignedCarry AddCarry left right
    -- The carry comes first, as a word.
    ("plusWord2#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      low <- fresh "low"
      carry <- fresh "carry"
      emit [low, carry] (Wide AddCarry I64 leftOperand rightOperand)
      high <- widen (Typed (OperandVar carry) I1)
      bind [high, Typed (OperandVar low) I64]
    ("subWordC#", [left, right]) -> unsignedCarry SubBorrow left right
    ("timesWord2#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      low <- fresh "low"
      high <- fresh "high"
      emit [low, high] (Wide MulWideU I64 leftOperand rightOperand)
      bind [Typed (OperandVar high) I64, Typed (OperandVar low) I64]
    -- The high half is necessary when it is not the sign extension of the low
    -- half.
    ("timesInt2#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      low <- fresh "low"
      high <- fresh "high"
      emit [low, high] (Wide MulWideS I64 leftOperand rightOperand)
      sign <- emitValue "sign" I64 (Binary ShrS I64 (OperandVar low) (OperandLiteral (LitInt 63)))
      needed <- emitValue "needed" I1 (Compare Ne I64 (OperandVar high) (typedOperand sign))
      neededWord <- widen needed
      bind [neededWord, Typed (OperandVar high) I64, Typed (OperandVar low) I64]
    ("quotRemWord#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      quotient <- emitValue "quotient" I64 (Binary DivU I64 leftOperand rightOperand)
      remainder <- emitValue "remainder" I64 (Binary RemU I64 leftOperand rightOperand)
      bind [quotient, remainder]
    ("quotRemWord2#", [high, low, divisor]) -> do
      highOperand <- word high
      lowOperand <- word low
      divisorOperand <- word divisor
      quotient <- fresh "quotient"
      remainder <- fresh "remainder"
      emit [quotient, remainder] (QuotRemWide I64 highOperand lowOperand divisorOperand)
      bind [Typed (OperandVar quotient) I64, Typed (OperandVar remainder) I64]
    ("nullAddr#", []) -> bind [Typed (OperandLiteral LitNull) Ptr]
    ("realWorld#", [])
      | null vars && null (runtimeRepComponents runtimeRep) -> pure env
    ("plusAddr#", [address, offset]) -> do
      base <- pointerValue ctx env address
      delta <- word offset
      result <- emitValue "address" Ptr (PtrAdd base delta)
      bind [result]
    ("minusAddr#", [left, right]) -> do
      leftOperand <- word left
      rightOperand <- word right
      result <- emitValue "result" I64 (Binary Sub I64 leftOperand rightOperand)
      bind [result]
    ("remAddr#", [address, divisor]) -> do
      addressOperand <- word address
      divisorOperand <- word divisor
      result <- emitValue "result" I64 (Binary RemS I64 addressOperand divisorOperand)
      bind [result]
    ("addr2Int#", [address]) -> do
      operand <- word address
      bind [Typed operand I64]
    ("int2Addr#", [value]) -> do
      operand <- pointerValue ctx env value
      bind [Typed operand Ptr]
    -- The address of the heap object of an unlifted box. The bits do not
    -- change. The collector does not trace an address.
    ("aihcUnliftedToAddr#", [value]) -> do
      operand <- pointerValue ctx env value
      bind [Typed operand Ptr]
    -- The conversions between a lifted and an unlifted pointer keep the
    -- pointer.
    ("aihcUnliftedToLifted#", [value]) -> do
      operand <- pointerValue ctx env value
      bind [Typed operand Ptr]
    ("aihcLiftedToUnlifted#", [value]) -> do
      operand <- pointerValue ctx env value
      bind [Typed operand Ptr]
    ("cstringLength#", [address]) -> do
      operand <- pointerValue ctx env address
      helper <- requireHelper HelperCStringLength
      result <- emitValue "length" I64 (Call helper [operand])
      bind [result]
    -- GRIN GC used this operand to preserve its lifetime.
    -- No runtime instruction is necessary.
    ("touch#", [_])
      | null vars -> pure env
    -- A tick box of program coverage. See "Aihc.Fc.Coverage".
    ("hpcTick#", [GrinLitValue (GrinLitAddr moduleName), GrinLitValue (GrinLitInt _ hash), GrinLitValue (GrinLitInt _ count), GrinLitValue (GrinLitInt _ index)])
      | index >= 0 && index < count -> do
          countCoverageTick moduleName hash count index
          bind [Typed (OperandLiteral (LitInt 0)) I64 | _ <- vars]
    ("float2Double#", [value]) -> do
      operand <- floatOperand F32 value
      result <- emitValue "result" F64 (Convert FpExt F32 operand F64)
      bits <- floatBits F64 result
      bind [bits]
    ("double2Float#", [value]) -> do
      operand <- floatOperand F64 value
      result <- emitValue "result" F32 (Convert FpTrunc F64 operand F32)
      bits <- floatBits F32 result
      bind [bits]
    -- As in GHC, the atomic addition is sequentially consistent, and the result
    -- is the old value.
    ("fetchAddWordAddr#", [address, value]) -> do
      target <- pointerValue ctx env address
      operand <- word value
      old <- emitValue "old" I64 (AtomicRmw AtomicAdd SeqCst I64 operand (byteAddress target 0))
      bind [old]
    (_, [address, index])
      | Just (ty, scale, extend) <- lookup name addressLoadPrimitives -> do
          target <- addressElement address index scale
          value <- emitValue "value" ty (Load ty (byteAddress target 0) (byteAlignment 1))
          result <- if ty == I64 then pure value else emitValue "value" I64 (Convert extend ty (typedOperand value) I64)
          bind [result]
    (_, [left, right, addend])
      | Just (ty, negateProduct, negateAddend) <- lookup name floatMulAddPrimitives -> do
          let negated True operand = typedOperand <$> emitValue "negated" ty (FloatUnary FNeg ty operand)
              negated False operand = pure operand
          leftOperand <- floatOperand ty left >>= negated negateProduct
          rightOperand <- floatOperand ty right
          addendOperand <- floatOperand ty addend >>= negated negateAddend
          result <- emitValue "result" ty (FloatMulAdd ty leftOperand rightOperand addendOperand)
          bits <- floatBits ty result
          bind [bits]
    (_, [address, index, value])
      | Just (ty, scale) <- lookup name addressStorePrimitives -> do
          target <- addressElement address index scale
          operand <- word value
          narrow <- if ty == I64 then pure operand else typedOperand <$> emitValue "narrow" ty (Convert Trunc I64 operand ty)
          emit [] (Store ty narrow (byteAddress target 0) (byteAlignment 1))
          bind []
    -- The freeze and the thaw of a byte array change only its info table.
    -- A promotion copies a frozen byte array and collects for a mutable one.
    -- A pinned array never moves, thus it keeps its one table.
    (_, [value])
      | Just table <- lookup name byteArrayFreezePrimitives -> do
          typed <- materialize ctx env value
          let object = typedOperand typed
          pinned <- byteArrayIsPinned AnyRegion object
          movable <- symbolWord (Symbol table)
          pinnedInfo <- symbolWord pinnedByteArrayInfo
          info <- emitValue "info" I64 (Select I64 (typedOperand pinned) (typedOperand pinnedInfo) (typedOperand movable))
          storeSlot AnyRegion I64 (typedOperand info) object 0
          bind [typed]
      | Just table <- lookup name boxedArrayFreezePrimitives -> do
          typed <- materialize ctx env value
          info <- symbolWord (Symbol table)
          storeSlot AnyRegion I64 (typedOperand info) (typedOperand typed) 0
          bind [typed]
      | name `elem` ["byteArrayContents#", "mutableByteArrayContents#"] -> do
          base <- pointerValue ctx env value
          contents <- byteArrayPayload "contents" base
          bind [contents]
      | name `elem` ["isByteArrayPinned#", "isMutableByteArrayPinned#"] -> do
          base <- pointerValue ctx env value
          pinned <- byteArrayIsPinned HeapRegion base
          result <- emitValue "pinned" I64 (Convert ZExt I1 (typedOperand pinned) I64)
          bind [result]
      | name `elem` identityPrimitives -> do
          typed <- materialize ctx env value
          bind [typed]
      | Just (ty, op) <- lookup name narrowPrimitives -> do
          operand <- word value
          narrow <- emitValue "narrow" ty (Convert Trunc I64 operand ty)
          result <- emitValue "result" I64 (Convert op ty (typedOperand narrow) I64)
          bind [result]
      | Just shift <- lookup name byteSwapPrimitives -> do
          operand <- word value
          result <- byteSwap shift operand
          bind [result]
      | Just op <- lookup name bitCountPrimitives -> do
          operand <- word value
          result <- emitValue "count" I64 (Unary op I64 operand)
          bind [result]
      | Just (op, bits) <- lookup name narrowBitCountPrimitives -> do
          operand <- word value
          -- The bits above the width must not count. A leading count sees
          -- them as zeros and removes them from the count. A trailing count
          -- stops at a set bit just above the width.
          prepared <-
            if op == Ctz
              then emitValue "bounded" I64 (Binary Or I64 operand (OperandLiteral (LitInt (2 ^ bits))))
              else emitValue "masked" I64 (Binary And I64 operand (OperandLiteral (LitInt (2 ^ bits - 1))))
          count <- emitValue "count" I64 (Unary op I64 (typedOperand prepared))
          result <-
            if op == Clz
              then emitValue "count" I64 (Binary Sub I64 (typedOperand count) (OperandLiteral (LitInt (64 - bits))))
              else pure count
          bind [result]
      | Just (op, ty) <- lookup name floatUnaryPrimitives -> do
          operand <- floatOperand ty value
          result <- emitValue "result" ty (FloatUnary op ty operand)
          bits <- floatBits ty result
          bind [bits]
      | Just ty <- lookup name intToFloatPrimitives -> do
          operand <- word value
          result <- emitValue "result" ty (Convert IToFS I64 operand ty)
          bits <- floatBits ty result
          bind [bits]
      | Just ty <- lookup name floatToIntPrimitives -> do
          operand <- floatOperand ty value
          result <- emitValue "result" I64 (Convert FToIS ty operand I64)
          bind [result]
    -- The runtime objects below keep the layouts that docs/lir.md fixes
    -- for the Lir runtime units, so their accessors are loads and stores
    -- rather than runtime calls. Every field is one eight-byte slot on
    -- every target.
    -- The contents of a reference can be stored by another capability.
    ("readMutVar#", [reference]) -> do
      base <- pointerValue ctx env reference
      value <- emitValue "field" I64 (LoadDependent I64 (heapAddress base mutVarContentsOffset))
      bind [value]
    (_, [object])
      | Just (ty, offset) <- lookup name objectFieldPrimitives -> do
          base <- pointerValue ctx env object
          value <- emitValue "field" ty (Load ty (heapAddress base offset) (byteAlignment 8))
          bind [value]
    ("writeMutVar#", [reference, value]) -> do
      base <- pointerValue ctx env reference
      operand <- word value >>= emitWriteBarrier ctx base
      emit [] (StoreAtomic Release I64 operand (heapAddress base mutVarContentsOffset))
      bind []
    -- casMutVar# gives a failure flag, one when the contents differed from
    -- the expected value, and the final contents.
    ("casMutVar#", [reference, expected, replacement]) -> do
      base <- pointerValue ctx env reference
      expectedOperand <- word expected
      replacementOperand <- word replacement >>= emitWriteBarrier ctx base
      current <- emitValue "current" I64 (CompareSwap SeqCst I64 expectedOperand replacementOperand (heapAddress base mutVarContentsOffset))
      matches <- emitValue "matches" I1 (Compare Eq I64 (typedOperand current) expectedOperand)
      final <- emitValue "final" I64 (Select I64 (typedOperand matches) replacementOperand (typedOperand current))
      unchanged <- emitValue "unchanged" I1 (Compare Ne I64 (typedOperand current) expectedOperand) >>= widen
      bind [unchanged, final]
    ("isEmptyMVar#", [mvar]) -> do
      full <- mvarFull mvar
      empty <- emitValue "empty" I1 (Compare Eq I64 (typedOperand full) (OperandLiteral (LitInt 0))) >>= widen
      bind [empty]
    -- tryReadMVar# and tryTakeMVar# each give a flag and the contents. The
    -- runtime call gives the contents, or null for an empty variable, so
    -- both come from one state of the variable while another capability
    -- can change it. The caller must not look at the null placeholder, but
    -- the collector may find it in a frame slot.
    (_, [mvar])
      | name `elem` ["tryReadMVar#", "tryTakeMVar#"],
        Just tryCall <- nativeRuntimePrimitiveCall name -> do
          contents <- compileRuntimeCall ctx env tryCall [mvar]
          flag <- emitValue "flag" I1 (Compare Ne I64 (typedOperand contents) (OperandLiteral (LitInt 0))) >>= widen
          bind [flag, contents]
    -- A memory barrier of the atomic-primops package is one fence. In GHC,
    -- each barrier is a Cmm function that the package supplies.
    (_, [])
      | Just order <- lookup name fencePrimitives -> do
          emit [] (Fence order)
          bind []
    -- The atomic primitives of an Int# element are sequentially consistent.
    ("atomicReadIntArray#", [array, index]) -> do
      address <- byteArrayElement array index I64 ElementIndex
      value <- emitValue "value" I64 (LoadAtomic SeqCst I64 (byteAddress address 0))
      bind [value]
    ("atomicWriteIntArray#", [array, index, value]) -> do
      address <- byteArrayElement array index I64 ElementIndex
      operand <- word value
      emit [] (StoreAtomic SeqCst I64 operand (byteAddress address 0))
      bind []
    (_, [array, index])
      | name `elem` arrayLoadPrimitives -> do
          slot <- arrayElement array index
          value <- emitValue "element" I64 (LoadDependent I64 (heapAddress slot arrayElementsOffset))
          bind [value]
      | Just (ty, indexing, extension) <- lookup name byteArrayLoadPrimitives -> do
          address <- byteArrayElement array index ty indexing
          value <- emitValue "value" ty (Load ty (byteAddress address 0) (byteAlignment 1))
          result <- if ty == I64 then pure value else emitValue "value" I64 (Convert extension ty (typedOperand value) I64)
          bind [result]
    (_, [array, index, value])
      | name `elem` arrayStorePrimitives -> do
          base <- pointerValue ctx env array
          indexOperand <- word index
          operand <- word value >>= emitWriteBarrierAt ctx base indexOperand
          slot <- arrayElement array index
          emit [] (StoreAtomic Release I64 operand (heapAddress slot arrayElementsOffset))
          bind []
      | Just (ty, indexing) <- lookup name byteArrayStorePrimitives -> do
          address <- byteArrayElement array index ty indexing
          operand <- word value
          narrow <- if ty == I64 then pure operand else typedOperand <$> emitValue "narrow" ty (Convert Trunc I64 operand ty)
          emit [] (Store ty narrow (byteAddress address 0) (byteAlignment 1))
          bind []
    -- casArray# and casSmallArray# give a failure flag and the final
    -- element, as casMutVar# does for the contents of a reference.
    (_, [array, index, expected, replacement])
      | name `elem` arrayCasPrimitives -> do
          base <- pointerValue ctx env array
          indexOperand <- word index
          expectedOperand <- word expected
          replacementOperand <- word replacement >>= emitWriteBarrierAt ctx base indexOperand
          slot <- arrayElement array index
          current <- emitValue "current" I64 (CompareSwap SeqCst I64 expectedOperand replacementOperand (heapAddress slot arrayElementsOffset))
          matches <- emitValue "matches" I1 (Compare Eq I64 (typedOperand current) expectedOperand)
          final <- emitValue "final" I64 (Select I64 (typedOperand matches) replacementOperand (typedOperand current))
          unchanged <- emitValue "unchanged" I1 (Compare Ne I64 (typedOperand current) expectedOperand) >>= widen
          bind [unchanged, final]
    -- The bulk byte-array operations are address arithmetic and one call of
    -- the memory helper of the C runtime. As in GHC, the ranges are
    -- unchecked unless the bounds checks are on.
    (_, [source, sourceOffset, destination, destinationOffset, count])
      | Just helper <- lookup name byteArrayCopyPrimitives -> do
          from <- byteArrayRange source sourceOffset count
          to <- byteArrayRange destination destinationOffset count
          bytes <- word count
          smallByteArrayCopy (helper == "aihc_memory_move") helper to from bytes
          bind []
    (_, [array, offset, address, count])
      | name `elem` byteArrayToAddrPrimitives -> do
          from <- byteArrayRange array offset count
          to <- pointerValue ctx env address
          bytes <- word count
          _ <- callRuntime "aihc_memory_copy" [Ptr, Ptr, I64] [] [to, from, bytes]
          bind []
    ("copyAddrToByteArray#", [address, array, offset, count]) -> do
      from <- pointerValue ctx env address
      to <- byteArrayRange array offset count
      bytes <- word count
      _ <- callRuntime "aihc_memory_copy" [Ptr, Ptr, I64] [] [to, from, bytes]
      bind []
    -- A limb kernel of Integer arithmetic is one call of the runtime
    -- kernel. The indices and the count are in limbs of eight bytes.
    (_, [destination, destinationIndex, source, sourceIndex, count, multiplier])
      | Just kernel <- lookup name limbKernelPrimitives -> do
          to <- limbRange destination destinationIndex count
          from <- limbRange source sourceIndex count
          limbs <- word count
          factor <- word multiplier
          carry <- callRuntime kernel [Ptr, Ptr, I64, I64] [I64] [to, from, limbs, factor]
          bind [Typed carry I64]
    -- The square of Integer arithmetic. The kernel writes the payload of
    -- the result array and reads the payload of the source array.
    ("aihcLimbsSquare#", [result, source, size]) -> do
      resultLimbs <- byteArrayPayloadOf result
      sourceLimbs <- byteArrayPayloadOf source
      sizeOperand <- word size
      _ <- callRuntime "aihc_limbs_square" [Ptr, Ptr, I64] [] [resultLimbs, sourceLimbs, sizeOperand]
      bind []
    -- The schoolbook division of Integer arithmetic. The kernel reads and
    -- writes the payloads of the arrays, and the arguments say which limbs.
    ("aihcLimbsDivide#", [quotient, dividend, top, divisor, divisorSize, inverse, wantQuotient]) -> do
      quotientLimbs <- byteArrayPayloadOf quotient
      dividendLimbs <- byteArrayPayloadOf dividend
      divisorLimbs <- byteArrayPayloadOf divisor
      operands <- mapM word [top, divisorSize, inverse, wantQuotient]
      case operands of
        [topOperand, sizeOperand, inverseOperand, flagOperand] -> do
          _ <- callRuntime "aihc_limbs_divide" [Ptr, Ptr, I64, Ptr, I64, I64, I64] [] [quotientLimbs, dividendLimbs, topOperand, divisorLimbs, sizeOperand, inverseOperand, flagOperand]
          bind []
        _ -> failWith (LowerUnsupportedExpression "aihcLimbsDivide# operands")
    ("setByteArray#", [array, offset, count, value]) -> do
      to <- byteArrayRange array offset count
      bytes <- word count
      byte <- word value
      smallByteArraySet to byte bytes
      bind []
    _
      | Just runtimeCall <- nativeRuntimePrimitiveCall name -> do
          let sentinel = lookup name escapingRuntimeSentinels
          forM_ sentinel $ \_ -> currentCapability >>= storePauseTop
          result <- compileRuntimeCall ctx env runtimeCall arguments
          -- A runtime call that can be an escape gives a sentinel when its
          -- promotion needs a collection, and it stored nothing then.
          forM_ sentinel $ \value -> do
            flag <- emitValue "runtime_escape" I1 (Compare Eq (typedType result) (typedOperand result) value)
            escapeCollectWhen ctx flag
          case nativeRuntimeCallResultCount runtimeCall of
            0 | null vars -> pure env
            1 -> bind [result]
            _ -> failWith (LowerUnsupportedExpression ("runtime primitive result arity " <> name))
      | otherwise -> failWith (LowerUnsupportedPrimitive name)
  where
    compactResultSlot = maybe (failWith (LowerUnsupportedExpression "compact primitive has no result slot")) pure (ctxCompactResult ctx)
    compactBlockResult symbol values = do
      addresses <- mapM (pointerValue ctx env) values
      slot <- compactResultSlot
      address <- callRuntime symbol (replicate (length addresses + 1) Ptr) [Ptr] (addresses <> [slot])
      used <- loadSlot AnyRegion "compact_used" I64 slot 0
      bind [Typed address Ptr, used]
    bind = bindVars env vars
    word value = materialize ctx env value >>= coerce I64
    widen (Typed flag _) = emitValue "wide" I64 (Convert ZExt I1 flag I64)
    -- Whether an MVar holds a value, as a word: its flag is one byte.
    mvarFull mvar = do
      base <- pointerValue ctx env mvar
      flag <- emitValue "full" I8 (LoadAtomic Acquire I8 (heapAddress base mvarFullOffset))
      emitValue "full" I64 (Convert ZExt I8 (typedOperand flag) I64)
    checkPrimBounds = lowerCheckPrimBounds (envOptions (ctxEnv ctx))
    -- Leave the current block for one whose entry means the bounds check
    -- passed. The other successor reports the failure and never returns.
    boundsCheck invalid failure message = do
      failed <- freshLabel "out_of_bounds"
      inside <- freshLabel "inside"
      terminate (Branch invalid (Target failed []) (Target inside []))
      beginColdBlock failed []
      _ <- callRuntime failure [] [] []
      terminate (Trap message)
      beginBlock inside []
    -- The slot of element @index@ of a boxed array. As in GHC, the index
    -- is unchecked unless the bounds checks are on; then a negative index
    -- is a huge unsigned one, thus one comparison rejects both it and an
    -- index at or beyond the length.
    arrayElement array index = do
      base <- pointerValue ctx env array
      offset <- word index
      when checkPrimBounds $ do
        count <- emitValue "count" I64 (Load I64 (heapAddress base arrayLengthOffset) (byteAlignment 8))
        invalid <- emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand count))
        boundsCheck (typedOperand invalid) "aihc_array_bounds_fail" "boxed-array index is out of bounds"
      scaled <- emitValue "offset" I64 (Binary Mul I64 offset (OperandLiteral (LitInt 8)))
      typedOperand <$> emitValue "slot" Ptr (PtrAdd base (typedOperand scaled))
    -- The address of an element of a byte array. An element index counts
    -- elements of the width of @ty@, so it scales by that width; a byte
    -- offset is used as it is. As in GHC, neither is checked unless the
    -- bounds checks are on; then an element index is in bounds below the
    -- size divided by the width, and a byte offset when the element it
    -- starts fits before the size. The contents are a separate allocation,
    -- so the address is read last.
    byteArrayElement array index ty indexing = do
      base <- pointerValue ctx env array
      offset <- word index
      let width = typeWidth ty
          literal = OperandLiteral . LitInt
      when checkPrimBounds $ do
        size <- emitValue "size" I64 (Load I64 (heapAddress base byteArraySizeOffset) (byteAlignment 8))
        invalid <-
          case indexing of
            ElementIndex
              | width == 1 -> emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand size))
              | otherwise -> do
                  limit <- emitValue "limit" I64 (Binary DivU I64 (typedOperand size) (literal width))
                  emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand limit))
            ByteOffset
              | width == 1 -> emitValue "invalid" I1 (Compare GeU I64 offset (typedOperand size))
              | otherwise -> do
                  pastEnd <- emitValue "past_end" I1 (Compare GtU I64 offset (typedOperand size))
                  remaining <- emitValue "remaining" I64 (Binary Sub I64 (typedOperand size) offset)
                  tooLong <- emitValue "too_long" I1 (Compare GtU I64 (literal width) (typedOperand remaining))
                  emitValue "invalid" I1 (Binary Or I1 (typedOperand pastEnd) (typedOperand tooLong))
        boundsCheck (typedOperand invalid) "aihc_byte_array_bounds_fail" "byte array access is out of bounds"
      -- A literal element index gives a literal byte offset, so the address
      -- needs no multiplication at run time.
      byteOffset <-
        case offset of
          _
            | indexing == ByteOffset || width == 1 -> pure offset
          OperandLiteral (LitInt count) -> pure (literal (count * width))
          _ -> typedOperand <$> emitValue "offset" I64 (Binary Mul I64 offset (literal width))
      contents <- byteArrayPayload "contents" base
      typedOperand <$> emitValue "address" Ptr (PtrAdd (typedOperand contents) byteOffset)
    -- The address of the @count@ bytes at byte @offset@ of a byte array.
    -- With the bounds checks on, both values must be non-negative and the
    -- range must end at or before the size. A negative value is a huge
    -- unsigned one, thus the unsigned comparisons reject it too.
    byteArrayRange array offset count = do
      start <- word offset
      bytes <- word count
      byteArrayRange' array start bytes
    byteArrayRange' array start bytes = do
      base <- pointerValue ctx env array
      when checkPrimBounds $ do
        size <- emitValue "size" I64 (Load I64 (heapAddress base byteArraySizeOffset) (byteAlignment 8))
        pastEnd <- emitValue "past_end" I1 (Compare GtU I64 start (typedOperand size))
        remaining <- emitValue "remaining" I64 (Binary Sub I64 (typedOperand size) start)
        tooLong <- emitValue "too_long" I1 (Compare GtU I64 bytes (typedOperand remaining))
        invalid <- emitValue "invalid" I1 (Binary Or I1 (typedOperand pastEnd) (typedOperand tooLong))
        boundsCheck (typedOperand invalid) "aihc_byte_array_bounds_fail" "byte array access is out of bounds"
      contents <- byteArrayPayload "contents" base
      typedOperand <$> emitValue "address" Ptr (PtrAdd (typedOperand contents) start)
    -- The address of the payload of a byte array.
    byteArrayPayloadOf array = do
      base <- pointerValue ctx env array
      typedOperand <$> byteArrayPayload "contents" base
    -- The address of @count@ limbs at limb @index@ of a byte array.
    limbRange array index count = do
      start <- word index >>= scaleLimbs
      bytes <- word count >>= scaleLimbs
      byteArrayRange' array start bytes
    scaleLimbs operand = case operand of
      OperandLiteral (LitInt limbs) -> pure (OperandLiteral (LitInt (limbs * 8)))
      _ -> typedOperand <$> emitValue "bytes" I64 (Binary Mul I64 operand (OperandLiteral (LitInt 8)))
    -- The address of element @index@ of the given width. Every access uses
    -- alignment one, because the source can give an unaligned address.
    addressElement address index scale = do
      base <- pointerValue ctx env address
      offset <- word index
      scaled <-
        if scale == 1
          then pure offset
          else typedOperand <$> emitValue "offset" I64 (Binary Mul I64 offset (OperandLiteral (LitInt scale)))
      typedOperand <$> emitValue "address" Ptr (PtrAdd base scaled)
    -- A Float# value travels as its bit pattern in the low 32 bits and a
    -- Double# value as its 64-bit pattern.
    floatOperand ty value = do
      operand <- word value
      case ty of
        F32 -> do
          narrow <- emitValue "bits" I32 (Convert Trunc I64 operand I32)
          typedOperand <$> emitValue "float" F32 (Convert Bitcast I32 (typedOperand narrow) F32)
        _ -> typedOperand <$> emitValue "double" F64 (Convert Bitcast I64 operand F64)
    floatBits ty (Typed operand _) =
      case ty of
        F32 -> do
          bits <- emitValue "bits" I32 (Convert Bitcast F32 operand I32)
          emitValue "result" I64 (Convert ZExt I32 (typedOperand bits) I64)
        _ -> emitValue "result" I64 (Convert Bitcast F64 operand I64)
    -- A byte swap of a narrow value moves the value to the high bytes first,
    -- thus one 64-bit swap gives every width.
    byteSwap shift operand = do
      shifted <-
        if shift == 0
          then pure operand
          else typedOperand <$> emitValue "shifted" I64 (Binary Shl I64 operand (OperandLiteral (LitInt shift)))
      result <- foldM swapStage shifted [32, 16, 8]
      pure (Typed result I64)
    swapStage value stage = do
      let mask = OperandLiteral (LitInt (byteSwapMask stage))
      high <- emitValue "swapped" I64 (Binary ShrU I64 value (OperandLiteral (LitInt stage)))
      highPart <- emitValue "swapped" I64 (Binary And I64 (typedOperand high) mask)
      lowPart <- emitValue "swapped" I64 (Binary And I64 value mask)
      low <- emitValue "swapped" I64 (Binary Shl I64 (typedOperand lowPart) (OperandLiteral (LitInt stage)))
      typedOperand <$> emitValue "swapped" I64 (Binary Or I64 (typedOperand highPart) (typedOperand low))
    signedCarry op left right = do
      leftOperand <- word left
      rightOperand <- word right
      result <- emitValue "result" I64 (Binary op I64 leftOperand rightOperand)
      -- Signed overflow: the sign of the result differs from both operands
      -- for addition, and from the left operand and the negated right operand
      -- for subtraction.
      firstBits <- emitValue "bits" I64 (Binary Xor I64 (if op == Add then typedOperand result else leftOperand) (if op == Add then leftOperand else rightOperand))
      secondBits <- emitValue "bits" I64 (Binary Xor I64 (if op == Add then typedOperand result else leftOperand) (if op == Add then rightOperand else typedOperand result))
      overflow <- emitValue "overflow" I64 (Binary And I64 (typedOperand firstBits) (typedOperand secondBits))
      flag <- emitValue "flag" I64 (Binary ShrU I64 (typedOperand overflow) (OperandLiteral (LitInt 63)))
      bind [result, flag]
    unsignedCarry op left right = do
      leftOperand <- word left
      rightOperand <- word right
      result <- fresh "result"
      carry <- fresh "carry"
      emit [result, carry] (Wide op I64 leftOperand rightOperand)
      flag <- widen (Typed (OperandVar carry) I1)
      bind [Typed (OperandVar result) I64, flag]

-- | The mask of one stage of a 64-bit byte or bit swap. The mask keeps every
-- other block of @stage@ bits.
byteSwapMask :: Integer -> Integer
byteSwapMask stage = sum [(2 ^ stage - 1) * 2 ^ (2 * stage * block) | block <- [0 .. 64 `div` (2 * stage) - 1]]

binaryPrimitives :: [(Text, BinaryOp)]
binaryPrimitives =
  [ ("+#", Add),
    ("-#", Sub),
    ("*#", Mul),
    ("plusWord#", Add),
    ("minusWord#", Sub),
    ("timesWord#", Mul),
    ("quotWord#", DivU),
    ("remWord#", RemU),
    ("quotInt#", DivS),
    ("remInt#", RemS),
    ("and#", And),
    ("or#", Or),
    ("xor#", Xor),
    ("and64#", And),
    ("or64#", Or),
    ("xor64#", Xor),
    ("plusWord64#", Add),
    ("subWord64#", Sub),
    ("timesWord64#", Mul),
    ("quotWord64#", DivU),
    ("remWord64#", RemU),
    -- An Int64# fills a word register on each target, as an Int# does.
    ("plusInt64#", Add),
    ("subInt64#", Sub),
    ("timesInt64#", Mul),
    ("quotInt64#", DivS),
    ("remInt64#", RemS),
    ("uncheckedIShiftL64#", Shl),
    ("uncheckedIShiftRA64#", ShrS),
    ("uncheckedIShiftRL64#", ShrU),
    ("andI#", And),
    ("orI#", Or),
    ("xorI#", Xor),
    ("uncheckedShiftL#", Shl),
    ("uncheckedShiftRL#", ShrU),
    ("uncheckedIShiftL#", Shl),
    ("uncheckedIShiftRA#", ShrS),
    ("uncheckedIShiftRL#", ShrU),
    ("uncheckedShiftL64#", Shl),
    ("uncheckedShiftRL64#", ShrU),
    ("pdep#", Pdep),
    ("pext#", Pext)
  ]

-- | Binary operations whose result is a sized integer. The operation runs
-- at the width of a word and the result keeps only its low bits, which is
-- how a @Word16#@ or @Word32#@ shift or a sized addition wraps. The low
-- bits then widen again: a sized word widens with zeros and a sized int
-- widens with its sign. The operations that 'keepsWidth' names skip the
-- narrow and the widen.
-- | Whether a sized operation on two values of its width gives a value
-- of that width without a narrow. A sized value sits in a word register
-- extended to the word, with zeros for a sized word and with its sign for
-- a sized int. A bitwise operation on two such values gives the same
-- extension, and a logical right shift of a zero-extended value keeps its
-- zeros. An addition, a multiplication or a left shift can carry into the
-- bits above the width, so it narrows.
keepsWidth :: BinaryOp -> ConvertOp -> Bool
keepsWidth op extend =
  case op of
    And -> True
    Or -> True
    Xor -> True
    ShrU -> extend == ZExt
    _ -> False

-- | The complement of a sized word, with the mask of its width. The
-- exclusive or with the mask flips the bits of the width and keeps the
-- bits above it zero.
narrowNotPrimitives :: [(Text, Integer)]
narrowNotPrimitives = [("notWord8#", 0xff), ("notWord16#", 0xffff), ("notWord32#", 0xffffffff)]

narrowBinaryPrimitives :: [(Text, (BinaryOp, Type, ConvertOp))]
narrowBinaryPrimitives =
  [(name, (op, ty, ZExt)) | (name, (op, ty)) <- unsignedPrimitives]
    <> [(name, (op, ty, SExt)) | (name, (op, ty)) <- signedPrimitives]
  where
    unsignedPrimitives =
      [ ("uncheckedShiftLWord8#", (Shl, I8)),
        ("uncheckedShiftRLWord8#", (ShrU, I8)),
        ("uncheckedShiftLWord16#", (Shl, I16)),
        ("uncheckedShiftRLWord16#", (ShrU, I16)),
        ("uncheckedShiftLWord32#", (Shl, I32)),
        ("uncheckedShiftRLWord32#", (ShrU, I32)),
        ("andWord8#", (And, I8)),
        ("orWord8#", (Or, I8)),
        ("xorWord8#", (Xor, I8)),
        ("andWord16#", (And, I16)),
        ("orWord16#", (Or, I16)),
        ("xorWord16#", (Xor, I16)),
        ("andWord32#", (And, I32)),
        ("orWord32#", (Or, I32)),
        ("xorWord32#", (Xor, I32))
      ]
        <> [ (prefix <> "Word" <> width <> "#", (op, ty))
           | (width, ty) <- [("8", I8), ("16", I16), ("32", I32)],
             (prefix, op) <- [("plus", Add), ("sub", Sub), ("times", Mul)]
           ]
    signedPrimitives =
      [ (prefix <> "Int" <> width <> "#", (op, ty))
      | (width, ty) <- [("8", I8), ("16", I16), ("32", I32)],
        (prefix, op) <- [("plus", Add), ("sub", Sub), ("times", Mul)]
      ]

comparisonPrimitives :: [(Text, CompareOp)]
comparisonPrimitives =
  [ (prefix <> "Word" <> width <> "#", op)
  | width <- ["8", "16", "32"],
    (prefix, op) <- [("eq", Eq), ("ne", Ne), ("lt", LtU), ("le", LeU), ("gt", GtU), ("ge", GeU)]
  ]
    -- A sized integer keeps its sign in the full word. Thus a signed
    -- comparison of the full word gives the result of the narrow comparison.
    <> [ (prefix <> "Int" <> width <> "#", op)
       | width <- ["8", "16", "32"],
         (prefix, op) <- [("eq", Eq), ("ne", Ne), ("lt", LtS), ("le", LeS), ("gt", GtS), ("ge", GeS)]
       ]
    <> [ ("<#", LtS),
         ("==#", Eq),
         (">#", GtS),
         (">=#", GeS),
         ("<=#", LeS),
         ("/=#", Ne),
         ("eqWord#", Eq),
         ("neWord#", Ne),
         ("ltWord#", LtU),
         ("leWord#", LeU),
         ("gtWord#", GtU),
         ("geWord#", GeU),
         ("eqWord64#", Eq),
         ("neWord64#", Ne),
         ("ltWord64#", LtU),
         ("leWord64#", LeU),
         ("gtWord64#", GtU),
         ("geWord64#", GeU),
         ("eqInt64#", Eq),
         ("neInt64#", Ne),
         ("ltInt64#", LtS),
         ("leInt64#", LeS),
         ("gtInt64#", GtS),
         ("geInt64#", GeS),
         ("eqChar#", Eq),
         ("neChar#", Ne),
         ("ltChar#", LtU),
         ("leChar#", LeU),
         ("gtChar#", GtU),
         ("geChar#", GeU)
       ]

-- | Comparisons of two addresses. An address compares as an unsigned number.
-- The identity tests of the mutable heap objects belong here too: two
-- arrays or two references are the same exactly when they are one object,
-- so the test is a pointer comparison and needs no runtime call.
addressComparisonPrimitives :: [(Text, CompareOp)]
addressComparisonPrimitives =
  [ ("reallyUnsafePtrEquality#", Eq),
    ("sameMutableArray#", Eq),
    ("sameSmallMutableArray#", Eq),
    ("sameMutableByteArray#", Eq),
    ("sameMutVar#", Eq),
    ("sameTVar#", Eq),
    ("sameMVar#", Eq),
    ("eqStableName#", Eq),
    ("eqAddr#", Eq),
    ("neAddr#", Ne),
    ("ltAddr#", LtU),
    ("leAddr#", LeU),
    ("gtAddr#", GtU),
    ("geAddr#", GeU)
  ]

-- The layouts of the runtime objects, as docs/lir.md fixes them for the
-- Lir runtime units. A boxed array holds its length in its first field and
-- its elements after it; a mutable reference is a boxed array of one
-- element. A byte array holds its size and then the address of its
-- contents. An MVar holds a one-byte full flag and then its value, which
-- aihc_runtime.c asserts. A stable name holds its hash in its third slot.

arrayLengthOffset, arrayElementsOffset, mutVarContentsOffset :: Integer
arrayLengthOffset = 8
arrayElementsOffset = 16
mutVarContentsOffset = arrayElementsOffset

-- | The largest object, in heap slots, that compiled code takes from the
-- nursery itself when the size is not fixed. It is far below the size of a
-- large object of the runtime, which gets regions of its own.
inlineAllocationWords :: Integer
inlineAllocationWords = 2048

byteArraySizeOffset, byteArrayPayloadOffset :: Integer
byteArraySizeOffset = 8
byteArrayPayloadOffset = 16

-- | The payload of a byte array. It always follows the two header slots,
-- thus its address needs no load.
byteArrayPayload :: Text -> Operand -> LowerM Typed
byteArrayPayload base array = emitValue base Ptr (PtrAdd array (OperandLiteral (LitInt byteArrayPayloadOffset)))

-- | The info table of each pinned byte array. A movable byte array has one
-- of the two other tables, thus this table alone tells that an array is
-- pinned. A byte array header never has a tag.
pinnedByteArrayInfo :: Symbol
pinnedByteArrayInfo = Symbol "aihc_pinned_byte_array_info"

-- | Whether the byte array at an address has the pinned table.
byteArrayIsPinned :: Region -> Operand -> LowerM Typed
byteArrayIsPinned region object = do
  header <- emitValue "header" I64 (Load I64 (slotAddress region object 0) (byteAlignment 8))
  pinnedInfo <- symbolWord pinnedByteArrayInfo
  emitValue "is_pinned" I1 (Compare Eq I64 (typedOperand header) (typedOperand pinnedInfo))

-- | The address of a runtime data symbol as a word.
symbolWord :: Symbol -> LowerM Typed
symbolWord symbol = do
  requireExternData symbol
  emitValue "symbol" I64 (PtrToInt (OperandLiteral (LitSymbol symbol)))

mvarFullOffset :: Integer
mvarFullOffset = 8

stableNameHashOffset :: Integer
stableNameHashOffset = 16

-- | The number of a thread. It is directly after the header of the thread
-- object, and both fields are eight bytes on every target.
threadIdOffset :: Integer
threadIdOffset = 8

-- | The copies between two byte arrays, each with the memory helper of the
-- C runtime that does the copy. Only the non-overlapping copy can use a
-- copy that does not permit an overlap.
-- | The Cmm entities of @foreign import prim@ that are only a fence, with
-- the order of each fence.
fencePrimitives :: [(Text, MemoryOrder)]
fencePrimitives =
  [ ("hs_atomic_primops_store_load_barrier", SeqCst),
    ("hs_atomic_primops_load_load_barrier", Acquire),
    ("hs_atomic_primops_write_barrier", Release)
  ]

byteArrayCopyPrimitives :: [(Text, Text)]
byteArrayCopyPrimitives =
  [ ("copyByteArray#", "aihc_memory_move"),
    ("copyMutableByteArray#", "aihc_memory_move"),
    ("copyMutableByteArrayNonOverlapping#", "aihc_memory_copy")
  ]

-- | The limb kernels of Integer arithmetic, each with its runtime kernel
-- in aihc_limbs.c. Each primitive takes the destination array, the limb
-- index of the destination, the source array, the limb index of the source,
-- the limb count, and the multiplier limb. It gives the carry limb.
limbKernelPrimitives :: [(Text, Text)]
limbKernelPrimitives =
  [ ("aihcLimbsMul#", "aihc_limbs_mul_1"),
    ("aihcLimbsMulAdd#", "aihc_limbs_addmul_1")
  ]

-- | The copies from a byte array to an address.
byteArrayToAddrPrimitives :: [Text]
byteArrayToAddrPrimitives = ["copyByteArrayToAddr#", "copyMutableByteArrayToAddr#"]

-- | Reads of one field of a runtime object. Each entry gives the type of
-- the field and its byte offset.
objectFieldPrimitives :: [(Text, (Type, Integer))]
objectFieldPrimitives =
  [ ("sizeofArray#", (I64, arrayLengthOffset)),
    ("sizeofMutableArray#", (I64, arrayLengthOffset)),
    ("sizeofSmallArray#", (I64, arrayLengthOffset)),
    ("sizeofSmallMutableArray#", (I64, arrayLengthOffset)),
    ("getSizeofSmallMutableArray#", (I64, arrayLengthOffset)),
    ("sizeofByteArray#", (I64, byteArraySizeOffset)),
    ("sizeofMutableByteArray#", (I64, byteArraySizeOffset)),
    ("getSizeofMutableByteArray#", (I64, byteArraySizeOffset)),
    ("stableNameToInt#", (I64, stableNameHashOffset)),
    ("aihcThreadIdNumber#", (I64, threadIdOffset))
  ]

-- | Reads and writes of one element of a boxed array. The small-array
-- family shares the boxed-array representation.
arrayLoadPrimitives, arrayStorePrimitives :: [Text]
arrayLoadPrimitives = ["indexArray#", "readArray#", "indexSmallArray#", "readSmallArray#"]
arrayStorePrimitives = ["writeArray#", "writeSmallArray#"]

-- | The runtime calls that can be an escape, and the result each gives when
-- its promotion needs a collection. GC-GRIN puts a store safepoint before
-- each of them.
escapingRuntimeSentinels :: [(Text, Operand)]
escapingRuntimeSentinels =
  [ ("tryPutMVar#", OperandLiteral (LitInt 2)),
    ("makeStableName#", OperandLiteral LitNull),
    ("aihcWeakNew#", OperandLiteral LitNull),
    ("aihcWeakSetForeignFinalizers#", OperandLiteral (LitInt 2)),
    ("copyArray#", OperandLiteral (LitInt 1)),
    ("copyMutableArray#", OperandLiteral (LitInt 1)),
    ("copySmallArray#", OperandLiteral (LitInt 1)),
    ("copySmallMutableArray#", OperandLiteral (LitInt 1)),
    ("stmCommit#", OperandLiteral (LitInt 2))
  ]

-- | The compare and swap of one element of a boxed array.
arrayCasPrimitives :: [Text]
arrayCasPrimitives = ["casArray#", "casSmallArray#"]

-- | How a byte-array primitive names an element: by an index that counts
-- elements of the element width, or by a byte offset.
data ByteArrayIndexing = ElementIndex | ByteOffset
  deriving (Eq, Show)

-- | Each byte-array read gives its element width, index form, and extension.
byteArrayLoadPrimitives :: [(Text, (Type, ByteArrayIndexing, ConvertOp))]
byteArrayLoadPrimitives =
  [ ("indexWordArray#", (I64, ElementIndex, ZExt)),
    ("readWordArray#", (I64, ElementIndex, ZExt)),
    ("indexIntArray#", (I64, ElementIndex, SExt)),
    ("readIntArray#", (I64, ElementIndex, SExt)),
    ("indexInt8Array#", (I8, ElementIndex, SExt)),
    ("readInt8Array#", (I8, ElementIndex, SExt)),
    ("indexInt16Array#", (I16, ElementIndex, SExt)),
    ("readInt16Array#", (I16, ElementIndex, SExt)),
    ("indexInt32Array#", (I32, ElementIndex, SExt)),
    ("readInt32Array#", (I32, ElementIndex, SExt)),
    ("indexInt64Array#", (I64, ElementIndex, SExt)),
    ("readInt64Array#", (I64, ElementIndex, SExt)),
    ("indexWord8Array#", (I8, ElementIndex, ZExt)),
    ("readWord8Array#", (I8, ElementIndex, ZExt)),
    ("indexWord16Array#", (I16, ElementIndex, ZExt)),
    ("readWord16Array#", (I16, ElementIndex, ZExt)),
    ("indexWord32Array#", (I32, ElementIndex, ZExt)),
    ("readWord32Array#", (I32, ElementIndex, ZExt)),
    ("indexWord64Array#", (I64, ElementIndex, ZExt)),
    ("readWord64Array#", (I64, ElementIndex, ZExt)),
    ("indexCharArray#", (I8, ByteOffset, ZExt)),
    ("readCharArray#", (I8, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWord16#", (I16, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord16#", (I16, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWord32#", (I32, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord32#", (I32, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWord64#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsInt64#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord64#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsInt64#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsChar#", (I8, ByteOffset, ZExt)),
    ("readWord8ArrayAsChar#", (I8, ByteOffset, ZExt)),
    ("indexWord8ArrayAsWideChar#", (I32, ByteOffset, ZExt)),
    ("readWord8ArrayAsWideChar#", (I32, ByteOffset, ZExt)),
    ("indexWord8ArrayAsInt#", (I64, ByteOffset, SExt)),
    ("readWord8ArrayAsInt#", (I64, ByteOffset, SExt)),
    ("indexWord8ArrayAsWord#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsWord#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsInt16#", (I16, ByteOffset, SExt)),
    ("readWord8ArrayAsInt16#", (I16, ByteOffset, SExt)),
    ("indexWord8ArrayAsInt32#", (I32, ByteOffset, SExt)),
    ("readWord8ArrayAsInt32#", (I32, ByteOffset, SExt)),
    ("indexWord8ArrayAsFloat#", (I32, ByteOffset, ZExt)),
    ("readWord8ArrayAsFloat#", (I32, ByteOffset, ZExt)),
    ("indexWord8ArrayAsDouble#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsDouble#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsAddr#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsAddr#", (I64, ByteOffset, ZExt)),
    ("indexWord8ArrayAsStablePtr#", (I64, ByteOffset, ZExt)),
    ("readWord8ArrayAsStablePtr#", (I64, ByteOffset, ZExt)),
    ("indexWideCharArray#", (I32, ElementIndex, ZExt)),
    ("readWideCharArray#", (I32, ElementIndex, ZExt)),
    -- A Float# value travels as its bit pattern in the low 32 bits and a
    -- Double# value as its 64-bit pattern, as for the address reads.
    ("indexFloatArray#", (I32, ElementIndex, ZExt)),
    ("readFloatArray#", (I32, ElementIndex, ZExt)),
    ("indexDoubleArray#", (I64, ElementIndex, ZExt)),
    ("readDoubleArray#", (I64, ElementIndex, ZExt)),
    ("indexAddrArray#", (I64, ElementIndex, ZExt)),
    ("readAddrArray#", (I64, ElementIndex, ZExt)),
    ("indexStablePtrArray#", (I64, ElementIndex, ZExt)),
    ("readStablePtrArray#", (I64, ElementIndex, ZExt))
  ]

-- | Writes of one element of a byte array, with the widths and indexing of
-- 'byteArrayLoadPrimitives'.
byteArrayStorePrimitives :: [(Text, (Type, ByteArrayIndexing))]
byteArrayStorePrimitives =
  [ ("writeWordArray#", (I64, ElementIndex)),
    ("writeIntArray#", (I64, ElementIndex)),
    ("writeInt8Array#", (I8, ElementIndex)),
    ("writeInt16Array#", (I16, ElementIndex)),
    ("writeInt32Array#", (I32, ElementIndex)),
    ("writeInt64Array#", (I64, ElementIndex)),
    ("writeWord8Array#", (I8, ElementIndex)),
    ("writeWord16Array#", (I16, ElementIndex)),
    ("writeWord32Array#", (I32, ElementIndex)),
    ("writeWord64Array#", (I64, ElementIndex)),
    ("writeCharArray#", (I8, ByteOffset)),
    ("writeWord8ArrayAsWord16#", (I16, ByteOffset)),
    ("writeWord8ArrayAsWord32#", (I32, ByteOffset)),
    ("writeWord8ArrayAsWord64#", (I64, ByteOffset)),
    ("writeWord8ArrayAsInt64#", (I64, ByteOffset)),
    ("writeWord8ArrayAsChar#", (I8, ByteOffset)),
    ("writeWord8ArrayAsWideChar#", (I32, ByteOffset)),
    ("writeWord8ArrayAsInt#", (I64, ByteOffset)),
    ("writeWord8ArrayAsWord#", (I64, ByteOffset)),
    ("writeWord8ArrayAsInt16#", (I16, ByteOffset)),
    ("writeWord8ArrayAsInt32#", (I32, ByteOffset)),
    ("writeWord8ArrayAsFloat#", (I32, ByteOffset)),
    ("writeWord8ArrayAsDouble#", (I64, ByteOffset)),
    ("writeWord8ArrayAsAddr#", (I64, ByteOffset)),
    ("writeWord8ArrayAsStablePtr#", (I64, ByteOffset)),
    ("writeWideCharArray#", (I32, ElementIndex)),
    ("writeFloatArray#", (I32, ElementIndex)),
    ("writeDoubleArray#", (I64, ElementIndex)),
    ("writeAddrArray#", (I64, ElementIndex)),
    ("writeStablePtrArray#", (I64, ElementIndex))
  ]

-- | The width in bytes of an integer element.
typeWidth :: Type -> Integer
typeWidth ty =
  case ty of
    I8 -> 1
    I16 -> 2
    I32 -> 4
    _ -> 8

-- | Reads of memory at an address. Each entry gives the width of the value,
-- the size of one index step in bytes, and how the value widens to a word:
-- a signed element sign-extends, every other element zero-extends.
addressLoadPrimitives :: [(Text, (Type, Integer, ConvertOp))]
addressLoadPrimitives =
  [ ("indexWord8OffAddr#", (I8, 1, ZExt)),
    ("readWord8OffAddr#", (I8, 1, ZExt)),
    ("indexWord16OffAddr#", (I16, 2, ZExt)),
    ("readWord16OffAddr#", (I16, 2, ZExt)),
    ("indexWord32OffAddr#", (I32, 4, ZExt)),
    ("readWord32OffAddr#", (I32, 4, ZExt)),
    ("indexWord64OffAddr#", (I64, 8, ZExt)),
    ("readWord64OffAddr#", (I64, 8, ZExt)),
    ("indexWord8OffAddrAsWord16#", (I16, 1, ZExt)),
    ("readWord8OffAddrAsWord16#", (I16, 1, ZExt)),
    ("indexWord8OffAddrAsWord32#", (I32, 1, ZExt)),
    ("readWord8OffAddrAsWord32#", (I32, 1, ZExt)),
    ("indexWord8OffAddrAsWord64#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsInt64#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsWord64#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsInt64#", (I64, 1, ZExt)),
    -- A Float# value travels as its bit pattern in the low 32 bits and a
    -- Double# value as its 64-bit pattern, thus the float accessors reuse
    -- the word accessors of the same width.
    ("indexWord8OffAddrAsFloat#", (I32, 1, ZExt)),
    ("readWord8OffAddrAsFloat#", (I32, 1, ZExt)),
    ("indexWord8OffAddrAsDouble#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsDouble#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsChar#", (I8, 1, ZExt)),
    ("readWord8OffAddrAsChar#", (I8, 1, ZExt)),
    ("indexWord8OffAddrAsWideChar#", (I32, 1, ZExt)),
    ("readWord8OffAddrAsWideChar#", (I32, 1, ZExt)),
    ("indexWord8OffAddrAsInt#", (I64, 1, SExt)),
    ("readWord8OffAddrAsInt#", (I64, 1, SExt)),
    ("indexWord8OffAddrAsWord#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsWord#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsInt16#", (I16, 1, SExt)),
    ("readWord8OffAddrAsInt16#", (I16, 1, SExt)),
    ("indexWord8OffAddrAsInt32#", (I32, 1, SExt)),
    ("readWord8OffAddrAsInt32#", (I32, 1, SExt)),
    ("indexWord8OffAddrAsAddr#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsAddr#", (I64, 1, ZExt)),
    ("indexWord8OffAddrAsStablePtr#", (I64, 1, ZExt)),
    ("readWord8OffAddrAsStablePtr#", (I64, 1, ZExt)),
    ("indexFloatOffAddr#", (I32, 4, ZExt)),
    ("readFloatOffAddr#", (I32, 4, ZExt)),
    ("indexDoubleOffAddr#", (I64, 8, ZExt)),
    ("readDoubleOffAddr#", (I64, 8, ZExt)),
    ("indexWordOffAddr#", (I64, 8, ZExt)),
    ("readWordOffAddr#", (I64, 8, ZExt)),
    ("indexIntOffAddr#", (I64, 8, ZExt)),
    ("readIntOffAddr#", (I64, 8, ZExt)),
    ("indexInt64OffAddr#", (I64, 8, ZExt)),
    ("readInt64OffAddr#", (I64, 8, ZExt)),
    ("indexAddrOffAddr#", (I64, 8, ZExt)),
    ("readAddrOffAddr#", (I64, 8, ZExt)),
    ("indexStablePtrOffAddr#", (I64, 8, ZExt)),
    ("readStablePtrOffAddr#", (I64, 8, ZExt)),
    ("indexWideCharOffAddr#", (I32, 4, ZExt)),
    ("readWideCharOffAddr#", (I32, 4, ZExt)),
    ("indexInt8OffAddr#", (I8, 1, SExt)),
    ("readInt8OffAddr#", (I8, 1, SExt)),
    ("indexInt16OffAddr#", (I16, 2, SExt)),
    ("readInt16OffAddr#", (I16, 2, SExt)),
    ("indexInt32OffAddr#", (I32, 4, SExt)),
    ("readInt32OffAddr#", (I32, 4, SExt))
  ]

-- | Writes of memory at an address, with the same widths and index steps as
-- the reads.
addressStorePrimitives :: [(Text, (Type, Integer))]
addressStorePrimitives =
  [ ("writeWord8OffAddr#", (I8, 1)),
    ("writeWord16OffAddr#", (I16, 2)),
    ("writeWord32OffAddr#", (I32, 4)),
    ("writeWord64OffAddr#", (I64, 8)),
    ("writeWord8OffAddrAsWord16#", (I16, 1)),
    ("writeWord8OffAddrAsWord32#", (I32, 1)),
    ("writeWord8OffAddrAsWord64#", (I64, 1)),
    ("writeWord8OffAddrAsInt64#", (I64, 1)),
    ("writeWord8OffAddrAsFloat#", (I32, 1)),
    ("writeWord8OffAddrAsDouble#", (I64, 1)),
    ("writeWord8OffAddrAsChar#", (I8, 1)),
    ("writeWord8OffAddrAsWideChar#", (I32, 1)),
    ("writeWord8OffAddrAsInt#", (I64, 1)),
    ("writeWord8OffAddrAsWord#", (I64, 1)),
    ("writeWord8OffAddrAsInt16#", (I16, 1)),
    ("writeWord8OffAddrAsInt32#", (I32, 1)),
    ("writeWord8OffAddrAsAddr#", (I64, 1)),
    ("writeWord8OffAddrAsStablePtr#", (I64, 1)),
    ("writeInt8OffAddr#", (I8, 1)),
    ("writeInt16OffAddr#", (I16, 2)),
    ("writeInt32OffAddr#", (I32, 4)),
    ("writeInt64OffAddr#", (I64, 8)),
    ("writeIntOffAddr#", (I64, 8)),
    ("writeWordOffAddr#", (I64, 8)),
    ("writeAddrOffAddr#", (I64, 8)),
    ("writeStablePtrOffAddr#", (I64, 8)),
    ("writeFloatOffAddr#", (I32, 4)),
    ("writeDoubleOffAddr#", (I64, 8)),
    ("writeWideCharOffAddr#", (I32, 4))
  ]

-- | Conversions to a narrow integer. The result keeps the width of a word.
-- A word narrows without a sign and an integer keeps its sign. A sign cast
-- between a narrow word and a narrow integer is also a narrow conversion.
narrowPrimitives :: [(Text, (Type, ConvertOp))]
narrowPrimitives =
  [ ("wordToWord8#", (I8, ZExt)),
    ("wordToWord16#", (I16, ZExt)),
    ("wordToWord32#", (I32, ZExt)),
    ("intToInt8#", (I8, SExt)),
    ("intToInt16#", (I16, SExt)),
    ("intToInt32#", (I32, SExt)),
    ("word8ToInt8#", (I8, SExt)),
    ("word16ToInt16#", (I16, SExt)),
    ("word32ToInt32#", (I32, SExt)),
    ("int8ToWord8#", (I8, ZExt)),
    ("int16ToWord16#", (I16, ZExt)),
    ("int32ToWord32#", (I32, ZExt))
  ]

-- | Byte swaps. The value moves left by the given number of bits first, thus
-- one 64-bit swap gives the result of every width.
-- | The bit counts of a @Word#@. Lir has one operation for each, so no
-- target calls the runtime for them.
bitCountPrimitives :: [(Text, UnaryOp)]
bitCountPrimitives =
  [ ("clz#", Clz),
    ("ctz#", Ctz),
    ("popCnt#", Popcount),
    ("clz64#", Clz),
    ("ctz64#", Ctz),
    ("popCnt64#", Popcount)
  ]

-- | The bit counts of the low bits of a @Word#@, with the width in bits.
narrowBitCountPrimitives :: [(Text, (UnaryOp, Integer))]
narrowBitCountPrimitives =
  [ (name <> width <> "#", (op, bits))
  | (width, bits) <- [("8", 8), ("16", 16), ("32", 32)],
    (name, op) <- [("clz", Clz), ("ctz", Ctz), ("popCnt", Popcount)]
  ]

byteSwapPrimitives :: [(Text, Integer)]
byteSwapPrimitives =
  [ ("byteSwap16#", 48),
    ("byteSwap32#", 32),
    ("byteSwap64#", 0),
    ("byteSwap#", 0)
  ]

floatBinaryPrimitives :: [(Text, (FloatBinaryOp, Type))]
floatBinaryPrimitives =
  [ ("plusFloat#", (FAdd, F32)),
    ("minusFloat#", (FSub, F32)),
    ("timesFloat#", (FMul, F32)),
    ("+##", (FAdd, F64)),
    ("-##", (FSub, F64)),
    ("*##", (FMul, F64)),
    ("divideFloat#", (FDiv, F32)),
    ("/##", (FDiv, F64))
  ]

-- | The fused multiply-add primitives: the type, whether the product is
-- negated, and whether the addend is negated. A negation is exact, thus
-- each primitive is one rounding of the exact result, as in GHC.
floatMulAddPrimitives :: [(Text, (Type, Bool, Bool))]
floatMulAddPrimitives =
  [ ("fmaddFloat#", (F32, False, False)),
    ("fmsubFloat#", (F32, False, True)),
    ("fnmaddFloat#", (F32, True, False)),
    ("fnmsubFloat#", (F32, True, True)),
    ("fmaddDouble#", (F64, False, False)),
    ("fmsubDouble#", (F64, False, True)),
    ("fnmaddDouble#", (F64, True, False)),
    ("fnmsubDouble#", (F64, True, True))
  ]

floatUnaryPrimitives :: [(Text, (FloatUnaryOp, Type))]
floatUnaryPrimitives =
  [ ("negateFloat#", (FNeg, F32)),
    ("fabsFloat#", (FAbs, F32)),
    ("negateDouble#", (FNeg, F64)),
    ("fabsDouble#", (FAbs, F64)),
    ("sqrtFloat#", (FSqrt, F32)),
    ("sqrtDouble#", (FSqrt, F64))
  ]

floatComparisonPrimitives :: [(Text, (CompareOp, Type))]
floatComparisonPrimitives =
  [ ("gtFloat#", (FGt, F32)),
    ("geFloat#", (FGe, F32)),
    ("ltFloat#", (FLt, F32)),
    ("leFloat#", (FLe, F32)),
    ("eqFloat#", (Eq, F32)),
    ("neFloat#", (Ne, F32)),
    (">##", (FGt, F64)),
    (">=##", (FGe, F64)),
    ("<##", (FLt, F64)),
    ("<=##", (FLe, F64)),
    ("==##", (Eq, F64)),
    ("/=##", (Ne, F64))
  ]

intToFloatPrimitives :: [(Text, Type)]
intToFloatPrimitives =
  [ ("int2Float#", F32),
    ("int2Double#", F64)
  ]

-- | Conversions of a float to an integer. GHC gives no result outside the
-- range of an integer. Lir has no undefined behavior, thus the conversion
-- traps there.
floatToIntPrimitives :: [(Text, Type)]
floatToIntPrimitives =
  [ ("float2Int#", F32),
    ("double2Int#", F64)
  ]

-- | The info table that each freeze or thaw of a byte array stores.
byteArrayFreezePrimitives :: [(Text, Text)]
byteArrayFreezePrimitives =
  [ ("unsafeFreezeByteArray#", "aihc_frozen_byte_array_info"),
    ("unsafeThawByteArray#", "aihc_byte_array_info")
  ]

boxedArrayFreezePrimitives :: [(Text, Text)]
boxedArrayFreezePrimitives =
  [ ("unsafeFreezeArray#", "aihc_frozen_array_info"),
    ("unsafeFreezeSmallArray#", "aihc_frozen_array_info"),
    ("unsafeThawArray#", "aihc_array_info"),
    ("unsafeThawSmallArray#", "aihc_array_info")
  ]

identityPrimitives :: [Text]
identityPrimitives =
  [ "anyToAddr#",
    "addrToAny#",
    "int2Word#",
    "word2Int#",
    "word8ToWord#",
    "word32ToWord#",
    "word64ToWord#",
    "wordToWord64#",
    "word64ToInt64#",
    "int64ToWord64#",
    "word16ToWord#",
    "ord#",
    "chr#",
    "castFloatToWord32#",
    "castWord32ToFloat#",
    "castDoubleToWord64#",
    "castWord64ToDouble#",
    "int8ToInt#",
    "int16ToInt#",
    "int32ToInt#",
    "intToInt64#",
    "int64ToInt#"
  ]

-- Case

compileCase :: FunctionCtx -> ValueEnv -> GrinValue -> GrinVar -> [GrinAlt] -> LowerM ()
-- A case without alternatives fails on each value.
compileCase _ _ _ _ [] = do
  _ <- callRuntime "aihc_no_match" [] [] []
  terminate (Trap "no matching case alternative")
-- A case of one alternative matches each value with no test.
compileCase ctx env scrutinee binder [alternative] = do
  typed <- materialize ctx env scrutinee
  binderValue <- coerceTo (repType (grinVarRuntimeRep binder)) typed
  address <- alternativesObject [alternative] typed
  env' <- bindCaseAlternative (envThunkLayout (ctxEnv ctx)) alternative address (Map.insert binder binderValue env)
  compileExpr ctx env' (grinAltRhs alternative)
compileCase ctx env scrutinee binder alternatives = do
  typed <- materialize ctx env scrutinee
  binderValue <- coerceTo (repType (grinVarRuntimeRep binder)) typed
  let env' = Map.insert binder binderValue env
      isPointer = isPointerRuntimeRep (grinValueRuntimeRep scrutinee)
  targets <- forM alternatives $ \alternative -> do
    label <- freshLabel "alt"
    pure (alternative, label)
  let explicit = [(alternative, label) | (alternative, label) <- targets, grinAltCon alternative /= GrinDefaultAlt]
      -- A case without a default matches each value that gets to it, so
      -- its last alternative needs no test.
      (fallback, tested) =
        case [label | (alternative, label) <- targets, grinAltCon alternative == GrinDefaultAlt] of
          label : _ -> (label, explicit)
          [] -> (snd (last explicit), init explicit)
      tagged = [(tag, label) | (alternative, label) <- tested, GrinTagAlt tag <- [grinAltCon alternative]]
  address <- alternativesObject alternatives typed
  -- Only a function that enters thunks has a case with thunk tags. Its default
  -- alternative ends the evaluation of each other object.
  let entersThunks = or [True | (GrinThunk _, _) <- tagged]
      ends = [(value, continuation) | alternative <- alternatives, GrinAlt GrinDefaultAlt [] (GrinCpsEval EvalUpdate _ value continuation) <- [alternative]]
  if not (null tagged)
    then case ends of
      (value, continuation) : _ | entersThunks, isJust (envEnumeration (ctxEnv ctx)) -> do
        object <- pointerValue ctx env value
        parent <- pointerValue ctx env continuation
        enterThunkChecks (ctxEnv ctx) (Just (ctxFunctionName ctx) == (enumerationThunks <$> envEnumeration (ctxEnv ctx))) object parent tagged fallback
      _ -> objectTagChecks (ctxEnv ctx) (typedOperand address) tagged fallback
    else if isPointer
    then do
      constructors <- forM tested $ \(alternative, label) ->
        case grinAltCon alternative of
          GrinDataAlt name index -> pure (name, index, label)
          _ -> failWith (LowerUnsupportedExpression "literal case on a lifted value")
      tags <- pointerTagsM
      let explicitIndices = [index | GrinDataAlt _ index <- map (grinAltCon . fst) explicit]
      when ((tags || length explicit >= constructorSwitchThreshold) && Set.size (Set.fromList explicitIndices) /= length explicitIndices) $
        failWith (LowerUnsupportedExpression "two alternatives of one case give the same constructor index")
      if null constructors
        then terminate (Jump (Target fallback []))
        else
          if tags
            then do
              -- Without a default, the constructor of the last alternative
              -- is the only other one that can get to the tests.
              let others =
                    if length explicit == length targets
                      then Just explicitIndices
                      else Nothing
              pointerTagChecks (ctxEnv ctx) (typedOperand typed) others constructors fallback
            else if length explicit >= constructorSwitchThreshold
            then do
              index <- loadConstructorIndex (ctxEnv ctx) 0 (typedOperand typed)
              terminate (Switch I64 (typedOperand index) [SwitchCase (toInteger constructorIndex) (Target label []) | (_, constructorIndex, label) <- constructors] (Just (Target fallback [])))
            else do
              -- The header of a saturated constructor names its saturated
              -- table, and a case only sees saturated constructors, so the
              -- table address itself is the identity.
              identity <- loadSlot HeapRegion "header_word" I64 (typedOperand typed) 0
              checks <- forM constructors $ \(name, _, label) -> do
                let own = Map.lookup (ConstructorRuntimeInfo name SaturatedConstructor) (envInfoSymbols (ctxEnv ctx))
                symbol <- maybe (referenceConstructorInfo name SaturatedConstructor) pure own
                pure (symbol, label)
              pointerChecks identity checks fallback
    else do
      wordValue <- coerce I64 typed
      cases <- forM tested $ \(alternative, label) ->
        case grinAltCon alternative of
          GrinLitAlt literal ->
            case normalizedLiteralInteger literal of
              Just integer -> pure (SwitchCase integer (Target label []))
              Nothing -> failWith (LowerUnsupportedValue "string case alternative")
          _ -> failWith (LowerUnsupportedExpression "constructor case on an unboxed value")
      if null cases
        then terminate (Jump (Target fallback []))
        else terminate (Switch I64 wordValue (firstCases cases) (Just (Target fallback [])))
  forM_ targets $ \(alternative, label) -> branchWith $ do
    beginBlock label []
    countFuzzEdge (ctxEnv ctx) (ctxFunctionName ctx)
    enterAlternative env' alternative $ do
      env'' <- bindCaseAlternative (envThunkLayout (ctxEnv ctx)) alternative (case grinAltCon alternative of GrinTagAlt _ -> address; _ -> typed) env'
      case grinAltCon alternative of
        GrinTagAlt (GrinThunk name)
          | any (`Set.member` freeExprVars (grinAltRhs alternative)) (grinAltBinders alternative) ->
              checkThunkFields (ctxEnv ctx) name (typedOperand address) (pure (fallback, pure ()))
        _ -> pure ()
      compileExpr ctx env'' (grinAltRhs alternative)
  where
    -- The entry of a thunk that loads its own fields takes only the thunk
    -- and the continuation.
    enterAlternative env' alternative other =
      case thunkEntryCall scrutinee alternative of
        Just (name, supplied)
          | Map.member name (envThunkEntries (ctxEnv ctx)) -> do
              target <- functionTarget (ctxEnv ctx) name
              context <- currentContext
              operands <- mapM (fmap typedOperand . materialize ctx env') supplied
              terminate (TailCall target (contextOperands context <> operands))
        _ -> other
    pointerChecks identity checks fallback =
      case checks of
        [] -> terminate (Jump (Target fallback []))
        (symbol, label) : rest -> do
          matches <- headerMatches (ctxEnv ctx) identity symbol
          next <- if null rest then pure fallback else freshLabel "check"
          terminate (Branch (typedOperand matches) (Target label []) (Target next []))
          unless (null rest) $ do
            beginBlock next []
            pointerChecks identity rest fallback
    firstCases = go Set.empty
      where
        go _ [] = []
        go seen (switchCase : rest)
          | switchCaseValue switchCase `Set.member` seen = go seen rest
          | otherwise = switchCase : go (Set.insert (switchCaseValue switchCase) seen) rest

-- | The scrutinee for the tests and the fields of tag alternatives. A pointer
-- to a closure has a pointer tag, and these alternatives use the address
-- without it.
alternativesObject :: [GrinAlt] -> Typed -> LowerM Typed
alternativesObject alternatives typed
  | or [True | GrinTagAlt GrinClosure {} <- map grinAltCon alternatives] = Typed <$> pointerAddress (typedOperand typed) <*> pure Ptr
  | otherwise = pure typed

-- | Test that no thread claimed or updated a thunk before the code loaded its
-- fields. Without an owner word, the owner or the value replaces the first
-- field. The writer takes the state Claiming before it writes the field, thus
-- a header without a claim after the loads shows that the loads are correct.
-- The last argument gives the label for a thunk that changed, and the code of
-- that label. A thunk of 'envUnclaimedThunks' needs no test.
checkThunkFields :: LowerEnv -> FunctionName -> Operand -> LowerM (Label, LowerM ()) -> LowerM ()
checkThunkFields env name object stale
  | envThunkLayout env == OwnerWord || Set.member name (envUnclaimedThunks env) = pure ()
  | otherwise = do
      emit [] (Fence Acquire)
      word <- loadSlotDependent HeapRegion "header_word" I64 object 0
      form <- headerFormOf word
      unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 0 runtimeObjectThunk))))
      (staleLabel, staleCode) <- stale
      loadedLabel <- freshLabel "thunk_loaded"
      terminate (Branch (typedOperand unclaimed) (Target loadedLabel []) (Target staleLabel []))
      staleCode
      beginBlock loadedLabel []

-- | The environment of an alternative: its fields, loaded from the
-- scrutinee when the alternative uses them.
bindCaseAlternative :: ThunkLayout -> GrinAlt -> Typed -> ValueEnv -> LowerM ValueEnv
bindCaseAlternative layout alternative typed env' =
  case grinAltCon alternative of
    GrinDataAlt _ constructorIndex -> do
      tags <- pointerTagsM
      let live = freeExprVars (grinAltRhs alternative)
          tag = if tags then constructorPointerTag constructorIndex else 0
      bound <- forM [(index, field) | (index, field) <- zip [0 :: Int ..] (grinAltBinders alternative), field `Set.member` live] $ \(index, field) -> do
        let ty = repType (grinVarRuntimeRep field)
        value <- loadSlot HeapRegion (varBase field) ty (typedOperand typed) (toInteger (8 * (index + 1)) - tag)
        pure (field, value)
      pure (Map.fromList bound `Map.union` env')
    GrinTagAlt tag -> do
      let live = freeExprVars (grinAltRhs alternative)
          shift = nodePayloadShift layout tag (length (grinAltBinders alternative))
      bound <- forM [(index, field) | (index, field) <- zip [0 :: Int ..] (grinAltBinders alternative), field `Set.member` live] $ \(index, field) -> do
        value <- loadField HeapRegion (varBase field) (grinVarRuntimeRep field) (typedOperand typed) (toInteger (8 * (index + 1 + shift)))
        pure (field, value)
      pure (Map.fromList bound `Map.union` env')
    GrinLitAlt _ -> pure env'
    GrinDefaultAlt -> do
      bound <- forM (grinAltBinders alternative) $ \field -> do
        value <- coerceTo (repType (grinVarRuntimeRep field)) typed
        pure (field, value)
      pure (Map.fromList bound `Map.union` env')

-- | Go to the label of the tag of a thunk or of a closure. The object has
-- the address without a pointer tag. Few tables compare the header, which is
-- different from each table when a thread claimed the thunk. More tables use
-- the number of the tag, which is in the table when the program has an
-- enumeration. A tag without a table has no object.
objectTagChecks :: LowerEnv -> Operand -> [(GrinNodeTag, Label)] -> Label -> LowerM ()
objectTagChecks env object tests fallback = do
  word <- loadSlot HeapRegion "header_word" I64 object 0
  if length (objectTagSymbols env tests) <= tableCompareLimit || isNothing (envEnumeration env)
    then headerTagChecks env word tests fallback
    else do
      bits <- emitValue "claim_bits" I64 (Binary And I64 (typedOperand word) (OperandLiteral (LitInt (3 + headerTagBit))))
      unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand bits) (OperandLiteral (LitInt headerTagBit)))
      numbered <- freshLabel "numbered"
      terminate (Branch (typedOperand unclaimed) (Target numbered []) (Target fallback []))
      beginBlock numbered []
      headerTagChecks env word tests fallback

-- | The tests of a function that enters thunks. The object has no pointer
-- tag. The function is a safepoint for each object, because a site of an
-- evaluation does not test the heap limit. A loop that reads an evaluated
-- thunk again and again can have no other safepoint. A thunk that no thread
-- claimed goes to its entry. Each other object ends the evaluation. The function that enters all thunks has a copy
-- of that code, because many evaluations get an object that has a value.
enterThunkChecks :: LowerEnv -> Bool -> Operand -> Operand -> [(GrinNodeTag, Label)] -> Label -> LowerM ()
enterThunkChecks env entersAll object continuation tests fallback = do
  runLabel <- freshLabel "enter_run"
  pauseLabel <- freshLabel "enter_pause"
  thunkLabel <- freshLabel "enter_thunk"
  otherLabel <- freshLabel "enter_other"
  context <- currentContext
  heapLimit <- loadHeapLimit context
  heapFits <- emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
  terminate (Branch (typedOperand heapFits) (Target runLabel []) (Target pauseLabel []))
  beginColdBlock pauseLabel []
  evalWith HelperEvalSlow object continuation
  beginBlock runLabel []
  word <- loadSlotDependent HeapRegion "header_word" I64 object 0
  form <- headerFormOf word
  unclaimed <- emitValue "unclaimed" I1 (Compare Eq I64 (typedOperand form) (OperandLiteral (LitInt (headerForm 0 runtimeObjectThunk))))
  terminate (Branch (typedOperand unclaimed) (Target thunkLabel []) (Target otherLabel []))
  beginBlock otherLabel []
  if entersAll
    then branchWith (evaluatedChecks word form object continuation)
    else terminate (Jump (Target fallback []))
  beginBlock thunkLabel []
  if length (objectTagSymbols env tests) > tableCompareLimit
    then do
      requireExternData programInfosSymbol
      distance <- emitValue "entry_distance" I64 (Binary ShrS I64 (typedOperand word) (OperandLiteral (LitInt (toInteger headerEntryShift))))
      place <- emitValue "entry_place" Ptr (PtrAdd (OperandLiteral (LitSymbol programInfosSymbol)) (typedOperand distance))
      address <- emitValue "entry_address" I64 (PtrToInt (typedOperand place))
      entry <- emitValue "entry" Code (PtrFromInt (typedOperand address))
      terminate (TailCallIndirect (typedOperand entry) (contextOperands context <> [object, continuation]) (Signature (contextTypes <> [Ptr, Ptr]) [] AihcConvention))
    else headerTagChecks env word tests fallback

-- | The info tables of the tags that a case tests, with the labels.
objectTagSymbols :: LowerEnv -> [(GrinNodeTag, Label)] -> [(Symbol, Label)]
objectTagSymbols env tests = [(symbol, label) | (infos, label) <- distinct Set.empty tables, symbol <- infos]
  where
    tables = [(infos, label) | (tag, label) <- tests, infos@(_ : _) <- [tagInfos tag]]
    -- The merge of functions can give one tag to two alternatives.
    distinct _ [] = []
    distinct seen (entry@(infos, _) : rest)
      | Set.member (take 1 infos) seen = distinct seen rest
      | otherwise = entry : distinct (Set.insert (take 1 infos) seen) rest
    tagInfos tag =
      case tag of
        GrinThunk name -> Map.findWithDefault [] (name, Nothing) (envTagInfos env)
        GrinClosure name layouts -> Map.findWithDefault [] (name, Just (length layouts)) (envTagInfos env)
        GrinConstructor {} -> []

-- | Go to the label of a header word. See 'objectTagChecks'. When the tests
-- are many, no thread claimed the object.
headerTagChecks :: LowerEnv -> Typed -> [(GrinNodeTag, Label)] -> Label -> LowerM ()
headerTagChecks env word tests fallback =
  if length symbols <= tableCompareLimit || isNothing (envEnumeration env)
    then compareTables word symbols
    else do
      number <- emitValue "tag_number" I64 (Binary ShrU I64 (typedOperand word) (OperandLiteral (LitInt (toInteger headerNumberShift))))
      terminate (Switch I64 (typedOperand number) [SwitchCase value (Target label []) | (value, label) <- numbers] (Just (Target fallback [])))
  where
    symbols = objectTagSymbols env tests
    numbers = [(header `div` 2 ^ headerNumberShift, label) | (symbol, label) <- symbols, Just header <- [Map.lookup symbol (envHeaderWords env)]]
    compareTables header checks =
      case checks of
        [] -> terminate (Jump (Target fallback []))
        (symbol, label) : rest -> do
          matches <- headerMatches env header symbol
          next <- if null rest then pure fallback else freshLabel "check"
          terminate (Branch (typedOperand matches) (Target label []) (Target next []))
          unless (null rest) $ do
            beginBlock next []
            compareTables header rest

-- | Whether a header word is the one of a new object of an info table.
headerMatches :: LowerEnv -> Typed -> Symbol -> LowerM Typed
headerMatches env word symbol = case lowHeader (infoHeader env symbol) of
  Typed own I32 -> do
    low <- emitValue "header_low" I32 (Convert Trunc I64 (typedOperand word) I32)
    emitValue "matches" I1 (Compare Eq I32 (typedOperand low) own)
  Typed own _ -> do
    header <- emitValue "header" Ptr (PtrFromInt (typedOperand word))
    emitValue "matches" I1 (Compare Eq Ptr (typedOperand header) own)

-- | A case with this many info tables or fewer compares the header of the
-- object with each table.
tableCompareLimit :: Int
tableCompareLimit = 4

-- | Go to the label of the constructor of a value, by the tag of its
-- pointer. The second argument has each constructor that can get here, if the
-- case names all of them. A pointer with tag seven has a constructor with an
-- index of six or more, and its table gives the index.
pointerTagChecks :: LowerEnv -> Operand -> Maybe [Int] -> [(Text, Int, Label)] -> Label -> LowerM ()
pointerTagChecks env object possible tests fallback
  | length tests >= constructorSwitchThreshold = do
      tag <- loadPointerTag object
      withLargeLabel $ \large ->
        terminate (Switch I64 (typedOperand tag) [SwitchCase value (Target label []) | (value, label) <- small <> large] (Just (Target fallback [])))
  | otherwise = withLargeLabel (\large -> go possibleTags (small <> large))
  where
    small = [(constructorPointerTag index, label) | (_, index, label) <- tests, constructorPointerTag index /= headerPointerTag]
    larger = [(name, index, label) | (name, index, label) <- tests, constructorPointerTag index == headerPointerTag]
    possibleTags = map constructorPointerTag <$> possible
    -- The low three bits of the number are the pointer tag.
    numberGroupShift = toInteger headerNumberShift + 3
    withLargeLabel dispatch
      | null larger = dispatch []
      | otherwise = do
          largeLabel <- freshLabel "large_index"
          () <- dispatch [(headerPointerTag, largeLabel)]
          beginBlock largeLabel []
          if isJust (envEnumeration env)
            then do
              -- The number of the constructor is in the header. A constructor
              -- without a number has no object.
              header <- loadSlot HeapRegion "header_word" I64 object (negate headerPointerTag)
              number <- emitValue "constructor_number" I64 (Binary ShrU I64 (typedOperand header) (OperandLiteral (LitInt numberGroupShift)))
              let cases =
                    [ SwitchCase (word `div` 2 ^ numberGroupShift) (Target label [])
                    | (name, _, label) <- larger,
                      Just symbol <- [Map.lookup (ConstructorRuntimeInfo name SaturatedConstructor) (envInfoSymbols env)],
                      Just word <- [Map.lookup symbol (envHeaderWords env)]
                    ]
              terminate (if null cases then Jump (Target fallback []) else Switch I64 (typedOperand number) cases (Just (Target fallback [])))
            else do
              index <- loadConstructorIndex env headerPointerTag object
              terminate (Switch I64 (typedOperand index) [SwitchCase (toInteger constructorIndex) (Target label []) | (_, constructorIndex, label) <- larger] (Just (Target fallback [])))
    go _ [] = terminate (Jump (Target fallback []))
    go tags ((value, label) : rest) = do
      let others = Set.toList . Set.delete value . Set.fromList <$> tags
      matches <- tagTest value others
      next <- if null rest then pure fallback else freshLabel "check"
      terminate (Branch (typedOperand matches) (Target label []) (Target next []))
      unless (null rest) $ do
        beginBlock next []
        go others rest
    -- One bit is sufficient when it is different in each other tag that can
    -- get here.
    tagTest value others
      | Just known <- others,
        single : _ <- [candidate | candidate <- [1, 2, 4], all (\other -> hasBit candidate other /= hasBit candidate value) known] = do
          masked <- maskPointer "tag_bit" single object
          emitValue "matches" I1 (Compare (if hasBit single value then Ne else Eq) I64 (typedOperand masked) (OperandLiteral (LitInt 0)))
      | otherwise = do
          tag <- loadPointerTag object
          emitValue "matches" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt value)))
    hasBit single value = odd (value `div` single)

-- | A case with this many constructor alternatives or more selects its
-- alternative from the constructor index of the info table. A case with
-- fewer compares the table address in the header with each constructor.
-- That compare needs no load of the table, and the index load is one load
-- for the full case.
constructorSwitchThreshold :: Int
constructorSwitchThreshold = 4

-- Executable entry

-- | The @main@ of the executable and the special continuations: the top
-- continuation applies the evaluated entry, the final continuation halts,
-- the update continuation is the GC-GRIN update function, and the thread
-- done continuation returns to the scheduler. @main@ hands the arguments
-- and the environment to the runtime before the capability starts, and it
-- reports the runtime statistics when the capability halts. An exit through
-- @aihc_exit_process@ reports them itself.
--
-- The default RTS options of the executable are data of the entry unit:
-- one string for each option, each ended by a zero byte. @main@ gives them
-- to the runtime before the arguments, thus an option of the command line
-- replaces a default option. An executable without default options has no
-- such data and no such call.
lowerExecutableMain :: [Text] -> GcGrinProgram -> LowerM ()
lowerExecutableMain runtimeOptions gcProgram = do
  entryItems gcProgram
  let optionBytes = BS.concat [TE.encodeUtf8 option <> BS.singleton 0 | option <- runtimeOptions]
      optionsSymbol = Symbol "aihc_lir_default_rts_options"
  unless (null runtimeOptions) $
    emitItem (ItemData (DataItem optionsSymbol Internal False 1 0 [DataBytes optionBytes]))
  argc <- fresh "argc"
  argv <- fresh "argv"
  beginBlock (Label "entry") []
  capability <- callRuntime "aihc_machine_initialize" [] [Ptr] []
  unless (null runtimeOptions) $
    void (callRuntime "aihc_runtime_default_options" [Ptr, I64] [] [OperandLiteral (LitSymbol optionsSymbol), OperandLiteral (LitInt (toInteger (BS.length optionBytes)))])
  _ <- callRuntime "aihc_program_arguments_initialize" [I32, Ptr] [] [OperandVar argc, OperandVar argv]
  _ <- callRuntime "aihc_program_environment_initialize" [] [] []
  profilingCostCentres <- getsUnit unitProfileCostCentres
  when profilingCostCentres $
    void (callRuntime "aihc_cost_profile_start" [Ptr] [] [capability])
  _ <- startMachine
  _ <- callRuntime "aihc_runtime_statistics_report" [] [] []
  terminate (Return [OperandLiteral (LitInt 0)])
  finishFunction (Symbol "main") Export [(argc, I32), (argv, Ptr)] [I32] CConvention

-- | The WASI P3 entry unit. The P3 driver initializes the program
-- arguments, calls @aihc_lir_program_start@, and calls
-- @aihc_lir_program_resume@ with the scheduler resumption of every
-- completed IO request. Both return one when the program has halted and zero
-- when every thread waits for IO.
lowerWasip3Entry :: GcGrinProgram -> LowerM ()
lowerWasip3Entry gcProgram = do
  entryItems gcProgram
  do
    beginBlock (Label "entry") []
    -- The start reads the environment of the program, as the main function
    -- of a native executable does. The engine of Template Haskell also
    -- starts the program here, with no P3 driver.
    _ <- callRuntime "aihc_program_environment_initialize" [] [] []
    _ <- startMachine
    finished <- loadFinished
    terminate (Return [finished])
    finishFunction (Symbol "aihc_lir_program_start") Export [] [I32] CConvention
  do
    resume <- fresh "resume"
    beginBlock (Label "entry") []
    helper <- requireHelper HelperResume
    capability <- callRuntime "aihc_machine_initialize" [] [Ptr] []
    emit [] (Call helper [capability, OperandVar resume])
    finished <- loadFinished
    terminate (Return [finished])
    finishFunction (Symbol "aihc_lir_program_resume") Export [(resume, Ptr)] [I32] CConvention
  where
    loadFinished = do
      flag <- emitValue "finished" I64 (Load I64 (byteAddress (OperandLiteral (LitSymbol finishedSymbol)) 0) (byteAlignment 8))
      typedOperand <$> emitValue "finished" I32 (Convert Trunc I64 (typedOperand flag) I32)

-- | The word the exit function sets when the capability halts.
finishedSymbol :: Symbol
finishedSymbol = Symbol "aihc_lir_finished"

-- | The special continuations of an executable: the top continuation
-- applies the evaluated entry, the final continuation halts, and the thread done
-- continuation returns to the scheduler.
entryItems :: GcGrinProgram -> LowerM ()
entryItems _ = do
  requireExternData (globalSymbol executableEntryName)
  continuationInfoItems (ContinuationSpec finalInfo finalTarget [] [Ptr] ContinuationFrameStop)
  continuationInfoItems (ContinuationSpec topInfo topTarget [(Ptr, True)] [Ptr] ContinuationFrameNormal)
  continuationInfoItems (ContinuationSpec threadDoneInfo threadDoneTarget [] [Ptr] ContinuationFrameStop)
  emitItem (ItemData (DataItem finishedSymbol Internal True 8 0 [DataInt I64 0]))
  -- The top continuation applies the evaluated entry action to no arguments
  -- with the final continuation.
  do
    (context, contextParameters) <- freshContext
    final <- fresh "final"
    result <- fresh "result"
    beginBlock (Label "entry") []
    apply <- requireHelper (HelperApply [[]])
    terminate (TailCall apply (contextOperands context <> [OperandVar result, OperandVar final]))
    finishFunction topTarget Internal (contextParameters <> [(final, Ptr), (result, Ptr)]) [] AihcConvention
  -- The exit function and the statistics read the context of the capability.
  do
    (context, contextParameters) <- freshContext
    value <- fresh "value"
    beginBlock (Label "entry") []
    capability <- capabilityOperand context
    storeContext capability context
    entry <- callRuntime "aihc_halt" [Ptr] [Code] [capability]
    terminate (TailCallIndirect entry [] (Signature [] [] AihcConvention))
    finishFunction finalTarget Internal (contextParameters <> [(value, Ptr)]) [] AihcConvention
  threadDoneContinuation threadDoneTarget
  where
    finalTarget = Symbol "aihc_lir_final_continuation"
    topTarget = Symbol "aihc_lir_top_continuation"
    threadDoneTarget = Symbol "aihc_lir_thread_done_continuation"

finalInfo, topInfo, threadDoneInfo :: Symbol
finalInfo = Symbol "aihc_lir_final_info"
topInfo = Symbol "aihc_lir_top_info"
threadDoneInfo = Symbol "aihc_lir_thread_done_info"

-- | The symbols through which the runtime enters the thunks and the closures
-- of the program. The closure functions are for one more argument group: no
-- value, a word, and an object.
enterThunkSymbol :: Symbol
enterThunkSymbol = Symbol "aihc_program_enter_thunk"

enterClosureShapes :: [ApplyShape]
enterClosureShapes = [[], [(I64, False)], [(Ptr, True)]]

enterClosureSymbol :: ApplyShape -> Symbol
enterClosureSymbol shape = Symbol ("aihc_program_enter_closure_" <> applyShapeName shape)

-- | The array of the info tables of the tag words. Its first word is the
-- largest number. The runtime reads it. See 'headerTagWord'.
programInfosSymbol :: Symbol
programInfosSymbol = Symbol "aihc_program_infos"

programInfosItem :: LowerTarget -> [DataField] -> Item
programInfosItem target infos =
  ItemData (DataItem programInfosSymbol Export False (toInteger (lowerWordSize target)) 0 (wordField target (toInteger (length infos)) : infos))

-- | Define the entry functions of the runtime with the functions of the
-- enumeration.
lowerEnumerationEntries :: LowerEnv -> Enumeration -> LowerM ()
lowerEnumerationEntries env enumeration = do
  -- A collection can follow an evaluated thunk to its value.
  runtimeEntry enterThunkSymbol [] $ \context object continuation _ -> do
    valueLabel <- freshLabel "enter_value"
    enterLabel <- freshLabel "enter_object"
    tag <- loadPointerTag object
    isObject <- emitValue "is_object" I1 (Compare Eq I64 (typedOperand tag) (OperandLiteral (LitInt 0)))
    terminate (Branch (typedOperand isObject) (Target enterLabel []) (Target valueLabel []))
    beginBlock valueLabel []
    branchWith (continueTransfer continuation [Typed object Ptr])
    beginBlock enterLabel []
    enterClosure env context (enumerationThunks enumeration) object continuation []
  target <- targetM
  let infos = envNumberedInfos env
      largest = maybe 0 fst (Map.lookupMax infos)
  emitItem (programInfosItem target [maybe DataNull (`DataSymbol` 0) (Map.lookup number infos) | number <- [1 .. largest]])
  forM_ enterClosureShapes $ \shape ->
    runtimeEntry (enterClosureSymbol shape) shape $ \context function continuation arguments ->
      case enumeratedEntry env shape of
        Just entry -> enterClosure env context entry function continuation arguments
        Nothing -> terminate (Trap "the program has no closure for this application")

-- | Define the entry functions of the runtime for a program without an
-- enumeration. Each function reads the entry from the info table.
indirectEntryItems :: LowerM ()
indirectEntryItems = do
  target <- targetM
  emitItem (programInfosItem target [])
  runtimeEntry enterThunkSymbol [] (indirect [])
  forM_ enterClosureShapes $ \shape -> runtimeEntry (enterClosureSymbol shape) shape (indirect shape)
  where
    indirect shape context object continuation arguments = do
      address <- pointerAddress object
      header <- loadObjectInfo HeapRegion address
      entry <- loadInfoCode "entry" (typedOperand header) infoBackendEntryIndex
      terminate (TailCallIndirect (typedOperand entry) (contextOperands context <> (object : continuation : arguments)) (Signature (contextTypes <> (Ptr : Ptr : map fst shape)) [] AihcConvention))

-- | 'indirectEntryItems' as a unit, for a program that has no entry unit.
indirectEntryUnit :: LowerTarget -> Either LowerError Module
indirectEntryUnit target = do
  gcProgram <- either (Left . LowerCpsError . T.pack . show) Right entryGcProgram
  Module . snd <$> runLower (libraryOptions target defaultModuleSettings) gcProgram (const indirectEntryItems)

runtimeEntry :: Symbol -> ApplyShape -> (Context -> Operand -> Operand -> [Operand] -> LowerM ()) -> LowerM ()
runtimeEntry symbol shape body = do
  (context, contextParameters) <- freshContext
  setContext context
  object <- fresh "object"
  continuation <- fresh "continuation"
  values <- forM shape $ \(ty, _) -> (,ty) <$> fresh "value"
  beginBlock (Label "entry") []
  body context (OperandVar object) (OperandVar continuation) [OperandVar var | (var, _) <- values]
  modify' (\state -> state {stateContext = Nothing})
  finishFunction symbol Export (contextParameters <> ((object, Ptr) : (continuation, Ptr) : values)) [] AihcConvention

-- | Create the capability and its continuations and evaluate the entry. The
-- call returns when the capability halts or when every thread waits for IO.
startMachine :: LowerM Operand
startMachine = do
  target <- targetM
  exit <- requireHelper HelperExit
  let entryGlobal = globalSymbol executableEntryName
  capability <- callRuntime "aihc_machine_new" [I64] [Ptr] [OperandLiteral (LitInt 0)]
  final <- allocateContinuation capability finalInfo 1
  top <- allocateContinuation capability topInfo 2
  storeSlot StackRegion Ptr final top 8
  threadDone <- allocateContinuation capability threadDoneInfo 1
  _ <- callRuntime "aihc_set_thread_done_continuation" [Ptr, Ptr] [] [capability, threadDone]
  -- The halt path returns through the exit function to the caller.
  emit [] (Store Code (OperandLiteral (LitSymbol exit)) (byteAddress capability (capabilityExitCodeOffset target)) (wordAlignment 1))
  emit [] (Store I64 (OperandLiteral (LitInt 0)) (byteAddress (OperandLiteral (LitSymbol finishedSymbol)) 0) (byteAlignment 8))
  eval <- requireHelper HelperEval
  context <- loadContext capability
  entry <- staticPointer entryGlobal
  emit [] (Call eval (contextOperands context <> [entry, top]))
  pure capability

-- | One continuation of an entry, pushed on the stack of the running
-- thread: an info-table pointer and the captured slots the caller fills.
-- The push goes through the capability, so it comes before the code loads the
-- context. Exported for harnesses that build their own entry.
allocateContinuation :: Operand -> Symbol -> Int -> LowerM Operand
allocateContinuation capability info words' = do
  object <- callRuntime "aihc_stack_push" [Ptr, I64, Ptr] [Ptr] [capability, OperandLiteral (LitInt (toInteger words')), OperandLiteral LitNull]
  target <- targetM
  let word = frameWord target info (enterStubSymbol info)
  storeSlot StackRegion (typedType word) (typedOperand word) object 0
  pure object

-- | The continuation that a finished thread enters. Exported for harnesses
-- that build their own entry.
threadDoneContinuation :: Symbol -> LowerM ()
threadDoneContinuation target = do
  (context, contextParameters) <- freshContext
  value <- fresh "value"
  beginBlock (Label "entry") []
  capability <- capabilityOperand context
  storeContext capability context
  resume <- callRuntime "aihc_thread_done" [Ptr] [Ptr] [capability]
  helper <- requireHelper HelperResume
  terminate (TailCall helper [capability, resume])
  finishFunction target Internal (contextParameters <> [(value, Ptr)]) [] AihcConvention

-- Helpers

-- | Generate every requested helper. A helper can request further helpers,
-- so repeat until no request is new.
generateHelpers :: LowerEnv -> Set Helper -> LowerM ()
generateHelpers env done = do
  requested <- getsUnit unitHelpers
  let pending = Set.toAscList (requested `Set.difference` done)
  unless (null pending) $ do
    mapM_ (generateHelper env) pending
    generateHelpers env (done `Set.union` Set.fromList pending)

generateHelper :: LowerEnv -> Helper -> LowerM ()
generateHelper env helper =
  case helper of
    -- The exit function records that the capability halted and returns to the
    -- function that started the capability.
    HelperExit -> do
      beginBlock (Label "entry") []
      when (lowerUnitKind (envOptions env) == ExecutableUnit) $
        emit [] (Store I64 (OperandLiteral (LitInt 1)) (byteAddress (OperandLiteral (LitSymbol finishedSymbol)) 0) (byteAlignment 8))
      terminate (Return [])
      finishFunction symbol Internal [] [] AihcConvention
    HelperContinue shape -> do
      (context, contextParameters) <- freshContext
      continuation <- fresh "continuation"
      values <- forM shape $ \ty -> (,ty) <$> fresh "value"
      beginBlock (Label "entry") []
      terminate (Jump (Target (Label "loop") [OperandVar continuation]))
      current <- fresh "current"
      beginBlock (Label "loop") [(current, Ptr)]
      header <- loadHeader StackRegion (OperandVar current)
      -- A continuation is never an indirection, because frames live on
      -- thread stacks and only a thunk is updated. The one frame without an
      -- entry is a forward frame, which passes the values to its parent,
      -- so a null entry is the only check.
      entry <- loadInfoCode "entry" header infoBackendEntryIndex
      isForward <- emitValue "forward" I1 (Compare Eq Code (typedOperand entry) (OperandLiteral LitNull))
      terminate (Branch (typedOperand isForward) (Target (Label "forward") []) (Target (Label "enter") []))
      beginColdBlock (Label "forward") []
      frame <- loadInfoByte "frame" header infoFrameKindByte
      isForwardFrame <- emitValue "forward_frame" I1 (Compare Eq I64 (typedOperand frame) (OperandLiteral (LitInt (toInteger (continuationFrameKindCode (Just ContinuationFrameForward))))))
      terminate (Branch (typedOperand isForwardFrame) (Target (Label "parent") []) (Target (Label "invalid") []))
      beginColdBlock (Label "parent") []
      parent <- loadSlot StackRegion "parent" Ptr (OperandVar current) 8
      terminate (Jump (Target (Label "loop") [typedOperand parent]))
      beginColdBlock (Label "invalid") []
      terminate (Trap "continuation has no entry")
      beginBlock (Label "enter") []
      -- Entering a frame pops it and every frame above it: the frame is
      -- the new stack pointer. The stack pointer is a value of its own, so
      -- the frame can stay in the register of the object argument and only
      -- the copy moves.
      stack <- emitValue "sp" Ptr (PtrAdd (OperandVar current) (OperandLiteral (LitInt 0)))
      stackLimit <- chunkEnd (OperandVar current)
      -- A frame in a lower chunk than the stack pointer was in makes that
      -- chunk young again: new frames go above it. The runtime then sets
      -- the stack limit to the end of that chunk. See aihc_stack_enter_chunk.
      currentLimit <- loadStackLimit context
      sameChunk <- emitValue "same_chunk" I1 (Compare Eq Ptr stackLimit currentLimit)
      enterFrame <- freshLabel "enter_frame"
      enterChunk <- freshLabel "enter_chunk"
      terminate (Branch (typedOperand sameChunk) (Target enterFrame []) (Target enterChunk []))
      beginColdBlock enterChunk []
      capability <- capabilityOperand context
      _ <- callRuntime "aihc_stack_enter_chunk" [Ptr, Ptr] [] [capability, OperandVar current]
      terminate (Jump (Target enterFrame []))
      beginBlock enterFrame []
      let entered = context {contextStack = typedOperand stack}
      terminate
        ( TailCallIndirect
            (typedOperand entry)
            (contextOperands entered <> (OperandVar current : [OperandVar var | (var, _) <- values]))
            (Signature (contextTypes <> (Ptr : shape)) [] AihcConvention)
        )
      finishFunction symbol Internal (contextParameters <> ((continuation, Ptr) : values)) [] AihcConvention
    HelperApply [shape] -> do
      target <- targetM
      let word = toInteger (lowerWordSize target)
      (context, contextParameters) <- freshContext
      function <- fresh "function"
      continuation <- fresh "continuation"
      values <- forM shape $ \(ty, _) -> (,ty) <$> fresh "value"
      beginBlock (Label "entry") []
      arguments <- if null shape then pure (OperandLiteral LitNull) else typedOperand <$> emitValue "arguments" Ptr (StackAlloc (toInteger (8 * length shape)) (byteAlignment 8))
      continuationSlot <- typedOperand <$> emitValue "slot" Ptr (StackAlloc word (wordAlignment 1))
      terminate (Jump (Target (Label "loop") [OperandVar function]))
      current <- fresh "current"
      beginBlock (Label "loop") [(current, Ptr)]
      object <- pointerAddress (OperandVar current)
      header <- loadHeapHeader object
      kind <- loadInfoByte "kind" header infoObjectKindByte
      isIndirection <- emitValue "indirection" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt runtimeObjectIndirection)))
      terminate (Branch (typedOperand isIndirection) (Target (Label "indirection") []) (Target (Label "apply") []))
      beginBlock (Label "indirection") []
      next <- loadSlot HeapRegion "next" Ptr object 8
      terminate (Jump (Target (Label "loop") [typedOperand next]))
      beginBlock (Label "apply") []
      arity <- loadInfoByte "arity" header infoRemainingArityByte
      isClosure <- emitValue "closure" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectClosure))))
      isSaturated <- emitValue "saturated" I1 (Compare Eq I64 (typedOperand arity) (OperandLiteral (LitInt 1)))
      isFast <- emitValue "fast" I1 (Binary And I1 (typedOperand isClosure) (typedOperand isSaturated))
      terminate (Branch (typedOperand isFast) (Target (Label "fast") []) (Target (Label "other") []))
      beginBlock (Label "other") []
      isPartial <- emitValue "partial" I1 (Compare GtU I64 (typedOperand arity) (OperandLiteral (LitInt 1)))
      takesMore <- emitValue "takes_more" I1 (Binary And I1 (typedOperand isClosure) (typedOperand isPartial))
      terminate (Branch (typedOperand takesMore) (Target (Label "partial") []) (Target (Label "slow") []))
      beginBlock (Label "partial") []
      applyPartial env context object (OperandVar continuation) header 1 values (Label "slow")
      beginBlock (Label "fast") []
      let supplied = [OperandVar var | (var, _) <- values]
      case enumeratedEntry env shape of
        Just entry -> enterClosure env context entry (OperandVar current) (OperandVar continuation) supplied
        Nothing
          | isJust (envEnumeration env) -> terminate (Trap "the program has no closure for this application")
          | otherwise -> do
              entry <- loadInfoCode "entry" header infoBackendEntryIndex
              terminate
                ( TailCallIndirect
                    (typedOperand entry)
                    (contextOperands context <> (OperandVar current : OperandVar continuation : supplied))
                    (Signature (contextTypes <> (Ptr : Ptr : map fst shape)) [] AihcConvention)
                )
      beginBlock (Label "slow") []
      forM_ (zip [0 :: Int ..] values) $ \(index, (var, ty)) ->
        storeSlot AnyRegion ty (OperandVar var) arguments (toInteger (8 * index))
      capability <- capabilityOperand context
      applySlow capability context current continuation continuationSlot arguments 1 (length shape)
      finishFunction symbol linkage (contextParameters <> ((function, Ptr) : (continuation, Ptr) : values)) [] AihcConvention
    -- Several groups, as the eval/apply model of GHC does it. A closure
    -- whose remaining arity equals the group count takes every value in its
    -- entry. A closure that takes k < n groups gets the first k groups, and
    -- a frame that holds the other groups becomes its continuation. Any
    -- other function goes to the runtime, which builds one partial
    -- application.
    HelperApply groups -> do
      target <- targetM
      let word = toInteger (lowerWordSize target)
          count = length groups
      (context, contextParameters) <- freshContext
      function <- fresh "function"
      continuation <- fresh "continuation"
      valueGroups <- forM groups (mapM (\(ty, _) -> (,ty) <$> fresh "value"))
      let values = concat valueGroups
      beginBlock (Label "entry") []
      arguments <- if null values then pure (OperandLiteral LitNull) else typedOperand <$> emitValue "arguments" Ptr (StackAlloc (toInteger (8 * length values)) (byteAlignment 8))
      continuationSlot <- typedOperand <$> emitValue "slot" Ptr (StackAlloc word (wordAlignment 1))
      terminate (Jump (Target (Label "loop") [OperandVar function]))
      current <- fresh "current"
      beginBlock (Label "loop") [(current, Ptr)]
      object <- pointerAddress (OperandVar current)
      header <- loadHeapHeader object
      kind <- loadInfoByte "kind" header infoObjectKindByte
      isIndirection <- emitValue "indirection" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt runtimeObjectIndirection)))
      terminate (Branch (typedOperand isIndirection) (Target (Label "indirection") []) (Target (Label "apply") []))
      beginBlock (Label "indirection") []
      next <- loadSlot HeapRegion "next" Ptr object 8
      terminate (Jump (Target (Label "loop") [typedOperand next]))
      beginBlock (Label "apply") []
      isClosure <- emitValue "closure" I1 (Compare Eq I64 (typedOperand kind) (OperandLiteral (LitInt (toInteger runtimeObjectClosure))))
      terminate (Branch (typedOperand isClosure) (Target (Label "arity") []) (Target (Label "slow") []))
      beginBlock (Label "arity") []
      arity <- loadInfoByte "arity" header infoRemainingArityByte
      terminate
        ( Switch
            I64
            (typedOperand arity)
            ( SwitchCase (toInteger count) (Target (Label "exact") [])
                : [SwitchCase (toInteger taken) (Target (overLabel (if isJust (envEnumeration env) then 1 else taken)) []) | taken <- [1 .. count - 1]]
            )
            (Just (Target (Label "more") []))
        )
      beginBlock (Label "more") []
      takesMore <- emitValue "takes_more" I1 (Compare GtU I64 (typedOperand arity) (OperandLiteral (LitInt (toInteger count))))
      terminate (Branch (typedOperand takesMore) (Target (Label "partial") []) (Target (Label "slow") []))
      beginBlock (Label "partial") []
      applyPartial env context object (OperandVar continuation) header count values (Label "slow")
      let enter supplied = do
            entry <- loadInfoCode "entry" header infoBackendEntryIndex
            pure $ \entered into ->
              terminate
                ( TailCallIndirect
                    (typedOperand entry)
                    (contextOperands entered <> (OperandVar current : into : [OperandVar var | (var, _) <- supplied]))
                    (Signature (contextTypes <> (Ptr : Ptr : map snd supplied)) [] AihcConvention)
                )
          -- The functions of an enumeration take one group. Thus an
          -- application of several groups applies them one after the other.
          -- The alternatives of compiled code take several groups at once,
          -- and this path is for the other applications.
          enterFirst supplied = do
            first <- requireHelper (HelperApply (take 1 groups))
            pure $ \entered into ->
              terminate (TailCall first (contextOperands entered <> (OperandVar current : into : [OperandVar var | (var, _) <- supplied])))
          enumerated = isJust (envEnumeration env)
          over taken = do
            beginBlock (overLabel taken) []
            let (supplied, held) = splitAt taken valueGroups
            call <- (if enumerated then enterFirst else enter) (concat supplied)
            applyOverSaturated context (OperandVar continuation) held (drop taken groups) call
      beginBlock (Label "exact") []
      if enumerated
        then terminate (Jump (Target (overLabel 1) []))
        else do
          call <- enter values
          call context (OperandVar continuation)
      if enumerated then over 1 else mapM_ over [1 .. count - 1]
      beginBlock (Label "slow") []
      forM_ (zip [0 :: Int ..] values) $ \(index, (var, ty)) ->
        storeSlot AnyRegion ty (OperandVar var) arguments (toInteger (8 * index))
      capability <- capabilityOperand context
      applySlow capability context current continuation continuationSlot arguments count (length values)
      finishFunction symbol linkage (contextParameters <> ((function, Ptr) : (continuation, Ptr) : values)) [] AihcConvention
    -- The frame applies the function that arrives to the groups it holds,
    -- with the parent as the continuation.
    HelperApplyFrame groups -> do
      continuationInfoItems (ContinuationSpec (applyFrameInfoSymbol groups) symbol ((Ptr, True) : concat groups) [Ptr] ContinuationFrameNormal)
      (context, contextParameters) <- freshContext
      parent <- fresh "parent"
      values <- forM (concat groups) $ \(ty, _) -> (,ty) <$> fresh "value"
      applied <- fresh "applied"
      beginBlock (Label "entry") []
      apply <- requireHelper (HelperApply groups)
      terminate (TailCall apply (contextOperands context <> (OperandVar applied : OperandVar parent : [OperandVar var | (var, _) <- values])))
      finishFunction symbol Internal (contextParameters <> ((parent, Ptr) : values <> [(applied, Ptr)])) [] AihcConvention
    -- The roots are the arguments that the replay info table names. Every
    -- other argument does not move. The function makes its reservation again
    -- when it runs.
    HelperCollectReplay shape -> do
      target <- targetM
      (context, contextParameters) <- freshContext
      values <- forM shape $ \ty -> (,ty) <$> fresh "value"
      info <- fresh "info"
      code <- fresh "code"
      srt <- fresh "srt"
      words' <- fresh "words"
      beginBlock (Label "entry") []
      capability <- capabilityOperand context
      let slots = capabilityReplaySlotsOffset target
      emit [] (Store Code (OperandVar code) (slotAddress AnyRegion capability slots) (byteAlignment 8))
      forM_ (zip [1 :: Int ..] values) $ \(index, (value, ty)) ->
        storeSlot AnyRegion ty (OperandVar value) capability (slots + toInteger (8 * index))
      storeContext capability context
      -- The runtime gives a resumption when a tick or an asynchronous
      -- exception waits for this thread. It then put the slots into a
      -- replay closure, which holds the state of the function so it can
      -- continue later.
      resume <- callRuntime "aihc_heap_collect_replay" [Ptr, I64, Ptr, Ptr] [Ptr] [capability, OperandVar words', OperandVar srt, OperandVar info]
      suspended <- emitValue "suspended" I1 (Compare Ne Ptr resume (OperandLiteral LitNull))
      suspendLabel <- freshLabel "suspend"
      enterLabel <- freshLabel "enter"
      terminate (Branch (typedOperand suspended) (Target suspendLabel []) (Target enterLabel []))
      beginColdBlock suspendLabel []
      resumeTransfer capability resume
      beginBlock enterLabel []
      -- The runtime can continue the stack in the next chunk.
      collected <- loadContext capability
      enter <- requireHelper (HelperReplayEntry shape)
      terminate (TailCall enter (contextOperands collected))
      finishFunction symbol linkage (contextParameters <> values <> [(code, Code), (srt, Ptr), (words', I64), (info, Ptr)]) [] AihcConvention
    HelperReplayEntry shape -> do
      target <- targetM
      (context, contextParameters) <- freshContext
      beginBlock (Label "entry") []
      capability <- capabilityOperand context
      let slots = capabilityReplaySlotsOffset target
      arguments <- forM (zip [1 :: Int ..] shape) $ \(index, ty) ->
        typedOperand <$> loadSlot AnyRegion "argument" ty capability (slots + toInteger (8 * index))
      code <- emitValue "code" Code (Load Code (slotAddress AnyRegion capability slots) (byteAlignment 8))
      terminate (TailCallIndirect (typedOperand code) (contextOperands context <> arguments) (Signature (contextTypes <> shape) [] AihcConvention))
      finishFunction symbol linkage contextParameters [] AihcConvention
    HelperEvaluated -> do
      (context, contextParameters) <- freshContext
      value <- fresh "value"
      continuation <- fresh "continuation"
      beginBlock (Label "entry") []
      setContext context
      compileEvaluated (OperandVar value) (OperandVar continuation)
      finishFunction symbol linkage (contextParameters <> [(value, Ptr), (continuation, Ptr)]) [] AihcConvention
    HelperPushEval shape -> do
      (context, contextParameters) <- freshContext
      value <- fresh "value"
      info <- fresh "info"
      fields <- forM shape $ \ty -> (,ty) <$> fresh "field"
      beginBlock (Label "entry") []
      pushEval HelperEvalSlow context value info fields
      finishFunction symbol linkage (contextParameters <> [(value, Ptr), (info, infoType)] <> fields) [] AihcConvention
    -- See 'compileForce'.
    HelperForce update shape -> do
      (context, contextParameters) <- freshContext
      value <- fresh "value"
      info <- fresh "info"
      fields <- forM shape $ \ty -> (,ty) <$> fresh "field"
      beginBlock (Label "entry") []
      -- A thunk that no thread claimed is the usual object. The byte is read
      -- without a mask of the header, as in 'compileIfWhnfWith'. A header
      -- with a tag bit does not give the byte of such a thunk.
      thunkLabel <- freshLabel "force_thunk"
      enterLabel <- freshLabel "force_enter"
      otherLabel <- freshLabel "force_other"
      headerWord <- loadSlotDependent HeapRegion "header_word" I64 (OperandVar value) 0
      header <- emitValue "header" Ptr (PtrFromInt (typedOperand headerWord))
      needsEval <- loadInfoByte "needs_eval" (typedOperand header) infoNeedsEvalByte
      isThunk <- emitValue "thunk" I1 (Compare Eq I64 (typedOperand needsEval) (OperandLiteral (LitInt needsEvalEnter)))
      terminate (Branch (typedOperand isThunk) (Target thunkLabel []) (Target otherLabel []))
      beginBlock thunkLabel []
      (framesEnd, framesFit) <- forcedFramesFit update context (length shape)
      terminate (Branch (typedOperand framesFit) (Target enterLabel []) (Target otherLabel []))
      beginBlock enterLabel []
      enterForced update context (OperandVar value) (Typed (OperandVar info) infoType) [Typed (OperandVar field) ty | (field, ty) <- fields] header (typedOperand framesEnd)
      beginBlock otherLabel []
      -- An evaluated thunk and an indirection give field zero. If that object
      -- is a value and the frame fits, the helper pushes the frame and enters
      -- it. The states of a thunk, the fence, and the safepoint are as in
      -- @aihc_lir_eval.
      followLabel <- freshLabel "force_follow"
      valueLabel <- freshLabel "force_value"
      returnLabel <- freshLabel "force_return"
      evalLabel <- freshLabel "force_eval"
      follows <- emitValue "follows" I1 (Compare Eq I64 (typedOperand needsEval) (OperandLiteral (LitInt needsEvalFollow)))
      terminate (Branch (typedOperand follows) (Target followLabel []) (Target evalLabel []))
      beginBlock followLabel []
      emit [] (Fence Acquire)
      word <- loadSlotDependent HeapRegion "word" Ptr (OperandVar value) 8
      -- A pointer with a tag is a value, and its header is not at offset zero.
      -- A value without a tag needs one, which the evaluation helper computes.
      tags <- pointerTagsM
      isValue <-
        if tags
          then do
            wordTag <- loadPointerTag (typedOperand word)
            emitValue "word_tagged" I1 (Compare Ne I64 (typedOperand wordTag) (OperandLiteral (LitInt 0)))
          else do
            wordHeaderWord <- loadSlotDependent HeapRegion "header_word" I64 (typedOperand word) 0
            wordHeader <- emitValue "header" Ptr (PtrFromInt (typedOperand wordHeaderWord))
            wordNeedsEval <- loadInfoByte "needs_eval" (typedOperand wordHeader) infoNeedsEvalByte
            emitValue "value" I1 (Compare Eq I64 (typedOperand wordNeedsEval) (OperandLiteral (LitInt 0)))
      terminate (Branch (typedOperand isValue) (Target valueLabel []) (Target evalLabel []))
      beginBlock valueLabel []
      let stack = contextStack context
      end <- emitValue "sp" Ptr (PtrAdd stack (OperandLiteral (LitInt (8 * toInteger (1 + length shape)))))
      stackLimit <- loadStackLimit context
      stackFits <- emitValue "stack_fits" I1 (Compare LeU Ptr (typedOperand end) stackLimit)
      heapLimit <- loadHeapLimit context
      heapFits <- emitValue "heap_fits" I1 (Compare LeU Ptr (contextHeap context) heapLimit)
      fits <- emitValue "fits" I1 (Binary And I1 (typedOperand stackFits) (typedOperand heapFits))
      terminate (Branch (typedOperand fits) (Target returnLabel []) (Target evalLabel []))
      beginBlock returnLabel []
      storeSlot StackRegion infoType (OperandVar info) stack 0
      forM_ (zip [1 :: Int ..] fields) $ \(index, (field, ty)) ->
        storeSlot StackRegion ty (OperandVar field) stack (toInteger (8 * index))
      frameEntry <- if infoType == Code then pure (OperandVar info) else typedOperand <$> loadInfoCode "entry" (OperandVar info) infoBackendEntryIndex
      jumpToFrame frameEntry context stack [word]
      beginBlock evalLabel []
      pushEval (if update == EvalSingleEntry then HelperEvalSingleEntry else HelperEval) context value info fields
      finishFunction symbol linkage (contextParameters <> [(value, Ptr), (info, infoType)] <> fields) [] AihcConvention
    _ -> failWith (LowerUnsupportedExpression "internal: shared helper requested a local definition")
  where
    symbol = helperSymbol helper
    infoType = firstWordType (lowerTarget (envOptions env))
    -- The runtime unit exports the shapes that it has for all modules.
    linkage
      | isJust (envEnumeration env) && not (sharedWithEnumeration helper) = Internal
      | helper `Set.member` runtimeShapeHelpers = Export
      | otherwise = Internal
    loadHeader region object = typedOperand <$> loadObjectInfo region object
    loadHeapHeader object = do
      word <- loadSlot HeapRegion "header_word" I64 object 0
      typedOperand <$> heapInfoTable env (typedOperand word)
    pushEval helperEval context value info fields = do
      -- The first field of the frame is its parent continuation.
      let given = case fields of
            (field, _) : _ -> OperandVar field
            [] -> OperandLiteral LitNull
      (frame, parent, pushed) <- pushStackFrame context (1 + length fields) given
      storeSlot StackRegion infoType (OperandVar info) frame 0
      forM_ (zip [0 :: Int ..] fields) $ \(index, (field, ty)) ->
        storeSlot StackRegion ty (if index == 0 then parent else OperandVar field) frame (toInteger (8 * (index + 1)))
      eval <- requireHelper helperEval
      terminate (TailCall eval (contextOperands pushed <> [OperandVar value, frame]))
    overLabel taken = Label ("over_" <> T.pack (show taken))

-- | The slow path of an apply helper: the runtime applies the function to
-- the values in the argument array, and the result goes to the continuation
-- the runtime leaves in the continuation slot. The runtime can allocate and
-- collect, so the capability gets the context first.
applySlow :: Operand -> Context -> Var -> Var -> Operand -> Operand -> Int -> Int -> LowerM ()
applySlow capability context current continuation continuationSlot arguments groups count = do
  -- The continuation slot is a C pointer variable, not a heap slot.
  emit [] (Store Ptr (OperandVar continuation) (byteAddress continuationSlot 0) (wordAlignment 1))
  storeContext capability context
  applied <- callRuntime "aihc_apply_slow" [Ptr, Ptr, I64, I64, Ptr, Ptr] [Ptr] [capability, OperandVar current, OperandLiteral (LitInt (toInteger groups)), OperandLiteral (LitInt (toInteger count)), arguments, continuationSlot]
  collected <- loadHeapContext capability context
  adjusted <- emitValue "adjusted" Ptr (Load Ptr (byteAddress continuationSlot 0) (wordAlignment 1))
  continue <- requireHelper (HelperContinue [Ptr])
  terminate (TailCall continue (contextOperands collected <> [typedOperand adjusted, applied]))

-- | The block of an apply helper for a closure that takes more groups than
-- the application supplies. The result is the closure of the next stage:
-- an object with the fields of the closure and then the supplied values.
-- The info table of each stage names the table of the next stage, and
-- each table gives the number of fields of its object.
--
-- The block builds the object when it fits below the heap limit. Then no
-- collection runs, and no value moves. If the object does not fit, the
-- runtime builds it. See aihc_apply_slow.
applyPartial :: LowerEnv -> Context -> Operand -> Operand -> Operand -> Int -> [(Var, Type)] -> Label -> LowerM ()
applyPartial env context function continuation header groups values slow = do
  target <- targetM
  let nextStage current = typedOperand <$> emitValue "next_header" Ptr (LoadInvariant Ptr (byteAddress current (infoNextOffset target)) (wordAlignment 1))
  next <- foldM (\current _ -> nextStage current) header [1 .. groups]
  held <- loadInfoFieldCount "held" header
  total <- loadInfoFieldCount "total" next
  heldBytes <- emitValue "held_bytes" I64 (Binary Shl I64 (typedOperand held) (OperandLiteral (LitInt 3)))
  heldEnd <- emitValue "held_end" I64 (Binary Add I64 (typedOperand heldBytes) (OperandLiteral (LitInt 8)))
  totalBytes <- emitValue "total_bytes" I64 (Binary Shl I64 (typedOperand total) (OperandLiteral (LitInt 3)))
  -- With 'lowerHeapEras', the object has one more word, its era word.
  eras <- eraWords
  size <- emitValue "size" I64 (Binary Add I64 (typedOperand totalBytes) (OperandLiteral (LitInt (8 + 8 * eras))))
  end <- emitValue "hp" Ptr (PtrAdd (contextHeap context) (typedOperand size))
  heapLimit <- loadHeapLimit context
  fits <- emitValue "heap_fits" I1 (Compare LeU Ptr (typedOperand end) heapLimit)
  build <- freshLabel "partial_build"
  copy <- freshLabel "partial_copy"
  field <- freshLabel "partial_field"
  done <- freshLabel "partial_done"
  terminate (Branch (typedOperand fits) (Target build []) (Target slow []))
  beginBlock build []
  let object = contextHeap context
  -- In a program with an enumeration, the table has the tag word in place of
  -- an entry.
  if isJust (envEnumeration env)
    then do
      let ty = wordType target
      entry <- emitValue "next_word" ty (LoadInvariant ty (byteAddress next (toInteger (lowerWordSize target * infoBackendEntryIndex))) (wordAlignment 1))
      word <- if ty == I64 then pure entry else emitValue "next_word" I64 (Convert ZExt ty (typedOperand entry) I64)
      storeSlot HeapRegion I64 (typedOperand word) object 0
    else storeSlot HeapRegion Ptr next object 0
  when (eras /= 0) $ do
    eraOffset <- emitValue "era_offset" I64 (Binary Add I64 (typedOperand totalBytes) (OperandLiteral (LitInt 8)))
    storeEra object (typedOperand eraOffset)
  terminate (Jump (Target copy [OperandLiteral (LitInt 8)]))
  offset <- fresh "offset"
  beginBlock copy [(offset, I64)]
  more <- emitValue "more" I1 (Compare LtU I64 (OperandVar offset) (typedOperand heldEnd))
  terminate (Branch (typedOperand more) (Target field []) (Target done []))
  beginBlock field []
  source <- emitValue "source" Ptr (PtrAdd function (OperandVar offset))
  word <- loadSlot HeapRegion "field" I64 (typedOperand source) 0
  destination <- emitValue "destination" Ptr (PtrAdd object (OperandVar offset))
  storeSlot HeapRegion I64 (typedOperand word) (typedOperand destination) 0
  following <- emitValue "offset" I64 (Binary Add I64 (OperandVar offset) (OperandLiteral (LitInt 8)))
  terminate (Jump (Target copy [typedOperand following]))
  beginBlock done []
  supplied <- emitValue "supplied" Ptr (PtrAdd object (typedOperand heldEnd))
  forM_ (zip [0 :: Int ..] values) $ \(index, (var, ty)) ->
    storeSlot HeapRegion ty (OperandVar var) (typedOperand supplied) (toInteger (8 * index))
  continue <- requireHelper (HelperContinue [Ptr])
  tags <- pointerTagsM
  result <-
    if tags
      then do
        arity <- loadInfoByte "next_arity" next infoRemainingArityByte
        few <- emitValue "few" I1 (Compare LtU I64 (typedOperand arity) (OperandLiteral (LitInt headerPointerTag)))
        tag <- emitValue "closure_tag" I64 (Select I64 (typedOperand few) (typedOperand arity) (OperandLiteral (LitInt headerPointerTag)))
        typedOperand <$> emitValue "tagged" Ptr (PtrAdd object (typedOperand tag))
      else pure object
  terminate (TailCall continue (contextOperands context {contextHeap = typedOperand end} <> [continuation, result]))

-- | The block of an apply helper for a closure that takes fewer groups than
-- the application supplies. It pushes a frame that holds the other groups
-- on the stack of the thread, then enters the closure with the groups it
-- takes. A push does not collect, so no value moves.
applyOverSaturated :: Context -> Operand -> [[(Var, Type)]] -> [ApplyShape] -> (Context -> Operand -> LowerM ()) -> LowerM ()
applyOverSaturated context continuation held heldShapes call = do
  let heldValues = concat held
  _ <- requireHelper (HelperApplyFrame heldShapes)
  (frame, parent, pushed) <- pushStackFrame context (2 + length heldValues) continuation
  target <- targetM
  let info = applyFrameInfoSymbol heldShapes
      word = frameWord target info (enterStubSymbol info)
  storeSlot StackRegion (typedType word) (typedOperand word) frame 0
  storeSlot StackRegion Ptr parent frame 8
  forM_ (zip [0 :: Int ..] heldValues) $ \(index, (var, ty)) ->
    storeSlot StackRegion ty (OperandVar var) frame (toInteger (8 * (index + 2)))
  call pushed frame

-- | The word fields of an info table precede its byte fields. See the
-- "Info tables" section of @docs/lir.md@.
infoWordFieldCount, infoBackendEntryIndex :: Int
infoWordFieldCount = 4
infoBackendEntryIndex = 2

-- | The byte offset of the next word of an info table, after the eight bytes
-- of the byte fields. Only a table for which 'infoHasNext' holds has it.
infoNextOffset :: LowerTarget -> Integer
infoNextOffset target = toInteger (lowerWordSize target * infoWordFieldCount + 8)

-- | Whether an info table has the next word: a partial constructor names the
-- table of its saturated constructor, and a closure that takes two or more
-- argument groups names the table after one more group. Other tables do not
-- have the word, so most tables are one word smaller.
infoHasNext :: Int -> Int -> Bool
infoHasNext objectKind remainingArity =
  objectKind == runtimeObjectPartialConstructor
    || (objectKind == runtimeObjectClosure && remainingArity >= 2)

-- | The fields of an info table after the word fields, as byte offsets from
-- the end of the word fields. The field count and the constructor index
-- are 16-bit fields. The other fields are bytes.
infoFieldCountOffset, infoRemainingArityByte, infoFrameKindByte, infoObjectKindByte, infoNeedsEvalByte, infoConstructorIndexOffset :: Int
infoFieldCountOffset = 0
infoRemainingArityByte = 2
infoFrameKindByte = 3
infoNeedsEvalByte = 4
infoObjectKindByte = 5
infoConstructorIndexOffset = 6

-- | The largest field count that an info table holds.
infoFieldCountLimit :: Int
infoFieldCountLimit = 65535

-- | The largest constructor index that an info table holds. The next value
-- is 'infoNotValueIndex', which the runtime reads as no constructor.
infoConstructorIndexLimit :: Int
infoConstructorIndexLimit = 65534

-- | The needs_eval byte of an info table: 'needsEvalFollow' for an
-- indirection, 'needsEvalEnter' for a thunk and a blackhole, and 0 for a
-- value.
objectKindNeedsEval :: Int -> Integer
objectKindNeedsEval kind
  | toInteger kind == runtimeObjectIndirection = needsEvalFollow
  | toInteger kind `elem` [toInteger runtimeObjectThunk, runtimeObjectBlackhole] = needsEvalEnter
  | otherwise = 0

-- | The constructor_index field of an info table. A table that is not a
-- value has 'infoNotValueIndex' there. A thunk header can carry the two low
-- bits, and the inline evaluation check reads the needs_eval byte through
-- the header without a mask. With bit zero, the check reads the object
-- kind, and with bit one, it reads a byte of this field. Each of these
-- bytes is not zero in a table that is not a value, so the check goes to
-- the slow branch. Only a thunk header carries the bits.
infoConstructorIndexField :: Int -> Int -> Integer
infoConstructorIndexField kind index
  | objectKindNeedsEval kind /= 0 = infoNotValueIndex
  | otherwise = toInteger index

infoNotValueIndex :: Integer
infoNotValueIndex = 65535

needsEvalEnter, needsEvalFollow :: Integer
needsEvalEnter = 1
needsEvalFollow = 2

-- | The largest count a byte field of an info table holds.
infoByteFieldLimit :: Int
infoByteFieldLimit = 255

runtimeObjectNode, runtimeObjectClosure, runtimeObjectThunk, runtimeObjectPartialConstructor :: Int
runtimeObjectNode = 0
runtimeObjectClosure = 1
runtimeObjectThunk = 2
runtimeObjectPartialConstructor = 3

runtimeObjectIndirection, runtimeObjectBlackhole, runtimeObjectThread, runtimeObjectBlackholeQueue :: Integer
runtimeObjectIndirection = 4
runtimeObjectBlackhole = 5
runtimeObjectThread = 7
runtimeObjectBlackholeQueue = 15

-- Program queries

programNodes :: GrinProgram -> [GrinNode]
programNodes program = map grinGlobalNode (grinGlobals program) <> concatMap (exprNodes . grinFunctionBody) (grinFunctions program)

exprNodes :: GrinExpr -> [GrinNode]
exprNodes expression =
  case expression of
    GrinBind _ value body -> exprNodes value <> exprNodes body
    GrinStore node -> [node]
    GrinStoreUnchecked node -> [node]
    GrinStoreRec bindings body -> map snd bindings <> exprNodes body
    GrinStoreRecUnchecked bindings body -> map snd bindings <> exprNodes body
    GrinCpsUpdate _ _ node -> [node]
    GrinIfWhnf _ ready slow -> exprNodes ready <> exprNodes slow
    GrinCase _ _ alternatives -> concatMap (exprNodes . grinAltRhs) alternatives
    _ -> []

-- | The constructors whose saturated table a case compares the identity of
-- an object against. 'compileCase' does this when the target has no pointer
-- tags and the case has fewer than 'constructorSwitchThreshold' constructor
-- alternatives.
programIdentityCaseConstructors :: GrinProgram -> [Text]
programIdentityCaseConstructors program = concatMap (exprConstructors . grinFunctionBody) (grinFunctions program)
  where
    exprConstructors expression =
      case expression of
        GrinBind _ value body -> exprConstructors value <> exprConstructors body
        GrinStoreRec _ body -> exprConstructors body
        GrinStoreRecUnchecked _ body -> exprConstructors body
        GrinIfWhnf _ ready slow -> exprConstructors ready <> exprConstructors slow
        GrinCase _ _ alternatives ->
          let names = [name | GrinDataAlt name _ <- map grinAltCon alternatives]
              tested
                | any ((== GrinDefaultAlt) . grinAltCon) alternatives = names
                | otherwise = take (length names - 1) names
           in [name | length names < constructorSwitchThreshold, name <- tested]
                <> concatMap (exprConstructors . grinAltRhs) alternatives
        _ -> []

-- | The first error of a check of each representation in the program. Each
-- representation of a slot must be scalar: see 'slotRepError'. The walk
-- makes no list of the representations, because a program has one for each
-- variable and each value.
programRepError :: GrinProgram -> Maybe LowerError
programRepError program =
  firstError resultError (grinFunctions program)
    <|> firstError (slotRepError . grinValueRuntimeRep . GrinLitValue) (grinProgramLiterals program)
    <|> firstError nodeError (programNodes program)
    <|> firstError (firstError (firstError slotRepError) . grinConstructorLayouts) (grinConstructors program)
    <|> firstError functionError (grinFunctions program)
  where
    resultError function = case grinFunctionResultRep function of
      ResultRep rep -> runtimeRepError rep
      _ -> Nothing
    nodeError node = tagError (grinNodeTag node) <|> firstError (slotRepError . grinValueRuntimeRep) (grinNodeFields node)
    tagError tag = case tag of
      GrinClosure _ layouts -> firstError (firstError slotRepError) layouts
      _ -> Nothing
    functionError function = varsError (grinFunctionParameters function) <|> exprError (grinFunctionBody function)
    varError = slotRepError . grinVarRuntimeRep
    varsError = firstError varError
    exprError expression =
      case expression of
        GrinBind vars value body -> varsError vars <|> exprError value <|> exprError body
        GrinStoreRec bindings body -> firstError (varError . fst) bindings <|> exprError body
        GrinStoreRecUnchecked bindings body -> firstError (varError . fst) bindings <|> exprError body
        GrinIfWhnf value ready slow -> slotRepError (grinValueRuntimeRep value) <|> exprError ready <|> exprError slow
        GrinCase value binder alternatives ->
          slotRepError (grinValueRuntimeRep value)
            <|> varError binder
            <|> firstError (\alternative -> varsError (grinAltBinders alternative) <|> exprError (grinAltRhs alternative)) alternatives
        _ -> Nothing

firstError :: (value -> Maybe LowerError) -> [value] -> Maybe LowerError
firstError check values = case values of
  [] -> Nothing
  value : rest -> check value <|> firstError check rest

-- | The info tables one node needs. An unsaturated constructor names the
-- saturated table too: its own table points at it, and the runtime reads the
-- full width and the pointer map from there.
requiredNodeConstructorInfos :: GrinNode -> [RuntimeInfoKey]
requiredNodeConstructorInfos node =
  case grinNodeTag node of
    GrinConstructor name remaining
      | constructorStage remaining == SaturatedConstructor -> [ConstructorRuntimeInfo name SaturatedConstructor]
      | otherwise ->
          [ ConstructorRuntimeInfo name PartialConstructor,
            ConstructorRuntimeInfo name SaturatedConstructor
          ]
    _ -> []

runtimeInfoKeyStages :: GrinNode -> [RuntimeInfoKey]
runtimeInfoKeyStages node =
  case grinNodeTag node of
    GrinConstructor name remaining -> [ConstructorRuntimeInfo name (constructorStage remaining)]
    GrinClosure name layouts -> stages fields layouts
      where
        -- A stage that wants one group is the last one. The application
        -- that supplies the group enters the function, so no object of the
        -- stage after it exists.
        stages current remaining =
          ClosureRuntimeInfo name current remaining : case remaining of
            layout : rest@(_ : _) -> stages (current <> layout) rest
            _ -> []
    GrinThunk name -> [ThunkRuntimeInfo name fields]
  where
    fields = map grinValueRuntimeRep (grinNodeFields node)

runtimeInfoFunctionName :: RuntimeInfoKey -> Maybe FunctionName
runtimeInfoFunctionName key =
  case key of
    ConstructorRuntimeInfo {} -> Nothing
    ClosureRuntimeInfo name _ _ -> Just name
    ThunkRuntimeInfo name _ -> Just name

runtimeInfoKeyFields :: ThunkLayout -> RuntimeInfoKey -> [GrinRep]
runtimeInfoKeyFields layout key =
  case key of
    ConstructorRuntimeInfo {} -> []
    ClosureRuntimeInfo _ fields _ -> fields
    -- An owner word is field zero of the payload.
    ThunkRuntimeInfo _ fields -> replicate (thunkOwnerWords layout (length fields)) IntRep <> fields

-- | See 'infoLayout'.
runtimeInfoKeyLayout :: ThunkLayout -> RuntimeInfoKey -> [GrinRep]
runtimeInfoKeyLayout layout key =
  case key of
    ClosureRuntimeInfo _ fields layouts -> fields <> concat layouts
    _ -> runtimeInfoKeyFields layout key

runtimeInfoKeyRemainingArity :: RuntimeInfoKey -> Int
runtimeInfoKeyRemainingArity key =
  case key of
    ConstructorRuntimeInfo {} -> 0
    ClosureRuntimeInfo _ _ layouts -> length layouts
    ThunkRuntimeInfo {} -> 0

runtimeInfoKeyObjectKind :: RuntimeInfoKey -> Int
runtimeInfoKeyObjectKind key =
  case key of
    ConstructorRuntimeInfo _ SaturatedConstructor -> runtimeObjectNode
    ConstructorRuntimeInfo _ PartialConstructor -> runtimeObjectPartialConstructor
    ClosureRuntimeInfo {} -> runtimeObjectClosure
    ThunkRuntimeInfo {} -> runtimeObjectThunk

runtimeInfoKeyNext :: RuntimeInfoKey -> Maybe RuntimeInfoKey
runtimeInfoKeyNext key =
  case key of
    ConstructorRuntimeInfo name PartialConstructor -> Just (ConstructorRuntimeInfo name SaturatedConstructor)
    ConstructorRuntimeInfo {} -> Nothing
    ClosureRuntimeInfo name fields (layout : rest@(_ : _)) -> Just (ClosureRuntimeInfo name (fields <> layout) rest)
    ClosureRuntimeInfo {} -> Nothing
    ThunkRuntimeInfo {} -> Nothing

normalizedLiteralInteger :: GrinLiteral -> Maybe Integer
normalizedLiteralInteger literal =
  case literal of
    GrinLitInt runtimeRep value -> Just (normalizeScalar runtimeRep value)
    GrinLitChar _ value -> Just (toInteger (ord value))
    _ -> Nothing

normalizeScalar :: GrinRep -> Integer -> Integer
normalizeScalar runtimeRep integer =
  case runtimeRep of
    IntRep -> signed 64
    Int8Rep -> signed 8
    Int16Rep -> signed 16
    Int32Rep -> signed 32
    Int64Rep -> signed 64
    WordRep -> unsigned 64
    Word8Rep -> unsigned 8
    Word16Rep -> unsigned 16
    Word32Rep -> unsigned 32
    Word64Rep -> unsigned 64
    _ -> integer
  where
    modulus width = bit width :: Integer
    -- Most literals are small, and this test makes no new number.
    unsigned width
      | integer >= 0 && integer <= 127 = integer
      | otherwise = integer `mod` modulus width
    signed width
      | integer >= 0 && integer <= 127 = integer
      | otherwise =
          let value = unsigned width
           in if value >= bit (width - 1) then value - modulus width else value
