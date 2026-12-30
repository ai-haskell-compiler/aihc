{-# LANGUAGE OverloadedStrings #-}

-- | The target, the settings and the errors of the lowering.
module Aihc.Lir.Lower.Options
  ( LowerError (..),
    UnitKind (..),
    HostKind (..),
    LowerTarget (..),
    FrameWord (..),
    posixTarget64,
    amd64Target,
    amd64PortableTarget,
    appleArm64Target,
    linuxArm64Target,
    wasip3Target,
    LowerOptions (..),
    ModuleSettings (..),
    defaultModuleSettings,
    libraryOptions,
    EntryCalls (..),
    heapErasCArguments,
    objectCArguments,
  )
where

import Aihc.Grin.Syntax
import Aihc.Lir.Syntax
import Data.Text (Text)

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
    lowerForwardedValues :: ![Type],
    -- | The processors of the target have @mulx@, so the runtime uses it in
    -- the kernels of large integers. See aihc_limbs.c.
    lowerMulxKernels :: !Bool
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

-- | A 64-bit POSIX target with promoted narrow C arguments, no pointer tags,
-- and the address of the info table in each frame. No backend compiles for it.
-- The two native targets change its fields, and most lowering fixtures use it.
posixTarget64 :: LowerTarget
posixTarget64 =
  LowerTarget
    { lowerWordSize = 8,
      lowerHost = PosixHost,
      lowerPackedCStack = False,
      lowerPointerTags = False,
      lowerStaticPad = 0,
      lowerFrameWord = FrameWordInfo,
      lowerForwardedValues = [],
      lowerMulxKernels = False
    }

-- | Linux AMD64 with the native backend.
amd64Target :: LowerTarget
amd64Target = posixTarget64 {lowerPointerTags = True, lowerFrameWord = FrameWordCode, lowerForwardedValues = replicate 9 I64, lowerMulxKernels = True}

-- | Linux AMD64 with the native backend, for each x86-64 processor.
amd64PortableTarget :: LowerTarget
amd64PortableTarget = amd64Target {lowerMulxKernels = False}

-- | Apple ARM64 with the native backend.
appleArm64Target :: LowerTarget
appleArm64Target = posixTarget64 {lowerPackedCStack = True, lowerPointerTags = True, lowerStaticPad = 8, lowerFrameWord = FrameWordCode, lowerForwardedValues = replicate 20 I64}

-- | Linux ARM64 with the native backend. The code is the same as on Apple
-- ARM64, but the C convention promotes narrow stack arguments.
linuxArm64Target :: LowerTarget
linuxArm64Target = posixTarget64 {lowerPointerTags = True, lowerFrameWord = FrameWordCode, lowerForwardedValues = replicate 20 I64}

-- | The 32-bit WASI P3 target.
wasip3Target :: LowerTarget
wasip3Target = LowerTarget {lowerWordSize = 4, lowerHost = Wasip3Host, lowerPackedCStack = False, lowerPointerTags = False, lowerStaticPad = 0, lowerFrameWord = FrameWordInfo, lowerForwardedValues = [], lowerMulxKernels = False}

data LowerOptions = LowerOptions
  { lowerUnitKind :: !UnitKind,
    -- | Export every function symbol and every constructor table. Test
    -- harnesses use the symbols.
    lowerExposeFunctions :: !Bool,
    lowerTarget :: !LowerTarget,
    lowerSettings :: !ModuleSettings
  }
  deriving (Eq, Show)

-- | What a build asks of the lowering of a module.
data ModuleSettings = ModuleSettings
  { -- | Check the index of every array primitive against the length, as
    -- GHC does under @-fcheck-prim-bounds@. Off, an access is an unchecked
    -- load or store, as in GHC by default.
    moduleCheckPrimBounds :: !Bool,
    -- | Count the heap objects that the code allocates, by info table, for
    -- the allocation profile of the runtime statistics. A library unit
    -- defines the counters and their names, and the executable entry
    -- registers them with the runtime. Only a whole program can ask for
    -- it, because the counters of two units would have the same symbols.
    moduleProfileAllocations :: !Bool,
    -- | Count the entries of each function, in one counter row for each
    -- capability. Each unit defines its own table, and its code registers
    -- the table with the runtime at the first count. See 'countTickyEntry'.
    moduleTicky :: !Bool,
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
    moduleProfileCostCentres :: !Bool,
    -- | Give the unit a table of the source of each of its info tables,
    -- and put the address of the table in the registry section. The
    -- runtime reads the registry for 'GHC.InfoProv.whereFrom', the heap
    -- profile by info table, and the eventlog. The table does not change
    -- the code. See 'lowerInfoSources'.
    moduleInfoTableMap :: !Bool,
    -- | Copy small continuations into the functions that call them by
    -- tail calls. See 'copiedContinuations'. The copies make the code
    -- faster and larger.
    moduleCopyContinuations :: !Bool,
    -- | Copy the fast paths of an evaluation into each force site: the walk
    -- through indirections and evaluated thunks, and the direct entry of a
    -- thunk that no thread claimed. Off, a force site only tests whether
    -- the object is a value, and the force helper does the rest. See
    -- 'compileIfWhnfWith' and 'compileForce'. The copies make the code
    -- faster and larger, and they make the native stage slower.
    moduleInlineForce :: !Bool,
    -- | Give each private function a named symbol in the object, so that a
    -- profiler such as @perf@ can name it. The lowering does not read this
    -- setting. The object writers read it.
    moduleDebugSymbols :: !Bool,
    -- | Give each heap object one more word after its other words: the era
    -- of its allocation, for the heap census by era. A build with
    -- @--profile@ asks for it in each unit and in the runtime, because the
    -- runtime reads the size of each object. See 'storeEra' and
    -- docs/aihc-manual/src/developers/heap-eras.md.
    moduleHeapEras :: !Bool,
    -- | Run the Lir simplifier on each function. See
    -- 'Aihc.Lir.Simplify.simplifyFunction'. Its passes make the code
    -- faster and smaller. No later step needs them. A build at @-O0@ does
    -- not ask for them, because they are about a fifth of the time of the
    -- lowering.
    moduleSimplify :: !Bool,
    -- | Count the control-flow edges of the code, for @aihc fuzz@. The code
    -- counts at the entry of each function and at each alternative of a
    -- case with more than one alternative. See 'countFuzzEdge'.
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
      lowerSettings = settings
    }

-- | How the runtime enters the thunks and the closures of a program.
data EntryCalls
  = -- | The program defines the entry functions. See
    -- 'Aihc.Grin.Enumerate.enumerateEvalApply'.
    DirectEntries
  | -- | The entry unit defines the entry functions. They read the entry of
    -- the object from its info table.
    IndirectEntries
  deriving (Eq, Show)

-- | The C arguments of the runtime of a build with 'moduleHeapEras'. The
-- runtime then gives each heap object its era word. See
-- core-libs/aihc-rts/native/aihc_runtime_internal.h.
heapErasCArguments :: [String]
heapErasCArguments = ["-DAIHC_HEAP_ERAS"]

-- | The C arguments that tell the runtime about the objects of a target: its
-- pointer tags, the first word of its frames, and its @mulx@ kernels.
objectCArguments :: LowerTarget -> [String]
objectCArguments target = ["-DAIHC_POINTER_TAGS" | lowerPointerTags target] <> ["-DAIHC_FRAME_CODE" | lowerFrameWord target == FrameWordCode] <> ["-DAIHC_LIMBS_MULX" | lowerMulxKernels target]
