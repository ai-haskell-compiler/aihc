-- | The types of the environment of a lowering.
module Aihc.Lir.Lower.Env
  ( ConstructorStage (..),
    RuntimeInfoKey (..),
    RuntimeEnter (..),
    RuntimeInfo (..),
    InfoSource (..),
    LowerEnv (..),
    ParameterPositions,
  )
where

import Aihc.Grin.Cps (ContinuationFrameKind (..), Enumeration (..))
import Aihc.Grin.Gc (ThunkLayout (..))
import Aihc.Grin.Srt
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerOptions (..))
import Aihc.Lir.Syntax
import Data.ByteString qualified as BS
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)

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
    -- the unit has cost centres. See 'moduleProfileCostCentres'.
    infoCostCentre :: !(Maybe FunctionName),
    -- | The source of the table, for the info table map. See
    -- 'moduleInfoTableMap'.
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

-- | The Lir position of each GRIN parameter of a function, after the
-- context: a permutation of the positions.
type ParameterPositions = [Int]
