-- | Strict graph-reduction intermediate language.
--
-- GRIN evaluation is strict: operands are values, and sequencing is explicit
-- through 'GrinBind'. Haskell laziness is represented by heap-allocated thunk
-- nodes and the explicit 'GrinEval' and 'GrinApply' operations.
module Aihc.Grin.Syntax
  ( GrinRep (..),
    GrinLevity (..),
    GrinVecCount (..),
    GrinVecElem (..),
    liftedGrinRep,
    matchFailureAlternative,
    isMatchFailure,
    GrinResultRep (..),
    liftedResultRep,
    resultRepComponents,
    grinApplyGroupLimit,
    GrinProgram (..),
    emptyGrinProgram,
    GrinVis (..),
    GrinConstructorDecl (..),
    pubConstructor,
    GrinGlobal (..),
    pubGlobal,
    grinGlobalRoots,
    grinConstructorRoots,
    GrinFunction (..),
    GrinExternFunction (..),
    FunctionName (..),
    GrinVar (..),
    GrinExpr (..),
    grinUpdateFrameFunction,
    GrinEvalUpdate (..),
    forwardedResultUses,
    GrinValue (..),
    GrinNode (..),
    GrinNodeTag (..),
    GrinAlt (..),
    GrinAltCon (..),
    GrinLiteral (..),
    GrinForeignCall (..),
    GrinForeignTarget (..),
    GrinForeignSignature (..),
    GrinForeignEffect (..),
    GrinForeignType (..),
    runtimeRepComponents,
    SumLayout (..),
    sumLayout,
    grinForeignOperandReps,
    grinForeignCallResultReps,
    foreignTypeRuntimeRep,
    GrinScope (..),
    GrinSourceLocation (..),
    grinScopedName,
    grinNameScope,
    grinProgramScopes,
    grinProgramLiterals,
    grinExprGlobalReferences,
    grinProgramGlobalReferences,
    grinNodeGlobalReferences,
    grinExprFunctionNames,
    grinNodeFunctionNames,
    exprValues,
    mapExprValues,
    exprNodes,
    concatMapExprs,
    nestedExprs,
    grinExprNodes,
    mapExprNodes,
    grinExprConstructorTags,
    grinNodeConstructorTags,
    grinValueRuntimeRep,
    grinVarNameNeedsNumber,
    FunctionNames,
    functionNamesFrom,
    claimFunctionName,
    isLiftedRuntimeRep,
    isPointerRuntimeRep,
  )
where

import Aihc.Util.Occurrences qualified as Occurrences
import Control.DeepSeq (NFData (..))
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.List (mapAccumL)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Monoid (Sum (..))
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | One runtime ABI layout. This data does not contain Haskell type information.
data GrinRep
  = BoxedRep !GrinLevity
  | IntRep
  | Int8Rep
  | Int16Rep
  | Int32Rep
  | Int64Rep
  | WordRep
  | Word8Rep
  | Word16Rep
  | Word32Rep
  | Word64Rep
  | AddrRep
  | FloatRep
  | DoubleRep
  | SumRep ![GrinRep]
  | TupleRep ![GrinRep]
  | VecRep !GrinVecCount !GrinVecElem
  deriving (Eq, Ord, Show, Read)

data GrinLevity = Lifted | Unlifted
  deriving (Eq, Ord, Show, Read)

data GrinVecCount = Vec16 | Vec2 | Vec32 | Vec4 | Vec64 | Vec8
  deriving (Eq, Ord, Show, Read)

data GrinVecElem
  = Int16ElemRep
  | Int32ElemRep
  | Int64ElemRep
  | Int8ElemRep
  | Word8ElemRep
  | Word16ElemRep
  | Word32ElemRep
  | Word64ElemRep
  | FloatElemRep
  | DoubleElemRep
  deriving (Eq, Ord, Show, Read)

liftedGrinRep :: GrinRep
liftedGrinRep = BoxedRep Lifted

-- | A concrete result layout or an abstract result that passes through unchanged.
--
-- A concrete layout gives the width and register class of each result component.
-- An abstract result has no local layout. The caller and the callee know the layout at their ends.
-- Intermediate functions pass their continuation to a callee or use final touches followed by 'GrinForward'.
-- Neither operation places individual result components.
--
-- 'GrinRep' describes machine values. An abstract result cannot occupy a binder, node field, case scrutinee, or GC root.
data GrinResultRep
  = ResultRep !GrinRep
  | ResultForwarded
  deriving (Eq, Ord, Show, Read)

liftedResultRep :: GrinResultRep
liftedResultRep = ResultRep liftedGrinRep

-- | The values a result occupies, when the function places them itself.
resultRepComponents :: GrinResultRep -> Maybe [GrinRep]
resultRepComponents resultRep =
  case resultRep of
    ResultRep runtimeRep -> Just (runtimeRepComponents runtimeRep)
    ResultForwarded -> Nothing

-- | The package and the module that a top-level GRIN name comes from.
data GrinScope = GrinScope
  { grinScopePackage :: !Text,
    grinScopeModule :: !Text
  }
  deriving (Eq, Ord, Show, Read)

-- | Join a package, a module, and a name into one GRIN name. Globals,
-- constructor tags, and foreign call names all use this encoding. The linker
-- splits the same name into its object symbol components.
grinScopedName :: Text -> Text -> Text -> Text
grinScopedName packageName moduleName baseName =
  T.intercalate "\0" [packageName, moduleName, baseName]

-- | Split a top-level GRIN name into its scope and its base name. A name that
-- does not come from a module, such as a primitive or a local name, gives
-- 'Nothing'.
grinNameScope :: Text -> Maybe (GrinScope, Text)
grinNameScope name =
  case T.splitOn "\0" name of
    [packageName, moduleName, baseName] -> Just (GrinScope packageName moduleName, baseName)
    _ -> Nothing

-- | A whole GRIN program.
data GrinProgram = GrinProgram
  { grinConstructors :: ![GrinConstructorDecl],
    grinPrimitives :: ![(GrinVar, Int)],
    grinForeignCalls :: ![GrinForeignCall],
    grinGlobals :: ![GrinGlobal],
    grinFunctions :: ![GrinFunction],
    -- | The functions of other units that the program calls directly. See
    -- 'GrinExternFunction'.
    grinExternFunctions :: ![GrinExternFunction],
    -- | The functions of the program that another unit can call directly.
    -- Each one is the entry of a public value, and its name comes from the
    -- type of that value. The importing unit calls it as an extern
    -- function.
    grinExportedFunctions :: ![FunctionName],
    -- | The source location of the functions and the constructors, by the
    -- name of the function or the tag of the constructor. A function has
    -- the location of the top-level value that it comes from. The info
    -- table map of the runtime uses these locations. The text format of
    -- GRIN does not show them.
    grinSourceLocations :: !(Map.Map Text GrinSourceLocation),
    -- | The index of each constructor of another unit that the program
    -- names in a node. The lowering makes the pointer tag from it. The text
    -- format of GRIN does not show it.
    grinImportedConstructors :: !(Map.Map Text Int)
  }
  deriving (Eq, Show, Read)

-- | The program with no declarations.
emptyGrinProgram :: GrinProgram
emptyGrinProgram =
  GrinProgram
    { grinConstructors = [],
      grinPrimitives = [],
      grinExternFunctions = [],
      grinExportedFunctions = [],
      grinSourceLocations = Map.empty,
      grinImportedConstructors = Map.empty,
      grinForeignCalls = [],
      grinGlobals = [],
      grinFunctions = []
    }

-- | A location in a source file. The file is the path below the source
-- directory. Lines and columns start at one.
data GrinSourceLocation = GrinSourceLocation
  { grinLocationFile :: !Text,
    grinLocationStartLine :: !Int,
    grinLocationStartColumn :: !Int,
    grinLocationEndLine :: !Int,
    grinLocationEndColumn :: !Int
  }
  deriving (Eq, Ord, Show, Read)

-- | Whether another unit can name a definition. GRIN inherits this from the
-- export visibility of the System FC declaration it was lowered from, so
-- that reachability is well defined: the public globals are the roots of the
-- program, and anything they do not reach is dead.
--
-- A whole-program build demotes every declaration but the entry to
-- 'GrinPrivate' before lowering, which is what makes the same sweep serve a
-- whole-program build and a separate build of one module alike.
data GrinVis
  = GrinPub
  | GrinPrivate
  deriving (Eq, Ord, Show, Read)

-- | One constructor of the program: the runtime layout of each of its
-- logical fields, its index in its data declaration, and whether another
-- unit can name it.
--
-- A constructor is part of the interface of the module that declares it. Its
-- info table is named wherever a value of it is built or matched, and a
-- nullary one has a shared static object that stands for the single value it
-- has, so a public constructor is a root of reachability even when no value
-- of the declaring module mentions it.
data GrinConstructorDecl = GrinConstructorDecl
  { grinConstructorName :: !Text,
    grinConstructorLayouts :: ![[GrinRep]],
    -- | The position of the constructor in its data declaration, from zero.
    -- See 'GrinDataAlt'.
    grinConstructorIndex :: !Int,
    grinConstructorVis :: !GrinVis
  }
  deriving (Eq, Show, Read)

-- | A public constructor. See 'pubGlobal'.
pubConstructor :: Text -> Int -> [[GrinRep]] -> GrinConstructorDecl
pubConstructor name index layouts = GrinConstructorDecl name layouts index GrinPub

-- | One static object of the global table.
--
-- Only a global carries visibility. Every public value gets one — a
-- declaration goes without only when it is a private function or a
-- constructor of one field or more — so the public globals name every entry
-- another unit can take into this one. A function is reached from the tag of
-- the node that names it, or by a direct call. Only the entry of a public
-- value can get a direct call from another unit: see
-- 'grinExportedFunctions'.
data GrinGlobal = GrinGlobal
  { grinGlobalName :: !Text,
    grinGlobalNode :: !GrinNode,
    grinGlobalVis :: !GrinVis
  }
  deriving (Eq, Show, Read)

-- | A public global. Programs written by hand, in tests and in the runtime
-- support, are whole and their globals are the roots, so this is what they
-- want; code that lowers a declaration reads the visibility of that
-- declaration instead.
pubGlobal :: Text -> GrinNode -> GrinGlobal
pubGlobal name node = GrinGlobal name node GrinPub

-- | The globals that reachability starts from: the ones another unit can name.
grinGlobalRoots :: GrinProgram -> [Text]
grinGlobalRoots program =
  [grinGlobalName global | global <- grinGlobals program, grinGlobalVis global == GrinPub]

-- | The constructors that reachability starts from.
grinConstructorRoots :: GrinProgram -> [Text]
grinConstructorRoots program =
  [ grinConstructorName constructor
  | constructor <- grinConstructors program,
    grinConstructorVis constructor == GrinPub
  ]

-- | A function of another unit that the program calls directly: the entry
-- of a public value, which that unit exports. The parameters are the flat
-- runtime values of the call. The global is the public value itself. A call
-- of the function keeps the global alive, because the collector reaches
-- the static references of the function through it.
data GrinExternFunction = GrinExternFunction
  { grinExternName :: !FunctionName,
    grinExternParameters :: ![GrinRep],
    grinExternResultRep :: !GrinResultRep,
    grinExternGlobal :: !Text
  }
  deriving (Eq, Show, Read)

-- | A first-order code definition. Closures and thunks refer to functions by
-- name and carry their environment as node fields.
data GrinFunction = GrinFunction
  { grinFunctionName :: !FunctionName,
    grinFunctionParameters :: ![GrinVar],
    grinFunctionResultRep :: !GrinResultRep,
    grinFunctionBody :: !GrinExpr
  }
  deriving (Eq, Show, Read)

newtype FunctionName = FunctionName
  { unFunctionName :: Text
  }
  deriving (Eq, Ord, Show, Read)

-- | GRIN erases source types but preserves the part of their kinds that
-- determines the runtime ABI.
data GrinVar = GrinVar
  { grinVarName :: !Text,
    grinVarUnique :: !Int,
    grinVarRuntimeRep :: !GrinRep
  }
  deriving (Show, Read)

instance Eq GrinVar where
  left == right =
    grinVarName left == grinVarName right
      && grinVarUnique left == grinVarUnique right

instance Ord GrinVar where
  compare left right =
    compare
      (grinVarName left, grinVarUnique left)
      (grinVarName right, grinVarUnique right)

-- | Strict expressions produce zero or more register values. 'GrinBind' names
-- those values for the following expression. 'GrinConstant' can only forward
-- atomic variables and literals; every dynamic node enters the heap explicitly
-- through 'GrinStore' or 'GrinStoreRec'. In particular, an unboxed tuple is
-- represented by its flattened components, never by a heap node.
data GrinExpr
  = GrinConstant ![GrinValue]
  | GrinBind ![GrinVar] !GrinExpr !GrinExpr
  | GrinStore !GrinNode
  | -- | Reserve nursery words for a batch of small objects.
    -- Return the relocated roots in list order. Do not advance the heap pointer.
    GrinEnsureHeap !GrinValue ![GrinValue]
  | -- | Allocate one object and return its address, then the relocated roots.
    -- The operands give the charged words and the pinned flag.
    -- A nursery allocation advances the heap pointer before this operation returns.
    GrinAllocate !GrinValue !GrinValue ![GrinValue]
  | -- | The safepoint of a store that can be an escape: an update, or a
    -- pointer store into an existing object. Before GC lowering the root
    -- list is empty; afterward it holds the live roots, as the one of
    -- 'GrinEnsureHeap' does, and the expression returns their relocated
    -- values. The store comes next. Its barrier can collect and then runs
    -- the store again from the safepoint. The first value, when GC
    -- lowering knows it, is the top frame of the thread: a promotion runs
    -- the pause walk from it. See "Local heaps" in
    -- docs/multi-threaded-rts-design.md.
    GrinSafepoint !(Maybe GrinValue) ![GrinValue]
  | -- | A node allocation covered by a preceding 'GrinEnsureHeap'.
    GrinStoreUnchecked !GrinNode
  | GrinStoreRec ![(GrinVar, GrinNode)] !GrinExpr
  | -- | A recursive allocation group covered by one preceding
    -- 'GrinEnsureHeap'.
    GrinStoreRecUnchecked ![(GrinVar, GrinNode)] !GrinExpr
  | GrinUpdate !GrinValue !GrinValue
  | -- | Enter a heap pointer until it points to a node in weak-head normal
    -- form. The result remains a heap pointer; evaluation never returns the
    -- fetched node payload directly.
    GrinEval !GrinEvalUpdate !GrinRep !GrinValue
  | -- | CPS-only evaluation. With 'EvalUpdate', the runtime creates an update
    -- frame for each thunk it enters.
    GrinCpsEval !GrinEvalUpdate !GrinRep !GrinValue !GrinValue
  | -- | Read the fields of a node in weak-head normal form. The tag is the
    -- tag of that node. The compiler knows it, and nothing checks it at
    -- runtime. The results are the fields in their order.
    GrinFetch !GrinNodeTag !GrinValue
  | -- | CPS-only WHNF test. Neither the test nor the ready branch requires a heap frame.
    -- Indirections, thunks, and blackholes select the slow branch.
    GrinIfWhnf !GrinValue !GrinExpr !GrinExpr
  | -- | A saturated call to a statically known code entry. The result is
    -- the one this call site expects; see 'GrinResultRep' for when it is
    -- forwarded rather than placed.
    GrinCall !GrinResultRep !FunctionName ![GrinValue]
  | -- | A saturated call to a statically known primitive entry.
    GrinPrimitiveCall !GrinRep !Text ![GrinValue]
  | -- | A CPS-only primitive that may transfer execution to another thread.
    -- The continuation receives the primitive's logical result.
    GrinCpsPrimitiveCall !GrinRep !Text ![GrinValue] !GrinValue
  | -- | Apply one or more logical arguments to a heap pointer whose node is
    -- already in weak-head normal form. Each inner list is one argument
    -- group: the runtime values of one logical argument. A group can be
    -- empty for a zero-width argument such as @State# RealWorld@. The list
    -- of groups is never empty. The function can take fewer or more groups
    -- than the application supplies.
    GrinApply !GrinResultRep !GrinValue ![[GrinValue]]
  | -- | Return the abstract result of an enclosing empty bind without a concrete layout.
    -- Only final uses through @touch#@ can occur between that bind and this return.
    -- After CPS conversion, a forwarding continuation retains those uses as ordinary closure fields.
    GrinForward
  | -- | CPS-only application. Partial applications and saturated
    -- constructors transfer their result to the continuation; saturated
    -- closures enter their code with the continuation as the hidden final
    -- argument.
    GrinCpsApply !GrinResultRep !GrinValue ![[GrinValue]] !GrinValue
  | -- | Invoke an ordinary continuation closure with one logical result.
    -- Unlike 'GrinCpsApply', continuation entries do not themselves receive a
    -- return continuation.
    GrinContinue !GrinValue ![GrinValue]
  | -- | Raise a synchronous exception through the heap-resident continuation
    -- chain. This form exists only after CPS conversion.
    GrinCpsRaise !GrinValue !GrinValue
  | -- | Update a cell that was blackholed by 'GrinCpsEval'. This is separate
    -- from an ordinary explicit heap update so the runtime can enforce the
    -- thunk-update protocol.
    GrinUpdateBlackhole !GrinValue !GrinValue
  | -- | CPS-only return of a new node from a thunk that updates itself. The
    -- function is the entry of the thunk. The values give the place of the
    -- thunk: one value is the update frame, and two values are the thunk
    -- and the continuation of its evaluation. The node replaces the thunk
    -- when the thunk is young and no thread claimed it. Otherwise the
    -- result is a new object, and the runtime updates the thunk.
    GrinCpsUpdate !FunctionName ![GrinValue] !GrinNode
  | -- | Terminate CPS execution with the supplied observable result values.
    GrinHalt ![GrinValue]
  | -- | Terminate the process with an already-unboxed machine status.
    GrinExit !GrinValue
  | -- | Match a value that is already in weak-head normal form. A case
    -- without a default alternative matches each value that gets to it,
    -- so a backend can select its last alternative with no test. A case
    -- that can match no alternative has 'matchFailureAlternative'. A case
    -- without alternatives fails on each value.
    GrinCase !GrinValue !GrinVar ![GrinAlt]
  | GrinThrow !GrinValue
  | GrinCatch !GrinRep !GrinValue !GrinValue ![GrinValue]
  | -- | A saturated call whose operands are already strict primitive values.
    GrinForeignCallExpr !GrinForeignCall ![GrinValue]
  deriving (Eq, Show, Read)

-- | The largest number of argument groups that one 'GrinApply' or
-- 'GrinCpsApply' supplies. The backend generates an apply helper for each
-- shape of groups, and the code of a helper grows with the square of the
-- group count. A longer application is a chain of applications.
grinApplyGroupLimit :: Int
grinApplyGroupLimit = 6

-- | The name that a node of an update frame has in place of a continuation
-- function. The runtime has the code and the info table of the frame.
grinUpdateFrameFunction :: FunctionName
grinUpdateFrameFunction = FunctionName "$update_frame"

-- | What an evaluation does with a thunk that it enters.
data GrinEvalUpdate
  = -- | Write the result of the thunk back into the thunk, so that each
    -- later evaluation of the same thunk gets that result.
    EvalUpdate
  | -- | Enter the thunk without an update frame. Use this mode only where
    -- no other evaluation can get to the same thunk. The heap points-to
    -- analysis finds these evaluations.
    EvalSingleEntry
  | -- | Enter the thunk through the named function, which has one
    -- alternative for each thunk that the evaluation can get. The thunk
    -- writes its result into itself. See 'Aihc.Grin.Enumerate'.
    EvalEnter !FunctionName
  deriving (Eq, Ord, Show, Read)

-- | Atomic operands in the strict language.
data GrinValue
  = GrinVarValue !GrinVar
  | GrinGlobalValue !Text
  | GrinLitValue !GrinLiteral
  deriving (Eq, Ord, Show, Read)

data GrinNode = GrinNode
  { grinNodeTag :: !GrinNodeTag,
    grinNodeFields :: ![GrinValue]
  }
  deriving (Eq, Ord, Show, Read)

data GrinNodeTag
  = -- | A constructor with its remaining logical field count.
    GrinConstructor !Text !Int
  | -- | A function closure with the runtime layout of every remaining logical
    -- argument. Empty layouts are retained because they still count toward
    -- semantic arity even though they carry no runtime values.
    GrinClosure !FunctionName ![[GrinRep]]
  | -- | A suspended computation. Its target function must return exactly
    -- @BoxedRep Lifted@; unlifted computations are always evaluated strictly.
    GrinThunk !FunctionName
  deriving (Eq, Ord, Show, Read)

data GrinAlt = GrinAlt
  { grinAltCon :: !GrinAltCon,
    grinAltBinders :: ![GrinVar],
    grinAltRhs :: !GrinExpr
  }
  deriving (Eq, Show, Read)

-- | The default alternative of a case that can match no alternative. It
-- is a case on the same value without alternatives, so it fails on the
-- value that the case did not match.
matchFailureAlternative :: GrinValue -> GrinVar -> GrinAlt
matchFailureAlternative value binder = GrinAlt GrinDefaultAlt [] (GrinCase value binder [])

-- | Whether an expression is the failure of 'matchFailureAlternative'.
isMatchFailure :: GrinExpr -> Bool
isMatchFailure expression =
  case expression of
    GrinCase _ _ [] -> True
    _ -> False

-- | A data alternative names its constructor and the index of the
-- constructor in its data declaration. Every info table of the constructor
-- holds the same index, so a backend can select an alternative from the
-- index that the object holds. The index is a fact of the declaration, and
-- a module that matches an imported constructor gets it from its imports.
data GrinAltCon
  = GrinDataAlt !Text !Int
  | -- | A function closure or a thunk with this tag. The binders are the
    -- fields that the object holds. A thunk that an evaluation claimed does
    -- not match. The case does not evaluate its scrutinee, so it must have
    -- a default alternative for each other object.
    GrinTagAlt !GrinNodeTag
  | GrinLitAlt !GrinLiteral
  | GrinDefaultAlt
  deriving (Eq, Show, Read)

data GrinLiteral
  = GrinLitInt !GrinRep !Integer
  | GrinLitChar !GrinRep !Char
  | GrinLitAddr !ByteString
  deriving (Eq, Ord, Show, Read)

-- | The function names that are in use, and for each base name the first
-- number that 'claimFunctionName' has not tried yet.
data FunctionNames = FunctionNames
  { functionNamesUsed :: !(Set FunctionName),
    functionNamesNext :: !(Map.Map Text Int)
  }

-- | The names of a program's functions, before any name is claimed.
functionNamesFrom :: Set FunctionName -> FunctionNames
functionNamesFrom used = FunctionNames used Map.empty

-- | Claim the first name that is free, starting from @base@. A name that is
-- in use gets a number, so that no two functions of a program share a name.
--
-- The claimed names stay in use, so every number below the one claimed last
-- for a base is still taken. The search for the next name of that base
-- therefore starts after it. A module that names thousands of functions
-- after one value would otherwise try every number again for each of them.
claimFunctionName :: Text -> FunctionNames -> (FunctionName, FunctionNames)
claimFunctionName base names
  | Set.notMember (FunctionName base) used = (FunctionName base, names {functionNamesUsed = Set.insert (FunctionName base) used})
  | otherwise = search (Map.findWithDefault 2 base (functionNamesNext names))
  where
    used = functionNamesUsed names
    search index
      | Set.member candidate used = search (index + 1)
      | otherwise =
          ( candidate,
            FunctionNames
              { functionNamesUsed = Set.insert candidate used,
                functionNamesNext = Map.insert base (index + 1) (functionNamesNext names)
              }
          )
      where
        candidate = FunctionName (base <> "_" <> T.show (index :: Int))

-- | Every scope that the top-level names of one program come from, in a
-- stable order. The printer gives each of them a number, and it prints a name
-- from a numbered scope without its package and its module.
grinProgramScopes :: GrinProgram -> [GrinScope]
grinProgramScopes program =
  Set.toAscList (Set.fromList (mapMaybe (fmap fst . grinNameScope) names))
  where
    names =
      map grinConstructorName (grinConstructors program)
        <> map grinGlobalName (grinGlobals program)
        <> map grinForeignCallName (grinForeignCalls program)
        <> map grinExternGlobal (grinExternFunctions program)
        <> grinProgramGlobalReferences program
        <> concatMap (grinNodeConstructorTags . grinGlobalNode) (grinGlobals program)
        <> concatMap (grinExprConstructorTags . grinFunctionBody) (grinFunctions program)
        <> map unFunctionName (grinProgramFunctionNames program)

-- | Every function name of a program: the name of each function and each
-- name that a global or a function body refers to.
grinProgramFunctionNames :: GrinProgram -> [FunctionName]
grinProgramFunctionNames program =
  map grinFunctionName (grinFunctions program)
    <> map grinExternName (grinExternFunctions program)
    <> concatMap (grinNodeFunctionNames . grinGlobalNode) (grinGlobals program)
    <> concatMap (grinExprFunctionNames . grinFunctionBody) (grinFunctions program)

-- | Every literal embedded in a program, including node fields and case
-- alternatives. Native backends use this to build static literal pools.
grinProgramLiterals :: GrinProgram -> [GrinLiteral]
grinProgramLiterals program =
  concatMap (valueLiterals . grinNodeFields . grinGlobalNode) (grinGlobals program)
    <> concatMap (exprLiterals . grinFunctionBody) (grinFunctions program)
  where
    exprLiterals = concatMapExprs $ \expression ->
      valueLiterals (exprValues expression)
        <> case expression of
          GrinCase _ _ alternatives -> [literal | GrinLitAlt literal <- map grinAltCon alternatives]
          _ -> []
    valueLiterals values = [literal | GrinLitValue literal <- values]

-- | The values that an expression mentions directly, without the values of
-- the expressions in it.
exprValues :: GrinExpr -> [GrinValue]
exprValues expression =
  case expression of
    GrinConstant values -> values
    GrinStore node -> grinNodeFields node
    GrinStoreUnchecked node -> grinNodeFields node
    GrinEnsureHeap requiredWords roots -> requiredWords : roots
    GrinAllocate requiredWords pinned roots -> requiredWords : pinned : roots
    GrinSafepoint top roots -> maybe roots (: roots) top
    GrinUpdate pointer value -> [pointer, value]
    GrinUpdateBlackhole pointer value -> [pointer, value]
    GrinCpsUpdate _ place node -> place <> grinNodeFields node
    GrinEval _ _ value -> [value]
    GrinCpsEval _ _ value continuation -> [value, continuation]
    GrinFetch _ value -> [value]
    GrinCall _ _ arguments -> arguments
    GrinPrimitiveCall _ _ arguments -> arguments
    GrinCpsPrimitiveCall _ _ arguments continuation -> continuation : arguments
    GrinApply _ function arguments -> function : concat arguments
    GrinCpsApply _ function arguments continuation -> function : continuation : concat arguments
    GrinContinue continuation values -> continuation : values
    GrinCpsRaise exception continuation -> [exception, continuation]
    GrinHalt values -> values
    GrinExit status -> [status]
    GrinThrow exception -> [exception]
    GrinCatch _ action handler state -> action : handler : state
    GrinForeignCallExpr _ arguments -> arguments
    GrinForward -> []
    GrinBind {} -> []
    GrinStoreRec bindings _ -> concatMap (grinNodeFields . snd) bindings
    GrinStoreRecUnchecked bindings _ -> concatMap (grinNodeFields . snd) bindings
    GrinIfWhnf value _ _ -> [value]
    GrinCase scrutinee _ _ -> [scrutinee]

-- | Rewrite the values that an expression mentions directly.
mapExprValues :: (GrinValue -> GrinValue) -> GrinExpr -> GrinExpr
mapExprValues f expression =
  case expression of
    GrinConstant values -> GrinConstant (map f values)
    GrinBind vars valueExpression body -> GrinBind vars valueExpression body
    GrinStore node -> GrinStore (node' node)
    GrinEnsureHeap requiredWords roots -> GrinEnsureHeap (f requiredWords) (map f roots)
    GrinAllocate requiredWords pinned roots -> GrinAllocate (f requiredWords) (f pinned) (map f roots)
    GrinSafepoint top roots -> GrinSafepoint (fmap f top) (map f roots)
    GrinStoreUnchecked node -> GrinStoreUnchecked (node' node)
    GrinStoreRec bindings body -> GrinStoreRec (nodes bindings) body
    GrinStoreRecUnchecked bindings body -> GrinStoreRecUnchecked (nodes bindings) body
    GrinUpdate pointer value -> GrinUpdate (f pointer) (f value)
    GrinEval update runtimeRep value -> GrinEval update runtimeRep (f value)
    GrinCpsEval update runtimeRep value continuation ->
      GrinCpsEval update runtimeRep (f value) (f continuation)
    GrinFetch tag value -> GrinFetch tag (f value)
    GrinCall runtimeRep functionName arguments -> GrinCall runtimeRep functionName (map f arguments)
    GrinPrimitiveCall runtimeRep name arguments -> GrinPrimitiveCall runtimeRep name (map f arguments)
    GrinCpsPrimitiveCall runtimeRep name arguments continuation ->
      GrinCpsPrimitiveCall runtimeRep name (map f arguments) (f continuation)
    GrinApply runtimeRep function arguments -> GrinApply runtimeRep (f function) (map (map f) arguments)
    GrinForward -> GrinForward
    GrinCpsApply runtimeRep function arguments continuation ->
      GrinCpsApply runtimeRep (f function) (map (map f) arguments) (f continuation)
    GrinContinue continuation arguments -> GrinContinue (f continuation) (map f arguments)
    GrinCpsRaise exception continuation -> GrinCpsRaise (f exception) (f continuation)
    GrinUpdateBlackhole pointer value -> GrinUpdateBlackhole (f pointer) (f value)
    GrinCpsUpdate name place node -> GrinCpsUpdate name (map f place) (node' node)
    GrinHalt values -> GrinHalt (map f values)
    GrinExit status -> GrinExit (f status)
    GrinIfWhnf value ready slow -> GrinIfWhnf (f value) ready slow
    GrinCase scrutinee binder alternatives -> GrinCase (f scrutinee) binder alternatives
    GrinThrow exception -> GrinThrow (f exception)
    GrinCatch runtimeRep action handler state ->
      GrinCatch runtimeRep (f action) (f handler) (map f state)
    GrinForeignCallExpr foreignCall arguments -> GrinForeignCallExpr foreignCall (map f arguments)
  where
    node' node = node {grinNodeFields = map f (grinNodeFields node)}
    nodes bindings = [(var, node' node) | (var, node) <- bindings]

-- | The nodes that an expression builds directly, without the nodes of the
-- expressions in it.
exprNodes :: GrinExpr -> [GrinNode]
exprNodes expression =
  case expression of
    GrinStore node -> [node]
    GrinStoreUnchecked node -> [node]
    GrinCpsUpdate _ _ node -> [node]
    GrinStoreRec bindings _ -> map snd bindings
    GrinStoreRecUnchecked bindings _ -> map snd bindings
    _ -> []

-- | The results of a function for an expression and for each expression in
-- it, in the order of the program. The walk gives the later results to each
-- expression, so it copies no list of results.
concatMapExprs :: (GrinExpr -> [a]) -> GrinExpr -> [a]
concatMapExprs f expression = go expression []
  where
    go current rest = f current <> foldr go rest (nestedExprs current)

-- | The expressions that an expression holds directly.
nestedExprs :: GrinExpr -> [GrinExpr]
nestedExprs expression =
  case expression of
    GrinBind _ value body -> [value, body]
    GrinStoreRec _ body -> [body]
    GrinStoreRecUnchecked _ body -> [body]
    GrinIfWhnf _ ready slow -> [ready, slow]
    GrinCase _ _ alternatives -> map grinAltRhs alternatives
    _ -> []

-- | Every explicit global-table reference in one program.
grinProgramGlobalReferences :: GrinProgram -> [Text]
grinProgramGlobalReferences program =
  concatMap (grinNodeGlobalReferences . grinGlobalNode) (grinGlobals program)
    <> concatMap (grinExprGlobalReferences . grinFunctionBody) (grinFunctions program)

-- | Every explicit global-table reference in one expression.
grinExprGlobalReferences :: GrinExpr -> [Text]
grinExprGlobalReferences = concatMapExprs (valuesReferences . exprValues)

-- | Every explicit global-table reference in the fields of one node.
grinNodeGlobalReferences :: GrinNode -> [Text]
grinNodeGlobalReferences = valuesReferences . grinNodeFields

-- | The functions one node names: the entry of a closure or a thunk.
grinNodeFunctionNames :: GrinNode -> [FunctionName]
grinNodeFunctionNames node =
  case grinNodeTag node of
    GrinClosure name _ -> [name]
    GrinThunk name -> [name]
    GrinConstructor {} -> []

-- | The functions one expression names: the target of a call, the entry of
-- every node it builds, and the entry of every tag it matches.
grinExprFunctionNames :: GrinExpr -> [FunctionName]
grinExprFunctionNames = concatMapExprs $ \expression ->
  concatMap grinNodeFunctionNames (exprNodes expression)
    <> case expression of
      GrinCall _ name _ -> [name]
      GrinEval (EvalEnter name) _ _ -> [name]
      GrinCpsEval (EvalEnter name) _ _ _ -> [name]
      GrinCpsUpdate name _ _ -> [name]
      GrinFetch tag _ -> tagNames tag
      GrinCase _ _ alternatives -> concat [tagNames tag | GrinTagAlt tag <- map grinAltCon alternatives]
      _ -> []
  where
    tagNames tag = grinNodeFunctionNames (GrinNode tag [])

-- | Rewrite each node that an expression builds.
mapExprNodes :: (GrinNode -> GrinNode) -> GrinExpr -> GrinExpr
mapExprNodes rewrite = go
  where
    go expression =
      case expression of
        GrinBind vars value body -> GrinBind vars (go value) (go body)
        GrinStore node -> GrinStore (rewrite node)
        GrinStoreRec bindings body -> GrinStoreRec [(var, rewrite node) | (var, node) <- bindings] (go body)
        GrinIfWhnf value ready slow -> GrinIfWhnf value (go ready) (go slow)
        GrinCase scrutinee binder alternatives -> GrinCase scrutinee binder [alternative {grinAltRhs = go (grinAltRhs alternative)} | alternative <- alternatives]
        _ -> expression

-- | The nodes one expression builds: the node of every store, and the
-- nodes of every recursive group.
grinExprNodes :: GrinExpr -> [GrinNode]
grinExprNodes = concatMapExprs exprNodes

-- | The constructors one node names.
grinNodeConstructorTags :: GrinNode -> [Text]
grinNodeConstructorTags node =
  case grinNodeTag node of
    GrinConstructor name _ -> [name]
    _ -> []

-- | The constructors one expression names: the tag of every node it builds
-- or fetches, and the constructor of every alternative it matches.
grinExprConstructorTags :: GrinExpr -> [Text]
grinExprConstructorTags = concatMapExprs $ \expression ->
  concatMap grinNodeConstructorTags (exprNodes expression)
    <> case expression of
      GrinFetch tag _ -> grinNodeConstructorTags (GrinNode tag [])
      GrinCase _ _ alternatives -> [name | GrinDataAlt name _ <- map grinAltCon alternatives]
      _ -> []

valuesReferences :: [GrinValue] -> [Text]
valuesReferences values = [name | GrinGlobalValue name <- values]

-- | Whether a printed variable must carry its number even when that number is
-- zero. A name shaped like an integer or a character would otherwise be read
-- back as a literal: @(0 :: IntRep)@ is the integer zero, not a variable.
grinVarNameNeedsNumber :: Text -> Bool
grinVarNameNeedsNumber name =
  case T.uncons name of
    Nothing -> False
    Just ('\'', _) -> True
    Just (character, rest)
      | character == '+' || character == '-' -> isIntegerShaped rest
      | otherwise -> isIntegerShaped name
  where
    isIntegerShaped digits = not (T.null digits) && T.all isDigit digits

grinValueRuntimeRep :: GrinValue -> GrinRep
grinValueRuntimeRep value =
  case value of
    GrinVarValue var -> grinVarRuntimeRep var
    GrinGlobalValue {} -> liftedGrinRep
    GrinLitValue literal ->
      case literal of
        GrinLitInt runtimeRep _ -> runtimeRep
        GrinLitChar runtimeRep _ -> runtimeRep
        GrinLitAddr {} -> AddrRep

isLiftedRuntimeRep :: GrinRep -> Bool
isLiftedRuntimeRep runtimeRep = runtimeRep == liftedGrinRep

-- | Flatten a source runtime representation into the values carried by GRIN's
-- calling convention. Tuple components compose recursively, and zero-width
-- tuples such as @State# RealWorld@ occupy no runtime slot.
runtimeRepComponents :: GrinRep -> [GrinRep]
runtimeRepComponents runtimeRep =
  case runtimeRep of
    TupleRep fieldReps -> concatMap runtimeRepComponents fieldReps
    SumRep alternatives -> IntRep : sumSlots (sumLayout alternatives)
    _ -> [runtimeRep]

-- | The tag precedes these slots. Alternative indices exclude the tag.
-- Each slot has one representation for all alternatives.
data SumLayout = SumLayout
  { sumSlots :: ![GrinRep],
    sumAlternativeSlots :: ![[Int]]
  }
  deriving (Eq, Show, Read)

-- | Share compatible slots across alternatives. Keep pointer levities separate.
sumLayout :: [GrinRep] -> SumLayout
sumLayout alternatives = SumLayout slots (map positions components)
  where
    components = map (map sumSlotRep . runtimeRepComponents) alternatives
    counts = List.foldl' (MonoidMap.unionWith max) MonoidMap.empty (map Occurrences.count components)
    slots = concat [replicate (getSum count) representation | (representation, count) <- MonoidMap.toList counts]
    offsets = Map.fromListWith (flip (<>)) [(representation, [index]) | (index, representation) <- zip [0 ..] slots]
    positions = snd . mapAccumL select offsets
    select available representation =
      case Map.findWithDefault [] representation available of
        index : rest -> (Map.insert representation rest available, index)
        [] -> error "sum layout has no slot for an alternative component"

-- | Integer values share a machine slot. Other classes remain separate.
sumSlotRep :: GrinRep -> GrinRep
sumSlotRep representation =
  case representation of
    Int8Rep -> IntRep
    Int16Rep -> IntRep
    Int32Rep -> IntRep
    Int64Rep -> IntRep
    WordRep -> IntRep
    Word8Rep -> IntRep
    Word16Rep -> IntRep
    Word32Rep -> IntRep
    Word64Rep -> IntRep
    _ -> representation

-- | Runtime reps carried in one pointer-sized slot.
isPointerRuntimeRep :: GrinRep -> Bool
isPointerRuntimeRep runtimeRep =
  case runtimeRep of
    BoxedRep {} -> True
    _ -> False

data GrinForeignCall = GrinForeignCall
  { grinForeignCallName :: !Text,
    grinForeignCallSymbol :: !Text,
    grinForeignCallTarget :: !GrinForeignTarget,
    grinForeignCallSignature :: !GrinForeignSignature
  }
  deriving (Eq, Show, Read)

-- | Whether the symbol is called, or is static data whose address is the
-- result (@foreign import ccall "&sym"@).
data GrinForeignTarget
  = GrinForeignFunction
  | GrinForeignAddress
  | GrinForeignDynamic
  | GrinForeignUnsafeFunction
  | GrinForeignUnsafeDynamic
  | GrinForeignWrapper !GrinForeignSignature
  | -- | The address of a C function. The signature is the one of the
    -- function, so that a target that declares the function can; the call
    -- itself takes no argument and gives the address.
    GrinForeignFunctionAddress !GrinForeignSignature
  | -- | A C function that the program defines (@foreign export@). No
    -- expression calls it. The name of the call is the public global that
    -- holds the closure the C function applies to its arguments, and the
    -- signature is the one of the C function.
    GrinForeignExport
  deriving (Eq, Show, Read)

data GrinForeignSignature = GrinForeignSignature
  { grinForeignArgumentTypes :: ![GrinForeignType],
    grinForeignResultType :: !GrinForeignType,
    grinForeignEffect :: !GrinForeignEffect
  }
  deriving (Eq, Show, Read)

data GrinForeignEffect
  = GrinForeignPure
  | GrinForeignRealWorld
  deriving (Eq, Show, Read)

-- | The C ABI value of one foreign operand or result.
data GrinForeignType
  = GrinForeignInt
  | GrinForeignInt8
  | GrinForeignInt16
  | GrinForeignInt32
  | GrinForeignInt64
  | GrinForeignWord
  | GrinForeignWord8
  | GrinForeignWord16
  | GrinForeignWord32
  | GrinForeignWord64
  | GrinForeignFloat
  | GrinForeignDouble
  | GrinForeignAddr
  | -- | The address of an unlifted heap object, such as a @ThreadId#@. Only
    -- an argument of an unsafe call can have it.
    GrinForeignHeapObject
  | GrinForeignClosure
  | -- | The result of a C procedure. It binds no GRIN value.
    GrinForeignVoid
  deriving (Eq, Show, Read, Enum, Bounded)

grinForeignOperandReps :: GrinForeignSignature -> [GrinRep]
grinForeignOperandReps signature =
  map foreignTypeRuntimeRep (grinForeignArgumentTypes signature)

grinForeignCallResultReps :: GrinForeignSignature -> [GrinRep]
grinForeignCallResultReps signature =
  runtimeRepComponents (foreignTypeRuntimeRep (grinForeignResultType signature))

foreignTypeRuntimeRep :: GrinForeignType -> GrinRep
foreignTypeRuntimeRep foreignType =
  case foreignType of
    GrinForeignInt -> IntRep
    GrinForeignInt8 -> Int8Rep
    GrinForeignInt16 -> Int16Rep
    GrinForeignInt32 -> Int32Rep
    GrinForeignInt64 -> Int64Rep
    GrinForeignWord -> WordRep
    GrinForeignWord8 -> Word8Rep
    GrinForeignWord16 -> Word16Rep
    GrinForeignWord32 -> Word32Rep
    GrinForeignWord64 -> Word64Rep
    GrinForeignFloat -> FloatRep
    GrinForeignDouble -> DoubleRep
    GrinForeignAddr -> AddrRep
    GrinForeignHeapObject -> BoxedRep Unlifted
    GrinForeignClosure -> liftedGrinRep
    GrinForeignVoid -> TupleRep []

-- | Final uses that leave an abstract result unchanged. No operation here can allocate or transfer control.
forwardedResultUses :: GrinExpr -> Maybe [GrinValue]
forwardedResultUses expr =
  case expr of
    GrinForward -> Just []
    GrinBind [] (GrinPrimitiveCall (TupleRep []) "touch#" [owner]) body ->
      (owner :) <$> forwardedResultUses body
    _ -> Nothing

-- * Evaluation

-- The fields of the types are strict. Thus only the lists need a walk.

instance NFData FunctionName where
  rnf name = name `seq` ()

instance NFData GrinFunction where
  rnf (GrinFunction _ parameters resultRep body) = rnf parameters `seq` rnf resultRep `seq` rnf body

instance NFData GrinExpr where
  rnf expression =
    case expression of
      GrinConstant values -> rnf values
      GrinBind vars value body -> rnf vars `seq` rnf value `seq` rnf body
      GrinStore node -> rnf node
      GrinEnsureHeap size roots -> rnf size `seq` rnf roots
      GrinAllocate size pinned roots -> rnf size `seq` rnf pinned `seq` rnf roots
      GrinSafepoint frame roots -> rnf frame `seq` rnf roots
      GrinStoreUnchecked node -> rnf node
      GrinStoreRec bindings body -> rnf bindings `seq` rnf body
      GrinStoreRecUnchecked bindings body -> rnf bindings `seq` rnf body
      GrinUpdate pointer value -> rnf pointer `seq` rnf value
      GrinEval _ runtimeRep value -> rnf runtimeRep `seq` rnf value
      GrinCpsEval _ runtimeRep value continuation -> rnf runtimeRep `seq` rnf value `seq` rnf continuation
      GrinFetch tag pointer -> rnf tag `seq` rnf pointer
      GrinIfWhnf value ready slow -> rnf value `seq` rnf ready `seq` rnf slow
      GrinCall resultRep _ arguments -> rnf resultRep `seq` rnf arguments
      GrinPrimitiveCall runtimeRep _ arguments -> rnf runtimeRep `seq` rnf arguments
      GrinCpsPrimitiveCall runtimeRep _ arguments continuation -> rnf runtimeRep `seq` rnf arguments `seq` rnf continuation
      GrinApply resultRep function groups -> rnf resultRep `seq` rnf function `seq` rnf groups
      GrinForward -> ()
      GrinCpsApply resultRep function groups continuation -> rnf resultRep `seq` rnf function `seq` rnf groups `seq` rnf continuation
      GrinContinue continuation values -> rnf continuation `seq` rnf values
      GrinCpsRaise continuation exception -> rnf continuation `seq` rnf exception
      GrinUpdateBlackhole pointer value -> rnf pointer `seq` rnf value
      GrinCpsUpdate _ place node -> rnf place `seq` rnf node
      GrinHalt values -> rnf values
      GrinExit status -> rnf status
      GrinCase scrutinee binder alternatives -> rnf scrutinee `seq` rnf binder `seq` rnf alternatives
      GrinThrow exception -> rnf exception
      GrinCatch runtimeRep action handler values -> rnf runtimeRep `seq` rnf action `seq` rnf handler `seq` rnf values
      GrinForeignCallExpr call arguments -> rnf (grinForeignCallTarget call) `seq` rnf (grinForeignCallSignature call) `seq` rnf arguments

instance NFData GrinForeignTarget where
  rnf target =
    case target of
      GrinForeignWrapper signature -> rnf signature
      GrinForeignFunctionAddress signature -> rnf signature
      _ -> ()

instance NFData GrinAlt where
  rnf (GrinAlt con binders rhs) = rnf con `seq` rnf binders `seq` rnf rhs

instance NFData GrinAltCon where
  rnf con =
    case con of
      GrinDataAlt {} -> ()
      GrinTagAlt tag -> rnf tag
      GrinLitAlt literal -> rnf literal
      GrinDefaultAlt -> ()

instance NFData GrinNode where
  rnf (GrinNode tag fields) = rnf tag `seq` rnf fields

instance NFData GrinNodeTag where
  rnf tag =
    case tag of
      GrinConstructor {} -> ()
      GrinClosure _ layouts -> rnf layouts
      GrinThunk {} -> ()

instance NFData GrinValue where
  rnf value =
    case value of
      GrinVarValue var -> rnf var
      GrinGlobalValue {} -> ()
      GrinLitValue literal -> rnf literal

instance NFData GrinVar where
  rnf var = rnf (grinVarRuntimeRep var)

instance NFData GrinLiteral where
  rnf literal =
    case literal of
      GrinLitInt runtimeRep _ -> rnf runtimeRep
      GrinLitChar runtimeRep _ -> rnf runtimeRep
      GrinLitAddr {} -> ()

instance NFData GrinResultRep where
  rnf resultRep =
    case resultRep of
      ResultRep runtimeRep -> rnf runtimeRep
      ResultForwarded -> ()

instance NFData GrinRep where
  rnf runtimeRep =
    case runtimeRep of
      SumRep alternatives -> rnf alternatives
      TupleRep components -> rnf components
      _ -> ()

instance NFData GrinForeignSignature where
  rnf (GrinForeignSignature arguments _ _) = rnf arguments

instance NFData GrinForeignType where
  rnf foreignType = foreignType `seq` ()
