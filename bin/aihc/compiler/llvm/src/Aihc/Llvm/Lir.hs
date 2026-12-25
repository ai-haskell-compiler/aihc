{-# LANGUAGE OverloadedStrings #-}

-- | Compile Lir modules to textual LLVM IR.
--
-- The @aihc@ convention is @tailcc@, and every @tailcall@ is a @musttail@
-- call followed by @ret@, so LLVM verifies that the stack does not grow.
-- A call that is not a tail call and passes stack arguments goes to an
-- @aihc@ function through a shim. See 'renderCallShim'.
-- Block parameters become @phi@ instructions. Every edge with arguments
-- goes through its own block, so a target reached twice from one
-- predecessor still has one @phi@ entry per edge. The operations that trap
-- check their operands and branch to a block that reports the message.
-- An edge to a cold Lir block or to a trap block carries branch weights
-- that make it unlikely, and the trap calls are cold calls. No function
-- unwinds: an exception is a tail call to the runtime, so every function
-- is @nounwind@.
-- An access to an address in a region carries type-based alias metadata,
-- so LLVM moves a stack load past a heap store. See 'regionMetadata'.
module Aihc.Llvm.Lir
  ( LlvmLirError (..),
    CodeGoal (..),
    compileLirModule,
    compileLirModuleFor,
  )
where

import Aihc.Lir.Convert (integerConversionBounds)
import Aihc.Lir.Division (lowerWideDivision)
import Aihc.Lir.Inline (prepareCheckedModule)
import Aihc.Lir.Lint (LintError)
import Aihc.Lir.Resolve (resolvedSwitchCaseValue, unresolvedConstant)
import Aihc.Lir.Syntax
import Control.Monad (forM, forM_, unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, get, modify', put, runStateT)
import Data.Bits ((.&.))
import Data.ByteString qualified as BS
import Data.Char (ord)
import Data.Either (fromRight)
import Data.List (partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Data.Word (Word8)
import GHC.Float (castDoubleToWord64, double2Float, float2Double)
import Numeric (showHex)
import System.Info qualified as System

-- | The LLVM backend targets 64-bit machines, so a word-scaled address
-- offset counts eight bytes.
wordBytes :: Integer
wordBytes = 8

data LlvmLirError
  = LlvmLirLintErrors ![LintError]
  | LlvmLirUnsupported !Text
  deriving (Eq, Show)

-- | What the LLVM optimizer must make the code of a module: fast or small.
--
-- Clang puts @optsize@ or @minsize@ on each function of a C source at
-- @-Os@ or @-Oz@. Clang does not add these attributes to an IR input.
-- Most size decisions of LLVM read the attributes and not the level. The
-- LTO pipeline also has no size level. Thus the IR must state the goal.
-- 'SmallCode' gives each function @optsize@, as Clang does at @-Os@.
-- It does not give @minsize@. With @minsize@, the MicroHs text was 33%
-- smaller than with @optsize@, but the program used 92% more cycles.
data CodeGoal
  = FastCode
  | SmallCode
  deriving (Eq, Show)

-- | Lint the module as written and as this backend receives it, then render
-- it with code that is fast.
compileLirModule :: Module -> Either LlvmLirError Text
compileLirModule = compileLirModuleFor FastCode

-- | Lint the module as written and as this backend receives it, then render
-- it for the code goal.
compileLirModuleFor :: CodeGoal -> Module -> Either LlvmLirError Text
compileLirModuleFor goal lirModule =
  case prepared of
    Right _ | symbol : _ <- [dataName dataItem | ItemData dataItem <- items, dataTag dataItem /= 0] -> Left (LlvmLirUnsupported ("the tag of the data item " <> unSymbol symbol))
    Right _ -> do
      (functions, ModuleState traps shims metadata) <- runStateT (mapM (compileFunction ctx) [function | ItemFunction function <- items]) (ModuleState Map.empty Map.empty Map.empty)
      pure
        ( T.unlines
            ( preamble externSymbols
                <> concatMap declareExtern [external | ItemExternFunction external <- items]
                <> [renderSymbol symbol <> " = external global i8" | ItemExternData symbol <- items]
                <> [renderSymbol (globalName global) <> " = internal global " <> renderType (globalType global) <> " " <> zeroValue (globalType global) | ItemGlobal global <- items]
                <> concatMap renderData [dataItem | ItemData dataItem <- items]
                <> renderInfoSources [symbol | ItemInfoSources symbol <- items]
                <> [ "@" <> quote (trapMessageName index) <> " = private constant [" <> tshow (BS.length bytes) <> " x i8] c\"" <> escapeBytes bytes <> "\""
                   | (message, index) <- Map.toAscList traps,
                     let bytes = Text.encodeUtf8 (message <> "\n")
                   ]
                <> [""]
                <> concat functions
                <> concatMap (uncurry renderCallShim) (Map.toAscList shims)
                <> attributeGroups goal
                <> ["!" <> tshow index <> " = " <> body | (body, index) <- sortOn snd (Map.toList metadata)]
            )
        )
    Left errors -> Left (LlvmLirLintErrors errors)
  where
    prepared = prepareCheckedModule wordBytes lirModule
    Module items = fromRight (Module []) prepared
    externSymbols = [externFunctionName external | ItemExternFunction external <- items]
    ctx =
      Ctx
        { ctxSignatures =
            Map.fromList
              ( [(functionName function, functionSignature function) | ItemFunction function <- items]
                  <> [(externFunctionName external, externFunctionSignature external) | ItemExternFunction external <- items]
              ),
          ctxGlobals = Map.fromList [(globalName global, globalType global) | ItemGlobal global <- items],
          ctxInvariantCode = Set.empty
        }

-- | The module-level facts the functions need.
data Ctx = Ctx
  { ctxSignatures :: !(Map Symbol Signature),
    ctxGlobals :: !(Map Symbol Type),
    -- | The callees of the current function that need no comparison with
    -- null. See 'invariantCode'.
    ctxInvariantCode :: !(Set Var)
  }

-- | The declarations that every module needs. The trap blocks call @write@
-- and @_exit@. A module can also import these functions as externs, and
-- LLVM rejects a second declaration of a symbol. Thus the preamble does not
-- declare a trap function that the module imports.
preamble :: [Symbol] -> [Text]
preamble externSymbols =
  ["; Lir module compiled by Aihc.Llvm.Lir."]
    <> [ declaration
       | (symbol, declaration) <- trapFunctionDeclarations,
         Symbol symbol `notElem` externSymbols
       ]
    <> map
      (<> " " <> functionAttributes)
      ( [ "declare float @llvm.fabs.f32(float)",
          "declare double @llvm.fabs.f64(double)",
          "declare float @llvm.sqrt.f32(float)",
          "declare double @llvm.sqrt.f64(double)",
          "declare float @llvm.fma.f32(float, float, float)",
          "declare double @llvm.fma.f64(double, double, double)"
        ]
          <> concat
            [ [ "declare {" <> ty <> ", i1} @llvm.uadd.with.overflow." <> ty <> "(" <> ty <> ", " <> ty <> ")",
                "declare {" <> ty <> ", i1} @llvm.usub.with.overflow." <> ty <> "(" <> ty <> ", " <> ty <> ")",
                -- The second argument states whether a zero operand is undefined.
                -- Lir defines it as the width, so it is always false.
                "declare " <> ty <> " @llvm.ctlz." <> ty <> "(" <> ty <> ", i1)",
                "declare " <> ty <> " @llvm.cttz." <> ty <> "(" <> ty <> ", i1)",
                "declare " <> ty <> " @llvm.ctpop." <> ty <> "(" <> ty <> ")"
              ]
            | ty <- ["i8", "i16", "i32", "i64"]
            ]
          <> ["declare " <> ty <> " @llvm." <> op <> "." <> ty <> "(" <> ty <> ", " <> ty <> ", " <> ty <> ")" | ty <- ["i1", "i8", "i16", "i32", "i64"], op <- ["fshl", "fshr"]]
      )
    <> bitScatterHelpers

-- | The C functions that the trap blocks call, with their declarations.
trapFunctionDeclarations :: [(Text, Text)]
trapFunctionDeclarations =
  [ ("write", "declare i64 @write(i32, ptr, i64) " <> functionAttributes),
    ("_exit", "declare void @_exit(i32) noreturn " <> functionAttributes)
  ]

-- | The parallel bit deposit and extract of 64-bit values as loops over
-- the set bits of the mask, since LLVM has no portable intrinsic for them.
-- The deposit walks the mask from its lowest set bit and takes the source
-- bits from the low end. The extract walks the mask from its highest set
-- bit and shifts each source bit into the result from the low end.
bitScatterHelpers :: [Text]
bitScatterHelpers =
  [ "define internal i64 @aihc_lir_pdep64(i64 %a, i64 %b) " <> functionAttributes <> " {",
    "entry:",
    "  br label %loop",
    "loop:",
    "  %source = phi i64 [ %a, %entry ], [ %shifted, %body ]",
    "  %mask = phi i64 [ %b, %entry ], [ %rest, %body ]",
    "  %result = phi i64 [ 0, %entry ], [ %next, %body ]",
    "  %done = icmp eq i64 %mask, 0",
    "  br i1 %done, label %exit, label %body",
    "body:",
    "  %negated = sub i64 0, %mask",
    "  %lowest = and i64 %mask, %negated",
    "  %rest = xor i64 %mask, %lowest",
    "  %bit = and i64 %source, 1",
    "  %keep = sub i64 0, %bit",
    "  %placed = and i64 %lowest, %keep",
    "  %next = or i64 %result, %placed",
    "  %shifted = lshr i64 %source, 1",
    "  br label %loop",
    "exit:",
    "  ret i64 %result",
    "}",
    "define internal i64 @aihc_lir_pext64(i64 %a, i64 %b) " <> functionAttributes <> " {",
    "entry:",
    "  br label %loop",
    "loop:",
    "  %source = phi i64 [ %a, %entry ], [ %shifted, %body ]",
    "  %mask = phi i64 [ %b, %entry ], [ %rest, %body ]",
    "  %result = phi i64 [ 0, %entry ], [ %next, %body ]",
    "  %done = icmp eq i64 %mask, 0",
    "  br i1 %done, label %exit, label %body",
    "body:",
    "  %leading = call i64 @llvm.ctlz.i64(i64 %mask, i1 false)",
    "  %aligned_mask = shl i64 %mask, %leading",
    "  %aligned_source = shl i64 %source, %leading",
    "  %grown = shl i64 %result, 1",
    "  %top = lshr i64 %aligned_source, 63",
    "  %next = or i64 %grown, %top",
    "  %rest = shl i64 %aligned_mask, 1",
    "  %shifted = shl i64 %aligned_source, 1",
    "  br label %loop",
    "exit:",
    "  ret i64 %result",
    "}"
  ]

declareExtern :: ExternFunction -> [Text]
declareExtern external =
  [ "declare "
      <> renderConvention (signatureConvention signature)
      <> renderResults (signatureResults signature)
      <> " "
      <> renderSymbol (externFunctionName external)
      <> "("
      <> T.intercalate ", " (map renderType (signatureParameters signature))
      <> ") "
      <> functionAttributes
  ]
  where
    signature = externFunctionSignature external

-- | The name of the constant that holds one trap message.
--
-- The name must not start with @.L@. An assembler keeps such a name as a
-- temporary label, which only its own object can use. The LTO link of an
-- @-O2@ build can generate the code of the program in parallel partitions,
-- and a partition then refers to a constant in another partition by its
-- name. Without partitions, LLVM still writes a private value with a
-- temporary label, so the name does not go into the symbol table.
trapMessageName :: Int -> Text
trapMessageName index = "aihc_lir_trap_" <> tshow index

-- | The attribute groups of the module. Every function definition and
-- declaration carries 'functionAttributes', and the trap blocks call
-- @write@ and @_exit@ through 'coldCallAttributes'.
attributeGroups :: CodeGoal -> [Text]
attributeGroups goal =
  [ "attributes " <> functionAttributes <> " = { " <> T.unwords ("nounwind" : goalAttributes) <> " }",
    "attributes " <> coldCallAttributes <> " = { cold }"
  ]
  where
    goalAttributes =
      case goal of
        FastCode -> []
        SmallCode -> ["optsize"]

-- | The attribute group of every function. The program never unwinds
-- through a frame: an exception is a tail call to @aihc_raise@, and the
-- C functions the module calls do not throw.
functionAttributes :: Text
functionAttributes = "#0"

-- | The attribute group of a call in a trap block.
coldCallAttributes :: Text
coldCallAttributes = "#1"

-- | The type-based alias metadata of an access in a region: the suffix
-- of the instruction, or nothing for an access in no region. The heap and
-- the stack are two scalar types under one root, so LLVM treats an access
-- to one as no alias of an access to the other, and an access without a
-- tag as a possible alias of both. The root differs from the root Clang
-- gives C code, so a C access may alias either region.
regionMetadata :: Address -> M Text
regionMetadata address =
  case addressRegion address of
    AnyRegion -> pure ""
    region -> do
      root <- metadataNode "!{!\"aihc memory\"}"
      scalar <- metadataNode ("!{!\"aihc " <> regionName region <> "\", " <> root <> ", i64 0}")
      tag <- metadataNode ("!{" <> scalar <> ", " <> scalar <> ", i64 0}")
      pure (", !tbaa " <> tag)

-- | The weight of a likely edge against the weight one of an unlikely edge.
-- The ratio is the one Clang gives @__builtin_expect@.
likelyWeight :: Integer
likelyWeight = 2000

-- Data

renderData :: DataItem -> [Text]
renderData dataItem =
  [ renderSymbol (dataName dataItem)
      <> " = "
      <> (if dataLinkage dataItem == Export then "" else "internal ")
      <> (if dataMutable dataItem then "global " else "constant ")
      <> "<{ "
      <> T.intercalate ", " (map fst fields)
      <> " }> <{ "
      <> T.intercalate ", " (map (\(ty, value) -> ty <> " " <> value) fields)
      <> " }>, align "
      <> tshow (dataAlignment dataItem)
  ]
  where
    fields = map renderField (dataFields dataItem)
    renderField field =
      case field of
        DataIntConstant _ constant -> unresolvedConstant constant
        DataInt I1 value -> ("i8", tshow (value .&. 1))
        DataInt ty value -> (renderType ty, renderInteger ty value)
        DataFloat ty value -> (renderType ty, renderFloat ty value)
        DataSymbol target 0 -> ("ptr", renderSymbol target)
        DataSymbol target addend -> ("ptr", "getelementptr (i8, ptr " <> renderSymbol target <> ", i64 " <> tshow addend <> ")")
        DataNull -> ("ptr", "null")
        DataWordConstant constant -> unresolvedConstant constant
        DataWord value -> ("i64", tshow value)
        DataCode Nothing -> ("ptr", "null")
        DataCode (Just target) -> ("ptr", renderSymbol target)
        DataBytes bytes -> ("[" <> tshow (BS.length bytes) <> " x i8]", "c\"" <> escapeBytes bytes <> "\"")
        DataZero count -> ("[" <> tshow count <> " x i8]", "zeroinitializer")

-- | The address of the table of info table sources of a unit, in the
-- registry section. See 'InfoSourcesSection' of the native backends. The
-- @llvm.used@ list keeps each entry, because no code names it. The target
-- of this backend is the host, so the host decides the section name.
renderInfoSources :: [Symbol] -> [Text]
renderInfoSources [] = []
renderInfoSources symbols =
  [ entry index <> " = internal constant ptr " <> renderSymbol symbol <> ", section \"" <> sectionName <> "\", align 8"
  | (index, symbol) <- zip [0 :: Int ..] symbols
  ]
    <> [ "@llvm.used = appending global ["
           <> tshow (length symbols)
           <> " x ptr] ["
           <> T.intercalate ", " ["ptr " <> entry index | index <- [0 .. length symbols - 1]]
           <> "], section \"llvm.metadata\""
       ]
  where
    entry index = "@aihc_info_sources_entry_" <> tshow index
    sectionName
      | System.os == "darwin" = "__DATA,__aihc_info_src,regular,no_dead_strip"
      | otherwise = "aihc_info_sources"

escapeBytes :: BS.ByteString -> Text
escapeBytes = T.concat . map escapeByte . BS.unpack
  where
    escapeByte :: Word8 -> Text
    escapeByte byte
      | byte >= 0x20 && byte < 0x7f && byte /= 0x22 && byte /= 0x5c = T.singleton (toEnum (fromIntegral byte))
      | otherwise = "\\" <> hexByte byte

hexByte :: Word8 -> Text
hexByte byte = T.pack (pad (showHex byte ""))
  where
    pad [digit] = ['0', digit]
    pad digits = map toUpperHex digits
    toUpperHex character = if character >= 'a' && character <= 'f' then toEnum (ord character - 32) else character

-- Names

-- | Every symbol and value is quoted, so any Lir name is a valid LLVM name.
quote :: Text -> Text
quote name = "\"" <> T.concatMap escape name <> "\""
  where
    escape character
      | character == '"' = "\\22"
      | character == '\\' = "\\5C"
      | character < ' ' || character > '~' = T.concat (map (("\\" <>) . hexByte) (BS.unpack (Text.encodeUtf8 (T.singleton character))))
      | otherwise = T.singleton character

renderSymbol :: Symbol -> Text
renderSymbol symbol = "@" <> quote (unSymbol symbol)

renderVar :: Var -> Text
renderVar var = "%" <> quote ("v." <> unVar var)

blockName :: Label -> Text
blockName label = quote ("b." <> unLabel label)

-- Types

renderType :: Type -> Text
renderType ty =
  case ty of
    I1 -> "i1"
    I8 -> "i8"
    I16 -> "i16"
    I32 -> "i32"
    I64 -> "i64"
    F32 -> "float"
    F64 -> "double"
    Ptr -> "ptr"
    Code -> "ptr"

-- | The LLVM name of a memory order. LLVM calls a relaxed order monotonic.
llvmOrder :: MemoryOrder -> Text
llvmOrder order =
  case order of
    Relaxed -> "monotonic"
    Acquire -> "acquire"
    Release -> "release"
    AcqRel -> "acq_rel"
    SeqCst -> "seq_cst"

-- | The order of a compare and swap that does not store. LLVM does not
-- accept a release part in this order.
failureOrder :: MemoryOrder -> MemoryOrder
failureOrder order =
  case order of
    Release -> Relaxed
    AcqRel -> Acquire
    _ -> order

renderResults :: [Type] -> Text
renderResults types =
  case types of
    [] -> "void"
    [ty] -> renderType ty
    _ -> "{" <> T.intercalate ", " (map renderType types) <> "}"

renderConvention :: CallingConvention -> Text
renderConvention convention =
  case convention of
    AihcConvention -> "tailcc "
    CConvention -> ""

zeroValue :: Type -> Text
zeroValue ty
  | isFloatType ty = "0.0"
  | ty `elem` [Ptr, Code] = "null"
  | otherwise = "0"

-- | An integer literal in the signed range of its type.
renderInteger :: Type -> Integer -> Text
renderInteger ty value
  | ty == I1 = if value .&. 1 == 1 then "true" else "false"
  | wrapped >= 2 ^ (bits - 1) = tshow (wrapped - 2 ^ bits)
  | otherwise = tshow wrapped
  where
    bits = typeBits ty
    wrapped = value `mod` (2 ^ bits)

-- | A float literal as the hexadecimal double pattern LLVM accepts for both
-- widths.
renderFloat :: Type -> Double -> Text
renderFloat ty value = "0x" <> T.pack (pad (showHex (castDoubleToWord64 (if ty == F32 then float2Double (double2Float value) else value)) ""))
  where
    pad digits = replicate (16 - length digits) '0' <> map toUpperHex digits
    toUpperHex character = if character >= 'a' && character <= 'f' then toEnum (ord character - 32) else character

renderOperand :: Type -> Operand -> Text
renderOperand ty operand =
  case operand of
    OperandVar var -> renderVar var
    OperandLiteral literal ->
      case literal of
        LitInt value
          | isFloatType ty -> renderFloat ty (fromInteger value)
          | otherwise -> renderInteger ty value
        LitFloat value -> renderFloat ty value
        LitNull -> "null"
        LitSymbol symbol -> renderSymbol symbol

typed :: Type -> Operand -> Text
typed ty operand = renderType ty <> " " <> renderOperand ty operand

-- Functions

-- | The trap messages of the module, each with its constant index.
type Traps = Map Text Int

-- | The call shims of the module, each with its index. See 'renderCallShim'.
type CallShims = Map Signature Int

-- | The metadata nodes of the module, each with its index. The key is the
-- rendered node.
type Metadata = Map Text Int

data ModuleState = ModuleState !Traps !CallShims !Metadata

data FunctionState = FunctionState
  { stateTraps :: !Traps,
    stateCallShims :: !CallShims,
    stateMetadata :: !Metadata,
    -- | The labels of the cold blocks of the function.
    stateColdLabels :: !(Set Label),
    -- | The trap blocks this function branches to.
    stateFunctionTraps :: !(Map Text Int),
    stateNextTemp :: !Int,
    -- | The finished blocks in reverse order, each as its lines.
    stateBlocksRev :: ![[Text]],
    -- | The lines of the open block in reverse order.
    stateOpenRev :: ![Text],
    -- | The phi entries of every block with parameters: for each edge, the
    -- edge block and the arguments.
    stateEdges :: !(MonoidMap Label [(Text, [Operand])]),
    stateNextEdge :: !Int
  }

type M = StateT FunctionState (Either LlvmLirError)

unsupported :: Text -> M value
unsupported = lift . Left . LlvmLirUnsupported

fresh :: M Text
fresh = do
  state <- get
  put state {stateNextTemp = stateNextTemp state + 1}
  pure ("%t" <> tshow (stateNextTemp state))

emit :: Text -> M ()
emit line = modify' $ \state -> state {stateOpenRev = ("  " <> line) : stateOpenRev state}

-- | Close the open block and open the next one.
beginBlock :: Text -> M ()
beginBlock name = modify' $ \state ->
  state
    { stateBlocksRev = reverse (stateOpenRev state) : stateBlocksRev state,
      stateOpenRev = [name <> ":"]
    }

-- | The block that reports one trap message.
trapBlock :: Text -> M Text
trapBlock message = do
  state <- get
  index <-
    case Map.lookup message (stateTraps state) of
      Just index -> pure index
      Nothing -> do
        let index = Map.size (stateTraps state)
        put state {stateTraps = Map.insert message index (stateTraps state)}
        pure index
  modify' $ \current -> current {stateFunctionTraps = Map.insert message index (stateFunctionTraps current)}
  pure (trapBlockName index)

trapBlockName :: Int -> Text
trapBlockName index = quote ("trap." <> tshow index)

-- | The reference to a metadata node, which the module defines once.
metadataNode :: Text -> M Text
metadataNode body = do
  state <- get
  index <-
    case Map.lookup body (stateMetadata state) of
      Just index -> pure index
      Nothing -> do
        let index = Map.size (stateMetadata state)
        put state {stateMetadata = Map.insert body index (stateMetadata state)}
        pure index
  pure ("!" <> tshow index)

-- | The branch weight metadata of a terminator whose edges are each likely
-- or unlikely, in the order the terminator names them. A terminator whose
-- edges are all alike gets no weights.
branchWeights :: [Bool] -> M Text
branchWeights unlikely
  | and unlikely || not (or unlikely) = pure ""
  | otherwise = do
      node <- metadataNode ("!{!\"branch_weights\", " <> T.intercalate ", " ["i32 " <> tshow (if cold then 1 else likelyWeight) | cold <- unlikely] <> "}")
      pure (", !prof " <> node)

-- | The weights of a two-way branch whose first edge is the unlikely one.
unlikelyFirst :: M Text
unlikelyFirst = branchWeights [True, False]

-- | Whether a jump target is a cold block.
isColdTarget :: Target -> M Bool
isColdTarget target = Set.member (targetLabel target) . stateColdLabels <$> get

-- | The shim that makes a call that is not a tail call to a function of the
-- @aihc@ convention.
callShim :: Signature -> M Text
callShim signature = do
  state <- get
  case Map.lookup signature (stateCallShims state) of
    Just index -> pure (callShimName index)
    Nothing -> do
      let index = Map.size (stateCallShims state)
      put state {stateCallShims = Map.insert signature index (stateCallShims state)}
      pure (callShimName index)

-- | Whether a @tailcc@ call can pass arguments on the stack. The limits are
-- the smallest register counts of the hosts: six integer registers on
-- x86-64 and eight float registers on x86-64 and AArch64. A call below them
-- passes all of its arguments in registers, so the callee removes nothing.
hasStackArguments :: Signature -> Bool
hasStackArguments signature =
  length integers > 6 || length floats > 8
  where
    (floats, integers) = partition isFloatType (signatureParameters signature)

-- | The name of a call shim. As for 'trapMessageName', the name must not
-- start with @.L@, because a partition of the LTO link can call a shim that
-- another partition defines.
callShimName :: Int -> Text
callShimName index = "@" <> quote ("aihc_lir_call_" <> tshow index)

-- | A @tailcc@ callee removes its stack arguments, and the caller then moves
-- the stack pointer back. At -O0, LLVM for AArch64 can put a spill reload
-- between the call and that adjustment, and the reload then reads the wrong
-- stack slot (issue #2254). Thus a call that is not a tail call and passes
-- stack arguments calls this shim. The shim takes the callee as its first
-- argument, does the call, and returns immediately, so no reload can occur
-- there. The shim is @noinline@, so the defect cannot come back after
-- inlining. Remove the shim when the supported LLVM versions are correct.
renderCallShim :: Signature -> Int -> [Text]
renderCallShim signature index =
  [ "define internal " <> results <> " " <> callShimName index <> "(" <> T.intercalate ", " ("ptr %callee" : zipWith typed' (signatureParameters signature) arguments) <> ") noinline " <> functionAttributes <> " {",
    "  " <> (if null (signatureResults signature) then "" else "%result = ") <> "call " <> renderConvention (signatureConvention signature) <> results <> " %callee(" <> T.intercalate ", " (zipWith typed' (signatureParameters signature) arguments) <> ")",
    "  " <> (if null (signatureResults signature) then "ret void" else "ret " <> results <> " %result"),
    "}",
    ""
  ]
  where
    results = renderResults (signatureResults signature)
    arguments = ["%a" <> tshow position | position <- [0 :: Int .. length (signatureParameters signature) - 1]]
    typed' ty argument = renderType ty <> " " <> argument

-- | A jump edge. A target with parameters gets its own block so the phi of
-- the target sees one predecessor per edge.
edgeTo :: MonoidMap Label [(Var, Type)] -> Target -> M Text
edgeTo parameters (Target label arguments)
  | MonoidMap.nullKey label parameters = pure ("%" <> blockName label)
  | otherwise = do
      state <- get
      let name = quote ("e." <> tshow (stateNextEdge state))
      put
        state
          { stateNextEdge = stateNextEdge state + 1,
            stateEdges = MonoidMap.adjust (<> [(name, arguments)]) label (stateEdges state)
          }
      pure ("%" <> name)

compileFunction :: Ctx -> Function -> StateT ModuleState (Either LlvmLirError) [Text]
compileFunction ctx input = do
  let function = lowerWideDivision True input
  ModuleState traps shims metadata <- get
  let initial =
        FunctionState
          { stateTraps = traps,
            stateCallShims = shims,
            stateMetadata = metadata,
            stateColdLabels = Set.fromList [blockLabel block | block <- functionBlocks function, blockCold block],
            stateFunctionTraps = Map.empty,
            stateNextTemp = 0,
            stateBlocksRev = [],
            stateOpenRev = [],
            stateEdges = MonoidMap.empty,
            stateNextEdge = 0
          }
      parameters = MonoidMap.fromList [(blockLabel block, blockParameters block) | block <- functionBlocks function]
  (bodies, final) <- lift (runStateT (mapM (compileBlock ctx {ctxInvariantCode = invariantCode function} function parameters) (functionBlocks function)) initial)
  put (ModuleState (stateTraps final) (stateCallShims final) (stateMetadata final))
  let edges = stateEdges final
      -- The phi instructions of a block are known only after every edge is
      -- compiled, so the blocks are rendered from their bodies here.
      rendered =
        concat
          [ [blockName (blockLabel block) <> ":"]
              <> [ "  " <> renderVar var <> " = phi " <> renderType ty <> " " <> T.intercalate ", " ["[" <> renderOperand ty (arguments !! index) <> ", %" <> edge <> "]" | (edge, arguments) <- MonoidMap.get (blockLabel block) edges]
                 | (index, (var, ty)) <- zip [0 ..] (blockParameters block)
                 ]
              <> body
          | (block, body) <- zip (functionBlocks function) bodies
          ]
      edgeBlocks =
        concat
          [ [edge <> ":", "  br label %" <> blockName label]
          | (label, targets) <- MonoidMap.toList edges,
            (edge, _) <- targets
          ]
      trapBlocks =
        concat
          [ [ trapBlockName index <> ":",
              "  call i64 @write(i32 2, ptr @" <> quote (trapMessageName index) <> ", i64 " <> tshow (BS.length (Text.encodeUtf8 (message <> "\n"))) <> ") " <> coldCallAttributes,
              "  call void @_exit(i32 1) " <> coldCallAttributes,
              "  unreachable"
            ]
          | (message, index) <- Map.toAscList (stateFunctionTraps final)
          ]
  pure
    ( [ "define "
          <> (if functionLinkage function == Export then "" else "internal ")
          <> renderConvention (functionConvention function)
          <> renderResults (functionResults function)
          <> " "
          <> renderSymbol (functionName function)
          <> "("
          <> T.intercalate ", " [renderType ty <> " " <> renderVar var | (var, ty) <- functionParameters function]
          <> ") "
          <> functionAttributes
          <> " {"
      ]
        <> rendered
        <> edgeBlocks
        <> trapBlocks
        <> ["}", ""]
    )

-- | The lines of one block after its phi instructions. An instruction that
-- traps splits the block, so the result is a list of blocks: the first
-- continues the block of the Lir label and the rest are fresh blocks.
compileBlock :: Ctx -> Function -> MonoidMap Label [(Var, Type)] -> Block -> M [Text]
compileBlock ctx function parameters block = do
  modify' $ \state -> state {stateBlocksRev = [], stateOpenRev = []}
  mapM_ (compileInstruction ctx) (blockInstructions block)
  compileTerminator ctx function parameters (blockTerminator block)
  state <- get
  pure (concat (reverse (reverse (stateOpenRev state) : stateBlocksRev state)))

compileTerminator :: Ctx -> Function -> MonoidMap Label [(Var, Type)] -> Terminator -> M ()
compileTerminator ctx function parameters terminator =
  case terminator of
    Jump target -> do
      edge <- edgeTo parameters target
      emit ("br label " <> edge)
    Branch condition whenTrue whenFalse -> do
      trueEdge <- edgeTo parameters whenTrue
      falseEdge <- edgeTo parameters whenFalse
      weights <- branchWeights =<< mapM isColdTarget [whenTrue, whenFalse]
      emit ("br i1 " <> renderOperand I1 condition <> ", label " <> trueEdge <> ", label " <> falseEdge <> weights)
    Switch ty scrutinee cases fallback -> do
      -- A switch without a fallback traps, and the trap is unlikely.
      (fallbackEdge, fallbackCold) <-
        case fallback of
          Just target -> (,) <$> edgeTo parameters target <*> isColdTarget target
          Nothing -> (\name -> ("%" <> name, True)) <$> trapBlock "switch without a matching case"
      edges <- forM cases $ \switchCase -> do
        edge <- edgeTo parameters (switchCaseTarget switchCase)
        pure (renderType ty <> " " <> renderInteger ty (resolvedSwitchCaseValue switchCase) <> ", label " <> edge)
      caseCold <- mapM (isColdTarget . switchCaseTarget) cases
      weights <- branchWeights (fallbackCold : caseCold)
      emit ("switch " <> typed ty scrutinee <> ", label " <> fallbackEdge <> " [" <> T.intercalate " " edges <> "]" <> weights)
    Return values -> returnValues (functionResults function) (zipWith renderOperand (functionResults function) values)
    TailCall symbol arguments ->
      tailCall (renderSymbol symbol) (Map.findWithDefault (Signature [] [] AihcConvention) symbol (ctxSignatures ctx)) arguments
    TailCallIndirect target arguments signature -> do
      guardCallee ctx target
      tailCall (renderOperand Code target) signature arguments
    Trap message -> do
      name <- trapBlock message
      emit ("br label %" <> name)
  where
    tailCall callee signature arguments = do
      let call = renderConvention (signatureConvention signature) <> renderResults (signatureResults signature) <> " " <> callee <> "(" <> T.intercalate ", " (zipWith typed (signatureParameters signature) arguments) <> ")"
          keyword = case signatureConvention signature of
            AihcConvention -> "musttail call "
            CConvention -> "tail call "
      case signatureResults signature of
        [] -> do
          emit (keyword <> call)
          emit "ret void"
        results -> do
          result <- fresh
          emit (result <> " = " <> keyword <> call)
          emit ("ret " <> renderResults results <> " " <> result)
    returnValues types values =
      case (types, values) of
        ([], _) -> emit "ret void"
        ([ty], [value]) -> emit ("ret " <> renderType ty <> " " <> value)
        _ -> do
          aggregate <- buildAggregate types values
          emit ("ret " <> renderResults types <> " " <> aggregate)

-- | Build a struct of several results with @insertvalue@.
buildAggregate :: [Type] -> [Text] -> M Text
buildAggregate types values = go "undef" (zip3 [0 :: Int ..] types values)
  where
    aggregateType = renderResults types
    go current [] = pure current
    go current ((index, ty, value) : rest) = do
      next <- fresh
      emit (next <> " = insertvalue " <> aggregateType <> " " <> current <> ", " <> renderType ty <> " " <> value <> ", " <> tshow index)
      go next rest

-- | Branch to the trap block when a callee is null, and continue in a fresh
-- block. A result of 'invariantCode' needs no comparison.
guardCallee :: Ctx -> Operand -> M ()
guardCallee ctx target = unless known $ do
  trap <- trapBlock "indirect call to a non-function"
  isNull <- fresh
  continue <- fresh
  let continueName = quote ("c" <> T.drop 1 continue)
  emit (isNull <> " = icmp eq ptr " <> renderOperand Code target <> ", null")
  weights <- unlikelyFirst
  emit ("br i1 " <> isNull <> ", label %" <> trap <> ", label %" <> continueName <> weights)
  beginBlock continueName
  where
    known = case target of
      OperandVar var -> Set.member var (ctxInvariantCode ctx)
      _ -> False

-- | Branch to a trap block when a condition holds and continue in a fresh
-- block otherwise.
trapWhen :: Text -> Text -> M ()
trapWhen condition message = do
  trap <- trapBlock message
  continue <- fresh
  let continueName = quote ("c" <> T.drop 1 continue)
  weights <- unlikelyFirst
  emit ("br i1 " <> condition <> ", label %" <> trap <> ", label %" <> continueName <> weights)
  beginBlock continueName

compileInstruction :: Ctx -> Instruction -> M ()
compileInstruction ctx (Instruction results operation) =
  case operation of
    Binary op ty left right -> do
      let a = renderOperand ty left
          b = renderOperand ty right
          llvmType = renderType ty
      case op of
        Add -> single ("add " <> llvmType <> " " <> a <> ", " <> b)
        Sub -> single ("sub " <> llvmType <> " " <> a <> ", " <> b)
        Mul -> single ("mul " <> llvmType <> " " <> a <> ", " <> b)
        And -> single ("and " <> llvmType <> " " <> a <> ", " <> b)
        Or -> single ("or " <> llvmType <> " " <> a <> ", " <> b)
        Xor -> single ("xor " <> llvmType <> " " <> a <> ", " <> b)
        Shl -> shift "shl" ty a b
        ShrS -> shift "ashr" ty a b
        ShrU -> shift "lshr" ty a b
        RotL -> single ("call " <> llvmType <> " @llvm.fshl." <> llvmType <> "(" <> typed ty left <> ", " <> typed ty left <> ", " <> typed ty right <> ")")
        RotR -> single ("call " <> llvmType <> " @llvm.fshr." <> llvmType <> "(" <> typed ty left <> ", " <> typed ty left <> ", " <> typed ty right <> ")")
        DivS -> do
          divisionChecks ty a b
          overflowCheck ty a b
          single ("sdiv " <> llvmType <> " " <> a <> ", " <> b)
        DivU -> do
          divisionChecks ty a b
          single ("udiv " <> llvmType <> " " <> a <> ", " <> b)
        RemS -> do
          divisionChecks ty a b
          -- The remainder of the minimum value by minus one is zero, which
          -- LLVM leaves undefined; divide by one instead in that case.
          isMinusOne <- fresh
          divisor <- fresh
          emit (isMinusOne <> " = icmp eq " <> llvmType <> " " <> b <> ", -1")
          emit (divisor <> " = select i1 " <> isMinusOne <> ", " <> llvmType <> " 1, " <> llvmType <> " " <> b)
          single ("srem " <> llvmType <> " " <> a <> ", " <> divisor)
        RemU -> do
          divisionChecks ty a b
          single ("urem " <> llvmType <> " " <> a <> ", " <> b)
        Pdep -> bitScatter "@aihc_lir_pdep64" ty a b
        Pext -> bitScatter "@aihc_lir_pext64" ty a b
    Unary op ty value ->
      case op of
        Clz -> single ("call " <> renderType ty <> " @llvm.ctlz." <> renderType ty <> "(" <> typed ty value <> ", i1 false)")
        Ctz -> single ("call " <> renderType ty <> " @llvm.cttz." <> renderType ty <> "(" <> typed ty value <> ", i1 false)")
        Popcount -> single ("call " <> renderType ty <> " @llvm.ctpop." <> renderType ty <> "(" <> typed ty value <> ")")
    Wide op ty left right -> do
      let a = renderOperand ty left
          b = renderOperand ty right
      case op of
        MulWideU -> wideMultiply "zext" ty a b
        MulWideS -> wideMultiply "sext" ty a b
        AddCarry -> overflowIntrinsic "uadd" ty a b
        SubBorrow -> overflowIntrinsic "usub" ty a b
    QuotRemWide _ high low divisor ->
      case results of
        [quotient, remainder] -> do
          h <- fresh
          l <- fresh
          d <- fresh
          shifted <- fresh
          numerator <- fresh
          q <- fresh
          productValue <- fresh
          r <- fresh
          emit (h <> " = zext i64 " <> renderOperand I64 high <> " to i128")
          emit (l <> " = zext i64 " <> renderOperand I64 low <> " to i128")
          emit (d <> " = zext i64 " <> renderOperand I64 divisor <> " to i128")
          emit (shifted <> " = shl i128 " <> h <> ", 64")
          emit (numerator <> " = or i128 " <> shifted <> ", " <> l)
          emit (q <> " = udiv i128 " <> numerator <> ", " <> d)
          emit (productValue <> " = mul i128 " <> q <> ", " <> d)
          emit (r <> " = sub i128 " <> numerator <> ", " <> productValue)
          emit (renderVar quotient <> " = trunc i128 " <> q <> " to i64")
          emit (renderVar remainder <> " = trunc i128 " <> r <> " to i64")
        _ -> unsupported "wide division result count"
    Compare op ty left right ->
      single (comparison op ty <> " " <> renderType ty <> " " <> renderOperand ty left <> ", " <> renderOperand ty right)
    FloatBinary op ty left right ->
      single (floatBinary op <> " " <> renderType ty <> " " <> renderOperand ty left <> ", " <> renderOperand ty right)
    FloatUnary op ty value ->
      case op of
        FNeg -> single ("fneg " <> typed ty value)
        FAbs -> single ("call " <> renderType ty <> " @llvm.fabs." <> floatSuffix ty <> "(" <> typed ty value <> ")")
        FSqrt -> single ("call " <> renderType ty <> " @llvm.sqrt." <> floatSuffix ty <> "(" <> typed ty value <> ")")
    FloatMulAdd ty left right addend ->
      single ("call " <> renderType ty <> " @llvm.fma." <> floatSuffix ty <> "(" <> typed ty left <> ", " <> typed ty right <> ", " <> typed ty addend <> ")")
    Convert op from value to ->
      case op of
        SExt -> single ("sext " <> typed from value <> " to " <> renderType to)
        ZExt -> single ("zext " <> typed from value <> " to " <> renderType to)
        Trunc -> single ("trunc " <> typed from value <> " to " <> renderType to)
        IToFS -> single ("sitofp " <> typed from value <> " to " <> renderType to)
        IToFU -> single ("uitofp " <> typed from value <> " to " <> renderType to)
        FToIS -> do
          floatRangeChecks True from value to
          single ("fptosi " <> typed from value <> " to " <> renderType to)
        FToIU -> do
          floatRangeChecks False from value to
          single ("fptoui " <> typed from value <> " to " <> renderType to)
        FpExt -> single ("fpext " <> typed from value <> " to " <> renderType to)
        FpTrunc -> single ("fptrunc " <> typed from value <> " to " <> renderType to)
        Bitcast -> single ("bitcast " <> typed from value <> " to " <> renderType to)
    PtrToInt value -> single ("ptrtoint " <> typed Ptr value <> " to i64")
    PtrFromInt value -> single ("inttoptr " <> typed I64 value <> " to ptr")
    Select ty condition left right ->
      single ("select i1 " <> renderOperand I1 condition <> ", " <> typed ty left <> ", " <> typed ty right)
    Load ty address alignment -> do
      let alignBytes = alignmentInBytes wordBytes alignment
      pointer <- effectiveAddress address
      region <- regionMetadata address
      let suffix = ", align " <> tshow alignBytes <> region
      case ty of
        I1 -> do
          byte <- fresh
          emit (byte <> " = load i8, ptr " <> pointer <> suffix)
          single ("trunc i8 " <> byte <> " to i1")
        _ -> single ("load " <> renderType ty <> ", ptr " <> pointer <> suffix)
    LoadInvariant ty address alignment -> do
      let alignBytes = alignmentInBytes wordBytes alignment
      pointer <- effectiveAddress address
      invariant <- metadataNode "!{}"
      region <- regionMetadata address
      let suffix = ", align " <> tshow alignBytes <> ", !invariant.load " <> invariant <> region
      case ty of
        I1 -> do
          byte <- fresh
          emit (byte <> " = load i8, ptr " <> pointer <> suffix)
          single ("trunc i8 " <> byte <> " to i1")
        _ -> single ("load " <> renderType ty <> ", ptr " <> pointer <> suffix)
    Store ty value address alignment -> do
      let alignBytes = alignmentInBytes wordBytes alignment
      pointer <- effectiveAddress address
      region <- regionMetadata address
      let suffix = ", align " <> tshow alignBytes <> region
      case ty of
        I1 -> do
          byte <- fresh
          emit (byte <> " = zext i1 " <> renderOperand I1 value <> " to i8")
          emit ("store i8 " <> byte <> ", ptr " <> pointer <> suffix)
        _ -> emit ("store " <> typed ty value <> ", ptr " <> pointer <> suffix)
    LoadAtomic order ty address -> do
      pointer <- effectiveAddress address
      region <- regionMetadata address
      single ("load atomic " <> renderType ty <> ", ptr " <> pointer <> " " <> llvmOrder order <> ", align " <> naturalAlign ty <> region)
    -- LLVM orders no load by an address dependency, so a dependent load is
    -- an acquire load.
    LoadDependent ty address -> do
      pointer <- effectiveAddress address
      region <- regionMetadata address
      single ("load atomic " <> renderType ty <> ", ptr " <> pointer <> " acquire, align " <> naturalAlign ty <> region)
    StoreAtomic order ty value address -> do
      pointer <- effectiveAddress address
      region <- regionMetadata address
      emit ("store atomic " <> typed ty value <> ", ptr " <> pointer <> " " <> llvmOrder order <> ", align " <> naturalAlign ty <> region)
    CompareSwap order ty expected replacement address -> do
      pointer <- effectiveAddress address
      pair <- fresh
      emit
        ( pair
            <> " = cmpxchg ptr "
            <> pointer
            <> ", "
            <> typed ty expected
            <> ", "
            <> typed ty replacement
            <> " "
            <> llvmOrder order
            <> " "
            <> llvmOrder (failureOrder order)
            <> ", align "
            <> naturalAlign ty
        )
      single ("extractvalue { " <> renderType ty <> ", i1 } " <> pair <> ", 0")
    AtomicRmw op order ty value address -> do
      pointer <- effectiveAddress address
      let name = case op of
            AtomicXchg -> "xchg"
            AtomicAdd -> "add"
            AtomicOr -> "or"
      single ("atomicrmw " <> name <> " ptr " <> pointer <> ", " <> typed ty value <> " " <> llvmOrder order <> ", align " <> naturalAlign ty)
    Fence order -> emit ("fence " <> llvmOrder order)
    PtrAdd base offset -> single ("getelementptr i8, ptr " <> renderOperand Ptr base <> ", i64 " <> renderOperand I64 offset)
    StackAlloc size alignment -> do
      case results of
        [var] -> do
          emit (renderVar var <> " = alloca [" <> tshow size <> " x i8], align " <> tshow (alignmentInBytes wordBytes alignment))
        _ -> unsupported "stack.alloc result count"
    GlobalGet symbol -> single ("load " <> renderType (globalTypeOf symbol) <> ", ptr " <> renderSymbol symbol)
    GlobalSet symbol value -> emit ("store " <> typed (globalTypeOf symbol) value <> ", ptr " <> renderSymbol symbol)
    Call symbol arguments ->
      call (renderSymbol symbol) (Map.findWithDefault (Signature [] [] AihcConvention) symbol (ctxSignatures ctx)) arguments
    CallIndirect target arguments signature -> do
      guardCallee ctx target
      call (renderOperand Code target) signature arguments
  where
    naturalAlign ty = tshow (if ty == Ptr then wordBytes else toInteger (typeBits ty `div` 8))
    single body =
      case results of
        [var] -> emit (renderVar var <> " = " <> body)
        _ -> unsupported "instruction result count"
    -- The bit deposit and extract helpers take 64-bit operands. A narrow
    -- mask keeps the result in the width of the type.
    bitScatter helper ty a b
      | ty == I64 = single ("call i64 " <> helper <> "(i64 " <> a <> ", i64 " <> b <> ")")
      | otherwise = do
          let llvmType = renderType ty
          wideA <- fresh
          wideB <- fresh
          wideResult <- fresh
          emit (wideA <> " = zext " <> llvmType <> " " <> a <> " to i64")
          emit (wideB <> " = zext " <> llvmType <> " " <> b <> " to i64")
          emit (wideResult <> " = call i64 " <> helper <> "(i64 " <> wideA <> ", i64 " <> wideB <> ")")
          single ("trunc i64 " <> wideResult <> " to " <> llvmType)

    globalTypeOf symbol = Map.findWithDefault I64 symbol (ctxGlobals ctx)

    shift keyword ty a b = do
      count <- fresh
      emit (count <> " = and " <> renderType ty <> " " <> b <> ", " <> tshow (typeBits ty - 1))
      single (keyword <> " " <> renderType ty <> " " <> a <> ", " <> count)

    divisionChecks ty _ b = do
      isZero <- fresh
      emit (isZero <> " = icmp eq " <> renderType ty <> " " <> b <> ", 0")
      trapWhen isZero "integer division by zero"

    overflowCheck ty a b = do
      isMinimum <- fresh
      isMinusOne <- fresh
      overflows <- fresh
      emit (isMinimum <> " = icmp eq " <> renderType ty <> " " <> a <> ", " <> renderInteger ty (negate (2 ^ (typeBits ty - 1))))
      emit (isMinusOne <> " = icmp eq " <> renderType ty <> " " <> b <> ", -1")
      emit (overflows <> " = and i1 " <> isMinimum <> ", " <> isMinusOne)
      trapWhen overflows "integer overflow"

    wideMultiply extend ty a b =
      case results of
        [low, high] -> do
          let bits = typeBits ty
              wide = "i" <> tshow (2 * bits)
          wideA <- fresh
          wideB <- fresh
          product' <- fresh
          shifted <- fresh
          emit (wideA <> " = " <> extend <> " " <> renderType ty <> " " <> a <> " to " <> wide)
          emit (wideB <> " = " <> extend <> " " <> renderType ty <> " " <> b <> " to " <> wide)
          emit (product' <> " = mul " <> wide <> " " <> wideA <> ", " <> wideB)
          emit (renderVar low <> " = trunc " <> wide <> " " <> product' <> " to " <> renderType ty)
          emit (shifted <> " = lshr " <> wide <> " " <> product' <> ", " <> tshow bits)
          emit (renderVar high <> " = trunc " <> wide <> " " <> shifted <> " to " <> renderType ty)
        _ -> unsupported "wide multiplication result count"

    overflowIntrinsic name ty a b =
      case results of
        [value, flag] -> do
          pair <- fresh
          let llvmType = renderType ty
          emit (pair <> " = call {" <> llvmType <> ", i1} @llvm." <> name <> ".with.overflow." <> llvmType <> "(" <> llvmType <> " " <> a <> ", " <> llvmType <> " " <> b <> ")")
          emit (renderVar value <> " = extractvalue {" <> llvmType <> ", i1} " <> pair <> ", 0")
          emit (renderVar flag <> " = extractvalue {" <> llvmType <> ", i1} " <> pair <> ", 1")
        _ -> unsupported "carry operation result count"

    -- Reject NaN and values whose truncation is outside the integer range.
    floatRangeChecks signed from value to = do
      let (lower, excludeLower, upper) = integerConversionBounds signed from to
          operand = renderOperand from value
          floatType = renderType from
      isNan <- fresh
      emit (isNan <> " = fcmp uno " <> floatType <> " " <> operand <> ", " <> operand)
      trapWhen isNan "invalid float to integer conversion"
      tooLow <- fresh
      emit (tooLow <> " = fcmp " <> (if excludeLower then "ole" else "olt") <> " " <> floatType <> " " <> operand <> ", " <> renderFloat from lower)
      trapWhen tooLow "invalid float to integer conversion"
      tooHigh <- fresh
      emit (tooHigh <> " = fcmp oge " <> floatType <> " " <> operand <> ", " <> renderFloat from upper)
      trapWhen tooHigh "invalid float to integer conversion"

    effectiveAddress address
      | offset == 0 = pure (renderOperand Ptr (addressBase address))
      | otherwise = do
          pointer <- fresh
          emit (pointer <> " = getelementptr i8, ptr " <> renderOperand Ptr (addressBase address) <> ", i64 " <> tshow offset)
          pure pointer
      where
        offset = addressByteOffset wordBytes address

    call callee signature arguments = do
      let rendered = zipWith typed (signatureParameters signature) arguments
      body <-
        if signatureConvention signature == AihcConvention && hasStackArguments signature
          then do
            shim <- callShim signature
            pure ("call " <> renderResults (signatureResults signature) <> " " <> shim <> "(" <> T.intercalate ", " (("ptr " <> callee) : rendered) <> ")")
          else pure ("call " <> renderConvention (signatureConvention signature) <> renderResults (signatureResults signature) <> " " <> callee <> "(" <> T.intercalate ", " rendered <> ")")
      case (signatureResults signature, results) of
        ([], []) -> emit body
        ([_], [var]) -> emit (renderVar var <> " = " <> body)
        (types, vars) | length types == length vars -> do
          aggregate <- fresh
          emit (aggregate <> " = " <> body)
          forM_ (zip [0 :: Int ..] vars) $ \(index, var) ->
            emit (renderVar var <> " = extractvalue " <> renderResults types <> " " <> aggregate <> ", " <> tshow index)
        _ -> unsupported "call result count"

comparison :: CompareOp -> Type -> Text
comparison op ty
  | isFloatType ty =
      case op of
        Eq -> "fcmp oeq"
        Ne -> "fcmp une"
        FLt -> "fcmp olt"
        FLe -> "fcmp ole"
        FGt -> "fcmp ogt"
        FGe -> "fcmp oge"
        _ -> "fcmp false"
  | otherwise =
      case op of
        Eq -> "icmp eq"
        Ne -> "icmp ne"
        LtS -> "icmp slt"
        LtU -> "icmp ult"
        LeS -> "icmp sle"
        LeU -> "icmp ule"
        GtS -> "icmp sgt"
        GtU -> "icmp ugt"
        GeS -> "icmp sge"
        GeU -> "icmp uge"
        FLt -> "icmp ult"
        FLe -> "icmp ule"
        FGt -> "icmp ugt"
        FGe -> "icmp uge"

floatBinary :: FloatBinaryOp -> Text
floatBinary op =
  case op of
    FAdd -> "fadd"
    FSub -> "fsub"
    FMul -> "fmul"
    FDiv -> "fdiv"

floatSuffix :: Type -> Text
floatSuffix ty = if ty == F64 then "f64" else "f32"

tshow :: (Show value) => value -> Text
tshow = T.pack . show
