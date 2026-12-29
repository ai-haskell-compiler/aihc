-- | Structural and type validation for Lir modules. See the "Lint" section
-- of @docs/lir.md@.
module Aihc.Lir.Lint
  ( LintError (..),
    lintModule,
    lintModuleFor,
    Symbols,
    moduleSymbols,
    lintItem,
    itemDataReferences,
    unreferencedDataErrors,
    renderLintError,
  )
where

import Aihc.Lir.Pretty (atomicOpName, binaryOpName, compareOpName, convertOpName, floatBinaryOpName, floatUnaryOpName, memoryOrderName, prettyLabel, prettyLiteral, prettyQuoted, prettySymbol, prettyType, prettyVar, renderDoc, unaryOpName, wideOpName)
import Aihc.Lir.Resolve (evaluateConstants)
import Aihc.Lir.Syntax
import Data.Bits (popCount)
import Data.Foldable (traverse_)
import Data.Functor.Const (Const (..))
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Prettyprinter (Doc, comma, hsep, punctuate)

data LintError = LintError
  { lintErrorSymbol :: !(Maybe Symbol),
    lintErrorBlock :: !(Maybe Label),
    lintErrorMessage :: !Text
  }
  deriving (Eq, Show)

-- | @\@symbol/block: message@, with the parts that are known.
renderLintError :: LintError -> Text
renderLintError err =
  case (lintErrorSymbol err, lintErrorBlock err) of
    (Nothing, _) -> lintErrorMessage err
    (Just symbol, Nothing) -> renderDoc (prettySymbol symbol) <> ": " <> lintErrorMessage err
    (Just symbol, Just block) -> renderDoc (prettySymbol symbol) <> "/" <> renderDoc (prettyLabel block) <> ": " <> lintErrorMessage err

data SymbolInfo
  = SymbolFunction !Signature
  | SymbolGlobal !Type
  | SymbolData
  | SymbolConstant !(Either Text Integer)
  deriving (Eq, Show)

type Symbols = Map Symbol SymbolInfo

lintModule :: Module -> [LintError]
lintModule = lintModuleFor 8

-- | Validate constants with the target word size in bytes.
lintModuleFor :: Integer -> Module -> [LintError]
lintModuleFor wordBytes (Module items) =
  duplicateErrors <> inlineErrors (Module items) <> concatMap (lintItem symbols) items
  where
    (symbols, duplicateErrors) = moduleSymbolsFor wordBytes (Module items)

-- | Collect declarations without retention of function bodies.
moduleSymbols :: Module -> (Symbols, [LintError])
moduleSymbols = moduleSymbolsFor 8

moduleSymbolsFor :: Integer -> Module -> (Symbols, [LintError])
moduleSymbolsFor wordBytes (Module items) = foldl' addSymbol (Map.empty, []) items
  where
    constants = evaluateConstants wordBytes (Module items)
    addSymbol (table, errors) item =
      case itemSymbol constants item of
        Nothing -> (table, errors)
        Just (symbol, info)
          | Map.member symbol table -> (table, errors <> [LintError (Just symbol) Nothing ("duplicate definition of " <> renderSymbol symbol)])
          | otherwise -> (Map.insert symbol info table, errors)

-- | The data objects that one item names, other than itself: a symbol
-- operand of a function, or a symbol field of a data object.
itemDataReferences :: Item -> Set Symbol
itemDataReferences item =
  case item of
    ItemFunction function ->
      Set.fromList
        [ symbol
        | block <- functionBlocks function,
          OperandLiteral (LitSymbol symbol) <- blockOperands block
        ]
        <> maybe Set.empty Set.singleton (functionInfo function)
    ItemData dataItem ->
      Set.fromList [symbol | DataSymbol symbol _ <- dataFields dataItem, symbol /= dataName dataItem]
    ItemInfoSources symbol -> Set.singleton symbol
    _ -> Set.empty
  where
    blockOperands block =
      getConst
        ( traverse_ (forOperationOperands operand . instructionOperation) (blockInstructions block)
            *> forTerminatorOperands operand (blockTerminator block)
        )
    operand value = Const [value]

-- | The internal data objects of a lowered module that no item names. Only
-- the module itself can name an internal object, so such an object is dead.
-- The compiler must not emit one. A module written by hand can contain one,
-- so 'lintModule' does not apply this rule. The caller gives the references
-- of every item, which lets a backend that streams the items collect them.
unreferencedDataErrors :: [Item] -> Set Symbol -> [LintError]
unreferencedDataErrors items references =
  [ LintError (Just (dataName dataItem)) Nothing "no item names this internal data object"
  | ItemData dataItem <- items,
    dataLinkage dataItem == Internal,
    dataName dataItem `Set.notMember` references
  ]

-- | The symbol an item defines or declares. An include names no symbol.
itemSymbol :: Map Symbol (Either Text Integer) -> Item -> Maybe (Symbol, SymbolInfo)
itemSymbol constants item =
  case item of
    ItemFunction function -> Just (functionName function, SymbolFunction (functionSignature function))
    ItemExternFunction external -> Just (externFunctionName external, SymbolFunction (externFunctionSignature external))
    ItemGlobal global -> Just (globalName global, SymbolGlobal (globalType global))
    ItemData dataItem -> Just (dataName dataItem, SymbolData)
    ItemExternData symbol -> Just (symbol, SymbolData)
    ItemConstant constant -> Just (constantName constant, SymbolConstant (constants Map.! constantName constant))
    ItemInfoSources _ -> Nothing
    ItemInclude _ -> Nothing

-- | The rules "Aihc.Lir.Inline" relies on. An inline function is spliced
-- into every call of it and then dropped, so it has no symbol at run time:
-- nothing may name it except a call, nothing may return from it into a
-- caller that is not the call site, and the splice has to terminate.
inlineErrors :: Module -> [LintError]
inlineErrors (Module items) =
  concatMap itemErrors items <> cycleErrors
  where
    inlines = Map.fromList [(functionName function, function) | ItemFunction function <- items, functionLinkage function == Inline]
    isInline symbol = Map.member symbol inlines

    itemErrors item =
      case item of
        ItemData dataItem ->
          [ LintError (Just (dataName dataItem)) Nothing "a data object cannot be inline"
          | dataLinkage dataItem == Inline
          ]
            <> valueUseErrors (Just (dataName dataItem)) item
        ItemFunction function -> functionErrors function
        _ -> valueUseErrors Nothing item
    functionErrors function =
      [ LintError (Just name) Nothing "an inline function cannot use the c calling convention"
      | isInline name,
        functionConvention function == CConvention
      ]
        <> [ LintError (Just name) (Just (blockLabel block)) "an inline function cannot tail-call"
           | isInline name,
             block <- functionBlocks function,
             isTailCall (blockTerminator block)
           ]
        <> valueUseErrors (Just name) (ItemFunction function)
      where
        name = functionName function
    isTailCall terminator =
      case terminator of
        TailCall {} -> True
        TailCallIndirect {} -> True
        _ -> False

    -- Every mention of an inline function outside a direct call. Such a
    -- mention wants an address, and an inline function has none.
    valueUseErrors owner item =
      [ LintError owner Nothing ("inline function " <> renderSymbol symbol <> " has no address")
      | symbol <- itemValueSymbols item,
        isInline symbol
      ]
    itemValueSymbols item =
      case item of
        ItemData dataItem -> concatMap fieldSymbols (dataFields dataItem)
        ItemFunction function -> concatMap blockValueSymbols (functionBlocks function)
        _ -> []
    fieldSymbols field =
      case field of
        DataCode (Just symbol) -> [symbol]
        DataSymbol symbol _ -> [symbol]
        _ -> []
    blockValueSymbols block =
      concatMap (operationValueSymbols . instructionOperation) (blockInstructions block)
        <> terminatorValueSymbols (blockTerminator block)
    -- A direct call names the callee in the item itself rather than in an
    -- operand, so its arguments are all this has to walk.
    operationValueSymbols operation =
      case operation of
        Call _ arguments -> concatMap operandSymbols arguments
        CallIndirect callee arguments _ -> concatMap operandSymbols (callee : arguments)
        _ -> getConst (forOperationOperands (Const . operandSymbols) operation)
    terminatorValueSymbols terminator =
      case terminator of
        TailCall _ arguments -> concatMap operandSymbols arguments
        TailCallIndirect callee arguments _ -> concatMap operandSymbols (callee : arguments)
        _ -> getConst (forTerminatorOperands (Const . operandSymbols) terminator)
    operandSymbols value =
      case value of
        OperandLiteral (LitSymbol symbol) -> [symbol]
        _ -> []

    -- The splice of a body looks up the bodies it calls, so a cycle would
    -- not terminate.
    cycleErrors = concatMap report (Map.keys inlines)
      where
        report name =
          [ LintError (Just name) Nothing ("inline function " <> renderSymbol name <> " calls itself")
          | reaches Set.empty name name
          ]
        -- Whether @target@ is reachable from the calls of @name@.
        reaches seen name target =
          or
            [ callee == target || (not (Set.member callee seen) && reaches (Set.insert callee seen) callee target)
            | callee <- maybe [] calledInlines (Map.lookup name inlines)
            ]
        calledInlines function =
          [ callee
          | block <- functionBlocks function,
            callee <- calledSymbols block,
            isInline callee
          ]
        calledSymbols block =
          [symbol | instruction <- blockInstructions block, Call symbol _ <- [instructionOperation instruction]]
            <> [symbol | TailCall symbol _ <- [blockTerminator block]]

lintItem :: Symbols -> Item -> [LintError]
lintItem symbols item =
  case item of
    ItemFunction function -> lintFunction symbols function
    ItemExternFunction external ->
      map (LintError (Just (externFunctionName external)) Nothing) (signatureErrors (externFunctionSignature external))
    ItemGlobal _ -> []
    ItemData dataItem -> map (LintError (Just (dataName dataItem)) Nothing) (lintData symbols dataItem)
    ItemExternData _ -> []
    ItemInfoSources symbol -> map (LintError Nothing Nothing) (dataSymbolErrors symbols symbol)
    ItemConstant constant ->
      case Map.lookup (constantName constant) symbols of
        Just (SymbolConstant (Left err)) -> [LintError (Just (constantName constant)) Nothing err]
        _ -> []
    -- "Aihc.Lir.Resolve" expands includes before a module reaches the linter.
    ItemInclude path -> [LintError Nothing Nothing ("include " <> renderDoc (prettyQuoted path) <> " is not expanded")]

signatureErrors :: Signature -> [Text]
signatureErrors signature =
  [ "the c convention permits at most one result"
  | signatureConvention signature == CConvention,
    length (signatureResults signature) > 1
  ]

lintData :: Symbols -> DataItem -> [Text]
lintData symbols dataItem@DataItem {dataTag = tag} =
  byteAlignmentErrors (dataAlignment dataItem)
    <> ["data tag " <> T.pack (show tag) <> " is not from 0 to 7" | tag < 0 || tag > 7]
    <> concatMap fieldErrors (dataFields dataItem)
  where
    fieldErrors field =
      case field of
        DataInt ty _
          | isIntegerType ty -> []
          | otherwise -> ["data field type " <> renderType ty <> " is not an integer type"]
        DataIntConstant ty symbol
          | isIntegerType ty -> constantErrors symbols ty symbol
          | otherwise -> ["data field type " <> renderType ty <> " is not an integer type"]
        DataFloat ty _
          | isFloatType ty -> []
          | otherwise -> ["data field type " <> renderType ty <> " is not a float type"]
        DataSymbol symbol _ -> dataSymbolErrors symbols symbol
        DataNull -> []
        DataWord value ->
          [ "data field word " <> tshow value <> " does not fit a 32-bit word"
          | not (literalFits I32 value)
          ]
        DataWordConstant symbol -> constantErrors symbols I32 symbol
        DataCode Nothing -> []
        DataCode (Just symbol) -> functionSymbolErrors symbols symbol
        DataBytes _ -> []
        DataZero _ -> []

-- | A constant reference names a constant whose value fits the type.
constantErrors :: Symbols -> Type -> Symbol -> [Text]
constantErrors symbols ty symbol =
  case Map.lookup symbol symbols of
    Just (SymbolConstant result) -> either (const []) (constantValueErrors ty symbol) result
    Just _ -> [renderSymbol symbol <> " is not a constant"]
    Nothing -> ["unknown symbol " <> renderSymbol symbol]

constantValueErrors :: Type -> Symbol -> Integer -> [Text]
constantValueErrors ty symbol value =
  [ "constant " <> renderSymbol symbol <> " = " <> tshow value <> " does not fit " <> renderType ty
  | not (literalFits ty value)
  ]

-- | A @ptr@ literal or data field names a data object. A global has no
-- address and a function is a @code@ value.
dataSymbolErrors :: Symbols -> Symbol -> [Text]
dataSymbolErrors symbols symbol =
  case Map.lookup symbol symbols of
    Just SymbolData -> []
    Just _ -> [renderSymbol symbol <> " is not a data object"]
    Nothing -> ["unknown symbol " <> renderSymbol symbol]

-- | A @code@ literal or data field names a function.
functionSymbolErrors :: Symbols -> Symbol -> [Text]
functionSymbolErrors symbols symbol =
  case Map.lookup symbol symbols of
    Just (SymbolFunction _) -> []
    Just _ -> [renderSymbol symbol <> " is not a function"]
    Nothing -> ["unknown symbol " <> renderSymbol symbol]

byteAlignmentErrors :: Integer -> [Text]
byteAlignmentErrors alignment
  | alignment > 0 && popCount alignment == 1 = []
  | otherwise = ["alignment " <> tshow alignment <> " is not a power of two"]

-- | An alignment is a power of two. A word-scaled alignment multiplies a
-- count by the target word size, which is itself a power of two, so the
-- count is what this checks.
alignmentErrors :: Alignment -> [Text]
alignmentErrors alignment =
  case alignment of
    AlignBytes value -> byteAlignmentErrors value
    AlignWords count
      | count > 0 && popCount count == 1 -> []
      | otherwise -> ["alignment " <> tshow count <> " words is not a power of two"]

-- Functions

data Definition = Definition
  { definitionType :: !(Maybe Type),
    definitionBlock :: !Int,
    definitionPosition :: !Int
  }

data Env = Env
  { envSymbols :: !Symbols,
    envFunction :: !Function,
    envBlockIndices :: !(Map Label Int),
    envDefinitions :: !(Map Var Definition),
    envDominators :: !(IntMap IntSet)
  }

-- | The block index and the instruction position of a use. Block parameters
-- have position @-1@.
data Location = Location !Int !Int

lintFunction :: Symbols -> Function -> [LintError]
lintFunction symbols function =
  map (LintError (Just (functionName function)) Nothing) (signatureErrors (functionSignature function))
    <> blockErrors
    <> definitionErrors
    <> concat (zipWith (lintBlock env) [0 ..] blocks)
  where
    blocks = functionBlocks function
    (blockIndices, blockErrors) = foldl' addBlock (Map.empty, []) (zip [0 ..] blocks)
    addBlock (table, errors) (index, block) =
      let name = blockLabel block
       in if Map.member name table
            then (table, errors <> [LintError (Just (functionName function)) (Just name) ("duplicate block " <> renderLabel name)])
            else (Map.insert name index table, errors)
    (definitions, definitionErrors) = collectDefinitions symbols function
    env =
      Env
        { envSymbols = symbols,
          envFunction = function,
          envBlockIndices = blockIndices,
          envDefinitions = definitions,
          envDominators = dominators blockIndices blocks
        }

collectDefinitions :: Symbols -> Function -> (Map Var Definition, [LintError])
collectDefinitions symbols function =
  foldl' addDefinition (Map.empty, []) allDefinitions
  where
    allDefinitions =
      [(var, Definition (Just ty) 0 (-1), Nothing) | (var, ty) <- functionParameters function]
        <> concat (zipWith blockDefinitions [0 ..] (functionBlocks function))
    blockDefinitions index block =
      [(var, Definition (Just ty) index (-1), Just (blockLabel block)) | (var, ty) <- blockParameters block]
        <> concat (zipWith (instructionDefinitions index (blockLabel block)) [0 ..] (blockInstructions block))
    instructionDefinitions index name position instruction =
      let types = operationResultTypes symbols (instructionOperation instruction)
          typeAt slot = types >>= \list -> if slot < length list then Just (list !! slot) else Nothing
       in [(var, Definition (typeAt slot) index position, Just name) | (slot, var) <- zip [0 ..] (instructionResults instruction)]
    addDefinition (table, errors) (var, definition, block) =
      if Map.member var table
        then (table, errors <> [LintError (Just (functionName function)) block ("duplicate definition of " <> renderVar var)])
        else (Map.insert var definition table, errors)

-- | The result types of an operation, when the operation itself determines
-- them. Type errors inside the operation are reported separately.
operationResultTypes :: Symbols -> Operation -> Maybe [Type]
operationResultTypes symbols operation =
  case operation of
    Binary _ ty _ _ -> Just [ty]
    Unary _ ty _ -> Just [ty]
    Wide op ty _ _ -> Just (if op `elem` [MulWideS, MulWideU] then [ty, ty] else [ty, I1])
    QuotRemWide ty _ _ _ -> Just [ty, ty]
    Compare {} -> Just [I1]
    FloatBinary _ ty _ _ -> Just [ty]
    FloatUnary _ ty _ -> Just [ty]
    FloatMulAdd ty _ _ _ -> Just [ty]
    Convert _ _ _ to -> Just [to]
    PtrToInt _ -> Just [I64]
    PtrFromInt _ -> Just [Ptr]
    Select ty _ _ _ -> Just [ty]
    Load ty _ _ -> Just [ty]
    LoadInvariant ty _ _ -> Just [ty]
    Store {} -> Just []
    LoadAtomic _ ty _ -> Just [ty]
    StoreAtomic {} -> Just []
    LoadDependent ty _ -> Just [ty]
    CompareSwap _ ty _ _ _ -> Just [ty]
    AtomicRmw _ _ ty _ _ -> Just [ty]
    Fence _ -> Just []
    PtrAdd _ _ -> Just [Ptr]
    StackAlloc _ _ -> Just [Ptr]
    GlobalGet symbol ->
      case Map.lookup symbol symbols of
        Just (SymbolGlobal ty) -> Just [ty]
        _ -> Nothing
    GlobalSet _ _ -> Just []
    Call symbol _ ->
      case Map.lookup symbol symbols of
        Just (SymbolFunction signature) -> Just (signatureResults signature)
        _ -> Nothing
    CallIndirect _ _ signature -> Just (signatureResults signature)

-- | Dominator sets over block indices. Unreachable blocks are dominated by
-- every block.
dominators :: Map Label Int -> [Block] -> IntMap IntSet
dominators blockIndices blocks = fixpoint initial
  where
    fixpoint current =
      let next = step current
       in if next == current then current else fixpoint next
    count = length blocks
    allBlocks = IntSet.fromList [0 .. count - 1]
    successors = IntMap.fromList [(index, mapMaybe (`Map.lookup` blockIndices) (terminatorLabels (blockTerminator block))) | (index, block) <- zip [0 ..] blocks]
    reachable = go IntSet.empty [0]
      where
        go seen [] = seen
        go seen (next : rest)
          | IntSet.member next seen = go seen rest
          | otherwise = go (IntSet.insert next seen) (IntMap.findWithDefault [] next successors <> rest)
    predecessors =
      IntMap.fromListWith (<>) [(target, [source]) | (source, targets) <- IntMap.toList successors, IntSet.member source reachable, target <- targets]
    initial = IntMap.fromList [(index, if index == 0 then IntSet.singleton 0 else allBlocks) | index <- [0 .. count - 1]]
    step current =
      IntMap.mapWithKey
        ( \index doms ->
            if index == 0 || not (IntSet.member index reachable)
              then doms
              else
                IntSet.insert index (foldr IntSet.intersection allBlocks [current IntMap.! predecessor | predecessor <- IntMap.findWithDefault [] index predecessors])
        )
        current

terminatorLabels :: Terminator -> [Label]
terminatorLabels terminator =
  case terminator of
    Jump target -> [targetLabel target]
    Branch _ whenTrue whenFalse -> [targetLabel whenTrue, targetLabel whenFalse]
    Switch _ _ cases fallback -> map (targetLabel . switchCaseTarget) cases <> maybe [] (pure . targetLabel) fallback
    Return _ -> []
    TailCall _ _ -> []
    TailCallIndirect {} -> []
    Trap _ -> []

lintBlock :: Env -> Int -> Block -> [LintError]
lintBlock env index block =
  map located (entryErrors <> concat (zipWith (lintInstruction env index) [0 ..] (blockInstructions block)) <> lintTerminator env index (blockTerminator block))
  where
    located = LintError (Just (functionName (envFunction env))) (Just (blockLabel block))
    entryErrors =
      ["entry block " <> renderLabel (blockLabel block) <> " has parameters" | index == 0, not (null (blockParameters block))]

lintInstruction :: Env -> Int -> Int -> Instruction -> [Text]
lintInstruction env blockIndex position instruction =
  countErrors <> operationErrors
  where
    location = Location blockIndex position
    operation = instructionOperation instruction
    operationName = operationKeyword operation
    countErrors =
      case operationResultTypes (envSymbols env) operation of
        Just types
          | length types /= length (instructionResults instruction) ->
              [operationName <> " defines " <> tshow (length (instructionResults instruction)) <> " values, expected " <> tshow (length types)]
        _ -> []
    check = checkOperand env location
    rejects ty = [operationName <> " does not accept " <> renderType ty]
    operationErrors =
      case operation of
        Binary op ty left right ->
          let accepted = isIntegerType ty || (ty == I1 && op `elem` [And, Or, Xor, RotL, RotR])
           in (if accepted then [] else rejects ty) <> check ty left <> check ty right
        Unary _ ty value ->
          (if isIntegerType ty then [] else rejects ty) <> check ty value
        Wide _ ty left right ->
          (if isIntegerType ty then [] else rejects ty) <> check ty left <> check ty right
        QuotRemWide ty high low divisor ->
          (if ty == I64 then [] else rejects ty) <> check ty high <> check ty low <> check ty divisor
        Compare op ty left right ->
          (if compareAccepts op ty then [] else rejects ty) <> check ty left <> check ty right
        FloatBinary _ ty left right ->
          (if isFloatType ty then [] else rejects ty) <> check ty left <> check ty right
        FloatUnary _ ty value ->
          (if isFloatType ty then [] else rejects ty) <> check ty value
        FloatMulAdd ty left right addend ->
          (if isFloatType ty then [] else rejects ty) <> check ty left <> check ty right <> check ty addend
        Convert op from value to -> convertErrors op from to <> check from value
        PtrToInt value -> check Ptr value
        PtrFromInt value -> check I64 value
        Select ty condition left right -> check I1 condition <> check ty left <> check ty right
        Load _ address alignment -> addressErrors address <> alignmentErrors alignment
        LoadInvariant _ address alignment -> addressErrors address <> alignmentErrors alignment
        Store ty value address alignment -> check ty value <> addressErrors address <> alignmentErrors alignment
        LoadAtomic order ty address ->
          atomicTypeErrors ty <> orderErrors [Relaxed, Acquire, SeqCst] order <> addressErrors address
        StoreAtomic order ty value address ->
          atomicTypeErrors ty <> orderErrors [Relaxed, Release, SeqCst] order <> check ty value <> addressErrors address
        LoadDependent ty address -> atomicTypeErrors ty <> addressErrors address
        CompareSwap _ ty expected replacement address ->
          atomicTypeErrors ty <> check ty expected <> check ty replacement <> addressErrors address
        AtomicRmw op _ ty value address ->
          -- Only an exchange accepts a pointer. Pointer arithmetic is not atomic.
          (if op == AtomicXchg then atomicTypeErrors ty else if isIntegerType ty then [] else rejects ty)
            <> check ty value
            <> addressErrors address
        Fence order -> orderErrors [Acquire, Release, AcqRel, SeqCst] order
        PtrAdd base offset -> check Ptr base <> check I64 offset
        StackAlloc _ alignment ->
          ["stack.alloc outside the entry block" | blockIndex /= 0] <> alignmentErrors alignment
        GlobalGet symbol -> globalErrors symbol
        GlobalSet symbol value ->
          case Map.lookup symbol (envSymbols env) of
            Just (SymbolGlobal ty) -> check ty value
            _ -> globalErrors symbol
        Call symbol arguments -> callErrors env location symbol arguments
        CallIndirect target arguments signature ->
          check Code target <> signatureErrors signature <> argumentErrors env location (renderOperand target) (signatureParameters signature) arguments
    addressErrors address =
      check Ptr (addressBase address)
        <> concatMap checkConstant (addressConstants address)
      where
        checkConstant constant =
          case Map.lookup (addressConstantName constant) (envSymbols env) of
            Just (SymbolConstant _) -> []
            Just _ -> [renderSymbol (addressConstantName constant) <> " is not a constant"]
            Nothing -> ["unknown symbol " <> renderSymbol (addressConstantName constant)]
    -- An atomic access names one integer or pointer of its natural
    -- alignment, which every target can access in one instruction.
    atomicTypeErrors ty = if isIntegerType ty || ty == Ptr then [] else rejects ty
    orderErrors accepted order =
      [operationName <> " does not accept the order " <> memoryOrderName order | order `notElem` accepted]
    globalErrors symbol =
      case Map.lookup symbol (envSymbols env) of
        Just (SymbolGlobal _) -> []
        Just _ -> [renderSymbol symbol <> " is not a global"]
        Nothing -> ["unknown symbol " <> renderSymbol symbol]

compareAccepts :: CompareOp -> Type -> Bool
compareAccepts op ty
  | op `elem` [Eq, Ne] = True
  | op `elem` [LtS, LeS, GtS, GeS] = isIntegerType ty
  | op `elem` [LtU, LeU, GtU, GeU] = isIntegerType ty || ty == Ptr
  | otherwise = isFloatType ty

convertErrors :: ConvertOp -> Type -> Type -> [Text]
convertErrors op from to =
  case op of
    SExt -> extension
    ZExt -> extension
    Trunc ->
      source (isIntegerType from)
        <> result (isIntegerType to || to == I1)
        <> [name <> " " <> renderType from <> " to " <> renderType to <> " requires a narrower target type" | typeBits to >= typeBits from]
    IToFS -> source (isIntegerType from) <> result (isFloatType to)
    IToFU -> source (isIntegerType from) <> result (isFloatType to)
    FToIS -> source (isFloatType from) <> result (isIntegerType to)
    FToIU -> source (isFloatType from) <> result (isIntegerType to)
    FpExt -> source (from == F32) <> result (to == F64)
    FpTrunc -> source (from == F64) <> result (to == F32)
    Bitcast ->
      let numeric ty = isIntegerType ty || isFloatType ty
       in source (numeric from)
            <> result (numeric to)
            <> [name <> " " <> renderType from <> " to " <> renderType to <> " requires equal widths" | numeric from, numeric to, typeBits from /= typeBits to]
            <> [name <> " " <> renderType from <> " to " <> renderType to <> " requires one integer and one float type" | numeric from, numeric to, isFloatType from == isFloatType to]
  where
    name = convertOpName op
    source accepted = [name <> " does not accept " <> renderType from | not accepted]
    result accepted = [name <> " does not produce " <> renderType to | not accepted]
    extension =
      source (isIntegerType from || from == I1)
        <> result (isIntegerType to)
        <> [name <> " " <> renderType from <> " to " <> renderType to <> " requires a wider target type" | typeBits to <= typeBits from]

callErrors :: Env -> Location -> Symbol -> [Operand] -> [Text]
callErrors env location symbol arguments =
  case Map.lookup symbol (envSymbols env) of
    Just (SymbolFunction signature) -> argumentErrors env location (renderSymbol symbol) (signatureParameters signature) arguments
    Just _ -> [renderSymbol symbol <> " is not a function"]
    Nothing -> ["unknown symbol " <> renderSymbol symbol]

argumentErrors :: Env -> Location -> Text -> [Type] -> [Operand] -> [Text]
argumentErrors env location callee parameters arguments
  | length parameters /= length arguments =
      [callee <> " expects " <> tshow (length parameters) <> " arguments, got " <> tshow (length arguments)]
  | otherwise = concat (zipWith (checkOperand env location) parameters arguments)

lintTerminator :: Env -> Int -> Terminator -> [Text]
lintTerminator env blockIndex terminator =
  case terminator of
    Jump target -> targetErrors target
    Branch condition whenTrue whenFalse -> check I1 condition <> targetErrors whenTrue <> targetErrors whenFalse
    Switch ty scrutinee cases fallback ->
      ["switch does not accept " <> renderType ty | not (isIntegerType ty)]
        <> check ty scrutinee
        <> caseErrors (envSymbols env) ty cases
        <> concatMap (targetErrors . switchCaseTarget) cases
        <> maybe [] targetErrors fallback
    Return values ->
      let expected = functionResults function
       in if length expected /= length values
            then ["return " <> tshow (length values) <> " values, expected " <> tshow (length expected)]
            else concat (zipWith check expected values)
    TailCall symbol arguments ->
      case Map.lookup symbol (envSymbols env) of
        Just (SymbolFunction signature) ->
          argumentErrors env location (renderSymbol symbol) (signatureParameters signature) arguments
            <> tailErrors ("tailcall " <> renderSymbol symbol) signature
        Just _ -> [renderSymbol symbol <> " is not a function"]
        Nothing -> ["unknown symbol " <> renderSymbol symbol]
    TailCallIndirect target arguments signature ->
      check Code target
        <> signatureErrors signature
        <> argumentErrors env location (renderOperand target) (signatureParameters signature) arguments
        <> tailErrors ("tailcall.indirect " <> renderOperand target) signature
    Trap _ -> []
  where
    function = envFunction env
    location = Location blockIndex maxBound
    check = checkOperand env location
    tailErrors callee signature =
      [ callee <> " has result types " <> renderTypes (signatureResults signature) <> ", expected " <> renderTypes (functionResults function)
      | signatureResults signature /= functionResults function
      ]
        <> [ callee <> " has calling convention " <> renderConvention (signatureConvention signature) <> ", expected " <> renderConvention (functionConvention function)
           | signatureConvention signature /= functionConvention function
           ]
    targetErrors (Target name arguments) =
      case Map.lookup name (envBlockIndices env) of
        Nothing -> ["unknown block " <> renderLabel name]
        Just 0 -> ["entry block " <> renderLabel name <> " has a predecessor"]
        Just index ->
          let parameters = map snd (blockParameters (functionBlocks function !! index))
           in if length parameters /= length arguments
                then ["block " <> renderLabel name <> " expects " <> tshow (length parameters) <> " arguments, got " <> tshow (length arguments)]
                else concat (zipWith check parameters arguments)

caseErrors :: Symbols -> Type -> [SwitchCase] -> [Text]
caseErrors symbols ty cases = snd (foldl' addCase (Set.empty, []) cases)
  where
    addCase :: (Set Integer, [Text]) -> SwitchCase -> (Set Integer, [Text])
    addCase state@(seen, errors) (SwitchCaseConstant symbol target) =
      case Map.lookup symbol symbols of
        Just (SymbolConstant (Right value)) -> addCase state (SwitchCase value target)
        Just (SymbolConstant (Left _)) -> state
        Just _ -> (seen, errors <> [renderSymbol symbol <> " is not a constant"])
        Nothing -> (seen, errors <> ["unknown symbol " <> renderSymbol symbol])
    addCase (seen, errors) (SwitchCase value _)
      | not (literalFits ty value) = (seen, errors <> ["switch case " <> tshow value <> " does not fit " <> renderType ty])
      | Set.member canonical seen = (seen, errors <> ["duplicate switch case " <> tshow value])
      | otherwise = (Set.insert canonical seen, errors)
      where
        canonical = value `mod` (2 ^ typeBits ty)

-- | Check that an operand has the expected type and that its definition
-- dominates the use.
checkOperand :: Env -> Location -> Type -> Operand -> [Text]
checkOperand env (Location blockIndex position) expected operand =
  case operand of
    OperandVar var ->
      case Map.lookup var (envDefinitions env) of
        Nothing -> ["use of undefined value " <> renderVar var]
        Just definition ->
          [renderVar var <> " does not dominate this use" | not (dominatesUse definition)]
            <> [ renderVar var <> " has type " <> renderType actual <> ", expected " <> renderType expected
               | Just actual <- [definitionType definition],
                 actual /= expected
               ]
    OperandLiteral literal -> literalErrors env expected literal
  where
    dominatesUse definition
      | definitionBlock definition == blockIndex = definitionPosition definition < position
      | otherwise = IntSet.member (definitionBlock definition) (IntMap.findWithDefault IntSet.empty blockIndex (envDominators env))

literalErrors :: Env -> Type -> Literal -> [Text]
literalErrors env expected literal =
  case literal of
    LitInt value
      | isIntegerType expected || expected == I1 -> ["literal " <> tshow value <> " does not fit " <> renderType expected | not (literalFits expected value)]
      | isFloatType expected -> []
      | otherwise -> mismatch
    LitFloat _
      | isFloatType expected -> []
      | otherwise -> mismatch
    LitNull
      | expected `elem` [Ptr, Code] -> []
      | otherwise -> mismatch
    LitSymbol symbol
      | Just (SymbolConstant result) <- Map.lookup symbol (envSymbols env) ->
          if isIntegerType expected || expected == I1
            then either (const []) (constantValueErrors expected symbol) result
            else mismatch
      | expected == Ptr -> dataSymbolErrors (envSymbols env) symbol
      | expected == Code -> functionSymbolErrors (envSymbols env) symbol
      | otherwise -> mismatch
  where
    mismatch = ["literal " <> renderDoc (prettyLiteral literal) <> " does not have type " <> renderType expected]

-- | A literal fits when it is in the signed range or the unsigned range.
literalFits :: Type -> Integer -> Bool
literalFits ty value = value >= negate (2 ^ (bits - 1)) && value < 2 ^ bits
  where
    bits = typeBits ty

operationKeyword :: Operation -> Text
operationKeyword operation =
  case operation of
    Binary op _ _ _ -> binaryOpName op
    Unary op _ _ -> unaryOpName op
    Wide op _ _ _ -> wideOpName op
    QuotRemWide {} -> "quotrem.wide.u"
    Compare op _ _ _ -> compareOpName op
    FloatBinary op _ _ _ -> floatBinaryOpName op
    FloatUnary op _ _ -> floatUnaryOpName op
    FloatMulAdd {} -> "fma"
    Convert op _ _ _ -> convertOpName op
    PtrToInt _ -> "ptr.to_int"
    PtrFromInt _ -> "ptr.from_int"
    Select {} -> "select"
    Load {} -> "load"
    LoadInvariant {} -> "load.invariant"
    Store {} -> "store"
    LoadAtomic {} -> "load.atomic"
    StoreAtomic {} -> "store.atomic"
    LoadDependent {} -> "load.dependent"
    CompareSwap {} -> "cas"
    AtomicRmw op _ _ _ _ -> atomicOpName op
    Fence _ -> "fence"
    PtrAdd _ _ -> "ptr.add"
    StackAlloc _ _ -> "stack.alloc"
    GlobalGet _ -> "global.get"
    GlobalSet _ _ -> "global.set"
    Call _ _ -> "call"
    CallIndirect {} -> "call.indirect"

-- Rendering

renderSymbol :: Symbol -> Text
renderSymbol = renderDoc . prettySymbol

renderVar :: Var -> Text
renderVar = renderDoc . prettyVar

renderLabel :: Label -> Text
renderLabel = renderDoc . prettyLabel

renderType :: Type -> Text
renderType = renderDoc . prettyType

renderTypes :: [Type] -> Text
renderTypes types = renderDoc ("(" <> hsep (punctuate comma (map prettyType types)) <> ")" :: Doc ())

renderOperand :: Operand -> Text
renderOperand operand =
  case operand of
    OperandVar var -> renderVar var
    OperandLiteral literal -> renderDoc (prettyLiteral literal)

renderConvention :: CallingConvention -> Text
renderConvention convention =
  case convention of
    AihcConvention -> "aihc"
    CConvention -> "c"

tshow :: (Show a) => a -> Text
tshow = T.pack . show
