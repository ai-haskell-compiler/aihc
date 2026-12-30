{-# LANGUAGE OverloadedStrings #-}

-- | The tables and the counters of profiles, coverage, fuzz tests and ticky
-- reports.
module Aihc.Lir.Lower.Instrument
  ( profileContinuation,
    storeCostCentreEntry,
    lowerCostCentres,
    lowerInfoSources,
    countAllocation,
    lowerAllocationProfile,
    countTickyEntry,
    adjustTickyEntry,
    countFuzzEdge,
    countCoverageTick,
    lowerCoverageTables,
    lowerTickyTable,
  )
where

import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (LowerTarget (..), ModuleSettings (..))
import Aihc.Lir.Lower.Layout (capabilityIndexOffset, capabilityProfileCodeOffset, capabilityProfileFrameOffset, coverageRegisteredOffset, tickyLineBytes, tickyTableCountsOffset)
import Aihc.Lir.Lower.Env (InfoSource (..), LowerEnv (..))
import Aihc.Lir.Lower.Program (functionNameParts)
import Aihc.Lir.Lower.Monad (LowerM, Typed (..), UnitState (..), beginBlock, beginColdBlock, emit, emitItem, emitValue, envSettings, fresh, freshLabel, getsUnit, modifyUnit, requireExternData, targetM, terminate)
import Aihc.Lir.Lower.Object (callRuntime, currentCapability, loadSlot, storeSlot)
import Aihc.Lir.Lower.Info (costCentreSymbol)
import Aihc.Lir.Syntax
import Control.Monad (forM, forM_, unless, when)
import Data.Bits (shiftR, xor, (.&.))
import Data.ByteString qualified as BS
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64, Word8)

-- | The continuation of a function as the profilers see it: the hidden
-- continuation parameter of a computation, or the parent of a
-- continuation. The CPS pass gives the parent of a continuation the name of
-- the hidden parameter of its function, and a continuation can take it at
-- any position. See 'moduleProfileCostCentres'.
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
-- 'moduleProfileCostCentres'.
storeCostCentreEntry :: FunctionName -> Maybe Var -> LowerM ()
storeCostCentreEntry name continuation = do
  target <- targetM
  capability <- currentCapability
  forM_ continuation $ \var ->
    emit [] (Store Ptr (OperandVar var) (byteAddress capability (capabilityProfileFrameOffset target)) (wordAlignment 1))
  descriptor <- costCentreSymbol name
  emit [] (Store Ptr (OperandLiteral (LitSymbol descriptor)) (byteAddress capability (capabilityProfileCodeOffset target)) (wordAlignment 1))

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

-- | Add one object of the given words to the allocation counter of an info
-- table. The counters are pairs of words, the objects and the words, in the
-- order the info tables first occur. See 'moduleProfileAllocations'.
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
-- count of each function and capability tests it. See 'moduleTicky' and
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
-- in a unit with 'moduleFuzz'. This is the edge coverage of AFL. Each place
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
  when (moduleFuzz (envSettings env)) $ do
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
