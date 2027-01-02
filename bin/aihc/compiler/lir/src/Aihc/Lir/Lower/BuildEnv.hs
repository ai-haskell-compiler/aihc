{-# LANGUAGE OverloadedStrings #-}

-- | The environment and the first state for a GRIN program.
module Aihc.Lir.Lower.BuildEnv
  ( initialLowerState,
    envSymbol,
    lowerEnvironment,
    frameCode,
    updateFrameEntry,
  )
where

import Aihc.Grin.Analysis (freeExprVars)
import Aihc.Grin.Cps (ContinuationFrameKind (..))
import Aihc.Grin.Gc (GcGrinProgram, gcContinuationFrames, gcContinuationFunctions, gcEnumeration, gcFunctionContinuations, gcGrinProgram, gcThunkLayout, gcUpdatingThunks, nodeWords, thunkOwnerWords)
import Aihc.Grin.Parallel (evaluateFacts)
import Aihc.Grin.Srt
import Aihc.Grin.Syntax
import Aihc.Lir.Lower.Options (FrameWord (..), LowerOptions (..), LowerTarget (..))
import Aihc.Lir.Lower.Layout (closurePointerTag, constructorPointerTag, enterStubSymbol, functionSymbol, globalSymbol, headerKindShift, headerNumberShift, headerTagBit, repType, runtimeObjectNode, runtimeObjectPartialConstructor, updateFrameInfo)
import Aihc.Lir.Lower.Env (ConstructorStage (..), InfoSource (..), LowerEnv (..), RuntimeEnter (..), RuntimeInfo (..), RuntimeInfoKey (..))
import Aihc.Lir.Lower.Program (calledFunctions, constructorStageSymbol, costCentreFunction, directFrameEntries, directThunkEntries, inParameterOrder, privateParameterPositions, programIdentityCaseConstructors, programNodes, requiredNodeConstructorInfos, runtimeInfoFunctionName, runtimeInfoKeyFields, runtimeInfoKeyLayout, runtimeInfoKeyNext, runtimeInfoKeyObjectKind, runtimeInfoKeyRemainingArity, runtimeInfoKeyStages, selfUpdatingThunkArity, tagPlaces, thunkEntryFields)
import Aihc.Lir.Lower.Monad (LowerState (..), UnitState (..), contextTypes)
import Aihc.Lir.Syntax
import Aihc.Native (buildAddrLiteralPool)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | The state before the first action. The symbols of the functions and
-- the externs come from the environment, which rendered each one once.
initialLowerState :: LowerOptions -> LowerEnv -> GcGrinProgram -> LowerState
initialLowerState options env gcProgram =
  LowerState
    { stateUnit =
        UnitState
          { unitTarget = lowerTarget options,
            unitSettings = lowerSettings options,
            unitCostCentres = Map.empty,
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

lowerEnvironment :: LowerOptions -> GcGrinProgram -> LowerEnv
lowerEnvironment options gcProgram =
  evaluateFacts program facts $
    LowerEnv
      { envOptions = options,
        envFunctionSymbols = functionSymbols,
        envFunctionParameters = functionParameters,
        envParameterPositions = parameterPositions,
        envContinuationFunctions = continuationFunctions,
        envFrameEntries = frameEntries,
        envThunkEntries = thunkEntries,
        envUpdatingThunks = Map.fromList [(name, (symbol, nodeWords thunkLayout (GrinNode (GrinThunk name) [GrinLitValue (GrinLitInt rep 0) | rep <- fields]))) | (ThunkRuntimeInfo name fields, symbol) <- Map.toList infoSymbols, Set.member name updatingThunks],
        envUnclaimedThunks = unclaimedThunks,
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
        envAddrLiterals = addrLiterals
      }
  where
    program = gcGrinProgram gcProgram
    -- The facts that need a walk of the program. None of them reads a
    -- later one.
    facts =
      [ staticReferences `seq` (),
        infoSymbols `seq` (),
        called `seq` (),
        functionSymbols `seq` (),
        functionParameters `seq` (),
        unclaimedThunks `seq` (),
        addrLiterals `seq` (),
        infoNumbers `seq` (),
        parameterPositions `seq` (),
        requiredConstructorInfos `seq` ()
      ]
    unclaimedThunks =
      Set.fromList
        [ grinFunctionName function
        | function <- grinFunctions program,
          Set.member (grinFunctionName function) updatingThunks,
          _ : self : _ <- [reverse (grinFunctionParameters function)],
          Set.notMember self (freeExprVars (grinFunctionBody function))
        ]
    addrLiterals = Map.fromList [(bytes, Symbol ("aihc_lir_addr_" <> T.show index)) | (index, (bytes, _)) <- zip [0 :: Int ..] (buildAddrLiteralPool program)]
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
        [ (name, Symbol ("aihc_lir_srt_" <> T.show index))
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
            <> concatMap (requiredNodeConstructorInfos . staticObjectNode) (staticReferenceObjects staticReferences)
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
    infoSymbols = Map.fromList [(key, Symbol ("aihc_lir_info_" <> T.show index)) | (index, key) <- zip [0 :: Int ..] infoKeys]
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
  where
    kind = infoObjectKind info
    fields = infoFields info
    -- A partial constructor keeps its field count in field zero.
    shape
      | length fields > 8 || kind == runtimeObjectPartialConstructor = 0
      | otherwise = foldr (\field rest -> 2 * rest + (if isPointerRuntimeRep field then 1 else 0)) 1 fields

-- | The code of the frames with the given info table.
frameCode :: LowerEnv -> Symbol -> Symbol
frameCode env info
  | info == updateFrameInfo = updateFrameEntry
  | otherwise = Map.findWithDefault (enterStubSymbol info) info (envFrameTargets env)

updateFrameEntry :: Symbol
updateFrameEntry = Symbol "aihc_lir_cps_update_entry"
