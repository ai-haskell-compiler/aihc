-- | The steps of a checked unit from System FC to its object files.
module Aihc.Cli.Install.Backend
  ( measureTime,
    withOtherTime,
    renderBackendPhaseTotals,
    configMergeCheck,
    desugarCheckedModules,
    compileUnitFcModules,
    optimizeUnitFcModules,
    optimizeFcProgram,
    ModuleFcTimes (..),
    renderModuleFcTimes,
    noLiveProbe,
    liveHeapProbe,
    compileFcModules,
  )
where

import Aihc.Cli.Backend (compileGrinToFor)
import Aihc.Cli.CapiStub (CapiStubOptions (..))
import Aihc.Cli.LiveHeap (measureLiveHeap, renderLiveHeap)
import Aihc.Cli.OptimizationPlan (unoptimizedPasses)
import Aihc.Cli.StageReport (stageClockNSec)
import Aihc.Cli.TaskGraph (renderDuration)
import Aihc.Fc (DesugarConfig (..), FcDesugarResult (..))
import Aihc.Fc qualified as Fc
import Aihc.Fc.Coverage qualified as Coverage
import Aihc.Grin qualified as Grin
import Aihc.Lir.Lower qualified as Lower
import Aihc.Native (OptimizationLevel (..), backendCompiler, renderOptimizationLevel)
import Aihc.Native.Emit (ModuleParts, newNativeSteps, readNativeSteps)
import Aihc.Prim.Wiring (primTcWiring)
import Aihc.Resolve (PackageId (..))
import Aihc.Tc (MergeCheck (..), TcModuleIdentity (..), tcModuleBindings)
import Aihc.Tc.Syntax qualified as TcSyntax
import Control.Concurrent (getNumCapabilities)
import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (foldM, forM, forM_, unless, void, when)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Word (Word64)
import GHC.Profiling.Eras (getUserEra, incrementUserEra)
import Prettyprinter (defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.String (renderString)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile)
import System.FilePath (takeDirectory)
import Aihc.Cli.Install.Types
  ( BackendPhaseTimings (..),
    CompileObservation (..),
    FcModule (..),
    LiveProbe,
    LowerTimings (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PendingBackend (..),
    PhaseOutput (..),
    enumeratesObjects,
    keepsLirText,
  )
import Aihc.Cli.Install.Tools
  ( CapiStubOutput (..),
    runTool,
    withFinalNewline,
  )
import Aihc.Cli.Install.Source
  ( primKinds,
  )
import Aihc.Hackage.Util (removeFileIfExists)

measureTime :: IO a -> IO (a, Word64)
measureTime action = do
  start <- stageClockNSec
  value <- action
  end <- stageClockNSec
  pure (value, end - start)

withOtherTime :: Word64 -> Word64 -> BackendPhaseTimings -> BackendPhaseTimings
withOtherTime started ended timings =
  timings
    { backendOtherNs = extra
    }
  where
    accounted = backendDesugarNs timings + backendOptimizeNs timings + backendGrinNs timings + backendNativeNs timings
    elapsed = ended - started
    extra
      | elapsed > accounted = elapsed - accounted
      | otherwise = 0

renderBackendPhaseTotals :: BackendPhaseTimings -> String
renderBackendPhaseTotals timings =
  unlines
    [ "desugar total: " <> renderDuration (backendDesugarNs timings),
      "optimize total: " <> renderDuration (backendOptimizeNs timings),
      "grin total: " <> renderDuration (backendGrinNs timings),
      "native total: " <> renderDuration (backendNativeNs timings),
      "other total: " <> renderDuration (backendOtherNs timings)
    ]

-- | Whether the interface merges of a compile verify the sides against
-- each other. The check costs a comparison of every fact two merged
-- interfaces share, so it runs under @--lint@ and nowhere else.
configMergeCheck :: ModuleCompileConfig -> MergeCheck
configMergeCheck config
  | compileLint config = CheckMergedFacts
  | otherwise = TrustMergedFacts

-- | Desugar the checked modules of a unit to System FC, lint it when asked,
-- and write it when a later build or a @--lto@ link reads it. This is the
-- last phase that sees the Haskell AST.
--
-- With @--coverage@, it also writes the @.mix@ file of each module. The
-- file names the source of the module, relative to the root of its
-- package.
desugarCheckedModules :: ModuleCompileConfig -> (String -> IO ()) -> PackageId -> Fc.DesugarFacts -> (Text -> ModuleOutputPaths) -> (Text -> FilePath) -> (Text -> Bool) -> Map.Map Text DesugarConfig -> [TcSyntax.Module] -> IO [FcModule]
desugarCheckedModules config verbose primIdentity interface outputPaths sourceFile unoptimized desugarConfigs checkedModules = do
  let moduleNames = map (fromMaybe "Main" . TcSyntax.moduleName) checkedModules
  do
    let kinds = primKinds primIdentity
        -- A module the resolver did not report on keeps every name public.
        desugarConfig name =
          Map.findWithDefault (Fc.allPublicDesugarConfig kinds primIdentity) name desugarConfigs
        -- Each module is desugared against its own bindings; the rest of
        -- the unit reaches it through the interface.
        desugarResults =
          [ Fc.desugarModuleFcWith (desugarConfig name) (tcModuleBindings (primTcWiring primIdentity) checked) interface checked
          | (name, checked) <- zip moduleNames checkedModules
          ]
        desugarErrors =
          [ T.unpack name <> ": " <> err
          | (name, result) <- zip moduleNames desugarResults,
            err <- dsErrors result
          ]
    unless (all dsSuccess desugarResults) (ioError (userError ("FC generation failed: " <> unlines desugarErrors)))
    forM_ (zip moduleNames desugarResults) $ \(name, result) ->
      forM_ (dsCoverage result) $ \coverage -> do
        let path = outputMixPath (outputPaths name)
        createDirectoryIfMissing True (takeDirectory path)
        TIO.writeFile path (Coverage.renderMix (sourceFile name) coverage)
        verbose ("Write coverage boxes: " <> T.unpack name <> ", " <> show (length (Coverage.coverageBoxes coverage)) <> " boxes")
    -- The FC waits in memory for the backend, so equal names and types
    -- are made one object each before it is kept.
    let homes = [Just (Fc.OriginTop package name) | checked <- checkedModules, let TcModuleIdentity package name = Fc.resolvedModuleOrigin checked]
        -- A module that publishes an interface makes public the private
        -- values that the interface names and cannot copy.
        expose = if interfaces then Fc.exposeInterfaceHelpers primIdentity Fc.defaultInterfacePolicy else id
        fcModules = zipWith3 (\name home program -> FcModule name home (unoptimized name) program) moduleNames homes (map (expose . Fc.shareProgram . dsProgram) desugarResults)
    fcErrors <-
      fmap concat $
        forM fcModules $ \fcModule -> do
          when lint (verbose ("Lint FC: " <> T.unpack (fcModuleName fcModule)))
          let errors = [(fcModuleName fcModule, err) | err <- Fc.lintProgram primIdentity (fcProgram fcModule)]
          when lint (void (evaluate (length errors)))
          pure errors
    let fcReport = ["    " <> T.unpack name <> ": " <> show err | (name, err) <- fcErrors]
    when lint $
      unless (null fcErrors) $
        ioError
          ( userError
              ( unlines
                  ( ["FC lint failed:"]
                      <> fcReport
                  )
              )
          )
    -- A @--lto@ build keeps the System FC of every module: it is what the
    -- executable compiles.
    when (keepCore || lto) (mapM_ writeFcModule fcModules)
    -- The interface of a module comes from the program of the desugarer,
    -- and not from the optimized program: the body that an INLINE pragma
    -- offers is the body of the source, as it is in GHC. The modules
    -- below this one read these files.
    --
    -- Another package can read interfaces when this package writes none. It
    -- must not find the interface of an earlier build, because that body
    -- can be old.
    mapM_ (if interfaces then writeInterface else removeInterface) fcModules
    -- The FC is forced here so that no thunk into the checked AST leaves
    -- with it.
    evaluate (force fcModules)
  where
    keepCore = compileKeepCore config
    lint = compileLint config
    lto = compileLto config
    interfaces = compileModuleInterfaces config

    writeInterface fcModule = do
      let name = fcModuleName fcModule
          path = outputInterfacePath (outputPaths name)
          offered = Fc.moduleInterface primIdentity Fc.defaultInterfacePolicy (fcProgram fcModule)
      createDirectoryIfMissing True (takeDirectory path)
      BL.writeFile path (Fc.encodeProgram offered)
      verbose ("Write FC interface: " <> T.unpack name <> ", " <> show (length (Fc.programDecls offered)) <> " declarations")

    removeInterface fcModule = do
      let path = outputInterfacePath (outputPaths (fcModuleName fcModule))
      exists <- doesFileExist path
      when exists (removeFile path)

    writeFcModule fcModule = do
      let name = fcModuleName fcModule
          path = outputFcPath (outputPaths name)
      Fc.writeProgramFile path (fcProgram fcModule)
      verbose ("Write FC: " <> T.unpack name)

-- | Compile the System FC of a unit to objects, and its capi wrappers
-- beside them. Only the FC and the rendered wrappers come in: the frontend
-- state of the unit is gone.
--
-- The result also has the time of each FC step of each module, in the
-- order of the unit. The times are zero when the build prints no timings
-- and writes no timing report. See 'ModuleFcTimes'.
compileUnitFcModules :: PackageId -> ModuleCompileConfig -> CapiStubOptions -> (String -> IO ()) -> (Text -> ModuleOutputPaths) -> [Fc.Program] -> ModuleParts -> PendingBackend -> IO (BackendPhaseTimings, [CapiStubOutput], [ModuleFcTimes])
compileUnitFcModules primPackage config capiOptions verbose outputPaths interfaces moduleParts pending = do
  (optimizeNs, grinNs, nativeNs, nativeSteps, moduleTimes) <-
    if lto
      then pure (0, 0, 0, Map.empty, [])
      else do
        -- With @--print-timings@ and one capability, a full collection
        -- after each step gives the live heap. The time of these
        -- collections is not a part of the optimize stage.
        --
        -- With more capabilities, the build does no such collection. A
        -- full collection stops all the capabilities, thus each step of
        -- each other module waits for it, and its time includes the wait.
        -- With a collection after each step of each module, the reinstall
        -- of text took three times longer, and its native stage time
        -- became four times larger. Also, the live heap of a parallel
        -- build is the heap of all the units that compile at that time.
        probeNs <- newIORef 0
        capabilities <- getNumCapabilities
        let probe
              | printing && capabilities == 1 = do
                  (live, elapsed) <- measureTime liveHeapProbe
                  modifyIORef' probeNs (+ elapsed)
                  pure live
              | otherwise = noLiveProbe
        ((optimized, times), optimizeElapsed) <- measureTime (optimizeUnitFcModules primPackage config probe verbose outputPaths interfaces (pendingFcModules pending))
        probed <- readIORef probeNs
        lowered <- compileFcModules primPackage config noLiveProbe verbose outputPaths moduleParts optimized
        pure (optimizeElapsed - min optimizeElapsed probed, lowerGrinNs lowered, lowerNativeNs lowered, lowerNativeSteps lowered, times)
  -- The wrappers are part of the native phase: they are the last sources the
  -- backend writes for a unit. The finish of the package compiles the
  -- wrappers of all its modules together; see 'compileCapiWrappers'.
  (capiOutputs, capiNs) <- measureTime (concat <$> mapM (uncurry buildCapiStub) (pendingCapiStubs pending))
  pure
    ( BackendPhaseTimings
        { backendDesugarNs = 0,
          backendOptimizeNs = optimizeNs,
          backendGrinNs = grinNs,
          backendNativeNs = nativeNs + capiNs,
          backendOtherNs = 0,
          backendNativeSteps = nativeSteps
        },
      capiOutputs,
      moduleTimes
    )
  where
    lto = compileLto config
    printing = isJust (compilePrintTimings config)

    -- The C wrappers of a module's capi imports are compiled beside its
    -- object and archived with it, so a module that declares none must leave
    -- no wrapper object behind for the archive to pick up.
    buildCapiStub name stub = do
      let paths = outputPaths name
      -- An earlier aihc compiled the wrappers of each module to their own
      -- object. Those objects are not part of a link now.
      mapM_ removeFileIfExists [outputCapiObjectPath paths, outputCapiDependencyPath paths]
      case stub of
        Nothing -> do
          removeFileIfExists (outputCapiSourcePath paths)
          pure []
        Just source -> do
          createDirectoryIfMissing True (takeDirectory (outputCapiSourcePath paths))
          TIO.writeFile (outputCapiSourcePath paths) source
          verbose ("Write capi wrappers: " <> T.unpack name)
          pure [CapiStubOutput name]

-- | Run the System FC passes of the plan on each module of a unit, and remove
-- the parts that came from the interfaces. The result also has the time of
-- each FC step of each module.
--
-- Each module is inlined on its own: the program is not known here. The
-- modules of a unit are optimized in the order the unit holds them, and each
-- one reads the interfaces of the modules it imports. A module of the same
-- unit is in a cycle with this one, so it offers nothing: its own passes have
-- not run.
optimizeUnitFcModules :: PackageId -> ModuleCompileConfig -> LiveProbe -> (String -> IO ()) -> (Text -> ModuleOutputPaths) -> [Fc.Program] -> [FcModule] -> IO ([FcModule], [ModuleFcTimes])
optimizeUnitFcModules primPackage config probe verbose outputPaths interfaces fcModules =
  fmap unzip . forM fcModules $ \fcModule -> do
    let name = fcModuleName fcModule
        -- A module that asks for no optimization gets the passes of
        -- @-O0@, which read no interfaces. A build without passes
        -- stays a build without passes.
        unoptimized = fcModuleUnoptimized fcModule
        moduleConfig
          | unoptimized, not (null (compilePasses config)) = config {compilePasses = unoptimizedPasses}
          | otherwise = config
        moduleIndex
          | unoptimized = Fc.interfaceIndex primPackage []
          | otherwise = index
        grafted = Fc.graftIndexed moduleIndex (fcProgram fcModule)
        env = Fc.PassEnv {Fc.envPrimPackage = primPackage, Fc.envHome = fcModuleHome fcModule, Fc.envRoots = Nothing, Fc.envImported = Fc.graftedExported grafted, Fc.envRemarks = compileRemarks config}
    unless (null interfaces) $
      verbose ("Graft FC interfaces: " <> T.unpack name <> ", " <> show (Set.size (Fc.graftedExported grafted) + Set.size (Fc.graftedPrivate grafted)) <> " values")
    -- The graft is lazy. With @--print-timings@, it is forced here,
    -- so that its time is not counted in the first pass.
    graft <-
      if printing
        then do
          (_, elapsed) <- measureTime (evaluate (force (Fc.graftedProgram grafted)))
          live <- probe
          pure (Just (elapsed, live))
        else pure Nothing
    -- The passes keep the names of the graft, and not its program,
    -- so that no pass keeps the first program in the heap.
    let graftedNames = grafted {Fc.graftedProgram = (Fc.graftedProgram grafted) {Fc.programDecls = []}}
    (program, finalGraft, passes) <- optimizeFcProgram env moduleConfig probe verbose name (outputRemarksPath (outputPaths name)) (Just (moduleIndex, graftedNames)) (Fc.graftedProgram grafted)
    let allGrafted = fromMaybe graftedNames finalGraft
    unless (null interfaces) $
      verbose ("Graft FC interfaces in all passes: " <> T.unpack name <> ", " <> show (Set.size (Fc.graftedExported allGrafted) + Set.size (Fc.graftedPrivate allGrafted)) <> " values")
    (stripped, stripElapsed) <- measureTimeWhen timed $ do
      let stripped = Fc.stripInterfaces primPackage allGrafted program
      lintOptimized primPackage config "strip interfaces" name stripped
      evaluate (force stripped)
    stripLive <- probe
    pure (fcModule {fcProgram = stripped}, ModuleFcTimes name graft passes (stripElapsed, stripLive))
  where
    printing = isJust (compilePrintTimings config)
    timed = configTimesPasses config
    -- The modules of the unit read the same interfaces, so the unit
    -- indexes them one time.
    index = Fc.interfaceIndex primPackage interfaces

-- | Run the System FC passes of the plan on a program, in order. The
-- environment names the scope: the module of a per-module plan, or the
-- roots of a whole program. Each pass is logged under @--verbose@ and the
-- program is linted after each under @--lint@.
--
-- The passes come from the plan of the level; nothing here reads the
-- level. See @docs/optimization.md@.
--
-- The passes copy foreign calls, so the result gets the canonical foreign
-- call types: equal calls are equal values.
--
-- The result also has the time of each pass, in the order of the plan,
-- and the live heap that the probe gives after the pass.
-- The times are zero when the build prints no timings and writes no
-- timing report. The program is forced after each pass, so the work of a
-- pass is not counted in the pass that comes after it.
optimizeFcProgram :: Fc.PassEnv -> ModuleCompileConfig -> LiveProbe -> (String -> IO ()) -> Text -> FilePath -> Maybe (Fc.InterfaceIndex, Fc.Grafted) -> Fc.Program -> IO (Fc.Program, Maybe Fc.Grafted, [(Text, Word64, Maybe Word64)])
optimizeFcProgram env0 config probe verbose name remarksPath graft0 input = do
  (output, finalGraft, _, reports, times) <- foldM step (Fc.startPasses input, fmap snd graft0, env0, [], []) (compilePasses config)
  writeRemarks (reverse reports)
  pure (Fc.canonicalForeignCalls (finish (Fc.passProgram output)), finalGraft, reverse times)
  where
    -- The caller strips a program with a graft, and the strip prunes the
    -- imports. See 'Fc.stripInterfaces'.
    finish
      | isJust graft0 = id
      | otherwise = Fc.finishPasses (compilePasses config)
    primPackage = Fc.envPrimPackage env0
    timed = configTimesPasses config
    -- Before a pass that can copy an imported body, the offered bodies
    -- that the program reaches now come in. See 'Fc.graftMore'. The
    -- graft is part of the time of the pass.
    graftFor pass current@(state, grafted, env) =
      case (graft0, grafted) of
        (Just (index, _), Just earlier) ->
          let (env', grafted', state') = Fc.graftBeforePass index pass (env, earlier, state)
           in (state', Just grafted', env')
        _ -> current
    step (state0, grafted0, env1, reports, times) pass = do
      let (state, grafted, env) = graftFor pass (state0, grafted0, env1)
      -- The graft is evaluated here. A whole program has no graft, thus no
      -- pass reads this value. An unevaluated value keeps the triple of
      -- this step, and the triple keeps the state before this pass. The
      -- value of the next step keeps this value. Then the state of each
      -- pass stays in the heap until the last pass ends.
      () <$ evaluate (maybe () (`seq` ()) grafted)
      -- Each state is evaluated completely before the next pass runs. A
      -- part that is not evaluated keeps the input and the state of its
      -- pass. See 'Fc.forcePassState'.
      -- Each pass starts an era of the heap census by era.
      nextHeapEra
      -- With the interfaces of the modules below, an inliner pass can
      -- also copy an offered body that the graft did not give.
      let runPass = maybe Fc.runPass (Fc.runGraftedPass . fst) graft0
          run = evaluate (runPass env {Fc.envRemarks = compileRemarks config} pass state) >>= \result@(next, _) -> result <$ evaluate (Fc.forcePassState next)
      ((state', report), elapsed) <- if timed then measureTime run else (,0) <$> run
      verbose (renderPassReport name report)
      -- The passes keep the imports that the program no longer reaches,
      -- and the lint rejects such an import, so the lint sees the program
      -- that the plan would give after this pass.
      lintOptimized primPackage config (T.unpack (Fc.reportPass report)) name (Fc.finishPasses [pass] (Fc.passProgram state'))
      -- The records are evaluated here, so that the list does not keep
      -- the state of each pass.
      let records = [Fc.remarkRecord name (Fc.reportPass report) (Fc.reportPhase report) (length reports) remark | compileRemarks config, remark <- Fc.reportRemarks report]
      -- A report of the inliner keeps the last state of the inliner
      -- until its remarks are read.
      () <$ evaluate (length records)
      -- The name comes from the pass and not from the report. Without
      -- --verbose, nothing evaluates the report, and the report keeps the
      -- programs before and after the pass until something reads it. A
      -- name from the report would keep the program of each pass for the
      -- rest of the build.
      let !label = Fc.passName pass
      -- The probe comes after the lint and the remarks, so it sees only
      -- what the next pass gets.
      live <- probe
      pure (state', grafted, env, records : reports, (label, elapsed, live) : times)
    -- With @--remarks@, the remarks of the passes go beside the artifacts
    -- of the unit. Without it, a file of an earlier build goes away: its
    -- remarks are not the decisions of this build.
    writeRemarks reports
      | compileRemarks config = do
          createDirectoryIfMissing True (takeDirectory remarksPath)
          TIO.writeFile remarksPath (Fc.renderRemarkFile (T.pack (renderOptimizationLevel (compileOptimization config))) name (concat reports))
          verbose ("Write remarks: " <> T.unpack name)
      | otherwise = do
          stale <- doesFileExist remarksPath
          when stale (removeFile remarksPath)

-- | Start the next era of the heap census by era. The compiler starts one
-- for each FC pass and for each backend phase: GRIN, the points-to
-- analysis, and the native object. The call adds one to a variable of the
-- runtime. It does not allocate and does not evaluate data, so it has no
-- cost when the census is off. See
-- docs/aihc-manual/src/developers/heap-eras.md.
--
-- Era zero means that the eras are off. The GHC runtime of a build without
-- profiling keeps the era at zero. Do not increment the era there: code
-- that GHC generates then writes the era into a header word that is not
-- there, and the program crashes. The aihc runtime starts the era at one.
nextHeapEra :: IO ()
nextHeapEra = do
  era <- getUserEra
  when (era > 0) (void (incrementUserEra 1))

-- | Whether a build measures the time of each FC pass: it prints timings,
-- or it writes a timing report. The measure reads the clock before and
-- after each pass. It forces nothing that the pass does not force.
configTimesPasses :: ModuleCompileConfig -> Bool
configTimesPasses config = isJust (compilePrintTimings config) || isJust (compileTimingReport config)

-- | Run the action. Measure its time only when the flag is set: else the
-- time is zero.
measureTimeWhen :: Bool -> IO a -> IO (a, Word64)
measureTimeWhen timed action
  | timed = measureTime action
  | otherwise = (,0) <$> action

-- | The time of each FC step of one module of a per-module build, and the
-- live heap after the step. A live heap is there only when the probe
-- measures it.
data ModuleFcTimes = ModuleFcTimes
  { moduleFcName :: !Text,
    -- | The graft of the interfaces. Only a build that prints timings
    -- forces the graft on its own. In other builds, the first pass does
    -- the work of the graft.
    moduleFcGraft :: !(Maybe (Word64, Maybe Word64)),
    -- | Each pass, in the order of the plan.
    moduleFcPasses :: ![(Text, Word64, Maybe Word64)],
    -- | The end of the passes and the strip of the interfaces.
    moduleFcStrip :: !(Word64, Maybe Word64)
  }

-- | The timing lines of the FC steps of one module of a per-module build.
-- Each line starts with the package and the module, because the units of a
-- parallel build print their lines in any order. A line has the live heap
-- after the step, in the form @(live heap 123.4 MiB)@. The total of the
-- passes has no live heap. In a parallel build, the live heap is the heap
-- of all the units that compile at that time.
renderModuleFcTimes :: Text -> ModuleFcTimes -> String
renderModuleFcTimes package times =
  unlines
    ( [line "graft FC interfaces" ns live | Just (ns, live) <- [moduleFcGraft times]]
        <> [line ("FC pass " <> T.unpack name) ns live | (name, ns, live) <- moduleFcPasses times]
        <> [ line "FC passes total" (sum [ns | (_, ns, _) <- moduleFcPasses times]) Nothing,
             uncurry (line "strip FC interfaces") (moduleFcStrip times)
           ]
    )
  where
    prefix = T.unpack package <> " " <> T.unpack (moduleFcName times) <> ": "
    line label ns live = prefix <> label <> ": " <> renderDuration ns <> maybe "" (\bytes -> " (live heap " <> renderLiveHeap bytes <> ")") live

-- | One log line for a pass: its name, the program, the sizes before and
-- after, and what else it counted.
renderPassReport :: Text -> Fc.PassReport -> String
renderPassReport name report =
  T.unpack (Fc.reportPass report)
    <> " FC: "
    <> T.unpack name
    <> ", size "
    <> show (Fc.reportBefore report)
    <> " -> "
    <> show (Fc.reportAfter report)
    <> (if T.null (Fc.reportDetail report) then "" else ", " <> T.unpack (Fc.reportDetail report))

lintOptimized :: PackageId -> ModuleCompileConfig -> String -> Text -> Fc.Program -> IO ()
lintOptimized primPackage config phase name program =
  when (compileLint config) $ do
    let errors = Fc.lintProgram primPackage program
    unless (null errors) (ioError (userError ("FC lint failed after " <> phase <> " " <> T.unpack name <> ":\n" <> unlines (map (("    " <>) . show) errors))))

-- | Run the heap points-to analysis on a GRIN program, apply the rewrites
-- that its result permits, and simplify the program again. The analysis
-- and its rewrites are logged under @--verbose@.
-- The probe gives the live heap after the analysis and after the
-- rewrites.
optimizeGrinPointsTo :: LiveProbe -> (String -> IO ()) -> Text -> Grin.GrinProgram -> IO (Grin.GrinProgram, PointsToFigures)
optimizeGrinPointsTo probe verbose name program = do
  (analysis, analysisNs) <- measureTime (evaluate (Grin.analyzePointsTo program) >>= traverse evaluate)
  (analysisLive, analysisProbeNs) <- measureTime probe
  case analysis of
    Nothing -> do
      verbose ("points-to GRIN: " <> T.unpack name <> ", skipped: the program holds a form that the analysis does not model")
      pure (program, PointsToFigures analysisNs analysisLive 0 Nothing analysisProbeNs)
    Just result -> do
      ((optimized, rewrites), rewriteNs) <- measureTime $ do
        let (rewritten, counts) = Grin.rewriteWithPointsTo result program
        finished <- either (ioError . userError . ("GRIN points-to rewrite failed: " <>)) pure (Grin.finishGrinProgram rewritten)
        arrays <- either (ioError . userError . ("GRIN array loop or unused parameter rewrite failed: " <>)) pure (Grin.finishGrinProgram (Grin.removeUnusedParameters (Grin.optimizeArrayLoops finished)))
        bundled <- either (ioError . userError . ("GRIN argument bundle rewrite failed: " <>)) pure (Grin.finishGrinProgram (Grin.bundleFetchedArguments arrays))
        (,) bundled <$> evaluate counts
      verbose (renderPointsToReport name (Grin.pointsToStats result) rewrites analysisNs rewriteNs)
      (rewriteLive, rewriteProbeNs) <- measureTime probe
      pure (optimized, PointsToFigures analysisNs analysisLive rewriteNs rewriteLive (analysisProbeNs + rewriteProbeNs))

-- | The time and the live heap of the points-to analysis and of its
-- rewrites, and the time of the probes.
data PointsToFigures = PointsToFigures !Word64 !(Maybe Word64) !Word64 !(Maybe Word64) !Word64

-- | One log line for the points-to analysis: how long the analysis and the
-- rewrites took, how much work the solver did, and the number of rewrites
-- of each kind.
renderPointsToReport :: Text -> Grin.PointsToStats -> Grin.PointsToRewrites -> Word64 -> Word64 -> String
renderPointsToReport name stats rewrites analysisNs rewriteNs =
  "points-to GRIN: "
    <> T.unpack name
    <> ", analysis "
    <> renderDuration analysisNs
    <> " ("
    <> show (Grin.statsIterations stats)
    <> " iterations, "
    <> show (Grin.statsVariables stats)
    <> " variables, "
    <> show (Grin.statsSetNodes stats)
    <> " set nodes, "
    <> show (Grin.statsLocations stats)
    <> " locations, "
    <> show (Grin.statsSharedLocations stats)
    <> " shared, "
    <> show (Grin.statsSingleEntryThunks stats)
    <> " single-entry thunks, "
    <> show (Grin.statsWidenedNodes stats)
    <> " widened, "
    <> show (Grin.statsMergedNodes stats)
    <> " merged), rewrites "
    <> renderDuration rewriteNs
    <> " ("
    <> show (Grin.rewritesDeadAlternatives rewrites)
    <> " dead alternatives, "
    <> show (Grin.rewritesEvaluatedEvals rewrites)
    <> " evals of values, "
    <> show (Grin.rewritesDirectCalls rewrites)
    <> " direct calls, "
    <> show (Grin.rewritesSingleEntryEvals rewrites)
    <> " single-entry evals, "
    <> show (Grin.rewritesFetchedCases rewrites)
    <> " fetched cases)"

-- | The probe of a build that does not measure the live heap. It does
-- nothing.
noLiveProbe :: LiveProbe
noLiveProbe = pure Nothing

-- | The probe of a build that measures the live heap: a full collection.
-- See 'measureLiveHeap'.
liveHeapProbe :: LiveProbe
liveHeapProbe = Just <$> measureLiveHeap

-- | Lower System FC modules to objects: GRIN, then Lir, then the object of
-- the target. A module with no declarations gets an empty object. Returns
-- the time of each phase. The object backends write a large module in
-- parts. The additional threads of the parts of a build use only the slots
-- that no task of the graph uses. Thus the parts do not delay other
-- modules, and the last large modules of a build use all the slots. The
-- object does not depend on the threads. See 'compileGrinToFor'.
compileFcModules :: PackageId -> ModuleCompileConfig -> LiveProbe -> (String -> IO ()) -> (Text -> ModuleOutputPaths) -> ModuleParts -> [FcModule] -> IO LowerTimings
compileFcModules primPackage config probe verbose outputPaths moduleParts = foldM compileOne mempty
  where
    keepGrin = compileKeepGrin config
    keepNative = compileKeepNative config
    -- The Lir text is written for @--keep-lir@, and on a target whose
    -- native source is that same text for @--keep-native@ as well.
    keepLir = keepsLirText config
    target = compileTarget config
    -- Only an @-O2@ build copies small continuations into their callers.
    -- The other levels do not, because the copies make the code larger. An
    -- @-O0@ or @-O1@ build also does not copy the fast paths of evaluation
    -- into each force site. At @-O1@, the two copies took more time to
    -- compile than they saved in the compiler. See
    -- 'Lower.moduleInlineForce'.
    lirSettings =
      Lower.ModuleSettings
        { Lower.moduleCheckPrimBounds = compileCheckPrimBounds config,
          Lower.moduleProfileAllocations = compileProfileAllocations config,
          Lower.moduleTicky = compileTicky config,
          Lower.moduleFuzz = compileFuzz config,
          Lower.moduleProfileCostCentres = compileProfile config,
          Lower.moduleInfoTableMap = compileInfoTableMap config,
          Lower.moduleCopyContinuations = compileOptimization config == O2,
          Lower.moduleInlineForce = compileOptimization config `elem` [O2, Os],
          Lower.moduleHeapEras = compileProfile config,
          Lower.moduleSimplify = compileOptimization config /= O0,
          Lower.moduleDebugSymbols = compileDebugSymbols config
        }
    -- Only the name and the program of the module go to the lowering.
    -- After the lowering, nothing refers to the module, so the collector
    -- can free its System FC while GRIN, Lir, and the object are made. An
    -- observer keeps the System FC, because it receives it.
    compileOne total fcModule = do
      let !name = fcModuleName fcModule
          program = fcProgram fcModule
      timings <-
        if null (Fc.programDecls program)
          then do
            (_, elapsed) <- measureTime (writeEmptyModule name)
            pure mempty {lowerNativeNs = elapsed}
          else do
            let !observeFc = (\observe plain cps gc -> observe (phaseOutput name program plain cps gc)) <$> compileObserver config
            ((plainProgram, cpsProgram, gcProgram, PointsToFigures analysisNs analysisLive rewriteNs rewriteLive probeNs), grinElapsed) <- measureTime (lowerGrinModule name program)
            -- The probes of the points-to phases ran in the GRIN time, so
            -- their time is removed from it.
            grinLive <- probe
            forM_ observeFc $ \observe -> observe plainProgram cpsProgram gcProgram
            nextHeapEra
            steps <- if configTimesPasses config then Just <$> newNativeSteps stageClockNSec else pure Nothing
            (_, nativeElapsed) <- measureTime (writeModule steps name gcProgram)
            nativeLive <- probe
            stepTimes <- maybe (pure []) readNativeSteps steps
            pure (LowerTimings (grinElapsed - min grinElapsed probeNs) analysisNs rewriteNs nativeElapsed grinLive analysisLive rewriteLive nativeLive (Map.fromList stepTimes))
      pure $! total <> timings

    phaseOutput name program plainProgram cpsProgram gcProgram =
      ObservedPhases
        PhaseOutput
          { phasePackage = Nothing,
            phaseModule = name,
            phaseFc = program,
            phaseGrin = plainProgram,
            phaseCpsGrin = Grin.cpsGrinProgram cpsProgram,
            phaseGcGrin = gcProgram,
            phaseLirSettings = lirSettings
          }

    writeModule steps name gcProgram = do
      let paths = outputPaths name
      createDirectoryIfMissing True (takeDirectory (outputObjectPath paths))
      wroteSource <- compileGrinToFor (compileCodeModel config) (Just moduleParts) steps (compileLint config) lirSettings target (if keepLir then Just (outputLirPath paths) else Nothing) gcProgram (outputNativePath paths) (outputObjectPath paths)
      when keepLir (verbose ("Write Lir: " <> T.unpack name))
      when wroteSource (verbose ("Write native source: " <> T.unpack name))
      when wroteSource $ do
        (compiler, arguments) <- backendCompiler target
        runTool compiler (arguments <> ["-c", outputNativePath paths, "-o", outputObjectPath paths])
        unless keepNative (removeFile (outputNativePath paths))
      verbose ("Write object: " <> T.unpack name)

    writeEmptyModule name = do
      let paths = outputPaths name
      createDirectoryIfMissing True (takeDirectory (outputObjectPath paths))
      BS.writeFile (outputObjectPath paths) ""
      when (compileKeepGrin config) $ do
        writeFile (outputGrinPath paths) ""
        writeFile (outputCpsGrinPath paths) ""
        writeFile (outputGcGrinPath paths) ""
      when keepLir (writeFile (outputLirPath paths) "")
      when keepNative (writeFile (outputNativePath paths) "")
      verbose ("Write empty object: " <> T.unpack name)

    lowerToGrin
      -- A thunk of a compact program has no name of its own, thus a build
      -- for a debugger or a profiler does not have a compact program.
      | compileOptimization config == O0,
        not (compileInfoTableMap config || compileProfile config || compileDebugSymbols config || compileTicky config || compileProfileAllocations config) =
          Grin.lowerCompactProgram
      | otherwise = Grin.lowerProgram
    lowerGrinModule name program = do
      let paths = outputPaths name
      verbose ("Lower GRIN: " <> T.unpack name)
      nextHeapEra
      loweredProgram <- either (ioError . userError . ("GRIN generation failed: " <>)) pure (lowerToGrin primPackage program)
      (plainProgram, pointsTo) <-
        if compileGrinPointsTo config
          then nextHeapEra >> optimizeGrinPointsTo probe verbose name loweredProgram
          else pure (loweredProgram, PointsToFigures 0 Nothing 0 Nothing 0)
      when (compileLint config) $ do
        let plainErrors = Grin.lintProgram plainProgram
        unless (null plainErrors) (ioError (userError ("GRIN lint failed in " <> T.unpack name <> ": " <> show plainErrors)))
      when keepGrin $ do
        writeGrinFile (outputGrinPath paths) plainProgram
        verbose ("Write GRIN: " <> T.unpack name)
      cpsProgram <- either (ioError . userError . ("CPS-GRIN generation failed: " <>) . show) pure (convertCps plainProgram)
      when keepGrin $ do
        writeGrinFile (outputCpsGrinPath paths) (Grin.cpsGrinProgram cpsProgram)
        verbose ("Write CPS-GRIN: " <> T.unpack name)
      -- The program is evaluated here, so that its time is GRIN time and not
      -- native time.
      gcProgram <- evaluate (Grin.mergeIdenticalFunctions (Grin.lowerGc cpsProgram))
      when (compileLint config) $ do
        let gcErrors = Grin.lintGcProgram gcProgram
        unless (null gcErrors) (ioError (userError ("GC-GRIN lint failed in " <> T.unpack name <> ": " <> show gcErrors)))
      when keepGrin $ do
        writeGrinFile (outputGcGrinPath paths) (Grin.gcGrinProgram gcProgram)
        verbose ("Write GC-GRIN: " <> T.unpack name)
      pure (plainProgram, cpsProgram, gcProgram, pointsTo)

    -- A thunk that updates itself needs the whole program and pointer tags.
    convertCps program
      | enumeratesObjects config =
          -- The new entries have variables that the first analysis does not
          -- know, thus the program with the entries gets its own analysis.
          -- The dispatchers make copies of a function different, thus the
          -- merge comes first.
          let (separate, entries) = Grin.separateThunkEntries (Grin.mergeIdenticalPlainFunctions program)
              pointsTo = Grin.analyzePointsTo separate
              (enumerated, dispatch) = Grin.enumerateEvalApply pointsTo entries separate
              registers
                | compileGrinNodeResults config = Grin.returnNodesInRegisters pointsTo enumerated
                | otherwise = enumerated
           in Grin.toCpsGrinWith (Grin.ThunkUpdates (Grin.restrictDispatch registers dispatch)) registers
      | otherwise = Grin.toCpsGrin program

    writeGrinFile path program = do
      createDirectoryIfMissing True (takeDirectory path)
      writeFile path (withFinalNewline (renderString (layoutPretty defaultLayoutOptions (Grin.prettyProgram program))))
