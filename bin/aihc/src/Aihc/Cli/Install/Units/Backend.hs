
-- | The task that compiles a unit to code.
module Aihc.Cli.Install.Units.Backend
  ( InterfaceReader (..),
    readUnitInterfaces,
    runBackendUnit,
    withCurrentInterfaces,
  )
where

import Aihc.Cli.BuildStamp
  ( BackendStamp (..),
    FileStamp (..),
    UnitStamp (..),
    bytesDigest,
    fileOfUsedPackage,
    filesMatchStamps,
    readStamp,
    stampExternalFiles,
    stampFiles,
    writeRecord,
    writeStamp,
  )
import Aihc.Cli.Install.Backend (ModuleFcTimes (..), compileUnitFcModules, renderModuleFcTimes, withOtherTime)
import Aihc.Cli.Install.Source (importCanBeLocal, importSelects, sourceDependencies)
import Aihc.Cli.Install.Tools (capiStubPaths, moduleOutputPaths)
import Aihc.Cli.Install.Types
  ( BackendPhaseTimings (..),
    CompileObservation (..),
    FcModule (..),
    ModuleCompileConfig (..),
    ModuleOutputPaths (..),
    PackageTaskContext (..),
    PendingBackend (..),
    PendingStamp (..),
    PhaseOutput (..),
    SourceModule (..),
    SourceUnit (..),
    TypeUnitResult (..),
    UnitId (..),
    UnitRuntime (..),
    sourceName,
    stableHash,
    unitLabel,
  )
import Aihc.Cli.Install.Units.Stamp (publishToCache, unitBackendPaths, unitCacheKey, unitRootsPath, unitStampPath, writeUnitStamp)
import Aihc.Cli.InterfaceSlice (UnitRoots (..), sliceDigest)
import Aihc.Cli.ModuleProvider (ModuleProvider, providerInterfacePaths, providerOriginInterfacePath, providerPackageRoots, providerReadInterface)
import Aihc.Cli.StageReport (Stage (..), addNativeStepTimes, addPassTimes, addStageTime, markStageReused, stageClockNSec)
import Aihc.Fc qualified as Fc
import Aihc.Native.Emit (nativeStepName)
import Aihc.Resolve (Package (..), PackageId (..))
import Control.Concurrent.STM (atomically, readTMVar)
import Control.Monad (forM_, when)
import Data.ByteString.Char8 qualified as BS8
import Data.Containers.ListUtils (nubOrdOn)
import Data.IORef (atomicModifyIORef')
import Data.IntSet qualified as IntSet
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (doesFileExist)
import System.FilePath (takeFileName, (</>))

runBackendUnit :: PackageTaskContext -> UnitRuntime -> Maybe PendingBackend -> IO ()
runBackendUnit context runtime pending = do
  started <- stageClockNSec
  result <- atomically (readTMVar (runtimeTypeResult runtime))
  case pending of
    Just backend | typeUnitSuccess result -> do
      let unitConfig = taskModuleCompileConfig context
          storePath = taskStorePath context
          package = taskResolvePackage context
          -- The backend knows the module name only, so the package of the
          -- module is added here.
          observeUnit observe observation =
            observe $ case observation of
              ObservedPhases output -> ObservedPhases output {phasePackage = Just package}
              _ -> observation
          config = unitConfig {compileObserver = observeUnit <$> compileObserver unitConfig}
      forM_ (compileObserver unitConfig) $ \observe ->
        forM_ (sourceUnitSources (runtimeUnit runtime)) $ \source ->
          observe (ObservedSource package (sourceName source) (sourceModulePath source))
      let unitCode = backendUnitDigest context backend
          startDigest = backendStartDigest context runtime unitCode
          reportReuse = do
            compileVerbose config ("Reuse backend artifacts, because the System FC did not change: " <> T.unpack (unitLabel (runtimeUnit runtime)))
            mapM_ (markStageReused (runtimeClock runtime)) [StageOptimize, StageGrin, StageNative]
      recorded <- recordedBackendStamp context backend unitCode
      -- This comparison reads no interface. The read of the interfaces takes
      -- much longer than the comparison.
      unchanged <- maybe (pure Nothing) (sameBackendStart context runtime backend startDigest) recorded
      (backendStamp, phaseTimings, moduleTimes) <- case unchanged of
        Just stamp -> (stamp, mempty, []) <$ reportReuse
        Nothing -> do
          let unit = runtimeUnit runtime
              roots = Fc.interfaceRoots (Fc.mergePrograms (map fcProgram (filter (not . fcModuleUnoptimized) (pendingFcModules backend))))
          selection <- selectInterfaces context unit roots
          let code = backendCodeDigest unitCode (selectionDigest selection)
          case recorded of
            Just stamp | backendStampCode stamp == code -> do
              reportReuse
              -- The recorded stamp can name old interface files that gave the
              -- same slice.
              pure (withSelection selection stamp {backendStampStart = startDigest}, mempty, [])
            _ -> do
              (phaseTimings, capiOutputs, moduleTimes) <-
                compileUnitFcModules
                  (taskPrimIdentity context)
                  config
                  (taskCapiStubOptions context)
                  (compileVerbose config)
                  (moduleOutputPaths storePath (compileTarget config))
                  (selectionPrograms selection)
                  (taskModuleParts context)
                  backend
              when (compilesFromSlice context) $
                writeRecord (storePath </> unitRootsPath unit) (UnitRoots roots)
              files <-
                stampFiles
                  (taskStampRoots context)
                  (unitBackendPaths config unit <> [unitRootsPath unit | compilesFromSlice context] <> capiStubPaths (compileTarget config) capiOutputs)
              pure
                ( BackendStamp
                    { backendStampOptions = taskBackendOptionsKey context,
                      backendStampStart = startDigest,
                      backendStampCode = code,
                      backendStampSlice = selectionDigest selection,
                      backendStampFiles = files,
                      backendStampExternalFiles = selectionFiles selection,
                      backendStampMissing = selectionMissing selection
                    },
                  phaseTimings,
                  moduleTimes
                )
      forM_ (pendingStamp backend) $ \stamp -> do
        files <- writeUnitStamp (taskStampRoots context) stamp (Just backendStamp)
        publishToCache context (unitCacheKey context (runtimeUnit runtime) (pendingStampInputs stamp)) (pendingStampPath stamp) files
      ended <- stageClockNSec
      let unitPhases = withOtherTime started ended phaseTimings
          clock = runtimeClock runtime
      atomicModifyIORef' (taskBackendPhaseTimings context) (\total -> (total <> unitPhases, ()))
      addStageTime clock StageOptimize (backendOptimizeNs unitPhases)
      addStageTime clock StageGrin (backendGrinNs unitPhases)
      addStageTime clock StageNative (backendNativeNs unitPhases)
      addStageTime clock StageBackendOther (backendOtherNs unitPhases)
      addNativeStepTimes clock [(nativeStepName step, ns) | (step, ns) <- Map.toList (backendNativeSteps unitPhases)]
      forM_ (compilePrintTimings config) $ \printTimings ->
        forM_ moduleTimes (printTimings . renderModuleFcTimes (packageIdText (packageId package)))
      when (isJust (compileTimingReport config)) $
        addPassTimes clock [(name, ns) | times <- moduleTimes, (name, ns, _) <- moduleFcPasses times]
    _ -> do
      ended <- stageClockNSec
      atomicModifyIORef' (taskBackendPhaseTimings context) (\total -> (total <> withOtherTime started ended mempty, ()))

-- | The digest of all that 'compileUnitFcModules' makes the outputs of a
-- unit from, apart from the options: the System FC of the unit, the text of
-- the capi wrappers, the identity of @aihc-prim@, and the slice of the
-- interfaces. The options, the target, and the identity of the compiler are
-- in 'backendOptionsKey'.
--
-- The first argument is the digest of the unit from 'backendUnitDigest', and
-- the second one is the digest of the slice.
-- The source locations are in the digests only when an output can have them.
-- Thus a change to a comment gives the same digest. The names of the local
-- variables and their numbers are in the digest. Thus the digest can change
-- when the object does not.
--
-- A store package gets an empty digest, because no build makes its outputs
-- again in place. The outputs of a build with @--lto@ are not the outputs of
-- the backend, so it gets no digest also.
backendCodeDigest :: Text -> Text -> Text
backendCodeDigest unitCode slice
  | T.null unitCode = ""
  | otherwise = T.pack (stableHash [TE.encodeUtf8 unitCode, TE.encodeUtf8 slice])

-- | Whether the source locations of the System FC can change an output.
backendSeesLocations :: PackageTaskContext -> Bool
backendSeesLocations context = compileOutputsHaveLocations config || compileDebugSymbols config
  where
    config = taskModuleCompileConfig context

-- | The part of 'backendCodeDigest' that comes from the unit and not from
-- the interfaces.
backendUnitDigest :: PackageTaskContext -> PendingBackend -> Text
backendUnitDigest context backend
  | not (taskWarnings context) || compileLto (taskModuleCompileConfig context) = ""
  | otherwise =
      T.pack . stableHash $
        concatMap moduleParts (pendingFcModules backend)
          <> [BS8.pack (show (pendingCapiStubs backend)), TE.encodeUtf8 (packageIdText (taskPrimIdentity context))]
  where
    moduleParts fcModule =
      [ TE.encodeUtf8 (fcModuleName fcModule),
        BS8.pack (show (fcModuleHome fcModule, fcModuleUnoptimized fcModule)),
        TE.encodeUtf8 (bytesDigest ((if backendSeesLocations context then Fc.encodeProgram else Fc.encodeProgramWithoutLocations) (fcProgram fcModule)))
      ]

-- | The digest of all that the search for the interfaces of a unit starts
-- from: the unit itself, the modules that it imports, the modules of the
-- package that it can read, and the packages that it can read. See
-- 'readUnitInterfaces'. When the digest of the unit is empty, this digest is
-- empty also.
--
-- A build that reads no interfaces has no search. Then the digest is only
-- the digest of the unit.
--
-- The identity of a package is only its name and its version. The name of
-- its directory also has the fingerprint of a store entry. The full path is
-- not in the digest, because the stamps of a store package must be the same
-- in each store.
backendStartDigest :: PackageTaskContext -> UnitRuntime -> Text -> Text
backendStartDigest context runtime unitCode
  | T.null unitCode = ""
  | not (compileModuleInterfaces (taskModuleCompileConfig context)) = unitCode
  | otherwise =
      T.pack . stableHash $
        TE.encodeUtf8 unitCode
          : [ BS8.pack (show [(packageIdText package, name) | ((package, name), _) <- unitInterfaceStart (taskInterfaceReader context) (runtimeUnit runtime)]),
              BS8.pack (show [name | (name, UnitId identifier) <- Map.toAscList (taskModuleUnits context), identifier `IntSet.member` sourceUnitBelow (runtimeUnit runtime)]),
              BS8.pack (show [(packageIdText package, takeFileName root) | (package, root) <- providerPackageRoots (taskModuleProvider context)])
            ]

-- | The backend stamp of an earlier build with the same options, when each
-- output is still the recorded file. A build that stopped can leave a new
-- object below an old stamp. Then the file does not agree with the stamp,
-- and the unit compiles. An observer needs the result of each phase, so its
-- build compiles each unit.
recordedBackendStamp :: PackageTaskContext -> PendingBackend -> Text -> IO (Maybe BackendStamp)
recordedBackendStamp context backend unitCode
  | T.null unitCode || isJust (compileObserver (taskModuleCompileConfig context)) = pure Nothing
  | otherwise = do
      recorded <- maybe (pure Nothing) (readStamp . pendingStampPath) (pendingStamp backend)
      case unitStampBackend =<< recorded of
        Just stamp
          | backendStampOptions stamp == taskBackendOptionsKey context -> do
              current <- filesMatchStamps (taskStampRoots context) (backendStampFiles stamp)
              pure (if current then Just stamp else Nothing)
        _ -> pure Nothing

-- | The recorded stamp, when the backend would make the same outputs again
-- and the records show this.
--
-- The search for the interfaces starts from the unit and its imports. Then
-- it follows only the interfaces. Thus the search gives the same result when
-- its start is the same, when each interface that it read is the same, and
-- when each interface that it did not find is still not there. When only an
-- interface is different, 'withCurrentInterfaces' does the search again. When
-- this function gives nothing, 'backendCodeDigest' decides.
sameBackendStart :: PackageTaskContext -> UnitRuntime -> PendingBackend -> Text -> BackendStamp -> IO (Maybe BackendStamp)
sameBackendStart context runtime backend startDigest stamp
  | backendStampStart stamp /= startDigest = pure Nothing
  | otherwise = do
      found <- or <$> mapM doesFileExist (mapMaybe interfaceOf (backendStampMissing stamp))
      recorded <- if found then pure Nothing else maybe (pure Nothing) (readStamp . pendingStampPath) (pendingStamp backend)
      current <- maybe (pure Nothing) (\unitStamp -> withCurrentInterfaces context (runtimeUnit runtime) unitStamp (backendStampExternalFiles stamp)) recorded
      pure (unitStampBackend =<< current)
  where
    interfaceOf (package, name) = moduleInterfacePath (taskInterfaceReader context) (PackageId package) name

-- | The package whose units read optimizer interfaces.
data InterfaceReader = InterfaceReader
  { readerConfig :: !ModuleCompileConfig,
    readerPackage :: !Package,
    -- | The directory of the artifacts of the package.
    readerStorePath :: !FilePath,
    readerProvider :: !ModuleProvider,
    -- | The unit of each module of the package.
    readerModuleUnits :: !(Map.Map Text UnitId)
  }

taskInterfaceReader :: PackageTaskContext -> InterfaceReader
taskInterfaceReader context =
  InterfaceReader
    { readerConfig = taskModuleCompileConfig context,
      readerPackage = taskResolvePackage context,
      readerStorePath = taskStorePath context,
      readerProvider = taskModuleProvider context,
      readerModuleUnits = taskModuleUnits context
    }

-- | The path of the interface of a module of the package of the reader, or
-- of a package that it can read.
moduleInterfacePath :: InterfaceReader -> PackageId -> Text -> Maybe FilePath
moduleInterfacePath reader package name
  | package == packageId (readerPackage reader) =
      Just (outputInterfacePath (moduleOutputPaths (readerStorePath reader) (compileTarget (readerConfig reader)) name))
  | otherwise = providerOriginInterfacePath (readerProvider reader) package name

-- | Whether a unit can read the interface of a module of its package.
--
-- A module of the package is read only when its unit is below this
-- one: its desugar task wrote the interface before this task started.
-- A module that the unit sees through a boot file can be in a unit
-- above. Its interface is not ready, or it is from an earlier build.
-- A value of such a module stays an external call, as in GHC.
interfaceIsBelow :: InterfaceReader -> SourceUnit -> Text -> Bool
interfaceIsBelow reader unit name =
  case Map.lookup name (readerModuleUnits reader) of
    Just (UnitId identifier) -> identifier `IntSet.member` sourceUnitBelow unit
    Nothing -> True

-- | The interfaces of the modules that a unit imports, by package unit and
-- module.
unitInterfaceStart :: InterfaceReader -> SourceUnit -> [((PackageId, Text), FilePath)]
unitInterfaceStart reader unit
  | compileModuleInterfaces config = concatMap candidatePaths (nub (concatMap sourceDependencies optimized))
  | otherwise = []
  where
    config = readerConfig reader
    own = map sourceName (sourceUnitSources unit)
    -- The passes of a module that asks for no optimization read no
    -- interfaces.
    optimized = filter (not . sourceModuleUnoptimized) (sourceUnitSources unit)
    resolvePackage = readerPackage reader
    candidatePaths dependency@(qualifier, name) =
      [ ((packageId resolvePackage, name), outputInterfacePath (moduleOutputPaths (readerStorePath reader) (compileTarget config) name))
      | importCanBeLocal (packageName resolvePackage) qualifier,
        name `notElem` own,
        interfaceIsBelow reader unit name
      ]
        <> providerInterfacePaths (readerProvider reader) (importSelects resolvePackage own dependency) name

-- | What a unit gets from the optimizer interfaces.
data InterfaceSelection = InterfaceSelection
  { -- | All that the passes of the unit get of the interfaces. A unit that
    -- compiles from its slice has only the slice here.
    selectionPrograms :: [Fc.Program],
    -- | The digest of the slice, or an empty text without a slice.
    selectionDigest :: !Text,
    -- | The files of the interfaces that the selection read.
    selectionFiles :: ![FileStamp],
    -- | The modules whose interface is not there.
    selectionMissing :: ![(Text, Text)]
  }

-- | Name the interfaces of a selection in a stamp with an equal slice.
withSelection :: InterfaceSelection -> BackendStamp -> BackendStamp
withSelection selection stamp =
  stamp {backendStampExternalFiles = selectionFiles selection, backendStampMissing = selectionMissing selection}

-- | Read the interfaces that a unit can use, and make its slice. The result
-- depends only on the roots of the unit, on its imports, and on the
-- interfaces.
selectInterfaces :: PackageTaskContext -> SourceUnit -> Fc.InterfaceRoots -> IO InterfaceSelection
selectInterfaces context unit roots = do
  (offered, missing, search) <- readUnitInterfaces (taskInterfaceReader context) unit roots
  files <- stampExternalFiles (taskStampRoots context) (map fst offered)
  let programs = map snd offered
      complete = Fc.interfaceSlice (taskPrimIdentity context) programs search
      -- The passes do not get the locations when no output can show them,
      -- because the digest of the slice must cover all that they get.
      slice
        | backendSeesLocations context = complete
        | otherwise = complete {Fc.programLocations = Map.empty}
  pure $
    if compilesFromSlice context
      then InterfaceSelection [slice] (sliceDigest slice) files missing
      else InterfaceSelection programs "" files missing

-- | Load interfaces for source imports and resolved FC value references.
-- Follow only referenced bodies and rules, including hidden modules of transitive dependencies.
-- A missing interface leaves the value as an external call.
-- Each path is read at most once per unit and enters the backend stamp.
-- The result also has the package unit and the name of each module whose
-- interface is not there, and the search, for 'Fc.interfaceSlice'.
readUnitInterfaces :: InterfaceReader -> SourceUnit -> Fc.InterfaceRoots -> IO ([(FilePath, Fc.Program)], [(Text, Text)], Fc.InterfaceSearch)
readUnitInterfaces reader unit roots
  | not (compileModuleInterfaces config) = pure ([], [], fst start)
  | otherwise = uncurry (load Set.empty Map.empty [] (unitInterfaceStart reader unit)) start
  where
    start = Fc.startInterfaceSearch roots
    config = readerConfig reader
    own = map sourceName (sourceUnitSources unit)
    ownPackage = packageId (readerPackage reader)
    -- Many values come from one module, so the modules come first, and
    -- each module gives its path one time.
    referencedPaths references =
      [ ((identity, name), path)
      | (identity, name) <-
          Set.toList
            ( Set.fromList
                [ (identity, name)
                | value <- Set.toList references,
                  Fc.nameSort value == Fc.SortValue,
                  Fc.OriginTop identity name <- [Fc.nameOrigin value]
                ]
            ),
        identity /= ownPackage || (name `notElem` own && interfaceIsBelow reader unit name),
        path <- maybeToList (moduleInterfacePath reader identity name)
      ]
    -- Follow only bodies and rules that the unit can use. Each round reads
    -- the interfaces that the new references name. The search keeps its
    -- state, so a round does work only for the new declarations.
    --
    -- The order of the interfaces gives the order of the functions in the
    -- object. Thus the interfaces have the order of their package units and
    -- modules, and not the order of their paths. A path changes with the
    -- build root, and with a package that is not in the store yet. The order
    -- also does not depend on the round that read an interface.
    load seen loaded missing requested search references = do
      let paths = Map.fromList (requested <> referencedPaths references) `Map.withoutKeys` seen
      if Map.null paths
        then pure (nubOrdOn fst (Map.elems loaded), missing, search)
        else do
          found <- mapM (readInterface reader) paths
          let more = Map.mapMaybe id found
              absent = [(packageIdText package, name) | ((package, name), Nothing) <- Map.toAscList found]
              (search', references') = Fc.extendInterfaceSearch (map snd (Map.elems more)) search
          load (seen <> Map.keysSet paths) (Map.union loaded more) (missing <> absent) [] search' references'

-- | Read an optimizer interface, if the file exists.
readInterface :: InterfaceReader -> FilePath -> IO (Maybe (FilePath, Fc.Program))
readInterface reader path = do
  exists <- doesFileExist path
  if not exists
    then pure Nothing
    else do
      program <- providerReadInterface (readerProvider reader) path $ do
        loaded <- Fc.readProgramFile path
        case loaded of
          Left message -> ioError (userError ("Invalid System FC interface " <> T.unpack message))
          Right program -> do
            compileVerbose (readerConfig reader) ("Read FC interface: " <> path)
            pure program
      pure (Just (path, program))

-- | Whether the units of a package compile from their slices of the
-- optimizer interfaces, see "Aihc.Cli.InterfaceSlice". Only the units of a
-- local package do: a store package does not compile again in place.
compilesFromSlice :: PackageTaskContext -> Bool
compilesFromSlice context = taskWarnings context && compileModuleInterfaces (taskModuleCompileConfig context)

-- | The stamp of a unit, when the interfaces give its backend the same input
-- as before. This is so when each interface that the stamp names is the same
-- file, or when the selection of the unit gives the same slice again. In the
-- second case, the result names the new interfaces, and it replaces the stamp
-- file.
--
-- An interface that the stamp names must also belong to a package that this
-- build uses. The inputs of a unit name a package only by its name and its
-- version. Thus they do not change when the build uses another store entry of
-- that version, and the interfaces of the old entry stay in the store. When
-- the interface in the new entry has the same bytes, the unit stays, and its
-- stamp names the new entry.
withCurrentInterfaces :: PackageTaskContext -> SourceUnit -> UnitStamp -> [FileStamp] -> IO (Maybe UnitStamp)
withCurrentInterfaces context unit stamp recordedFiles =
  case mapM (fileOfUsedPackage roots (taskUsedPackages context)) recordedFiles of
    Just files -> do
      same <- filesMatchStamps roots files
      if same
        then if files == recordedFiles then pure (Just stamp) else Just <$> renewStamp (\backend -> backend {backendStampExternalFiles = files})
        else selectAgain
    Nothing -> selectAgain
  where
    config = taskModuleCompileConfig context
    roots = taskStampRoots context
    selectAgain
      | compilesFromSlice context =
          readStamp (taskStorePath context </> unitRootsPath unit) >>= maybe (pure Nothing) compareSlice
      | otherwise = pure Nothing
    compareSlice (UnitRoots unitRoots) = do
      selection <- selectInterfaces context unit unitRoots
      if Just (selectionDigest selection) == (backendStampSlice <$> unitStampBackend stamp)
        then do
          compileVerbose config ("Reuse, because the changed optimizer interfaces give the same slice: " <> T.unpack (unitLabel unit))
          Just <$> renewStamp (withSelection selection)
        else pure Nothing
    renewStamp change = do
      let result = stamp {unitStampBackend = change <$> unitStampBackend stamp}
      writeStamp (taskStorePath context </> unitStampPath unit) result
      pure result

-- | Whether an output of the backend has locations of the source.
--
-- No other option puts a location in an output. The GRIN carries the
-- locations, but only the info table map reads them, and the text of
-- @--keep-grin@ does not show them.
compileOutputsHaveLocations :: ModuleCompileConfig -> Bool
compileOutputsHaveLocations config =
  compileInfoTableMap config || compileLto config || compileKeepCore config || compileRemarks config
