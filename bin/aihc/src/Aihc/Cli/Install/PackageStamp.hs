{-# LANGUAGE OverloadedStrings #-}

-- | The stamp of a whole local package.
--
-- Each unit has its own stamps, which name the digest of each input of the
-- unit. To compare them, a build computes the inputs of each unit again.
-- That work is the same for a build with one changed file and for a build
-- with many.
--
-- The package stamp makes this work unnecessary for most units. It has a key
-- of all that the units have in common, and for each unit the digests of
-- its sources and the size and the time of its artifacts. A unit whose
-- sources and artifacts are the same, and whose units below are all the
-- same, has the same inputs. Thus it needs no task.
--
-- The changed units and the units above them have tasks. If a changed unit
-- gives the same scopes and the same facts as before, a unit above it takes
-- its result from the package stamp also. Otherwise, the unit compares its
-- own stamps.
module Aihc.Cli.Install.PackageStamp
  ( packageStampKey,
    reuseUnchangedUnits,
    writePackageStamp,
  )
where

import Aihc.Cbor (Cbor (..), cborArray, cborText, expectArray, getText, (<*!>))
import Aihc.Cli.BuildStamp
import Aihc.Cli.Install.Source (ownModules, unitSourceHashes)
import Aihc.Cli.Install.Types
import Aihc.Cli.Install.Units (localReexportInputs, readResolveExports, stampedTypeResult, unitsExternalDigests, unitResolveStampPath, unitStampPath)
import Aihc.Cli.ModuleProvider (TypedModuleDigests (..), packageImportsPath, packageInstancesPath, providerForeignCode, providerPackageRoots)
import Aihc.Cli.StageReport (Stage (..), markStageReused)
import Aihc.Resolve (Package (..), PackageId (..), packageIdText)
import Aihc.Util.Parallel (parallelMapIO)
import Control.Concurrent.STM (atomically, putTMVar, readTMVar)
import Control.Monad (forM, unless, (<$!>))
import Data.Int (Int64)
import Data.IntSet qualified as IntSet
import Data.List (sort)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.FilePath (takeFileName, (</>))
import System.IO.Unsafe (unsafeInterleaveIO)

data PackageStamp = PackageStamp
  { stampKey :: !Text,
    -- | The states of the files in 'packageFiles'.
    stampPackageFiles :: ![(Integer, Int64)],
    stampUnits :: ![UnitMark]
  }

-- | A file by its path, with its size and its modification time. The path is
-- relative to the directory of the package, or it is absolute.
data FileMark = FileMark !Text !Integer !Int64

-- | What the stamp knows about one unit.
data UnitMark = UnitMark
  { markLabel :: !Text,
    markSources :: ![(Text, Text)],
    markCode :: !Text,
    markTypes :: !TypeDigests,
    -- | Whether the warning file of the unit has an entry.
    markWarnings :: !Bool,
    -- | Whether the objects of the unit depend on optimizer interfaces.
    markInterfaces :: !Bool,
    markFiles :: ![FileMark]
  }

packageStampPath :: FilePath -> FilePath
packageStampPath root = root </> "package-stamp.cbor"

-- | The states of the files that a build writes for the whole package, or
-- 'Nothing' if one of them does not exist. The results of a unit without a
-- task have the digests from the digests file. A build without a task does not
-- write these files again.
packageFiles :: FilePath -> IO (Maybe [(Integer, Int64)])
packageFiles root = sequence <$> mapM fileState [packageDigestsPath root, packageImportsPath root, packageInstancesPath root]

-- | The digest of the inputs that all units of the package have in common:
-- the options, the names of the units, and the packages that the units can
-- import. The arguments after the context are a text for the modules that
-- each dependency gives, and the units.
--
-- A store package is known by the name of its directory and by the state of
-- its digests file. A local package is known by its package stamp, because
-- its directory keeps its name when its code changes. The package stamp does
-- not have the C sources of the package, thus the key has their digest also.
packageStampKey :: PackageTaskContext -> Text -> [UnitRuntime] -> IO Text
packageStampKey context modules runtimes = do
  packages <- forM (filter ((/= own) . fst) (providerPackageRoots (taskModuleProvider context))) $ \(package, root) -> do
    local <- fileState (packageStampPath root)
    digests <- fileState (packageDigestsPath root)
    identity <- maybe (pure "") (const (knownFileDigest (stampRootsDigests (taskStampRoots context)) (packageStampPath root))) local
    pure (T.intercalate " " [packageIdText package, T.pack (takeFileName root), identity, T.pack (show digests), Map.findWithDefault "" package foreignCode])
  pure . T.pack . stableHash $
    map
      TE.encodeUtf8
      ( [ taskFrontendOptionsKey context,
          taskBackendOptionsKey context,
          T.pack (show (compileNoCode config, compileModuleInterfaces config, taskWarnings context)),
          packageIdText own,
          modules
        ]
          <> concat [[name, value] | (name, value) <- localReexportInputs context]
          <> packages
          <> sort (map (unitLabel . runtimeUnit) runtimes)
      )
  where
    foreignCode = providerForeignCode (taskModuleProvider context)
    config = taskModuleCompileConfig context
    own = packageId (taskResolvePackage context)

-- | Give the units that did not change their results, and mark them. The
-- units are in the order of their dependencies.
--
-- A result reads the artifacts of its unit only when a unit with a task
-- needs them.
reuseUnchangedUnits :: PackageTaskContext -> Text -> [UnitRuntime] -> IO [UnitRuntime]
reuseUnchangedUnits context key runtimes = do
  recorded <- readStamp (packageStampPath storePath)
  case recorded of
    Just stamp | stampKey stamp == key -> do
      filesNow <- packageFiles storePath
      if filesNow == Just (stampPackageFiles stamp) then reuse stamp else pure runtimes
    _ -> pure runtimes
  where
    storePath = taskStorePath context
    package = taskResolvePackage context
    reuse stamp = do
      let marks = Map.fromList [(markLabel mark, mark) | mark <- stampUnits stamp]
          candidate runtime = do
            mark <- Map.lookup (unitLabel unit) marks
            if markSources mark == unitSourceHashes (sourceUnitSources unit) && not (unitHasSplice unit) then Just mark else Nothing
            where
              unit = runtimeUnit runtime
      checked <-
        parallelMapIO
          ( \runtime -> case candidate runtime of
              Nothing -> pure (runtime, Nothing)
              Just mark -> do
                current <- allM (sameFile storePath) (markFiles mark)
                pure (runtime, if current then Just mark else Nothing)
          )
          runtimes
      let -- A unit whose unit below changed can have different inputs.
          same = LazyMap.fromList [(sourceUnitId (runtimeUnit runtime), all belowSame (sourceUnitDependencies (runtimeUnit runtime))) | (runtime, Just _) <- checked]
          belowSame identifier = LazyMap.findWithDefault False identifier same
          unchanged = Map.fromList [(identifier, (runtime, mark)) | (runtime, Just mark) <- checked, let identifier = sourceUnitId (runtimeUnit runtime), belowSame identifier]
      digests <- unsafeInterleaveIO (maybe Map.empty packageDigestsModules <$> readStamp (packageDigestsPath storePath))
      let marked =
            [ if sourceUnitId (runtimeUnit runtime) `Map.member` unchanged
                then runtime {runtimeUnchanged = True}
                else runtime {runtimeRecorded = recordedUnit digests (runtimeUnit runtime) (isJust current) <$> Map.lookup (unitLabel (runtimeUnit runtime)) marks}
            | (runtime, current) <- checked
            ]
          runtimeMap = Map.fromList [(sourceUnitId (runtimeUnit runtime), runtime) | runtime <- marked]
      -- The results refer to each other, and not to the variables of the
      -- units, because the graph can release the variables.
      visible <- visibleTables unchanged
      mapM_ (uncurry (giveResults runtimeMap digests visible)) (Map.elems unchanged)
      pure marked
    recordedUnit digests unit ownSame mark =
      let found = [(name, entry) | name <- map sourceName (sourceUnitSources unit), Just entry <- [Map.lookup name digests]]
       in RecordedUnit
            { recordedOwnSame = ownSame,
              recordedScopes = Map.fromList [(name, moduleScopeDigest entry) | (name, entry) <- found],
              recordedOwnTypes = markTypes mark,
              recordedTypes = maybe (TypeDigests T.empty T.empty) (moduleTypeDigests . snd) (listToMaybe found),
              recordedWarnings = markWarnings mark,
              recordedInterfaces = markInterfaces mark
            }
    visibleTables unchanged = do
      -- Only a few tables are necessary. Thus each table comes from the
      -- entries of the units, and not from the tables of the units below.
      let own = LazyMap.map (\(runtime, mark) -> visibleFact (packageIdText (packageId package)) (unitLabel (runtimeUnit runtime)) (markTypes mark)) unchanged
      forM unchanged $ \(runtime, _) -> unsafeInterleaveIO $ do
        let unit = runtimeUnit runtime
            covered = sourceUnitId unit : map UnitId (IntSet.toAscList (sourceUnitBelow unit))
        external <- unitsExternalDigests context [runtimeUnit below | (below, _) <- map (unchanged Map.!) covered]
        pure (mconcat (map (own Map.!) covered <> map (typedDigestVisible . snd) external))
    giveResults runtimeMap digests visible runtime mark = do
      let unit = runtimeUnit runtime
          sources = sourceUnitSources unit
          names = map sourceName sources
          ofModules select = ownModules package (Map.fromList [(name, select found) | name <- names, Just found <- [Map.lookup name digests]])
      exports <- unsafeInterleaveIO (readResolveExports storePath package [sourceModuleDirectory source </> "resolve.cbor" | source <- sources])
      let resolved =
            ResolveUnitResult
              { resolveUnitExports = exports,
                resolveUnitScopeHashes = ofModules moduleScopeDigest,
                resolveUnitCodeDigest = markCode mark,
                resolveUnitSame = True,
                resolveUnitSpliceInputs = [],
                resolveUnitParseDiagnostics = [],
                resolveUnitErrors = [],
                resolveUnitSuccess = True,
                resolveUnitSplicesMissing = False
              }
          typeDigests = case [moduleTypeDigests found | name <- names, Just found <- [Map.lookup name digests]] of
            first : _ -> first
            [] -> visibleDigests (visible Map.! sourceUnitId unit)
      typed <- stampedTypeResult context runtimeMap runtime resolved (visible Map.! sourceUnitId unit) typeDigests (markWarnings mark)
      markStageReused (runtimeClock runtime) StageResolve
      markStageReused (runtimeClock runtime) StageTypeCheck
      atomically $ do
        putTMVar (runtimeResolveResult runtime) resolved
        putTMVar (runtimeTypeResult runtime) typed

-- | Write the stamp after all units of the package have their artifacts. A
-- unit without usable stamps gets no mark, and the next build compares its
-- inputs.
writePackageStamp :: PackageTaskContext -> Text -> [UnitRuntime] -> IO ()
writePackageStamp context key runtimes =
  unless (all runtimeUnchanged runtimes) $ do
    recorded <- readStamp (packageStampPath storePath)
    let earlier = Map.fromList [(markLabel mark, mark) | mark <- maybe [] stampUnits recorded]
        newMark runtime
          | runtimeUnchanged runtime = pure (Map.lookup (unitLabel (runtimeUnit runtime)) earlier)
          | otherwise = do
              resolved <- atomically (readTMVar (runtimeResolveResult runtime))
              typed <- atomically (readTMVar (runtimeTypeResult runtime))
              if typeUnitFromStamp typed
                then pure ((\known -> known {markCode = resolveUnitCodeDigest resolved}) <$> Map.lookup (unitLabel (runtimeUnit runtime)) earlier)
                else unitMark runtime resolved typed
    marks <- parallelMapIO newMark runtimes
    written <- packageFiles storePath
    case written of
      Just files -> writeStamp (packageStampPath storePath) (PackageStamp key files [known | Just known <- marks])
      Nothing -> pure ()
  where
    storePath = taskStorePath context
    roots = taskStampRoots context
    unitMark runtime resolved typed
      | unitHasSplice (runtimeUnit runtime) = pure Nothing
      | otherwise = do
          let unit = runtimeUnit runtime
          resolveStamp <- readStamp (storePath </> unitResolveStampPath unit)
          unitStamp <- readStamp (storePath </> unitStampPath unit)
          case (resolveStamp, unitStamp) of
            (Just resolve, Just stamp)
              | compileNoCode (taskModuleCompileConfig context) || isJust (unitStampBackend stamp) -> do
                  let -- The stamps of the units below name the optimizer
                      -- interfaces of the package. The key names the store
                      -- packages.
                      outside = [file | backend <- maybe [] pure (unitStampBackend stamp), file <- backendStampExternalFiles backend, fileStampBase file `notElem` [BasePackage, BaseStore]]
                  files <- mapM (markFile . (,) True) (resolveStampFiles resolve <> unitStampFiles stamp <> maybe [] backendStampFiles (unitStampBackend stamp))
                  external <- mapM (markFile . (,) False) outside
                  -- The facts of the unit come from its artifacts only with
                  -- its stamp.
                  stampState <- fileState (storePath </> unitStampPath unit)
                  let stampMark = uncurry (FileMark (T.pack (unitStampPath unit))) <$> stampState
                  pure $ do
                    known <- sequence (stampMark : files <> external)
                    Just
                      UnitMark
                        { markLabel = unitLabel unit,
                          markSources = unitSourceHashes (sourceUnitSources unit),
                          markCode = resolveUnitCodeDigest resolved,
                          markTypes = unitStampTypes stamp,
                          markWarnings = not (null (typeUnitWarnings typed) && null (typeUnitSourceImports typed)),
                          markInterfaces = or [not (null (backendStampExternalFiles backend) && null (backendStampMissing backend)) | backend <- maybe [] pure (unitStampBackend stamp)],
                          markFiles = known
                        }
            _ -> pure Nothing
    -- The size and the time are those of the bytes that the stamp names.
    markFile (own, file) = do
      let path = stampedPath roots file
      before <- fileState path
      same <- filesMatchStamps roots [file]
      pure $ case before of
        Just (size, time) | same -> Just (FileMark (if own then fileStampPath file else T.pack path) size time)
        _ -> Nothing

-- | A unit with a splice reads files that its sources do not name.
unitHasSplice :: SourceUnit -> Bool
unitHasSplice = any (isJust . sourceModuleSpliceRequest) . sourceUnitSources

sameFile :: FilePath -> FileMark -> IO Bool
sameFile root (FileMark path size time) = (== Just (size, time)) <$> fileState (root </> T.unpack path)

allM :: (a -> IO Bool) -> [a] -> IO Bool
allM _ [] = pure True
allM check (value : rest) = check value >>= \holds -> if holds then allM check rest else pure False

instance Cbor PackageStamp where
  toCbor stamp = cborArray 4 <> cborText "aihc-packagestamp-1" <> toCbor (stampKey stamp) <> toCbor (map (fmap toInteger) (stampPackageFiles stamp)) <> toCbor (stampUnits stamp)
  fromCbor = do
    expectArray 4
    "aihc-packagestamp-1" <- getText
    PackageStamp <$!> fromCbor <*!> (map (fmap fromInteger) <$!> fromCbor) <*!> fromCbor

instance Cbor FileMark where
  toCbor (FileMark path size time) = cborArray 3 <> toCbor path <> toCbor size <> toCbor (toInteger time)
  fromCbor = expectArray 3 >> (FileMark <$!> fromCbor <*!> fromCbor <*!> (fromInteger <$!> fromCbor))

instance Cbor UnitMark where
  toCbor mark =
    cborArray 8
      <> toCbor (markLabel mark)
      <> toCbor (markSources mark)
      <> toCbor (markCode mark)
      <> toCbor (typeDigestPublic (markTypes mark))
      <> toCbor (typeDigestFull (markTypes mark))
      <> toCbor (markWarnings mark)
      <> toCbor (markInterfaces mark)
      <> toCbor (markFiles mark)
  fromCbor = do
    expectArray 8
    UnitMark
      <$!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
        <*!> (TypeDigests <$!> fromCbor <*!> fromCbor)
        <*!> fromCbor
        <*!> fromCbor
        <*!> fromCbor
