-- | Whole-program compilation for @--lto@ builds.
--
-- A @--lto@ install stops each module at System FC. @build@ reads the
-- System FC of every module of the program, from the installed packages and
-- the executable alike, merges it into one program, and lowers that program
-- through GRIN and Lir to one object.
module Aihc.Cli.Lto
  ( compileLtoProgram,
    moduleCorePath,
    demoteToEntry,
    entryName,
    readPrograms,
  )
where

import Aihc.Cli.ArtifactCache (hashChunks, sourceFilesHash)
import Aihc.Cli.Install (FcModule (..), LowerTimings (..), ModuleCompileConfig (..), ModuleOutputPaths (..), backendOptionsKey, compileFcModules, enumeratesObjects, liveHeapProbe, moduleOutputPaths, noLiveProbe, optimizeFcProgram)
import Aihc.Cli.LiveHeap (renderLiveHeap)
import Aihc.Cli.TaskGraph (renderDuration)
import Aihc.Fc qualified as Fc
import Aihc.Native (NativeTarget, executableEntryParts)
import Aihc.Native.Emit (ModuleParts (..))
import Aihc.Resolve (PackageId (..))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.DeepSeq (force)
import Control.Exception (bracket_, evaluate)
import Control.Monad (forM_, unless, when)
import Data.ByteString.Char8 qualified as BS8
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory, (</>))

-- | The System FC file of a module under a package root or a build root.
moduleCorePath :: NativeTarget -> FilePath -> Text -> FilePath
moduleCorePath target root name = outputFcPath (moduleOutputPaths root target name)

-- | Merge the System FC files and compile the merged program to one object
-- under the build root. Returns the object.
--
-- The object follows the System FC files and the backend options. A build
-- whose inputs are the ones the object was built from reuses it.
--
-- With @--print-timings@, the compile prints the time of each step: the
-- read and merge of the System FC, each FC pass, the prune, the GRIN phase,
-- the points-to analysis and its rewrites, and the object. It also prints
-- the live heap after each step. A full collection after the step gives
-- this figure. A build without @--print-timings@ does no such collection.
compileLtoProgram :: PackageId -> ModuleCompileConfig -> FilePath -> [FilePath] -> IO FilePath
compileLtoProgram primPackage config buildRoot corePaths = do
  let verbose = compileVerbose config
      paths = moduleOutputPaths (buildRoot </> "lto") (compileTarget config) "program"
      object = outputObjectPath paths
      corePath = outputFcPath paths
      keepCore = compileKeepCore config
      stampPath = buildRoot </> "lto" </> "program.hash"
      timed = isJust (compilePrintTimings config)
      probe = if timed then liveHeapProbe else noLiveProbe
  forM_ corePaths $ \path -> do
    exists <- doesFileExist path
    unless exists (ioError (userError ("The System FC of a module of the program is absent: " <> path)))
  inputsHash <- sourceFilesHash "" corePaths
  -- The object model changes this object only. The packages stop at System
  -- FC, so it is not a part of 'backendOptionsKey'.
  let current = hashChunks (map BS8.pack ([backendOptionsKey config, inputsHash] <> ["enumerated-objects" | enumeratesObjects config]))
  previous <- readStamp stampPath
  objectExists <- doesFileExist object
  -- A @--keep-core@ build also needs the merged System FC beside the
  -- object, so a reused object whose core file is gone is built again.
  coreKept <- if keepCore then doesFileExist corePath else pure True
  -- A @--remarks@ build needs the remarks of the program in the same way.
  remarksKept <- if compileRemarks config then doesFileExist (outputRemarksPath paths) else pure True
  if objectExists && coreKept && remarksKept && previous == Just current
    then verbose ("Reuse program object: " <> object)
    else do
      started <- getMonotonicTimeNSec
      programs <- readPrograms corePaths
      -- Nothing outside a whole program can name anything in it but the
      -- entry, so every other declaration is demoted before it is pruned.
      -- Visibility is what the passes downstream read as the roots of
      -- reachability, here and in GRIN alike, so stating it once here is
      -- what makes them sweep a whole program to the entry without a flag
      -- that says a whole program is what they are looking at.
      -- The foreign exports are roots too: C code calls them.
      let combined = Fc.mergePrograms programs
          roots = entryName : Fc.foreignExportNames combined
          merged = Fc.pruneProgram roots (demoteToEntry roots combined)
      verbose ("Merge System FC: " <> show (length programs) <> " modules, " <> show (length (Fc.programDecls merged)) <> " reachable declarations")
      -- The merge is forced only for a timed build, so that its time is
      -- not counted in the first pass.
      when timed (() <$ evaluate (force merged))
      merging <- getMonotonicTimeNSec
      mergeLive <- probe
      probed <- getMonotonicTimeNSec
      -- The whole program is known here, so the inliner keeps only the
      -- entry and what it reaches.
      (optimized, _, passTimes) <- optimizeFcProgram (Fc.programEnv primPackage roots) config probe verbose "program" (outputRemarksPath paths) Nothing merged
      -- Inlining drops the values that its copies made dead, and with them
      -- the last reference to a type or a constructor. Prune again, so that
      -- those constructors emit no info table. No pass comes after this
      -- point, so no rule can fire. Remove the rules before the prune,
      -- because a rule keeps the values of its right-hand side.
      -- A merge keeps the scopes of each module, so the scopes that no
      -- name uses go too.
      let pruned = Fc.pruneProgram roots (Fc.dropRules optimized)
      optimizing <- getMonotonicTimeNSec
      verbose ("Prune System FC: " <> show (length (Fc.programDecls optimized)) <> " -> " <> show (length (Fc.programDecls pruned)) <> " declarations")
      when timed (() <$ evaluate (force pruned))
      pruning <- getMonotonicTimeNSec
      pruneLive <- probe
      when (compileLint config) $ do
        let errors = Fc.lintProgram primPackage pruned
        unless (null errors) (ioError (userError ("FC lint failed after pruning the program:\n" <> unlines (map (("    " <>) . show) errors))))
      createDirectoryIfMissing True (takeDirectory object)
      -- The merged program is what the backend compiles, so it is the
      -- System FC that @--keep-core@ keeps for a @--lto@ build.
      when keepCore $ do
        Fc.writeProgramFile corePath pruned
        verbose "Write FC: program"
      -- The program is one module, and nothing else compiles while the
      -- backend writes its object. Thus the backend writes it in parts, on
      -- all the capabilities, also when it is smaller than a large module
      -- of a package. The object does not depend on their number.
      capabilities <- getNumCapabilities
      lowered <- compileFcModules primPackage config probe verbose (const paths) ModuleParts {modulePartsLeastSize = 8192, modulePartsThreads = capabilities, modulePartsSlot = id, modulePartsTemplates = Nothing} [FcModule "program" Nothing False pruned]
      writeFile stampPath current
      finished <- getMonotonicTimeNSec
      forM_ (compilePrintTimings config) $ \printTimings ->
        printTimings
          ( renderLtoTimings
              (merging - started, mergeLive)
              passTimes
              (optimizing - probed)
              (pruning - optimizing, pruneLive)
              lowered
              (finished - started)
          )
  pure object

-- | The timing lines of a whole-program compile. The GRIN phase is lazy,
-- so a part of its work can be counted in the object step.
--
-- A line of a step also has the live heap after the step, in the form
-- @(live heap 123.4 MiB)@. The GRIN line has the live heap after the
-- whole GRIN phase, thus after the points-to rewrites too. The time of a
-- step does not include the full collection after it. The totals have no
-- live heap, and they include the time of the full collections.
renderLtoTimings :: (Word64, Maybe Word64) -> [(Text, Word64, Maybe Word64)] -> Word64 -> (Word64, Maybe Word64) -> LowerTimings -> Word64 -> String
renderLtoTimings (merge, mergeLive) passes passTotal (prune, pruneLive) lowered total =
  unlines
    ( [line "read and merge FC" merge mergeLive]
        <> [line ("FC pass " <> T.unpack name) ns live | (name, ns, live) <- passes]
        <> [ line "FC passes total" passTotal Nothing,
             line "prune FC" prune pruneLive,
             line "GRIN lowering" (lowerGrinNs lowered - pointsTo) (lowerGrinLive lowered),
             line "points-to analysis" (lowerPointsToAnalysisNs lowered) (lowerPointsToAnalysisLive lowered),
             line "points-to rewrites" (lowerPointsToRewriteNs lowered) (lowerPointsToRewriteLive lowered),
             line "write object" (lowerNativeNs lowered) (lowerNativeLive lowered),
             line "compile total" total Nothing
           ]
    )
  where
    pointsTo = lowerPointsToAnalysisNs lowered + lowerPointsToRewriteNs lowered
    line label ns live = "LTO " <> label <> ": " <> renderDuration ns <> maybe "" (\bytes -> " (live heap " <> renderLiveHeap bytes <> ")") live

-- | Make the roots, the entry and the foreign exports, the only
-- declarations another unit can name.
--
-- A constructor and a type go private with the rest: an info table and a
-- layout of a whole program are named from inside it only.
demoteToEntry :: [Fc.Name] -> Fc.Program -> Fc.Program
demoteToEntry roots program =
  program {Fc.programDecls = map demote (Fc.programDecls program)}
  where
    demote decl =
      case decl of
        Fc.DeclType declaration ->
          Fc.DeclType
            declaration
              { Fc.typeVis = Fc.Private,
                Fc.typeCons = [constructor {Fc.conVis = Fc.Private} | constructor <- Fc.typeCons declaration]
              }
        Fc.DeclSynonym declaration -> Fc.DeclSynonym declaration {Fc.synVis = Fc.Private}
        Fc.DeclAxiom declaration -> Fc.DeclAxiom declaration {Fc.axiomVis = Fc.Private}
        Fc.DeclVal declaration
          | Fc.valName declaration `elem` roots -> decl
          | otherwise -> Fc.DeclVal declaration {Fc.valVis = Fc.Private}
        Fc.DeclRule {} -> decl

-- | The global that the entry archive calls: the root of the program.
entryName :: Fc.Name
entryName =
  Fc.Name
    { Fc.nameText = name,
      Fc.nameSort = Fc.SortValue,
      Fc.nameOrigin = Fc.OriginTop (PackageId package) moduleName
    }
  where
    (package, moduleName, name) = executableEntryParts

-- | Read the System FC files of a program. Only one file for each
-- capability is read at a time. The binary format gives a program that
-- is fully evaluated and has one object for each distinct name and type.
readPrograms :: [FilePath] -> IO [Fc.Program]
readPrograms paths = do
  capabilities <- getNumCapabilities
  slots <- newQSem (max 1 capabilities)
  forConcurrently paths (bracket_ (waitQSem slots) (signalQSem slots) . readProgram)

readProgram :: FilePath -> IO Fc.Program
readProgram path = do
  loaded <- Fc.readProgramFile path
  case loaded of
    Left message -> ioError (userError ("Invalid System FC file " <> T.unpack message))
    Right program -> pure program

readStamp :: FilePath -> IO (Maybe String)
readStamp path = do
  exists <- doesFileExist path
  if exists then Just <$> readFile path else pure Nothing
