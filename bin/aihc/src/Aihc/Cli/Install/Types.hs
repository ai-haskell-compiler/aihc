-- | The records and the configuration of an install, and the keys of its artifacts.
module Aihc.Cli.Install.Types
  ( InstallResult (..),
    SourceModule (..),
    SourceBoot (..),
    InstalledPackage (..),
    ByModule,
    ModuleOutputPaths (..),
    FcModule (..),
    TypeInput (..),
    LoadedModule (..),
    ParserWarnings,
    PendingBackend (..),
    UnitId (..),
    SourceUnit (..),
    ResolveUnitResult (..),
    TypeUnitResult (..),
    UnitCheck (..),
    UnitFacts (..),
    PendingStamp (..),
    UnitRuntime (..),
    RecordedUnit (..),
    SameFacts (..),
    sameFacts,
    ModuleCompileConfig (..),
    CompileObservation (..),
    PhaseOutput (..),
    entryTopHandlerModule,
    entryModuleName,
    coversModule,
    implicitModules,
    ExecutableComponent (..),
    CompiledExecutable (..),
    CompiledPackageModules (..),
    BackendPhaseTimings (..),
    PackageTaskContext (..),
    InstallLocations (..),
    InstallShared (..),
    PackageSlot (..),
    Prefetched (..),
    PreparedPackage (..),
    PackageBuild (..),
    PublishTarget (..),
    PrepareInputs (..),
    buildImmutable,
    PackageInputs (..),
    readStampText,
    keepNativeIsKeepLir,
    keepsLirText,
    ModuleBuild (..),
    PreparedDependency (..),
    QuoteLibrary (..),
    buildEnvironmentIdentity,
    profileKeyParts,
    flatKeyParts,
    compilerKeyParts,
    optimizationKeyParts,
    ignoresAsserts,
    optimizationFlagName,
    ltoKeyParts,
    enumeratesObjects,
    checkPrimBoundsKeyParts,
    codeModelKeyParts,
    nativeSplicesKeyParts,
    quotePackageRename,
    quotePackageKeyParts,
    frontendOptionsKey,
    backendOptionsKey,
    reportLog,
    unitLabel,
    sourceName,
    wiredTypeModules,
    wiredInterfaceModules,
    LiveProbe,
    LowerTimings (..),
    stableHash,
  )
where

import Aihc.Parser (ParserWarning (..))
import Aihc.Cabal qualified as Cabal
import Aihc.Doc.Table (ModuleDocs)
import Aihc.Cli.ArtifactCache (compilerBuildIdentity, hashChunks, locateTool, toolchainIdentity)
import Aihc.Cli.CommandCaches (CommandCaches (..))
import Aihc.Cli.Backend (lowerTargetFor, nativeSourceIsLir)
import Aihc.Cli.BuildCache (BuildCache, CacheSettings)
import Aihc.Cli.BuildStamp
  ( FileDigests,
    TypeDigests (..),
    VisibleFacts,
    StampRoots,
    UnitStamp (..),
    UsedPackages,
  )
import Aihc.Cli.BuiltinTool (Hsc2hsLocator)
import Aihc.Cli.CapiStub (CapiStubOptions (..))
import Aihc.Cli.CompilerHeaders (compilerHeaderIdentity)
import Aihc.Cli.ModuleProvider
  ( InstanceProvider,
    ModuleProvider,
    ModuleReach (..),
    PackageLocator,
    PackageSource (..),
    ProviderCache,
  )
import Aihc.Cli.OptimizationPlan (ObjectModel (..), OptimizationPlan (..), optimizationPlan)
import Aihc.Cli.PackageManifest (PackageManifest (..), packageArtifactFormatVersion)
import Aihc.Cli.Progress (ProgressEvent (..), ProgressItem (..), ProgressReporter (..))
import Aihc.Cli.StageReport (UnitClock, UnitTimes)
import Aihc.Cli.TaskGraph (TaskId (..))
import Aihc.Cli.WorkerSlots (WorkerSlots)
import Aihc.Cli.Warning (StoredSourceImport (..), Warning (..), WarningOptions)
import Aihc.Fc qualified as Fc
import Aihc.Grin qualified as Grin
import Aihc.Hackage.Cabal qualified as HackageCabal
import Aihc.Hackage.Package (PackageName, Version)
import Aihc.Lir.Lower qualified as Lower
import Aihc.Native (NativeTarget (..), OptimizationLevel (..), backendArchiver, backendCompiler, defaultOptimizationLevel, renderOptimizationLevel)
import Aihc.Native.Emit (ModuleParts, NativeStep)
import Aihc.Native.Template (TemplateCache)
import Aihc.PackagePlan (DependencyVersions, PackagePlan (..), ToolPlan (..))
import Aihc.PackagePlan.Diagnostic (Diagnostic)
import Aihc.Parser.Syntax (Extension, Module)
import Aihc.Parser.Syntax qualified as Syntax
import Aihc.Prim.Wiring (builtinFunctionModules, primDerivingReferences)
import Aihc.Resolve
  ( Located (..),
    ModuleExports,
    ModuleSource,
    ModuleUnit (..),
    Package (..),
    PackageId (..),
    ResolveError (..),
    ResolveFailure (..),
    ResolvedUnit,
    SourceLocation (..),
  )
import Aihc.Tc
  ( DerivingReference (..),
    DerivingTables,
    InstanceFacts,
    ModuleOrigin,
    TcDiagnostic (..),
    TcInterface (..),
    derivingReferenceList,
  )
import Aihc.Th.Splices (RunSplice, SpliceRequest (..))
import Aihc.Wasm.Lir qualified as Wasm
import Control.Concurrent.MVar (MVar)
import Control.Concurrent.STM (TMVar, TVar)
import Control.DeepSeq (NFData (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (IORef)
import Data.IntSet qualified as IntSet
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.MonoidMap (MonoidMap)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)

data InstallResult = InstallResult
  { -- | The package directory: in the store for an immutable package, in
    -- the build directory for a local one.
    installStorePath :: !FilePath,
    installWrittenModules :: ![Text],
    installReusedModules :: ![Text]
  }
  deriving (Eq, Show, Generic)

instance NFData InstallResult

data SourceModule = SourceModule
  { sourceModulePath :: !FilePath,
    -- | The name of the module's file in spans, relative to the package
    -- root. It does not depend on the directory of the package.
    sourceModuleFileName :: !FilePath,
    sourceModuleSize :: !Int,
    -- | The time of the parse task of the module, for the stage report.
    -- The parse of the declarations is later, in the resolve task.
    sourceModuleParseNs :: !Word64,
    -- | The size of the text after CPP, in bytes. A module that includes
    -- other source files with CPP has more text than its file.
    sourceModuleTextSize :: !Int,
    -- | The number of lexer tokens of the text after CPP, for the stage
    -- report. The layout tokens are not in the count. The parse task
    -- counts the tokens only for @--timing-report@. Otherwise, the count
    -- is 0.
    sourceModuleTokens :: !Int,
    -- | A digest of everything the parse of this module depended on: its
    -- bytes, the cabal settings that shaped it, and, for a module that runs
    -- CPP, the headers it included and the dependency versions its
    -- @MIN_VERSION_*@ macros reported.
    sourceModuleHash :: !Text,
    -- | Parse the declarations of the module. The parse task reads only
    -- the header fields below. A graph parses all of its modules long
    -- before it resolves most of them, and the trees of all the modules of
    -- a large graph do not fit in a small heap. The resolve task of the
    -- unit calls this once, so the tree lives only from the resolve of the
    -- unit to its type check. Each call does its own parse. Thus the tree
    -- is data of the thread that calls, and no other thread sees it. A
    -- suspended parse in this record would be shared data, and the runtime
    -- must copy each part of it that a thread evaluates.
    sourceModuleLoad :: !(IO LoadedModule),
    sourceModuleName :: !Text,
    -- | The directory of the module's artifacts, relative to the package.
    sourceModuleDirectory :: !FilePath,
    -- | The package qualifier and name of each import.
    sourceModuleImports :: ![(Maybe Text, Text)],
    -- | The names of the modules that the module imports with a SOURCE
    -- pragma.
    sourceModuleSourceImports :: ![Text],
    -- | The @.hs-boot@ file of the module, if it has one.
    sourceModuleBoot :: !(Maybe SourceBoot),
    -- | The boot files of the modules of the package that the module
    -- imports with a SOURCE pragma, also through the SOURCE imports of
    -- these boot files. 'attachImportedBoots' sets them when it sees all
    -- the modules of the package.
    sourceModuleImportedBoots :: ![SourceBoot],
    sourceModuleExtensions :: ![Extension],
    -- | The choice of the module about assertions, from the @ghc-options@
    -- of its component and from its own @OPTIONS_GHC@ pragmas. With
    -- 'Nothing', the optimization level decides. See 'ignoresAsserts'.
    sourceModuleIgnoreAsserts :: !(Maybe Bool),
    -- | Whether the module unpacks each strict field that can be unpacked,
    -- from @-funbox-strict-fields@ in the @ghc-options@ of its component
    -- or in its own @OPTIONS_GHC@ pragmas. The boot file of the module
    -- uses the same choice.
    sourceModuleUnboxStrictFields :: !Bool,
    -- | Whether the module asks for no optimization, from @-O0@ in the
    -- @ghc-options@ of its component or in its own @OPTIONS_GHC@ pragmas.
    -- See 'fcModuleUnoptimized'.
    sourceModuleUnoptimized :: !Bool,
    -- | The options for warnings from the @OPTIONS_GHC@ pragmas of the
    -- module.
    sourceModuleWarningOptions :: ![Text],
    -- | The documentation table of the module from its tree. The
    -- function reads the documentation comments from the text of the
    -- module. That text and the tree of 'sourceModuleLoad' are from the
    -- same parse.
    sourceModuleDocs :: !(ModuleSource -> Module -> ModuleDocs),
    -- | The request that runs the splices of the module, with no imports,
    -- pragmas, or splices yet. The resolve task of the unit adds them and
    -- runs the splices. A module with no splice to run has 'Nothing'.
    sourceModuleSpliceRequest :: !(Maybe SpliceRequest)
  }

-- | The result of a parse of the declarations of a module.
data LoadedModule = LoadedModule
  { loadedModuleTree :: Module,
    -- | Finds the locations of the spans of the tree.
    loadedModuleSource :: ModuleSource,
    -- | The parse diagnostics of the module and of its boot file.
    loadedModuleDiagnostics :: [Diagnostic],
    loadedModuleWarnings :: ParserWarnings
  }

-- | The warnings of the parser for a module with their locations, in source
-- order.
type ParserWarnings = [(Maybe SourceLocation, ParserWarning)]

-- | The @.hs-boot@ file of a module. A module that imports the module with
-- a SOURCE pragma sees only the names, the fixities, and the facts of the
-- boot file. As in GHC, the SOURCE import is not an edge of the module
-- graph, thus the unit of the importer can come before the unit of the
-- real module. The unit of the importer calculates the scope and the facts
-- of the boot file, thus the unit depends on the imports and on the bytes
-- of the boot file.
data SourceBoot = SourceBoot
  { -- | The name of the real module of the boot file.
    sourceBootModuleName :: !Text,
    -- | The name of the boot file in spans, relative to the package root.
    sourceBootFileName :: !FilePath,
    -- | A digest of everything the parse of the boot file depended on.
    sourceBootHash :: !Text,
    -- | The package qualifier and name of each import of the boot file,
    -- and the implicit Prelude import.
    sourceBootImports :: ![(Maybe Text, Text)],
    -- | The names of the modules that the boot file imports with a SOURCE
    -- pragma.
    sourceBootSourceImports :: ![Text],
    sourceBootExtensions :: ![Extension],
    -- | The choice of the real module, see
    -- 'sourceModuleUnboxStrictFields'. The importer of the boot file and
    -- the real module must use the same layouts.
    sourceBootUnboxStrictFields :: !Bool,
    -- | Parse the boot file again.
    sourceBootLoad :: !(IO (Module, ModuleSource))
  }

data InstalledPackage = InstalledPackage
  { installedResult :: !InstallResult,
    installedName :: !Text,
    installedVersion :: !Text,
    -- | The name of the package directory: @NAME-VERSION-FINGERPRINT@ in the
    -- store and @NAME-VERSION@ in a build directory.
    installedIdentity :: !Text,
    -- | Whether the package lives in the store. A store package depends on
    -- store packages only.
    installedImmutable :: !Bool,
    installedManifest :: !PackageManifest
  }
  deriving (Generic)

instance NFData InstalledPackage

-- | A fact of each module of several packages, by module name and then by
-- package. Two packages can each hold a module of one name, as @filepath@
-- and @os-string@ both hold @System.OsString.Internal.Types@, so a map by
-- module name alone would keep the fact of one package only.
type ByModule value = MonoidMap Text (Map.Map Package value)

data ModuleOutputPaths = ModuleOutputPaths
  { outputFcPath :: !FilePath,
    -- | The optimization remarks of the passes of the module, with
    -- @--remarks@.
    outputRemarksPath :: !FilePath,
    -- | The optimizer interface of the module: what the modules below it
    -- read when each module is optimized on its own.
    outputInterfacePath :: !FilePath,
    outputGrinPath :: !FilePath,
    outputCpsGrinPath :: !FilePath,
    outputGcGrinPath :: !FilePath,
    -- | The Lir text of the module. On a target whose object the backend
    -- writes itself this is also the native source of the module.
    outputLirPath :: !FilePath,
    outputNativePath :: !FilePath,
    outputObjectPath :: !FilePath,
    -- | The C wrappers of the module's @capi@ imports, the object they
    -- compile to, and the headers that compile read.
    outputCapiSourcePath :: !FilePath,
    outputCapiObjectPath :: !FilePath,
    outputCapiDependencyPath :: !FilePath,
    -- | The @.mix@ file of the module, with @--coverage@. All modules of a
    -- component share one directory, so the @hpc@ tool finds them with
    -- one @--hpcdir@.
    outputMixPath :: !FilePath
  }

data FcModule = FcModule
  { fcModuleName :: !Text,
    -- | The module that the passes of a per-module plan make new
    -- top-level values in. The merged program of a whole-program plan has
    -- no home module.
    fcModuleHome :: !Fc.Home,
    -- | Whether the module gets the passes of @-O0@ in place of the passes
    -- of a per-module plan, as GHC does for a module with @-O0@ in its
    -- options. A whole-program plan merges the module with the other
    -- modules, and the program gets the passes of the plan.
    fcModuleUnoptimized :: !Bool,
    fcProgram :: !Fc.Program
  }

instance NFData FcModule where
  rnf (FcModule name home unoptimized program) = rnf name `seq` rnf home `seq` unoptimized `seq` rnf program

-- | What the type-check task of a unit checks: the modules as the resolve
-- task resolved them, or the parsed modules when the resolve artifacts were
-- reused and the unit has to be resolved again before it can be checked. A
-- unit whose resolution failed is not checked.
data TypeInput
  = -- | The warnings of the parser for each module of the unit.
    TypeInputResolved [ParserWarnings] ResolvedUnit
  | TypeInputUnresolved [ParserWarnings] ResolveFailure
  | -- | The boot files that the unit imports, the warnings of the
    -- parser, and the modules of the unit.
    TypeInputParsed [ModuleUnit] [ParserWarnings] [ModuleUnit]
  | -- | The boot files that the unit imports, and an action that parses
    -- the modules of the unit, runs their splices, and gives the warnings
    -- of the parser and the modules.
    -- The resolve artifacts of the unit were reused. The type-check task
    -- runs the action only when it cannot reuse the type artifacts of the
    -- unit.
    TypeInputDeferred [ModuleUnit] (IO ([ParserWarnings], [ModuleUnit]))

-- | The System FC of a unit, as the backend task takes it from the
-- type-check task. The Haskell AST is gone by the time this exists.
data PendingBackend = PendingBackend
  { -- | The stamp the backend writes once the objects of the unit exist.
    pendingStamp :: !(Maybe PendingStamp),
    pendingFcModules :: ![FcModule],
    -- | The rendered C wrappers of each module's @capi@ imports, by module
    -- name; 'Nothing' for a module without any.
    pendingCapiStubs :: ![(Text, Maybe Text)]
  }

newtype UnitId = UnitId Int
  deriving (Eq, Ord, Show, Generic)

instance NFData UnitId

data SourceUnit = SourceUnit
  { sourceUnitId :: !UnitId,
    sourceUnitOrder :: !Int,
    sourceUnitSources :: ![SourceModule],
    sourceUnitDependencies :: ![UnitId],
    -- | The identities of all the units below the unit, also through other
    -- units. A unit reads the artifacts of a module of its package only
    -- when the unit of the module is below it. A module that the unit
    -- imports with a SOURCE pragma can be in a unit above it.
    sourceUnitBelow :: !IntSet.IntSet
  }

data ResolveUnitResult = ResolveUnitResult
  { -- | The exports of the modules of the unit. The field is lazy: a
    -- unit that reused its resolve artifacts decodes them only when a
    -- unit above it compiles.
    resolveUnitExports :: ModuleExports,
    -- | The field is lazy: a unit with no task reads it only for a unit
    -- above that has one.
    resolveUnitScopeHashes :: ByModule Text,
    -- | The digest of the code of the unit and of each module below it, for
    -- 'resolvedModuleCodeDigest'.
    --
    -- The field is lazy: a unit that takes its result from the stamp of the
    -- package computes it only for a splice above and for the new stamp.
    resolveUnitCodeDigest :: Text,
    -- | Whether the scopes of the unit are those that the stamp of the
    -- package has.
    resolveUnitSame :: !Bool,
    -- | The stamp inputs of a unit with a splice for what its splices run
    -- and read: the digest of the code of the modules below the unit, and
    -- the files that the splices gave to @addDependentFile@. The type of a
    -- function does not show a change of its body. The list is empty for a
    -- unit without a splice.
    resolveUnitSpliceInputs :: ![(Text, Text)],
    -- | The parse diagnostics of the modules of the unit. A unit that
    -- reused its resolve artifacts did not parse its declarations, and
    -- its stamp shows that the parse has no diagnostics.
    resolveUnitParseDiagnostics :: ![Diagnostic],
    resolveUnitErrors :: ![Located ResolveError],
    resolveUnitSuccess :: !Bool,
    -- | A module of this unit or below it has splices that did not run,
    -- because a module below them has an error.
    resolveUnitSplicesMissing :: !Bool
  }

data TypeUnitResult = TypeUnitResult
  { -- | The digests of the facts of the unit and of each unit below it. A
    -- unit that imports this unit adds them to its own table. The field is
    -- lazy, because only a unit with a task above needs it.
    typeUnitVisible :: VisibleFacts,
    -- | The digests of that table, as a consumer of a module of the unit
    -- records them. The field is lazy, because not each build needs it.
    typeUnitDigests :: TypeDigests,
    -- | The facts of the unit. A unit that reused its artifacts reads them
    -- only when a unit above checks its modules, one time. The digests
    -- above are sufficient for the stamp check of a unit above.
    typeUnitFacts :: IO UnitFacts,
    typeUnitDiagnostics :: ![Located TcDiagnostic],
    -- | The warnings of the unit, for a unit of a local package. A unit
    -- that is reused gives the warnings of its warning file.
    typeUnitWarnings :: ![Warning],
    -- | The SOURCE imports of the unit. The report of the package compares
    -- them with the exports of their real modules.
    typeUnitSourceImports :: ![StoredSourceImport],
    typeUnitWritten :: !(Set.Set Text),
    typeUnitReused :: !(Set.Set Text),
    typeUnitSuccess :: !Bool,
    -- | Whether the unit and each unit below it keep the artifacts of an
    -- earlier build. Then their optimizer interfaces do not change in
    -- this build. Otherwise, a desugar task can still write a new
    -- interface after the type check of the unit ended.
    typeUnitSettled :: !Bool,
    -- | How the facts of the unit and of each unit below it agree with the
    -- stamp of the package.
    typeUnitSame :: !SameFacts,
    -- | Whether the task took the result from the stamp of the package. The
    -- new stamp of the package then keeps the entry of the unit.
    typeUnitFromStamp :: !Bool
  }

-- | A comparison of facts with the facts that the stamp of a package has. A
-- smaller value has more differences.
data SameFacts
  = FactsDiffer
  | -- | Only the private values are different. Only a splice can name them.
    SamePublicFacts
  | SameFacts
  deriving (Eq, Ord)

sameFacts :: TypeDigests -> TypeDigests -> SameFacts
sameFacts one other
  | typeDigestPublic one /= typeDigestPublic other = FactsDiffer
  | typeDigestFull one /= typeDigestFull other = SamePublicFacts
  | otherwise = SameFacts

-- | What the stamp of the package has for a unit that a task must look at.
data RecordedUnit = RecordedUnit
  { -- | Whether the sources and the artifacts of the unit are those of the
    -- stamp. Then the unit can only change because of the units below it.
    recordedOwnSame :: !Bool,
    -- | The digests of the scopes, by module.
    recordedScopes :: Map.Map Text Text,
    -- | The digests of the facts of only this unit.
    recordedOwnTypes :: !TypeDigests,
    -- | The digests of the facts of this unit and of all units below it.
    recordedTypes :: TypeDigests,
    recordedWarnings :: !Bool,
    -- | Whether the objects of the unit depend on optimizer interfaces.
    recordedInterfaces :: !Bool
  }

-- | How the type check of a unit starts, and where its result goes.
data UnitCheck
  = -- | Reuse the artifacts of the unit, or check it. The units above get
    -- the result.
    -- The desugar step of the unit goes into the reference.
    UnitCheckFirst !(IORef (IO (IO (Maybe PendingBackend))))
  | -- | Check a unit whose type artifacts agree with the stamp, but whose
    -- objects hold a part of an optimizer interface that changed. The
    -- units above already have its type result from the stamp. They can
    -- read its type artifacts now, so the check does not write them. The
    -- variable gets the desugar step.
    UnitCheckAgain !UnitStamp !(IORef (IO (Maybe PendingBackend)))
  | -- | Give the result of a unit that the stamp of the package shows to be
    -- unchanged. The stamp of the unit is not compared with its inputs again.
    UnitCheckUnchanged

-- | The type facts of a unit, as the units above it take them.
data UnitFacts = UnitFacts
  { -- | The facts that each module of the unit declares.
    unitFactsTypes :: !(ByModule TcInterface),
    -- | Each module of the unit with the facts that it can refer to.
    unitFactsReach :: !(ByModule ModuleReach),
    unitFactsOwnInstanceInterface :: !TcInterface,
    -- | The instance facts of the unit and of the units below it. A unit
    -- that reused its artifacts does not have them: a merge for each such
    -- unit is quadratic in the number of units. See
    -- 'importedInstanceFacts'.
    unitFactsInstances :: !(Maybe InstanceFacts),
    -- | The modules whose instances the unit sees, as a consumer in the
    -- same graph takes them. The field is lazy: only a unit above that
    -- compiles needs the providers of a unit that reused its artifacts.
    unitFactsInstanceProviders :: Set.Set InstanceProvider,
    -- | The facts of the boot files that the unit and the units below it
    -- saw, by the module of their origin, without the modules of the unit.
    -- A unit above sees them: the facts that it imports can refer to a
    -- module that it sees only through a boot file. The field is lazy,
    -- because a unit that reused its artifacts checks its boot files only
    -- when a unit above needs the facts.
    unitFactsBootFacts :: Map.Map ModuleOrigin TcInterface
  }

-- | A unit stamp whose artifact files are not all written yet.
data PendingStamp = PendingStamp
  { pendingStampPath :: !FilePath,
    pendingStampInputs :: ![(Text, Text)],
    pendingStampTypes :: !TypeDigests,
    -- | The type artifacts and the facts artifact, relative to the package.
    pendingStampFrontendFiles :: ![FilePath]
  }

-- | The channels between the tasks of one unit. The results are read by
-- every dependent; the inputs are taken by the single task that consumes
-- them, so the parse tree, the resolved modules, and the System FC each die
-- as soon as the next phase has them.
data UnitRuntime = UnitRuntime
  { runtimeUnit :: !SourceUnit,
    -- | Whether the stamp of the package shows that nothing changed for the
    -- unit. Then its results are ready, and the graph has no task of it.
    runtimeUnchanged :: !Bool,
    -- | What the stamp of the package has for a unit that has tasks.
    runtimeRecorded :: !(Maybe RecordedUnit),
    runtimeResolveTask :: !TaskId,
    runtimeTypeTask :: !TaskId,
    runtimeBackendTask :: !TaskId,
    -- | The task that desugars the checked unit to System FC and writes
    -- its optimizer interface. It is not part of the type-check task, so
    -- the type checks of the units above can start before it ends.
    runtimeDesugarTask :: !TaskId,
    runtimeResolveResult :: !(TMVar ResolveUnitResult),
    runtimeTypeInput :: !(TMVar TypeInput),
    runtimeTypeResult :: !(TMVar TypeUnitResult),
    -- | The desugar step of the unit, which the desugar task takes. The
    -- outer action gives the step. The desugar tasks of the units below
    -- ended when it runs, so it can check their optimizer interfaces.
    runtimeDesugarInput :: !(TMVar (IO (IO (Maybe PendingBackend)))),
    runtimeBackendInput :: !(TMVar (Maybe PendingBackend)),
    -- | Whether the desugar task compiled a unit whose type artifacts are
    -- reused. The archive of the package must then follow its objects.
    runtimeCompiledAgain :: !(IORef Bool),
    -- | The modules of the unit whose flat text waits for the type check,
    -- which gives the types of their typed splices. Each action writes the
    -- text of one module. Only @aihc flatten@ has these modules.
    runtimeFlatModules :: !(IORef (Map.Map Text (Map.Map Syntax.SourceSpan Syntax.Type -> IO ()))),
    -- | The time of each stage of the unit, for the stage report.
    runtimeClock :: !UnitClock
  }

data ModuleCompileConfig = ModuleCompileConfig
  { -- | See 'buildEnvironmentIdentity'. The field is lazy, because the
    -- identity is computed while the build plans.
    compileBuildIdentity :: String,
    -- | The facts that the builds of the command share. A build that a
    -- build starts, such as the build of a build tool, uses them too.
    compileCaches :: !CommandCaches,
    compileKeepCore :: !Bool,
    compileKeepGrin :: !Bool,
    compileKeepLir :: !Bool,
    compileKeepNative :: !Bool,
    compileLint :: !Bool,
    -- | Check the index of every array primitive, as @--check-prim-bounds@
    -- asks. The checks are part of the generated code of a package.
    compileCheckPrimBounds :: !Bool,
    -- | Stop each module at System FC. @build@ merges the System FC of
    -- the whole program and compiles it once. @--lto@ sets this, and so
    -- does a level that optimizes.
    compileLto :: !Bool,
    -- | The System FC passes of the plan, in order. They run on each
    -- module, or on the merged program of a whole-program build.
    compilePasses :: ![Fc.Pass],
    -- | Run the heap points-to analysis of GRIN and its rewrites on each
    -- program that the backend lowers. Only a whole-program plan sets it.
    compileGrinPointsTo :: !Bool,
    -- | The object model that the command line asks for. See
    -- 'enumeratesObjects' for the model that the program gets.
    compileObjectModel :: !ObjectModel,
    -- | Whether a function can return a constructor in registers.
    compileGrinNodeResults :: !Bool,
    -- | The derived instances that the type checker writes as tables, from
    -- the plan of the optimization level.
    compileDerivingTables :: !DerivingTables,
    -- | Write the optimizer interface of each module, and read the
    -- interfaces of the modules it imports. Only a plan that optimizes
    -- each module on its own sets it. See "Aihc.Fc.Interface".
    compileModuleInterfaces :: !Bool,
    -- | Count the heap objects that each unit allocates, as
    -- @--profile-allocations@ asks. Each unit has its own counters and
    -- registers them with the runtime itself.
    compileProfileAllocations :: !Bool,
    -- | Give each unit late cost centres, as @--profile@ asks. Each unit
    -- holds its own descriptors, and the entry starts the profiler.
    compileProfile :: !Bool,
    -- | Count the entries of each function of each unit, as @--ticky@ asks.
    -- Each unit has its own counter table and registers it with the
    -- runtime itself.
    compileTicky :: !Bool,
    -- | Put tick boxes in each module, and write the @.mix@ file of each
    -- module, as @--coverage@ asks. Only the programs and the local packages
    -- get the boxes. Their modules get no System FC passes, so no pass
    -- copies a box into a different module. See "Aihc.Fc.Coverage".
    compileCoverage :: !Bool,
    -- | Count the control-flow edges of each local package, as @aihc fuzz@
    -- asks. The Hackage packages and the core libraries get no counters.
    -- 'slotConfig' selects the packages. See 'Lower.moduleFuzz'.
    compileFuzz :: !Bool,
    -- | Give each private function a named symbol in the objects, as
    -- @--debug-symbols@ asks.
    compileDebugSymbols :: !Bool,
    -- | Give each unit a table of the source of each of its info tables,
    -- as @--info-table-map@ asks. Only the programs and the local packages
    -- get the tables. See 'slotConfig'.
    compileInfoTableMap :: !Bool,
    compileNoCode :: !Bool,
    -- | Write the source text of each module of the package after its
    -- preprocessors and its splices to this directory, as @aihc flatten@
    -- asks. Only the package that the user named writes it.
    compileFlatRoot :: !(Maybe FilePath),
    -- | Write a flat module also when no module exports a name of a splice.
    -- See 'Flatten.flatAllowHidden'.
    compileFlatHidden :: !Bool,
    -- | The level Clang receives for C sources.
    compileOptimization :: !OptimizationLevel,
    -- | The level of the dependencies: the packages that are not local, and
    -- the build tools. See 'Aihc.Cli.Install.withDependencyLevel'.
    compileDependencyOptimization :: !OptimizationLevel,
    compileTarget :: !NativeTarget,
    -- | The code model of the WebAssembly modules of a package the user
    -- named. A dependency always has the static model. The other targets
    -- do not read it.
    compileCodeModel :: !Wasm.CodeModel,
    -- | Where the headers of the target are, for the C compiles of a
    -- package: its @c-sources@, the wrappers of its @capi@ imports and
    -- @hsc2hs@.
    compileHeaderDirectory :: !FilePath,
    -- | Finds hsc2hs when a package needs it, as @--hsc2hs@ asks. The
    -- builds of one command share one locator, so that hsc2hs is found
    -- and downloaded one time. See "Aihc.Cli.BuiltinTool".
    compileHsc2hs :: Hsc2hsLocator,
    -- | Whether the plan of the build patches Hackage releases. The builds
    -- of the splices do the same, so that they use the same packages.
    compilePackagePatches :: !Bool,
    compileVerbose :: String -> IO (),
    -- | Where the timing lines of @--print-timings@ go. Nothing when the
    -- build prints no timings: then no step is forced only to time it.
    compilePrintTimings :: !(Maybe (String -> IO ())),
    -- | Write the stage report of the graph to this file when the graph
    -- ends. See "Aihc.Cli.StageReport".
    compileTimingReport :: !(Maybe FilePath),
    -- | The settings of the shared build cache. Nothing reads them from the
    -- configuration file and the environment.
    compileCacheSettings :: !(Maybe CacheSettings),
    compileUseColor :: !Bool,
    -- | The warning flags of the command line. The report of a package
    -- applies them to the stored warnings. They are not a part of a key
    -- or of a stamp, so a change of the flags compiles no module again.
    compileWarningOptions :: !WarningOptions,
    -- | Where the progress of the build goes.
    compileProgress :: !ProgressReporter,
    -- | Receives the source file of each module that the build compiles,
    -- and the output of each phase of the backend. A tool that shows the
    -- output of each phase, such as @aihc-dev explore@, sets it. The build
    -- gives the values only and does no other work for it.
    compileObserver :: !(Maybe (CompileObservation -> IO ())),
    -- | Whether the System FC passes make optimization remarks, and the
    -- build writes them beside the artifacts of each unit. The remarks do
    -- not change the program. See "Aihc.Fc.Remark".
    compileRemarks :: !Bool,
    -- | Prepares the splices of a module, and gives a function that runs
    -- one splice, to the action. The action runs the splices in source
    -- order and gives the module with their results. It gets the
    -- configuration of the build that runs the splices. "Aihc.Cli.Splice"
    -- supplies it. Without it, the build does not run splices.
    compileSplices :: !(Maybe (ModuleCompileConfig -> SpliceRequest -> (RunSplice -> IO (Module, [Int])) -> IO (Module, [Int]))),
    -- | The packages whose splices run in a native program with no
    -- sandbox (@--unsafe-disable-th-sandbox@). A package without a version
    -- names each version.
    compileNativeSplicePackages :: ![(PackageName, Maybe Version)],
    -- | The splices of each package run in a native program with no
    -- sandbox (@--th-sandboxing=off-by-default@). "Aihc.Cli.Splice" sets
    -- it only if the host can run the code of the target.
    compileNativeSplicesByDefault :: !Bool,
    -- | The host can run the code of the target, so the default splices of
    -- the target run as native code. "Aihc.Cli.Splice" sets it. The store
    -- key marks only the splices that do not run in this default way.
    compileHostRunsTarget :: !Bool,
    -- | The splices of this package run with no sandbox. Such a splice can
    -- give a result that the sandbox does not allow, so the package gets a
    -- store key of its own. 'slotConfig' sets it from
    -- 'compileNativeSplicesByDefault' and 'compileNativeSplicePackages'.
    compileNativeSplices :: !Bool,
    -- | A module of this package can run a splice. A splice has the type
    -- @Q@ of @aihc-internal@, so the package or a package below it must
    -- depend on @aihc-internal@. Only then the splice mode is a part of
    -- the keys of the package. 'slotConfig' sets it. Thus, @aihc-base@ and
    -- @aihc-internal@ get the same store entry in each splice mode.
    compileCanRunSplices :: !Bool,
    -- | Store packages that an install around this one has finished but
    -- not published yet, by the name of their store entry. The install of
    -- a splice package runs inside the install of the module that has the
    -- splice, and that install publishes its store packages only at its
    -- end. With these packages, the inner install does not compile them
    -- again. "Aihc.Cli.Splice" sets it from 'spliceRequestStagedPackages'.
    compileStagedPackages :: !(Map.Map FilePath FilePath),
    -- | The name of a splice package and the package id of its original
    -- package. "Aihc.Cli.Splice" sets it for the build of a splice package.
    compileSpliceOrigin :: !(Maybe (Text, Text)),
    -- | The package id that the quotes of this package give to the names of
    -- the package. A splice package gives the id of its original package,
    -- because its modules are copies of the modules of that package.
    -- 'slotConfig' sets it from 'compileSpliceOrigin'.
    compileQuotePackageId :: !(Maybe Text),
    -- | The cache of the store facts for each install of this config. A
    -- long session, such as @aihc repl@, gives one cache to all of its
    -- installs, so each install does not decode the same facts again.
    -- Give a cache only when no store package changes between the
    -- installs. Without a cache, each install makes a new cache.
    compileProviderCache :: !(Maybe ProviderCache),
    -- | Builds the executable of a build tool for the build host, and gives
    -- its path. A package that has build tools runs its preprocessors with
    -- the directories of the tools first on the search path.
    -- "Aihc.Cli.BuildTool" supplies it. Without it, a package with a build
    -- tool does not build.
    compileBuildTool :: !(Maybe (InstallLocations -> ToolPlan -> IO FilePath))
  }

-- | What 'compileObserver' receives.
data CompileObservation
  = -- | A module of a package, and its source file.
    ObservedSource !Package !Text !FilePath
  | -- | The output of each phase for one module, or for the merged program
    -- of a whole-program build.
    ObservedPhases !PhaseOutput

-- | The output of each phase for one module, or for the merged program of a
-- whole-program build. The System FC is the optimized program that the
-- backend lowers. The GC-GRIN and the module settings are what the backend
-- lowers to Lir.
data PhaseOutput = PhaseOutput
  { -- | The package of the module. The merged program has no package.
    phasePackage :: !(Maybe Package),
    -- | The module name, or @program@ for the merged program.
    phaseModule :: !Text,
    phaseFc :: Fc.Program,
    phaseGrin :: Grin.GrinProgram,
    phaseCpsGrin :: Grin.GrinProgram,
    phaseGcGrin :: Grin.GcGrinProgram,
    phaseLirSettings :: !Lower.ModuleSettings
  }

-- | The module of @aihc-base@ that the generated entry module imports.
entryTopHandlerModule :: Text
entryTopHandlerModule = "GHC.TopHandler"

-- | The name of the module that the driver generates for the entry of an
-- executable.
entryModuleName :: Text
entryModuleName = "Aihc.Entry"

-- | The module gets tick boxes. The user did not write the generated
-- entry module, so it gets none.
coversModule :: ModuleCompileConfig -> Text -> Bool
coversModule config name = compileCoverage config && name /= entryModuleName

-- | The modules of a package of 'componentHiddenDependencies' that the
-- modules of a component see: the module that the generated entry module
-- imports, and the modules that the desugared syntax uses without an
-- import.
implicitModules :: Set.Set Text
implicitModules = Set.fromList (entryTopHandlerModule : builtinFunctionModules <> wiredInterfaceModules)

-- | An executable that the install graph compiles beside the packages of
-- the plan. Its modules are a package of their own, and its units start
-- when the units they import are ready.
data ExecutableComponent = ExecutableComponent
  { -- | The package of the modules. The entry archive of the target refers
    -- to the entry of the package whose identity is @exe@.
    componentPackage :: !Package,
    componentSourceRoot :: !FilePath,
    -- | Where the artifacts of the modules and the C objects are written.
    componentOutputRoot :: !FilePath,
    componentDependencies :: ![PackagePlan],
    -- | The packages of 'componentDependencies' that the stanza of the
    -- component does not name. The driver adds them for the entry
    -- module. The modules of the component see only the implicit modules
    -- of these packages. Thus a test suite that names @rerebase@ and not
    -- @base@ sees only the @Prelude@ of @rerebase@, as with Cabal.
    componentHiddenDependencies :: !(Set.Set PackageName),
    -- | What the progress names the executable.
    componentItem :: !ProgressItem,
    -- | Keep and report the warnings of the modules. This is set for an
    -- executable of a local package.
    componentWarnings :: !Bool,
    -- | The default RTS options of the executable, one option in each
    -- element. The runtime applies them before the options of the command line.
    componentRuntimeOptions :: ![Text],
    -- | The executables that the modules of the component run while they
    -- build. The source filter of a test suite, for example
    -- hspec-discover, is such a tool.
    componentBuildTools :: ![ToolPlan],
    -- | The source files and the C inputs of the executable, given every
    -- package below it as it builds.
    componentInputs :: [InstalledPackage] -> IO ([HackageCabal.FileInfo], HackageCabal.CCompileInfo),
    -- | The source file of a module that the component imports but does
    -- not list. See 'moduleBuildFindModule'.
    componentFindModule :: Text -> IO (Maybe HackageCabal.FileInfo)
  }

-- | An executable after the install graph: its objects, and the packages
-- it links, as they are published.
data CompiledExecutable = CompiledExecutable
  { compiledModuleNames :: ![Text],
    -- | The objects of the modules, and of their capi wrappers. A @--lto@
    -- build has wrapper objects only.
    compiledModuleObjects :: ![FilePath],
    -- | The objects of the C sources of the executable itself.
    compiledCObjects :: ![FilePath],
    compiledCCompileInfo :: !HackageCabal.CCompileInfo,
    -- | Every package below the executable, each once.
    compiledPackages :: ![InstalledPackage],
    -- | The identity of the @aihc-prim@ package that the executable builds against.
    compiledPrimPackage :: !PackageId,
    -- | See 'componentRuntimeOptions'.
    compiledRuntimeOptions :: ![Text],
    -- | The directory of each build tool of the executable, after the
    -- tool is built. See 'componentBuildTools'.
    compiledToolDirectories :: ![FilePath]
  }

data CompiledPackageModules = CompiledPackageModules
  { compiledSources :: ![SourceModule],
    compiledWritten :: !(Set.Set Text),
    compiledReused :: !(Set.Set Text)
  }

data BackendPhaseTimings = BackendPhaseTimings
  { backendDesugarNs :: !Word64,
    -- | The time of the System FC optimizer. The optimized program is
    -- forced inside this timer, so that its work is not in the GRIN time
    -- or in the native time.
    backendOptimizeNs :: !Word64,
    backendGrinNs :: !Word64,
    backendNativeNs :: !Word64,
    backendOtherNs :: !Word64,
    -- | The time of each step of the native stage, a part of
    -- 'backendNativeNs'. It is empty when the build reports no timings.
    backendNativeSteps :: !(Map.Map NativeStep Word64)
  }

instance Semigroup BackendPhaseTimings where
  left <> right =
    BackendPhaseTimings
      { backendDesugarNs = backendDesugarNs left + backendDesugarNs right,
        backendOptimizeNs = backendOptimizeNs left + backendOptimizeNs right,
        backendGrinNs = backendGrinNs left + backendGrinNs right,
        backendNativeNs = backendNativeNs left + backendNativeNs right,
        backendOtherNs = backendOtherNs left + backendOtherNs right,
        backendNativeSteps = Map.unionWith (+) (backendNativeSteps left) (backendNativeSteps right)
      }

instance Monoid BackendPhaseTimings where
  mempty = BackendPhaseTimings 0 0 0 0 0 Map.empty

data PackageTaskContext = PackageTaskContext
  { taskModuleCompileConfig :: !ModuleCompileConfig,
    -- | 'frontendOptionsKey' and 'backendOptionsKey' of the config. They
    -- are lazy, and all units of the package share them.
    taskFrontendOptionsKey :: Text,
    taskBackendOptionsKey :: Text,
    taskStorePath :: !FilePath,
    -- | 'taskStorePath' as a text, for the paths of the module artifacts.
    taskStoreKey :: !Text,
    taskResolvePackage :: !Package,
    taskPrimIdentity :: !PackageId,
    -- | The aliases of local modules that the modules of the package see.
    -- See 'packageLocalReexports'.
    taskLocalReexports :: !(Map.Map Text Text),
    -- | The version of each dependency package of the package.
    taskDependencyVersions :: !DependencyVersions,
    -- | Keep the warnings of each unit. This is set for a local package.
    taskWarnings :: !Bool,
    taskPackageRoot :: !FilePath,
    -- | The modules of the dependency packages. A unit reads the ones it
    -- imports from here.
    taskModuleProvider :: !ModuleProvider,
    taskCapiStubOptions :: !CapiStubOptions,
    -- | The roots of the paths in the stamps of the package.
    taskStampRoots :: !StampRoots,
    -- | The packages below the package, for the check of the optimizer
    -- interfaces that a stamp names.
    taskUsedPackages :: !UsedPackages,
    -- | The shared build cache of a local package. A store package has
    -- none: the store already shares it.
    taskBuildCache :: !(Maybe BuildCache),
    -- | How to write a large module in parts.
    taskModuleParts :: !ModuleParts,
    taskBackendPhaseTimings :: !(IORef BackendPhaseTimings),
    -- | The splices of one module of the graph run while the task holds
    -- this lock. See 'sharedSpliceLock'.
    taskSpliceLock :: !(MVar ()),
    -- | See 'sharedFinishedStaged'.
    taskFinishedStaged :: !(IORef (Map.Map FilePath FilePath)),
    -- | See 'sharedSpliceOnce'.
    taskSpliceOnce :: !(FilePath -> IO FilePath -> IO FilePath),
    -- | The unit of each module of the package.
    taskModuleUnits :: !(Map.Map Text UnitId)
  }

-- | Where the packages of a plan go.
--
-- A package that is immutable for this compiler, which is a Hackage release
-- or a core library, is installed into the store under a directory named by
-- its fingerprint and never changed afterwards. A local package builds in
-- place under the build root, where each unit keeps the artifacts of the
-- previous build and replaces only the ones whose inputs changed.
data InstallLocations = InstallLocations
  { locationStoreRoot :: !FilePath,
    locationBuildRoot :: !FilePath,
    -- | Treat local packages as immutable and install them into the store.
    locationImmutable :: !Bool,
    -- | Build the packages the user named again, even where they exist.
    locationReinstall :: !Bool
  }

-- | What every package of one install shares.
data InstallShared = InstallShared
  { sharedConfig :: !ModuleCompileConfig,
    sharedLocations :: !InstallLocations,
    -- | The temporary store roots of the packages that build. A package is
    -- published from its root when the graph ends, and what is left after
    -- that is removed.
    sharedTemporaryRoots :: !(IORef (Set.Set FilePath)),
    -- | The directory that holds the temporary roots, made when the first
    -- store package builds. A temporary root has the name of the store
    -- entry of its package. Thus a path into a package that builds in the
    -- same install is a path in the store with a different directory for
    -- the store, and a hash that names the store root and this directory
    -- the same gives the same result as a hash of the store entry.
    sharedStagingRoot :: !(MVar (Maybe FilePath)),
    sharedBackendPhaseTimings :: !(IORef BackendPhaseTimings),
    -- | The stage times of each unit of the graph, for the stage report.
    sharedUnitTimes :: !(IORef [IO UnitTimes]),
    -- | The facts of the store modules that the packages read. Each
    -- package reads them through its own provider, and this cache lets
    -- the providers decode each artifact only once.
    sharedProviderCache :: !ProviderCache,
    -- | The digests of the files that the stamps of the local packages
    -- name. The build root keeps them for the next build.
    sharedFileDigests :: !FileDigests,
    -- | The digests of the files that the stamps of the store packages
    -- that build name. The next build does not check those stamps, so
    -- nothing keeps these digests.
    sharedStagedDigests :: !FileDigests,
    -- | The shared build cache, if it is on. See "Aihc.Cli.BuildCache".
    sharedBuildCache :: !(Maybe BuildCache),
    -- | The slots of the tasks of the graph. The additional threads of a
    -- large module also use them. See 'compileFcModules'.
    sharedWorkerSlots :: !WorkerSlots,
    -- | The machine code that the modules of the build share.
    sharedTemplates :: !TemplateCache,
    -- | Held while the splices of one module run. Each run builds packages
    -- and starts an engine, so the modules take turns. The first run builds
    -- the packages of the engine image for @wasm32-wasip3@ and the next
    -- runs find them in the store. Without the lock, the modules with
    -- splices of one package compile the same packages at the same time:
    -- the modules of @morpheus-graphql-server@ did not finish in 900
    -- seconds. A nested build of a splice has a lock of its own, so it does
    -- not wait for the run that started it.
    sharedSpliceLock :: !(MVar ()),
    -- | The store packages of this install that are complete in the
    -- staging directory, by the name of their store entry. A splice of a
    -- module gives them to the install of its splice package. See
    -- 'compileStagedPackages'.
    sharedFinishedStaged :: !(IORef (Map.Map FilePath FilePath)),
    -- | Runs an action of the splices of the graph one time for each key.
    -- The splices of the modules of a package build their native image
    -- with it. See 'spliceRequestOnce'.
    sharedSpliceOnce :: !(FilePath -> IO FilePath -> IO FilePath),
    -- | Builds each build tool of the graph one time, however many
    -- packages need it.
    sharedBuildTools :: !((PackageName, Text, FilePath) -> IO FilePath -> IO FilePath)
  }

-- | One package of a plan, as the graph installs it. The package has four
-- tasks of its own. Configure reads the package and runs its configure
-- script. It waits for no other task, because the script sees only the C
-- compiler. Prepare preprocesses the package, or takes it from the store.
-- Partition cuts its modules into units and adds their tasks. Finish
-- collects the results and archives it. A dependent waits on prepare,
-- partition, and finish, and its units wait on the units they import.
data PackageSlot = PackageSlot
  { slotPlan :: !PackagePlan,
    slotRoot :: !Bool,
    slotDependencies :: ![PackageSlot],
    -- | The dependencies and every package below them, each once. A unit
    -- reads the instance facts of any of them, through the locator.
    slotClosure :: ![PackageSlot],
    -- | The place of the package in the plan, after its dependencies.
    slotOrder :: !Int,
    slotConfigureTask :: !TaskId,
    slotPrepareTask :: !TaskId,
    slotPartitionTask :: !TaskId,
    slotFinishTask :: !TaskId,
    -- | The task that computes the name of the store entry of a store
    -- package. See 'identifySlot'.
    slotIdentityTask :: !TaskId,
    -- | The task that gets the store entry of a store package from the
    -- remote build cache. See 'prefetchSlot'.
    slotPrefetchTask :: !TaskId,
    -- | The task that runs the configure script. See 'configureSlot'.
    slotScriptTask :: !TaskId,
    -- | The inputs of the package, once its configure task read them.
    slotInputs :: !(TMVar PackageInputs),
    -- | The name of the store entry, once the identity task computed it.
    -- Nothing for a package that builds in place, and for a package with
    -- a dependency that has no name.
    slotIdentity :: !(TMVar (Maybe (FilePath, Text))),
    -- | What the prefetch task found.
    slotPrefetched :: !(TMVar Prefetched),
    -- | The inputs of the package and the directory its configure script
    -- wrote, once its script task ran.
    slotConfigured :: !(TMVar (PackageInputs, Maybe FilePath)),
    slotPrepared :: !(TMVar PreparedPackage),
    -- | The unit of each compiled module, once the package is partitioned.
    -- Empty for a package the store already holds.
    slotUnits :: !(TMVar (Map.Map Text UnitRuntime)),
    -- | The package once its finish task ran, in the directory it built in.
    slotBuilt :: !(TMVar InstalledPackage),
    -- | The package once it is published.
    slotInstalled :: !(TMVar InstalledPackage),
    -- | The packages that still read the unit results: the package itself
    -- until it finishes, and each package above it until that finishes.
    slotReaders :: !(TVar Int)
  }

-- | What the prefetch task of a slot found.
data Prefetched = Prefetched
  { -- | The name of the store entry that the prefetch looked for.
    prefetchedIdentity :: !(Maybe Text),
    -- | The store has the entry: it had it, or the prefetch put it there.
    prefetchedInStore :: !Bool,
    -- | The prefetch asked the remote build cache for the entry.
    prefetchedAsked :: !Bool
  }

-- | A package after its prepare task.
data PreparedPackage = PreparedPackage
  { -- | The package as its dependents see it while it builds, in the
    -- directory it builds in. A store package moves when it is published.
    preparedPackage :: !InstalledPackage,
    preparedExposedModules :: ![Text],
    -- | Where the facts of the modules of this package and of every
    -- package below it come from.
    preparedLocator :: !PackageLocator,
    -- | What the package builds from, or nothing when the store holds it.
    preparedBuild :: !(Maybe PackageBuild)
  }

data PackageBuild = PackageBuild
  { buildSourceRoot :: !FilePath,
    -- | Where the artifacts are written: the build directory of a local
    -- package, or a temporary root beside the store entry.
    buildPath :: !FilePath,
    -- | Where a store package is published. A local package stays where it
    -- builds, and has none.
    buildPublishTarget :: !(Maybe PublishTarget),
    buildPackageDirectory :: !FilePath,
    buildUnitIdentity :: !Text,
    buildInputs :: !PackageInputs,
    buildFiles :: ![HackageCabal.FileInfo],
    buildCCompileInfo :: !HackageCabal.CCompileInfo,
    -- | The include directories outside the package that its library
    -- names. See 'externalIncludeDirs'.
    buildExternalIncludeDirs :: ![FilePath],
    -- | The digest of the headers that the foreign sources can include: the
    -- headers of the dependencies, and for a local package also its own
    -- headers. See 'foreignHeadersHash'.
    buildHeaderHash :: !String,
    buildReexports :: !(Map.Map Text (Text, Text)),
    -- | The aliases of local modules that the modules of the package see.
    -- See 'packageLocalReexports'.
    buildLocalReexports :: !(Map.Map Text Text),
    -- | The dependencies as they are while they build.
    buildDependencies :: ![InstalledPackage],
    -- | The objects of the C sources, from a compile that started with the
    -- package. See 'startPackageCFiles'.
    buildCObjects :: !(Maybe (IO [FilePath]))
  }

-- | Whether a package that builds is a store package.
buildImmutable :: PackageBuild -> Bool
buildImmutable = isJust . buildPublishTarget

-- | The store entry of a store package that builds.
data PublishTarget = PublishTarget
  { publishStorePath :: !FilePath,
    -- | Whether the store entry exists and is replaced on publish.
    publishReplaces :: !Bool,
    -- | The key of the package in the remote build cache.
    publishStoreKey :: !Text
  }

-- | What the prepare task of a package starts from.
data PrepareInputs = PrepareInputs
  { prepareSourceRoot :: !FilePath,
    prepareDependencies :: ![InstalledPackage],
    -- | The packages whose headers the C code of the package sees: the
    -- dependencies and every package below them.
    prepareHeaderPackages :: ![InstalledPackage],
    preparePackageInputs :: !PackageInputs,
    -- | The directory that the configure script wrote.
    prepareConfigured :: !(Maybe FilePath),
    -- | The directories of the build tools of the package.
    prepareTools :: !(IO [FilePath])
  }

data PackageInputs = PackageInputs
  { inputCabalFile :: !FilePath,
    inputDescription :: !Cabal.Package,
    -- | The platform and the cabal flags the plan decided, which close
    -- the conditions of the cabal file.
    inputContext :: !HackageCabal.BuildContext,
    -- | The cabal file revision of a Hackage release.
    inputRevision :: !(Maybe Int),
    -- | The digest of the patches of a Hackage release, see
    -- 'planPatchDigest'.
    inputPatchDigest :: !(Maybe String),
    -- | Find the source files of the package. The search reads the
    -- directories of the package, and a package that the store has does
    -- not need its sources.
    inputSources :: !(IO [HackageCabal.FileInfo]),
    inputCCompileInfo :: !HackageCabal.CCompileInfo,
    -- | The configure script of a @build-type: Configure@ package.
    inputConfigureScript :: !(Maybe FilePath),
    -- | The headers the package expects its configure script to write.
    inputAutogenIncludes :: ![FilePath],
    -- | The digest of every file of a core library. A Hackage release
    -- never changes, but the sources of a core library can change while
    -- the compiler stays the same.
    inputSourceDigest :: !(Maybe String),
    -- | What pkg-config gave for the @pkgconfig-depends@ of the package,
    -- for the store key. It is empty when pkg-config did not run.
    inputPkgConfigKey :: ![Text]
  }

readStampText :: FilePath -> IO (Maybe String)
readStampText path = do
  exists <- doesFileExist path
  if exists then Just . BS8.unpack <$> BS.readFile path else pure Nothing

-- | Whether @--keep-native@ and @--keep-lir@ name the same file for the
-- target of the build. An object backend writes its object itself, so the
-- Lir text is the only source there is to keep beside it.
keepNativeIsKeepLir :: ModuleCompileConfig -> Bool
keepNativeIsKeepLir config = nativeSourceIsLir (compileTarget config)

-- | Whether the build keeps the Lir text of each module.
keepsLirText :: ModuleCompileConfig -> Bool
keepsLirText config = compileKeepLir config || (compileKeepNative config && keepNativeIsKeepLir config)

-- | The modules of one package, compiled in a graph: parse tasks at once,
-- the unit tasks once the partition task has cut the modules into units,
-- and a finish task that collects the results.
data ModuleBuild = ModuleBuild
  { moduleBuildConfig :: !ModuleCompileConfig,
    moduleBuildOutputRoot :: !FilePath,
    moduleBuildPackageRoot :: !FilePath,
    moduleBuildPackage :: !Package,
    moduleBuildReexports :: !(Map.Map Text (Text, Text)),
    -- | See 'buildLocalReexports'.
    moduleBuildLocalReexports :: !(Map.Map Text Text),
    -- | What the progress names the package.
    moduleBuildItem :: !ProgressItem,
    moduleBuildFiles :: ![HackageCabal.FileInfo],
    -- | The source file of a module that the modules import but that
    -- 'moduleBuildFiles' does not have. The partition task parses this
    -- file when no dependency has the module.
    moduleBuildFindModule :: !(Text -> IO (Maybe HackageCabal.FileInfo)),
    moduleBuildVersions :: !DependencyVersions,
    moduleBuildCapiOptions :: !CapiStubOptions,
    moduleBuildPrimIdentity :: !PackageId,
    -- | Keep and report the warnings of the modules. This is set for a
    -- local package. A Hackage release and a core library give no warnings.
    moduleBuildWarnings :: !Bool,
    -- | The place of the package among the packages of the graph, which
    -- orders its tasks against theirs.
    moduleBuildOrder :: !Int,
    moduleBuildPartitionTask :: !TaskId,
    moduleBuildFinishTask :: !TaskId,
    -- | The tasks the partition waits on besides the parse tasks: the
    -- partitions of the dependencies, whose units it links to.
    moduleBuildPartitionAfter :: ![TaskId],
    moduleBuildFinishAfter :: ![TaskId],
    -- | The dependencies, read by the partition task.
    moduleBuildDependencies :: !(IO [PreparedDependency]),
    moduleBuildQuoteLibrary :: !QuoteLibrary,
    -- | The version and the flags of each package below the package in the
    -- plan, as plan constraints. See 'planConstraintsOf'.
    moduleBuildPlanConstraints :: ![String],
    -- | The Hackage releases below the package in the plan at their cabal
    -- file revisions. See 'planPinsOf'.
    moduleBuildPlanPins :: ![(Text, [Int], Int)],
    -- | The local packages below the package in the plan, with their
    -- directories. See 'planLocalsOf'.
    moduleBuildPlanLocals :: ![(Text, FilePath)],
    -- | Takes the unit of each compiled module, before the partition task ends.
    moduleBuildPartitioned :: !(Map.Map Text UnitRuntime -> IO ()),
    moduleBuildFinished :: !(CompiledPackageModules -> IO ())
  }

-- | A dependency of a module build, as its partition task sees it.
data PreparedDependency = PreparedDependency
  { dependencyPackage :: !Package,
    dependencyExposed :: !(Set.Set Text),
    dependencySource :: !PackageSource,
    dependencyReexports :: !(Map.Map Text (Text, Text)),
    -- | The unit of each module, for a dependency that compiles in the
    -- same graph; empty for one the store holds.
    dependencyUnits :: !(Map.Map (PackageId, Text) UnitRuntime),
    dependencyLocator :: !PackageLocator
  }

-- | Where a module build finds the quote library, the modules
-- 'quoteLibraryModules' of @aihc-internal@. GHC gives a quote names of
-- @ghc-internal@, which is below each package. Thus, a package can use a
-- quote without a dependency on @template-haskell@.
data QuoteLibrary
  = -- | No package below the component is @aihc-internal@.
    QuoteLibraryAbsent
  | -- | The component sees @aihc-internal@ as a dependency.
    QuoteLibraryVisible
  | -- | @aihc-internal@ is below a dependency. The component sees only the
    -- quote library of it, and only when one of its modules imports that
    -- library.
    QuoteLibraryBelow PackageSlot

-- | The identity of the compiler and of the C toolchain of a target. Each
-- store key and each build cache key has it. The C toolchain part comes
-- from what the tools do, not from their paths. See 'toolchainIdentity'.
buildEnvironmentIdentity :: CommandCaches -> NativeTarget -> IO String
buildEnvironmentIdentity caches target = do
  (compiler, arguments) <- backendCompiler target
  compilerPath <- locateTool compiler
  archiverPath <- locateTool =<< backendArchiver target
  toolchain <- toolchainIdentity (cachedToolchains caches) compilerPath arguments archiverPath
  compilerIdentity <- compilerBuildIdentity
  sdkSettings <- sdkEnvironment
  let headerHash = compilerHeaderIdentity target
  pure (stableHash (map BS8.pack ([compilerIdentity, toolchain, headerHash, show arguments] <> sdkSettings)))

-- | The environment variables that select the SDK of the C compiler and
-- the linker, with their values, when they are set.
--
-- On macOS, Clang and the linker take the SDK from @SDKROOT@, or from the
-- developer directory in @DEVELOPER_DIR@. The compiler path and the
-- arguments stay the same. But the headers and the libraries change, and
-- thus the results of a configure script change. For example, the SDK of
-- macOS 27 has @pipe2@, and the SDK 14.4 of the Nix development shell does
-- not. Without these values in the identity, a store package that was
-- configured outside the shell was used inside the shell, and its link
-- failed.
--
-- A variable that is not set adds nothing. Thus the keys of a build without
-- these variables, such as a Linux build, do not change.
sdkEnvironment :: IO [String]
sdkEnvironment = do
  values <- mapM (\name -> fmap (name,) <$> lookupEnv name) ["SDKROOT", "DEVELOPER_DIR"]
  pure [name <> "=" <> value | Just (name, value) <- values, not (null value)]

-- | The key part of a @--profile@ build. Each heap object of such a build
-- has one more word, its era word, and the runtime reserves the space for
-- it. Thus a package of a profile build and a package of a different build
-- cannot be in one program, and they need two store entries. A build
-- without the flag adds nothing, so its keys stay the same.
profileKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
profileKeyParts config = ["profile" | compileProfile config]

-- | The key part of a build that writes the flat source text. The build
-- must parse and expand each module, so a store entry or a cached unit of
-- a different build cannot be its result.
flatKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
flatKeyParts config = ["flatten" | isJust (compileFlatRoot config)] <> ["flatten-hidden" | compileFlatHidden config]

-- | The compiler and the target.
compilerKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
compilerKeyParts config =
  [ BS8.pack (compileBuildIdentity config),
    TE.encodeUtf8 packageArtifactFormatVersion,
    BS8.pack (show (compileTarget config))
  ]

-- | The key part of a level that is not the default. The default level
-- adds nothing, so the keys of a default build are the keys of a build
-- before the level existed, and the store entries of such a build stay
-- valid.
optimizationKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
optimizationKeyParts config
  | level == defaultOptimizationLevel = []
  | otherwise = [TE.encodeUtf8 (optimizationFlagName level)]
  where
    level = compileOptimization config

-- | Whether a module ignores assertions, as GHC does with
-- @-fignore-asserts@. The choice of the module decides. Without a choice,
-- each level that optimizes ignores assertions, as GHC does with @-O@.
-- The level is a part of the key of the backend outputs, and the choice is
-- a part of the digest of the module. Thus, a change of either compiles the
-- module again.
ignoresAsserts :: ModuleCompileConfig -> Maybe Bool -> Bool
ignoresAsserts config choice = fromMaybe (compileOptimization config /= O0) choice

-- | The name of a level in a manifest flag and a store key.
optimizationFlagName :: OptimizationLevel -> Text
optimizationFlagName level = "O" <> T.pack (renderOptimizationLevel level)

-- | The key part of a build that reads no optimizer interfaces although its
-- level reads them. A @--coverage@ build makes such a config. See
-- 'slotConfig'. The objects of the two builds are different, so neither
-- build can use the objects of the other.
interfaceKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
interfaceKeyParts config =
  ["no-interfaces" | planModuleInterfaces (optimizationPlan (compileLto config) (compileOptimization config)), not (compileModuleInterfaces config), not (compileCoverage config)]

-- | The key part of a @--lto@ build. A build without the flag adds nothing,
-- so its keys stay the keys of a build before the flag existed.
ltoKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
ltoKeyParts config = ["lto" | compileLto config]

-- | Whether the program enumerates its thunks and closures. The model needs
-- the points-to analysis of the whole program, and a target that uses
-- pointer tags.
enumeratesObjects :: ModuleCompileConfig -> Bool
enumeratesObjects config =
  compileObjectModel config == EnumeratedObjects
    && compileGrinPointsTo config
    && Lower.lowerPointerTags (lowerTargetFor (compileTarget config))

-- | The key part of a @--check-prim-bounds@ build. A build without the
-- flag adds nothing, so its keys stay the keys of a build before the flag
-- existed.
checkPrimBoundsKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
checkPrimBoundsKeyParts config = ["check-prim-bounds" | compileCheckPrimBounds config]

-- | The key part of a position-independent package. The static model adds
-- nothing, as the default level adds nothing.
codeModelKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
codeModelKeyParts config = ["position-independent" | compileCodeModel config == Wasm.PositionIndependent]

-- | The key part of a build whose splices do not run in the default way
-- of its target. For a target that the host can run, the default is a
-- native program with no sandbox. For a different target, the default is
-- the WebAssembly sandbox. A default build and a build with no splices add
-- nothing, so they share their store entries. A package that cannot run a
-- splice also adds nothing.
nativeSplicesKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
nativeSplicesKeyParts config
  | not (compileCanRunSplices config) = []
  | compileNativeSplices config && not (compileHostRunsTarget config) = ["native-splices"]
  | isJust (compileSplices config) && not (compileNativeSplices config) && compileHostRunsTarget config = ["sandboxed-splices"]
  | otherwise = []

-- | The package ids that 'resolveUnitQuotes' changes in the quotes of a
-- package: the id of the package, then the id that its quotes give.
quotePackageRename :: ModuleCompileConfig -> Package -> Maybe (Text, Text)
quotePackageRename config package = (packageIdText (packageId package),) <$> compileQuotePackageId config

-- | The key part of a package whose quotes give its names a different
-- package id. The quotes of the package then make different code.
quotePackageKeyParts :: ModuleCompileConfig -> [BS8.ByteString]
quotePackageKeyParts config = ["quote-package " <> TE.encodeUtf8 identity | Just identity <- [compileQuotePackageId config]]

-- | The part of the configuration the type interfaces depend on. The level
-- changes only objects, so a local package that changes its
-- level keeps its interfaces. The results of splices change the modules,
-- so the splice mode is a part.
frontendOptionsKey :: ModuleCompileConfig -> String
frontendOptionsKey config = stableHash (compilerKeyParts config <> nativeSplicesKeyParts config <> quotePackageKeyParts config <> flatKeyParts config)

-- | The part of the configuration the backend outputs depend on.
backendOptionsKey :: ModuleCompileConfig -> String
backendOptionsKey config =
  stableHash
    ( [ BS8.pack (compileBuildIdentity config),
        TE.encodeUtf8 packageArtifactFormatVersion,
        BS8.pack (show (compileTarget config, compileKeepCore config, compileKeepGrin config, compileKeepNative config, compileLint config))
      ]
        <> optimizationKeyParts config
        <> ltoKeyParts config
        <> checkPrimBoundsKeyParts config
        <> codeModelKeyParts config
        <> nativeSplicesKeyParts config
        <> quotePackageKeyParts config
        <> ["profile-allocations" | compileProfileAllocations config]
        <> ["ticky" | compileTicky config]
        <> ["coverage" | compileCoverage config]
        <> interfaceKeyParts config
        <> ["fuzz" | compileFuzz config]
        <> ["profile" | compileProfile config]
        <> ["remarks" | compileRemarks config]
        <> ["debug-symbols" | compileDebugSymbols config]
        <> ["info-table-map" | compileInfoTableMap config]
    )

-- | Show a line that stays, such as a warning, through the progress
-- reporter of the build. A direct write to the terminal goes below the
-- live frame, and the next redraw then does not erase all of the frame.
reportLog :: ModuleCompileConfig -> String -> IO ()
reportLog config = progressReport (compileProgress config) . ProgressLog

unitLabel :: SourceUnit -> Text
unitLabel = T.intercalate "+" . map sourceName . sourceUnitSources

sourceName :: SourceModule -> Text
sourceName = sourceModuleName

wiredTypeModules :: [Text]
wiredTypeModules = ["GHC.CString", "GHC.Classes", "GHC.Prim", "GHC.Prim.Base", "GHC.Prim.Enum", "GHC.Prim.MonadFail", "GHC.Prim.MonadFix", "GHC.Prim.Num", "GHC.Prim.Real", "GHC.Prim.String", "GHC.Tuple", "GHC.Types"]

-- | Modules whose names generated code refers to, but whose order the
-- dependency graph must not fix: a derived @Read@ instance calls the reader
-- of the primitive package and a derived @Lift@ the Template Haskell
-- builders, and a module that derives either does not import them. A
-- package that compiles one of these modules itself does so in its own
-- import order.
--
-- The deriving reference table is the list: a reference added there becomes
-- visible without an import, so the two cannot disagree. The identity of
-- the package does not matter here, because only the module names are
-- taken.
wiredDerivingModules :: [Text]
wiredDerivingModules =
  nub (map referenceModule (derivingReferenceList (primDerivingReferences (PackageId "aihc-prim"))))

-- | Every module whose type interface a compilation needs without an
-- import.
wiredInterfaceModules :: [Text]
wiredInterfaceModules = wiredTypeModules <> ["Control.Arrow", "Control.Exception.Base", "Control.Monad", "Data.Either", "GHC.IsList", "GHC.OverloadedLabels", "GHC.Records", "GHC.StaticPtr.Internal", "Type.Reflection.Literal"] <> wiredDerivingModules

-- | Give the live heap at the end of a phase, or nothing.
type LiveProbe = IO (Maybe Word64)

-- | The time of each phase of 'compileFcModules', in nanoseconds, and the
-- live heap in bytes at the end of each phase. A live heap is there only
-- when the probe measures it.
data LowerTimings = LowerTimings
  { -- | The GRIN phase. It includes the points-to analysis and its rewrites.
    lowerGrinNs :: !Word64,
    lowerPointsToAnalysisNs :: !Word64,
    lowerPointsToRewriteNs :: !Word64,
    -- | Lir, the native source, and the object of the target.
    lowerNativeNs :: !Word64,
    -- | The live heap after the whole GRIN phase, thus after the
    -- points-to rewrites too.
    lowerGrinLive :: !(Maybe Word64),
    lowerPointsToAnalysisLive :: !(Maybe Word64),
    lowerPointsToRewriteLive :: !(Maybe Word64),
    lowerNativeLive :: !(Maybe Word64),
    -- | The time of each step of the native phase, a part of
    -- 'lowerNativeNs'. It is empty when the build reports no timings.
    lowerNativeSteps :: !(Map.Map NativeStep Word64)
  }

-- | The times of two sets of modules add. The live heap of the sum is the
-- larger one.
instance Semigroup LowerTimings where
  LowerTimings a b c d e f g h i <> LowerTimings a' b' c' d' e' f' g' h' i' =
    LowerTimings (a + a') (b + b') (c + c') (d + d') (max e e') (max f f') (max g g') (max h h') (Map.unionWith (+) i i')

instance Monoid LowerTimings where
  mempty = LowerTimings 0 0 0 0 Nothing Nothing Nothing Nothing Map.empty

stableHash :: [BS.ByteString] -> String
stableHash = hashChunks
