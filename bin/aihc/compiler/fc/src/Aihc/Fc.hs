-- | System FC language.
module Aihc.Fc
  ( module Aihc.Fc.Syntax,
    module Aihc.Fc.Name,
    module Aihc.Fc.Remark,
    renderProgram,
    renderProgramSections,
    encodeProgram,
    encodeProgramWithoutLocations,
    decodeProgram,
    readProgramFile,
    writeProgramFile,
    programFileName,
    interfaceFileName,
    parseProgram,
    renderParseError,
    FcParseError,
    tidyProgram,
    shareProgram,
    mergePrograms,
    declaredHome,
    InterfacePolicy (..),
    defaultInterfacePolicy,
    moduleInterface,
    exposeInterfaceHelpers,
    Grafted (..),
    InterfaceRoots (..),
    interfaceRoots,
    InterfaceSearch,
    startInterfaceSearch,
    extendInterfaceSearch,
    interfaceSlice,
    InterfaceIndex,
    interfaceIndex,
    graftIndexed,
    stripInterfaces,
    pruneProgram,
    dropRules,
    foreignExportNames,
    canonicalForeignCalls,
    EtaReport (..),
    DemandReport (..),
    DemandRewrites (..),
    InlineConfig (..),
    InlinePolicy (..),
    shrinkPolicy,
    quickPolicy,
    growPolicy,
    largeGrowPolicy,
    InlineReport (..),
    SimplifyReport (..),
    Pass (..),
    PassEnv (..),
    programEnv,
    finishPasses,
    PassReport (..),
    SplitScope (..),
    SumResults (..),
    passName,
    PassState (..),
    forcePassState,
    Unfoldings,
    startPasses,
    runPass,
    runGraftedPass,
    runPasses,
    runGraftedPasses,
    graftBeforePass,
    desugarModuleFc,
    desugarModuleFcWith,
    DesugarFacts (..),
    FactIndex,
    factIndex,
    resolvedModuleOrigin,
    DesugarConfig (..),
    RuntimeErrorFunctions (..),
    withBuiltinRuntimeErrors,
    withIgnoredAsserts,
    moduleDesugarConfig,
    allPublicDesugarConfig,
    FcDesugarResult (..),
    lintProgram,
    loadScopeClosure,
    ModuleLoader,
    storeModuleLoader,
    LintError (..),
  )
where

import Aihc.Fc.Arity (EtaReport (..))
import Aihc.Fc.Binary (decodeProgram, encodeProgram, encodeProgramWithoutLocations, interfaceFileName, programFileName, readProgramFile, writeProgramFile)
import Aihc.Fc.Canonical (canonicalForeignCalls)
import Aihc.Fc.Demand (DemandReport (..), DemandRewrites (..))
import Aihc.Fc.Desugar (DesugarConfig (..), DesugarFacts (..), FactIndex, FcDesugarResult (..), RuntimeErrorFunctions (..), allPublicDesugarConfig, desugarModuleFc, desugarModuleFcWith, factIndex, moduleDesugarConfig, resolvedModuleOrigin, withBuiltinRuntimeErrors, withIgnoredAsserts)
import Aihc.Fc.Inline (InlineConfig (..), InlinePolicy (..), InlineReport (..), growPolicy, largeGrowPolicy, quickPolicy, shrinkPolicy)
import Aihc.Fc.Interface (Grafted (..), InterfaceIndex, InterfaceRoots (..), InterfaceSearch, extendInterfaceSearch, interfaceRoots, interfaceSlice, startInterfaceSearch, InterfacePolicy (..), defaultInterfacePolicy, exposeInterfaceHelpers, graftIndexed, interfaceIndex, moduleInterface, stripInterfaces)
import Aihc.Fc.Lint (LintError (..), ModuleLoader, lintProgram, loadScopeClosure, storeModuleLoader)
import Aihc.Fc.Merge (mergePrograms)
import Aihc.Fc.Name
import Aihc.Fc.Origins (declaredHome)
import Aihc.Fc.Parser (FcParseError, parseProgram, renderParseError)
import Aihc.Fc.Pass (Pass (..), PassEnv (..), PassReport (..), PassState (..), Unfoldings, finishPasses, forcePassState, graftBeforePass, passName, programEnv, runGraftedPass, runGraftedPasses, runPass, runPasses, startPasses)
import Aihc.Fc.Pretty (renderProgram, renderProgramSections)
import Aihc.Fc.Remark
import Aihc.Fc.Prune (dropRules, foreignExportNames, pruneProgram)
import Aihc.Fc.Share (shareProgram)
import Aihc.Fc.Simplify (SimplifyReport (..))
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.WorkerWrapper (SplitScope (..), SumResults (..))
