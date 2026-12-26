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
    InterfaceSearch,
    startInterfaceSearch,
    extendInterfaceSearch,
    InterfaceReach (..),
    interfaceReach,
    restrictInterface,
    InterfacePart (..),
    interfaceParts,
    interfaceFactNames,
    InterfaceIndex,
    interfaceIndex,
    graftIndexed,
    graftMore,
    stripInterfaces,
    pruneProgram,
    dropRules,
    foreignExportNames,
    canonicalForeignCalls,
    inlineProgram,
    etaExpandProgram,
    demandProgram,
    simplifyProgram,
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
    moduleEnv,
    programEnv,
    finishPasses,
    PassReport (..),
    SplitScope (..),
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
    passCopiesBodies,
    programSize,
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

import Aihc.Fc.Arity (EtaReport (..), etaExpandProgram)
import Aihc.Fc.Binary (decodeProgram, encodeProgram, encodeProgramWithoutLocations, interfaceFileName, programFileName, readProgramFile, writeProgramFile)
import Aihc.Fc.Canonical (canonicalForeignCalls)
import Aihc.Fc.Demand (DemandReport (..), DemandRewrites (..), demandProgram)
import Aihc.Fc.Desugar (DesugarConfig (..), DesugarFacts (..), FactIndex, FcDesugarResult (..), RuntimeErrorFunctions (..), allPublicDesugarConfig, desugarModuleFc, desugarModuleFcWith, factIndex, moduleDesugarConfig, resolvedModuleOrigin, withBuiltinRuntimeErrors, withIgnoredAsserts)
import Aihc.Fc.Inline (InlineConfig (..), InlinePolicy (..), InlineReport (..), growPolicy, inlineProgram, largeGrowPolicy, quickPolicy, shrinkPolicy)
import Aihc.Fc.Interface (Grafted (..), InterfaceIndex, InterfacePart (..), InterfaceReach (..), InterfaceSearch, extendInterfaceSearch, interfaceFactNames, interfaceParts, interfaceReach, restrictInterface, startInterfaceSearch, InterfacePolicy (..), defaultInterfacePolicy, exposeInterfaceHelpers, graftIndexed, graftMore, interfaceIndex, moduleInterface, stripInterfaces)
import Aihc.Fc.Lint (LintError (..), ModuleLoader, lintProgram, loadScopeClosure, storeModuleLoader)
import Aihc.Fc.Merge (mergePrograms)
import Aihc.Fc.Name
import Aihc.Fc.Origins (declaredHome)
import Aihc.Fc.Parser (FcParseError, parseProgram, renderParseError)
import Aihc.Fc.Pass (Pass (..), PassEnv (..), PassReport (..), PassState (..), Unfoldings, finishPasses, forcePassState, graftBeforePass, moduleEnv, passCopiesBodies, passName, programEnv, runGraftedPass, runGraftedPasses, runPass, runPasses, startPasses)
import Aihc.Fc.Pretty (renderProgram, renderProgramSections)
import Aihc.Fc.Remark
import Aihc.Fc.Prune (dropRules, foreignExportNames, pruneProgram)
import Aihc.Fc.Share (shareProgram)
import Aihc.Fc.Simplify (SimplifyReport (..), simplifyProgram)
import Aihc.Fc.Size (programSize)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.WorkerWrapper (SplitScope (..))
