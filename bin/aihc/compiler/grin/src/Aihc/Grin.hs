-- | AIHC's strict Graph Reduction Intermediate Notation dialect.
module Aihc.Grin
  ( module Aihc.Grin.Syntax,
    normalizeGrinProgram,
    optimizeArrayLoops,
    bundleFetchedArguments,
    removeUnusedParameters,
    normalizeGrinExpr,
    CpsGrinProgram,
    CpsGrinError (..),
    ContinuationFrameKind (..),
    continuationFrameKindCode,
    cpsContinuationFrames,
    cpsContinuationFunctions,
    cpsFunctionContinuations,
    cpsGrinProgram,
    toCpsGrin,
    GcGrinProgram,
    entryGcProgram,
    gcContinuationFrames,
    gcContinuationFunctions,
    gcFunctionContinuations,
    gcGrinProgram,
    lowerGc,
    mergeIdenticalFunctions,
    lowerProgram,
    lowerCompactProgram,
    finishGrinProgram,
    PointsTo,
    PointsToStats (..),
    PointsToRewrites (..),
    analyzePointsTo,
    analyzePointsToWith,
    widenLimit,
    pointsToStats,
    rewriteWithPointsTo,
    totalPointsToRewrites,
    lintProgram,
    lintCpsProgram,
    lintGcProgram,
    lintNodeArities,
    GrinLintError (..),
    GrinParseError,
    parseProgram,
    parseExpr,
    renderParseError,
    prettyProgram,
    prettyProgramSections,
  )
where

import Aihc.Grin.Anf (normalizeGrinExpr, normalizeGrinProgram)
import Aihc.Grin.ArrayLoops (optimizeArrayLoops)
import Aihc.Grin.Bundle (bundleFetchedArguments)
import Aihc.Grin.Cps
  ( ContinuationFrameKind (..),
    CpsGrinError (..),
    CpsGrinProgram,
    continuationFrameKindCode,
    cpsContinuationFrames,
    cpsContinuationFunctions,
    cpsFunctionContinuations,
    cpsGrinProgram,
    toCpsGrin,
  )
import Aihc.Grin.Gc (GcGrinProgram, entryGcProgram, gcContinuationFrames, gcContinuationFunctions, gcFunctionContinuations, gcGrinProgram, lowerGc)
import Aihc.Grin.Lint (GrinLintError (..), lintCpsProgram, lintGcProgram, lintNodeArities, lintProgram)
import Aihc.Grin.Lower (finishGrinProgram, lowerCompactProgram, lowerProgram)
import Aihc.Grin.Merge (mergeIdenticalFunctions)
import Aihc.Grin.Parser (GrinParseError, parseExpr, parseProgram, renderParseError)
import Aihc.Grin.PointsTo (PointsTo, PointsToRewrites (..), PointsToStats (..), analyzePointsTo, analyzePointsToWith, pointsToStats, rewriteWithPointsTo, totalPointsToRewrites, widenLimit)
import Aihc.Grin.Pretty (prettyProgram, prettyProgramSections)
import Aihc.Grin.Syntax
import Aihc.Grin.UnusedParameters (removeUnusedParameters)
