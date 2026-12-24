{-# LANGUAGE PatternSynonyms #-}

-- | Give the modules of one check different ranges of source offsets.
--
-- A source span holds only byte offsets, thus the spans of two modules can
-- be equal. The type checker checks the modules of an import cycle
-- together, and each diagnostic must go to its own module.
module Aihc.Tc.SpanRange
  ( separateSpanRanges,
  )
where

import Aihc.Resolve (ResolutionResult (..), ResolveError (..), Resolved (..), ResolvedModule (..), withModuleSourceBase)
import Aihc.Resolve.Syntax (SourceSpan, noSourceSpan, pattern SourceSpan)
import Aihc.Resolve.Syntax.Traverse (Walk (..), idWalk, walk)
import Control.Monad.Trans.State.Strict (State, modify', runState)
import Data.List (mapAccumL)

-- | Move the spans of each module after the spans of the modules before
-- it, and record the start of the range in the source of the module. One
-- module keeps its spans, thus the usual check has no cost.
separateSpanRanges :: [ResolvedModule] -> [ResolvedModule]
separateSpanRanges resolved =
  case resolved of
    _ : _ : _ -> snd (mapAccumL moveSpans 0 resolved)
    _ -> resolved

-- | Move the spans of one module to the given base. The result has the
-- base of the next module.
moveSpans :: Int -> ResolvedModule -> (Int, ResolvedModule)
moveSpans base resolved =
  ( end + 1,
    resolved
      { resolvedModuleSyntax = syntax,
        resolvedModuleSource = withModuleSourceBase base (resolvedModuleSource resolved)
      }
  )
  where
    (syntax, end) = runState (walk moveWalk (resolvedModuleSyntax resolved)) base
    moveWalk = idWalk {walkSourceSpan = move, walkResolution = moveResolution}

    move :: SourceSpan -> State Int SourceSpan
    move span'
      | span' == noSourceSpan = pure span'
      | SourceSpan start stop <- span' = do
          modify' (max (base + stop))
          pure (SourceSpan (base + start) (base + stop))

    moveResolution result =
      case result of
        ResolutionOk target -> (\span' -> ResolutionOk target {resolutionSpan = span'}) <$> traverse move (resolutionSpan target)
        ResolutionError failure -> (\span' -> ResolutionError failure {resolveErrorSpan = span'}) <$> traverse move (resolveErrorSpan failure)
