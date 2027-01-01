-- | The errors and the warnings of the type checker.
module Aihc.Tc.Monad.Diagnostics
  ( emitDiagnostic,
    emitError,
    emitWarning,
    diagnosticLoc,
    withAmbientSpan,
    sourceLocation,
    withErrorTracking,
    tcSpeculate,
    TcSnapshot (..),
    saveTcSnapshot,
    restoreTcSnapshot,
    restoreMetaSolutions,
    currentErrorCount,
  )
where

import Aihc.Resolve (SourceLocation, spanLocationIn)
import Aihc.Tc.Error
import Aihc.Tc.Monad.Solver (getTopLevelDeferredCts)
import Aihc.Tc.Monad.State
  ( TcDeclarations (..),
    TcEnv (..),
    TcM (..),
    TcState (..),
    asks,
    getTcState,
    getsDeclarations,
    getsTcState,
    local,
    modifyDeclarations,
    modifyTcState,
    putTcState,
  )
import Aihc.Tc.Syntax (SourceSpan)
import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.IntMap.Strict qualified as IntMap
import Data.Text (Text)

-- | Emit a diagnostic (error or warning).
emitDiagnostic :: TcDiagnostic -> TcM ()
emitDiagnostic d = modifyDeclarations $ \s ->
  s {tcsDiagnostics = d : tcsDiagnostics s}

-- | Emit an error diagnostic. Without a span it reports at the
-- declaration being checked, when one is known.
emitError :: Maybe SourceSpan -> TcErrorKind -> TcM ()
emitError loc kind = do
  location <- diagnosticLoc loc
  emitDiagnostic
    TcDiagnostic
      { diagLoc = location,
        diagSeverity = TcError,
        diagKind = kind
      }

-- | Emit a warning diagnostic. The first argument is the name of the GHC
-- warning flag that controls the warning, without @-W@. Without a span it
-- reports at the declaration being checked, when one is known.
emitWarning :: Maybe Text -> Maybe SourceSpan -> TcErrorKind -> TcM ()
emitWarning flag loc kind = do
  location <- diagnosticLoc loc
  emitDiagnostic
    TcDiagnostic
      { diagLoc = location,
        diagSeverity = TcWarning flag,
        diagKind = kind
      }

-- | Where a diagnostic reports: its own span, or the span of the
-- declaration being checked when it has none of its own.
diagnosticLoc :: Maybe SourceSpan -> TcM (Maybe SourceSpan)
diagnosticLoc loc = (loc <|>) <$> asks tcEnvAmbientSpan

-- | Run an action with the span of the declaration it checks, so its
-- span-less diagnostics report there. A declaration the compiler
-- synthesized has no span, and keeps the span of the enclosing one.
withAmbientSpan :: Maybe SourceSpan -> TcM a -> TcM a
withAmbientSpan Nothing action = action
withAmbientSpan sp action = local (\env -> env {tcEnvAmbientSpan = sp}) action

-- | The location of a span of a module of the check, if it has one.
sourceLocation :: SourceSpan -> TcM (Maybe SourceLocation)
sourceLocation span' = (`spanLocationIn` span') <$> asks tcEnvSources

-- | Run a recoverable phase and report whether it emitted any errors.
--
-- The type checker intentionally keeps going after many local errors so later
-- declarations can still be checked. Callers that produce successful
-- elaboration metadata use this to avoid treating a recovered binding as a
-- checked binding.
withErrorTracking :: TcM a -> TcM (a, Bool)
withErrorTracking action = do
  before <- currentErrorCount
  deferredBefore <- getTopLevelDeferredCts
  result <- action
  after <- currentErrorCount
  -- A region with an error already has a diagnostic. The constraints that
  -- it deferred to the end of the module would only add more diagnostics.
  when (after > before) $
    modifyDeclarations $ \state -> state {tcsTopLevelDeferredCts = deferredBefore}
  pure (result, after > before)

-- | Run an action, then discard every change it made to the type-checker
-- state.
--
-- Defaulting uses this to test a candidate type against a class constraint
-- without committing the evidence, the meta-variable solutions, or the
-- diagnostics that the trial produces. The unique supply rolls back too, so
-- the result must not mention a unique that the action allocated.
tcSpeculate :: TcM a -> TcM a
tcSpeculate action = do
  saved <- getTcState
  result <- action
  putTcState saved
  pure result

-- | The checker state at one point, to go back to it.
newtype TcSnapshot = TcSnapshot TcState

saveTcSnapshot :: TcM TcSnapshot
saveTcSnapshot = getsTcState TcSnapshot

-- | Go back to a saved state. The unique supply stays as it is now, so a
-- fresh unique never repeats a unique that was given out after the save.
restoreTcSnapshot :: TcSnapshot -> TcM ()
restoreTcSnapshot (TcSnapshot saved) =
  modifyTcState $ \current -> saved {tcsNextUnique = tcsNextUnique current}

-- | Remove the solutions that the meta-variables got after the save. The
-- tables of the solver stay, thus the checker does not do that work again.
restoreMetaSolutions :: TcSnapshot -> TcM ()
restoreMetaSolutions (TcSnapshot saved) =
  modifyTcState $ \current ->
    current
      { tcsMetaSolutions = tcsMetaSolutions saved,
        tcsLowestSolvedMeta = tcsLowestSolvedMeta saved,
        tcsMetaLevels = IntMap.union (tcsMetaLevels saved) (tcsMetaLevels current),
        tcsEscapedSkolems = tcsEscapedSkolems saved
      }

currentErrorCount :: TcM Int
currentErrorCount =
  getsDeclarations $ length . filter isError . tcsDiagnostics
  where
    isError diagnostic = diagSeverity diagnostic == TcError
