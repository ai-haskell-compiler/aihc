-- | The source locations of bindings and lambdas, for the profiler.
module Aihc.Fc.Desugar.Value.Expr.Location
  ( LocalAllocation (..),
    valueGroupSpans,
    noteBinder,
    isLambdaSyntax,
    noteLambda,
    sourceLocationOf,
    allocationLocals,
  )
where

import Aihc.Fc.Desugar.Value.Coverage (rhsSourceSpan)
import Aihc.Fc.Desugar.Value.Group (PatternForce (..), ValueGroup (..))
import Aihc.Fc.Desugar.Value.Monad (ValueM, ValueState (..), joinSourceLocations, spanSourceLocation)
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..))
import Aihc.Tc.Annotations (TcAnnotation (..))
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcModuleIdentity (..), TcType (..))
import Aihc.Tc.Types qualified as Tc
import Control.Monad.Trans.State.Strict (gets)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, mapMaybe, maybeToList)
import Data.Text (Text)

data LocalAllocation
  = LocalNamedAllocation !Entity !Binder !TcType !ValueGroup !(Maybe TcAnnotation)
  | LocalPatternAllocation !Syn.Pattern !(Syn.Rhs Syn.Expr) !Binder !TcType ![(Entity, Binder, TcType)] !PatternForce
  | LocalImplicitParamAllocation !Text !(Syn.Rhs Syn.Expr) !Binder !TcType

-- | The spans of the equations of a local binding, or of the binder and
-- the right-hand side of a binding without arguments. The map gives the
-- span of the binder of each binding without arguments.
valueGroupSpans :: Map Text Syn.SourceSpan -> ValueGroup -> [Syn.SourceSpan]
valueGroupSpans nameSpans group =
  case group of
    FunctionGroup _ _ matches _ -> mapMaybe (Syn.knownSourceSpan . Syn.matchSourceSpan) matches
    PatternGroup _ name rhs _ -> maybeToList (Map.lookup name nameSpans) <> maybeToList (Syn.knownSourceSpan (rhsSourceSpan rhs))

-- | Give a local binder the place in the source that covers the spans. A
-- binder without a known span keeps no place.
noteBinder :: [Syn.SourceSpan] -> Binder -> ValueM Binder
noteBinder spans binder = do
  locations <- catMaybes <$> mapM sourceLocationOf spans
  pure $ case locations of
    [] -> binder
    _ -> binder {binderSource = SourceNote (Just (foldr1 joinSourceLocations locations))}

-- | Whether an expression is a lambda below its wrappers.
isLambdaSyntax :: Syn.Expr -> Bool
isLambdaSyntax expression =
  case expression of
    Syn.ELambdaPats {} -> True
    Syn.ELambdaCase {} -> True
    Syn.ELambdaCases {} -> True
    Syn.ETc _ inner -> isLambdaSyntax inner
    Syn.EParen inner -> isLambdaSyntax inner
    Syn.ESourceSpan _ inner -> isLambdaSyntax inner
    _ -> False

-- | Give the first value binder of a desugared lambda a place in the
-- source, if it has none. An inner span of the same lambda is more exact,
-- so it stays.
noteLambda :: SourceLocation -> Expr -> Expr
noteLambda location expression =
  case expression of
    ExTyLam binder body -> ExTyLam binder (noteLambda location body)
    ExCast inner coercion -> ExCast (noteLambda location inner) coercion
    ExPack package witness inner -> ExPack package witness (noteLambda location inner)
    ExLam binder body
      | Nothing <- sourceNoteLocation (binderSource binder) ->
          ExLam binder {binderSource = SourceNote (Just location)} body
    _ -> expression

-- | The place in the source of a span in the module that desugaring works
-- on.
sourceLocationOf :: Syn.SourceSpan -> ValueM (Maybe SourceLocation)
sourceLocationOf span' = do
  moduleName' <- gets (Tc.moduleIdentityName . vsModuleOrigin)
  source <- gets vsModuleSource
  pure (spanSourceLocation moduleName' source span')

allocationLocals :: LocalAllocation -> [(Entity, (Binder, TcType))]
allocationLocals allocation =
  case allocation of
    LocalNamedAllocation key binder ty _ _ -> [(key, (binder, ty))]
    LocalPatternAllocation _ _ _ _ binders _ -> [(key, (binder, ty)) | (key, binder, ty) <- binders]
    LocalImplicitParamAllocation {} -> []
