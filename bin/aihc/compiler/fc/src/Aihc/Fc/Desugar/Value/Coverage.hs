{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The ticks of the coverage report, and the source spans that give the
-- context of a match.
module Aihc.Fc.Desugar.Value.Coverage
  ( patternBindingSpan,
    coveringSpan,
    withMatchContext,
    withExprMatchContext,
    withFunctionMatchContext,
    withExprSpan,
    expressionBox,
    tickExpr,
    withTick,
    withoutCoverage,
    binaryTicks,
    rhsSourceSpan,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (CoverageState (..), ValueM, ValueState (..), convertCheckedType, convertRuntimeRep, renderSpan, valueKinds)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (spanLocation)
import Aihc.Resolve.Location qualified as Source
import Aihc.Fc.Coverage (BoxLabel (..), CondBox (..), CoverageBox (..), tickPrimitive)
import Aihc.Parser.Syntax (mergeSourceSpans, sourceSpanEndOffset, sourceSpanStartOffset)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcType (..), addrRep, intRep, mkTyConWithOrigin)
import Control.Applicative ((<|>))
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.ByteString qualified as BS
import Data.List (maximumBy, minimumBy)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as T

-- | The span of a pattern binding: from its pattern to its right-hand side.
patternBindingSpan :: Syn.Pattern -> Syn.Rhs Syn.Expr -> Maybe Syn.SourceSpan
patternBindingSpan pattern' rhs =
  coveringSpan (mapMaybe Syn.knownSourceSpan (patternSpans pattern' <> [rhsSourceSpan rhs]))
  where
    patternSpans current =
      case current of
        Syn.PSourceSpan span' _ -> [span']
        Syn.PTc _ inner -> patternSpans inner
        Syn.PParen inner -> patternSpans inner
        Syn.PStrict inner -> patternSpans inner
        _ -> []

-- | The span from the first start to the last end of the spans.
coveringSpan :: [Syn.SourceSpan] -> Maybe Syn.SourceSpan
coveringSpan spans =
  case spans of
    [] -> Nothing
    _ ->
      Just
        ( mergeSourceSpans
            (minimumBy (comparing sourceSpanStartOffset) spans)
            (maximumBy (comparing sourceSpanEndOffset) spans)
        )

-- | Give a match context to the next match that the action starts. The
-- context is the location, a @|@, and the kind of the match, as the
-- run-time error functions of GHC take it.
withMatchContext :: Text -> Maybe Syn.SourceSpan -> ValueM a -> ValueM a
withMatchContext detail span' action = do
  previous <- gets vsMatchContext
  location <- renderSpan span'
  modify' $ \state -> state {vsMatchContext = Just (fromMaybe "<unknown>" location <> "|" <> detail)}
  result <- action
  modify' $ \state -> state {vsMatchContext = previous}
  pure result

-- | Give a match context with the span of the current expression.
withExprMatchContext :: Text -> ValueM a -> ValueM a
withExprMatchContext detail action = do
  span' <- gets vsExprSpan
  withMatchContext detail span' action

-- | Give the context of the equations of a function. The span goes from
-- the first equation to the last equation.
withFunctionMatchContext :: Text -> [Syn.Match] -> ValueM a -> ValueM a
withFunctionMatchContext name matches =
  withMatchContext ("function " <> name) (coveringSpan (mapMaybe (Syn.knownSourceSpan . Syn.matchSourceSpan) matches))

-- | Record the span of the current expression for the action.
withExprSpan :: Maybe Syn.SourceSpan -> ValueM a -> ValueM a
withExprSpan Nothing action = action
withExprSpan span' action = do
  previous <- gets vsExprSpan
  modify' $ \state -> state {vsExprSpan = span'}
  result <- action
  modify' $ \state -> state {vsExprSpan = previous}
  pure result

-- | Put an expression box on the desugared expression of a span, with
-- @--coverage@. A span directly around a different span gets no box of
-- its own: the inner span gets the box, as a parenthesis does in GHC.
expressionBox :: Syn.SourceSpan -> Syn.Expr -> Expr -> ValueM Expr
expressionBox span' inner desugared
  | spannedDirectly inner = pure desugared
  | otherwise = tickExpr (Syn.knownSourceSpan span') (ExpBox False) desugared
  where
    spannedDirectly expression =
      case expression of
        Syn.ESourceSpan {} -> True
        Syn.EParen next -> spannedDirectly next
        Syn.ETc _ next -> spannedDirectly next
        _ -> False

-- | Count each evaluation of an expression in a new box, with
-- @--coverage@. The box of a function counts the calls: the tick goes
-- below the lambdas. A span that 'Nothing' or the module does not know
-- gets no box.
tickExpr :: Maybe Syn.SourceSpan -> BoxLabel -> Expr -> ValueM Expr
tickExpr maybeSpan label expression = do
  tick <- newTick maybeSpan label
  pure (maybe expression (`underLambdas` expression) tick)
  where
    underLambdas tick expr =
      case expr of
        ExLam binder body -> ExLam binder (underLambdas tick body)
        ExTyLam binder body -> ExTyLam binder (underLambdas tick body)
        _ -> withTick tick expr

-- | Evaluate the tick, then the expression.
withTick :: Expr -> Expr -> Expr
withTick tick expression = ExCase tick Nothing (Alt AltDefault [] [] expression :| [])

-- | A new box and the tick call that counts it, with @--coverage@. The
-- hash and the count of the call are 0 here. 'finishCoverage' gives them
-- their values when the module is complete.
newTick :: Maybe Syn.SourceSpan -> BoxLabel -> ValueM (Maybe Expr)
newTick maybeSpan label = do
  coverage <- gets vsCoverage
  source <- gets vsModuleSource
  case (coverage, maybeSpan >>= spanLocation source) of
    (Just state, Just (Source.SourceLocation _ startLine startColumn endLine endColumn))
      | coverageActive state -> do
          let index = coverageCount state
              box =
                CoverageBox
                  { boxStartLine = startLine,
                    boxStartColumn = startColumn,
                    boxEndLine = endLine,
                    -- The end column of a span is the column after the
                    -- part. The end column of a box is the last column of
                    -- the part.
                    boxEndColumn = max 1 (endColumn - 1),
                    boxLabel = label
                  }
          modify' $ \current -> current {vsCoverage = Just state {coverageBoxesRev = box : coverageBoxesRev state, coverageCount = index + 1}}
          package <- gets (cePrimPackage . vsConvertEnv)
          kinds <- valueKinds
          addrRepresentation <- convertRuntimeRep (addrRep kinds)
          intRepresentation <- convertRuntimeRep (intRep kinds)
          let primType name = TcTyCon (mkTyConWithOrigin package "GHC.Prim" name 0) []
              intType = primType "Int#"
          callType <- convertCheckedType (TcFunTy (primType "Addr#") (TcFunTy intType (TcFunTy intType (TcFunTy intType intType))))
          addrType <- convertCheckedType (primType "Addr#")
          intType' <- convertCheckedType intType
          let name = Name tickPrimitive SortValue (OriginTop package "GHC.Prim")
              moduleName' = BS.pack (map (fromIntegral . fromEnum) (T.unpack (coverageModule state)))
              int value = ExLit (LitInt intRepresentation value) intType'
          pure (Just (ExForeignCall (ForeignCall name Prim [] callType) [] [ExLit (LitAddr addrRepresentation moduleName') addrType, int 0, int 0, int (toInteger index)]))
    _ -> pure Nothing

-- | Make no boxes in the action.
withoutCoverage :: ValueM a -> ValueM a
withoutCoverage action = do
  previous <- gets vsCoverage
  case previous of
    Nothing -> action
    Just state -> do
      modify' $ \current -> current {vsCoverage = Just state {coverageActive = False}}
      result <- action
      modify' $ \current -> current {vsCoverage = (\now -> now {coverageActive = coverageActive state}) <$> vsCoverage current}
      pure result

-- | The two boxes of a Boolean test: one counts the results 'True', and
-- one counts the results 'False'. A test that is the name @otherwise@ or
-- the constructor 'True' cannot give 'False', so it gets no boxes. The
-- boxes have the given span, or else the span of the condition.
binaryTicks :: CondBox -> Maybe Syn.SourceSpan -> Syn.Expr -> ValueM (Expr -> Expr, Expr -> Expr)
binaryTicks kind given condition
  | alwaysTrue condition = pure (id, id)
  | otherwise = do
      let span' = (given >>= Syn.knownSourceSpan) <|> exprSourceSpan condition
      onTrue <- newTick span' (BinBox kind True)
      onFalse <- newTick span' (BinBox kind False)
      pure (maybe id withTick onTrue, maybe id withTick onFalse)
  where
    alwaysTrue expression =
      case expression of
        Syn.ESourceSpan _ inner -> alwaysTrue inner
        Syn.EParen inner -> alwaysTrue inner
        Syn.ETc _ inner -> alwaysTrue inner
        Syn.EVar name -> Syn.nameText name `elem` ["otherwise", "True"]
        _ -> False

-- | The span of an expression: the first span around it. An operator
-- application and a function application can have no span of their own.
-- Their span then goes from the span of the first part to the span of
-- the last part.
exprSourceSpan :: Syn.Expr -> Maybe Syn.SourceSpan
exprSourceSpan expression =
  case expression of
    Syn.ESourceSpan span' inner -> Syn.knownSourceSpan span' <|> exprSourceSpan inner
    Syn.EParen inner -> exprSourceSpan inner
    Syn.ETc _ inner -> exprSourceSpan inner
    Syn.EInfix left _ right -> joined left right
    Syn.EApp function argument -> joined function argument
    _ -> Nothing
  where
    joined first lastPart =
      case (exprSourceSpan first, exprSourceSpan lastPart) of
        (Just start, Just end) -> Just (mergeSourceSpans start end)
        (start, end) -> start <|> end

rhsSourceSpan :: Syn.Rhs Syn.Expr -> Syn.SourceSpan
rhsSourceSpan rhs =
  case rhs of
    Syn.UnguardedRhs span' _ _ _ -> span'
    Syn.GuardedRhss span' _ _ _ -> span'
