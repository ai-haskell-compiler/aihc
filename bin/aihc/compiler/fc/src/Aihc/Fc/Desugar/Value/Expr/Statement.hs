{-# LANGUAGE OverloadedStrings #-}

-- | The statements of do blocks and comprehensions.
module Aihc.Fc.Desugar.Value.Expr.Statement
  ( localsTuple,
    splitLastTransform,
    groupVariable,
    listElementType,
    listTypeFromElement,
    doBindFailure,
    recStmtAnnotations,
    recStmtKnotVariables,
    doPatternFamily,
    doPatternNewtype,
    peelDoStatement,
    doBindArgumentType,
    doBindResultType,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Arrow (recTupleSelections, recTupleValue)
import Aihc.Fc.Desugar.Value.Evidence (desugarStringValue)
import Aihc.Fc.Desugar.Value.Literal (syntaxResolved)
import Aihc.Fc.Desugar.Value.Monad
  ( ValueM,
    ValueState (..),
    convertCheckedType,
    failValue,
    freshBinder,
    listCase,
    listConstructors,
    nameTermKey,
    newtypeConstructorOf,
    renderSpan,
  )
import Aihc.Fc.Desugar.Value.Occurrence (desugarCastMethod, familyConstructorData)
import Aihc.Fc.Desugar.Value.Pattern (nameAnnotation, patternConstructorSourceName)
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..), RecKnotVariables (..))
import Aihc.Tc (DataFamilyInstanceInfo (..), DataTypeInfo (..))
import Aihc.Tc.Annotations (TcAnnotated (..), TcAnnotation (..), TcCastAnnotation (..), TcRecStmt (..))
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcType (..), mkTyConWithOrigin, tyConName)
import Control.Applicative ((<|>))
import Control.Monad (forM)
import Control.Monad.Trans.State.Strict (gets)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | The tuple of the current values of some local variables.
localsTuple :: String -> TcType -> [(Entity, TcType)] -> ValueM Expr
localsTuple construct tupleType variables = do
  locals <- gets vsLocals
  values <- forM variables $ \(key, _) ->
    case Map.lookup key locals of
      Just (binder, _) -> pure (ExVar (binderName binder))
      Nothing -> failValue (construct <> " variable is not in scope: " <> show key)
  recTupleValue tupleType (map snd variables) values

-- | Split the statements at the last TransformListComp statement. The
-- result has the statements before it, its checked tuple annotation, the
-- statement, and the statements after it.
splitLastTransform :: [Syn.CompStmt] -> Maybe ([Syn.CompStmt], TcAnnotation, Syn.CompStmt, [Syn.CompStmt])
splitLastTransform statements =
  case [index | (index, statement) <- zip [0 :: Int ..] statements, Just _ <- [transformStatement Nothing statement]] of
    [] -> Nothing
    indices -> do
      let index = last indices
      (prefix, statement, suffix) <-
        case splitAt index statements of
          (before, statement : after) -> Just (before, statement, after)
          _ -> Nothing
      (annotation, transform) <- transformStatement Nothing statement
      checked <- annotation
      pure (prefix, checked, transform, suffix)
  where
    transformStatement :: Maybe TcAnnotation -> Syn.CompStmt -> Maybe (Maybe TcAnnotation, Syn.CompStmt)
    transformStatement annotation statement =
      case statement of
        Syn.CompSourceSpan _ inner -> transformStatement annotation inner
        Syn.CompThen {} -> Just (own, statement)
        Syn.CompThenBy {} -> Just (own, statement)
        Syn.CompGroupUsing {} -> Just (own, statement)
        Syn.CompGroupByUsing {} -> Just (own, statement)
        _ -> Nothing
      where
        own = annotation <|> (toTcAnnotation <$> Syn.compStmtTc statement)

-- | Bind one variable after a group statement to the list of its values in
-- the group: @v = map sel group@.
groupVariable :: Binder -> TcType -> [(Entity, TcType)] -> Int -> ValueM (Bind, (Entity, (Binder, TcType)))
groupVariable group tupleType variables index = do
  let (key, ty) = variables !! index
  tupleListType <- listTypeFromElement tupleType
  valueListType <- listTypeFromElement ty
  convertedType <- convertCheckedType ty
  convertedListType <- convertCheckedType valueListType
  (nil, cons) <- listConstructors convertedType
  mapFunction <- freshBinder "_list_comp_map" (TcFunTy tupleListType valueListType)
  argument <- freshBinder "_list_comp_group" tupleListType
  element <- freshBinder "_list_comp_element" tupleType
  elements <- freshBinder "_list_comp_elements" tupleListType
  caseBinder <- freshBinder "_list_comp_group_scrut" tupleListType
  (selectionBinds, selectionLocals) <- recTupleSelections element tupleType variables
  selected <-
    case lookup key selectionLocals of
      Just (binder, _) -> pure (foldr ExLet (ExVar (binderName binder)) selectionBinds)
      Nothing -> failValue ("group variable has no selection: " <> show key)
  let recursiveCall = ExApp (ExVar (binderName mapFunction)) (ExVar (binderName elements))
  body <- listCase argument caseBinder convertedListType nil element elements (ExApp (ExApp cons selected) recursiveCall)
  variable <- freshBinder "_list_comp_var" valueListType
  let value = ExRec [Bind mapFunction (ExLam argument body)] (ExApp (ExVar (binderName mapFunction)) (ExVar (binderName group)))
  pure (Bind variable value, (key, (variable, valueListType)))

listElementType :: String -> TcType -> ValueM TcType
listElementType label ty =
  case ty of
    TcTyCon tyCon [elementType]
      | tyConName tyCon == "[]" -> pure elementType
    _ -> failValue (label <> " does not have a checked list type: " <> show ty)

listTypeFromElement :: TcType -> ValueM TcType
listTypeFromElement elementType = do
  package <- gets (cePrimPackage . vsConvertEnv)
  pure (TcTyCon (mkTyConWithOrigin package "GHC.Types" "[]" 1) [elementType])

-- | The call of @fail@ that a bind statement makes when its pattern does
-- not match, when the type checker kept the method. The message has the
-- text and the span of GHC 9.2 and later: the span of the pattern, or else
-- the span of the statement.
doBindFailure :: Syn.DoStmt Syn.Expr -> Syn.Pattern -> Maybe Syn.Name -> ValueM (Maybe Expr)
doBindFailure statement pattern' failName =
  case failName of
    Just name
      | Just _ <- nameAnnotation name,
        Just _ <- syntaxResolved name -> do
          method' <- desugarCastMethod name
          location <- renderSpan (patternSourceSpan pattern' <|> doStmtSourceSpan statement)
          message <- desugarStringValue ("Pattern match failure in 'do' block" <> maybe "" (" at " <>) location)
          pure (Just (ExApp method' message))
    _ -> pure Nothing

patternSourceSpan :: Syn.Pattern -> Maybe Syn.SourceSpan
patternSourceSpan pattern' =
  case pattern' of
    Syn.PSourceSpan span' _ -> Syn.knownSourceSpan span'
    _ -> Nothing

doStmtSourceSpan :: Syn.DoStmt body -> Maybe Syn.SourceSpan
doStmtSourceSpan statement =
  case statement of
    Syn.DoSourceSpan annotation inner -> Syn.knownSourceSpan annotation <|> doStmtSourceSpan inner
    Syn.DoRecKnot _ inner -> doStmtSourceSpan inner
    _ -> Nothing

-- | The tuple annotation of a @rec@ statement, and the knot occurrence of
-- each generalized group variable.
recStmtAnnotations :: Syn.DoStmt Syn.Expr -> (Maybe TcAnnotation, [(Entity, TcAnnotation)])
recStmtAnnotations statement =
  case Syn.peelDoStmtSourceSpan statement of
    Syn.DoRecStmt (Just checked) _ _ ->
      (Just (toTcAnnotation (tcRecTuple checked)), [(key, toTcAnnotation occurrence) | (key, occurrence) <- tcRecKnotOccurrences checked])
    _ -> (Nothing, [])

-- | The knot variables that a 'RecKnotVariables' annotation of a @rec@
-- statement gives.
recStmtKnotVariables :: Syn.DoStmt Syn.Expr -> Maybe (Set.Set Entity)
recStmtKnotVariables statement =
  case statement of
    Syn.DoRecKnot (RecKnotVariables variables) _ -> Just variables
    Syn.DoSourceSpan _ inner -> recStmtKnotVariables inner
    _ -> Nothing

doPatternFamily :: Syn.Pattern -> ValueM (Maybe DataFamilyInstanceInfo)
doPatternFamily pattern' =
  case patternConstructorSourceName pattern' of
    Just name -> familyConstructorData name
    Nothing -> pure Nothing

doPatternNewtype :: Syn.Pattern -> ValueM (Maybe DataTypeInfo)
doPatternNewtype pattern' = do
  facts <- gets vsFacts
  pure $ do
    name <- patternConstructorSourceName pattern'
    key <- nameTermKey name
    newtypeConstructorOf key facts

peelDoStatement :: Syn.DoStmt body -> Syn.DoStmt body
peelDoStatement statement =
  case statement of
    Syn.DoSourceSpan _ inner -> peelDoStatement inner
    Syn.DoRecKnot _ inner -> peelDoStatement inner
    _ -> statement

-- | The argument type of the continuation of a checked @>>=@ method. When a
-- given equality made the method fit, the method name has a cast, and the
-- cast target has the type that the statement uses.
doBindArgumentType :: Syn.Name -> TcAnnotation -> ValueM TcType
doBindArgumentType methodName annotation =
  case Syn.nameCast methodName of
    Just (TcCastAnnotation (Just _) target) -> argumentOf target
    _ -> argumentOf (tcAnnType annotation)
  where
    argumentOf ty =
      case ty of
        TcFunTy _ (TcFunTy (TcFunTy argument _) _) -> pure argument
        _ -> failValue ("invalid checked >>= type: " <> show ty)

doBindResultType :: TcAnnotation -> ValueM TcType
doBindResultType annotation =
  case tcAnnType annotation of
    TcFunTy _ (TcFunTy (TcFunTy _ resultType) _) -> pure resultType
    ty -> failValue ("invalid checked >>= result type: " <> show ty)
