{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The rows of a pattern match and the operations on them.
module Aihc.Fc.Desugar.Value.Match
  ( withMatchLocals,
    emptyMatch,
    shareFailure,
    shareExpr,
    isAtom,
    hasFixedRuntimeRep,
    extendMatchWork,
    scrutineeRefinement,
    specializeMatchWork,
    mergeRows,
    allRowsFlatten,
    takeMatchFallback,
  )
where

import Aihc.Fc.Convert
import Aihc.Fc.Desugar.Value.Monad (RuntimeErrorFunctions (..), ValueM, ValueState (..), convertCheckedType, freshBinder, freshBinderFromType, valueKinds, withLocals)
import Aihc.Fc.Desugar.Value.Evidence (countUses, desugarTypeableIntHash, runtimeErrorCall, substituteVar)
import Aihc.Fc.Desugar.Value.Pattern (MatchLocals (..), MatchWork, flattenChildren, matchBinderLocals, patternChildren, patternIsDefault, patternKey, patternMatchBindings)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..))
import Aihc.Tc (FieldRep (..))
import Aihc.Parser.Syntax (noSourceSpan)
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcType (..), mkTyConWithOrigin)
import Aihc.Tc.Types qualified as Tc
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.Maybe (isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Run the body of a match row with its bindings in scope and its lazy
-- pattern selectors around the result.
withMatchLocals :: MatchLocals -> ValueM Expr -> ValueM Expr
withMatchLocals locals action = do
  selectors <- sequence (matchLocalSelectors locals)
  body <- withLocals (matchLocalBinders locals) action
  pure (foldr ExLet body selectors)

emptyMatch :: Syn.Rhs Syn.Expr -> Syn.Match
emptyMatch rhs =
  Syn.Match
    { Syn.matchSourceSpan = noSourceSpan,
      Syn.matchArityCast = Nothing,
      Syn.matchHeadForm = Syn.MatchHeadPrefix,
      Syn.matchPats = [],
      Syn.matchRhs = rhs
    }

-- | Bind a failure expression once so that each use is a variable.
shareFailure :: TcType -> Maybe Expr -> (Maybe Expr -> ValueM Expr) -> ValueM Expr
shareFailure resultType failure body =
  case failure of
    Nothing -> body Nothing
    Just expression -> shareExpr resultType expression (body . Just)

-- | Bind an expression to a name so that the body can name it more than once.
--
-- The body gets a fresh variable. The binding stays only when the body names
-- it more than once, so a single use keeps the expression where it is and an
-- unused expression disappears. The binding is lazy, so the shared expression
-- does no work until the body needs it.
--
-- When each use is in a tail of the body, the binding is a join point: a
-- function of the join argument that each use calls. A lazy binding would
-- allocate a thunk each time the code runs, also when no use needs it. The
-- calls of a join point are in tail position, thus GRIN lowering compiles
-- each call to a direct call and allocates no closure. The body names the
-- parameter in place of the join argument, thus the simplifier can copy
-- the join point where a case gives the argument a known constructor.
--
-- The binding of a value with an unlifted type is strict. It would run a
-- failure that no use needs. Thus, such an expression is always a function,
-- also when a use is not in a tail. If there is no join argument, it is a
-- function of an unused @Int#@.
shareExpr :: TcType -> Expr -> (Expr -> ValueM Expr) -> ValueM Expr
shareExpr resultType expression body
  -- An atom costs nothing at each use, and a copy keeps it visible to
  -- the simplifier.
  | isAtom expression = body expression
  | otherwise = do
      fixed <- hasFixedRuntimeRep resultType
      -- A value whose representation is still a variable cannot be bound,
      -- so it is repeated at each use instead. Only the body of a
      -- representation-polymorphic pattern synonym matcher gets here, and
      -- its failure is one call of the matcher's failure continuation.
      if not fixed
        then body expression
        else do
          binder <- freshBinder "_fail" resultType
          joinArgument <- gets vsJoinArgument
          let name = binderName binder
          result <- body (ExVar name)
          -- The body adds the matchers that it calls.
          matchers <- gets vsMatchers
          case countUses name result of
            0 -> pure result
            1 -> pure (substituteVar name expression result)
            _ -> do
              kinds <- valueKinds
              kindEnv <- gets (ceKindLookup . vsConvertEnv)
              let unlifted = Tc.isUnliftedTypeWith kinds kindEnv resultType
              case joinArgument of
                Nothing | unlifted -> do
                  package <- gets (cePrimPackage . vsConvertEnv)
                  let intHashTcType = TcTyCon (mkTyConWithOrigin package "GHC.Prim" "Int#" 0) []
                  intHashType <- convertCheckedType intHashTcType
                  joinType <- convertCheckedType (TcFunTy intHashTcType resultType)
                  parameter <- freshBinderFromType "_unused" intHashType
                  call <- ExApp (ExVar name) <$> desugarTypeableIntHash 0
                  pure (ExLet (Bind binder {binderType = joinType} (ExLam parameter expression)) (substituteVar name call result))
                Just (argument, argumentType)
                  | unlifted || onlyTailUses matchers name result -> do
                      joinType <- convertCheckedType (TcFunTy argumentType resultType)
                      parameter <- freshBinderFromType (nameText (binderName argument)) (binderType argument)
                      let call = ExApp (ExVar name) (ExVar (binderName argument))
                          joinBody = substituteVar (binderName argument) (ExVar (binderName parameter)) expression
                      pure (ExLet (Bind binder {binderType = joinType} (ExLam parameter joinBody)) (substituteVar name call result))
                _ -> pure (ExLet (Bind binder expression) result)

-- | Whether an expression is a variable or a literal, with type arguments.
isAtom :: Expr -> Bool
isAtom expression =
  case expression of
    ExVar _ -> True
    ExLit _ _ -> True
    ExTyApp inner _ -> isAtom inner
    _ -> False

-- | Whether each use of a variable is the whole of a tail of an expression.
-- A cast does not change the position of a use. A call of a pattern
-- synonym matcher gives its result in a tail of its continuation or of
-- its failure, thus a tail of those lambdas is a tail of the call. The
-- matcher calls only one of them, and only once.
onlyTailUses :: Set Name -> Name -> Expr -> Bool
onlyTailUses matchers name = go
  where
    go expression =
      case expression of
        ExVar _ -> True
        ExLet binding inner -> countUses name (bindRhs binding) == 0 && go inner
        ExRec bindings inner -> all ((== 0) . countUses name . bindRhs) bindings && go inner
        ExCase scrutinee _ alternatives -> countUses name scrutinee == 0 && all (go . altRhs) alternatives
        ExCast inner _ -> go inner
        ExPack _ _ inner -> go inner
        ExUnpack _ _ package inner -> countUses name package == 0 && go inner
        _
          | Just (arguments, continuations) <- matcherCall expression [] ->
              all ((== 0) . countUses name) arguments && all (go . lambdaBody) continuations
          | otherwise -> countUses name expression == 0
    -- The arguments of a matcher call before the two continuations, and
    -- the continuations. Each continuation is a lambda.
    matcherCall expression arguments =
      case expression of
        ExApp function argument -> matcherCall function (argument : arguments)
        ExTyApp function _ -> matcherCall function arguments
        ExVar head'
          | Set.member head' matchers,
            (fixed, continuations@[_, _]) <- splitAt (length arguments - 2) arguments,
            all isLambda continuations ->
              Just (fixed, continuations)
        _ -> Nothing
    isLambda expression =
      case expression of
        ExLam {} -> True
        ExTyLam {} -> True
        _ -> False
    -- The success continuation binds the existential type variables, the
    -- provided dictionaries and the fields with lambdas.
    lambdaBody expression =
      case expression of
        ExLam _ inner -> lambdaBody inner
        ExTyLam _ inner -> lambdaBody inner
        _ -> expression

-- | Whether the code generator can lay out a value of this type. It cannot
-- when the representation is still a type variable, which is how the result
-- of a pattern synonym matcher is quantified.
hasFixedRuntimeRep :: TcType -> ValueM Bool
hasFixedRuntimeRep ty = do
  kinds <- valueKinds
  kindEnv <- gets (ceKindLookup . vsConvertEnv)
  pure $ case Tc.runtimeRepOfTypeWith kinds kindEnv ty of
    Right (TcTyVar _) -> False
    _ -> True

extendMatchWork :: Binder -> TcType -> MatchWork -> ValueM MatchWork
extendMatchWork binder ty (match, locals) = do
  extra <- firstPatternBindings binder ty match
  pure (match, locals <> matchBinderLocals extra)

-- | The type that a given equality refines the scrutinee to, with the proof.
--
-- An earlier pattern of the same equation can match a GADT constructor. Such
-- a match gives an equality between a type variable and the type that the
-- constructor fixes it to. The type of a later argument can be that
-- variable, and then its own patterns match the fixed type. The case must
-- match the fixed type, thus the scrutinee carries the proof as a cast.
-- Without such an equality the result is 'Nothing' and the scrutinee keeps
-- its own type.
scrutineeRefinement :: TcType -> ValueM (Maybe (TcType, Coercion))
scrutineeRefinement scrutineeType =
  case scrutineeType of
    TcTyVar _ -> do
      equalities <- gets vsGivenEqualities
      pure
        ( listToMaybe
            ( [ (right, CoVar (binderName binder))
              | (left, right, binder) <- equalities,
                left == scrutineeType,
                not (isTypeVariable right)
              ]
                <> [ (left, CoSym (CoVar (binderName binder)))
                   | (left, right, binder) <- equalities,
                     right == scrutineeType,
                     not (isTypeVariable left)
                   ]
            )
        )
    _ -> pure Nothing

isTypeVariable :: TcType -> Bool
isTypeVariable ty =
  case ty of
    TcTyVar _ -> True
    _ -> False

specializeMatchWork :: Text -> Int -> [Binder] -> [TcType] -> MatchWork -> ValueM (Maybe MatchWork)
specializeMatchWork key arity fields fieldTypes (match, locals) =
  case specializeMatch key arity match of
    Nothing -> pure Nothing
    Just specialized ->
      case Syn.matchPats match of
        pattern' : _
          | not (patternIsDefault pattern'),
            patternKey pattern' == key -> do
              extra <- concat <$> mapM (\(child, field, fieldType) -> patternMatchBindings child field fieldType) (zip3 (patternChildren pattern') fields fieldTypes)
              pure (Just (specialized, locals <> matchBinderLocals extra))
        _ -> pure (Just (specialized, locals))

-- | Merge two lists of rows that are each in row order.
mergeRows :: [(Int, a)] -> [(Int, a)] -> [(Int, a)]
mergeRows [] rows = rows
mergeRows rows [] = rows
mergeRows left@(leftRow : leftRest) right@(rightRow : rightRest)
  | fst leftRow <= fst rightRow = leftRow : mergeRows leftRest right
  | otherwise = rightRow : mergeRows left rightRest

firstPatternBindings :: Binder -> TcType -> Syn.Match -> ValueM [(Entity, (Binder, TcType))]
firstPatternBindings binder ty match =
  case Syn.matchPats match of
    pattern' : _ -> patternMatchBindings pattern' binder ty
    [] -> pure []

specializeMatch :: Text -> Int -> Syn.Match -> Maybe Syn.Match
specializeMatch key arity match =
  case Syn.matchPats match of
    pattern' : rest
      | patternIsDefault pattern' -> Just match {Syn.matchPats = replicate arity Syn.PWildcard <> rest}
      | patternKey pattern' == key -> Just match {Syn.matchPats = patternChildren pattern' <> rest}
      | otherwise -> Nothing
    [] -> Nothing

allRowsFlatten :: Text -> [TcType] -> [FieldRep] -> [MatchWork] -> ValueM Bool
allRowsFlatten key fieldTypes reps works = do
  flags <- mapM (rowFlattens key fieldTypes reps) works
  pure (and flags)

rowFlattens :: Text -> [TcType] -> [FieldRep] -> MatchWork -> ValueM Bool
rowFlattens key fieldTypes reps (match, _) =
  case Syn.matchPats match of
    pattern' : _
      | patternIsDefault pattern' -> pure True
      | patternKey pattern' /= key -> pure True
      | otherwise -> isJust <$> flattenChildren fieldTypes reps (patternChildren pattern')
    _ -> pure True

-- | Take the match context and give the expression that a failed match
-- gives: a call of @patError@ with the context. The matches inside the
-- current match do not see the context, so each match takes only its own.
-- Without a context or the function, or for a result that is not a lifted
-- type, the result is 'Nothing', and a failed match stops the program.
takeMatchFallback :: TcType -> ValueM (Maybe Expr)
takeMatchFallback resultType = do
  context <- gets vsMatchContext
  modify' $ \state -> state {vsMatchContext = Nothing}
  function <- gets (patternErrorFunction . vsRuntimeErrors)
  case (context, function) of
    (Just text, Just global) -> runtimeErrorCall global resultType text
    _ -> pure Nothing
