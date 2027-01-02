{-# LANGUAGE ViewPatterns #-}

-- | The lambdas of a function, also those under a cast.
module Aihc.Fc.WorkerWrapper.Function
  ( FunctionShape (..),
    functionShape,
    splitLambdas,
    instantiate,
    takeArrows,
  )
where

import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), coercionEndpoints, extendBinder, substType, viewForAll, viewFun)
import Aihc.Fc.Views (valueLambdas)
import Control.Monad (guard)
import Data.List (foldl')
import Data.List qualified as List

-- | The lambdas of a function, with the lambdas of a newtype result.
data FunctionShape = FunctionShape
  { shapeTypeBinders :: [Binder],
    -- | The value binders, also those under casts.
    shapeBinders :: [Binder],
    -- | The coercion and the number of lambdas of each cast, the outermost
    -- cast first.
    shapeCastLayers :: [(Coercion, Int)],
    -- | The representations of the arrows of the value binders.
    shapeArrows :: [(Type, Type)],
    shapeResult :: Type,
    shapeBody :: Expr
  }

-- | The shape of a function with the given number of parameters.
--
-- A function whose result is a newtype of a function, such as an IO
-- action, shows the lambdas of that function under a cast, and the demand
-- analysis counts them. The worker takes those parameters too, and the
-- cases of the wrapper stand under them, so the wrapper evaluates nothing
-- before the action runs. A monad transformer over such a newtype, such
-- as @StateT s (ST s')@, gives one cast for each layer.
functionShape :: TypeEnv -> Int -> Type -> Expr -> Maybe FunctionShape
functionShape types count declaredType function = do
  let (tyBinders, outerBinders, outerBody) = splitLambdas function
      env = List.foldl' extendBinder types tyBinders
  declared <- instantiate env declaredType tyBinders
  (outerArrows, outerResult) <- takeArrows env declared (length outerBinders)
  (castLayers, innerBinders, inner, innerArrows, result) <-
    underCasts env (count - length outerBinders) outerBody outerResult
  let valueBinders = outerBinders <> innerBinders
  guard (not (null valueBinders) && length valueBinders == count)
  pure (FunctionShape tyBinders valueBinders castLayers (outerArrows <> innerArrows) result inner)

-- | The layers of casts and lambdas over the body of a function, the
-- outermost layer first, until the lambdas are the given count: the
-- coercion and the count of lambdas of each layer, the binders of all
-- the layers, the body under them, and their arrows and result type.
underCasts :: TypeEnv -> Int -> Expr -> Type -> Maybe ([(Coercion, Int)], [Binder], Expr, [(Type, Type)], Type)
underCasts env count body result
  | count == 0 = Just ([], [], body, [], result)
  | ExCast lambdas coercion <- body,
    (binders@(_ : _), innerBody) <- valueLambdas lambdas,
    length binders <= count = do
      (source, _) <- coercionEndpoints env coercion
      (arrows, innerResult) <- takeArrows env source (length binders)
      (layers, deeperBinders, deepest, deeperArrows, finalResult) <- underCasts env (count - length binders) innerBody innerResult
      Just ((coercion, length binders) : layers, binders <> deeperBinders, deepest, arrows <> deeperArrows, finalResult)
  | otherwise = Nothing

-- | The leading type lambdas of a function, the value lambdas after them,
-- and the body.
splitLambdas :: Expr -> ([Binder], [Binder], Expr)
splitLambdas expr =
  case expr of
    ExTyLam binder body -> let (tys, values, inner) = splitLambdas body in (binder : tys, values, inner)
    _ -> let (values, inner) = valueLambdas expr in ([], values, inner)

-- | A declared type with its quantified variables named as the type
-- lambdas name them.
instantiate :: TypeEnv -> Type -> [Binder] -> Maybe Type
instantiate env ty binders =
  case binders of
    [] -> Just ty
    binder : rest -> do
      (quantified, body) <- viewForAll env ty
      instantiate env (substType (binderName quantified) (TyVar (binderName binder)) body) rest

-- | The representations of the first arrows of a type, and the type after
-- them.
takeArrows :: TypeEnv -> Type -> Int -> Maybe ([(Type, Type)], Type)
takeArrows env ty count
  | count <= 0 = Just ([], ty)
  | otherwise = do
      (argumentRep, resultRep, _, result) <- viewFun env ty
      (arrows, final) <- takeArrows env result (count - 1)
      pure ((argumentRep, resultRep) : arrows, final)
