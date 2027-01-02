{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The body of a wrapper.
module Aihc.Fc.WorkerWrapper.Wrapper
  ( buildWrapper,
  )
where

import Aihc.Fc.Demand (Demand (..), buildProduct, strictLiftedVariables)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), extendBinder)
import Aihc.Fc.WorkerWrapper.Fresh (FreshM, fresh)
import Aihc.Fc.WorkerWrapper.Parameter (Parameter (..), Prepared (..), evaluateFirst, preparedBinder, preparedBinders, unpackParameter, workerParameter)
import Aihc.Fc.WorkerWrapper.Result
  ( Component (..),
    FieldShape (..),
    Payload (..),
    ResultProduct (..),
    Returned (..),
    Shape (..),
    SumAlternative (..),
    construct,
    payloadType,
  )
import Control.Monad (zipWithM)
import Data.List (foldl')
import Data.List qualified as List

-- | The wrapper takes each unboxed parameter apart, calls the worker with
-- the fields, and builds the result from what the worker returns. The
-- parameters under a cast stay under it, with the cases inside them.
buildWrapper :: TypeEnv -> Name -> [Demand] -> [Binder] -> [Parameter] -> [(Coercion, Int)] -> Type -> Maybe ResultProduct -> FreshM Expr
buildWrapper types workerName demands tyBinders parameters castLayers result resultProduct = do
  let wrapperEnv = List.foldl' extendBinder types tyBinders
  unpacked <- zipWithM (workerParameter wrapperEnv) demands parameters
  scrutinees <- traverse (\(Prepared parameter _) -> case parameter of Unbox binder _ _ _ -> Just . (`Binder` binderType binder) <$> fresh "wrapped"; _ -> pure Nothing) unpacked
  let call =
        List.foldl'
          ExApp
          (List.foldl' ExTyApp (ExVar workerName) [TyVar (binderName binder) | binder <- tyBinders])
          (map (ExVar . binderName) (concatMap preparedBinders unpacked))
  rebuilt <- case resultProduct of
    Nothing -> pure call
    Just (ResultProduct con arguments fields returned) ->
      case (returned, fields) of
        (ReturnField, [(ty, _)]) -> do
          binder <- (`Binder` ty) <$> fresh "field"
          pure (caseFromList call (Just binder) result [Alt AltDefault [] [] (construct con arguments [ExVar (binderName binder)])])
        (ReturnTuple tupleCon tupleType, _) -> do
          binders <- traverse (\(ty, _) -> (`Binder` ty) <$> fresh "field") fields
          caseBinder <- (`Binder` tupleType) <$> fresh "returned"
          pure (caseFromList call (Just caseBinder) result [Alt (AltData tupleCon) [] binders (buildProduct wrapperEnv con arguments [(binderType binder, ExVar (binderName binder)) | binder <- binders])])
        _ -> pure call
    -- The wrapper builds each product of the tuple again from its
    -- fields, in a lazy component of the tuple that it returns.
    --
    -- The wrapper evaluates the lifted strict fields of each product
    -- first, outside the tuple, and builds the product with the plain
    -- constructor. Each such field is a value already: the worker
    -- returns it from a product that each tail built, and a strict
    -- field holds an evaluated value. An evaluation in the component
    -- would make the component a thunk. A product in a lazy field of
    -- the component gets the same evaluations.
    Just (ResultNested tupleCon tupleArguments components returnedCon _ _) -> do
      pieces <-
        traverse
          ( \(Component ty _ shape) -> case shape of
              Nothing -> (\binder -> ([binder], ExVar (binderName binder), [])) . (`Binder` ty) <$> fresh "component"
              Just (Shape con arguments fields) -> do
                parts <- traverse (rebuildField wrapperEnv) fields
                let (binders, values, evaluated) = unzip3 parts
                    own = strictLiftedVariables wrapperEnv con (zip [fieldType | FieldShape fieldType _ _ <- fields] values)
                pure (concat binders, construct con arguments values, own <> concat evaluated)
          )
          components
      let (binders, values, evaluated) = unzip3 pieces
      pure (caseFromList call Nothing result [Alt (AltData returnedCon) [] (concat binders) (foldr evaluateFirst (construct tupleCon tupleArguments values) (concat evaluated))])
    -- The wrapper builds the constructor of each alternative from the
    -- payload. The case has a binder, so that the simplifier knows the
    -- type of the sum when each alternative gives its value back.
    Just (ResultSum alternatives _ sumType) -> do
      caseBinder <- (`Binder` sumType) <$> fresh "returned"
      caseFromList call (Just caseBinder) result
        <$> traverse
          ( \alternative@(SumAlternative sumCon (Shape con arguments fields) payload) -> do
              parts <- traverse (rebuildField wrapperEnv) fields
              let (binders, values, evaluated) = unzip3 parts
                  rebuiltValue = foldr evaluateFirst (buildProduct wrapperEnv con arguments (zip [ty | FieldShape ty _ _ <- fields] values)) (concat evaluated)
              case payload of
                PayloadField _ -> pure (Alt (AltData sumCon) [] (concat binders) rebuiltValue)
                PayloadTuple tupleCon _ -> do
                  payloadBinder <- (`Binder` payloadType alternative) <$> fresh "payload"
                  let taken
                        | null (concat binders) = rebuiltValue
                        | otherwise = caseFromList (ExVar (binderName payloadBinder)) Nothing result [Alt (AltData tupleCon) [] (concat binders) rebuiltValue]
                  pure (Alt (AltData sumCon) [] [payloadBinder] taken)
          )
          alternatives
  let cases = foldr (\(parameter, named) -> unpackParameter result named parameter) rebuilt (zip unpacked scrutinees)
      original = map preparedBinder unpacked
      layered = foldr (\(coercion, count) inside binders -> let (here, rest) = splitAt count binders in ExCast (foldr ExLam (inside rest) here) coercion) (const cases) castLayers
      innerCount = sum (map snd castLayers)
      (outer, inner) = splitAt (length original - innerCount) original
      lambdas = foldr ExLam (layered inner) outer
  pure (foldr ExTyLam lambdas tyBinders)

-- | The binders that the wrapper takes for a field, the field built
-- again from them, and the binders of the lifted strict fields of
-- each nested product, which the wrapper evaluates first.
rebuildField :: TypeEnv -> FieldShape -> FreshM ([Binder], Expr, [Name])
rebuildField env (FieldShape ty _ nested) =
  case nested of
    Nothing -> (\binder -> ([binder], ExVar (binderName binder), [])) . (`Binder` ty) <$> fresh "field"
    Just (Shape con arguments fields) -> do
      binders <- traverse (\(FieldShape fieldType _ _) -> (`Binder` fieldType) <$> fresh "field") fields
      let values = map (ExVar . binderName) binders
      pure (binders, construct con arguments values, strictLiftedVariables env con (zip (map binderType binders) values))
