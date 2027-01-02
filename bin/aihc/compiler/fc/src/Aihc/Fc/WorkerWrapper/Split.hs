{-# LANGUAGE ViewPatterns #-}

-- | The split of one function in a wrapper and a worker.
module Aihc.Fc.WorkerWrapper.Split
  ( Boxity (..),
    splitValue,
    ResultKind (..),
    Split (..),
    splitFunction,
  )
where

import Aihc.Fc.Demand (Demand (..), DemandShape (..), productConstructor, staysWhole)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), extendBinder, repOf)
import Aihc.Fc.WorkerWrapper.Fresh (FreshM, replaceCalls)
import Aihc.Fc.WorkerWrapper.Function (FunctionShape (..), functionShape)
import Aihc.Fc.WorkerWrapper.Parameter
  ( Parameter (..),
    absentParameters,
    isKept,
    limitStrictUnboxing,
    parameterBinder,
    preparedBinders,
    preparedParameter,
    productDemand,
    reboxBindings,
    returnedAccumulator,
    takeStrictParameterApart,
    usedApart,
    workerParameter,
    workerType,
  )
import Aihc.Fc.WorkerWrapper.Result
  ( Component (..),
    FieldShape (..),
    ResultProduct (..),
    Shape (..),
    SumCandidate (..),
    SumResult (..),
    constructedSum,
    fewFields,
    returnedKind,
    returnedOf,
    setLastResultRep,
    shapeFields,
    sumCandidate,
    unboxedTupleOf,
    unboxedTupleType,
  )
import Aihc.Fc.WorkerWrapper.Return (returnFields)
import Aihc.Fc.WorkerWrapper.Tail (constructedTails, directTailCalls, nestedFieldTails, nestedTails, tailJoins, tupleComponent)
import Aihc.Fc.WorkerWrapper.Wrapper (buildWrapper)
import Control.Applicative ((<|>))
import Control.Monad (guard, mfilter, zipWithM)
import Data.List (foldl')
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set

-- | What decides whether a worker takes the fields of a parameter that
-- the body also needs whole. See 'usedApart'.
data Boxity = Boxity
  { -- | Whether the rule applies to each parameter, and not only to a
    -- value with a lifted strict field.
    boxityAll :: !Bool,
    -- | Whether a call of a function gives the parameter at a position
    -- to a case.
    boxityTakes :: Name -> Int -> Bool,
    -- | The local functions in scope that return a constructed product.
    -- A tail call of such a function is a constructed tail. See
    -- 'constructedTails'.
    boxityConstructed :: Set Name,
    -- | The local functions that are not recursive and do not split for a
    -- constructed result. 'Nothing' keeps all of them whole. Only the
    -- local run splits such functions: in another run, a copy of the
    -- wrapper at a call of a join point would hide the constructed tail
    -- from the split of the enclosing function. The local run keeps the
    -- join points of each function whole. The body returns the result
    -- of such a join point as it is, so a copy of the wrapper in the tail
    -- would only build the product again. A product with a strict field
    -- in an unboxed tuple would then be a thunk that evaluates the field.
    boxityWholeLets :: Maybe (Set Name),
    -- | The functions of which every use takes the result apart with a
    -- case. Only such a function splits for a constructed sum result. A
    -- wrapper at another use only builds the constructor that the
    -- function built. See 'matchedFunctions'.
    boxityMatched :: Set Name,
    -- | The functions in scope with a constructed sum result that split,
    -- or did split. A tail call of such a function is a constructed tail.
    boxitySums :: Map Name SumResult,
    -- | Whether a tail raises an exception. Such a tail returns nothing,
    -- thus it does not stop the split of a constructed result.
    boxityDiverges :: Expr -> Bool
  }

-- | The wrapper and the worker of a value, the number of parameters that
-- the worker takes as fields, and whether the worker returns the fields
-- of its result. 'Nothing' when the value does not have the shape the
-- split needs, a type is not known, or the worker would change nothing.
splitValue :: Boxity -> TypeEnv -> Name -> [Demand] -> ValDecl -> FreshM (Maybe (ValDecl, ValDecl, Int, Bool, Maybe ResultKind))
splitValue takesApart types workerName demands declaration = do
  result <- splitFunction takesApart types (valName declaration) (valType declaration) workerName demands (valBody declaration)
  pure $ case result of
    Nothing -> Nothing
    Just split ->
      let worker =
            ValDecl
              { valVis = Private,
                valName = workerName,
                valType = splitWorkerType split,
                valBody = splitWorker split,
                valInline = valInline declaration
              }
       in Just (declaration {valBody = splitWrapper split, valInline = InlineAlways AlwaysActive}, worker, splitUnboxed split, splitConstructed split, splitResultOnly split)

-- | A result that a worker returns in a changed form while it takes each
-- parameter whole.
data ResultKind
  = -- | A product in a component of an unboxed tuple.
    NestedResult
  | -- | An unboxed sum.
    OnlySum
  deriving (Eq)

-- | A function split in two.
data Split = Split
  { -- | The body of the wrapper, which calls the worker.
    splitWrapper :: !Expr,
    splitWorkerType :: !Type,
    splitWorker :: !Expr,
    -- | Parameters that the worker takes as fields.
    splitUnboxed :: !Int,
    -- | Whether the worker returns the fields of its result.
    splitConstructed :: !Bool,
    -- | What the worker returns, when only the result changes.
    splitResultOnly :: !(Maybe ResultKind),
    -- | The constructed sum that the worker returns.
    splitSumResult :: !(Maybe SumResult)
  }

-- | The wrapper and the worker of a function with a name, a declared type,
-- and a body. A recursive call in the body of the worker calls a copy of
-- the wrapper. 'Nothing' when the function does not have the shape the
-- split needs, a type is not known, or the worker would change nothing.
splitFunction :: Boxity -> TypeEnv -> Name -> Type -> Name -> [Demand] -> Expr -> FreshM (Maybe Split)
splitFunction takesApart types self declaredType workerName demands function =
  case plan of
    Nothing -> pure Nothing
    Just (tyBinders, planned, castLayers, arrows, result, resultProduct, inner) -> do
      let joins = tailJoins inner
          resultOnly = case resultProduct of
            Just ResultNested {} | all isKept planned -> Just NestedResult
            Just ResultSum {} | all isKept planned -> Just OnlySum
            _ -> Nothing
          absent = if isJust resultOnly then absentParameters self joins planned inner else Set.empty
          parameters = [if Set.member index absent then Absent (parameterBinder parameter) else parameter | (index, parameter) <- zip [0 ..] planned]
      workerParameters <- zipWithM (workerParameter (List.foldl' extendBinder types tyBinders)) demands parameters
      wrapperBody <- buildWrapper types workerName demands tyBinders parameters castLayers result resultProduct
      -- When the worker takes each parameter whole and returns the fields
      -- of a product in an unboxed tuple, or an unboxed sum, a recursive
      -- call in a tail calls the worker directly and gives its result
      -- back. A call through the wrapper would build the product again and
      -- take it apart, and the evaluations of its lifted strict fields
      -- would follow the call, so that the call is no longer a tail call.
      let direct = if isJust resultOnly then directTailCalls self workerName (length parameters) absent joins inner else inner
      replaced <- replaceCalls self wrapperBody direct
      let env = List.foldl' extendBinder types tyBinders
          (returnedType, arrows') = case resultProduct of
            Nothing -> (Just result, arrows)
            Just resultShape -> (fst <$> returnedOf env resultShape, maybe arrows (`setLastResultRep` arrows) (snd =<< returnedOf env resultShape))
      inner' <- maybe (pure replaced) (\resultShape -> returnFields workerName result resultShape (snd =<< returnedOf env resultShape) replaced) resultProduct
      case (,) <$> returnedType <*> (workerType env tyBinders (map preparedParameter workerParameters) arrows' =<< returnedType) of
        Nothing -> pure Nothing
        Just (_, ty) ->
          let apart = foldr (takeStrictParameterApart env) inner' workerParameters
              rebox = foldr ExLet apart (concatMap (reboxBindings env) workerParameters)
              body = foldr ExTyLam (foldr ExLam rebox (concatMap preparedBinders workerParameters)) tyBinders
              returnedSum = case resultProduct of
                Just ResultSum {} -> selfSum
                _ -> Nothing
           in pure (Just (Split wrapperBody ty body (length [() | Unbox {} <- parameters]) (isJust resultProduct) resultOnly returnedSum))
  where
    -- The result of a top-level function is known. A local function gets
    -- it here, from the functions in scope and from itself.
    selfSum
      | Just found <- Map.lookup self (boxitySums takesApart) = Just found
      | Set.member self (boxityMatched takesApart) = do
          candidate <- sumCandidate types (length demands) declaredType function
          let inScope name = (\(SumResult nested _) -> nested) <$> Map.lookup name (boxitySums takesApart)
              settle nested = do
                next <- constructedSum (\name -> if name == self then Just nested else inScope name) candidate
                if next == nested then pure nested else settle next
          nested <- settle (Set.fromList (map fst (candidateNested candidate)))
          pure (SumResult nested (candidateResult candidate nested))
      | otherwise = Nothing
    plan = do
      lambdas <- functionShape types (length demands) declaredType function
      let tyBinders = shapeTypeBinders lambdas
          valueBinders = shapeBinders lambdas
          inner = shapeBody lambdas
          env = List.foldl' extendBinder types tyBinders
          joins = tailJoins inner
          -- The accumulators that the function returns. Without a split of
          -- the result, a split of these would only move the box.
          accumulators =
            Set.fromList
              [ position
              | (position, binder, Strict Whole) <- zip3 [0 ..] valueBinders demands,
                Just (con, _, fields) <- [productConstructor env (binderType binder)],
                not (null fields),
                not (staysWhole env con fields),
                returnedAccumulator (boxityTakes takesApart) self position (binderName binder) joins inner
              ]
          attempt taken = do
            (parameters, resultProduct) <- planWith lambdas env joins taken
            guard (Set.null taken || isJust (constructedFlat =<< resultProduct))
            pure (tyBinders, parameters, shapeCastLayers lambdas, shapeArrows lambdas, shapeResult lambdas, resultProduct, inner)
      (guard (not (Set.null accumulators)) >> attempt accumulators) <|> attempt Set.empty
    constructedFlat shape =
      case shape of
        ResultProduct {} -> Just ()
        _ -> Nothing
    planWith lambdas env joins taken = do
      let valueBinders = shapeBinders lambdas
          inner = shapeBody lambdas
          result = shapeResult lambdas
      candidates <-
        sequence
          [ case (demand, productConstructor env (binderType binder)) of
              (d, Just (con, arguments, fields))
                | Set.member position taken -> Unbox binder con arguments . zip fields <$> traverse (repOf env) fields
                | productDemand d,
                  -- A value with a lifted strict field is taken apart only
                  -- where the body never needs it whole: the worker would
                  -- build it again from its fields for each such use. The
                  -- late run applies this to each parameter: its loops
                  -- often have the fields of such a value as parameters.
                  not (boxityAll takesApart || staysWhole env con fields) || usedApart (boxityTakes takesApart) self position (binderName binder) inner ->
                    Unbox binder con arguments . zip fields <$> traverse (repOf env) fields
              _ -> Just (Keep binder)
          | (position, binder, demand) <- zip3 [0 ..] valueBinders demands
          ]
      let parameters = limitStrictUnboxing env candidates
      let unboxedNames = Set.fromList [binderName binder | Unbox binder _ _ _ <- parameters]
          -- A join point returns what the worker returns, so its type
          -- gets the representation of the fields.
          retypes shape = Set.null joins || isJust (snd =<< returnedOf env shape)
          resultProduct = mfilter retypes (flatResult <|> nestedResult <|> sumResult)
          flatResult = do
            (con, arguments, fields) <- productConstructor env result
            guard (fewFields fields)
            guard (constructedTails (boxityDiverges takesApart) self unboxedNames (boxityConstructed takesApart) joins con inner)
            reps <- traverse (repOf env) fields
            returned <- returnedKind env (zip fields reps)
            pure (ResultProduct con arguments (zip fields reps) returned)
          -- A component of an unboxed tuple result is returned as fields
          -- when each tail gives it as the constructor, an evaluated value,
          -- or an unboxed parameter. The state token of an IO action is
          -- such a tuple, so this also applies under a cast.
          nestedResult = do
            (tupleCon, tupleArguments) <- unboxedTupleType env result
            let size = length tupleArguments `div` 2
                (reps, componentTypes) = splitAt size tupleArguments
                products =
                  [ do
                      (con, arguments, fields) <- productConstructor env ty
                      guard (fewFields fields)
                      let component = tupleComponent tupleCon size position
                      guard (nestedTails (boxityDiverges takesApart) env self unboxedNames joins component con fields inner)
                      fieldReps <- traverse (repOf env) fields
                      -- A lazy field of the product is returned as its
                      -- fields too, when each tail builds it. See
                      -- 'nestedFieldTails'.
                      let nestedField index fieldType = do
                            (fieldCon, fieldArguments, fieldFields) <- productConstructor env fieldType
                            guard (not (null fieldFields))
                            guard (fewFields fieldFields)
                            guard (nestedFieldTails (boxityDiverges takesApart) env self joins component con (length fields) index fieldCon fieldFields inner)
                            fieldFieldReps <- traverse (repOf env) fieldFields
                            pure (Shape fieldCon fieldArguments [FieldShape fieldFieldType rep Nothing | (fieldFieldType, rep) <- zip fieldFields fieldFieldReps])
                      pure (Shape con arguments [FieldShape fieldType rep (nestedField index fieldType) | (index, fieldType, rep) <- zip3 [0 ..] fields fieldReps])
                  | (position, ty) <- zip [0 ..] componentTypes
                  ]
            guard (any isJust products)
            let components = zipWith3 Component componentTypes reps products
            (returnedCon, returnedArguments, returnedType) <- unboxedTupleOf env (concat [maybe [(ty, rep)] shapeFields shape | Component ty rep shape <- components])
            pure (ResultNested tupleCon tupleArguments components returnedCon returnedArguments returnedType)
          -- Each constructor becomes an alternative of an unboxed sum. See
          -- 'constructedSum'.
          sumResult = (\(SumResult _ shaped) -> shaped) <$> selfSum
      guard (not (Set.null unboxedNames) || isJust resultProduct)
      pure (parameters, resultProduct)
