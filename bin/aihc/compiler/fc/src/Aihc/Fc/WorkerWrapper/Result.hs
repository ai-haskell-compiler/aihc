{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | What a worker returns in place of a constructor.
module Aihc.Fc.WorkerWrapper.Result
  ( SumResult (..),
    SumCandidate (..),
    settleSums,
    constructedSum,
    sumCandidate,
    payloadType,
    ResultProduct (..),
    SumAlternative (..),
    Payload (..),
    Component (..),
    Shape (..),
    FieldShape (..),
    shapeFields,
    Returned (..),
    fewFields,
    returnedKind,
    unboxedTupleOf,
    returnedOf,
    construct,
    unboxedTupleType,
    setLastResultRep,
  )
where

import Aihc.Fc.Demand (maxWorkerArguments, productConstructor, splitTypeApplication, sumConstructors)
import Aihc.Fc.Name
import Aihc.Fc.Size (isLiftedType)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), extendBinder, lookupHeaderType, reduceType, repOf)
import Aihc.Fc.Views (castedSpine, collectSpine)
import Aihc.Fc.Wired (liftedRepName, maxUnboxedSumArity, wiredGhcTypes)
import Aihc.Fc.WorkerWrapper.Function (FunctionShape (..), functionShape)
import Aihc.Fc.WorkerWrapper.Tail (buildsProduct, tailJoins, tupleLeaves)
import Aihc.Prim.Wiring (unboxedSumDataConName, unboxedSumTyConName)
import Control.Monad (guard)
import Data.Either (rights)
import Data.List (foldl')
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | A constructed sum result: the fields of its constructors that the
-- worker returns as the fields of a product, by the constructor and the
-- position, and what the worker returns.
data SumResult = SumResult !(Set (Name, Int)) !ResultProduct

-- | A function that can have a constructed sum result.
data SumCandidate = SumCandidate
  { -- | The constructors of the result with the types of their fields.
    candidateConstructors :: [(Name, [Type])],
    -- | The fields that the worker can return as the fields of a product:
    -- the constructor and the position of the field, the constructor of
    -- the product, and the types of its fields.
    candidateNested :: [((Name, Int), (Name, [Type]))],
    -- | The tails of the body, and its join points.
    candidateLeaves :: [(Set Name, Map Name Expr, Expr)],
    candidateJoins :: Set Name,
    candidateEnv :: TypeEnv,
    -- | What the worker returns when it returns the given fields as the
    -- fields of a product.
    candidateResult :: Set (Name, Int) -> ResultProduct
  }

-- | The candidates with a constructed sum result. A candidate can return
-- through a call of another one, so the result is a greatest fixpoint: at
-- the start each candidate returns each possible field as the fields of a
-- product. A round takes away what the tails do not give.
settleSums :: Map Name SumCandidate -> Map Name SumResult
settleSums candidates = settle (Map.map (Set.fromList . map fst . candidateNested) candidates)
  where
    settle current
      | next == current = Map.intersectionWith (\candidate nested -> SumResult nested (candidateResult candidate nested)) candidates current
      | otherwise = settle next
      where
        next = Map.mapMaybeWithKey (\name _ -> constructedSum (`Map.lookup` current) =<< Map.lookup name candidates) current

-- | The fields that a candidate returns as the fields of a product, or
-- 'Nothing' when a tail is not a constructor. A tail can also be an
-- absurd case, a call of a join point, or a call of a function that
-- returns the same sum. The argument gives the fields that such a
-- function returns as the fields of a product.
--
-- A field is lazy, so the worker must not evaluate anything for it that a
-- tail left for later. Thus the rules for a field that the worker returns
-- as the fields of a product are the rules of 'nestedFieldTails'.
constructedSum :: (Name -> Maybe (Set (Name, Int))) -> SumCandidate -> Maybe (Set (Name, Int))
constructedSum known candidate = do
  called <- concat <$> traverse accepted leaves
  pure (Set.fromList [field | (field, product') <- candidateNested candidate, all (Set.member field) called, all (builds field product') leaves])
  where
    leaves = candidateLeaves candidate
    -- What a tail that is a call returns, or no value for another tail.
    accepted (_, _, leaf) =
      case leaf of
        ExAbsurd {} -> Just []
        _ -> case castedSpine leaf of
          (ExVar name, spine)
            | Just fields <- List.lookup name (candidateConstructors candidate) -> [] <$ guard (length (rights spine) == length fields)
            | Set.member name (candidateJoins candidate) -> Just []
            | otherwise -> (: []) <$> known name
          _ -> Nothing
    builds (con, index) (fieldCon, fieldFields) (_, lets, leaf) =
      case collectSpine leaf of
        (ExVar name, spine)
          | name == con,
            field : _ <- drop index (rights spine) ->
              buildsProduct env lets fieldCon fieldFields field
        -- A constructor under a cast does not show its field.
        _ -> case castedSpine leaf of
          (ExVar name, _) -> name /= con
          _ -> True
    env = candidateEnv candidate

-- | A function with a result of a type with more than one constructor.
-- The arguments are the number of its parameters, its type, and its body.
sumCandidate :: TypeEnv -> Int -> Type -> Expr -> Maybe SumCandidate
sumCandidate types count declaredType function = do
  shape <- functionShape types count declaredType function
  let env = List.foldl' extendBinder types (shapeTypeBinders shape)
      inner = shapeBody shape
      joins = tailJoins inner
  (arguments, constructors) <- sumConstructors env maxUnboxedSumArity (shapeResult shape)
  guard (all ((<= maxWorkerArguments) . length . snd) constructors)
  reps <- traverse (traverse (repOf env) . snd) constructors
  let arity = length constructors
      nestedFields =
        [ ((con, index), (Shape fieldCon fieldArguments [FieldShape ty rep Nothing | (ty, rep) <- zip fieldFields fieldReps], (fieldCon, fieldFields)))
        | (con, fields) <- constructors,
          -- The limit reads the types only, so that all the functions of a
          -- type agree on the fields.
          (index, fieldType) <- take 1 [(index, fieldType) | (index, fieldType) <- zip [0 ..] fields, Just (_, _, fieldFields) <- [productConstructor env fieldType], length fields + length fieldFields <= maxWorkerArguments],
          Just (fieldCon, fieldArguments, fieldFields) <- [productConstructor env fieldType],
          Just fieldReps <- [traverse (repOf env) fieldFields]
        ]
      alternative nested ordinal (con, fields) fieldReps =
        let shape' = Shape con arguments [FieldShape ty rep (if Set.member (con, index) nested then fst <$> List.lookup (con, index) nestedFields else Nothing) | (index, ty, rep) <- zip3 [0 ..] fields fieldReps]
            payload = case shapeFields shape' of
              [(ty, _)] -> PayloadField ty
              flat -> PayloadTuple (wired ("Tuple" <> T.show (length flat) <> "#") SortDataConstructor) (map snd flat <> map fst flat)
         in SumAlternative (wired (unboxedSumDataConName ordinal arity) SortDataConstructor) shape' payload
      result nested =
        let alternatives = zipWith3 (alternative nested) [1 ..] constructors reps
            payloads = map payloadType alternatives
            sumArguments = map (fromMaybe (TyCon (liftedRepName primPackage)) . repOf env) payloads <> payloads
         in ResultSum alternatives sumArguments (List.foldl' TyApp (TyCon (wired (unboxedSumTyConName arity) SortTypeConstructor)) sumArguments)
      known nested = case result nested of
        ResultSum alternatives _ ty -> isJust (repOf env ty) && and [isJust (repOf env (payloadType payload)) | payload <- alternatives]
        _ -> False
  guard (known Set.empty && known (Set.fromList (map fst nestedFields)))
  pure
    SumCandidate
      { candidateConstructors = constructors,
        candidateNested = [(field, product') | (field, (_, product')) <- nestedFields],
        candidateLeaves = tupleLeaves joins inner,
        candidateJoins = joins,
        candidateEnv = env,
        candidateResult = result
      }
  where
    primPackage = tePrimPackage types
    wired = wiredGhcTypes primPackage

-- | The type of the payload of an alternative of an unboxed sum.
payloadType :: SumAlternative -> Type
payloadType (SumAlternative _ _ payload) =
  case payload of
    PayloadField ty -> ty
    PayloadTuple tupleCon arguments -> List.foldl' TyApp (TyCon tupleCon {nameSort = SortTypeConstructor}) arguments

-- | How the worker returns the result of the function.
data ResultProduct
  = -- | The one constructor of the result, returned as its fields: the
    -- constructor, its type arguments, the field types and their
    -- representations, and what the worker returns.
    ResultProduct !Name ![Type] ![(Type, Type)] !Returned
  | -- | An unboxed tuple with a product in one or more components, such as
    -- the @(# State# RealWorld, Int #)@ of an @IO Int@ action. The worker
    -- returns a larger unboxed tuple, with the fields of each product in
    -- place of the product. The fields are the tuple constructor, its type
    -- arguments, the components, and the constructor, the type arguments,
    -- and the type of the tuple that the worker returns.
    ResultNested !Name ![Type] ![Component] !Name ![Type] !Type
  | -- | The constructors of the result, returned as an unboxed sum with one
    -- alternative for each constructor: the alternatives, the type
    -- arguments of the sum, and its type.
    ResultSum ![SumAlternative] ![Type] !Type

-- | A constructor that the worker returns as an alternative of an unboxed
-- sum: the constructor of the sum, the constructor with its fields, and
-- the payload.
data SumAlternative = SumAlternative !Name !Shape !Payload

-- | What an alternative of an unboxed sum has for the fields of a
-- constructor.
data Payload
  = -- | The one field itself, with its type. The payload of an alternative
    -- is lazy, as the field is.
    PayloadField !Type
  | -- | An unboxed tuple of the fields, which can be empty: its
    -- constructor and its type arguments.
    PayloadTuple !Name ![Type]

-- | A component of an unboxed tuple result: its type, its
-- representation, and the one constructor of a product that the worker
-- returns as fields, with its type arguments, field types and their
-- representations.
data Component = Component !Type !Type !(Maybe Shape)

-- | A product that the worker returns as its fields: the constructor, its
-- type arguments, and the fields.
data Shape = Shape !Name ![Type] ![FieldShape]

-- | A field of a product that the worker returns: its type, its
-- representation, and the product that the worker returns as its fields
-- in place of the field. See 'nestedFieldTails'.
data FieldShape = FieldShape !Type !Type !(Maybe Shape)

-- | The types and representations of the fields that the worker returns
-- for a product, with the fields of each nested product in its place.
shapeFields :: Shape -> [(Type, Type)]
shapeFields (Shape _ _ fields) = concatMap field fields
  where
    field (FieldShape ty rep nested) = maybe [(ty, rep)] shapeFields nested

-- | What a worker returns in place of a constructor.
data Returned
  = -- | The one field itself.
    ReturnField
  | -- | An unboxed tuple of the fields: its constructor and its type.
    ReturnTuple !Name !Type

-- | A constructor is returned as its fields only when they are few. See
-- 'maxWorkerArguments'.
fewFields :: [field] -> Bool
fewFields fields = length fields <= maxWorkerArguments

-- | One unlifted field is returned as it is. More fields are returned in
-- an unboxed tuple of that size.
returnedKind :: TypeEnv -> [(Type, Type)] -> Maybe Returned
returnedKind env fields =
  case fields of
    -- A lifted field is not returned as it is: the wrapper evaluates
    -- what the worker returns, and the field of a lazy constructor
    -- must stay unevaluated.
    [(ty, _)]
      | isLiftedType env ty -> Nothing
      | otherwise -> Just ReturnField
    _ -> (\(tupleCon, _, tupleType) -> ReturnTuple tupleCon tupleType) <$> unboxedTupleOf env fields

-- | The unboxed tuple of fields with the given types and representations:
-- its constructor, its type arguments, and its type. 'passTypeNames' has
-- the unboxed tuples.
unboxedTupleOf :: TypeEnv -> [(Type, Type)] -> Maybe (Name, [Type], Type)
unboxedTupleOf env fields = do
  let wired = wiredGhcTypes (tePrimPackage env) ("Tuple" <> T.show (length fields) <> "#")
      tupleCon = wired SortDataConstructor
      tupleType = wired SortTypeConstructor
      arguments = map snd fields <> map fst fields
  _ <- lookupHeaderType env tupleCon
  _ <- lookupHeaderType env tupleType
  pure (tupleCon, arguments, List.foldl' TyApp (TyCon tupleType) arguments)

-- | The type the worker returns and its representation.
returnedOf :: TypeEnv -> ResultProduct -> Maybe (Type, Maybe Type)
returnedOf env (ResultProduct _ _ fields returned) =
  case (returned, fields) of
    (ReturnField, [(ty, rep)]) -> Just (ty, Just rep)
    (ReturnTuple _ ty, _) -> Just (ty, repOf env ty)
    _ -> Nothing
returnedOf env (ResultNested _ _ _ _ _ ty) = Just (ty, repOf env ty)
returnedOf env (ResultSum _ _ ty) = Just (ty, repOf env ty)

construct :: Name -> [Type] -> [Expr] -> Expr
construct con arguments =
  List.foldl' ExApp (List.foldl' ExTyApp (ExVar con) arguments)

-- | The constructor and the type arguments of an unboxed tuple type.
unboxedTupleType :: TypeEnv -> Type -> Maybe (Name, [Type])
unboxedTupleType env ty = do
  (tyCon, arguments) <- splitTypeApplication (reduceType env ty)
  [con] <- Map.lookup tyCon (teDataCons env)
  guard (Map.lookup con (teConRepresentations env) == Just UnboxedTupleConstructor)
  guard (even (length arguments))
  pure (con, arguments)

-- | The arrows with the result representation of the last one replaced.
setLastResultRep :: Type -> [(Type, Type)] -> [(Type, Type)]
setLastResultRep rep arrows =
  case reverse arrows of
    (argumentRep, _) : earlier -> reverse ((argumentRep, rep) : earlier)
    [] -> arrows
