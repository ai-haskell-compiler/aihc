{-# LANGUAGE ViewPatterns #-}

-- | The parameters of a worker, and the values that the worker builds
-- again from their fields.
module Aihc.Fc.WorkerWrapper.Parameter
  ( takeApart,
    usedApart,
    returnedAccumulator,
    isKept,
    parameterBinder,
    absentParameters,
    Parameter (..),
    Prepared (..),
    preparedBinder,
    preparedBinders,
    preparedParameter,
    limitStrictUnboxing,
    productDemand,
    workerParameter,
    takeStrictParameterApart,
    reboxBindings,
    unpackParameter,
    evaluateFirst,
    workerType,
  )
where

import Aihc.Fc.Demand (Demand (..), DemandShape (..), buildProduct, hasStrictLiftedField, maxWorkerArguments, productConstructor, staysWhole)
import Aihc.Fc.Name
import Aihc.Fc.Size (isLiftedType)
import Aihc.Fc.Subst (substExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression, foldMapSubexpressions, mapSubexpressions)
import Aihc.Fc.TypeOf (TypeEnv (..), repOf)
import Aihc.Fc.Views (castedSpine, collectSpine, valueLambdas)
import Aihc.Fc.WorkerWrapper.Fresh (FreshM, fresh)
import Aihc.Fc.WorkerWrapper.Tail (nameOccurrences)
import Data.Either (rights)
import Data.IntSet qualified as IntSet
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | Replace each case on a variable with the one alternative of its
-- constructor by that alternative, with the given names for the fields,
-- and drop each evaluation of the variable. The variable is a value of the
-- constructor whose fields have those names.
takeApart :: Name -> Name -> [Name] -> Expr -> Expr
takeApart variable con fieldNames = go
  where
    go expr =
      case expr of
        ExCase (ExVar found) binder (Alt (AltData matched) [] binders rhs NE.:| [])
          | found == variable,
            matched == con,
            length binders == length fieldNames ->
              let substituted = substExpr (Map.fromList (zip (map binderName binders) (map ExVar fieldNames))) rhs
               in go (maybe substituted (\named -> ExLet (Bind named (ExVar variable)) substituted) binder)
        ExCase (ExVar found) Nothing (Alt AltDefault [] [] rhs NE.:| [])
          | found == variable -> go rhs
        _ -> mapSubexpressions go expr

-- | The given variables that an expression gives to a constructor as a
-- lifted strict field. A constructor must get a value there, and a
-- variable that no binder of the expression marks as a value needs an
-- evaluation first.
strictFieldUses :: TypeEnv -> Set Name -> Expr -> Set Name
strictFieldUses env names = go
  where
    go expr =
      case expr of
        ExApp {} -> application expr
        ExTyApp {} -> application expr
        _ -> foldMapSubexpressions go expr
    application expr =
      case collectSpine expr of
        (function, arguments) ->
          let values = rights arguments
              taken = case function of
                ExVar con ->
                  let strict = MonoidMap.get con (teConStrictFields env)
                   in Set.fromList
                        [ name
                        | (position, value) <- zip [0 ..] values,
                          position `IntSet.member` strict,
                          ExVar name <- [uncast value],
                          Set.member name names
                        ]
                _ -> Set.empty
           in taken <> go function <> foldMap go values

    -- A cast of a variable is the same value, so it needs the evaluation
    -- too.
    uncast expr =
      case expr of
        ExCast inner _ -> uncast inner
        ExPack _ _ inner -> uncast inner
        _ -> expr

-- | Whether a body needs a parameter only as its fields. Each use of the
-- parameter is the scrutinee of a case, the same parameter of a recursive
-- call, or a parameter that the callee takes apart (see @takesApart@). A
-- worker that takes the fields of such a parameter never builds it again,
-- as GHC's boxity analysis decides.
usedApart :: (Name -> Int -> Bool) -> Name -> Int -> Name -> Expr -> Bool
usedApart takesApart self position name = usedApartIn takesApart self position (Set.singleton name)

-- | Whether a parameter is an accumulator that a recursive function
-- returns: each use of it is a tail of the function or a use that
-- 'usedApart' permits, and a recursive call gives a different value for it.
-- The strict left fold of a @Map@ has such a loop:
--
-- > go acc Tip = acc
-- > go acc (Bin _ _ x l r) = case go acc l of !acc' -> go (f acc' x) r
--
-- The demand analysis finds no case on @acc@, because only the callers take
-- it apart. A worker that takes the fields of @acc@ and returns the fields
-- of the result makes no box. GHC decides this with its rule for a
-- parameter that is returned and has the constructed product property.
returnedAccumulator :: (Name -> Int -> Bool) -> Name -> Int -> Name -> Set Name -> Expr -> Bool
returnedAccumulator takesApart self position name joins body = tails (Set.singleton name) body && changes body
  where
    apart = usedApartIn takesApart self position
    tails names expr =
      case expr of
        ExVar _ -> True
        ExCase (ExVar found) binder alternatives
          | Set.member found names ->
              let names' = foldr (Set.insert . binderName) names binder
               in all (tails names' . altRhs) alternatives
        ExCase scrutinee _ alternatives -> apart names scrutinee && all (tails names . altRhs) alternatives
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> tails names (snd (valueLambdas rhs)) && tails names inner
          | otherwise -> apart names rhs && tails names inner
        ExRec binds inner -> all (apart names . bindRhs) binds && tails names inner
        _ -> apart names expr
    -- Whether a recursive call gives something else than the parameter.
    changes expr =
      case expr of
        ExApp {}
          | (ExVar function, arguments) <- collectSpine expr,
            function == self,
            value : _ <- drop position (rights arguments),
            value /= ExVar name ->
              True
        _ -> anySubexpression changes expr

-- | 'usedApart' for a value with more than one name.
usedApartIn :: (Name -> Int -> Bool) -> Name -> Int -> Set Name -> Expr -> Bool
usedApartIn takesApart self position = go
  where
    -- The binder of a case on the parameter is the parameter too.
    go names expr =
      case expr of
        ExVar found -> Set.notMember found names
        ExLit {} -> True
        ExCoercion {} -> True
        ExApp {} -> call names expr
        ExTyApp {} -> call names expr
        ExLam _ body -> go names body
        ExTyLam _ body -> go names body
        ExLet bind body -> go names (bindRhs bind) && go names body
        ExUnpack _ _ package body -> go names package && go names body
        ExRec binds body -> all (go names . bindRhs) binds && go names body
        ExCase (ExVar found) binder alternatives
          | Set.member found names ->
              let names' = foldr (Set.insert . binderName) names binder
               in all (go names' . altRhs) alternatives
        ExCase scrutinee _ alternatives -> go names scrutinee && all (go names . altRhs) alternatives
        ExAbsurd scrutinee _ -> go names scrutinee
        ExCast body _ -> go names body
        ExPack _ _ body -> go names body
        ExForeignCall _ _ arguments -> all (go names) arguments
    call names expr =
      case collectSpine expr of
        (ExVar function, arguments) ->
          Set.notMember function names && and (zipWith (argument names function) [0 ..] (rights arguments))
        (headExpr, arguments) -> go names headExpr && all (go names) (rights arguments)
    argument names function index value =
      case value of
        ExVar found | Set.member found names -> (function == self && index == position) || takesApart function index
        _ -> go names value

-- | Whether a parameter stays whole.
isKept :: Parameter -> Bool
isKept parameter =
  case parameter of
    Keep _ -> True
    Absent _ -> True
    Unbox {} -> False

-- | The binder of a parameter.
parameterBinder :: Parameter -> Binder
parameterBinder parameter =
  case parameter of
    Keep binder -> binder
    Unbox binder _ _ _ -> binder
    Absent binder -> binder

-- | The positions of the parameters that a body uses only as the same
-- argument of its own calls in its tails, with all their value
-- arguments. Such a call becomes a direct call of the worker without the
-- argument (see 'directTailCalls'), so the worker does not need the
-- parameter. The last parameter stays, so that the worker keeps the
-- representation of its last arrow.
--
-- The @StateT@ action that replaces the state gets the old state only to
-- give it to itself again when it skips a byte. Without the parameter,
-- the caller does not build that state.
absentParameters :: Name -> Set Name -> [Parameter] -> Expr -> Set Int
absentParameters self joins parameters body =
  Set.fromList
    [ index
    | (index, parameter) <- zip [0 ..] (take (length parameters - 1) parameters),
      let name = binderName (parameterBinder parameter),
      nameOccurrences name body == length [() | arguments <- calls, drop index arguments `startsWithVar` name]
    ]
  where
    arity = length parameters
    calls = [rights args | leaf <- leaves body, (ExVar head', args) <- [castedSpine leaf], head' == self, length (rights args) == arity]
    startsWithVar arguments name =
      case arguments of
        ExVar var : _ -> var == name
        _ -> False
    leaves expr =
      case expr of
        ExCase _ _ alternatives -> concatMap (leaves . altRhs) (NE.toList alternatives)
        ExLet (Bind binder rhs) inner
          | Set.member (binderName binder) joins -> leaves (snd (valueLambdas rhs)) <> leaves inner
        ExLet _ inner -> leaves inner
        ExRec _ inner -> leaves inner
        _ -> [expr]

-- | How a parameter of the worker stands for a parameter of the function.
data Parameter
  = -- | The worker takes the parameter as it is.
    Keep !Binder
  | -- | The worker takes the fields of the one constructor of the type.
    Unbox !Binder !Name ![Type] ![(Type, Type)]
  | -- | The worker does not take the parameter. The body uses it only as
    -- the same argument of its own calls in its tails, which call the
    -- worker directly. See 'absentParameters'.
    Absent !Binder

-- | A parameter and the fields that its worker receives.
data Prepared = Prepared !Parameter ![Prepared]

preparedBinder :: Prepared -> Binder
preparedBinder (Prepared (Keep binder) _) = binder
preparedBinder (Prepared (Unbox binder _ _ _) _) = binder
preparedBinder (Prepared (Absent binder) _) = binder

preparedBinders :: Prepared -> [Binder]
preparedBinders (Prepared (Keep binder) _) = [binder]
preparedBinders (Prepared Unbox {} fields) = concatMap preparedBinders fields
preparedBinders (Prepared Absent {} _) = []

-- Preserve the external parameter shape for the shared type builder.
preparedParameter :: Prepared -> (Parameter, [Binder])
preparedParameter prepared@(Prepared parameter _) =
  case parameter of
    Keep _ -> (parameter, [])
    Absent _ -> (parameter, [])
    Unbox binder con arguments _ ->
      (Unbox binder con arguments (fieldTypes prepared), preparedBinders prepared)
  where
    fieldTypes (Prepared Keep {} _) = []
    fieldTypes (Prepared Absent {} _) = []
    fieldTypes (Prepared (Unbox _ _ _ types) children) = concat (zipWith childTypes types children)
    childTypes pair (Prepared Keep {} _) = [pair]
    childTypes _ child = fieldTypes child

-- | A parameter of a constructor with a lifted strict field is taken
-- apart only while the worker keeps few parameters, as GHC does. The
-- last such parameters stay whole first.
limitStrictUnboxing :: TypeEnv -> [Parameter] -> [Parameter]
limitStrictUnboxing env candidates = go (reverse candidates) (sum (map width candidates)) []
  where
    go [] _ kept = kept
    go (parameter : rest) total kept = case parameter of
      Unbox binder con _ fields
        | total > maxWorkerArguments,
          staysWhole env con (map fst fields) ->
            go rest (total - length fields + 1) (Keep binder : kept)
      _ -> go rest total (parameter : kept)
    width parameter = case parameter of
      Unbox _ _ _ fields -> length fields
      _ -> 1

productDemand :: Demand -> Bool
productDemand (Strict Product) = True
productDemand (Strict ProductFields {}) = True
productDemand _ = False

-- | Fields with a product demand receive their own worker parameters.
workerParameter :: TypeEnv -> Demand -> Parameter -> FreshM Prepared
workerParameter env demand parameter = case parameter of
  Keep _ -> pure (Prepared parameter [])
  Absent _ -> pure (Prepared parameter [])
  Unbox binder parentCon _ fields -> do
    binders <- traverse (\(ty, _) -> (`Binder` ty) <$> fresh (nameText (binderName binder))) fields
    -- The fields of a constructor with a lifted strict field stay
    -- whole. Such a value often goes on to other functions as it is,
    -- and the worker would then build each field again too.
    let demands'
          | hasStrictLiftedField env parentCon (map fst fields) = repeat Lazy
          | otherwise = case demand of
              Strict (ProductFields ds) -> ds <> repeat Lazy
              _ -> repeat Lazy
    children <-
      sequence
        [ case productConstructor env (binderType field) of
            Just (con, arguments, tys)
              | productDemand d,
                length tys <= maxWorkerArguments,
                Just reps <- traverse (repOf env) tys ->
                  workerParameter env d (Unbox field con arguments (zip tys reps))
            _ -> pure (Prepared (Keep field) [])
        | (field, d) <- zip binders demands'
        ]
    pure (Prepared parameter children)

-- | The body takes a parameter of a constructor with a lifted strict
-- field apart with the fields of the worker, and does not evaluate
-- the parameter. A value that the worker builds again must evaluate
-- those fields, and the simplifier would move those evaluations to
-- the front of the body, where the body only needed the fields.
takeStrictParameterApart :: TypeEnv -> Prepared -> Expr -> Expr
takeStrictParameterApart env (Prepared (Unbox binder con _ fields) children) body
  | hasStrictLiftedField env con (map fst fields) =
      let names = map (binderName . preparedBinder) children
          strict = MonoidMap.get con (teConStrictFields env)
          -- The fields that hold a value: the constructor evaluated
          -- each lifted strict field when it was built. The body does
          -- not say so where it builds a constructor from such a
          -- field again, so the worker evaluates each field that a
          -- construction takes as a lifted strict field one time, at
          -- its front. See 'buildProduct'.
          values =
            Set.fromList
              [ name
              | (position, (ty, _), name) <- zip3 [0 ..] fields names,
                position `IntSet.member` strict,
                isLiftedType env ty
              ]
          apart = takeApart (binderName binder) con names body
       in foldr evaluateFirst apart (Set.toList (strictFieldUses env values apart))
takeStrictParameterApart _ _ body = body

reboxBindings :: TypeEnv -> Prepared -> [Bind]
reboxBindings _ (Prepared (Keep _) _) = []
reboxBindings _ (Prepared (Absent _) _) = []
reboxBindings env (Prepared (Unbox binder con arguments _) fields) =
  concatMap (reboxBindings env) fields <> [Bind binder (buildProduct env con arguments [(binderType field, ExVar (binderName field)) | field <- map preparedBinder fields])]

unpackParameter :: Type -> Maybe Binder -> Prepared -> Expr -> Expr
unpackParameter _ _ (Prepared (Keep _) _) inner = inner
unpackParameter _ _ (Prepared (Absent _) _) inner = inner
unpackParameter result named (Prepared (Unbox binder con _ _) fields) inner =
  caseFromList
    (ExVar (binderName binder))
    named
    result
    [Alt (AltData con) [] (map preparedBinder fields) (foldr (unpackParameter result Nothing) inner fields)]

evaluateFirst :: Name -> Expr -> Expr
evaluateFirst name inner = ExCase (ExVar name) Nothing (Alt AltDefault [] [] inner NE.:| [])

-- | The type of the worker: the type of the function with each unboxed
-- parameter replaced by the types of its fields.
workerType :: TypeEnv -> [Binder] -> [(Parameter, [Binder])] -> [(Type, Type)] -> Type -> Maybe Type
workerType env tyBinders parameters arrows result = do
  body <- go (zip parameters arrows)
  pure (foldr TyForAll body tyBinders)
  where
    go items =
      case items of
        [] -> Just result
        ((parameter, _), (argumentRep, resultRep)) : rest -> do
          inner <- go rest
          case parameter of
            Keep binder -> Just (TyFun argumentRep resultRep (binderType binder) inner)
            Unbox _ _ _ fields -> fieldArrows fields resultRep inner
            -- An absent parameter is never the last one, so the arrow
            -- before it returns a function, as the arrow after it does.
            Absent _ -> Just inner
    -- The last field arrow returns what the original arrow returned. An
    -- earlier field arrow returns a function, whose representation the
    -- type environment gives.
    fieldArrows fields finalRep inner =
      case reverse fields of
        [] -> Nothing
        (lastType, lastRep) : earlier ->
          List.foldl'
            ( \acc (fieldType, fieldRep) -> do
                function <- acc
                functionRep <- repOf env function
                pure (TyFun fieldRep functionRep fieldType function)
            )
            (Just (TyFun lastRep finalRep lastType inner))
            earlier
