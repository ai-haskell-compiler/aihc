-- | The type facts of the incomplete pattern check.
--
-- A match on a GADT constructor proves type equalities. This module keeps
-- these equalities as a substitution, and it tells whether a new equality
-- can be true. It does not use the solver of the type checker: the solver
-- finds a proof, but this check needs a contradiction.
--
-- The answer has three values. A caller gives no warning for 'Unknown', so
-- a type that this module does not understand never causes a false warning.
module Aihc.Tc.Coverage.Types
  ( Facts (..),
    Verdict (..),
    worst,
    TypeFacts,
    noTypeFacts,
    assumePredicates,
    assumeEqualities,
    normalizeType,
    isFreshUnique,
  )
where

import Aihc.Resolve (Entity)
import Aihc.Tc.Env (CompleteSet, DataFamilyInstanceInfo, DataTypeInfo, PatSynInfo)
import Aihc.Tc.Types
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | The lookups of the check in the final state of the type checker.
data Facts = Facts
  { factDataType :: TyCon -> Maybe DataTypeInfo,
    -- | The instances of a data family.
    factFamilyInstances :: TyCon -> [DataFamilyInstanceInfo],
    factPatSyn :: Entity -> Maybe PatSynInfo,
    -- | The result type of a global function or constructor. Its type
    -- variables are those of the declaration.
    factTermResult :: Entity -> Maybe TcType,
    -- | The @COMPLETE@ sets that contain a constructor or a pattern
    -- synonym.
    factCompleteSets :: Entity -> [CompleteSet],
    factReduceType :: TcType -> TcType,
    factIsTypeFamily :: TyCon -> Bool,
    -- | Whether a class has no equality in its superclasses.
    factPlainClass :: TyCon -> Bool,
    factKinds :: TcKinds,
    factBoolTyCon :: TyCon
  }

-- | Whether a value or an equality can exist.
data Verdict
  = Impossible
  | Unknown
  | Possible
  deriving (Eq, Ord, Show)

-- | The verdict of a value that needs both parts.
worst :: Verdict -> Verdict -> Verdict
worst = min

-- | The type equalities that hold for the values of one model.
data TypeFacts = TypeFacts
  { -- | The type of each type variable that an equality fixes. No type of
    -- the substitution mentions a variable of its domain.
    typeSubst :: !(Map Unique TcType),
    -- | The equalities of type family applications that do not reduce.
    typeStuck :: ![(TcType, TcType)],
    -- | Whether the context has a constraint that can hide an equality,
    -- such as a class with an equality as its superclass.
    typeOpaque :: !Bool
  }

noTypeFacts :: TypeFacts
noTypeFacts = TypeFacts Map.empty [] False

-- | The check numbers its own type variables below zero. The type checker
-- does not use these numbers.
isFreshUnique :: Unique -> Bool
isFreshUnique (Unique number) = number < 0

-- | A type with all known equalities applied and all type families
-- reduced.
normalizeType :: Facts -> TypeFacts -> TcType -> TcType
normalizeType facts known ty =
  let reduced = factReduceType facts (applySubst (typeSubst known) ty)
   in case reduced of
        TcTyConApp tyCon _ _
          | factIsTypeFamily facts tyCon,
            Just (_, right) <- List.find (sameType reduced . fst) (typeStuck known) ->
              right
        _ -> reduced

-- | Add the predicates that a match gives, or the predicates of a
-- signature. A predicate that is not an equality has no effect.
assumePredicates :: Facts -> [Pred] -> TypeFacts -> (Verdict, TypeFacts)
assumePredicates facts predicates known0 =
  finish known0 (List.foldl' step (Possible, known0) predicates)
  where
    step result@(verdict, known) predicate
      | verdict == Impossible = result
      | otherwise =
          case predicate of
            EqPred left right -> equate facts result left right
            ClassPred tyCon arguments
              | isEqualityTyCon (factKinds facts) tyCon,
                [left, right] <- arguments ->
                  equate facts result left right
              | factPlainClass facts tyCon -> result
              | otherwise -> opaque result
            QuantifiedPred {} -> result
            IParamPred {} -> result
            IrredPred constraint ->
              case constraintTypeToPreds (factKinds facts) (normalizeType facts known constraint) of
                Just reduced | all reducible reduced -> List.foldl' step result reduced
                _ -> opaque result
    reducible predicate =
      case predicate of
        IrredPred {} -> False
        _ -> True
    opaque (verdict, known) = (verdict `worst` Unknown, known {typeOpaque = True})

assumeEqualities :: Facts -> [(TcType, TcType)] -> TypeFacts -> (Verdict, TypeFacts)
assumeEqualities facts equalities known =
  finish known (List.foldl' (\result (left, right) -> equate facts result left right) (Possible, known) equalities)

-- | A hidden equality of the context can contradict a new fact about a
-- variable of the program. Thus the verdict of such a fact is not certain.
finish :: TypeFacts -> (Verdict, TypeFacts) -> (Verdict, TypeFacts)
finish before (verdict, after)
  | verdict == Possible,
    typeOpaque before,
    any (not . isFreshUnique) (Map.keys (Map.difference (typeSubst after) (typeSubst before))) =
      (Unknown, after)
  | otherwise = (verdict, after)

-- | Add one equality.
equate :: Facts -> (Verdict, TypeFacts) -> TcType -> TcType -> (Verdict, TypeFacts)
equate facts result@(verdict, known) left0 right0
  | verdict == Impossible = result
  | sameType left right = result
  | otherwise =
      case (left, right) of
        _ | isStuck left -> stuck left right
        _ | isStuck right -> stuck right left
        (TcTyVar leftVar, TcTyVar rightVar)
          | isFreshUnique (tvUnique rightVar), not (isFreshUnique (tvUnique leftVar)) -> bind (tvUnique rightVar) left
        (TcTyVar variable, _) -> bind (tvUnique variable) right
        (_, TcTyVar variable) -> bind (tvUnique variable) left
        (TcTyConApp leftCon _ leftArguments, TcTyConApp rightCon _ rightArguments)
          | leftCon /= rightCon, not (sameList leftCon rightCon) -> impossible
          | length leftArguments == length rightArguments -> equateAll (zip leftArguments rightArguments)
          | otherwise -> unknown
        (TcFunTy leftArgument leftResult, TcFunTy rightArgument rightResult) ->
          equateAll [(leftArgument, rightArgument), (leftResult, rightResult)]
        (TcAppTy leftFunction leftArgument, TcAppTy rightFunction rightArgument) ->
          equateAll [(leftFunction, rightFunction), (leftArgument, rightArgument)]
        (TcAppTy function argument, TcTyConApp tyCon kindArguments arguments@(_ : _)) ->
          equateAll [(function, TcTyConApp tyCon kindArguments (init arguments)), (argument, last arguments)]
        (TcTyConApp tyCon kindArguments arguments@(_ : _), TcAppTy function argument) ->
          equateAll [(TcTyConApp tyCon kindArguments (init arguments), function), (last arguments, argument)]
        (TcTyLit {}, TcTyLit {}) -> impossible
        (TcTyLit {}, TcTyConApp {}) -> impossible
        (TcTyConApp {}, TcTyLit {}) -> impossible
        (TcTyConApp tyCon _ _, TcFunTy {}) -> arrowOr tyCon
        (TcFunTy {}, TcTyConApp tyCon _ _) -> arrowOr tyCon
        _ -> unknown
  where
    left = normalizeType facts known left0
    right = normalizeType facts known right0
    impossible = (Impossible, known)
    unknown = (verdict `worst` Unknown, known)
    arrowOr tyCon
      | tyCon == kindsArrowTyCon (factKinds facts) = unknown
      | otherwise = impossible
    sameList leftCon rightCon = isList leftCon && isList rightCon
    isList tyCon = tyCon == kindsListTyCon (factKinds facts) || tyCon == kindsListDeclaration (factKinds facts)
    equateAll = List.foldl' (\current (l, r) -> equate facts current l r) result
    isStuck ty =
      case ty of
        TcTyConApp tyCon _ _ -> factIsTypeFamily facts tyCon
        _ -> False
    stuck application other = (verdict `worst` Unknown, known {typeStuck = (application, other) : typeStuck known})
    bind unique ty
      -- The two sides differ, so this is an infinite type or a type family
      -- that takes the variable.
      | mentions unique ty = unknown
      | otherwise =
          let single = Map.singleton unique ty
              bound = known {typeSubst = Map.insert unique ty (Map.map (applySubst single) (typeSubst known)), typeStuck = []}
           in -- A stuck application can reduce now.
              List.foldl' again (verdict, bound) (typeStuck known)
    again current (application, other) =
      let (verdict', known') = equate facts current application other
          stillStuck = isStuck (normalizeType facts (snd current) application)
       in -- An equality that was stuck before is not a new doubt.
          (if stillStuck && verdict' == Unknown then fst current else verdict', known')

mentions :: Unique -> TcType -> Bool
mentions unique ty =
  case ty of
    TcTyVar variable -> tvUnique variable == unique
    TcTyConApp _ _ arguments -> any (mentions unique) arguments
    TcFunTy argument result -> mentions unique argument || mentions unique result
    TcAppTy function argument -> mentions unique function || mentions unique argument
    TcForAllTy _ body -> mentions unique body
    TcQualTy _ body -> mentions unique body
    _ -> False
