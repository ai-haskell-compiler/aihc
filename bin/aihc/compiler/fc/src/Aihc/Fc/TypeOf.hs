-- | typeOf and unfold tables for implicit FUN representations.
module Aihc.Fc.TypeOf
  ( TypeEnv (..),
    evaluateTypeEnv,
    ReducibleHead (..),
    FamilyEquations,
    familyAxioms,
    emptyTypeEnv,
    typeEnvFromProgram,
    typeEnvFromPrograms,
    unionTypeEnv,
    withUnboxedTuples,
    typeHead,
    typeArguments,
    isFamilyName,
    exprType,
    exprTypeWith,
    exprTypeUnreduced,
    caseResultType,
    representationFromKind,
    repOf,
    viewExists,
    viewForAll,
    viewForAllUnreduced,
    viewFun,
    foreignTypeBody,
    foreignArgumentTypes,
    applyType,
    lookupBinderType,
    lookupHeaderType,
    lookupTypeHeader,
    extendBinder,
    extendBinders,
    substType,
    substTypes,
    retypeResult,
    freshTypeVariableName,
    headCanReduce,
    reduceType,
    reducedTypeHead,
    typesEqual,
    kindsEqual,
    canBeEquality,
    dictionaryFields,
    evidenceConstructor,
    evidenceConstructorWith,
    isDictionaryType,
    refineKind,
    typeUsesName,
    typeVariableNames,
    coercionEndpoints,
    projectNominalArgument,
    projectApplication,
    applyRepresentationalAxiom,
    matchRepresentationalAxiom,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf.Coercion (applyRepresentationalAxiom, coercionEndpoints, coercionTarget, matchRepresentationalAxiom, projectNominalArgument)
import Aihc.Fc.TypeOf.Env
  ( FamilyEquations (..),
    ReducibleHead (..),
    TypeEnv (..),
    emptyTypeEnv,
    evaluateTypeEnv,
    extendBinder,
    extendBinders,
    isFamilyName,
    lookupBinderType,
    lookupHeaderType,
    typeArguments,
    typeEnvFromProgram,
    typeEnvFromPrograms,
    typeHead,
    unionTypeEnv,
    withUnboxedTuples,
  )
import Aihc.Fc.TypeOf.Evidence (canBeEquality, dictionaryFields, evidenceConstructor, evidenceConstructorWith, isDictionaryType)
import Aihc.Fc.TypeOf.Head (headCanReduce, projectApplication)
import Aihc.Fc.TypeOf.Reduce (kindsEqual, lookupTypeHeader, reduceType, refineKind, repOf, representationFromKind, typesEqual)
import Aihc.Fc.TypeOf.Substitute (applyType, freshTypeVariableName, substType, substTypes, typeUsesName, typeVariableNames)
import Aihc.Fc.TypeOf.View (foreignArgumentTypes, foreignTypeBody, reducedTypeHead, viewExists, viewForAll, viewForAllUnreduced, viewFun)
import Control.Applicative ((<|>))
import Control.Monad (foldM, guard)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | Get the type of a checked FC expression.
exprType :: TypeEnv -> Expr -> Maybe Type
exprType = exprTypeWith Map.empty

-- | Get a checked FC expression type after a type substitution.
exprTypeWith :: Map Name Type -> TypeEnv -> Expr -> Maybe Type
exprTypeWith = exprTypeVia viewForAll

-- | Get a type that is equal to the type of 'exprType', but that can keep
-- synonyms and family applications that 'exprType' reduces.
--
-- 'exprType' reduces the full type of a function at each of its type
-- arguments. A test of the type, such as the test for a lifted type, does
-- not need that. Do not put this type in the program: use 'exprType' for
-- that, so that the form of the type does not change.
exprTypeUnreduced :: TypeEnv -> Expr -> Maybe Type
exprTypeUnreduced = exprTypeVia viewForAllUnreduced Map.empty

-- | 'exprTypeWith' with the given view of a quantified type.
exprTypeVia :: (TypeEnv -> Type -> Maybe (Binder, Type)) -> Map Name Type -> TypeEnv -> Expr -> Maybe Type
exprTypeVia quantified substitution env expression =
  case expression of
    ExVar name -> onType <$> (lookupBinderType env name <|> lookupHeaderType env name)
    ExLit _ ty -> Just (onType ty)
    ExApp function _ -> do
      functionType <- go function
      (_, _, _, result) <- viewFun env functionType
      pure result
    ExTyApp function argument -> do
      -- The reduction of the last instantiation also reduces what the
      -- earlier type arguments give.
      functionType <- exprTypeVia viewForAllUnreduced substitution env function
      (binder, body) <- quantified env functionType
      pure (substType (binderName binder) (onType argument) body)
    ExLam binder body -> do
      let named = onBinder binder
          inner = extendBinder env named
      result <- exprTypeVia quantified substitution inner body
      r1 <- repOf inner (binderType named)
      r2 <- repOf inner result
      pure (TyFun r1 r2 (binderType named) result)
    ExTyLam binder body ->
      let named = onBinder binder
          scoped = Map.delete (binderName binder) substitution
       in TyForAll named <$> exprTypeVia quantified scoped (extendBinder env named) body
    ExLet binding body -> exprTypeVia quantified substitution (extendBinder env (onBinder (bindBinder binding))) body
    ExRec bindings body -> exprTypeVia quantified substitution (List.foldl' extendBinder env (map (onBinder . bindBinder) bindings)) body
    ExCase _ binder alternatives -> caseResultTypeVia quantified substitution env binder alternatives
    ExAbsurd _ result -> Just (onType result)
    ExCast _ coercion -> onType <$> coercionTarget env coercion
    ExPack package _ _ -> Just (onType package)
    -- The type binder is not free in the type of the body.
    ExUnpack typeBinder binder _ body ->
      let namedType = onBinder typeBinder
          scoped = Map.delete (binderName typeBinder) substitution
          named = binder {binderType = substTypes scoped (binderType binder)}
          inner = extendBinder (extendBinder env namedType) named
          escapes = typeUsesName (binderName typeBinder)
       in do
            result <- exprTypeVia quantified scoped inner body
            -- A synonym or a family can drop the type binder. See the
            -- rule for an unpack in 'Aihc.Fc.Lint.lintExpr'.
            if not (escapes result)
              then pure result
              else do
                let reduced = reduceType inner result
                guard (not (escapes reduced))
                pure reduced
    ExCoercion coercion -> do
      (left, right) <- coercionEndpoints env coercion
      pure (TyEq (onType left) (onType right))
    ExForeignCall call types arguments -> do
      instantiated <- foldM instantiate (foreignCallType call) types
      foldM apply instantiated arguments
  where
    onType = substTypes substitution
    onBinder binder = binder {binderType = onType (binderType binder)}
    go = exprTypeVia quantified substitution env
    instantiate ty argument = do
      (binder, body) <- quantified env ty
      pure (substType (binderName binder) (onType argument) body)
    apply ty _ = do
      (_, _, _, result) <- viewFun env ty
      pure result

-- | Get a case result type from its first alternative.
-- Alternative type variables must not occur free in the result type.
caseResultType :: TypeEnv -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Type
caseResultType = caseResultTypeVia viewForAll Map.empty

caseResultTypeVia :: (TypeEnv -> Type -> Maybe (Binder, Type)) -> Map Name Type -> TypeEnv -> Maybe Binder -> NE.NonEmpty Alt -> Maybe Type
caseResultTypeVia quantified substitution env binder alternatives = do
  let first = NE.head alternatives
      onBinder current named = named {binderType = substTypes current (binderType named)}
      caseEnv = foldl extendBinder env (onBinder substitution <$> binder)
      bindType (current, scopedEnv) named =
        (Map.delete (binderName named) current, extendBinder scopedEnv (onBinder current named))
      (scoped, typeEnv) = List.foldl' bindType (substitution, caseEnv) (altTypeBinders first)
      inner = List.foldl' extendBinder typeEnv (map (onBinder scoped) (altBinders first))
  result <- exprTypeVia quantified scoped inner (altRhs first)
  -- The type of the alternative can name an existential of the
  -- alternative only in a family argument, as @E (SRBase ('SRBV x w))@.
  -- Its reduced type @E ('BV w)@ is then a correct result type outside
  -- the alternative. See 'Aihc.Fc.Lint.lintCaseResult'.
  let escapes ty = any (\bound -> typeUsesName (binderName bound) ty) (altTypeBinders first)
      reduced = reduceType inner result
  if not (escapes result)
    then pure result
    else do
      guard (not (escapes reduced))
      pure reduced

-- | A function type with the result after a number of arrows replaced,
-- and the result representation of the last of those arrows.
retypeResult :: Int -> Type -> Type -> Type -> Maybe Type
retypeResult count rep result ty =
  case ty of
    TyFun argumentRep resultRep argument inner
      | count == 1 -> Just (TyFun argumentRep rep argument result)
      | count > 1 -> TyFun argumentRep resultRep argument <$> retypeResult (count - 1) rep result inner
    _ -> Nothing
