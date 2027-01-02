-- | Questions about one type: its families, its size, and the variables
-- that it needs.
module Aihc.Tc.Solve.Congruence.Type
  ( rigidMetas,
    typeMentionsMetaUnique,
    requiredVariables,
    familyHead,
    mentionsFamily,
    familyArgumentTypes,
    occursApplied,
    rewriteApplicationPrefix,
    applicationPrefix,
    chainedTypeSize,
    typeLargerThan,
  )
where

import Aihc.Tc.Evidence
import Aihc.Tc.Kind (typeVariableUniques)
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.Maybe (isJust)

-- | The meta variables of a type at rigid positions. A position is rigid
-- when the path from the root to it passes only through function arrows,
-- applications of data types, newtypes, and classes, and applications of a
-- type to one argument, as @p a@.
--
-- An unsolved meta variable that no given mentions is a vertex with no
-- edge in the congruence graph. No given equality, rewrite, or reduction
-- can replace it at a rigid position. Thus a type that holds it at a rigid
-- position is equal only to a type that mentions it too. The wanted @m ~
-- Eval (SlicesOk ds os ls s)@ of @harpie@ has no proof from the givens.
-- Without this test, each such wanted reduces all subterms of the givens
-- again.
--
-- A data family is injective, thus its applications are rigid too.
--
-- The second result has the type family applications at rigid positions
-- whose arguments are all meta variables, each with the meta variables.
-- When all the arguments are open, no given mentions them, and the
-- application does not reduce, no given can rewrite the application. Then
-- a meta variable that the other side does not mention makes it a vertex
-- with no edge too. A given that mentions an argument can rewrite it, and
-- then the application can reduce. In @matrixMatrix@ of
-- @lapack@, the solver tries the wanted @Plain ?pack ... ?width ~ Mosaic
-- Packed NoMirror Upper height@ before the unification of the meta
-- variables.
rigidMetas :: (TyCon -> Bool) -> (TyCon -> Bool) -> TcType -> ([Unique], [(TcType, [Unique])])
rigidMetas rigid family ty =
  case ty of
    TcMetaTv unique -> ([unique], [])
    TcTyConApp tyCon kindArguments arguments
      | rigid tyCon -> foldMap (rigidMetas rigid family) arguments
      | family tyCon,
        Just metas <- traverse metaOf arguments,
        not (null metas),
        null (concatMap typeVariableUniques kindArguments) ->
          ([], [(ty, metas)])
    TcFunTy argument result -> rigidMetas rigid family argument <> rigidMetas rigid family result
    TcAppTy function argument -> rigidMetas rigid family function <> rigidMetas rigid family argument
    _ -> ([], [])
  where
    metaOf argument = case argument of
      TcMetaTv unique -> Just unique
      _ -> Nothing

-- | Whether a type mentions a meta variable at any position.
typeMentionsMetaUnique :: Unique -> TcType -> Bool
typeMentionsMetaUnique unique = go
  where
    go ty = case ty of
      TcMetaTv other -> other == unique
      TcQualTy {} -> True
      _ -> anyTypePart (const False) go ty

-- | The variables that each type with the same form as this type has. Two
-- types can have the same form, but different kinds of their variables.
-- Thus the variables of a kind do not count.
requiredVariables :: TcType -> IntSet.IntSet
requiredVariables ty = case ty of
  TcTyVar tyVar -> let Unique key = tvUnique tyVar in IntSet.singleton key
  TcTyConApp _ _ arguments -> IntSet.unions (map requiredVariables arguments)
  TcFunTy argument result -> IntSet.union (requiredVariables argument) (requiredVariables result)
  TcAppTy function argument -> IntSet.union (requiredVariables function) (requiredVariables argument)
  _ -> IntSet.empty

-- | Whether the head of a type, under its applications, is a type family.
familyHead :: (TyCon -> Bool) -> TcType -> Bool
familyHead family ty = case ty of
  TcTyConApp tyCon _ _ -> family tyCon
  TcAppTy function _ -> familyHead family function
  _ -> False

-- | Whether a type mentions a type family constructor in a position that
-- family reduction examines. A qualified type can hold a family in a
-- predicate, so it counts as a mention.
mentionsFamily :: (TyCon -> Bool) -> TcType -> Bool
mentionsFamily family = go
  where
    go ty = case ty of
      TcTyConApp tyCon _ arguments -> family tyCon || any go arguments
      TcQualTy {} -> True
      _ -> anyTypePart (const False) go ty

-- | The types that occur in the arguments of the type family applications
-- of a type. The kind arguments of a type in that position count too,
-- because a family equation compares them. The result is 'Nothing' for a
-- type with a qualified type, because each type can then occur.
familyArgumentTypes :: (TyCon -> Bool) -> TcType -> Maybe [TcType]
familyArgumentTypes family = outside []
  where
    outside found ty = case ty of
      TcTyConApp tyCon _ arguments
        | family tyCon -> foldM inside found arguments
        | otherwise -> foldM outside found arguments
      TcFunTy argument result -> outside found argument >>= (`outside` result)
      TcAppTy function argument -> outside found function >>= (`outside` argument)
      TcForAllTy _ body -> outside found body
      TcQualTy {} -> Nothing
      _ -> Just found
    inside found ty = case ty of
      TcTyConApp _ kindArguments arguments -> foldM inside (ty : found) kindArguments >>= \found' -> foldM inside found' arguments
      TcFunTy argument result -> inside (ty : found) argument >>= (`inside` result)
      TcAppTy function argument -> inside (ty : found) function >>= (`inside` argument)
      TcForAllTy _ body -> inside (ty : found) body
      TcQualTy {} -> Nothing
      _ -> Just (ty : found)

-- | Whether a type occurs as the function of an application in another
-- type, or as a proper prefix of a constructor application.
occursApplied :: TcType -> TcType -> Bool
occursApplied needle = go
  where
    go ty = case ty of
      TcAppTy function argument -> sameType needle function || go function || go argument
      TcTyConApp constructor kindArguments arguments ->
        isJust (applicationPrefix needle constructor kindArguments arguments)
          || any go arguments
      TcFunTy argument result -> go argument || go result
      TcForAllTy _ body -> go body
      TcQualTy {} -> True
      _ -> False

-- | A rule whose left side is a proper prefix of an application. The
-- family @V@ has arity one, and @V t Int@ is the application of @V t@ to
-- @Int@. Thus the given @V t ~ P@ rewrites @V t Int@ to @P Int@. The
-- result gives the right side of the rule, its proof, and the arguments
-- after the prefix. The rule with the shortest prefix comes first.
rewriteApplicationPrefix :: [(TcType, TcType, Coercion)] -> TyCon -> [TcType] -> [TcType] -> Maybe (TcType, Coercion, [TcType])
rewriteApplicationPrefix rules constructor kindArguments arguments =
  case List.sortOn fst matches of
    (count, (to, proof)) : _ -> Just (to, proof, drop count arguments)
    [] -> Nothing
  where
    matches =
      [ (count, (to, proof))
      | (from, to, proof) <- rules,
        Just count <- [applicationPrefix from constructor kindArguments arguments]
      ]

-- | The number of arguments in the proper prefix of an application that is
-- equal to a type. A family without parameters, as @type family F :: Type
-- -> Type@, is a prefix of @F Int@ with no arguments.
--
-- This is the only test for such an occurrence. The rewrite and the search
-- for the left side of a rule must agree. If not, a set of rules looks
-- complete, but a rule still rewrites the left side of another one.
applicationPrefix :: TcType -> TyCon -> [TcType] -> [TcType] -> Maybe Int
applicationPrefix from constructor kindArguments arguments =
  case from of
    TcTyConApp fromConstructor fromKinds fromArguments
      | let count = length fromArguments,
        fromConstructor == constructor,
        count < length arguments,
        TcTyConApp _ prefixKinds _ <- prefix count,
        sameType from (prefix count),
        -- 'sameType' takes a bare constructor at each kind. A rule for
        -- @ApplyTyCon \@k \@Type \@Type@ must not rewrite @ApplyTyCon \@k
        -- \@Type \@r f@, so the kind arguments agree when both have them.
        all (uncurry sameType) (pairedKindArguments fromKinds prefixKinds) ->
          Just count
    _ -> Nothing
  where
    prefix count = TcTyConApp constructor kindArguments (take count arguments)

-- | The size of a type that stops the passes of 'reduceRewrittenWith' that
-- apply the rules for the variables one after the other.
chainedTypeSize :: Int
chainedTypeSize = 1000

-- | Whether a type has more parts than a number. The walk stops at that
-- number.
typeLargerThan :: Int -> TcType -> Bool
typeLargerThan limit ty = walk limit [ty] < 0
  where
    walk count types
      | count < 0 = count
      | otherwise = case types of
          [] -> count
          first : rest -> walk (count - 1) (foldMapTypeParts (const []) pure first <> rest)
