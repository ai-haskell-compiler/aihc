{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The arguments of a call: which of them get a binding, and which run
-- early.
module Aihc.Fc.Simplify.Argument
  ( smallEffect,
    effectCopyLimit,
    effectfulArgument,
    rebuildOther,
    isUnliftedArgument,
    copiable,
    hasCheapCase,
    bindCheapCases,
    castIntoBuild,
    foldSubstitutedPrimitives,
    strictFieldVariables,
    floatPrimitiveArgument,
    bindLazyPrimitives,
    hasLazyPrimitive,
    hasForcedField,
    bindForcedFields,
    floatConstructorLets,
    hasLazyWorkField,
    bindLazyFields,
    forcedFirst,
  )
where

import Aihc.Fc.Fold (foldForeignCall)
import Aihc.Fc.Name
import Aihc.Fc.Simplify.Occurrence (Occurrences (..), occurrences, unused)
import Aihc.Fc.Simplify.View (isCheapValue, isTrivial, peelCasts, rebuildSpine)
import Aihc.Fc.Simplify.Primitive (Evaluation (..), primitiveSignature, safePrimitiveCall, unliftedValue)
import Aihc.Fc.Simplify.Env (Simpl (..), SimplFixed (..), SimplM, freshLocal, freshenExpr)
import Aihc.Fc.Simplify.Cast (coerceValue)
import Aihc.Fc.Simplify.Scope (isEvaluated, tailType)
import Aihc.Fc.Size (isLiftedBinder, isLiftedExpr, isLiftedType, isStrictBinder)
import Aihc.Fc.Subst (substExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (foldMapSubexpressions)
import Aihc.Fc.TypeOf (TypeEnv (..), coercionEndpoints, exprType, extendBinder, reduceType, repOf, substType, typeHead, viewForAll, viewFun)
import Aihc.Fc.Views (Arg, collectSpine, constructorSpine, exprMentions, exprValueNames, isConstructorName, isRealWorldToken)
import Aihc.Tc.Types (Unique (..))
import Control.Applicative ((<|>))
import Control.Monad (guard, mapAndUnzipM)
import Data.Either (rights)
import Data.IntSet qualified as IntSet
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set

-- | A primitive call with an effect whose arguments are all copiable,
-- such as the write of a state token. A copy of it in each alternative of
-- a case is a few nodes. See 'rebuildCall'.
smallEffect :: Simpl -> Expr -> Bool
smallEffect env argument =
  case argument of
    ExForeignCall call _ arguments -> foreignCallConvention call == Prim && all (copiable env) arguments
    _ -> False

-- | The most nodes that the copies of the arguments of an application may
-- add when the application moves into the alternatives of a case. See
-- 'rebuildCall'.
effectCopyLimit :: Int
effectCopyLimit = 32

-- | An argument that is not trivial, has an unlifted type, and is not a
-- primitive call without an effect, such as the state token that an
-- effect gives. 'bindHeadArguments' cannot bind such an argument.
effectfulArgument :: Simpl -> Arg -> Bool
effectfulArgument env arg =
  case arg of
    Right value ->
      not (copiable env value)
        && isLiftedExpr (spEnv env) value == Just False
        && isNothing (safePrimitiveCall (spEnv env) value)
    Left _ -> False

-- | Rebuild an application whose head no rewrite takes: speculate its
-- cheap cases, and bind its lazy primitive arguments.
rebuildOther :: Simpl -> Expr -> [Arg] -> SimplM Expr
rebuildOther env headExpr' args0 = do
  (wrappers, args') <- bindCheapCaseArguments env headExpr' args0
  speculated <- speculateArguments env headExpr' args'
  inner <- case speculated of
    Just result -> pure result
    Nothing -> bindApplication env headExpr' args'
  -- The state would hold a thunk of the result, and each use evaluates it.
  pure $! foldr ($) inner wrappers

-- | Whether an argument type has a known representation that is not
-- lifted. A representation variable can stand for a lifted one.
isUnliftedArgument :: TypeEnv -> Type -> Bool
isUnliftedArgument env ty =
  case reduceType env <$> repOf env ty of
    Just (TyVar _) -> False
    Just _ -> not (isLiftedType env ty)
    Nothing -> False

-- | Whether an argument can stand in several alternatives at no cost: a
-- trivial expression that is not a binder whose one use takes a copy of
-- its right-hand side, because each occurrence of such a binder becomes
-- a copy of that right-hand side, or the state token.
copiable :: Simpl -> Expr -> Bool
copiable env argument =
  (isTrivial argument && not (exprMentions (`Map.member` spDone env) argument))
    -- Every call of @realWorld#@ gives the same token, so a copy costs
    -- nothing.
    || isRealWorldToken argument

-- | An application whose head is not copied. A safe primitive call in a
-- lazy constructor argument stays where it is: the GRIN lowering runs it
-- when it builds the constructor, so the constructor is a value and not a
-- thunk, and the call needs no strict let in front of the application.
bindApplication :: Simpl -> Expr -> [Arg] -> SimplM Expr
bindApplication env headExpr args =
  pure $! rebuildSpine headExpr (map (fmap (primitiveConstructor env)) args)

-- | Move out of the arguments of an application each case that cannot
-- fail and does not evaluate anything: a case on an evaluated variable
-- with one alternative, whose constructor is the only constructor of its
-- type. In a lazy argument, such a case is a thunk that only takes a value
-- apart. Around the application, it runs once, and the argument that is
-- left is often a constructor with a primitive call, which
-- 'bindLazyPrimitives' then binds by a strict let.
--
-- The case moves into a larger scope, so its binders are fresh.
--
-- The head is not a constructor: a constructor application is a value,
-- and a case around it is not. A binding of the application may already
-- count as evaluated, and a strict field may take it as it is, so the
-- case stays inside the lazy field there.
speculateArguments :: Simpl -> Expr -> [Arg] -> SimplM (Maybe Expr)
speculateArguments env headExpr args
  | ExVar name <- headExpr,
    not (isConstructorName name),
    any (either (const False) speculable) args = do
      (wrappers, args') <- mapAndUnzipM speculate (zip [0 :: Int ..] args)
      inner <- bindApplication env headExpr args'
      pure (Just (foldr ($) inner (concat wrappers)))
  | otherwise = pure Nothing
  where
    speculable argument =
      case argument of
        ExCase scrutinee binder (NE.toList -> [Alt (AltData con) [] _ _]) ->
          isEvaluated env scrutinee && ((binderType <$> binder <|> tailType env scrutinee) >>= onlyConstructor) == Just con
        _ -> False
    onlyConstructor ty = do
      tyCon <- typeHead (reduceType (spEnv env) ty)
      [con] <- Map.lookup tyCon (teDataCons (spEnv env))
      pure con
    -- The case moves around the application, so its binders get fresh
    -- names, unless no other part of the call mentions one of them. A copy
    -- of the whole argument made each bind of a @do@ block copy the rest
    -- of the block.
    --
    -- A tidied program gives sibling scopes the same names, so the cases
    -- of two arguments can bind the same name. Each case is closed in its
    -- own argument, but the move opens both, and the inner case would then
    -- capture the name in the other argument. Thus a case also gets fresh
    -- names when an earlier case that moves binds one of its names.
    speculate (index, argument)
      | Right value <- argument,
        speculable value = do
          fresh <- if capturesNothing index value then pure value else freshenExpr value
          pure $ case fresh of
            ExCase scrutinee binder (NE.toList -> [alternative]) ->
              ([\inner -> ExCase scrutinee binder (alternative {altRhs = inner} NE.:| [])], Right (altRhs alternative))
            _ -> ([], argument)
      | otherwise = pure ([], argument)
    capturesNothing index value =
      case value of
        ExCase _ _ (NE.toList -> [alternative]) ->
          null (altTypeBinders alternative)
            && all (\bound -> not (exprMentionsFree bound headExpr) && not (any (mentionsIn bound) (others index)) && bound `notElem` earlierNames index) (caseNames value)
        _ -> False
    -- The names that the moved cases of the earlier arguments bind.
    earlierNames index = concat [caseNames value | Right value <- take index args, speculable value]
    caseNames value =
      case value of
        ExCase _ binder (NE.toList -> [alternative]) -> map binderName (foldMap pure binder <> altBinders alternative)
        _ -> []
    others index = [arg | (other, arg) <- zip [0 ..] args, other /= index]
    mentionsIn name arg = either (const False) (exprMentionsFree name) arg

-- | Evaluate the cheap cases among the lazy arguments of a call before
-- the call. See 'cheapCase'. In a lazy argument, such a case is a
-- thunk. The thunk holds every free variable of the case, and it is
-- often larger than the value that the case gives. Evaluated before the
-- call, the case allocates only the value of its alternative, and the
-- argument is a variable. The walk also goes into the lazy constructor
-- arguments, because a constructor application is a value that the call
-- gets as it is, and a lazy field of it is a thunk too.
--
-- A constructor head keeps its arguments: a constructor application is a
-- value, and a case around it is not. The let or the call that holds the
-- application binds its cases.
--
-- An unboxed tuple is not a value of its own: the tuple gives its fields
-- to the case or the caller that takes it apart. A lazy field of the
-- tuple is a thunk. Thus the cheap cases among its fields run before the
-- tuple.
--
-- A case that only selects a literal or a constructor without fields
-- runs before an unboxed tuple too, because its thunk costs more than its
-- work. See 'selectionCase'. It also runs before a saturated call of a
-- local function, such as a loop that call patterns specialised. Before
-- the call of a top-level function, such a case stays lazy: a case
-- around a call such as @return@ of a state monad hides the lambda of
-- the call from eta expansion, and the program then allocates more.
bindCheapCaseArguments :: Simpl -> Expr -> [Arg] -> SimplM ([Expr -> Expr], [Arg])
bindCheapCaseArguments env headExpr args
  | ExVar name <- headExpr,
    isConstructorName name,
    Map.lookup name (teConRepresentations (spEnv env)) == Just UnboxedTupleConstructor,
    any (either (const False) tupleField) args = do
      bound <- mapM tupleArgument args
      pure (concatMap fst bound, map snd bound)
  | ExVar name <- headExpr,
    isConstructorName name =
      pure ([], args)
  | ExVar name <- headExpr,
    Just arity <- Map.lookup name (spLocalArities env),
    length (rights args) >= arity,
    any (either (const False) tupleField) args = do
      bound <- mapM tupleArgument args
      pure (concatMap fst bound, map snd bound)
  | any (either (const False) (hasCheapCase env)) args = do
      bound <- mapM argument args
      pure (concatMap fst bound, map snd bound)
  | otherwise = pure ([], args)
  where
    argument arg =
      case arg of
        Left _ -> pure ([], arg)
        Right value -> fmap Right <$> bindCheapCases env value
    tupleField value = selectionCase env value || hasCheapCase env value
    tupleArgument arg =
      case arg of
        Right value
          | selectionCase env value,
            Just ty <- exprType (spEnv env) value -> do
              scrutinee <- evaluateCheapCase env value
              name <- freshLocal (Name "speculated" SortValue (OriginLocal (Unique 0)))
              pure ([\inner -> ExCase scrutinee (Just (Binder name ty)) (Alt AltDefault [] [] inner NE.:| [])], Right (ExVar name))
        _ -> argument arg

-- | A case of a lifted type whose alternatives give only literals and
-- constructors without fields, such as a comparison that gives a 'Bool'.
-- The case is cheap (see 'cheapValueWords') and allocates nothing, and it
-- does not select a variable.
selectionCase :: Simpl -> Expr -> Bool
selectionCase env expr =
  case expr of
    ExCase {} ->
      cheapValueWords env expr == Just 0
        && all constantLeaf (caseLeaves expr)
        && isLiftedExpr (spEnv env) expr == Just True
    _ -> False
  where
    caseLeaves value =
      case value of
        ExCase _ _ alternatives -> concatMap (caseLeaves . altRhs) (NE.toList alternatives)
        ExLet _ body -> caseLeaves body
        ExCast body _ -> caseLeaves body
        ExPack _ _ payload -> caseLeaves payload
        _ -> [value]
    constantLeaf leaf =
      case leaf of
        ExLit {} -> True
        ExVar name -> isConstructorName name
        _ -> False

-- | Whether an expression is a cheap case, or a constructor application
-- with a cheap case among its arguments or the arguments of its
-- constructor arguments.
hasCheapCase :: Simpl -> Expr -> Bool
hasCheapCase env expr
  | isJust (cheapCase env expr) = True
  | (ExVar con, args) <- collectSpine expr,
    isConstructorName con =
      any (hasCheapCase env) (rights args)
  | otherwise = False

-- | Bind the cheap cases of a lazy value by strict cases around it. A
-- cheap case is bound itself. In a constructor application, the cheap
-- cases among its arguments are bound. Each alternative of a bound case
-- binds the cases of its own value in the same way, because the bound
-- case evaluates the alternative and the lazy fields of its value are
-- thunks otherwise.
bindCheapCases :: Simpl -> Expr -> SimplM ([Expr -> Expr], Expr)
bindCheapCases env expr
  | Just _ <- cheapCase env expr,
    Just ty <- exprType (spEnv env) expr = do
      scrutinee <- evaluateCheapCase env expr
      name <- freshLocal (Name "speculated" SortValue (OriginLocal (Unique 0)))
      pure ([\inner -> ExCase scrutinee (Just (Binder name ty)) (Alt AltDefault [] [] inner NE.:| [])], ExVar name)
  | (ExVar con, args) <- collectSpine expr,
    isConstructorName con,
    any (either (const False) (hasCheapCase env)) args = do
      bound <- mapM argument args
      pure (concatMap fst bound, rebuildSpine (ExVar con) (map snd bound))
  | otherwise = pure ([], expr)
  where
    argument arg =
      case arg of
        Left _ -> pure ([], arg)
        Right value -> fmap Right <$> bindCheapCases env value

-- | A cheap case as the scrutinee of the case that evaluates it: the
-- values of its alternatives bind their own cheap cases.
evaluateCheapCase :: Simpl -> Expr -> SimplM Expr
evaluateCheapCase env expr =
  case expr of
    ExCase scrutinee binder alternatives ->
      ExCase scrutinee binder <$> mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> evaluateCheapCase env (altRhs alternative)) alternatives
    ExLet bind body -> ExLet bind <$> evaluateCheapCase env body
    ExCast body coercion -> (`ExCast` coercion) <$> evaluateCheapCase env body
    ExPack package witness payload -> ExPack package witness <$> evaluateCheapCase env payload
    _ -> do
      (wrappers, value) <- bindCheapCases env expr
      pure (foldr ($) value wrappers)

-- | The words that a cheap case allocates on its costliest path, if the
-- expression is one. A cheap case selects on an unlifted operand that
-- cannot fail, and each alternative gives a value: an evaluated variable,
-- a literal, a constructor application of trivial arguments or of such
-- values, or another cheap case. An alternative can bind safe primitive
-- calls by strict lets first.
--
-- Such a case cannot fail and does little work, so it can run before
-- the point where the program evaluates it. It runs when the program
-- does not evaluate it at all, too, so its allocation must not exceed the
-- thunk that it replaces: a header word, an update word and a word for
-- each free variable.
--
-- A case that allocates nothing only selects a variable, as @min x y@
-- does. It stays lazy. A strict callee that is inlined later evaluates
-- it anyway, and a strict case in its place before that changed which
-- sites the inliner took: @compareBytes@ was no longer inlined at its
-- calls on literal strings in @aihc-cpp@.
cheapCase :: Simpl -> Expr -> Maybe Int
cheapCase env expr = do
  ExCase {} <- pure expr
  words' <- cheapValueWords env expr
  guard (words' > 0 && words' <= 2 + Set.size (exprValueNames expr))
  pure words'

cheapValueWords :: Simpl -> Expr -> Maybe Int
cheapValueWords env expr =
  case expr of
    ExLit {} -> Just 0
    ExCast body _ -> cheapValueWords env body
    ExPack _ _ payload -> cheapValueWords env payload
    ExVar name
      | isConstructorName name || Set.member name (spEvaluated env) -> Just 0
      | otherwise -> Nothing
    ExCase scrutinee binder alternatives
      | unliftedOperand scrutinee,
        not (any (isLiftedBinder (spEnv env)) binder),
        all (null . altBinders) alternatives ->
          maximum <$> mapM (cheapValueWords env . altRhs) (NE.toList alternatives)
    ExLet (Bind binder rhs) body
      | isStrictBinder (spEnv env) binder,
        isJust (safePrimitiveCall (spEnv env) rhs) ->
          cheapValueWords env {spEnv = extendBinder (spEnv env) binder} body
    _
      | (ExVar con, args) <- collectSpine expr,
        isConstructorName con -> do
          fields <- mapM field (rights args)
          pure (1 + length fields + sum fields)
      | otherwise -> Nothing
  where
    field value
      | isTrivial value = Just 0
      | otherwise = cheapValueWords env value
    unliftedOperand operand
      | isTrivial operand = isLiftedExpr (spEnv env) operand == Just False
      | otherwise = isJust (safePrimitiveCall (spEnv env) operand)

-- | Move a cast of a list into the 'build' that makes the list:
--
-- > build \@a g ▷ [co]   ==>   build \@b (Λr. λk n. g \@r (λx. k (x ▷ co)) n)
--
-- where @co : a ~ b@. The two lists have the same elements, thus the
-- rewrite is an equality. The cast hides the 'build' from the rules: a
-- newtype that derives a class from the class of its field gives casts
-- such as @range \@Name = range \@Int ▷ [co]@, and then
-- @foldr k z (build g ▷ [co])@ does not match the @fold/build@ rule.
-- GHC matches a rule through casts. Here the cast goes into the producer.
castIntoBuild :: Simpl -> Expr -> Coercion -> SimplM (Maybe Expr)
castIntoBuild env body coercion =
  case (spListBuild (spFixed env), collectSpine body, elementCoercion coercion) of
    (Just build, (ExVar applied, [Left from, Right generate]), Just element)
      | applied == build,
        Just (_, target) <- coercionEndpoints types coercion,
        TyApp _ to <- reduceType types target,
        Just generateType <- exprType types generate,
        Just (result, inner) <- viewForAll types generateType,
        Just (_, _, stepType, restType) <- viewFun types inner,
        Just (elementRep, accumulatorRep, _, accumulatorType) <- viewFun types stepType,
        Just (_, _, nilType, _) <- viewFun types restType -> do
          result' <- freshLocal (binderName result)
          step <- freshLocal (Name "k" SortValue (OriginLocal (Unique 0)))
          nil <- freshLocal (Name "n" SortValue (OriginLocal (Unique 0)))
          item <- freshLocal (Name "x" SortValue (OriginLocal (Unique 0)))
          let rename = substType (binderName result) (TyVar result')
              stepBinder = Binder step (TyFun elementRep accumulatorRep to (rename accumulatorType))
              nilBinder = Binder nil (rename nilType)
              itemBinder = Binder item from
              cast = mkCastExpr (ExVar item) element
              producer =
                ExTyLam
                  (Binder result' (binderType result))
                  ( ExLam stepBinder $
                      ExLam nilBinder $
                        ExApp (ExApp (ExTyApp generate (TyVar result')) (ExLam itemBinder (ExApp (ExVar step) cast))) (ExVar nil)
                  )
          pure (Just (ExApp (ExTyApp (ExVar build) to) producer))
    _ -> pure Nothing
  where
    types = spEnv env
    -- The coercion of the elements, from a coercion of lists.
    elementCoercion current =
      case current of
        CoTyConApp _ [element] -> Just element
        CoSym inner -> CoSym <$> elementCoercion inner
        _ -> Nothing
    mkCastExpr expr element =
      case element of
        CoRefl _ -> expr
        _ -> ExCast expr element

-- | Fold calls exposed by substitution without another function inliner
-- walk. Keep the strict operands of lazy constructor arguments bound.
foldSubstitutedPrimitives :: Simpl -> Expr -> SimplM Expr
foldSubstitutedPrimitives env expression = case expression of
  ExApp {} -> application
  ExTyApp {} -> application
  ExLam binder body -> ExLam binder <$> inner [binder] body
  ExTyLam binder body -> ExTyLam binder <$> inner [binder] body
  ExLet binding body -> do
    rhs <- go (bindRhs binding)
    body' <- inner [bindBinder binding] body
    pure (ExLet binding {bindRhs = rhs} body')
  ExRec bindings body -> do
    let binders = map bindBinder bindings
    bindings' <- mapM (\binding -> (\rhs -> binding {bindRhs = rhs}) <$> inner binders (bindRhs binding)) bindings
    ExRec bindings' <$> inner binders body
  ExCase scrutinee binder alternatives -> do
    scrutinee' <- go scrutinee
    alternatives' <- mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> inner (foldr (:) [] binder <> altTypeBinders alternative <> altBinders alternative) (altRhs alternative)) alternatives
    pure (ExCase scrutinee' binder alternatives')
  ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> go scrutinee
  ExCast body proof -> (`ExCast` proof) <$> go body
  ExPack package witness payload -> ExPack package witness <$> go payload
  ExUnpack typeBinder binder package body -> do
    package' <- go package
    ExUnpack typeBinder binder package' <$> inner [typeBinder, binder] body
  ExForeignCall call types arguments -> do
    arguments' <- mapM go arguments
    pure (fromMaybe (ExForeignCall call types arguments') (foldForeignCall (spEnv env) call types arguments'))
  _ -> pure expression
  where
    go = foldSubstitutedPrimitives env
    inner binders = foldSubstitutedPrimitives env {spEnv = foldl extendBinder (spEnv env) binders}
    application = do
      let (headExpr, arguments) = collectSpine expression
      headExpr' <- go headExpr
      arguments' <- mapM (either (pure . Left) (fmap Right . go)) arguments
      bindApplication env headExpr' arguments'

-- | The variables that an expression gives directly to a lifted strict
-- field of a constructor application.
strictFieldVariables :: TypeEnv -> Expr -> Set Name
strictFieldVariables env = go
  where
    go expr =
      case expr of
        ExApp {} ->
          let (function, args) = collectSpine expr
              values = rights args
              direct =
                case function of
                  ExVar con ->
                    let strict = MonoidMap.get con (teConStrictFields env)
                     in Set.fromList
                          [ name
                          | (position, value) <- zip [0 ..] values,
                            position `IntSet.member` strict,
                            ExVar name <- [peelCast value]
                          ]
                  _ -> Set.empty
           in direct <> go function <> foldMap go values
        _ -> foldMapSubexpressions go expr
    peelCast value =
      case value of
        ExCast inner _ -> peelCast inner
        ExPack _ _ payload -> peelCast payload
        _ -> value

-- | Move a let, or a case of one alternative, out of an argument of a
-- primitive call: @f# a (case s of K x -> e)@ is
-- @case s of K x -> f# a e@. The call evaluates an unlifted argument
-- before it runs, so the let or the case runs at the same point in both
-- forms when every argument before it is trivial. The move repeats on
-- the lets and cases inside the moved one.
--
-- In the alternative, a later case on the same scrutinee selects its
-- fields. The read of a word from a byte string, such as @word32be@,
-- reads each byte in an argument of a primitive call. After the move, it
-- evaluates the string once instead of once for each byte.
--
-- A case of more alternatives stays where it is, because the call would
-- be copied into each alternative. The moved expression gets fresh
-- binders, so that they capture no name of the other arguments.
floatPrimitiveArgument :: Simpl -> ForeignCall -> [Type] -> [Expr] -> SimplM (Maybe Expr)
floatPrimitiveArgument env call types arguments
  | foreignCallConvention call /= Prim = pure Nothing
  | otherwise =
      case (primitiveSignature (spEnv env) call types, span isTrivial arguments) of
        (Just (argumentTypes, _), (before, argument : after))
          | length argumentTypes == length arguments,
            isUnliftedArgument (spEnv env) (argumentTypes !! length before),
            movable argument -> do
              argument' <- freshenExpr argument
              pure (Just (float before after argument'))
        _ -> pure Nothing
  where
    movable expr =
      case expr of
        ExCase _ _ (NE.toList -> [_]) -> True
        ExLet {} -> True
        _ -> False
    float before after expr =
      case expr of
        ExCase scrutinee binder (NE.toList -> [alternative]) ->
          ExCase scrutinee binder (alternative {altRhs = float before after (altRhs alternative)} NE.:| [])
        ExLet bind body -> ExLet bind (float before after body)
        -- A coercion of a tuple reaches the tuple at the tail, see
        -- 'coerceValue'.
        _ ->
          let arguments' = before <> (expr : after)
           in fromMaybe (ExForeignCall call types arguments') (coerceValue (spEnv env) call types arguments')

-- * Primitive calls in lazy constructor applications

-- | Bind the safe primitive calls in a constructor application to strict
-- lets outside it. The application is in a lazy position, and lowering
-- makes a thunk of a constructor application that has an unlifted operand
-- that is not a value. With the calls bound, it stores the value. The
-- walk goes into the lifted constructor applications among the arguments,
-- which are lazy too, and into nothing else, so every free variable of a
-- call is in scope outside the application.
--
-- A safe call cannot fail and does little work, so it can run when the
-- application is made instead of when it is evaluated.
bindLazyPrimitives :: Simpl -> Expr -> SimplM ([Bind], Expr)
bindLazyPrimitives env expr
  | hasLazyPrimitive (spEnv env) expr,
    (ExVar con, args) <- collectSpine expr = do
      bound <- mapM argument args
      pure (concatMap fst bound, rebuildSpine (ExVar con) (map snd bound))
  | otherwise = pure ([], expr)
  where
    argument arg =
      case arg of
        Left ty -> pure ([], Left ty)
        Right value
          | Just ty <- safePrimitiveCall (spEnv env) value -> do
              name <- freshLocal (Name "argument" SortValue (OriginLocal (Unique 0)))
              pure ([Bind (Binder name ty) value], Right (ExVar name))
          | otherwise -> fmap Right <$> bindLazyPrimitives env value

-- | An argument that is a case that only binds the value of a safe
-- primitive call for a constructor, as the constructor with the call as
-- its argument. A copy of the wrapper of a function with a constructed
-- result gives such a case, @case x +# y of r -> I# r@. In an argument,
-- the case is a thunk, where @I# (x +# y)@ is a constructor whose
-- primitive call 'bindLazyPrimitives' binds in front of the application.
-- A safe primitive cannot fail, so the call can move into the
-- constructor.
primitiveConstructor :: Simpl -> Expr -> Expr
primitiveConstructor env expr =
  case expr of
    ExCase scrutinee (Just binder) (NE.toList -> [Alt AltDefault [] [] rhs])
      | isStrictBinder (spEnv env) binder,
        isJust (safePrimitiveCall (spEnv env) scrutinee),
        (ExVar con, args) <- collectSpine rhs,
        isConstructorName con,
        [()] <- [() | Right (ExVar argument) <- args, argument == binderName binder],
        Occurrences 1 False <- occurrences (binderName binder) rhs ->
          substExpr (Map.singleton (binderName binder) scrutinee) rhs
    _ -> expr

-- | Whether a constructor application has a safe primitive call among its
-- arguments or among the arguments of its constructor arguments.
hasLazyPrimitive :: TypeEnv -> Expr -> Bool
hasLazyPrimitive env expr =
  case constructorSpine expr of
    Just (_, args) -> any (\value -> isJust (safePrimitiveCall env value) || hasLazyPrimitive env value) (rights args)
    Nothing -> False

-- | Whether a constructor application has an unlifted field that is not
-- trivial and that 'bindForcedFields' can bind.
hasForcedField :: TypeEnv -> Expr -> Bool
hasForcedField env expr =
  case constructorSpine expr of
    Just (_, args) -> any (isJust . forcedField env) (rights args)
    Nothing -> False

-- | The type of a constructor field that can run where its constructor is
-- made, when the program evaluates the constructor before any effect.
forcedField :: TypeEnv -> Expr -> Maybe Type
forcedField env field
  | isTrivial field = Nothing
  | otherwise = unliftedValue Forced env field

-- | Bind the unlifted fields of a lazy constructor application that are
-- not trivial to strict lets in front of it. Lowering makes a thunk of a
-- constructor with such a field, and the program then evaluates the
-- thunk and allocates the box. With the fields bound, the constructor has
-- trivial fields, and a case on it selects its alternative.
--
-- A field can be a read of memory or a division, which must not run on a
-- path that does not evaluate the constructor. The caller makes sure
-- with 'forcedFirst' that every path evaluates it before any effect.
bindForcedFields :: Simpl -> Expr -> SimplM ([Bind], Expr)
bindForcedFields env expr =
  case collectSpine expr of
    (headExpr, args) -> do
      bound <- mapM field args
      pure (concatMap fst bound, rebuildSpine headExpr (map snd bound))
  where
    field arg =
      case arg of
        Right value
          | Just ty <- forcedField (spEnv env) value -> do
              name <- freshLocal (Name "field" SortValue (OriginLocal (Unique 0)))
              pure ([Bind (Binder name ty) value], Right (ExVar name))
        _ -> pure ([], arg)

-- | The lazy lets in front of a constructor application in the
-- right-hand side of a lazy let, and the constructor application:
--
-- > let tables = let items = genItems g in Tables items (genGoto g items)
--
-- The lets can move in front of the binding. Lowering allocates the
-- constructor of a lazy let as a value, after the thunks of these lets,
-- so the move changes no allocation. A strict let evaluates its
-- right-hand side, so it does not move, and the chain stops at it.
floatConstructorLets :: Simpl -> Expr -> Maybe ([Bind], Expr)
floatConstructorLets env = go []
  where
    go binds expr =
      case expr of
        ExLet bind inner
          | isLiftedBinder (spEnv env) (bindBinder bind) -> go (bind : binds) inner
        _
          | not (null binds),
            (ExVar con, _) <- collectSpine expr,
            isConstructorName con ->
              Just (reverse binds, expr)
          | otherwise -> Nothing

-- | Whether a constructor application has a lifted field that does work
-- when it is evaluated. See 'bindLazyFields'.
hasLazyWorkField :: Simpl -> Expr -> Bool
hasLazyWorkField env expr =
  case constructorSpine expr of
    Just (_, args) -> any (lazyWorkField env) (rights args)
    Nothing -> False

-- | A field that is a lifted expression and not cheap: an application, a
-- case, a let, or a value with fields that are not trivial. A known
-- constructor must have cheap fields. A let around a constructor is a
-- value, but it is not cheap. A strict field always holds a value, so
-- such a field is lazy.
lazyWorkField :: Simpl -> Expr -> Bool
lazyWorkField env field =
  not (isCheapValue (spArity (spFixed env)) field)
    && isLiftedExpr (spEnv env) field == Just True

-- | Bind the lifted fields of a lazy constructor application that do work
-- to lazy lets in front of it:
--
-- > let tables = Tables items (genGotoTable g items) actions
--
-- becomes
--
-- > let field = genGotoTable g items
-- > let tables = Tables items field actions
--
-- The constructor allocated a thunk for each such field, and each let
-- allocates the same thunk. With trivial fields, the binding is a known
-- constructor, and a case on the binder selects the field variable. A
-- thunk that selects one field thus holds that field and not the whole
-- value. In the example, a thunk of @lr0items tables@ would otherwise
-- keep every table alive.
bindLazyFields :: Simpl -> Expr -> SimplM ([Bind], Expr)
bindLazyFields env expr =
  case collectSpine expr of
    (headExpr, args) -> do
      bound <- mapM field args
      pure (concatMap fst bound, rebuildSpine headExpr (map snd bound))
  where
    field arg =
      case arg of
        Right value
          | lazyWorkField env value,
            Just ty <- exprType (spEnv env) value -> do
              name <- freshLocal (Name "field" SortValue (OriginLocal (Unique 0)))
              pure ([Bind (Binder name ty) value], Right (ExVar name))
        _ -> pure ([], arg)

-- | Whether an expression evaluates a name on every path before any
-- effect, and before anything that can fail. The path can go through
-- lazy lets, strict lets of safe primitive calls, and cases on safe
-- primitive calls. It ends at a case on the name.
forcedFirst :: TypeEnv -> Name -> Expr -> Bool
forcedFirst env0 name = go env0
  where
    go env expr =
      case expr of
        ExLet (Bind binder rhs) rest ->
          binderName binder /= name
            && unused name rhs
            && (isLiftedBinder env binder || isTrivial rhs || isJust (safePrimitiveCall env rhs))
            && go (extendBinder env binder) rest
        ExCase scrutinee binder alternatives
          | (ExVar var, _) <- peelCasts scrutinee, var == name -> True
          | otherwise ->
              safeScrutinee env scrutinee
                && unused name scrutinee
                && all ((/= name) . binderName) binder
                && all (\alternative -> all ((/= name) . binderName) (altBinders alternative) && go env (altRhs alternative)) alternatives
        _ -> False
    -- A let binder in front of the scrutinee is in the type environment
    -- of the walk, so a scrutinee that names it has a known type.
    safeScrutinee env scrutinee
      | isTrivial scrutinee = isLiftedExpr env scrutinee == Just False
      | otherwise = isJust (safePrimitiveCall env scrutinee)
