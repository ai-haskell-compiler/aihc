{-# LANGUAGE OverloadedStrings #-}

-- | Casts and coercions: construction, reduction, and moves through an
-- expression.
module Aihc.Fc.Simplify.Cast
  ( castedFunction,
    castIntoBranches,
    mkCast,
    coercionValue,
    castedBackUses,
    expensiveField,
    reduceCasts,
    pushCast,
    splitConstructorType,
    pushHeadCasts,
    pushHeadCoercion,
    coerceValue,
    coSym,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify.View (castChain, rebuildSpine, typeSpine)
import Aihc.Fc.Simplify.Env (SimplM)
import Aihc.Fc.Size (isLiftedRepresentation)
import Aihc.Fc.Subst (substTypeExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), coercionEndpoints, lookupHeaderType, reduceType, viewFun)
import Aihc.Fc.Views (Arg, collectSpine, freeTypeVariables, functionArity, spineHead)
import Aihc.Fc.Wired (unboxedTupleArity)
import Aihc.Tc.Types (Unique (..))
import Control.Monad (guard)
import Data.Either (isLeft, rights)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | The function under the cast of a body, at the given arguments,
-- when the given coercion undoes that cast. A body such as
-- @Λa. (λs. e) ▷ sym co@ is a function that wears a cast, and a use
-- @(f \@t ▷ co[t]) s@ calls the function itself. Value arguments before
-- the cast retain their lambdas. The site uses both argument lists, so
-- its decision includes the continuations after the cast.
castedFunction :: TypeEnv -> [Arg] -> Coercion -> Expr -> Maybe Expr
castedFunction env args coercion body =
  case (body, args) of
    (ExTyLam binder inner, Left ty : rest) -> castedFunction env rest coercion (substTypeExpr (Map.singleton (binderName binder) ty) inner)
    (ExLam binder inner, Right _ : rest) -> ExLam binder <$> castedFunction env rest coercion inner
    (ExCast function bodyCoercion, [])
      | cancelsCoercion env bodyCoercion coercion,
        functionArity function > 0 ->
          Just function
    _ -> Nothing

-- | A cast of a case, a let or a recursive group as the same expression
-- with the cast on each branch. The result type of the case becomes the
-- right endpoint of the coercion. A cast under the cast composes with it.
castIntoBranches :: TypeEnv -> Expr -> Coercion -> Maybe (SimplM Expr)
castIntoBranches env inner coercion =
  case inner of
    ExCase scrutinee binder alternatives -> do
      _ <- coercionEndpoints env coercion
      pure (ExCase scrutinee binder <$> mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> mkCast env (altRhs alternative) coercion) alternatives)
    ExLet bind body -> Just (ExLet bind <$> mkCast env body coercion)
    ExRec binds body -> Just (ExRec binds <$> mkCast env body coercion)
    ExCast deeper outer -> castIntoBranches env deeper (CoTrans outer coercion)
    _ -> Nothing

-- | Build a cast on a simplified body.
--
-- A reflexive coercion casts nothing. A cast of a cast by the symmetric
-- coercion is the body: the two coercions compose to a reflexive one. A
-- cast of a let is a cast of its body, which brings the two casts of a
-- newtype wrapper together once the binding of the wrapper stands between
-- them.
--
-- A cast of a cast is one cast by the composed coercion. The composition
-- removes each coercion that stands next to its symmetry, and each
-- reflexive coercion. When nothing is left, the two casts are the body.
mkCast :: TypeEnv -> Expr -> Coercion -> SimplM Expr
mkCast env body coercion
  | isReflexiveCoercion coercion = pure body
  | otherwise =
      case body of
        ExCast inner innerCoercion -> pure (castByChain inner (reduceCasts env (castChain innerCoercion <> castChain coercion)))
        ExLet bind inner -> ExLet bind <$> mkCast env inner coercion
        -- A strict let is a case with one alternative. The cast goes to
        -- its body as it goes to the body of a lazy let.
        ExCase scrutinee binder (alternative NE.:| []) -> do
          rhs <- mkCast env (altRhs alternative) coercion
          pure (ExCase scrutinee binder (alternative {altRhs = rhs} NE.:| []))
        _ -> pure (castByChain body (reduceCasts env [coercion]))

-- | Cast an expression by the composition of a chain of coercions, the
-- first coercion first.
castByChain :: Expr -> [Coercion] -> Expr
castByChain body chain =
  case chain of
    [] -> body
    _ -> ExCast body (foldr1 CoTrans chain)

-- | Whether a coercion relates a type to the same type, from its form
-- alone: reflexivity, and each form whose parts are all reflexive.
isReflexiveCoercion :: Coercion -> Bool
isReflexiveCoercion coercion =
  case coercion of
    CoRefl _ -> True
    CoSym inner -> isReflexiveCoercion inner
    CoTrans left right -> isReflexiveCoercion left && isReflexiveCoercion right
    CoApp function argument -> isReflexiveCoercion function && isReflexiveCoercion argument
    CoFun argument result -> isReflexiveCoercion argument && isReflexiveCoercion result
    CoForAll _ body -> isReflexiveCoercion body
    CoNth _ inner -> isReflexiveCoercion inner
    CoLeft inner -> isReflexiveCoercion inner
    CoRight inner -> isReflexiveCoercion inner
    CoKind inner -> isReflexiveCoercion inner
    CoTyConApp _ arguments -> all isReflexiveCoercion arguments
    CoVar _ -> False
    CoAxiom _ _ -> False

-- | Whether a cast by one coercion undoes a cast by the other.
cancelsCoercion :: TypeEnv -> Coercion -> Coercion -> Bool
cancelsCoercion env left right = null (reduceCasts env (castChain left <> castChain right))

-- | Whether a substitution can put the expression in a coercion: a
-- variable or a coercion.
coercionValue :: Expr -> Bool
coercionValue expr =
  case expr of
    ExVar {} -> True
    ExCoercion {} -> True
    _ -> False

-- | How many occurrences of the name stand directly under a cast that
-- undoes a cast by the coercion.
castedBackUses :: TypeEnv -> Name -> Coercion -> Expr -> Int
castedBackUses env name coercion = go
  where
    go expr =
      case expr of
        ExCast (ExVar var) outer
          | var == name,
            cancelsCoercion env coercion outer ->
              1
        ExVar {} -> 0
        ExLit {} -> 0
        ExCoercion {} -> 0
        ExApp function argument -> go function + go argument
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) + go body
        ExRec binds body -> sum (map (go . bindRhs) binds) + go body
        ExCase scrutinee _ (NE.toList -> alternatives) -> go scrutinee + sum (map (go . altRhs) alternatives)
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package + go body
        ExForeignCall _ _ arguments -> sum (map go arguments)

-- | The field that 'knownConstructor' gives in place of a field of a
-- top-level value that is not a cheap value. An alternative that uses it
-- is not selected, and a binding of it has no use.
expensiveField :: Expr
expensiveField = ExVar (Name "$expensive" SortValue (OriginLocal (Unique (-1))))

-- | Reduce a stack of casts, innermost first: a reflexive coercion casts
-- nothing, and a coercion next to its symmetry cancels it.
--
-- An axiom also cancels its symmetry at type arguments that are the same
-- types only after the reduction of type families. A cast to an @ST@ action
-- at @PrimState (ST s)@ and a cast back at @s@ are such a pair, and the
-- lambda between them must land on its argument.
reduceCasts :: TypeEnv -> [Coercion] -> [Coercion]
reduceCasts env = reverse . List.foldl' step [] . concatMap castChain
  where
    step stack coercion
      | isReflexiveCoercion coercion = stack
      | otherwise =
          case stack of
            top : rest
              | cancels top coercion -> rest
              | Just (axiom, lifted) <- throughDictionaryAxiom top coercion -> step (step rest axiom) lifted
            _ -> coercion : stack
    -- A coercion between two newtype dictionaries, then the axiom of the
    -- class, is the axiom at the left types, then the type of the method
    -- lifted over the argument coercions. The axiom can then cancel the
    -- cast that built the dictionary. A dictionary that a newtype derives
    -- is such a cast, and the selection of its method then gives the
    -- method of the representation type under a cast.
    throughDictionaryAxiom (CoTyConApp tyCon arguments) (CoAxiom name _)
      | "$ax$Dict$" `T.isPrefixOf` nameText name = do
          declaration <- Map.lookup name (teAxioms env)
          let binders = axiomBinders declaration
          (TyCon lhsHead, lhsArgs) <- Just (typeSpine (axiomLeft declaration))
          guard (lhsHead == tyCon)
          guard (lhsArgs == map (TyVar . binderName) binders)
          guard (length binders == length arguments)
          leftTypes <- mapM (fmap fst . coercionEndpoints env) arguments
          lifted <- liftCoercion env (Map.fromList (zip (map binderName binders) arguments)) (axiomRight declaration)
          Just (CoAxiom name leftTypes, lifted)
    throughDictionaryAxiom _ _ = Nothing
    cancels left right = left == CoSym right || right == CoSym left || axiomPair left right || axiomPair right left
    axiomPair left right =
      case (left, right) of
        (CoSym (CoAxiom name types), CoAxiom name' types') ->
          name == name' && length types == length types' && and (zipWith (sameType env) types types')
        _ -> False

-- | Push a cast on a constructor application into the application.
--
-- A coercion between two applications of one type constructor carries a
-- coercion for each of its arguments, so the same constructor stands at
-- the right-hand arguments once each field carries the coercion that the
-- argument coercions lift its type to. The rule needs the constructor to
-- be a plain one of that type constructor: a constructor with an
-- existential or a refined result type keeps its cast.
pushCast :: TypeEnv -> Coercion -> ([Bind], Name, [Type], [Expr]) -> Maybe ([Bind], Name, [Type], [Expr])
pushCast env coercion (binds, con, types, fields) = do
  (tyCon, argumentCoercions) <- case coercion of
    CoTyConApp name arguments -> Just (name, arguments)
    _ -> Nothing
  conType <- lookupHeaderType env con
  let (binders, fieldTypes, result) = splitConstructorType env conType
      (resultHead, resultArgs) = typeSpine (reduceType env result)
  guard (resultHead == TyCon tyCon)
  guard (resultArgs == map (TyVar . binderName) binders)
  guard (length binders == length types)
  guard (length binders == length argumentCoercions)
  guard (length fieldTypes == length fields)
  types' <- mapM (fmap snd . coercionEndpoints env) argumentCoercions
  let subst = Map.fromList (zip (map binderName binders) argumentCoercions)
  fieldCoercions <- mapM (liftCoercion env subst) fieldTypes
  Just (binds, con, types', zipWith cast fields fieldCoercions)
  where
    cast field _ | field == expensiveField = expensiveField
    cast field fieldCoercion =
      case fieldCoercion of
        CoRefl _ -> field
        _ -> ExCast field fieldCoercion

-- | The coercion that a substitution of coercions for type variables
-- lifts a type to. A type that the substitution does not touch lifts to
-- reflexivity.
--
-- A shape that has no coercion form has no lifting, and neither has one
-- that would put a representational coercion where the form takes a
-- nominal one. An application is such a form, so a class whose fields
-- are not all function types keeps its cast until the lint reads the
-- roles of a type constructor instead of asking every argument of a
-- 'CoTyConApp' to be nominal.
--
-- The application of a type constructor lifts as a whole. A kind argument
-- can change, as in the lifting of @P \@k f@ to @P \@Type Maybe@. The two
-- sides of the partial application @P \@k@ then have different kinds, and
-- 'CoApp' does not accept them.
liftCoercion :: TypeEnv -> Map Name Coercion -> Type -> Maybe Coercion
liftCoercion env subst ty
  | Set.disjoint (freeTypeVariables ty) (Map.keysSet subst) = Just (CoRefl ty)
  | otherwise =
      case ty of
        TyVar name -> Map.lookup name subst
        TyApp {}
          | (TyCon name, arguments) <- typeSpine ty -> do
              arguments' <- mapM (liftCoercion env subst) arguments
              guard (all (isNominalCoercion env) arguments')
              Just (CoTyConApp name arguments')
        TyApp function argument -> do
          function' <- liftCoercion env subst function
          argument' <- liftCoercion env subst argument
          if isNominalCoercion env function' && isNominalCoercion env argument'
            then Just (CoApp function' argument')
            else Nothing
        TyFun rep1 rep2 argument result
          | Set.disjoint (freeTypeVariables rep1 <> freeTypeVariables rep2) (Map.keysSet subst) ->
              CoFun <$> liftCoercion env subst argument <*> liftCoercion env subst result
        _ -> Nothing

-- | Whether a coercion proves a nominal equality: the forms that take a
-- nominal argument accept only such a coercion.
isNominalCoercion :: TypeEnv -> Coercion -> Bool
isNominalCoercion env coercion =
  case coercion of
    CoVar _ -> True
    CoRefl _ -> True
    CoSym inner -> isNominalCoercion env inner
    CoTrans left right -> isNominalCoercion env left && isNominalCoercion env right
    CoApp function argument -> isNominalCoercion env function && isNominalCoercion env argument
    CoNth _ inner -> isNominalCoercion env inner
    CoLeft inner -> isNominalCoercion env inner
    CoRight inner -> isNominalCoercion env inner
    CoKind inner -> isNominalCoercion env inner
    CoFun domain range -> isNominalCoercion env domain && isNominalCoercion env range
    CoForAll _ body -> isNominalCoercion env body
    CoTyConApp _ arguments -> all (isNominalCoercion env) arguments
    CoAxiom name _ ->
      case Map.lookup name (teAxioms env) of
        Just declaration -> axiomRole declaration == Nominal
        Nothing -> False

-- | The universal binders, the field types, and the result type of the
-- header type of a constructor.
splitConstructorType :: TypeEnv -> Type -> ([Binder], [Type], Type)
splitConstructorType env ty =
  case ty of
    TyForAll binder body ->
      let (binders, fields, result) = splitConstructorType env body
       in (binder : binders, fields, result)
    TyFun _ _ argument body ->
      let (binders, fields, result) = splitConstructorType env body
       in (binders, argument : fields, result)
    _ ->
      let reduced = reduceType env ty
       in if reduced == ty then ([], [], ty) else splitConstructorType env reduced

-- | Push a cast on the head of an application spine into the arguments
-- the spine gives it:
--
-- @(f ▷ fun-co g h) x@ becomes @(f (x ▷ sym g)) ▷ h@.
--
-- The two are the same program, because a cast is erased in the lowered
-- code. What the rewrite changes is what the call site sees: a method of
-- a newtype-derived instance reaches its use under one cast for each
-- newtype between the two types, and every such use hides a plain call
-- of a small known function behind a head that is not a variable.
-- 'simplifyApp' inlines only a variable head, so without this rewrite
-- none of those calls is ever a candidate.
--
-- Only a value argument moves. A coercion between two quantified types
-- has no form in 'Coercion', so a type application keeps its cast.
--
-- 'Nothing' means no cast moved, so the caller does not walk the spine
-- again.
pushHeadCasts :: Expr -> Maybe Expr
pushHeadCasts expr =
  case spineHead expr of
    ExCast body coercion -> push body coercion (snd (collectSpine expr))
    _ -> Nothing
  where
    -- Move one value argument under the cast, and then as many more as
    -- the coercion that is left allows.
    push body coercion args =
      case (funCoercion coercion, args) of
        (Just (argCo, resultCo), Right argument : rest) ->
          let applied = ExApp body (mkCoercionCast argument (coSym argCo))
           in Just (fromMaybe (rebuildSpine (mkCoercionCast applied resultCo) rest) (push applied resultCo rest))
        -- A composed coercion whose last part is a function coercion
        -- moves the argument under that part, and the earlier parts stay
        -- on the head.
        (Nothing, Right _ : _)
          | chain@(_ : _ : _) <- castChain coercion,
            Just _ <- funCoercion (last chain) ->
              push (castByChain body (init chain)) (last chain) args
        _ -> Nothing

-- | Push an @unsafeCoerce#@ between two function types on the head of an
-- application spine into the argument and the result:
--
-- @(unsafeCoerce# f) x@ becomes @unsafeCoerce# (f (unsafeCoerce# x))@.
--
-- The @primitive@ package runs an @IO@ action as an @ST@ action in this
-- form: @unsafePrimToPrim@ coerces the function of the action from
-- @State# RealWorld@ to @State# s@. After the rewrite, a lambda under
-- the coercion lands on its argument, so the action runs inline and its
-- result tuple is not built.
--
-- An @unsafeCoerce#@ to a lifted type evaluates its argument. The
-- rewrite thus coerces the argument only when it is unlifted. A lifted
-- argument must have the same type on the two sides.
pushHeadCoercion :: TypeEnv -> Expr -> Maybe Expr
pushHeadCoercion env expr = do
  ExForeignCall {} <- Just (spineHead expr)
  (ExForeignCall call [sourceRep, targetRep, source, target] [function], Right argument : rest) <- Just (collectSpine expr)
  guard (isUnsafeCoerce call && sameType env sourceRep targetRep)
  (sourceArgumentRep, sourceResultRep, sourceArgument, sourceResult) <- viewFun env source
  (targetArgumentRep, targetResultRep, targetArgument, targetResult) <- viewFun env target
  guard (sameType env sourceArgumentRep targetArgumentRep && sameType env sourceResultRep targetResultRep)
  argument' <- coerceUnlifted env call sourceArgumentRep sourceArgument targetArgument argument
  let result = ExApp function argument'
      coerced
        | sameType env sourceResult targetResult = result
        | otherwise = ExForeignCall call [sourceResultRep, targetResultRep, sourceResult, targetResult] [result]
  Just (rebuildSpine coerced rest)

-- | Rewrite an @unsafeCoerce#@ by the value that it coerces. A coercion
-- to the same type is its argument. A coercion of an unboxed tuple
-- between two tuple types of the same representations is the tuple of
-- the coerced fields, so that a case on the tuple selects its fields.
-- Each lifted field must have the same type on the two sides, because a
-- coercion of a lifted field would evaluate it.
coerceValue :: TypeEnv -> ForeignCall -> [Type] -> [Expr] -> Maybe Expr
coerceValue env call types arguments = do
  guard (isUnsafeCoerce call)
  [sourceRep, targetRep, source, target] <- Just types
  [value] <- Just arguments
  guard (sameType env sourceRep targetRep)
  if sameType env source target
    then Just value
    else do
      (ExVar con, args) <- Just (collectSpine value)
      (_, arity) <- unboxedTupleArity con
      (TyCon sourceCon, sourceArgs) <- Just (typeSpine (reduceType env source))
      (TyCon targetCon, targetArgs) <- Just (typeSpine (reduceType env target))
      guard (fmap snd (unboxedTupleArity sourceCon) == Just arity && fmap snd (unboxedTupleArity targetCon) == Just arity)
      guard (length sourceArgs == 2 * arity && length targetArgs == 2 * arity)
      guard (length args == 3 * arity && all isLeft (take (2 * arity) args))
      let reps = take arity sourceArgs
          fields = rights (drop (2 * arity) args)
      guard (length fields == arity && and (zipWith (sameType env) reps (take arity targetArgs)))
      fields' <- sequence (List.zipWith4 (coerceUnlifted env call) reps (drop arity targetArgs) (drop arity sourceArgs) fields)
      Just (rebuildSpine (ExVar con) (map Left targetArgs <> map Right fields'))

-- | Coerce an expression of a representation from one type to another.
-- The same type needs no coercion. 'Nothing' means that the
-- representation is lifted, where a coercion would evaluate the
-- expression.
coerceUnlifted :: TypeEnv -> ForeignCall -> Type -> Type -> Type -> Expr -> Maybe Expr
coerceUnlifted env call rep target source expr
  | sameType env source target = Just expr
  | isLiftedRepresentation env rep = Nothing
  | otherwise = Just (ExForeignCall call [rep, rep, source, target] [expr])

isUnsafeCoerce :: ForeignCall -> Bool
isUnsafeCoerce call = foreignCallConvention call == Prim && nameText (foreignCallName call) == "unsafeCoerce#"

-- | Whether two types are the same after the reduction of synonyms and
-- type families.
sameType :: TypeEnv -> Type -> Type -> Bool
sameType env left right = left == right || reduceType env left == reduceType env right

-- | View a coercion between two function types as the coercion of its
-- argument and the coercion of its result. A symmetric coercion of a
-- function coercion is the two symmetric coercions.
funCoercion :: Coercion -> Maybe (Coercion, Coercion)
funCoercion coercion =
  case coercion of
    CoFun argCo resultCo -> Just (argCo, resultCo)
    CoSym (CoFun argCo resultCo) -> Just (coSym argCo, coSym resultCo)
    CoTrans left right -> do
      (leftArg, leftResult) <- funCoercion left
      (rightArg, rightResult) <- funCoercion right
      Just (CoTrans leftArg rightArg, CoTrans leftResult rightResult)
    CoSym (CoTrans left right) -> funCoercion (CoTrans (coSym right) (coSym left))
    _ -> Nothing

-- | The symmetric coercion. Two symmetries cancel, and reflexivity is its
-- own symmetry. The symmetry of a composition is the composition of the
-- symmetries in the opposite order.
coSym :: Coercion -> Coercion
coSym coercion =
  case coercion of
    CoSym inner -> inner
    CoRefl ty -> CoRefl ty
    CoTrans left right -> CoTrans (coSym right) (coSym left)
    _ -> CoSym coercion

-- | Cast an unsimplified expression. A reflexive coercion casts nothing.
mkCoercionCast :: Expr -> Coercion -> Expr
mkCoercionCast body coercion
  | isReflexiveCoercion coercion = body
  | otherwise = ExCast body coercion
