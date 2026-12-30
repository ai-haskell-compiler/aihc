{-# LANGUAGE ViewPatterns #-}

-- | Let bindings that move to another place.
module Aihc.Fc.Simplify.Let
  ( movesInOrder,
    letConstructorField,
    floatValueLets,
    SinkMode (..),
    sinkGroup,
    sinkGroupWith,
    repeatableValue,
  )
where

import Aihc.Fc.Diverge (diverges)
import Aihc.Fc.Name
import Aihc.Fc.Simplify.View (isTrivial)
import Aihc.Fc.Simplify.Primitive (mentionsStateToken, repeatablePrimitive, safePrimitive)
import Aihc.Fc.Simplify.Env (Simpl (..), SimplFixed (..), SimplM, freshenExpr)
import Aihc.Fc.Simplify.Arity (castedFunctionArity, movableArity)
import Aihc.Fc.Simplify.Join (joinParameters)
import Aihc.Fc.Size (exprSizeAtMost, isLiftedBinder, isLiftedExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression)
import Aihc.Fc.TypeOf (TypeEnv (..), exprType, extendBinder, extendBinders)
import Aihc.Fc.Views (castedSpine, collectSpine, exprMentionsAny, exprValueNames, isConstructorName)
import Data.Either (rights)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

-- | The work that an evaluation does, in the order of its strength.
data Work
  = -- | Nothing, an allocation, or safe primitive calls. It can go in
    -- front of each value or after it.
    FreeWork
  | -- | Work without an effect. It can read memory, fail, or not end.
    PureWork
  | -- | Work that can have an effect.
    EffectWork
  deriving (Eq, Ord)

-- | How the evaluation of an expression meets the one use of a name.
data Meeting
  = -- | The expression does not have the name. It does this work.
    Absent !Work
  | -- | The value can move to the use.
    Meets
  | -- | Work in front of the use must stay after the value.
    Blocks

-- | Whether the value of a strict let can move to its one use, which is
-- not in a lazy position. The move puts the value after the work that the
-- body does before the use. A call evaluates its strict arguments from
-- left to right, so an argument in front of the use is such work too.
--
-- The work and the value must not depend on their order. If the value has
-- an effect, the work can only be free work: a read must not see the
-- effect too early, and a failure must not prevent the effect. If the
-- value has no effect, it can still read memory. Then the work must have
-- no effect.
--
-- In @case writeAddr# p x s of s1 -> f (indexAddr# p) s1@, the write
-- cannot move into the call, because the read is in front of it there.
--
-- In @case writeAddr# p x s of s1 -> f p s1@, the write can move into the
-- call only if @f@ takes two arguments. If it takes one, the program
-- evaluates @f p@ before the state token argument, and that can read
-- memory or fail.
--
-- The section "Order of evaluation" of @docs/system-fc.md@ gives the rules.
--
-- The walk goes through each part of the body at most one time.
movesInOrder :: (Name -> Maybe Int) -> TypeEnv -> Name -> Expr -> Expr -> Bool
movesInOrder arities env0 name value body =
  case go env0 body of
    Meets -> True
    _ -> False
  where
    effect = usesStateToken env0 value
    allowed work = work == FreeWork || work == PureWork && not effect
    go env expr =
      case expr of
        ExVar var
          | var == name -> Meets
          | isLiftedExpr env expr == Just False -> Absent FreeWork
          | otherwise -> Absent PureWork
        ExLit {} -> Absent FreeWork
        ExCoercion {} -> Absent FreeWork
        -- A lambda is a value, and the name is not in a lazy position.
        ExLam {} -> Absent FreeWork
        ExCast inner _ -> go env inner
        ExPack _ _ payload -> go env payload
        ExTyApp {} -> application env expr
        ExApp {} -> application env expr
        ExTyLam _ inner -> go env inner
        ExLet (Bind binder rhs) inner
          | isLiftedBinder env binder -> go (extendBinder env binder) inner
          | otherwise -> go env rhs `andThen` go (extendBinder env binder) inner
        ExUnpack typeBinder binder package inner
          | isLiftedBinder typed binder -> go (extendBinder typed binder) inner
          | otherwise -> go env package `andThen` go (extendBinder typed binder) inner
          where
            typed = extendBinder env typeBinder
        ExRec binds inner -> go (extendBinders env (map bindBinder binds)) inner
        ExCase scrutinee binder alternatives ->
          go env scrutinee
            `andThen` branches [go (extendBinders env (maybe id (:) binder (altBinders alternative))) (altRhs alternative) | alternative <- NE.toList alternatives]
        ExForeignCall call _ arguments ->
          inTurn env arguments `andThen'` callWork
          where
            callWork argumentWork
              | argumentWork == FreeWork, safePrimitive env call arguments = FreeWork
              | mentionsStateToken env (foreignCallType call) = EffectWork
              | otherwise = PureWork
        ExAbsurd scrutinee _ -> go env scrutinee
    application env expr =
      case castedSpine expr of
        (function, rights -> arguments)
          | null arguments -> go env function
          | ExVar con <- function, isConstructorName con -> inTurn env arguments
          | otherwise -> calledHead env function `andThen` called env (headArity function) False arguments
    -- A function that takes arguments does no work before it has them. The
    -- program evaluates any other function before the arguments.
    calledHead env function =
      case function of
        ExVar var | var /= name -> Absent FreeWork
        _ -> go env function
    headArity function =
      case function of
        ExVar var -> fromMaybe 0 (arities var)
        _ -> castedFunctionArity function
    -- The rest of the arguments of a call. When the function lacks no
    -- argument, the call so far does work before the next argument runs.
    -- That work can have an effect if the call has a state token.
    called env arity hasState arguments =
      case arguments of
        [] -> Absent callWork
        argument : rest
          | arity > 0 -> next
          | otherwise -> Absent callWork `andThen` next
          where
            next = operand env argument `andThen` called env (arity - 1) (hasState || isStateArgument env argument) rest
      where
        callWork = if hasState then EffectWork else PureWork
    isStateArgument env argument = maybe True (mentionsStateToken env) (exprType env argument)
    -- The work of a call comes after the work of its arguments.
    andThen' meeting callWork =
      case meeting of
        Absent work -> Absent (max work (callWork work))
        _ -> meeting
    inTurn env = foldr (\argument rest -> operand env argument `andThen` rest) (Absent FreeWork)
    -- The call makes a thunk or a value of a lifted argument.
    operand env argument =
      case go env argument of
        Absent _ | isLiftedExpr env argument == Just True -> Absent FreeWork
        meeting -> meeting
    andThen first' next =
      case first' of
        Absent work ->
          case next of
            Absent work' -> Absent (max work work')
            Meets | allowed work -> Meets
            _ -> Blocks
        _ -> first'
    -- An effect stays in front of the selection of an alternative.
    branches meetings =
      case [work | Absent work <- meetings] of
        works
          | length works == length meetings -> Absent (List.foldl' max FreeWork works)
          | effect || or [True | Blocks <- meetings] -> Blocks
          | otherwise -> Meets

-- | Whether an expression names a value whose type mentions a state token,
-- or calls a primitive or a foreign function whose type mentions one. Only
-- such an expression can have an effect. A name with no known type counts
-- as such a value.
usesStateToken :: TypeEnv -> Expr -> Bool
usesStateToken = go
  where
    go env expr =
      case expr of
        ExVar {} -> maybe True (mentionsStateToken env) (exprType env expr)
        ExLit {} -> False
        ExCoercion {} -> False
        ExLam binder inner -> go (extendBinder env binder) inner
        ExTyLam binder inner -> go (extendBinder env binder) inner
        ExLet (Bind binder rhs) inner -> go env rhs || go (extendBinder env binder) inner
        ExRec binds inner ->
          let env' = extendBinders env (map bindBinder binds)
           in any (go env' . bindRhs) binds || go env' inner
        ExCase scrutinee binder alternatives ->
          go env scrutinee
            || any (\alternative -> go (extendBinders env (altTypeBinders alternative <> maybe id (:) binder (altBinders alternative))) (altRhs alternative)) alternatives
        ExApp function argument -> go env function || go env argument
        ExTyApp function _ -> go env function
        ExCast inner _ -> go env inner
        ExPack _ _ payload -> go env payload
        ExUnpack typeBinder binder package inner -> go env package || go (extendBinders env [typeBinder, binder]) inner
        ExForeignCall call _ arguments -> mentionsStateToken env (foreignCallType call) || any (go env) arguments
        ExAbsurd scrutinee _ -> go env scrutinee

-- | Whether a name is a field of a constructor application that a let
-- binds.
letConstructorField :: Name -> Expr -> Bool
letConstructorField name = go
  where
    go expr =
      case expr of
        ExLet bind inner -> isField (bindRhs bind) || go (bindRhs bind) || go inner
        ExRec binds inner -> any (\bind -> isField (bindRhs bind) || go (bindRhs bind)) binds || go inner
        ExUnpack _ _ package inner -> isField package || go package || go inner
        ExAbsurd {} -> False
        _ -> anySubexpression go expr
    isField rhs =
      case collectSpine rhs of
        (ExVar con, args) -> isConstructorName con && any (either (const False) isName) args
        _ -> False
    isName (ExVar var) = var == name
    isName _ = False

-- | The lifted lets around a right-hand side whose innermost body is a
-- value that 'movableArity' accepts.
--
-- @let x = let c = e in \y -> b@ becomes @let c = e in let x = \y -> b@.
-- The binding of @c@ is lazy, so it allocates a thunk in both forms, and
-- @x@ becomes a function instead of a thunk that returns one. A strict
-- binding does work when it is evaluated, so it does not float out.
floatValueLets :: Simpl -> Expr -> Maybe ([Bind], Expr)
floatValueLets env expr =
  case peelLiftedLets expr of
    (binds@(_ : _), inner)
      | fst (movableArity (`Map.lookup` spArity (spFixed env)) inner) > 0 -> Just (binds, inner)
    _ -> Nothing
  where
    peelLiftedLets e =
      case e of
        ExLet bind body
          | isLiftedBinder (spEnv env) (bindBinder bind) ->
              let (binds, inner) = peelLiftedLets body in (bind : binds, inner)
        _ -> ([], e)

-- | Which alternatives of a case a moved group may enter.
data SinkMode
  = -- | Each alternative that uses the group gets a copy, when a path
    -- through the case does not use it. Each path still allocates it
    -- at most once. A nontrivial copy must pass the growth budget.
    EveryAlternative
  | -- | The group enters a case only when exactly one alternative uses
    -- it. The move copies nothing, so it suits a function or a thunk of
    -- any size.
    OneAlternative
  | -- | Each alternative that uses the group gets a copy, also when every
    -- path uses it. This suits a small group that a use in an
    -- alternative can then remove.
    EveryUse
  | -- | As 'EveryAlternative', and the body of each join point that uses
    -- the group gets a copy too. A path that uses the group and then calls
    -- such a join point allocates two copies. Thus this suits only a
    -- constructor of trivial arguments, which only allocates.
    EveryAlternativeAndJoin
  | -- | Each alternative that uses the group gets a copy, and so does the
    -- body of each join point that uses it. A path that uses the group
    -- and then calls such a join point evaluates two copies. Thus this
    -- suits only a group that 'repeatableValue' accepts.
    EveryUseAndJoin
  deriving (Eq)

-- | Move a let or a recursive group into the one alternative of a case
-- that uses it, as 'sinkGroupWith' describes in the 'OneAlternative'
-- mode. The group stays where it was when it enters no case, since a
-- move past lets alone gains nothing.
--
-- The right-hand sides get fresh binders before the move. A loop body
-- often binds the same names as the code around it, and a tidied program
-- has no binder that hides another. The move would put such a binder
-- under its namesake, and the walks that follow, such as the common
-- subexpression map, then see the wrong value for the name. The capture
-- check with every name of the right-hand sides then passes, because
-- only their free names can be the same as a binder they move under.
--
-- A local loop is often used in one branch of its function only. The
-- copy loop of @snappy-hs@ defines two loops above its guards, and its
-- most frequent branch, a short copy, uses neither. Above the guards,
-- each call allocated a closure for each loop.
sinkGroup :: [Bind] -> ([Bind] -> Expr -> Expr) -> Expr -> SimplM Expr
sinkGroup binds wrap body
  | snd (sinkGroupWith OneAlternative (foldMap (exprFreeNames . bindRhs) binds) binds (wrap binds) body) = do
      fresh <- mapM (\bind -> (\rhs -> bind {bindRhs = rhs}) <$> freshenExpr (bindRhs bind)) binds
      pure (fst (sinkGroupWith OneAlternative (foldMap (exprValueNames . bindRhs) fresh) fresh (wrap fresh) body))
  | otherwise = pure (wrap binds body)

-- | Move a let or a recursive group to its uses, as 'mkLet' describes.
-- The group passes a let or a recursive group whose right-hand sides do
-- not use it, and enters the alternatives of a case that use it, as the
-- mode permits, when the scrutinee does not use it. It stops at anything
-- else, and where a binder would hide one of its own binders or one of
-- the given names of its right-hand sides. A body that does not use the
-- group drops it. The move never enters a lambda, so the group is
-- evaluated at most as often as before.
--
-- The result tells whether the group entered a case or went away.
sinkGroupWith :: SinkMode -> Set Name -> [Bind] -> (Expr -> Expr) -> Expr -> (Expr, Bool)
sinkGroupWith mode rhsNames binds wrap = moved . sink
  where
    names = Set.fromList (map (binderName . bindBinder) binds)
    uses = exprMentionsAny names
    safeBinder binder = Set.notMember (binderName binder) names && Set.notMember (binderName binder) rhsNames
    -- The moved expression, and whether the group entered a case or went
    -- away. An expression that does not use the group drops it.
    moved found
      | sinkUses found = sinkMoved found
      | otherwise = (sinkExpr found, True)
    -- What the move finds in an expression. Each field is read only when
    -- the move needs it, and the fields of a part come from the fields of
    -- its parts. Thus the walk reads each part of the expression one
    -- time.
    --
    -- A walk that tested each alternative of a case for a use, and then
    -- tested the parts of the alternative again, read an expression one
    -- time for each case around it. A group that moved through n nested
    -- cases read the code after them n times.
    sink expr =
      case expr of
        -- A let or a recursive group that the move passes does not use
        -- the group in its right-hand sides, so the body after it uses
        -- the group too.
        ExLet inner rest
          | not rhsUses -> pass (safeBinder (bindBinder inner)) (ExLet inner) expr after
          | mode `elem` [EveryUseAndJoin, EveryAlternativeAndJoin],
            safeBinder (bindBinder inner),
            Just parameters <- joinParameters inner rest,
            all safeBinder parameters ->
              Sink expr (rhsUses || sinkUses after) False (ExLet inner {bindRhs = intoJoin (bindRhs inner)} (fst (moved after)), True)
          | otherwise -> Sink expr (rhsUses || sinkUses after) False (wrap expr, False)
          where
            rhsUses = uses (bindRhs inner)
            after = sink rest
        ExRec inners rest
          | not rhsUses -> pass (all (safeBinder . bindBinder) inners) (ExRec inners) expr after
          | otherwise -> Sink expr (rhsUses || sinkUses after) False (wrap expr, False)
          where
            rhsUses = any (uses . bindRhs) inners
            after = sink rest
        ExCase scrutinee binder alternatives ->
          let scrutineeUses = uses scrutinee
              found = fmap (sink . altRhs) alternatives
              -- Whether the group can enter the case.
              movable =
                not scrutineeUses
                  && ( case mode of
                         EveryAlternative -> any avoids found
                         OneAlternative -> exactlyOne sinkUses (NE.toList found)
                         EveryUse -> True
                         EveryUseAndJoin -> True
                         EveryAlternativeAndJoin -> any avoids found
                     )
                  && all safeBinder binder
                  && all (all safeBinder . altBinders) alternatives
              entered = ExCase scrutinee binder (NE.zipWith (\alternative part -> alternative {altRhs = fst (moved part)}) alternatives found)
           in Sink expr (scrutineeUses || any sinkUses found) movable (if movable then (entered, True) else (wrap expr, False))
        _ -> Sink expr (uses expr) False (wrap expr, False)
    -- A let or a recursive group that does not use the group. The group
    -- passes it when its binders are safe.
    --
    -- The test of the binders needs the names of the right-hand sides of
    -- the group, and those names need a walk. Most groups enter no case,
    -- and the test then comes too late to be necessary. Thus each result
    -- reads the test last. The test of the binders of a case is the last
    -- one for the same reason.
    pass safe rebuild expr after =
      Sink
        expr
        (sinkUses after)
        (sinkAvoids after && safe)
        ( if safe then rebuild (fst (sinkMoved after)) else wrap expr,
          snd (sinkMoved after) && safe
        )
    -- Whether a path through the expression does not use the group.
    avoids found = not (sinkUses found) || sinkAvoids found
    -- The body of a join point gets the group, under its parameters.
    intoJoin expr =
      case expr of
        ExLam parameter inner -> ExLam parameter (intoJoin inner)
        _ -> fst (moved (sink expr))

-- | Whether one element of a list passes the test, and no other. The
-- test stops at the second element that passes.
exactlyOne :: (a -> Bool) -> [a] -> Bool
exactlyOne test elements =
  case dropWhile (not . test) elements of
    [] -> False
    _ : rest -> not (any test rest)

-- | What 'sinkGroupWith' finds in an expression.
data Sink = Sink
  { -- | The expression itself.
    sinkExpr :: Expr,
    -- | Whether the expression uses the group.
    sinkUses :: Bool,
    -- | For an expression that uses the group: whether a path through it
    -- does not use the group.
    sinkAvoids :: Bool,
    -- | For an expression that uses the group: the expression with the
    -- group moved into it, and whether the group entered a case.
    sinkMoved :: (Expr, Bool)
  }

-- | Whether a lazy value is so cheap that two evaluations of it cost less
-- than a thunk: a small case on a primitive operand whose alternatives
-- bind primitive results, read memory, and give a literal, a variable, a
-- constructor of primitive arguments, or a call of a function that never
-- returns. It allocates nothing but its result and calls nothing that
-- returns. A field of the constructor can be a safe primitive call, as
-- in @W32# (and# x mask)@. The encoder of @JuicyPixels@ masks its bit
-- data in such a let, and every guard uses it. Each call allocated a
-- thunk and a box for the mask.
--
-- A read of memory with the token @realWorld#@ is the form of
-- @accursedUnutterablePerformIO@, which reads memory that does not change.
-- A copy of the read at each use gives the same value. Any other call
-- with a state token can have an effect, so the value is not accepted.
repeatableValue :: Simpl -> Expr -> Bool
repeatableValue env expr = exprSizeAtMost (spEnv env) repeatableSize expr && go (spEnv env) expr
  where
    go typeEnv value =
      case value of
        ExLit {} -> True
        ExVar {} -> True
        ExCast inner _ -> go typeEnv inner
        ExPack _ _ payload -> go typeEnv payload
        ExCase scrutinee binder alternatives ->
          primitive scrutinee
            && not (any (isLiftedBinder typeEnv) binder)
            && all (\alternative -> go (extendBinders typeEnv (altBinders alternative)) (altRhs alternative)) alternatives
        ExLet (Bind binder rhs) inner ->
          not (isLiftedBinder typeEnv binder) && primitive rhs && go (extendBinder typeEnv binder) inner
        ExUnpack typeBinder binder package inner ->
          let typed = extendBinder typeEnv typeBinder
           in not (isLiftedBinder typed binder) && primitive package && go (extendBinder typed binder) inner
        _
          | (ExVar head', args) <- collectSpine value,
            isConstructorName head' ->
              all (either (const True) primitive) args
          | (ExVar _, args) <- collectSpine value,
            all (either (const True) isTrivial) args ->
              diverges typeEnv (spDiverging (spFixed env)) value
          | otherwise -> False
    primitive value =
      isTrivial value
        || case value of
          ExForeignCall call _ arguments ->
            foreignCallConvention call == Prim
              && repeatablePrimitive (nameText (foreignCallName call)) arguments
              && all primitive arguments
          _ -> False

-- | The largest value that 'repeatableValue' accepts.
repeatableSize :: Int
repeatableSize = 24
