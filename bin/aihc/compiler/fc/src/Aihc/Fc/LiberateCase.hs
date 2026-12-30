-- | Take the evaluation of a free variable out of a loop, after the
-- liberate-case pass of GHC.
--
-- A local loop can take apart a variable from outside the loop:
--
-- > go = λy. case y >=# n of 1# -> r; _ -> case t of I# x -> ... go (y +# 1#)
--
-- The loop cannot take @t@ apart before its first step, because the
-- program must not evaluate @t@ when there is no step. But the recursive
-- call is in the alternative of the case, thus the evaluation is complete
-- there. The pass puts a second copy of the loop around that call:
--
-- > go = λy. case y >=# n of
-- >   1# -> r
-- >   _ -> case t of
-- >     I# x -> letrec go' = λy. case y >=# n of
-- >               1# -> r
-- >               _ -> case t of I# x' -> ... go' (y +# 1#)
-- >             in ... go' (y +# 1#)
--
-- The copy is in the scope of the fields of @t@. A simplifying walk after
-- the pass removes the case in the copy. Then only the first step
-- evaluates @t@, and the other steps use the fields.
--
-- The pass visits the inner loops first. It copies a loop at most one time,
-- and only when the function has at most 'sizeLimit' nodes.
--
-- A copy has a cost: the first step makes a closure for it when the loop is
-- not a jump. A loop of a few steps gets this cost back only when a step
-- saves enough. Thus the loop must have only tail calls, or its steps must
-- take at least two free variables apart. Without this rule, the copies made
-- @string-metrics@ and @regex-log-extract@ 0.5% and 0.7% slower.
module Aihc.Fc.LiberateCase
  ( LiberateReport (..),
    liberateProgram,
  )
where

import Aihc.Fc.Name (Name (..), Origin (..))
import Aihc.Fc.Simplify (maxLocalUnique)
import Aihc.Fc.Size (exprSizeAtMost)
import Aihc.Fc.Subst (freshenExprFrom, substExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv, typeEnvFromProgram)
import Aihc.Fc.Views (exprMentionsAny, isConstructorName)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Control.Monad.Trans.State.Strict (State, get, put, runState)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | The number of loops that got a copy.
newtype LiberateReport = LiberateReport {reportLiberatedLoops :: Int}
  deriving (Eq, Show)

-- | The largest size of a loop that gets a copy.
sizeLimit :: Int
sizeLimit = 500

data LiberateState = LiberateState !Int !Int

liberateProgram :: PackageId -> Program -> (Program, LiberateReport)
liberateProgram primPackage program =
  let env = typeEnvFromProgram primPackage program
      (decls, LiberateState _ loops) = runState (mapM (liberateDecl env) (programDecls program)) (LiberateState (maxLocalUnique program + 1) 0)
   in (program {programDecls = decls}, LiberateReport loops)

liberateDecl :: TypeEnv -> Decl -> State LiberateState Decl
liberateDecl env decl =
  case decl of
    DeclVal value -> (\body -> DeclVal value {valBody = body}) <$> walk env (valBody value)
    _ -> pure decl

-- | Visit the loops of an expression, the inner loops first.
walk :: TypeEnv -> Expr -> State LiberateState Expr
walk env = go
  where
    go expr =
      case expr of
        ExRec binds body -> do
          binds' <- mapM goBind binds
          body' <- go body
          case binds' of
            [bind] -> do
              LiberateState supply loops <- get
              case liberate env supply bind of
                Just (rhs, supply') -> do
                  put (LiberateState supply' (loops + 1))
                  let bind' = bind {bindRhs = rhs}
                      name = binderName (bindBinder bind)
                  pure (if mentions name rhs then ExRec [bind'] body' else ExLet bind' body')
                Nothing -> pure (ExRec binds' body')
            _ -> pure (ExRec binds' body')
        ExVar {} -> pure expr
        ExLit {} -> pure expr
        ExCoercion {} -> pure expr
        ExApp function argument -> ExApp <$> go function <*> go argument
        ExTyApp function ty -> (`ExTyApp` ty) <$> go function
        ExLam binder body -> ExLam binder <$> go body
        ExTyLam binder body -> ExTyLam binder <$> go body
        ExLet bind body -> ExLet <$> goBind bind <*> go body
        ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder <$> go package <*> go body
        ExCase scrutinee binder alternatives ->
          ExCase <$> go scrutinee <*> pure binder <*> mapM (\alternative -> (\rhs -> alternative {altRhs = rhs}) <$> go (altRhs alternative)) alternatives
        ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> go scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> go body
        ExPack package witness body -> ExPack package witness <$> go body
        ExForeignCall call types arguments -> ExForeignCall call types <$> mapM go arguments
    goBind bind = (\rhs -> bind {bindRhs = rhs}) <$> go (bindRhs bind)

-- | The right-hand side of a loop with the copy in it, and the next free
-- unique.
liberate :: TypeEnv -> Int -> Bind -> Maybe (Expr, Int)
liberate env supply (Bind binder rhs)
  | isFunction rhs,
    exprSizeAtMost env sizeLimit rhs,
    onlyTailCalls name rhs || casesOnFreeVariables name rhs >= 2 =
      placeCopy Set.empty rhs
  | otherwise = Nothing
  where
    name = binderName binder
    copyName = name {nameOrigin = OriginLocal (Unique supply)}
    -- Find the outermost case that takes a free variable apart, and put
    -- the copy in its alternatives that call the loop. The set has the
    -- binders between the root of the loop and the expression.
    placeCopy bound expr
      | not (mentions name expr) = Nothing
      | otherwise =
          case expr of
            ExLam parameter body -> ExLam parameter `onFirst` placeCopy (binds [parameter]) body
            ExTyLam parameter body -> ExTyLam parameter `onFirst` placeCopy bound body
            ExLet inner body
              | mentions name (bindRhs inner) -> Nothing
              | otherwise -> ExLet inner `onFirst` placeCopy (binds [bindBinder inner]) body
            ExRec inner body
              | any (mentions name . bindRhs) inner -> Nothing
              | otherwise -> ExRec inner `onFirst` placeCopy (binds (map bindBinder inner)) body
            ExCast body coercion -> (`ExCast` coercion) `onFirst` placeCopy bound body
            ExCase scrutinee caseBinder alternatives
              | mentions name scrutinee -> Nothing
              | Just (alternative, rebuild) <- onlyAlternative alternatives ->
                  let rebuildCase = ExCase scrutinee caseBinder . rebuild
                   in if takesFreeVariableApart bound scrutinee alternative
                        then Just (onFirst' rebuildCase (wrap (altRhs alternative)))
                        else rebuildCase `onFirst` placeCopy (binds (foldr (:) (altBinders alternative) caseBinder)) (altRhs alternative)
              | otherwise -> Nothing
            _ -> Nothing
      where
        binds inner = foldr (Set.insert . binderName) bound inner
    -- The copy goes below each let and each case that comes before the
    -- calls, thus it is in the scope of the fields of all the variables
    -- that this step took apart.
    wrap expr =
      case expr of
        ExLet inner body
          | not (mentions name (bindRhs inner)) -> onFirst' (ExLet inner) (wrap body)
        ExCase scrutinee caseBinder alternatives
          | not (mentions name scrutinee),
            Just (alternative, rebuild) <- onlyAlternative alternatives ->
              onFirst' (ExCase scrutinee caseBinder . rebuild) (wrap (altRhs alternative))
        _ ->
          let (fresh, supply') = freshenExprFrom (supply + 1) rhs
              rename = substExpr (Map.singleton name (ExVar copyName))
           in (ExRec [Bind binder {binderName = copyName} (rename fresh)] (rename expr), supply')
    -- The alternative that calls the loop, when there is only one, and the
    -- alternatives with a new right-hand side in its place. Two
    -- alternatives with a copy would make the code too large.
    onlyAlternative alternatives =
      case NE.filter (mentions name . altRhs) alternatives of
        [alternative] ->
          Just (alternative, \body -> fmap (\other -> if mentions name (altRhs other) then other {altRhs = body} else other) alternatives)
        _ -> Nothing

-- | Whether a case takes apart a variable that the loop does not bind. A
-- default alternative gives no fields.
takesFreeVariableApart :: Set Name -> Expr -> Alt -> Bool
takesFreeVariableApart bound scrutinee alternative =
  case (scrutinee, altCon alternative) of
    (ExVar variable, AltData _) -> not (isConstructorName variable) && Set.notMember variable bound
    _ -> False

-- | The number of cases on free variables of the loop that have a call of
-- the loop in an alternative with fields.
casesOnFreeVariables :: Name -> Expr -> Int
casesOnFreeVariables name = go Set.empty
  where
    go bound expr
      | not (mentions name expr) = 0
      | otherwise =
          case expr of
            ExLam parameter body -> go (bind bound [parameter]) body
            ExTyLam _ body -> go bound body
            ExLet inner body -> go (bind bound [bindBinder inner]) body
            ExRec inner body -> go (bind bound (map bindBinder inner)) body
            ExCast body _ -> go bound body
            ExCase scrutinee caseBinder alternatives ->
              sum
                [ fromEnum (takesFreeVariableApart bound scrutinee alternative)
                    + go (bind bound (foldr (:) (altBinders alternative) caseBinder)) (altRhs alternative)
                | alternative <- NE.toList alternatives,
                  mentions name (altRhs alternative)
                ]
            _ -> 0
    bind = foldr (Set.insert . binderName)

-- | Whether each use of the loop in its body is the head of a call in tail
-- position.
onlyTailCalls :: Name -> Expr -> Bool
onlyTailCalls name = go
  where
    absent = not . mentions name
    go expr =
      case expr of
        ExVar _ -> True
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet inner body -> absent (bindRhs inner) && go body
        ExRec inner body -> all (absent . bindRhs) inner && go body
        ExCast body _ -> go body
        ExCase scrutinee _ alternatives -> absent scrutinee && all (go . altRhs) alternatives
        ExApp function argument -> absent argument && go function
        ExTyApp function _ -> go function
        _ -> absent expr

mentions :: Name -> Expr -> Bool
mentions name = exprMentionsAny (Set.singleton name)

isFunction :: Expr -> Bool
isFunction expr =
  case expr of
    ExLam {} -> True
    ExTyLam _ body -> isFunction body
    _ -> False

onFirst :: (a -> b) -> Maybe (a, c) -> Maybe (b, c)
onFirst f = fmap (onFirst' f)

onFirst' :: (a -> b) -> (a, c) -> (b, c)
onFirst' f (value, rest) = (f value, rest)
