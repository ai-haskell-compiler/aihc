{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ViewPatterns #-}

-- | The call arity analysis of System FC: how many value arguments each
-- use of a name gives it. The simplifier and the inliner read it.
module Aihc.Fc.CallArity
  ( Use,
    callArityAnalysis,
    localCredits,
    topUses,
    topUsesOf,
    topCallAritiesFrom,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Views (coercionVariables, isConstructorName)
import Control.DeepSeq (NFData (..))
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | How an expression uses a name: the fewest value arguments any use
-- gives it, the number of its occurrences, and the largest number of
-- repeated lambdas above an occurrence. 'callArityAnalysis' reads the
-- last two at the binder of the name; a caller reads the arguments.
data Use = Use !Int !Int !Int

-- | The fields are strict.
instance NFData Use where
  rnf use = use `seq` ()

instance Semigroup Use where
  Use args1 count1 deepest1 <> Use args2 count2 deepest2 = Use (min args1 args2) (count1 + count2) (max deepest1 deepest2)

-- | The call arity of every name an expression uses, and the credit of
-- every binder the expression binds, when the result of the expression
-- itself receives the given number of arguments from every use, and the
-- first lambda of its binding has been passed when the flag says so.
-- One walk over the expression gives both.
--
-- The call arity of a name is the fewest value arguments that any use
-- gives it. A use that is not a call, such as the name passed as an
-- argument or returned, shares its closures and gives zero. A closure
-- built by one of the first that many lambdas of a name, after its
-- first lambda, is a partial application that no use shares, so that
-- lambda is entered at most once per call. The arity lets a binding
-- with one use under such a lambda move there, and lets a cast in the
-- head of an application reach the calls under it. This is Breitner's
-- call arity.
--
-- The credit of a let-bound function is the arity of its uses, which
-- its tails pass on to the calls in them: @let y = λz. go x in y a@
-- calls @go@ with two arguments. A let-bound thunk gets the credit only
-- when it is used once and not under a repeated lambda, because its
-- value is a closure that every use shares. The functions of a
-- recursive group get their credits by a fixpoint from the uses in the
-- body and in the group, from the body down; a thunk in a group gets
-- none.
--
-- The analysis keeps the uses of the names that the test accepts. The
-- test must accept each local name, because the credits read the uses of
-- the let binders.
callArityAnalysis :: (Name -> Bool) -> Int -> Bool -> Expr -> (Map Name Use, Map Name Int)
callArityAnalysis wanted credit0 inside0 expr0 =
  let Acc uses credits = go credit0 inside0 0 expr0 (Acc Map.empty Map.empty)
   in (uses, credits)
  where
    -- The walk threads one accumulator of the uses and one of the
    -- credits through the expression, and adds each occurrence to it as
    -- it finds it. An occurrence records the number of repeated lambdas
    -- above it. A consumer at a depth then sees the occurrence as
    -- repeated when a repeated lambda stands between them. This gives
    -- the same answers as a map over the uses of each lambda body.
    go !credit !inside !depth expr acc@(Acc uses credits) =
      case expr of
        ExVar name
          | wanted name -> Acc (addUse name (Use credit 1 depth) uses) credits
          | otherwise -> acc
        ExLit {} -> acc
        ExCoercion coercion -> coercionUses depth coercion acc
        ExApp function argument -> go 0 False depth argument (go (credit + 1) inside depth function acc)
        ExTyApp function _ -> go credit inside depth function acc
        ExLam _ body
          | inside && credit > 0 -> go (credit - 1) True depth body acc
          | otherwise -> go (max 0 (credit - 1)) True (depth + 1) body acc
        ExTyLam _ body -> go credit inside depth body acc
        ExLet bind body ->
          let name = binderName (bindBinder bind)
              -- An earlier binder of the same name keeps its credit.
              present = Map.member name credits
              keep rhsCredit rhsCredits = if present then rhsCredits else Map.insert name rhsCredit rhsCredits
           in case Map.lookup name uses of
                -- The name is free around the let, so the uses of the body
                -- are kept apart from the uses in hand.
                Just _ ->
                  let Acc inBody bodyCredits = go credit inside depth body (Acc Map.empty Map.empty)
                      rhsCredit = letCredit depth (isFunctionRhs (bindRhs bind)) (Map.lookup name inBody)
                      Acc inRhs rhsCredits = go rhsCredit False depth (bindRhs bind) (Acc Map.empty Map.empty)
                   in Acc
                        (Map.unionWith (<>) (Map.unionWith (<>) uses (Map.delete name inBody)) inRhs)
                        (Map.union credits (Map.insert name rhsCredit (Map.union bodyCredits rhsCredits)))
                Nothing ->
                  let Acc inBody bodyCredits = go credit inside depth body acc
                      rhsCredit = letCredit depth (isFunctionRhs (bindRhs bind)) (Map.lookup name inBody)
                      Acc inRhs rhsCredits = go rhsCredit False depth (bindRhs bind) (Acc (Map.delete name inBody) bodyCredits)
                   in Acc inRhs (keep rhsCredit rhsCredits)
        ExRec binds body ->
          let names = map (binderName . bindBinder) binds
              Acc inBody bodyCredits = go credit inside depth body (Acc Map.empty Map.empty)
              functions = Set.fromList [name | (name, bind) <- zip names binds, isFunctionRhs (bindRhs bind)]
              initial = Map.fromSet (\name -> maybe 0 useArgs (Map.lookup name inBody)) functions
              (groupCredits, Acc inGroup innerCredits) = settle initial
           in Acc
                (Map.unionWith (<>) uses (Map.withoutKeys (Map.unionWith (<>) inBody inGroup) (Set.fromList names)))
                (Map.union credits (Map.unions [groupCredits, bodyCredits, innerCredits]))
          where
            -- The group lowers each credit until the uses in the group
            -- agree with it. A credit only goes down, so this ends. Every
            -- occurrence in the group is repeated: the group runs its
            -- right-hand sides once per call of a member.
            settle current =
              let analysed = List.foldl' (\acc' bind -> go (Map.findWithDefault 0 (binderName (bindBinder bind)) current) False (depth + 1) (bindRhs bind) acc') (Acc Map.empty Map.empty) binds
                  Acc inGroup _ = analysed
                  next = Map.mapWithKey (\name assumed -> maybe assumed (min assumed . useArgs) (Map.lookup name inGroup)) current
               in if next == current then (current, analysed) else settle next
        ExCase scrutinee _ (NE.toList -> alternatives) -> List.foldl' (\current alternative -> go credit inside depth (altRhs alternative) current) (go 0 False depth scrutinee acc) alternatives
        ExAbsurd scrutinee _ -> go 0 False depth scrutinee acc
        ExCast body coercion -> coercionUses depth coercion (go credit inside depth body acc)
        ExPack _ _ payload -> go credit inside depth payload acc
        -- The uses and the credits are those of a let of the value binder.
        ExUnpack _ binder package body -> go credit inside depth (ExLet (Bind binder package) body) acc
        ExForeignCall _ _ arguments -> List.foldl' (flip (go 0 False depth)) acc arguments
    addUse = Map.insertWith (<>)
    coercionUses depth coercion (Acc uses credits) =
      Acc (List.foldl' (\current name -> addUse name (Use 0 1 depth) current) uses (coercionVariables coercion)) credits
    useArgs (Use args _ _) = args
    letCredit depth function use =
      case use of
        Nothing -> 0
        Just (Use args count deepest)
          | function -> args
          | count == 1, deepest <= depth -> args
          | otherwise -> 0

-- | The credits of the local binders of a body with the given credit.
localCredits :: Int -> Expr -> Map Name Int
localCredits credit body = snd (callArityAnalysis isLocalName credit False body)

-- | The accumulator of 'callArityAnalysis': the uses and the credits
-- found so far.
data Acc = Acc !(Map Name Use) !(Map Name Int)

-- | Whether a right-hand side is a function: a lambda under type
-- lambdas and casts, so that each call runs it afresh.
isFunctionRhs :: Expr -> Bool
isFunctionRhs expr =
  case expr of
    ExLam {} -> True
    ExTyLam _ body -> isFunctionRhs body
    ExCast body _ -> isFunctionRhs body
    ExPack _ _ payload -> isFunctionRhs payload
    _ -> False

-- | The uses of the top-level values in one body. A caller that keeps
-- the bodies across rounds keeps these too, and computes them again only
-- for a body that changed.
topUses :: Expr -> Map Name Use
topUses body = topUsesOf (fst (callArityAnalysis (not . isConstructorName) 0 False body))

-- | The uses of the top-level values, from the uses of all the names.
topUsesOf :: Map Name Use -> Map Name Use
topUsesOf = Map.filterWithKey (\name _ -> isTopName name)

-- | The call arity of every top-level value, from the 'topUses' of each
-- body, except the escaping ones, which another scope can use in any way:
-- the exported values of a module and the values a rewrite rule names.
topCallAritiesFrom :: Set Name -> [Map Name Use] -> Map Name Int
topCallAritiesFrom escaping uses =
  Map.map (\(Use args _ _) -> args) (List.foldl' (Map.unionWith (<>)) Map.empty uses) `Map.withoutKeys` escaping
