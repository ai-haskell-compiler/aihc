-- | Merge static heap reservations between operations that can start collection.
module Aihc.Grin.Heap
  ( normalizeHeapReservations,
  )
where

import Aihc.Grin.Parallel (mapFunctions, overFunctions)
import Aihc.Grin.Primitive (primitiveAllocates, primitiveInitializes)
import Aihc.Grin.Syntax
import Data.Graph (SCC (..), stronglyConnComp)
import Data.List (foldl')
import Data.Set (Set)
import Data.Set qualified as Set

normalizeHeapReservations :: GrinProgram -> GrinProgram
normalizeHeapReservations program = checked `seq` mapFunctions (normalizeFunction checked) program
  where
    checked = checkedFunctions program

normalizeFunction :: Set FunctionName -> GrinFunction -> GrinFunction
normalizeFunction checked function =
  let (requiredWords, body) = normalizeExpr checked (grinFunctionBody function)
   in function {grinFunctionBody = placeReservation requiredWords body}

-- | The functions that a loop cannot go through without a heap check. Each
-- path of such a function comes to a reservation, returns, evaluates a
-- value, or calls another such function.
checkedFunctions :: GrinProgram -> Set FunctionName
checkedFunctions program = foldl' addGroup Set.empty (stronglyConnComp [(node, name, Set.toList callees) | node@(name, callees) <- calls])
  where
    calls = [(grinFunctionName function, callees) | (function, Just callees) <- zip functions (overFunctions (uncheckedCalls . grinFunctionBody) functions)]
    functions = grinFunctions program
    addGroup checked group =
      case group of
        AcyclicSCC (name, callees) | callees `Set.isSubsetOf` checked -> Set.insert name checked
        _ -> checked

-- | The functions that an expression calls on a path without a heap check,
-- or 'Nothing' when such a path calls an unknown function. A foreign call
-- and the safepoint of a store do not compare the heap limit. Thus they are
-- not heap checks.
uncheckedCalls :: GrinExpr -> Maybe (Set FunctionName)
uncheckedCalls expression =
  case expression of
    GrinBind _ GrinEnsureHeap {} _ -> Just Set.empty
    GrinBind _ GrinAllocate {} _ -> Just Set.empty
    GrinBind _ value body -> Set.union <$> uncheckedCalls value <*> uncheckedCalls body
    GrinStoreRec _ body -> uncheckedCalls body
    GrinStoreRecUnchecked _ body -> uncheckedCalls body
    GrinIfWhnf _ ready slow -> Set.union <$> uncheckedCalls ready <*> uncheckedCalls slow
    GrinCase _ _ alts -> Set.unions <$> mapM (uncheckedCalls . grinAltRhs) alts
    GrinCall _ name _ -> Just (Set.singleton name)
    GrinCpsApply {} -> Nothing
    GrinCpsPrimitiveCall {} -> Nothing
    _ -> Just Set.empty

-- | The merged reservation of an expression up to its next barrier.
--
-- A reservation above branches puts a compare on each branch, also on a
-- branch that allocates nothing. Thus a reservation goes into the branch
-- that needs it when no other branch needs one. When two branches need a
-- reservation, one reservation above them makes less code.
--
-- A reservation is also a safepoint: a timer tick, an asynchronous
-- exception, and a collection for all capabilities stop a thread there. The
-- reservation above the branches of a loop can be its only safepoint. Thus
-- a reservation stays above the branches when another branch can continue a
-- loop without a heap check.
--
-- A reservation of zero words is still a safepoint. Only a primitive that
-- allocates in the runtime has one. It stays in the branches that need it,
-- unless a reservation of some words above the branches covers them. The
-- push of a continuation frame has no reservation, because the frame goes
-- on the thread stack.
data Reservation
  = -- | No reservation.
    NoReservation
  | -- | No reservation, but a loop can go through a path of the expression
    -- without a heap check.
    LoopCall
  | -- | Some branches need a reservation. The largest one has the words.
    BranchReservations !Integer
  | -- | One reservation of the given words above the expression.
    Reserve !Integer
  deriving (Eq, Ord)

-- | The reservation that covers two parts that run one after the other.
sequential :: Reservation -> Reservation -> Reservation
sequential first second
  | first == NoReservation = second
  | second == NoReservation = first
  | isReserve first || isReserve second || total > 0 = Reserve total
  | otherwise = max first second
  where
    total = reservationWords first + reservationWords second

reservationWords :: Reservation -> Integer
reservationWords reservation =
  case reservation of
    BranchReservations words' -> words'
    Reserve words' -> words'
    _ -> 0

-- | The reservation that covers whichever of the branches runs.
alternatives :: [Reservation] -> Reservation
alternatives reservations =
  case filter (/= NoReservation) reservations of
    [] -> NoReservation
    needed
      | all isReserve reservations || (largest > 0 && length needed > 1) -> Reserve largest
      | all (== LoopCall) needed -> LoopCall
      | otherwise -> BranchReservations largest
      where
        largest = maximum (map reservationWords needed)

-- | What the code after a barrier adds to the code before it. A barrier
-- without a heap check does not stop a loop.
afterBarrier :: GrinExpr -> Reservation -> Reservation
afterBarrier barrier body =
  case barrier of
    GrinEnsureHeap {} -> NoReservation
    GrinAllocate {} -> NoReservation
    _ -> case body of
      LoopCall -> LoopCall
      BranchReservations 0 -> LoopCall
      _ -> NoReservation

isReserve :: Reservation -> Bool
isReserve reservation =
  case reservation of
    Reserve _ -> True
    _ -> False

-- | An expression whose reservations are not placed yet. The argument says
-- whether a reservation above the expression, with no barrier between,
-- already covers it.
type Placement = Bool -> GrinExpr

normalizeExpr :: Set FunctionName -> GrinExpr -> (Reservation, Placement)
normalizeExpr checked expression =
  case expression of
    GrinBind [] reservation@(GrinEnsureHeap _ _) body ->
      case staticReservationWords reservation of
        Just reservedWords ->
          let (bodyWords, body') = normalizeExpr checked body
           in (sequential (Reserve reservedWords) bodyWords, body')
        Nothing ->
          let (bodyWords, body') = normalizeExpr checked body
           in (NoReservation, const (GrinBind [] reservation (placeReservation bodyWords body')))
    GrinBind vars valueExpression body ->
      let (valueWords, valueExpression') = normalizeExpr checked valueExpression
          (bodyWords, body') = normalizeExpr checked body
       in if isReservationBarrier valueExpression
            then
              ( sequential valueWords (afterBarrier valueExpression bodyWords),
                \covered -> GrinBind vars (valueExpression' covered) (placeReservation bodyWords body')
              )
            else
              ( sequential valueWords bodyWords,
                \covered -> GrinBind vars (valueExpression' covered) (body' covered)
              )
    -- The WHNF test neither allocates nor collects, so one reservation above
    -- it can cover whichever branch runs.
    GrinIfWhnf value ready slow ->
      let (readyWords, ready') = normalizeExpr checked ready
          (slowWords, slow') = normalizeExpr checked slow
          requiredWords = alternatives [readyWords, slowWords]
       in ( requiredWords,
            \covered -> GrinIfWhnf value (placeBranch requiredWords covered readyWords ready') (placeBranch requiredWords covered slowWords slow')
          )
    GrinCase scrutinee binder alts ->
      let normalized = map (normalizeAlternative checked) alts
          -- A match failure allocates nothing and does not return.
          requiredWords = alternatives [branchWords | (branchWords, (alt, _)) <- normalized, not (isMatchFailure (grinAltRhs alt))]
       in ( requiredWords,
            \covered ->
              GrinCase
                scrutinee
                binder
                [ alt {grinAltRhs = placeBranch requiredWords covered branchWords rhs}
                | (branchWords, (alt, rhs)) <- normalized
                ]
          )
    GrinStoreRec bindings body ->
      let (bodyWords, body') = normalizeExpr checked body
       in (bodyWords, GrinStoreRec bindings . body')
    GrinStoreRecUnchecked bindings body ->
      let (bodyWords, body') = normalizeExpr checked body
       in (bodyWords, GrinStoreRecUnchecked bindings . body')
    GrinCall _ name _ | name `Set.notMember` checked -> (LoopCall, const expression)
    GrinCpsApply {} -> (LoopCall, const expression)
    GrinCpsPrimitiveCall {} -> (LoopCall, const expression)
    _ -> (NoReservation, const expression)

normalizeAlternative :: Set FunctionName -> GrinAlt -> (Reservation, (GrinAlt, Placement))
normalizeAlternative checked alt =
  let (requiredWords, rhs) = normalizeExpr checked (grinAltRhs alt)
   in (requiredWords, (alt, rhs))

-- | Place a branch under branches with the given merged reservation. A
-- merged reservation of some words goes above the branches and covers
-- them. Otherwise a branch that needs a reservation of zero words gets it,
-- unless a reservation above covers it.
placeBranch :: Reservation -> Bool -> Reservation -> Placement -> GrinExpr
placeBranch merged covered branchWords branch
  | covered || isReserve merged = branch True
  | otherwise = placeReservation branchWords branch

-- | Put a reservation above an expression.
placeReservation :: Reservation -> Placement -> GrinExpr
placeReservation requiredWords body =
  case requiredWords of
    Reserve words' ->
      GrinBind
        []
        (GrinEnsureHeap (GrinLitValue (GrinLitInt WordRep words')) [])
        (body True)
    _ -> body False

staticReservationWords :: GrinExpr -> Maybe Integer
staticReservationWords expression =
  case expression of
    GrinEnsureHeap (GrinLitValue (GrinLitInt WordRep requiredWords)) []
      | requiredWords >= 0 -> Just requiredWords
    _ -> Nothing

-- | Whether an operation ends the reservation that reaches it. A primitive
-- that cannot allocate does not: the stores on either side of it share one
-- reservation.
isReservationBarrier :: GrinExpr -> Bool
isReservationBarrier expression =
  case expression of
    GrinEnsureHeap {} -> True
    GrinAllocate {} -> True
    -- A store safepoint can collect, and a collection resets the nursery,
    -- so a reservation does not reach across it.
    GrinSafepoint {} -> True
    GrinEval {} -> True
    GrinCpsEval {} -> True
    GrinCall {} -> True
    GrinPrimitiveCall _ name _ -> primitiveAllocates name || primitiveInitializes name
    GrinCpsPrimitiveCall {} -> True
    GrinApply {} -> True
    GrinForward -> False
    GrinCpsApply {} -> True
    GrinCpsRaise {} -> True
    GrinThrow {} -> True
    GrinCatch {} -> True
    GrinForeignCallExpr {} -> True
    _ -> False
