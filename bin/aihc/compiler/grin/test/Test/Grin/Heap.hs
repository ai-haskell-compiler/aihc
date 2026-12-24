{-# LANGUAGE OverloadedStrings #-}

-- | The shape of the heap reservations 'lowerGc' leaves behind.
--
-- A snapshot fixture reports the bytes a program took from the heap, which is
-- the same whether one reservation covers a group of stores or each store
-- reserves for itself. These tests assert the grouping itself, on the GC-GRIN
-- rather than at run time.
module Test.Grin.Heap (tests) where

import Aihc.Grin
import Data.Text (Text)
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
  testGroup
    "heap reservations"
    [ testCase "a case reserves once for its largest branch" $ do
        reservations <- entryReservations caseProgram
        assertEqual "reservations" [7] reservations,
      testCase "a branch that needs no heap runs no check" $ do
        reservations <- entryPathReservations (oneStoreProgram "constant (value%1 :: BoxedRep Lifted)")
        assertEqual "reservations of each path" [[2], []] reservations,
      testCase "a branch that continues a loop runs the check of the other branch" $ do
        reservations <- entryPathReservations (oneStoreProgram "call @(BoxedRep Lifted) $entry (count%2 :: IntRep) (value%1 :: BoxedRep Lifted)")
        -- The check is the only safepoint of the loop. Without it, a timer
        -- tick and an asynchronous exception cannot stop the thread.
        assertEqual "reservations of each path" [[2], [2]] reservations,
      testCase "stores between two barriers share one reservation" $ do
        reservations <- entryReservations straightLineProgram
        -- Two two-word nodes, reserved once rather than twice.
        assertEqual "reservations" [4] reservations,
      testCase "a call ends a reservation" $ do
        reservations <- allReservations acrossCallProgram
        -- The entry reserves the first node. The continuation frame of the
        -- call goes on the thread stack and adds zero words to that
        -- reservation. The store after the call reserves in that
        -- continuation instead, because the call itself can collect.
        assertEqual
          "reservations"
          [("$entry", [2]), ("$entry_cont", [2])]
          reservations,
      testCase "a primitive that cannot allocate keeps one reservation" $ do
        reservations <- entryReservations (betweenStoresProgram "+#" 2 "(2 :: IntRep) (2 :: IntRep)")
        -- The addition is one instruction and takes nothing from the heap,
        -- so both nodes stay under the reservation that reaches it.
        assertEqual "reservations" [4] reservations,
      testCase "stores before an eval keep one reservation above the test" $ do
        reservations <- allReservations beforeEvalProgram
        -- The WHNF test cannot collect, so the two-word box reserves once
        -- above the test. The continuation frame of the slow branch goes on
        -- the thread stack and adds zero words to that reservation. The
        -- continuation reserves its own pair after the eval.
        assertEqual
          "reservations"
          [("$entry", [2]), ("$entry_cont", [3])]
          reservations,
      testCase "a frame push without a store reserves zero words" $ do
        reservations <- allReservations frameOnlyProgram
        -- The push of the continuation frame can grow the stack, and the
        -- runtime charges a new stack chunk to the nursery. Thus the push
        -- keeps a reservation of zero words, which can collect.
        assertEqual
          "reservations"
          [("$entry", [0])]
          reservations,
      testCase "a primitive that allocates ends a reservation" $ do
        reservations <- entryReservations (betweenStoresProgram "newMutVar#" 1 "(0 :: IntRep)")
        -- The first reservation has two slots for the node and three for
        -- the mutable reference. The second store needs a separate reservation.
        assertEqual "reservations" [5, 2] reservations,
      -- newTVar# and newMutVar# both make the reference with
      -- aihc_mutvar_new, so both need the three slots of that reference.
      -- Without the reservation the runtime allocates from a nursery that
      -- can be full, and it stops with "unchecked allocation exceeded
      -- reserved heap".
      testCase "a transaction variable reserves its three slots" $ do
        reservations <- entryReservations (betweenStoresProgram "newTVar#" 1 "(0 :: IntRep)")
        assertEqual "reservations" [5, 2] reservations
    ]

-- | The words of every reservation of the entry function, in the order the
-- lowering left them.
entryReservations :: Text -> IO [Integer]
entryReservations = fmap reservationWords . entryBody

-- | The words of the reservations on each path through the entry function.
entryPathReservations :: Text -> IO [[Integer]]
entryPathReservations = fmap paths . entryBody
  where
    paths expression =
      case expression of
        GrinBind _ value body -> (<>) <$> paths value <*> paths body
        GrinCase _ _ alternatives -> concatMap (paths . grinAltRhs) alternatives
        _ -> [reservationWords expression]

-- | The body of the entry function after the GC lowering.
entryBody :: Text -> IO GrinExpr
entryBody source = do
  program <- either (assertFailure . renderParseError) pure (parseProgram source)
  cps <- either (assertFailure . show) pure (toCpsGrin program)
  let functions = grinFunctions (gcGrinProgram (lowerGc cps))
  case [function | function <- functions, grinFunctionName function == FunctionName "$entry"] of
    [function] -> pure (grinFunctionBody function)
    _ -> assertFailure "the program has no single entry function"

-- | The reservations of every function that has one, by name.
allReservations :: Text -> IO [(Text, [Integer])]
allReservations source = do
  program <- either (assertFailure . renderParseError) pure (parseProgram source)
  cps <- either (assertFailure . show) pure (toCpsGrin program)
  pure
    [ (unFunctionName (grinFunctionName function), reservations)
    | function <- grinFunctions (gcGrinProgram (lowerGc cps)),
      let reservations = reservationWords (grinFunctionBody function),
      not (null reservations)
    ]

reservationWords :: GrinExpr -> [Integer]
reservationWords expression =
  case expression of
    GrinBind _ (GrinEnsureHeap (GrinLitValue (GrinLitInt _ requiredWords)) _) body ->
      requiredWords : reservationWords body
    GrinBind _ value body -> reservationWords value <> reservationWords body
    GrinStoreRec _ body -> reservationWords body
    GrinStoreRecUnchecked _ body -> reservationWords body
    GrinCase _ _ alternatives -> concatMap (reservationWords . grinAltRhs) alternatives
    GrinIfWhnf _ ready slow -> reservationWords ready <> reservationWords slow
    GrinEnsureHeap (GrinLitValue (GrinLitInt _ requiredWords)) _ -> [requiredWords]
    _ -> []

-- | Two branches of different widths. The reservation is hoisted above the
-- case and covers the larger one, so neither branch reserves for itself.
caseProgram :: Text
caseProgram =
  T.unlines
    [ "constructor Small/4 [IntRep, IntRep, IntRep, IntRep]",
      "constructor Large/6 [IntRep, IntRep, IntRep, IntRep, IntRep, IntRep]",
      "",
      "$entry -> BoxedRep Lifted =",
      "  case (1 :: IntRep) as choice%1 :: IntRep of",
      "    0 ->",
      "      store (CSmall (1 :: IntRep) (2 :: IntRep) (3 :: IntRep) (4 :: IntRep))",
      "    _ ->",
      "      store (CLarge (1 :: IntRep) (2 :: IntRep) (3 :: IntRep) (4 :: IntRep) (5 :: IntRep) (6 :: IntRep))"
    ]

-- | Two branches. The first one stores a node of two words, and the second
-- one is the given expression.
oneStoreProgram :: Text -> Text
oneStoreProgram other =
  T.unlines
    [ "constructor Box/1 [IntRep]",
      "",
      "$entry (count%2 :: IntRep) (value%1 :: BoxedRep Lifted) -> BoxedRep Lifted =",
      "  case (count%2 :: IntRep) as choice%3 :: IntRep of",
      "    0 ->",
      "      store (CBox (1 :: IntRep))",
      "    _ ->",
      "      " <> other
    ]

-- | Two stores with nothing between them that can collect: one reservation
-- covers both objects.
straightLineProgram :: Text
straightLineProgram =
  T.unlines
    [ "constructor Box/1 [IntRep]",
      "constructor Link/1 [BoxedRep Lifted]",
      "",
      "$entry -> BoxedRep Lifted =",
      "  (inner%1 :: BoxedRep Lifted) <- store (CBox (1 :: IntRep))",
      "  store (CLink (inner%1 :: BoxedRep Lifted))"
    ]

-- | Two stores with one call of the named primitive between them. Whether
-- the primitive allocates decides whether the two stores share one
-- reservation.
betweenStoresProgram :: Text -> Int -> Text -> Text
betweenStoresProgram primitive arity arguments =
  T.unlines
    [ "constructor Box/1 [IntRep]",
      "constructor Link/1 [BoxedRep Lifted]",
      "",
      "primitive " <> primitive <> " :: IntRep/" <> T.pack (show arity),
      "",
      "$entry -> BoxedRep Lifted =",
      "  (first%1 :: BoxedRep Lifted) <- store (CBox (1 :: IntRep))",
      "  (made%2 :: IntRep) <- primitive-call @IntRep " <> primitive <> " " <> arguments,
      "  store (CLink (first%1 :: BoxedRep Lifted))"
    ]

-- | A store, a non-tail eval, and a store of the result. The eval splits
-- into a WHNF test with a direct call and a slow branch that allocates a
-- continuation frame; the first store and that frame share one reservation.
beforeEvalProgram :: Text
beforeEvalProgram =
  T.unlines
    [ "constructor Box/1 [IntRep]",
      "constructor Pair/2 [BoxedRep Lifted, BoxedRep Lifted]",
      "",
      "$entry (value :: BoxedRep Lifted) -> BoxedRep Lifted =",
      "  (box%1 :: BoxedRep Lifted) <- store (CBox (1 :: IntRep))",
      "  (ready%2 :: BoxedRep Lifted) <- eval @(BoxedRep Lifted) (value :: BoxedRep Lifted)",
      "  store (CPair (box%1 :: BoxedRep Lifted) (ready%2 :: BoxedRep Lifted))"
    ]

-- | A call that is not in tail position and no store. Only the continuation
-- frame of the call goes into the entry.
frameOnlyProgram :: Text
frameOnlyProgram =
  T.unlines
    [ "primitive +# :: IntRep/2",
      "",
      "$other -> IntRep =",
      "  constant (7 :: IntRep)",
      "",
      "$entry -> IntRep =",
      "  (value%1 :: IntRep) <- call @IntRep $other",
      "  primitive-call @IntRep +# (value%1 :: IntRep) (1 :: IntRep)"
    ]

-- | A call between the two stores can collect, so it separates them into two
-- reservations.
acrossCallProgram :: Text
acrossCallProgram =
  T.unlines
    [ "constructor Box/1 [IntRep]",
      "constructor Link/1 [BoxedRep Lifted]",
      "",
      "$other -> IntRep =",
      "  constant (7 :: IntRep)",
      "",
      "$entry -> BoxedRep Lifted =",
      "  (first%1 :: BoxedRep Lifted) <- store (CBox (1 :: IntRep))",
      "  (value%2 :: IntRep) <- call @IntRep $other",
      "  store (CLink (first%1 :: BoxedRep Lifted))"
    ]
