module Test.Ticky (tickyTests) where

import Aihc.Dev.Ticky
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)

tickyTests :: TestTree
tickyTests =
  testGroup
    "ticky-diff"
    [ -- Defect: a change of the creation numbers shows a function as
      -- removed in one report and as added in the other.
      testCase "renumbered functions join by the name without creation numbers" $ do
        let diff =
              tickyDiff
                defaultDiffOptions
                (report [("p:M:$f_cont_2", 10), ("p:M:$f_cont_3", 5), ("p:M:f$float$4", 3), ("p:M:$$ss$fShowT$cshowList29017_cont", 2)])
                (report [("p:M:$f_cont_3", 10), ("p:M:$f_cont_4", 7), ("p:M:f$float$5", 3), ("p:M:$$ss$fShowT$cshowList29019_cont", 2)])
        assertEqual
          "matched"
          [ DiffRow "p:M:$f_cont" MatchKey (Side 2 15) (Side 2 17),
            DiffRow "p:M:$$ss$fShowT$cshowList_cont" MatchKey (Side 1 2) (Side 1 2),
            DiffRow "p:M:f$float$" MatchKey (Side 1 3) (Side 1 3)
          ]
          (diffMatched diff)
        assertEqual "unmatched" ([], []) (diffOnlyBefore diff, diffOnlyAfter diff),
      -- Defect: the key removes the origin digest of a copy of a value of
      -- another module, and so adds up the copies of two modules.
      testCase "the key keeps the origin digest and the representation codes" $
        assertEqual
          "keys"
          ["p:M:$sf$x1234_cont", "p:M:$sf$x5678_cont", "p:M:$f$i32_i8$p"]
          (map stableKey ["p:M:$sf$x1234_cont_2", "p:M:$sf$x5678_cont_2", "p:M:$f$i32_i8$p"]),
      -- Defect: in the text output, a count wider than its column touches
      -- the count of the next column.
      testCase "the text columns keep wide counts apart" $
        assertEqual
          "total line"
          ["10,904,568,503", "10,638,217,602", "-266,350,901", "-2.4%", "100.0%", "total"]
          ( T.words
              ( last
                  ( T.lines
                      (renderDiffText Nothing False (tickyDiff defaultDiffOptions (report [("p:M:$f", 10904568503)]) (report [("p:M:$f", 10638217602)])))
                  )
              )
          )
    ]

report :: [(Text, Integer)] -> TickyReport
report counts = TickyReport 1 [TickyFunction name (Map.singleton "entries" count) | (name, count) <- counts]
