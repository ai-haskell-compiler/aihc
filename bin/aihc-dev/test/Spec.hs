module Main (main) where

import Hedgehog (Property, property, success)
import Test.ExploreDocument (exploreDocumentTests)
import Test.Fuzz (fuzzTests)
import Test.Stackage (stackageTests)
import Test.Ticky (tickyTests)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.Hedgehog (testProperty)

main :: IO ()
main =
  defaultMain . testGroup "aihc-dev" $
    [ testProperty "Hedgehog options" prop_dummy,
      exploreDocumentTests,
      fuzzTests,
      stackageTests,
      tickyTests
    ]

prop_dummy :: Property
prop_dummy = property success
