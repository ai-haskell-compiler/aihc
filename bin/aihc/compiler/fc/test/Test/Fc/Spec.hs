module Test.Fc.Spec (tests) where

import Test.Fc.Fold (fcFoldTests)
import Test.Fc.Properties (fcPropertyTests)
import Test.Fc.Scale (fcScaleTests)
import Test.Fc.Suite (fcFixtureTests, fcGoldenTests, fcInterfaceTests, fcLintTests, fcPruneTests)
import Test.Tasty (TestTree, testGroup)

tests :: IO TestTree
tests = do
  fc <- fcFixtureTests
  fcLint <- fcLintTests
  fcGolden <- fcGoldenTests
  pure (testGroup "aihc-fc" [fc, fcLint, fcGolden, fcInterfaceTests, fcPruneTests, fcPropertyTests, fcFoldTests, fcScaleTests])
