-- | The tests of @aihc fuzz@ without the Cabal flag @fuzz@: none.
module Test.Aihc.FuzzCommand (fuzzCommandTests) where

import Test.Aihc.SeedStore (SeedStore)
import Test.Tasty (TestTree)

fuzzCommandTests :: IO SeedStore -> [TestTree]
fuzzCommandTests _ = []
