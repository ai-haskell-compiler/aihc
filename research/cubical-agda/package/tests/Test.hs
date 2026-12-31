-- | Property tests for the queue from Agda and for the queue in Haskell. The
-- specification is a list, as in the proofs.
module Main (main) where

import Control.Monad (unless)
import Data.Queue qualified as Agda
import PlainQueue qualified as Plain
import System.Exit (exitFailure)
import Test.QuickCheck
import Test.QuickCheck.Random (mkQCGen)

data Operation = Insert Int | Remove
  deriving (Show)

-- | Any sequence of operations, also with a 'Remove' for an empty queue.
instance Arbitrary Operation where
  arbitrary = oneof [Insert <$> arbitrary, pure Remove]
  shrink (Insert x) = Insert <$> shrink x
  shrink Remove = []

data Implementation q = Implementation
  { new :: q,
    insert :: Int -> q -> q,
    remove :: q -> Maybe (Int, q),
    contents :: q -> [Int]
  }

specification :: Implementation [Int]
specification = Implementation [] (\x xs -> xs ++ [x]) removeFirst id
  where
    removeFirst [] = Nothing
    removeFirst (x : xs) = Just (x, xs)

agda :: Implementation (Agda.Queue Int)
agda = Implementation Agda.empty Agda.enqueue Agda.dequeue Agda.toList

plain :: Implementation (Plain.Queue Int)
plain = Implementation Plain.empty Plain.enqueue Plain.dequeue Plain.toList

-- | The result of each 'Remove', and the contents after each operation.
run :: Implementation q -> [Operation] -> [(Maybe Int, [Int])]
run implementation = go (new implementation)
  where
    go _ [] = []
    go q (Insert x : rest) = step Nothing (insert implementation x q) rest
    go q (Remove : rest) = case remove implementation q of
      Nothing -> step Nothing q rest
      Just (x, q') -> step (Just x) q' rest
    step x q rest = (x, contents implementation q) : go q rest

sameAsSpecification :: Implementation q -> [Operation] -> Property
sameAsSpecification implementation operations =
  run implementation operations === run specification operations

main :: IO ()
main = do
  print (run agda [Insert 1, Insert 2, Remove, Insert 3, Remove, Remove, Remove])
  results <- mapM check [("Agda", property (sameAsSpecification agda)), ("Haskell", property (sameAsSpecification plain))]
  unless (and results) exitFailure
  where
    -- The seed is constant, thus each run has the same result.
    arguments = stdArgs {replay = Just (mkQCGen 5140, 0), maxSuccess = 1000, chatty = False}
    check (name, test) = do
      result <- quickCheckWithResult arguments test
      putStrLn (name ++ ": " ++ takeWhile (/= '\n') (output result))
      pure (isSuccess result)
