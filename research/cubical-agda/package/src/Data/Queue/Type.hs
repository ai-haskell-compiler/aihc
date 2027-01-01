-- | The data type for the code from Agda. 'Data.Queue' does not export the
-- constructor, because many pairs are the same queue.
module Data.Queue.Type (Queue (..)) where

data Queue a = Pair [a] [a]
