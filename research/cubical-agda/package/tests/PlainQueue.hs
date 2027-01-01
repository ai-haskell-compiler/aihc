-- | The same queue in Haskell, without proofs.
module PlainQueue (Queue, empty, enqueue, dequeue, toList) where

data Queue a = Pair [a] [a]

empty :: Queue a
empty = Pair [] []

enqueue :: a -> Queue a -> Queue a
enqueue x (Pair front back) = Pair front (x : back)

dequeue :: Queue a -> Maybe (a, Queue a)
dequeue (Pair (x : front) back) = Just (x, Pair front back)
dequeue (Pair [] back) = uncons (reverse back)

uncons :: [a] -> Maybe (a, Queue a)
uncons [] = Nothing
uncons (x : front) = Just (x, Pair front [])

toList :: Queue a -> [a]
toList (Pair front back) = front ++ reverse back
