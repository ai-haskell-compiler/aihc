-- | A queue. Its code and its proofs are in @agda/Queue.agda@.
--
-- Agda writes the Haskell type of each function, and @aihc@ compares it with
-- the type here. The argument @()@ is the type argument of the Agda function.
module Data.Queue (Queue, empty, enqueue, dequeue, toList) where

import Data.Queue.Type (Queue)
import MAlonzo.Code.QQueue qualified as Agda

empty :: Queue a
empty = Agda.empty ()

enqueue :: a -> Queue a -> Queue a
enqueue = Agda.enqueue ()

dequeue :: Queue a -> Maybe (a, Queue a)
dequeue = Agda.dequeue ()

toList :: Queue a -> [a]
toList = Agda.toList ()
