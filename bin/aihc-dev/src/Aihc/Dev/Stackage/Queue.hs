-- | Build many packages at once, with one store.
--
-- Each build also builds the packages below its package that the store does
-- not have. Two builds that need the same new package would compile it two
-- times. Thus a build claims the packages that it can compile, and a build
-- that needs a claimed package waits.
module Aihc.Dev.Stackage.Queue
  ( runBuilds,
  )
where

import Control.Concurrent.Async (forConcurrently_)
import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVar, retry, writeTVar)
import Data.Set (Set)
import Data.Set qualified as Set

data Queue name item = Queue
  { -- | The packages that a complete build left in the store.
    queueBuilt :: !(Set name),
    -- | The packages that the current builds can compile.
    queueClaimed :: !(Set name),
    queueWaiting :: ![(Set name, item)]
  }

-- | Run a build for each item, and at most the given number at once. Each
-- item has the packages that its build needs. The items start in the order
-- of the list, but an item that waits for a claimed package does not stop
-- the items after it. The result of a build is whether it was successful.
runBuilds :: (Ord name) => Int -> [(Set name, item)] -> (item -> IO Bool) -> IO ()
runBuilds limit items build = do
  state <- newTVarIO (Queue Set.empty Set.empty items)
  let worker = do
        next <- atomically $ do
          queue <- readTVar state
          case startNext queue of
            Just (claims, item, rest) -> Just (claims, item) <$ writeTVar state rest
            -- An item waits only for a claim, and the build with the claim
            -- changes the queue when it ends.
            Nothing | null (queueWaiting queue) -> pure Nothing
            Nothing -> retry
        case next of
          Nothing -> pure ()
          Just (claims, item) -> do
            successful <- build item
            atomically (modifyTVar' state (endBuild successful claims))
            worker
  forConcurrently_ [1 .. max 1 limit] (const worker)

-- | The first item that needs no claimed package, with its claims.
startNext :: (Ord name) => Queue name item -> Maybe (Set name, item, Queue name item)
startNext queue =
  case break (Set.disjoint (queueClaimed queue) . claimsOf) (queueWaiting queue) of
    (before, first@(_, item) : after) ->
      let claims = claimsOf first
       in Just (claims, item, queue {queueClaimed = queueClaimed queue <> claims, queueWaiting = before <> after})
    (_, []) -> Nothing
  where
    claimsOf (needs, _) = needs Set.\\ queueBuilt queue

-- | A build that failed does not tell which packages it compiled. Thus its
-- claims go to the next build that needs them.
endBuild :: (Ord name) => Bool -> Set name -> Queue name item -> Queue name item
endBuild successful claims queue =
  queue
    { queueBuilt = if successful then queueBuilt queue <> claims else queueBuilt queue,
      queueClaimed = queueClaimed queue Set.\\ claims
    }
