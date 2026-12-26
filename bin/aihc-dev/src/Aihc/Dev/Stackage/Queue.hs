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
  { -- | The packages that are in the store.
    queueStored :: !(Set name),
    -- | The packages that the current builds can compile. Some of them can be
    -- in the store now. A build that starts does not look for these.
    queueClaimed :: !(Set name),
    queueWaiting :: ![(Set name, item)]
  }

-- | Run a build for each item, and at most the given number at once. Each
-- item has the packages that its build needs. The items start in the order
-- of the list, but an item that waits for a claimed package does not stop
-- the items after it.
--
-- A build gets an action that tells which packages are in the store. It
-- can use the action many times. Then other builds do not wait for these
-- packages.
runBuilds :: (Ord name) => Int -> [(Set name, item)] -> ((Set name -> IO ()) -> item -> IO ()) -> IO ()
runBuilds limit items build = do
  state <- newTVarIO (Queue Set.empty Set.empty items)
  let stored names = atomically (modifyTVar' state (\queue -> queue {queueStored = queueStored queue <> names}))
      worker = do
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
            build stored item
            atomically (modifyTVar' state (endBuild claims))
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
    claimsOf (needs, _) = needs Set.\\ queueStored queue

-- | A build ended, and the packages that it did not store go to the next
-- build that needs them. A package that the build stored is not in the
-- claims of a different build, because no build claims a stored package.
endBuild :: (Ord name) => Set name -> Queue name item -> Queue name item
endBuild claims queue = queue {queueClaimed = queueClaimed queue Set.\\ claims}
