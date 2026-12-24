-- |
-- Module      : Aihc.Cli.SecondTry
-- Description : One more try for a request of the build cache
--
-- A server can have a short fault, such as one answer 503 or a closed
-- connection. The build cache does not use a remote store again after a
-- fault. Thus a request that has such a fault is made one more time.
module Aihc.Cli.SecondTry
  ( Outcome (..),
    RequestFailure (..),
    SecondTries (..),
    newSecondTries,
    withSecondTry,
    secondTryLimit,
    requestOutcome,
  )
where

import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef)

-- | The result of one try.
data Outcome
  = -- | The try gave an answer.
    Answered
  | -- | The try had a fault that a second try can correct.
    FaultCanPass
  | -- | The try had a fault that a second try does not correct, or a second
    -- try can take too long.
    FaultStays
  deriving (Eq, Show)

-- | A request that got no answer.
data RequestFailure = RequestFailure
  { -- | The reason, without a header and without the URL.
    requestFailureReason :: !String,
    requestFailureCanPass :: !Bool
  }

-- | The counts of the second tries. All workers use the same counts.
data SecondTries = SecondTries
  { -- | The number of second tries that are still permitted.
    secondTriesLeft :: !(IORef Int),
    -- | The number of second tries that gave an answer.
    secondTriesAnswered :: !(IORef Int)
  }

-- | The most second tries for one build cache. A server that has more
-- faults must not make the build slow.
secondTryLimit :: Int
secondTryLimit = 20

-- | New counts with a limit for the number of second tries.
newSecondTries :: Int -> IO SecondTries
newSecondTries limit = SecondTries <$> newIORef limit <*> newIORef 0

-- | Do an action. If it has a fault that can pass, wait and do the action
-- one more time. The result is then the result of the second try. After
-- the last permitted second try, the result is the result of the first try.
withSecondTry :: SecondTries -> IO () -> (a -> Outcome) -> IO a -> IO a
withSecondTry tries wait outcome action = do
  first <- action
  permitted <-
    if outcome first == FaultCanPass
      then atomicModifyIORef' (secondTriesLeft tries) (\left -> if left > 0 then (left - 1, True) else (left, False))
      else pure False
  if not permitted
    then pure first
    else do
      wait
      second <- action
      when (outcome second == Answered) $
        atomicModifyIORef' (secondTriesAnswered tries) (\count -> (count + 1, ()))
      pure second

-- | The outcome of an HTTP request. The status 404 is an answer, because it
-- says that the store does not have the object.
requestOutcome :: Either RequestFailure (Int, a) -> Outcome
requestOutcome result = case result of
  Left failure
    | requestFailureCanPass failure -> FaultCanPass
    | otherwise -> FaultStays
  Right (status, _)
    | status >= 500 || status == 408 || status == 429 -> FaultCanPass
    | status >= 200 && status < 300 || status == 404 -> Answered
    | otherwise -> FaultStays
