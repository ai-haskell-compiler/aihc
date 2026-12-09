-- | Two threads change the environment at the same time. Each 'setEnv' must
-- be atomic. Otherwise a thread can write a copy of the environment that
-- does not have the variable that the other thread set.
module EnvironmentRaceChecks (environmentRaceChecks) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Monad (forM_)
import System.Environment (getEnvironment, setEnv, unsetEnv)

variableCount :: Int
variableCount = 40

prefixes :: [String]
prefixes = ["AIHC_RACE_A_", "AIHC_RACE_B_"]

names :: String -> [String]
names prefix = [prefix ++ show index | index <- [1 .. variableCount]]

-- | True when each variable that a thread set is in the environment.
environmentRaceChecks :: IO Bool
environmentRaceChecks = do
  done <- newEmptyMVar
  forM_ prefixes $ \prefix ->
    forkIO (mapM_ (\name -> setEnv name "set") (names prefix) >> putMVar done ())
  mapM_ (const (takeMVar done)) prefixes
  environment <- getEnvironment
  mapM_ unsetEnv (concatMap names prefixes)
  pure (all (\name -> lookup name environment == Just "set") (concatMap names prefixes))
