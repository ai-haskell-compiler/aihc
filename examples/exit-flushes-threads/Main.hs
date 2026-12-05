module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.Chan (newChan, readChan, writeChan)
import Control.Monad (forever)
import System.Exit (ExitCode (..), exitWith)

-- A forked thread writes the log, as the logger of Hakyll does. The main
-- thread sends three lines and then exits at once. The shutdown of GHC
-- flushes the standard handles in a new thread, which runs after the
-- runnable threads. Thus the logger writes all the lines before the exit.

main :: IO ()
main = do
  channel <- newChan
  _ <- forkIO (forever (readChan channel >>= putStrLn))
  mapM_ (writeChan channel) ["one", "two", "three"]
  exitWith (ExitFailure 2)
