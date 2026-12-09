module Main where

import BlackholeChecks (blackholeChecks)
import BlockingChecks (blockingChecks, isBlocking)
import EnvironmentBlankChecks (environmentBlankChecks)
import EnvironmentRaceChecks (environmentRaceChecks)
import FamilyBindChecks (familyBindChecks)
import FileInputChecks (fileInputChecks)
import FrozenChecks (frozenChecks)
import KindOrderChecks (kindOrderChecks)
import PrimitiveChecks (primitiveChecks)
import ReadyChecks (readyChecks)
import RecordUpdateChecks (recordUpdateChecks)
import ResponseFileChecks (responseFileChecks)
import STMChecks (stmChecks)
import SocketChecks (socketChecks)
import UnpackChecks (unpackChecks)
import SumChecks (sumChecks)
import Message
import System.Environment (getArgs)
import System.IO (hFlush, stdout)

main :: IO ()
main = do
  responses <- responseFileChecks
  if responses then pure () else error "response file check failed"
  files <- fileInputChecks
  if files then pure () else error "file input check failed"
  environment <- environmentBlankChecks
  if environment then pure () else error "blank environment check failed"
  environmentRace <- environmentRaceChecks
  if environmentRace then pure () else error "concurrent environment check failed"
  ready <- readyChecks
  if ready then pure () else error "input ready check failed"
  blocking <- blockingChecks
  if blocking then pure () else error "blocking descriptor check failed"
  sockets <- socketChecks
  if sockets then pure () else error "socket handle check failed"
  blackholes <- blackholeChecks
  transactions <- stmChecks
  if blackholes && primitiveChecks && transactions && frozenChecks && familyBindChecks && kindOrderChecks && sumChecks && recordUpdateChecks && unpackChecks then run else error "primitive check failed"

run :: IO ()
run = do
  arguments <- getArgs
  case arguments of
    [] -> putStrLn message
    [first, second] -> do
      putStrLn first
      putStrLn second
    _ -> putStrLn "unexpected arguments"
  -- The parent process shares stdout. A write must not change its mode.
  hFlush stdout
  shared <- isBlocking 1
  if shared then pure () else error "stdout is in non-blocking mode"
