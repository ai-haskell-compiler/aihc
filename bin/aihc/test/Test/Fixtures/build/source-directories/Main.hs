module Main where

import BlackholeChecks (blackholeChecks)
import EnvironmentBlankChecks (environmentBlankChecks)
import FamilyBindChecks (familyBindChecks)
import FileInputChecks (fileInputChecks)
import FrozenChecks (frozenChecks)
import KindOrderChecks (kindOrderChecks)
import PrimitiveChecks (primitiveChecks)
import ReadyChecks (readyChecks)
import RecordUpdateChecks (recordUpdateChecks)
import ResponseFileChecks (responseFileChecks)
import SafeCallChecks (safeCallChecks)
import STMChecks (stmChecks)
import UnpackChecks (unpackChecks)
import SumChecks (sumChecks)
import Message
import System.Environment (getArgs)
import System.IO ()

main :: IO ()
main = do
  responses <- responseFileChecks
  if responses then pure () else error "response file check failed"
  files <- fileInputChecks
  if files then pure () else error "file input check failed"
  environment <- environmentBlankChecks
  if environment then pure () else error "blank environment check failed"
  ready <- readyChecks
  if ready then pure () else error "input ready check failed"
  safeCalls <- safeCallChecks
  if safeCalls then pure () else error "safe call check failed"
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
