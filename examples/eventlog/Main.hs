module Main (main) where

import Data.List (isInfixOf, isPrefixOf)
import Debug.Trace (flushEventLog, traceEventIO, traceMarkerIO)
import System.IO (IOMode (ReadMode), hGetContents, withBinaryFile)

-- The arguments give +RTS -l -olexample.eventlog. The runtime writes the
-- eventlog in the GHC format: the file starts with the header marker, and
-- the user events of Debug.Trace are in it after a flush.
main :: IO ()
main = do
  traceMarkerIO "eventlog example marker"
  traceEventIO "eventlog example message"
  flushEventLog
  withBinaryFile "example.eventlog" ReadMode $ \handle -> do
    contents <- hGetContents handle
    print ("hdrb" `isPrefixOf` contents)
    print ("eventlog example marker" `isInfixOf` contents)
    print ("eventlog example message" `isInfixOf` contents)
