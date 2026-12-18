{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

module Main (main) where

import Data.List (isInfixOf, isPrefixOf)
import Debug.Trace (flushEventLog)
import Foreign.C.Types (CBool (..))
import GHC.Exts (Int (..), traceBinaryEvent#, traceEvent#, traceMarker#)
import GHC.IO (IO (..))
import System.IO (IOMode (ReadMode), hGetContents, withBinaryFile)

-- The arguments give +RTS -l -olexample.eventlog. The primops of GHC.Exts
-- write user events to the eventlog, as the ghc-trace-events package does.
-- The runtime also has the GHC RTS function userTracingEnabled.
main :: IO ()
main = do
  print (userTracingEnabled /= 0)
  IO (\s -> (# traceMarker# "ghc-exts marker"# s, () #))
  IO (\s -> (# traceEvent# "ghc-exts message"# s, () #))
  IO (\s -> (# traceBinaryEvent# "ghc-exts binary and more"# 15# s, () #))
  flushEventLog
  withBinaryFile "example.eventlog" ReadMode $ \handle -> do
    contents <- hGetContents handle
    print ("hdrb" `isPrefixOf` contents)
    print ("ghc-exts marker" `isInfixOf` contents)
    print ("ghc-exts message" `isInfixOf` contents)
    print ("ghc-exts binary" `isInfixOf` contents)
    print ("ghc-exts binary and" `isInfixOf` contents)

foreign import ccall "userTracingEnabled" userTracingEnabled :: CBool
