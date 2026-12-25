-- | The standard error of a child process that runs for a long time.
--
-- A child process that inherits the standard error of aihc writes directly
-- to the terminal. Such a write goes below the live progress frame, and the
-- next frame then does not replace all of the old frame. Thus, a child gets
-- a pipe, and aihc gives each line to its own output.
module Aihc.Native.ChildOutput
  ( forwardLines,
  )
where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, readMVar)
import Control.Exception (IOException, finally, try)
import Control.Monad (void)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import System.IO (Handle, hClose)
import System.Timeout (timeout)

-- | Read the handle in a new thread, and give each line to the function.
-- The thread closes the handle at the end of the input.
--
-- The result is an action to run after the child stops. It waits until the
-- function has all the lines. A process that the child started can keep the
-- pipe open, so the action waits for one second at most.
forwardLines :: (String -> IO ()) -> Handle -> IO (IO ())
forwardLines write handle = do
  finished <- newEmptyMVar
  void (forkIO (void (try loop :: IO (Either IOException ())) `finally` (hClose handle `finally` putMVar finished ())))
  pure (void (timeout 1000000 (readMVar finished)))
  where
    loop = go BS.empty
    -- The bytes that came last and do not have a line break.
    go rest = do
      bytes <- BS.hGetSome handle 4096
      if BS.null bytes
        then if BS.null rest then pure () else writeLine rest
        else complete (rest <> bytes)
    complete bytes =
      case BS8.elemIndex '\n' bytes of
        Just index -> writeLine (BS.take index bytes) >> complete (BS.drop (index + 1) bytes)
        Nothing -> go bytes
    writeLine = write . T.unpack . TE.decodeUtf8With lenientDecode
