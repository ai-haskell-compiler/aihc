-- | A lock file that several processes share.
module Aihc.Hackage.FileLock
  ( withFileLock,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket_, finally, tryJust)
import GHC.IO.Handle.Lock qualified as HandleLock
import System.IO (IOMode (ReadWriteMode), hClose, openFile)
import System.IO.Error (isAlreadyInUseError)

-- | Run an action while this process holds the lock file. Another process
-- that asks for the same lock waits until the action ends.
--
-- A different thread of this process can also hold the lock, for example
-- in a nested build of a splice. GHC then refuses to open the file, and
-- does not wait. Thus, the function tries to open the file again after a
-- short time, until the other thread closes it.
withFileLock :: FilePath -> IO a -> IO a
withFileLock path action = do
  opened <- tryJust (\failure -> if isAlreadyInUseError failure then Just () else Nothing) (openFile path ReadWriteMode)
  case opened of
    Left () -> threadDelay 100000 >> withFileLock path action
    Right handle ->
      (`finally` hClose handle) $
        bracket_ (HandleLock.hLock handle HandleLock.ExclusiveLock) (HandleLock.hUnlock handle) action
