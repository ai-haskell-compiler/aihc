-- | A new directory for files that are not complete.
module Aihc.Hackage.Scratch
  ( withScratchDirectory,
  )
where

import Control.Exception (bracket, throwIO, try)
import System.Directory (createDirectory, removePathForcibly)
import System.FilePath (takeFileName, (</>))
import System.IO.Error (isAlreadyExistsError)

-- | Run an action with a new directory in the parent directory. The name
-- of the new directory starts with a dot and contains the given name. No
-- other process and no other thread uses the same directory. The directory
-- goes away when the action ends, also after an exception.
--
-- A process that is killed leaves its directory. Nothing reads such a
-- directory, and the next call uses a different name.
withScratchDirectory :: FilePath -> FilePath -> (FilePath -> IO a) -> IO a
withScratchDirectory parent name =
  bracket (newDirectory (0 :: Int)) removePathForcibly
  where
    newDirectory number = do
      let candidate = parent </> ("." <> takeFileName name <> ".partial-" <> show number)
      result <- try (createDirectory candidate)
      case result of
        Right () -> pure candidate
        Left err
          | isAlreadyExistsError err -> newDirectory (number + 1)
          | otherwise -> throwIO err
