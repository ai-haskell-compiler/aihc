-- |
-- Module      : Aihc.Cli.Hackage
-- Description : The Hackage source of a build with the Cabal flag +hackage
--
-- The Cabal flag @hackage@ selects this module or the one under
-- @hackage/disabled@. Both have the same interface.
module Aihc.Cli.Hackage
  ( defaultHackageSource,
    toolArchiveFetch,
  )
where

import Aihc.Hackage.Cache (getHackageCache)
import Aihc.Hackage.Fetch (newHackageSource, newOfflineHackageSource)
import Aihc.Hackage.Source (HackageSource)
import Aihc.Hackage.ToolArchive (fetchToolArchive)

-- | Query Hackage for the packages a plan resolves and download the
-- releases it chooses. The function shows the progress messages and the
-- warnings. When the first argument is 'True', the source does not use the
-- network, and it answers from the cache only.
defaultHackageSource :: Bool -> (String -> IO ()) -> IO (Maybe HackageSource)
defaultHackageSource offline message = do
  cache <- getHackageCache
  Just <$> if offline then newOfflineHackageSource cache message else newHackageSource cache message

-- | Download the release archive of a tool: the URL, the SHA-256 digest of
-- the archive, and the directory of the unpacked tool. See
-- "Aihc.Hackage.ToolArchive".
toolArchiveFetch :: Maybe (String -> String -> FilePath -> IO ())
toolArchiveFetch = Just fetchToolArchive
