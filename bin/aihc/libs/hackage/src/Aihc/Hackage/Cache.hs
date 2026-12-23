-- | The cache layout for downloaded Hackage packages and Hackage answers.
--
-- The cache directory is an explicit value. The executable reads the XDG
-- cache directory one time with 'getHackageCache'. A test gives a
-- temporary directory to 'hackageCacheUnder'. Thus no code changes the
-- environment of the process to move the cache.
module Aihc.Hackage.Cache
  ( HackageCache (..),
    hackageCacheUnder,
    getHackageCache,
  )
where

import System.Directory
  ( XdgDirectory (XdgCache),
    getXdgDirectory,
  )
import System.FilePath ((</>))

-- | The directories of the Hackage cache.
data HackageCache = HackageCache
  { -- | The unpacked releases, for example @~\/.cache\/aihc\/hackage@.
    hackageDownloadDir :: !FilePath,
    -- | The answers of the Hackage queries, for example
    -- @~\/.cache\/aihc\/hackage-query@.
    hackageQueryDir :: !FilePath,
    -- | The copies of the releases with the patches of aihc, for example
    -- @~\/.cache\/aihc\/hackage-patched@.
    hackagePatchedDir :: !FilePath
  }
  deriving (Eq, Show)

-- | The Hackage cache under a cache root, for example @~\/.cache\/aihc@.
hackageCacheUnder :: FilePath -> HackageCache
hackageCacheUnder root =
  HackageCache
    { hackageDownloadDir = root </> "hackage",
      hackageQueryDir = root </> "hackage-query",
      hackagePatchedDir = root </> "hackage-patched"
    }

-- | The Hackage cache under the XDG cache directory of aihc.
getHackageCache :: IO HackageCache
getHackageCache = hackageCacheUnder <$> getXdgDirectory XdgCache "aihc"
