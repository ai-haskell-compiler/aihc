-- |
-- Module      : Aihc.Hackage.Fetch
-- Description : A Hackage source that queries Hackage and downloads releases
module Aihc.Hackage.Fetch
  ( newHackageSource,
    newOfflineHackageSource,
    hackageSourceFor,
  )
where

import Aihc.Hackage.Cache (HackageCache (..))
import Aihc.Hackage.Download (DownloadOptions (..), archiveDigestWithOptions, defaultDownloadOptions, downloadPackageWithOptions)
import Aihc.Hackage.Query (HackageQueries, QueryOptions (..), QueryVersion (..), defaultQueryOptions, newHackageQueries, queriesCache, queryCabalFile, queryClient, queryPackageVersions, queryShowMessage)
import Aihc.Hackage.Source (HackageRelease (..), HackageSource (..))
import Data.Time.Clock.POSIX (getPOSIXTime)

-- | Query Hackage with the default options and the cache, and show the
-- progress messages and the warnings with the function. Nothing is asked
-- until the planner has a question, so a plan without Hackage packages
-- makes no request.
newHackageSource :: HackageCache -> (String -> IO ()) -> IO HackageSource
newHackageSource cache message = do
  queries <- newHackageQueries (defaultQueryOptions cache) {queryMessage = message}
  -- The planner downloads releases from more than one thread. The handle
  -- shows one message at a time, so the downloads show theirs through it.
  pure (hackageSourceWith (defaultDownloadOptions (queryClient queries) cache) {downloadMessage = queryShowMessage queries} queries)

-- | Answer from the cache only, and show the warnings with the function.
-- A cached answer of any age is used, and a release is taken only from the
-- download cache. A question that the cache cannot answer is an error.
newOfflineHackageSource :: HackageCache -> (String -> IO ()) -> IO HackageSource
newOfflineHackageSource cache message = do
  queries <- newHackageQueries (defaultQueryOptions cache) {queryMessage = message, queryAllowNetwork = False}
  pure (hackageSourceWith (defaultDownloadOptions (queryClient queries) cache) {downloadMessage = queryShowMessage queries, downloadAllowNetwork = False} queries)

-- | Answer the questions of the planner with queries. The releases are
-- downloaded into the cache of the queries.
hackageSourceFor :: HackageQueries -> HackageSource
hackageSourceFor queries = hackageSourceWith (defaultDownloadOptions (queryClient queries) (queriesCache queries)) queries

hackageSourceWith :: DownloadOptions -> HackageQueries -> HackageSource
hackageSourceWith downloadOptions queries =
  HackageSource
    { hackageReleases = fmap (fmap (map release)) . queryPackageVersions queries,
      hackageCabalFile = queryCabalFile queries,
      -- The answers are as new as the moment they were asked for, since
      -- each one is fetched or revalidated as the plan needs it.
      hackageIndexState = round <$> getPOSIXTime,
      hackageDownload = downloadPackageWithOptions downloadOptions,
      hackageArchiveDigest = archiveDigestWithOptions downloadOptions,
      hackagePatchedRoot = hackagePatchedDir (downloadCache downloadOptions),
      hackageMessage = downloadMessage downloadOptions
    }
  where
    release version =
      HackageRelease
        { hackageReleaseVersion = queryVersionVersion version,
          hackageReleaseDeprecated = queryVersionDeprecated version
        }
