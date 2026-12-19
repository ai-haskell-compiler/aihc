-- |
-- Module      : Aihc.Cli.Hackage
-- Description : The Hackage source of a build with the Cabal flag -hackage
--
-- The Cabal flag @hackage@ selects this module or the one under
-- @hackage/enabled@. Both have the same interface. This build does not
-- depend on the @hackage-fetch@ library, so it has no network code.
module Aihc.Cli.Hackage
  ( defaultHackageSource,
    toolArchiveFetch,
  )
where

import Aihc.Hackage.Source (HackageSource)

-- | No Hackage source: a plan uses only local packages and core libraries.
-- This build never uses the network, so the first argument changes nothing.
defaultHackageSource :: Bool -> (String -> IO ()) -> IO (Maybe HackageSource)
defaultHackageSource _ _ = pure Nothing

-- | No download of a tool archive: this build has no network code.
toolArchiveFetch :: Maybe (String -> String -> FilePath -> IO ())
toolArchiveFetch = Nothing
