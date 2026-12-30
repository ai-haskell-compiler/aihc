-- | The facts that the builds of one command share.
--
-- A command can make more than one plan and more than one compile config:
-- for each package of @aihc test all@, for a build tool, and for the image
-- of a splice engine. A command makes one value of this type and gives it
-- to each of them. Thus the command computes each fact one time.
module Aihc.Cli.CommandCaches
  ( CommandCaches (..),
    newCommandCaches,
  )
where

import Aihc.Cli.ArtifactCache (ToolchainIdentities, newToolchainIdentities)
import Aihc.PackagePlan (DescriptionCache, newDescriptionCache)

data CommandCaches = CommandCaches
  { cachedToolchains :: !ToolchainIdentities,
    cachedDescriptions :: !DescriptionCache
  }

newCommandCaches :: IO CommandCaches
newCommandCaches = CommandCaches <$> newToolchainIdentities <*> newDescriptionCache
