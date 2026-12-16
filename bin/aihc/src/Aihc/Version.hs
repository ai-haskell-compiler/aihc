-- | The version of the aihc package.
--
-- The version comes from the generated @Paths_aihc@ module. That module
-- also has the install prefix. A @NOINLINE@ binding keeps that module out
-- of the interface of this module. Thus, the prefix does not go into the
-- importers, and a change of the prefix does not compile them again.
module Aihc.Version
  ( aihcVersion,
  )
where

import Data.Version (showVersion)
import Paths_aihc qualified

-- | The dotted version of the package, as the @version@ field of
-- @aihc.cabal@ declares it, for example @0.3.7@.
aihcVersion :: String
aihcVersion = showVersion Paths_aihc.version
{-# NOINLINE aihcVersion #-}
