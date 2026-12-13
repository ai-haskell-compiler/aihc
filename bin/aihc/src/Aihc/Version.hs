-- | The version of the aihc package.
--
-- The version comes from the generated @Paths_aihc@ module. As in
-- "Aihc.DataFiles", a @NOINLINE@ binding keeps that module out of this
-- module's interface, so the install prefix does not reach the importers.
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
