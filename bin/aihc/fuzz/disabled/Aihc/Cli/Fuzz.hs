-- |
-- Module      : Aihc.Cli.Fuzz
-- Description : The fuzz command of a build with the Cabal flag -fuzz
--
-- The Cabal flag @fuzz@ selects this module or the one under
-- @fuzz/enabled@. Both have the same interface. This build does not depend
-- on the @fuzz@ library, so it has no fuzzer. The command line is the same,
-- and the command fails with a message.
module Aihc.Cli.Fuzz
  ( runFuzz,
  )
where

import Aihc.Cli.Install (ModuleCompileConfig)
import Aihc.Cli.Options (FuzzOptions)

-- | No fuzzer: the command fails before it builds the executable.
runFuzz :: (ModuleCompileConfig -> ModuleCompileConfig) -> FuzzOptions -> IO ()
runFuzz _ _ =
  ioError (userError "This aihc has no fuzzer, because the Cabal flag fuzz was off in its build. To use aihc fuzz, build aihc with the flag +fuzz.")
