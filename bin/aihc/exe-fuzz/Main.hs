-- | The @aihc@ executable with the Cabal flag @fuzz@. It has the commands of
-- @exe/Main.hs@ and the @fuzz@ command.
module Main (main) where

import Aihc.Cli qualified as Cli
import Aihc.Cli.Fuzz (fuzzCommand)

main :: IO ()
main = Cli.mainWith fuzzCommand
