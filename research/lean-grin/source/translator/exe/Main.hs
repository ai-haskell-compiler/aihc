-- | Translate a part of a checked Haskell package to Lean 4.
--
-- Usage: @aihc-lean OUTPUT PACKAGE...@
--
-- The packages are in dependency order. The last one is the package to
-- translate. The type checker of AIHC checks each of them.
module Main (main) where

import Aihc.Dev.Frontend (FrontendOptions (..), runFrontend)
import Aihc.Tc.Syntax (Module)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Lean.Translate (Generated (..), translate)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, (<.>), (</>))

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    output : packages@(_ : _) -> run output packages
    _ -> die "Usage: aihc-lean OUTPUT PACKAGE..."

run :: FilePath -> [String] -> IO ()
run output packages = do
  checked <- newIORef ([] :: [Module])
  let options =
        FrontendOptions
          { frontendPackages = packages,
            frontendJobs = Nothing,
            frontendVerbose = False,
            frontendCorpus = Nothing,
            frontendResolveOnly = False,
            frontendIterations = 1,
            frontendSlowest = 0,
            frontendTarget = Nothing,
            frontendOnModule = \package modu ->
              if package == "aihc-grin-slice"
                then atomicModifyIORef' checked (\modules -> (modu : modules, ()))
                else pure ()
          }
  runFrontend options
  modules <- readIORef checked
  case translate modules of
    Left problems -> die (unlines ("The translation failed:" : map T.unpack problems))
    Right files -> mapM_ write files
  where
    write file = do
      let path = output </> map (\character -> if character == '.' then '/' else character) (T.unpack (generatedModule file)) <.> "lean"
      createDirectoryIfMissing True (takeDirectory path)
      TIO.writeFile path (generatedText file)
      putStrLn ("wrote " <> path)
