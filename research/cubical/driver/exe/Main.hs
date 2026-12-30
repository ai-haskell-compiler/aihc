{-# LANGUAGE OverloadedStrings #-}

-- | Run GRIN files with the compiler of this checkout.
--
-- Usage: @aihc-cubical-driver interpret FILE...@
--        @aihc-cubical-driver build DIRECTORY FILE...@
--
-- The first form runs each program with the reference interpreter of GRIN. The
-- second form makes a native executable from each file. It writes them into the
-- directory, without the extension of the file. Both forms lint the program first.
module Main (main) where

import Aihc.Cli.Backend (compileGrinTo, compileLirTo, lowerTargetFor)
import Aihc.Grin
import Aihc.Grin.Interpret (ProgramStreams (..), interpretProgramIoBinding)
import Aihc.Lir.Lower (defaultModuleSettings, lowerEntry)
import Aihc.Native (backendCompiler, executableEntryName, hostNativeTarget)
import Aihc.Testing.RuntimeArchive (RuntimeBuild (..), buildRuntimeArchive)
import Control.Monad (forM_, unless, void)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeBaseName, (</>))
import System.IO (stderr, stdin, stdout)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    "interpret" : paths@(_ : _) -> mapM_ interpret paths
    "build" : directory : paths@(_ : _) -> build directory paths
    _ -> die "Usage: aihc-cubical-driver interpret FILE... | build DIRECTORY FILE..."

readProgram :: FilePath -> IO GrinProgram
readProgram path = do
  text <- TIO.readFile path
  program <- either (die . renderParseError) pure (parseProgram text)
  let errors = lintProgram program <> lintNodeArities program
  unless (null errors) $ die (path <> ": " <> unlines (map show errors))
  pure program

interpret :: FilePath -> IO ()
interpret path = do
  program <- readProgram path
  result <- interpretProgramIoBinding streams mainName program
  either (die . ((path <> ": ") <>) . show) (const (pure ())) result
  where
    streams = ProgramStreams {programStdin = stdin, programStdout = stdout, programStderr = stderr}

build :: FilePath -> [FilePath] -> IO ()
build output paths = do
  target <- maybe (die "aihc has no native target for this host.") pure hostNativeTarget
  (compiler, options) <- backendCompiler target
  withSystemTempDirectory "aihc-cubical" $ \directory -> do
    runtime <- buildRuntimeArchive target [] directory
    let entryObject = directory </> "entry.o"
        moduleObject = directory </> "module.o"
    entry <- either (die . show) pure (lowerEntry (lowerTargetFor target) False [])
    void (compileLirTo True target entry entryObject)
    forM_ paths $ \path -> do
      program <- readProgram path
      gc <- either (die . show) (pure . lowerGc) (toCpsGrin program {grinGlobals = map entryGlobal (grinGlobals program)})
      void (compileGrinTo True defaultModuleSettings target Nothing gc (directory </> "module.s") moduleObject)
      callProcess compiler (options <> [moduleObject, entryObject, runtimeBuildArchive runtime, "-lm", "-lpthread", "-o", output </> takeBaseName path])
  where
    -- The entry object starts the global with the name 'executableEntryName'.
    entryGlobal global
      | grinGlobalName global == mainName = global {grinGlobalName = executableEntryName}
      | otherwise = global

-- | The global that the checker makes for the complete program.
mainName :: Text
mainName = "$main"
