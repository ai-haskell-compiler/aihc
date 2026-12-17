module Main (main) where

import Aihc.Testing.RuntimeArchive (releaseCachedRuntimeArchives)
import Control.Exception (finally)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.Exit (exitSuccess)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Aihc.Spec qualified as Aihc
import Test.Amd64.Spec qualified as Amd64
import Test.Arm64.Spec qualified as Arm64
import Test.Fc.Scale (runScaleChildIfAsked)
import Test.Fc.Spec qualified as Fc
import Test.Grin.Spec qualified as Grin
import Test.Lir.Spec qualified as Lir
import Test.Llvm.Spec qualified as Llvm
import Test.Native.Spec qualified as Native
import Test.Tasty (defaultMain, testGroup)
import Test.Th.Spec qualified as Th
import Test.Wasm.Spec qualified as Wasm

main :: IO ()
main = withSystemTempDirectory "aihc-test-config" $ \configDirectory -> do
  isolateCacheSettings configDirectory
  root <- findTestRoot
  case root of
    Nothing -> do
      -- The tests read the core libraries and the fixtures of the
      -- repository. A source archive from Hackage does not have them.
      putStrLn "Cannot find the aihc repository checkout. The aihc spec tests are skipped."
      exitSuccess
    Just directory -> configureTestRoot directory
  -- A growth test of the optimizer runs this executable again to measure
  -- one module in a process of its own.
  runScaleChildIfAsked
  fc <- Fc.tests
  grin <- Grin.tests
  lir <- Lir.tests
  amd64 <- Amd64.tests
  arm64 <- Arm64.tests
  llvm <- Llvm.tests
  wasm <- Wasm.tests
  aihc <- Aihc.tests
  -- The runtime archives that links share outlive every individual test, so
  -- they are removed once the whole suite is done.
  defaultMain
    ( testGroup
        "aihc"
        [ testGroup "spec" [aihc],
          testGroup "fc-spec" [fc],
          testGroup "grin-spec" [grin],
          testGroup "lir-spec" [lir],
          testGroup "native-spec" [Native.tests],
          testGroup "amd64-spec" [amd64],
          testGroup "arm64-spec" [arm64],
          testGroup "llvm-spec" [llvm],
          testGroup "th-spec" [Th.tests],
          testGroup "wasm-spec" [wasm]
        ]
    )
    `finally` releaseCachedRuntimeArchives

-- | Find the root of the repository checkout. The variable AIHC_TEST_ROOT
-- sets the root. Without it, find the nearest directory above the current
-- directory that contains bin/aihc/aihc.cabal.
findTestRoot :: IO (Maybe FilePath)
findTestRoot = do
  configured <- lookupEnv "AIHC_TEST_ROOT"
  maybe (getCurrentDirectory >>= findRoot) (pure . Just) configured
  where
    findRoot directory = do
      exists <- doesFileExist (directory </> "bin" </> "aihc" </> "aihc.cabal")
      if exists
        then pure (Just directory)
        else do
          let parent = takeDirectory directory
          if parent == directory
            then pure Nothing
            else findRoot parent

-- | Make the builds and installs of the tests ignore the cache settings of
-- the user. Without this, a remote store in @~/.config/aihc/cache.toml@ can
-- give one install a package that another install builds, and the results
-- of the tests then change with the machine. The tests use the empty
-- configuration directory and do not read the variables of the cache.
-- A test that needs a cache gives its own settings.
isolateCacheSettings :: FilePath -> IO ()
isolateCacheSettings configDirectory = do
  setEnv "XDG_CONFIG_HOME" configDirectory
  mapM_
    unsetEnv
    [ "AIHC_CACHE",
      "AIHC_CACHE_DIR",
      "AIHC_CACHE_REMOTE",
      "AIHC_CACHE_PUBLIC_URL",
      "AIHC_CACHE_READONLY"
    ]

configureTestRoot :: FilePath -> IO ()
configureTestRoot root = do
  setDefault "AIHC_TEST_ROOT" root
  setDefault "AIHC_CORE_LIBS_ROOT" root
  setDefault "AIHC_BASE_SRC" (root </> "core-libs" </> "aihc-base")
  setDefault "AIHC_PRIM_SRC" (root </> "core-libs" </> "aihc-prim")
  setDefault "AIHC_EVAL_FIXTURES" (root </> "test" </> "Test" </> "Fixtures" </> "eval")
  where
    setDefault name value = do
      current <- lookupEnv name
      case current of
        Just _ -> pure ()
        Nothing -> setEnv name value
