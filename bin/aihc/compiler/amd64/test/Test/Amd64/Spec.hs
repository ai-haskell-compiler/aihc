{-# LANGUAGE OverloadedStrings #-}

module Test.Amd64.Spec (tests) where

import Aihc.Amd64.Lir (compileLirObject, compileLirStatements)
import Aihc.Amd64.Text (renderAmd64Statements)
import Aihc.Cli.Backend (BackendOutput (..))
import Aihc.Lir.Lower (amd64PortableTarget, amd64Target)
import Aihc.Native (Amd64Level (..), NativeTarget (LinuxAmd64))
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Info (arch, os)
import Test.Lir.AsmSuite (AsmBackend (..))
import Test.Lir.AsmSuite qualified as AsmSuite
import Test.Lir.NativeSuite (NativeBackend (..))
import Test.Lir.NativeSuite qualified as NativeSuite
import Test.Native.ObjectFailure (failureFixtures)
import Test.Tasty (TestTree, testGroup)

tests :: IO TestTree
tests = do
  native <- nativeTests
  assembly <- assemblyTests
  failures <- failureFixtures (LinuxAmd64 Amd64Modern)
  portable <- portableTests
  pure (testGroup "amd64" [native, assembly, failures, portable])

assemblyTests :: IO TestTree
assemblyTests =
  AsmSuite.tests
    AsmBackend
      { asmBackendName = "aihc-amd64",
        asmBackendExtension = ".amd64.s",
        asmBackendRender = either (Left . show) (Right . renderAmd64Statements) . compileLirStatements Amd64Modern
      }

-- | The linked programs run on a Linux AMD64 host. Set @AIHC_RUN_AMD64=1@
-- to run them elsewhere, with @clang@ and @ar@ on the path that compile and
-- link inside a Linux AMD64 container and a linked program that runs there.
nativeTests :: IO TestTree
nativeTests = nativeBackend >>= NativeSuite.tests

-- | The fixtures with an operation that has a different form in portable
-- code. All other operations have the same code as in 'nativeTests'.
--
-- The host of the tests is a modern processor and also runs modern
-- instructions. Thus each fixture also fails when its assembly has one.
portableTests :: IO TestTree
portableTests = do
  root <- fromMaybe "." <$> lookupEnv "AIHC_TEST_ROOT"
  backend <- nativeBackend
  NativeSuite.evaluationTests
    backend
      { backendName = "aihc-amd64-portable",
        backendTarget = LinuxAmd64 Amd64Portable,
        backendLowerTarget = amd64PortableTarget,
        -- The fixtures do not link the runtime.
        backendClangArguments = backendClangArguments backend <> [root </> "core-libs/aihc-rts/native/aihc_bits.c"],
        backendCompile = \lirModule -> do
          assembly <- either (Left . show) (Right . renderAmd64Statements) (compileLirStatements Amd64Portable lirModule)
          case filter (`elem` modernInstructions) (T.words assembly) of
            [] -> either (Left . show) (Right . BackendObject) (compileLirObject Amd64Portable lirModule)
            found -> Left ("portable code has modern instructions: " <> show found)
      }
    (\source -> any (`elem` changedOperations) (T.words source))
  where
    changedOperations = ["clz", "ctz", "popcount", "pdep", "pext", "fma", "mul.wide.u", "rotl", "rotr"]
    modernInstructions = ["lzcnt", "tzcnt", "popcnt", "pdep", "pext", "mulx", "rorx", "vfmadd213sd", "vfmadd213ss"]

nativeBackend :: IO NativeBackend
nativeBackend = do
  forced <- (== Just "1") <$> lookupEnv "AIHC_RUN_AMD64"
  pure
    NativeBackend
      { backendName = "aihc-amd64",
        backendTarget = LinuxAmd64 Amd64Modern,
        backendLowerTarget = amd64Target,
        -- The native target links position-independent executables by
        -- default, as 'executableLinkArguments' does.
        backendClangArguments = ["--target=x86_64-unknown-linux-gnu", "-pie"],
        backendRuns = (arch == "x86_64" && os == "linux") || forced,
        backendAllocationKey = "linux-amd64",
        backendSourceExtension = ".o",
        backendCompile = either (Left . show) (Right . BackendObject) . compileLirObject Amd64Modern
      }
