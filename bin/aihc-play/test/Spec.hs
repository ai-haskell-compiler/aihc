{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Aihc.Cli.PlayBundleStore (storeBundle)
import Aihc.Play
import Aihc.Play.Json (renderJson)
import Control.Exception (try)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString)
import Test.Tasty (defaultMain, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | The suite runs over the bundle of a store. AIHC_PLAY_STORE names the
-- store. Without it, the suite uses the store of @just core-libs-warnings@,
-- which the aihc of this checkout writes. The suite does not use the default
-- store of the user, because a different aihc can write that store. The
-- bundle is written when the first test runs, so a run that selects no test
-- needs no store.
main :: IO ()
main =
  defaultMain $
    withResource openSession (\_ -> pure ()) $ \getSession ->
      testGroup
        "aihc-play"
        [ testCase "parse gives an abridged tree" $ do
            output <- run getSession CommandParse "x = ()"
            assertBool "the tree names the pattern binding" ("PatternBind" `T.isInfixOf` output)
            assertBool "the tree hides source spans" (not ("SourceSpan" `T.isInfixOf` output)),
          testCase "names gives the binder and the uses of a local" $ do
            output <- run getSession CommandNames "f x = x"
            assertBool "the local binder is reported" ("\"binder\":true" `T.isInfixOf` output)
            assertBool "the local use is reported" ("\"kind\":\"local\"" `T.isInfixOf` output)
            assertBool "the use resolves" (not ("unresolved" `T.isInfixOf` output)),
          testCase "names reaches the Prelude of aihc-base" $ do
            output <- run getSession CommandNames "double xs = map (\\x -> x + x) xs"
            assertBool "map comes from GHC.Internal.Base" ("\"module\":\"GHC.Internal.Base\", \"name\":\"map\"" `T.isInfixOf` output),
          testCase "types adds the inferred signature" $ do
            output <- run getSession CommandTypes "x = ()"
            assertBool "the signature goes above the binding" ("x :: ()\\nx = ()" `T.isInfixOf` output),
          testCase "types infers a function with a number" $ do
            output <- run getSession CommandTypes "twice f x = f (f x)\nthree = twice (+ 1) 1"
            assertBool "the function is polymorphic" ("twice :: (a -> a) -> a -> a" `T.isInfixOf` output)
            assertBool "the number defaults" ("three :: " `T.isInfixOf` output),
          testCase "types gives the name of an as-pattern a signature" $ do
            output <- run getSession CommandTypes "whole@(first, second) = (True, ())"
            assertBool "the name of the whole pattern has a signature" ("whole :: (Bool, ())" `T.isInfixOf` output),
          testCase "types reports a type error" $ do
            output <- run getSession CommandTypes "x = True + ()"
            assertBool "the error names the stage" ("\"stage\":\"typecheck\"" `T.isInfixOf` output),
          testCase "fc shows the case expression for if" $ do
            output <- runNamed getSession "fc" "if True then False else True"
            assertBool "the output contains a case" ("\"fc\":\"case " `T.isInfixOf` output)
            assertBool "the expression has no diagnostics" ("\"errors\":[]" `T.isInfixOf` output),
          testCase "fc reports the position of an unknown name" $ do
            output <- runNamed getSession "fc" "\\x ->\n  missing"
            assertBool "the name error has the position in the expression" ("\"line\":2, \"col\":3" `T.isInfixOf` output)
            assertBool "the error names the stage" ("\"stage\":\"resolve\"" `T.isInfixOf` output),
          -- Defect: compile can accept a main value that has no IO type.
          testCase "compile rejects a main value without IO" $ do
            output <- compile getSession "main = True"
            assertBool "the entry gives a type diagnostic" ("\"stage\":\"typecheck\"" `T.isInfixOf` output),
          -- Defect: the check of the entry module can report the conflict of
          -- the user module again, at a place that the entry does not have.
          testCase "compile reports a conflict of family instances one time" $ do
            output <- compile getSession "{-# LANGUAGE TypeFamilies #-}\nmodule Main where\ntype family F a\ntype instance F Int = Int\ntype instance F a = Bool\nmain :: IO ()\nmain = pure ()"
            assertEqual "the number of conflicts" 1 (T.count "conflicting family instance declarations" output),
          -- Defect: compile can accept a module without a main function.
          testCase "compile requires a main function" $ do
            output <- compile getSession "answer = 42"
            assertBool "the entry gives a name diagnostic" ("\"stage\":\"resolve\"" `T.isInfixOf` output),
          -- Defect: compile can expose dependencies of the helper to the user.
          testCase "compile limits imports to the core libraries" $ do
            output <- compile getSession "import Data.Map\nmain = pure ()"
            assertBool "the import gives a name diagnostic" ("\"stage\":\"resolve\"" `T.isInfixOf` output)
        ]
  where
    run getSession command source = do
      session <- getSession
      renderJson <$> runCommand session noSpliceHost command source
    compile getSession = runNamed getSession "compile"
    runNamed getSession name source =
      case parseCommand name of
        Nothing -> assertFailure ("The command is absent: " <> T.unpack name) >> pure ""
        Just command -> run getSession command source

openSession :: IO Session
openSession = do
  store <- fromMaybe checkoutStore <$> lookupEnv "AIHC_PLAY_STORE"
  present <- doesDirectoryExist store
  result <- if present then first ioeGetErrorString <$> try (storeBundle store) else pure (Left "the directory is absent")
  case result of
    Right (_, bytes) -> either fail pure (bundleSession (BL.toStrict bytes))
    Left reason ->
      fail
        ( "The store "
            <> store
            <> " is not usable: "
            <> reason
            <> ". Run `just core-libs-warnings` to write the store of this checkout, or set AIHC_PLAY_STORE to a store that this aihc wrote."
        )

-- | The store of @just core-libs-warnings@, from the directory of the package.
checkoutStore :: FilePath
checkoutStore = ".." </> ".." </> ".aihc-target" </> "core-libs-warnings" </> "store"
