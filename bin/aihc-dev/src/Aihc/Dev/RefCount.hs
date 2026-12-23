{-# LANGUAGE OverloadedStrings #-}

-- | Run a whole GRIN program with reference counts and print the numbers.
--
-- This is an experiment. It answers if AIHC can use reference counts in
-- place of the garbage collector. Refer to @docs/reference-counts.md@.
module Aihc.Dev.RefCount
  ( RefCountOptions (..),
    runRefCount,
    renderReport,
  )
where

import Aihc.Grin.Interpret (ProgramStreams (..), RefCountReport (..), interpretRefCounted)
import Aihc.Grin.Parser (parseProgram, renderParseError)
import Aihc.Grin.Syntax
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Exit (exitFailure)
import System.IO (hFlush, hPutStrLn, stderr, stdin, stdout)
import Text.Printf (printf)

data RefCountOptions = RefCountOptions
  { -- | A GRIN text file with a whole program, such as the @plain.grin@ of a
    -- build with @--lto --keep-grin@.
    refCountFile :: !FilePath,
    -- | The IO action to run. The default is @main@ of the module @Main@. The
    -- public global of a whole program installs signal handlers, and the
    -- interpreter has none.
    refCountBinding :: !(Maybe Text)
  }

runRefCount :: RefCountOptions -> IO ()
runRefCount options = do
  source <- TIO.readFile (refCountFile options)
  program <- either (failWith . renderParseError) pure (parseProgram source)
  binding <- case (refCountBinding options, [name | name <- map grinGlobalName (grinGlobals program), isMain name]) of
    (Just name, _) -> pure name
    (Nothing, [name]) -> pure name
    (Nothing, _) -> failWith "the program has no Main.main: give --binding"
  result <- interpretRefCounted True streams binding program
  hFlush stdout
  case result of
    Left problem -> failWith (show problem)
    Right (outcome, report) -> do
      TIO.putStr (renderReport report)
      case outcome of
        Left exception -> failWith ("the program raised an exception: " <> T.unpack exception)
        Right _ -> pure ()
  where
    streams = ProgramStreams {programStdin = stdin, programStdout = stdout, programStderr = stderr}
    isMain name =
      case grinNameScope name of
        Just (scope, "main") -> grinScopeModule scope == "Main"
        _ -> False
    failWith message = hPutStrLn stderr message >> exitFailure

-- | One line for each number, then the ratios that the experiment asks for.
renderReport :: RefCountReport -> Text
renderReport (RefCountReport numbers) =
  T.unlines
    ( [T.justifyLeft 26 ' ' name <> T.justifyRight 12 ' ' (T.pack (show amount)) | (name, amount) <- numbers]
        <> [ ratio "count updates / allocation" (sum (map number ["DupOperations", "DropOperations", "ChildDrops"])) (number "AllocatedObjects"),
             ratio "unique thunks at entry" (number "EnteredUnique") (sum (map number ["EnteredUnique", "EnteredShared", "EnteredStatic", "EnteredOnceShared"])),
             ratio "objects with the cyclic bit" (number "AllocatedCyclic") (number "AllocatedObjects"),
             ratio "words that leak" (number "LeakedWords") (number "AllocatedWords")
           ]
    )
  where
    number name = maybe 0 id (lookup name numbers)
    ratio :: Text -> Int -> Int -> Text
    ratio label part whole =
      T.justifyLeft 28 ' ' label
        <> T.pack (printf "%10.4f" (if whole == 0 then 0 else fromIntegral part / fromIntegral whole :: Double))
