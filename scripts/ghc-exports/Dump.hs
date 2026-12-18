-- | Write the exports of GHC modules as text.
--
-- Usage: dump LIBDIR PACKAGE,PACKAGE,... MODULE...
--
-- The program looks for each module in the packages, in the given order.
-- It uses the first package that has the module. For each module that a
-- package has, it writes the line "module NAME". Then, for each export of
-- that module, it writes one line: "term" or "type", and the name. A module
-- with no exports thus also has a line. The lines go to the standard output. The program writes the name of each module that no
-- package has to the standard error.
--
-- A type, a class, a type family, and a type synonym are in the "type"
-- namespace. A function, a data constructor, a class method, a record field,
-- and a pattern synonym are in the "term" namespace.
module Main (main) where

import Control.Exception (SomeException)
import Control.Monad (foldM, forM_)
import Control.Monad.Catch (catch)
import Control.Monad.IO.Class (liftIO)
import Data.List (nub, sort)
import GHC
import GHC.Types.Name (nameOccName)
import GHC.Types.Name.Occurrence (isTcOcc, occNameString)
import GHC.Types.PkgQual (PkgQual (..))
import GHC.Utils.Logger (getLogger)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    libdir : packages : modules -> do
      missing <- foldM (dumpPackage libdir) modules (splitOn ',' packages)
      forM_ missing $ \name -> hPutStrLn stderr ("no package has " <> name)
    _ -> do
      hPutStrLn stderr "usage: dump LIBDIR PACKAGE,PACKAGE,... MODULE..."
      exitFailure

-- | Write the exports of the modules that the package has. Return the other
-- modules.
dumpPackage :: FilePath -> [String] -> String -> IO [String]
dumpPackage libdir modules package =
  runGhc (Just libdir) $ do
    initial <- getSessionDynFlags
    logger <- getLogger
    (flags, _, _) <- parseDynamicFlags logger initial (map noLoc ["-hide-all-packages", "-package", package])
    _ <- setSessionDynFlags flags
    missing <- foldM dumpModule [] modules
    pure (reverse missing)
  where
    dumpModule missing name = do
      found <- (Just <$> lookupQualifiedModule NoPkgQual (mkModuleName name)) `catch` notFound
      info <- maybe (pure Nothing) getModuleInfo found
      case info of
        Nothing -> pure (name : missing)
        Just moduleInfo -> do
          let entries = sort (nub (map entry (modInfoExports moduleInfo)))
          liftIO (putStr (unlines (("module " <> name) : entries)))
          pure missing
    entry exported =
      let occurrence = nameOccName exported
       in (if isTcOcc occurrence then "type " else "term ") <> occNameString occurrence
    notFound :: SomeException -> Ghc (Maybe Module)
    notFound _ = pure Nothing

splitOn :: Char -> String -> [String]
splitOn separator text =
  case break (== separator) text of
    (word, []) -> [word]
    (word, _ : rest) -> word : splitOn separator rest
