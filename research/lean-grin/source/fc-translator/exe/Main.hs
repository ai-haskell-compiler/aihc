-- | Translate a whole System FC program to Lean.
--
-- Usage: @aihc-fc-lean OUTPUT SETTINGS CORE...@
--
-- The files @CORE@ are the System FC of all modules of the program and of its
-- packages. The compiler did not optimize them.
--
-- Each line of the settings file has a keyword and the name of a value:
--
-- * @root@: Translate this value, and all values that it uses.
-- * @external@: Do not translate this value. @runtime/External@ has it.
module Main (main) where

import Aihc.Fc.Binary (readProgramFile)
import Aihc.Fc.Merge (mergePrograms)
import Aihc.Fc.Name
import Aihc.Fc.Pretty (renderProgram)
import Aihc.Fc.Syntax
import Aihc.Resolve (PackageId (..))
import Control.Monad.Trans.State.Strict (evalState)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (stderr)
import Whole.Emit (LeanModule (..), emitProgram)
import Whole.Lift (liftProgram)
import Whole.Reduce (reach, reduceProgram, typeEnvironment)
import Whole.Specialize (noCopies, specializeProgram)
import Whole.Term

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    output : settingsFile : cores@(_ : _) -> do
      loaded <- mapM readProgramFile cores
      program <- either (die . T.unpack) (pure . mergePrograms) (sequence loaded)
      settings <- T.lines <$> TIO.readFile settingsFile
      let setting keyword = [T.strip rest | Just rest <- map (T.stripPrefix (keyword <> " ")) settings]
      roots <- mapM (find' program) (setting "root")
      external <- Set.fromList <$> mapM (find' program) (setting "external")
      package <- maybe (die "The program has no package aihc-prim.") pure (primPackage program)
      let final = flip evalState 1 $ do
            unique <- uniqueProgram (reach external roots program)
            lifted <- liftProgram unique
            reduced <- reduceProgram package external roots lifted
            specializeAll package external roots reduced
      report "The roots reach" (reach external roots program)
      report "After the reductions" final
      createDirectoryIfMissing True output
      TIO.writeFile (output </> "program.fc.txt") (renderProgram final)
      let externalTypes = Map.fromList [(valName declaration, valType declaration) | DeclVal declaration <- programDecls program, valName declaration `Set.member` external]
      mapM_ (writeModule output) (emitProgram package externalTypes final)
    _ -> die "Usage: aihc-fc-lean OUTPUT SETTINGS CORE..."

-- | Make the copies for the recursive calls in arguments, and reduce them. A
-- reduction can show a new argument with a recursive call.
specializeAll :: PackageId -> Set.Set Name -> [Name] -> Program -> Fresh Program
specializeAll package external roots = go (0 :: Int) noCopies
  where
    go steps copies program = do
      (copies', copied) <- specializeProgram (typeEnvironment package program) external copies program
      if steps == limit || copied == program
        then pure program
        else reduceProgram package external roots copied >>= go (steps + 1) copies'
    limit = 8

writeModule :: FilePath -> LeanModule -> IO ()
writeModule output one = do
  let path = output </> T.unpack (T.replace "." "/" (moduleName one)) <.> "lean"
  createDirectoryIfMissing True (takeDirectory path)
  TIO.writeFile path . T.unlines $
    ["import " <> name | name <- moduleImports one]
      <> [ "",
           "/-! `aihc-fc-lean` made this file from the System FC of the program. Do not edit it. -/",
           "",
           "set_option linter.all false",
           "set_option autoImplicit false",
           "",
           "namespace Fc",
           "",
           moduleText one,
           "end Fc"
         ]

report :: Text -> Program -> IO ()
report title program =
  TIO.hPutStrLn stderr $
    title
      <> ": "
      <> T.unwords
        [ count [() | DeclVal {} <- decls] <> " values,",
          count [() | DeclType {} <- decls] <> " types,",
          count (Set.toList (Set.unions [prims (valBody v) | DeclVal v <- decls])) <> " primitives,",
          T.pack (show (sum [sizeOf (valBody v) | DeclVal v <- decls])) <> " parts"
        ]
  where
    decls = programDecls program
    count list = T.pack (show (length list))
    prims expr =
      case expr of
        ExForeignCall call _ _ -> Set.insert (nameText (foreignCallName call)) (foldMap prims (children expr))
        _ -> foldMap prims (children expr)

-- | Find a value by its module and its name.
find' :: Program -> Text -> IO Name
find' program text =
  case [valName declaration | DeclVal declaration <- programDecls program, qualified (valName declaration) == text] of
    [name] -> pure name
    [] -> die ("The program has no value " <> T.unpack text)
    _ -> die ("The program has more than one value " <> T.unpack text)
  where
    qualified name =
      case nameOrigin name of
        OriginTop _ moduleName -> moduleName <> "." <> nameText name
        OriginLocal {} -> ""

primPackage :: Program -> Maybe PackageId
primPackage program =
  case [package | DeclType declaration <- programDecls program, OriginTop package "GHC.Types" <- [nameOrigin (typeName declaration)]] of
    package : _ -> Just package
    [] -> Nothing
