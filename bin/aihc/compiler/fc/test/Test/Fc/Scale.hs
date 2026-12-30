{-# LANGUAGE OverloadedStrings #-}

-- | Growth tests of the System FC optimizer.
--
-- A test makes one module at two sizes, n and 2n, and runs the passes of
-- @-O1@ on each. It measures the bytes that each pass allocates. The
-- cost of a linear pass doubles from n to 2n. The cost of a quadratic
-- pass increases four times. Thus the ratio of the two measures finds a
-- quadratic pass, and the speed of the machine does not change the ratio.
--
-- The tests run in parallel threads of one process, and the allocation
-- counter of the runtime counts all threads. Thus each measure runs in a
-- new process of the test executable, with one capability.
module Test.Fc.Scale
  ( fcScaleTests,
    runScaleChildIfAsked,
  )
where

import Aihc.Cli.OptimizationPlan (OptimizationPlan (..), optimizationPlan)
import Aihc.Fc (FcDesugarResult (..), PassEnv (..), PassState (..), declaredHome, forcePassState, passName, runPass, startPasses)
import Aihc.Native (OptimizationLevel (O1))
import Aihc.Parser.Syntax (Extension (MagicHash))
import Aihc.Resolve (PackageId (..))
import Aihc.Testing.Desugar (desugarFixtureModules)
import Control.Exception (evaluate)
import Control.Monad (foldM, unless)
import Data.List qualified as List
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Stats (RTSStats (..), getRTSStats)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)
import System.Mem (performMajorGC)
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase)
import Text.Read (readMaybe)

-- | The environment variable that makes the test executable measure one
-- module, and not run the tests. Its value is the name of the shape, a
-- tab, and the size.
childVariable :: String
childVariable = "AIHC_FC_SCALE_CHILD"

-- | The largest ratio of the bytes at size 2n to the bytes at size n. A
-- linear pass gives 2, and a pass of n log n gives a little more. A
-- quadratic pass gives 4.
ratioLimit :: Double
ratioLimit = 2.6

-- | A pass that allocates less than this at size 2n has no part in the
-- result. The fixed cost of a small pass can give a ratio that is not
-- the ratio of its growth.
smallPassBytes :: Word64
smallPassBytes = 4 * 1024 * 1024

-- | One module that the test makes at a size.
data Shape = Shape
  { shapeName :: !String,
    -- | The smaller of the two sizes.
    shapeSize :: !Int,
    -- | The largest ratio that a pass can have.
    shapePassLimit :: !Double,
    -- | The largest ratio that all the passes together can have. The total
    -- is the better measure of a shape that several passes work on: one
    -- pass can have a high ratio and only a small part of the total.
    shapeTotalLimit :: !Double,
    shapeModule :: Int -> Text
  }

shapes :: [Shape]
shapes =
  [ Shape "enumeration with derived instances" 2000 ratioLimit ratioLimit enumerationModule,
    -- The simplifier does not walk the rest of the block again at each
    -- statement, but it still scans it for sizes and names. Thus the
    -- limits are higher than for a linear pass. With the second walks,
    -- @inline shrink [2]@ gives 5.1 and the total gives 4.4. Without them,
    -- that pass gives 3.3, the worst pass 3.5, and the total 3.2.
    Shape "do block with a branch in each statement" 30 4.2 3.8 doBlockModule,
    -- The rest of the block gets the dictionary that it has itself. With
    -- a second walk of the rest at each statement, @inline grow [2]@ gives
    -- 3.4 and the total 2.6. Without it, they give 2.4 and 2.1. The
    -- limit of one pass is higher, because @cse@ is almost quadratic.
    Shape "do block in a newtype over a dictionary" 20 4.2 2.3 dictionaryBlockModule,
    -- One substitution replaces all fields of a known constructor. With
    -- one substitution for each field, @inline shrink [2]@ gives
    -- 3.1 and the total 2.6. With one substitution for all, both give 2.0.
    Shape "known constructor with many fields" 400 ratioLimit ratioLimit fieldsModule
  ]

fcScaleTests :: TestTree
fcScaleTests = testGroup "optimizer growth" (map shapeTest shapes)

shapeTest :: Shape -> TestTree
shapeTest shape = testCase (shapeName shape) $ do
  small <- measureInChild shape (shapeSize shape)
  large <- measureInChild shape (2 * shapeSize shape)
  unless (map fst small == map fst large) $
    assertFailure ("The passes at the two sizes are not the same:\n" <> show (map fst small) <> "\n" <> show (map fst large))
  let total = sum . map snd
      rows = zipWith (\(name, a) (_, b) -> (name, a, b)) small large
      quadratic = [name | (name, a, b) <- rows, b >= smallPassBytes, ratio a b > shapePassLimit shape]
      totalRatio = ratio (total small) (total large)
      table =
        unlines
          ( (padRight 32 "pass" <> padLeft 12 "bytes(n)" <> " " <> padLeft 12 "bytes(2n)" <> "  ratio")
              : [row (T.unpack name) a b | (name, a, b) <- rows]
              <> [row "total" (total small) (total large)]
          )
  unless (null quadratic && totalRatio <= shapeTotalLimit shape) $
    assertFailure
      ( "The allocation of a pass increases more than "
          <> show (shapePassLimit shape)
          <> " times, or the total more than "
          <> show (shapeTotalLimit shape)
          <> " times, when the size changes from "
          <> show (shapeSize shape)
          <> " to "
          <> show (2 * shapeSize shape)
          <> ": "
          <> List.intercalate ", " (map T.unpack quadratic <> ["total" | totalRatio > shapeTotalLimit shape])
          <> "\n"
          <> table
      )
  where
    ratio :: Word64 -> Word64 -> Double
    ratio a b = fromIntegral b / max 1 (fromIntegral a)
    row name a b = padRight 32 name <> padLeft 12 (show a) <> " " <> padLeft 12 (show b) <> "  " <> showRatio (ratio a b)
    padRight width text = text <> replicate (width - length text) ' '
    padLeft width text = replicate (width - length text) ' ' <> text
    showRatio value = show (fromIntegral (round (value * 100) :: Int) / 100 :: Double)

-- | Run the test executable again to measure one module, and read the
-- bytes that each pass allocates.
measureInChild :: Shape -> Int -> IO [(Text, Word64)]
measureInChild shape size = do
  executable <- getExecutablePath
  environment <- getEnvironment
  let request = shapeName shape <> "\t" <> show size
      process =
        (proc executable ["+RTS", "-N1", "-T", "-RTS"])
          { env = Just ((childVariable, request) : filter ((/= childVariable) . fst) environment)
          }
  (code, out, err) <- readCreateProcessWithExitCode process ""
  case code of
    ExitSuccess -> case traverse parseLine (lines out) of
      Just rows -> pure rows
      Nothing -> assertFailure ("Cannot read the measure of the child process:\n" <> out)
    ExitFailure status -> assertFailure ("The child process stopped with exit code " <> show status <> ":\n" <> err)
  where
    parseLine line = case break (== '\t') line of
      (name, _ : bytes) -> (,) (T.pack name) <$> readMaybe bytes
      _ -> Nothing

-- | When the environment asks for a measure, measure, write the result,
-- and stop the process. Else, do nothing.
runScaleChildIfAsked :: IO ()
runScaleChildIfAsked = do
  request <- lookupEnv childVariable
  case request of
    Nothing -> pure ()
    Just value -> case break (== '\t') value of
      (name, _ : sizeText)
        | Just size <- readMaybe sizeText,
          Just shape <- List.find ((== name) . shapeName) shapes -> do
            rows <- measurePasses (shapeModule shape size)
            mapM_ (\(pass, bytes) -> putStrLn (T.unpack pass <> "\t" <> show bytes)) rows
            exitSuccess
      _ -> hPutStrLn stderr ("Bad value of " <> childVariable <> ": " <> value) >> exitFailure

-- | Desugar one module, then run each pass of @-O1@ on it. Give the bytes
-- that each pass allocates, when the pass evaluates its result completely.
measurePasses :: Text -> IO [(Text, Word64)]
measurePasses source = do
  program <- case desugarFixtureModules [MagicHash] [source] of
    Left details -> hPutStrLn stderr details >> exitFailure
    Right [result] | dsSuccess result -> pure (dsProgram result)
    Right results -> hPutStrLn stderr (unlines (concatMap dsErrors results)) >> exitFailure
  let start = startPasses program
      env = PassEnv (PackageId "aihc-prim") (declaredHome program) Nothing Set.empty False
  evaluate (forcePassState start)
  before <- allocatedBytes
  (_, _, rows) <- foldM (step env) (start, before, []) (planPasses (optimizationPlan False O1))
  pure (reverse rows)
  where
    step env (state, before, rows) pass = do
      let (state', _) = runPass env pass state
      evaluate (forcePassState state')
      _ <- evaluate (passSize state')
      after <- allocatedBytes
      pure (state', after, (passName pass, after - before) : rows)

-- | The bytes that the process allocated, after a collection that makes
-- the count exact.
allocatedBytes :: IO Word64
allocatedBytes = do
  performMajorGC
  allocated_bytes <$> getRTSStats

-- | A module with an enumeration of n constructors and the instances that
-- a program usually derives for it. Each derived method is a case with n
-- alternatives. 'classify' is a case with n alternatives and three
-- different results.
enumerationModule :: Int -> Text
enumerationModule size =
  T.unlines $
    [ "{-# LANGUAGE MagicHash #-}",
      "module Big (T (..), classify) where",
      "",
      "import GHC.Classes (Eq (..), Ord (..))",
      "import GHC.Prim ((<=#), (==#))",
      "import GHC.Prim.Enum (Bounded (..), Enum (..))",
      "import GHC.Prim.Show (Show (..))",
      "import GHC.Types (Bool (..), Int (..))",
      "",
      "-- The derived Enum instance compares Int values. The primitive",
      "-- modules do not have these instances.",
      "instance Eq Int where",
      "  I# left == I# right = case left ==# right of { 0# -> False; _ -> True }",
      "",
      "instance Ord Int where",
      "  I# left <= I# right = case left <=# right of { 0# -> False; _ -> True }",
      "",
      "data T"
    ]
      <> [ (if index == 0 then "  = " else "  | ") <> constructor index
         | index <- [0 .. size - 1]
         ]
      <> [ "  deriving (Eq, Ord, Show, Enum, Bounded)",
           "",
           "classify :: T -> Int",
           "classify t = case t of"
         ]
      <> [ "  " <> constructor index <> " -> I# " <> T.pack (show (index `mod` 3)) <> "#"
         | index <- [0 .. size - 1]
         ]
  where
    constructor index = "C" <> T.pack (show index)

-- | A module with a @do@ block of n pairs of statements, in the form that
-- the desugarer gives to it: each statement is an argument of 'bind', and
-- the rest of the block is a lambda that is the other argument. The first
-- statement of a pair reads a value. The second one branches on it.
doBlockModule :: Int -> Text
doBlockModule size =
  T.unlines $
    [ "{-# LANGUAGE MagicHash, UnboxedTuples #-}",
      "module Block (run) where",
      "",
      "import GHC.Types (Int (..))",
      "",
      "newtype Action = Action (Int -> (# Int, Int #))",
      "",
      "bind :: Action -> (Int -> Action) -> Action",
      "bind (Action f) g = Action (\\s -> case f s of",
      "  (# s', x #) -> case g x of",
      "    Action h -> h s')",
      "",
      "get :: Action",
      "get = Action (\\s -> (# s, s #))",
      "{-# NOINLINE get #-}",
      "",
      "put :: Int -> Action",
      "put x = Action (\\_ -> (# x, x #))",
      "{-# NOINLINE put #-}",
      "",
      "run :: Action",
      "run ="
    ]
      <> [statement index | index <- [0 .. size - 1]]
      <> ["  get"]
  where
    statement index =
      let name = "x" <> T.pack (show index)
          number = T.pack (show index) <> "#"
          use = "(case " <> name <> " of { I# " <> number <> " -> put (I# 1#); _ -> put (I# 2#) })"
       in "  get `bind` \\" <> name <> " -> " <> use <> " `bind` \\_ ->"

-- | A module with a @do@ block of n statements in a newtype over a class
-- dictionary, such as @Q@ of @template-haskell@. The bind of the newtype
-- gives the rest of the block the dictionary that it has itself. The last
-- statement is a list of n actions that also use the dictionary.
dictionaryBlockModule :: Int -> Text
dictionaryBlockModule size =
  T.unlines $
    [ "{-# LANGUAGE RankNTypes #-}",
      "module Block (run) where",
      "",
      "import GHC.Types (Int (..))",
      "",
      "class Sequence m where",
      "  bind :: m a -> (a -> m b) -> m b",
      "  give :: a -> m a",
      "",
      "class Sequence m => Effects m where"
    ]
      <> ["  effect" <> number index <> " :: Int -> m Int" | index <- [0 .. 7]]
      <> [ "",
           "newtype Action a = Action (forall m. Effects m => m a)",
           "",
           "open :: Effects m => Action a -> m a",
           "open (Action m) = m",
           "",
           "instance Sequence Action where",
           "  bind (Action m) k = Action (bind m (\\x -> open (k x)))",
           "  give x = Action (give x)",
           "",
           "data List a = Nil | Cons a (List a)",
           "",
           "one :: Sequence m => Int -> m Int",
           "one x = give x",
           "",
           "collect :: Sequence m => List (m Int) -> m (List Int)",
           "collect Nil = give Nil",
           "collect (Cons m rest) = bind m (\\x -> bind (collect rest) (\\xs -> give (Cons x xs)))",
           "",
           "run :: Int -> Action (List Int)",
           "run x0 ="
         ]
      <> ["  Action (effect0 x0) `bind` \\x" <> number index <> " ->" | index <- [1 .. size]]
      <> ["  collect (" <> T.concat ["Cons (one x" <> number index <> ") (" | index <- [1 .. size]] <> "Nil" <> T.replicate size ")" <> ")"]
  where
    number = T.pack . show

-- | A module with a case on a known constructor of n fields. The
-- alternative uses all the fields.
fieldsModule :: Int -> Text
fieldsModule size =
  T.unlines
    [ "module Fields (L, test) where",
      "",
      "import GHC.Types (Int (..))",
      "",
      "data T = T" <> T.replicate size " Int",
      "",
      "data L = E | L Int L",
      "",
      "total :: T -> L",
      "total (T" <> names "x" <> ") = " <> T.concat ["L x" <> number index <> " (" | index <- [1 .. size]] <> "E" <> T.replicate size ")",
      "",
      "test :: Int -> L",
      "test x = total (T" <> T.replicate size " x" <> ")"
    ]
  where
    number = T.pack . show
    names prefix = T.concat [" " <> prefix <> number index | index <- [1 .. size]]
