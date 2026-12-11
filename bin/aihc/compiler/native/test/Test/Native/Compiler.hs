{-# LANGUAGE OverloadedStrings #-}

module Test.Native.Compiler
  ( tests,
  )
where

import Aihc.Native (NativeTarget (Llvm), OptimizationLevel (O0, O1, O2, Os), backendCompiler, handwrittenCArguments, llvmLtoArguments, llvmLtoLinkArguments, lldReadsClangBitcode, optimizationArgument, renderLinkedFunctionSymbol, runtimeOptimizationLevel)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.Char (digitToInt, isDigit, isHexDigit, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as Text
import Hedgehog (Gen, Property, annotate, failure, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "backend compiler"
    [ testCase "takes the Clang optimization level from the build" $ do
        -- The target arguments carry no level. The build adds the level of
        -- its -O option for LLVM output and package C sources, and the
        -- runtime takes its own optimizing level: it builds with -Werror,
        -- and glibc warns when _FORTIFY_SOURCE is set without -O.
        (compiler, arguments) <- backendCompiler Llvm
        assertEqual "LLVM compiler" "clang" compiler
        assertBool "no level in the target arguments" (all (`notElem` arguments) ["-O0", "-O1", "-O2", "-O3"])
        assertEqual "runtime level" ["-O2"] (handwrittenCArguments runtimeOptimizationLevel)
        assertEqual "level 0 argument" "-O0" (optimizationArgument O0)
        assertEqual "level 1 argument" "-O1" (optimizationArgument O1)
        assertEqual "size argument" "-Os" (optimizationArgument Os)
        assertEqual "module-warning flag count" 1 (length (filter (== "-Wno-override-module") arguments)),
      testCase "keeps the stack pointer of tailcc tail calls with different stack areas" test_tailCallStackAreas,
      testCase "uses LLD for an LTO link only when it reads the bitcode of Clang" $ do
        -- A benchmark machine had these versions. The LTO links of MicroHs
        -- at -O2 and -Os used LLD 19, which cannot read LLVM 21 bitcode.
        let clang21 = "clang version 21.1.8\nTarget: x86_64-unknown-linux-gnu\n"
        assertBool "older LLD" (not (lldReadsClangBitcode clang21 "LLD 19.1.7 (compatible with GNU linkers)\n"))
        assertBool "same LLD" (lldReadsClangBitcode clang21 "LLD 21.1.8 (compatible with GNU linkers)\n")
        assertBool "newer LLD" (lldReadsClangBitcode "Ubuntu clang version 18.1.3 (1ubuntu1)\n" "Ubuntu LLD 19.1.7 (compatible with GNU linkers)\n")
        assertBool "unknown version" (not (lldReadsClangBitcode clang21 "LLD\n")),
      testCase "renders common linker identities readably" $ do
        assertEqual
          "library symbol"
          "aihc_base_4_21_2_0_dephash_Data_Foldable_toList"
          (renderLinkedFunctionSymbol (T.intercalate "\0" ["aihc", "base", "4", "21", "2", "0", "dephash", "Data", "Foldable", "toList"]))
        assertEqual "executable symbol" "exe_Main_main" (renderLinkedFunctionSymbol (T.intercalate "\0" ["exe", "Main", "main"])),
      testCase "escapes unsafe symbol bytes without collisions" $ do
        assertEqual "underscore escape" "aihc_entry_foo__ubar" (renderLinkedFunctionSymbol "foo_bar")
        assertEqual "coded escape" "aihc_entry_foo__dbar" (renderLinkedFunctionSymbol "foo.bar")
        assertEqual "low byte escape" "aihc_entry_a__x09b" (renderLinkedFunctionSymbol "a\tb")
        assertEqual
          "one escape per utf-8 byte"
          "aihc_entry_caf__xc3__xa9"
          (renderLinkedFunctionSymbol "caf\233")
        assertBool
          "component boundaries cannot imitate escapes"
          (renderLinkedFunctionSymbol (T.intercalate "\0" ["foo", "x2e", "bar"]) /= renderLinkedFunctionSymbol "foo.bar"),
      testCase "counts repeated escapes instead of repeating them" $ do
        -- A wide tuple is the reason the count exists: without it the symbol
        -- grows with the arity, and GHC.Tuple grows with its cube.
        assertEqual
          "tuple constructor"
          "aihc__mprim_GHC__dTuple___p__3c__q"
          (renderLinkedFunctionSymbol (T.intercalate "\0" ["aihc-prim", "GHC.Tuple", "(,,,)"]))
        assertEqual "single occurrence stays implicit" "aihc_entry___c" (renderLinkedFunctionSymbol ",")
        assertEqual "hex escapes count too" "aihc_entry___3x09" (renderLinkedFunctionSymbol "\t\t\t")
        assertBool
          "a count cannot swallow the digits after it"
          (renderLinkedFunctionSymbol ",,5" /= renderLinkedFunctionSymbol ",25"),
      testProperty "rendered symbols read back unchanged" prop_symbolRoundTrip
    ]

-- | LLVM shrink-wrapping on x86-64 moves the stack adjustment of @f@ to one
-- of its two tail calls, so the other tail call moves the stack pointer too
-- high and @main@ returns to a bad address (#2566, LLVM #109279). The
-- arguments of the @llvm@ target must prevent this, in a build that
-- compiles to machine code and in an LTO build whose link does the code
-- generation. Other targets do not show the defect, so there the test only
-- runs the program.
test_tailCallStackAreas :: IO ()
test_tailCallStackAreas =
  withSystemTempDirectory "aihc-tailcc-stack" $ \directory -> do
    let source = directory </> "repro.ll"
    writeFile source tailCallStackAreasSource
    (compiler, arguments) <- backendCompiler Llvm
    forM_ [False, True] $ \lto -> do
      let object = directory </> "repro.o"
          executable = directory </> "repro"
          name = if lto then "LTO build" else "build"
      compileExit <- run compiler (arguments <> [optimizationArgument O2] <> llvmLtoArguments Llvm lto <> ["-c", source, "-o", object])
      assertEqual (name <> " compile") ExitSuccess compileExit
      linkExit <- run compiler (arguments <> llvmLtoLinkArguments Llvm lto O2 <> [object, "-o", executable])
      assertEqual (name <> " link") ExitSuccess linkExit
      programExit <- run executable []
      assertEqual (name <> " program exit status") ExitSuccess programExit
  where
    run command commandArguments = do
      (exit, _stdout, _stderr) <- readProcessWithExitCode command commandArguments ""
      pure exit

-- | The reproducer of #2566. @f@ has six arguments and tail-calls a function
-- with six arguments and a function with eight.
tailCallStackAreasSource :: String
tailCallStackAreasSource =
  unlines
    [ "@sink = global i64 0",
      "define tailcc void @six(ptr, ptr, ptr, ptr, ptr, ptr) noinline {",
      "  store volatile i64 1, ptr @sink",
      "  ret void",
      "}",
      "define tailcc void @eight(ptr, ptr, ptr, ptr, ptr, ptr, ptr, ptr) noinline {",
      "  store volatile i64 1, ptr @sink",
      "  ret void",
      "}",
      "define tailcc void @f(ptr %a, ptr %b, ptr %c, ptr %d, ptr %e, ptr %k) noinline {",
      "entry:",
      "  %x = load i64, ptr %e",
      "  %p = getelementptr i8, ptr %e, i64 8",
      "  %y = load i64, ptr %p",
      "  %same = icmp eq i64 %x, %y",
      "  br i1 %same, label %done, label %loop",
      "done:",
      "  musttail call tailcc void @six(ptr %a, ptr %b, ptr %c, ptr %d, ptr %k, ptr %e)",
      "  ret void",
      "loop:",
      "  musttail call tailcc void @eight(ptr %a, ptr %b, ptr %c, ptr %d, ptr %e, ptr %e, ptr %p, ptr %k)",
      "  ret void",
      "}",
      "define i32 @main() {",
      "  %pair = alloca [2 x i64], align 8",
      "  store i64 7, ptr %pair",
      "  %second = getelementptr i8, ptr %pair, i64 8",
      "  store i64 7, ptr %second",
      "  call tailcc void @f(ptr null, ptr null, ptr null, ptr null, ptr %pair, ptr null)",
      "  ret i32 0",
      "}"
    ]

-- | Every logical name has exactly one rendering, and this reads it back. The
-- property is what makes the rendering safe as a linker identity: two names
-- that differ anywhere cannot land on the same symbol.
prop_symbolRoundTrip :: Property
prop_symbolRoundTrip = property $ do
  components <- forAll (Gen.list (Range.linear 2 4) genComponent)
  let logicalName = T.intercalate "\0" components
      rendered = renderLinkedFunctionSymbol logicalName
  annotate (T.unpack rendered)
  case decodeLinkedSymbol rendered of
    Left problem -> annotate problem >> failure
    Right decoded -> decoded === Text.encodeUtf8 logicalName

-- | Names built from the bytes that actually collide with symbol syntax, in
-- runs long enough to exercise the repeat count. Components are non-empty
-- because 'Aihc.Grin.Syntax.grinScopedName' always fills in all three.
genComponent :: Gen Text
genComponent =
  T.concat
    <$> Gen.list
      (Range.linear 1 6)
      ( Gen.choice
          [ Gen.text (Range.linear 1 4) Gen.alphaNum,
            T.replicate <$> Gen.int (Range.linear 1 70) <*> (T.singleton <$> Gen.element symbolPunctuation),
            Gen.text (Range.linear 1 3) (Gen.filter (/= '\0') Gen.unicode)
          ]
      )

-- | The bytes that collide with symbol syntax: every coded escape, one that
-- has to fall back to hex, and one that is not ASCII at all.
symbolPunctuation :: [Char]
symbolPunctuation = "_,.-()$#'<=>*:/+[]\t\200"

-- | The inverse of the rendering, spelled out independently so that the test
-- pins the on-disk encoding rather than restating the renderer.
decodeLinkedSymbol :: Text -> Either String BS.ByteString
decodeLinkedSymbol rendered = BS.pack <$> go (T.unpack rendered)
  where
    go [] = Right []
    -- A separator that runs into an escape gives @___@, so read the whole run
    -- of underscores at once: the last two open an escape, and any before them
    -- are separators. Components are never empty, so there are at most three.
    go ('_' : rest) =
      case span (== '_') rest of
        (extra, afterRun)
          | run < 2 -> (0 :) <$> go afterRun
          | otherwise ->
              let (digits, coded) = span isDigit afterRun
                  count = if null digits then 1 else read digits
               in do
                    (byte, remaining) <- readCode coded
                    ((replicate (run - 2) 0 <> replicate count byte) <>) <$> go remaining
          where
            run = 1 + length extra
    go (intact : rest) = (fromIntegral (ord intact) :) <$> go rest
    readCode ('x' : high : low : rest)
      | isHexDigit high && isHexDigit low =
          Right (fromIntegral (digitToInt high * 16 + digitToInt low), rest)
    readCode (code : rest)
      | Just source <- lookup code codeTable = Right (fromIntegral (ord source), rest)
    readCode rest = Left ("unreadable escape at " <> take 8 rest)

codeTable :: [(Char, Char)]
codeTable =
  [ ('u', '_'),
    ('c', ','),
    ('d', '.'),
    ('m', '-'),
    ('p', '('),
    ('q', ')'),
    ('s', '$'),
    ('h', '#'),
    ('r', '\''),
    ('g', '>'),
    ('e', '='),
    ('l', '<'),
    ('a', '*'),
    ('o', ':'),
    ('f', '/'),
    ('t', '+'),
    ('k', '['),
    ('j', ']')
  ]
