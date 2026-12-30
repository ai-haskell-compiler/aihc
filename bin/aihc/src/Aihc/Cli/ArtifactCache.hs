{-# LANGUAGE OverloadedStrings #-}

module Aihc.Cli.ArtifactCache
  ( hashChunks,
    hashField,
    fileDigest,
    compilerBuildIdentity,
    locateTool,
    ToolchainIdentities,
    newToolchainIdentities,
    toolchainIdentity,
    sourceFilesHash,
  )
where

import Aihc.Cli.Sha256 qualified as SHA256
import Control.Concurrent.Async (concurrently)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (IOException, evaluate, try)
import Control.Monad (forM)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Char (intToDigit, isSpace)
import Data.List (nub, sort)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (XdgDirectory (XdgCache), canonicalizePath, createDirectoryIfMissing, findExecutable, getFileSize, getModificationTime, getXdgDirectory, renameFile)
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, (<.>), (</>))
import System.IO (IOMode (WriteMode), hClose, withFile)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)

-- Each field has a length prefix to prevent ambiguous concatenation.
hashChunks :: [BS.ByteString] -> String
hashChunks = hashFields . concatMap field

field :: BS.ByteString -> [BS.ByteString]
field bytes = [BS8.pack (show (BS.length bytes) <> ":"), bytes]

-- | Some chunks with their length prefixes, as one string. A caller that
-- hashes many chunks together can hash this string.
hashField :: [BS.ByteString] -> BS.ByteString
hashField = BS.concat . concatMap field

-- | The digest of strings that have their length prefixes already:
-- @hashFields (map hashField chunks) == hashChunks (concat chunks)@.
hashFields :: [BS.ByteString] -> String
hashFields = hexBytes . SHA256.hashlazy . BL.fromChunks

-- | The SHA-256 digest of the bytes of a file, in hexadecimal. The file is
-- read in chunks, so a large file does not stay in memory.
fileDigest :: FilePath -> IO String
fileDigest path = do
  contents <- BL.readFile path
  evaluate (hexBytes (SHA256.hashlazy contents))

hexBytes :: BS.ByteString -> String
hexBytes = concatMap hex . BS.unpack
  where
    hex byte = [intToDigit (fromIntegral (byte `div` 16)), intToDigit (fromIntegral (byte `mod` 16))]

-- | The identity of the running compiler: the hash of its executable.
-- Two compilers that differ in any byte get different identities, so the
-- store never mixes the artifacts of two compilers. The identity does not
-- depend on the compiler that built this one or on a build tool.
--
-- A hash of the whole executable takes a fraction of a second. A cache file
-- keeps it for each path, size, and modification time of the executable.
--
-- A build system can set @AIHC_COMPILER_IDENTITY@ to give one identity to
-- every executable that it builds from one source, such as the compiler and
-- a test suite that links the same library. The identity is then the hash of
-- that value.
compilerBuildIdentity :: IO String
compilerBuildIdentity = do
  override <- lookupEnv compilerIdentityVariable
  case override of
    Just value | not (null value) -> pure (hashChunks [TE.encodeUtf8 (T.pack value)])
    _ -> executableBuildIdentity

-- | The environment variable that gives the compiler identity.
compilerIdentityVariable :: String
compilerIdentityVariable = "AIHC_COMPILER_IDENTITY"

executableBuildIdentity :: IO String
executableBuildIdentity = do
  path <- canonicalizePath =<< getExecutablePath
  size <- getFileSize path
  modified <- getModificationTime path
  cacheDirectory <- getXdgDirectory XdgCache ("aihc" </> "compiler-identity")
  let cachePath = cacheDirectory </> hashChunks (map (TE.encodeUtf8 . T.pack) [path, show size, show modified])
  cached <- try (BS.readFile cachePath) :: IO (Either IOException BS.ByteString)
  case cached of
    Right identity | BS.length identity == 64 -> pure (BS8.unpack identity)
    _ -> do
      contents <- BL.readFile path
      identity <- evaluate (hashChunks (BL.toChunks contents))
      -- A failed write only costs the next run the same hash again.
      _ <- try (writeCache cacheDirectory cachePath identity) :: IO (Either IOException ())
      pure identity
  where
    -- Write a whole file and then rename it, so a reader never sees a part.
    writeCache cacheDirectory cachePath identity = do
      createDirectoryIfMissing True cacheDirectory
      let temporary = cachePath <.> "tmp"
      BS.writeFile temporary (BS8.pack identity)
      renameFile temporary cachePath

-- | The canonical path of a tool, from a path or from a name on PATH.
locateTool :: FilePath -> IO FilePath
locateTool command = do
  found <- findExecutable command
  maybe (ioError (userError ("Compiler tool is absent: " <> command))) canonicalizePath found

-- | The identity of a C toolchain: the C compiler with its target
-- arguments, and the archiver. The identity comes from what the tools do,
-- not from where they are. Thus two machines with the same toolchain at
-- different paths get the same identity. A change of the toolchain at the
-- same path gives a different identity.
--
-- The identity has these parts:
--
-- * The version text of the C compiler. The line @InstalledDir@ is not
--   in it, because it is a path.
-- * The predefined macros of the C compiler for the target arguments,
--   and the macros of the standard headers of the target. These show the
--   version of the compiler, the options of a wrapper, such as
--   @-D_FORTIFY_SOURCE@, and the version of the C library.
-- * The declarations of the standard headers, without line markers. These
--   show the functions that the C library declares, which the answers of a
--   configure script depend on.
-- * The version text of the archiver. The line @Host CPU@ is not in it,
--   because it does not change an archive. If the archiver has no version
--   text, such as the @ar@ of macOS, the digest of its executable is used.
--
-- The arguments must be the arguments that select the target. They are
-- not paths of a machine, except the sysroot of a cross compiler.
--
-- The table keeps the identity of each toolchain. A change of a tool file
-- or of the environment gives a new computation.
toolchainIdentity :: ToolchainIdentities -> FilePath -> [String] -> FilePath -> IO String
toolchainIdentity (ToolchainIdentities identities) compiler arguments archiver = do
  compilerStamp <- toolStamp compiler
  archiverStamp <- toolStamp archiver
  environment <- getEnvironment
  let key = hashChunks (map (TE.encodeUtf8 . T.pack) [compiler, compilerStamp, archiver, archiverStamp, show arguments, show (sort environment)])
  modifyMVar identities $ \known ->
    case Map.lookup key known of
      Just identity -> pure (known, identity)
      Nothing -> do
        identity <- probeToolchain compiler arguments archiver
        pure (Map.insert key identity known, identity)
  where
    toolStamp path = do
      size <- getFileSize path
      modified <- getModificationTime path
      pure (show (size, modified))

-- | Toolchain identities by tool files, arguments, and environment. One
-- lock covers all computations, so that the builds that start at the same
-- time run the probe one time.
newtype ToolchainIdentities = ToolchainIdentities (MVar (Map.Map String String))

-- | An empty table.
newToolchainIdentities :: IO ToolchainIdentities
newToolchainIdentities = ToolchainIdentities <$> newMVar Map.empty

probeToolchain :: FilePath -> [String] -> FilePath -> IO String
probeToolchain compiler arguments archiver = do
  -- The runs do not use each other, and each build waits for them. Thus
  -- they run at the same time.
  ((compilerVersion, archiverVersion), (macros, declarations)) <-
    concurrently
      (concurrently (versionText compiler) (versionText archiver))
      ( concurrently
          (run compiler (arguments <> ["-dM", "-E", "-x", "c", "-"]) toolchainProbe)
          (run compiler (arguments <> ["-E", "-P", "-x", "c", "-"]) toolchainProbe)
      )
  pure
    ( hashChunks
        [ "aihc-toolchain-1",
          compilerVersion,
          outcome (fmap (BS8.unlines . sort . BS8.lines) macros),
          outcome declarations,
          archiverVersion
        ]
    )
  where
    outcome (status, output) = BS8.pack (show status) <> "\n" <> output
    versionText tool = do
      (status, output) <- run tool ["--version"] BS.empty
      case status of
        ExitSuccess | not (BS.null output) -> pure (BS8.unlines (filter keep (BS8.lines output)))
        _ -> ("digest " <>) . BS8.pack <$> fileDigest tool
    keep line = not (any (`BS.isPrefixOf` BS8.dropWhile isSpace line) ["InstalledDir:", "Host CPU:"])

-- | Run a tool with the input, and get its exit status and its output. The
-- declarations of the standard headers are a long text, so the output is a
-- byte string. The errors of the tool are not shown.
run :: FilePath -> [String] -> BS.ByteString -> IO (ExitCode, BS.ByteString)
run tool arguments input =
  withFile "/dev/null" WriteMode $ \errors ->
    withCreateProcess (proc tool arguments) {std_in = CreatePipe, std_out = CreatePipe, std_err = UseHandle errors} $ \standardInput standardOutput _ process ->
      case (standardInput, standardOutput) of
        (Just inputHandle, Just outputHandle) -> do
          -- A tool that stops early does not read its input.
          _ <- try (BS.hPut inputHandle input >> hClose inputHandle) :: IO (Either IOException ())
          output <- BS.hGetContents outputHandle
          status <- waitForProcess process
          pure (status, output)
        _ -> ioError (userError ("The compiler tool has no pipes: " <> tool))

-- | The C source of the toolchain probe. It includes the standard headers
-- that the target has. A header that a target does not have adds nothing.
-- A header that stops with an error on a target, as @sys/mman.h@ of WASI
-- does, gives the same error each time, and the exit status is a part of
-- the identity.
toolchainProbe :: BS.ByteString
toolchainProbe =
  BS8.unlines
    ( "#if defined(__has_include)"
        : concat
          [ ["#if __has_include(<" <> header <> ">)", "#include <" <> header <> ">", "#endif"]
          | header <- probeHeaders
          ]
          <> ["#endif"]
    )
  where
    probeHeaders =
      [ "limits.h",
        "stddef.h",
        "stdint.h",
        "stdio.h",
        "stdlib.h",
        "string.h",
        "errno.h",
        "math.h",
        "time.h",
        "signal.h",
        "unistd.h",
        "fcntl.h",
        "pthread.h",
        "dlfcn.h",
        "sys/types.h",
        "sys/stat.h",
        "sys/mman.h",
        "sys/socket.h"
      ]

sourceFilesHash :: FilePath -> [FilePath] -> IO String
sourceFilesHash root files = do
  chunks <- forM (sort (nub files)) $ \path -> do
    bytes <- BS.readFile path
    digest <- evaluate (SHA256.hash bytes)
    pure [TE.encodeUtf8 (T.pack (makeRelative root path)), digest]
  pure (hashChunks (concat chunks))
