module FileInputChecks (fileInputChecks) where

import Control.Exception (try)
import Control.Monad (replicateM)
import System.Environment (getExecutablePath)
import System.IO
  ( Handle,
    IOMode (ReadMode, WriteMode),
    hGetChar,
    hGetContents,
    hGetLine,
    hIsEOF,
    hPutStr,
    hSetBinaryMode,
    hSetEncoding,
    latin1,
    openBinaryFile,
    readFile',
    withBinaryFile,
    withFile,
  )

fileInputChecks :: IO Bool
fileInputChecks = do
  executable <- getExecutablePath
  let path = executable ++ ".file-input"
  sizes <- mapM (checkSize path) [0, 8191, 8192, 8193, 16385]
  if and sizes then pure () else error "file input size check failed"
  let text = replicate 8191 'x' ++ "λ界🙂\n" ++ replicate 8193 'y'
  writeFile path text
  lazy <- readFile path
  strict <- readFile' path
  line <- withFile path ReadMode hGetLine
  characters <- withFile path ReadMode $ \handle -> do
    result <- replicateM (length text) (hGetChar handle)
    end <- hIsEOF handle
    pure (result == text && end)
  -- The lazy read must end before a write, because GHC locks the file.
  textOk <- pure $! (lazy == text && strict == text && line == replicate 8191 'x' ++ "λ界🙂" && characters)
  binary <- binaryChecks path
  errors <- openErrorChecks path
  lineLoop <- lineLoopChecks path
  pure (textOk && binary && errors && lineLoop)

-- | A loop of hIsEOF and hGetLine reads all the lines. Each line has 8
-- bytes, so a line ends at the end of the 8192-byte buffer. Before, hIsEOF
-- filled that full buffer at its end, read zero bytes, and gave True after
-- 1024 lines.
lineLoopChecks :: FilePath -> IO Bool
lineLoopChecks path = do
  let lines' = replicate 3000 "1234567"
  writeFile path (concatMap (++ "\n") lines')
  found <- withFile path ReadMode readLines
  pure (found == lines')
  where
    readLines handle = do
      end <- hIsEOF handle
      if end
        then pure []
        else do
          line <- hGetLine handle
          rest <- readLines handle
          pure (line : rest)

-- | As in GHC, a binary or Latin-1 handle has one character for each byte.
-- Before, each handle used UTF-8, and a byte that was not UTF-8 became
-- U+FFFD.
binaryChecks :: FilePath -> IO Bool
binaryChecks path = do
  writeFile path "a\233\n"
  bytes <- withBinaryFile path ReadMode readAll
  withBinaryFile path WriteMode (`hPutStr` "\255\x3b1")
  raw <- withFile path ReadMode $ \handle -> do
    hSetBinaryMode handle True
    readAll handle
  latin <- withFile path ReadMode $ \handle -> do
    hSetEncoding handle latin1
    hGetLine handle
  pure (bytes == "a\195\169\n" && raw == "\255\177" && latin == "\255\177")

-- | Read the rest of the input before the handle closes.
readAll :: Handle -> IO String
readAll handle = do
  contents <- hGetContents handle
  length contents `seq` pure contents

-- | As in GHC, an open error names the open function and the file, and a
-- directory is an error of the open.
openErrorChecks :: FilePath -> IO Bool
openErrorChecks path = do
  missing <- try (openBinaryFile (path ++ ".missing") ReadMode)
  directory <- try (openBinaryFile "." ReadMode)
  pure
    ( failureText missing == path ++ ".missing: openBinaryFile: does not exist (No such file or directory)"
        && failureText directory == ".: openBinaryFile: inappropriate type (is a directory)"
    )

failureText :: Either IOError a -> String
failureText (Left failure) = show failure
failureText (Right _) = "no error"

checkSize :: FilePath -> Int -> IO Bool
checkSize path size = do
  let text = replicate size 'x'
  writeFile path text
  lazy <- readFile path
  strict <- readFile' path
  if lazy == text && strict == text then pure True else pure False
