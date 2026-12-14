-- | Access to the data files of the package: the runtime sources that the
-- repl and the wasm engine read.
--
-- The executable holds the data files. @cbits/aihc_data_files.c@ embeds
-- them with @#embed@ while the compiler compiles that file. Thus an
-- executable that a person only builds, and then copies or runs in place,
-- finds its data files. It needs no installation.
--
-- The data directory of the generated @Paths_aihc@ module is not used. It
-- names a directory under @/usr/local@ that exists only after an
-- installation.
module Aihc.DataFiles
  ( getDataFileName,
    getDataDirectory,
  )
where

import Control.Monad (forM, forM_, unless)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Word (Word64)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr)
import Numeric (showHex)
import System.Directory
  ( XdgDirectory (XdgCache),
    createDirectoryIfMissing,
    doesFileExist,
    getFileSize,
    getXdgDirectory,
    renameFile,
  )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openBinaryTempFile)

foreign import ccall unsafe "aihc_data_file_count" fileCount :: IO Word64

foreign import ccall unsafe "aihc_data_file_path" filePath :: Word64 -> IO CString

foreign import ccall unsafe "aihc_data_file_contents" fileContents :: Word64 -> IO (Ptr CChar)

foreign import ccall unsafe "aihc_data_file_size" fileSize :: Word64 -> IO Word64

-- | Resolve a path under the data directory.
getDataFileName :: FilePath -> IO FilePath
getDataFileName name = (</> name) <$> getDataDirectory

-- | The data directory. The @aihc_datadir@ environment variable replaces
-- it. The variable points a test suite at the sources in the tree, and a
-- packaged executable at its own data. Without the variable, the directory
-- is in the cache directory of the user and has the digest of the embedded
-- files in its name. The executable writes each file that the directory
-- does not hold yet. A file is written to a temporary file first. Then a
-- rename puts the file in place, so two processes can write at the same
-- time.
getDataDirectory :: IO FilePath
getDataDirectory = do
  override <- lookupEnv "aihc_datadir"
  case override of
    Just directory | not (null directory) -> pure directory
    _ -> do
      cache <- getXdgDirectory XdgCache "aihc"
      files <- embeddedFiles
      let directory = cache </> "data" </> take 32 (hexadecimal (SHA256.hash (BS.concat (concat [[BS8.pack relative, BS.singleton 0, contents, BS.singleton 0] | (relative, contents) <- files]))))
      forM_ files $ \(relative, contents) -> writeIfDifferent (directory </> relative) contents
      pure directory

-- | Each embedded file, with its path relative to the data directory.
embeddedFiles :: IO [(FilePath, ByteString)]
embeddedFiles = do
  count <- fileCount
  forM [0 .. count - 1] $ \index -> do
    path <- filePath index >>= peekCString
    size <- fileSize index
    contents <- fileContents index >>= \start -> BS.packCStringLen (start, fromIntegral size)
    pure (path, contents)

-- | Write a file unless the file holds these contents already.
writeIfDifferent :: FilePath -> ByteString -> IO ()
writeIfDifferent path contents = do
  exists <- doesFileExist path
  current <- if exists then Just <$> getFileSize path else pure Nothing
  unless (current == Just (fromIntegral (BS.length contents))) $ do
    createDirectoryIfMissing True (takeDirectory path)
    (temporary, handle) <- openBinaryTempFile (takeDirectory path) "data.tmp"
    BS.hPut handle contents
    hClose handle
    renameFile temporary path

hexadecimal :: ByteString -> String
hexadecimal = concatMap byte . BS.unpack
  where
    byte value = (if value < 16 then "0" else "") <> showHex value ""
