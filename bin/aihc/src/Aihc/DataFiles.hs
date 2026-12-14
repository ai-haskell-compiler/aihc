-- | Access to the data files of the package: the runtime sources that the
-- repl and the wasm engine read.
--
-- The executable holds the data files. @scripts/embed-data-files.sh@ writes
-- them into a C file as one archive, and the library compiles that file.
-- Thus an executable that a person only builds, and then copies or runs in
-- place, finds its data files. It needs no installation.
--
-- The data directory of the generated @Paths_aihc@ module is not used. It
-- names a directory under @/usr/local@ that exists only after an
-- installation.
module Aihc.DataFiles
  ( getDataFileName,
    getDataDirectory,
  )
where

import Control.Monad (forM_, unless)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.Word (Word64, Word8)
import Foreign.C.Types (CChar)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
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
import System.IO.Unsafe (unsafePerformIO)

foreign import ccall "&aihc_data_files" archiveStart :: Ptr Word8

foreign import ccall "&aihc_data_files_size" archiveSizeCell :: Ptr Word64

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
      let directory = cache </> "data" </> take 32 (hexadecimal (SHA256.hash embeddedArchive))
      forM_ embeddedFiles $ \(relative, contents) -> writeIfDifferent (directory </> relative) contents
      pure directory

-- | The archive in the executable.
embeddedArchive :: ByteString
embeddedArchive = unsafePerformIO $ do
  size <- peek archiveSizeCell
  BS.packCStringLen (castPtr archiveStart :: Ptr CChar, fromIntegral size)
{-# NOINLINE embeddedArchive #-}

-- | Each file of the archive, with its path relative to the data
-- directory. A file is its path, a NUL byte, its size in decimal, a NUL
-- byte, and its contents.
embeddedFiles :: [(FilePath, ByteString)]
embeddedFiles = go embeddedArchive
  where
    go bytes
      | BS.null bytes = []
      | otherwise =
          case BS.break (== 0) bytes of
            (path, afterPath) ->
              case BS.break (== 0) (BS.drop 1 afterPath) of
                (sizeText, afterSize)
                  | Just (size, _) <- BS8.readInt sizeText ->
                      let (contents, rest) = BS.splitAt size (BS.drop 1 afterSize)
                       in (BS8.unpack path, contents) : go rest
                _ -> error "The data files in the executable are not valid"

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
