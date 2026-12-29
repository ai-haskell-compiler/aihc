{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Read and write the interface files of the modules.
--
-- A build has one or more of these files for each module, and most of them are
-- small. Thus, the file handles and the conversions of the paths cost more
-- than the files. This module calls the system directly.
module Aihc.Cli.ArtifactFile
  ( readArtifactFile,
    readModuleArtifact,
    writeArtifactFile,
    writeModuleArtifact,
  )
where

import Control.Exception (bracket)
import Control.Monad (unless, when)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BU
import Data.Char (isAscii)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Foreign.Ptr (castPtr, plusPtr)
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (getFileSystemEncoding)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError, tryIOError)
import System.Posix.ByteString.FilePath (RawFilePath)
import System.Posix.Directory.ByteString (createDirectory)
import System.Posix.Files.ByteString (fileSize, getFdStatus)
import System.Posix.IO.ByteString (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdReadBuf, fdWriteBuf, openFd)

-- | Read a full file.
readArtifactFile :: FilePath -> IO BS.ByteString
readArtifactFile path = toRawPath path >>= readRawFile

-- | Read a file of a module. The arguments are the directory of the package,
-- the name of the module, and the name of the file.
readModuleArtifact :: Text -> Text -> RawFilePath -> IO BS.ByteString
readModuleArtifact directory name file = modulePath directory name file >>= readRawFile

readRawFile :: RawFilePath -> IO BS.ByteString
readRawFile rawPath =
  bracket (openFd rawPath ReadOnly defaultFileFlags {cloexec = True}) closeFd $ \file -> do
    size <- fileSize <$> getFdStatus file
    let chunk = fromIntegral size + 1
        -- A read that does not fill the buffer is at the end of the file.
        go found = do
          bytes <- BI.createUptoN chunk (\buffer -> fromIntegral <$> fdReadBuf file buffer (fromIntegral chunk))
          if BS.length bytes < chunk then pure (reverse (bytes : found)) else go (bytes : found)
    BS.concat <$> go []

-- | Write a full file. The function also makes the directory of the file.
writeArtifactFile :: FilePath -> BL.ByteString -> IO ()
writeArtifactFile path contents = toRawPath path >>= (`writeRawFile` contents)

-- | Write a file of a module. See 'readModuleArtifact'.
writeModuleArtifact :: Text -> Text -> RawFilePath -> BL.ByteString -> IO ()
writeModuleArtifact directory name file contents = modulePath directory name file >>= (`writeRawFile` contents)

writeRawFile :: RawFilePath -> BL.ByteString -> IO ()
writeRawFile rawPath contents = do
  makeDirectory (parentDirectory rawPath)
  bracket (openFd rawPath WriteOnly defaultFileFlags {creat = Just 0o666, trunc = True, cloexec = True}) closeFd $ \file -> do
    let write buffer size = when (size > 0) $ do
          written <- fdWriteBuf file buffer (fromIntegral size)
          write (buffer `plusPtr` fromIntegral written) (size - fromIntegral written)
    mapM_ (\bytes -> BU.unsafeUseAsCStringLen bytes (\(buffer, size) -> write (castPtr buffer) size)) (BL.toChunks contents)

-- | Make a directory and its parents if they do not exist.
--
-- Almost always the parent exists. Thus, try the directory alone first.
makeDirectory :: RawFilePath -> IO ()
makeDirectory directory =
  unless (BS.null directory) $
    tryIOError create >>= \case
      Right () -> pure ()
      Left problem
        | isAlreadyExistsError problem -> pure ()
        | isDoesNotExistError problem, not (BS.null (parentDirectory directory)) -> do
            makeDirectory (parentDirectory directory)
            -- A different task can make the directory at the same time.
            tryIOError create >>= either (\again -> unless (isAlreadyExistsError again) (ioError again)) pure
        | otherwise -> ioError problem
  where
    create = createDirectory directory 0o777

-- | The directory part of a path, without the separator at its end. It is
-- empty for a path without a directory and for an entry of the root.
parentDirectory :: RawFilePath -> RawFilePath
parentDirectory = BC.dropWhileEnd (== '/') . BC.dropWhileEnd (/= '/')

-- | The path of a file of a module. Each part of the name of the module is
-- a directory, as in 'Aihc.Cli.ModuleProvider.moduleNameDirectory'.
modulePath :: Text -> Text -> RawFilePath -> IO RawFilePath
modulePath directory name file = do
  rawDirectory <- rawText directory
  rawName <- rawText name
  pure (BS.concat ([part | not (BS.null rawDirectory), part <- [rawDirectory, "/"]] <> [BC.map separator rawName, "/", file]))
  where
    separator char = if char == '.' then '/' else char
    rawText text = if T.all isAscii text then pure (TE.encodeUtf8 text) else toRawPath (T.unpack text)

-- | The bytes of a path. An ASCII path has the same bytes in each encoding
-- of a file system.
toRawPath :: FilePath -> IO RawFilePath
toRawPath path
  | all isAscii path = pure (BC.pack path)
  | otherwise = do
      encoding <- getFileSystemEncoding
      Foreign.withCStringLen encoding path BS.packCStringLen
