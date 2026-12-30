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
    writeArtifactFileAtomically,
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
import Foreign.C.Error (eEXIST, eNOENT, eOK, getErrno)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (castPtr, plusPtr)
import GHC.Foreign qualified as Foreign
import GHC.IO.Encoding (getFileSystemEncoding)
import System.Posix.ByteString.FilePath (RawFilePath)
import System.Posix.Directory.ByteString (createDirectory)
import System.Posix.Files.ByteString (fileSize, getFdStatus, rename)
import System.Posix.IO.ByteString (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, fdReadBuf, fdWriteBuf, openFd)
import System.Posix.Types (CMode (..))

-- | Read a full file.
readArtifactFile :: FilePath -> IO BS.ByteString
readArtifactFile path = toRawPath path >>= readRawFile

-- | Read a file of a module. The arguments are the directory of the package,
-- the name of the module, and the name of the file.
readModuleArtifact :: Text -> Text -> RawFilePath -> IO BS.ByteString
readModuleArtifact directory name file = do
  moduleDirectory <- modulePath directory name
  readRawFile (BS.concat [moduleDirectory, "/", file])

readRawFile :: RawFilePath -> IO BS.ByteString
readRawFile rawPath =
  bracket (openFd rawPath ReadOnly defaultFileFlags {cloexec = True}) closeFd $ \file -> do
    -- Most files are smaller than this. Then the size is not necessary.
    start <- BI.createAndTrim firstChunk (readChunk file firstChunk)
    if BS.length start < firstChunk
      then pure start
      else do
        size <- fileSize <$> getFdStatus file
        let chunk = max 1 (fromIntegral size - firstChunk) + 1
            -- A read that does not fill the buffer is at the end of the file.
            go found = do
              bytes <- BI.createUptoN chunk (readChunk file chunk)
              if BS.length bytes < chunk then pure (reverse (bytes : found)) else go (bytes : found)
        BS.concat <$> go [start]
  where
    firstChunk = 2048
    readChunk file size buffer = fromIntegral <$> fdReadBuf file buffer (fromIntegral size)

-- | Write a full file. The function also makes the directory of the file.
writeArtifactFile :: FilePath -> BL.ByteString -> IO ()
writeArtifactFile path contents = toRawPath path >>= (`writeRawFile` contents)

-- | Write a full file and then rename it. Thus, a reader never sees a part
-- of the file.
writeArtifactFileAtomically :: FilePath -> BL.ByteString -> IO ()
writeArtifactFileAtomically path contents = do
  rawPath <- toRawPath path
  let temporary = rawPath <> ".tmp"
  writeRawFile temporary contents
  rename temporary rawPath

-- | Write a file of a module. See 'readModuleArtifact'.
writeModuleArtifact :: Text -> Text -> RawFilePath -> BL.ByteString -> IO ()
writeModuleArtifact directory name file contents = do
  moduleDirectory <- modulePath directory name
  writeRawFileIn moduleDirectory (BS.concat [moduleDirectory, "/", file]) contents

writeRawFile :: RawFilePath -> BL.ByteString -> IO ()
writeRawFile rawPath = writeRawFileIn (parentDirectory rawPath) rawPath

-- | The arguments are the directory of the file, the path of the file, and
-- the contents.
writeRawFileIn :: RawFilePath -> RawFilePath -> BL.ByteString -> IO ()
writeRawFileIn directory rawPath contents = do
  makeDirectory directory
  bracket (openFd rawPath WriteOnly defaultFileFlags {creat = Just 0o666, trunc = True, cloexec = True}) closeFd $ \file -> do
    let write buffer size = when (size > 0) $ do
          written <- fdWriteBuf file buffer (fromIntegral size)
          write (buffer `plusPtr` fromIntegral written) (size - fromIntegral written)
    mapM_ (\bytes -> BU.unsafeUseAsCStringLen bytes (\(buffer, size) -> write (castPtr buffer) size)) (BL.toChunks contents)

-- | Make a directory and its parents if they do not exist.
--
-- Almost always the parent exists. Thus, try the directory alone first. Many
-- directories exist, because a module below made them. An exception for each
-- of them costs more than the system call.
makeDirectory :: RawFilePath -> IO ()
makeDirectory directory =
  unless (BS.null directory) $ do
    failure <- create
    unless (isMade failure) $ do
      when (failure == eNOENT) (makeDirectory (parentDirectory directory))
      again <- create
      -- This call reports the error.
      unless (isMade again) (createDirectory directory 0o777)
  where
    create = do
      status <- BS.useAsCString directory (`c_mkdir` 0o777)
      if status == 0 then pure eOK else getErrno
    -- A different task can make the directory at the same time.
    isMade failure = failure == eOK || failure == eEXIST

foreign import ccall unsafe "mkdir" c_mkdir :: CString -> CMode -> IO CInt

-- | The directory part of a path, without the separator at its end. It is
-- empty for a path without a directory and for an entry of the root.
parentDirectory :: RawFilePath -> RawFilePath
parentDirectory = BC.dropWhileEnd (== '/') . BC.dropWhileEnd (/= '/')

-- | The directory of the files of a module. Each part of the name of the module is
-- a directory, as in 'Aihc.Cli.ModuleProvider.moduleNameDirectory'.
--
-- The path of the directory is a text, because a caller uses one directory
-- for many modules, and the conversion of a list of characters is slow.
modulePath :: Text -> Text -> IO RawFilePath
modulePath directory name = do
  rawDirectory <- encoded directory
  rawName <- encoded name
  let nameDirectory = BC.map (\char -> if char == '.' then '/' else char) rawName
  pure (if BS.null rawDirectory then nameDirectory else BS.concat [rawDirectory, "/", nameDirectory])
  where
    encoded text = if T.isAscii text then pure (TE.encodeUtf8 text) else toRawPath (T.unpack text)

-- | The bytes of a path. An ASCII path has the same bytes in each encoding
-- of a file system.
toRawPath :: FilePath -> IO RawFilePath
toRawPath path
  | all isAscii path = pure (BC.pack path)
  | otherwise = do
      encoding <- getFileSystemEncoding
      Foreign.withCStringLen encoding path BS.packCStringLen
