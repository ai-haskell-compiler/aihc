{-# LANGUAGE OverloadedStrings #-}

-- | The reader of the optimization remark files that a build with
-- @--remarks@ writes: JSON Lines, one object for each line. The first
-- line is a header, and each other line is one remark of a System FC
-- pass. See "Aihc.Fc.Remark" and the page
-- "Optimization remarks design" of the developer manual.
module Aihc.Dev.Remarks
  ( RemarkQuery (..),
    readRemarks,
    readRemarkFile,
    nameMatches,
    recordAbout,
    queryRecords,
    renderSummary,
  )
where

import Aihc.Fc.Remark (Detail (..), RemarkRecord (..), remarkFileName)
import Data.Aeson (Value (..))
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeFileName, (</>))

-- | The remarks of a remark file, or of each remark file below a
-- directory, such as the build root of @aihc build --remarks@. The files
-- of a directory are in the order of their paths, so that two runs give
-- the same list. A directory with no remark file is an error: the build
-- did not make remarks.
readRemarks :: FilePath -> IO (Either String [RemarkRecord])
readRemarks path = do
  isDirectory <- doesDirectoryExist path
  isFile <- doesFileExist path
  if not isDirectory
    then
      if isFile
        then readRemarkFile path
        else pure (Left (path <> ": no such file or directory. Give the build root of a build with 'aihc build --remarks'."))
    else do
      files <- remarkFiles path
      if null files
        then pure (Left (path <> ": no " <> remarkFileName <> " file. Build with 'aihc build --remarks' and an optimization level above 0."))
        else fmap concat . sequence <$> traverse readRemarkFile files

-- | The remark files below a directory, in the order of their paths.
remarkFiles :: FilePath -> IO [FilePath]
remarkFiles directory = do
  entries <- List.sort <$> listDirectory directory
  concat <$> traverse visit entries
  where
    visit entry = do
      let path = directory </> entry
      isDirectory <- doesDirectoryExist path
      if isDirectory
        then remarkFiles path
        else pure [path | takeFileName path == remarkFileName]

-- | The remarks of a file. A line that is not a remark, such as the
-- header, is not in the result. The details of a remark that the file
-- gives are in the order of their keys.
readRemarkFile :: FilePath -> IO (Either String [RemarkRecord])
readRemarkFile path = do
  bytes <- BS.readFile path
  pure (concat <$> traverse decodeLine (zip [1 :: Int ..] (filter (not . BS.null) (BS8.lines bytes))))
  where
    decodeLine (number, line) =
      case Aeson.eitherDecodeStrict line >>= parseEither parseLine of
        Left message -> Left (path <> ":" <> show number <> ": " <> message)
        Right record -> Right record

parseLine :: Value -> Parser [RemarkRecord]
parseLine = withObject "remark line" $ \object -> do
  kind <- object .: "record"
  if kind /= ("remark" :: Text)
    then pure []
    else do
      detail <- object .: "detail" >>= withObject "detail" (traverse parseDetail . KeyMap.toList)
      record <-
        RemarkRecord
          <$> object .: "unit"
          <*> object .: "pass"
          <*> object .:? "phase"
          <*> object .: "step"
          <*> object .: "status"
          <*> object .: "subject"
          <*> object .: "target"
          <*> object .: "reason"
          <*> pure detail
          <*> object .: "count"
      pure [record]
  where
    parseDetail (key, value) =
      case value of
        Number _ -> (\integer -> (Key.toText key, DetailInt integer)) <$> Aeson.parseJSON value
        String text -> pure (Key.toText key, DetailText text)
        Bool flag -> pure (Key.toText key, DetailBool flag)
        _ -> fail ("the detail " <> Key.toString key <> " is not a number, a text, or a truth value")

-- | Whether a name of a remark is the name that a user gave. The user
-- can give the full name, or the end of it after a colon: the module and
-- the value, or the value alone.
nameMatches :: Text -> Text -> Bool
nameMatches wanted name = name == wanted || (":" <> wanted) `T.isSuffixOf` name

-- | Whether the subject or the target of a remark is one of the names.
recordAbout :: [Text] -> RemarkRecord -> Bool
recordAbout names record =
  any (\wanted -> nameMatches wanted (recordSubject record) || nameMatches wanted (recordTarget record)) names

-- | The remarks to keep. An empty list keeps each value of its field.
data RemarkQuery = RemarkQuery
  { -- | The packages of the subjects, such as @exe@ or @containers@.
    queryPackages :: ![Text],
    -- | The modules of the subjects, such as @Main@.
    queryModules :: ![Text],
    querySubjects :: ![Text],
    queryTargets :: ![Text],
    queryStatuses :: ![Text],
    queryPasses :: ![Text],
    queryReasons :: ![Text]
  }
  deriving (Eq, Show)

queryRecords :: RemarkQuery -> [RemarkRecord] -> [RemarkRecord]
queryRecords query = filter keep
  where
    keep record =
      among packageMatches (queryPackages query) (T.takeWhile (/= ':') (recordSubject record))
        && among (==) (queryModules query) (subjectModule (recordSubject record))
        && among nameMatches (querySubjects query) (recordSubject record)
        && among nameMatches (queryTargets query) (recordTarget record)
        && among (==) (queryStatuses query) (recordStatus record)
        -- The name of a pass can end with its phase, as in @inline grow [1]@.
        && among (\wanted name -> wanted == name || (wanted <> " [") `T.isPrefixOf` name) (queryPasses query) (recordPass record)
        && among (==) (queryReasons query) (recordReason record)
    -- The name of a top-level subject is the package, the module, and
    -- the value, with a colon between them.
    subjectModule subject = T.takeWhile (/= ':') (T.drop 1 (T.dropWhile (/= ':') subject))
    -- The identifier of a package can end with its version.
    packageMatches wanted package = wanted == package || (wanted <> "-") `T.isPrefixOf` package
    among matches wanted value = null wanted || any (`matches` value) wanted

-- | The number of sites for each pass, status, and reason, the largest
-- number first.
renderSummary :: [RemarkRecord] -> Text
renderSummary records =
  T.unlines
    [ T.justifyRight width ' ' (T.pack (show sites)) <> "  " <> pass <> ": " <> status <> " " <> reason
    | ((pass, status, reason), sites) <- rows
    ]
  where
    totals = Map.fromListWith (+) [((recordPass record, recordStatus record, recordReason record), recordCount record) | record <- records]
    rows = List.sortBy (comparing (Down . snd) <> comparing fst) (Map.toList totals)
    width = maximum (1 : [T.length (T.pack (show sites)) | (_, sites) <- rows])
