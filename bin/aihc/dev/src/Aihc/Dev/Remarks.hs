{-# LANGUAGE OverloadedStrings #-}

-- | The optimization remark file of @aihc-dev@: JSON Lines, one object
-- for each line. The first line is a header, and each other line is one
-- remark of a System FC pass. See "Aihc.Fc.Remark" and the page
-- "Optimization remarks design" of the developer manual.
module Aihc.Dev.Remarks
  ( RemarkHeader (..),
    RemarkQuery (..),
    remarkSchema,
    encodeHeader,
    encodeRecord,
    readRemarkFile,
    nameMatches,
    recordAbout,
    queryRecords,
    renderSummary,
  )
where

import Aihc.Fc.Remark (Detail (..), RemarkRecord (..))
import Data.Aeson (Value (..), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Encoding qualified as Encoding
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither, withObject, (.:), (.:?))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T

-- | The version of the file format. A change that a reader must know
-- about gives a new number.
remarkSchema :: Int
remarkSchema = 1

-- | What the first line of a file says about the run.
data RemarkHeader = RemarkHeader
  { headerLevel :: !Text,
    headerInputs :: ![Text]
  }
  deriving (Eq, Show)

-- | The header line, without the line end.
encodeHeader :: RemarkHeader -> BL.ByteString
encodeHeader header =
  Encoding.encodingToLazyByteString
    ( Aeson.pairs
        ( "record" .= ("header" :: Text)
            <> "schema" .= remarkSchema
            <> "level" .= headerLevel header
            <> "inputs" .= headerInputs header
        )
    )

-- | The line of one remark, without the line end. The keys are in a
-- fixed order, so that two runs give the same bytes.
encodeRecord :: RemarkRecord -> BL.ByteString
encodeRecord record =
  Encoding.encodingToLazyByteString
    ( Aeson.pairs
        ( "record" .= ("remark" :: Text)
            <> "pass" .= recordPass record
            <> maybe mempty ("phase" .=) (recordPhase record)
            <> "step" .= recordStep record
            <> "status" .= recordStatus record
            <> "subject" .= recordSubject record
            <> "target" .= recordTarget record
            <> "reason" .= recordReason record
            <> Encoding.pair "detail" (Aeson.pairs (foldMap detailPair (recordDetail record)))
            <> "count" .= recordCount record
        )
    )
  where
    detailPair (key, value) =
      case value of
        DetailInt number -> Key.fromText key .= number
        DetailText text -> Key.fromText key .= text
        DetailBool flag -> Key.fromText key .= flag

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
          <$> object .: "pass"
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
  { querySubjects :: ![Text],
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
      among nameMatches (querySubjects query) (recordSubject record)
        && among nameMatches (queryTargets query) (recordTarget record)
        && among (==) (queryStatuses query) (recordStatus record)
        -- The name of a pass can end with its phase, as in @inline grow [1]@.
        && among (\wanted name -> wanted == name || (wanted <> " [") `T.isPrefixOf` name) (queryPasses query) (recordPass record)
        && among (==) (queryReasons query) (recordReason record)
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
