{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- | A reader for the YAML subset of the aihc test fixtures.
--
-- The reader gives the same 'Value' type as the JSON parser. It supports:
--
-- * block mappings and block sequences, also a sequence in a sequence item,
-- * plain, single-quoted, and double-quoted scalars on one or more lines,
-- * literal (@|@) and folded (@>@) block scalars with chomping and
--   indentation indicators,
-- * flow sequences and flow mappings, also on more than one line,
-- * comments, and one document with optional @---@ and @...@ markers.
--
-- The reader gives an error for anchors, aliases, tags, complex keys,
-- directives, more than one document, a tab in indentation, and a key that
-- occurs two times in a mapping.
--
-- Plain scalars use the YAML 1.2 core schema. Thus @null@ and @~@ are null,
-- @true@ and @false@ are booleans, and decimal, octal (@0o@), and
-- hexadecimal (@0x@) numbers are numbers. All other plain scalars are
-- strings. For example, @no@ and @off@ are strings, not booleans.
module Aihc.Yaml
  ( YamlError (..),
    parseYaml,
    renderYamlError,
    decodeYaml,
    readYamlFile,
    decodeYamlFile,
  )
where

import Aihc.Json.Decode (Decoder, decodeValue, renderDecodeError)
import Aihc.Json.Value (Number, Value (..), makeNumber, numberFromInteger)
import Control.Monad (ap, unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (chr, digitToInt, isDigit, isHexDigit, isOctDigit)
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

-- | A YAML error. The line and the column start at 1.
data YamlError = YamlError
  { yamlErrorLine :: !Int,
    yamlErrorColumn :: !Int,
    yamlErrorMessage :: !Text
  }
  deriving (Eq, Show)

-- | Show an error as @line L, column C: message@.
renderYamlError :: YamlError -> Text
renderYamlError err =
  "line "
    <> T.pack (show (yamlErrorLine err))
    <> ", column "
    <> T.pack (show (yamlErrorColumn err))
    <> ": "
    <> yamlErrorMessage err

-- | Read a YAML document, and decode its value.
decodeYaml :: (Value -> Decoder a) -> ByteString -> Either Text a
decodeYaml decoder bytes = do
  parsed <- first renderYamlError (parseYaml bytes)
  first renderDecodeError (decodeValue decoder parsed)

-- | Read a YAML file. An error starts with the file path.
readYamlFile :: FilePath -> IO (Either Text Value)
readYamlFile path = first (withPath path . renderYamlError) . parseYaml <$> BS.readFile path

-- | Read a YAML file, and decode its value. An error starts with the file
-- path.
decodeYamlFile :: (Value -> Decoder a) -> FilePath -> IO (Either Text a)
decodeYamlFile decoder path = first (withPath path) . decodeYaml decoder <$> BS.readFile path

withPath :: FilePath -> Text -> Text
withPath path message = T.pack path <> ": " <> message

-- | Read one YAML document.
parseYaml :: ByteString -> Either YamlError Value
parseYaml bytes = case TE.decodeUtf8' (fromMaybe bytes (BS.stripPrefix "\xEF\xBB\xBF" bytes)) of
  Left _ -> Left (YamlError 1 1 "the input is not valid UTF-8")
  Right text -> fst <$> runP document (toLines text)

-- Lines

data Line = Line
  { lineNumber :: !Int,
    -- | The number of spaces before the content.
    lineIndent :: !Int,
    -- | The text after the indentation.
    lineContent :: !Text,
    -- | The full text of the line, without the line break.
    lineRaw :: !Text,
    -- | True if a line break follows the line.
    lineBreak :: !Bool
  }

toLines :: Text -> [Line]
toLines text = zipWith3 makeLine [1 ..] parts breaks
  where
    parts = T.splitOn "\n" text
    breaks = map (const True) (drop 1 parts) ++ [False]
    makeLine number part hasBreak =
      let raw = fromMaybe part (T.stripSuffix "\r" part)
          indent = T.length (T.takeWhile (== ' ') raw)
       in Line number indent (T.drop indent raw) raw hasBreak

isBlankText :: Text -> Bool
isBlankText = T.all isSpaceOrTab

isSpaceOrTab :: Char -> Bool
isSpaceOrTab c = c == ' ' || c == '\t'

isBlank :: Line -> Bool
isBlank = isBlankText . lineRaw

isCommentLine :: Line -> Bool
isCommentLine line = "#" `T.isPrefixOf` lineContent line

isSeqItem :: Line -> Bool
isSeqItem line = content == "-" || "- " `T.isPrefixOf` content
  where
    content = lineContent line

isMarker :: Text -> Line -> Bool
isMarker marker line =
  lineIndent line == 0 && (lineContent line == marker || (marker <> " ") `T.isPrefixOf` lineContent line)

-- The parser

newtype P a = P {runP :: [Line] -> Either YamlError (a, [Line])}

instance Functor P where
  fmap f (P run) = P (fmap (\(x, rest) -> (f x, rest)) . run)

instance Applicative P where
  pure x = P (\ls -> Right (x, ls))
  (<*>) = ap

instance Monad P where
  P run >>= next = P (\ls -> run ls >>= \(x, rest) -> runP (next x) rest)

-- | Fail at a column offset from the start of the content of a line.
failAt :: Line -> Int -> Text -> P a
failAt line offset message =
  P (const (Left (YamlError (lineNumber line) (lineIndent line + offset + 1) message)))

pop :: P ()
pop = P (\ls -> Right ((), drop 1 ls))

push :: Line -> P ()
push line = P (\ls -> Right ((), line : ls))

-- | Skip blank lines and comment lines, and return the next line. The
-- function does not remove the line.
peekNode :: P (Maybe Line)
peekNode = P go
  where
    go ls = case ls of
      [] -> Right (Nothing, [])
      line : rest
        | isBlank line || isCommentLine line -> go rest
        | "\t" `T.isPrefixOf` lineContent line ->
            Left (YamlError (lineNumber line) (lineIndent line + 1) "a tab character is not allowed in indentation")
        | otherwise -> Right (Just line, ls)

document :: P Value
document = do
  start <- peekNode
  case start of
    Just line | isMarker "---" line -> do
      pop
      let rest = T.strip (T.drop 3 (lineContent line))
      unless (T.null rest || "#" `T.isPrefixOf` rest) $
        failAt line 4 "content on the '---' line is not supported"
    _ -> pure ()
  begin <- peekNode
  result <- case begin of
    Nothing -> pure Null
    Just line | isMarker "..." line || isMarker "---" line -> pure Null
    Just _ -> blockNode (-1)
  end <- peekNode
  case end of
    Nothing -> pure result
    Just line
      | isMarker "..." line -> do
          pop
          after <- peekNode
          case after of
            Nothing -> pure result
            Just other -> failAt other 0 "only one document is supported"
      | isMarker "---" line -> failAt line 0 "only one document is supported"
      | otherwise -> failAt line 0 "unexpected content: check the indentation"

-- | Read the node that starts on the next line. Its indentation must be
-- larger than the indentation of the parent.
blockNode :: Int -> P Value
blockNode parent = do
  next <- peekNode
  case next of
    Nothing -> pure Null
    Just line
      | lineIndent line <= parent -> pure Null
      | isSeqItem line -> blockSequence (lineIndent line)
      | Just _ <- mappingKey (lineContent line) -> blockMapping (lineIndent line)
      | otherwise -> do
          pop
          scalarNode parent line 0 (lineContent line)

blockSequence :: Int -> P Value
blockSequence indent = go []
  where
    go acc = do
      next <- peekNode
      case next of
        Just line
          | lineIndent line == indent && isSeqItem line -> do
              pop
              item <- sequenceItem line
              go (item : acc)
          | lineIndent line > indent -> failAt line 0 "unexpected indentation"
        _ -> pure (Array (reverse acc))
    sequenceItem line = do
      let after = T.drop 1 (lineContent line)
          spaces = T.length (T.takeWhile (== ' ') after)
          body = T.drop spaces after
          offset = 1 + spaces
      if
        | T.null body || "#" `T.isPrefixOf` body -> nestedValue indent False
        | isBlockScalarHeader body -> blockScalar indent line offset body
        | otherwise -> do
            -- Read the rest of the line as a node at its own column. Thus
            -- "- key: value" starts a mapping, and "- - item" starts a
            -- sequence.
            push line {lineIndent = lineIndent line + offset, lineContent = body}
            blockNode indent

blockMapping :: Int -> P Value
blockMapping indent = go Set.empty []
  where
    go seen acc = do
      next <- peekNode
      case next of
        Just line
          | lineIndent line == indent && not (isSeqItem line) -> case mappingKey (lineContent line) of
              Nothing -> failAt line 0 "expected a key and a colon"
              Just (key, offset) -> do
                when (key `Set.member` seen) $
                  failAt line 0 ("duplicate key " <> T.pack (show key))
                pop
                item <- mappingValue line offset
                go (Set.insert key seen) ((key, item) : acc)
          | lineIndent line > indent -> failAt line 0 "unexpected indentation"
        _ -> pure (Object (reverse acc))
    mappingValue line offset = do
      let after = T.drop offset (lineContent line)
          spaces = T.length (T.takeWhile (== ' ') after)
          body = T.drop spaces after
          column = offset + spaces
      if
        | T.null body || "#" `T.isPrefixOf` body -> nestedValue indent True
        | isBlockScalarHeader body -> blockScalar indent line column body
        | otherwise -> scalarNode indent line column body

-- | Read the value of a key or an item that is on the next lines. A
-- sequence can have the same indentation as the key of its mapping.
nestedValue :: Int -> Bool -> P Value
nestedValue indent inMapping = do
  next <- peekNode
  case next of
    Just line
      | lineIndent line > indent -> blockNode indent
      | inMapping && lineIndent line == indent && isSeqItem line -> blockSequence indent
    _ -> pure Null

-- | Find the key of a mapping entry. The result has the key and the
-- position after the colon.
mappingKey :: Text -> Maybe (Text, Int)
mappingKey content = case T.uncons content of
  Nothing -> Nothing
  Just (c, rest)
    | c == '"' || c == '\'' -> case readQuoted content [] of
        Right (key, after, 0) ->
          let spaces = T.length (T.takeWhile (== ' ') after)
              used = T.length content - T.length after
           in case T.uncons (T.drop spaces after) of
                Just (':', more) | T.null more || " " `T.isPrefixOf` more -> Just (key, used + spaces + 1)
                _ -> Nothing
        _ -> Nothing
    | c `elem` ("[]{},#&*!|>%@`?'\"" :: String) -> Nothing
    | c == '-' && (T.null rest || " " `T.isPrefixOf` rest) -> Nothing
    | otherwise -> do
        end <- plainKeyEnd (T.unpack content)
        let key = T.stripEnd (T.take end content)
        if T.null key then Nothing else Just (key, end + 1)

-- | The position of the colon after a plain key: a colon before a space or
-- the end of the line. A comment before the colon means no key.
plainKeyEnd :: String -> Maybe Int
plainKeyEnd = go 0 ' '
  where
    go _ _ [] = Nothing
    go i previous (c : rest)
      | c == ':' && endsToken rest = Just i
      | c == '#' && isSpaceOrTab previous = Nothing
      | otherwise = go (i + 1) c rest
    endsToken rest = case rest of
      [] -> True
      next : _ -> isSpaceOrTab next

-- Scalars

-- | Read a scalar that starts in a line. The column is the position of the
-- body in the content of the line.
scalarNode :: Int -> Line -> Int -> Text -> P Value
scalarNode parent line column body = case T.uncons body of
  Nothing -> pure Null
  Just (c, rest)
    | c == '"' || c == '\'' -> String <$> quotedNode line column body
    | c == '[' || c == '{' -> flowNode line column body
    | c `elem` ("&*!" :: String) -> failAt line column "anchors, aliases, and tags are not supported"
    | c `elem` ("|>" :: String) -> failAt line column "a block scalar is not allowed here"
    | c `elem` ("%@`,]}" :: String) -> failAt line column ("a plain scalar cannot start with " <> T.singleton c)
    | c `elem` ("-?:" :: String) && (T.null rest || " " `T.isPrefixOf` rest) ->
        failAt line column ("the indicator " <> T.singleton c <> " is not supported here")
    | otherwise -> plainScalar parent line column body

quotedNode :: Line -> Int -> Text -> P Text
quotedNode line column body = P $ \ls -> case readQuoted body (map lineRaw ls) of
  Left message -> Left (YamlError (lineNumber line) (lineIndent line + column + 1) message)
  Right (text, after, used) ->
    let lastLine = if used == 0 then line else ls !! (used - 1)
        trimmed = T.stripStart after
     in if T.null trimmed || "#" `T.isPrefixOf` trimmed
          then Right (text, drop used ls)
          else Left (YamlError (lineNumber lastLine) (T.length (lineRaw lastLine) - T.length after + 1) "unexpected text after a quoted scalar")

-- | Read a quoted scalar. The first text starts with the quote. The other
-- texts are the next lines. The result has the value, the text after the
-- closing quote, and the number of next lines that the scalar used.
readQuoted :: Text -> [Text] -> Either Text (Text, Text, Int)
readQuoted start more = case T.unpack start of
  '"' : rest -> go True rest more 0 []
  '\'' : rest -> go False rest more 0 []
  _ -> Left "expected a quote"
  where
    go :: Bool -> String -> [Text] -> Int -> String -> Either Text (Text, Text, Int)
    go double chars ls used acc = case chars of
      [] -> do
        -- A line break in a quoted scalar folds to a space. Each empty line
        -- folds to a line break.
        let (empties, after) = span isBlankText ls
            k = length empties
            separator = if k == 0 then " " else replicate k '\n'
        case after of
          [] -> Left "the quoted scalar has no closing quote"
          next : rest -> go double (dropWhile isSpaceOrTab (T.unpack next)) rest (used + k + 1) (separator ++ dropWhile isSpaceOrTab acc)
      '"' : rest | double -> Right (T.pack (reverse acc), T.pack rest, used)
      '\\' : rest | double -> case rest of
        [] -> case ls of
          -- An escaped line break joins the lines with no space.
          [] -> Left "the quoted scalar has no closing quote"
          next : more' -> go double (dropWhile isSpaceOrTab (T.unpack next)) more' (used + 1) acc
        _ -> do
          (c, rest') <- escape rest
          go double rest' ls used (c : acc)
      '\'' : '\'' : rest | not double -> go double rest ls used ('\'' : acc)
      '\'' : rest | not double -> Right (T.pack (reverse acc), T.pack rest, used)
      c : rest -> go double rest ls used (c : acc)
    escape chars = case chars of
      'x' : rest -> hexEscape 2 rest
      'u' : rest -> hexEscape 4 rest
      'U' : rest -> hexEscape 8 rest
      c : rest -> case lookup c simpleEscapes of
        Just value -> Right (value, rest)
        Nothing -> Left ("unknown escape \\" <> T.singleton c)
      [] -> Left "unexpected end of an escape"
    hexEscape n chars =
      let (digits, rest) = splitAt n chars
          code = foldl (\acc d -> acc * 16 + digitToInt d) 0 digits
       in if
            | length digits /= n || not (all isHexDigit digits) -> Left "an escape has too few hexadecimal digits"
            | code > 0x10FFFF || (code >= 0xD800 && code <= 0xDFFF) -> Left "an escape is not a valid Unicode scalar value"
            | otherwise -> Right (chr code, rest)
    simpleEscapes =
      [ ('0', '\0'),
        ('a', '\a'),
        ('b', '\b'),
        ('t', '\t'),
        ('\t', '\t'),
        ('n', '\n'),
        ('v', '\v'),
        ('f', '\f'),
        ('r', '\r'),
        ('e', '\ESC'),
        (' ', ' '),
        ('"', '"'),
        ('/', '/'),
        ('\\', '\\'),
        ('N', '\x85'),
        ('_', '\xA0'),
        ('L', '\x2028'),
        ('P', '\x2029')
      ]

-- | Read a plain scalar. The next lines continue the scalar if they have
-- more indentation than the parent.
plainScalar :: Int -> Line -> Int -> Text -> P Value
plainScalar parent line column body = do
  let (firstText, firstEnds) = cutComment body
  either (P . const . Left) pure (checkPlain line column firstText)
  continuation <- if firstEnds then pure [] else P (collect [])
  pure (resolvePlain (foldPlain (firstText : continuation)))
  where
    -- An empty text in the result is an empty line. The function does not
    -- remove the empty lines after the last line of the scalar.
    collect acc ls =
      let (blanks, after) = span isBlank ls
       in case after of
            next : rest
              | lineIndent next > parent && not (isCommentLine next) && not ("\t" `T.isPrefixOf` lineContent next) -> do
                  let (text, ends) = cutComment (lineContent next)
                  checkPlain next 0 text
                  let acc' = text : map (const "") blanks ++ acc
                  if ends then Right (reverse acc', rest) else collect acc' rest
            _ -> Right (reverse acc, ls)

checkPlain :: Line -> Int -> Text -> Either YamlError ()
checkPlain line column text =
  case T.breakOn ": " text of
    (before, after)
      | not (T.null after) -> failure (column + T.length before) "a plain scalar cannot contain ': '"
      | ":" `T.isSuffixOf` text -> failure (column + T.length text - 1) "a plain scalar cannot end with ':'"
      | otherwise -> Right ()
  where
    failure offset message = Left (YamlError (lineNumber line) (lineIndent line + offset + 1) message)

-- | Remove a comment from the end of a plain scalar. The flag is true if
-- the text had a comment.
cutComment :: Text -> (Text, Bool)
cutComment text = case T.breakOn " #" text of
  (before, after)
    | T.null after -> (T.strip text, False)
    | otherwise -> (T.strip before, True)

-- | Fold the lines of a plain scalar. One line break gives a space. More
-- line breaks give one line break less.
foldPlain :: [Text] -> Text
foldPlain texts = case map T.strip texts of
  [] -> ""
  first' : rest -> first' <> go rest
  where
    go ls =
      let (empties, after) = span T.null ls
       in case after of
            [] -> ""
            next : more -> (if null empties then " " else T.replicate (length empties) "\n") <> next <> go more

-- | Apply the YAML 1.2 core schema to a plain scalar.
resolvePlain :: Text -> Value
resolvePlain text
  | text `elem` ["null", "Null", "NULL", "~", ""] = Null
  | text `elem` ["true", "True", "TRUE"] = Bool True
  | text `elem` ["false", "False", "FALSE"] = Bool False
  | Just n <- readYamlNumber (T.unpack text) = Number n
  | otherwise = String text

readYamlNumber :: String -> Maybe Number
readYamlNumber text = case text of
  '0' : 'x' : digits@(_ : _) | all isHexDigit digits -> Just (numberFromInteger (readBase 16 digits))
  '0' : 'o' : digits@(_ : _) | all isOctDigit digits -> Just (numberFromInteger (readBase 8 digits))
  '-' : rest -> (\(coefficient, exponent') -> makeNumber (negate coefficient) exponent') <$> decimalParts rest
  '+' : rest -> uncurry makeNumber <$> decimalParts rest
  _ -> uncurry makeNumber <$> decimalParts text
  where
    readBase base = foldl (\acc d -> acc * base + toInteger (digitToInt d)) 0
    decimalParts :: String -> Maybe (Integer, Int)
    decimalParts s = do
      let (intPart, afterInt) = span isDigit s
      (fracPart, afterFrac) <- case afterInt of
        '.' : rest -> Just (span isDigit rest)
        _ -> Just ("", afterInt)
      if null intPart && null fracPart then Nothing else Just ()
      exponent' <- case afterFrac of
        [] -> Just 0
        e : rest
          | e == 'e' || e == 'E' -> do
              let (sign, digits) = case rest of
                    '-' : ds -> (-1, ds)
                    '+' : ds -> (1, ds)
                    _ -> (1, rest)
              if not (null digits) && all isDigit digits && length (dropWhile (== '0') digits) <= 9
                then Just (sign * read digits)
                else Nothing
        _ -> Nothing
      let digits = intPart ++ fracPart
          coefficient = if null digits then 0 else read digits :: Integer
      Just (coefficient, exponent' - length fracPart)

-- Flow collections

flowNode :: Line -> Int -> Text -> P Value
flowNode line column body = do
  joined <- P (gather body)
  case flowValue (T.unpack joined) of
    Left message -> failAt line column message
    Right (result, after)
      | null trimmed || take 1 trimmed == "#" -> pure result
      | otherwise -> failAt line column "unexpected text after a flow collection"
      where
        trimmed = dropWhile isSpaceOrTab after
  where
    -- Join the next lines until the brackets are balanced.
    gather acc ls
      | flowDepth (T.unpack acc) <= 0 = Right (acc, ls)
      | otherwise = case ls of
          [] -> Left (YamlError (lineNumber line) (lineIndent line + column + 1) "the flow collection has no end")
          next : rest
            | isBlank next || isCommentLine next -> gather acc rest
            | otherwise -> gather (acc <> " " <> T.strip (lineContent next)) rest

-- | The depth of open brackets at the end of a text. The function skips
-- quoted scalars.
flowDepth :: String -> Int
flowDepth = go 0
  where
    go depth chars = case chars of
      [] -> depth
      '"' : rest -> go depth (skipDouble rest)
      '\'' : rest -> go depth (skipSingle rest)
      c : rest
        | c == '[' || c == '{' -> go (depth + 1) rest
        | c == ']' || c == '}' -> if depth == 1 then depth - 1 else go (depth - 1) rest
        | otherwise -> go depth rest
    skipDouble chars = case chars of
      '\\' : _ : rest -> skipDouble rest
      '"' : rest -> rest
      _ : rest -> skipDouble rest
      [] -> []
    skipSingle chars = case chars of
      '\'' : '\'' : rest -> skipSingle rest
      '\'' : rest -> rest
      _ : rest -> skipSingle rest
      [] -> []

flowValue :: String -> Either Text (Value, String)
flowValue input = case dropWhile isSpaceOrTab input of
  '[' : rest -> sequenceItems [] (dropWhile isSpaceOrTab rest)
  '{' : rest -> mappingItems Set.empty [] (dropWhile isSpaceOrTab rest)
  s@(c : _) | c == '"' || c == '\'' -> do
    (text, after, _) <- readQuoted (T.pack s) []
    Right (String text, T.unpack after)
  s -> do
    let (token, after) = spanPlain s
        text = T.strip (T.pack token)
    if T.null text then Left "expected a value in a flow collection" else Right (resolvePlain text, after)
  where
    sequenceItems acc s = case s of
      ']' : rest -> Right (Array (reverse acc), rest)
      _ -> do
        (item, after) <- flowValue s
        case dropWhile isSpaceOrTab after of
          ',' : rest -> sequenceItems (item : acc) (dropWhile isSpaceOrTab rest)
          ']' : rest -> Right (Array (reverse (item : acc)), rest)
          _ -> Left "expected ',' or ']' in a flow sequence"
    mappingItems seen acc s = case s of
      '}' : rest -> Right (Object (reverse acc), rest)
      _ -> do
        (key, afterKey) <- flowKey s
        when (key `Set.member` seen) $ Left ("duplicate key " <> T.pack (show key))
        case dropWhile isSpaceOrTab afterKey of
          ':' : rest -> do
            let valueStart = dropWhile isSpaceOrTab rest
            (item, afterValue) <-
              if take 1 valueStart `elem` [",", "}"]
                then Right (Null, valueStart)
                else flowValue valueStart
            case dropWhile isSpaceOrTab afterValue of
              ',' : more -> mappingItems (Set.insert key seen) ((key, item) : acc) (dropWhile isSpaceOrTab more)
              '}' : more -> Right (Object (reverse ((key, item) : acc)), more)
              _ -> Left "expected ',' or '}' in a flow mapping"
          _ -> Left "expected ':' after a key in a flow mapping"
    flowKey s = case s of
      c : _ | c == '"' || c == '\'' -> do
        (text, after, _) <- readQuoted (T.pack s) []
        Right (text, T.unpack after)
      _ -> do
        let (token, after) = spanPlain s
            key = T.strip (T.pack token)
        if T.null key then Left "expected a key in a flow mapping" else Right (key, after)

-- | Split a plain scalar in a flow collection from the text after it.
spanPlain :: String -> (String, String)
spanPlain = go [] ' '
  where
    go acc previous chars = case chars of
      c : rest
        | c `elem` (",[]{}" :: String) -> done
        | c == ':' && endsPlain rest -> done
        | c == '#' && isSpaceOrTab previous -> done
        | otherwise -> go (c : acc) c rest
      [] -> done
      where
        done = (reverse acc, chars)
    endsPlain rest = case rest of
      [] -> True
      next : _ -> isSpaceOrTab next || next `elem` (",[]{}" :: String)

-- Block scalars

data Chomping = Strip | Clip | Keep

isBlockScalarHeader :: Text -> Bool
isBlockScalarHeader body = case T.uncons body of
  Just (c, _) -> c == '|' || c == '>'
  Nothing -> False

-- | Read a block scalar. The header is the text from the indicator to the
-- end of the line.
blockScalar :: Int -> Line -> Int -> Text -> P Value
blockScalar parent line column header = case parseHeader header of
  Left message -> failAt line column message
  Right (literal, chomping, explicit) -> P $ \ls ->
    let base = max 0 parent
        detected = case dropWhile isBlank ls of
          next : _ -> lineIndent next
          [] -> 0
        contentIndent = maybe detected (base +) explicit
        hasContent = contentIndent > parent
        inBlock next = isBlank next || (hasContent && lineIndent next >= contentIndent)
        (taken, rest) = span inBlock ls
        (trailingRev, bodyRev) = span isBlank (reverse taken)
        body = reverse bodyRev
        texts = map (\next -> if isBlank next then "" else T.drop contentIndent (lineRaw next)) body
        joined = if literal then T.intercalate "\n" texts else foldBlock texts
        lastBreak = maybe False lineBreak (lastMaybe body)
        finalBreak = if lastBreak then "\n" else ""
        keptBreaks = T.replicate (length (filter lineBreak trailingRev)) "\n"
        text = case chomping of
          Strip -> joined
          Clip -> if null body then "" else joined <> finalBreak
          Keep -> if null body then keptBreaks else joined <> finalBreak <> keptBreaks
     in Right (String text, rest)
  where
    lastMaybe xs = if null xs then Nothing else Just (last xs)

parseHeader :: Text -> Either Text (Bool, Chomping, Maybe Int)
parseHeader header = case T.unpack header of
  indicator : rest -> do
    let (flags, after) = span (`elem` ("-+123456789" :: String)) rest
        chompings = [c | c <- flags, c == '-' || c == '+']
        digits = [c | c <- flags, isDigit c]
        trimmed = dropWhile isSpaceOrTab after
    when (length chompings > 1 || length digits > 1) $ Left "the block scalar header has too many indicators"
    unless (null trimmed || (take 1 trimmed == "#" && length trimmed < length after)) $
      Left "unexpected text after a block scalar header"
    let chomping = case chompings of
          "-" -> Strip
          "+" -> Keep
          _ -> Clip
    Right (indicator == '|', chomping, digitToInt <$> safeHead digits)
  [] -> Left "expected a block scalar header"
  where
    safeHead xs = case xs of
      x : _ -> Just x
      [] -> Nothing

-- | Fold the lines of a folded block scalar. A line break between two
-- lines gives a space. A line break near a more-indented line stays.
foldBlock :: [Text] -> Text
foldBlock texts =
  let (leading, rest) = span T.null texts
   in T.replicate (length leading) "\n" <> start rest
  where
    start ls = case ls of
      [] -> ""
      first' : more -> first' <> go first' more
    go previous ls =
      let (empties, after) = span T.null ls
       in case after of
            [] -> ""
            next : more ->
              let k = length empties
                  special = moreIndented previous || moreIndented next
                  separator
                    | k == 0 = if special then "\n" else " "
                    | otherwise = T.replicate (if special then k + 1 else k) "\n"
               in separator <> next <> go next more
    moreIndented text = maybe False (isSpaceOrTab . fst) (T.uncons text)
