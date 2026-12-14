-- |
-- Module      : Aihc.Cli.LineEdit
-- Description : A small line editor for the REPL
--
-- The editor reads one line from a terminal. It puts the terminal in raw
-- mode while it reads the line, and it sets the terminal back to its
-- earlier mode after the line. The editor has these keys:
--
-- * Left and Right, or Ctrl-B and Ctrl-F, move the cursor one character.
-- * Ctrl-Left and Ctrl-Right, or Alt-B and Alt-F, move the cursor one word.
-- * Home and End, or Ctrl-A and Ctrl-E, move the cursor to the start or the
--   end of the line.
-- * Up and Down, or Ctrl-P and Ctrl-N, show an earlier or a later line of
--   the history.
-- * Backspace removes the character before the cursor. Delete removes the
--   character at the cursor.
-- * Ctrl-K removes the text after the cursor. Ctrl-U removes the text
--   before the cursor. Ctrl-W removes the word before the cursor.
-- * Ctrl-L clears the screen.
-- * Ctrl-C stops the line and gives an empty line.
-- * Ctrl-D on an empty line gives the end of the input. On a line with
--   text, Ctrl-D removes the character at the cursor.
-- * Tab adds spaces up to the next column that is a multiple of 8. A
--   Haskell layout counts a tab in the same way.
--
-- The history is in memory only. Each session starts with an empty history.
--
-- The editor counts one column for each character. A character that uses
-- two columns, such as a wide East Asian character, can thus put the cursor
-- in an incorrect column.
module Aihc.Cli.LineEdit
  ( LineEditor,
    newLineEditor,
    readEditedLine,
  )
where

import Aihc.Cli.Terminal (terminalSize)
import Control.Exception (bracket, try)
import Data.Char (isAlphaNum, isControl, isDigit)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as T
import System.IO (hFlush, hGetChar, hPutStr, stdin, stdout)
import System.IO.Error (isEOFError)
import System.Posix.IO (stdInput)
import System.Posix.Terminal
  ( TerminalAttributes,
    TerminalMode (..),
    TerminalState (..),
    getTerminalAttributes,
    setTerminalAttributes,
    withMinInput,
    withTime,
    withoutMode,
  )

-- | The state of the editor between lines. It keeps the history.
newtype LineEditor = LineEditor (IORef [Text])

-- | Make an editor with an empty history.
newLineEditor :: IO LineEditor
newLineEditor = LineEditor <$> newIORef []

-- | Show the prompt and read one line from the terminal on the standard
-- input. The result is 'Nothing' at the end of the input.
readEditedLine :: LineEditor -> Text -> IO (Maybe Text)
readEditedLine (LineEditor historyRef) prompt = do
  history <- readIORef historyRef
  result <- withRawTerminal (editLoop (T.unpack prompt) (initialState history))
  case result of
    Just line
      | not (T.null (T.strip line)) && take 1 history /= [line] ->
          modifyIORef' historyRef (line :)
    _ -> pure ()
  pure result

-- | Run an action with the terminal on the standard input in raw mode. The
-- terminal gets its earlier mode back after the action, also when the
-- action throws an exception.
withRawTerminal :: IO a -> IO a
withRawTerminal action =
  bracket (getTerminalAttributes stdInput) restore $ \original -> do
    setTerminalAttributes stdInput (rawMode original) Immediately
    action
  where
    restore original = setTerminalAttributes stdInput original Immediately

-- | The raw mode: no echo, no line processing, and no signal keys. A read
-- gives each byte when it arrives. The terminal keeps its output processing,
-- so a newline in the output still starts a new line.
rawMode :: TerminalAttributes -> TerminalAttributes
rawMode attributes =
  foldl
    withoutMode
    (withTime (withMinInput attributes 1) 0)
    [ProcessInput, EnableEcho, KeyboardInterrupts, ExtendedFunctions, StartStopOutput]

-- | The line and the position of the cursor in the line, and the history.
data EditState = EditState
  { -- | The characters before the cursor, in reverse order.
    stateBefore :: [Char],
    -- | The characters at and after the cursor.
    stateAfter :: [Char],
    -- | The earlier lines of the history. The latest line is first.
    stateOlder :: [Text],
    -- | The lines that the editor showed before the current line. The line
    -- nearest to the current line is first.
    stateNewer :: [Text]
  }

-- | An empty line with a history.
initialState :: [Text] -> EditState
initialState history = EditState [] [] history []

-- | The text of the line.
stateLine :: EditState -> Text
stateLine state = T.pack (reverse (stateBefore state) ++ stateAfter state)

-- | Put a line in the state, with the cursor at the end of the line.
setLine :: Text -> EditState -> EditState
setLine line state = state {stateBefore = reverse (T.unpack line), stateAfter = []}

-- | A key of the terminal.
data Key
  = KeyChar !Char
  | KeyEnter
  | KeyTab
  | KeyBackspace
  | KeyDelete
  | KeyLeft
  | KeyRight
  | KeyWordLeft
  | KeyWordRight
  | KeyHome
  | KeyEnd
  | KeyUp
  | KeyDown
  | KeyKillEnd
  | KeyKillStart
  | KeyKillWord
  | KeyClear
  | KeyCancel
  | KeyEndOfInput
  | KeyOther

-- | Read one key from the standard input. The result is 'Nothing' at the
-- end of the input.
readKey :: IO (Maybe Key)
readKey = do
  first <- readChar
  case first of
    Nothing -> pure Nothing
    Just '\ESC' -> Just <$> readEscape
    Just c -> pure (Just (controlKey c))
  where
    readEscape = do
      next <- readChar
      case next of
        Just '[' -> readControlSequence []
        Just 'O' -> maybe KeyOther (finalKey []) <$> readChar
        Just 'b' -> pure KeyWordLeft
        Just 'f' -> pure KeyWordRight
        _ -> pure KeyOther
    -- A control sequence is parameter characters and then one final
    -- character in the range from @\@@ to @~@.
    readControlSequence parameters = do
      next <- readChar
      case next of
        Just c
          | c >= '@' && c <= '~' -> pure (finalKey (reverse parameters) c)
          | otherwise -> readControlSequence (c : parameters)
        Nothing -> pure KeyOther

-- | The key of a control character or of a printable character.
controlKey :: Char -> Key
controlKey c = case c of
  '\r' -> KeyEnter
  '\n' -> KeyEnter
  '\t' -> KeyTab
  '\DEL' -> KeyBackspace
  '\b' -> KeyBackspace
  '\SOH' -> KeyHome
  '\ENQ' -> KeyEnd
  '\STX' -> KeyLeft
  '\ACK' -> KeyRight
  '\DLE' -> KeyUp
  '\SO' -> KeyDown
  '\v' -> KeyKillEnd
  '\NAK' -> KeyKillStart
  '\ETB' -> KeyKillWord
  '\f' -> KeyClear
  '\ETX' -> KeyCancel
  '\EOT' -> KeyEndOfInput
  _
    | isControl c -> KeyOther
    | otherwise -> KeyChar c

-- | The key of the parameters and the final character of a control
-- sequence.
finalKey :: [Char] -> Char -> Key
finalKey parameters final = case final of
  'A' -> KeyUp
  'B' -> KeyDown
  'C' | modified -> KeyWordRight
  'C' -> KeyRight
  'D' | modified -> KeyWordLeft
  'D' -> KeyLeft
  'H' -> KeyHome
  'F' -> KeyEnd
  '~' -> case takeWhile isDigit parameters of
    "1" -> KeyHome
    "7" -> KeyHome
    "4" -> KeyEnd
    "8" -> KeyEnd
    "3" -> KeyDelete
    _ -> KeyOther
  _ -> KeyOther
  where
    -- A sequence such as @1;5C@ has a modifier key, such as Ctrl or Alt.
    modified = ';' `elem` parameters

-- | Read one character from the standard input. The result is 'Nothing' at
-- the end of the input.
readChar :: IO (Maybe Char)
readChar = do
  result <- try (hGetChar stdin)
  case result of
    Right c -> pure (Just c)
    Left e
      | isEOFError e -> pure Nothing
      | otherwise -> ioError e

-- | What a key does to the line.
data Action
  = Continue !EditState
  | Finish !(Maybe Text)
  | ClearScreen
  | Cancel

-- | Apply one key to the state.
applyKey :: Key -> EditState -> Action
applyKey key state@(EditState before after older newer) = case key of
  KeyChar c -> Continue state {stateBefore = c : before}
  KeyTab -> Continue state {stateBefore = replicate (8 - length before `mod` 8) ' ' ++ before}
  KeyEnter -> Finish (Just (stateLine state))
  KeyBackspace -> Continue state {stateBefore = drop 1 before}
  KeyDelete -> Continue state {stateAfter = drop 1 after}
  KeyLeft -> case before of
    c : rest -> Continue state {stateBefore = rest, stateAfter = c : after}
    [] -> Continue state
  KeyRight -> case after of
    c : rest -> Continue state {stateBefore = c : before, stateAfter = rest}
    [] -> Continue state
  KeyWordLeft ->
    let (spaces, rest) = span (not . isWordChar) before
        (word, rest') = span isWordChar rest
     in Continue state {stateBefore = rest', stateAfter = reverse (spaces ++ word) ++ after}
  KeyWordRight ->
    let (spaces, rest) = span (not . isWordChar) after
        (word, rest') = span isWordChar rest
     in Continue state {stateBefore = reverse (spaces ++ word) ++ before, stateAfter = rest'}
  KeyHome -> Continue state {stateBefore = [], stateAfter = reverse before ++ after}
  KeyEnd -> Continue state {stateBefore = reverse after ++ before, stateAfter = []}
  KeyUp -> case older of
    line : rest -> Continue (setLine line state {stateOlder = rest, stateNewer = stateLine state : newer})
    [] -> Continue state
  KeyDown -> case newer of
    line : rest -> Continue (setLine line state {stateOlder = stateLine state : older, stateNewer = rest})
    [] -> Continue state
  KeyKillEnd -> Continue state {stateAfter = []}
  KeyKillStart -> Continue state {stateBefore = []}
  KeyKillWord ->
    let rest = dropWhile isWordChar (dropWhile (not . isWordChar) before)
     in Continue state {stateBefore = rest}
  KeyClear -> ClearScreen
  KeyCancel -> Cancel
  KeyEndOfInput
    | null before && null after -> Finish Nothing
    | otherwise -> Continue state {stateAfter = drop 1 after}
  KeyOther -> Continue state
  where
    isWordChar c = isAlphaNum c || c == '_' || c == '\''

-- | Read keys and show the line after each key, until a key finishes the
-- line.
editLoop :: String -> EditState -> IO (Maybe Text)
editLoop prompt start = do
  row <- render prompt start 0
  go start row
  where
    go state row = do
      key <- readKey
      case maybe (Finish Nothing) (`applyKey` state) key of
        Continue next -> render prompt next row >>= go next
        ClearScreen -> do
          write "\ESC[H\ESC[2J"
          render prompt state 0 >>= go state
        Cancel -> do
          moveToEnd prompt state row "^C"
          pure (Just T.empty)
        Finish result -> do
          moveToEnd prompt state row ""
          pure result

-- | Show the prompt and the line, and put the cursor at its position. The
-- argument is the row of the cursor from the first row of the prompt
-- before this call. The result is the row of the cursor after the call.
render :: String -> EditState -> Int -> IO Int
render prompt state oldRow = do
  width <- terminalWidth
  let text = prompt ++ reverse (stateBefore state) ++ stateAfter state
      total = length text
      cursor = length prompt + length (stateBefore state)
      -- When the text fills the last row, the terminal keeps the cursor on
      -- that row until the next character. A new line puts the cursor on
      -- the next row, as the calculation below expects.
      wrap = if total `mod` width == 0 then "\r\n" else ""
      endRow = total `div` width
      cursorRow = cursor `div` width
      cursorColumn = cursor `mod` width
  write
    ( moveUp oldRow
        ++ "\r"
        ++ text
        ++ wrap
        ++ "\ESC[J"
        ++ moveUp (endRow - cursorRow)
        ++ "\r"
        ++ moveRight cursorColumn
    )
  pure cursorRow

-- | Put the cursor after the end of the line, write a text, and start a new
-- line.
moveToEnd :: String -> EditState -> Int -> String -> IO ()
moveToEnd prompt state row suffix = do
  width <- terminalWidth
  let total = length prompt + length (stateBefore state) + length (stateAfter state)
      -- 'render' always puts a full last row in the output, so the end of
      -- the line is on this row.
      endRow = total `div` width
  write (moveDown (endRow - row) ++ "\r" ++ moveRight (total `mod` width) ++ suffix ++ "\r\n")

-- | The number of columns of the terminal on the standard output.
terminalWidth :: IO Int
terminalWidth = max 1 . fst <$> terminalSize stdout

moveUp :: Int -> String
moveUp n = if n > 0 then "\ESC[" ++ show n ++ "A" else ""

moveDown :: Int -> String
moveDown n = if n > 0 then "\ESC[" ++ show n ++ "B" else ""

moveRight :: Int -> String
moveRight n = if n > 0 then "\ESC[" ++ show n ++ "C" else ""

-- | Write a text to the standard output and flush it.
write :: String -> IO ()
write text = hPutStr stdout text >> hFlush stdout
