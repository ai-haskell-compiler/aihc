-- | Lines of Lean code with indentation.
module Lean.Doc
  ( Doc,
    flat,
    isOneLine,
    indent,
    atom,
    apply,
    hang,
    parens,
    prefixed,
    suffixed,
    infixed,
    render,
  )
where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T

-- | A list of lines. It is never empty.
type Doc = [Text]

-- | All lines on one line.
flat :: Doc -> Text
flat = T.unwords . map T.strip

isOneLine :: Doc -> Bool
isOneLine doc =
  case doc of
    [line] -> T.length line <= 100
    _ -> False

indent :: Int -> Doc -> Doc
indent count = map (\line -> if T.null line then line else T.replicate count " " <> line)

parens :: Doc -> Doc
parens doc = suffixed ")" (prefixed "(" doc)

-- | Put a text before the first line. The other lines move with it.
prefixed :: Text -> Doc -> Doc
prefixed text doc =
  case doc of
    [] -> [text]
    first : rest -> (text <> first) : indent (T.length text) rest

suffixed :: Text -> Doc -> Doc
suffixed text doc =
  case reverse doc of
    [] -> [text]
    final : before -> reverse ((final <> text) : before)

-- | Parentheses for a term that is not one token or one bracket group.
atom :: Doc -> Doc
atom doc =
  case doc of
    [line] | isAtomic line -> doc
    _ -> parens doc

isAtomic :: Text -> Bool
isAtomic line = not (T.any isSpace line) && not ("!" `T.isPrefixOf` line) && not ("-" `T.isPrefixOf` line) || bracketed line

-- | Whether one bracket pair holds the full text.
bracketed :: Text -> Bool
bracketed line =
  case T.uncons line of
    Just (open, _) | open `elem` ("([{" :: String) -> closesAtEnd 0 False (T.unpack line)
    _ -> False
  where
    closesAtEnd :: Int -> Bool -> String -> Bool
    closesAtEnd depth inString characters =
      case characters of
        [] -> False
        '"' : rest -> closesAtEnd depth (not inString) rest
        character : rest
          | inString -> closesAtEnd depth inString rest
          | character `elem` ("([{" :: String) -> closesAtEnd (depth + 1) inString rest
          | character `elem` (")]}" :: String) -> if depth == 1 then null rest else closesAtEnd (depth - 1) inString rest
          | otherwise -> closesAtEnd depth inString rest

-- | A function and its arguments.
apply :: Doc -> [Doc] -> Doc
apply function arguments
  | null arguments = function
  | all isOneLine parts && T.length joined <= 100 = [joined]
  | otherwise = atom function <> indent 2 (concatMap atom arguments)
  where
    parts = atom function : map atom arguments
    joined = T.unwords (concat parts)

-- | A header, and a body on the same line when it fits.
hang :: Text -> Doc -> Doc
hang header body
  | isOneLine body && T.length header + T.length (T.concat body) < 100 = [header <> " " <> T.concat body]
  | otherwise = header : indent 2 body

-- | Two operands around an operator.
infixed :: Text -> Doc -> Doc -> Doc
infixed operator left right
  | isOneLine left && isOneLine right && T.length joined <= 100 = [joined]
  | otherwise = suffixed (" " <> operator) (atom left) <> indent 2 (atom right)
  where
    joined = T.unwords (concat [atom left, [operator], atom right])

render :: Doc -> Text
render = T.unlines
