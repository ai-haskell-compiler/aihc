-- | The lexer and the parser of the surface language.
module Cubical.Parser
  ( parseProgram,
  )
where

import Cubical.Core (Mode (..), Name)
import Cubical.Surface
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import Data.List (isPrefixOf)

data Token
  = Word String
  | Number Int
  | Symbol String
  | EndOfFile
  deriving (Eq)

type Located = (Position, Token)

describe :: Token -> String
describe token =
  case token of
    Word text -> "`" <> text <> "`"
    Number value -> "`" <> show value <> "`"
    Symbol text -> "`" <> text <> "`"
    EndOfFile -> "the end of the file"

type Failure = (Position, String)

-- | Split the text into tokens. A comment starts with two hyphens.
tokenize :: String -> Either Failure [Located]
tokenize = go (Position 1 1)
  where
    go position text =
      case text of
        [] -> Right [(position, EndOfFile)]
        '\n' : rest -> go (Position (positionLine position + 1) 1) rest
        '-' : '-' : rest -> go position (dropWhile (/= '\n') rest)
        character : rest
          | isSpace character -> go (advance 1 position) rest
          | isAlpha character || character == '_' ->
              let (word, after) = span isWord text in token (Word word) (length word) after
          | isDigit character ->
              let (digits, after) = span isDigit text in token (Number (read digits)) (length digits) after
          | found : _ <- filter (`isPrefixOf` text) symbols ->
              token (Symbol found) (length found) (drop (length found) text)
          | otherwise -> Left (position, "The character `" <> [character] <> "` has no meaning.")
      where
        token value count after = ((position, value) :) <$> go (advance count position) after
    advance count (Position line column) = Position line (column + count)
    isWord character = isAlphaNum character || character `elem` ['_', '\'']
    symbols = [":=", "->", ".1", ".2", "(", ")", "{", "}", "[", "]", ":", "=", ".", ",", ";", "\\", "|", "*", "<", ">"]

keywords :: [String]
keywords = ["data", "def", "erased", "univalent", "partial", "eval", "run", "elim", "return", "coe", "hcom", "Glue", "glue", "unglue", "Path", "refl", "U"]

newtype Parser a = Parser {runParser :: [Located] -> Either Failure (a, [Located])}

instance Functor Parser where
  fmap change (Parser run) = Parser $ \tokens -> do
    (value, rest) <- run tokens
    Right (change value, rest)

instance Applicative Parser where
  pure value = Parser $ \tokens -> Right (value, tokens)
  Parser runFunction <*> Parser runArgument = Parser $ \tokens -> do
    (function, rest) <- runFunction tokens
    (argument, rest') <- runArgument rest
    Right (function argument, rest')

instance Monad Parser where
  Parser run >>= next = Parser $ \tokens -> do
    (value, rest) <- run tokens
    runParser (next value) rest

-- | The tokens that follow. The list always ends with 'EndOfFile'.
upcoming :: Parser [Token]
upcoming = Parser $ \tokens -> Right (map snd tokens, tokens)

peek :: Parser Token
peek = Parser $ \tokens ->
  case tokens of
    (_, token) : _ -> Right (token, tokens)
    [] -> Right (EndOfFile, tokens)

here :: Parser Position
here = Parser $ \tokens ->
  case tokens of
    (position, _) : _ -> Right (position, tokens)
    [] -> Right (Position 1 1, tokens)

skip :: Parser ()
skip = Parser $ \tokens -> Right ((), drop 1 tokens)

expected :: String -> Parser a
expected what = do
  position <- here
  token <- peek
  Parser $ \_ -> Left (position, "Expected " <> what <> ", found " <> describe token <> ".")

symbol :: String -> Parser ()
symbol text = do
  token <- peek
  if token == Symbol text then skip else expected ("`" <> text <> "`")

number :: Parser Int
number = do
  token <- peek
  case token of
    Number value -> value <$ skip
    _ -> expected "a number"

isName :: Token -> Bool
isName token =
  case token of
    Word text -> text `notElem` keywords
    _ -> False

name :: Parser Name
name = do
  token <- peek
  case token of
    Word text | isName token -> text <$ skip
    _ -> expected "a name"

names :: Parser [Name]
names = do
  token <- peek
  if isName token then (:) <$> name <*> names else pure []

parseProgram :: String -> Either Failure [Declaration]
parseProgram text = do
  tokens <- tokenize text
  fst <$> runParser declarations tokens

declarations :: Parser [Declaration]
declarations = do
  position <- here
  token <- peek
  case token of
    EndOfFile -> pure []
    Word "erased" -> skip *> definition position Total NotRun
    Word "univalent" -> skip *> definition position Total Univalent
    Word "def" -> definition position Total Usual
    Word "data" -> dataType position Total
    Word "partial" -> do
      skip
      marked <- peek
      if marked == Word "data" then dataType position Partial else definition position Partial Usual
    Word "eval" -> command (Evaluate position)
    Word "run" -> command (Execute position)
    _ -> expected "`def`, `erased def`, `univalent def`, `data`, `partial`, `eval`, or `run`"
  where
    command make = skip *> ((:) . make <$> expression <*> declarations)
    dataType position totality = do
      skip
      declaration <- Declare position totality <$> name <*> telescope <* symbol ":" <*> universe <* symbol ":=" <*> constructors
      (declaration :) <$> declarations
    definition position totality form = do
      token <- peek
      if token == Word "def" then skip else expected "`def`"
      declaration <- Define position totality form <$> name <*> telescope <* symbol ":" <*> expression <* symbol ":=" <*> expression
      (declaration :) <$> declarations
    universe = do
      token <- peek
      if token == Word "U" then skip *> number else expected "a universe"

constructors :: Parser [Constructor]
constructors = do
  token <- peek
  if isName token then separated "|" constructor else pure []
  where
    constructor = do
      start <- Constructor <$> here <*> name <*> telescope
      token <- peek
      if token == Symbol "<"
        then start <$> (skip *> names <* symbol ">") <*> system ((,) <$> face <* symbol "." <*> expression)
        else pure (start [] [])

-- | One or more items with a symbol between them.
separated :: String -> Parser a -> Parser [a]
separated between item = do
  first <- item
  token <- peek
  if token == Symbol between then (first :) <$> (skip *> separated between item) else pure [first]

-- | Groups of names with a type, for example @(erased A B : U 0) (x : A)@.
telescope :: Parser [Binder]
telescope = do
  token <- peek
  if token == Symbol "("
    then do
      skip
      mark <- peek
      mode <- if mark == Word "erased" then Erased <$ skip else pure Run
      group <- (:) <$> name <*> names
      symbol ":"
      ty <- expression
      symbol ")"
      ([Binder mode binder ty | binder <- group] <>) <$> telescope
    else pure []

-- | Do the tokens start with groups of names, and then an arrow or a star?
startsTelescope :: [Token] -> Bool
startsTelescope tokens =
  case tokens of
    Symbol "(" : Word "erased" : rest -> startsGroup rest
    Symbol "(" : rest -> startsGroup rest
    _ -> False
  where
    startsGroup rest =
      case span isName rest of
        (_ : _, Symbol ":" : _) -> follows (dropGroup (1 :: Int) rest)
        _ -> False
    follows after =
      case after of
        Symbol "->" : _ -> True
        Symbol "*" : _ -> True
        _ -> startsTelescope after
    dropGroup depth rest =
      case rest of
        [] -> []
        Symbol "(" : after -> dropGroup (depth + 1) after
        Symbol ")" : after -> if depth == 1 then after else dropGroup (depth - 1) after
        _ : after -> dropGroup depth after

expression :: Parser Expr
expression = do
  position <- here
  tokens <- upcoming
  case tokens of
    Symbol "\\" : _ -> do
      skip
      group <- (:) <$> name <*> names
      symbol "."
      body <- expression
      pure (foldr (\binder -> Expr position . Lambda binder) body group)
    _
      | startsTelescope tokens -> do
          binders <- telescope
          token <- peek
          if token == Symbol "*" && or [True | Binder Erased _ _ <- binders]
            then expected "`->`, because a pair has no erased part"
            else skip
          result <- expression
          let former mode = if token == Symbol "*" then Product else Function mode
          pure (foldr (\(Binder mode binder ty) -> Expr position . former mode binder ty) result binders)
    _ -> do
      left <- products
      token <- peek
      if token == Symbol "->" then Expr position . Function Run "_" left <$> (skip *> expression) else pure left

products :: Parser Expr
products = do
  position <- here
  left <- equality
  token <- peek
  if token == Symbol "*"
    then do
      skip
      tokens <- upcoming
      Expr position . Product "_" left <$> (if startsTelescope tokens then expression else products)
    else pure left

equality :: Parser Expr
equality = do
  position <- here
  left <- application
  token <- peek
  if token == Symbol "=" then Expr position . Equal left <$> (skip *> application) else pure left

application :: Parser Expr
application = do
  position <- here
  token <- peek
  function <-
    case token of
      Word "coe" -> do
        skip
        from <- atom
        to <- atom
        (binder, line) <- parenthesized ((,) <$> name <* symbol "." <*> expression)
        Expr position . Coercion from to binder line <$> atom
      Word "hcom" ->
        skip *> (Expr position <$> (Composition <$> atom <*> atom <*> atom <*> system ((,,) <$> face <*> name <* symbol "." <*> expression) <*> atom))
      Word "Glue" ->
        skip *> (Expr position <$> (GlueType <$> atom <*> system ((,,) <$> face <* symbol "." <*> expression <* symbol "," <*> expression)))
      Word "glue" ->
        skip *> (Expr position <$> (GlueValue <$> atom <*> system ((,) <$> face <* symbol "." <*> expression)))
      Word "unglue" -> skip *> (Expr position . UnglueValue <$> atom)
      Word "Path" -> do
        skip
        (binder, line) <- parenthesized ((,) <$> name <* symbol "." <*> expression)
        Expr position <$> (PathOver binder line <$> atom <*> atom)
      Word "elim" -> do
        skip
        value <- atom
        next <- peek
        motive <-
          if next == Word "return"
            then skip *> (Just <$> parenthesized ((,) <$> name <* symbol "." <*> expression))
            else pure Nothing
        Expr position . Eliminate value motive <$> branches
      _ -> atom
  arguments position function
  where
    arguments position function = do
      token <- peek
      if startsAtom token
        then atom >>= arguments position . Expr position . Apply function
        else pure function
    startsAtom token =
      isName token || token `elem` [Symbol "(", Word "U", Word "refl", Number 0, Number 1]

parenthesized :: Parser a -> Parser a
parenthesized inside = symbol "(" *> inside <* symbol ")"

-- | The branches of a system, with a semicolon between them.
system :: Parser a -> Parser [a]
system branch = do
  symbol "["
  token <- peek
  found <- if token == Symbol "]" then pure [] else separated ";" branch
  found <$ symbol "]"

face :: Parser [Equation]
face = separated "," ((,) <$> dim <* symbol "=" <*> dim)

-- | An interval expression in a face.
dim :: Parser Expr
dim = do
  position <- here
  token <- peek
  case token of
    Number 0 -> Expr position (Endpoint False) <$ skip
    Number 1 -> Expr position (Endpoint True) <$ skip
    _ -> Expr position . Variable <$> name

branches :: Parser [Branch]
branches = do
  symbol "{"
  token <- peek
  found <- if token == Symbol "}" then pure [] else separated ";" (Branch <$> here <*> name <*> names <* symbol "." <*> expression)
  found <$ symbol "}"

atom :: Parser Expr
atom = do
  position <- here
  token <- peek
  start <-
    case token of
      Word "U" -> skip *> (Expr position . UniverseAt <$> number)
      Word "refl" -> Expr position Reflexivity <$ skip
      Number 0 -> Expr position (Endpoint False) <$ skip
      Number 1 -> Expr position (Endpoint True) <$ skip
      Symbol "(" -> parenthesized (expression >>= tuple position)
      _ | isName token -> Expr position . Variable <$> name
      _ -> expected "a term"
  projections position start
  where
    tuple position first = do
      token <- peek
      case token of
        Symbol "," -> skip *> (Expr position . Tuple first <$> (expression >>= tuple position))
        Symbol ":" -> skip *> (Expr position . Annotated first <$> expression)
        _ -> pure first
    projections position value = do
      token <- peek
      case token of
        Symbol ".1" -> skip *> projections position (Expr position (FirstOf value))
        Symbol ".2" -> skip *> projections position (Expr position (SecondOf value))
        _ -> pure value
