{-# LANGUAGE RankNTypes #-}

-- | Backtracking parsers over a 'String'.
--
-- The design is the design of GHC. A parser reads the input one character
-- at a time, and all alternatives read the same character together. Thus
-- 'readP_to_S' gives the results in the order of their position in the
-- input: a result that reads less input comes first. The combinators
-- 'munch', 'munch1', 'skipSpaces' and 'string' are deterministic: they
-- read the longest match and give at most one result.
module GHC.Internal.Text.ParserCombinators.ReadP
  ( -- * The parser
    ReadP,
    ReadS,
    readP_to_S,
    readS_to_P,

    -- * Primitives
    get,
    look,
    (+++),
    (<++),
    gather,
    pfail,

    -- * Combinators
    eof,
    satisfy,
    char,
    string,
    munch,
    munch1,
    skipSpaces,
    choice,
    count,
    between,
    option,
    optional,
    many,
    many1,
    skipMany,
    skipMany1,
    sepBy,
    sepBy1,
    endBy,
    endBy1,
    chainr,
    chainl,
    chainl1,
    chainr1,
    manyTill,
  )
where

import GHC.Internal.Base (Alternative (empty, (<|>)))
import GHC.Internal.Control.Monad (MonadPlus (..), liftM2, void)
import GHC.Internal.Data.Char (isSpace)
import GHC.Internal.Base (Applicative (..), Functor (..), Monad (..), String, id, (++), (.))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Control.Monad.Fail (MonadFail (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise)
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.List (replicate, take)
import GHC.Internal.Num (Num (..))
import GHC.Prim.Read (ReadS)

-- | The parser of one result type. The constructors are the steps of the
-- parser: it reads a character, it looks at the input, it fails, it gives
-- a result, or it gives the final results of a 'ReadS' function.
data P a
  = Get (Char -> P a)
  | Look (String -> P a)
  | Fail
  | Result a (P a)
  | -- | The list is never empty.
    Final [(a, String)]

instance Functor P where
  fmap function parser = parser >>= (\value -> Result (function value) Fail)

instance Applicative P where
  pure value = Result value Fail
  functionParser <*> valueParser =
    functionParser >>= (\function -> fmap function valueParser)

instance Monad P where
  Get function >>= next = Get (\character -> function character >>= next)
  Look function >>= next = Look (\input -> function input >>= next)
  Fail >>= _ = Fail
  Result value parser >>= next = pAlternative (next value) (parser >>= next)
  Final results >>= next =
    pFinal [result | (value, input) <- results, result <- pRun (next value) input]

-- | Both parsers, symmetrically. Each step of the left parser and the right
-- parser reads the same character.
pAlternative :: P a -> P a -> P a
pAlternative (Get left) (Get right) =
  Get (\character -> pAlternative (left character) (right character))
pAlternative (Result value left) right = Result value (pAlternative left right)
pAlternative left (Result value right) = Result value (pAlternative left right)
pAlternative Fail right = right
pAlternative left Fail = left
pAlternative (Final left) (Final right) = Final (left ++ right)
pAlternative (Final left) (Look right) =
  Look (\input -> Final (left ++ pRun (right input) input))
pAlternative (Final left) right =
  Look (\input -> Final (left ++ pRun right input))
pAlternative (Look left) (Final right) =
  Look (\input -> Final (pRun (left input) input ++ right))
pAlternative left (Final right) =
  Look (\input -> Final (pRun left input ++ right))
pAlternative (Look left) (Look right) =
  Look (\input -> pAlternative (left input) (right input))
pAlternative (Look left) right = Look (\input -> pAlternative (left input) right)
pAlternative left (Look right) = Look (\input -> pAlternative left (right input))

pFinal :: [(a, String)] -> P a
pFinal [] = Fail
pFinal results = Final results

pRun :: P a -> ReadS a
pRun (Get function) (character : rest) = pRun (function character) rest
pRun (Look function) input = pRun (function input) input
pRun (Result value parser) input = (value, input) : pRun parser input
pRun (Final results) _ = results
pRun _ _ = []

-- | A parser that reads a 'String' and gives a result of type @a@.
-- It can give many results.
newtype ReadP a = ReadP (forall b. (a -> P b) -> P b)

instance Functor ReadP where
  fmap function (ReadP parser) = ReadP (\next -> parser (next . function))

instance Applicative ReadP where
  pure value = ReadP (\next -> next value)
  functionParser <*> valueParser = do
    function <- functionParser
    value <- valueParser
    return (function value)

instance Monad ReadP where
  ReadP parser >>= next =
    ReadP (\continue -> parser (\value -> readPApply (next value) continue))

instance MonadFail ReadP where
  fail _ = pfail

instance Alternative ReadP where
  empty = pfail
  (<|>) = (+++)

instance MonadPlus ReadP

readPApply :: ReadP a -> (a -> P b) -> P b
readPApply (ReadP parser) = parser

-- | Run a parser. A result that reads less input comes first.
readP_to_S :: ReadP a -> ReadS a
readP_to_S (ReadP parser) = pRun (parser return)

-- | Make a parser from a 'ReadS' function.
readS_to_P :: ReadS a -> ReadP a
readS_to_P function =
  ReadP
    ( \next ->
        Look
          ( \input ->
              pFinal
                [ result
                | (value, rest) <- function input,
                  result <- pRun (next value) rest
                ]
          )
    )

-- | Read one character. Fails at the end of the input.
get :: ReadP Char
get = ReadP Get

-- | The rest of the input, without consuming any of it.
look :: ReadP String
look = ReadP Look

-- | Both parsers, symmetrically.
(+++) :: ReadP a -> ReadP a -> ReadP a
ReadP left +++ ReadP right =
  ReadP (\next -> pAlternative (left next) (right next))

infixr 5 +++

-- | The left parser if it reads the input at all, and the right one only
-- if it does not.
(<++) :: ReadP a -> ReadP a -> ReadP a
ReadP left <++ right = do
  input <- look
  probe (left return) input 0
  where
    probe (Get function) (character : rest) consumed =
      probe (function character) rest (consumed + 1)
    probe (Look function) input consumed = probe (function input) input consumed
    probe parser@(Result _ _) _ consumed = do
      discard consumed
      ReadP (\next -> parser >>= next)
    probe (Final results) _ _ = ReadP (\next -> Final results >>= next)
    probe _ _ _ = right

    discard :: Int -> ReadP ()
    discard consumed
      | consumed <= 0 = return ()
      | otherwise = get >> discard (consumed - 1)

infixr 5 <++

-- | A parser paired with the input it consumed.
gather :: ReadP a -> ReadP (String, a)
gather (ReadP parser) =
  ReadP
    ( \next ->
        Look
          ( \start ->
              gatherSteps
                start
                id
                (parser (\value -> return (\consumed -> next (consumed, value))))
          )
    )

gatherSteps :: String -> (String -> String) -> P (String -> P b) -> P b
gatherSteps start consumed (Get function) =
  Get (\character -> gatherSteps start (consumed . (character :)) (function character))
gatherSteps _ _ Fail = Fail
gatherSteps start consumed (Look function) =
  Look (\input -> gatherSteps start consumed (function input))
gatherSteps start consumed (Result next parser) =
  pAlternative (next (consumed [])) (gatherSteps start consumed parser)
gatherSteps start _ (Final results) =
  pFinal
    [ result
    | (next, rest) <- results,
      result <- pRun (next (take (length start - length rest) start)) rest
    ]

-- | A parser that never succeeds.
pfail :: ReadP a
pfail = ReadP (\_ -> Fail)

-- | Succeeds only at the end of the input.
eof :: ReadP ()
eof = do
  input <- look
  if null input then return () else pfail

-- | Read one character that satisfies a predicate.
satisfy :: (Char -> Bool) -> ReadP Char
satisfy predicate = do
  character <- get
  if predicate character then return character else pfail

-- | Read the given character.
char :: Char -> ReadP Char
char wanted = satisfy (wanted ==)

-- | Read the given string. Deterministic.
string :: String -> ReadP String
string wanted = do
  input <- look
  scan wanted input
  where
    scan [] _ = return wanted
    scan (expected : expectedRest) (actual : actualRest)
      | expected == actual = get >> scan expectedRest actualRest
    scan _ _ = pfail

-- | The longest prefix of characters that satisfy a predicate, possibly
-- empty. Deterministic.
munch :: (Char -> Bool) -> ReadP String
munch predicate = do
  input <- look
  scan input
  where
    scan (character : rest)
      | predicate character = do
          _ <- get
          matched <- scan rest
          return (character : matched)
    scan _ = return []

-- | Like 'munch', but fails on an empty prefix. Deterministic.
munch1 :: (Char -> Bool) -> ReadP String
munch1 predicate = do
  character <- get
  if predicate character
    then do
      matched <- munch predicate
      return (character : matched)
    else pfail

-- | Skip the leading whitespace. Deterministic.
skipSpaces :: ReadP ()
skipSpaces = do
  input <- look
  skip input
  where
    skip (character : rest) | isSpace character = get >> skip rest
    skip _ = return ()

-- | All parsers of the list, symmetrically.
choice :: [ReadP a] -> ReadP a
choice [] = pfail
choice [parser] = parser
choice (parser : parsers) = parser +++ choice parsers

-- | Run a parser a fixed number of times.
count :: Int -> ReadP a -> ReadP [a]
count times parser = sequence (replicate times parser)

-- | A parser between an opening and a closing bracket.
between :: ReadP open -> ReadP close -> ReadP a -> ReadP a
between open close parser = do
  _ <- open
  value <- parser
  _ <- close
  return value

-- | A parser, or a default value if it does not succeed.
option :: a -> ReadP a -> ReadP a
option fallback parser = parser +++ return fallback

-- | A parser whose result is discarded, and which need not succeed.
optional :: ReadP a -> ReadP ()
optional parser = void parser +++ return ()

-- | Zero or more of a parser.
many :: ReadP a -> ReadP [a]
many parser = return [] +++ many1 parser

-- | One or more of a parser.
many1 :: ReadP a -> ReadP [a]
many1 parser = liftM2 (:) parser (many parser)

-- | Like 'many', discarding the results.
skipMany :: ReadP a -> ReadP ()
skipMany parser = void (many parser)

-- | Like 'many1', discarding the results.
skipMany1 :: ReadP a -> ReadP ()
skipMany1 parser = parser >> skipMany parser

-- | Zero or more of a parser, separated by another.
sepBy :: ReadP a -> ReadP sep -> ReadP [a]
sepBy parser separator = sepBy1 parser separator +++ return []

-- | One or more of a parser, separated by another.
sepBy1 :: ReadP a -> ReadP sep -> ReadP [a]
sepBy1 parser separator = liftM2 (:) parser (many (separator >> parser))

-- | Zero or more of a parser, each followed by another.
endBy :: ReadP a -> ReadP sep -> ReadP [a]
endBy parser separator = many (readPBefore parser separator)

-- | One or more of a parser, each followed by another.
endBy1 :: ReadP a -> ReadP sep -> ReadP [a]
endBy1 parser separator = many1 (readPBefore parser separator)

readPBefore :: ReadP a -> ReadP sep -> ReadP a
readPBefore parser separator = do
  value <- parser
  _ <- separator
  return value

-- | Zero or more of a parser, separated by a right-associative operator,
-- or a default value.
chainr :: ReadP a -> ReadP (a -> a -> a) -> a -> ReadP a
chainr parser operator fallback = chainr1 parser operator +++ return fallback

-- | Zero or more of a parser, separated by a left-associative operator,
-- or a default value.
chainl :: ReadP a -> ReadP (a -> a -> a) -> a -> ReadP a
chainl parser operator fallback = chainl1 parser operator +++ return fallback

-- | One or more of a parser, separated by a left-associative operator.
chainl1 :: ReadP a -> ReadP (a -> a -> a) -> ReadP a
chainl1 parser operator = parser >>= rest
  where
    rest left =
      ( do
          combine <- operator
          right <- parser
          rest (combine left right)
      )
        +++ return left

-- | One or more of a parser, separated by a right-associative operator.
chainr1 :: ReadP a -> ReadP (a -> a -> a) -> ReadP a
chainr1 parser operator = scan
  where
    scan = parser >>= rest
    rest left =
      ( do
          combine <- operator
          right <- scan
          return (combine left right)
      )
        +++ return left

-- | Repeat a parser until another one succeeds.
manyTill :: ReadP a -> ReadP end -> ReadP [a]
manyTill parser end = scan
  where
    scan = (end >> return []) <++ liftM2 (:) parser scan
