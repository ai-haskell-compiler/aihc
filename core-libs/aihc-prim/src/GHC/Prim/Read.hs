{-# LANGUAGE MagicHash #-}

-- | The reader that a derived @Read@ instance is built from.
--
-- A derived instance is ordinary source code, so its body names library
-- values. The type checker must not name the base library for this, because
-- a package can depend on the primitive package alone. Every value that
-- generated @Read@ code refers to therefore lives here: the precedence
-- parser, the lexer, and the four combinators that read a constructor.
--
-- The @Read@ class is here too. The type checker recognizes a stock class
-- by its package, module and name, and it may name the prim package only,
-- so every class that stock deriving writes code for is declared in this
-- package. The helpers and the instances stay in @GHC.Internal.Read@.
--
-- The code below uses primitive comparisons instead of @Eq@ and @Ord@,
-- because the instances for @Char@ and @Int@ belong to the base library.
module GHC.Prim.Read
  ( -- * The class
    Read (..),

    -- * Precedence parser
    ReadS,
    Prec,
    ReadPrec,
    minPrec,
    readPrec_to_S,
    readS_to_Prec,
    prec,
    step,
    reset,
    get,
    look,
    (+++),
    (<++),
    pfail,
    choice,

    -- * Lexemes
    Lexeme (..),
    Number (..),
    Digits,
    numberDigitsValue,
    lexP,
    lexSpelling,
    expectP,
    lexDigits,
    digitsToInteger,
    lexLitChar,
    readLitChar,
    parseSignedInteger,
    stringEqual,

    -- * Readers of a derived instance
    paren,
    parens,
    list,
    readField,
    readSymField,
    readConstructor,
    readArgument,
    readRecordField,
    readSymRecordField,
    readRecordEnd,
  )
where

import GHC.Prim (andI#, chr#, ord#, quotInt#, seq, (+#), (<#), (<=#), (==#))
import GHC.Prim.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), String)
import GHC.Prim.Integer (Integer (..), eqInteger#)
import GHC.Prim.MonadFail (MonadFail (..))
import GHC.Prim.Num (Num (..))
import GHC.Types (Bool (..), Char (..), Int (..))

-- | The synonym that @Prelude.ReadS@ and the reader of a derived @Read@
-- instance share.
type ReadS a = String -> [(a, String)]

-- | A precedence level of a reader. A higher number binds more tightly.
type Prec = Int

-- | The lowest precedence level.
minPrec :: Prec
minPrec = 0

-- | A reader that depends on a precedence level.
-- It takes a precedence level and an input string.
-- It returns a list of results with the rest of the input.
newtype ReadPrec a = ReadPrec (Prec -> ReadS a)

instance Functor ReadPrec where
  fmap f (ReadPrec parser) =
    ReadPrec (\precedence input -> mapReadResults f (parser precedence input))

instance Applicative ReadPrec where
  pure value = ReadPrec (\_ input -> [(value, input)])

  ReadPrec functionParser <*> ReadPrec valueParser =
    ReadPrec
      ( \precedence input ->
          applyReadResults precedence valueParser (functionParser precedence input)
      )

instance Monad ReadPrec where
  ReadPrec parser >>= next =
    ReadPrec
      ( \precedence input ->
          bindReadResults precedence next (parser precedence input)
      )

  ReadPrec first >> ReadPrec second =
    ReadPrec
      ( \precedence input ->
          thenReadResults precedence second (first precedence input)
      )

  return = pure

instance MonadFail ReadPrec where
  fail _ = pfail

mapReadResults :: (a -> b) -> [(a, String)] -> [(b, String)]
mapReadResults _ [] = []
mapReadResults f ((value, rest) : results) = (f value, rest) : mapReadResults f results

applyReadResults :: Prec -> (Prec -> ReadS a) -> [(a -> b, String)] -> [(b, String)]
applyReadResults _ _ [] = []
applyReadResults precedence parser ((f, rest) : results) =
  appendList (mapReadResults f (parser precedence rest)) (applyReadResults precedence parser results)

bindReadResults :: Prec -> (a -> ReadPrec b) -> [(a, String)] -> [(b, String)]
bindReadResults _ _ [] = []
bindReadResults precedence next ((value, rest) : results) =
  appendList (runReadPrec (next value) precedence rest) (bindReadResults precedence next results)

thenReadResults :: Prec -> (Prec -> ReadS b) -> [(a, String)] -> [(b, String)]
thenReadResults _ _ [] = []
thenReadResults precedence parser ((_, rest) : results) =
  appendList (parser precedence rest) (thenReadResults precedence parser results)

runReadPrec :: ReadPrec a -> Prec -> ReadS a
runReadPrec (ReadPrec parser) = parser

-- | Run a reader at a precedence level on an input string.
readPrec_to_S :: ReadPrec a -> Prec -> ReadS a
readPrec_to_S = runReadPrec

-- | Make a reader from a function of a precedence level and an input string.
readS_to_Prec :: (Prec -> ReadS a) -> ReadPrec a
readS_to_Prec = ReadPrec

-- | Run a reader at the given precedence level.
-- The reader fails if the current level is higher than the given level.
prec :: Prec -> ReadPrec a -> ReadPrec a
prec required parser =
  ReadPrec
    ( \context input ->
        case intAtMost context required of
          True -> runReadPrec parser required input
          False -> []
    )

-- | Run a reader at a precedence level that is one higher than the current level.
step :: ReadPrec a -> ReadPrec a
step parser = ReadPrec (\context -> runReadPrec parser (intSucc context))

-- | Run a reader at the lowest precedence level.
reset :: ReadPrec a -> ReadPrec a
reset parser = ReadPrec (\_ -> runReadPrec parser minPrec)

-- | Read one character. The reader fails at the end of the input.
get :: ReadPrec Char
get =
  ReadPrec
    ( \_ input ->
        case input of
          [] -> []
          char : rest -> [(char, rest)]
    )

-- | Give the rest of the input. The reader does not use any input.
look :: ReadPrec String
look = ReadPrec (\_ input -> [(input, input)])

-- | Join two readers. The result has the results of both readers.
(+++) :: ReadPrec a -> ReadPrec a -> ReadPrec a
ReadPrec left +++ ReadPrec right =
  ReadPrec (\precedence input -> appendList (left precedence input) (right precedence input))

-- | Join two readers with a bias to the left. If the left reader gives no result, use the right reader.
(<++) :: ReadPrec a -> ReadPrec a -> ReadPrec a
ReadPrec left <++ ReadPrec right =
  ReadPrec
    ( \precedence input ->
        case left precedence input of
          [] -> right precedence input
          results -> results
    )

-- | A reader that always fails.
pfail :: ReadPrec a
pfail = ReadPrec (\_ _ -> [])

-- | Join a list of readers. The result has the results of all the readers.
choice :: [ReadPrec a] -> ReadPrec a
choice [] = pfail
choice (parser : parsers) = parser +++ choice parsers

-- | A numeric literal. An integer literal keeps its value. A decimal
-- literal with a fraction or an exponent keeps its whole part, its fraction
-- digits and its exponent, because its value depends on the type read.
data Number
  = -- | A number in a base: the base and the digits.
    MkNumber Int Digits
  | -- | A decimal number: the digits of the whole part, the digits of the
    -- fraction, and the exponent.
    MkDecimal Digits (Maybe Digits) (Maybe Integer)

-- | The values of the digits of a number, the most significant first.
type Digits = [Int]

-- | A lexeme of the Haskell lexical syntax.
data Lexeme
  = -- | A character literal.
    Char Char
  | -- | A string literal.
    String String
  | -- | A punctuation character or a reserved symbol.
    Punc String
  | -- | An identifier.
    Ident String
  | -- | A symbol that is not reserved.
    Symbol String
  | -- | A numeric literal.
    Number Number
  | -- | The end of the input.
    EOF

-- | Read one or more decimal digits. The reader fails if the input has no digit.
lexDigits :: ReadS String
lexDigits input =
  case takeDigits input of
    ([], _) -> []
    (digits, rest) -> [(digits, rest)]

-- | Read one character. As in GHC, each empty escape @\\&@ after the
-- character is also read. The spelling does not include it.
lexLitChar :: ReadS String
lexLitChar input =
  case readLitCharWithSpelling input of
    [] -> []
    (_, spelling, rest) : _ -> [(spelling, skipEmptyEscapes rest)]

-- | Read one character, as in a character literal. The input can have an escape.
-- As in 'lexLitChar', each empty escape after the character is also read.
readLitChar :: ReadS Char
readLitChar input =
  case readLitCharWithSpelling input of
    [] -> []
    (char, _, rest) : _ -> [(char, skipEmptyEscapes rest)]

skipEmptyEscapes :: String -> String
skipEmptyEscapes ('\\' : '&' : rest) = skipEmptyEscapes rest
skipEmptyEscapes rest = rest

-- | Skip white space and read one lexeme.
-- At the end of the input, the lexeme is @EOF@.
lexP :: ReadPrec Lexeme
lexP =
  readS_to_Prec
    ( \_ input ->
        case lexLexeme input of
          [] -> []
          (token, rest) : _ -> [(token, rest)]
    )

-- | Skip white space and read one Haskell lexeme, as the @lex@ of the
-- Prelude does. Give the text of the lexeme. At the end of the input, give
-- the empty string.
lexSpelling :: ReadS String
lexSpelling input =
  case skipReadSpaces input of
    [] -> [([], [])]
    rest ->
      case lexTokenWithSpelling rest of
        [] -> []
        (spelling, _, remaining) : _ -> [(spelling, remaining)]

-- | Read one lexeme. The reader fails if the lexeme is not equal to the given lexeme.
expectP :: Lexeme -> ReadPrec ()
expectP expected = do
  actual <- lexP
  case sameLexeme expected actual of
    True -> return ()
    False -> pfail

sameLexeme :: Lexeme -> Lexeme -> Bool
sameLexeme (Char left) (Char right) = charEqual left right
sameLexeme (String left) (String right) = stringEqual left right
sameLexeme (Punc left) (Punc right) = stringEqual left right
sameLexeme (Ident left) (Ident right) = stringEqual left right
sameLexeme (Symbol left) (Symbol right) = stringEqual left right
sameLexeme (Number left) (Number right) = sameNumber left right
sameLexeme EOF EOF = True
sameLexeme _ _ = False

lexLexeme :: String -> [(Lexeme, String)]
lexLexeme input =
  case skipReadSpaces input of
    [] -> [(EOF, [])]
    rest ->
      case lexTokenWithSpelling rest of
        [] -> []
        (_, token, remaining) : _ -> [(token, remaining)]

lexTokenWithSpelling :: String -> [(String, Lexeme, String)]
lexTokenWithSpelling input =
  case input of
    '\'' : rest -> lexCharacterToken rest
    '"' : rest -> lexStringToken rest
    char : rest ->
      case isLexPunctuation char of
        True -> [([char], Punc [char], rest)]
        False ->
          case isIdentifierStart char of
            True ->
              case takeWhileRead isIdentifierContinue rest of
                (suffix, remaining) ->
                  let spelling = char : suffix
                   in [(spelling, Ident spelling, remaining)]
            False ->
              case isDecimalDigit char of
                True -> lexNumberToken input
                False ->
                  case isSymbolCharacter char of
                    True ->
                      case takeWhileRead isSymbolCharacter rest of
                        (suffix, remaining) ->
                          let spelling = char : suffix
                           in [(spelling, classifySymbol spelling, remaining)]
                    False -> []
    [] -> [([], EOF, [])]

lexCharacterToken :: String -> [(String, Lexeme, String)]
lexCharacterToken input =
  case readLitCharWithSpelling input of
    [] -> []
    (char, spelling, '\'' : rest) : _ -> [(appendList "'" (appendList spelling "'"), Char char, rest)]
    _ -> []

lexStringToken :: String -> [(String, Lexeme, String)]
lexStringToken = lexStringCharacters [] []

lexStringCharacters :: String -> String -> String -> [(String, Lexeme, String)]
lexStringCharacters values spelling input =
  case input of
    '"' : rest -> [(appendList "\"" (appendList (reverseRead spelling) "\""), String (reverseRead values), rest)]
    '\\' : afterSlash ->
      case afterSlash of
        '&' : rest -> lexStringCharacters values ('&' : '\\' : spelling) rest
        _ -> continueStringCharacters values spelling input
    _ -> continueStringCharacters values spelling input

continueStringCharacters :: String -> String -> String -> [(String, Lexeme, String)]
continueStringCharacters values spelling input =
  case readLitCharWithSpelling input of
    [] -> []
    (char, consumed, rest) : _ ->
      lexStringCharacters (char : values) (reverseAppend consumed spelling) rest

lexNumberToken :: String -> [(String, Lexeme, String)]
lexNumberToken input =
  case input of
    '0' : afterZero -> lexZeroNumber afterZero
    _ -> lexDecimalNumber input

lexZeroNumber :: String -> [(String, Lexeme, String)]
lexZeroNumber input =
  case input of
    'x' : rest -> lexBasedNumber 16 isHexDigitRead rest "0x"
    'X' : rest -> lexBasedNumber 16 isHexDigitRead rest "0X"
    'o' : rest -> lexBasedNumber 8 isOctalDigit rest "0o"
    'O' : rest -> lexBasedNumber 8 isOctalDigit rest "0O"
    'b' : rest -> lexBasedNumber 2 isBinaryDigit rest "0b"
    'B' : rest -> lexBasedNumber 2 isBinaryDigit rest "0B"
    _ -> lexDecimalNumber ('0' : input)

-- | A hexadecimal, octal, or binary number. As in GHC, a prefix without digits is
-- the decimal number zero, and the prefix letter belongs to the next lexeme.
lexBasedNumber :: Int -> (Char -> Bool) -> String -> String -> [(String, Lexeme, String)]
lexBasedNumber base predicate chars prefix =
  case takeWhileRead predicate chars of
    ([], _) -> lexDecimalNumber ('0' : tailRead prefix chars)
    (digits, rest) ->
      let spelling = appendList prefix digits
       in [(spelling, Number (MkNumber base (digitValues digits)), rest)]

-- | The input after the leading zero of a based prefix.
tailRead :: String -> String -> String
tailRead (_ : marker : _) chars = marker : chars
tailRead _ chars = chars

digitValues :: String -> Digits
digitValues [] = []
digitValues (digit : digits) = digitValue digit : digitValues digits

-- | The value of the digits in the base. As in GHC, a long list of digits
-- is not read one digit at a time, because each step then multiplies a
-- large number. Each round joins pairs of adjacent values with the square
-- of the base. Then the numbers that are multiplied stay at a similar
-- size, and a number with one million digits reads fast.
numberDigitsValue :: Integer -> Digits -> Integer
numberDigitsValue base digits = joinDigitValues base (lengthDigits digits 0) (integerDigits digits)

integerDigits :: Digits -> [Integer]
integerDigits [] = []
integerDigits (digit : digits) = intToInteger digit : integerDigits digits

lengthDigits :: [a] -> Int -> Int
lengthDigits [] count = count
lengthDigits (_ : rest) (I# count) = lengthDigits rest (I# (count +# 1#))

-- | The value of digit values in a base, with the count of the values.
joinDigitValues :: Integer -> Int -> [Integer] -> Integer
joinDigitValues base (I# count) values =
  case count <=# 40# of
    1# -> simpleDigitValues base 0 values
    _ ->
      let evenValues = case andI# count 1# of
            0# -> values
            _ -> 0 : values
       in joinDigitValues (base * base) (I# (quotInt# (count +# 1#) 2#)) (joinPairs base evenValues)

-- | Join each pair of adjacent values. The list has an even length.
joinPairs :: Integer -> [Integer] -> [Integer]
joinPairs base (high : low : rest) =
  let value = high * base + low
   in value `seq` (value : joinPairs base rest)
joinPairs _ values = values

simpleDigitValues :: Integer -> Integer -> [Integer] -> Integer
simpleDigitValues _ value [] = value
simpleDigitValues base value (digit : digits) = simpleDigitValues base (value * base + digit) digits

-- | A decimal literal: digits, then an optional fraction and an optional
-- exponent. As in GHC, a literal without either is also a decimal number.
lexDecimalNumber :: String -> [(String, Lexeme, String)]
lexDecimalNumber input =
  case takeDigits input of
    ([], _) -> []
    (digits, afterDigits) ->
      case lexFraction afterDigits of
        (fraction, afterFraction) ->
          case lexExponent afterFraction of
            (exponentSpelling, exponentValue, rest) ->
              let spelling = appendList digits (appendList (fractionSpelling fraction) exponentSpelling)
                  fractionDigits = case fraction of
                    [] -> Nothing
                    _ -> Just (digitValues fraction)
                  exponentPart = case exponentSpelling of
                    [] -> Nothing
                    _ -> Just exponentValue
               in [(spelling, Number (MkDecimal (digitValues digits) fractionDigits exponentPart), rest)]

fractionSpelling :: String -> String
fractionSpelling [] = []
fractionSpelling fraction = '.' : fraction

-- | A fraction is a point followed by at least one digit; a point followed
-- by anything else belongs to the next lexeme.
lexFraction :: String -> (String, String)
lexFraction input =
  case input of
    '.' : rest ->
      case takeDigits rest of
        ([], _) -> ([], input)
        (fraction, remaining) -> (fraction, remaining)
    _ -> ([], input)

-- | An exponent is @e@ or @E@, an optional sign, and at least one digit.
lexExponent :: String -> (String, Integer, String)
lexExponent input =
  case input of
    marker : rest ->
      case orBool (charEqual marker 'e') (charEqual marker 'E') of
        True ->
          case rest of
            '-' : afterSign -> lexExponentDigits input [marker, '-'] True afterSign
            '+' : afterSign -> lexExponentDigits input [marker, '+'] False afterSign
            _ -> lexExponentDigits input [marker] False rest
        False -> ([], 0, input)
    [] -> ([], 0, input)

lexExponentDigits :: String -> String -> Bool -> String -> (String, Integer, String)
lexExponentDigits original prefix negative input =
  case takeDigits input of
    ([], _) -> ([], 0, original)
    (digits, rest) ->
      let magnitude = digitsToInteger 10 digits
          value = case negative of
            True -> negate magnitude
            False -> magnitude
       in (appendList prefix digits, value, rest)

classifySymbol :: String -> Lexeme
classifySymbol symbol =
  case isReservedSymbol symbol of
    True -> Punc symbol
    False -> Symbol symbol

isReservedSymbol :: String -> Bool
isReservedSymbol symbol =
  anyString
    symbol
    ["..", ":", "::", "=", "\\", "|", "<-", "->", "@", "~", "=>"]

-- | Whether the string equals one of the listed strings.
anyString :: String -> [String] -> Bool
anyString _ [] = False
anyString value (candidate : candidates) =
  case stringEqual value candidate of
    True -> True
    False -> anyString value candidates

skipReadSpaces :: String -> String
skipReadSpaces [] = []
skipReadSpaces (char : rest) =
  case isReadSpace char of
    True -> skipReadSpaces rest
    False -> char : rest

isReadSpace :: Char -> Bool
isReadSpace ' ' = True
isReadSpace '\t' = True
isReadSpace '\n' = True
isReadSpace '\r' = True
isReadSpace '\f' = True
isReadSpace '\v' = True
isReadSpace _ = False

isLexPunctuation :: Char -> Bool
isLexPunctuation ',' = True
isLexPunctuation ';' = True
isLexPunctuation '(' = True
isLexPunctuation ')' = True
isLexPunctuation '[' = True
isLexPunctuation ']' = True
isLexPunctuation '{' = True
isLexPunctuation '}' = True
isLexPunctuation '`' = True
isLexPunctuation _ = False

isIdentifierStart :: Char -> Bool
isIdentifierStart char = orBool (isAsciiLetter char) (charEqual char '_')

isIdentifierContinue :: Char -> Bool
isIdentifierContinue char = orBool (isIdentifierStart char) (orBool (isDecimalDigit char) (charEqual char '\''))

isAsciiLetter :: Char -> Bool
isAsciiLetter char = orBool (charBetween 'a' 'z' char) (charBetween 'A' 'Z' char)

isDecimalDigit :: Char -> Bool
isDecimalDigit = charBetween '0' '9'

isOctalDigit :: Char -> Bool
isOctalDigit = charBetween '0' '7'

isBinaryDigit :: Char -> Bool
isBinaryDigit char = orBool (charEqual char '0') (charEqual char '1')

isHexDigitRead :: Char -> Bool
isHexDigitRead char =
  orBool
    (isDecimalDigit char)
    (orBool (charBetween 'a' 'f' char) (charBetween 'A' 'F' char))

isSymbolCharacter :: Char -> Bool
isSymbolCharacter '!' = True
isSymbolCharacter '#' = True
isSymbolCharacter '$' = True
isSymbolCharacter '%' = True
isSymbolCharacter '&' = True
isSymbolCharacter '*' = True
isSymbolCharacter '+' = True
isSymbolCharacter '.' = True
isSymbolCharacter '/' = True
isSymbolCharacter '<' = True
isSymbolCharacter '=' = True
isSymbolCharacter '>' = True
isSymbolCharacter '?' = True
isSymbolCharacter '@' = True
isSymbolCharacter '\\' = True
isSymbolCharacter '^' = True
isSymbolCharacter '|' = True
isSymbolCharacter '-' = True
isSymbolCharacter '~' = True
isSymbolCharacter ':' = True
isSymbolCharacter _ = False

takeWhileRead :: (Char -> Bool) -> String -> (String, String)
takeWhileRead _ [] = ([], [])
takeWhileRead predicate input@(char : rest) =
  case predicate char of
    False -> ([], input)
    True ->
      case takeWhileRead predicate rest of
        (matched, remaining) -> (char : matched, remaining)

takeDigits :: String -> (String, String)
takeDigits = takeWhileRead isDecimalDigit

-- | Make an integer from the digit characters of a number in a base.
-- The first character is the most significant digit.
digitsToInteger :: Integer -> String -> Integer
digitsToInteger base digits = numberDigitsValue base (digitValues digits)

digitValue :: Char -> Int
digitValue char =
  case charBetween '0' '9' char of
    True -> charCode char - charCode '0'
    False ->
      case charBetween 'a' 'f' char of
        True -> charCode char - charCode 'a' + 10
        False -> charCode char - charCode 'A' + 10

charEqual :: Char -> Char -> Bool
charEqual (C# left) (C# right) =
  case (==#) (ord# left) (ord# right) of
    0# -> False
    _ -> True

-- | Test if two strings are equal.
stringEqual :: String -> String -> Bool
stringEqual [] [] = True
stringEqual [] (_ : _) = False
stringEqual (_ : _) [] = False
stringEqual (left : lefts) (right : rights) =
  case charEqual left right of
    True -> stringEqual lefts rights
    False -> False

integerEqual :: Integer -> Integer -> Bool
integerEqual left right =
  case eqInteger# left right of
    0# -> False
    _ -> True

charBetween :: Char -> Char -> Char -> Bool
charBetween (C# lower) (C# upper) (C# value) =
  case (<#) (ord# value) (ord# lower) of
    1# -> False
    _ ->
      case (<#) (ord# upper) (ord# value) of
        1# -> False
        _ -> True

charCode :: Char -> Int
charCode (C# char) = I# (ord# char)

readLitCharWithSpelling :: String -> [(Char, String, String)]
readLitCharWithSpelling [] = []
readLitCharWithSpelling ('\\' : rest) = readEscape rest
readLitCharWithSpelling (char : rest) = [(char, [char], rest)]

readEscape :: String -> [(Char, String, String)]
readEscape [] = []
readEscape ('a' : rest) = [('\a', "\\a", rest)]
readEscape ('b' : rest) = [('\b', "\\b", rest)]
readEscape ('f' : rest) = [('\f', "\\f", rest)]
readEscape ('n' : rest) = [('\n', "\\n", rest)]
readEscape ('r' : rest) = [('\r', "\\r", rest)]
readEscape ('t' : rest) = [('\t', "\\t", rest)]
readEscape ('v' : rest) = [('\v', "\\v", rest)]
readEscape ('\\' : rest) = [('\\', "\\\\", rest)]
readEscape ('\'' : rest) = [('\'', "\\'", rest)]
readEscape ('"' : rest) = [('"', "\\\"", rest)]
readEscape ('x' : rest) = readNumericEscape 16 'x' isHexDigitRead rest
readEscape ('o' : rest) = readNumericEscape 8 'o' isOctalDigit rest
readEscape ('^' : control : rest) =
  case charBetween '@' '_' control of
    True -> [(characterFromCode (charCode control - 64), ['\\', '^', control], rest)]
    False -> []
readEscape input@(char : _) =
  case isDecimalDigit char of
    True ->
      case takeDigits input of
        (digits, rest) -> [(characterFromDigits 10 digits, '\\' : digits, rest)]
    False -> readNamedEscape namedEscapes input
readEscape _ = []

-- | A hexadecimal or an octal escape, such as @\x41@ or @\o101@. The code
-- must be a Unicode code point.
readNumericEscape :: Int -> Char -> (Char -> Bool) -> String -> [(Char, String, String)]
readNumericEscape base marker isDigit input =
  case takeWhileRead isDigit input of
    ([], _) -> []
    (digits, rest) ->
      let code = digitsToInt base digits
       in case intAtMost code 0x10FFFF of
            True -> [(characterFromCode code, '\\' : marker : digits, rest)]
            False -> []

-- | An ASCII control character by its name, such as @\NUL@. The longest
-- name wins, so @\SOH@ is one character and not @\SO@ and @H@.
readNamedEscape :: [(String, Char)] -> String -> [(Char, String, String)]
readNamedEscape [] _ = []
readNamedEscape ((name, char) : others) input =
  case stripReadPrefix name input of
    Just rest -> [(char, '\\' : name, rest)]
    Nothing -> readNamedEscape others input

stripReadPrefix :: String -> String -> Maybe String
stripReadPrefix [] input = Just input
stripReadPrefix (expected : expectedRest) (char : rest) =
  case charEqual expected char of
    True -> stripReadPrefix expectedRest rest
    False -> Nothing
stripReadPrefix _ [] = Nothing

-- | The names of the ASCII control characters of the Haskell 2010 report.
-- SOH comes before SO, so that the longer name matches first.
namedEscapes :: [(String, Char)]
namedEscapes =
  [ ("NUL", '\NUL'),
    ("SOH", '\SOH'),
    ("STX", '\STX'),
    ("ETX", '\ETX'),
    ("EOT", '\EOT'),
    ("ENQ", '\ENQ'),
    ("ACK", '\ACK'),
    ("BEL", '\BEL'),
    ("BS", '\BS'),
    ("HT", '\HT'),
    ("LF", '\LF'),
    ("VT", '\VT'),
    ("FF", '\FF'),
    ("CR", '\CR'),
    ("SO", '\SO'),
    ("SI", '\SI'),
    ("DLE", '\DLE'),
    ("DC1", '\DC1'),
    ("DC2", '\DC2'),
    ("DC3", '\DC3'),
    ("DC4", '\DC4'),
    ("NAK", '\NAK'),
    ("SYN", '\SYN'),
    ("ETB", '\ETB'),
    ("CAN", '\CAN'),
    ("EM", '\EM'),
    ("SUB", '\SUB'),
    ("ESC", '\ESC'),
    ("FS", '\FS'),
    ("GS", '\GS'),
    ("RS", '\RS'),
    ("US", '\US'),
    ("SP", '\SP'),
    ("DEL", '\DEL')
  ]

characterFromCode :: Int -> Char
characterFromCode (I# value) = C# (chr# value)

characterFromDigits :: Int -> String -> Char
characterFromDigits base digits = characterFromCode (digitsToInt base digits)

digitsToInt :: Int -> String -> Int
digitsToInt base = go 0
  where
    go value [] = value
    go value (digit : digits) = go (value * base + digitValue digit) digits

reverseRead :: [a] -> [a]
reverseRead values = reverseAppend values []

sameNumber :: Number -> Number -> Bool
sameNumber (MkNumber leftBase leftDigits) (MkNumber rightBase rightDigits) =
  andBool (intEqual leftBase rightBase) (sameDigits leftDigits rightDigits)
sameNumber (MkDecimal leftWhole leftFraction leftExponent) (MkDecimal rightWhole rightFraction rightExponent) =
  andBool
    (sameDigits leftWhole rightWhole)
    (andBool (sameFraction leftFraction rightFraction) (sameExponent leftExponent rightExponent))
sameNumber _ _ = False

sameDigits :: Digits -> Digits -> Bool
sameDigits [] [] = True
sameDigits (left : lefts) (right : rights) = andBool (intEqual left right) (sameDigits lefts rights)
sameDigits _ _ = False

sameFraction :: Maybe Digits -> Maybe Digits -> Bool
sameFraction Nothing Nothing = True
sameFraction (Just left) (Just right) = sameDigits left right
sameFraction _ _ = False

sameExponent :: Maybe Integer -> Maybe Integer -> Bool
sameExponent Nothing Nothing = True
sameExponent (Just left) (Just right) = integerEqual left right
sameExponent _ _ = False

intEqual :: Int -> Int -> Bool
intEqual (I# left) (I# right) =
  case left ==# right of
    0# -> False
    _ -> True

andBool :: Bool -> Bool -> Bool
andBool True value = value
andBool False _ = False

reverseAppend :: [a] -> [a] -> [a]
reverseAppend [] suffix = suffix
reverseAppend (value : values) suffix = reverseAppend values (value : suffix)

-- | Read an integer literal with an optional minus sign.
-- The literal can be in parentheses. A decimal literal with a fraction or an exponent fails.
parseSignedInteger :: ReadS Integer
parseSignedInteger input =
  case lexLexeme input of
    (Symbol sign, afterSign) : _ ->
      case stringEqual sign "-" of
        True -> negateIntegerResults (parseUnsignedInteger afterSign)
        False -> []
    (Punc open, afterOpen) : _ ->
      case stringEqual open "(" of
        True -> closeIntegerResults (parseSignedInteger afterOpen)
        False -> []
    _ -> parseUnsignedInteger input

parseUnsignedInteger :: ReadS Integer
parseUnsignedInteger input =
  case lexLexeme input of
    (Number (MkNumber base digits), rest) : _ -> [(numberDigitsValue (intToInteger base) digits, rest)]
    (Number (MkDecimal digits Nothing Nothing), rest) : _ -> [(numberDigitsValue 10 digits, rest)]
    _ -> []

negateIntegerResults :: [(Integer, String)] -> [(Integer, String)]
negateIntegerResults [] = []
negateIntegerResults ((value, rest) : results) =
  (negate value, rest) : negateIntegerResults results

closeIntegerResults :: [(Integer, String)] -> [(Integer, String)]
closeIntegerResults [] = []
closeIntegerResults ((value, input) : results) =
  case lexLexeme input of
    (Punc close, rest) : _ ->
      case stringEqual close ")" of
        True -> (value, rest) : closeIntegerResults results
        False -> closeIntegerResults results
    _ -> closeIntegerResults results

-- * Readers of a derived instance

-- | Read a value between parentheses.
paren :: ReadPrec a -> ReadPrec a
paren parser = do
  expectP (Punc "(")
  value <- reset parser
  expectP (Punc ")")
  return value

-- | Read a value with any number of parentheses around it.
parens :: ReadPrec a -> ReadPrec a
parens parser = parser +++ paren (parens parser)

-- | Read a list of values.
list :: ReadPrec a -> ReadPrec [a]
list parser =
  parens
    ( do
        expectP (Punc "[")
        emptyList +++ nonEmptyList
    )
  where
    emptyList = do
      expectP (Punc "]")
      return []
    nonEmptyList = do
      value <- reset parser
      values <- listTail
      return (value : values)
    listTail =
      ( do
          expectP (Punc "]")
          return []
      )
        +++ do
          expectP (Punc ",")
          nonEmptyList

-- | Read a record field that has an ordinary label.
readField :: String -> ReadPrec a -> ReadPrec a
readField name parser = do
  expectP (Ident name)
  expectP (Punc "=")
  parser

-- | Read a record field that has a symbolic label.
readSymField :: String -> ReadPrec a -> ReadPrec a
readSymField name parser = do
  expectP (Punc "(")
  expectP (Symbol name)
  expectP (Punc ")")
  expectP (Punc "=")
  parser

-- The functions below read one constructor from left to right. The first
-- parser gives the constructor, and each step applies the result to one more
-- field. Thus a derived instance has no function that holds the fields before
-- it, and its size is linear in the number of fields. They are NOINLINE,
-- because a copy in each derived instance has no advantage: the lexer uses
-- most of the time.
--
-- They are direct loops over the results. The same steps with '>>=' make a
-- list and a function for each step, and are slower.

-- | Read the name of a constructor, and give the constructor.
{-# NOINLINE readConstructor #-}
readConstructor :: String -> a -> ReadPrec a
readConstructor name constructor =
  ReadPrec (\_ input -> afterLexeme (Ident name) input (\rest -> [(constructor, rest)]))

-- | Read one field of a prefix constructor.
{-# NOINLINE readArgument #-}
readArgument :: ReadPrec (a -> b) -> ReadPrec a -> ReadPrec b
readArgument (ReadPrec functions) (ReadPrec parser) =
  ReadPrec (\context input -> applyToResults (parser (intSucc context)) (functions context input))

-- | Read one field of a record, after the given punctuation and the label.
{-# NOINLINE readRecordField #-}
readRecordField :: ReadPrec (a -> b) -> String -> String -> ReadPrec a -> ReadPrec b
readRecordField (ReadPrec functions) punctuation label (ReadPrec parser) =
  ReadPrec (\context input -> applyToResults field (functions context input))
  where
    field input =
      afterLexeme (Punc punctuation) input (\atLabel ->
        afterLexeme (Ident label) atLabel (\atEquals ->
          afterLexeme (Punc "=") atEquals (parser minPrec)))

-- | Read one field of a record that has a symbolic label.
{-# NOINLINE readSymRecordField #-}
readSymRecordField :: ReadPrec (a -> b) -> String -> String -> ReadPrec a -> ReadPrec b
readSymRecordField functions punctuation label parser = do
  function <- functions
  expectP (Punc punctuation)
  argument <- readSymField label (reset parser)
  return (function argument)

-- | Read the brace at the end of a record.
{-# NOINLINE readRecordEnd #-}
readRecordEnd :: ReadPrec a -> ReadPrec a
readRecordEnd (ReadPrec parser) = ReadPrec (\context input -> endResults (parser context input))
  where
    endResults results =
      case results of
        [] -> []
        (value, rest) : others ->
          appendList (afterLexeme (Punc "}") rest (\end -> [(value, end)])) (endResults others)

-- | Read one lexeme. If it is the given lexeme, continue with the rest of the
-- input.
afterLexeme :: Lexeme -> String -> (String -> [(a, String)]) -> [(a, String)]
afterLexeme expected input continue =
  case lexLexeme input of
    [] -> []
    (actual, rest) : _ ->
      case sameLexeme expected actual of
        True -> continue rest
        False -> []

-- | Apply each function to each value that the reader gives after it.
applyToResults :: ReadS a -> [(a -> b, String)] -> [(b, String)]
applyToResults _ [] = []
applyToResults parser ((function, rest) : functions) = applyToValues (parser rest)
  where
    applyToValues values =
      case values of
        [] -> applyToResults parser functions
        (value, end) : others -> (function value, end) : applyToValues others

-- * Primitive helpers

-- | Whether the left value is not greater than the right one.
intAtMost :: Int -> Int -> Bool
intAtMost (I# left) (I# right) =
  case (<#) right left of
    1# -> False
    _ -> True

intSucc :: Int -> Int
intSucc (I# value) = I# (value +# 1#)

intToInteger :: Int -> Integer
intToInteger (I# value) = IS value

-- | Disjunction. @(||)@ belongs to the base library.
orBool :: Bool -> Bool -> Bool
orBool True _ = True
orBool False value = value

appendList :: [a] -> [a] -> [a]
appendList [] suffix = suffix
appendList (value : values) suffix = value : appendList values suffix

-- | Parse a value from a string.
--
-- Only @readPrec@ has no default, so a derived instance writes that method
-- alone. The two list defaults must not call each other.
--
-- For a type that has a 'Show' instance, the result of 'show' must be
-- readable. That is, @read (show x) == x@ for a derived instance.
-- A value that holds a NaN is an exception, because a NaN is not equal to itself.
class Read a where
  -- | Parse a value from the start of a string. The first argument is the
  -- precedence of the context. Return each parse as a pair of the value and
  -- the rest of the string. The result is an empty list if the parse fails.
  readsPrec :: Int -> ReadS a

  -- | Parse a list of values. Instances use the default, except the
  -- instance for 'Char', which reads a string literal.
  readList :: ReadS [a]
  readPrec :: ReadPrec a
  readListPrec :: ReadPrec [a]

  readsPrec = readPrec_to_S readPrec

  -- The list default reads through 'readPrec' rather than through
  -- 'readListPrec'. GHC does the same, so an instance that gives only
  -- 'readPrec' still reads a list. The two defaults must not call each
  -- other.
  readList = readPrec_to_S (list readPrec) minPrec
  readPrec = readS_to_Prec readsPrec
  readListPrec = readS_to_Prec defaultReadListParser

defaultReadListParser :: (Read a) => Prec -> ReadS [a]
defaultReadListParser _ = readList
