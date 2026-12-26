{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The instances of the 'Show' class and the helpers they share. The class
-- itself lives in "GHC.Prim.Show". This module does not import "Prelude" so
-- that the exception types can use it.
module GHC.Internal.Show
  ( Show (..),
    ShowS,
    showChar,
    showParen,
    shows,
    showString,
    showList__,
    showSpace,
    showCommaSpace,
    appPrec,
    appPrec1,
    showMultiLineString,
    intToDigit,
    showLitChar,
    showLitString,
    asciiTab,
  )
where

import GHC.Internal.Data.Bool (Bool (..), (&&))
import GHC.Internal.Char (chr)
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Int (Int (..), Int16 (..), Int32 (..), Int64 (..), Int8 (..))
import Data.Proxy (Proxy (..))
import GHC.Internal.Base (Maybe (..), String, id, (++), (.))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Stack.Types (CallStack, SrcLoc (..), getCallStack)
import GHC.Tuple (Solo (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Integer (Integer (..), compareInteger#, eqInteger#, integerAbs, integerQuotRemWord#)
import GHC.Internal.Num (Num (..))
import GHC.Prim (Int#, Word#, chr#, eqWord#, int16ToInt#, int2Word#, int32ToInt#, int64ToInt#, int8ToInt#, minusWord#, ord#, quotRemWord#, word16ToWord#, word2Int#, word32ToWord#, word64ToWord#, word8ToWord#, (+#), (<#), (==#), (>#))
import GHC.Prim.IO (MaskingState (..))
import GHC.Prim.Show (Show (..), ShowS)
import GHC.Types (Char (..))
import GHC.Internal.Word (Word (..), Word16 (..), Word32 (..), Word64 (..), Word8 (..))

-- | Show a value as a prefix of a string.
-- This is 'showsPrec' with precedence zero.
shows :: (Show a) => a -> ShowS
shows = showsPrec (I# 0#)

-- | Put a character in front of a string.
showChar :: Char -> ShowS
showChar char suffix = char : suffix

-- | Put a string in front of another string.
showString :: String -> ShowS
showString = (++)

-- | Put parentheses around the output of a function if the flag is 'True'.
-- Do not change the output if the flag is 'False'.
showParen :: Bool -> ShowS -> ShowS
showParen condition output =
  case condition of
    False -> output
    True -> showChar '(' . output . showChar ')'

-- | Put a space in front of a string.
showSpace :: ShowS
showSpace = showChar ' '

-- | Put a comma and a space in front of a string.
showCommaSpace :: ShowS
showCommaSpace = showString ", "

showListWith :: (a -> ShowS) -> [a] -> ShowS
showListWith _ [] = showString "[]"
showListWith showElement (value : values) =
  showChar '[' . showElement value . showListTail showElement values

showListTail :: (a -> ShowS) -> [a] -> ShowS
showListTail _ [] = showChar ']'
showListTail showElement (value : values) =
  showChar ',' . showElement value . showListTail showElement values

-- | Show a list with the given function for each element.
-- The output has square brackets and commas without spaces.
-- An empty list gives @[]@.
showList__ :: (a -> ShowS) -> [a] -> ShowS
showList__ = showListWith

-- | The precedence of function application. It is 10.
appPrec :: Int
appPrec = 10

-- | The precedence that is one more than 'appPrec'. It is 11.
appPrec1 :: Int
appPrec1 = 11

-- | The string in double quotes on one line. The characters are not
-- escaped, because the escape code lives with the @Show Char@ instance.
showMultiLineString :: String -> [String]
showMultiLineString value = [showChar '"' (value ++ "\"")]

-- | Make a character from a digit value from 0 to 15.
-- Values 10 to 15 give the lower case letters @a@ to @f@.
-- Any other value raises an error.
intToDigit :: Int -> Char
intToDigit digit =
  case (0 <= digit && digit < 10, 10 <= digit && digit < 16) of
    (True, _) -> chr (48 + digit)
    (_, True) -> chr (87 + digit)
    _ -> errorWithoutStackTrace "Char.intToDigit: not a digit"

instance Show Int where
  showsPrec precedence (I# value) =
    case (<#) value 0# of
      0# -> showsUnsignedInt (int2Word# value)
      _ -> showParen (precedence > 6) (showChar '-' . showsUnsignedInt (minusWord# (int2Word# 0#) (int2Word# value)))

instance Show Word where
  showsPrec _ (W# value) = showsUnsignedInt value

instance Show Word8 where
  showsPrec _ (W8# value) = showsUnsignedInt (word8ToWord# value)

instance Show Word16 where
  showsPrec _ (W16# value) = showsUnsignedInt (word16ToWord# value)

instance Show Word32 where
  showsPrec _ (W32# value) = showsUnsignedInt (word32ToWord# value)

instance Show Word64 where
  showsPrec _ (W64# value) = showsUnsignedInt (word64ToWord# value)

-- The sized signed types show like Int, because their values fit in Int.
instance Show Int8 where
  showsPrec precedence (I8# value) = showsPrec precedence (I# (int8ToInt# value))

instance Show Int16 where
  showsPrec precedence (I16# value) = showsPrec precedence (I# (int16ToInt# value))

instance Show Int32 where
  showsPrec precedence (I32# value) = showsPrec precedence (I# (int32ToInt# value))

instance Show Int64 where
  showsPrec precedence (I64# value) = showsPrec precedence (I# (int64ToInt# value))

instance Show Integer where
  showsPrec = showsSignedInteger

showsSignedInteger :: Int -> Integer -> ShowS
showsSignedInteger precedence value =
  case (<#) (compareInteger# value (IS 0#)) 0# of
    0# -> showsUnsignedInteger value
    _ -> showParen (precedence > 6) (showChar '-' . showsUnsignedInteger (integerAbs value))

showsUnsignedInteger :: Integer -> ShowS
showsUnsignedInteger value suffix =
  case integerQuotRemWord# value (int2Word# 10#) of
    (# quotient, remainder #) ->
      case eqInteger# quotient (IS 0#) of
        1# -> digitChar remainder : suffix
        _ -> showsUnsignedInteger quotient (digitChar remainder : suffix)

showsUnsignedInt :: Word# -> ShowS
showsUnsignedInt value suffix =
  case quotRemWord# value (int2Word# 10#) of
    (# quotient, remainder #) ->
      case eqWord# quotient (int2Word# 0#) of
        1# -> digitChar remainder : suffix
        _ -> showsUnsignedInt quotient (digitChar remainder : suffix)

digitChar :: Word# -> Char
digitChar digit = C# (chr# ((+#) (word2Int# digit) 48#))

instance Show Bool where
  showsPrec _ False = showString "False"
  showsPrec _ True = showString "True"

instance Show () where
  showsPrec _ () = showString "()"

-- aihc-prim defines the masking state without classes, so its instances
-- are here.
instance Eq MaskingState where
  Unmasked == Unmasked = True
  MaskedInterruptible == MaskedInterruptible = True
  MaskedUninterruptible == MaskedUninterruptible = True
  _ == _ = False

instance Show MaskingState where
  showsPrec _ Unmasked = showString "Unmasked"
  showsPrec _ MaskedInterruptible = showString "MaskedInterruptible"
  showsPrec _ MaskedUninterruptible = showString "MaskedUninterruptible"

instance Show Ordering where
  showsPrec _ LT = showString "LT"
  showsPrec _ EQ = showString "EQ"
  showsPrec _ GT = showString "GT"

instance (Show a) => Show (Maybe a) where
  showsPrec _ Nothing = showString "Nothing"
  showsPrec precedence (Just value) =
    showParen (precedence > 10) (showString "Just " . showsPrec 11 value)

-- | Put the characters of a string in front of another string, with escapes.
-- Each character uses 'showLitChar', except that a double quote gets an
-- escape and a single quote does not.
showLitString :: String -> ShowS
showLitString [] = id
showLitString ('"' : chars) = showString "\\\"" . showLitString chars
showLitString ('\'' : chars) = showChar '\'' . showLitString chars
showLitString (char : chars) = showLitChar char . showLitString chars

-- | Put one character in front of a string, with an escape if it needs one.
-- A control character, a character above 127, a backslash, and a single quote
-- get an escape. The escape of a code above 127 is a decimal number.
-- If a digit follows a numeric escape, @\\&@ separates them.
-- If @H@ follows @\\SO@, @\\&@ separates them.
showLitChar :: Char -> ShowS
showLitChar '\a' = showString "\\a"
showLitChar '\b' = showString "\\b"
showLitChar '\f' = showString "\\f"
showLitChar '\n' = showString "\\n"
showLitChar '\r' = showString "\\r"
showLitChar '\t' = showString "\\t"
showLitChar '\v' = showString "\\v"
showLitChar '\\' = showString "\\\\"
showLitChar '\'' = showString "\\'"
showLitChar char@(C# value) =
  case ord# value of
    code -> showLitCode char code

showLitCode :: Char -> Int# -> ShowS
showLitCode char code =
  case (>#) code 127# of
    1# -> showNumericEscape code
    _ ->
      case (==#) code 127# of
        1# -> showString "\\DEL"
        _ ->
          case (<#) code 32# of
            1# -> showControlEscape code
            _ -> showChar char

showControlEscape :: Int# -> ShowS
showControlEscape code =
  case (==#) code 14# of
    1# -> showShiftOutEscape
    _ -> showChar '\\' . showString (asciiControlName code)

-- A literal @H@ directly after @\\SO@ would read back as @\\SOH@, so an empty
-- escape separates them.
showShiftOutEscape :: ShowS
showShiftOutEscape suffix = showString "\\SO" (protectShiftOutEscape suffix)

protectShiftOutEscape :: String -> String
protectShiftOutEscape chars@('H' : _) = '\\' : '&' : chars
protectShiftOutEscape chars = chars

-- | The names of the ASCII control characters 0 to 31 and of the space, in
-- code order. 'showLitChar' uses the same names.
asciiTab :: [String]
asciiTab =
  [ "NUL", "SOH", "STX", "ETX", "EOT", "ENQ", "ACK", "BEL",
    "BS", "HT", "LF", "VT", "FF", "CR", "SO", "SI",
    "DLE", "DC1", "DC2", "DC3", "DC4", "NAK", "SYN", "ETB",
    "CAN", "EM", "SUB", "ESC", "FS", "GS", "RS", "US",
    "SP"
  ]

asciiControlName :: Int# -> String
asciiControlName code =
  case code of
    0# -> "NUL"
    1# -> "SOH"
    2# -> "STX"
    3# -> "ETX"
    4# -> "EOT"
    5# -> "ENQ"
    6# -> "ACK"
    7# -> "BEL"
    8# -> "BS"
    9# -> "HT"
    10# -> "LF"
    11# -> "VT"
    12# -> "FF"
    13# -> "CR"
    14# -> "SO"
    15# -> "SI"
    16# -> "DLE"
    17# -> "DC1"
    18# -> "DC2"
    19# -> "DC3"
    20# -> "DC4"
    21# -> "NAK"
    22# -> "SYN"
    23# -> "ETB"
    24# -> "CAN"
    25# -> "EM"
    26# -> "SUB"
    27# -> "ESC"
    28# -> "FS"
    29# -> "GS"
    30# -> "RS"
    _ -> "US"

showNumericEscape :: Int# -> ShowS
showNumericEscape value suffix =
  showChar '\\' (shows (IS value) (protectNumericEscape suffix))

protectNumericEscape :: String -> String
protectNumericEscape [] = []
protectNumericEscape chars@('0' : _) = '\\' : '&' : chars
protectNumericEscape chars@('1' : _) = '\\' : '&' : chars
protectNumericEscape chars@('2' : _) = '\\' : '&' : chars
protectNumericEscape chars@('3' : _) = '\\' : '&' : chars
protectNumericEscape chars@('4' : _) = '\\' : '&' : chars
protectNumericEscape chars@('5' : _) = '\\' : '&' : chars
protectNumericEscape chars@('6' : _) = '\\' : '&' : chars
protectNumericEscape chars@('7' : _) = '\\' : '&' : chars
protectNumericEscape chars@('8' : _) = '\\' : '&' : chars
protectNumericEscape chars@('9' : _) = '\\' : '&' : chars
protectNumericEscape chars = chars

instance Show Char where
  showsPrec _ char = showChar '\'' . showLitChar char . showChar '\''
  showList chars = showChar '"' . showLitString chars . showChar '"'

instance (Show a) => Show [a] where
  showsPrec _ = showList

instance Show SrcLoc where
  showsPrec precedence location =
    showParen
      (precedence >= 11)
      ( showString "SrcLoc {srcLocPackage = "
          . shows (srcLocPackage location)
          . showString ", srcLocModule = "
          . shows (srcLocModule location)
          . showString ", srcLocFile = "
          . shows (srcLocFile location)
          . showString ", srcLocStartLine = "
          . shows (srcLocStartLine location)
          . showString ", srcLocStartCol = "
          . shows (srcLocStartCol location)
          . showString ", srcLocEndLine = "
          . shows (srcLocEndLine location)
          . showString ", srcLocEndCol = "
          . shows (srcLocEndCol location)
          . showChar '}'
      )

instance Show CallStack where
  showsPrec _ stack = shows (getCallStack stack)

instance (Show a, Show b) => Show (Either a b) where
  showsPrec precedence (Left value) =
    showParen (precedence > 10) (showString "Left " . showsPrec 11 value)
  showsPrec precedence (Right value) =
    showParen (precedence > 10) (showString "Right " . showsPrec 11 value)

instance (Show a) => Show (Solo a) where
  showsPrec precedence (MkSolo value) =
    showParen (precedence > 10) (showString "MkSolo " . showsPrec 11 value)

instance Show (Proxy s) where
  showsPrec _ _ = showString "Proxy"

instance (Show a, Show b) => Show (a, b) where
  showsPrec _ (first, second) =
    showChar '(' . shows first . showChar ',' . shows second . showChar ')'

instance (Show a, Show b, Show c) => Show (a, b, c) where
  showsPrec _ (first, second, third) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ')'

instance (Show a, Show b, Show c, Show d) => Show (a, b, c, d) where
  showsPrec _ (first, second, third, fourth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e) => Show (a, b, c, d, e) where
  showsPrec _ (first, second, third, fourth, fifth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f) => Show (a, b, c, d, e, f) where
  showsPrec _ (first, second, third, fourth, fifth, sixth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ','
      . shows sixth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g) => Show (a, b, c, d, e, f, g) where
  showsPrec _ (first, second, third, fourth, fifth, sixth, seventh) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ','
      . shows sixth
      . showChar ','
      . shows seventh
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h) => Show (a, b, c, d, e, f, g, h) where
  showsPrec _ (first, second, third, fourth, fifth, sixth, seventh, eighth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ','
      . shows sixth
      . showChar ','
      . shows seventh
      . showChar ','
      . shows eighth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i) => Show (a, b, c, d, e, f, g, h, i) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j) => Show (a, b, c, d, e, f, g, h, i, j) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k) => Show (a, b, c, d, e, f, g, h, i, j, k) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l) => Show (a, b, c, d, e, f, g, h, i, j, k, l) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ','
      . shows x13
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ','
      . shows x13
      . showChar ','
      . shows x14
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n, Show o) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ','
      . shows x13
      . showChar ','
      . shows x14
      . showChar ','
      . shows x15
      . showChar ')'
