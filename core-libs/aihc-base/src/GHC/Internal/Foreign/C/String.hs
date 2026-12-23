-- | C strings. The foreign encoding of this library is UTF-8, so the
-- @CString@ functions encode and decode UTF-8; the @CAString@ functions
-- truncate each character to a byte, as in base.
module GHC.Internal.Foreign.C.String
  ( CString,
    CStringLen,
    peekCString,
    peekCStringLen,
    newCString,
    newCStringLen,
    withCString,
    withCStringLen,
    charIsRepresentable,
    castCharToCChar,
    castCCharToChar,
    castCharToCUChar,
    castCUCharToChar,
    castCharToCSChar,
    castCSCharToChar,
    peekCAString,
    peekCAStringLen,
    newCAString,
    newCAStringLen,
    withCAString,
    withCAStringLen,
    CWString,
    CWStringLen,
    peekCWString,
    peekCWStringLen,
    newCWString,
    newCWStringLen,
    withCWString,
    withCWStringLen,
  )
where

import GHC.Internal.Base (Functor (..), Monad (..), String, map, ($))
import GHC.Internal.Base (ord)
import GHC.Internal.Char (Char (..))
import GHC.Internal.Char (chr)
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Foldable (Foldable (..))
import GHC.Internal.Foreign.C.Types (CChar (..), CSChar (..), CUChar (..), CWchar (..))
import GHC.Internal.Foreign.Marshal.Alloc (allocaBytes, mallocBytes)
import GHC.Internal.Foreign.Marshal.Array (peekArray, peekArray0, pokeArray, pokeArray0)
import GHC.Internal.Foreign.Ptr (Ptr, castPtr)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Utf8 (decodeUtf8, encodeUtf8)
import GHC.Internal.Word (Word8)

-- | A pointer to a C string of char values.
type CString = Ptr CChar

-- | A pointer to a C string and its length in bytes.
type CStringLen = (Ptr CChar, Int)

-- | A pointer to a wide C string of wchar_t values.
type CWString = Ptr CWchar

-- | A pointer to a wide C string and its length in wchar_t units.
type CWStringLen = (Ptr CWchar, Int)

-- | Read a NUL-terminated UTF-8 string.
peekCString :: CString -> IO String
peekCString pointer = fmap decodeBytes (peekBytes0 pointer)

-- | Read a UTF-8 string of the given byte length.
peekCStringLen :: CStringLen -> IO String
peekCStringLen (pointer, byteCount) = fmap decodeBytes (peekBytes pointer byteCount)

-- | Allocate a NUL-terminated UTF-8 copy of the string with 'mallocBytes'.
newCString :: String -> IO CString
newCString string = newBytes0 (encodeBytes string)

-- | Allocate a UTF-8 copy of the string with 'mallocBytes' and return its
-- byte length.
newCStringLen :: String -> IO CStringLen
newCStringLen string = newBytes (encodeBytes string)

-- | Run an action on a temporary NUL-terminated UTF-8 copy of the string.
withCString :: String -> (CString -> IO a) -> IO a
withCString string = withBytes0 (encodeBytes string)

-- | Run an action on a temporary UTF-8 copy of the string and its byte
-- length.
withCStringLen :: String -> (CStringLen -> IO a) -> IO a
withCStringLen string = withBytes (encodeBytes string)

-- | Whether the foreign encoding can represent the character. UTF-8
-- represents every character.
charIsRepresentable :: Char -> IO Bool
charIsRepresentable _ = return True

-- | Change a character to a 'CChar'.
-- The function keeps only the low 8 bits of the character code.
castCharToCChar :: Char -> CChar
castCharToCChar character = CChar (fromIntegral (ord character))

-- | Change a 'CChar' to a character.
-- The function treats the 'CChar' as an unsigned byte.
castCCharToChar :: CChar -> Char
castCCharToChar (CChar value) = chr (fromIntegral (fromIntegral value :: Word8))

-- | Change a character to a 'CUChar'.
-- The function keeps only the low 8 bits of the character code.
castCharToCUChar :: Char -> CUChar
castCharToCUChar character = CUChar (fromIntegral (ord character))

-- | Change a 'CUChar' to a character.
castCUCharToChar :: CUChar -> Char
castCUCharToChar (CUChar value) = chr (fromIntegral value)

-- | Change a character to a 'CSChar'.
-- The function keeps only the low 8 bits of the character code.
castCharToCSChar :: Char -> CSChar
castCharToCSChar character = CSChar (fromIntegral (ord character))

-- | Change a 'CSChar' to a character.
-- The function treats the 'CSChar' as an unsigned byte.
castCSCharToChar :: CSChar -> Char
castCSCharToChar (CSChar value) = chr (fromIntegral (fromIntegral value :: Word8))

-- | Read a NUL-terminated string one byte per character.
peekCAString :: CString -> IO String
peekCAString pointer = fmap (map byteToChar) (peekBytes0 pointer)

-- | Read a string of the given length one byte per character.
peekCAStringLen :: CStringLen -> IO String
peekCAStringLen (pointer, byteCount) = fmap (map byteToChar) (peekBytes pointer byteCount)

-- | Allocate a NUL-terminated copy of the string, one byte per character.
newCAString :: String -> IO CString
newCAString string = newBytes0 (map charToByte string)

-- | Allocate a copy of the string, one byte per character, and return its
-- length.
newCAStringLen :: String -> IO CStringLen
newCAStringLen string = newBytes (map charToByte string)

-- | Run an action on a temporary NUL-terminated copy of the string, one
-- byte per character.
withCAString :: String -> (CString -> IO a) -> IO a
withCAString string = withBytes0 (map charToByte string)

-- | Run an action on a temporary copy of the string, one byte per
-- character, and its length.
withCAStringLen :: String -> (CStringLen -> IO a) -> IO a
withCAStringLen string = withBytes (map charToByte string)

-- | Read a NUL-terminated wide string. Each @wchar_t@ is one UTF-32
-- code point.
peekCWString :: CWString -> IO String
peekCWString pointer = fmap (map wcharToChar) (peekArray0 0 pointer)

-- | Read a wide string of the given length in @wchar_t@ units.
peekCWStringLen :: CWStringLen -> IO String
peekCWStringLen (pointer, count) = fmap (map wcharToChar) (peekArray count pointer)

-- | Allocate a NUL-terminated wide copy of the string with 'mallocBytes'.
newCWString :: String -> IO CWString
newCWString string = do
  let wchars = map charToWchar string
  pointer <- mallocBytes ((length wchars + 1) * wcharSize)
  pokeArray0 0 pointer wchars
  return pointer

-- | Allocate a wide copy of the string with 'mallocBytes' and return its
-- length in @wchar_t@ units.
newCWStringLen :: String -> IO CWStringLen
newCWStringLen string = do
  let wchars = map charToWchar string
      count = length wchars
  pointer <- mallocBytes (count * wcharSize)
  pokeArray pointer wchars
  return (pointer, count)

-- | Run an action on a temporary NUL-terminated wide copy of the string.
withCWString :: String -> (CWString -> IO a) -> IO a
withCWString string action =
  let wchars = map charToWchar string
   in allocaBytes ((length wchars + 1) * wcharSize) $ \pointer -> do
        pokeArray0 0 pointer wchars
        action pointer

-- | Run an action on a temporary wide copy of the string and its length
-- in @wchar_t@ units.
withCWStringLen :: String -> (CWStringLen -> IO a) -> IO a
withCWStringLen string action =
  let wchars = map charToWchar string
      count = length wchars
   in allocaBytes (count * wcharSize) $ \pointer -> do
        pokeArray pointer wchars
        action (pointer, count)

wcharSize :: Int
wcharSize = 4

wcharToChar :: CWchar -> Char
wcharToChar (CWchar value) = chr (fromIntegral value)

charToWchar :: Char -> CWchar
charToWchar character = CWchar (fromIntegral (ord character))

encodeBytes :: String -> [Word8]
encodeBytes string = map fromIntegral (encodeUtf8 string)

decodeBytes :: [Word8] -> String
decodeBytes bytes = decodeUtf8 (map fromIntegral bytes)

byteToChar :: Word8 -> Char
byteToChar byte = chr (fromIntegral byte)

charToByte :: Char -> Word8
charToByte character = fromIntegral (ord character)

peekBytes0 :: Ptr a -> IO [Word8]
peekBytes0 pointer = peekArray0 0 (castPtr pointer)

peekBytes :: Ptr a -> Int -> IO [Word8]
peekBytes pointer byteCount = peekArray byteCount (castPtr pointer)

newBytes0 :: [Word8] -> IO (Ptr a)
newBytes0 bytes = do
  pointer <- mallocBytes (length bytes + 1)
  pokeArray0 0 pointer bytes
  return (castPtr pointer)

newBytes :: [Word8] -> IO (Ptr a, Int)
newBytes bytes = do
  let byteCount = length bytes
  pointer <- mallocBytes byteCount
  pokeArray pointer bytes
  return (castPtr pointer, byteCount)

withBytes0 :: [Word8] -> (Ptr a -> IO b) -> IO b
withBytes0 bytes action =
  allocaBytes (length bytes + 1) $ \pointer -> do
    pokeArray0 0 pointer bytes
    action (castPtr pointer)

withBytes :: [Word8] -> ((Ptr a, Int) -> IO b) -> IO b
withBytes bytes action =
  let byteCount = length bytes
   in allocaBytes byteCount $ \pointer -> do
        pokeArray pointer bytes
        action (castPtr pointer, byteCount)
