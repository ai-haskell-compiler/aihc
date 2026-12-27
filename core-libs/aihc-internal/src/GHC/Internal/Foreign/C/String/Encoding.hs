-- | String marshalling through text encodings.
--
-- A 'TextEncoding' here is a name only. Thus, this module chooses a codec
-- from the name: UTF-8, UTF-16, or UTF-32, as in base. Each other name
-- gives one byte for each character, as the @CAString@ functions of
-- "Foreign.C.String" do.
--
-- A UTF-16 or UTF-32 string has a terminator of one code unit, with all
-- bytes zero. The encoding @UTF-16@ or @UTF-32@ with no byte order writes
-- a byte order mark and then big-endian code units, as base does. When it
-- reads, a byte order mark selects the byte order, and the default is
-- big-endian.
--
-- The UTF-8 encoding with the suffix @//ROUNDTRIP@ escapes each byte that
-- is not valid UTF-8 as a lone surrogate, as in base. The file system
-- encoding is this encoding.
--
-- The other UTF-8 encodings obey their failure mode, as in base. With no
-- suffix, a byte that is not valid UTF-8 or a surrogate character causes an
-- 'IOError'. The suffix @//IGNORE@ removes these items. The suffix
-- @//TRANSLIT@ decodes such a byte to U+FFFD and encodes such a character
-- to @?@.
module GHC.Internal.Foreign.C.String.Encoding
  ( peekCString,
    peekCStringLen,
    newCString,
    newCStringLen,
    withCString,
    withCStringLen,
  )
where

import GHC.Internal.Base (Applicative (..), Maybe (..), Monad (..), String, map, ($), (++), (.), (<$>), (=<<))
import GHC.Internal.Base (ord)
import GHC.Internal.Char (chr)
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bits (shiftL, shiftR, (.&.), (.|.))
import GHC.Internal.Data.Bool (not, otherwise, (&&))
import GHC.Internal.Data.Foldable (Foldable (..), all, any, concatMap)
import GHC.Internal.Enum (Enum (..))
import GHC.Internal.Foreign.C.String (CString, CStringLen)
import GHC.Internal.Foreign.C.String qualified as C
import GHC.Internal.Foreign.Marshal.Alloc (allocaBytes, mallocBytes)
import GHC.Internal.Foreign.Marshal.Array (peekArray, peekArray0, pokeArray)
import GHC.Internal.Foreign.Ptr (Ptr, castPtr, plusPtr)
import GHC.Internal.Foreign.Storable (Storable (..))
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO (throwIO)
import GHC.Internal.IO.Encoding (TextEncoding, textEncodingName)
import GHC.Internal.IO.Encoding.Failure (CodingFailureMode (..), isSurrogate)
import GHC.Internal.IO.Types (IOErrorType (..), IOException (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.List (break, filter, replicate, reverse, splitAt)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Utf8 (decodeUtf8Roundtrip, encodeUtf8Roundtrip)
import GHC.Internal.Word (Word8)

-- | The byte order of a code unit.
data ByteOrder = BigEndian | LittleEndian

-- | The codec of an encoding.
data Codec
  = -- | UTF-8 with a failure mode other than 'RoundtripFailure'.
    Utf8 CodingFailureMode
  | -- | UTF-8 that escapes each invalid byte as a lone surrogate.
    Utf8Roundtrip
  | -- | A codec with code units of a number of bytes: 2 for UTF-16 and 4
    -- for UTF-32. With no byte order, the codec has a byte order mark.
    Units Int (Maybe ByteOrder)
  | -- | One byte for each character.
    Bytes

-- | The codec of an encoding. The name can have the suffix of a failure
-- mode, such as @//IGNORE@.
codecOf :: TextEncoding -> Codec
codecOf encoding =
  case textEncodingName encoding of
    "UTF-8//ROUNDTRIP" -> Utf8Roundtrip
    "UTF8//ROUNDTRIP" -> Utf8Roundtrip
    name ->
      let (base, suffix) = break (== '/') name
       in codecOfBase (failureModeOf suffix) base

-- | The failure mode of the suffix of an encoding name.
failureModeOf :: String -> CodingFailureMode
failureModeOf suffix =
  case suffix of
    "//IGNORE" -> IgnoreCodingFailure
    "//TRANSLIT" -> TransliterateCodingFailure
    "//ROUNDTRIP" -> RoundtripFailure
    _ -> ErrorOnCodingFailure

-- | The codec of an encoding name with no failure mode. Only the UTF-8
-- codecs use the failure mode.
codecOfBase :: CodingFailureMode -> String -> Codec
codecOfBase mode name =
  case name of
    "UTF-8" -> Utf8 mode
    "UTF-8BOM" -> Utf8 mode
    "UTF8" -> Utf8 mode
    "UTF-16" -> Units 2 Nothing
    "UTF-16BE" -> Units 2 (Just BigEndian)
    "UTF-16LE" -> Units 2 (Just LittleEndian)
    "UTF-32" -> Units 4 Nothing
    "UTF-32BE" -> Units 4 (Just BigEndian)
    "UTF-32LE" -> Units 4 (Just LittleEndian)
    _ -> Bytes

-- | Read a string with a terminator of one code unit, with all bytes zero.
-- Decode the string with the given encoding.
peekCString :: TextEncoding -> CString -> IO String
peekCString encoding pointer =
  case codecOf encoding of
    Utf8 mode -> decodeChecked mode =<< peekArray0 0 (castPtr pointer)
    Utf8Roundtrip -> decodeRoundtrip <$> peekArray0 0 (castPtr pointer)
    Bytes -> C.peekCAString pointer
    Units size order -> do
      count <- unitCount size pointer 0
      decodeUnits size order <$> peekArray (count * size) (castPtr pointer)

-- | Read a string of the given length in bytes.
-- Decode the string with the given encoding.
peekCStringLen :: TextEncoding -> CStringLen -> IO String
peekCStringLen encoding (pointer, byteCount) =
  case codecOf encoding of
    Utf8 mode -> decodeChecked mode =<< peekArray byteCount (castPtr pointer)
    Utf8Roundtrip -> decodeRoundtrip <$> peekArray byteCount (castPtr pointer)
    Bytes -> C.peekCAStringLen (pointer, byteCount)
    Units size order -> decodeUnits size order <$> peekArray byteCount (castPtr pointer)

-- | Encode a string with the given encoding and add a terminator.
-- Allocate the bytes with 'mallocBytes'.
-- The caller must free the block with 'free'.
newCString :: TextEncoding -> String -> IO CString
newCString encoding string =
  case codecOf encoding of
    Utf8 mode -> C.newCString =<< encodeChecked mode string
    Utf8Roundtrip -> newRoundtrip0 string
    Bytes -> C.newCAString string
    Units size order -> do
      let bytes = encodeUnits size order string ++ replicate size 0
      pointer <- mallocBytes (length bytes)
      pokeArray pointer bytes
      pure (castPtr pointer)

-- | Encode a string with the given encoding.
-- Allocate the bytes with 'mallocBytes' and return them with their length in bytes.
-- The caller must free the block with 'free'.
newCStringLen :: TextEncoding -> String -> IO CStringLen
newCStringLen encoding string =
  case codecOf encoding of
    Utf8 mode -> C.newCStringLen =<< encodeChecked mode string
    Utf8Roundtrip -> newRoundtrip string
    Bytes -> C.newCAStringLen string
    Units size order -> do
      let bytes = encodeUnits size order string
          byteCount = length bytes
      pointer <- mallocBytes byteCount
      pokeArray pointer bytes
      pure (castPtr pointer, byteCount)

-- | Encode a string with the given encoding and add a terminator.
-- Run an action on a temporary copy of the bytes.
withCString :: TextEncoding -> String -> (CString -> IO a) -> IO a
withCString encoding string action =
  case codecOf encoding of
    Utf8 mode -> encodeChecked mode string >>= \checked -> C.withCString checked action
    Utf8Roundtrip -> withRoundtrip0 string action
    Bytes -> C.withCAString string action
    Units size order -> do
      let bytes = encodeUnits size order string ++ replicate size 0
      allocaBytes (length bytes) $ \pointer -> do
        pokeArray pointer bytes
        action (castPtr pointer)

-- | Encode a string with the given encoding.
-- Run an action on a temporary copy of the bytes and their length in bytes.
withCStringLen :: TextEncoding -> String -> (CStringLen -> IO a) -> IO a
withCStringLen encoding string action =
  case codecOf encoding of
    Utf8 mode -> encodeChecked mode string >>= \checked -> C.withCStringLen checked action
    Utf8Roundtrip -> withRoundtrip string action
    Bytes -> C.withCAStringLen string action
    Units size order -> do
      let bytes = encodeUnits size order string
          byteCount = length bytes
      allocaBytes byteCount $ \pointer -> do
        pokeArray pointer bytes
        action (castPtr pointer, byteCount)

-- | Decode UTF-8 bytes with a failure mode. The roundtrip decoder escapes
-- each byte that is not valid UTF-8 as a lone surrogate from U+DC80 to
-- U+DCFF. A valid sequence never decodes to a surrogate. Thus each
-- surrogate in the result is a byte that is not valid.
decodeChecked :: CodingFailureMode -> [Word8] -> IO String
decodeChecked mode bytes =
  case mode of
    ErrorOnCodingFailure
      | any isSurrogate decoded -> throwIO (codingError "recoverDecode" "invalid byte sequence")
      | otherwise -> pure decoded
    IgnoreCodingFailure -> pure (filter (not . isSurrogate) decoded)
    TransliterateCodingFailure -> pure (map (\character -> if isSurrogate character then '\xFFFD' else character) decoded)
    RoundtripFailure -> pure decoded
  where
    decoded = decodeRoundtrip bytes

-- | Remove or replace the surrogate characters of a string, which UTF-8
-- cannot encode, as the failure mode tells.
encodeChecked :: CodingFailureMode -> String -> IO String
encodeChecked mode string =
  case mode of
    ErrorOnCodingFailure
      | any isSurrogate string -> throwIO (codingError "recoverEncode" "invalid character")
      | otherwise -> pure string
    IgnoreCodingFailure -> pure (filter (not . isSurrogate) string)
    TransliterateCodingFailure -> pure (map (\character -> if isSurrogate character then '?' else character) string)
    RoundtripFailure -> pure string

-- | The error of a codec that cannot translate its input, as in base.
codingError :: String -> String -> IOException
codingError location description =
  IOError
    { ioe_handle = Nothing,
      ioe_type = InvalidArgument,
      ioe_location = location,
      ioe_description = description,
      ioe_errno = Nothing,
      ioe_filename = Nothing
    }

decodeRoundtrip :: [Word8] -> String
decodeRoundtrip bytes = decodeUtf8Roundtrip (map fromIntegral bytes)

encodeRoundtrip :: String -> [Word8]
encodeRoundtrip string = map fromIntegral (encodeUtf8Roundtrip string)

-- | The bytes of a string in the roundtrip encoding.
--
-- Each path that a program gives to the system goes through this encoding,
-- and almost all paths are ASCII. Such a string has one byte for each
-- character. Thus its bytes go to the memory with no list of bytes between.
data RoundtripBytes
  = -- | An ASCII string and its length.
    AsciiBytes !Int String
  | -- | The bytes of another string, and their number.
    ListedBytes !Int [Word8]

roundtripBytes :: String -> RoundtripBytes
roundtripBytes string = go 0 string
  where
    go count characters =
      case characters of
        [] -> AsciiBytes count string
        character : rest
          | character < '\x80' -> go (count + 1) rest
          | otherwise -> let bytes = encodeRoundtrip string in ListedBytes (length bytes) bytes

roundtripSize :: RoundtripBytes -> Int
roundtripSize bytes =
  case bytes of
    AsciiBytes count _ -> count
    ListedBytes count _ -> count

pokeRoundtrip :: Ptr Word8 -> RoundtripBytes -> IO ()
pokeRoundtrip pointer bytes =
  case bytes of
    AsciiBytes _ string -> go 0 string
    ListedBytes _ listed -> pokeArray pointer listed
  where
    go :: Int -> String -> IO ()
    go offset characters =
      case characters of
        [] -> pure ()
        character : rest -> pokeElemOff pointer offset (fromIntegral (ord character)) >> go (offset + 1) rest

-- | Copy the bytes of a string and a NUL terminator into fresh storage.
newRoundtrip0 :: String -> IO CString
newRoundtrip0 string = do
  let bytes = roundtripBytes string
  pointer <- mallocBytes (roundtripSize bytes + 1)
  pokeRoundtrip pointer bytes
  pokeElemOff pointer (roundtripSize bytes) 0
  pure (castPtr pointer)

-- | Copy the bytes of a string into fresh storage.
newRoundtrip :: String -> IO CStringLen
newRoundtrip string = do
  let bytes = roundtripBytes string
  pointer <- mallocBytes (roundtripSize bytes)
  pokeRoundtrip pointer bytes
  pure (castPtr pointer, roundtripSize bytes)

-- | Run an action on a temporary copy of the bytes of a string and a NUL
-- terminator.
withRoundtrip0 :: String -> (CString -> IO a) -> IO a
withRoundtrip0 string action =
  let bytes = roundtripBytes string
   in allocaBytes (roundtripSize bytes + 1) $ \pointer -> do
        pokeRoundtrip pointer bytes
        pokeElemOff pointer (roundtripSize bytes) 0
        action (castPtr pointer)

-- | Run an action on a temporary copy of the bytes of a string.
withRoundtrip :: String -> (CStringLen -> IO a) -> IO a
withRoundtrip string action =
  let bytes = roundtripBytes string
   in allocaBytes (roundtripSize bytes) $ \pointer -> do
        pokeRoundtrip pointer bytes
        action (castPtr pointer, roundtripSize bytes)

-- | The number of code units before the terminator.
unitCount :: Int -> Ptr a -> Int -> IO Int
unitCount size pointer count = do
  unit <- peekArray size (castPtr (pointer `plusPtr` (count * size)) :: Ptr Word8)
  if all (== 0) unit then pure count else unitCount size pointer (count + 1)

-- | The bytes of a string in code units of a size.
encodeUnits :: Int -> Maybe ByteOrder -> String -> [Word8]
encodeUnits size order string =
  case order of
    Just byteOrder -> concatMap (unitBytes byteOrder) (codeUnits string)
    Nothing -> concatMap (unitBytes BigEndian) (0xFEFF : codeUnits string)
  where
    codeUnits = concatMap (if size == 2 then utf16Units . ord else pure . ord)
    unitBytes byteOrder unit =
      let bigEndian = [fromIntegral (unit `shiftR` (8 * index)) | index <- [size - 1, size - 2 .. 0]]
       in case byteOrder of
            BigEndian -> bigEndian
            LittleEndian -> reverse bigEndian

-- | The UTF-16 code units of a code point.
utf16Units :: Int -> [Int]
utf16Units code
  | code < 0x10000 = [code]
  | otherwise =
      let offset = code - 0x10000
       in [0xD800 .|. (offset `shiftR` 10), 0xDC00 .|. (offset .&. 0x3FF)]

-- | The string of bytes in code units of a size. Bytes after the last
-- complete code unit are not part of the string.
decodeUnits :: Int -> Maybe ByteOrder -> [Word8] -> String
decodeUnits size order bytes =
  case (order, units BigEndian bytes) of
    (Just byteOrder, _) -> characters (units byteOrder bytes)
    (Nothing, 0xFEFF : rest) -> characters rest
    (Nothing, _) ->
      case units LittleEndian bytes of
        0xFEFF : rest -> characters rest
        _ -> characters (units BigEndian bytes)
  where
    units byteOrder remaining =
      case splitAt size remaining of
        (unit, rest)
          | length unit == size -> unitValue byteOrder unit : units byteOrder rest
          | otherwise -> []
    unitValue byteOrder unit =
      let ordered = case byteOrder of
            BigEndian -> unit
            LittleEndian -> reverse unit
       in foldl (\value byte -> (value `shiftL` 8) .|. fromIntegral byte) 0 ordered
    characters
      | size == 2 = utf16Characters
      | otherwise = map codePoint
    codePoint code
      | code <= 0x10FFFF = chr code
      | otherwise = '\xFFFD'

-- | The characters of UTF-16 code units. A surrogate pair is one
-- character.
utf16Characters :: [Int] -> String
utf16Characters units =
  case units of
    high : low : rest
      | high >= 0xD800 && high < 0xDC00 && low >= 0xDC00 && low < 0xE000 ->
          chr (0x10000 + ((high - 0xD800) `shiftL` 10) + (low - 0xDC00)) : utf16Characters rest
    unit : rest -> chr unit : utf16Characters rest
    [] -> []
