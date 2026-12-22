-- | Byte and character reads from a handle's byte buffer, shared by the
-- text reads of @GHC.IO.Handle.Text@ and the lookahead of
-- @GHC.IO.Handle.Internals@.
module GHC.Internal.IO.Handle.Read
  ( fillIfEmpty,
    readByte,
    readChar,
    readUtf8Char,
    byteMode,
    characterBytes,
  )
where

import GHC.Internal.Data.Bool (Bool (..), (&&), (||))
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Char (chr)
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Buffer (Buffer (..), isEmptyBuffer, readWord8Buf)
import GHC.Internal.IO.Encoding.Types (TextEncoding (..))
import GHC.Internal.IORef (readIORef, writeIORef)
import GHC.Internal.Int (Int)
import GHC.Internal.Base (Monad (..), String, ord, ($!))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.IO.Types (Handle__ (..))
import GHC.Internal.IO.Types qualified as Buffered (fillReadBuffer)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (div, fromIntegral, mod)
import GHC.Types (Char)
import GHC.Internal.Word (Word8)

-- | Fill the byte buffer when it is empty. The result is 'False' at the
-- end of the input.
fillIfEmpty :: Handle__ -> IO Bool
fillIfEmpty Handle__ {haByteBuffer, haDevice} = do
  buffer <- readIORef haByteBuffer
  case isEmptyBuffer buffer of
    False -> return True
    True -> do
      let empty =
            buffer
              { bufL = 0,
                bufR = 0,
                bufOffset = bufOffset buffer + fromIntegral (bufR buffer)
              }
      (count, buffer') <- Buffered.fillReadBuffer haDevice empty
      writeIORef haByteBuffer $! buffer'
      return (count > 0)

-- | Take one byte from the byte buffer.
readByte :: Handle__ -> IO (Maybe Int)
readByte handle_@Handle__ {haByteBuffer} = do
  filled <- fillIfEmpty handle_
  case filled of
    False -> return Nothing
    True -> do
      buffer <- readIORef haByteBuffer
      value <- readWord8Buf (bufRaw buffer) (bufL buffer)
      writeIORef haByteBuffer $! buffer {bufL = bufL buffer + 1}
      return (Just (fromIntegral value))

-- | Whether a handle reads and writes one byte for each character. As in
-- GHC, a binary handle has no codec, and each byte is the character with
-- the same code. Latin-1 gives the same characters. The other encodings
-- read and write UTF-8, because the runtime has no other codec.
byteMode :: Handle__ -> Bool
byteMode Handle__ {haCodec} =
  case haCodec of
    Nothing -> True
    Just encoding -> latin1Name (textEncodingName encoding)

-- | Whether an encoding name is a name of Latin-1. The comparison ignores
-- case, hyphens, underscores, the failure mode suffix, and the
-- @(checked)@ suffix of 'GHC.IO.Encoding.Latin1.latin1_checked'.
latin1Name :: String -> Bool
latin1Name name = base == "ISO88591" || base == "LATIN1" || base == "ISO88591(CHECKED)"
  where
    base = normalName name

-- | The encoding name in upper case, with no hyphens or underscores, up to
-- the first slash.
normalName :: String -> String
normalName [] = []
normalName (character : rest)
  | character == '/' = []
  | character == '-' || character == '_' = normalName rest
  | character >= 'a' && character <= 'z' = chr (ord character - 32) : normalName rest
  | otherwise = character : normalName rest
  where
    otherwise = True

-- | Read one character with the encoding of the handle.
readChar :: Handle__ -> IO (Maybe Char)
readChar handle_ =
  case byteMode handle_ of
    True -> do
      byte <- readByte handle_
      case byte of
        Nothing -> return Nothing
        Just value -> return (Just (chr value))
    False -> readUtf8Char handle_

-- | Decode one UTF-8 character. A bad sequence gives the replacement
-- character.
readUtf8Char :: Handle__ -> IO (Maybe Char)
readUtf8Char handle_ = do
  first <- readByte handle_
  case first of
    Nothing -> return Nothing
    Just leading
      | leading < 0x80 -> return (Just (chr leading))
      | leading < 0xC0 -> return (Just replacement)
      | leading < 0xE0 -> continuation (leading - 0xC0) 1
      | leading < 0xF0 -> continuation (leading - 0xE0) 2
      | otherwise -> continuation (leading - 0xF0) 3
  where
    otherwise = True
    continuation code count =
      case count == 0 of
        True -> return (Just (chr code))
        False -> do
          next <- readByte handle_
          case next of
            Nothing -> return (Just replacement)
            Just byte ->
              case byte >= 0x80 && byte < 0xC0 of
                True -> continuation (code * 64 + (byte - 0x80)) (count - 1)
                False -> return (Just replacement)
    replacement = chr 0xFFFD

-- | The bytes that 'readChar' decodes to a character. A byte-mode handle
-- has one byte for each character. The other handles use UTF-8.
characterBytes :: Bool -> Char -> [Word8]
characterBytes True character = [fromIntegral (ord character)]
characterBytes False character
  | code < 0x80 = [byte code]
  | code < 0x800 = [byte (0xC0 + code `div` 0x40), continuation code]
  | code < 0x10000 = [byte (0xE0 + code `div` 0x1000), continuation (code `div` 0x40), continuation code]
  | otherwise = [byte (0xF0 + code `div` 0x40000), continuation (code `div` 0x1000), continuation (code `div` 0x40), continuation code]
  where
    otherwise = True
    code = ord character
    byte value = fromIntegral value
    continuation value = byte (0x80 + value `mod` 0x40)
