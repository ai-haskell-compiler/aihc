{-# LANGUAGE ForeignFunctionInterface #-}

-- | Functions for tracing and monitoring execution.
module GHC.Internal.Debug.Trace
  ( trace,
    traceId,
    traceShow,
    traceShowId,
    traceWith,
    traceShowWith,
    traceIO,
    putTraceMsg,
    traceM,
    traceShowM,
    traceStack,
    traceEvent,
    traceEventWith,
    traceEventIO,
    flushEventLog,
    traceMarker,
    traceMarkerIO,
  )
where

import GHC.Internal.Base (Applicative (..), Monad (..), String, seq, (.), (/=))
import GHC.Internal.Control.Monad (when)
import GHC.Internal.Foreign.C.String (CString)
import GHC.Internal.Foreign.C.String.Encoding (withCStringLen)
import GHC.Internal.IO (IO)
import GHC.Internal.IO.Encoding.UTF8 (utf8)
import GHC.Internal.IO.Handle.Text (hPutStrLn)
import GHC.Internal.IO.StdHandles (stderr)
import GHC.Internal.IO.Unsafe (unsafeDupablePerformIO, unsafePerformIO)
import GHC.Internal.Int (Int64)
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.Show (Show (..))

-- | Write the message to the standard error stream.
traceIO :: String -> IO ()
traceIO = hPutStrLn stderr

-- | A deprecated spelling of 'traceIO'.
putTraceMsg :: String -> IO ()
putTraceMsg = traceIO

-- | Write the message to the standard error stream, then return the second
-- argument. The message is emitted when the result is forced.
trace :: String -> a -> a
trace message result = unsafePerformIO (traceIO message) `seq` result

-- | Like 'trace', but returns the message itself.
traceId :: String -> String
traceId message = trace message message

-- | Like 'trace', but takes a showable value instead of a message.
traceShow :: (Show a) => a -> b -> b
traceShow = trace . show

-- | Like 'traceShow', but returns the shown value itself.
traceShowId :: (Show a) => a -> a
traceShowId value = trace (show value) value

-- | Like 'trace', but the message is derived from the value that is traced.
traceWith :: (a -> String) -> a -> a
traceWith describe value = trace (describe value) value

-- | Like 'traceWith', but the description is shown rather than a 'String'.
traceShowWith :: (Show b) => (a -> b) -> a -> a
traceShowWith describe = traceWith (show . describe)

-- | Like 'trace', but in an arbitrary applicative; the message is emitted when
-- the action is sequenced.
traceM :: (Applicative f) => String -> f ()
traceM message = trace message (pure ())

-- | Like 'traceM', but takes a showable value instead of a message.
traceShowM :: (Show a, Applicative f) => a -> f ()
traceShowM = traceM . show

-- | Like 'trace'. GHC also writes the call stack, but aihc has no call stack
-- to write. Thus, this function writes only the message.
traceStack :: String -> a -> a
traceStack = trace

-- | Write the message to the eventlog as a user event, then return the
-- second argument. The message is written when the result is forced. The
-- eventlog records user events when the program runs with @+RTS -l@.
traceEvent :: String -> a -> a
traceEvent message result = unsafeDupablePerformIO (traceEventIO message) `seq` result

-- | Like 'traceEvent', but the message is derived from the value.
traceEventWith :: (a -> String) -> a -> a
traceEventWith describe value = traceEvent (describe value) value

-- | Write the message to the eventlog as a user event.
traceEventIO :: String -> IO ()
traceEventIO = traceUser eventlogUserMessage

-- | Write the buffered events to the eventlog file.
flushEventLog :: IO ()
flushEventLog = eventlogFlush

-- | Write the marker to the eventlog, then return the second argument. The
-- marker is written when the result is forced.
traceMarker :: String -> a -> a
traceMarker message result = unsafeDupablePerformIO (traceMarkerIO message) `seq` result

-- | Write the marker to the eventlog.
traceMarkerIO :: String -> IO ()
traceMarkerIO = traceUser eventlogUserMarker

-- The message is encoded only when the eventlog records user events.
traceUser :: (CString -> Int64 -> IO ()) -> String -> IO ()
traceUser write message =
  eventlogUserEnabled >>= \enabled ->
    when (enabled /= 0) (withCStringLen utf8 message (\(text, len) -> write text (fromIntegral len)))

foreign import ccall unsafe "aihc_eventlog_user_active"
  eventlogUserEnabled :: IO Int64

foreign import ccall unsafe "aihc_eventlog_user_message"
  eventlogUserMessage :: CString -> Int64 -> IO ()

foreign import ccall unsafe "aihc_eventlog_user_marker"
  eventlogUserMarker :: CString -> Int64 -> IO ()

foreign import ccall unsafe "aihc_eventlog_flush"
  eventlogFlush :: IO ()
