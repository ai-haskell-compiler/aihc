{-# LANGUAGE GHCForeignImportPrim #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Top-level handlers that end the program and report an exception.
module GHC.Internal.TopHandler
  ( flushStdHandles,
    runEntryIO,
    runIO,
    runIOFastExit,
    runMainIO,
    runNonIO,
    topHandler,
    topHandlerFastExit,
    reportError,
    reportStackOverflow,
  )
where

import GHC.Internal.Control.Exception (AsyncException (UserInterrupt), SomeException (..), catch, displayException, fromException, someExceptionContext, toException)
import GHC.Internal.Exception.Context (displayExceptionContext)
import GHC.Internal.Data.Char (isDigit)
import GHC.Internal.Data.Dynamic (toDyn)
import GHC.Internal.Data.Maybe (Maybe (..))
import GHC.Internal.Data.Typeable (tyConModule, tyConName, tyConPackage, typeOf, typeRepTyCon)
import GHC.Internal.Foreign.C.Error (Errno (..), ePIPE)
import GHC.Internal.Foreign.C.Types (CInt (..))
import GHC.Internal.Conc.Signal (setHandler)
import GHC.Internal.Conc.Sync (mkWeakThreadId, myThreadId, reportError, setUncaughtExceptionHandler, throwTo, yield)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Exception (IOErrorType (ResourceVanished), IOException (..), blockedIndefinitelyOnMVar)
import GHC.Internal.IO.StdHandles (stdout)
import GHC.Internal.Int (Int (..), Int64)
import GHC.Internal.Base (Maybe (..), Monad (..), String, const, ($), (++))
import GHC.Internal.Classes (Eq (..), Ord (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise, (&&), (||))
import GHC.Internal.Data.Foldable (all)
import GHC.Internal.IO (IO (..))
import GHC.Internal.Int (Int (..))
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.Integer (Integer)
import GHC.Internal.List (break, reverse)
import GHC.Internal.Num (Num (..))
import GHC.Internal.Real (fromIntegral)
import GHC.Internal.System.IO
import GHC.Prim (Int#, RealWorld, State#, seq#)
import GHC.Prim (seq)
import GHC.Internal.Ptr (Ptr, nullPtr)
import GHC.Internal.Weak (deRefWeak)
import GHC.Internal.System.Environment (getProgName)
import GHC.Internal.System.Exit (ExitCode (..))

-- | Run the main action. The standard handles are flushed when the
-- action returns. The top handler flushes them when the action raises an
-- exception. Then, the shutdown flushes them again, as in GHC.
runMainIO :: IO a -> IO a
runMainIO action = do
  setUncaughtExceptionHandler defaultHandler
  registerDeadlockException
  mainThread <- myThreadId
  weakMainThread <- mkWeakThreadId mainThread
  installInterruptHandler $ do
    thread <- deRefWeak weakMainThread
    case thread of
      Nothing -> return ()
      Just target -> throwTo target (toException UserInterrupt)
  result <- catch action mainHandler
  flushStdHandles
  shutdownFlush
  return result

-- | Run the main action of an executable and drop its result. The generated
-- entry module calls this function. The entry is public, thus the points-to
-- analysis of a whole program must accept that other code uses its result.
-- If the result can be any object of the program, nearly all objects then
-- become unknown to the analysis.
runEntryIO :: IO a -> IO ()
runEntryIO action = do
  _ <- runMainIO action
  return ()

-- | Install the SIGINT handler of the main thread, as GHC's
-- @install_interrupt_handler@ does. The reset mode gives the next SIGINT
-- the default action, thus a second SIGINT ends a program that does not
-- respond. As in GHC, this occurs also when the process inherits an
-- ignored SIGINT. On a host without signals, the install does nothing.
installInterruptHandler :: IO () -> IO ()
installInterruptHandler handler = do
  _ <- setHandler signalInterrupt (Just (const handler, toDyn handler))
  _ <- stgSigInstall signalInterrupt signalHandlerOnce nullPtr
  return ()

-- | SIGINT. Linux and macOS give it the same number.
signalInterrupt :: CInt
signalInterrupt = 2

-- | STG_SIG_RST of GHC's rts/Signals.h: a handler that runs once.
signalHandlerOnce :: CInt
signalHandlerOnce = -5

foreign import ccall unsafe "stg_sig_install" stgSigInstall :: CInt -> CInt -> Ptr () -> IO CInt

-- | Give 'blockedIndefinitelyOnMVar' to the runtime. GHC's runtime has this
-- exception as a static closure. The aihc runtime gets it here, and it
-- raises it in each thread that waits for an MVar when no thread can run.
-- The runtime keeps the value, thus the value is evaluated first.
registerDeadlockException :: IO ()
registerDeadlockException =
  IO
    ( \state -> case seq# blockedIndefinitelyOnMVar state of
        (# evaluatedState, evaluated #) -> case aihcSetDeadlockException# evaluated evaluatedState of
          (# next, _ #) -> (# next, () #)
    )

foreign import prim aihcSetDeadlockException# :: SomeException -> State# RealWorld -> (# State# RealWorld, Int# #)

-- | The top handler of the main thread.
mainHandler :: SomeException -> IO a
mainHandler exception = catch (handleException mainExit exception) mainHandler

mainExit :: Int -> IO a
mainExit status = do
  shutdownFlush
  exitWithStatus status

-- | The shutdown of GHC flushes the standard handles in a new thread. That
-- thread runs after the threads that are already runnable. Thus, a thread
-- that has output to write, for example a logger, writes it before the exit.
-- A 'yield' gives the same order. Only the main thread does this, because a
-- foreign callback cannot let other threads run.
shutdownFlush :: IO ()
shutdownFlush = do
  yield
  flushStdHandles

-- | Run an action. An exception that the action raises goes to 'topHandler'.
runIO :: IO a -> IO a
runIO action = catch action topHandler

-- | Run an action. An exception that the action raises goes to
-- 'topHandlerFastExit'.
runIOFastExit :: IO a -> IO a
runIOFastExit action = catch action topHandlerFastExit

-- | Evaluate a value to weak head normal form and return it.
-- An exception that the evaluation raises goes to 'topHandler'.
runNonIO :: a -> IO a
runNonIO value = catch (value `seq` return value) topHandler

-- | Handle an exception that ends the program.
-- It flushes the standard handles and then ends the process.
-- 'ExitSuccess' gives status 0 and 'ExitFailure' gives its status.
-- A broken pipe on the standard output gives status 0.
-- Another exception goes to the uncaught exception handler and gives status 1.
topHandler :: SomeException -> IO a
topHandler exception = catch (handleException safeExit exception) topHandler

-- | Handle an exception that ends the program.
-- In this implementation it ends the process in the same way as 'topHandler'.
topHandlerFastExit :: SomeException -> IO a
topHandlerFastExit exception = catch (handleException fastExit exception) topHandlerFastExit

-- | Handle an exception of the main action. The callers catch an exception
-- of this handler and call the handler again, as in GHC. But a report to
-- the standard error can fail each time, for example when the standard
-- error is a pipe without a reader. Thus, as the disaster handler of GHC
-- does, the handler ends the program with the exit status 1 when the report
-- fails. Without this, the handler and its callers make a loop that does
-- not stop, and the stack of the loop grows without a limit.
handleException :: (Int -> IO a) -> SomeException -> IO a
handleException exit exception = do
  flushStdHandles
  catch (exitForException exit exception) (exitOnReportFailure exit)

exitOnReportFailure :: (Int -> IO a) -> SomeException -> IO a
exitOnReportFailure exit _ = exit 1

exitForException :: (Int -> IO a) -> SomeException -> IO a
exitForException exit exception =
  case (fromException exception :: Maybe ExitCode) of
    Just ExitSuccess -> exit 0
    Just (ExitFailure status) -> exit status
    Nothing
      -- As in GHC, the program ends with the default action of SIGINT.
      -- Thus the parent sees a death by the signal.
      | Just UserInterrupt <- fromException exception -> exit (negate (fromIntegral signalInterrupt))
      -- As in GHC, an EPIPE error of a write to the standard output ends
      -- the program quietly. The reader of a pipe, for example head, closed
      -- the pipe.
      | isStdoutBrokenPipe exception -> exit 0
      | otherwise -> do
          reportError exception
          exit 1

-- | Whether the exception is the EPIPE error of a write to 'stdout'.
isStdoutBrokenPipe :: SomeException -> Bool
isStdoutBrokenPipe exception =
  case fromException exception of
    Just IOError {ioe_type = ResourceVanished, ioe_errno = Just errno, ioe_handle = Just handle} ->
      Errno errno == ePIPE && handle == stdout
    _ -> False

-- | Write the line @stack overflow@ to the standard error.
reportStackOverflow :: IO ()
reportStackOverflow = writeStderrLine "stack overflow"

-- | Write the exception as the default uncaught exception handler of GHC
-- 9.12 does: the program name, the type of the exception, the message, and
-- then the context. The context holds, for example, the backtrace of a
-- 'throwIO' or 'error' call. As in GHC, the text of each annotation gives
-- its own final newline. Before the report, the handler flushes the
-- standard output, as GHC does.
defaultHandler :: SomeException -> IO ()
defaultHandler exception = do
  catch (hFlush stdout) ignoreException
  programName <- getProgName
  writeStderrLine
    ( programName
        ++ ": Uncaught exception "
        ++ exceptionTypeName exception
        ++ ":\n\n"
        ++ displayException exception
        ++ case displayExceptionContext (someExceptionContext exception) of
          [] -> []
          context -> "\n\n" ++ context
    )

-- | The package, the module, and the name of the type of the exception. As
-- GHC does for its own packages, the package has no version.
exceptionTypeName :: SomeException -> String
exceptionTypeName (SomeException inner) =
  let tyCon = typeRepTyCon (typeOf inner)
   in packageWithoutVersion (tyConPackage tyCon) ++ ":" ++ tyConModule tyCon ++ "." ++ tyConName tyCon

-- | Remove a final @-1.2.3@ version from a package name.
packageWithoutVersion :: String -> String
packageWithoutVersion package =
  case break (== '-') (reverse package) of
    (version@(_ : _), '-' : name@(_ : _))
      | all isVersionCharacter version -> reverse name
    _ -> package
  where
    isVersionCharacter character = character == '.' || isDigit character

-- | Flush the standard output handles. An error during the flush is
-- dropped, because the program is about to exit.
flushStdHandles :: IO ()
flushStdHandles = do
  catch (hFlush stdout) ignoreException
  catch (hFlush stderr) ignoreException

ignoreException :: SomeException -> IO ()
ignoreException _ = return ()

safeExit :: Int -> IO a
safeExit = exitWithStatus

fastExit :: Int -> IO a
fastExit = exitWithStatus

-- | End the process. As in GHC on POSIX hosts, a status from -127 to -1
-- ends the process with the default action of the signal with the
-- negated number. A host without signals then exits with status 255, as
-- GHC does when the signal does not end the process.
exitWithStatus :: Int -> IO a
exitWithStatus status
  | status >= -127 && status <= -1 = do
      aihcExitBySignal (fromIntegral (negate status))
      exitWithCode 255
  | otherwise = exitWithCode status

exitWithCode :: Int -> IO a
exitWithCode (I# status) = IO (aihcExit# status)

foreign import ccall unsafe "aihc_exit_by_signal" aihcExitBySignal :: Int64 -> IO ()

foreign import prim aihcExit# :: Int# -> State# RealWorld -> (# State# RealWorld, a #)

writeStderrLine :: String -> IO ()
writeStderrLine = hPutStrLn stderr
