-- | The main loop of a native splice program.
--
-- With @--unsafe-disable-th-sandbox@, the compiler runs the splices of a
-- module in a native program, not in a WebAssembly instance. The program
-- has no sandbox. The compiler makes the main module of the program. That
-- module gives the closures of the splices to 'serveSplices'.
--
-- The program and the compiler use the same lines as the WebAssembly
-- engine. The C functions of @cbits/aihc_native_engine.c@ read and write
-- these lines.
module Aihc.TH.NativeEngine
  ( serveSplices,
    LoaderCommand,
    LoaderOwns,
    serveLoaded,
  )
where

import Control.Exception (ErrorCall (..), SomeException, toException, try)
import Foreign.C.String (withCStringLen)
import Foreign.C.Types (CChar, CInt, CSize)
import Foreign.Ptr (FunPtr, Ptr, nullPtr)
import System.IO (hFlush, stdout)

-- | Move the protocol away from the standard streams.
foreign import ccall unsafe "aihc_native_engine_start" engineStart :: IO ()

-- | Reply to the command of the last splice, and give the index of the
-- next splice. The result is negative at the end of the input.
foreign import ccall unsafe "aihc_native_engine_next" engineNext :: IO Int

-- | Tell the compiler that the splice raised an exception.
foreign import ccall unsafe "aihc_native_engine_fail" engineFail :: Ptr CChar -> Int -> IO ()

-- | Run the splices that the compiler asks for, by their index in the
-- list, until the end of the input.
serveSplices :: [IO ()] -> IO ()
serveSplices closures = engineStart >> loop
  where
    loop = do
      index <- engineNext
      if index < 0
        then pure ()
        else do
          result <- case drop index closures of
            closure : _ -> try closure
            [] -> pure (Left (toException (ErrorCall ("unknown closure " <> show index))))
          -- The standard output of a splice goes to the standard error of
          -- the compiler. Write it before the reply.
          hFlush stdout
          case result of
            Left exception -> withCStringLen (show (exception :: SomeException)) (uncurry engineFail)
            Right () -> pure ()
          loop

-- | The C function of a loader that does one command of the protocol:
-- @aihc_native_loader_command@ of @aihc-data/native/aihc_native_loader.c@.
type LoaderCommand = Ptr CChar -> IO (Ptr CChar)

-- | The C function of a loader that tells if a range of memory has loaded
-- code: @aihc_native_loader_owns@.
type LoaderOwns = Ptr () -> CSize -> IO CInt

-- | Reply to the command of the last splice, and give the address of the
-- next closure. The address is null at the end of the input. The call is
-- safe, so the threads of a splice continue to run while the program
-- waits.
foreign import ccall safe "aihc_native_engine_next_loaded" engineNextLoaded :: FunPtr LoaderCommand -> FunPtr LoaderOwns -> IO (Ptr ())

-- | Keep the values of the CAFs after their evaluation.
foreign import ccall unsafe "aihc_keep_cafs" keepCafs :: IO ()

-- | The main loop of an image that runs the splices of loaded code. The
-- compiler loads the objects of the splices of a module into the memory
-- of the program with the commands of the loader. Then it sends the
-- address of the closure of each splice. The requests and the messages of
-- a splice are the same as with 'serveSplices'.
--
-- A closure can use a CAF that an earlier closure evaluated. The compiler
-- does not tell the run-time system about the loaded code. Thus the
-- program tells the run-time system to keep the value of each CAF before
-- it runs a closure. The last argument runs the closure at an address. The
-- image gives it, because the lint of the core libraries does not allow
-- the change of an address into a closure.
serveLoaded :: FunPtr LoaderCommand -> FunPtr LoaderOwns -> (Ptr () -> IO ()) -> IO ()
serveLoaded command owns closureAction = keepCafs >> engineStart >> loop
  where
    loop = do
      closure <- engineNextLoaded command owns
      if closure == nullPtr
        then pure ()
        else do
          result <- try (closureAction closure)
          -- The standard output of a splice goes to the standard error of
          -- the compiler. Write it before the reply.
          hFlush stdout
          case result of
            Left exception -> withCStringLen (show (exception :: SomeException)) (uncurry engineFail)
            Right () -> pure ()
          loop
