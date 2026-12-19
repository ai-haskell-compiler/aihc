module Main (main) where

import Foreign.C.Types (CInt (..))
import qualified System.Posix.Internals as Posix

-- unliftio imports the open flags of GHC this way.
foreign import ccall unsafe "HsBase.h __hscore_o_rdonly" o_RDONLY :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_wronly" o_WRONLY :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_rdwr" o_RDWR :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_append" o_APPEND :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_creat" o_CREAT :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_excl" o_EXCL :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_trunc" o_TRUNC :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_noctty" o_NOCTTY :: CInt

foreign import ccall unsafe "HsBase.h __hscore_o_nonblock" o_NONBLOCK :: CInt

main :: IO ()
main =
  print
    [ o_RDONLY == Posix.o_RDONLY,
      o_WRONLY == Posix.o_WRONLY,
      o_RDWR == Posix.o_RDWR,
      o_APPEND == Posix.o_APPEND,
      o_CREAT == Posix.o_CREAT,
      o_EXCL == Posix.o_EXCL,
      o_TRUNC == Posix.o_TRUNC,
      o_NOCTTY == Posix.o_NOCTTY,
      o_NONBLOCK == Posix.o_NONBLOCK
    ]
