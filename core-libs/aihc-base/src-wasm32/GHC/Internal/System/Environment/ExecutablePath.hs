-- | The path of the running executable on WebAssembly. This is the fallback
-- of GHC for a platform without a way to ask for the path: the first
-- program argument that the host gave, before any change from 'withArgs' or
-- 'withProgName'.
module GHC.Internal.System.Environment.ExecutablePath
  ( executablePath,
    getExecutablePath,
  )
where

import GHC.Internal.Base (Maybe (..), Monad (..), (++))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Err (errorWithoutStackTrace)
import GHC.Internal.Foreign.C.String (CString)
import GHC.Internal.Foreign.Ptr (nullPtr)
import GHC.Internal.IO (FilePath, IO (..))
import GHC.Internal.System.Posix.Internals (peekFilePath)

foreign import ccall unsafe "aihc_program_initial_name"
  c_initialProgramName :: IO CString

-- | The first program argument that the host gave.
getExecutablePath :: IO FilePath
getExecutablePath = do
  name <- c_initialProgramName
  if name /= nullPtr
    then peekFilePath name
    else errorWithoutStackTrace ("getExecutablePath: " ++ message)
  where
    message =
      "no OS specific implementation and program name couldn't be "
        ++ "found in argv"

-- | No way to ask for the path exists on this platform.
executablePath :: Maybe (IO (Maybe FilePath))
executablePath = Nothing
