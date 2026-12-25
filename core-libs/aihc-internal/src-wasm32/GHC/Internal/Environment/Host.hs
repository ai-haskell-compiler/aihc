-- | The C environment of the process. WASI cannot start a child process, so
-- only the copy of the environment in the runtime is necessary. These
-- operations do nothing.
module GHC.Internal.Environment.Host
  ( hostSetEnv,
    hostUnsetEnv,
  )
where

import GHC.Internal.Base (Monad (..), String)
import GHC.Internal.IO (IO (..))

hostSetEnv :: String -> String -> IO ()
hostSetEnv _ _ = return ()

hostUnsetEnv :: String -> IO ()
hostUnsetEnv _ = return ()
