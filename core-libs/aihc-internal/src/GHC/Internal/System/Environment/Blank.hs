-- | Environment access that allows empty values, with the signatures of
-- @System.Posix.Env@.
module GHC.Internal.System.Environment.Blank
  ( getArgs,
    getEnv,
    getEnvDefault,
    getEnvironment,
    getExecutablePath,
    getProgName,
    setEnv,
    unsetEnv,
    withArgs,
    withProgName,
  )
where

import GHC.Internal.Data.Maybe (fromMaybe)
import GHC.Internal.IO.Exception (IOErrorType (..), ioError)
import GHC.Internal.Environment (modifyFullEnvironment)
import GHC.Internal.System.Environment
  ( getArgs,
    getEnvironment,
    getExecutablePath,
    getProgName,
    lookupEnv,
    withArgs,
    withProgName,
  )
import GHC.Internal.Base (Maybe (..), String, (++), (.), (<$>))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Data.Bool (Bool (..), otherwise, (||))
import GHC.Internal.Data.Foldable (Foldable (..), all)
import GHC.Internal.IO (IO (..))
import GHC.Internal.IO.Exception (ioError)
import GHC.Internal.List (filter, takeWhile)
import GHC.Internal.System.IO.Error (mkIOError)

-- | The value of an environment variable, or 'Nothing' when the process
-- environment does not name it.
getEnv :: String -> IO (Maybe String)
getEnv = lookupEnv

-- | The value of an environment variable, or the default value when the
-- process environment does not name it.
getEnvDefault :: String -> String -> IO String
getEnvDefault name fallback = fromMaybe fallback <$> lookupEnv name

-- | Give a value to an environment variable. An empty value is a valid
-- value. When the flag is 'False', a variable that exists keeps its value.
-- Each part stops at its first NUL character. The action fails when the
-- name is empty or contains an equals sign.
setEnv :: String -> String -> Bool -> IO ()
setEnv name value overwrite
  | invalidName key = ioError (mkIOError InvalidArgument "setEnv" Nothing Nothing)
  | otherwise = modifyFullEnvironment update
  where
    key = takeWhile (/= '\NUL') name
    entryValue = takeWhile (/= '\NUL') value
    -- The check of an existing variable is in the same atomic change, so
    -- that a different thread cannot add the variable between the two.
    update entries
      | overwrite || all ((/= key) . takeWhile (/= '=')) entries = removeName key entries ++ [key ++ "=" ++ entryValue]
      | otherwise = entries

-- | Remove an environment variable. The action fails when the name is empty
-- or contains an equals sign.
unsetEnv :: String -> IO ()
unsetEnv name
  | invalidName name = ioError (mkIOError InvalidArgument "unsetEnv" Nothing Nothing)
  | otherwise = modifyFullEnvironment (removeName name)

invalidName :: String -> Bool
invalidName name = null name || '=' `elem` name

-- | Remove each @NAME=VALUE@ entry with the given name. An entry without an
-- equals sign is a name with an empty value.
removeName :: String -> [String] -> [String]
removeName name = filter ((/= name) . takeWhile (/= '='))
