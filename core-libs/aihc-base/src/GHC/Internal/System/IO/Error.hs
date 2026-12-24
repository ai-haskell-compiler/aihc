-- | IO errors and their construction and inspection.
module GHC.Internal.System.IO.Error
  ( IOError,
    userError,
    mkIOError,
    annotateIOError,
    isAlreadyExistsError,
    isDoesNotExistError,
    isAlreadyInUseError,
    isFullError,
    isEOFError,
    isIllegalOperation,
    isPermissionError,
    isUserError,
    isResourceVanishedError,
    ioeGetErrorType,
    ioeGetLocation,
    ioeGetErrorString,
    ioeGetHandle,
    ioeGetFileName,
    ioeSetErrorType,
    ioeSetErrorString,
    ioeSetLocation,
    ioeSetHandle,
    ioeSetFileName,
    IOErrorType,
    alreadyExistsErrorType,
    doesNotExistErrorType,
    alreadyInUseErrorType,
    fullErrorType,
    eofErrorType,
    illegalOperationErrorType,
    permissionErrorType,
    userErrorType,
    resourceVanishedErrorType,
    isAlreadyExistsErrorType,
    isDoesNotExistErrorType,
    isAlreadyInUseErrorType,
    isFullErrorType,
    isEOFErrorType,
    isIllegalOperationErrorType,
    isPermissionErrorType,
    isUserErrorType,
    isResourceVanishedErrorType,
    ioError,
    catchIOError,
    tryIOError,
    modifyIOError,
  )
where

import GHC.Internal.Base (Maybe (..), String, (.))
import GHC.Internal.Classes (Eq (..))
import GHC.Internal.Control.Exception.Base (catch, throwIO, try)
import GHC.Internal.Data.Bool (Bool (..))
import GHC.Internal.Data.Either (Either (..))
import GHC.Internal.Exception.Type (NoBacktrace (..))
import GHC.Internal.IO (FilePath, IO (..))
import GHC.Internal.IO.Exception (IOError, IOErrorType (..), IOException (..), ioError, userError)
import GHC.Internal.IO.Exception (IOError, ioError, userError)
import GHC.Internal.IO.Types (Handle)

-- | Run the action. Return 'Left' if it raises an 'IOError'.
-- Return 'Right' with the result otherwise.
tryIOError :: IO a -> IO (Either IOError a)
tryIOError = try

-- | Make an 'IOError' from an error type, a location, a handle, and a file path.
-- The description of the error is empty.
mkIOError :: IOErrorType -> String -> Maybe Handle -> Maybe FilePath -> IOError
mkIOError errorType location handle path =
  IOError
    { ioe_type = errorType,
      ioe_location = location,
      ioe_description = "",
      ioe_errno = Nothing,
      ioe_handle = handle,
      ioe_filename = path
    }

-- | Each of these functions tests the type of an 'IOError'.
-- For example, 'isEOFError' returns 'True' if the type is 'eofErrorType'.
isAlreadyExistsError, isDoesNotExistError, isAlreadyInUseError, isFullError, isEOFError, isIllegalOperation, isPermissionError, isUserError, isResourceVanishedError :: IOError -> Bool
isAlreadyExistsError = isAlreadyExistsErrorType . ioeGetErrorType
isDoesNotExistError = isDoesNotExistErrorType . ioeGetErrorType
isAlreadyInUseError = isAlreadyInUseErrorType . ioeGetErrorType
isFullError = isFullErrorType . ioeGetErrorType
isEOFError = isEOFErrorType . ioeGetErrorType
isIllegalOperation = isIllegalOperationErrorType . ioeGetErrorType
isPermissionError = isPermissionErrorType . ioeGetErrorType
isUserError = isUserErrorType . ioeGetErrorType
isResourceVanishedError = isResourceVanishedErrorType . ioeGetErrorType

-- | Each of these values is one type of 'IOError'.
-- For example, 'eofErrorType' is the type for the end of a file.
alreadyExistsErrorType, doesNotExistErrorType, alreadyInUseErrorType, fullErrorType, eofErrorType, illegalOperationErrorType, permissionErrorType, userErrorType, resourceVanishedErrorType :: IOErrorType
alreadyExistsErrorType = AlreadyExists
doesNotExistErrorType = NoSuchThing
alreadyInUseErrorType = ResourceBusy
fullErrorType = ResourceExhausted
eofErrorType = EOF
illegalOperationErrorType = IllegalOperation
permissionErrorType = PermissionDenied
userErrorType = UserError
resourceVanishedErrorType = ResourceVanished

-- | Each of these functions tests if an 'IOErrorType' is one given type.
-- For example, 'isEOFErrorType' tests for 'eofErrorType'.
isAlreadyExistsErrorType, isDoesNotExistErrorType, isAlreadyInUseErrorType, isFullErrorType, isEOFErrorType, isIllegalOperationErrorType, isPermissionErrorType, isUserErrorType, isResourceVanishedErrorType :: IOErrorType -> Bool
isAlreadyExistsErrorType = (== AlreadyExists)
isDoesNotExistErrorType = (== NoSuchThing)
isAlreadyInUseErrorType = (== ResourceBusy)
isFullErrorType = (== ResourceExhausted)
isEOFErrorType = (== EOF)
isIllegalOperationErrorType = (== IllegalOperation)
isPermissionErrorType = (== PermissionDenied)
isUserErrorType = (== UserError)
isResourceVanishedErrorType = (== ResourceVanished)

-- | Get the type of the error.
ioeGetErrorType :: IOError -> IOErrorType
ioeGetErrorType = ioe_type

-- | Get the description of the error.
-- The type of the error does not change the result.
ioeGetErrorString :: IOError -> String
ioeGetErrorString exception =
  case isUserErrorType (ioe_type exception) of
    True -> ioe_description exception
    False -> ioe_description exception

-- | Get the location of the error.
ioeGetLocation :: IOError -> String
ioeGetLocation = ioe_location

-- | Get the handle of the error, if it has one.
ioeGetHandle :: IOError -> Maybe Handle
ioeGetHandle = ioe_handle

-- | Get the file path of the error, if it has one.
ioeGetFileName :: IOError -> Maybe FilePath
ioeGetFileName = ioe_filename

-- | Return the error with a new type.
ioeSetErrorType :: IOError -> IOErrorType -> IOError
ioeSetErrorType exception errorType = exception {ioe_type = errorType}

-- | Return the error with a new description.
ioeSetErrorString :: IOError -> String -> IOError
ioeSetErrorString exception description = exception {ioe_description = description}

-- | Return the error with a new location.
ioeSetLocation :: IOError -> String -> IOError
ioeSetLocation exception location = exception {ioe_location = location}

-- | Return the error with a new handle.
ioeSetHandle :: IOError -> Handle -> IOError
ioeSetHandle exception handle = exception {ioe_handle = Just handle}

-- | Return the error with a new file path.
ioeSetFileName :: IOError -> FilePath -> IOError
ioeSetFileName exception path = exception {ioe_filename = Just path}

-- | Run the action. If it raises an 'IOError', raise the result of the
-- function on that error instead.
modifyIOError :: (IOError -> IOError) -> IO a -> IO a
modifyIOError function action = catch action (\exception -> throwIO (NoBacktrace (function exception)))

-- | Return the error with a new location.
-- A handle or a file path that is 'Just' replaces the old one.
-- A value that is 'Nothing' keeps the old one.
annotateIOError :: IOError -> String -> Maybe Handle -> Maybe FilePath -> IOError
annotateIOError exception location handle path =
  exception
    { ioe_handle = orElse handle (ioe_handle exception),
      ioe_location = location,
      ioe_filename = orElse path (ioe_filename exception)
    }

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just value) _ = Just value
orElse Nothing fallback = fallback

-- | Run the action. If it raises an 'IOError', run the handler on that error.
catchIOError :: IO a -> (IOError -> IO a) -> IO a
catchIOError = catch
