{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE MagicHash #-}

module GHC.Internal.Exception.Type
  ( Exception (..),
    SomeException (..),
    HasExceptionContext,
    ExceptionWithContext (..),
    NoBacktrace (..),
    WhileHandling (..),
    someExceptionContext,
    addExceptionContext,
    mapExceptionContext,
  )
where

import Data.Typeable.Internal (Typeable, cast)
import GHC.Internal.Exception.Context (ExceptionAnnotation (..), ExceptionContext, addExceptionAnnotation, emptyExceptionContext)
import GHC.Prim ((>=#))
import GHC.Prim.Base (Maybe (..), String)
import GHC.Prim.Show (Show (..))
import GHC.Types (Bool (..), Int (..), isTrue#)

class (Typeable e, Show e) => Exception e where
  toException :: e -> SomeException
  toException = SomeException

  fromException :: SomeException -> Maybe e
  fromException (SomeException exception) = cast exception

  displayException :: e -> String
  displayException = show

  -- | Whether 'GHC.IO.throwIO' and 'GHC.Exception.throw' add a backtrace
  -- to the context of this exception. As in GHC 9.12, aihc collects only
  -- the 'GHC.Stack.HasCallStack' backtrace.
  backtraceDesired :: e -> Bool
  backtraceDesired _ = True

-- | The context of the exception that a handler catches. An unsolved
-- constraint gets the empty context, as in GHC.
type HasExceptionContext = (?exceptionContext :: ExceptionContext)

data SomeException = forall e. (Exception e, HasExceptionContext) => SomeException e

someExceptionContext :: SomeException -> ExceptionContext
someExceptionContext (SomeException _) = ?exceptionContext

addExceptionContext :: (ExceptionAnnotation a) => a -> SomeException -> SomeException
addExceptionContext annotation = mapExceptionContext (addExceptionAnnotation annotation)

mapExceptionContext :: (ExceptionContext -> ExceptionContext) -> SomeException -> SomeException
mapExceptionContext function exception@(SomeException value) =
  let ?exceptionContext = function (someExceptionContext exception)
   in SomeException value

data ExceptionWithContext e = ExceptionWithContext ExceptionContext e

instance (Show e) => Show (ExceptionWithContext e) where
  showsPrec _ (ExceptionWithContext _ exception) suffix =
    "ExceptionWithContext _ " ++ show exception ++ suffix

instance (Exception e) => Exception (ExceptionWithContext e) where
  toException (ExceptionWithContext context exception) =
    case toException exception of
      SomeException value ->
        let ?exceptionContext = context
         in SomeException value
  fromException exception =
    case fromException exception of
      Just value -> Just (ExceptionWithContext (someExceptionContext exception) value)
      Nothing -> Nothing
  displayException (ExceptionWithContext _ exception) = displayException exception
  backtraceDesired (ExceptionWithContext _ exception) = backtraceDesired exception

-- | An exception that does not want a backtrace when it is thrown. GHC
-- uses it to throw an exception again without a new backtrace. See
-- 'Control.Exception.rethrowIO'.
newtype NoBacktrace e = NoBacktrace e

instance (Show e) => Show (NoBacktrace e) where
  showsPrec precedence (NoBacktrace exception) suffix
    | needsParentheses precedence = '(' : body (')' : suffix)
    | True = body suffix
    where
      body rest = "NoBacktrace " ++ showsPrec (I# 11#) exception rest

instance (Exception e) => Exception (NoBacktrace e) where
  toException (NoBacktrace exception) = toException exception
  fromException exception =
    case fromException exception of
      Just value -> Just (NoBacktrace value)
      Nothing -> Nothing
  backtraceDesired _ = False

-- | An annotation that gives the exception that was in handling when a
-- handler raised a different exception.
newtype WhileHandling = WhileHandling SomeException

instance Show WhileHandling where
  showsPrec precedence (WhileHandling exception) suffix
    | needsParentheses precedence = '(' : body (')' : suffix)
    | True = body suffix
    where
      body rest = "WhileHandling " ++ showsPrec (I# 11#) exception rest

-- | As in GHC 9.12, each line after the first gets a @  |@ prefix, and
-- each line ends with a newline.
instance ExceptionAnnotation WhileHandling where
  displayExceptionAnnotation (WhileHandling exception) =
    "While handling " ++ case splitLines (displayException exception) of
      [] -> ""
      first : rest -> joinLines (first : prefixLines rest)
    where
      prefixLines [] = []
      prefixLines (line : lines') = prefixLine line : prefixLines lines'
      prefixLine [] = "  |"
      prefixLine line = "  | " ++ line

-- | 'Data.OldList.lines'. That module sits above this one.
splitLines :: String -> [String]
splitLines [] = []
splitLines text =
  case breakLine text of
    (line, rest) -> line : rest
  where
    breakLine [] = ([], [])
    breakLine ('\n' : rest) = ([], splitLines rest)
    breakLine (character : rest) =
      case breakLine rest of
        (line, lines') -> (character : line, lines')

-- | 'Data.OldList.unlines'. That module sits above this one.
joinLines :: [String] -> String
joinLines [] = []
joinLines (line : lines') = line ++ ('\n' : joinLines lines')

instance Show SomeException where
  showsPrec precedence (SomeException exception) = showsPrec precedence exception

-- | As in GHC 9.12, 'toException' removes the context. Thus 'throwIO' on a
-- caught 'SomeException' gives one new backtrace and not two. To keep the
-- context, use 'Control.Exception.rethrowIO'.
instance Exception SomeException where
  toException (SomeException exception) =
    let ?exceptionContext = emptyExceptionContext
     in SomeException exception
  fromException = Just
  displayException (SomeException exception) = displayException exception
  backtraceDesired (SomeException exception) = backtraceDesired exception

-- | Whether a constructor application needs parentheses at this
-- precedence. aihc-prim has no 'Ord' instance for 'Int'.
needsParentheses :: Int -> Bool
needsParentheses (I# precedence) = isTrue# (precedence >=# 11#)

-- | List append. "GHC.Internal.Base" of aihc-base defines the exported
-- operator, but this module is in aihc-prim, below that module.
(++) :: [a] -> [a] -> [a]
(++) [] right = right
(++) (value : rest) right = value : (rest ++ right)

infixr 5 ++
