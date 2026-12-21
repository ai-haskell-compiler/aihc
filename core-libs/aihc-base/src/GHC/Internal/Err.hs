{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE MagicHash #-}

module GHC.Internal.Err
  ( error,
    errorWithoutStackTrace,
    undefined,
  )
where

import GHC.Internal.Exception (errorCallException, errorCallWithCallStackException)
import GHC.Internal.Base (String)
import GHC.Prim (raise#)
import GHC.Internal.Stack.Types (HasCallStack)
import GHC.Types (RuntimeRep, TYPE)

-- | Raise an 'ErrorCall' exception with a message and the call stack of the call site.
-- The program stops if it does not catch the exception.
error :: forall (r :: RuntimeRep) (a :: TYPE r). (HasCallStack) => String -> a
error message = raise# (errorCallWithCallStackException message ?callStack)

-- | Raise an 'ErrorCall' exception with a message.
-- It is the same as 'error', but it does not show the call stack.
errorWithoutStackTrace :: forall (r :: RuntimeRep) (a :: TYPE r). String -> a
errorWithoutStackTrace message = raise# (errorCallException message)

-- | A value that raises an 'ErrorCall' exception when the program evaluates it.
-- Use it as a placeholder for a missing value.
undefined :: forall (r :: RuntimeRep) (a :: TYPE r). (HasCallStack) => a
undefined = raise# (errorCallWithCallStackException "Prelude.undefined" ?callStack)
