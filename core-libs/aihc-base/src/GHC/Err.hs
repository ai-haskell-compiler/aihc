{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE MagicHash #-}

module GHC.Err
  ( error,
    errorWithoutStackTrace,
    undefined,
  )
where

import GHC.Exception (errorCallException, errorCallWithCallStackException)
import GHC.Internal.Base (String)
import GHC.Prim (raise#)
import GHC.Stack.Types (HasCallStack)
import GHC.Types (RuntimeRep, TYPE)

-- | Stop the program with a message and the call stack of the call site.
error :: forall (r :: RuntimeRep) (a :: TYPE r). (HasCallStack) => String -> a
error message = raise# (errorCallWithCallStackException message ?callStack)

-- | Stop the program with a message.
-- It is the same as 'error', but it does not show the call stack.
errorWithoutStackTrace :: forall (r :: RuntimeRep) (a :: TYPE r). String -> a
errorWithoutStackTrace message = raise# (errorCallException message)

-- | A value that stops the program with an error when the program evaluates it.
-- Use it as a placeholder for a missing value.
undefined :: forall (r :: RuntimeRep) (a :: TYPE r). (HasCallStack) => a
undefined = raise# (errorCallWithCallStackException "Prelude.undefined" ?callStack)
