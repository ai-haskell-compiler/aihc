{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Call-stack rendering. GHC spreads these over @GHC.Stack@ and
-- @GHC.Exception@; they live here so that @GHC.Exception@ can render a
-- call stack without importing @GHC.Stack@.
module GHC.Internal.Stack
  ( popCallStack,
    prettyCallStack,
    prettyCallStackLines,
    prettySrcLoc,
    SrcLoc (..),
    CallStack,
    HasCallStack,
    emptyCallStack,
    freezeCallStack,
    fromCallSiteList,
    getCallStack,
    pushCallStack,
    callStack,
    currentCallStack,
    withFrozenCallStack,
    whoCreated,
    CostCentreStack,
    CostCentre,
    getCurrentCCS,
    getCCSOf,
    clearCCS,
    ccsCC,
    ccsParent,
    ccLabel,
    ccModule,
    ccSrcSpan,
    ccsToStrings,
    renderStack,
  )
where

import GHC.Internal.Base (String)
import GHC.Internal.Stack.Types (CallStack (..), SrcLoc (..), getCallStack)
import GHC.Prim (Word#, chr#, eqWord#, int2Word#, minusWord#, quotRemWord#, word2Int#, (+#), (<#))
import GHC.Types (Char (..), Int (..), List (..))
import GHC.Internal.Stack.CCS
  ( CostCentre,
    CostCentreStack,
    ccLabel,
    ccModule,
    ccSrcSpan,
    ccsCC,
    ccsParent,
    ccsToStrings,
    clearCCS,
    currentCallStack,
    getCCSOf,
    getCurrentCCS,
    renderStack,
    whoCreated,
  )
import GHC.Internal.Stack.Types
  ( CallStack (..),
    HasCallStack,
    SrcLoc (..),
    emptyCallStack,
    freezeCallStack,
    fromCallSiteList,
    getCallStack,
    pushCallStack,
  )

-- | Remove the most recent entry unless the call stack is frozen.
popCallStack :: CallStack -> CallStack
popCallStack EmptyCallStack = EmptyCallStack
popCallStack (PushCallStack _ _ stack) = stack
popCallStack stack@(FreezeCallStack _) = stack

-- | Render a source location as @file:line:column in package:module@.
prettySrcLoc :: SrcLoc -> String
prettySrcLoc location =
  srcLocFile location
    ++ (':' : showInt (srcLocStartLine location))
    ++ (':' : showInt (srcLocStartCol location))
    ++ " in "
    ++ srcLocPackage location
    ++ (':' : srcLocModule location)

-- | Render a call stack with one line for each entry.
prettyCallStack :: CallStack -> String
prettyCallStack stack = joinLines (prettyCallStackLines stack)

-- | The lines of a rendered call stack. An empty call stack has no lines.
prettyCallStackLines :: CallStack -> [String]
prettyCallStackLines stack =
  case getCallStack stack of
    [] -> []
    entries -> "CallStack (from HasCallStack):" : mapList prettyEntry entries
  where
    prettyEntry (name, location) = "  " ++ name ++ ", called at " ++ prettySrcLoc location

infixr 5 ++

(++) :: [a] -> [a] -> [a]
(++) [] suffix = suffix
(++) (value : values) suffix = value : (values ++ suffix)

mapList :: (a -> b) -> [a] -> [b]
mapList _ [] = []
mapList function (value : values) = function value : mapList function values

joinLines :: [String] -> String
joinLines [] = []
joinLines [line] = line
joinLines (line : lines') = line ++ ('\n' : joinLines lines')

showInt :: Int -> String
showInt (I# value) =
  case (<#) value 0# of
    0# -> showUnsignedInt (int2Word# value) []
    _ -> '-' : showUnsignedInt (minusWord# (int2Word# 0#) (int2Word# value)) []

showUnsignedInt :: Word# -> String -> String
showUnsignedInt value suffix =
  case quotRemWord# value (int2Word# 10#) of
    (# quotient, remainder #) ->
      case eqWord# quotient (int2Word# 0#) of
        1# -> digitChar remainder : suffix
        _ -> showUnsignedInt quotient (digitChar remainder : suffix)

digitChar :: Word# -> Char
digitChar digit = C# (chr# ((+#) (word2Int# digit) 48#))

-- | The call stack of the enclosing function.
--
-- The entry for the call of @callStack@ itself is not included.
callStack :: (HasCallStack) => CallStack
callStack =
  case ?callStack of
    EmptyCallStack -> EmptyCallStack
    _ -> popCallStack ?callStack

-- | Run an action with a frozen call stack.
--
-- Functions called by the action do not add entries to the call stack.
withFrozenCallStack :: (HasCallStack) => ((HasCallStack) => a) -> a
withFrozenCallStack action =
  let ?callStack = freezeCallStack (popCallStack callStack)
   in action
