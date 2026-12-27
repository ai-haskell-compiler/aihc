{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE MagicHash #-}

module GHC.Internal.Stack.Types
  ( SrcLoc (..),
    CallStack (..),
    HasCallStack,
    emptyCallStack,
    freezeCallStack,
    fromCallSiteList,
    getCallStack,
    pushCallSite#,
    pushCallStack,
  )
where

import GHC.CString (unpackCStringUtf8#)
import GHC.Internal.Data.Bool ((&&))
import GHC.Internal.Base (String)
import GHC.Internal.Classes (Eq (..))
import GHC.Prim
import GHC.Types (Char (..), Int (..), List (..))

-- | A source location for one call site.
data SrcLoc = SrcLoc
  { srcLocPackage :: String,
    srcLocModule :: String,
    srcLocFile :: String,
    srcLocStartLine :: Int,
    srcLocStartCol :: Int,
    srcLocEndLine :: Int,
    srcLocEndCol :: Int
  }

instance Eq SrcLoc where
  SrcLoc package1 module1 file1 startLine1 startCol1 endLine1 endCol1
    == SrcLoc package2 module2 file2 startLine2 startCol2 endLine2 endCol2 =
      (package1 == package2)
        && (module1 == module2)
        && (file1 == file2)
        && (startLine1 == startLine2)
        && (startCol1 == startCol2)
        && (endLine1 == endLine2)
        && (endCol1 == endCol2)

-- | A call stack with an optional freeze marker.
data CallStack
  = EmptyCallStack
  | PushCallStack String SrcLoc CallStack
  | FreezeCallStack CallStack

-- | A function with this constraint gets the call stack of its call site.
type HasCallStack = (?callStack :: CallStack)

-- | Make an empty call stack.
emptyCallStack :: CallStack
emptyCallStack = EmptyCallStack

-- | Prevent subsequent pushes to a call stack.
freezeCallStack :: CallStack -> CallStack
freezeCallStack stack@(FreezeCallStack _) = stack
freezeCallStack stack = FreezeCallStack stack

-- | Make a call stack from entries in most-recent-first order.
fromCallSiteList :: [(String, SrcLoc)] -> CallStack
fromCallSiteList [] = EmptyCallStack
fromCallSiteList ((name, location) : entries) =
  PushCallStack name location (fromCallSiteList entries)

-- | Get call-stack entries in most-recent-first order.
getCallStack :: CallStack -> [(String, SrcLoc)]
getCallStack EmptyCallStack = []
getCallStack (PushCallStack name location stack) =
  (name, location) : getCallStack stack
getCallStack (FreezeCallStack stack) = getCallStack stack

-- | Add one entry unless the call stack is frozen.
pushCallStack :: (String, SrcLoc) -> CallStack -> CallStack
pushCallStack _ stack@(FreezeCallStack _) = stack
pushCallStack (name, location) stack = PushCallStack name location stack

-- | Add the call site of an occurrence unless the call stack is frozen.
--
-- The compiler writes a call of this function for each occurrence of a
-- function with 'HasCallStack'. A program has many such occurrences, so the
-- call has only two string literals. The first literal has five lines: the
-- name of the function, the start line, the start column, the end line, and
-- the end column. The second literal is the same for all the occurrences of
-- a source file. It has three parts: the package, the module, and the file.
-- The file is all the text after the second line, because the name of a file
-- can contain a newline.
pushCallSite# :: Addr# -> Addr# -> CallStack -> CallStack
pushCallSite# _ _ stack@(FreezeCallStack _) = stack
pushCallSite# site file stack = PushCallStack (siteLine 0# site) location stack
  where
    location =
      SrcLoc
        (siteLine 0# file)
        (siteLine 1# file)
        (siteRest 2# (unpackCStringUtf8# file))
        (siteNumber 1# site)
        (siteNumber 2# site)
        (siteNumber 3# site)
        (siteNumber 4# site)

-- | One line of a literal. The first line has the number zero.
siteLine :: Int# -> Addr# -> String
siteLine number literal = line (siteRest number (unpackCStringUtf8# literal))
  where
    line (C# '\n'# : _) = []
    line (character : text) = character : line text
    line [] = []

-- | The text after a number of lines.
siteRest :: Int# -> String -> String
siteRest 0# text = text
siteRest count text = siteRest (count -# 1#) (rest text)
  where
    rest (C# '\n'# : later) = later
    rest (_ : later) = rest later
    rest [] = []

-- | The decimal number on one line of a literal.
siteNumber :: Int# -> Addr# -> Int
siteNumber number literal = value 0# (siteLine number literal)
  where
    value total (C# digit : digits) = value (total *# 10# +# (ord# digit -# 48#)) digits
    value total [] = I# total
