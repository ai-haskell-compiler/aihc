{-# LANGUAGE MagicHash #-}

-- | The exceptions that the primitive operations of "GHC.Prim" raise. In
-- GHC, the runtime system raises them. Here, "GHC.Prim" imports this module.
module GHC.Prim.Exception
  ( CompactionFailed (..),
    compactionFailed,
  )
where

import GHC.Internal.Exception.Type (Exception (..))
import GHC.Prim (unsafeCoerce#)
import GHC.Prim.Base (String)
import GHC.Prim.Show (Show (..))
import GHC.Types (Any)

-- | The exception that 'GHC.Prim.compactAdd#' raises for an object that it
-- cannot copy into a compact region.
newtype CompactionFailed = CompactionFailed String

instance Exception CompactionFailed

instance Show CompactionFailed where
  showsPrec _ (CompactionFailed why) suffix = append "compaction failed: " (append why suffix)

-- | The 'SomeException' value that 'GHC.Prim.compactAdd#' raises.
compactionFailed :: Any
compactionFailed = unsafeCoerce# (toException (CompactionFailed "The compact region requires immutable data."))

-- | List append. "GHC.Internal.Base" of aihc-base is above this module.
append :: [a] -> [a] -> [a]
append [] right = right
append (x : xs) right = x : append xs right
