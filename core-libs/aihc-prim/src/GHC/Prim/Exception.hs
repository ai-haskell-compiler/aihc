{-# LANGUAGE MagicHash #-}

-- | The exceptions that the primitive operations of "GHC.Prim" raise. In
-- GHC, the runtime system raises them. Here, "GHC.Prim" imports this module.
module GHC.Prim.Exception
  ( CompactionFailed (..),
    compactionFailed,
  )
where

import GHC.Internal.Base ((++))
import GHC.Internal.Exception.Type (Exception (..))
import GHC.Prim (unsafeCoerce#)
import GHC.Prim.Base (String)
import GHC.Prim.Show (Show (..))
import GHC.Types (Any)

-- | A compact region operation failed. The text gives the reason.
newtype CompactionFailed = CompactionFailed String

instance Exception CompactionFailed

instance Show CompactionFailed where
  showsPrec _ (CompactionFailed why) suffix = "compaction failed: " ++ why ++ suffix

-- | The exception that 'GHC.Prim.compactAdd#' raises for an object that
-- it cannot copy, such as a mutable array or a function.
compactionFailed :: Any
compactionFailed = unsafeCoerce# (toException (CompactionFailed "The compact region requires immutable data."))
