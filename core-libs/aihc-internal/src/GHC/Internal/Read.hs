-- | GHC declares these items here and re-exports them from "GHC.Read".
-- @aihc-internal@ depends on @aihc-base@ rather than the other way round,
-- so the declarations live in "GHC.Read" and this module re-exports them.
module GHC.Internal.Read
  ( module GHC.Read,
  )
where

import GHC.Read
