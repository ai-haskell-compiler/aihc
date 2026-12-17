-- | Concurrency functions. This module re-exports 'GHC.Conc.Sync',
-- 'GHC.Conc.IO', and the signal handler functions.
module GHC.Conc
  ( module GHC.Conc.Sync,
    module GHC.Conc.IO,
    Signal,
    HandlerFun,
    setHandler,
    runHandlers,
  )
where

import GHC.Conc.IO
import GHC.Conc.Signal (HandlerFun, Signal, runHandlers, setHandler)
import GHC.Conc.Sync
