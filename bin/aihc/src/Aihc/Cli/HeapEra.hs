{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | The era of the heap census by era, for the compiler itself.
--
-- The aihc core libraries have the module "GHC.Profiling.Eras" in base.
-- GHC has it only in the package @ghc-experimental@, and aihc does not
-- have that package. Thus this module calls the RTS function
-- @incrementUserEra@ directly. The aihc RTS and the RTS of GHC 9.10 and
-- later both have it.
--
-- The RTS of GHC 9.8 and earlier has no eras. With such a GHC, the
-- function does nothing. Aihc gives @__GLASGOW_HASKELL__@ as 912, thus
-- aihc always uses the RTS function.
--
-- See docs/aihc-manual/src/developers/heap-eras.md.
module Aihc.Cli.HeapEra
  ( nextHeapEra,
  )
where

#if __GLASGOW_HASKELL__ >= 910
import Control.Monad (void)
#endif

-- | Start the next era of the heap census by era. The compiler starts one
-- for each FC pass and for each backend phase: GRIN, the points-to
-- analysis, and the native object. The call adds one to a variable of the
-- runtime. It does not allocate and does not evaluate data, so it has no
-- cost when the census is off.
nextHeapEra :: IO ()
#if __GLASGOW_HASKELL__ >= 910
nextHeapEra = void (incrementUserEra 1)

-- | Add a number to the era, and give the new era.
foreign import ccall unsafe "incrementUserEra"
  incrementUserEra :: Word -> IO Word
#else
nextHeapEra = pure ()
#endif
