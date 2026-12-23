{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE TemplateHaskell #-}

module Scale (scale) where

import Foreign.C.Types (CInt (..))
import Language.Haskell.TH.Syntax (ForeignSrcLang (..), addForeignSource)

-- The splice gives the text of a C file. The compiler compiles the file
-- with the options of the library and links it with the library.
$( do
     addForeignSource
       LangC
       ( unlines
           [ "#include \"scale_factor.h\"",
             "int fixture_scale(int value) { return value * SCALE_FACTOR + SCALE_OFFSET; }"
           ]
       )
     pure []
 )

foreign import ccall unsafe "fixture_scale" scale :: CInt -> CInt
