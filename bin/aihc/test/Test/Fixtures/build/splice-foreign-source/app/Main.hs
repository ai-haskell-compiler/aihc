{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Foreign.C.Types (CInt (..))
import Language.Haskell.TH.Syntax (ForeignSrcLang (..), addForeignFilePath, addTempFile, runIO)
import Scale (scale)

-- The splice writes a C++ file at a path from the compiler, and adds the
-- file by its path.
$( do
     path <- addTempFile "cpp"
     runIO (writeFile path "extern \"C\" int fixture_triple(int value) { return value * TRIPLE_FACTOR; }\n")
     addForeignFilePath LangCxx path
     pure []
 )

foreign import ccall unsafe "fixture_triple" triple :: CInt -> CInt

main :: IO ()
main = do
  print (scale 4)
  print (triple 5)
