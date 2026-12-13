-- SPDX-License-Identifier: BSD-3-Clause

module Main (main) where

import Control.Exception (SomeException, try)
import Data.Word (Word8)
import Foreign.ForeignPtr (mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Array (pokeArray)
import Language.Haskell.TH qualified
import Language.Haskell.TH.CodeDo qualified as CodeDo
import Language.Haskell.TH.LanguageExtensions qualified
import Language.Haskell.TH.Lib
import Language.Haskell.TH.Lib.Internal qualified
import Language.Haskell.TH.Ppr qualified
import Language.Haskell.TH.PprLib qualified
import Language.Haskell.TH.Quote qualified
import Language.Haskell.TH.Syntax

litInt :: (Quote m) => Integer -> m Exp
litInt n = litE (integerL n)

typedLitInt :: (Quote m) => Integer -> Code m Integer
typedLitInt = unsafeCodeCoerce . litInt

newtype TypedOnly = TypedOnly Integer

instance Lift TypedOnly where
  liftTyped (TypedOnly n) = unsafeCodeCoerce (pure (AppE (ConE (mkName "TypedOnly")) (LitE (IntegerL n))))

main :: IO ()
main = do
  lifted <- runQ (lift (TypedOnly 37))
  if lifted == AppE (ConE (mkName "TypedOnly")) (LitE (IntegerL 37))
    then pure ()
    else error "default lift returned an incorrect expression"
  -- The lift of bytes gives a foreign pointer to a bytes literal, with
  -- the offset 0 and the size of the bytes.
  memory <- mallocForeignPtrBytes 5
  withForeignPtr memory (\start -> pokeArray start [0x78, 0x61, 0x62, 0x63, 0x79 :: Word8])
  liftedBytes <- runQ (lift (Bytes memory 1 3))
  case liftedBytes of
    AppE (AppE (AppE (ConE bytesCon) (AppE (AppE (ConE pointerCon) (LitE (BytesPrimL (Bytes _ 1 3)))) (ConE finalCon))) (LitE (IntegerL 0))) (LitE (IntegerL 3))
      | map nameBase [bytesCon, pointerCon, finalCon] == ["Bytes", "ForeignPtr", "FinalPtr"] -> pure ()
    _ -> error ("lift of Bytes returned an incorrect expression: " <> show liftedBytes)
  expression <- runQ (litInt 42)
  if expression == LitE (IntegerL 42)
    then pure ()
    else error "integer literal combinators returned an incorrect expression"
  first <- runQ (newName "x")
  second <- runQ (newName "x")
  if first /= second
    then pure ()
    else error "newName returned the same name"
  result <- try (runQ (reify (mkName "x"))) :: IO (Either SomeException Info)
  case result of
    Left _ -> pure ()
    Right _ -> error "reify did not fail outside the compiler"
  let _typedLit = typedLitInt 42 :: Code Q Integer
      _cpp = Language.Haskell.TH.Cpp
      _codeThen = (CodeDo.>>) :: Q () -> Code Q Integer -> Code Q Integer
      _extensionCpp = Language.Haskell.TH.LanguageExtensions.Cpp
      _intPrimL = Language.Haskell.TH.Lib.Internal.intPrimL
      _pprint = Language.Haskell.TH.Ppr.pprint :: Exp -> String
      _empty = Language.Haskell.TH.PprLib.empty
      _quoteFile = Language.Haskell.TH.Quote.quoteFile
  pure ()
