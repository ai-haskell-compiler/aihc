{-# LANGUAGE MagicHash #-}

-- | The type of characters and operations on characters.
module GHC.Internal.Char
  ( Char (..),
    chr,
    eqChar,
    neChar,
  )
where

import GHC.Internal.Int (Int (..))
import GHC.Prim (chr#, ord#, (/=#), (==#))
import GHC.Types (Bool, Char (..), isTrue#)

-- | Make a 'Char' from its code point.
-- This function does not check the range of the code point.
chr :: Int -> Char
chr (I# value) = C# (chr# value)

-- | Compare two characters for equality.
eqChar :: Char -> Char -> Bool
eqChar (C# left) (C# right) = isTrue# (ord# left ==# ord# right)

-- | Compare two characters for inequality.
neChar :: Char -> Char -> Bool
neChar (C# left) (C# right) = isTrue# (ord# left /=# ord# right)
