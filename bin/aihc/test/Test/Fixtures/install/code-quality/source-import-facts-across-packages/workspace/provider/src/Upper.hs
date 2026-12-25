module Upper where

import GHC.Types (Type)
import Lower (Wrap)

data Item (f :: k -> Type) = Item | Nested (Item f)

data Id a = Id a

data Box = Box (Wrap Id)
