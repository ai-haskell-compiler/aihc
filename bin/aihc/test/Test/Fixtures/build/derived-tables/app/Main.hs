{-# LANGUAGE DataKinds, FlexibleContexts, FlexibleInstances, PolyKinds, StandaloneDeriving, UndecidableInstances #-}

module Main (main) where

import Data.Complex (Complex (..))
import Data.Kind (Type)
import Data.Proxy (Proxy (..))

data Color = Red | Green | Blue
  deriving (Eq, Ord, Show)

data Record = Record {count :: Int, (+++) :: !Bool, color :: Maybe Color}
  deriving (Eq, Ord, Show)

infixr 5 :*:

data Shape = Leaf | One Int Color | Rec Record | Int :*: Shape | Shape `Foo` Char | Pair Shape Shape
  deriving (Eq, Ord, Show)

data Chain a = Chain a (Chain a) | End
  deriving (Eq, Ord, Show)

newtype Local = Local Int
  deriving (Show)

-- The fixity of ':+' comes from the package store.
deriving instance {-# OVERLAPPING #-} Show (Complex Local)

-- The types of the two fields differ only in the kind argument of 'M.
data B k = M Bool

class KindName (a :: B k) where
  kindName :: Proxy a -> String

instance KindName ('M b :: B Bool) where
  kindName _ = "Bool"

instance KindName ('M b :: B Type) where
  kindName _ = "Type"

newtype Named a = Named (Proxy a)

instance (KindName a) => Show (Named (a :: B k)) where
  show (Named proxy) = kindName proxy

data Kinds b = Kinds (Named ('M b :: B Bool)) (Named ('M b :: B Type))

deriving instance (KindName ('M b :: B Bool), KindName ('M b :: B Type)) => Show (Kinds b)

shapes :: [Shape]
shapes =
  [ Leaf,
    One (-1) Red,
    One 2 Blue,
    Rec (Record (-3) True (Just Green)),
    (-4) :*: (5 :*: Leaf),
    Leaf `Foo` 'c',
    Pair (Pair Leaf Leaf) (One 6 Red)
  ]

main :: IO ()
main = do
  mapM_ print shapes
  mapM_ (print . (\shape -> map (compare shape) shapes)) shapes
  print [index | (index, shape) <- zip [0 :: Int ..] shapes, [other | other <- shapes, other == shape] == [shape]]
  print (Chain (Just 1) (Chain (Just (-2)) End) :: Chain (Maybe Int))
  print (compare (Chain 'a' (Chain 'b' End)) (Chain 'a' End), Chain 'a' End == Chain 'a' End)
  -- The first different field gives the result, and the next field is not
  -- evaluated.
  print (One 1 undefined == One 2 undefined, compare (One 1 undefined) (One 2 undefined))
  putStrLn (take 24 (show (let chain = Chain 'x' chain in chain)))
  putStrLn (showsPrec 6 (Local 1 :+ Local 2) "")
  putStrLn (showsPrec 7 (Local 1 :+ Local 2) "")
  print (Kinds (Named Proxy) (Named Proxy) :: Kinds 'True)
