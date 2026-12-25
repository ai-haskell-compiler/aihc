module Lower (Wrap (..)) where

import {-# SOURCE #-} Upper (Item)

data Wrap f = Wrap (Item f)
