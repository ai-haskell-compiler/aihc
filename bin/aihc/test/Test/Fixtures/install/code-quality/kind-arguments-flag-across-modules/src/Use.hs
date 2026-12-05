module Use where

import Ctx
import GHC.Types (Type)

data Size (ctx :: Ctx k) where
  SizeZero :: Size 'EmptyCtx

data Assignment (f :: k -> Type) (ctx :: Ctx k) where
  AssignmentEmpty :: Assignment f EmptyCtx

size :: Assignment f ctx -> Size ctx
size AssignmentEmpty = SizeZero
