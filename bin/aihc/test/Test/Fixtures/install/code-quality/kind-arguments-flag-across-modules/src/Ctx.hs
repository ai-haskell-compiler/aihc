module Ctx where

data Ctx k = EmptyCtx | Ctx k ::> k

type EmptyCtx = 'EmptyCtx
