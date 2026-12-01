-- | The generic walks of the syntax tree for Template Haskell.
--
-- These functions are the functions of "Data.Data", but a 'Text' value is
-- a leaf. The 'Data' instance of 'Text' gives the text as a list of
-- characters, and 'Data.Data.gmapM' makes a new text from that list. A
-- splice result can have a string literal of some megabytes. The compiler
-- walks the module one time for each splice. Without this rule, each walk
-- makes a list of the characters of each literal above the splice, and the
-- time of a module with many splices is quadratic.
--
-- A walk of the syntax tree does not look for a value in a text. Thus, the
-- result of a walk is the same with this rule.
module Aihc.Th.Walk
  ( gmapM,
    gmapQ,
    gmapT,
  )
where

import Data.Data (Data, Typeable, eqT)
import Data.Data qualified as Data
import Data.Maybe (isJust)
import Data.Text (Text)

-- | 'Data.Data.gmapM', with a 'Text' value as a leaf.
gmapM :: forall value m. (Data value, Monad m) => (forall field. (Data field) => field -> m field) -> value -> m value
gmapM visit value
  | isText value = pure value
  | otherwise = Data.gmapM visit value

-- | 'Data.Data.gmapQ', with a 'Text' value as a leaf.
gmapQ :: forall value result. (Data value) => (forall field. (Data field) => field -> result) -> value -> [result]
gmapQ visit value
  | isText value = []
  | otherwise = Data.gmapQ visit value

-- | 'Data.Data.gmapT', with a 'Text' value as a leaf.
gmapT :: forall value. (Data value) => (forall field. (Data field) => field -> field) -> value -> value
gmapT visit value
  | isText value = value
  | otherwise = Data.gmapT visit value

isText :: forall value. (Typeable value) => value -> Bool
isText _ = isJust (eqT @value @Text)
