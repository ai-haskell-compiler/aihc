-- | A module that "Main" uses only outside its splices. Thus, the splice
-- module of "Main" imports it only when a splice is in a splice body.
module Hidden (hiddenValue) where

data Hidden = Hidden

-- | The instance that a splice in the body of a splice in "Main" finds.
instance Show Hidden where
  show _ = "Hidden"

hiddenValue :: Int
hiddenValue = 9
