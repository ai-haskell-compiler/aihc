module Main (main) where

-- The executable depends on @same-wrap@ and not on @same-a@. Thus only the
-- module of @same-wrap@ has this name for the executable.
import Shared.Types (Wrapped (..))

main :: IO ()
main = case Wrapped 7 of
  Wrapped value -> print value
