-- | The text of a URL for a message.
module Aihc.Hackage.Url
  ( hideUrlCredentials,
  )
where

import Data.List (isPrefixOf)

-- | A URL for a message or a log. The user name, the password, and the
-- query string of the URL can be credentials, so the result does not have
-- them. A password can have a character that is not correct in a URL. Thus
-- the result has nothing before the last @\@@. An @ssh://@ URL has only a
-- user name, and a @file://@ URL has only a path. They stay as they are.
hideUrlCredentials :: String -> String
hideUrlCredentials url
  | any (`isPrefixOf` url) ["ssh://", "file://"] = url
  | otherwise = scheme <> hideUser (takeWhile (`notElem` "?#") rest)
  where
    (scheme, rest) = splitScheme "" url
    splitScheme before text = case text of
      ':' : '/' : '/' : after -> (reverse before <> "://", after)
      c : after -> splitScheme (c : before) after
      [] -> ("", url)
    hideUser text
      | '@' `elem` text = "***@" <> reverse (takeWhile (/= '@') (reverse text))
      | otherwise = text
