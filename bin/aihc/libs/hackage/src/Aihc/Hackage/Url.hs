-- | The text of a URL for a message.
module Aihc.Hackage.Url
  ( hideUrlCredentials,
  )
where

import Data.List (isPrefixOf)

-- | A URL for a message or a log. The user name, the password, and the
-- query string of the URL can be credentials, so the result does not have
-- them. A @file://@ URL has only a path, so it stays as it is.
--
-- A password can have a character that is not correct in a URL. Thus the
-- result has nothing before the last @\@@. If an @\@@ comes after the first
-- @?@ or @#@, it is not clear which part is the password. The result then
-- has only the scheme.
hideUrlCredentials :: String -> String
hideUrlCredentials url
  | "file://" `isPrefixOf` url = url
  | '@' `elem` afterPath = scheme <> "***"
  | '@' `elem` beforeQuery = scheme <> "***@" <> reverse (takeWhile (/= '@') (reverse beforeQuery))
  | otherwise = scheme <> beforeQuery
  where
    (scheme, rest) = splitScheme "" url
    (beforeQuery, afterPath) = break (`elem` "?#") rest
    splitScheme before text = case text of
      ':' : '/' : '/' : after -> (reverse before <> "://", after)
      c : after -> splitScheme (c : before) after
      [] -> ("", url)
