module Source (source) where

-- The passes of -O1 fire the rule in each module that calls this function.
-- The passes of -O0 fire no rule.
source :: String -> String
source name = name ++ ": source"
{-# NOINLINE source #-}

{-# RULES "source" source = rewritten #-}

rewritten :: String -> String
rewritten name = name ++ ": rule"
{-# NOINLINE rewritten #-}
