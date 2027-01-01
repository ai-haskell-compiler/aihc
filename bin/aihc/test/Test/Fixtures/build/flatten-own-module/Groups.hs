{-# LANGUAGE Arrows #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

module Groups where

import Control.Arrow (returnA)
import Maker (Fields (..))

above :: Bool
above = False

imported :: Int -> Int
imported = id

data Flag (flag :: Bool) = Flag

promoted :: Flag True
promoted = Flag

localArgument :: Int -> Int
localArgument id = id

localView :: (Int -> Int) -> Int -> Int
localView id (id -> result) = result

localRecursive :: Maybe Int
localRecursive = mdo
  result <- pure (id 1)
  let id _ = 2
  pure result

localArrow :: Int -> Int
localArrow = proc value -> do
  id <- returnA -< value
  returnA -< id

localWildcard :: Fields -> Int
localWildcard Fields {..} = field

updated :: Int -> Fields -> Fields
updated field record = record {field}

{-# RULES "localRule" forall id. localArgument id = id #-}

pure []

data Answer = False | Unknown

data True = Yes

id :: Answer
id = Unknown

field :: Answer
field = Unknown
