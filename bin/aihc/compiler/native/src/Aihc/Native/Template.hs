{-# LANGUAGE BangPatterns #-}

-- | The machine code of each function shape that a build has compiled.
--
-- All modules of a build share one cache. A template depends on the shape
-- only, thus an object does not depend on the content of the cache or on
-- the order of the modules.
module Aihc.Native.Template
  ( TemplateCache,
    Compiled (..),
    Reference (..),
    newTemplateCache,
    findTemplate,
    addTemplate,
  )
where

import Aihc.Lir.Shape (Shape (..))
import Aihc.Native.Object (Template)
import Data.Array (Array, listArray, (!))
import Data.Bits (shiftR, (.&.))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Primitive.ByteArray (ByteArray)
import Data.Text (Text)

-- | What a fixup of a template refers to.
data Reference
  = -- | A symbol of the function, by its number in the shape.
    ReferenceSymbol !Int
  | -- | The stub that reports a trap message.
    ReferenceTrap !Text

-- | The machine code of a shape.
data Compiled = Compiled
  { compiledTemplate :: !(Template Reference),
    -- | The trap messages of the function, in the order in which the
    -- selection asked for them. An object numbers its messages in this
    -- order, thus a copy must number them in the same order.
    compiledTraps :: ![Text]
  }

-- | The cache has many parts, so two threads seldom change the same part.
-- The key of each map is the hash of the shape.
newtype TemplateCache = TemplateCache (Array Int (IORef (IntMap [Entry])))

data Entry = Entry !ByteArray !Compiled

partCount :: Int
partCount = 256

newTemplateCache :: IO TemplateCache
newTemplateCache = TemplateCache . listArray (0, partCount - 1) <$> mapM (const (newIORef IntMap.empty)) [1 .. partCount]

partOf :: TemplateCache -> Shape -> IORef (IntMap [Entry])
partOf (TemplateCache parts) shape = parts ! ((shapeHash shape `shiftR` 48) .&. (partCount - 1))

-- | The template of a shape. The search compares the full key, so two
-- shapes with the same hash stay separate.
findTemplate :: TemplateCache -> Shape -> IO (Maybe Compiled)
findTemplate cache shape = do
  entries <- readIORef (partOf cache shape)
  pure $! search (IntMap.findWithDefault [] (shapeHash shape) entries)
  where
    search entries = case entries of
      [] -> Nothing
      Entry key compiled : rest
        | key == shapeKey shape -> Just compiled
        | otherwise -> search rest

-- | Two threads can compile the same shape at the same time. Their
-- templates are equal, so it does not matter which one the search finds.
addTemplate :: TemplateCache -> Shape -> Compiled -> IO ()
addTemplate cache shape compiled =
  atomicModifyIORef' (partOf cache shape) (\entries -> (IntMap.insertWith (<>) (shapeHash shape) [entry] entries, ()))
  where
    !entry = Entry (shapeKey shape) compiled
