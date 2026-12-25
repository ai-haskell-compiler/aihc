{-# LANGUAGE PatternSynonyms #-}

-- | The files, lines, and columns of the source spans of a module.
--
-- A 'SourceSpan' holds only byte offsets. Each module goes through the
-- compiler with a 'ModuleSource', which finds the location of its spans.
module Aihc.Resolve.Location
  ( ModuleSource,
    mkModuleSource,
    noModuleSource,
    moduleSourceBase,
    withModuleSourceBase,
    spanLocation,
    spanLocationIn,
    Located (..),
    locateBy,
    SourceLocation (..),
  )
where

import Aihc.Parser (ParserConfig)
import Aihc.Parser.SourceMap (SourceLocation (..), SourceMap, locateSpan, mkSourceMap)
import Aihc.Parser.Syntax (SourceSpan, noSourceSpan, sourceSpanEndOffset, sourceSpanStartOffset, pattern SourceSpan)
import Data.Text (Text)
import Data.Text.Unsafe qualified as TU

-- | The source of the spans of one module.
data ModuleSource = ModuleSource
  { -- | The offset that the first byte of the text has in the spans. The
    -- type checker checks some modules together. It gives each of these
    -- modules its own range of offsets, thus a span names its module.
    moduleSourceBase :: !Int,
    sourceText :: !(Maybe TextMap)
  }

-- | The size of a text in bytes, and its map. The map is lazy: a module
-- without a location to find costs nothing.
data TextMap = TextMap !Int SourceMap

instance Show ModuleSource where
  showsPrec precedence source =
    showParen (precedence > 10) (showString "ModuleSource " . shows (moduleSourceBase source))

-- | The source of a module from a text. The arguments must be the arguments
-- of the parser.
mkModuleSource :: ParserConfig -> Text -> ModuleSource
mkModuleSource config text = ModuleSource 0 (Just (TextMap (TU.lengthWord8 text) (mkSourceMap config text)))

-- | The source of a module that has no text. Its spans have no location.
noModuleSource :: ModuleSource
noModuleSource = ModuleSource 0 Nothing

-- | The same source with a different base. The spans of the module must
-- move with it.
withModuleSourceBase :: Int -> ModuleSource -> ModuleSource
withModuleSourceBase base source = source {moduleSourceBase = base}

-- | The location of a span. The result is 'Nothing' for a span that is not
-- in the text.
spanLocation :: ModuleSource -> SourceSpan -> Maybe SourceLocation
spanLocation (ModuleSource base text) span' = do
  TextMap size sourceMap <- text
  let start = sourceSpanStartOffset span' - base
      end = sourceSpanEndOffset span' - base
  if span' /= noSourceSpan && 0 <= start && start <= end && end <= size
    then locateSpan sourceMap (SourceSpan start end)
    else Nothing

-- | The location of a span in one of some modules, which have different
-- ranges of offsets.
spanLocationIn :: [ModuleSource] -> SourceSpan -> Maybe SourceLocation
spanLocationIn sources span' =
  case [location | source <- sources, Just location <- [spanLocation source span']] of
    location : _ -> Just location
    [] -> Nothing

-- | A value with its location in the source, if it has one.
data Located a = Located
  { locatedAt :: !(Maybe SourceLocation),
    located :: !a
  }
  deriving (Eq, Show)

-- | Locate a value of a module by the span that the function gives.
locateBy :: (a -> Maybe SourceSpan) -> ModuleSource -> a -> Located a
locateBy spanOf source value = Located (spanOf value >>= spanLocation source) value
