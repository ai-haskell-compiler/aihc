-- Each mk function keeps its argument: the arity pass reads the arity from
-- the body, and an eta-reduced alias is not inlined. Thus the default
-- failure mode can select the name with no suffix.

-- | The UTF-8 encodings. All text goes through UTF-8, so an encoding is
-- only its name.
module GHC.Internal.IO.Encoding.UTF8
  ( utf8,
    mkUTF8,
    utf8_bom,
    mkUTF8_bom,
  )
where

import GHC.Internal.IO.Encoding.Failure (CodingFailureMode (..))
import GHC.Internal.IO.Encoding.Types (TextEncoding)
import GHC.Internal.IO.Encoding.FailureMode (failureModeEncoding)

-- | The UTF-8 encoding. Input that it cannot translate is an error.
utf8 :: TextEncoding
utf8 = mkUTF8 ErrorOnCodingFailure

-- | Make the UTF-8 encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF8 :: CodingFailureMode -> TextEncoding
mkUTF8 failureMode = failureModeEncoding "UTF-8" failureMode

-- | The UTF-8 encoding with a byte order mark, named @UTF-8BOM@.
-- Input that it cannot translate is an error.
utf8_bom :: TextEncoding
utf8_bom = mkUTF8_bom ErrorOnCodingFailure

-- | Make the UTF-8 encoding with a byte order mark and a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF8_bom :: CodingFailureMode -> TextEncoding
mkUTF8_bom failureMode = failureModeEncoding "UTF-8BOM" failureMode
