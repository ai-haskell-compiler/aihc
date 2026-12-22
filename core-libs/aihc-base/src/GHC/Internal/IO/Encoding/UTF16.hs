-- Each mk function keeps its argument: the arity pass reads the arity from
-- the body, and an eta-reduced alias is not inlined. Thus the default
-- failure mode can select the name with no suffix.

-- | The UTF-16 encodings, named as in 'GHC.IO.Encoding.UTF8'.
module GHC.Internal.IO.Encoding.UTF16
  ( utf16,
    mkUTF16,
    utf16le,
    mkUTF16le,
    utf16be,
    mkUTF16be,
  )
where

import GHC.Internal.IO.Encoding.Failure (CodingFailureMode (..))
import GHC.Internal.IO.Encoding.Types (TextEncoding)
import GHC.Internal.IO.Encoding.FailureMode (failureModeEncoding)

-- | The encoding named @UTF-16@. Input that it cannot translate is an error.
utf16 :: TextEncoding
utf16 = mkUTF16 ErrorOnCodingFailure

-- | Make the @UTF-16@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF16 :: CodingFailureMode -> TextEncoding
mkUTF16 failureMode = failureModeEncoding "UTF-16" failureMode

-- | The encoding named @UTF-16LE@. Input that it cannot translate is an error.
utf16le :: TextEncoding
utf16le = mkUTF16le ErrorOnCodingFailure

-- | Make the @UTF-16LE@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF16le :: CodingFailureMode -> TextEncoding
mkUTF16le failureMode = failureModeEncoding "UTF-16LE" failureMode

-- | The encoding named @UTF-16BE@. Input that it cannot translate is an error.
utf16be :: TextEncoding
utf16be = mkUTF16be ErrorOnCodingFailure

-- | Make the @UTF-16BE@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF16be :: CodingFailureMode -> TextEncoding
mkUTF16be failureMode = failureModeEncoding "UTF-16BE" failureMode
