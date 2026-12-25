-- Each mk function keeps its argument: the arity pass reads the arity from
-- the body, and an eta-reduced alias is not inlined. Thus the default
-- failure mode can select the name with no suffix.

-- | The single-byte encodings, named as in 'GHC.IO.Encoding.UTF8'.
module GHC.Internal.IO.Encoding.Latin1
  ( latin1,
    mkLatin1,
    latin1_checked,
    mkLatin1_checked,
    ascii,
    mkAscii,
  )
where

import GHC.Internal.IO.Encoding.Failure (CodingFailureMode (..))
import GHC.Internal.IO.Encoding.Types (TextEncoding)
import GHC.Internal.IO.Encoding.FailureMode (failureModeEncoding)

-- | The encoding named @ISO-8859-1@. Input that it cannot translate is an error.
latin1 :: TextEncoding
latin1 = mkLatin1 ErrorOnCodingFailure

-- | Make the @ISO-8859-1@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkLatin1 :: CodingFailureMode -> TextEncoding
mkLatin1 failureMode = failureModeEncoding "ISO-8859-1" failureMode

-- | Latin-1 that rejects the characters above U+00FF instead of
-- truncating them.
latin1_checked :: TextEncoding
latin1_checked = mkLatin1_checked ErrorOnCodingFailure

-- | Make the checked @ISO-8859-1@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkLatin1_checked :: CodingFailureMode -> TextEncoding
mkLatin1_checked failureMode = failureModeEncoding "ISO-8859-1(checked)" failureMode

-- | The encoding named @ASCII@. Input that it cannot translate is an error.
ascii :: TextEncoding
ascii = mkAscii ErrorOnCodingFailure

-- | Make the @ASCII@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkAscii :: CodingFailureMode -> TextEncoding
mkAscii failureMode = failureModeEncoding "ASCII" failureMode
