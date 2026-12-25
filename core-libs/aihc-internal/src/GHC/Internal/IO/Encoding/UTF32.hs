-- Each mk function keeps its argument: the arity pass reads the arity from
-- the body, and an eta-reduced alias is not inlined. Thus the default
-- failure mode can select the name with no suffix.

-- | The UTF-32 encodings, named as in 'GHC.IO.Encoding.UTF8'.
module GHC.Internal.IO.Encoding.UTF32
  ( utf32,
    mkUTF32,
    utf32le,
    mkUTF32le,
    utf32be,
    mkUTF32be,
  )
where

import GHC.Internal.IO.Encoding.Failure (CodingFailureMode (..))
import GHC.Internal.IO.Encoding.Types (TextEncoding)
import GHC.Internal.IO.Encoding.FailureMode (failureModeEncoding)

-- | The encoding named @UTF-32@. Input that it cannot translate is an error.
utf32 :: TextEncoding
utf32 = mkUTF32 ErrorOnCodingFailure

-- | Make the @UTF-32@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF32 :: CodingFailureMode -> TextEncoding
mkUTF32 failureMode = failureModeEncoding "UTF-32" failureMode

-- | The encoding named @UTF-32LE@. Input that it cannot translate is an error.
utf32le :: TextEncoding
utf32le = mkUTF32le ErrorOnCodingFailure

-- | Make the @UTF-32LE@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF32le :: CodingFailureMode -> TextEncoding
mkUTF32le failureMode = failureModeEncoding "UTF-32LE" failureMode

-- | The encoding named @UTF-32BE@. Input that it cannot translate is an error.
utf32be :: TextEncoding
utf32be = mkUTF32be ErrorOnCodingFailure

-- | Make the @UTF-32BE@ encoding with a failure mode.
-- The name of the encoding has the suffix of the mode.
mkUTF32be :: CodingFailureMode -> TextEncoding
mkUTF32be failureMode = failureModeEncoding "UTF-32BE" failureMode
