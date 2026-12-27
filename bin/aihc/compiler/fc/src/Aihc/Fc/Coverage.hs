{-# LANGUAGE OverloadedStrings #-}

-- | Program coverage, in the format of GHC's hpc.
--
-- With @--coverage@, the desugarer puts a tick box on each part of a
-- module that it can count: each expression with a span, each top-level
-- value, and each side of a guard and of an @if@ condition. A tick box is
-- a call of the primitive 'tickPrimitive' in the scrutinee of a case with
-- one default alternative. Each evaluation of the case adds one to the
-- counter of the box. Lir lowers the call to an increment of a static
-- counter of the module. The runtime writes the counters to a @.tix@ file
-- when the program stops.
--
-- The build writes one @.mix@ file for each module. The file gives the
-- span and the kind of each box, in the order of the counters. The two
-- files have the formats of the @hpc@ package, thus the @hpc@ tool of GHC
-- and the tools that read its files can read them. See "Program coverage"
-- in the user guide.
module Aihc.Fc.Coverage
  ( CondBox (..),
    BoxLabel (..),
    CoverageBox (..),
    CoverageModule (..),
    tickPrimitive,
    tickCallBox,
    finishCoverage,
    renderMix,
    mixFileName,
  )
where

import Aihc.Fc.Name (Name (..))
import Aihc.Fc.Syntax
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word32)

-- | The kind of a Boolean box, as in @Trace.Hpc.Mix@.
data CondBox
  = -- | The test of a guard.
    GuardBinBox
  | -- | The condition of an @if@ expression.
    CondBinBox
  | -- | A Boolean qualifier of a list comprehension.
    QualBinBox
  deriving (Eq, Ord, Show)

-- | The kind of a box, as in @Trace.Hpc.Mix@.
data BoxLabel
  = -- | An expression. 'True' marks the right-hand side of an alternative.
    ExpBox !Bool
  | -- | A top-level value, with its name.
    TopLevelBox ![Text]
  | -- | A local value, with the names of the values that it is in.
    LocalBox ![Text]
  | -- | One result of a Boolean test: the box counts the evaluations that
    -- give this result.
    BinBox !CondBox !Bool
  deriving (Eq, Ord, Show)

-- | One box: its place in the source and its kind. Lines and columns
-- start at one, and the end column is the last column of the part, as in
-- @Trace.Hpc.Util.HpcPos@.
data CoverageBox = CoverageBox
  { boxStartLine :: !Int,
    boxStartColumn :: !Int,
    boxEndLine :: !Int,
    boxEndColumn :: !Int,
    boxLabel :: !BoxLabel
  }
  deriving (Eq, Ord, Show)

-- | The boxes of one module, in the order of their counters.
data CoverageModule = CoverageModule
  { -- | The name of the module in the @.tix@ file.
    coverageModuleName :: !Text,
    -- | The hash of the boxes. The @.tix@ file and the @.mix@ file have
    -- the same hash, so a tool can find counters of a different build.
    coverageHash :: !Word32,
    coverageBoxes :: ![CoverageBox]
  }
  deriving (Eq, Show)

-- | The name of the tick primitive. Its arguments are four literals: the
-- name of the module as an @Addr#@, the hash of the module, the number of
-- boxes of the module, and the index of the box. Its result is 0. The
-- primitive has an effect, so no pass removes it.
tickPrimitive :: Text
tickPrimitive = "hpcTick#"

-- | The index of the box of a tick call that 'finishCoverage' completed.
tickCallBox :: Expr -> Maybe Integer
tickCallBox expression =
  case expression of
    ExForeignCall call [] [_, _, _, ExLit (LitInt _ index) _]
      | nameText (foreignCallName call) == tickPrimitive -> Just index
    _ -> Nothing

-- | Give the boxes of a module their hash, and give each tick call of the
-- declarations the hash and the number of boxes. The desugarer makes each
-- call before it knows these two values.
finishCoverage :: Text -> [CoverageBox] -> [Decl] -> (CoverageModule, [Decl])
finishCoverage name boxes declarations =
  (CoverageModule name hash boxes, map declaration declarations)
  where
    hash = fnv1a (TE.encodeUtf8 (name <> "\n" <> renderEntries boxes))
    count = toInteger (length boxes)
    declaration decl =
      case decl of
        DeclVal value -> DeclVal value {valBody = expression (valBody value)}
        _ -> decl
    expression expr =
      case expr of
        ExForeignCall call types [moduleName, ExLit (LitInt rep _) intType, ExLit (LitInt _ _) _, index]
          | nameText (foreignCallName call) == tickPrimitive ->
              ExForeignCall call types [moduleName, ExLit (LitInt rep (toInteger hash)) intType, ExLit (LitInt rep count) intType, index]
        ExForeignCall call types arguments -> ExForeignCall call types (map expression arguments)
        ExApp function argument -> ExApp (expression function) (expression argument)
        ExTyApp function argument -> ExTyApp (expression function) argument
        ExLam binder body -> ExLam binder (expression body)
        ExTyLam binder body -> ExTyLam binder (expression body)
        ExLet binding body -> ExLet (bind binding) (expression body)
        ExRec bindings body -> ExRec (map bind bindings) (expression body)
        ExCase scrutinee binder alternatives ->
          ExCase (expression scrutinee) binder (fmap (\alternative -> alternative {altRhs = expression (altRhs alternative)}) alternatives)
        ExAbsurd scrutinee resultType -> ExAbsurd (expression scrutinee) resultType
        ExCast body proof -> ExCast (expression body) proof
        ExPack package witness payload -> ExPack package witness (expression payload)
        ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder (expression package) (expression body)
        ExVar {} -> expr
        ExLit {} -> expr
        ExCoercion {} -> expr
    bind binding = binding {bindRhs = expression (bindRhs binding)}

-- | The 32-bit FNV-1a hash of the bytes.
fnv1a :: BS.ByteString -> Word32
fnv1a = BS.foldl' (\hash byte -> (hash `xor` fromIntegral byte) * 16777619) 2166136261

-- | The text of a @.mix@ file, as @show@ of @Trace.Hpc.Mix.Mix@ gives it.
-- The path is the source file, relative to the root of its package. The
-- time is fixed, so the file does not change when the build is the same.
renderMix :: FilePath -> CoverageModule -> Text
renderMix path coverage =
  T.concat
    [ "Mix ",
      T.pack (show path),
      " 1970-01-01 00:00:00 UTC ",
      T.pack (show (coverageHash coverage)),
      " 8 ",
      renderEntries (coverageBoxes coverage),
      "\n"
    ]

renderEntries :: [CoverageBox] -> Text
renderEntries boxes = "[" <> T.intercalate "," (map entry boxes) <> "]"
  where
    entry box =
      T.concat
        [ "(",
          T.pack (show (boxStartLine box)),
          ":",
          T.pack (show (boxStartColumn box)),
          "-",
          T.pack (show (boxEndLine box)),
          ":",
          T.pack (show (boxEndColumn box)),
          ",",
          label (boxLabel box),
          ")"
        ]
    label boxLabel' =
      case boxLabel' of
        ExpBox alternative -> "ExpBox " <> T.pack (show alternative)
        TopLevelBox names -> "TopLevelBox " <> names' names
        LocalBox names -> "LocalBox " <> names' names
        BinBox kind result -> "BinBox " <> T.pack (show kind) <> " " <> T.pack (show result)
    names' names = T.pack (show (map T.unpack names))

-- | The file of the @.mix@ data of a module, as the @hpc@ tool finds it in
-- its @--hpcdir@ directory.
mixFileName :: Text -> FilePath
mixFileName name = T.unpack name <> ".mix"

