{-# LANGUAGE OverloadedStrings #-}

-- | Optimization remarks: structured records of the decisions of a pass.
--
-- A remark says that a pass applied a transformation, or that it
-- considered one and did not apply it, and gives the reason with the
-- numbers that made the decision. A pass builds remarks only when its
-- caller asks for them, so a build without remarks does no work for them
-- and gets the same program.
--
-- A reason is a constructor, not a text. 'reasonCode' gives its stable
-- code and 'reasonDetail' its values by key. The manual lists the codes: see "Optimization remarks
-- design" in the developer manual.
module Aihc.Fc.Remark
  ( Remark (..),
    RemarkStatus (..),
    Reason (..),
    InlineReason (..),
    Detail (..),
    Remarks,
    remarkList,
    reasonStatus,
    reasonCode,
    reasonDetail,
    RemarkRecord (..),
    remarkRecord,
    renderRecord,
    remarkFileName,
    remarkSchema,
    renderRemarkFile,
    encodeRecord,
    detailText,
    statusText,
    qualifiedName,
  )
where

import Aihc.Fc.Name (Name, Origin (..), nameOrigin, nameText)
import Aihc.Resolve (packageIdText)
import Data.List qualified as List
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Text (Text)
import Data.Text qualified as T
import Text.Printf (printf)

-- | What a remark records.
data RemarkStatus
  = -- | The pass did the transformation.
    RemarkApplied
  | -- | The pass considered the transformation and did not do it.
    RemarkMissed
  | -- | A fact that an analysis found.
    RemarkAnalysis
  deriving (Eq, Ord, Show)

-- | One decision of a pass about a target in a subject.
data Remark = Remark
  { -- | The top-level value that contains the site.
    remarkSubject :: !Name,
    -- | The value that the decision is about, such as a callee.
    remarkTarget :: !Name,
    remarkReason :: !Reason,
    -- | The number of sites of the subject that have this remark.
    remarkCount :: !Int
  }
  deriving (Eq, Show)

-- | The reason of a remark. Each pass has its own type of reason.
newtype Reason
  = ReasonInline InlineReason
  deriving (Eq, Ord, Show)

-- | A decision of the inliner about a call of the target.
data InlineReason
  = -- | The pass copied the callee. The fields are the growth that the
    -- pass expected and whether the copy was free of the allowance.
    Inlined !Int !Bool
  | -- | The program has no body for the callee.
    NoBody
  | -- | The pragma of the callee permits no copy in the phase.
    PragmaForbids !Text !Int
  | -- | The callee breaks a recursive group.
    LoopBreaker
  | -- | The callee builds a class dictionary. A copy would build the
    -- dictionary again at each evaluation.
    DictionaryFunction
  | -- | The body of the callee is not a function and not a trivial value.
    NotAFunction
  | -- | The callee diverges, and its size is above the limit for such a
    -- value. The fields are the size and the limit.
    DivergesAboveLimit !Int !Int
  | -- | The size of the callee is above the callee limit. The fields are
    -- the size and the limit.
    CalleeAboveLimit !Int !Int
  | -- | The pass copies this callee only at a site that reduces it.
    NotReducing
  | -- | The callee has a local loop, and the site gives it nothing known.
    KeepsLoop
  | -- | The site is in a lazy constructor field, and a copy helps nothing.
    BoringLazyField
  | -- | The expected growth is above the limit for one site. The fields
    -- are the growth and the limit.
    GrowthAboveSiteLimit !Int !Int
  | -- | The expected growth is above the growth that the subject can
    -- still use. The fields are the growth and the allowance.
    GrowthAboveAllowance !Int !Int
  | -- | The site reduces the callee, but its expected growth is above the
    -- growth that the subject can still use for such sites. The fields
    -- are the growth and the allowance of these sites.
    GrowthAboveExemptAllowance !Int !Int
  | -- | The copy multiplies its context, and the total growth is above
    -- the allowance. The fields are the growth of the copy, the growth
    -- of the context, and the allowance.
    ContextAboveAllowance !Int !Int !Int
  deriving (Eq, Ord, Show)

-- | A value of the detail of a reason.
data Detail
  = DetailInt !Int
  | DetailText !Text
  | DetailBool !Bool
  deriving (Eq, Show)

-- | The remarks of one pass, by subject, target, and reason, each with
-- the number of its sites.
type Remarks = MonoidMap (Name, Name, Reason) (Sum Int)

-- | The remarks in the order of the names of their subjects and targets,
-- and then of their reasons. The order of two names is the order of
-- their texts, so that two runs give the same list.
remarkList :: Remarks -> [Remark]
remarkList remarks =
  List.sortOn
    (\remark -> (qualifiedName (remarkSubject remark), qualifiedName (remarkTarget remark), remarkReason remark))
    [Remark subject target reason count | ((subject, target, reason), Sum count) <- MonoidMap.toList remarks]

reasonStatus :: Reason -> RemarkStatus
reasonStatus (ReasonInline reason) =
  case reason of
    Inlined {} -> RemarkApplied
    _ -> RemarkMissed

statusText :: RemarkStatus -> Text
statusText status =
  case status of
    RemarkApplied -> "applied"
    RemarkMissed -> "missed"
    RemarkAnalysis -> "analysis"

-- | The stable code of a reason.
reasonCode :: Reason -> Text
reasonCode (ReasonInline reason) =
  case reason of
    Inlined {} -> "inlined"
    NoBody -> "no-body"
    PragmaForbids {} -> "pragma-forbids"
    LoopBreaker -> "loop-breaker"
    DictionaryFunction -> "dictionary-function"
    NotAFunction -> "not-a-function"
    DivergesAboveLimit {} -> "diverges-above-limit"
    CalleeAboveLimit {} -> "callee-above-limit"
    NotReducing -> "not-reducing"
    KeepsLoop -> "keeps-loop"
    BoringLazyField -> "boring-lazy-field"
    GrowthAboveSiteLimit {} -> "growth-above-site-limit"
    GrowthAboveAllowance {} -> "growth-above-allowance"
    GrowthAboveExemptAllowance {} -> "growth-above-exempt-allowance"
    ContextAboveAllowance {} -> "context-above-allowance"

-- | The values that made the decision, by key, in the order of the keys.
reasonDetail :: Reason -> [(Text, Detail)]
reasonDetail (ReasonInline reason) =
  List.sortOn fst $ case reason of
    Inlined growth exempt -> [("growth", DetailInt growth), ("charge", DetailText (if exempt then "exempt" else "allowance"))]
    PragmaForbids pragma phase -> [("pragma", DetailText pragma), ("phase", DetailInt phase)]
    DivergesAboveLimit size limit -> [("size", DetailInt size), ("limit", DetailInt limit)]
    CalleeAboveLimit size limit -> [("size", DetailInt size), ("limit", DetailInt limit)]
    GrowthAboveSiteLimit growth limit -> [("growth", DetailInt growth), ("limit", DetailInt limit)]
    GrowthAboveAllowance growth allowance -> [("growth", DetailInt growth), ("allowance", DetailInt allowance)]
    GrowthAboveExemptAllowance growth allowance -> [("growth", DetailInt growth), ("allowance", DetailInt allowance)]
    ContextAboveAllowance growth extra allowance -> [("growth", DetailInt growth), ("extra", DetailInt extra), ("allowance", DetailInt allowance)]
    _ -> []

-- | A remark of a pass in a pass plan, with each part as text. This is
-- the form that a tool writes to a file and reads back.
data RemarkRecord = RemarkRecord
  { -- | The module that the pass ran on, or @program@ for a whole program.
    recordUnit :: !Text,
    recordPass :: !Text,
    recordPhase :: !(Maybe Int),
    -- | The position of the pass in the plan. The first pass has 0.
    recordStep :: !Int,
    recordStatus :: !Text,
    recordSubject :: !Text,
    recordTarget :: !Text,
    recordReason :: !Text,
    recordDetail :: ![(Text, Detail)],
    recordCount :: !Int
  }
  deriving (Eq, Show)

-- | The record of a remark of a pass on the given unit, with the name,
-- the phase, and the position in the plan of the pass.
remarkRecord :: Text -> Text -> Maybe Int -> Int -> Remark -> RemarkRecord
remarkRecord unit pass phase step remark =
  RemarkRecord
    { recordUnit = unit,
      recordPass = pass,
      recordPhase = phase,
      recordStep = step,
      recordStatus = statusText (reasonStatus (remarkReason remark)),
      recordSubject = qualifiedName (remarkSubject remark),
      recordTarget = qualifiedName (remarkTarget remark),
      recordReason = reasonCode (remarkReason remark),
      recordDetail = reasonDetail (remarkReason remark),
      recordCount = remarkCount remark
    }

-- | One line for a record:
--
-- > pkg:Mod:f: pass 14, inline grow [1]: missed pkg:Mod:g: growth-above-site-limit (growth 140, limit 60)
--
-- The number of the pass is its position in the plan. A plan can run a
-- pass of one name more than one time.
--
-- A record of more than one site ends with the number of its sites.
renderRecord :: RemarkRecord -> Text
renderRecord record =
  recordSubject record
    <> ": pass "
    <> T.pack (show (recordStep record))
    <> ", "
    <> recordPass record
    <> ": "
    <> recordStatus record
    <> " "
    <> recordTarget record
    <> ": "
    <> recordReason record
    <> (if null (recordDetail record) then "" else " (" <> T.intercalate ", " [key <> " " <> detailText value | (key, value) <- recordDetail record] <> ")")
    <> (if recordCount record == 1 then "" else ", " <> T.pack (show (recordCount record)) <> " sites")

detailText :: Detail -> Text
detailText detail =
  case detail of
    DetailInt value -> T.pack (show value)
    DetailText value -> value
    DetailBool value -> if value then "true" else "false"

-- | The name of a value for a remark: the package, the module, and the
-- text of a top-level value, and the text alone of a local value.
qualifiedName :: Name -> Text
qualifiedName name =
  case nameOrigin name of
    OriginTop package moduleName -> packageIdText package <> ":" <> moduleName <> ":" <> nameText name
    OriginLocal _ -> nameText name

-- | The name of the remark file of a unit, beside its other artifacts.
remarkFileName :: FilePath
remarkFileName = "remarks.jsonl"

-- | The version of the format of a remark file. A change that a reader
-- must know about gives a new number.
remarkSchema :: Int
remarkSchema = 1

-- | The remark file of a unit: JSON Lines. The first line is a header
-- with the optimization level and the unit, and each other line is one
-- remark. Each line ends with a line end.
renderRemarkFile :: Text -> Text -> [RemarkRecord] -> Text
renderRemarkFile level unit records =
  T.unlines (header : map encodeRecord records)
  where
    header =
      object
        [ ("record", string "header"),
          ("schema", T.pack (show remarkSchema)),
          ("unit", string unit),
          ("level", string level)
        ]

-- | The line of one remark, without the line end. The keys are in a
-- fixed order, so that two builds give the same bytes.
encodeRecord :: RemarkRecord -> Text
encodeRecord record =
  object
    ( [ ("record", string "remark"),
        ("unit", string (recordUnit record)),
        ("pass", string (recordPass record))
      ]
        <> [("phase", T.pack (show phase)) | Just phase <- [recordPhase record]]
        <> [ ("step", T.pack (show (recordStep record))),
             ("status", string (recordStatus record)),
             ("subject", string (recordSubject record)),
             ("target", string (recordTarget record)),
             ("reason", string (recordReason record)),
             ("detail", object [(key, detail value) | (key, value) <- recordDetail record]),
             ("count", T.pack (show (recordCount record)))
           ]
    )
  where
    detail value =
      case value of
        DetailInt number -> T.pack (show number)
        DetailText text -> string text
        DetailBool flag -> if flag then "true" else "false"

-- | A JSON object from its keys and its encoded values.
object :: [(Text, Text)] -> Text
object fields = "{" <> T.intercalate "," [string key <> ":" <> value | (key, value) <- fields] <> "}"

-- | A JSON string.
string :: Text -> Text
string text = "\"" <> T.concatMap escape text <> "\""
  where
    escape character =
      case character of
        '"' -> "\\\""
        '\\' -> "\\\\"
        '\n' -> "\\n"
        '\r' -> "\\r"
        '\t' -> "\\t"
        _
          | character < ' ' -> T.pack (printf "\\u%04x" (fromEnum character))
          | otherwise -> T.singleton character
