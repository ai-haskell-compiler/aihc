-- SPDX-License-Identifier: Unlicense
{-# LANGUAGE Safe #-}

-- | The documents that "GHC.Boot.TH.PprLib" builds, and their layout.
--
-- The operators have the meaning that the documentation of the package
-- @pretty@ gives, so 'render' gives the lines that a user of GHC expects.
-- The code is our own. The type 'Doc' is not the type of @pretty@.
--
-- A document is a tree. 'place' walks the tree with a cursor and gives a lazy
-- stream of output. At a choice it reads the stream of the flat form up to
-- the end of the line. It uses the stacked form if that line is too long.
--
-- Choices on one line can follow each other, and to try all their combinations
-- takes exponential time. Thus each document has an 'Extent'. A choice does not
-- try the flat form if the extents show that each combination is too long.
module GHC.Boot.TH.Layout
  ( Doc,
    render,
    empty,
    isEmpty,
    semi,
    comma,
    colon,
    space,
    equals,
    lparen,
    rparen,
    lbrack,
    rbrack,
    lbrace,
    rbrace,
    text,
    ptext,
    char,
    int,
    integer,
    float,
    double,
    rational,
    parens,
    brackets,
    braces,
    quotes,
    doubleQuotes,
    (<>),
    (<+>),
    ($$),
    ($+$),
    hcat,
    hsep,
    vcat,
    cat,
    sep,
    fcat,
    fsep,
    nest,
    hang,
  )
where

import Prelude hiding ((<>))

infixl 6 <>, <+>

infixl 5 $$, $+$

-- | A document. 'Empty' occurs only as a full document, never below a
-- different constructor.
data Doc
  = Empty
  | -- | Text with its length. The text has no line break.
    Leaf Int String
  | -- | The second document starts where the first one ends.
    Join Extent Gap Doc Doc
  | -- | The second document starts on a new line.
    Stack Extent Overlap Doc Doc
  | Indent Int Doc
  | -- | All the documents on one line, or each one on its own line.
    Either Extent Gap [Doc]
  | -- | As many documents on each line as fit.
    Fill Extent Gap [Doc]

instance Show Doc where
  showsPrec _ doc = showString (render doc)

-- | Whether a space goes between two documents on the same line.
data Gap = NoGap | Gap

-- | Whether a document can start on the last line of the document above it.
-- This needs an indentation to the right of the end of that line.
data Overlap = NoOverlap | Overlap

-- | A line has at most this number of characters.
pageWidth :: Int
pageWidth = 100

-- | A line has at most this number of characters after its indentation.
textWidth :: Int
textWidth = 67

-- Documents

empty :: Doc
empty = Empty

isEmpty :: Doc -> Bool
isEmpty doc =
  case doc of
    Empty -> True
    _ -> False

text, ptext :: String -> Doc
text string = Leaf (length string) string
ptext = text

char :: Char -> Doc
char character = Leaf 1 [character]

semi, comma, colon, space, equals :: Doc
semi = char ';'
comma = char ','
colon = char ':'
space = char ' '
equals = char '='

lparen, rparen, lbrack, rbrack, lbrace, rbrace :: Doc
lparen = char '('
rparen = char ')'
lbrack = char '['
rbrack = char ']'
lbrace = char '{'
rbrace = char '}'

int :: Int -> Doc
int = text . show

integer :: Integer -> Doc
integer = text . show

float :: Float -> Doc
float = text . show

double :: Double -> Doc
double = text . show

rational :: Rational -> Doc
rational = text . show

parens, brackets, braces, quotes, doubleQuotes :: Doc -> Doc
parens = between lparen rparen
brackets = between lbrack rbrack
braces = between lbrace rbrace
quotes = between (char '\'') (char '\'')
doubleQuotes = between (char '"') (char '"')

between :: Doc -> Doc -> Doc -> Doc
between open close doc = open <> doc <> close

(<>), (<+>), ($$), ($+$) :: Doc -> Doc -> Doc
(<>) = combine (join NoGap)
(<+>) = combine (join Gap)
($$) = combine (stack Overlap)
($+$) = combine (stack NoOverlap)

-- | Combine two documents. An empty document has no effect.
combine :: (Doc -> Doc -> Doc) -> Doc -> Doc -> Doc
combine constructor left right =
  case (left, right) of
    (Empty, _) -> right
    (_, Empty) -> left
    _ -> constructor left right

hcat, hsep, vcat, cat, sep, fcat, fsep :: [Doc] -> Doc
hcat = foldr (<>) Empty
hsep = foldr (<+>) Empty
vcat = foldr ($$) Empty
cat = group (oneOrEach NoGap)
sep = group (oneOrEach Gap)
fcat = group (filled NoGap)
fsep = group (filled Gap)

group :: ([Doc] -> Doc) -> [Doc] -> Doc
group constructor docs =
  case filter (not . isEmpty) docs of
    [] -> Empty
    [doc] -> doc
    several -> constructor several

nest :: Int -> Doc -> Doc
nest amount doc =
  case doc of
    Empty -> Empty
    _ -> Indent amount doc

hang :: Doc -> Int -> Doc -> Doc
hang first amount second = sep [first, nest amount second]

-- Extents

-- | Limits for the first line of a document. They hold for each layout of the
-- document, and they count from the first character of the document.
data Extent = Extent
  { -- | The line has at least this number of characters.
    least :: Int,
    -- | The line has at most this number of characters if it does not break.
    most :: Int,
    -- | Whether a layout can have a line break after the line.
    breaks :: Bool
  }

-- The extent of a node is lazy, so each node computes it at most one time.

join :: Gap -> Doc -> Doc -> Doc
join gap left right = Join (extentBeside gap (extent left) right) gap left right

stack :: Overlap -> Doc -> Doc -> Doc
stack overlap upper lower = Stack (extentBelow overlap (firstIndentation upper) (extent upper) lower) overlap upper lower

oneOrEach :: Gap -> [Doc] -> Doc
oneOrEach gap docs = Either (oneOf (extent (foldr1 (join gap) docs)) (extent (foldr1 (stack Overlap) docs))) gap docs

filled :: Gap -> [Doc] -> Doc
filled gap docs = Fill whole gap docs
  where
    whole =
      case docs of
        [] -> Extent 0 0 False
        doc : rest -> extentFill gap (firstIndentation doc) (extent doc) rest

extent :: Doc -> Extent
extent doc =
  case doc of
    Empty -> Extent 0 0 False
    Leaf size _ -> Extent size size False
    Join known _ _ _ -> known
    Stack known _ _ _ -> known
    Indent _ body -> extent body
    Either known _ _ -> known
    Fill known _ _ -> known

oneOf :: Extent -> Extent -> Extent
oneOf one other = Extent (min (least one) (least other)) (max (most one) (most other)) (breaks one || breaks other)

-- | Add a document on the same line.
extentBeside :: Gap -> Extent -> Doc -> Extent
extentBeside gap before doc
  | breaks before = before
  | otherwise = Extent (least before + size + least after) (most before + size + most after) (breaks after)
  where
    size = gapSize gap
    after = extent doc

-- | Add a document on a new line, or on the same line if it must overlap. The
-- number is the indentation of the first character of the line.
extentBelow :: Overlap -> Int -> Extent -> Doc -> Extent
extentBelow overlap indentation before doc
  | breaks before = before
  | Overlap <- overlap, most before < target = Extent (target + least after) (target + most after) (breaks after)
  | otherwise = before {breaks = True}
  where
    target = firstIndentation doc - indentation
    after = extent doc

-- | Add the documents of a 'Fill'.
extentFill :: Gap -> Int -> Extent -> [Doc] -> Extent
extentFill gap indentation before docs =
  case docs of
    doc : rest
      | not (breaks before) ->
          extentFill gap indentation (oneOf (extentBeside gap before doc) (extentBelow Overlap indentation before doc)) rest
    _ -> before

gapSize :: Gap -> Int
gapSize gap =
  case gap of
    NoGap -> 0
    Gap -> 1

-- Layout

-- | What follows a document. The number is the least number of characters that
-- it puts on the current line.
data Next = Next Int (Cursor -> Output)

continueAt :: Next -> Cursor -> Output
continueAt (Next _ go) = go

-- | The least number of characters on the line, from the start of an extent.
lineEnd :: Extent -> Next -> Int
lineEnd whole (Next size _)
  | breaks whole = least whole
  | otherwise = least whole + size

-- | The least number of characters on the line after the first part of an
-- extent.
remaining :: Extent -> Extent -> Next -> Int
remaining part whole next
  | breaks part = 0
  | otherwise = max 0 (lineEnd whole next - most part)

-- | The place where the next text goes.
data Cursor
  = -- | The start of a line, before its indentation.
    LineStart
  | -- | The column in the line, and the indentation of the line.
    InLine Int Int

data Output
  = Text Int String Output
  | -- | The indentation of a line.
    Margin Int Output
  | NewLine Output
  | -- | A flat form needs a line break, thus it is not possible.
    Impossible
  | End

data Mode = Flat | Free

render :: Doc -> String
render doc = write (place Free 0 doc (Next 0 (const End)) LineStart)
  where
    write output =
      case output of
        Text _ string rest -> string ++ write rest
        Margin amount rest -> replicate amount ' ' ++ write rest
        NewLine rest -> '\n' : write rest
        Impossible -> ""
        End -> ""

-- | Place a document, and then place what follows it. The number is the
-- column of a line with no indentation of its own in this document.
place :: Mode -> Int -> Doc -> Next -> Cursor -> Output
place mode margin doc next cursor =
  case doc of
    Empty -> continueAt next cursor
    Leaf size string ->
      case cursor of
        LineStart -> Margin margin (Text size string (continueAt next (InLine (margin + size) margin)))
        InLine column indentation -> Text size string (continueAt next (InLine (column + size) indentation))
    Join _ gap left right ->
      place mode margin left (Next (gapSize gap + lineEnd (extent right) next) (beside mode gap right next)) cursor
    Stack whole overlap upper lower ->
      place mode margin upper (Next (remaining (extent upper) whole next) (below mode overlap margin lower next)) cursor
    Indent amount body -> place mode (margin + amount) body next cursor
    Either whole gap docs ->
      case mode of
        Flat -> flat gap docs
        Free -> choose cursor (lineEnd whole next) (flat gap docs) (place Free margin (foldr1 (stack Overlap) docs) next cursor)
    Fill _ gap docs ->
      case mode of
        Flat -> flat gap docs
        Free -> fill gap margin docs next cursor
  where
    flat gap docs = place Flat margin (foldr1 (join gap) docs) next cursor

-- | Place a document on the current line. Its other lines keep their
-- position relative to its first line.
beside :: Mode -> Gap -> Doc -> Next -> Cursor -> Output
beside mode gap doc next cursor =
  case (gap, cursor) of
    (Gap, InLine column indentation) -> Text 1 " " (start (InLine (column + 1) indentation))
    _ -> start cursor
  where
    start here =
      case here of
        LineStart -> place mode 0 doc next here
        InLine column _ -> place mode (column - firstIndentation doc) doc next here

-- | Place a document below a different document.
below :: Mode -> Overlap -> Int -> Doc -> Next -> Cursor -> Output
below mode overlap margin doc next = descend mode overlap (margin + firstIndentation doc) (place mode margin doc next)

-- | Go to a column on the line below, or on the same line if it can overlap.
descend :: Mode -> Overlap -> Int -> (Cursor -> Output) -> Cursor -> Output
descend mode overlap target go cursor =
  case (overlap, cursor) of
    (Overlap, InLine column indentation)
      | column < target ->
          let size = target - column
           in Text size (replicate size ' ') (go (InLine target indentation))
    _ ->
      case mode of
        Flat -> Impossible
        Free -> NewLine (go LineStart)

-- | Put as many documents on each line as fit. A document with more than one
-- line has its lines for itself.
fill :: Gap -> Int -> [Doc] -> Next -> Cursor -> Output
fill gap margin docs next cursor =
  case docs of
    [] -> continueAt next cursor
    [doc] -> place Free margin doc next cursor
    doc : rest@(second : others) ->
      let indentation = firstIndentation doc
          part = extent doc
          whole = extentFill gap indentation part rest
          stacked = extentFill gap indentation (extentBelow Overlap indentation part second) others
       in choose
            cursor
            (lineEnd whole next)
            (place Flat margin doc (Next 0 (beside Flat gap second (Next 0 (continue others)))) cursor)
            (place Free margin doc (Next (remaining part stacked next) (down rest)) cursor)
  where
    down rest = descend Free Overlap (margin + firstOf rest) (fill gap margin rest next)
    firstOf = foldr (const . firstIndentation) 0
    -- The last document on the line is flat.
    continue rest here =
      case rest of
        [] -> continueAt next here
        doc : others ->
          choose
            here
            (lineEnd (extentFill gap (position here) (Extent 0 0 False) rest) next)
            (beside Flat gap doc (Next 0 (continue others)) here)
            (down rest here)
    -- The column relative to the margin.
    position here =
      case here of
        LineStart -> 0
        InLine column _ -> column - margin

-- | The indentation of the first line of a document.
firstIndentation :: Doc -> Int
firstIndentation doc =
  case doc of
    Indent amount body -> amount + firstIndentation body
    Join _ _ left _ -> firstIndentation left
    Stack _ _ upper _ -> firstIndentation upper
    Either _ _ docs -> firstOf docs
    Fill _ _ docs -> firstOf docs
    _ -> 0
  where
    firstOf = foldr (const . firstIndentation) 0

-- | Use the first output if its first line fits. The number is the least number
-- of characters that each layout puts on the line after the cursor.
choose :: Cursor -> Int -> Output -> Output -> Output
choose cursor needed preferred other =
  if fits then preferred else other
  where
    fits =
      case cursor of
        LineStart -> possible 0 0 && scan 0 0 preferred
        InLine column indentation -> possible column indentation && scan column indentation preferred
    possible column indentation =
      column + needed <= pageWidth && column + needed - indentation <= textWidth
    scan column indentation output =
      column <= pageWidth
        && column - indentation <= textWidth
        && case output of
          Text size _ rest -> scan (column + size) indentation rest
          Margin amount rest -> scan amount amount rest
          NewLine _ -> True
          Impossible -> False
          End -> True
