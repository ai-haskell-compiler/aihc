-- SPDX-License-Identifier: BSD-3-Clause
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
    Join Gap Doc Doc
  | -- | The second document starts on a new line.
    Stack Overlap Doc Doc
  | Indent Int Doc
  | -- | All the documents on one line, or each one on its own line.
    Either Gap [Doc]
  | -- | As many documents on each line as fit.
    Fill Gap [Doc]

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
(<>) = combine (Join NoGap)
(<+>) = combine (Join Gap)
($$) = combine (Stack Overlap)
($+$) = combine (Stack NoOverlap)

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
cat = group (Either NoGap)
sep = group (Either Gap)
fcat = group (Fill NoGap)
fsep = group (Fill Gap)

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

-- Layout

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
render doc = write (place Free 0 doc (const End) LineStart)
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
place :: Mode -> Int -> Doc -> (Cursor -> Output) -> Cursor -> Output
place mode margin doc next cursor =
  case doc of
    Empty -> next cursor
    Leaf size string ->
      case cursor of
        LineStart -> Margin margin (Text size string (next (InLine (margin + size) margin)))
        InLine column indentation -> Text size string (next (InLine (column + size) indentation))
    Join gap left right -> place mode margin left (beside mode gap right next) cursor
    Stack overlap upper lower -> place mode margin upper (below mode overlap margin lower (place mode margin lower next)) cursor
    Indent amount body -> place mode (margin + amount) body next cursor
    Either gap docs ->
      case mode of
        Flat -> flat gap docs
        Free -> choose cursor (flat gap docs) (place Free margin (foldr1 (Stack Overlap) docs) next cursor)
    Fill gap docs ->
      case mode of
        Flat -> flat gap docs
        Free -> fill gap margin docs next cursor
  where
    flat gap docs = place Flat margin (foldr1 (Join gap) docs) next cursor

-- | Place a document on the current line. Its other lines keep their
-- position relative to its first line.
beside :: Mode -> Gap -> Doc -> (Cursor -> Output) -> Cursor -> Output
beside mode gap doc next cursor =
  case (gap, cursor) of
    (Gap, InLine column indentation) -> Text 1 " " (start (InLine (column + 1) indentation))
    _ -> start cursor
  where
    start here =
      case here of
        LineStart -> place mode 0 doc next here
        InLine column _ -> place mode (column - firstIndentation doc) doc next here

-- | Go to the line of a document that is below a different document. The
-- document is only necessary for its indentation.
below :: Mode -> Overlap -> Int -> Doc -> (Cursor -> Output) -> Cursor -> Output
below mode overlap margin doc next cursor =
  case (overlap, cursor) of
    (Overlap, InLine column indentation)
      | column < target ->
          let size = target - column
           in Text size (replicate size ' ') (next (InLine target indentation))
    _ ->
      case mode of
        Flat -> Impossible
        Free -> NewLine (next LineStart)
  where
    target = margin + firstIndentation doc

-- | Put as many documents on each line as fit. A document with more than one
-- line has its lines for itself.
fill :: Gap -> Int -> [Doc] -> (Cursor -> Output) -> Cursor -> Output
fill gap margin docs next cursor =
  case docs of
    [] -> next cursor
    [doc] -> place Free margin doc next cursor
    doc : rest@(second : others) ->
      choose
        cursor
        (place Flat margin doc (beside Flat gap second (continue others)) cursor)
        (place Free margin doc (down rest) cursor)
  where
    down rest = below Free Overlap margin (firstOf rest) (fill gap margin rest next)
    firstOf = foldr const Empty
    -- The last document on the line is flat.
    continue rest here =
      case rest of
        [] -> next here
        doc : others -> choose here (beside Flat gap doc (continue others) here) (down rest here)

-- | The indentation of the first line of a document.
firstIndentation :: Doc -> Int
firstIndentation doc =
  case doc of
    Indent amount body -> amount + firstIndentation body
    Join _ left _ -> firstIndentation left
    Stack _ upper _ -> firstIndentation upper
    Either _ docs -> firstOf docs
    Fill _ docs -> firstOf docs
    _ -> 0
  where
    firstOf = foldr (const . firstIndentation) 0

-- | Use the first output if its first line fits.
choose :: Cursor -> Output -> Output -> Output
choose cursor preferred other =
  if fits then preferred else other
  where
    fits =
      case cursor of
        LineStart -> scan 0 0 preferred
        InLine column indentation -> scan column indentation preferred
    scan column indentation output =
      column <= pageWidth
        && column - indentation <= textWidth
        && case output of
          Text size _ rest -> scan (column + size) indentation rest
          Margin amount rest -> scan amount amount rest
          NewLine _ -> True
          Impossible -> False
          End -> True
