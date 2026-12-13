{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnboxedTuples #-}

-- The fusion rules for concat keep the lambda of GHC: a rule matches the
-- shape of its template, and a flip is another shape.

-- A foldl in reverseOnto would copy the loop of listFoldl with a closure
-- for flip (:).

-- The list traversal keeps its arguments: the arity pass reads the arity
-- from the body.

module Prelude
  ( Applicative (..),
    Bounded (..),
    Bool (..),
    Char,
    Either (..),
    Enum (..),
    Eq (..),
    Functor (..),
    Fractional (..),
    Floating (..),
    Float,
    Double,
    IO,
    Int,
    Integral (..),
    Integer,
    Maybe (..),
    Monad (..),
    MonadFail (..),
    Num (..),
    Ord (..),
    Ordering (..),
    Rational,
    Real (..),
    RealFrac (..),
    RealFloat (..),
    Read (..),
    ReadS,
    Show (..),
    ShowS,
    String,
    FilePath,
    type (~),
    (&&),
    ($),
    ($!),
    (<$>),
    (*>),
    (.),
    (++),
    Foldable (elem, foldMap, foldl, foldl', foldl1, foldr, foldr1, length, maximum, minimum, null, product, sum),
    Traversable (traverse, sequenceA, mapM, sequence),
    map,
    sequence_,
    zip,
    and,
    all,
    any,
    concat,
    concatMap,
    filter,
    head,
    tail,
    last,
    init,
    reverse,
    lookup,
    zipWith,
    unzip,
    break,
    dropWhile,
    replicate,
    fst,
    snd,
    span,
    take,
    drop,
    takeWhile,
    maybe,
    either,
    mapM_,
    flip,
    error,
    (=<<),
    (/=),
    (==),
    id,
    even,
    fromIntegral,
    gcd,
    lcm,
    not,
    odd,
    otherwise,
    print,
    putChar,
    putStr,
    putStrLn,
    getChar,
    getLine,
    getContents,
    interact,
    readFile,
    writeFile,
    appendFile,
    readIO,
    readLn,
    showChar,
    showParen,
    shows,
    showString,
    read,
    reads,
    readParen,
    lex,
    seq,
    realToFrac,
    (^),
    (^^),
    (||),
    Semigroup ((<>)),
    Monoid (..),
    Word,
    IOError,
    ioError,
    userError,
    undefined,
    errorWithoutStackTrace,
    const,
    curry,
    uncurry,
    until,
    asTypeOf,
    subtract,
    splitAt,
    lines,
    unlines,
    words,
    unwords,
    iterate,
    repeat,
    cycle,
    scanl,
    scanl1,
    scanr,
    scanr1,
    notElem,
    or,
    (!!),
    zip3,
    zipWith3,
    unzip3,
  )
where

import Data.Bool (Bool (..), not, otherwise, (&&), (||))
import Data.Either (Either (..), either)
import Data.Maybe (maybe)
import Data.Proxy (Proxy (..))
import Data.Semigroup.Internal (Dual (..), Monoid (..), Product (..), Semigroup (..), Sum (..))
import GHC.Enum (Bounded (..), Enum (..))
import GHC.Err (error, errorWithoutStackTrace, undefined)
import GHC.Exception (throw)
import GHC.Float (Double, Float, Floating (..), RealFloat (..))
import GHC.IO (FilePath, IO (..), catchException)
import GHC.IO.Exception (FixIOException (..), IOError, ioError, userError)
import GHC.IO.Handle.Text (hGetChar, hGetContents, hGetLine, hPutStr)
import GHC.IO.IOMode (IOMode (..))
import GHC.IO.StdHandles (openFile, stdin, stdout, withFile)
import GHC.IO.Unsafe (unsafeDupableInterleaveIO)
import GHC.IORef (newIORef, readIORef, writeIORef)
import GHC.Int (Int (..))
import GHC.Integer (Integer)
import GHC.Internal.Base (Applicative (..), Functor (..), List (..), Maybe (..), Monad (..), String, asTypeOf, const, flip, id, map, until, ($), ($!), (++), (.))
import GHC.Internal.Base qualified as GHC.Base
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Foldable (Foldable (..))
import GHC.Internal.Integer (Integer (..), compareInteger#, eqInteger#, integerAbs, integerQuotRemWord#)
import GHC.Internal.Num (Num (..), subtract)
import GHC.Internal.Read (Read (..))
import GHC.Internal.Traversable (Traversable (..))
import GHC.Prim (Int#, Word#, chr#, eqWord#, int2Word#, minusWord#, ord#, quotRemWord#, seq, word2Int#, word8ToWord#, (+#), (<#), (==#), (>#))
import GHC.Prim.MonadFail (MonadFail (..))
import GHC.Prim.MonadFix (MonadFix (..))
import GHC.Prim.Read (ReadS, lexSpelling, minPrec)
import GHC.Real
  ( Fractional (..),
    Integral (..),
    Ratio,
    Rational,
    Real (..),
    RealFrac (..),
    denominator,
    even,
    fromIntegral,
    gcd,
    lcm,
    numerator,
    odd,
    realToFrac,
    (%),
    (^),
    (^^),
  )
import GHC.ST (ST (..))
import GHC.Show (Show (..), ShowS, showChar, showLitChar, showLitString, showParen, showString, shows)
import GHC.Stack.Types (CallStack, SrcLoc (..), getCallStack)
import GHC.Tuple (Solo (..))
import GHC.Types (RuntimeRep, TYPE, Type, type (~))
import GHC.Word (Word (..), Word8 (..))

(<$>) :: (Functor f) => (a -> b) -> f a -> f b
(<$>) = fmap

infixl 4 <$>

concat :: (Foldable t) => t [a] -> [a]
concat = foldr (++) []

concatMap :: (Foldable t) => (a -> [b]) -> t a -> [b]
concatMap function = foldr (\value rest -> function value ++ rest) []

-- 'concat' and 'concatMap' consume their outer structure with 'foldr', and
-- produce their list through 'build', as in GHC: each inner list goes to
-- the consumer of the result through a 'GHC.Base.foldr'. The outer fold
-- is the method of the 'Foldable' instance, which is 'GHC.Base.foldr' for
-- a list. What did not fuse is the plain call again from phase 1.
{-# RULES
"concat" [~1] forall xs. concat xs = GHC.Base.build (\c n -> foldr (\x y -> GHC.Base.foldr c y x) n xs)
"concat/build" [1] forall xs. GHC.Base.build (\c n -> GHC.Base.foldr (\x y -> GHC.Base.foldr c y x) n xs) = concat xs
"concatMap" [~1] forall f xs. concatMap f xs = GHC.Base.build (\c n -> foldr (\x b -> GHC.Base.foldr c b (f x)) n xs)
"concatMap/build" [1] forall f xs. GHC.Base.build (\c n -> GHC.Base.foldr (\x b -> GHC.Base.foldr c b (f x)) n xs) = concatMap f xs
  #-}

filter :: (a -> Bool) -> [a] -> [a]
filter _ [] = []
filter predicate (value : values) =
  if predicate value
    then value : filter predicate values
    else filter predicate values

-- | The step of a 'filter' written as a 'GHC.Base.foldr'.
filterFB :: (a -> b -> b) -> (a -> Bool) -> a -> b -> b
filterFB c p x r = if p x then c x r else r
{-# INLINE [1] filterFB #-}

-- The same scheme as the rules for 'map' in "GHC.Base".
{-# RULES
"filter" [~1] forall p xs. filter p xs = GHC.Base.build (\c n -> GHC.Base.foldr (filterFB c p) n xs)
"filterList" [1] forall p. GHC.Base.foldr (filterFB (:) p) [] = filter p
"filter/build" [1] forall p xs. GHC.Base.build (\c n -> GHC.Base.foldr (filterFB c p) n xs) = filter p xs
"filterFB" forall c p q. filterFB (filterFB c p) q = filterFB c (\x -> q x && p x)
  #-}

head :: [a] -> a
head [] = error "Prelude.head: empty list"
head (value : _) = value

tail :: [a] -> [a]
tail [] = error "Prelude.tail: empty list"
tail (_ : values) = values

last :: [a] -> a
last [] = error "Prelude.last: empty list"
last (value : values) = lastWithDefault value values

lastWithDefault :: a -> [a] -> a
lastWithDefault value [] = value
lastWithDefault _ (value : values) = lastWithDefault value values

init :: [a] -> [a]
init [] = error "Prelude.init: empty list"
init [_] = []
init (value : values) = value : init values

reverse :: [a] -> [a]
reverse = reverseOnto []

-- | Put the elements of the second list in reverse order in front of the
-- first. Each step makes one cons cell and no thunk.
reverseOnto :: [a] -> [a] -> [a]
reverseOnto result [] = result
reverseOnto result (value : values) = reverseOnto (value : result) values

lookup :: (Eq a) => a -> [(a, b)] -> Maybe b
lookup _ [] = Nothing
lookup key ((candidate, value) : values) =
  if key == candidate
    then Just value
    else lookup key values

zipWith :: (a -> b -> c) -> [a] -> [b] -> [c]
zipWith _ [] _ = []
zipWith _ _ [] = []
zipWith function (left : lefts) (right : rights) = function left right : zipWith function lefts rights

unzip :: [(a, b)] -> ([a], [b])
unzip [] = ([], [])
unzip ((left, right) : values) =
  case unzip values of
    (lefts, rights) -> (left : lefts, right : rights)

zip :: [a] -> [b] -> [(a, b)]
zip (left : lefts) (right : rights) = (left, right) : zip lefts rights
zip _ _ = []

and :: (Foldable t) => t Bool -> Bool
and = foldr (&&) True

all :: (Foldable t) => (a -> Bool) -> t a -> Bool
all predicate = foldr (\value result -> predicate value && result) True

any :: (Foldable t) => (a -> Bool) -> t a -> Bool
any predicate = foldr (\value result -> predicate value || result) False

break :: (a -> Bool) -> [a] -> ([a], [a])
break _ [] = ([], [])
break predicate values@(value : rest) =
  if predicate value
    then ([], values)
    else case break predicate rest of
      (prefix, suffix) -> (value : prefix, suffix)

dropWhile :: (a -> Bool) -> [a] -> [a]
dropWhile _ [] = []
dropWhile predicate values@(value : rest) =
  if predicate value
    then dropWhile predicate rest
    else values

-- The recursion is in a local function, so that the rule for
-- 'replicate' does not rewrite the definition itself.
replicate :: Int -> a -> [a]
replicate count value = go count
  where
    go remaining =
      if remaining <= 0
        then []
        else value : go (remaining - 1)

-- A replicated value is a 'take' of a 'repeat', as in GHC, and the rules
-- for both make it a producer.
{-# RULES
"replicate" [~1] forall n x. replicate n x = take n (repeat x)
  #-}

fst :: (a, b) -> a
fst (left, _) = left

snd :: (a, b) -> b
snd (_, right) = right

span :: (a -> Bool) -> [a] -> ([a], [a])
span _ [] = ([], [])
span predicate values@(value : rest) =
  if predicate value
    then case span predicate rest of
      (prefix, suffix) -> (value : prefix, suffix)
    else ([], values)

take :: Int -> [a] -> [a]
take count values =
  if count <= 0
    then []
    else unsafeTake count values

-- | 'take' for a count of at least one. The last element ends the list
-- without a look at the rest. No rule names this function, so the rules
-- for 'take' do not rewrite its recursion.
unsafeTake :: Int -> [a] -> [a]
unsafeTake count values =
  case values of
    [] -> []
    value : rest -> value : (if count == 1 then [] else unsafeTake (count - 1) rest)

-- | The step of a 'take' written as a 'GHC.Base.foldr'. The fold gives a
-- function of the count that remains, and the last element ends the
-- list without a look at the rest.
takeFB :: (a -> b -> b) -> b -> a -> (Int -> b) -> Int -> b
takeFB c n x rest count = if count == 1 then c x n else c x (rest (count - 1))
{-# INLINE [1] takeFB #-}

-- | The end of a 'take' that runs out of elements. The count is evaluated,
-- so that a long fold does not keep a chain of subtractions.
takeEnd :: b -> Int -> b
takeEnd n count = count `seq` n
{-# INLINE [1] takeEnd #-}

-- | The guard of a 'take': a count of zero or less looks at no element.
takeWith :: b -> Int -> (Int -> b) -> b
takeWith n count continue = if count <= 0 then n else continue count
{-# INLINE [1] takeWith #-}

-- A 'take' consumes its list with 'GHC.Base.foldr' and produces its result
-- through 'build'. The guard is a function, so the fold on the list stays
-- an argument where a producer of the list can meet it.
{-# RULES
"take" [~1] forall count xs. take count xs = GHC.Base.build (\c n -> takeWith n count (GHC.Base.foldr (takeFB c n) (takeEnd n) xs))
"takeList" [1] forall count xs. takeWith [] count (GHC.Base.foldr (takeFB (:) []) (takeEnd []) xs) = take count xs
"take/build" [1] forall count xs. GHC.Base.build (\c n -> takeWith n count (GHC.Base.foldr (takeFB c n) (takeEnd n) xs)) = take count xs
  #-}

drop :: Int -> [a] -> [a]
drop count values =
  if count <= 0
    then values
    else case values of
      [] -> []
      _ : rest -> drop (count - 1) rest

takeWhile :: (a -> Bool) -> [a] -> [a]
takeWhile _ [] = []
takeWhile predicate (value : values) =
  if predicate value
    then value : takeWhile predicate values
    else []

mapM_ :: (Foldable t, Monad m) => (a -> m b) -> t a -> m ()
mapM_ function = foldr (\value rest -> function value >> rest) (return ())

sequence_ :: (Foldable t, Monad m) => t (m a) -> m ()
sequence_ = foldr (>>) (return ())

reads :: (Read a) => ReadS a
reads = readsPrec minPrec

read :: (Read a) => String -> a
read input =
  case completePreludeReads (reads input) of
    [value] -> value
    [] -> error "Prelude.read: no parse"
    _ -> error "Prelude.read: ambiguous parse"

completePreludeReads :: [(a, String)] -> [a]
completePreludeReads [] = []
completePreludeReads ((value, rest) : results) =
  case lex rest of
    [([], [])] -> value : completePreludeReads results
    _ -> completePreludeReads results

readParen :: Bool -> ReadS a -> ReadS a
readParen required parser =
  case required of
    True -> mandatory
    False -> optional
  where
    optional input = parser input ++ mandatory input
    mandatory input = bindPreludeReadS (matchPreludeLexeme "(" input) afterOpen
    afterOpen _ input = bindPreludeReadS (optional input) afterValue
    afterValue value input = bindPreludeReadS (matchPreludeLexeme ")" input) (afterClose value)
    afterClose value _ rest = [(value, rest)]

bindPreludeReadS :: [(a, String)] -> (a -> String -> [(b, String)]) -> [(b, String)]
bindPreludeReadS [] _ = []
bindPreludeReadS ((value, rest) : results) next =
  next value rest ++ bindPreludeReadS results next

matchPreludeLexeme :: String -> ReadS String
matchPreludeLexeme expected input =
  case lex input of
    (actual, rest) : _ ->
      case actual == expected of
        True -> [(actual, rest)]
        False -> []
    _ -> []

lex :: ReadS String
lex = lexSpelling

instance (Ord a) => Ord [a] where
  compare = compareList
  xs < ys = lessBy compareList xs ys
  xs <= ys = lessOrEqualBy compareList xs ys
  xs > ys = greaterBy compareList xs ys
  xs >= ys = greaterOrEqualBy compareList xs ys
  max = maxBy compareList
  min = minBy compareList

instance Ord () where
  compare () () = EQ
  () < () = False
  () <= () = True
  () > () = False
  () >= () = True
  max () () = ()
  min () () = ()

instance (Ord a) => Ord (Maybe a) where
  compare = compareMaybe
  x < y = lessBy compareMaybe x y
  x <= y = lessOrEqualBy compareMaybe x y
  x > y = greaterBy compareMaybe x y
  x >= y = greaterOrEqualBy compareMaybe x y
  max = maxBy compareMaybe
  min = minBy compareMaybe

instance (Ord a, Ord b) => Ord (Either a b) where
  compare = compareEither
  x < y = lessBy compareEither x y
  x <= y = lessOrEqualBy compareEither x y
  x > y = greaterBy compareEither x y
  x >= y = greaterOrEqualBy compareEither x y
  max = maxBy compareEither
  min = minBy compareEither

instance (Ord a) => Ord (Solo a) where
  compare = compareSolo
  left < right = lessBy compareSolo left right
  left <= right = lessOrEqualBy compareSolo left right
  left > right = greaterBy compareSolo left right
  left >= right = greaterOrEqualBy compareSolo left right
  max = maxBy compareSolo
  min = minBy compareSolo

instance (Ord a, Ord b) => Ord (a, b) where
  compare = comparePair
  left < right = lessBy comparePair left right
  left <= right = lessOrEqualBy comparePair left right
  left > right = greaterBy comparePair left right
  left >= right = greaterOrEqualBy comparePair left right
  max = maxBy comparePair
  min = minBy comparePair

instance (Ord a, Ord b, Ord c) => Ord (a, b, c) where
  compare = compareTriple
  left < right = lessBy compareTriple left right
  left <= right = lessOrEqualBy compareTriple left right
  left > right = greaterBy compareTriple left right
  left >= right = greaterOrEqualBy compareTriple left right
  max = maxBy compareTriple
  min = minBy compareTriple

instance (Ord a, Ord b, Ord c, Ord d) => Ord (a, b, c, d) where
  compare = compareQuadruple
  left < right = lessBy compareQuadruple left right
  left <= right = lessOrEqualBy compareQuadruple left right
  left > right = greaterBy compareQuadruple left right
  left >= right = greaterOrEqualBy compareQuadruple left right
  max = maxBy compareQuadruple
  min = minBy compareQuadruple

instance (Ord a, Ord b, Ord c, Ord d, Ord e) => Ord (a, b, c, d, e) where
  compare = compareQuintuple
  left < right = lessBy compareQuintuple left right
  left <= right = lessOrEqualBy compareQuintuple left right
  left > right = greaterBy compareQuintuple left right
  left >= right = greaterOrEqualBy compareQuintuple left right
  max = maxBy compareQuintuple
  min = minBy compareQuintuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f) => Ord (a, b, c, d, e, f) where
  compare = compareSextuple
  left < right = lessBy compareSextuple left right
  left <= right = lessOrEqualBy compareSextuple left right
  left > right = greaterBy compareSextuple left right
  left >= right = greaterOrEqualBy compareSextuple left right
  max = maxBy compareSextuple
  min = minBy compareSextuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g) => Ord (a, b, c, d, e, f, g) where
  compare = compareSeptuple
  left < right = lessBy compareSeptuple left right
  left <= right = lessOrEqualBy compareSeptuple left right
  left > right = greaterBy compareSeptuple left right
  left >= right = greaterOrEqualBy compareSeptuple left right
  max = maxBy compareSeptuple
  min = minBy compareSeptuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h) => Ord (a, b, c, d, e, f, g, h) where
  compare = compareOctuple
  left < right = lessBy compareOctuple left right
  left <= right = lessOrEqualBy compareOctuple left right
  left > right = greaterBy compareOctuple left right
  left >= right = greaterOrEqualBy compareOctuple left right
  max = maxBy compareOctuple
  min = minBy compareOctuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i) => Ord (a, b, c, d, e, f, g, h, i) where
  compare = compareNonuple
  left < right = lessBy compareNonuple left right
  left <= right = lessOrEqualBy compareNonuple left right
  left > right = greaterBy compareNonuple left right
  left >= right = greaterOrEqualBy compareNonuple left right
  max = maxBy compareNonuple
  min = minBy compareNonuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j) => Ord (a, b, c, d, e, f, g, h, i, j) where
  compare = compareDecuple
  left < right = lessBy compareDecuple left right
  left <= right = lessOrEqualBy compareDecuple left right
  left > right = greaterBy compareDecuple left right
  left >= right = greaterOrEqualBy compareDecuple left right
  max = maxBy compareDecuple
  min = minBy compareDecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k) => Ord (a, b, c, d, e, f, g, h, i, j, k) where
  compare = compareUndecuple
  left < right = lessBy compareUndecuple left right
  left <= right = lessOrEqualBy compareUndecuple left right
  left > right = greaterBy compareUndecuple left right
  left >= right = greaterOrEqualBy compareUndecuple left right
  max = maxBy compareUndecuple
  min = minBy compareUndecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l) => Ord (a, b, c, d, e, f, g, h, i, j, k, l) where
  compare = compareDuodecuple
  left < right = lessBy compareDuodecuple left right
  left <= right = lessOrEqualBy compareDuodecuple left right
  left > right = greaterBy compareDuodecuple left right
  left >= right = greaterOrEqualBy compareDuodecuple left right
  max = maxBy compareDuodecuple
  min = minBy compareDuodecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  compare = compareTredecuple
  left < right = lessBy compareTredecuple left right
  left <= right = lessOrEqualBy compareTredecuple left right
  left > right = greaterBy compareTredecuple left right
  left >= right = greaterOrEqualBy compareTredecuple left right
  max = maxBy compareTredecuple
  min = minBy compareTredecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  compare = compareQuattuordecuple
  left < right = lessBy compareQuattuordecuple left right
  left <= right = lessOrEqualBy compareQuattuordecuple left right
  left > right = greaterBy compareQuattuordecuple left right
  left >= right = greaterOrEqualBy compareQuattuordecuple left right
  max = maxBy compareQuattuordecuple
  min = minBy compareQuattuordecuple

instance (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n, Ord o) => Ord (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  compare = compareQuindecuple
  left < right = lessBy compareQuindecuple left right
  left <= right = lessOrEqualBy compareQuindecuple left right
  left > right = greaterBy compareQuindecuple left right
  left >= right = greaterOrEqualBy compareQuindecuple left right
  max = maxBy compareQuindecuple
  min = minBy compareQuindecuple

compareList :: (Ord a) => [a] -> [a] -> Ordering
compareList [] [] = EQ
compareList [] (_ : _) = LT
compareList (_ : _) [] = GT
compareList (x : xs) (y : ys) =
  case compare x y of
    LT -> LT
    EQ -> compareList xs ys
    GT -> GT

compareMaybe :: (Ord a) => Maybe a -> Maybe a -> Ordering
compareMaybe Nothing Nothing = EQ
compareMaybe Nothing (Just _) = LT
compareMaybe (Just _) Nothing = GT
compareMaybe (Just x) (Just y) = compare x y

compareEither :: (Ord a, Ord b) => Either a b -> Either a b -> Ordering
compareEither (Left x) (Left y) = compare x y
compareEither (Left _) (Right _) = LT
compareEither (Right _) (Left _) = GT
compareEither (Right x) (Right y) = compare x y

compareSolo :: (Ord a) => Solo a -> Solo a -> Ordering
compareSolo (MkSolo left) (MkSolo right) = compare left right

comparePair :: (Ord a, Ord b) => (a, b) -> (a, b) -> Ordering
comparePair (leftA, leftB) (rightA, rightB) =
  case compare leftA rightA of
    EQ -> compare leftB rightB
    result -> result

compareTriple :: (Ord a, Ord b, Ord c) => (a, b, c) -> (a, b, c) -> Ordering
compareTriple (leftA, leftB, leftC) (rightA, rightB, rightC) =
  case compare leftA rightA of
    EQ ->
      case compare leftB rightB of
        EQ -> compare leftC rightC
        result -> result
    result -> result

infixr 9 `thenCompare`

-- | Use the second comparison only when the first one is 'EQ'.
thenCompare :: Ordering -> Ordering -> Ordering
thenCompare EQ next = next
thenCompare result _ = result

compareQuadruple :: (Ord a, Ord b, Ord c, Ord d) => (a, b, c, d) -> (a, b, c, d) -> Ordering
compareQuadruple (leftA, leftB, leftC, leftD) (rightA, rightB, rightC, rightD) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD

compareQuintuple :: (Ord a, Ord b, Ord c, Ord d, Ord e) => (a, b, c, d, e) -> (a, b, c, d, e) -> Ordering
compareQuintuple (leftA, leftB, leftC, leftD, leftE) (rightA, rightB, rightC, rightD, rightE) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE

compareSextuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f) => (a, b, c, d, e, f) -> (a, b, c, d, e, f) -> Ordering
compareSextuple (leftA, leftB, leftC, leftD, leftE, leftF) (rightA, rightB, rightC, rightD, rightE, rightF) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF

compareSeptuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g) => (a, b, c, d, e, f, g) -> (a, b, c, d, e, f, g) -> Ordering
compareSeptuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG) (rightA, rightB, rightC, rightD, rightE, rightF, rightG) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG

compareOctuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h) => (a, b, c, d, e, f, g, h) -> (a, b, c, d, e, f, g, h) -> Ordering
compareOctuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH

compareNonuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i) => (a, b, c, d, e, f, g, h, i) -> (a, b, c, d, e, f, g, h, i) -> Ordering
compareNonuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI

compareDecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j) => (a, b, c, d, e, f, g, h, i, j) -> (a, b, c, d, e, f, g, h, i, j) -> Ordering
compareDecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ

compareUndecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k) => (a, b, c, d, e, f, g, h, i, j, k) -> (a, b, c, d, e, f, g, h, i, j, k) -> Ordering
compareUndecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK

compareDuodecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l) => (a, b, c, d, e, f, g, h, i, j, k, l) -> (a, b, c, d, e, f, g, h, i, j, k, l) -> Ordering
compareDuodecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL

compareTredecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m) => (a, b, c, d, e, f, g, h, i, j, k, l, m) -> (a, b, c, d, e, f, g, h, i, j, k, l, m) -> Ordering
compareTredecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL
    `thenCompare` compare leftM rightM

compareQuattuordecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n) => (a, b, c, d, e, f, g, h, i, j, k, l, m, n) -> (a, b, c, d, e, f, g, h, i, j, k, l, m, n) -> Ordering
compareQuattuordecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM, leftN) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM, rightN) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL
    `thenCompare` compare leftM rightM
    `thenCompare` compare leftN rightN

compareQuindecuple :: (Ord a, Ord b, Ord c, Ord d, Ord e, Ord f, Ord g, Ord h, Ord i, Ord j, Ord k, Ord l, Ord m, Ord n, Ord o) => (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) -> (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) -> Ordering
compareQuindecuple (leftA, leftB, leftC, leftD, leftE, leftF, leftG, leftH, leftI, leftJ, leftK, leftL, leftM, leftN, leftO) (rightA, rightB, rightC, rightD, rightE, rightF, rightG, rightH, rightI, rightJ, rightK, rightL, rightM, rightN, rightO) =
  compare leftA rightA
    `thenCompare` compare leftB rightB
    `thenCompare` compare leftC rightC
    `thenCompare` compare leftD rightD
    `thenCompare` compare leftE rightE
    `thenCompare` compare leftF rightF
    `thenCompare` compare leftG rightG
    `thenCompare` compare leftH rightH
    `thenCompare` compare leftI rightI
    `thenCompare` compare leftJ rightJ
    `thenCompare` compare leftK rightK
    `thenCompare` compare leftL rightL
    `thenCompare` compare leftM rightM
    `thenCompare` compare leftN rightN
    `thenCompare` compare leftO rightO

lessBy :: (a -> a -> Ordering) -> a -> a -> Bool
lessBy cmp x y =
  case cmp x y of
    LT -> True
    _ -> False

lessOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
lessOrEqualBy cmp x y =
  case cmp x y of
    GT -> False
    _ -> True

greaterBy :: (a -> a -> Ordering) -> a -> a -> Bool
greaterBy cmp x y =
  case cmp x y of
    GT -> True
    _ -> False

greaterOrEqualBy :: (a -> a -> Ordering) -> a -> a -> Bool
greaterOrEqualBy cmp x y =
  case cmp x y of
    LT -> False
    _ -> True

maxBy :: (a -> a -> Ordering) -> a -> a -> a
maxBy cmp x y =
  case cmp x y of
    GT -> x
    _ -> y

minBy :: (a -> a -> Ordering) -> a -> a -> a
minBy cmp x y =
  case cmp x y of
    GT -> y
    _ -> x

instance (Show a) => Show (Ratio a) where
  showsPrec precedence value =
    showParen
      (precedence > 7)
      (showsPrec 8 (numerator value) . showString " % " . showsPrec 8 (denominator value))

instance Show Char where
  showsPrec _ char = showChar '\'' . showLitChar char . showChar '\''
  showList chars = showChar '"' . showLitString chars . showChar '"'

instance (Show a) => Show [a] where
  showsPrec _ = showList

instance Show SrcLoc where
  showsPrec precedence location =
    showParen
      (precedence >= 11)
      ( showString "SrcLoc {srcLocPackage = "
          . shows (srcLocPackage location)
          . showString ", srcLocModule = "
          . shows (srcLocModule location)
          . showString ", srcLocFile = "
          . shows (srcLocFile location)
          . showString ", srcLocStartLine = "
          . shows (srcLocStartLine location)
          . showString ", srcLocStartCol = "
          . shows (srcLocStartCol location)
          . showString ", srcLocEndLine = "
          . shows (srcLocEndLine location)
          . showString ", srcLocEndCol = "
          . shows (srcLocEndCol location)
          . showChar '}'
      )

instance Show CallStack where
  showsPrec _ stack = shows (getCallStack stack)

instance (Show a, Show b) => Show (Either a b) where
  showsPrec precedence (Left value) =
    showParen (precedence > 10) (showString "Left " . showsPrec 11 value)
  showsPrec precedence (Right value) =
    showParen (precedence > 10) (showString "Right " . showsPrec 11 value)

instance (Show a) => Show (Solo a) where
  showsPrec precedence (MkSolo value) =
    showParen (precedence > 10) (showString "MkSolo " . showsPrec 11 value)

instance Show (Proxy s) where
  showsPrec _ _ = showString "Proxy"

instance (Show a, Show b) => Show (a, b) where
  showsPrec _ (first, second) =
    showChar '(' . shows first . showChar ',' . shows second . showChar ')'

instance (Show a, Show b, Show c) => Show (a, b, c) where
  showsPrec _ (first, second, third) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ')'

instance (Show a, Show b, Show c, Show d) => Show (a, b, c, d) where
  showsPrec _ (first, second, third, fourth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e) => Show (a, b, c, d, e) where
  showsPrec _ (first, second, third, fourth, fifth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f) => Show (a, b, c, d, e, f) where
  showsPrec _ (first, second, third, fourth, fifth, sixth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ','
      . shows sixth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g) => Show (a, b, c, d, e, f, g) where
  showsPrec _ (first, second, third, fourth, fifth, sixth, seventh) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ','
      . shows sixth
      . showChar ','
      . shows seventh
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h) => Show (a, b, c, d, e, f, g, h) where
  showsPrec _ (first, second, third, fourth, fifth, sixth, seventh, eighth) =
    showChar '('
      . shows first
      . showChar ','
      . shows second
      . showChar ','
      . shows third
      . showChar ','
      . shows fourth
      . showChar ','
      . shows fifth
      . showChar ','
      . shows sixth
      . showChar ','
      . shows seventh
      . showChar ','
      . shows eighth
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i) => Show (a, b, c, d, e, f, g, h, i) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j) => Show (a, b, c, d, e, f, g, h, i, j) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k) => Show (a, b, c, d, e, f, g, h, i, j, k) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l) => Show (a, b, c, d, e, f, g, h, i, j, k, l) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ','
      . shows x13
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ','
      . shows x13
      . showChar ','
      . shows x14
      . showChar ')'

instance (Show a, Show b, Show c, Show d, Show e, Show f, Show g, Show h, Show i, Show j, Show k, Show l, Show m, Show n, Show o) => Show (a, b, c, d, e, f, g, h, i, j, k, l, m, n, o) where
  showsPrec _ (x1, x2, x3, x4, x5, x6, x7, x8, x9, x10, x11, x12, x13, x14, x15) =
    showChar '('
      . shows x1
      . showChar ','
      . shows x2
      . showChar ','
      . shows x3
      . showChar ','
      . shows x4
      . showChar ','
      . shows x5
      . showChar ','
      . shows x6
      . showChar ','
      . shows x7
      . showChar ','
      . shows x8
      . showChar ','
      . shows x9
      . showChar ','
      . shows x10
      . showChar ','
      . shows x11
      . showChar ','
      . shows x12
      . showChar ','
      . shows x13
      . showChar ','
      . shows x14
      . showChar ','
      . shows x15
      . showChar ')'

putChar :: Char -> IO ()
putChar character = putStr [character]

putStr :: String -> IO ()
putStr = hPutStr stdout

putStrLn :: String -> IO ()
putStrLn characters = do
  putStr characters
  putChar '\n'

print :: (Show a) => a -> IO ()
print value = putStrLn (show value)

getChar :: IO Char
getChar = hGetChar stdin

getLine :: IO String
getLine = hGetLine stdin

getContents :: IO String
getContents = hGetContents stdin

interact :: (String -> String) -> IO ()
interact function = do
  input <- getContents
  putStr (function input)

readFile :: FilePath -> IO String
readFile path = openFile path ReadMode >>= hGetContents

writeFile :: FilePath -> String -> IO ()
writeFile path text = withFile path WriteMode (`hPutStr` text)

appendFile :: FilePath -> String -> IO ()
appendFile path text = withFile path AppendMode (`hPutStr` text)

readIO :: (Read a) => String -> IO a
readIO text = return (read text)

readLn :: (Read a) => IO a
readLn = getLine >>= readIO

instance Functor List where
  fmap = fmapList

instance Functor Maybe where
  fmap f mx =
    case mx of
      Nothing -> Nothing
      Just x -> Just (f x)

instance Functor (Either e) where
  fmap f mx =
    case mx of
      Left e -> Left e
      Right x -> Right (f x)

instance Functor ((,) a) where
  fmap f (first, second) = (first, f second)

instance Functor ((,,) a b) where
  fmap f (first, second, third) = (first, second, f third)

instance Functor ((,,,) a b c) where
  fmap f (first, second, third, fourth) = (first, second, third, f fourth)

instance Functor Solo where
  fmap f (MkSolo value) = MkSolo (f value)

instance Applicative Solo where
  pure = MkSolo
  MkSolo f <*> MkSolo value = MkSolo (f value)

instance Monad Solo where
  MkSolo value >>= next = next value

instance Traversable Solo where
  traverse f (MkSolo value) = fmap MkSolo (f value)

instance Applicative Proxy where
  pure _ = Proxy
  _ <*> _ = Proxy

instance Monad Proxy where
  _ >>= _ = Proxy

instance Traversable Proxy where
  traverse _ _ = pure Proxy

instance (Monoid a) => Applicative ((,) a) where
  pure value = (mempty, value)
  (leftLog, function) <*> (rightLog, value) = (leftLog <> rightLog, function value)

instance (Monoid a) => Monad ((,) a) where
  (leftLog, value) >>= next =
    case next value of
      (rightLog, result) -> (leftLog <> rightLog, result)

instance (Monoid a, Monoid b) => Applicative ((,,) a b) where
  pure value = (mempty, mempty, value)
  (leftA, leftB, function) <*> (rightA, rightB, value) = (leftA <> rightA, leftB <> rightB, function value)

instance (Monoid a, Monoid b) => Monad ((,,) a b) where
  (leftA, leftB, value) >>= next =
    case next value of
      (rightA, rightB, result) -> (leftA <> rightA, leftB <> rightB, result)

instance (Monoid a, Monoid b, Monoid c) => Applicative ((,,,) a b c) where
  pure value = (mempty, mempty, mempty, value)
  (leftA, leftB, leftC, function) <*> (rightA, rightB, rightC, value) =
    (leftA <> rightA, leftB <> rightB, leftC <> rightC, function value)

instance (Monoid a, Monoid b, Monoid c) => Monad ((,,,) a b c) where
  (leftA, leftB, leftC, value) >>= next =
    case next value of
      (rightA, rightB, rightC, result) -> (leftA <> rightA, leftB <> rightB, leftC <> rightC, result)

instance Traversable ((,) a) where
  traverse f (first, second) = fmap (first,) (f second)

instance Traversable List where
  traverse = listTraverse

-- | The traversal of a list. The loop is local and the traversal is
-- INLINE, so a call with a known applicative functor gets its own copy of
-- the loop, and the methods of the functor are known in it.
listTraverse :: (Applicative f) => (a -> f b) -> [a] -> f [b]
listTraverse f values = loop values
  where
    loop [] = pure []
    loop (value : rest) = fmap (:) (f value) <*> loop rest
{-# INLINE [1] listTraverse #-}

-- The state traversal preserves all effects before it returns the lazy fold.
listTraverseST :: (a -> ST s b) -> [a] -> ST s [b]
listTraverseST = listFoldTraverseST (:) []
{-# INLINE [0] listTraverseST #-}

listFoldTraverseST :: (b -> c -> c) -> c -> (a -> ST s b) -> [a] -> ST s c
listFoldTraverseST combine initial action values = ST (loop values)
  where
    loop [] state = (# state, initial #)
    loop (value : rest) state =
      case action value of
        ST step -> case step state of
          (# next, item #) -> case loop rest next of
            (# final, items #) -> (# final, combine item items #)
{-# INLINE listFoldTraverseST #-}

{-# RULES
"listTraverse/ST" [~1] forall (action :: a -> ST s b) values.
  listTraverse action values =
    listTraverseST action values
"foldr/listTraverseST" forall combine initial (action :: a -> ST s b) values.
  fmap (foldr combine initial) (listTraverseST action values) =
    listFoldTraverseST combine initial action values
  #-}

instance Traversable Dual where
  traverse f (Dual value) = fmap Dual (f value)

instance Traversable Sum where
  traverse f (Sum value) = fmap Sum (f value)

instance Traversable Product where
  traverse f (Product value) = fmap Product (f value)

instance Traversable Maybe where
  traverse _ Nothing = pure Nothing
  traverse f (Just value) = fmap Just (f value)

instance Traversable (Either e) where
  traverse _ (Left value) = pure (Left value)
  traverse f (Right value) = fmap Right (f value)

instance Functor ((->) r) where
  fmap f g x = f (g x)

instance Applicative ((->) r) where
  pure x _ = x
  (f <*> g) x = f x (g x)

instance Monad ((->) r) where
  return x _ = x
  (f >>= k) x = k (f x) x
  (_ >> g) x = g x

instance Applicative List where
  pure x = [x]

  fs <*> xs = applyList fs xs

instance Applicative Maybe where
  pure = Just

  mf <*> mx =
    case mf of
      Nothing -> Nothing
      Just f ->
        case mx of
          Nothing -> Nothing
          Just x -> Just (f x)

instance Applicative (Either e) where
  pure = Right

  mf <*> mx =
    case mf of
      Left e -> Left e
      Right f ->
        case mx of
          Left e -> Left e
          Right x -> Right (f x)

(=<<) :: (Monad m) => (a -> m b) -> m a -> m b
f =<< mx = mx >>= f

infixr 1 =<<

instance Monad List where
  xs >>= k = bindList xs k

  xs >> ys = thenList xs ys
  return x = [x]

instance GHC.Base.Alternative List where
  empty = []
  (<|>) = (++)

instance GHC.Base.Alternative Maybe where
  empty = Nothing
  Nothing <|> value = value
  value <|> _ = value

-- | Match GHC: 'empty' throws a user error and '<|>' catches only an 'IOError'.
instance GHC.Base.Alternative IO where
  empty = ioError (userError "mzero")
  first <|> second = first `catchException` \(_ :: IOError) -> second

instance GHC.Base.MonadPlus IO

instance GHC.Base.MonadPlus List

instance GHC.Base.MonadPlus Maybe

-- | Match GHC: 'fail' throws an 'IOError' that 'isUserError' accepts.
instance MonadFail IO where
  fail message = ioError (userError message)

instance MonadFail List where
  fail _ = []

instance MonadFail Maybe where
  fail _ = Nothing

instance Monad Maybe where
  mx >>= k = bindMaybe mx k

  mx >> my =
    case mx of
      Nothing -> Nothing
      Just _ -> my
  return = Just

instance Monad (Either e) where
  mx >>= k =
    case mx of
      Left e -> Left e
      Right x -> k x

  mx >> my =
    case mx of
      Left e -> Left e
      Right _ -> my
  return = Right

-- The MonadFix instances are the same as in GHC base, except IO. They are
-- here, beside the Monad instances, and not in Control.Monad.Fix: a module
-- with a recursive do block does not always import Control.Monad.Fix.

instance MonadFix Maybe where
  mfix f = let a = f (unJust a) in a
    where
      unJust (Just x) = x
      unJust Nothing = errorWithoutStackTrace "mfix Maybe: Nothing"

instance MonadFix Solo where
  mfix f = let a = f (unSolo a) in a
    where
      unSolo (MkSolo x) = x

instance MonadFix List where
  mfix f = case fixList (f . head) of
    [] -> []
    (x : _) -> x : mfix (tail . f)
    where
      fixList g = let x = g x in x

instance MonadFix ((->) r) where
  mfix f r = let a = f a r in a

instance MonadFix (Either e) where
  mfix f = let a = f (unRight a) in a
    where
      unRight (Right x) = x
      unRight (Left _) = errorWithoutStackTrace "mfix Either: Left"

-- GHC reads the result through an MVar and throws 'FixIOException' when the
-- function reads its argument too early. Here, a reference holds the result,
-- and an early read throws the same exception.
instance MonadFix IO where
  mfix k = do
    ref <- newIORef (throw FixIOException)
    ans <- unsafeDupableInterleaveIO (readIORef ref)
    result <- k ans
    writeIORef ref result
    return result

fmapList :: (a -> b) -> [a] -> [b]
fmapList _ [] = []
fmapList f (x : xs) = f x : fmapList f xs

applyList :: [a -> b] -> [a] -> [b]
applyList [] _ = []
applyList (f : fs) xs = fmapList f xs ++ applyList fs xs

bindList :: [a] -> (a -> [b]) -> [b]
bindList [] _ = []
bindList (x : xs) k = k x ++ bindList xs k

bindMaybe :: Maybe a -> (a -> Maybe b) -> Maybe b
bindMaybe Nothing _ = Nothing
bindMaybe (Just x) k = k x

thenList :: [a] -> [b] -> [b]
thenList [] _ = []
thenList (_ : xs) ys = ys ++ thenList xs ys

curry :: ((a, b) -> c) -> a -> b -> c
curry function left right = function (left, right)

-- | As in GHC, 'uncurry' does not force the pair before the function needs
-- one of its fields.
uncurry :: (a -> b -> c) -> (a, b) -> c
uncurry function pair = function (fst pair) (snd pair)

splitAt :: Int -> [a] -> ([a], [a])
splitAt count values = (take count values, drop count values)

lines :: String -> [String]
lines [] = []
lines text =
  case break (== '\n') text of
    (line, rest) ->
      line
        : ( case rest of
              [] -> []
              (_ : remaining) -> lines remaining
          )

unlines :: [String] -> String
unlines = concatMap (++ "\n")

words :: String -> [String]
words text =
  case dropWhile isSpaceChar text of
    [] -> []
    trimmed ->
      case break isSpaceChar trimmed of
        (word, rest) -> word : words rest

isSpaceChar :: Char -> Bool
isSpaceChar character =
  character
    == ' '
    || character
    == '\t'
    || character
    == '\n'
    || character
    == '\r'
    || character
    == '\f'
    || character
    == '\v'
    || character
    == '\160'

unwords :: [String] -> String
unwords [] = []
unwords [word] = word
unwords (word : rest) = word ++ (' ' : unwords rest)

-- The recursion is in a local function, so that the rule for 'iterate'
-- does not rewrite the definition itself.
iterate :: (a -> a) -> a -> [a]
iterate next = go
  where
    go value = value : go (next value)

-- | 'iterate' written as a producer for 'GHC.Base.build'.
iterateFB :: (a -> b -> b) -> (a -> a) -> a -> b
iterateFB c next = go
  where
    go value = value `c` go (next value)
{-# INLINE [1] iterateFB #-}

-- | One cell that is its own tail, as in GHC.
repeat :: a -> [a]
repeat value = values
  where
    values = value : values

-- | 'repeat' written as a producer for 'GHC.Base.build'.
repeatFB :: (a -> b -> b) -> a -> b
repeatFB c value = values
  where
    values = value `c` values
{-# INLINE [1] repeatFB #-}

{-# RULES
"iterate" [~1] forall f x. iterate f x = GHC.Base.build (\c _n -> iterateFB c f x)
"iterateFB" [1] iterateFB (:) = iterate
"iterate/build" [1] forall f x. GHC.Base.build (\c _n -> iterateFB c f x) = iterate f x
"repeat" [~1] forall x. repeat x = GHC.Base.build (\c _n -> repeatFB c x)
"repeatFB" [1] repeatFB (:) = repeat
"repeat/build" [1] forall x. GHC.Base.build (\c _n -> repeatFB c x) = repeat x
  #-}

cycle :: [a] -> [a]
cycle [] = errorWithoutStackTrace "Prelude.cycle: empty list"
cycle values = values ++ cycle values

scanl :: (b -> a -> b) -> b -> [a] -> [b]
scanl combine initial values =
  initial
    : ( case values of
          [] -> []
          (value : rest) -> scanl combine (combine initial value) rest
      )

scanl1 :: (a -> a -> a) -> [a] -> [a]
scanl1 _ [] = []
scanl1 combine (value : values) = scanl combine value values

scanr :: (a -> b -> b) -> b -> [a] -> [b]
scanr _ initial [] = [initial]
scanr combine initial (value : values) =
  case scanr combine initial values of
    results@(result : _) -> combine value result : results
    [] -> [initial]

scanr1 :: (a -> a -> a) -> [a] -> [a]
scanr1 _ [] = []
scanr1 _ [value] = [value]
scanr1 combine (value : values) =
  case scanr1 combine values of
    results@(result : _) -> combine value result : results
    [] -> [value]

notElem :: (Foldable t, Eq a) => a -> t a -> Bool
notElem value values = not (value `elem` values)

infix 4 `notElem`

or :: (Foldable t) => t Bool -> Bool
or = any id

(!!) :: [a] -> Int -> a
(!!) values index =
  if index < 0
    then errorWithoutStackTrace "Prelude.!!: negative index"
    else indexList values index

indexList :: [a] -> Int -> a
indexList [] _ = errorWithoutStackTrace "Prelude.!!: index too large"
indexList (value : values) index =
  if index == 0
    then value
    else indexList values (index - 1)

infixl 9 !!

zip3 :: [a] -> [b] -> [c] -> [(a, b, c)]
zip3 = zipWith3 tripleOf

tripleOf :: a -> b -> c -> (a, b, c)
tripleOf valueOne valueTwo valueThree = (valueOne, valueTwo, valueThree)

zipWith3 :: (a -> b -> c -> d) -> [a] -> [b] -> [c] -> [d]
zipWith3 combine (valueOne : onesRest) (valueTwo : twosRest) (valueThree : threesRest) =
  combine valueOne valueTwo valueThree : zipWith3 combine onesRest twosRest threesRest
zipWith3 _ _ _ _ = []

unzip3 :: [(a, b, c)] -> ([a], [b], [c])
unzip3 = foldr unzip3Step ([], [], [])

unzip3Step :: (a, b, c) -> ([a], [b], [c]) -> ([a], [b], [c])
unzip3Step (valueOne, valueTwo, valueThree) (ones, twos, threes) =
  (valueOne : ones, valueTwo : twos, valueThree : threes)
