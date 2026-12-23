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
    Floating (pi, exp, log, sqrt, (**), logBase, sin, cos, tan, asin, acos, atan, sinh, cosh, tanh, asinh, acosh, atanh),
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
    Read (readsPrec, readList),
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
import Data.Semigroup.Internal (Monoid (..), Semigroup (..))
import GHC.Enum (Bounded (..), Enum (..))
import GHC.Err (error, errorWithoutStackTrace, undefined)
import GHC.Float (Double, Float, Floating (..), RealFloat (..))
import GHC.IO (FilePath, IO (..))
import GHC.IO.Exception (IOError, ioError, userError)
import GHC.Int (Int (..))
import GHC.Integer (Integer)
import GHC.Internal.Base (Applicative (..), Functor (..), Maybe (..), Monad (..), String, asTypeOf, const, flip, id, map, until, ($), ($!), (++), (.), (<$>), (=<<))
import GHC.Internal.Char (Char (..))
import GHC.Internal.Classes (Eq (..), Ord (..), Ordering (..))
import GHC.Internal.Control.Monad.Fail (MonadFail (..))
import GHC.Internal.Control.Monad.Fix ()
import GHC.Internal.Data.Foldable (Foldable (..), all, and, any, concat, concatMap, mapM_, notElem, or, sequence_)
import GHC.Internal.Data.OldList (lines, unlines, unwords, words)
import GHC.Internal.Data.Proxy ()
import GHC.Internal.Data.Traversable (Traversable (..))
import GHC.Internal.Data.Tuple (curry, fst, snd, uncurry)
import GHC.Internal.Integer (Integer (..))
import GHC.Internal.List (break, cycle, drop, dropWhile, filter, head, init, iterate, last, lookup, repeat, replicate, reverse, scanl, scanl1, scanr, scanr1, span, splitAt, tail, take, takeWhile, unzip, unzip3, zip, zip3, zipWith, zipWith3, (!!))
import GHC.Internal.Num (Num (..), subtract)
import GHC.Internal.Read (Read (..))
import GHC.Internal.Text.Read (lex, read, readParen, reads)
import GHC.Prim (seq)
import GHC.Prim.Read (ReadS)
import GHC.Real
  ( Fractional (..),
    Integral (..),
    Rational,
    Real (..),
    RealFrac (..),
    even,
    fromIntegral,
    gcd,
    lcm,
    odd,
    realToFrac,
    (^),
    (^^),
  )
import GHC.Show (Show (..), ShowS, showChar, showParen, showString, shows)
import GHC.Types (type (~))
import GHC.Word (Word (..))
import System.IO (appendFile, getChar, getContents, getLine, interact, print, putChar, putStr, putStrLn, readFile, readIO, readLn, writeFile)
