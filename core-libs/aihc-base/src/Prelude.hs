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
import GHC.IO.Handle.Text (hGetChar, hGetContents, hGetLine, hPutStr)
import GHC.IO.IOMode (IOMode (..))
import GHC.IO.StdHandles (openFile, stdin, stdout, withFile)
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

-- | Write one character to standard output.
putChar :: Char -> IO ()
putChar character = putStr [character]

-- | Write a string to standard output.
-- It does not add a newline.
putStr :: String -> IO ()
putStr = hPutStr stdout

-- | Write a string to standard output, then write a newline.
putStrLn :: String -> IO ()
putStrLn characters = do
  putStr characters
  putChar '\n'

-- | Write the 'show' text of a value to standard output, then write a newline.
print :: (Show a) => a -> IO ()
print value = putStrLn (show value)

-- | Read one character from standard input.
-- It fails with an IO error at the end of the input.
getChar :: IO Char
getChar = hGetChar stdin

-- | Read one line from standard input.
-- The result does not include the newline.
-- It fails with an IO error at the end of the input.
getLine :: IO String
getLine = hGetLine stdin

-- | Read all of standard input as a string.
-- The string is lazy, so the program reads the input when it needs it.
getContents :: IO String
getContents = hGetContents stdin

-- | Give all of standard input to a function and write the result to standard output.
-- The input is lazy.
interact :: (String -> String) -> IO ()
interact function = do
  input <- getContents
  putStr (function input)

-- | Read the contents of a file as a string.
-- It fails with an IO error if the file cannot be opened.
readFile :: FilePath -> IO String
readFile path = openFile path ReadMode >>= hGetContents

-- | Write a string to a file.
-- This replaces the old contents of the file.
-- It makes the file if the file does not exist.
writeFile :: FilePath -> String -> IO ()
writeFile path text = withFile path WriteMode (`hPutStr` text)

-- | Write a string at the end of a file.
-- It makes the file if the file does not exist.
appendFile :: FilePath -> String -> IO ()
appendFile path text = withFile path AppendMode (`hPutStr` text)

-- | Parse a value from a string with 'read'.
-- If the string does not parse, the program fails with an error when it uses the value.
readIO :: (Read a) => String -> IO a
readIO text = return (read text)

-- | Read one line from standard input and parse a value from it.
readLn :: (Read a) => IO a
readLn = getLine >>= readIO
