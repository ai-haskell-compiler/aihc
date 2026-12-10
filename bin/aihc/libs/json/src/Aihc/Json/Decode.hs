{-# LANGUAGE OverloadedStrings #-}

-- | Decoders from a JSON 'Value' to Haskell data.
--
-- A decoder is a plain function, not a type class instance. Each error has
-- the path of the value that caused it, for example
-- @$.modules[2].expected: expected a string, found a number@.
--
-- An object decoder can reject unknown keys with 'object'. Thus a key with
-- a typing error, such as @expcted@, gives an error and is not ignored. Use
-- 'objectWithExtraKeys' for a format that other tools write.
module Aihc.Json.Decode
  ( -- * Decoders
    Decoder,
    DecodeError (..),
    PathSegment (..),
    decodeValue,
    renderDecodeError,
    failDecode,

    -- * Scalars
    text,
    bool,
    integer,
    int,
    boundedIntegral,
    double,
    number,
    value,
    textChoice,

    -- * Arrays
    list,
    nullable,

    -- * Objects
    Fields,
    object,
    objectWithExtraKeys,
    field,
    optionalField,
    fieldOr,
    fieldsFail,
    members,
  )
where

import Aihc.Json.Value (Number, Value (..), numberToDouble, numberToInteger, valueKind)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | One step in the path to a value.
data PathSegment
  = KeySegment !Text
  | IndexSegment !Int
  deriving (Eq, Show)

-- | A decode error: the path from the root and a message.
data DecodeError = DecodeError
  { decodeErrorPath :: [PathSegment],
    decodeErrorMessage :: Text
  }
  deriving (Eq, Show)

-- | Show an error as @path: message@. The root is @$@.
renderDecodeError :: DecodeError -> Text
renderDecodeError err = renderPath (decodeErrorPath err) <> ": " <> decodeErrorMessage err

renderPath :: [PathSegment] -> Text
renderPath = ("$" <>) . T.concat . map segment
  where
    segment (KeySegment key)
      | not (T.null key) && T.all plain key = "." <> key
      | otherwise = "[" <> T.pack (show key) <> "]"
    segment (IndexSegment index) = "[" <> T.pack (show index) <> "]"
    plain c = c == '_' || c == '-' || ('a' <= c && c <= 'z') || ('A' <= c && c <= 'Z') || ('0' <= c && c <= '9')

-- | A decoder result. The decoder knows the reversed path to its value.
newtype Decoder a = Decoder {runDecoder :: [PathSegment] -> Either DecodeError a}

instance Functor Decoder where
  fmap f (Decoder run) = Decoder (fmap f . run)

instance Applicative Decoder where
  pure x = Decoder (const (Right x))
  Decoder runF <*> Decoder runX = Decoder (\path -> runF path <*> runX path)

instance Monad Decoder where
  Decoder run >>= next = Decoder (\path -> run path >>= \x -> runDecoder (next x) path)

instance MonadFail Decoder where
  fail = failDecode . T.pack

-- | Run a decoder on a value.
decodeValue :: (Value -> Decoder a) -> Value -> Either DecodeError a
decodeValue decoder input = runDecoder (decoder input) []

-- | Fail with a message at the path of the current value.
failDecode :: Text -> Decoder a
failDecode message = Decoder (\path -> Left (DecodeError (reverse path) message))

at :: PathSegment -> Decoder a -> Decoder a
at segment (Decoder run) = Decoder (\path -> run (segment : path))

expected :: Text -> Value -> Decoder a
expected what found = failDecode ("expected " <> what <> ", found " <> valueKind found)

-- | Decode a string.
text :: Value -> Decoder Text
text (String s) = pure s
text other = expected "a string" other

-- | Decode a boolean.
bool :: Value -> Decoder Bool
bool (Bool b) = pure b
bool other = expected "a boolean" other

-- | Decode a number.
number :: Value -> Decoder Number
number (Number n) = pure n
number other = expected "a number" other

-- | Decode an integer. A number with a fraction gives an error.
integer :: Value -> Decoder Integer
integer input = do
  n <- number input
  maybe (failDecode "expected an integer, found a number with a fraction or a very large exponent") pure (numberToInteger n)

-- | Decode an 'Int'. A number out of the range of 'Int' gives an error.
int :: Value -> Decoder Int
int = boundedIntegral

-- | Decode an integer of a bounded type, for example 'Data.Word.Word64'.
-- A number out of the range of the type gives an error.
boundedIntegral :: forall a. (Integral a, Bounded a) => Value -> Decoder a
boundedIntegral input = do
  n <- integer input
  if n < toInteger (minBound :: a) || n > toInteger (maxBound :: a)
    then failDecode ("the integer " <> T.pack (show n) <> " is out of range")
    else pure (fromInteger n)

-- | Decode a number as the nearest 'Double'.
double :: Value -> Decoder Double
double input = numberToDouble <$> number input

-- | Return the value with no change.
value :: Value -> Decoder Value
value = pure

-- | Decode a string that must be one of the given names.
textChoice :: [(Text, a)] -> Value -> Decoder a
textChoice choices input = do
  name <- text input
  case lookup name choices of
    Just result -> pure result
    Nothing ->
      failDecode
        ( "unknown value "
            <> T.pack (show name)
            <> ", expected one of: "
            <> T.intercalate ", " (map fst choices)
        )

-- | Decode an array with the same decoder for each item.
list :: (Value -> Decoder a) -> Value -> Decoder [a]
list decoder (Array items) = sequenceA [at (IndexSegment index) (decoder item) | (index, item) <- zip [0 ..] items]
list _ other = expected "an array" other

-- | Decode @null@ as 'Nothing'. Decode other values with the decoder.
nullable :: (Value -> Decoder a) -> Value -> Decoder (Maybe a)
nullable _ Null = pure Nothing
nullable decoder input = Just <$> decoder input

-- | Decode an object as a list of keys and values, in source order.
members :: (Value -> Decoder a) -> Value -> Decoder [(Text, a)]
members decoder (Object items) = traverse (\(key, item) -> (,) key <$> at (KeySegment key) (decoder item)) items
members _ other = expected "an object" other

-- | A decoder for the fields of one object. It records each key that it
-- asks for. Thus 'object' can find the keys that no decoder asked for.
newtype Fields a = Fields
  { runFields :: [PathSegment] -> [(Text, Value)] -> Set Text -> Either DecodeError (a, Set Text)
  }

instance Functor Fields where
  fmap f (Fields run) = Fields (\path items asked -> fmap (\(x, asked') -> (f x, asked')) (run path items asked))

instance Applicative Fields where
  pure x = Fields (\_ _ asked -> Right (x, asked))
  Fields runF <*> Fields runX = Fields $ \path items asked -> do
    (f, asked') <- runF path items asked
    (x, asked'') <- runX path items asked'
    Right (f x, asked'')

instance Monad Fields where
  Fields run >>= next = Fields $ \path items asked -> do
    (x, asked') <- run path items asked
    runFields (next x) path items asked'

instance MonadFail Fields where
  fail = fieldsFail . T.pack

-- | Fail with a message at the path of the object.
fieldsFail :: Text -> Fields a
fieldsFail message = Fields (\path _ _ -> Left (DecodeError (reverse path) message))

lookupField :: Text -> (Maybe Value -> Decoder a) -> Fields a
lookupField key decoder = Fields $ \path items asked ->
  (\x -> (x, Set.insert key asked)) <$> runDecoder (decoder (lookup key items)) (KeySegment key : path)

-- | Decode a required key.
field :: Text -> (Value -> Decoder a) -> Fields a
field key decoder = lookupField key $ \found -> case found of
  Just item -> decoder item
  Nothing -> Decoder (\path -> Left (DecodeError (reverse (drop 1 path)) ("the key " <> T.pack (show key) <> " is missing")))

-- | Decode an optional key. An absent key and @null@ give 'Nothing'.
optionalField :: Text -> (Value -> Decoder a) -> Fields (Maybe a)
optionalField key decoder = lookupField key $ \found -> case found of
  Just item -> nullable decoder item
  Nothing -> pure Nothing

-- | Decode an optional key with a default. An absent key and @null@ give
-- the default.
fieldOr :: Text -> a -> (Value -> Decoder a) -> Fields a
fieldOr key fallback decoder = fromMaybe fallback <$> optionalField key decoder

-- | Decode an object. A key that no field decoder asked for gives an error.
object :: Fields a -> Value -> Decoder a
object = objectWith False

-- | Decode an object, and ignore the keys that no field decoder asked for.
objectWithExtraKeys :: Fields a -> Value -> Decoder a
objectWithExtraKeys = objectWith True

objectWith :: Bool -> Fields a -> Value -> Decoder a
objectWith allowExtra fields (Object items) = Decoder $ \path -> do
  (result, asked) <- runFields fields path items Set.empty
  case [key | (key, _) <- items, not (key `Set.member` asked)] of
    unknown : _
      | not allowExtra ->
          Left
            ( DecodeError
                (reverse path)
                ( "unknown key "
                    <> T.pack (show unknown)
                    <> ", the known keys are: "
                    <> T.intercalate ", " (Set.toAscList asked)
                )
            )
    _ -> Right result
objectWith _ _ other = expected "an object" other
