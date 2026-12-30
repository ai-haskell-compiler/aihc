{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}

-- | Names and sorts for System FC.
module Aihc.Fc.Name
  ( Sort (..),
    NameClass (..),
    nameClass,
    Origin (..),
    Name (Name, nameText, nameSort, nameOrigin),
    isTopName,
    isLocalName,
    lexicalNameKey,
    Vis (..),
    Home,
    derivedLocalText,
    derivedTopName,
    constructorWrapperName,
    isConstructorWrapperName,
  )
where

import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Types (Unique (..))
import Control.DeepSeq (NFData (..))
import Data.Bits (shiftL, shiftR, xor, (.|.))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array (pattern ByteArray)
import Data.Text.Array qualified as TA
import Data.Text.Internal qualified as TI
import Data.Word (Word64)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import GHC.Generics (Generic)
import GHC.Read (expectP, readField)
import Numeric (showHex)
import Text.Read (Lexeme (..), Read (..), parens, prec, reset)

-- | The sort of one name in the single namespace.
data Sort
  = SortTypeConstructor
  | SortDataConstructor
  | SortValue
  | SortTypeVariable
  | SortAxiom
  | SortSynonym
  deriving stock (Eq, Ord, Enum, Show, Read, Generic)
  deriving anyclass (NFData)

-- | Equality class for a name. A free @t@ name may match a synonym.
data NameClass
  = NameClassType
  | NameClassValue
  | NameClassAxiom
  | NameClassTypeVar
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

nameClass :: Sort -> NameClass
nameClass sort =
  case sort of
    SortTypeConstructor -> NameClassType
    SortSynonym -> NameClassType
    SortValue -> NameClassValue
    SortDataConstructor -> NameClassValue
    SortAxiom -> NameClassAxiom
    SortTypeVariable -> NameClassTypeVar

-- | Where a name is bound.
-- The texts are unpacked: a comparison of two names then reads the bytes
-- of each text without a load of a separate text object.
data Origin
  = OriginLocal !Unique
  | OriginTop {-# UNPACK #-} !PackageId {-# UNPACK #-} !Text
  deriving stock (Eq, Ord, Show, Read, Generic)

-- A unique is an 'Int' and a package identifier is a strict 'Text', so
-- weak head normal form is normal form for both.
instance NFData Origin where
  rnf origin =
    case origin of
      OriginLocal unique -> unique `seq` ()
      OriginTop package name -> package `seq` rnf name

-- | A name. Equality is structural: two names are equal only when their
-- text, sort, and origin all agree, so a type constructor never equals a
-- synonym and a value never equals a data constructor of the same name.
--
-- The constructor also keeps an order key ('nameKey'). The pattern
-- 'Name' computes the key each time it makes a name, so the key always
-- agrees with the other fields.
data Name
  = MkName
      {-# UNPACK #-} !Word64
      {-# UNPACK #-} !Text
      !Sort
      !Origin

-- | A name from its text, sort, and origin. A record update of a name
-- goes through this pattern and thus computes a new key.
pattern Name :: Text -> Sort -> Origin -> Name
pattern Name {nameText, nameSort, nameOrigin} <- MkName _ nameText nameSort nameOrigin
  where
    Name text sort origin = MkName (orderKey text origin) text sort origin

{-# COMPLETE Name #-}

-- | The order key of a name. If the keys of two names are different, the
-- keys alone give the order of the two names. See 'orderKey'.
nameKey :: Name -> Word64
nameKey (MkName key _ _ _) = key
{-# INLINE nameKey #-}

-- | A key that agrees with the order of 'Name': if the key of one name is
-- less than the key of a second name, then the first name is less than
-- the second name. Equal keys give no order, and a full comparison is
-- then necessary.
--
-- A local name has the top bit clear. The next bits keep the order of
-- its unique in 32 bits, and the last 28 bits keep the first four
-- characters of its text (see 'textPrefix').
-- Many local names have the same unique (for example, the desugarer gives
-- unique 0 to type variables), and the text bits then give their order.
-- A unique outside the range of the 32 bits gets the smallest or the
-- largest value, and then the text bits are zero: two different uniques
-- can get this value, so the text bits must not give an order.
--
-- A top-level name has the top bit set and keeps the first nine
-- characters of its text in the other 63 bits (see 'textPrefix').
orderKey :: Text -> Origin -> Word64
orderKey text origin =
  case origin of
    OriginLocal (Unique unique)
      | unique <= negate uniqueBias -> 0
      | unique >= uniqueBias - 1 -> uniqueLimit `shiftL` localTextBits
      | otherwise ->
          (fromIntegral (unique + uniqueBias) `shiftL` localTextBits)
            .|. textPrefix localTextCharacters text
    OriginTop {} -> topBit .|. textPrefix 9 text

-- | The number of text characters in the key of a local name.
localTextCharacters :: Int
localTextCharacters = 4

-- | The number of text bits in the key of a local name.
localTextBits :: Int
localTextBits = 7 * localTextCharacters

-- | The bias that moves a local unique into the range of the unique bits
-- of a key. The uniques that are in the range get the values from 1 to
-- 'uniqueLimit' - 1.
uniqueBias :: Int
uniqueBias = 2147483648

-- | The largest value of the unique bits of a key.
uniqueLimit :: Word64
uniqueLimit = 4294967295

-- | The top bit of a key. Only the key of a top-level name has this bit.
topBit :: Word64
topBit = 9223372036854775808

-- | Whether a key holds the full unique of a local name. Then two names
-- that have this key are both local and have the same unique, and a
-- comparison does not read their origins. A unique outside the range of
-- the key gets the smallest or the largest unique bits, so these two
-- values do not hold a full unique.
isExactLocalKey :: Word64 -> Bool
isExactLocalKey key = key < topBit && uniqueBits /= 0 && uniqueBits /= uniqueLimit
  where
    uniqueBits = key `shiftR` localTextBits
{-# INLINE isExactLocalKey #-}

-- | The first characters of a text, as a big-endian number with seven
-- bits for each character. The first character is in the most significant
-- position. Most names are ASCII text, so seven bits keep the order of
-- their bytes, and a key holds more characters than with eight bits.
--
-- A byte that is not less than 127 gets the value 127, and all the bytes
-- after it get zero. Thus if the numbers of two texts are different, the
-- first different value has a byte below 127 at least on one side, and
-- the bytes before it are the same. A text that has fewer bytes gets zero
-- bytes. Thus the number keeps the byte order of the texts.
textPrefix :: Int -> Text -> Word64
textPrefix count (TI.Text array offset len) = go 0 0
  where
    go :: Int -> Word64 -> Word64
    go index acc
      | index == count = acc
      | index < len =
          let byte = TA.unsafeIndex array (offset + index)
           in if byte < 127
                then go (index + 1) ((acc `shiftL` 7) .|. fromIntegral byte)
                else ((acc `shiftL` 7) .|. 127) `shiftL` (7 * (count - index - 1))
      | otherwise = acc `shiftL` (7 * (count - index))

-- The show and read forms are the forms of a record with the three fields
-- of the pattern. The key is not in these forms.
instance Show Name where
  showsPrec depth name =
    showParen (depth >= 11) $
      showString "Name {nameText = "
        . shows (nameText name)
        . showString ", nameSort = "
        . shows (nameSort name)
        . showString ", nameOrigin = "
        . shows (nameOrigin name)
        . showString "}"

instance Read Name where
  readPrec =
    parens $
      prec 11 $ do
        expectP (Ident "Name")
        expectP (Punc "{")
        text <- readField "nameText" (reset readPrec)
        expectP (Punc ",")
        sort <- readField "nameSort" (reset readPrec)
        expectP (Punc ",")
        origin <- readField "nameOrigin" (reset readPrec)
        expectP (Punc "}")
        pure (Name text sort origin)

-- Each field is strict, and weak head normal form is normal form for each
-- field, so weak head normal form is normal form for a name.
instance NFData Name where
  rnf name = name `seq` ()

-- Different keys give different names. Then compare origins before text.
-- Different local uniques need no text comparison.
instance Eq Name where
  {-# INLINE (==) #-}
  left == right = nameKey left == nameKey right && (sameObject left right || sameName left right)

-- | Whether two names are the same heap object. A map lookup often finds
-- the name object that the program uses for the lookup, so this test
-- skips the comparison of the fields of most equal names.
sameObject :: Name -> Name -> Bool
sameObject left right = isTrue# (reallyUnsafePtrEquality# left right)
{-# INLINE sameObject #-}

-- | The equality of two names that have the same key.
sameName :: Name -> Name -> Bool
sameName (MkName key leftText leftSort leftOrigin) (MkName _ rightText rightSort rightOrigin)
  | isExactLocalKey key = leftSort == rightSort && sameText leftText rightText
  | otherwise =
      sameOrigin leftOrigin rightOrigin
        && leftSort == rightSort
        && sameText leftText rightText
{-# NOINLINE sameName #-}

-- The key gives the order of most pairs of names. Local uniques
-- distinguish most local names without a text comparison. Top-level names
-- keep their lexical order.
instance Ord Name where
  {-# INLINE compare #-}
  compare left right =
    case compare (nameKey left) (nameKey right) of
      EQ
        | sameObject left right -> EQ
        | otherwise -> compareName left right
      order -> order

-- | The order of two names that have the same key.
-- The first stage reads only the texts. Most pairs that are not equal
-- have different texts, so they do not read the sorts and the origins.
-- The key of two local names can hold only a limit of their uniques, and
-- then the uniques come before the texts.
compareName :: Name -> Name -> Ordering
compareName left right
  | key >= topBit || isExactLocalKey key = compareTexts left right
  | otherwise = thenOrder (compare (nameOrigin left) (nameOrigin right)) (compareTexts left right)
  where
    key = nameKey left
{-# NOINLINE compareName #-}

-- | The order of two names by text, and then by 'compareBinding'.
compareTexts :: Name -> Name -> Ordering
compareTexts left right =
  thenOrder (compareText (nameText left) (nameText right)) (compareBinding left right)
{-# INLINE compareTexts #-}

-- | The order of two names that have the same key and the same text, by
-- sort and then by origin. Two local names have the same unique here.
-- Each step is a separate case expression, and not a chain of '<>'.
-- Thus the compiled code makes no closure for the later steps.
compareBinding :: Name -> Name -> Ordering
compareBinding left right =
  thenOrder (compare (nameSort left) (nameSort right)) $
    case nameOrigin left of
      OriginLocal {} -> EQ
      OriginTop (PackageId leftPackage) leftModule ->
        case nameOrigin right of
          OriginLocal {} -> GT
          OriginTop (PackageId rightPackage) rightModule ->
            thenOrder (compareText leftPackage rightPackage) (compareText leftModule rightModule)
{-# NOINLINE compareBinding #-}

-- | The first order if it is not 'EQ', else the second order. The second
-- order is evaluated only when the first order is 'EQ'.
thenOrder :: Ordering -> Ordering -> Ordering
thenOrder first second =
  case first of
    EQ -> second
    order -> order
{-# INLINE thenOrder #-}

-- | Whether two texts share their bytes: the same array, offset and
-- length. Names that come from one interface share the texts of their
-- package and module, so two equal names often need no walk of the bytes.
sharedText :: Text -> Text -> Bool
sharedText (TI.Text (ByteArray left) leftOffset leftLength) (TI.Text (ByteArray right) rightOffset rightLength) =
  isTrue# (reallyUnsafePtrEquality# left right) && leftOffset == rightOffset && leftLength == rightLength
{-# INLINE sharedText #-}

-- | The order of 'Text', without a walk of shared bytes.
compareText :: Text -> Text -> Ordering
compareText left right
  | sharedText left right = EQ
  | otherwise = compare left right
{-# INLINE compareText #-}

-- | The equality of 'Text', without a walk of shared bytes.
sameText :: Text -> Text -> Bool
sameText left right = sharedText left right || left == right
{-# INLINE sameText #-}

-- | The equality of 'Origin', without a walk of shared bytes.
sameOrigin :: Origin -> Origin -> Bool
sameOrigin left right =
  case (left, right) of
    (OriginLocal leftUnique, OriginLocal rightUnique) -> leftUnique == rightUnique
    (OriginTop (PackageId leftPackage) leftModule, OriginTop (PackageId rightPackage) rightModule) ->
      sameText leftPackage rightPackage && sameText leftModule rightModule
    _ -> False

-- | Whether a name is bound at the top level of a module.
isTopName :: Name -> Bool
isTopName name =
  case nameOrigin name of
    OriginTop {} -> True
    OriginLocal {} -> False

-- | Whether a name is bound inside a declaration.
isLocalName :: Name -> Bool
isLocalName = not . isTopName

-- | The lexical order for emitted layouts and ordered transformations.
lexicalNameKey :: Name -> (Text, Sort, Origin)
lexicalNameKey name = (nameText name, nameSort name, nameOrigin name)

-- | Export visibility.
data Vis
  = Pub
  | Private
  deriving stock (Eq, Ord, Show, Read, Generic)
  deriving anyclass (NFData)

-- | The text of a local function that a pass makes from another local
-- function, such as a worker (@$w@) or a specialised copy (@$s@). The new
-- text has only the prefix of the last pass. Thus a worker of the
-- specialised copy of @go@ is @$wgo@, and not @$w$sgo@.
derivedLocalText :: Text -> Text -> Text
derivedLocalText prefix text = prefix <> base text
  where
    base current =
      case [rest | derived <- ["$w", "$s"], Just rest <- [T.stripPrefix derived current], isDerivedBase rest] of
        rest : _ -> base rest
        [] -> current
    -- Some names that the compiler makes also start with @$s@ or @$w@.
    -- Such a name is not the result of an earlier pass.
    isDerivedBase rest =
      not (T.null rest)
        && not (any (`T.isPrefixOf` rest) ["crutinee", "ith_dict"])

-- | The module that a pass makes new top-level values in. A pass that
-- runs on a whole program has no home module: each declaration of the
-- program keeps the module it came from.
type Home = Maybe Origin

-- | The name of a top-level value that a pass makes from another value,
-- such as a worker (@$w@), a specialised copy (@$s@) or a constant. The
-- new value is private to the module that the pass runs in.
--
-- A pass can make a new value from a value that another module declares,
-- because the optimizer interface of that module can give its body to the
-- module that uses it. The new value then belongs to the home module, and
-- not to the module of the original. Two modules that each copy the same
-- imported value must not make the same name, because each one defines
-- its own copy in its own object.
--
-- The text of such a name keeps the origin of the original apart, so that
-- two originals of equal text give two names. A pass that has no home
-- module, or that makes a value from a value of its home module, gets the
-- text as it asks for it.
derivedTopName :: Home -> Name -> Text -> Name
derivedTopName home original text =
  case home of
    Just origin
      | origin /= nameOrigin original ->
          original {nameText = text <> foreignOriginInfix (nameOrigin original), nameOrigin = origin}
    _ -> original {nameText = text}

-- | What the text of a derived name holds to keep the origin of a value
-- of another module apart: a digest of the origin. The digest holds
-- letters and digits only, as the rest of a generated name does.
foreignOriginInfix :: Origin -> Text
foreignOriginInfix origin = "$x" <> T.pack (showHex (digest (originText origin)) "")
  where
    originText (OriginTop package moduleName') = packageIdText package <> ":" <> moduleName'
    originText (OriginLocal (Unique unique)) = T.pack (show unique)
    -- FNV-1a, so that the digest of an origin is the same in every build.
    digest :: Text -> Word64
    digest = T.foldl' step 14695981039346656037
    step hash character = (hash `xor` fromIntegral (fromEnum character)) * 1099511628211

-- | The name of the wrapper function @$W@ of a data constructor. The
-- module that declares the constructor defines the wrapper.
constructorWrapperName :: Name -> Name
constructorWrapperName constructor = Name ("$W" <> nameText constructor) SortValue (nameOrigin constructor)

-- | Whether a name is the wrapper function of a data constructor. A
-- source name cannot start with @$@, so only the desugarer makes it.
isConstructorWrapperName :: Name -> Bool
isConstructorWrapperName name = nameSort name == SortValue && "$W" `T.isPrefixOf` nameText name
