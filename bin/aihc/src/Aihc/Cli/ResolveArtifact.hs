{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedTuples #-}

-- | The file @resolve.cbor@: what a module exports.
--
-- Most of the names of a module occur many times in its exports: as the key
-- of a term, as the name of its entity, and in the list of a type. Almost
-- all the entities also have the same package and module. Thus the file has
-- each distinct text one time and each distinct origin one time, and all
-- other items are numbers.
--
-- The exports are one CBOR array with these items:
--
-- 1. The distinct texts in ascending order, as one text string.
-- 2. The length in bytes of each text.
-- 3. The origins. Each origin has three numbers: the text of the package
--    identity, the text of the module, and the namespace.
-- 4. The tables of 'ExportTables', in the order of its fields. Each table is
--    an array of numbers. The first number is the number of entries, and the
--    entries are in the order of the keys.
--
-- The reader makes the full value at once. Each text is a slice of the bytes
-- of the file.
module Aihc.Cli.ResolveArtifact
  ( ResolveArtifact (..),
    decodeResolveArtifact,
    encodeResolveArtifact,
    encodeResolveArtifactParts,
  )
where

import Aihc.Cbor.Buffer (appendAtMost, byteBufferSize, newByteBufferOf, putArray, putText, putTexts, takeByteBuffer)
import Aihc.Parser.Syntax (FixityAssoc (..))
import Aihc.Resolve (Entity (..), ExportTables (..), Exports, GlobalName (..), LocalId (..), OperatorFixity (..), PackageId (..), ResolutionNamespace (..), exportsFromTables, exportsTables)
import Control.Monad.ST (runST)
import Data.Array.Byte (ByteArray (..), MutableByteArray (..))
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Map.Internal qualified as MapInternal
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Primitive.Array (Array, arrayFromListN, indexArray, sizeofArray)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Internal qualified as TI
import Data.Text.Internal.Validate (isValidUtf8ByteArray)
import Data.Text.Unsafe (lengthWord8)
import GHC.Exts (ByteArray#, Int (I#), Int#, MutableByteArray#, State#, Word (W#), indexWord8Array#, int2Word#, isTrue#, sizeofByteArray#, word8ToWord#, wordToWord8#, writeWord8Array#, (+#), (<#), (>=#))
import GHC.ST (ST (ST))

-- | What the store keeps of one module after name resolution: what the
-- module exports, as the modules that import it see it.
data ResolveArtifact = ResolveArtifact
  { resolveArtifactModuleName :: !Text,
    resolveArtifactExports :: !Exports
  }
  deriving (Eq)

-- * Write

encodeResolveArtifact :: ResolveArtifact -> BS.ByteString
encodeResolveArtifact = fst . encodeResolveArtifactParts

-- | The artifact bytes together with the bytes of the exports inside them,
-- so that the writer can take the exports digest from bytes it encodes
-- anyway.
encodeResolveArtifactParts :: ResolveArtifact -> (BS.ByteString, BS.ByteString)
encodeResolveArtifactParts artifact = (bytes, BS.drop headerSize bytes)
  where
    (bytes, headerSize) = encodeParts (resolveArtifactModuleName artifact) (exportsTables (resolveArtifactExports artifact))

artifactKind :: Text
artifactKind = "aihc-resolve"

-- | The package identity, the module, and the namespace of an entity.
type Origin = (Text, Text, Int)

-- | The bytes of the artifact, and the number of bytes before the exports.
encodeParts :: Text -> ExportTables -> (BS.ByteString, Int)
encodeParts moduleName tables = runST (writeParts moduleName tables)

writeParts :: Text -> ExportTables -> ST s (BS.ByteString, Int)
writeParts moduleName tables = do
  -- Most artifacts have less than one thousand bytes.
  buffer <- newByteBufferOf (1024 + numberSpace)
  putArray buffer 3
  putText buffer artifactKind
  putText buffer moduleName
  headerSize <- byteBufferSize buffer
  putArray buffer 12
  putTexts buffer texts
  appendAtMost buffer numberSpace (runPut numbers)
  bytes <- takeByteBuffer buffer
  pure (bytes, headerSize)
  where
    -- A number has at most nine bytes.
    numberSpace = 9 * numberCount
    numberCount =
      -- The start of each array, and the number of the entries of a table.
      32
        + Set.size textSet
        + 3 * Set.size origins
        + 3 * (Map.size (exportTableTerms tables) + Map.size (exportTableTypes tables))
        + sum (map memberCount memberTables)
        + 3 * (Map.size (exportTableFixities tables) + Map.size (exportTableTypeFixities tables))
        + 4 * Map.size (exportTableMethodClasses tables)
    numbers =
      putArrayOf (Set.size textSet)
        <> putEach (putNumber . lengthWord8) texts
        <> putArrayOf (3 * Set.size origins)
        <> putEach (\(package, modu, namespace) -> putTextNumber package <> putTextNumber modu <> putNumber namespace) (Set.toAscList origins)
        <> putNamed (exportTableTerms tables)
        <> putNamed (exportTableTypes tables)
        <> putEach putMembers memberTables
        <> putFixities (exportTableFixities tables)
        <> putFixities (exportTableTypeFixities tables)
        <> putTable (4 * Map.size classes) (\method resolvedClass -> putEntity method <> putEntity resolvedClass) classes
    classes = exportTableMethodClasses tables
    putTextNumber text = putNumber (numberIn textSet text)
    putMembers entries =
      putTable (memberCount entries) (\name names -> putTextNumber name <> putNumber (length names) <> putEach putTextNumber names) entries
    memberCount = Map.foldl' (\size names -> size + 2 + length names) 0
    putFixities entries =
      putTable (3 * Map.size entries) (\name (OperatorFixity association precedence) -> putTextNumber name <> putNumber (fixityTag association) <> putSigned precedence) entries
    putEntity entity = case entity of
      EntitySyntax -> putNumber 0 <> putNumber 0
      EntityLocal (LocalId unique) -> putNumber 1 <> putSigned unique
      EntityGlobal global -> putNumber (originNumber global) <> putTextNumber (globalNameText global)
    -- The texts and the keys have the same order, thus one walk gives the
    -- numbers of all the keys. The entities of a module almost always come
    -- one after the other, thus the walk keeps the last origin.
    putNamed :: Map Text Entity -> Put s
    putNamed entries =
      putArrayOf (3 * Map.size entries + 1)
        <> putNumber (Map.size entries)
        <> Put (\memory target state -> case walkNamed memory entries (NamedPlace 0 texts Nothing) target state of (# state', target', _ #) -> (# state', target' #))
    walkNamed :: MutableByteArray# s -> Map Text Entity -> NamedPlace -> Int# -> State# s -> (# State# s, Int#, NamedPlace #)
    walkNamed _ MapInternal.Tip place target state = (# state, target, place #)
    walkNamed memory (MapInternal.Bin _ name entity smaller larger) place target state =
      case walkNamed memory smaller place target state of
        (# state1, target1, NamedPlace first candidates previous #) -> case findText name first candidates of
          FoundText key others -> case entity of
            -- Most of the entities have the name of the key.
            EntityGlobal global
              | globalNameText global == name ->
                  let !found = case previous of
                        Just (LastOrigin other _) | sameOrigin other global -> previous
                        _ -> Just (LastOrigin global (originNumber global))
                      !position = maybe 0 (\(LastOrigin _ number) -> number) found
                      !(Put write) = putNumber key <> putNumber position <> putNumber key
                   in case write memory target1 state1 of
                        (# state2, target2 #) -> walkNamed memory larger (NamedPlace (key + 1) others found) target2 state2
            _ ->
              let !(Put write) = putNumber key <> putEntity entity
               in case write memory target1 state1 of
                    (# state2, target2 #) -> walkNamed memory larger (NamedPlace (key + 1) others previous) target2 state2
    memberTables = [exportTableConstructors tables, exportTableRecordFields tables, exportTableMethods tables, exportTableAssociatedTypes tables]
    classEntities = concat [[method, resolvedClass] | (method, resolvedClass) <- Map.toList (exportTableMethodClasses tables)]
    originNumber global = 2 + numberIn origins (entityOrigin global)
    origins = case foldl' addOrigin (foldl' addOrigin (foldl' addOrigin (Origins Set.empty Nothing) (exportTableTerms tables)) (exportTableTypes tables)) classEntities of
      Origins found _ -> found
    addOrigin known@(Origins found previous) entity = case entity of
      EntityGlobal global
        | maybe False (sameOrigin global) previous -> known
        | otherwise -> Origins (addNew found (entityOrigin global)) (Just global)
      _ -> known
    texts = Set.toAscList textSet
    -- Most of the texts are keys of the terms and of the types.
    textSet =
      foldl' (\found (package, modu, _) -> addNew (addNew found package) modu) memberTexts origins
    memberTexts = foldl' (Map.foldlWithKey' (\found name names -> foldl' addNew (addNew found name) names)) fixityTexts memberTables
    fixityTexts = foldl' (Map.foldlWithKey' (\found name _ -> addNew found name)) classTexts [exportTableFixities tables, exportTableTypeFixities tables]
    classTexts = foldl' addEntity entityTexts classEntities
    entityTexts = foldl' (Map.foldlWithKey' addNamed) (Set.union (Map.keysSet (exportTableTerms tables)) (Map.keysSet (exportTableTypes tables))) [exportTableTerms tables, exportTableTypes tables]
    addNamed found name entity = case entity of
      EntityGlobal global | globalNameText global /= name -> addNew found (globalNameText global)
      _ -> found
    addEntity found entity = case entity of
      EntityGlobal global -> addNew found (globalNameText global)
      _ -> found
    -- Most of the values are in the set.
    addNew :: (Ord value) => Set.Set value -> value -> Set.Set value
    addNew found value
      | Set.member value found = found
      | otherwise = Set.insert value found

-- | An entity, and the number of its origin.
data LastOrigin = LastOrigin !GlobalName !Int

-- | The place of the walk of 'putNamed': the number of the next text, the
-- texts from this number, and the last origin.
data NamedPlace = NamedPlace !Int ![Text] !(Maybe LastOrigin)

-- | The number of a text, and the texts after it.
data FoundText = FoundText !Int ![Text]

-- | Find a text in a list. The number is the number of the first text.
findText :: Text -> Int -> [Text] -> FoundText
findText name = go
  where
    go !number (candidate : others)
      | candidate == name = FoundText number others
      | otherwise = go (number + 1) others
    go _ [] = error "encodeResolveArtifact: a name has no text"

-- | An action that writes at a place, and that gives the place after the
-- last byte. It makes no heap object for a number, because an artifact has
-- a number for almost each byte.
newtype Put s = Put (MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #))

instance Semigroup (Put s) where
  Put first <> Put second = Put $ \memory target state -> case first memory target state of
    (# state', target' #) -> second memory target' state'
  {-# INLINE (<>) #-}

runPut :: Put s -> MutableByteArray s -> Int -> ST s Int
runPut (Put write) (MutableByteArray memory) (I# target) = ST $ \state -> case write memory target state of
  (# state', target' #) -> (# state', I# target' #)

-- | Write a number that is not negative.
putNumber :: Int -> Put s
putNumber = putItem 0
{-# INLINE putNumber #-}

putArrayOf :: Int -> Put s
putArrayOf = putItem 0x80
{-# INLINE putArrayOf #-}

-- | Write the start of an item in the shortest form. The first argument is
-- the major type, in the highest bits of a byte.
putItem :: Int -> Int -> Put s
putItem major value = Put (\memory target state -> writeItem major value memory target state)
{-# INLINE putItem #-}

writeItem :: Int -> Int -> MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)
writeItem !major !value memory target state
  | word < 24 = (# writeByte memory target (major + value) state, target +# 1# #)
  | word <= 0xFF = sized 24 1
  | word <= 0xFFFF = sized 25 2
  | word <= 0xFFFFFFFF = sized 26 4
  | otherwise = sized 27 8
  where
    word = fromIntegral value :: Word
    sized form count = writeBytes count value memory (target +# 1#) (writeByte memory target (major + form) state)

-- | Write the given number of the lowest bytes of a number, the most
-- significant byte first.
writeBytes :: Int -> Int -> MutableByteArray# s -> Int# -> State# s -> (# State# s, Int# #)
writeBytes !count !value memory target state
  | count <= 0 = (# state, target #)
  | otherwise = writeBytes (count - 1) value memory (target +# 1#) (writeByte memory target (value `shiftR` (8 * (count - 1))) state)

-- | Write the lowest eight bits of a number.
writeByte :: MutableByteArray# s -> Int# -> Int -> State# s -> State# s
writeByte memory target (I# value) = writeWord8Array# memory target (wordToWord8# (int2Word# value))
{-# INLINE writeByte #-}

-- | Write a signed number. The least significant bit is the sign.
putSigned :: Int -> Put s
putSigned value = putNumber ((value `shiftL` 1) `xor` (value `shiftR` 63))

putEach :: (value -> Put s) -> [value] -> Put s
putEach put values = Put (go values)
  where
    go [] _ target state = (# state, target #)
    go (value : rest) memory target state = case put value of
      Put write -> case write memory target state of
        (# state', target' #) -> go rest memory target' state'
{-# INLINE putEach #-}

-- | Write the size of a table, the number of its entries, and the entries.
putTable :: Int -> (key -> value -> Put s) -> Map key value -> Put s
putTable size put entries = putArrayOf (size + 1) <> putNumber (Map.size entries) <> Put (go entries)
  where
    go MapInternal.Tip _ target state = (# state, target #)
    go (MapInternal.Bin _ key value smaller larger) memory target state = case go smaller memory target state of
      (# state1, target1 #) -> case put key value of
        Put write -> case write memory target1 state1 of
          (# state2, target2 #) -> go larger memory target2 state2
{-# INLINE putTable #-}

-- | The origins of some entities, and the last entity.
data Origins = Origins !(Set.Set Origin) !(Maybe GlobalName)

-- | Whether two entities have the same 'entityOrigin'.
sameOrigin :: GlobalName -> GlobalName -> Bool
sameOrigin left right =
  globalNameModule left == globalNameModule right
    && globalNameNamespace left == globalNameNamespace right
    && globalNamePackage left == globalNamePackage right

-- | The position of a member of a set.
numberIn :: (Ord key) => Set.Set key -> key -> Int
numberIn members key = Set.findIndex key members

entityOrigin :: GlobalName -> Origin
entityOrigin global = (packageIdText (globalNamePackage global), globalNameModule global, namespaceTag (globalNameNamespace global))

namespaceTag :: ResolutionNamespace -> Int
namespaceTag namespace = case namespace of
  ResolutionNamespaceTerm -> 0
  ResolutionNamespaceType -> 1
  ResolutionNamespaceModule -> 2

fixityTag :: FixityAssoc -> Int
fixityTag association = case association of
  Infix -> 0
  InfixL -> 1
  InfixR -> 2

-- * Read

decodeResolveArtifact :: BS.ByteString -> Either String ResolveArtifact
decodeResolveArtifact bytes =
  case SBS.toShort bytes of
    SBS.ShortByteString (ByteArray array) -> case getArtifact of
      Reader reader -> case reader array 0# of
        (# position, artifact #)
          | isTrue# (position <# 0#) -> Left "invalid resolve artifact"
          | I# position /= BS.length bytes -> Left "invalid trailing data"
          | otherwise -> Right artifact

getArtifact :: Reader ResolveArtifact
getArtifact = do
  getHeader 4 3
  kind <- getText
  require (kind == artifactKind)
  name <- getText
  ResolveArtifact name <$> getExports

getExports :: Reader Exports
getExports = do
  getHeader 4 12
  blob <- getText
  textCount <- getItem 4
  texts <- arrayFromListN textCount <$> getTexts blob 0 textCount
  originSize <- getItem 4
  require (originSize `rem` 3 == 0)
  let originCount = originSize `quot` 3
      text = arrayEntry texts
  origins <- arrayFromListN originCount <$> getMany originCount (getOrigin text)
  let entity = getEntity text origins
      named = getTable $ do
        name <- text
        Pair name <$> entity
      members = getTable $ do
        name <- text
        count <- getNumber
        Pair name <$> getMany count text
      fixities = getTable $ do
        name <- text
        association <- getFixityAssoc
        Pair name . OperatorFixity association <$> getSigned
  terms <- named
  types <- named
  constructors <- members
  recordFields <- members
  methods <- members
  associatedTypes <- members
  termFixities <- fixities
  typeFixities <- fixities
  methodClasses <- getTable (Pair <$> entity <*> entity)
  pure (exportsFromTables (ExportTables terms types constructors recordFields methods associatedTypes termFixities typeFixities methodClasses))

-- | The texts, as slices of the text that holds all of them.
getTexts :: Text -> Int -> Int -> Reader [Text]
getTexts blob@(TI.Text array start size) = go
  where
    go offset remaining
      | remaining <= 0 = [] <$ require (offset == size)
      | otherwise = do
          length' <- getNumber
          require (length' <= size - offset && characterStart blob offset)
          let !text = TI.text array (start + offset) length'
          rest <- go (offset + length') (remaining - 1)
          pure (text : rest)

-- | Whether a character of the text starts at the offset, or the text ends
-- there.
characterStart :: Text -> Int -> Bool
characterStart (TI.Text (ByteArray array) (I# start) size) offset@(I# distance) =
  offset == size || W# (word8ToWord# (indexWord8Array# array (start +# distance))) .&. 0xC0 /= 0x80

-- | The package identity, the module, and the namespace of an entity.
data EntityOrigin = EntityOrigin !PackageId !Text !ResolutionNamespace

getOrigin :: Reader Text -> Reader EntityOrigin
getOrigin text = do
  package <- text
  modu <- text
  tag <- getNumber
  case tag of
    0 -> pure (EntityOrigin (PackageId package) modu ResolutionNamespaceTerm)
    1 -> pure (EntityOrigin (PackageId package) modu ResolutionNamespaceType)
    2 -> pure (EntityOrigin (PackageId package) modu ResolutionNamespaceModule)
    _ -> invalid

getEntity :: Reader Text -> Array EntityOrigin -> Reader Entity
getEntity text origins = do
  tag <- getNumber
  case tag of
    0 -> EntitySyntax <$ getNumber
    1 -> EntityLocal . LocalId <$> getSigned
    _
      | tag - 2 < sizeofArray origins -> do
          name <- text
          case indexArray origins (tag - 2) of
            EntityOrigin package modu namespace -> pure (EntityGlobal (GlobalName name package modu namespace))
      | otherwise -> invalid

getFixityAssoc :: Reader FixityAssoc
getFixityAssoc = do
  tag <- getNumber
  case tag of
    0 -> pure Infix
    1 -> pure InfixL
    2 -> pure InfixR
    _ -> invalid

data Pair key value = Pair !key !value

-- | A table as a map. The writer puts the entries in the order of the keys,
-- and the number of the entries is known. Thus the reader makes the nodes of
-- a balanced map directly, without a comparison of keys.
getTable :: Reader (Pair key value) -> Reader (Map key value)
getTable entry = do
  _ <- getItem 4
  count <- getNumber
  go count
  where
    go count
      | count <= 0 = pure MapInternal.Tip
      | otherwise = do
          let left = (count - 1) `quot` 2
          smaller <- go left
          Pair key value <- entry
          larger <- go (count - 1 - left)
          pure (MapInternal.Bin count key value smaller larger)

-- | The entry of a table that a number refers to.
arrayEntry :: Array value -> Reader value
arrayEntry entries = do
  number <- getNumber
  if number < sizeofArray entries then pure (indexArray entries number) else invalid

-- | A reader of the bytes of a file. It gives the position after the item,
-- and the item in weak head normal form. After bytes that are not valid, the
-- position is negative and nothing uses the item.
newtype Reader value = Reader (ByteArray# -> Int# -> (# Int#, value #))

instance Functor Reader where
  fmap f reader = reader >>= \value -> pure (f value)
  {-# INLINE fmap #-}

instance Applicative Reader where
  pure value = Reader (\_ position -> let !result = value in (# position, result #))
  {-# INLINE pure #-}
  readFunction <*> readArgument = readFunction >>= \function -> readArgument >>= \argument -> pure (function argument)
  {-# INLINE (<*>) #-}

instance Monad Reader where
  Reader reader >>= continue = Reader $ \array position -> case reader array position of
    (# next, value #)
      | isTrue# (next <# 0#) -> (# next, noValue #)
      | otherwise -> case continue value of
          Reader rest -> rest array next
  {-# INLINE (>>=) #-}

noValue :: value
noValue = error "invalid resolve artifact"
{-# NOINLINE noValue #-}

invalid :: Reader value
invalid = Reader (\_ _ -> (# -1#, noValue #))

require :: Bool -> Reader ()
require condition = if condition then pure () else invalid
{-# INLINE require #-}

getMany :: Int -> Reader value -> Reader [value]
getMany count reader
  | count <= 0 = pure []
  | otherwise = do
      value <- reader
      rest <- getMany (count - 1) reader
      pure (value : rest)

-- | The first item of a CBOR value with the given major type.
getItem :: Int -> Reader Int
getItem major = Reader $ \array position -> case readItem major array position of
  (# next, item #) -> (# next, I# item #)
{-# INLINE getItem #-}

-- | The position after the item, and the item. The two results are not heap
-- objects, because an artifact has a number for almost each byte.
readItem :: Int -> ByteArray# -> Int# -> (# Int#, Int# #)
readItem major array position
  | isTrue# (position >=# size) || initial `shiftR` 5 /= major = (# -1#, 0# #)
  | info < 24 = let !(I# item) = info in (# position +# 1#, item #)
  | info == 24 = more 1# 0 (position +# 1#)
  | info == 25 = more 2# 0 (position +# 1#)
  | info == 26 = more 4# 0 (position +# 1#)
  | info == 27 = more 8# 0 (position +# 1#)
  | otherwise = (# -1#, 0# #)
  where
    size = sizeofByteArray# array
    byteAt offset = fromIntegral (W# (word8ToWord# (indexWord8Array# array offset))) :: Int
    initial = byteAt position
    info = initial .&. 31
    more count total offset
      | isTrue# (count <# 1#) = let !(I# item) = total in if total < 0 then (# -1#, 0# #) else (# offset, item #)
      | isTrue# (offset >=# size) = (# -1#, 0# #)
      | otherwise = let !next = (total `shiftL` 8) .|. byteAt offset in more (count +# -1#) next (offset +# 1#)

getHeader :: Int -> Int -> Reader ()
getHeader major expected = getItem major >>= \found -> require (found == expected)

getNumber :: Reader Int
getNumber = getItem 0
{-# INLINE getNumber #-}

getSigned :: Reader Int
getSigned = (\value -> (value `shiftR` 1) `xor` negate (value .&. 1)) <$> getNumber

-- | A text string, as a slice of the bytes.
getText :: Reader Text
getText = do
  length' <- getItem 3
  Reader $ \array position ->
    let !(I# size) = length'
        !end = position +# size
     in if length' <= I# (sizeofByteArray# array) - I# position && isValidUtf8ByteArray (ByteArray array) (I# position) length'
          then (# end, TI.text (ByteArray array) (I# position) length' #)
          else (# -1#, noValue #)
