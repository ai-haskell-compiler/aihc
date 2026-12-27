{-# LANGUAGE ViewPatterns #-}

-- | The binary format of System FC programs.
--
-- The compiler writes a System FC program to a @core.fc@ file in this
-- format, and reads it back for a whole-program build. The text format of
-- "Aihc.Fc.Pretty" is for people: @aihc-dev fc-print@ shows a @core.fc@
-- file in it.
--
-- A file holds a header and four sections, as a sequence of CBOR items:
--
-- 1. The texts. Each distinct text is in the file one time.
-- 2. The names. Each distinct name is in the file one time, and refers to
--    its texts by their indices.
-- 3. The types. Each distinct type is in the file one time, after the
--    types that it contains, and refers to them by their indices.
-- 4. The program: its scopes, its imports, and its declarations. An
--    expression or a coercion is a tree that refers to names and types by
--    their indices.
--
-- Thus the decoder makes each distinct name and type one object, and a
-- decoded program is fully evaluated.
module Aihc.Fc.Binary
  ( encodeProgram,
    encodeProgramWithoutLocations,
    decodeProgram,
    readProgramFile,
    writeProgramFile,
    programFileName,
    interfaceFileName,
  )
where

import Aihc.Cbor (getBytes, getInt, getInteger, getText, getWord)
import Aihc.Fc.ByteBuffer
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Types (Unique (..))
import Control.Monad (forM_, unless, (<$!>))
import Data.Array (Array, bounds, listArray, (!))
import Data.Binary.Get qualified as Get
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, ord)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.Ix (inRange)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe, maybeToList)
import Data.MonoidMap qualified as MonoidMap
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.IO.Unsafe (unsafePerformIO)

-- | The text at the start of each file.
formatMagic :: Text
formatMagic = "aihc-system-fc"

-- | The version of the format. Change it when the layout changes.
formatVersion :: Int
formatVersion = 9

-- | The name of the System FC file in the directory of a module.
--
-- The file name has an extension. A module directory can also contain the
-- directory of a submodule, for example @Core@ for @Options.Applicative.Core@.
-- A name without an extension, such as @core@, then clashes with that
-- directory on a file system that ignores case.
programFileName :: FilePath
programFileName = "core.fc"

-- | The file of the optimizer interface of a module, beside its core
-- file. The interface is a program, so the two files have one format.
interfaceFileName :: FilePath
interfaceFileName = "interface.fc"

-- | Write a program to a file in the binary format.
writeProgramFile :: FilePath -> Program -> IO ()
writeProgramFile path program = do
  createDirectoryIfMissing True (takeDirectory path)
  BL.writeFile path (encodeProgram program)

-- | Read a program from a file in the binary format. An error names the
-- file.
readProgramFile :: FilePath -> IO (Either Text Program)
readProgramFile path = do
  bytes <- BS.readFile path
  pure $ case decodeProgram bytes of
    Left message -> Left (T.pack path <> ": " <> message)
    Right program -> Right program

-- * Encoding

-- | A type with each part replaced by its index in the tables.
data TypeKey
  = KeyVar !Int
  | KeyCon !Int
  | KeyApp !Int !Int
  | KeyFun !Int !Int !Int !Int
  | KeyForAll !Int !Int !Int
  | KeyExists !Int !Int !Int
  | KeyEq !Int !Int
  | KeyLit !Int !TyLit
  deriving (Eq, Ord)

-- | The state of one encoder. Each table has a map from an item to its
-- index, and the bytes of its items in the order of the indices. The index
-- of a new item is the size of the map.
data Encoder = Encoder
  { encoderTexts :: !(IORef (Map Text Int)),
    encoderTextItems :: !ByteBuffer,
    encoderNames :: !(IORef (Map Name Int)),
    encoderNameItems :: !ByteBuffer,
    encoderTypes :: !(IORef (Map TypeKey Int)),
    encoderTypeItems :: !ByteBuffer,
    encoderBody :: !ByteBuffer,
    -- | Whether the bytes have the locations of the source.
    encoderLocations :: !Bool
  }

-- | The bytes of a program.
encodeProgram :: Program -> BL.ByteString
encodeProgram = encodeProgramWith True

-- | The bytes of a program without the locations of the source, for a
-- digest. Two programs that differ only in the locations have the same
-- bytes.
encodeProgramWithoutLocations :: Program -> BL.ByteString
encodeProgramWithoutLocations = encodeProgramWith False

-- | An encoder writes to buffers that only this function can see. Thus the
-- result depends only on the arguments.
encodeProgramWith :: Bool -> Program -> BL.ByteString
encodeProgramWith withLocations program = unsafePerformIO $ do
  texts <- newIORef Map.empty
  names <- newIORef Map.empty
  types <- newIORef Map.empty
  textItems <- newByteBuffer
  nameItems <- newByteBuffer
  typeItems <- newByteBuffer
  body <- newByteBuffer
  encodeBody (Encoder texts textItems names nameItems types typeItems body withLocations) program
  header <- newByteBuffer
  putText header formatMagic
  putInt header formatVersion
  let section table items = do
        count <- newByteBuffer
        readIORef table >>= putInt count . Map.size
        (\size bytes -> [size, bytes]) <$> byteBufferBytes count <*> byteBufferBytes items
  start <- byteBufferBytes header
  textSection <- section texts textItems
  nameSection <- section names nameItems
  typeSection <- section types typeItems
  end <- byteBufferBytes body
  pure (BL.fromChunks (start : textSection <> nameSection <> typeSection <> [end]))
{-# NOINLINE encodeProgramWith #-}

encodeBody :: Encoder -> Program -> IO ()
encodeBody encoder program = do
  encodeImports encoder (programImports program)
  encodeList encoder encodeDecl (programDecls program)
  encodeMap encoder encodeLocation (if encoderLocations encoder then programLocations program else Map.empty)

encodeLocation :: Encoder -> SourceLocation -> IO ()
encodeLocation encoder location = do
  textIndex encoder (locationFile location) >>= bodyInt encoder
  bodyInt encoder (locationStartLine location)
  bodyInt encoder (locationStartColumn location)
  bodyInt encoder (locationEndLine location)
  bodyInt encoder (locationEndColumn location)

-- | Write an integer to the body.
bodyInt :: Encoder -> Int -> IO ()
bodyInt encoder = putInt (encoderBody encoder)

-- | Write a tag to the body.
bodyTag :: Encoder -> Word64 -> IO ()
bodyTag encoder = putWord (encoderBody encoder)

encodeList :: Encoder -> (Encoder -> value -> IO ()) -> [value] -> IO ()
encodeList encoder encode values = do
  bodyInt encoder (length values)
  mapM_ (encode encoder) values

textIndex :: Encoder -> Text -> IO Int
textIndex encoder text = do
  known <- readIORef (encoderTexts encoder)
  case Map.lookup text known of
    Just index -> pure index
    Nothing -> do
      let index = Map.size known
      writeIORef (encoderTexts encoder) $! Map.insert text index known
      putText (encoderTextItems encoder) text
      pure index

nameIndex :: Encoder -> Name -> IO Int
nameIndex encoder name = do
  known <- readIORef (encoderNames encoder)
  case Map.lookup name known of
    Just index -> pure index
    Nothing -> do
      let index = Map.size known
          items = encoderNameItems encoder
      writeIORef (encoderNames encoder) $! Map.insert name index known
      text <- textIndex encoder (nameText name)
      putInt items text
      putWord items (sortTag (nameSort name))
      case nameOrigin name of
        OriginLocal (Unique unique) -> putWord items 0 *> putInt items unique
        OriginTop (PackageId package) moduleName -> do
          packageIndex <- textIndex encoder package
          moduleIndex <- textIndex encoder moduleName
          putWord items 1
          putInt items packageIndex
          putInt items moduleIndex
      pure index

-- | The index of a type. The parts of the type get their indices first, so
-- a type is in the table after its parts.
typeIndex :: Encoder -> Type -> IO Int
typeIndex encoder ty = do
  key <-
    case ty of
      TyVar name -> KeyVar <$> nameIndex encoder name
      TyCon name -> KeyCon <$> nameIndex encoder name
      TyApp function argument -> do
        functionIndex <- typeIndex encoder function
        KeyApp functionIndex <$> typeIndex encoder argument
      TyFun r1 r2 argument result -> do
        r1Index <- typeIndex encoder r1
        r2Index <- typeIndex encoder r2
        argumentIndex <- typeIndex encoder argument
        KeyFun r1Index r2Index argumentIndex <$> typeIndex encoder result
      TyForAll binder body -> do
        name <- nameIndex encoder (binderName binder)
        kind <- typeIndex encoder (binderType binder)
        KeyForAll name kind <$> typeIndex encoder body
      TyExists binder body -> do
        name <- nameIndex encoder (binderName binder)
        kind <- typeIndex encoder (binderType binder)
        KeyExists name kind <$> typeIndex encoder body
      TyEq left right -> do
        leftIndex <- typeIndex encoder left
        KeyEq leftIndex <$> typeIndex encoder right
      TyLit kindName literal -> (`KeyLit` literal) <$> nameIndex encoder kindName
  known <- readIORef (encoderTypes encoder)
  case Map.lookup key known of
    Just index -> pure index
    Nothing -> do
      let index = Map.size known
      writeIORef (encoderTypes encoder) $! Map.insert key index known
      encodeTypeKey encoder key
      pure index

encodeTypeKey :: Encoder -> TypeKey -> IO ()
encodeTypeKey encoder key =
  case key of
    KeyVar name -> tag 0 *> int name
    KeyCon name -> tag 1 *> int name
    KeyApp function argument -> tag 2 *> int function *> int argument
    KeyFun r1 r2 argument result -> tag 3 *> int r1 *> int r2 *> int argument *> int result
    KeyForAll name kind body -> tag 4 *> int name *> int kind *> int body
    KeyEq left right -> tag 5 *> int left *> int right
    KeyExists name kind body -> tag 7 *> int name *> int kind *> int body
    KeyLit kindName literal -> do
      tag 6
      int kindName
      case literal of
        TyLitNat value -> tag 0 *> putInteger items value
        TyLitSymbol text -> do
          index <- textIndex encoder text
          tag 1
          int index
        TyLitChar character -> tag 2 *> tag (fromIntegral (ord character))
  where
    items = encoderTypeItems encoder
    tag = putWord items
    int = putInt items

encodeName :: Encoder -> Name -> IO ()
encodeName encoder name = nameIndex encoder name >>= bodyInt encoder

encodeType :: Encoder -> Type -> IO ()
encodeType encoder ty = typeIndex encoder ty >>= bodyInt encoder

encodeBinder :: Encoder -> Binder -> IO ()
encodeBinder encoder binder = do
  encodeName encoder (binderName binder)
  encodeType encoder (binderType binder)
  -- The place in the source is a list of zero or one locations.
  encodeList encoder encodeLocation (if encoderLocations encoder then maybeToList (sourceNoteLocation (binderSource binder)) else [])

encodeImports :: Encoder -> Imports -> IO ()
encodeImports encoder imports = do
  encodeMap encoder encodeType (importHeaders imports)
  encodeMap encoder encodeType (importSynonyms imports)
  encodeMap encoder encodeAxiomDecl (importAxioms imports)
  encodeMap encoder encodeType (importBinders imports)
  encodeMap encoder encodeConRepresentation (importConRepresentations imports)
  encodeMap encoder encodeIntSet (MonoidMap.toMap (importConStrictFields imports))
  encodeMap encoder (`encodeList` encodeName) (importDataCons imports)
  encodeMap encoder (\inner -> encodeInts inner . map fromEnum) (importStrictParameters imports)
  encodeMap encoder bodyInt (importFamilies imports)

-- | A map keyed by names, in the order of its keys. The decoder rebuilds
-- the map from that order.
encodeMap :: Encoder -> (Encoder -> value -> IO ()) -> Map Name value -> IO ()
encodeMap encoder encode values = do
  bodyInt encoder (Map.size values)
  forM_ (Map.toAscList values) $ \(name, value) -> encodeName encoder name *> encode encoder value

encodeInts :: Encoder -> [Int] -> IO ()
encodeInts encoder = encodeList encoder bodyInt

encodeIntSet :: Encoder -> IntSet -> IO ()
encodeIntSet encoder = encodeInts encoder . IntSet.toAscList

encodeDecl :: Encoder -> Decl -> IO ()
encodeDecl encoder decl =
  case decl of
    DeclType declaration -> do
      bodyTag encoder 0
      bodyTag encoder (visTag (typeVis declaration))
      bodyTag encoder (if typeIsFamily declaration then 1 else 0)
      encodeName encoder (typeName declaration)
      encodeList encoder encodeBinder (typeBinders declaration)
      encodeType encoder (typeResult declaration)
      encodeList encoder (\inner -> bodyTag inner . roleTag) (typeRoles declaration)
      encodeList encoder encodeConDecl (typeCons declaration)
    DeclSynonym declaration -> do
      bodyTag encoder 1
      bodyTag encoder (visTag (synVis declaration))
      encodeName encoder (synName declaration)
      encodeList encoder encodeBinder (synBinders declaration)
      encodeType encoder (synResult declaration)
      encodeType encoder (synBody declaration)
    DeclAxiom declaration -> bodyTag encoder 2 *> encodeAxiomDecl encoder declaration
    DeclVal declaration -> do
      bodyTag encoder 3
      bodyTag encoder (visTag (valVis declaration))
      encodeName encoder (valName declaration)
      encodeType encoder (valType declaration)
      encodeExpr encoder (valBody declaration)
      encodeInlineSpec encoder (valInline declaration)
    DeclRule declaration -> do
      bodyTag encoder 4
      textIndex encoder (ruleName declaration) >>= bodyInt encoder
      encodeActivation encoder (ruleActivation declaration)
      encodeList encoder encodeBinder (ruleTypeBinders declaration)
      encodeList encoder encodeBinder (ruleBinders declaration)
      encodeType encoder (ruleType declaration)
      encodeExpr encoder (ruleLhs declaration)
      encodeExpr encoder (ruleRhs declaration)

encodeConDecl :: Encoder -> ConDecl -> IO ()
encodeConDecl encoder declaration = do
  bodyTag encoder (visTag (conVis declaration))
  encodeName encoder (conName declaration)
  encodeType encoder (conType declaration)
  encodeConRepresentation encoder (conRepresentation declaration)
  encodeIntSet encoder (conStrictFields declaration)

encodeAxiomDecl :: Encoder -> AxiomDecl -> IO ()
encodeAxiomDecl encoder declaration = do
  bodyTag encoder (visTag (axiomVis declaration))
  encodeName encoder (axiomName declaration)
  encodeList encoder encodeBinder (axiomBinders declaration)
  bodyTag encoder (roleTag (axiomRole declaration))
  encodeType encoder (axiomLeft declaration)
  encodeType encoder (axiomRight declaration)

encodeConRepresentation :: Encoder -> ConRepresentation -> IO ()
encodeConRepresentation encoder representation =
  case representation of
    HeapConstructor -> bodyTag encoder 0
    UnboxedTupleConstructor -> bodyTag encoder 1
    UnboxedSumConstructor alternative arity -> bodyTag encoder 2 *> bodyInt encoder alternative *> bodyInt encoder arity

encodeActivation :: Encoder -> RuleActivation -> IO ()
encodeActivation encoder activation =
  case activation of
    AlwaysActive -> bodyTag encoder 0
    ActiveAfter phase -> bodyTag encoder 1 *> bodyInt encoder phase
    ActiveBefore phase -> bodyTag encoder 2 *> bodyInt encoder phase
    NeverActive -> bodyTag encoder 3

encodeInlineSpec :: Encoder -> InlineSpec -> IO ()
encodeInlineSpec encoder spec =
  case spec of
    InlineDefault -> bodyTag encoder 0
    InlineAlways activation -> bodyTag encoder 1 *> encodeActivation encoder activation
    InlineWhenUseful activation -> bodyTag encoder 2 *> encodeActivation encoder activation
    InlineNever activation -> bodyTag encoder 3 *> encodeActivation encoder activation

encodeExpr :: Encoder -> Expr -> IO ()
encodeExpr encoder expr =
  case expr of
    ExVar name -> bodyTag encoder 0 *> encodeName encoder name
    ExLit literal ty -> bodyTag encoder 1 *> encodeLiteral encoder literal *> encodeType encoder ty
    ExApp function argument -> bodyTag encoder 2 *> encodeExpr encoder function *> encodeExpr encoder argument
    ExTyApp function argument -> bodyTag encoder 3 *> encodeExpr encoder function *> encodeType encoder argument
    ExLam binder body -> bodyTag encoder 4 *> encodeBinder encoder binder *> encodeExpr encoder body
    ExTyLam binder body -> bodyTag encoder 5 *> encodeBinder encoder binder *> encodeExpr encoder body
    ExLet bind body -> bodyTag encoder 6 *> encodeBind encoder bind *> encodeExpr encoder body
    ExRec binds body -> bodyTag encoder 7 *> encodeList encoder encodeBind binds *> encodeExpr encoder body
    ExAbsurd scrutinee resultType -> bodyTag encoder 13 *> encodeExpr encoder scrutinee *> encodeType encoder resultType
    ExCase scrutinee (Just binder) (NE.toList -> alternatives) -> do
      bodyTag encoder 8
      encodeExpr encoder scrutinee
      encodeBinder encoder binder
      encodeList encoder encodeAlt alternatives
    ExCase scrutinee Nothing (NE.toList -> alternatives) ->
      bodyTag encoder 12 *> encodeExpr encoder scrutinee *> encodeList encoder encodeAlt alternatives
    ExCast body coercion -> bodyTag encoder 9 *> encodeExpr encoder body *> encodeCoercion encoder coercion
    ExCoercion coercion -> bodyTag encoder 10 *> encodeCoercion encoder coercion
    ExPack package witness payload -> bodyTag encoder 14 *> encodeType encoder package *> encodeType encoder witness *> encodeExpr encoder payload
    ExUnpack typeBinder binder package body ->
      bodyTag encoder 15 *> encodeBinder encoder typeBinder *> encodeBinder encoder binder *> encodeExpr encoder package *> encodeExpr encoder body
    ExForeignCall call types arguments -> do
      bodyTag encoder 11
      encodeForeignCall encoder call
      encodeList encoder encodeType types
      encodeList encoder encodeExpr arguments

encodeBind :: Encoder -> Bind -> IO ()
encodeBind encoder bind = encodeBinder encoder (bindBinder bind) *> encodeExpr encoder (bindRhs bind)

encodeAlt :: Encoder -> Alt -> IO ()
encodeAlt encoder alternative = do
  encodeAltCon encoder (altCon alternative)
  encodeList encoder encodeBinder (altTypeBinders alternative)
  encodeList encoder encodeBinder (altBinders alternative)
  encodeExpr encoder (altRhs alternative)

encodeAltCon :: Encoder -> AltCon -> IO ()
encodeAltCon encoder con =
  case con of
    AltData name -> bodyTag encoder 0 *> encodeName encoder name
    AltLit literal -> bodyTag encoder 1 *> encodeLiteral encoder literal
    AltDefault -> bodyTag encoder 2

encodeLiteral :: Encoder -> Literal -> IO ()
encodeLiteral encoder literal =
  case literal of
    LitInt representation value -> bodyTag encoder 0 *> encodeType encoder representation *> putInteger (encoderBody encoder) value
    LitChar representation value -> bodyTag encoder 1 *> encodeType encoder representation *> bodyTag encoder (fromIntegral (ord value))
    LitAddr representation value -> bodyTag encoder 2 *> encodeType encoder representation *> putBytes (encoderBody encoder) value

encodeCoercion :: Encoder -> Coercion -> IO ()
encodeCoercion encoder coercion =
  case coercion of
    CoVar name -> bodyTag encoder 0 *> encodeName encoder name
    CoRefl ty -> bodyTag encoder 1 *> encodeType encoder ty
    CoSym inner -> bodyTag encoder 2 *> encodeCoercion encoder inner
    CoTrans left right -> bodyTag encoder 3 *> encodeCoercion encoder left *> encodeCoercion encoder right
    CoApp left right -> bodyTag encoder 4 *> encodeCoercion encoder left *> encodeCoercion encoder right
    CoFun left right -> bodyTag encoder 5 *> encodeCoercion encoder left *> encodeCoercion encoder right
    CoForAll binder body -> bodyTag encoder 6 *> encodeBinder encoder binder *> encodeCoercion encoder body
    CoNth index inner -> bodyTag encoder 7 *> bodyInt encoder index *> encodeCoercion encoder inner
    CoLeft inner -> bodyTag encoder 10 *> encodeCoercion encoder inner
    CoRight inner -> bodyTag encoder 11 *> encodeCoercion encoder inner
    CoKind inner -> bodyTag encoder 12 *> encodeCoercion encoder inner
    CoTyConApp name arguments -> bodyTag encoder 8 *> encodeName encoder name *> encodeList encoder encodeCoercion arguments
    CoAxiom name types -> bodyTag encoder 9 *> encodeName encoder name *> encodeList encoder encodeType types

encodeForeignCall :: Encoder -> ForeignCall -> IO ()
encodeForeignCall encoder call = do
  encodeName encoder (foreignCallName call)
  encodeConvention encoder (foreignCallConvention call)
  encodeList encoder encodeDependency (foreignCallDependencies call)
  encodeType encoder (foreignCallType call)
  where
    encodeDependency inner dependency =
      case dependency of
        ForeignAxiom name -> bodyTag inner 0 *> encodeName inner name
        ForeignConstructor name -> bodyTag inner 1 *> encodeName inner name

encodeConvention :: Encoder -> CallingConvention -> IO ()
encodeConvention encoder convention =
  case convention of
    Prim -> bodyTag encoder 0
    CCall spec -> do
      bodyTag encoder 1
      textIndex encoder (ccallSymbol spec) >>= bodyInt encoder
      bodyTag encoder (callTargetTag (ccallTarget spec))
      bodyTag encoder (safetyTag (ccallSafety spec))
      encodeInts encoder (map fromEnum (ccallArgumentTypes spec))
      bodyInt encoder (fromEnum (ccallResultType spec))
      bodyTag encoder (effectTag (ccallEffect spec))

-- * Tags of the enumerations

sortTag :: Sort -> Word64
sortTag sort =
  case sort of
    SortTypeConstructor -> 0
    SortDataConstructor -> 1
    SortValue -> 2
    SortTypeVariable -> 3
    SortAxiom -> 4
    SortSynonym -> 5

visTag :: Vis -> Word64
visTag vis =
  case vis of
    Pub -> 0
    Private -> 1

roleTag :: Role -> Word64
roleTag role =
  case role of
    Nominal -> 0
    Representational -> 1
    Phantom -> 2

callTargetTag :: CCallTarget -> Word64
callTargetTag target =
  case target of
    CCallFunction -> 0
    CCallAddress -> 1
    CCallDynamic -> 2
    CCallWrapper -> 3
    CCallFunctionAddress -> 4
    CCallExport -> 5

safetyTag :: ForeignSafety -> Word64
safetyTag safety =
  case safety of
    ForeignUnsafe -> 0
    ForeignSafe -> 1
    ForeignInterruptible -> 2

effectTag :: ForeignEffect -> Word64
effectTag effect =
  case effect of
    ForeignPure -> 0
    ForeignRealWorld -> 1

-- * Decoding

-- | The tables that the program refers to by index.
data Decoded = Decoded
  { decodedTexts :: !(Array Int Text),
    decodedNames :: !(Array Int Name),
    decodedTypes :: !(Array Int Type)
  }

type Decode = Get.Get

-- | The program in the bytes of a @core@ file.
decodeProgram :: BS.ByteString -> Either Text Program
decodeProgram bytes =
  case Get.runGetOrFail getProgram (BL.fromStrict bytes) of
    Left (_, offset, message) -> Left (T.pack ("invalid System FC at byte " <> show offset <> ": " <> message))
    Right (rest, offset, program)
      | BL.null rest -> Right program
      | otherwise -> Left (T.pack ("invalid System FC: unexpected bytes after byte " <> show offset))

getProgram :: Decode Program
getProgram = do
  magic <- getText
  unless (magic == formatMagic) (fail "not a System FC file")
  version <- getInt
  unless (version == formatVersion) (fail ("System FC format version " <> show version <> ", expected " <> show formatVersion))
  texts <- getArray getText
  names <- getArray (getNameEntry texts)
  types <- getTypes texts names
  let tables = Decoded texts names types
  imports <- getImports tables
  decls <- getList (getDecl tables)
  locations <- Map.fromDistinctAscList <$!> getList ((,) <$!> getName tables <*!> getLocation tables)
  pure $! Program imports decls locations

getLocation :: Decoded -> Decode SourceLocation
getLocation tables =
  SourceLocation
    <$!> getTextIndex tables
    <*!> getInt
    <*!> getInt
    <*!> getInt
    <*!> getInt

-- | A list. Each element is evaluated before the next one is read.
getList :: Decode value -> Decode [value]
getList getValue = do
  count <- getCount
  let go remaining accumulated
        | remaining <= 0 = pure $! reverse accumulated
        | otherwise = do
            !value <- getValue
            go (remaining - 1 :: Int) (value : accumulated)
  go count []

getCount :: Decode Int
getCount = do
  count <- getInt
  unless (count >= 0) (fail "negative count")
  pure count

getArray :: Decode value -> Decode (Array Int value)
getArray getValue = do
  values <- getList getValue
  pure $! listArray (0, length values - 1) values

-- | An index into a table, and the entry that it names.
getEntry :: String -> Array Int value -> Decode value
getEntry what table = do
  index <- getInt
  unless (inRange (bounds table) index) (fail ("unknown " <> what <> " " <> show index))
  pure $! table ! index

getTextIndex :: Decoded -> Decode Text
getTextIndex tables = getEntry "text" (decodedTexts tables)

getNameEntry :: Array Int Text -> Decode Name
getNameEntry texts = do
  text <- getEntry "text" texts
  sort <- getSort
  originTag <- getWord
  origin <-
    case originTag of
      0 -> OriginLocal . Unique <$!> getInt
      1 -> do
        package <- getEntry "text" texts
        moduleName <- getEntry "text" texts
        pure $! OriginTop (PackageId package) moduleName
      _ -> fail "unknown name origin"
  pure $! Name text sort origin

-- | The type table. A type refers only to the types before it, so each
-- entry is built from entries that are already built.
getTypes :: Array Int Text -> Array Int Name -> Decode (Array Int Type)
getTypes texts names = do
  count <- getCount
  let go index built
        | index >= count = pure built
        | otherwise = do
            !ty <- getTypeEntry built
            go (index + 1) (IntMap.insert index ty built)
  built <- go 0 IntMap.empty
  pure $! listArray (0, count - 1) (IntMap.elems built)
  where
    getTypeEntry built = do
      let child = do
            index <- getInt
            case IntMap.lookup index built of
              Just ty -> pure ty
              Nothing -> fail ("type " <> show index <> " before its definition")
          name = getEntry "name" names
      tag <- getWord
      case tag of
        0 -> TyVar <$!> name
        1 -> TyCon <$!> name
        2 -> TyApp <$!> child <*!> child
        3 -> TyFun <$!> child <*!> child <*!> child <*!> child
        4 -> do
          binder <- Binder <$!> name <*!> child
          TyForAll binder <$!> child
        5 -> TyEq <$!> child <*!> child
        7 -> do
          binder <- Binder <$!> name <*!> child
          TyExists binder <$!> child
        6 -> do
          kindName <- name
          literalTag <- getWord
          literal <-
            case literalTag of
              0 -> TyLitNat <$!> getInteger
              1 -> TyLitSymbol <$!> getEntry "text" texts
              2 -> TyLitChar <$!> getCharacter
              _ -> fail "unknown type literal"
          pure $! TyLit kindName literal
        _ -> fail "unknown type"

-- | Apply a decoded function to a decoded value and evaluate the result.
(<*!>) :: Decode (a -> b) -> Decode a -> Decode b
getFunction <*!> getArgument = do
  function <- getFunction
  argument <- getArgument
  pure $! function argument

infixl 4 <*!>

getCharacter :: Decode Char
getCharacter = do
  code <- getWord
  unless (code <= 0x10FFFF) (fail "invalid character")
  pure $! chr (fromIntegral code)

getName :: Decoded -> Decode Name
getName tables = getEntry "name" (decodedNames tables)

getType :: Decoded -> Decode Type
getType tables = getEntry "type" (decodedTypes tables)

getBinder :: Decoded -> Decode Binder
getBinder tables =
  BinderWith
    <$!> getName tables
    <*!> getType tables
    <*!> (SourceNote . listToMaybe <$!> getList (getLocation tables))

getImports :: Decoded -> Decode Imports
getImports tables =
  Imports
    <$!> getMap (getType tables)
      <*!> getMap (getType tables)
      <*!> getMap (getAxiomDecl tables)
      <*!> getMap (getType tables)
      <*!> getMap getConRepresentation
      <*!> (MonoidMap.fromMap <$!> getMap getIntSet)
      <*!> getMap (getList (getName tables))
      <*!> getMap (map (/= 0) <$!> getInts)
      <*!> getMap getInt
  where
    getMap getValue = Map.fromDistinctAscList <$!> getList ((,) <$!> getName tables <*!> getValue)

getInts :: Decode [Int]
getInts = getList getInt

getIntSet :: Decode IntSet
getIntSet = IntSet.fromDistinctAscList <$!> getInts

getDecl :: Decoded -> Decode Decl
getDecl tables = do
  tag <- getWord
  case tag of
    0 ->
      DeclType
        <$!> ( TypeDecl
                 <$!> getVis
                   <*!> getFamilyMark
                   <*!> getName tables
                   <*!> getList (getBinder tables)
                   <*!> getType tables
                   <*!> getList getRole
                   <*!> getList (getConDecl tables)
             )
    1 ->
      DeclSynonym
        <$!> ( SynonymDecl
                 <$!> getVis
                   <*!> getName tables
                   <*!> getList (getBinder tables)
                   <*!> getType tables
                   <*!> getType tables
             )
    2 -> DeclAxiom <$!> getAxiomDecl tables
    3 ->
      DeclVal
        <$!> ( ValDecl
                 <$!> getVis
                   <*!> getName tables
                   <*!> getType tables
                   <*!> getExpr tables
                   <*!> getInlineSpec
             )
    4 ->
      DeclRule
        <$!> ( RuleDecl
                 <$!> getTextIndex tables
                   <*!> getActivation
                   <*!> getList (getBinder tables)
                   <*!> getList (getBinder tables)
                   <*!> getType tables
                   <*!> getExpr tables
                   <*!> getExpr tables
             )
    _ -> fail "unknown declaration"

getConDecl :: Decoded -> Decode ConDecl
getConDecl tables =
  ConDecl
    <$!> getVis
      <*!> getName tables
      <*!> getType tables
      <*!> getConRepresentation
      <*!> getIntSet

getAxiomDecl :: Decoded -> Decode AxiomDecl
getAxiomDecl tables =
  AxiomDecl
    <$!> getVis
      <*!> getName tables
      <*!> getList (getBinder tables)
      <*!> getRole
      <*!> getType tables
      <*!> getType tables

getConRepresentation :: Decode ConRepresentation
getConRepresentation = do
  tag <- getWord
  case tag of
    0 -> pure HeapConstructor
    1 -> pure UnboxedTupleConstructor
    2 -> UnboxedSumConstructor <$!> getInt <*!> getInt
    _ -> fail "unknown constructor representation"

getActivation :: Decode RuleActivation
getActivation = do
  tag <- getWord
  case tag of
    0 -> pure AlwaysActive
    1 -> ActiveAfter <$!> getInt
    2 -> ActiveBefore <$!> getInt
    3 -> pure NeverActive
    _ -> fail "unknown activation"

getInlineSpec :: Decode InlineSpec
getInlineSpec = do
  tag <- getWord
  case tag of
    0 -> pure InlineDefault
    1 -> InlineAlways <$!> getActivation
    2 -> InlineWhenUseful <$!> getActivation
    3 -> InlineNever <$!> getActivation
    _ -> fail "unknown inline specification"

getExpr :: Decoded -> Decode Expr
getExpr tables = do
  tag <- getWord
  case tag of
    0 -> ExVar <$!> getName tables
    1 -> ExLit <$!> getLiteral tables <*!> getType tables
    2 -> ExApp <$!> getExpr tables <*!> getExpr tables
    3 -> ExTyApp <$!> getExpr tables <*!> getType tables
    4 -> ExLam <$!> getBinder tables <*!> getExpr tables
    5 -> ExTyLam <$!> getBinder tables <*!> getExpr tables
    6 -> ExLet <$!> getBind tables <*!> getExpr tables
    7 -> ExRec <$!> getList (getBind tables) <*!> getExpr tables
    12 -> ExCase <$!> getExpr tables <*!> pure Nothing <*!> getNonEmpty (getAlt tables)
    8 -> ExCase <$!> getExpr tables <*!> (Just <$!> getBinder tables) <*!> getNonEmpty (getAlt tables)
    9 -> ExCast <$!> getExpr tables <*!> getCoercion tables
    10 -> ExCoercion <$!> getCoercion tables
    11 -> ExForeignCall <$!> getForeignCall tables <*!> getList (getType tables) <*!> getList (getExpr tables)
    13 -> ExAbsurd <$!> getExpr tables <*!> getType tables
    14 -> ExPack <$!> getType tables <*!> getType tables <*!> getExpr tables
    15 -> ExUnpack <$!> getBinder tables <*!> getBinder tables <*!> getExpr tables <*!> getExpr tables
    _ -> fail "unknown expression"

getNonEmpty :: Decode a -> Decode (NE.NonEmpty a)
getNonEmpty item = do
  items <- getList item
  case NE.nonEmpty items of
    Nothing -> fail "case requires at least one alternative"
    Just alternatives -> pure alternatives

getBind :: Decoded -> Decode Bind
getBind tables = Bind <$!> getBinder tables <*!> getExpr tables

getAlt :: Decoded -> Decode Alt
getAlt tables =
  Alt
    <$!> getAltCon tables
      <*!> getList (getBinder tables)
      <*!> getList (getBinder tables)
      <*!> getExpr tables

getAltCon :: Decoded -> Decode AltCon
getAltCon tables = do
  tag <- getWord
  case tag of
    0 -> AltData <$!> getName tables
    1 -> AltLit <$!> getLiteral tables
    2 -> pure AltDefault
    _ -> fail "unknown alternative"

getLiteral :: Decoded -> Decode Literal
getLiteral tables = do
  tag <- getWord
  case tag of
    0 -> LitInt <$!> getType tables <*!> getInteger
    1 -> LitChar <$!> getType tables <*!> getCharacter
    2 -> LitAddr <$!> getType tables <*!> getBytes
    _ -> fail "unknown literal"

getCoercion :: Decoded -> Decode Coercion
getCoercion tables = do
  tag <- getWord
  case tag of
    0 -> CoVar <$!> getName tables
    1 -> CoRefl <$!> getType tables
    2 -> CoSym <$!> getCoercion tables
    3 -> CoTrans <$!> getCoercion tables <*!> getCoercion tables
    4 -> CoApp <$!> getCoercion tables <*!> getCoercion tables
    5 -> CoFun <$!> getCoercion tables <*!> getCoercion tables
    6 -> CoForAll <$!> getBinder tables <*!> getCoercion tables
    7 -> CoNth <$!> getInt <*!> getCoercion tables
    10 -> CoLeft <$!> getCoercion tables
    11 -> CoRight <$!> getCoercion tables
    12 -> CoKind <$!> getCoercion tables
    8 -> CoTyConApp <$!> getName tables <*!> getList (getCoercion tables)
    9 -> CoAxiom <$!> getName tables <*!> getList (getType tables)
    _ -> fail "unknown coercion"

getForeignCall :: Decoded -> Decode ForeignCall
getForeignCall tables =
  ForeignCall
    <$!> getName tables
      <*!> getConvention tables
      <*!> getList getDependency
      <*!> getType tables
  where
    getDependency = do
      tag <- getWord
      case tag of
        0 -> ForeignAxiom <$!> getName tables
        1 -> ForeignConstructor <$!> getName tables
        _ -> fail "unknown foreign dependency"

getConvention :: Decoded -> Decode CallingConvention
getConvention tables = do
  tag <- getWord
  case tag of
    0 -> pure Prim
    1 ->
      CCall
        <$!> ( CCallSpec
                 <$!> getTextIndex tables
                   <*!> getEnumeration "call target" [CCallFunction, CCallAddress, CCallDynamic, CCallWrapper, CCallFunctionAddress, CCallExport]
                   <*!> getEnumeration "safety" [ForeignUnsafe, ForeignSafe, ForeignInterruptible]
                   <*!> getList getAbiType
                   <*!> getAbiType
                   <*!> getEnumeration "effect" [ForeignPure, ForeignRealWorld]
             )
    _ -> fail "unknown calling convention"
  where
    getAbiType = do
      index <- getInt
      unless (index >= fromEnum (minBound :: CAbiType) && index <= fromEnum (maxBound :: CAbiType)) (fail "unknown C type")
      pure $! toEnum index

getSort :: Decode Sort
getSort = getEnumeration "sort" [SortTypeConstructor, SortDataConstructor, SortValue, SortTypeVariable, SortAxiom, SortSynonym]

getVis :: Decode Vis
getVis = getEnumeration "visibility" [Pub, Private]

-- | Whether a type declaration is a type family.
getFamilyMark :: Decode Bool
getFamilyMark = getEnumeration "family mark" [False, True]

getRole :: Decode Role
getRole = getEnumeration "role" [Nominal, Representational, Phantom]

-- | A value of an enumeration, by its tag. The list gives the values in
-- the order of their tags, as the @...Tag@ functions above give them.
getEnumeration :: String -> [value] -> Decode value
getEnumeration what values = do
  tag <- getWord
  case drop (fromIntegral tag) values of
    value : _ | tag < fromIntegral (length values) -> pure $! value
    _ -> fail ("unknown " <> what)
