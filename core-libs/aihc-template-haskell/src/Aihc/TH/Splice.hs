{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Run a splice in the guest of an engine image.
--
-- The compiler runs a splice in a WebAssembly instance. This module is the
-- part of that work that is in the instance. The compiler makes a closure
-- that applies 'runSplice' to the body of the splice, and the guest runs
-- the closure. The result goes to the compiler as one message.
--
-- The message is a tree. Each value of an algebraic data type is a node
-- with the name of its constructor and one child for each field. Thus, the
-- message has the same constructors as the Template Haskell syntax tree,
-- and this module has no knowledge of them.
--
-- The encoding of a tree is:
--
-- > tree     = 0 text count tree*   a constructor and its fields
-- >          | 1 text               an integer, in decimal
-- >          | 2 count              a character, as its code point
-- >          | 3 text               a string
-- >          | 4 text text          a ratio: numerator, denominator
-- > text     = count byte*          UTF-8, with the number of bytes
-- > count    = an unsigned LEB128 number
--
-- A splice runs in the monad 'Splice', which is the 'Quasi' monad of this
-- module. An operation that needs the compiler sends a 'Request', which is
-- a tree with the same encoding, and waits for the reply. A reply that has
-- bytes is also a tree with the same encoding. The instance has no other
-- access to the compiler or to the build machine.
module Aihc.TH.Splice
  ( SpliceClosure,
    runSplice,
    runExpressionSplice,
    runTypeSplice,
    runPatternSplice,
    runDeclarationsSplice,
    lastSplice,

    -- * Quasi-quotes

    -- | The compiler changes the quasi-quote @[q|text|]@ into a splice
    -- that applies a field of @q@ to the text. The splice module refers to
    -- the fields through this module.
    QuasiQuoter (..),

    -- * Typed splices

    -- | The compiler changes the typed splice @$$e@ into a splice of
    -- @unTypeCode e@. The splice module refers to the function through
    -- this module.
    unTypeCode,

    -- * Splices in a splice body

    -- | The compiler builds the body of a splice as a module of its own.
    -- A splice in that body gets the location in the original module
    -- through 'locatedSplice'.
    locatedSplice,
  )
where

import Control.Exception (SomeException, try)
import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.Char (chr, ord)
import Data.Data (ConstrRep (..), Data, DataRep (..), cast, constrRep, dataTypeOf, dataTypeRep, fromConstrM, gmapQ, mkCharConstr, mkIntegralConstr, mkRealConstr, readConstr, showConstr, toConstr)
import Data.Dynamic (Dynamic, fromDynamic, toDyn)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Proxy (Proxy (..))
import Data.Ratio (denominator, numerator, (%))
import Data.Typeable (TypeRep, Typeable, typeRep)
import Data.Word (Word8)
import Foreign.ForeignPtr (withForeignPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen)
import Foreign.Ptr (Ptr, plusPtr)
import Language.Haskell.TH.Quote (QuasiQuoter (..))
import Language.Haskell.TH.Syntax (Bytes (..), Dec (..), DecidedStrictness, DocLoc, Exp, Extension, Fixity, Info (..), Loc (..), Module, ModuleInfo, Name, Pat, Q, Quasi (..), Role, TySynEqn (..), Type (..), counter, mkName, nameBase, nameModule, runIO, runQ, unTypeCode)
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)

-- | Send a message to the host.
foreign import ccall unsafe "aihc_engine_send" engineSend :: Ptr Word8 -> Int -> IO ()

-- | Send a request to the host and wait for the reply. The result is the
-- number of bytes of the reply.
foreign import ccall unsafe "aihc_engine_request" engineRequest :: Ptr Word8 -> Int -> IO Int

-- | Copy the reply of the last request to memory of the guest.
foreign import ccall unsafe "aihc_engine_reply" engineReply :: Ptr Word8 -> IO ()

-- | The type of the closure of a splice in the splice module. The
-- signature stops a generalization of the closure. Thus, a constraint of
-- the body that the closure cannot solve is a type error of the splice
-- module, not a function that waits for a dictionary.
type SpliceClosure = IO ()

-- | Run a splice and send its result to the host.
runSplice :: (Data a) => Q a -> IO ()
runSplice splice = do
  writeIORef locatedLocation Nothing
  writeIORef reifiedInfos []
  result <- spliceAction (runQ splice)
  isLast <- readIORef lastSpliceRuns
  when isLast (spliceAction runModFinalizers)
  withArrayLen (encodeTree result []) (flip engineSend)

-- | Run the closure of the last splice of a module. The actions that the
-- splices of the module added with 'qAddModFinalizer' run after the body
-- of this splice. The compiler applies the function to the closure of the
-- last splice of each splice module.
lastSplice :: SpliceClosure -> SpliceClosure
lastSplice closure = do
  writeIORef lastSpliceRuns True
  closure

-- | True when the running splice is the last splice of the module.
lastSpliceRuns :: IORef Bool
lastSpliceRuns = unsafePerformIO (newIORef False)
{-# NOINLINE lastSpliceRuns #-}

-- | 'runSplice' for the body of an expression splice. The type makes sure
-- that the body gives an expression.
runExpressionSplice :: Q Exp -> IO ()
runExpressionSplice = runSplice

-- | 'runSplice' for the body of a type splice. The type makes sure that
-- the body gives a type.
runTypeSplice :: Q Type -> IO ()
runTypeSplice = runSplice

-- | 'runSplice' for the body of a pattern splice. The type makes sure
-- that the body gives a pattern.
runPatternSplice :: Q Pat -> IO ()
runPatternSplice = runSplice

-- | 'runSplice' for the body of a declaration splice. The type makes sure
-- that the body gives a list of declarations.
runDeclarationsSplice :: Q [Dec] -> IO ()
runDeclarationsSplice = runSplice

-- | The monad of a splice in the guest.
newtype Splice a = Splice {spliceAction :: IO a}

instance Functor Splice where
  fmap function (Splice action) = Splice (fmap function action)

instance Applicative Splice where
  pure value = Splice (pure value)
  Splice function <*> Splice action = Splice (function <*> action)

instance Monad Splice where
  Splice action >>= next = Splice (action >>= spliceAction . next)

instance MonadFail Splice where
  fail message = Splice (fail message)

instance MonadIO Splice where
  liftIO = Splice

-- | What a splice asks the compiler to do.
data Request
  = -- | Report an error ('True') or a warning ('False').
    Report Bool String
  | -- | Give the facts of a name. The reply is an @Either String Info@
    -- value: an error message or the facts.
    Reify Name
  | -- | Give the roles of the parameters of a type constructor. The reply
    -- is an @Either String [Role]@ value.
    ReifyRoles Name
  | -- | Give the strictness that the compiler decided for each field of a
    -- data constructor. The reply is an @Either String [DecidedStrictness]@
    -- value.
    ReifyConStrictness Name
  | -- | Give the fixity that a declaration gives to a name. The reply is
    -- an @Either String (Maybe Fixity)@ value. A name with no fixity
    -- declaration gives 'Nothing'.
    ReifyFixity Name
  | -- | Give the type of a value or the kind of a type constructor. The
    -- reply is an @Either String Type@ value.
    ReifyType Name
  | -- | Give the imports of a module. The reply is an @Either String
    -- ModuleInfo@ value.
    ReifyModule Module
  | -- | Give the source location of the splice. The reply is a 'Loc'
    -- value.
    Location
  | -- | Find a name in the scope of the splice: a type constructor or a
    -- class ('True'), or a value ('False'). The name can have a module
    -- qualifier, as from @mkName@. The reply is a @Maybe Name@ value. A
    -- name that is not in scope gives 'Nothing'.
    LookupName Bool Name
  | -- | Give each extension that is on in the module of the splice. The
    -- reply is a @[String]@ value with the names of the constructors of
    -- 'Extension'.
    Extensions
  | -- | Keep the documentation that a splice added at a location. Another
    -- module of the package can get it with 'GetDoc'. The reply is empty.
    PutDoc DocLoc String
  | -- | Give the documentation that a splice of another module of the
    -- package added at a location. The reply is a @Maybe String@ value.
    GetDoc DocLoc
  | -- | Give the path of a new temporary file with a suffix, for
    -- @addTempFile@. The reply is an @Either String FilePath@ value.
    TempFile String
  | -- | Add a foreign source file to the module of the splice: the name of
    -- the constructor of 'ForeignSrcLang', and the text of the file. The
    -- compiler compiles the file and links it with the package of the
    -- module. The reply is an @Either String ()@ value.
    ForeignSource String String
  | -- | Add declarations to the top level of the module of the splice, for
    -- @addTopDecls@. The reply is empty.
    TopDecls [Dec]
  | -- | Keep the path of a file that the result of the splice depends on.
    -- A change of the file runs the splice again. The reply is empty.
    AddDependentFile FilePath
  deriving (Data)

-- | Send a request and give the bytes of the reply.
sendRequest :: Request -> IO [Word8]
sendRequest request =
  withArrayLen (encodeTree request []) $ \size bytes -> do
    replySize <- engineRequest bytes size
    if replySize == 0
      then pure []
      else allocaBytes replySize $ \reply -> do
        engineReply reply
        peekArray replySize reply

-- | The facts that the running splice got with @reify@. The facts do not
-- change while a splice runs. The facts of a class have all its instances,
-- so they can be large, and a splice can ask for the same class one time
-- for each instance that it makes.
reifiedInfos :: IORef [(Name, Info)]
reifiedInfos = unsafePerformIO (newIORef [])
{-# NOINLINE reifiedInfos #-}

-- | The facts of a name, from 'reifiedInfos' or from the compiler. The
-- string is the name of the operation, for an error message.
askInfo :: String -> Name -> IO Info
askInfo operation name = do
  known <- readIORef reifiedInfos
  case lookup name known of
    Just info -> pure info
    Nothing -> do
      info <- askFacts operation (Reify name)
      modifyIORef' reifiedInfos ((name, info) :)
      pure info

-- | The reports of each 'qRecover' that is in progress, with the last one
-- first. The reports of the code in a 'qRecover' only go to the compiler
-- when that code completes with no error.
recoverReports :: IORef [[(Bool, String)]]
recoverReports = unsafePerformIO (newIORef [])
{-# NOINLINE recoverReports #-}

-- | The state of 'qGetQ' and 'qPutQ': one value for each type. The instance
-- runs the splices of one module, so the state is the state of that module.
userState :: IORef [(TypeRep, Dynamic)]
userState = unsafePerformIO (newIORef [])
{-# NOINLINE userState #-}

-- | The documentation that the splices added with 'qPutDoc', by its
-- location. The instance runs the splices of one module, so it is the
-- documentation of that module. The compiler also keeps it for the other
-- modules of the package.
spliceDocs :: IORef [(DocLoc, String)]
spliceDocs = unsafePerformIO (newIORef [])
{-# NOINLINE spliceDocs #-}

-- | The location that 'locatedSplice' gave to the running splice. When
-- it is 'Nothing', the compiler gives the location of the splice.
locatedLocation :: IORef (Maybe Loc)
locatedLocation = unsafePerformIO (newIORef Nothing)
{-# NOINLINE locatedLocation #-}

-- | Run the body of a splice with a location: the file, the package, the
-- module, and the start and the end of the splice.
--
-- The compiler writes the body of a splice into a module of a splice
-- package. A splice in that body runs when the compiler builds that
-- module. GHC gives such a splice its location in the original module.
-- Thus, the compiler writes such a splice @$(e)@ as
-- @$(locatedSplice file package module startLine startColumn endLine
-- endColumn e)@, and 'qLocation' gives this location.
locatedSplice :: String -> String -> String -> Int -> Int -> Int -> Int -> Q a -> Q a
locatedSplice file package moduleName startLine startColumn endLine endColumn body = do
  runIO (writeIORef locatedLocation (Just (Loc file package moduleName (startLine, startColumn) (endLine, endColumn))))
  body

-- | The actions that the splices of the module added with
-- 'qAddModFinalizer', with the last one first.
modFinalizers :: IORef [Q ()]
modFinalizers = unsafePerformIO (newIORef [])
{-# NOINLINE modFinalizers #-}

-- | Run the actions that the splices of the module added with
-- 'qAddModFinalizer', in the order of addition. An action can add more
-- actions, and they run too.
--
-- GHC runs these actions one time, after the type check of the module.
-- The compiler runs the splices before the type check. Thus the actions
-- run when the last splice of the module completes, and they see the
-- facts that this splice sees. An action can use the state that all the
-- splices of the module made with 'qPutQ'. For example, the action of
-- @inline-c@ adds one C file with the code of all the splices. The usual
-- action is a 'qPutDoc'. An error of an action is an error of the last
-- splice.
runModFinalizers :: Splice ()
runModFinalizers = do
  finalizers <- liftIO (readIORef modFinalizers)
  case finalizers of
    [] -> pure ()
    _ -> do
      liftIO (writeIORef modFinalizers [])
      mapM_ runQ (reverse finalizers)
      runModFinalizers

-- | Give a report to the 'qRecover' that is in progress, or to the compiler.
report :: Bool -> String -> IO ()
report isError message = do
  pending <- readIORef recoverReports
  case pending of
    [] -> void (sendRequest (Report isError message))
    current : outer -> writeIORef recoverReports (((isError, message) : current) : outer)

-- | Stop a splice at an operation that this module does not have.
unsupported :: String -> Splice a
unsupported operation =
  Splice $ do
    report True ("The compiler does not support `" ++ operation ++ "' in a splice.")
    fail "Template Haskell failure"

-- | Whether the counter of 'qNewName' has the first number of the module.
counterStarted :: IORef Bool
counterStarted = unsafePerformIO (newIORef False)
{-# NOINLINE counterStarted #-}

-- | Set the first number of 'qNewName' from the package and the module of the
-- splice. In GHC, the numbers of two modules are different. The package
-- singletons-th makes the text of a top-level name from such a number. If
-- each module started with zero, two modules could export the same name.
startCounter :: Splice ()
startCounter = do
  Splice (writeIORef counterStarted True)
  location <- qLocation
  let step hash char = (hash * 16777619 + toInteger (ord char)) `mod` 4294967291
      hashed = foldl step 2166136261 (loc_package location <> ":" <> loc_module location)
  Splice (writeIORef counter (hashed * 1048576))

instance Quasi Splice where
  -- The counter of the library gives each name a number that is unique in
  -- the instance. See 'startCounter' for the first number.
  qNewName name = do
    started <- Splice (readIORef counterStarted)
    if started then pure () else startCounter
    Splice (qNewName name)
  qReport isError message = Splice (report isError message)
  qRecover (Splice handler) (Splice body) =
    Splice $ do
      modifyIORef' recoverReports ([] :)
      result <- try body
      pending <- readIORef recoverReports
      let (reports, outer) =
            case pending of
              current : rest -> (reverse current, rest)
              [] -> ([], [])
      writeIORef recoverReports outer
      case result of
        Right value | not (any fst reports) -> value <$ mapM_ (uncurry report) reports
        Right _ -> handler
        Left (_ :: SomeException) -> handler
  qGetQ = Splice (lookupState Proxy)
    where
      lookupState :: forall a. (Typeable a) => Proxy a -> IO (Maybe a)
      lookupState proxy = do
        values <- readIORef userState
        pure (lookup (typeRep proxy) values >>= fromDynamic)
  qPutQ value =
    Splice (modifyIORef' userState (\values -> (key, toDyn value) : filter ((/= key) . fst) values))
    where
      key = typeRep (Just value)
  qLookupName isType name =
    Splice $ do
      reply <- sendRequest (LookupName isType (mkName name))
      case decodeValue reply of
        Just found -> pure (found :: Maybe Name)
        Nothing -> do
          report True "The reply of the compiler to `lookupName' is not valid."
          fail "Template Haskell failure"
  qReify name = Splice (askInfo "reify" name)
  qReifyFixity name = Splice (askFacts "reifyFixity" (ReifyFixity name) :: IO (Maybe Fixity))
  qReifyType name = Splice (askFacts "reifyType" (ReifyType name) :: IO Type)
  qReifyInstances name types =
    Splice $ do
      info <- askInfo "reifyInstances" name
      case info of
        ClassI _ instances -> pure (filter (instanceUnifies types) instances)
        -- The facts of an open family have its instances. A closed type
        -- family has no instances, as in GHC.
        FamilyI _ instances -> pure (filter (instanceUnifies types) instances)
        _ -> do
          report True ("The compiler can only give the instances of a class or a family, and " ++ nameBase name ++ " is not a class or a family.")
          fail "Template Haskell failure"
  qReifyRoles name = Splice (askFacts "reifyRoles" (ReifyRoles name) :: IO [Role])
  qReifyAnnotations _ = unsupported "reifyAnnotations"
  qReifyModule target = Splice (askFacts "reifyModule" (ReifyModule target) :: IO ModuleInfo)
  qReifyConStrictness name =
    Splice (askFacts "reifyConStrictness" (ReifyConStrictness name) :: IO [DecidedStrictness])
  qLocation =
    Splice $ readIORef locatedLocation >>= maybe askLocation pure
    where
      askLocation = do
        reply <- sendRequest Location
        case decodeValue reply of
          Just location -> pure (location :: Loc)
          Nothing -> do
            report True "The reply of the compiler to `location' is not valid."
            fail "Template Haskell failure"
  -- A splice starts in the root directory of its package. The answer has no
  -- path of the build machine. Thus, a program that keeps it is the same in
  -- each directory, and a splice with a sandbox can open it.
  qGetPackageRoot = Splice (pure ".")

  qAddDependentFile path = Splice (void (sendRequest (AddDependentFile path)))

  -- The compiler gives the path of the file. The splice writes the file,
  -- so the splice must run with no sandbox.
  qAddTempFile suffix = Splice (askFacts "addTempFile" (TempFile suffix) :: IO FilePath)
  qAddTopDecls declarations = Splice (void (sendRequest (TopDecls declarations)))

  -- The splice reads the file and sends its text. Thus, the compiler gets
  -- the same data from a splice with a sandbox and from a splice with no
  -- sandbox, and it does not read a path that a splice gives.
  qAddForeignFilePath language path =
    Splice $ do
      contents <- try (readFile path >>= \text -> length text `seq` pure text)
      case contents of
        Right text -> askFacts "addForeignFilePath" (ForeignSource (show language) text) :: IO ()
        Left (failure :: SomeException) -> do
          report True ("`addForeignFilePath' cannot read the file " ++ path ++ ": " ++ show failure)
          fail "Template Haskell failure"
  qAddModFinalizer action = Splice (modifyIORef' modFinalizers (action :))
  qAddCorePlugin _ = unsupported "addCorePlugin"
  qIsExtEnabled extension = Splice (elem extension <$> enabledExtensions)
  qExtsEnabled = Splice enabledExtensions

  -- The compiler does not keep the documentation of the source, as GHC
  -- without @-haddock@. Thus, a splice only finds the documentation that a
  -- splice added. The documentation from a splice of this module is in
  -- the instance. The compiler keeps the documentation from the splices of
  -- the other modules of the package, as GHC keeps it in an interface file.
  qPutDoc location text =
    Splice $ do
      modifyIORef' spliceDocs (((location, text) :) . filter ((/= location) . fst))
      void (sendRequest (PutDoc location text))
  qGetDoc location =
    Splice $ do
      local <- lookup location <$> readIORef spliceDocs
      case local of
        Just text -> pure (Just text)
        Nothing -> do
          reply <- sendRequest (GetDoc location)
          case decodeValue reply of
            Just found -> pure (found :: Maybe String)
            Nothing -> do
              report True "The reply of the compiler to `getDoc' is not valid."
              fail "Template Haskell failure"

-- | True when the head of an instance unifies with the types of a
-- 'qReifyInstances' request, as with GHC. The instance is a class
-- instance or a family instance. The facts of a class or a family from
-- @reify@ have the instances that the module of the splice can see, so
-- this function only selects from them. The variables of the request and
-- the variables of the instance are different variables, also when they
-- have the same name.
instanceUnifies :: [Type] -> Dec -> Bool
instanceUnifies types declaration =
  case declaration of
    InstanceD _ _ instanceHead _ -> unifiesWith instanceHead
    TySynInstD (TySynEqn _ instanceHead _) -> unifiesWith instanceHead
    DataInstD _ _ instanceHead _ _ _ -> unifiesWith instanceHead
    NewtypeInstD _ _ instanceHead _ _ _ -> unifiesWith instanceHead
    _ -> False
  where
    unifiesWith instanceHead =
      let arguments = headArguments instanceHead []
       in length arguments == length types
            && unify [] (zip (map (term True) types) (map (term False) arguments))
    headArguments ty arguments =
      case ty of
        AppT function argument -> headArguments function (argument : arguments)
        ParensT inner -> headArguments inner arguments
        -- The facts of a family instance with kind arguments give the
        -- kind of the full head in a kind signature.
        SigT inner _ -> headArguments inner arguments
        _ -> arguments

-- | A type for the unification of 'instanceUnifies'. A variable has a
-- side: 'True' for the request and 'False' for the instance.
data Term
  = TermVariable Bool Name
  | -- | A type constructor ('False') or a promoted data constructor
    -- ('True'), with its module and its name.
    TermName Bool (Maybe String) String
  | TermConstant String
  | TermApplication Term Term
  | -- | @_@, which unifies with each type.
    TermWildcard

-- | The term of a type. A kind annotation and parentheses have no effect
-- on the result. The list constructor has one form, as 'ListT'. The boxed
-- tuple with one element is the type @Solo@ of @GHC.Tuple@, as in GHC.
term :: Bool -> Type -> Term
term side ty =
  case ty of
    VarT name -> TermVariable side name
    ConT name
      | nameBase name == "[]" -> TermConstant (show ListT)
      | nameBase name == "Solo", nameModule name == Just "GHC.Tuple" -> TermConstant (show (TupleT 1))
      | otherwise -> TermName False (nameModule name) (nameBase name)
    PromotedT name -> TermName True (nameModule name) (nameBase name)
    AppT function argument -> TermApplication (term side function) (term side argument)
    AppKindT inner _ -> term side inner
    SigT inner _ -> term side inner
    ParensT inner -> term side inner
    InfixT left name right -> operator (ConT name) left right
    UInfixT left name right -> operator (ConT name) left right
    PromotedInfixT left name right -> operator (PromotedT name) left right
    PromotedUInfixT left name right -> operator (PromotedT name) left right
    WildCardT -> TermWildcard
    _ -> TermConstant (show ty)
  where
    operator function left right = TermApplication (TermApplication (term side function) (term side left)) (term side right)

-- | True when each pair of terms unifies with one substitution. The first
-- argument is the substitution of the pairs before.
unify :: [((Bool, Name), Term)] -> [(Term, Term)] -> Bool
unify _ [] = True
unify substitution ((left, right) : rest) =
  case (resolve left, resolve right) of
    (TermWildcard, _) -> unify substitution rest
    (_, TermWildcard) -> unify substitution rest
    (TermVariable side name, TermVariable side' name')
      | side == side' && name == name' -> unify substitution rest
    (TermVariable side name, other) -> bind (side, name) other
    (other, TermVariable side name) -> bind (side, name) other
    (TermConstant constant, TermConstant constant') -> constant == constant' && unify substitution rest
    -- A name with no module, as from @mkName@, is the name in scope with
    -- the same text.
    (TermName promoted home base, TermName promoted' home' base') ->
      promoted == promoted' && base == base' && sameModule home home' && unify substitution rest
    (TermApplication function argument, TermApplication function' argument') ->
      unify substitution ((function, function') : (argument, argument') : rest)
    _ -> False
  where
    resolve value =
      case value of
        TermVariable side name | Just bound <- lookup (side, name) substitution -> resolve bound
        _ -> value
    sameModule (Just home) (Just home') = home == home'
    sameModule _ _ = True
    bind variable value = not (occurs variable value) && unify ((variable, value) : substitution) rest
    occurs variable value =
      case resolve value of
        TermVariable side name -> (side, name) == variable
        TermApplication function argument -> occurs variable function || occurs variable argument
        _ -> False

-- | Each extension that is on in the module of the splice. The compiler
-- can know an extension that 'Extension' does not have. The result does
-- not include such an extension.
enabledExtensions :: IO [Extension]
enabledExtensions = do
  reply <- sendRequest Extensions
  case decodeValue reply of
    Just names -> pure [extension | extension <- [minBound .. maxBound], show extension `elem` (names :: [String])]
    Nothing -> do
      report True "The reply of the compiler to `extsEnabled' is not valid."
      fail "Template Haskell failure"

-- | Send a request for facts and give the facts of the reply. The reply is
-- an error message or the facts. An error message stops the splice.
askFacts :: (Data a) => String -> Request -> IO a
askFacts operation request = do
  reply <- sendRequest request
  case decodeValue reply of
    Just (Right value) -> pure value
    Just (Left message) -> do
      report True message
      fail "Template Haskell failure"
    Nothing -> do
      report True ("The reply of the compiler to `" ++ operation ++ "' is not valid.")
      fail "Template Haskell failure"

-- | The value of the bytes of a tree. The tree must have the constructors
-- of the type of the value.
decodeValue :: (Data a) => [Word8] -> Maybe a
decodeValue bytes =
  case runDecoder decoder bytes of
    Just (value, []) -> Just value
    _ -> Nothing

-- | A decoder gives a value and the bytes after it.
newtype Decoder a = Decoder {runDecoder :: [Word8] -> Maybe (a, [Word8])}

instance Functor Decoder where
  fmap function (Decoder decode) = Decoder (fmap (first function) . decode)

instance Applicative Decoder where
  pure value = Decoder (\bytes -> Just (value, bytes))
  Decoder function <*> Decoder argument =
    Decoder $ \bytes -> do
      (function', rest) <- function bytes
      (argument', rest') <- argument rest
      Just (function' argument', rest')

instance Monad Decoder where
  Decoder decode >>= next =
    Decoder $ \bytes -> do
      (value, rest) <- decode bytes
      runDecoder (next value) rest

failDecoder :: Decoder a
failDecoder = Decoder (const Nothing)

-- | Decode a value of a type with a 'Data' instance. A string is one text,
-- as 'encodeTree' gives it.
decoder :: forall a. (Data a) => Decoder a
decoder =
  case cast "" :: Maybe a of
    Just _ -> do
      tag <- byteDecoder
      if tag == 3 then textDecoder >>= maybe failDecoder pure . cast else failDecoder
    Nothing -> do
      tag <- byteDecoder
      case (tag, dataTypeRep dataType) of
        (0, AlgRep _) -> do
          name <- textDecoder
          count <- countDecoder
          constructor <- maybe failDecoder pure (readConstr dataType name)
          value <- fromConstrM decoder constructor
          if length (gmapQ (const ()) value) == count then pure value else failDecoder
        (1, IntRep) -> do
          number <- textDecoder >>= maybe failDecoder pure . readMaybe
          fromConstrM failDecoder (mkIntegralConstr dataType (number :: Integer))
        (2, CharRep) -> do
          code <- countDecoder
          if code > 0x10FFFF then failDecoder else fromConstrM failDecoder (mkCharConstr dataType (chr code))
        (4, FloatRep) -> do
          top <- textDecoder >>= maybe failDecoder pure . readMaybe
          bottom <- textDecoder >>= maybe failDecoder pure . readMaybe
          if bottom == 0 then failDecoder else fromConstrM failDecoder (mkRealConstr dataType ((top :: Integer) % bottom))
        _ -> failDecoder
  where
    dataType = dataTypeOf (undefined :: a)

byteDecoder :: Decoder Word8
byteDecoder =
  Decoder $ \case
    byte : rest -> Just (byte, rest)
    [] -> Nothing

countDecoder :: Decoder Int
countDecoder = go 0 0
  where
    go :: Int -> Int -> Decoder Int
    go shift number = do
      byte <- byteDecoder
      let number' = number .|. (fromIntegral (byte .&. 127) `shiftL` shift)
      if byte >= 128 then go (shift + 7) number' else pure number'

-- | A text: the number of bytes, then the UTF-8 bytes.
textDecoder :: Decoder String
textDecoder = do
  size <- countDecoder
  bytes <- Decoder (\input -> if length (take size input) == size then Just (splitAt size input) else Nothing)
  maybe failDecoder pure (fromUtf8 bytes)

-- | The characters of UTF-8 bytes.
fromUtf8 :: [Word8] -> Maybe String
fromUtf8 bytes =
  case bytes of
    [] -> Just []
    lead : rest
      | lead < 0x80 -> (chr (fromIntegral lead) :) <$> fromUtf8 rest
      | lead >= 0xF0 -> sequence' 3 (fromIntegral lead .&. 0x07) rest
      | lead >= 0xE0 -> sequence' 2 (fromIntegral lead .&. 0x0F) rest
      | lead >= 0xC0 -> sequence' 1 (fromIntegral lead .&. 0x1F) rest
      | otherwise -> Nothing
  where
    sequence' :: Int -> Int -> [Word8] -> Maybe String
    sequence' size initial rest =
      let (continuations, after) = splitAt size rest
       in if length continuations == size && all (\byte -> byte .&. 0xC0 == 0x80) continuations
            then (chr (foldl (\code byte -> (code `shiftL` 6) .|. (fromIntegral byte .&. 0x3F)) initial continuations) :) <$> fromUtf8 after
            else Nothing

-- | The bytes of a value, before the bytes that follow it.
encodeTree :: (Data a) => a -> [Word8] -> [Word8]
encodeTree value =
  case cast value of
    Just string -> (3 :) . encodeText string
    Nothing -> maybe encodeConstructor encodeBytes (cast value)
  where
    constructor = toConstr value
    fields = gmapQ encodeTree value
    encodeConstructor =
      case constrRep constructor of
        AlgConstr _ -> (0 :) . encodeText (showConstr constructor) . encodeCount (length fields) . foldr (.) id fields
        IntConstr number -> (1 :) . encodeText (show number)
        CharConstr char -> (2 :) . encodeCount (ord char)
        FloatConstr ratio -> (4 :) . encodeText (show (numerator ratio)) . encodeText (show (denominator ratio))

-- | The bytes of a primitive bytes literal. 'Bytes' holds a foreign
-- pointer, which has no constructors for 'Data'. The tree is a @Bytes@
-- node with one string, which has one character for each byte.
encodeBytes :: Bytes -> [Word8] -> [Word8]
encodeBytes (Bytes pointer offset size) =
  (0 :) . encodeText "Bytes" . encodeCount 1 . (3 :) . encodeText (map (chr . fromIntegral) contents)
  where
    contents :: [Word8]
    contents = unsafePerformIO (withForeignPtr pointer (\start -> peekArray (fromIntegral size) (start `plusPtr` fromIntegral offset)))

encodeText :: String -> [Word8] -> [Word8]
encodeText string rest = encodeCount (length bytes) (bytes ++ rest)
  where
    bytes = concatMap utf8 string

encodeCount :: Int -> [Word8] -> [Word8]
encodeCount number rest
  | number < 128 = fromIntegral number : rest
  | otherwise = fromIntegral ((number .&. 127) .|. 128) : encodeCount (number `shiftR` 7) rest

-- | The UTF-8 bytes of a character.
utf8 :: Char -> [Word8]
utf8 char
  | code < 0x80 = [fromIntegral code]
  | code < 0x800 = [lead 0xC0 6, continuation 0]
  | code < 0x10000 = [lead 0xE0 12, continuation 6, continuation 0]
  | otherwise = [lead 0xF0 18, continuation 12, continuation 6, continuation 0]
  where
    code = ord char
    lead prefix shift = fromIntegral (prefix .|. (code `shiftR` shift))
    continuation shift = fromIntegral (0x80 .|. ((code `shiftR` shift) .&. 0x3F))
