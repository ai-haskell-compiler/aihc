{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ViewPatterns #-}

module Type.Reflection.Internal
  ( Typeable (..),
    typeRep,
    TypeRep (..),
    withTypeable,
    (:~~:) (..),
    pattern Con,
    pattern Con',
    pattern App,
    pattern Fun,
    typeRepKind,
    someTypeRep,
    mkTrCon,
    mkTrApp,
    SomeTypeRep (..),
    TyCon (..),
    Module (..),
    eqTypeRep,
    typeOf,
    splitApps,
    typeRepKindArguments,
    typeRepTyCon,
    tyConPackage,
    tyConModule,
    tyConName,
    modulePackage,
    moduleName,
    rnfTypeRep,
    rnfSomeTypeRep,
    rnfTyCon,
    rnfModule,
  )
where

import Data.Type.Equality (TestEquality (..), (:~:) (..), (:~~:) (..))
import GHC.CString (unpackCString#)
import GHC.Classes (Eq (..), Ord (..), (&&), (||))
import GHC.Magic.Dict (withDict)
import GHC.Prim (Addr#, Int#, Word#, Word64#, andI#, eqAddr#, eqChar#, gtChar#, indexWord8OffAddr#, int2Word#, or64#, orI#, ord#, seq, timesWord64#, uncheckedIShiftRL#, uncheckedShiftL64#, unsafeCoerce#, word2Int#, word8ToWord#, wordToWord64#, xor64#, (*#), (+#), (-#), (/=#), (<#), (==#), (>#))
import GHC.Prim.Base (List (..), Maybe (..), String)
import GHC.Prim.Natural (Natural)
import GHC.Prim.Panic (panicError)
import GHC.Prim.Show (Show (..), ShowS)
import GHC.Prim.String (eqString)
import GHC.Types (Bool (..), Char (..), Int (..), KindRep (..), Levity (..), Module (..), Ordering (..), RuntimeRep (..), Symbol, TYPE, TrName (..), TyCon (..), Type, TypeLitSort (..), VecCount (..), VecElem (..), isTrue#, type (~~))

type role TypeRep nominal

data TypeRep (a :: k) = TypeRep TyCon [SomeTypeRep] [SomeTypeRep]

data SomeTypeRep where
  SomeTypeRep :: forall k (a :: k). TypeRep a -> SomeTypeRep

-- | As in @base@, the method is @typeRep#@ and 'typeRep' is a function.
-- The kind of the class variable is a specified variable of the method,
-- but it is an inferred variable of 'typeRep'. Thus @typeRep \@a@ applies
-- 'typeRep' to @a@ and not to its kind.
class Typeable (a :: k) where
  typeRep# :: TypeRep a

typeRep :: forall {k} (a :: k). (Typeable a) => TypeRep a
typeRep = typeRep#

typeOf :: (Typeable a) => a -> TypeRep a
typeOf _ = typeRep

someTypeRep :: forall k proxy (a :: k). (Typeable a) => proxy a -> SomeTypeRep
someTypeRep _ = SomeTypeRep (typeRep :: TypeRep a)

typeRepTyCon :: forall k (a :: k). TypeRep a -> TyCon
typeRepTyCon (TypeRep tyCon _ _) = tyCon

-- | The invisible kind arguments of a type constructor application. They
-- sit beside the visible arguments that 'splitApps' returns, and two types
-- can differ in nothing else, so a caller comparing or hashing a
-- representation has to take them into account.
typeRepKindArguments :: forall k (a :: k). TypeRep a -> [SomeTypeRep]
typeRepKindArguments (TypeRep _ kinds _) = kinds

-- | The type constructor of a type and its arguments.
splitApps :: forall k (a :: k). TypeRep a -> (TyCon, [SomeTypeRep])
splitApps (TypeRep tyCon _ arguments) = (tyCon, arguments)

trNameString :: TrName -> String
trNameString (TrNameS address) = unpackCString# address
trNameString (TrNameD name) = name

modulePackage :: Module -> String
modulePackage (Module package _) = trNameString package

moduleName :: Module -> String
moduleName (Module _ name) = trNameString name

tyConPackage :: TyCon -> String
tyConPackage (TyCon _ _ modul _ _ _) = modulePackage modul

tyConModule :: TyCon -> String
tyConModule (TyCon _ _ modul _ _ _) = moduleName modul

tyConName :: TyCon -> String
tyConName (TyCon _ _ _ name _ _) = trNameString name

eqTypeRep :: forall k1 k2 (a :: k1) (b :: k2). TypeRep a -> TypeRep b -> Maybe (a :~~: b)
eqTypeRep left right =
  if eqSomeTypeRep (SomeTypeRep left) (SomeTypeRep right)
    then Just (unsafeCoerce# (HRefl :: () :~~: ()))
    else Nothing

eqSomeTypeRep :: SomeTypeRep -> SomeTypeRep -> Bool
eqSomeTypeRep (SomeTypeRep (TypeRep leftTyCon leftKinds leftArgs)) (SomeTypeRep (TypeRep rightTyCon rightKinds rightArgs)) =
  if eqTyCon leftTyCon rightTyCon
    then if sameTypeReps leftKinds rightKinds then sameTypeReps leftArgs rightArgs else False
    else False

-- | Type constructors are compared by their qualified name. GHC compares
-- fingerprints. The aihc fingerprint is only a hash, but the name, the module,
-- and the package identify a constructor.
--
-- The comparisons in this module use @if@ and @case@, not '&&' and '||'.
-- The second argument of a call of '&&' is a thunk, and a comparison of two
-- names then made a thunk for each byte. A generic walk of a syntax tree
-- compares type names at each node, and these thunks were 7 percent of
-- the allocation of a reinstall of the text package.
eqTyCon :: TyCon -> TyCon -> Bool
eqTyCon (TyCon _ _ (Module leftPackage leftModule) leftName _ _) (TyCon _ _ (Module rightPackage rightModule) rightName _ _) =
  if eqTrName leftName rightName
    then if eqTrName leftModule rightModule then eqTrName leftPackage rightPackage else False
    else False

-- | Whether two names have the same text. The function stays a call, thus
-- each comparison in 'eqTyCon' is one line. Two literal names are compared
-- byte by byte without a 'String', and the same address is equal at once.
eqTrName :: TrName -> TrName -> Bool
eqTrName (TrNameS left) (TrNameS right) = if isTrue# (eqAddr# left right) then True else eqCStrings left right 0#
eqTrName (TrNameS left) (TrNameD right) = eqCStringString left 0# right
eqTrName (TrNameD left) (TrNameS right) = eqCStringString right 0# left
eqTrName (TrNameD left) (TrNameD right) = eqString left right
{-# NOINLINE eqTrName #-}

-- | Read one byte of a C string as an integer.
cStringByte :: Addr# -> Int# -> Int#
cStringByte address index = word2Int# (word8ToWord# (indexWord8OffAddr# address index))

-- | Whether two NUL-terminated C strings have the same bytes from the index.
eqCStrings :: Addr# -> Addr# -> Int# -> Bool
eqCStrings left right index =
  case cStringByte left index of
    byte ->
      if isTrue# (byte ==# cStringByte right index)
        then if isTrue# (byte ==# 0#) then True else eqCStrings left right (index +# 1#)
        else False

-- | Whether a NUL-terminated Latin-1 C string from the index has the same
-- text as a 'String'. This agrees with 'unpackCString#'.
eqCStringString :: Addr# -> Int# -> String -> Bool
eqCStringString address index text =
  case cStringByte address index of
    byte -> case text of
      [] -> isTrue# (byte ==# 0#)
      C# character : rest ->
        if isTrue# (byte /=# 0#)
          then if isTrue# (byte ==# ord# character) then eqCStringString address (index +# 1#) rest else False
          else False

sameTypeReps :: [SomeTypeRep] -> [SomeTypeRep] -> Bool
sameTypeReps [] [] = True
sameTypeReps [] (_ : _) = False
sameTypeReps (_ : _) [] = False
sameTypeReps (left : lefts) (right : rights) =
  if eqSomeTypeRep left right then sameTypeReps lefts rights else False

rnfTyCon :: TyCon -> ()
rnfTyCon (TyCon _ _ modul name _ _) = rnfModule modul `seq` rnfTrName name

rnfModule :: Module -> ()
rnfModule (Module package name) = rnfTrName package `seq` rnfTrName name

rnfTrName :: TrName -> ()
rnfTrName name = rnfString (trNameString name)

rnfSomeTypeRep :: SomeTypeRep -> ()
rnfSomeTypeRep (SomeTypeRep representation) = rnfTypeRep representation

rnfTypeRep :: forall k (a :: k). TypeRep a -> ()
rnfTypeRep (TypeRep tyCon kinds arguments) = rnfTyCon tyCon `seq` rnfSomeTypeRepList kinds `seq` rnfSomeTypeRepList arguments

rnfSomeTypeRepList :: [SomeTypeRep] -> ()
rnfSomeTypeRepList = foldr (seq . rnfSomeTypeRep) ()

rnfString :: String -> ()
rnfString = foldr seq ()

mkTrCon :: forall k (a :: k). TyCon -> [SomeTypeRep] -> TypeRep a
mkTrCon con kinds = TypeRep con kinds []

mkTrApp :: forall k1 k2 (f :: k1 -> k2) (x :: k1). TypeRep f -> TypeRep x -> TypeRep (f x)
mkTrApp (TypeRep con kinds args) x = TypeRep con kinds (append args (SomeTypeRep x))

append :: [a] -> a -> [a]
append values x = foldr (:) [x] values

data AppView (a :: k) where
  IsCon :: forall k (a :: k). TyCon -> [SomeTypeRep] -> AppView a
  IsApp :: forall k2 (t :: k2) k1 (f :: k1 -> k2) (x :: k1). (t ~ f x) => TypeRep f -> TypeRep x -> AppView t

data Application (a :: Type)

splitApp :: forall k (a :: k). TypeRep a -> AppView a
splitApp (TypeRep con kinds []) = IsCon con kinds
splitApp (TypeRep con kinds (first : rest)) = splitLast [] first rest
  where
    splitLast prefix (SomeTypeRep x) [] =
      unsafeCoerce# (IsApp (TypeRep con kinds prefix :: TypeRep Application) (unsafeCoerce# x :: TypeRep ()))
    splitLast prefix x (next : others) = splitLast (append prefix x) next others

pattern Con :: forall k (a :: k). TyCon -> TypeRep a
pattern Con con <- (splitApp -> IsCon con _)

pattern Con' :: forall k (a :: k). TyCon -> [SomeTypeRep] -> TypeRep a
pattern Con' con kinds <- (splitApp -> IsCon con kinds)

pattern App :: forall k2 (t :: k2). () => forall k1 (f :: k1 -> k2) (x :: k1). (t ~ f x) => TypeRep f -> TypeRep x -> TypeRep t
pattern App f x <- (splitApp -> IsApp f x)
  where
    App f x = mkTrApp f x

-- A type is an application or a type constructor. A function type is an
-- application.
{-# COMPLETE App, Con #-}

{-# COMPLETE App, Con' #-}

data FunView (a :: k) where
  IsFun :: forall k (t :: k) (a :: Type) (b :: Type). (k ~ Type, t ~~ (a -> b)) => TypeRep a -> TypeRep b -> FunView t
  NotFun :: forall k (a :: k). FunView a

splitFun :: forall k (a :: k). TypeRep a -> FunView a
splitFun (TypeRep con _ [SomeTypeRep a, SomeTypeRep b]) =
  if eqString (tyConModule con) "GHC.Types" && eqString (tyConName con) "(->)"
    then unsafeCoerce# (IsFun (unsafeCoerce# a :: TypeRep ()) (unsafeCoerce# b :: TypeRep ()))
    else NotFun
splitFun _ = NotFun

pattern Fun :: forall k (t :: k). () => forall (a :: Type) (b :: Type). (k ~ Type, t ~~ (a -> b)) => TypeRep a -> TypeRep b -> TypeRep t
pattern Fun a b <- (splitFun -> IsFun a b)
  where
    Fun a b = TypeRep arrowCon [] [SomeTypeRep a, SomeTypeRep b]

typeRepKind :: forall k (a :: k). TypeRep a -> TypeRep k
typeRepKind (TypeRep (TyCon _ _ _ _ _ kind) kinds args) =
  case applyKinds (kindRep kinds kind) args of
    SomeTypeRep rep -> unsafeCoerce# rep

applyKinds :: SomeTypeRep -> [SomeTypeRep] -> SomeTypeRep
applyKinds rep [] = rep
applyKinds (SomeTypeRep (TypeRep _ _ [_, result])) (_ : args) = applyKinds result args
applyKinds _ (_ : _) = panicError "Type.Reflection.Internal.applyKinds: a type has more arguments than its kind permits"#

kindRep :: [SomeTypeRep] -> KindRep -> SomeTypeRep
kindRep kinds (KindRepVar index) = indexKind kinds index
kindRep kinds (KindRepFun a b) =
  case (kindRep kinds a, kindRep kinds b) of
    (SomeTypeRep left, SomeTypeRep right) ->
      SomeTypeRep (TypeRep arrowCon [] [SomeTypeRep left, SomeTypeRep right] :: TypeRep ())
kindRep kinds (KindRepTyConApp con@(TyCon _ _ _ _ arity _) args) =
  case splitKindArguments (I# arity) (mapKinds kinds args) of
    (kindArguments, typeArguments) -> SomeTypeRep (TypeRep con kindArguments typeArguments :: TypeRep ())
kindRep kinds (KindRepApp f x) =
  case (kindRep kinds f, kindRep kinds x) of
    (SomeTypeRep (TypeRep con ks args), arg) -> SomeTypeRep (TypeRep con ks (append args arg) :: TypeRep ())
kindRep _ (KindRepTYPE representation) = representationNode (typeRep :: TypeRep TYPE) [runtimeRepresentation representation]
kindRep _ (KindRepTypeLitS sort text) = literalKind sort (unpackCString# text)
kindRep _ (KindRepTypeLitD sort text) = literalKind sort text

-- | A type literal in a kind. The text is the source text of the literal, as
-- in the representation of the same literal in a type.
literalKind :: TypeLitSort -> String -> SomeTypeRep
literalKind sort text =
  case literalSortCon sort of
    con@(TyCon _ _ modul _ _ _) ->
      SomeTypeRep (TypeRep (TyCon (nameHash 0xcbf29ce4## 0x84222325## name) (nameHash 0x55c5e55d## 0xfb685f30## name) modul (TrNameD text) 0# (KindRepTyConApp con [])) [] [] :: TypeRep ())
      where
        name = tyConPackage con ++ ('\NUL' : tyConModule con ++ ('\NUL' : text))

literalSortCon :: TypeLitSort -> TyCon
literalSortCon TypeLitSymbol = typeRepTyCon (typeRep :: TypeRep Symbol)
literalSortCon TypeLitNat = typeRepTyCon (typeRep :: TypeRep Natural)
literalSortCon TypeLitChar = typeRepTyCon (typeRep :: TypeRep Char)

-- | The FNV-1a hash of the UTF-8 encoding of a name, from the two halves of
-- a start value. "GHC.Internal.Fingerprint" makes the same hash, but that
-- module is above this one.
nameHash :: Word# -> Word# -> String -> Word64#
nameHash high low = go (or64# (uncheckedShiftL64# (wordToWord64# high) 32#) (wordToWord64# low))
  where
    go :: Word64# -> String -> Word64#
    go hash [] = hash
    go hash (C# char : rest) = go (hashPoint hash (ord# char)) rest
    hashPoint :: Word64# -> Int# -> Word64#
    hashPoint hash point =
      if isTrue# (point <# 0x80#)
        then hashByte hash point
        else
          if isTrue# (point <# 0x800#)
            then more point (hashByte hash (orI# 0xc0# (uncheckedIShiftRL# point 6#)))
            else
              if isTrue# (point <# 0x10000#)
                then more point (more (uncheckedIShiftRL# point 6#) (hashByte hash (orI# 0xe0# (uncheckedIShiftRL# point 12#))))
                else more point (more (uncheckedIShiftRL# point 6#) (more (uncheckedIShiftRL# point 12#) (hashByte hash (orI# 0xf0# (uncheckedIShiftRL# point 18#)))))
    more :: Int# -> Word64# -> Word64#
    more bits hash = hashByte hash (orI# 0x80# (andI# bits 0x3f#))
    hashByte :: Word64# -> Int# -> Word64#
    hashByte hash byte =
      timesWord64# (xor64# hash (wordToWord64# (int2Word# byte))) (or64# (uncheckedShiftL64# (wordToWord64# 1##) 40#) (wordToWord64# 0x1b3##))

mapKinds :: [SomeTypeRep] -> [KindRep] -> [SomeTypeRep]
mapKinds _ [] = []
mapKinds kinds (x : xs) = kindRep kinds x : mapKinds kinds xs

indexKind :: [SomeTypeRep] -> Int -> SomeTypeRep
indexKind (x : xs) index = if eqInt index (I# 0#) then x else indexKind xs (subInt index (I# 1#))
indexKind [] _ = panicError "Type.Reflection.Internal.indexKind: a kind has a variable that has no kind argument"#

-- | The type constructor of a function type. The compiler makes it, thus it
-- has the same package name as the 'TypeRep' of each other function type.
arrowCon :: TyCon
arrowCon = typeRepTyCon (typeRep :: TypeRep (Char -> Char))

instance forall k (a :: k). Eq (TypeRep a) where
  left == right = eqSomeTypeRep (SomeTypeRep left) (SomeTypeRep right)

instance Eq SomeTypeRep where
  (==) = eqSomeTypeRep

instance Eq TyCon where
  (==) = eqTyCon

instance Ord TyCon where
  compare left right =
    case compareString (tyConPackage left) (tyConPackage right) of
      EQ -> case compareString (tyConModule left) (tyConModule right) of
        EQ -> compareString (tyConName left) (tyConName right)
        order -> order
      order -> order

instance Ord SomeTypeRep where
  compare (SomeTypeRep (TypeRep leftCon leftKinds leftArgs)) (SomeTypeRep (TypeRep rightCon rightKinds rightArgs)) =
    case compare leftCon rightCon of
      EQ -> case compareList leftKinds rightKinds of
        EQ -> compareList leftArgs rightArgs
        order -> order
      order -> order

instance forall k (a :: k). Ord (TypeRep a) where
  compare left right = compare (SomeTypeRep left) (SomeTypeRep right)

instance TestEquality TypeRep where
  testEquality left right =
    case eqTypeRep left right of
      Just HRefl -> Just Refl
      Nothing -> Nothing

instance Show TyCon where
  showsPrec _ con = showString (tyConName con)

instance Show SomeTypeRep where
  showsPrec precedence (SomeTypeRep rep) = showsPrec precedence rep

-- | The rendering of @showTypeable@ in GHC. A saturated list, tuple, or
-- function type uses its special syntax. The name of an operator type
-- constructor is in parentheses. Unlike GHC, the kind arguments do not
-- show.
instance forall k (a :: k). Show (TypeRep a) where
  showsPrec precedence (TypeRep con _ args) =
    case (isListTyCon con, tupleTyConArity con, isArrowTyCon con, args) of
      (True, _, _, [argument]) -> showChar '[' . showsPrec (I# 0#) argument . showChar ']'
      (_, Just arity, _, _)
        | lengthIs arity args -> showChar '(' . showTupleArguments args . showChar ')'
        | null args -> showChar '(' . showString (replicateComma (subInt arity (I# 1#))) . showChar ')'
      (_, _, True, [argument, result]) ->
        showParen (gtInt precedence (I# 8#)) (showsPrec (I# 9#) argument . showString " -> " . showsPrec (I# 8#) result)
      (_, _, _, []) -> showTyCon con
      _ -> showParen (gtInt precedence (I# 9#)) (showTyCon con . showArguments args)

showArguments :: [SomeTypeRep] -> ShowS
showArguments [] = showString ""
showArguments (x : xs) = showChar ' ' . showsPrec (I# 10#) x . showArguments xs

-- | The elements of a tuple type, with a comma between each two. GHC
-- shows each element at precedence 10.
showTupleArguments :: [SomeTypeRep] -> ShowS
showTupleArguments [] = showString ""
showTupleArguments [x] = showsPrec (I# 10#) x
showTupleArguments (x : xs) = showsPrec (I# 10#) x . showChar ',' . showTupleArguments xs

-- | The name of a type constructor, in parentheses if it is an operator.
showTyCon :: TyCon -> ShowS
showTyCon con = showParen (isOperatorName (tyConName con)) (showString (tyConName con))

-- | Whether a name starts with an operator symbol. GHC uses the same
-- approximation, which does not find Unicode operators.
isOperatorName :: String -> Bool
isOperatorName [] = False
isOperatorName (symbol : _) = elemChar symbol "!#$%&*+./<=>?@\\^|-~:"

elemChar :: Char -> String -> Bool
elemChar _ [] = False
elemChar char (x : xs) = eqChar char x || elemChar char xs

isListTyCon :: TyCon -> Bool
isListTyCon con = eqString (tyConModule con) "GHC.Types" && eqString (tyConName con) "[]"

isArrowTyCon :: TyCon -> Bool
isArrowTyCon con = eqString (tyConModule con) "GHC.Types" && eqString (tyConName con) "(->)"

-- | The arity of a boxed tuple type constructor: 0 for @Unit@ and the
-- number in the name for @Tuple2@ to @Tuple64@.
tupleTyConArity :: TyCon -> Maybe Int
tupleTyConArity con =
  if eqString (tyConModule con) "GHC.Tuple"
    then case tyConName con of
      "Unit" -> Just (I# 0#)
      'T' : 'u' : 'p' : 'l' : 'e' : digits@(_ : _) -> readDigits (I# 0#) digits
      _ -> Nothing
    else Nothing

readDigits :: Int -> String -> Maybe Int
readDigits value [] = Just value
readDigits value (char : rest) =
  case digitValue char of
    Just digit -> readDigits (addInt (mulInt value (I# 10#)) digit) rest
    Nothing -> Nothing

digitValue :: Char -> Maybe Int
digitValue char = findDigit (I# 0#) "0123456789"
  where
    findDigit _ [] = Nothing
    findDigit index (x : xs) = if eqChar char x then Just index else findDigit (addInt index (I# 1#)) xs

lengthIs :: Int -> [a] -> Bool
lengthIs count [] = eqInt count (I# 0#)
lengthIs count (_ : xs) = gtInt count (I# 0#) && lengthIs (subInt count (I# 1#)) xs

null :: [a] -> Bool
null [] = True
null (_ : _) = False

replicateComma :: Int -> String
replicateComma count = if gtInt count (I# 0#) then ',' : replicateComma (subInt count (I# 1#)) else []

-- | The rendering helpers of "GHC.Show". They are repeated here because
-- that module sits above this one: it uses 'GHC.Err.error', which raises an
-- 'GHC.Exception.ErrorCall' and so depends on 'Typeable'.
showString :: String -> ShowS
showString value suffix = value ++ suffix

showChar :: Char -> ShowS
showChar char suffix = char : suffix

showParen :: Bool -> ShowS -> ShowS
showParen condition output =
  case condition of
    False -> output
    True -> showChar '(' . output . showChar ')'

compareList :: (Ord a) => [a] -> [a] -> Ordering
compareList [] [] = EQ
compareList [] (_ : _) = LT
compareList (_ : _) [] = GT
compareList (x : xs) (y : ys) =
  case compare x y of
    EQ -> compareList xs ys
    order -> order

splitKindArguments :: Int -> [a] -> ([a], [a])
splitKindArguments count values =
  if eqInt count (I# 0#)
    then ([], values)
    else case values of
      [] -> ([], [])
      x : xs -> case splitKindArguments (subInt count (I# 1#)) xs of
        (prefix, suffix) -> (x : prefix, suffix)

representationNode :: forall k (a :: k). TypeRep a -> [SomeTypeRep] -> SomeTypeRep
representationNode (TypeRep con kinds _) arguments = SomeTypeRep (TypeRep con kinds arguments :: TypeRep ())

runtimeRepresentation :: RuntimeRep -> SomeTypeRep
runtimeRepresentation AddrRep = SomeTypeRep (typeRep :: TypeRep 'AddrRep)
runtimeRepresentation DoubleRep = SomeTypeRep (typeRep :: TypeRep 'DoubleRep)
runtimeRepresentation FloatRep = SomeTypeRep (typeRep :: TypeRep 'FloatRep)
runtimeRepresentation Int16Rep = SomeTypeRep (typeRep :: TypeRep 'Int16Rep)
runtimeRepresentation Int32Rep = SomeTypeRep (typeRep :: TypeRep 'Int32Rep)
runtimeRepresentation Int64Rep = SomeTypeRep (typeRep :: TypeRep 'Int64Rep)
runtimeRepresentation Int8Rep = SomeTypeRep (typeRep :: TypeRep 'Int8Rep)
runtimeRepresentation IntRep = SomeTypeRep (typeRep :: TypeRep 'IntRep)
runtimeRepresentation Word16Rep = SomeTypeRep (typeRep :: TypeRep 'Word16Rep)
runtimeRepresentation Word32Rep = SomeTypeRep (typeRep :: TypeRep 'Word32Rep)
runtimeRepresentation Word64Rep = SomeTypeRep (typeRep :: TypeRep 'Word64Rep)
runtimeRepresentation Word8Rep = SomeTypeRep (typeRep :: TypeRep 'Word8Rep)
runtimeRepresentation WordRep = SomeTypeRep (typeRep :: TypeRep 'WordRep)
runtimeRepresentation (BoxedRep Lifted) = SomeTypeRep (typeRep :: TypeRep ('BoxedRep 'Lifted))
runtimeRepresentation (BoxedRep Unlifted) = SomeTypeRep (typeRep :: TypeRep ('BoxedRep 'Unlifted))
runtimeRepresentation (TupleRep fields) = representationNode (typeRep :: TypeRep 'TupleRep) [runtimeRepresentationList fields]
runtimeRepresentation (SumRep fields) = representationNode (typeRep :: TypeRep 'SumRep) [runtimeRepresentationList fields]
runtimeRepresentation (VecRep count element) = representationNode (typeRep :: TypeRep 'VecRep) [vectorCount count, vectorElement element]

vectorCount :: VecCount -> SomeTypeRep
vectorCount Vec16 = SomeTypeRep (typeRep :: TypeRep 'Vec16)
vectorCount Vec2 = SomeTypeRep (typeRep :: TypeRep 'Vec2)
vectorCount Vec32 = SomeTypeRep (typeRep :: TypeRep 'Vec32)
vectorCount Vec4 = SomeTypeRep (typeRep :: TypeRep 'Vec4)
vectorCount Vec64 = SomeTypeRep (typeRep :: TypeRep 'Vec64)
vectorCount Vec8 = SomeTypeRep (typeRep :: TypeRep 'Vec8)

vectorElement :: VecElem -> SomeTypeRep
vectorElement DoubleElemRep = SomeTypeRep (typeRep :: TypeRep 'DoubleElemRep)
vectorElement FloatElemRep = SomeTypeRep (typeRep :: TypeRep 'FloatElemRep)
vectorElement Int16ElemRep = SomeTypeRep (typeRep :: TypeRep 'Int16ElemRep)
vectorElement Int32ElemRep = SomeTypeRep (typeRep :: TypeRep 'Int32ElemRep)
vectorElement Int64ElemRep = SomeTypeRep (typeRep :: TypeRep 'Int64ElemRep)
vectorElement Int8ElemRep = SomeTypeRep (typeRep :: TypeRep 'Int8ElemRep)
vectorElement Word16ElemRep = SomeTypeRep (typeRep :: TypeRep 'Word16ElemRep)
vectorElement Word32ElemRep = SomeTypeRep (typeRep :: TypeRep 'Word32ElemRep)
vectorElement Word64ElemRep = SomeTypeRep (typeRep :: TypeRep 'Word64ElemRep)
vectorElement Word8ElemRep = SomeTypeRep (typeRep :: TypeRep 'Word8ElemRep)

runtimeRepresentationList :: [RuntimeRep] -> SomeTypeRep
runtimeRepresentationList [] = SomeTypeRep (typeRep :: TypeRep ('[] :: [RuntimeRep]))
runtimeRepresentationList (x : xs) =
  representationNode (typeRep :: TypeRep ('(:) :: RuntimeRep -> [RuntimeRep] -> [RuntimeRep])) [runtimeRepresentation x, runtimeRepresentationList xs]

-- | The 'String' order. The 'Ord' instance of 'Char' is in "GHC.Internal.Classes"
-- of aihc-base, above this module.
compareString :: String -> String -> Ordering
compareString [] [] = EQ
compareString [] (_ : _) = LT
compareString (_ : _) [] = GT
compareString (C# x : xs) (C# y : ys) =
  if isTrue# (eqChar# x y)
    then compareString xs ys
    else if isTrue# (gtChar# x y) then GT else LT

-- | The operations on 'Int' and 'Char' that this module uses. The 'Eq',
-- 'Ord', and 'Num' instances of these types are in aihc-base, above this
-- module. Thus, the functions use primitive operations.
eqInt :: Int -> Int -> Bool
eqInt (I# left) (I# right) = isTrue# (left ==# right)

gtInt :: Int -> Int -> Bool
gtInt (I# left) (I# right) = isTrue# (left ># right)

addInt :: Int -> Int -> Int
addInt (I# left) (I# right) = I# (left +# right)

subInt :: Int -> Int -> Int
subInt (I# left) (I# right) = I# (left -# right)

mulInt :: Int -> Int -> Int
mulInt (I# left) (I# right) = I# (left *# right)

eqChar :: Char -> Char -> Bool
eqChar (C# left) (C# right) = isTrue# (eqChar# left right)

-- | The list functions of "GHC.Internal.Base". That module is in aihc-base,
-- above this module.
foldr :: (a -> b -> b) -> b -> [a] -> b
foldr _ initial [] = initial
foldr combine initial (x : xs) = combine x (foldr combine initial xs)

(++) :: [a] -> [a] -> [a]
(++) [] right = right
(++) (x : xs) right = x : (xs ++ right)

infixr 5 ++

(.) :: (b -> c) -> (a -> b) -> a -> c
(.) f g x = f (g x)

infixr 9 .

-- | Supply class evidence from a type representation.
withTypeable :: forall k (a :: k) r. TypeRep a -> ((Typeable a) => r) -> r
withTypeable = withDict @(Typeable a)
