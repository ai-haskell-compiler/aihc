{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}

module GHC.Internal.Base
  ( WithDict (withDict),
    Alternative (..),
    MonadPlus (..),
    Void,
    module GHC.Prim.Base,
    module GHC.Prim,
    module GHC.Classes,
    module GHC.Internal.Err,
    module GHC.Types,
    Bool (..),
    Int (..),
    Char (..),
    Word (..),
    Float (..),
    Double (..),
    ord,
    unsafeChr,
    compareWord#,
    eqInt,
    neInt,
    ltInt,
    leInt,
    gtInt,
    geInt,
    quotInt,
    remInt,
    modInt,
    modInt#,
    build,
    augment,
    unpackCString#,
    unpackCStringUtf8#,
    unpackFoldrCString#,
    oneShot,
    ($),
    ($!),
    asTypeOf,
    until,
    maxInt,
    minInt,
    id,
    const,
    flip,
    (.),
    (++),
    foldr,
    map,
    mapFB,
    otherwise,
    getTag,
    dataToTag#,
    shiftL#,
    shiftRL#,
    iShiftL#,
    iShiftRA#,
    iShiftRL#,
    (<$>),
    (=<<),
    liftA,
    liftA3,
    (<**>),
  )
where

import GHC.Tuple (Solo (..))
import GHC.CString (unpackCString#, unpackCStringUtf8#, unpackFoldrCString#)
-- GHC hides the constraint tuples, the unboxed tuples, and the unboxed sums
-- here. GHC.Base thus does not export them.
import GHC.Classes hiding
  ( CTuple0,
    CTuple2,
    CTuple3,
    CTuple4,
    CTuple5,
    CTuple6,
    CTuple7,
    CTuple8,
    CTuple9,
    CTuple10,
    CTuple11,
    CTuple12,
    CTuple13,
    CTuple14,
    CTuple15,
    CTuple16,
    CTuple17,
    CTuple18,
    CTuple19,
    CTuple20,
    CTuple21,
    CTuple22,
    CTuple23,
    CTuple24,
    CTuple25,
    CTuple26,
    CTuple27,
    CTuple28,
    CTuple29,
    CTuple30,
    CTuple31,
    CTuple32,
    CTuple33,
    CTuple34,
    CTuple35,
    CTuple36,
    CTuple37,
    CTuple38,
    CTuple39,
    CTuple40,
    CTuple41,
    CTuple42,
    CTuple43,
    CTuple44,
    CTuple45,
    CTuple46,
    CTuple47,
    CTuple48,
    CTuple49,
    CTuple50,
    CTuple51,
    CTuple52,
    CTuple53,
    CTuple54,
    CTuple55,
    CTuple56,
    CTuple57,
    CTuple58,
    CTuple59,
    CTuple60,
    CTuple61,
    CTuple62,
    CTuple63,
    CTuple64
  )
import GHC.Internal.Err
import GHC.Internal.Int (Int (..))
import GHC.Magic (oneShot)
import GHC.Magic.Dict (WithDict (withDict))
import GHC.Prim hiding (aihcAddWeakFinalizer#)
import GHC.Prim.Base
import GHC.Types hiding
  ( Solo#,
    Unit#,
    Tuple0#,
    Tuple1#,
    Tuple2#,
    Tuple3#,
    Tuple4#,
    Tuple5#,
    Tuple6#,
    Tuple7#,
    Tuple8#,
    Tuple9#,
    Tuple10#,
    Tuple11#,
    Tuple12#,
    Tuple13#,
    Tuple14#,
    Tuple15#,
    Tuple16#,
    Tuple17#,
    Tuple18#,
    Tuple19#,
    Tuple20#,
    Tuple21#,
    Tuple22#,
    Tuple23#,
    Tuple24#,
    Tuple25#,
    Tuple26#,
    Tuple27#,
    Tuple28#,
    Tuple29#,
    Tuple30#,
    Tuple31#,
    Tuple32#,
    Tuple33#,
    Tuple34#,
    Tuple35#,
    Tuple36#,
    Tuple37#,
    Tuple38#,
    Tuple39#,
    Tuple40#,
    Tuple41#,
    Tuple42#,
    Tuple43#,
    Tuple44#,
    Tuple45#,
    Tuple46#,
    Tuple47#,
    Tuple48#,
    Tuple49#,
    Tuple50#,
    Tuple51#,
    Tuple52#,
    Tuple53#,
    Tuple54#,
    Tuple55#,
    Tuple56#,
    Tuple57#,
    Tuple58#,
    Tuple59#,
    Tuple60#,
    Tuple61#,
    Tuple62#,
    Tuple63#,
    Tuple64#,
    Sum2#,
    Sum3#,
    Sum4#,
    Sum5#,
    Sum6#,
    Sum7#,
    Sum8#,
    Sum9#,
    Sum10#,
    Sum11#,
    Sum12#,
    Sum13#,
    Sum14#,
    Sum15#,
    Sum16#,
    Sum17#,
    Sum18#,
    Sum19#,
    Sum20#,
    Sum21#,
    Sum22#,
    Sum23#,
    Sum24#,
    Sum25#,
    Sum26#,
    Sum27#,
    Sum28#,
    Sum29#,
    Sum30#,
    Sum31#,
    Sum32#,
    Sum33#,
    Sum34#,
    Sum35#,
    Sum36#,
    Sum37#,
    Sum38#,
    Sum39#,
    Sum40#,
    Sum41#,
    Sum42#,
    Sum43#,
    Sum44#,
    Sum45#,
    Sum46#,
    Sum47#,
    Sum48#,
    Sum49#,
    Sum50#,
    Sum51#,
    Sum52#,
    Sum53#,
    Sum54#,
    Sum55#,
    Sum56#,
    Sum57#,
    Sum58#,
    Sum59#,
    Sum60#,
    Sum61#,
    Sum62#,
    Sum63#
  )

-- | The type with no values. "Data.Typeable" is below "Prelude" and
-- needs this type, thus it is here and not in "Data.Void".
data Void

-- | A monoid on applicative functors. GHC declares 'Alternative' and
-- 'MonadPlus' in this module, and packages such as @STMonadTrans@ import
-- them from here. The instances for lists and 'Maybe' are in "Prelude",
-- beside their 'Applicative' and 'Monad' instances.
class (Applicative f) => Alternative f where
  empty :: f a
  (<|>) :: f a -> f a -> f a
  some :: f a -> f [a]
  many :: f a -> f [a]

  some value = fmap prepend value <*> many value
  many value = some value <|> pure []

infixl 3 <|>

-- | Return the constructor index of a value after the value is evaluated.
getTag :: a -> Int#
getTag = dataToTagLarge#
{-# INLINE getTag #-}

-- | Return the constructor index after the value is evaluated.
-- GHC exports this name from "GHC.Base" and from "GHC.Exts".
dataToTag# :: forall a. a -> Int#
dataToTag# = dataToTagLarge#
{-# INLINE dataToTag# #-}

prepend :: a -> [a] -> [a]
prepend value values = value : values

class (Alternative m, Monad m) => MonadPlus m where
  mzero :: m a
  mplus :: m a -> m a -> m a

  mzero = empty
  mplus = (<|>)

-- | Convert a code point to a character without a range check.
unsafeChr :: Int -> Char
unsafeChr (I# value) = C# (chr# value)

ord :: Char -> Int
ord (C# value) = I# (ord# value)

-- | The monomorphic 'Int' comparisons.
-- | Compare two words. GHC exports this function from "GHC.Classes".
compareWord# :: Word# -> Word# -> Ordering
compareWord# left right =
  case eqWord# left right of
    0# ->
      case ltWord# left right of
        0# -> GT
        _ -> LT
    _ -> EQ

eqInt, neInt, ltInt, leInt, gtInt, geInt :: Int -> Int -> Bool
eqInt (I# left) (I# right) = isTrue# (left ==# right)
neInt (I# left) (I# right) = isTrue# (left /=# right)
ltInt (I# left) (I# right) = isTrue# (left <# right)
leInt (I# left) (I# right) = isTrue# (left <=# right)
gtInt (I# left) (I# right) = isTrue# (left ># right)
geInt (I# left) (I# right) = isTrue# (left >=# right)

-- | The monomorphic 'Int' truncating division. Division by zero is the
-- caller's responsibility.
quotInt, remInt :: Int -> Int -> Int
quotInt (I# numerator) (I# denominator) = I# (quotInt# numerator denominator)
remInt (I# numerator) (I# denominator) = I# (remInt# numerator denominator)

-- | The remainder has the sign of the denominator.
modInt :: Int -> Int -> Int
modInt (I# numerator) (I# denominator) =
  case denominator ==# negateInt# 1# of
    1# -> I# 0#
    _ ->
      case remInt# numerator denominator of
        remainder ->
          case remainder ==# 0# of
            1# -> I# 0#
            _ ->
              case (remainder <# 0#) ==# (denominator <# 0#) of
                1# -> I# remainder
                _ -> I# (remainder +# denominator)

-- | The unboxed 'modInt'. The remainder has the sign of the denominator.
-- Division by zero is the caller's responsibility.
modInt# :: Int# -> Int# -> Int#
modInt# numerator denominator =
  case modInt (I# numerator) (I# denominator) of
    I# remainder -> remainder
{-# INLINE modInt# #-}

-- List fusion follows GHC: a good producer is written with 'build', a
-- good consumer with 'foldr', and the rules below remove the list between
-- them. The phases count down: a producer turns into its 'build' form in
-- phase 2, where the fusion rules fire, and what did not fuse turns back
-- into its plain form in phase 1, where 'build' and the @FB@ helpers are
-- inlined. See @docs/optimization.md@.

build :: (forall b. (a -> b -> b) -> b -> b) -> [a]
build generate = generate (:) []
{-# INLINE [1] build #-}

augment :: (forall b. (a -> b -> b) -> b -> b) -> [a] -> [a]
augment generate = generate (:)
{-# INLINE [1] augment #-}

{-# RULES
"fold/build" forall k z (g :: forall b. (a -> b -> b) -> b -> b). foldr k z (build g) = g k z
"foldr/augment" forall k z xs (g :: forall b. (a -> b -> b) -> b -> b). foldr k z (augment g xs) = g k (foldr k z xs)
"foldr/id" foldr (:) [] = \x -> x
"foldr/app" [1] forall ys. foldr (:) ys = (++ ys)
"foldr/single" forall k z x. foldr k z [x] = k x z
"foldr/nil" forall k z. foldr k z [] = z
"foldr/cons/build" forall k z x (g :: forall b. (a -> b -> b) -> b -> b). foldr k z (x : build g) = k x (g k z)
"augment/build" forall (g :: forall b. (a -> b -> b) -> b -> b) (h :: forall b. (a -> b -> b) -> b -> b). augment g (build h) = build (\c n -> g c (h c n))
"augment/nil" forall (g :: forall b. (a -> b -> b) -> b -> b). augment g [] = build g
  #-}

-- | The identity function.
-- It returns its argument.
id :: a -> a
id x = x

-- | Return the first argument and ignore the second argument.
const :: a -> b -> a
const value _ = value

-- | Exchange the two arguments of a function.
flip :: (a -> b -> c) -> b -> a -> c
flip function right left = function left right

-- | Compose two functions.
-- The result applies the second function first, then the first function.
(.) :: (b -> c) -> (a -> b) -> a -> c
(.) f g value = f (g value)
{-# INLINE (.) #-}

infixr 9 .

-- | Join two lists.
-- The result gives each element of the first list before it reads the rest of that list.
-- If the first list is infinite, the program never reaches the second list.
-- >>> [1, 2] ++ [3]
-- [1,2,3]
(++) :: [a] -> [a] -> [a]
(++) [] ys = ys
(++) (x : xs) ys = x : (xs ++ ys)

infixr 5 ++

-- An append is a producer through 'augment'. The second rule turns an
-- append that did not fuse back into itself without waiting for 'augment'
-- to be inlined, which a size-bound pass may not do.
{-# RULES
"++" [~1] forall xs ys. xs ++ ys = augment (\c n -> foldr c n xs) ys
"++/augment" [1] forall xs ys. augment (\c n -> foldr c n xs) ys = xs ++ ys
  #-}

-- | The always-true guard.
otherwise :: Bool
otherwise = True

-- | Apply a function to each element of a list.
-- It works on an infinite list.
-- >>> map (+1) [1, 2, 3]
-- [2,3,4]
map :: (a -> b) -> [a] -> [b]
map _ [] = []
map function (value : values) = function value : map function values

-- | The step of a 'map' written as a 'foldr': the consumer @c@ gets the
-- mapped element.
mapFB :: (elt -> lst -> lst) -> (a -> elt) -> a -> lst -> lst
mapFB c f x ys = c (f x) ys
{-# INLINE [1] mapFB #-}

-- Up to phase 1 a saturated 'map' is its 'build' form, so that it fuses;
-- from phase 1 the form that did not fuse is a 'map' again, whether or
-- not 'build' was inlined, and compositions of steps collapse.
{-# RULES
"map" [~1] forall f xs. map f xs = build (\c n -> foldr (mapFB c f) n xs)
"mapList" [1] forall f. foldr (mapFB (:) f) [] = map f
"map/build" [1] forall f xs. build (\c n -> foldr (mapFB c f) n xs) = map f xs
"mapFB" forall c f g. mapFB (mapFB c f) g = mapFB c (f . g)
"mapFB/id" forall c. mapFB c (\x -> x) = c
  #-}

-- 'foldr' takes all three arguments in its head, unlike GHC's, so that a
-- consumer written as a partial application, such as @sum = foldr (+) 0@,
-- is a function of its list and is copied at its calls, where it fuses.
foldr :: (a -> b -> b) -> b -> [a] -> b
foldr combine initial values = go values
  where
    go [] = initial
    go (value : rest) = combine value (go rest)
{-# INLINE [1] foldr #-}

-- | Apply a function to an argument.
-- It has the lowest precedence and associates to the right.
-- Use it to remove parentheses.
($) :: forall (r :: RuntimeRep) (a :: Type) (b :: TYPE r). (a -> b) -> a -> b
($) function = function

infixr 0 $

-- | Apply a function to an argument after the argument is evaluated.
-- As in GHC, the result can have any runtime representation.
($!) :: forall (r :: RuntimeRep) (a :: Type) (b :: TYPE r). (a -> b) -> a -> b
function $! argument = case argument of
  !value -> function value

infixr 0 $!

-- | Return the first argument.
-- Its type must be the same as the type of the second argument.
-- Use it to fix a type.
asTypeOf :: a -> a -> a
asTypeOf = const

-- | Apply a function again and again to a value until the predicate holds.
-- Return the first value that satisfies the predicate.
-- It does not end if no value satisfies it.
until :: (a -> Bool) -> (a -> a) -> a -> a
until done next value =
  case done value of
    True -> value
    False -> until done next (next value)

-- | The largest and the smallest 'Int'.
maxInt, minInt :: Int
maxInt = I# (word2Int# (uncheckedShiftRL# (not# (int2Word# 0#)) 1#))
minInt =
  case maxInt of
    I# value -> I# (value +# 1#)

-- | Shift a word left, giving zero for a shift of the word size or more.
-- The unchecked primop leaves such a shift undefined.
shiftL# :: Word# -> Int# -> Word#
shiftL# word count =
  case count >=# 64# of
    1# -> 0##
    _ -> uncheckedShiftL# word count

-- | Shift a word right, filling with zeros, giving zero for a shift of the
-- word size or more.
shiftRL# :: Word# -> Int# -> Word#
shiftRL# word count =
  case count >=# 64# of
    1# -> 0##
    _ -> uncheckedShiftRL# word count

-- | Shift an integer left, giving zero for a shift of the word size or more.
iShiftL# :: Int# -> Int# -> Int#
iShiftL# value count =
  case count >=# 64# of
    1# -> 0#
    _ -> uncheckedIShiftL# value count

-- | Shift an integer right arithmetically, replicating the sign bit. A shift
-- of the word size or more gives all sign bits.
iShiftRA# :: Int# -> Int# -> Int#
iShiftRA# value count =
  case count >=# 64# of
    1# ->
      case value <# 0# of
        1# -> negateInt# 1#
        _ -> 0#
    _ -> uncheckedIShiftRA# value count

-- | Shift an integer right, filling with zeros, giving zero for a shift of
-- the word size or more.
iShiftRL# :: Int# -> Int# -> Int#
iShiftRL# value count =
  case count >=# 64# of
    1# -> 0#
    _ -> uncheckedIShiftRL# value count

-- | Apply a function to the value inside a functor.
-- This is the infix form of 'fmap'.
(<$>) :: (Functor f) => (a -> b) -> f a -> f b
(<$>) = fmap

infixl 4 <$>

instance Functor List where
  fmap = fmapList

instance Functor Maybe where
  fmap f mx =
    case mx of
      Nothing -> Nothing
      Just x -> Just (f x)

instance Functor ((,) a) where
  fmap f (first, second) = (first, f second)

instance Functor ((,,) a b) where
  fmap f (first, second, third) = (first, second, f third)

instance Functor ((,,,) a b c) where
  fmap f (first, second, third, fourth) = (first, second, third, f fourth)

instance Functor ((,,,,) a b c d) where
  fmap f (first, second, third, fourth, fifth) = (first, second, third, fourth, f fifth)

instance Functor ((,,,,,) a b c d e) where
  fmap f (first, second, third, fourth, fifth, sixth) = (first, second, third, fourth, fifth, f sixth)

instance Functor ((,,,,,,) a b c d e g) where
  fmap f (first, second, third, fourth, fifth, sixth, seventh) = (first, second, third, fourth, fifth, sixth, f seventh)

instance Functor Solo where
  fmap f (MkSolo value) = MkSolo (f value)

instance Applicative Solo where
  pure = MkSolo
  MkSolo f <*> MkSolo value = MkSolo (f value)

instance Monad Solo where
  MkSolo value >>= next = next value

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

-- | Bind with the arguments in reverse order.
-- This is the same as '(>>=)' with its two arguments exchanged.
(=<<) :: (Monad m) => (a -> m b) -> m a -> m b
f =<< mx = mx >>= f

infixr 1 =<<

instance Monad List where
  xs >>= k = bindList xs k

  xs >> ys = thenList xs ys
  return x = [x]

instance Alternative List where
  empty = []
  (<|>) = (++)

instance Alternative Maybe where
  empty = Nothing
  Nothing <|> value = value
  value <|> _ = value

instance MonadPlus List

instance MonadPlus Maybe

instance Monad Maybe where
  mx >>= k = bindMaybe mx k

  mx >> my =
    case mx of
      Nothing -> Nothing
      Just _ -> my
  return = Just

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

-- | Lift a function to actions. Use only the 'Applicative' methods, as GHC
-- does. An instance can then define 'fmap' as 'liftA'.
liftA :: (Applicative f) => (a -> b) -> f a -> f b
liftA f a = pure f <*> a

-- | Lift a function of three arguments to actions.
-- Run the actions from left to right.
liftA3 :: (Applicative f) => (a -> b -> c -> d) -> f a -> f b -> f c -> f d
liftA3 f a b c = liftA2 f a b <*> c

-- | Apply the function in the second action to the value in the first action.
-- Run the effects of the first action first.
(<**>) :: (Applicative f) => f a -> f (a -> b) -> f b
(<**>) = liftA2 (\value function -> function value)

infixl 4 <**>
