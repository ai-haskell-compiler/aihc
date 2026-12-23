{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeData #-}
{-# LANGUAGE TypeFamilies #-}

-- | A module below "Helper". It has a splice of its own, so the splice
-- package of "Main" compiles a module with a splice.
module Lower (Commented, Fam (..), Holder (..), Holds (..), Index (..), Joined (..), Keeper (..), Kinded, Mode (..), Mood (..), Op (..), PolyFam (..), Signed (..), lowerCommented, lowerDocumented, lowerFile, lowerValue) where

import qualified Data.Kind as Kind
import Data.Proxy (Proxy)
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addModFinalizer)

data Mode = Fast | Slow

-- A splice of "Main" gets these documentation comments with getDoc. The
-- comments come from this source file, and not from a splice.

-- | The comment of the class.
class Commented a

-- | The comment of the instance.
instance Commented Mode

-- | The comment of the function.
lowerCommented ::
  -- | The comment of the first argument.
  Int ->
  Int
lowerCommented value = value

-- | A data family with one instance, for the reify of a splice in "Main".
data family Fam a

data instance Fam Int = FamInt Int Bool

-- | A class with an associated data family, for a declaration quote in
-- "Main".
class Holder a where
  data Held a

-- | A class with an associated type family, for the reify of a splice in
-- "Main". The first parameter of the family is the class parameter.
class Keeper (a :: Kind.Type) where
  type Kept a (b :: Kind.Type) :: Kind.Type

-- | A class with an associated family whose kind has the class variable,
-- for the reify of a splice in "Main".
class Joined a where
  type Join (x :: a) (y :: a) :: a

-- | A poly-kinded data family with an instance at the kind 'Type', for the
-- reify of a splice in "Main".
data family PolyFam (a :: k)

data instance PolyFam (a :: Kind.Type) = PolyFam

-- | A GADT constructor whose result type repeats a variable, for the
-- reify of a splice in "Main".
data Op s a where
  Get :: Op s s

-- | GADT constructors with a fixed index and with a free index, for the
-- reify of a splice in "Main".
data Index a where
  IndexInt :: Index Int
  IndexAny :: Index a

-- | A field with a promoted list, for the reify of a splice in "Main".
data Holds = Holds (Proxy '[True])

-- | A type data declaration, for the reify of a splice in "Main".
type data Mood = Calm

$( pure
     [ SigD (mkName "lowerValue") (ConT ''Int),
       ValD (VarP (mkName "lowerValue")) (NormalB (LitE (IntegerL 3))) []
     ]
 )

-- The splice package of "Main" uses the result of this splice from the
-- build of the program. Its copy of the module has a different file name.
$( do
     loc <- location
     pure
       [ SigD (mkName "lowerFile") (ConT ''String),
         ValD (VarP (mkName "lowerFile")) (NormalB (LitE (StringL (loc_filename loc)))) []
       ]
 )

-- A splice adds documentation to a declaration of its result. A splice of
-- "Main" gets the documentation with getDoc, as with GHC.
$( do
     let name = mkName "lowerDocumented"
     addModFinalizer (putDoc (DeclDoc name) "Documentation from Lower.")
     pure [SigD name (ConT ''Int), ValD (VarP name) (NormalB (LitE (IntegerL 4))) []]
 )

-- | A class with an associated type family, as the package data-bword
-- has. A splice of "Main" gives the instances of the family with
-- reifyInstances.
class Signed a where
  type SignedOf a

instance Signed Int where
  type SignedOf Int = Bool

instance Signed Char where
  type SignedOf Char = ()

-- | A family with a kind variable that only its result kind has. The
-- facts of its instances give the head of each instance in a kind
-- signature.
type family Kinded (a :: Kind.Type) :: k

type instance Kinded Int = Bool

type instance Kinded Char = 'False
