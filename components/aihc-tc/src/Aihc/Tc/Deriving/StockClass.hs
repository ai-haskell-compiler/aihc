{-# LANGUAGE OverloadedStrings #-}

-- | What stock deriving knows about each class it can derive.
--
-- Stock deriving asks the same four questions of every class: which
-- extension a source clause needs before it may name the class, what a
-- @deriving@ clause without a strategy means for a newtype, which library
-- names the generated method bodies mention, and which bodies to write.
-- The answers used to be four separate lists spread over the strategy
-- check, the context inference, and the generator, so a class added to one
-- and forgotten in another looked supported until the generator refused it.
--
-- One row per class answers all four here. The row names the methods to
-- write as a tag rather than as a function, so that this module stays below
-- the generator: a row whose tag is new does not compile until the
-- generator handles it.
--
-- Where each class lives is deliberately not stated here. The type checker
-- knows no library, so the package and the module of a class reach it
-- through the 'Aihc.Tc.Deriving.References.DerivingReferences' of the
-- configuration, and a name below is only a class once that table agrees.
module Aihc.Tc.Deriving.StockClass
  ( StockClass (..),
    StockMethods (..),
    StockObligations (..),
    NewtypeDefaulting (..),
    stockClasses,
    lookupStockClass,
    stockClassRequirement,
    stockClassMethodsOf,
    stockClassObligationsOf,
    generatesStockMethods,
    newtypeDefaultingOf,
  )
where

import Aihc.Parser.Syntax (Extension (..))
import Aihc.Tc.Deriving.Functorial (FunctionFields (..))
import Aihc.Tc.Deriving.References (DerivingReference, DerivingReferences (..), dataReferenceList, generic1TermReferences, genericTermReferences)
import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)

-- | Everything stock deriving knows about one class.
data StockClass = StockClass
  { -- | The name the class is written under, which is also its name in the
    -- class table of the configuration.
    stockClassName :: !Text,
    -- | The extension a source clause needs before it may derive the class.
    -- The six classes of the Haskell report need none.
    stockClassExtension :: !(Maybe Extension),
    -- | What a clause without an explicit strategy means at a newtype.
    stockClassNewtypeDefaulting :: !NewtypeDefaulting,
    -- | The shape of the context that a generated instance needs.
    stockClassObligations :: !StockObligations,
    -- | The method bodies the generator writes, or 'Nothing' for a class
    -- that is recognized as stock but not generated yet. A plan for such a
    -- class infers no context and reports that the class is not supported.
    stockClassMethods :: !(Maybe StockMethods),
    -- | The library names the generated bodies mention, as selectors into
    -- the reference table. A method of the class being derived needs no
    -- entry: the class says where its own methods live.
    stockClassReferences :: ![DerivingReferences -> DerivingReference]
  }

-- | Which bodies the generator writes for a class. The generator maps each
-- tag to the equations it builds, so the two cannot drift apart.
data StockMethods
  = StockEqMethods
  | StockOrdMethods
  | StockShowMethods
  | StockReadMethods
  | StockBoundedMethods
  | StockEnumMethods
  | StockIxMethods
  | StockLiftMethods
  | StockFunctorMethods
  | StockFoldableMethods
  | StockTraversableMethods
  | StockGenericMethods
  | StockGeneric1Methods
  | StockDataMethods
  deriving (Eq, Show)

-- | The shape of the context a derived instance needs.
data StockObligations
  = -- | The class at the type of every constructor field, which is what a
    -- body that visits each field in place needs.
    FieldObligations
  | -- | The class at every type that stands between a field and the last
    -- parameter of the datatype, which is what a body that hands nested
    -- positions to another instance needs. The instance head drops the
    -- parameter, so the fields are read against the remaining ones. The
    -- argument tells whether the class goes through function fields.
    FunctorialObligations !FunctionFields
  | -- | The obligations of a derived @Data@ instance, as GHC infers them:
    -- the field obligations, the superclasses at the derived head, and the
    -- class at each type argument of the head when all of them have kind
    -- 'Type'. The superclass @Typeable@ asks for @Typeable@ at each
    -- parameter, also at a parameter that no field uses. The class at each
    -- argument is for @dataCast1@ and @dataCast2@, which the generator
    -- writes when the arguments have kind 'Type'.
    DataObligations
  | -- | Nothing. A derived @Generic@ instance stands on its own: its
    -- representation names the field types but asks nothing of them.
    NoObligations
  deriving (Eq, Show)

-- | What a @deriving@ clause without a strategy selects at a newtype.
data NewtypeDefaulting
  = -- | Always coerce the instance of the representation type. GHC derives
    -- these through the newtype without asking for an extension, because
    -- the stock instance and the coerced one agree.
    NewtypeAlways
  | -- | Coerce the instance of the representation type when
    -- @GeneralizedNewtypeDeriving@ is on. The stock instance would differ,
    -- so a newtype without the extension derives it structurally, and a
    -- newtype whose representation has no instance falls back to stock.
    NewtypeWithGnd
  | -- | Never coerce: the clause means stock.
    NewtypeNever
  deriving (Eq, Show)

-- | Every class stock deriving knows, whether or not it generates code for
-- it. A class missing from this table is not stock, so @deriving stock@ of
-- it is an error and a bare clause falls to another mechanism.
stockClasses :: [StockClass]
stockClasses =
  [ (report "Eq" NewtypeAlways) {stockClassMethods = Just StockEqMethods, stockClassReferences = [derivingTrue, derivingFalse, derivingDataToTag, derivingIntLess]},
    (report "Ord" NewtypeAlways) {stockClassMethods = Just StockOrdMethods, stockClassReferences = [derivingLT, derivingEQ, derivingGT, derivingDataToTag, derivingIntLess]},
    (report "Show" NewtypeNever)
      { stockClassMethods = Just StockShowMethods,
        stockClassReferences = [derivingIntCon, derivingGreaterOrEqual, derivingCons]
      },
    (report "Read" NewtypeNever)
      { stockClassMethods = Just StockReadMethods,
        stockClassReferences =
          [ derivingIntCon,
            derivingBind,
            derivingThen,
            derivingReturn,
            derivingReadParens,
            derivingReadPrecContext,
            derivingReadStep,
            derivingReadAlternative,
            derivingReadFail,
            derivingReadExpect,
            derivingReadConstructor,
            derivingReadArgument,
            derivingReadRecordField,
            derivingReadSymRecordField,
            derivingReadRecordEnd,
            derivingLexemeIdent,
            derivingLexemeSymbol,
            derivingLexemePunc
          ]
      },
    (report "Bounded" NewtypeAlways) {stockClassMethods = Just StockBoundedMethods},
    (report "Enum" NewtypeWithGnd)
      { stockClassMethods = Just StockEnumMethods,
        stockClassReferences = [derivingIntCon, derivingTrue, derivingFalse, derivingGreaterOrEqual, derivingDataToTag]
      },
    (report "Ix" NewtypeAlways)
      { stockClassMethods = Just StockIxMethods,
        stockClassReferences = [derivingIntCon, derivingTrue, derivingFalse, derivingCons, derivingDataToTag, derivingIntLess, derivingIntMinus, derivingIntPlus, derivingIntTimes, derivingBind, derivingReturn]
      },
    (extension "Functor" DeriveFunctor NewtypeWithGnd)
      { stockClassObligations = FunctorialObligations FunctionFieldsMapped,
        stockClassMethods = Just StockFunctorMethods
      },
    (extension "Foldable" DeriveFoldable NewtypeWithGnd)
      { stockClassObligations = FunctorialObligations FunctionFieldsRejected,
        stockClassMethods = Just StockFoldableMethods
      },
    (extension "Traversable" DeriveTraversable NewtypeNever)
      { stockClassObligations = FunctorialObligations FunctionFieldsRejected,
        stockClassMethods = Just StockTraversableMethods,
        stockClassReferences = [derivingPure, derivingApply]
      },
    (extension "Data" DeriveDataTypeable NewtypeNever)
      { stockClassObligations = DataObligations,
        stockClassMethods = Just StockDataMethods,
        stockClassReferences = derivingIntCon : derivingIntPlus : derivingDataToTag : [select . derivingData | select <- dataReferenceList]
      },
    extension "Typeable" DeriveDataTypeable NewtypeNever,
    (extension "Generic" DeriveGeneric NewtypeNever)
      { stockClassObligations = NoObligations,
        stockClassMethods = Just StockGenericMethods,
        stockClassReferences = derivingUnsafeCoerce : [select . derivingGeneric | select <- genericTermReferences]
      },
    (extension "Generic1" DeriveGeneric NewtypeNever)
      { stockClassObligations = NoObligations,
        stockClassMethods = Just StockGeneric1Methods,
        stockClassReferences = derivingFmap : derivingUnsafeCoerce : [select . derivingGeneric | select <- genericTermReferences <> generic1TermReferences]
      },
    (extension "Lift" DeriveLift NewtypeNever)
      { stockClassMethods = Just StockLiftMethods,
        stockClassReferences =
          [ derivingBind,
            derivingPure,
            derivingLiftConE,
            derivingLiftAppE,
            derivingLiftDataConName,
            derivingLiftCodeCoerce
          ]
      }
  ]
  where
    report name defaulting = StockClass name Nothing defaulting FieldObligations Nothing []
    extension name required defaulting = (report name defaulting) {stockClassExtension = Just required}

-- | The row of a class, or 'Nothing' when stock deriving does not know it.
lookupStockClass :: Text -> Maybe StockClass
lookupStockClass className = find ((== className) . stockClassName) stockClasses

-- | The extension a stock clause for a class needs, in the shape the
-- strategy check reads it: the outer 'Maybe' says whether the class is
-- stock at all, the inner one whether it needs an extension.
stockClassRequirement :: Text -> Maybe (Maybe Extension)
stockClassRequirement className = stockClassExtension <$> lookupStockClass className

-- | The bodies to write for a class, or 'Nothing' when the generator has
-- none for it.
stockClassMethodsOf :: Text -> Maybe StockMethods
stockClassMethodsOf className = lookupStockClass className >>= stockClassMethods

-- | The context shape of a class, which only matters for a class the
-- generator writes bodies for.
stockClassObligationsOf :: Text -> Maybe StockObligations
stockClassObligationsOf className = stockClassObligations <$> lookupStockClass className

-- | Whether the generator writes an instance body for a class. A plan for
-- a class without one infers no context and generates nothing.
generatesStockMethods :: Text -> Bool
generatesStockMethods = isJust . stockClassMethodsOf

-- | What a clause without a strategy means at a newtype. A class outside
-- the table never coerces.
newtypeDefaultingOf :: Text -> NewtypeDefaulting
newtypeDefaultingOf className =
  maybe NewtypeNever stockClassNewtypeDefaulting (lookupStockClass className)
