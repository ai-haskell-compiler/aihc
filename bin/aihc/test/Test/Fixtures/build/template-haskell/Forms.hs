{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ViewPatterns #-}

-- | Quotes with constructs that the quote change did not have before,
-- and a splice that asks for the imports of its module.
module Forms (importedModules, quoteForms) where

import Data.Kind (Type)
import Helper (sixtySix)
import Language.Haskell.TH hiding (Type)
import Language.Haskell.TH.Syntax (Lift (..), Module (..), ModName (..), ModuleInfo (..))

-- | A description of each declaration and of the expression of the quotes.
-- The package mixed-types-num quotes a negation, and the package
-- singletons-base quotes a standalone kind signature.
quoteForms :: IO [String]
quoteForms = do
  declarations <-
    runQ
      [d|
        type Box :: Type -> Type
        data Box a = Box {-# UNPACK #-} !Int a
        type role Box nominal
        type family Pick a where
          Pick Int = Bool
        type Pair a = (a, a)
        pattern Boxed :: Int -> a -> Box a
        pattern Boxed n x = Box n x
        negated x = - x
        halves = (0.5,)
        |]
  expression <- runQ [|\(id -> y) -> mdo { rec { z <- pure y }; pure z }|]
  pure (map describe declarations <> [describeExpression expression])
  where
    describe declaration =
      case declaration of
        KiSigD name _ -> "kind signature " <> nameBase name
        DataD _ name _ _ [NormalC _ [(Bang SourceUnpack SourceStrict, _), _]] _ -> "data unpack " <> nameBase name
        RoleAnnotD name [NominalR] -> "role " <> nameBase name
        ClosedTypeFamilyD (TypeFamilyHead name _ _ _) [_] -> "family " <> nameBase name
        TySynD name _ _ -> "synonym " <> nameBase name
        PatSynSigD name _ -> "pattern signature " <> nameBase name
        PatSynD name (PrefixPatSyn [_, _]) ImplBidir _ -> "pattern " <> nameBase name
        FunD name [Clause [VarP _] (NormalB (AppE (VarE function) (VarE _))) []] -> nameBase name <> " " <> nameBase function
        ValD (VarP name) (NormalB (TupE [Just (LitE (RationalL value)), Nothing])) [] -> nameBase name <> " " <> show value
        _ -> "other"
    describeExpression expression =
      case expression of
        LamE [ViewP _ (VarP _)] (MDoE Nothing [RecS [BindS _ _], NoBindS _]) -> "view rec"
        _ -> "other"

-- | The modules that this module imports, and whether the module "Helper"
-- is in the package of this module. The package swizzle asks for the
-- imports of its module in this way.
importedModules :: ([String], Bool)
importedModules =
  $( do
       this@(Module own _) <- thisModule
       ModuleInfo imported <- reifyModule this
       lift (seq sixtySix [name | Module _ (ModName name) <- imported], or [package == own | Module package (ModName "Helper") <- imported])
   )
