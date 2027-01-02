-- | The superclasses of a given constraint.
module Aihc.Tc.Solve.Congruence.SuperClass
  ( superClassFuel,
    mayExpandClass,
    expandedClasses,
    plainSuperClasses,
    classSubstitution,
  )
where

import Aihc.Tc.Condition (allM)
import Aihc.Tc.Env (ClassInfo (..))
import Aihc.Tc.Monad
import Aihc.Tc.Solve.Family (isTypeFamilyApplication)
import Aihc.Tc.Solve.KindMatch (matchInstanceKinds)
import Aihc.Tc.Types
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

-- | How many times one chain of superclasses can have the same class. GHC
-- uses the same number for givens (@-fgivens-expansion-fuel@).
superClassFuel :: Int
superClassFuel = 3

-- | Whether a search through the superclasses of a given can enter the
-- class. The list has the classes on the path to it. A class can be its own
-- superclass, so the path has each class at most 'superClassFuel' times.
mayExpandClass :: [TyCon] -> TyCon -> Bool
mayExpandClass visited tyCon = length (filter (== tyCon) visited) < superClassFuel

-- | The path of 'mayExpandClass' for the superclasses of the class. The
-- parts of a constraint tuple are smaller than the tuple, so a tuple does
-- not count.
expandedClasses :: TcKinds -> TyCon -> [TyCon] -> [TyCon]
expandedClasses kinds tyCon visited
  | isConstraintTupleTyCon kinds tyCon = visited
  | otherwise = tyCon : visited

-- | Whether each superclass of the class, at each depth, is a class with
-- a known type constructor. Such a class gives no equality and no stuck
-- constraint for any arguments, so the search of its superclasses can
-- stop. Most classes are of this type.
--
-- A superclass with an equality, a type family, or a type variable as its
-- head is not plain. The substitution of the class arguments can change
-- the form of such a superclass. The substitution does not change the form
-- of a class with a known type constructor, a quantified constraint, or an
-- implicit parameter.
--
-- The table of the current declaration keeps the answer for each class.
plainSuperClasses :: TcKinds -> TyCon -> ClassInfo -> TcM Bool
plainSuperClasses kinds tyCon info = do
  cached <- lookupPlainSuperClasses tyCon
  case cached of
    Just plain -> pure plain
    Nothing -> do
      plain <- onlyPlainSuperClasses kinds [tyCon] info
      recordPlainSuperClasses tyCon plain
      pure plain

-- | 'plainSuperClasses' without the table. The list has the classes that
-- the search already visited, because a superclass can refer back to its
-- class.
onlyPlainSuperClasses :: TcKinds -> [TyCon] -> ClassInfo -> TcM Bool
onlyPlainSuperClasses kinds visited info = allM plainSuperClass (ciSuperClassTypes info)
  where
    plainSuperClass declared =
      case constraintTypeToPred kinds declared of
        Just (ClassPred tyCon arguments)
          | tyCon `elem` visited -> pure True
          | otherwise -> do
              family <- isTypeFamilyApplication (TcTyCon tyCon arguments)
              if family
                then pure False
                else lookupClass tyCon >>= maybe (pure True) (onlyPlainSuperClasses kinds (tyCon : visited))
        Just QuantifiedPred {} -> pure True
        Just IParamPred {} -> pure True
        _ -> pure False

-- | The substitution of the class variables for a class at its arguments.
--
-- The superclass types and the field types can also mention the kind
-- variables of the class. @Forall (ComposeC \@k2 \@k1 p f)@ is such a
-- superclass, and a method binder can have the kind @k -> Type@. Thus the
-- substitution also has the kinds of the arguments.
classSubstitution :: ClassInfo -> [TcType] -> TcM (Map Unique TcType)
classSubstitution info arguments =
  fromMaybe visible <$> matchInstanceKinds (ciTyVars info) visible
  where
    visible = Map.fromList (zip (map tvUnique (ciTyVars info)) arguments)
