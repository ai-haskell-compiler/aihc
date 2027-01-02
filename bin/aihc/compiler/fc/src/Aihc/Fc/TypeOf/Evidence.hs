-- | The equalities that evidence gives.
module Aihc.Fc.TypeOf.Evidence
  ( superClassFuel,
    evidenceConstructor,
    evidenceConstructorWith,
    isDictionaryType,
    dictionaryFields,
    canBeEquality,
    canGiveEquality,
    isEqualityDictionary,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf.Env (TypeEnv (..), isFamilyName, lookupHeaderType, typeHead)
import Aihc.Fc.TypeOf.Head (headCanReduce)
import Aihc.Fc.Wired
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | How many times one path through the superclasses of a dictionary can
-- have the same class. The type checker uses the same number.
superClassFuel :: Int
superClassFuel = 3

-- | The constructor of a dictionary type, if a field of it can be evidence
-- for an equality. The equality can also be in the dictionary of a
-- superclass. System FC does not show which fields are superclasses, so a
-- field with a variable at its head counts, as in a constraint tuple.
evidenceConstructor :: TypeEnv -> Name -> Maybe Name
evidenceConstructor env =
  evidenceConstructorWith (isEqualityDictionary env) (isFamilyName env) (\name -> Map.lookup name (teDataCons env)) (lookupHeaderType env)

-- | 'evidenceConstructor' with the tests for the equality dictionaries and
-- for the type families, the constructors of a type, and the headers.
evidenceConstructorWith :: (Name -> Bool) -> (Name -> Bool) -> (Name -> Maybe [Name]) -> (Name -> Maybe Type) -> Name -> Maybe Name
evidenceConstructorWith isEquality isFamily constructorsOf headerOf = search Set.empty
  where
    search seen name
      | isDictionaryType name,
        Set.notMember name seen,
        not (isEquality name),
        Just [constructor] <- constructorsOf name,
        Just header <- headerOf constructor,
        any (canHold (Set.insert name seen)) (snd (dictionaryFields header)) =
          Just constructor
      | otherwise = Nothing
    canHold seen field =
      case field of
        TyEq {} -> True
        TyVar {} -> True
        TyApp function _
          | hasVariableHead function -> True
        _ -> case typeHead field of
          Just name -> isEquality name || isFamily name || isJust (search seen name)
          Nothing -> False
    hasVariableHead ty =
      case ty of
        TyVar {} -> True
        TyApp function _ -> hasVariableHead function
        _ -> False

-- | Whether a name is the type of the dictionaries of a class.
isDictionaryType :: Name -> Bool
isDictionaryType name = nameSort name == SortTypeConstructor && "$Dict$" `T.isPrefixOf` nameText name

-- | The parameters and the types of the fields in the header of a
-- dictionary constructor.
dictionaryFields :: Type -> ([Name], [Type])
dictionaryFields header =
  case header of
    TyForAll binder body -> let (parameters, fields) = dictionaryFields body in (binderName binder : parameters, fields)
    TyFun _ _ field rest -> let (parameters, fields) = dictionaryFields rest in (parameters, field : fields)
    _ -> ([], [])

-- | Whether the reduction of a type can give an equality. The test reads
-- only the head of the type and reduces nothing. A scope has many
-- binders, and nearly all of them fail this test.
canBeEquality :: TypeEnv -> Type -> Bool
canBeEquality env ty =
  case ty of
    TyEq {} -> True
    _ -> headCanReduce env ty || maybe False (isEqualityDictionary env) (typeHead ty)

-- | Whether a value of the type can give an equality: the type is an
-- equality, or a dictionary with an equality in its fields.
canGiveEquality :: TypeEnv -> Type -> Bool
canGiveEquality env ty = canBeEquality env ty || isJust (evidenceConstructor env =<< typeHead ty)

-- | Whether a name is the dictionary type of the class @~@ or @~~@. A type
-- family can give such a constraint. With @Interpret ('Kon (~~) ':@: a
-- ':@: b) x = Interpret a x ~~ Interpret b x@ of @kind-generics@, the
-- evidence of the constraint is a dictionary and not a coercion.
isEqualityDictionary :: TypeEnv -> Name -> Bool
isEqualityDictionary env name =
  any (\text -> isWiredGhcTypes (tePrimPackage env) text SortTypeConstructor name) ["$Dict$~~", "$Dict$~"]
