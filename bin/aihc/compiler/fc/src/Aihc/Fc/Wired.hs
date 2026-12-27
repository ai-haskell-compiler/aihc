{-# LANGUAGE OverloadedStrings #-}

-- | Wired GHC.Types names for System FC.
module Aihc.Fc.Wired
  ( wiredGhcTypes,
    isWiredGhcTypes,
    typeSynonym,
    typeConstructor,
    functionArrowConstructor,
    runtimeRepConstructor,
    levityConstructor,
    liftedRepName,
    unliftedRepName,
    equalityRep,
    ghcTypesModule,
    unboxedConstructorDecl,
    unboxedTupleArity,
    unboxedTupleDecl,
    unboxedSumDecls,
    maxUnboxedTupleArity,
    maxUnboxedSumArity,
    passTypeNames,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Prim.Wiring (unboxedSumDataConName, unboxedSumTyConName)
import Aihc.Resolve (PackageId (..))
import Aihc.Tc.Types (Unique (..))
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Read qualified as T

ghcTypesModule :: Text
ghcTypesModule = "GHC.Types"

-- | The empty tuple representation erases equality evidence.
equalityRep :: PackageId -> Type
equalityRep package =
  TyApp
    (TyCon (wiredGhcTypes package "TupleRep" SortDataConstructor))
    (TyApp (TyCon (wiredGhcTypes package "[]" SortDataConstructor)) (TyCon (runtimeRepConstructor package)))

wiredGhcTypes :: PackageId -> Text -> Sort -> Name
wiredGhcTypes package name sort =
  Name name sort (OriginTop package ghcTypesModule)

-- | Whether a name is 'wiredGhcTypes' of the package, the text and the
-- sort. The test makes no name, and the text decides most tests.
isWiredGhcTypes :: PackageId -> Text -> Sort -> Name -> Bool
isWiredGhcTypes package text sort name =
  nameText name == text
    && nameSort name == sort
    && case nameOrigin name of
      OriginTop namePackage moduleName' -> namePackage == package && moduleName' == ghcTypesModule
      OriginLocal {} -> False

typeSynonym :: PackageId -> Type
typeSynonym package =
  TyCon (wiredGhcTypes package "Type" SortSynonym)

typeConstructor :: PackageId -> Name
typeConstructor package =
  wiredGhcTypes package "TYPE" SortTypeConstructor

-- | The function arrow as a type constructor. A saturated application of
-- it is the function type.
functionArrowConstructor :: PackageId -> Name
functionArrowConstructor package =
  wiredGhcTypes package "(->)" SortTypeConstructor

runtimeRepConstructor :: PackageId -> Name
runtimeRepConstructor package =
  wiredGhcTypes package "RuntimeRep" SortTypeConstructor

levityConstructor :: PackageId -> Name
levityConstructor package =
  wiredGhcTypes package "Levity" SortTypeConstructor

liftedRepName :: PackageId -> Name
liftedRepName package =
  wiredGhcTypes package "LiftedRep" SortSynonym

unliftedRepName :: PackageId -> Name
unliftedRepName package =
  wiredGhcTypes package "UnliftedRep" SortSynonym

-- | The types and the constructors that a pass can put into a program that
-- does not name them. An example is the larger unboxed tuple that a pass
-- makes from two tuples. The pass first asks if the environment knows the
-- name.
--
-- A unit keeps the facts of these names from the interfaces that it
-- reads. A pass that asks for a name that is not here gets no fact from
-- the interfaces, unless the unit reaches the name in a different way.
-- The pass then does less, and no error shows it. When a pass makes a new
-- name, add the name here.
passTypeNames :: PackageId -> [Name]
passTypeNames package =
  [Name text SortTypeConstructor (OriginTop package "GHC.Prim") | text <- ["Int#", "Word#"]]
    <> [wiredGhcTypes package text SortDataConstructor | text <- ["IntRep", "WordRep", "BoxedRep", "Lifted", "TupleRep", ":", "[]"]]
    <> [wiredGhcTypes package "Type" SortSynonym, liftedRepName package, unliftedRepName package]
    <> [typeConstructor package, functionArrowConstructor package, runtimeRepConstructor package, levityConstructor package]
    <> [ wiredGhcTypes package ("Tuple" <> T.pack (show arity) <> "#") sort
       | arity <- [2 .. maxUnboxedTupleArity],
         sort <- [SortTypeConstructor, SortDataConstructor]
       ]

-- | The largest unboxed tuple that @GHC.Types@ declares.
maxUnboxedTupleArity :: Int
maxUnboxedTupleArity = 64

-- | The package and the arity of an unboxed tuple type or constructor of
-- @GHC.Types@, such as @Tuple3#@. Only the arities from 2 to
-- 'maxUnboxedTupleArity' are given: 'unboxedTupleDecl' builds those.
unboxedTupleArity :: Name -> Maybe (PackageId, Int)
unboxedTupleArity name =
  case nameOrigin name of
    OriginTop package moduleName
      | moduleName == ghcTypesModule,
        nameSort name == SortTypeConstructor || nameSort name == SortDataConstructor,
        Just digits <- T.stripSuffix "#" =<< T.stripPrefix "Tuple" (nameText name),
        Right (arity, "") <- T.decimal digits,
        arity >= 2,
        arity <= maxUnboxedTupleArity ->
          Just (package, arity)
    _ -> Nothing

-- | The declarations of the unboxed sums that a pass makes, and of the
-- empty unboxed tuple, which is the payload of an alternative without
-- fields.
unboxedSumDecls :: PackageId -> [TypeDecl]
unboxedSumDecls package = unboxedTupleDecl package 0 : map (unboxedSumDecl package) [2 .. maxUnboxedSumArity]

-- | The largest unboxed sum that a pass makes.
maxUnboxedSumArity :: Int
maxUnboxedSumArity = 4

-- | The declaration of the unboxed tuple or the unboxed sum with this type
-- or data constructor, when a pass can make it.
unboxedConstructorDecl :: Name -> Maybe TypeDecl
unboxedConstructorDecl name
  | Just (package, arity) <- unboxedTupleArity name = Just (unboxedTupleDecl package arity)
  | OriginTop package moduleName <- nameOrigin name,
    moduleName == ghcTypesModule,
    nameSort name == SortTypeConstructor || nameSort name == SortDataConstructor,
    nameText name == "Tuple0#" || "Sum" `T.isPrefixOf` nameText name =
      find (\declaration -> name `elem` (typeName declaration : map conName (typeCons declaration))) (unboxedSumDecls package)
  | otherwise = Nothing

-- | The declaration of an unboxed sum of an arity, as @GHC.Types@
-- declares it:
--
-- > data SumN# (a1 :: TYPE r1) ... (aN :: TYPE rN) = (# a1 | ... #) | ... | (# ... | aN #)
unboxedSumDecl :: PackageId -> Int -> TypeDecl
unboxedSumDecl package arity =
  TypeDecl
    { typeVis = Private,
      typeIsFamily = False,
      typeName = tyCon,
      typeBinders = reps <> values,
      typeResult = TyApp (TyCon (typeConstructor package)) sumRep,
      typeRoles = replicate (2 * arity) Representational,
      typeCons =
        [ ConDecl
            { conVis = Private,
              conName = wiredGhcTypes package (unboxedSumDataConName alternative arity) SortDataConstructor,
              conType = foldr TyForAll (TyFun (TyVar rep) sumRep (TyVar value) result) (reps <> values),
              conRepresentation = UnboxedSumConstructor alternative arity,
              conStrictFields = mempty
            }
        | (alternative, rep, value) <- zip3 [1 ..] repVariables valueVariables
        ]
    }
  where
    tyCon = wiredGhcTypes package (unboxedSumTyConName arity) SortTypeConstructor
    (repVariables, valueVariables, reps, values) = unboxedBinders package arity
    sumRep = TyApp (TyCon (wiredGhcTypes package "SumRep" SortDataConstructor)) (repList package repVariables)
    result = foldl TyApp (TyCon tyCon) (map TyVar (repVariables <> valueVariables))

-- | The representation variables and the value variables of an unboxed
-- tuple or sum of an arity, and their binders.
unboxedBinders :: PackageId -> Int -> ([Name], [Name], [Binder], [Binder])
unboxedBinders package arity =
  ( repVariables,
    valueVariables,
    [Binder name (TyCon (runtimeRepConstructor package)) | name <- repVariables],
    [Binder name (TyApp (TyCon (typeConstructor package)) (TyVar rep)) | (name, rep) <- zip valueVariables repVariables]
  )
  where
    variable prefix index = Name (prefix <> T.pack (show index)) SortTypeVariable (OriginLocal (Unique 0))
    repVariables = [variable "r" index | index <- [1 .. arity]]
    valueVariables = [variable "a" index | index <- [1 .. arity]]

-- | The type-level list of the given representation variables.
repList :: PackageId -> [Name] -> Type
repList package = foldr (TyApp . TyApp (TyApp cons runtimeRep) . TyVar) nil
  where
    runtimeRep = TyCon (runtimeRepConstructor package)
    cons = TyCon (wiredGhcTypes package ":" SortDataConstructor)
    nil = TyApp (TyCon (wiredGhcTypes package "[]" SortDataConstructor)) runtimeRep

-- | The declaration of an unboxed tuple of an arity, as @GHC.Types@
-- declares it:
--
-- > data TupleN# (a1 :: TYPE r1) ... (aN :: TYPE rN) = (# a1, ..., aN #)
--
-- A module that does not use a tuple has no header for it. A pass can
-- make a larger tuple, for example when a worker returns the fields of a
-- component of its result, so the passes use this declaration for such a
-- tuple.
unboxedTupleDecl :: PackageId -> Int -> TypeDecl
unboxedTupleDecl package arity =
  TypeDecl
    { typeVis = Private,
      typeIsFamily = False,
      typeName = tyCon,
      typeBinders = reps <> values,
      typeResult = TyApp (TyCon (typeConstructor package)) tupleRep,
      typeRoles = replicate (2 * arity) Representational,
      typeCons =
        [ ConDecl
            { conVis = Private,
              conName = con,
              conType = foldr TyForAll fields (reps <> values),
              conRepresentation = UnboxedTupleConstructor,
              conStrictFields = mempty
            }
        ]
    }
  where
    count = T.pack (show arity)
    tyCon = wiredGhcTypes package ("Tuple" <> count <> "#") SortTypeConstructor
    con = wiredGhcTypes package ("Tuple" <> count <> "#") SortDataConstructor
    (repVariables, valueVariables, reps, values) = unboxedBinders package arity
    tupleRep = TyApp (TyCon (wiredGhcTypes package "TupleRep" SortDataConstructor)) (repList package repVariables)
    result = foldl TyApp (TyCon tyCon) (map TyVar (repVariables <> valueVariables))
    -- Each arrow but the last returns a function, which is lifted.
    fields = foldr field result (zip3 [1 :: Int ..] repVariables valueVariables)
    field (index, rep, value) = TyFun (TyVar rep) (if index == arity then tupleRep else TyCon (liftedRepName package)) (TyVar value)
