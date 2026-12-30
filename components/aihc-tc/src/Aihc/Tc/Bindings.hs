{-# LANGUAGE OverloadedStrings #-}

-- | The top-level bindings and the diagnostics of a type-checked module.
--
-- This module reads the final syntax tree of "Aihc.Tc.Syntax".
module Aihc.Tc.Bindings
  ( moduleBindings,
    moduleDiagnostics,
    recStmtBinderNames,
    compStmtBinderNames,
  )
where

import Aihc.Tc.Annotations
import Aihc.Tc.Deriving.Context (typeTyVars)
import Aihc.Tc.Diagnostics (moduleDiagnostics)
import Aihc.Tc.Generate.Decl (TcBindingResult (..), defaultMethodName)
import Aihc.Tc.Syntax
import Aihc.Tc.Syntax.Binders
import Aihc.Tc.Types
import Aihc.Tc.Wiring (TcWiring, mkTcKinds)
import Control.Applicative ((<|>))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)

-- | The wiring names the constructors that built-in syntax declares, such
-- as @(,)@ or @[]@; the kind vocabulary follows from it.
moduleBindings :: TcWiring -> Module -> [TcBindingResult]
moduleBindings wiring modu =
  concatMap (declBindings wiring (mkTcKinds wiring) (resolvedModuleOrigin modu)) (moduleDecls modu)

declBindings :: TcWiring -> TcKinds -> (Text, Text) -> Decl -> [TcBindingResult]
declBindings wiring kinds origin decl =
  case decl of
    DeclSourceSpan _ inner -> declBindings wiring kinds origin inner
    DeclError _ inner -> declBindings wiring kinds origin inner
    DeclTc info inner ->
      typeBindings origin info inner <> declBindings wiring kinds origin inner
    DeclClass classDecl -> maybe [] (classBindings kinds origin) (classDeclTc classDecl)
    DeclInstance instanceDecl ->
      [ TcBindingResult (originTermKey origin (tcInstanceDictName instAnn)) (tcInstanceDictName instAnn) (tcInstanceDictType instAnn)
      | Just instAnn <- [instanceDeclTc instanceDecl]
      ]
    DeclTypeData dataDecl -> declBindings wiring kinds origin (DeclData dataDecl)
    DeclData dataDecl ->
      concatMap (dataConBindings wiring origin) (dataDeclConstructors dataDecl)
        <> concatMap (recordSelectorBindings origin) (dataDeclConstructors dataDecl)
    DeclNewtype newtypeDecl ->
      maybe [] (\constructor -> dataConBindings wiring origin constructor <> recordSelectorBindings origin constructor) (newtypeDeclConstructor newtypeDecl)
    DeclDataFamilyInst familyInst ->
      concatMap (dataConBindings wiring origin) (dataFamilyInstConstructors familyInst)
        <> concatMap (recordSelectorBindings origin) (dataFamilyInstConstructors familyInst)
    _ -> []

typeBindings :: (Text, Text) -> TcType -> Decl -> [TcBindingResult]
typeBindings origin declType decl =
  case decl of
    DeclValue (FunctionBind binder _) ->
      let (name, displayName) = binderBindingName binder
       in [TcBindingResult (originTermKey origin name) displayName declType]
    -- The declaration type of a pattern binding is the type of the
    -- whole pattern, thus each binder must give its own type. The
    -- binders of @(a, b) = ...@ do not have the type of the pair.
    DeclValue (PatternBind _ pat _) ->
      [ TcBindingResult (originTermKey origin name) displayName (fromMaybe declType (binderCheckedType binder))
      | binder <- patternBinderNames pat,
        let (name, displayName) = binderBindingName binder
      ]
    DeclTypeData dataDecl -> typeBindings origin declType (DeclData dataDecl)
    DeclData dataDecl ->
      let name = unqualifiedNameText (binderHeadName (dataDeclHead dataDecl))
       in [TcBindingResult (originTermKey origin name) name declType]
    DeclNewtype newtypeDecl ->
      let name = unqualifiedNameText (binderHeadName (newtypeDeclHead newtypeDecl))
       in [TcBindingResult (originTermKey origin name) name declType]
    DeclDataFamilyDecl familyDecl ->
      let name = unqualifiedNameText (binderHeadName (dataFamilyDeclHead familyDecl))
       in [TcBindingResult (originTermKey origin name) name declType]
    DeclForeign foreignDecl ->
      let name = unqualifiedNameText (foreignName foreignDecl)
          displayName = renderBinderName (foreignName foreignDecl)
       in [TcBindingResult (originTermKey origin name) displayName declType]
    _ -> []

classBindings :: TcKinds -> (Text, Text) -> TcClassAnnotation -> [TcBindingResult]
classBindings kinds origin classAnn =
  [ TcBindingResult (originTermKey origin (tcClassMethodName method)) (tcClassMethodName method) (tcClassMethodType method)
  | method <- tcClassMethods classAnn
  ]
    <> [ TcBindingResult (originTermKey origin (defaultMethodName (tcClassMethodName method))) (defaultMethodName (tcClassMethodName method)) (classDefaultWorkerType kinds classAnn method)
       | method <- tcClassMethods classAnn,
         tcClassMethodName method `elem` tcClassDefaultMethods classAnn
       ]

classDefaultWorkerType :: TcKinds -> TcClassAnnotation -> TcClassMethodAnnotation -> TcType
classDefaultWorkerType kinds classAnnotation method =
  case lookup (tcClassMethodName method) (tcClassDefaultSignatures classAnnotation) of
    Just signature
      | Just classPredicate <- constraintTypeToPred kinds (tcClassMethodDictType method) ->
          let (tyVars, body) = collectForAllTypes signature
              qualifiedBody =
                case body of
                  TcQualTy predicates result -> TcQualTy (classPredicate : predicates) result
                  result -> TcQualTy [classPredicate] result
           in foldr TcForAllTy qualifiedBody tyVars
    _ -> tcClassMethodType method

dataConBindings :: TcWiring -> (Text, Text) -> DataConDecl -> [TcBindingResult]
dataConBindings wiring origin dataConDecl =
  case dataConTc dataConDecl of
    Just ty ->
      [ TcBindingResult (originTermKey origin name) name ty
      | name <- map (dataConIdentityName wiring) (dataConIdentities dataConDecl)
      ]
    Nothing -> []

recordSelectorBindings :: (Text, Text) -> DataConDecl -> [TcBindingResult]
recordSelectorBindings origin declaration =
  case dataConTc declaration of
    Just ty -> selectorBindingsFromConstructorType ty declaration
    Nothing -> []
  where
    selectorBindingsFromConstructorType constructorType inner =
      let (typeVariables, qualifiedConstructor) = collectForAllTypes constructorType
          body =
            case qualifiedConstructor of
              TcQualTy _ result -> result
              result -> result
          (fieldTypes, resultType) = splitFunctionType body
          sourceFields = dataConSourceFields inner
          -- The constructor context and the existential variables do not
          -- reach the selector type. A field whose type mentions an
          -- existential variable has no selector. A kind variable of a
          -- universal variable, such as the runtime representation in
          -- @TExp (a :: TYPE r)@, is universal as well.
          universals = filter (`elem` closeOverKinds (typeTyVars resultType)) typeVariables
          closeOverKinds variables =
            let kindVariables = [variable | variable <- typeVariables, variable `notElem` variables, any (\universal -> variable `elem` typeTyVars (tvKind universal)) variables]
             in if null kindVariables then variables else closeOverKinds (variables <> kindVariables)
          selectorNames = recordSelectorNames [inner]
          -- 'registerRecordSelectors' put the checked selector type on the
          -- field name. It also covers a field whose existential variable
          -- an equality of the context fixes, and it is the type that the
          -- uses of the selector instantiate.
          checkedTypes = Map.fromList (concatMap fieldSelectorTypes (recordFieldsOf inner))
          computedType fieldType
            | all (\variable -> any (sameTyVar variable) universals) (typeTyVars fieldType) = Just (foldr TcForAllTy (TcFunTy resultType fieldType) universals)
            | otherwise = Nothing
       in [ TcBindingResult (originTermKey origin selector) selector selectorType
          | ((maybeLabel, _), fieldType) <- zip sourceFields fieldTypes,
            Just label <- [maybeLabel],
            let selector = Map.findWithDefault label label selectorNames,
            Just selectorType <- [Map.lookup label checkedTypes <|> computedType fieldType]
          ]

-- | The fields of a record constructor declaration.
recordFieldsOf :: DataConDecl -> [FieldDecl]
recordFieldsOf declaration =
  case declaration of
    DataConSourceSpan _ inner -> recordFieldsOf inner
    RecordCon _ _ _ _ fields -> fields
    GadtCon _ _ _ _ (GadtRecordBody fields _) -> fields
    _ -> []

-- | The type that the type checker put on a binder, when it has one.
binderCheckedType :: UnqualifiedName -> Maybe TcType
binderCheckedType name =
  tcBinderAnnType <$> unqualifiedNameTc name
