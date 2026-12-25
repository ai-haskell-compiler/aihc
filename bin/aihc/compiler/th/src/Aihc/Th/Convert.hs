{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | Convert the result of a splice to the surface syntax.
--
-- The input is the tree of "Aihc.Th.Wire". Its constructor names are the
-- names of the Template Haskell syntax tree, such as @AppE@ and @LitE@.
-- The output is the syntax that the parser gives, so name resolution and
-- the type checker handle the result of a splice as they handle source
-- text.
--
-- The conversion handles a subset of the expressions, the declarations,
-- the types, and the patterns. For a construct outside the subset, the
-- result is a message that names the construct.
module Aihc.Th.Convert
  ( expressionFromTree,
    nameFromTree,
    typeResultFromTree,
    patternResultFromTree,
    declarationsFromTree,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Parens (addDeclParens, addExprParens, addPatternParens, addTypeParens)
import Aihc.Parser.Syntax
import Aihc.Resolve.Types (GlobalName (..), PackageId (..), ResolutionNamespace (..), decodeExactText, exactNameText)
import Aihc.Th.Walk (gmapQ, gmapT)
import Aihc.Th.Wire (Tree (..))
import Control.Monad ((>=>))
import Data.Char (isAlpha, isDigit, isUpper)
import Data.Data (Data)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Ratio (denominator, numerator, (%))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Typeable (eqT, (:~:) (Refl))

-- | The expression of an @Exp@ tree.
expressionFromTree :: Tree -> Either Text Expr
expressionFromTree = fmap (addExprParens . captureTypeVariables) . expression

-- | The type of a @Type@ tree, the result of a type splice.
typeResultFromTree :: Tree -> Either Text Type
typeResultFromTree = fmap (addTypeParens . captureTypeVariables) . typeFromTree

-- | The pattern of a @Pat@ tree, for the position of a pattern splice.
patternResultFromTree :: Tree -> Either Text Pattern
patternResultFromTree = fmap addPatternParens . patternFromTree

-- | The declarations of a list of @Dec@ trees.
declarationsFromTree :: Tree -> Either Text [Decl]
declarationsFromTree tree = map (addDeclParens . captureTypeVariables) . plainMembers <$> declarations tree

-- | Remove the unique number of each data constructor that has the
-- occurrence name of a type of the same declarations. A declaration quote
-- makes such a constructor for @newtype T a = T a@. As in GHC, the code below
-- the splice finds the constructor by its occurrence name. A type constructor
-- with the unique name of the constructor becomes a promoted constructor.
--
-- Do the same for each record field. A declaration quote gives a unique name
-- to each field, and the text of a field is the label of the field. If two
-- fields have the same occurrence name, they keep their unique names.
plainMembers :: [Decl] -> [Decl]
plainMembers decls
  | Map.null plain = decls
  | otherwise = map go decls
  where
    plain = Map.fromList [(text, occurrence) | (text, occurrence) <- unique (concatMap (constructors constructorTexts) decls), occurrence `elem` typeNames] <> plainFields
    plainFields =
      Map.fromList
        [ (text, occurrence)
        | (occurrence, [text]) <- Map.toList (Set.toList <$> Map.fromListWith (<>) [(occurrenceOf text, Set.singleton text) | text <- concatMap (constructors fieldTexts) decls]),
          text /= occurrence
        ]
    unique texts = [(text, occurrence) | text <- texts, let occurrence = occurrenceOf text, occurrence /= text]
    occurrenceOf = fst . T.breakOn "#u"
    typeNames = concatMap typeName decls
    typeName decl =
      case decl of
        DeclData dataDecl -> [headText (dataDeclHead dataDecl)]
        DeclNewtype newtypeDecl -> [headText (newtypeDeclHead newtypeDecl)]
        DeclTypeSyn synonym -> [headText (typeSynHead synonym)]
        DeclClass classDecl -> [headText (classDeclHead classDecl)]
        _ -> []
    headText = unqualifiedNameText . binderHeadName
    constructors :: (DataConDecl -> [Text]) -> Decl -> [Text]
    constructors texts decl =
      case decl of
        DeclData dataDecl -> concatMap texts (dataDeclConstructors dataDecl)
        DeclNewtype newtypeDecl -> concatMap texts (newtypeDeclConstructor newtypeDecl)
        _ -> []
    fieldTexts dataCon =
      case dataCon of
        RecordCon _ _ _ fields -> concatMap (map unqualifiedNameText . fieldNames) fields
        GadtCon _ _ _ (GadtRecordBody fields _) -> concatMap (map unqualifiedNameText . fieldNames) fields
        _ -> []
    constructorTexts dataCon =
      case dataCon of
        PrefixCon _ _ name _ -> [unqualifiedNameText name]
        InfixCon _ _ _ name _ -> [unqualifiedNameText name]
        RecordCon _ _ name _ -> [unqualifiedNameText name]
        GadtCon _ _ names _ -> map unqualifiedNameText names
        _ -> []
    go :: forall value. (Data value) => value -> value
    go value
      | Just Refl <- eqT @value @Type =
          case value of
            TCon name Unpromoted | nameText name `Map.member` plain -> TCon (go name) Promoted
            TInfix left name Unpromoted right | nameText name `Map.member` plain -> TInfix (go left) (go name) Promoted (go right)
            _ -> gmapT go value
      | Just Refl <- eqT @value @Name = value {nameText = plainText (nameText value)}
      | Just Refl <- eqT @value @UnqualifiedName = value {unqualifiedNameText = plainText (unqualifiedNameText value)}
      | otherwise = gmapT go value
    plainText text = Map.findWithDefault text text plain

-- | A pragma, such as @INLINE@ or @SPECIALISE@, does not change the
-- meaning of the declarations. The conversion leaves it out.
declarations :: Tree -> Either Text [Decl]
declarations tree = list tree >>= mapM declaration . filter (not . isPragma)
  where
    isPragma item =
      case item of
        TreeNode "PragmaD" _ -> True
        _ -> False

declaration :: Tree -> Either Text Decl
declaration tree =
  case tree of
    TreeNode "SigD" [name, signature] -> DeclTypeSig . pure <$> binderFromTree name <*> typeFromTree signature
    TreeNode "KiSigD" [name, kind] -> DeclStandaloneKindSig <$> binderFromTree name <*> typeFromTree kind
    TreeNode "FunD" [name, clauses] -> DeclValue <$> (FunctionBind <$> binderFromTree name <*> (list clauses >>= mapM clause))
    -- A value with a variable pattern is a function with no arguments.
    TreeNode "ValD" [TreeNode "VarP" [name], body, locals] -> do
      binder <- binderFromTree name
      rhs <- rightSide body locals
      pure (DeclValue (FunctionBind binder [Match noSourceSpan MatchHeadPrefix [] rhs]))
    TreeNode "ValD" [pattern', body, locals] -> DeclValue <$> (PatternBind NoMultiplicityTag <$> patternFromTree pattern' <*> rightSide body locals)
    TreeNode "TySynInstD" [equation] -> DeclTypeFamilyInst <$> typeFamilyInstance equation
    TreeNode "TySynD" [name, binders, body] -> do
      head' <- PrefixBinderHead <$> binderFromTree name <*> (list binders >>= mapM typeVariableBinder)
      DeclTypeSyn . TypeSynDecl head' <$> typeFromTree body
    TreeNode "DataD" [context, name, binders, kind, constructors, clauses] -> do
      context' <- list context >>= mapM typeFromTree
      head' <- PrefixBinderHead <$> binderFromTree name <*> (list binders >>= mapM typeVariableBinder)
      kind' <- optional typeFromTree kind
      constructors' <- list constructors >>= mapM dataConstructor
      clauses' <- list clauses >>= mapM derivingClause
      pure (DeclData (DataDecl Nothing head' context' kind' constructors' clauses'))
    TreeNode "NewtypeD" [context, name, binders, kind, constructor', clauses] -> do
      context' <- list context >>= mapM typeFromTree
      head' <- PrefixBinderHead <$> binderFromTree name <*> (list binders >>= mapM typeVariableBinder)
      kind' <- optional typeFromTree kind
      constructor'' <- dataConstructor constructor'
      clauses' <- list clauses >>= mapM derivingClause
      pure (DeclNewtype (NewtypeDecl Nothing head' context' kind' (Just constructor'') clauses'))
    TreeNode "InfixD" [TreeNode "Fixity" [TreeInteger precedence, direction], namespace, name] -> do
      assoc <- case direction of
        TreeNode "InfixL" [] -> Right InfixL
        TreeNode "InfixR" [] -> Right InfixR
        TreeNode "InfixN" [] -> Right Infix
        _ -> unsupported "fixity direction" direction
      namespace' <- case namespace of
        TreeNode "NoNamespaceSpecifier" [] -> Right Nothing
        TreeNode "TypeNamespaceSpecifier" [] -> Right (Just IEEntityNamespaceType)
        TreeNode "DataNamespaceSpecifier" [] -> Right (Just IEEntityNamespaceData)
        _ -> unsupported "namespace specifier" namespace
      operator <- binderFromTree name
      pure (DeclFixity assoc namespace' (Just (fromInteger precedence)) [operator])
    TreeNode "OpenTypeFamilyD" [familyHead] -> DeclTypeFamilyDecl <$> typeFamilyDeclaration familyHead Nothing
    TreeNode "ClosedTypeFamilyD" [familyHead, equations] -> do
      equations' <- list equations >>= mapM typeFamilyEquation
      DeclTypeFamilyDecl <$> typeFamilyDeclaration familyHead (Just equations')
    TreeNode "DataFamilyD" [name, binders, kind] -> do
      head' <- PrefixBinderHead <$> binderFromTree name <*> (list binders >>= mapM typeVariableBinder)
      DeclDataFamilyDecl . DataFamilyDecl head' <$> optional typeFromTree kind
    TreeNode "DataInstD" _ -> DeclDataFamilyInst <$> dataFamilyInstance tree
    TreeNode "NewtypeInstD" _ -> DeclDataFamilyInst <$> dataFamilyInstance tree
    TreeNode "InstanceD" [overlap, context, instanceHead, members] -> do
      pragmas <- optional overlapPragma overlap
      context' <- list context >>= mapM typeFromTree
      instanceHead' <- typeFromTree instanceHead
      items <- list members >>= fmap concat . mapM instanceItem
      pure (DeclInstance (InstanceDecl (maybe [] pure pragmas) Nothing [] context' instanceHead' items))
    TreeNode "StandaloneDerivD" [strategy, context, instanceHead] -> do
      strategy' <- optional strategyFromTree strategy
      context' <- list context >>= mapM typeFromTree
      instanceHead' <- typeFromTree instanceHead
      pure (DeclStandaloneDeriving (StandaloneDerivingDecl strategy' [] Nothing [] context' instanceHead'))
    TreeNode "ClassD" [context, name, binders, dependencies, members] -> do
      context' <- list context >>= mapM typeFromTree
      className <- binderFromTree name
      binders' <- list binders >>= mapM typeVariableBinder
      dependencies' <- list dependencies >>= mapM functionalDependency
      items <- list members >>= fmap concat . mapM classItem
      pure (DeclClass (ClassDecl (if null context' then Nothing else Just context') (PrefixBinderHead className binders') dependencies' items))
    TreeNode "ForeignD" [foreign'] -> DeclForeign <$> foreignDeclaration foreign'
    -- A @type data@ declaration has no context and no deriving clauses.
    TreeNode "TypeDataD" [name, binders, kind, constructors] -> do
      head' <- PrefixBinderHead <$> binderFromTree name <*> (list binders >>= mapM typeVariableBinder)
      kind' <- optional typeFromTree kind
      constructors' <- list constructors >>= mapM dataConstructor
      pure (DeclTypeData (DataDecl Nothing head' [] kind' constructors' []))
    TreeNode "DefaultD" [types] -> DeclDefault <$> (list types >>= mapM typeFromTree)
    TreeNode "RoleAnnotD" [name, roles] -> (\name' roles' -> DeclRoleAnnotation (RoleAnnotation name' roles')) <$> binderFromTree name <*> (list roles >>= mapM role)
    TreeNode "PatSynD" [name, arguments, direction, pattern'] -> do
      name' <- binderFromTree name
      arguments' <- patternSynonymArguments arguments
      direction' <- patternSynonymDirection direction
      pattern'' <- patternFromTree pattern'
      pure (DeclPatSyn (PatSynDecl name' arguments' pattern'' direction'))
    TreeNode "PatSynSigD" [name, signature] -> DeclPatSynSig . pure <$> binderFromTree name <*> typeFromTree signature
    -- The name of an implicit parameter has no question mark in Template
    -- Haskell. The surface syntax keeps the question mark.
    TreeNode "ImplicitParamBindD" [TreeString name, value] -> (\value' -> DeclImplicitParam ("?" <> name) value' Nothing) <$> expression value
    _ -> unsupported "declaration" tree
  where
    -- The overlap mode of an instance becomes the pragma of the mode.
    overlapPragma mode =
      case mode of
        TreeNode "Overlapping" [] -> Right (pragma Overlapping "OVERLAPPING")
        TreeNode "Overlappable" [] -> Right (pragma Overlappable "OVERLAPPABLE")
        TreeNode "Overlaps" [] -> Right (pragma Overlaps "OVERLAPS")
        TreeNode "Incoherent" [] -> Right (pragma Incoherent "INCOHERENT")
        _ -> unsupported "overlap mode" mode
    pragma mode text = Pragma (PragmaInstanceOverlap mode) ("{-# " <> text <> " #-}")
    role roleTree =
      case roleTree of
        TreeNode "NominalR" [] -> Right RoleNominal
        TreeNode "RepresentationalR" [] -> Right RoleRepresentational
        TreeNode "PhantomR" [] -> Right RolePhantom
        TreeNode "InferR" [] -> Right RoleInfer
        _ -> unsupported "role" roleTree
    patternSynonymArguments arguments =
      case arguments of
        TreeNode "PrefixPatSyn" [names] -> PatSynPrefixArgs <$> (list names >>= mapM variableText)
        TreeNode "InfixPatSyn" [left, right] -> PatSynInfixArgs <$> variableText left <*> variableText right
        TreeNode "RecordPatSyn" [names] -> PatSynRecordArgs <$> (list names >>= mapM variableText)
        _ -> unsupported "pattern synonym arguments" arguments
    patternSynonymDirection direction =
      case direction of
        TreeNode "Unidir" [] -> Right PatSynUnidirectional
        TreeNode "ImplBidir" [] -> Right PatSynBidirectional
        TreeNode "ExplBidir" [clauses] -> PatSynExplicitBidirectional <$> (list clauses >>= mapM clause)
        _ -> unsupported "pattern synonym direction" direction
    -- A pragma in an instance, such as @INLINE@, does not change the
    -- meaning of the instance. The conversion leaves it out.
    instanceItem item =
      case item of
        TreeNode "SigD" [name, signature] -> (\binder signature' -> [InstanceItemTypeSig [binder] signature']) <$> methodBinder name <*> typeFromTree signature
        TreeNode "PragmaD" _ -> Right []
        TreeNode "TySynInstD" [equation] -> pure . InstanceItemTypeFamilyInst <$> typeFamilyInstance equation
        TreeNode "DataInstD" _ -> pure . InstanceItemDataFamilyInst <$> dataFamilyInstance item
        TreeNode "NewtypeInstD" _ -> pure . InstanceItemDataFamilyInst <$> dataFamilyInstance item
        _ -> do
          member <- declaration item
          case (member, item) of
            (DeclValue (FunctionBind _ matches), TreeNode "FunD" [name, _]) -> (\binder -> [InstanceItemBind (FunctionBind binder matches)]) <$> methodBinder name
            -- A value with a variable pattern is also a method binding.
            (DeclValue (FunctionBind _ matches), TreeNode "ValD" [TreeNode "VarP" [name], _, _]) -> (\binder -> [InstanceItemBind (FunctionBind binder matches)]) <$> methodBinder name
            (DeclValue binding, _) -> Right [InstanceItemBind binding]
            (DeclFixity assoc namespace precedence operators, _) -> Right [InstanceItemFixity assoc namespace precedence operators]
            _ -> unsupported "instance member" item
    -- The binder of a method keeps the package and the module of a bound
    -- name in its text. The method name of such a binder does not have to
    -- be in scope, as with GHC.
    methodBinder name = do
      Name {nameType, nameText} <- nameFromTree name
      Right (mkUnqualifiedName nameType nameText)
    -- A pragma in a class, such as @MINIMAL@, does not change the meaning
    -- of the class. The conversion leaves it out.
    classItem item =
      case item of
        TreeNode "SigD" [name, signature] -> (\binder signature' -> [ClassItemTypeSig [binder] signature']) <$> binderFromTree name <*> typeFromTree signature
        TreeNode "DefaultSigD" [name, signature] -> (\binder signature' -> [ClassItemDefaultSig binder signature']) <$> binderFromTree name <*> typeFromTree signature
        TreeNode "PragmaD" _ -> Right []
        _ -> do
          member <- declaration item
          case member of
            DeclValue binding -> Right [ClassItemDefault binding]
            DeclFixity assoc namespace precedence operators -> Right [ClassItemFixity assoc namespace precedence operators]
            -- An associated type family, an associated data family, and
            -- a default instance of an associated type family.
            DeclTypeFamilyDecl familyDecl -> Right [ClassItemTypeFamilyDecl familyDecl]
            DeclDataFamilyDecl familyDecl -> Right [ClassItemDataFamilyDecl familyDecl]
            DeclTypeFamilyInst familyInst -> Right [ClassItemDefaultTypeInst familyInst]
            _ -> unsupported "class member" item
    functionalDependency dependency =
      case dependency of
        TreeNode "FunDep" [determiners, determined] -> do
          determiners' <- list determiners >>= mapM variableText
          determined' <- list determined >>= mapM variableText
          pure (FunctionalDependency noSourceSpan determiners' determined')
        _ -> unsupported "functional dependency" dependency
    variableText = fmap unqualifiedNameText . binderFromTree
    -- The head of a type family declaration. The result can have a kind,
    -- or a variable with an optional injectivity annotation. An open
    -- family has no equations.
    typeFamilyDeclaration familyHead equations =
      case familyHead of
        TreeNode "TypeFamilyHead" [name, binders, result, injectivity] -> do
          familyName <- binderFromTree name
          binders' <- list binders >>= mapM typeVariableBinder
          injectivity' <- optional familyInjectivity injectivity
          result' <- familyResult result injectivity'
          pure
            TypeFamilyDecl
              { typeFamilyDeclHeadForm = TypeHeadPrefix,
                typeFamilyDeclExplicitFamilyKeyword = True,
                typeFamilyDeclHead = TCon (qualifyName Nothing familyName) Unpromoted,
                typeFamilyDeclParams = binders',
                typeFamilyDeclResultSig = result',
                typeFamilyDeclEquations = equations
              }
        _ -> unsupported "type family head" familyHead
    familyResult result injectivity =
      case (result, injectivity) of
        (TreeNode "NoSig" [], Nothing) -> Right Nothing
        (TreeNode "KindSig" [kind], Nothing) -> Just . TypeFamilyKindSig <$> typeFromTree kind
        (TreeNode "TyVarSig" [variable], Nothing) -> Just . TypeFamilyTyVarSig <$> typeVariableBinder variable
        (TreeNode "TyVarSig" [variable], Just annotation) -> Just . (`TypeFamilyInjectiveSig` annotation) <$> typeVariableBinder variable
        _ -> unsupported "type family result" result
    familyInjectivity annotation =
      case annotation of
        TreeNode "InjectivityAnn" [result, determined] -> do
          result' <- variableText result
          determined' <- list determined >>= mapM variableText
          pure (TypeFamilyInjectivity noSourceSpan result' determined')
        _ -> unsupported "injectivity annotation" annotation
    -- An equation of a closed type family has the same form as a type
    -- family instance.
    typeFamilyEquation equation = do
      TypeFamilyInst binders headForm left right <- typeFamilyInstance equation
      pure (TypeFamilyEq noSourceSpan binders headForm left right)
    -- The left side of an equation is the family applied to its arguments.
    -- The binders of an explicit @forall@ come first.
    typeFamilyInstance equation =
      case equation of
        TreeNode "TySynEqn" [binders, left, right] -> do
          binders' <- optional (list >=> mapM typeVariableBinder) binders
          left' <- typeFromTree left
          right' <- typeFromTree right
          pure (TypeFamilyInst (fromMaybe [] binders') TypeHeadPrefix left' right')
        _ -> unsupported "type family equation" equation
    -- A data family instance has no context in the surface syntax. GHC
    -- also does not accept a context there.
    dataFamilyInstance instanceTree =
      case instanceTree of
        TreeNode "DataInstD" [context, binders, left, kind, constructors, clauses] -> do
          list context >>= noContext
          familyInstance False binders left kind (list constructors >>= mapM dataConstructor) clauses
        TreeNode "NewtypeInstD" [context, binders, left, kind, constructor', clauses] -> do
          list context >>= noContext
          familyInstance True binders left kind (pure <$> dataConstructor constructor') clauses
        _ -> unsupported "data family instance" instanceTree
      where
        noContext context =
          case context of
            [] -> Right ()
            first : _ -> unsupported "data family instance context" first
        familyInstance isNewtype binders left kind constructors clauses = do
          binders' <- optional (list >=> mapM typeVariableBinder) binders
          left' <- typeFromTree left
          kind' <- optional typeFromTree kind
          constructors' <- constructors
          clauses' <- list clauses >>= mapM derivingClause
          pure (DataFamilyInst isNewtype (fromMaybe [] binders') left' kind' constructors' clauses')
    clause clauseTree =
      case clauseTree of
        TreeNode "Clause" [patterns, body, locals] -> Match noSourceSpan MatchHeadPrefix <$> (list patterns >>= mapM patternFromTree) <*> rightSide body locals
        _ -> unsupported "clause" clauseTree

-- | A foreign import or a foreign export. The entity text has the same
-- meaning as the string of the declaration in the source text. An empty
-- entity text gives the Haskell name as the entity, as with GHC.
foreignDeclaration :: Tree -> Either Text ForeignDecl
foreignDeclaration tree =
  case tree of
    TreeNode "ImportF" [convention, safety, TreeString entity, name, signature] -> do
      safety' <- case safety of
        TreeNode "Safe" [] -> Right Safe
        TreeNode "Unsafe" [] -> Right Unsafe
        TreeNode "Interruptible" [] -> Right Interruptible
        _ -> unsupported "foreign call safety" safety
      declaration' ForeignImport convention (Just safety') (importEntity (T.strip entity)) name signature
    TreeNode "ExportF" [convention, TreeString entity, name, signature] ->
      declaration' ForeignExport convention Nothing (exportEntity (T.strip entity)) name signature
    _ -> unsupported "foreign declaration" tree
  where
    declaration' direction convention safety entity name signature = do
      convention' <- case convention of
        TreeNode "CCall" [] -> Right CCall
        TreeNode "CApi" [] -> Right CApi
        TreeNode "StdCall" [] -> Right StdCall
        TreeNode "Prim" [] -> Right CPrim
        TreeNode "JavaScript" [] -> Right JavaScript
        _ -> unsupported "calling convention" convention
      ForeignDecl direction convention' safety entity <$> binderFromTree name <*> typeFromTree signature
    importEntity entity
      | T.null entity = ForeignEntityOmitted
      | entity == "dynamic" = ForeignEntityDynamic
      | entity == "wrapper" = ForeignEntityWrapper
      | entity == "static" = ForeignEntityStatic Nothing
      | Just rest <- T.stripPrefix "static " entity = ForeignEntityStatic (Just rest)
      | entity == "&" = ForeignEntityAddress Nothing
      | Just rest <- T.stripPrefix "&" entity = ForeignEntityAddress (Just rest)
      | otherwise = ForeignEntityNamed entity
    exportEntity entity
      | T.null entity = ForeignEntityOmitted
      | otherwise = ForeignEntityNamed entity

-- | A data constructor. A @ForallC@ gives the binders and the context of
-- the constructor in it.
dataConstructor :: Tree -> Either Text DataConDecl
dataConstructor tree =
  case tree of
    TreeNode "ForallC" [binders, context, inner] -> do
      binders' <- list binders >>= mapM typeVariableBinder
      context' <- list context >>= mapM typeFromTree
      inner' <- dataConstructor inner
      -- A nested @ForallC@ adds its binders and its context after the
      -- binders and the context of the outer one.
      case inner' of
        PrefixCon innerBinders innerContext name fields -> Right (PrefixCon (binders' <> innerBinders) (context' <> innerContext) name fields)
        InfixCon innerBinders innerContext left name right -> Right (InfixCon (binders' <> innerBinders) (context' <> innerContext) left name right)
        RecordCon innerBinders innerContext name fields -> Right (RecordCon (binders' <> innerBinders) (context' <> innerContext) name fields)
        GadtCon telescopes innerContext names body -> Right (GadtCon ([ForallTelescope ForallInvisible binders' | not (null binders')] <> telescopes) (context' <> innerContext) names body)
        _ -> unsupported "nested constructor quantification" inner
    TreeNode "NormalC" [name, fields] -> PrefixCon [] [] <$> binderFromTree name <*> (list fields >>= mapM strictField)
    TreeNode "RecC" [name, fields] -> RecordCon [] [] <$> binderFromTree name <*> (list fields >>= mapM fieldDecl)
    TreeNode "InfixC" [left, name, right] -> InfixCon [] [] <$> strictField left <*> binderFromTree name <*> strictField right
    TreeNode "GadtC" [names, fields, result] -> do
      names' <- list names >>= mapM binderFromTree
      fields' <- list fields >>= mapM strictField
      GadtCon [] [] names' . GadtPrefixBody [(field, ArrowUnrestricted) | field <- fields'] <$> typeFromTree result
    TreeNode "RecGadtC" [names, fields, result] -> do
      names' <- list names >>= mapM binderFromTree
      fields' <- list fields >>= mapM fieldDecl
      GadtCon [] [] names' . GadtRecordBody fields' <$> typeFromTree result
    _ -> unsupported "constructor" tree
  where
    fieldDecl fieldTree =
      case fieldTree of
        TreeNode "(,,)" [name, bang, content] -> do
          name' <- binderFromTree name
          FieldDecl noSourceSpan [name'] Nothing <$> strictField (TreeNode "(,)" [bang, content])
        _ -> unsupported "record field" fieldTree

-- | A field type of a constructor, with its strictness and its unpack
-- pragma.
strictField :: Tree -> Either Text BangType
strictField tree =
  case tree of
    TreeNode "(,)" [TreeNode "Bang" [TreeNode unpackedness [], TreeNode strictness []], content] -> do
      pragmas <- case unpackedness of
        "NoSourceUnpackedness" -> Right []
        "SourceUnpack" -> Right [Pragma (PragmaUnpack UnpackPragma) "{-# UNPACK #-}"]
        "SourceNoUnpack" -> Right [Pragma (PragmaUnpack NoUnpackPragma) "{-# NOUNPACK #-}"]
        _ -> unsupported "unpackedness" (TreeNode unpackedness [])
      (strict, lazy) <- case strictness of
        "NoSourceStrictness" -> Right (False, False)
        "SourceStrict" -> Right (True, False)
        "SourceLazy" -> Right (False, True)
        _ -> unsupported "strictness" (TreeNode strictness [])
      BangType noSourceSpan pragmas strict lazy <$> typeFromTree content
    _ -> unsupported "field type" tree

-- | A @deriving@ clause, with its strategy.
derivingClause :: Tree -> Either Text DerivingClause
derivingClause tree =
  case tree of
    TreeNode "DerivClause" [strategy, classes] -> DerivingClause <$> optional strategyFromTree strategy <*> (Right <$> (list classes >>= mapM typeFromTree))
    _ -> unsupported "deriving clause" tree

-- | The strategy of a @deriving@ clause or of a standalone deriving
-- declaration.
strategyFromTree :: Tree -> Either Text DerivingStrategy
strategyFromTree strategy =
  case strategy of
    TreeNode "StockStrategy" [] -> Right DerivingStock
    TreeNode "AnyclassStrategy" [] -> Right DerivingAnyclass
    TreeNode "NewtypeStrategy" [] -> Right DerivingNewtype
    TreeNode "ViaStrategy" [via] -> DerivingVia <$> typeFromTree via
    _ -> unsupported "deriving strategy" strategy

-- | The right side of a binding or of a case alternative, from its body
-- and its local declarations.
rightSide :: Tree -> Tree -> Either Text (Rhs Expr)
rightSide body locals = do
  locals' <- declarations locals
  let localDecls = if null locals' then Nothing else Just locals'
  case body of
    TreeNode "NormalB" [value] -> (\value' -> UnguardedRhs noSourceSpan value' localDecls) <$> expression value
    TreeNode "GuardedB" [guarded] -> (\branches -> GuardedRhss noSourceSpan branches localDecls) <$> (list guarded >>= mapM guardedValue)
    _ -> unsupported "body" body

-- | A guard and its value, from a @(Guard, Exp)@ tree.
guardedValue :: Tree -> Either Text (GuardedRhs Expr)
guardedValue tree =
  case tree of
    TreeNode "(,)" [TreeNode "NormalG" [condition], value] -> (\condition' value' -> GuardedRhs noSourceSpan [GuardExpr condition'] value') <$> expression condition <*> expression value
    TreeNode "(,)" [TreeNode "PatG" [statements], value] -> GuardedRhs noSourceSpan <$> (list statements >>= mapM qualifier) <*> expression value
    _ -> unsupported "guard" tree
  where
    qualifier statement =
      case statement of
        TreeNode "BindS" [pattern', value] -> GuardPat <$> patternFromTree pattern' <*> expression value
        TreeNode "LetS" [locals] -> GuardLet <$> declarations locals
        TreeNode "NoBindS" [condition] -> GuardExpr <$> expression condition
        _ -> unsupported "guard statement" statement

-- | The type of a @Type@ tree. An application of the arrow, the list, or a
-- tuple constructor to all its arguments becomes the syntax of that type.
typeFromTree :: Tree -> Either Text Type
typeFromTree tree =
  case typeApplication tree [] of
    (TreeNode "ArrowT" [], [argument, result]) -> TFun ArrowUnrestricted <$> typeFromTree argument <*> typeFromTree result
    (TreeNode "ListT" [], [element]) -> (\element' -> TList Unpromoted [element']) <$> typeFromTree element
    (TreeNode "TupleT" [TreeInteger size], fields)
      | toInteger (length fields) == size -> TTuple Boxed Unpromoted <$> mapM typeFromTree fields
    -- A built-in constructor with fewer arguments than its arity is a
    -- prefix constructor, as in @Functor []@ or @(,) a@.
    (TreeNode "ArrowT" [], arguments) -> foldl TApp (TBuiltinCon BuiltinArrow Unpromoted) <$> mapM typeFromTree arguments
    (TreeNode "ListT" [], arguments) -> foldl TApp (TBuiltinCon BuiltinList Unpromoted) <$> mapM typeFromTree arguments
    (TreeNode "TupleT" [TreeInteger size], arguments)
      | size == 0 -> foldl TApp (TTuple Boxed Unpromoted []) <$> mapM typeFromTree arguments
      | size >= 2 -> foldl TApp (TBuiltinCon (BuiltinTuple Boxed (fromInteger size)) Unpromoted) <$> mapM typeFromTree arguments
    (TreeNode "ConT" [name], arguments)
      | Just special <- specialName name -> foldl TApp (specialType special) <$> mapM typeFromTree arguments
      | otherwise -> foldl TApp . (`TCon` Unpromoted) <$> nameFromTree name <*> mapM typeFromTree arguments
    (TreeNode "VarT" [name], arguments) -> foldl TApp . TVar <$> binderFromTree name <*> mapM typeFromTree arguments
    (TreeNode "PromotedT" [name], arguments) -> foldl TApp . (`TCon` Promoted) <$> nameFromTree name <*> mapM typeFromTree arguments
    (TreeNode "ParensT" [inner], arguments) -> foldl TApp . TParen <$> typeFromTree inner <*> mapM typeFromTree arguments
    (TreeNode "SigT" [inner, kind], arguments) -> foldl TApp . TParen <$> (TKindSig <$> typeFromTree inner <*> typeFromTree kind) <*> mapM typeFromTree arguments
    -- A visible kind application @t \@k@, as the defunctionalization
    -- splices of @singletons-th@ give it. The kind can be a wildcard.
    (TreeNode "AppKindT" [inner, kind], arguments) -> foldl TApp <$> (TTypeApp <$> typeFromTree inner <*> typeFromTree kind) <*> mapM typeFromTree arguments
    (TreeNode "WildCardT" [], []) -> Right TWildcard
    (TreeNode "LitT" [value], []) -> TTypeLit <$> typeLiteral value
    -- An unboxed tuple type and an unboxed sum type.
    (TreeNode "UnboxedTupleT" [TreeInteger size], fields)
      | toInteger (length fields) == size -> TTuple Unboxed Unpromoted <$> mapM typeFromTree fields
      | otherwise -> foldl TApp (TBuiltinCon (BuiltinTuple Unboxed (fromInteger size)) Unpromoted) <$> mapM typeFromTree fields
    (TreeNode "UnboxedSumT" [TreeInteger size], alternatives)
      | toInteger (length alternatives) == size -> TUnboxedSum <$> mapM typeFromTree alternatives
    -- A function type with a multiplicity, as @a %m -> b@.
    (TreeNode "MulArrowT" [], [multiplicity, argument, result]) -> TFun . ArrowExplicit <$> typeFromTree multiplicity <*> typeFromTree argument <*> typeFromTree result
    -- The name of an implicit parameter has no question mark in Template
    -- Haskell.
    (TreeNode "ImplicitParamT" [TreeString name, inner], []) -> TParen . TImplicitParam ("?" <> name) <$> typeFromTree inner
    -- Template Haskell gives a chain of @UInfixT@ with no fixity, as a
    -- chain of @UInfixE@. Name resolution gives the fixity to the chain.
    (TreeNode "UInfixT" [_, _, _], arguments) -> foldl TApp <$> unresolvedTypeChain Unpromoted tree' <*> mapM typeFromTree arguments
    (TreeNode "PromotedUInfixT" [_, _, _], arguments) -> foldl TApp <$> unresolvedTypeChain Promoted tree' <*> mapM typeFromTree arguments
    (TreeNode "ForallT" [binders, context, body], []) -> do
      binders' <- list binders >>= mapM typeVariableBinder
      context' <- list context >>= mapM typeFromTree
      body' <- typeFromTree body
      let qualified = if null context' then body' else TContext context' body'
      pure (if null binders' then qualified else TForall (ForallTelescope ForallInvisible binders') qualified)
    -- An equality with its two sides is an infix type, as GHC prints it.
    -- The resolver gives @~@ its built-in meaning.
    (TreeNode "EqualityT" [], [left, right]) -> (\left' right' -> TParen (TInfix left' equality Unpromoted right')) <$> typeFromTree left <*> typeFromTree right
    (TreeNode "EqualityT" [], arguments) -> foldl TApp (TCon equality Unpromoted) <$> mapM typeFromTree arguments
    -- An infix type, as @f :.: g@. Template Haskell has resolved the
    -- operator fixity, so the parentheses keep the grouping.
    (TreeNode "InfixT" [left, operator, right], arguments) -> foldl TApp . TParen <$> infixType Unpromoted left operator right <*> mapM typeFromTree arguments
    (TreeNode "PromotedInfixT" [left, operator, right], arguments) -> foldl TApp . TParen <$> infixType Promoted left operator right <*> mapM typeFromTree arguments
    (TreeNode "ForallVisT" [binders, body], []) -> TForall . ForallTelescope ForallVisible <$> (list binders >>= mapM typeVariableBinder) <*> typeFromTree body
    -- A promoted list. A cons onto a promoted list literal becomes one
    -- literal, as in the source text @'[a, b]@.
    (TreeNode "PromotedNilT" [], []) -> Right (TList Promoted [])
    (TreeNode "PromotedTupleT" [TreeInteger size], fields)
      | toInteger (length fields) == size -> TTuple Boxed Promoted <$> mapM typeFromTree fields
    (TreeNode "PromotedConsT" [], [first, rest]) -> do
      first' <- typeFromTree first
      rest' <- typeFromTree rest
      pure $ case rest' of
        TList Promoted items -> TList Promoted (first' : items)
        _ -> TParen (TInfix first' cons Promoted rest')
    -- A promoted cons or tuple constructor with fewer arguments than its
    -- arity is a prefix constructor, as in @'(:) x@. The defunctionalization
    -- splices of singletons-th give these forms.
    (TreeNode "PromotedConsT" [], arguments) -> foldl TApp (TBuiltinCon BuiltinCons Promoted) <$> mapM typeFromTree arguments
    (TreeNode "PromotedTupleT" [TreeInteger size], arguments)
      | size >= 2 -> foldl TApp (TBuiltinCon (BuiltinTuple Boxed (fromInteger size)) Promoted) <$> mapM typeFromTree arguments
    -- Each other head with arguments, as @_ a@ or @(forall a. f a) b@.
    -- The head has parentheses, and the arguments apply to it.
    (other, arguments@(_ : _)) -> foldl TApp . TParen <$> typeFromTree other <*> mapM typeFromTree arguments
    (other, []) -> unsupported "type" other
  where
    tree' = fst (typeApplication tree [])
    -- The operands and the operators of a chain of @UInfixT@ or of
    -- @PromotedUInfixT@, as a chain that nests on the right. The parser
    -- gives a chain of type operators in this form, and name resolution
    -- gives the fixity to it.
    unresolvedTypeChain promotion chainTree = do
      (first, rest) <- typeChain promotion chainTree
      chainFrom promotion first rest
    typeChain promotion chainTree =
      case (promotion, chainTree) of
        (Unpromoted, TreeNode "UInfixT" [left, operator, right]) -> chainParts promotion left operator right
        (Promoted, TreeNode "PromotedUInfixT" [left, operator, right]) -> chainParts promotion left operator right
        _ -> (\operand' -> (operand', [])) <$> typeFromTree chainTree
    chainParts promotion left operator right = do
      (leftFirst, leftRest) <- typeChain promotion left
      (rightFirst, rightRest) <- typeChain promotion right
      pure (leftFirst, leftRest <> ((operator, rightFirst) : rightRest))
    chainFrom promotion left rest =
      case rest of
        [] -> Right left
        (operator, right) : more -> do
          right' <- chainFrom promotion right more
          operator' <- nameFromTree operator
          case nameType operator' of
            NameVarId -> (\variable -> TApp (TApp (TVar variable) left) (TParen right')) <$> binderFromTree operator
            _ -> Right (TInfix left operator' promotion right')
    equality = mkName Nothing NameVarSym "~"
    cons = mkName Nothing NameConSym ":"
    -- An operator with a variable name, as @a `f` b@, is a type variable.
    -- It becomes the prefix application @f a b@, so that it refers to its
    -- binder as each other type variable does.
    infixType promotion left operator right = do
      left' <- typeFromTree left
      right' <- typeFromTree right
      operator' <- nameFromTree operator
      case nameType operator' of
        NameVarId -> (\variable -> TApp (TApp (TVar variable) left') right') <$> binderFromTree operator
        _ -> Right (TInfix left' operator' promotion right')
    -- The head of a chain of type applications, and its arguments.
    typeApplication applied arguments =
      case applied of
        TreeNode "AppT" [function, argument] -> typeApplication function (argument : arguments)
        _ -> (applied, arguments)
    typeLiteral value =
      case value of
        TreeNode "NumTyLit" [TreeInteger number] -> Right (TypeLitInteger number (T.pack (show number)))
        TreeNode "StrTyLit" [TreeString string] -> Right (TypeLitSymbol string (T.pack (show (T.unpack string))))
        TreeNode "CharTyLit" [TreeChar char] -> Right (TypeLitChar char (T.pack (show char)))
        _ -> unsupported "type literal" value

expression :: Tree -> Either Text Expr
expression tree =
  case tree of
    TreeNode "VarE" [name] -> EVar <$> nameFromTree name
    TreeNode "ConE" [name]
      | Just special <- specialName name -> Right (specialExpression special)
      | otherwise -> EVar <$> nameFromTree name
    TreeNode "UnboundVarE" [name] -> EVar <$> nameFromTree name
    TreeNode "LitE" [value] -> literal value
    TreeNode "AppE" [function, argument] -> EApp <$> expression function <*> expression argument
    TreeNode "InfixE" [left, operator, right] -> do
      name <- operatorName operator
      leftOperand <- optional operand left
      rightOperand <- optional operand right
      pure $ case (leftOperand, rightOperand) of
        (Just first, Just second) -> EInfix first name second
        (Just first, Nothing) -> ESectionL first name
        (Nothing, Just second) -> ESectionR name second
        (Nothing, Nothing) -> EVar name
    TreeNode "ParensE" [inner] -> EParen <$> expression inner
    TreeNode "LamE" [patterns, body] -> ELambdaPats <$> (list patterns >>= mapM patternFromTree) <*> expression body
    -- 'Aihc.Th.Run.fromSplice' changes a tuple with one element to a
    -- 'Solo'.
    TreeNode "TupE" [fields] -> ETuple Boxed <$> (list fields >>= mapM (optional expression))
    TreeNode "CondE" [condition, whenTrue, whenFalse] -> EIf <$> expression condition <*> expression whenTrue <*> expression whenFalse
    TreeNode "ListE" [elements] -> EList <$> (list elements >>= mapM expression)
    TreeNode "CaseE" [scrutinee, matches] -> ECase <$> expression scrutinee <*> (list matches >>= mapM alternative)
    TreeNode "LamCaseE" [matches] -> ELambdaCase <$> (list matches >>= mapM alternative)
    TreeNode "LetE" [locals, body] -> ELetDecls <$> declarations locals <*> expression body
    TreeNode "SigE" [inner, signature] -> ETypeSig <$> expression inner <*> typeFromTree signature
    TreeNode "RecConE" [name, fields] -> (\name' fields' -> ERecordCon name' fields' False) <$> nameFromTree name <*> (list fields >>= mapM field)
    TreeNode "RecUpdE" [record, fields] -> ERecordUpd <$> expression record <*> (list fields >>= mapM field)
    -- A field selection @e.f@ and a projection @(.f.g)@ of
    -- @OverloadedRecordDot@. A field name is a variable with no module.
    TreeNode "GetFieldE" [record, TreeString fieldName] -> (`EGetField` fieldVariable fieldName) <$> expression record
    TreeNode "ProjectionE" [TreeNode ":|" [TreeString first, rest]] ->
      (\rest' -> EGetFieldProjection (map fieldVariable (first : rest'))) <$> (list rest >>= mapM fieldText)
    -- Template Haskell gives a chain of @UInfixE@ with no fixity. The
    -- nesting of the nodes has no meaning: GHC reads all the operands of
    -- the chain in sequence. The parser gives a chain that nests on the
    -- left, and an infix expression on the right has parentheses. Thus,
    -- the function makes a chain that nests on the left. Name resolution
    -- gives the fixity to the chain.
    TreeNode "UInfixE" [_, _, _] -> do
      (first, rest) <- unresolvedChain tree
      pure (foldl (\left (name, right) -> EInfix left name right) first rest)
    TreeNode "AppTypeE" [function, argument] -> ETypeApp <$> expression function <*> typeFromTree argument
    TreeNode "UnboxedTupE" [fields] -> ETuple Unboxed <$> (list fields >>= mapM (optional expression))
    TreeNode "LamCasesE" [clauses] -> ELambdaCases <$> (list clauses >>= mapM lambdaCaseAlternative)
    TreeNode "MultiIfE" [branches] -> EMultiWayIf <$> (list branches >>= mapM guardedValue)
    TreeNode "DoE" [qualifier, statements] -> EDo <$> (list statements >>= mapM doStatement) <*> (maybe DoPlain DoQualified <$> optional qualifierName qualifier)
    TreeNode "MDoE" [qualifier, statements] -> EDo <$> (list statements >>= mapM doStatement) <*> (maybe DoMdo DoQualifiedMdo <$> optional qualifierName qualifier)
    TreeNode "CompE" [statements] -> list statements >>= comprehension
    TreeNode "ArithSeqE" [range] -> EArithSeq <$> arithmeticSequence range
    -- The alternative of an unboxed sum starts at 1 in Template Haskell
    -- and at 0 in the surface syntax.
    TreeNode "UnboxedSumE" [inner, TreeInteger alternativeIndex, TreeInteger arity]
      | alternativeIndex >= 1 && alternativeIndex <= arity -> EUnboxedSum (fromInteger alternativeIndex - 1) (fromInteger arity) <$> expression inner
    TreeNode "StaticE" [inner] -> EStatic <$> expression inner
    TreeNode "LabelE" [TreeString label] -> Right (EOverloadedLabel label (labelText label))
    -- The name of an implicit parameter has no question mark in Template
    -- Haskell.
    TreeNode "ImplicitParamVarE" [TreeString name] -> Right (EImplicitParam ("?" <> name))
    TreeNode "TypeE" [ty] -> ETypeSyntax TypeSyntaxExplicitNamespace <$> typeFromTree ty
    _ -> unsupported "expression" tree
  where
    -- The source text of an overloaded label. A label that is not an
    -- identifier has the form of a string.
    labelText label =
      case T.uncons label of
        Just (first, rest)
          | (isAlpha first || first == '_') && T.all (\char -> isAlpha char || isDigit char || char `elem` ("_'" :: String)) rest -> "#" <> label
        _ -> "#" <> T.pack (show (T.unpack label))
    -- The operands and the operators of a chain of @UInfixE@, in sequence.
    -- An operand that is not @UInfixE@ is not part of the chain.
    unresolvedChain chainTree =
      case chainTree of
        TreeNode "UInfixE" [left, operator, right] -> do
          (leftFirst, leftRest) <- unresolvedChain left
          name <- operatorName operator
          (rightFirst, rightRest) <- unresolvedChain right
          pure (leftFirst, leftRest <> ((name, rightFirst) : rightRest))
        _ -> (\value -> (value, [])) <$> operand chainTree
    qualifierName nameTree =
      case nameTree of
        TreeNode "ModName" [TreeString name] -> Right name
        _ -> unsupported "module name" nameTree
    lambdaCaseAlternative clauseTree =
      case clauseTree of
        TreeNode "Clause" [patterns, body, locals] -> LambdaCaseAlt noSourceSpan <$> (list patterns >>= mapM patternFromTree) <*> rightSide body locals
        _ -> unsupported "clause" clauseTree
    doStatement statement =
      case statement of
        TreeNode "BindS" [pattern', value] -> DoBind <$> patternFromTree pattern' <*> expression value
        TreeNode "LetS" [locals] -> DoLetDecls <$> declarations locals
        TreeNode "NoBindS" [value] -> DoExpr <$> expression value
        TreeNode "RecS" [statements] -> DoRecStmt <$> (list statements >>= mapM doStatement)
        _ -> unsupported "statement" statement
    -- The last statement of a comprehension is its result. One @ParS@
    -- statement before it gives a parallel comprehension.
    comprehension statements =
      case reverse statements of
        TreeNode "NoBindS" [result] : qualifiers ->
          case reverse qualifiers of
            [TreeNode "ParS" [branches]] -> EListCompParallel <$> expression result <*> (list branches >>= mapM (list >=> mapM comprehensionStatement))
            qualifiers' -> EListComp <$> expression result <*> mapM comprehensionStatement qualifiers'
        _ -> Left "A comprehension in a splice result has no result expression."
    comprehensionStatement statement =
      case statement of
        TreeNode "BindS" [pattern', value] -> CompGen <$> patternFromTree pattern' <*> expression value
        TreeNode "LetS" [locals] -> CompLetDecls <$> declarations locals
        TreeNode "NoBindS" [condition] -> CompGuard <$> expression condition
        _ -> unsupported "comprehension statement" statement
    arithmeticSequence range =
      case range of
        TreeNode "FromR" [from] -> ArithSeqFrom <$> expression from
        TreeNode "FromThenR" [from, next] -> ArithSeqFromThen <$> expression from <*> expression next
        TreeNode "FromToR" [from, to] -> ArithSeqFromTo <$> expression from <*> expression to
        TreeNode "FromThenToR" [from, next, to] -> ArithSeqFromThenTo <$> expression from <*> expression next <*> expression to
        _ -> unsupported "range" range
    alternative matchTree =
      case matchTree of
        TreeNode "Match" [pattern', body, locals] -> CaseAlt noSourceSpan <$> patternFromTree pattern' <*> rightSide body locals
        _ -> unsupported "case alternative" matchTree
    field fieldTree =
      case fieldTree of
        TreeNode "(,)" [name, value] -> (\name' value' -> RecordField name' value' False) <$> nameFromTree name <*> expression value
        _ -> unsupported "record field" fieldTree

-- | An operand of an infix expression. Template Haskell gives the operands
-- of @InfixE@ as they are, with no fixity. The parentheses keep the name
-- resolution from a change to the structure.
operand :: Tree -> Either Text Expr
operand tree = do
  inner <- expression tree
  pure $ case inner of
    EInfix {} -> EParen inner
    _ -> inner

operatorName :: Tree -> Either Text Name
operatorName tree =
  case tree of
    TreeNode "VarE" [name] -> nameFromTree name
    TreeNode "ConE" [name] -> nameFromTree name
    TreeNode "UnboundVarE" [name] -> nameFromTree name
    _ -> unsupported "operator" tree

literal :: Tree -> Either Text Expr
literal tree =
  case tree of
    TreeNode "IntegerL" [TreeInteger number]
      | number < 0 -> Right (EParen (ENegate (integerLiteral (negate number))))
      | otherwise -> Right (integerLiteral number)
    TreeNode "CharL" [TreeChar char] -> Right (EChar char (T.pack (show char)))
    TreeNode "RationalL" [ratio] -> do
      value <- rationalFromTree ratio
      if value < 0
        then Right (EParen (ENegate (fractionalLiteral (negate value))))
        else Right (fractionalLiteral value)
    TreeNode "StringL" [TreeString string] -> Right (EString string (T.pack (show (T.unpack string))))
    -- A primitive literal has its sign in the literal, as @-1#@ has.
    TreeNode "IntPrimL" [TreeInteger number] -> Right (EInt number TIntHash (T.pack (show number) <> "#"))
    -- The string of a bytes literal has one character for each byte, as
    -- the string of a primitive string literal has.
    TreeNode "BytesPrimL" [TreeNode "Bytes" [TreeString bytes]] -> Right (EStringHash bytes (T.pack (show (T.unpack bytes)) <> "#"))
    TreeNode "StringPrimL" [elements] -> do
      codes <- list elements >>= mapM byteCode
      let bytes = T.pack (map toEnum codes)
      Right (EStringHash bytes (T.pack (show (T.unpack bytes)) <> "#"))
    TreeNode "WordPrimL" [TreeInteger number]
      | number >= 0 -> Right (EInt number TWordHash (T.pack (show number) <> "##"))
    TreeNode "CharPrimL" [TreeChar char] -> Right (ECharHash char (T.pack (show char) <> "#"))
    TreeNode "FloatPrimL" [ratio] -> primitiveFractional TFloatHash "#" <$> rationalFromTree ratio
    TreeNode "DoublePrimL" [ratio] -> primitiveFractional TDoubleHash "##" <$> rationalFromTree ratio
    _ -> unsupported "literal" tree
  where
    -- A primitive fractional literal also has its sign in the literal, as
    -- @-1.5##@ has.
    primitiveFractional floatType suffix value =
      EFloat (exactFloatValue value) floatType ((if value < 0 then "-" else "") <> rationalText (abs value) <> suffix)
    integerLiteral number = EInt number TInteger (T.pack (show number))
    fractionalLiteral value = EFloat (exactFloatValue value) TFractional (rationalText value)

-- | The value of a @Rational@ tree. The tree of a ratio has the
-- constructor @:%@ with the numerator and the denominator.
rationalFromTree :: Tree -> Either Text Rational
rationalFromTree tree =
  case tree of
    TreeNode ":%" [TreeInteger top, TreeInteger bottom]
      | bottom /= 0 -> Right (top % bottom)
    _ -> unsupported "rational number" tree

-- | The value of a fractional literal of the syntax tree.
--
-- A splice can give a ratio without a finite decimal expansion, such as
-- @1 % 3@, which GHC accepts. No source text gives such a value.
exactFloatValue :: Rational -> FloatValue
exactFloatValue value =
  case scaledDecimal value of
    Just (scaled, places) -> FloatValue scaled (negate (toInteger places)) FloatBase10
    Nothing -> FloatRational value

-- | The source text of a fractional literal with a value that is not
-- negative.
rationalText :: Rational -> Text
rationalText value =
  case scaledDecimal value of
    Just (scaled, places) ->
      let digits = T.pack (show scaled)
          padded = T.replicate (places + 1 - T.length digits) "0" <> digits
          (whole, fraction) = T.splitAt (T.length padded - places) padded
       in whole <> "." <> (if T.null fraction then "0" else fraction)
    Nothing -> T.pack (show (fromRational value :: Double))

-- | A number as an integer and the number of its decimal places, if its
-- decimal expansion is finite.
scaledDecimal :: Rational -> Maybe (Integer, Int)
scaledDecimal value =
  (\places -> (numerator value * 10 ^ places `div` denominator value, places)) <$> decimalDigits (denominator value)
  where
    -- The number of decimal places of 1/d, if that number is finite.
    decimalDigits :: Integer -> Maybe Int
    decimalDigits d =
      let (twos, rest) = factor 2 d
          (fives, rest') = factor 5 rest
       in if rest' == 1 then Just (max twos fives) else Nothing
    factor :: Integer -> Integer -> (Int, Integer)
    factor base number
      | number `mod` base == 0 = let (count, rest) = factor base (number `div` base) in (count + 1, rest)
      | otherwise = (0, number)

patternFromTree :: Tree -> Either Text Pattern
patternFromTree tree =
  case tree of
    TreeNode "VarP" [name] -> PVar <$> binderFromTree name
    TreeNode "WildP" [] -> Right PWildcard
    TreeNode "ConP" [name, typeArguments, fields] -> do
      typeArguments' <- list typeArguments
      fields' <- list fields >>= mapM patternFromTree
      case (typeArguments', specialName name) of
        ([], Just special) -> specialPattern special fields'
        ([], Nothing) -> PCon <$> nameFromTree name <*> pure [] <*> pure fields'
        (_, Nothing) -> PCon <$> nameFromTree name <*> mapM typeFromTree typeArguments' <*> pure fields'
        _ -> unsupported "pattern with type arguments" tree
    TreeNode "TupP" [fields] -> PTuple Boxed <$> (list fields >>= mapM patternFromTree)
    TreeNode "InfixP" [left, name, right] -> PInfix <$> patternFromTree left <*> nameFromTree name <*> patternFromTree right
    TreeNode "ParensP" [inner] -> PParen <$> patternFromTree inner
    TreeNode "AsP" [name, inner] -> PAs <$> binderFromTree name <*> patternFromTree inner
    TreeNode "BangP" [inner] -> PStrict <$> patternFromTree inner
    TreeNode "TildeP" [inner] -> PIrrefutable <$> patternFromTree inner
    TreeNode "ListP" [elements] -> PList <$> (list elements >>= mapM patternFromTree)
    TreeNode "SigP" [inner, signature] -> PTypeSig <$> patternFromTree inner <*> typeFromTree signature
    TreeNode "ViewP" [view, inner] -> PView <$> expression view <*> patternFromTree inner
    TreeNode "RecP" [name, fields] -> (\name' fields' -> PRecord name' fields' False) <$> nameFromTree name <*> (list fields >>= mapM field)
    TreeNode "LitP" [TreeNode "IntegerL" [TreeInteger number]]
      | number >= 0 -> Right (PLit (LitInt number TInteger (T.pack (show number))))
      -- GHC accepts a negative literal in a pattern of a splice result as
      -- the negative literal pattern, as @-1@.
      | otherwise -> Right (PNegLit (LitInt (negate number) TInteger (T.pack (show (negate number)))))
    TreeNode "LitP" [TreeNode "CharL" [TreeChar char]] -> Right (PLit (LitChar char (T.pack (show char))))
    TreeNode "LitP" [TreeNode "RationalL" [ratio]]
      | Right value <- rationalFromTree ratio ->
          Right $
            if value >= 0
              then PLit (LitFloat (exactFloatValue value) TFractional (rationalText value))
              else PNegLit (LitFloat (exactFloatValue (negate value)) TFractional (rationalText (negate value)))
    TreeNode "LitP" [TreeNode "IntPrimL" [TreeInteger number]] -> Right (PLit (LitInt number TIntHash (T.pack (show number) <> "#")))
    TreeNode "LitP" [TreeNode "WordPrimL" [TreeInteger number]]
      | number >= 0 -> Right (PLit (LitInt number TWordHash (T.pack (show number) <> "##")))
    TreeNode "LitP" [TreeNode "CharPrimL" [TreeChar char]] -> Right (PLit (LitCharHash char (T.pack (show char) <> "#")))
    TreeNode "LitP" [TreeNode "StringL" [TreeString string]] -> Right (PLit (LitString string (T.pack (show (T.unpack string)))))
    TreeNode "LitP" [TreeNode "FloatPrimL" [ratio]] -> (\value -> PLit (LitFloat (exactFloatValue value) TFloatHash (primitiveRationalText value "#"))) <$> rationalFromTree ratio
    TreeNode "LitP" [TreeNode "DoublePrimL" [ratio]] -> (\value -> PLit (LitFloat (exactFloatValue value) TDoubleHash (primitiveRationalText value "##"))) <$> rationalFromTree ratio
    TreeNode "LitP" [TreeNode "StringPrimL" [elements]] -> do
      codes <- list elements >>= mapM byteCode
      let bytes = T.pack (map toEnum codes)
      Right (PLit (LitStringHash bytes (T.pack (show (T.unpack bytes)) <> "#")))
    TreeNode "LitP" [TreeNode "BytesPrimL" [TreeNode "Bytes" [TreeString bytes]]] -> Right (PLit (LitStringHash bytes (T.pack (show (T.unpack bytes)) <> "#")))
    TreeNode "UnboxedTupP" [fields] -> PTuple Unboxed <$> (list fields >>= mapM patternFromTree)
    -- The alternative of an unboxed sum starts at 1 in Template Haskell
    -- and at 0 in the surface syntax.
    TreeNode "UnboxedSumP" [inner, TreeInteger alternative, TreeInteger arity]
      | alternative >= 1 && alternative <= arity -> PUnboxedSum (fromInteger alternative - 1) (fromInteger arity) <$> patternFromTree inner
    -- A chain of @UInfixP@ has no fixity, as a chain of @UInfixE@. Name
    -- resolution gives the fixity to the chain.
    TreeNode "UInfixP" [_, _, _] -> do
      (first, rest) <- unresolvedChain tree
      pure (foldl (\left (name, right) -> PInfix left name right) first rest)
    TreeNode "TypeP" [ty] -> PTypeSyntax TypeSyntaxExplicitNamespace <$> typeFromTree ty
    -- An invisible type pattern @\@a@ binds a type variable.
    TreeNode "InvisP" [ty] -> PTypeBinder <$> invisibleBinder ty
    TreeNode "OrP" [TreeNode ":|" [first, rest]] -> (\first' rest' -> PParen (POr (first' : rest'))) <$> patternFromTree first <*> (list rest >>= mapM patternFromTree)
    _ -> unsupported "pattern" tree
  where
    primitiveRationalText value suffix = (if value < 0 then "-" else "") <> rationalText (abs value) <> suffix
    unresolvedChain chainTree =
      case chainTree of
        TreeNode "UInfixP" [left, name, right] -> do
          (leftFirst, leftRest) <- unresolvedChain left
          name' <- nameFromTree name
          (rightFirst, rightRest) <- unresolvedChain right
          pure (leftFirst, leftRest <> ((name', rightFirst) : rightRest))
        -- An operand that is not in the chain has parentheses only when
        -- it is an infix pattern, as for @UInfixE@.
        _ ->
          ( \operand' -> case operand' of
              PInfix {} -> (PParen operand', [])
              _ -> (operand', [])
          )
            <$> patternFromTree chainTree
    invisibleBinder ty =
      case ty of
        TreeNode "VarT" [name] -> binder name Nothing
        TreeNode "SigT" [TreeNode "VarT" [name], kind] -> typeFromTree kind >>= binder name . Just
        TreeNode "ParensT" [inner] -> invisibleBinder inner
        _ -> unsupported "invisible type pattern" ty
    binder name kind = do
      variable <- binderFromTree name
      pure
        TyVarBinder
          { tyVarBinderSourceSpan = noSourceSpan,
            tyVarBinderName = unqualifiedNameText variable,
            tyVarBinderKind = kind,
            tyVarBinderSpecificity = TyVarBSpecified,
            tyVarBinderVisibility = TyVarBInvisible
          }
    field fieldTree =
      case fieldTree of
        TreeNode "(,)" [name, value] -> (\name' value' -> RecordField name' value' False) <$> nameFromTree name <*> patternFromTree value
        _ -> unsupported "record field" fieldTree

-- | The binder of a @Name@ tree. A binder has no module. A binder of a
-- name that is bound to its package and its module binds the occurrence
-- name.
binderFromTree :: Tree -> Either Text UnqualifiedName
binderFromTree tree = do
  Name {nameQualifier, nameType, nameText} <- nameFromTree tree
  case nameQualifier of
    Nothing -> Right (mkUnqualifiedName nameType (maybe nameText globalNameText (decodeExactText nameText)))
    Just _ -> Left "A splice result binds a qualified name."

-- | A binder of a type variable: @PlainTV@ or @KindedTV@, with a flag. The
-- flag @InferredSpec@ gives an inferred binder, and each other flag gives
-- a specified binder.
typeVariableBinder :: Tree -> Either Text TyVarBinder
typeVariableBinder tree =
  case tree of
    TreeNode "PlainTV" [name, flag] -> binder name flag Nothing
    TreeNode "KindedTV" [name, flag, kind] -> typeFromTree kind >>= binder name flag . Just
    _ -> unsupported "type variable binder" tree
  where
    binder name flag kind = do
      variable <- binderFromTree name
      pure
        TyVarBinder
          { tyVarBinderSourceSpan = noSourceSpan,
            tyVarBinderName = unqualifiedNameText variable,
            tyVarBinderKind = kind,
            tyVarBinderSpecificity = case flag of
              TreeNode "InferredSpec" [] -> TyVarBInferred
              _ -> TyVarBSpecified,
            -- The flag @BndrInvis@ of a declaration head gives @\@a@.
            tyVarBinderVisibility = case flag of
              TreeNode "BndrInvis" [] -> TyVarBInvisible
              _ -> TyVarBVisible
          }

-- | The name of a @Name@ tree. A name with no module, a name with a module
-- qualifier, a unique name, and a name that is bound to its package and
-- module are in the subset. The text of the last holds its package and
-- its module (see 'exactNameText'), so name resolution gives it that term
-- or type in each scope. A name that Template Haskell made
-- unique is not in the subset.
nameFromTree :: Tree -> Either Text Name
nameFromTree tree =
  case tree of
    TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], flavour]
      | T.null occurrence -> Left "A splice result has a name with no text."
      | otherwise ->
          case flavour of
            TreeNode "NameS" [] -> Right (mkName Nothing (occurrenceType occurrence) occurrence)
            TreeNode "NameQ" [TreeNode "ModName" [TreeString qualifier]] -> Right (mkName (Just qualifier) (occurrenceType occurrence) occurrence)
            -- The number of a unique name is part of its text. The text
            -- has a character that a source name cannot have at that
            -- position, so the name is different from each source name.
            TreeNode "NameU" [TreeInteger unique] -> Right (mkName Nothing (occurrenceType occurrence) (occurrence <> "#u" <> T.pack (show unique)))
            -- A local name of the compiler, as GHC gives it, is unique in
            -- the same way. Its text has a different mark, so it is
            -- different from each unique name.
            TreeNode "NameL" [TreeInteger unique] -> Right (mkName Nothing (occurrenceType occurrence) (occurrence <> "#l" <> T.pack (show unique)))
            -- A field name, as from @mkNameG_fld@, has the name of its
            -- parent. A field selector is a term of its module, so the
            -- parent is not necessary.
            TreeNode "NameG" [TreeNode "FldName" [_], TreeNode "PkgName" [TreeString package], TreeNode "ModName" [TreeString home]] ->
              Right (mkName Nothing (occurrenceType occurrence) (exactNameText (GlobalName occurrence (PackageId package) home ResolutionNamespaceTerm)))
            TreeNode "NameG" [TreeNode space [], TreeNode "PkgName" [TreeString package], TreeNode "ModName" [TreeString home]]
              | space `elem` ["VarName", "DataName"] ->
                  Right (mkName Nothing (occurrenceType occurrence) (exactNameText (GlobalName occurrence (PackageId package) home ResolutionNamespaceTerm)))
              | space == "TcClsName" ->
                  Right (mkName Nothing (occurrenceType occurrence) (exactNameText (GlobalName occurrence (PackageId package) home ResolutionNamespaceType)))
            _ -> unsupported "name flavour" flavour
    _ -> unsupported "name" tree

-- | A constructor with special syntax: the unit, a boxed tuple of an
-- arity, or the empty list.
data SpecialName
  = SpecialUnit
  | SpecialTuple !Int
  | SpecialList

-- | The special constructor of a @Name@ tree with no module, if it has
-- one. As in GHC, @mkName "()"@, @mkName "(,)"@, and @mkName "[]"@ are
-- the built-in constructors. A name with these texts cannot come from a
-- binder, because the source syntax has no such binders.
specialName :: Tree -> Maybe SpecialName
specialName tree =
  case tree of
    TreeNode "Name" [TreeNode "OccName" [TreeString occurrence], TreeNode "NameS" []]
      | occurrence == "()" -> Just SpecialUnit
      | occurrence == "[]" -> Just SpecialList
      | Just inner <- T.stripPrefix "(" occurrence >>= T.stripSuffix ")",
        not (T.null inner),
        T.all (== ',') inner ->
          Just (SpecialTuple (T.length inner + 1))
    _ -> Nothing

-- | The type of a special constructor, with no arguments.
specialType :: SpecialName -> Type
specialType special =
  case special of
    SpecialUnit -> TTuple Boxed Unpromoted []
    SpecialTuple arity -> TBuiltinCon (BuiltinTuple Boxed arity) Unpromoted
    SpecialList -> TBuiltinCon BuiltinList Unpromoted

-- | The expression of a special constructor, with no arguments.
specialExpression :: SpecialName -> Expr
specialExpression special =
  case special of
    SpecialUnit -> ETuple Boxed []
    SpecialTuple arity -> ETuple Boxed (replicate arity Nothing)
    SpecialList -> EList []

-- | The pattern of a special constructor with its fields. The number of
-- fields must be the arity of the constructor.
specialPattern :: SpecialName -> [Pattern] -> Either Text Pattern
specialPattern special fields =
  case (special, fields) of
    (SpecialUnit, []) -> Right (PTuple Boxed [])
    (SpecialList, []) -> Right (PList [])
    (SpecialTuple arity, _)
      | length fields == arity -> Right (PTuple Boxed fields)
    _ -> Left "A splice result has a pattern with the wrong number of fields for a built-in constructor."

-- | The syntactic category of a name, from its first character.
occurrenceType :: Text -> NameType
occurrenceType occurrence =
  case T.uncons occurrence of
    Just (first, _)
      | isUpper first -> NameConId
      | isAlpha first || first == '_' -> NameVarId
      | first == ':' -> NameConSym
    _ -> NameVarSym

-- | The value of a @Maybe@ tree.
optional :: (Tree -> Either Text value) -> Tree -> Either Text (Maybe value)
optional convert tree =
  case tree of
    TreeNode "Nothing" [] -> Right Nothing
    TreeNode "Just" [value] -> Just <$> convert value
    _ -> unsupported "optional value" tree

-- | The elements of a list tree.
-- | A byte of a primitive string literal.
byteCode :: Tree -> Either Text Int
byteCode tree =
  case tree of
    TreeInteger number
      | number >= 0 && number < 256 -> Right (fromInteger number)
    _ -> unsupported "byte" tree

-- | The name of a field in a field selection or a projection.
fieldVariable :: Text -> Name
fieldVariable = mkName Nothing NameVarId

-- | The text of a field name in the list of a projection.
fieldText :: Tree -> Either Text Text
fieldText tree =
  case tree of
    TreeString text -> Right text
    _ -> unsupported "field name" tree

list :: Tree -> Either Text [Tree]
list tree =
  case tree of
    TreeNode "[]" [] -> Right []
    TreeNode "(:)" [first, rest] -> (first :) <$> list rest
    _ -> unsupported "list" tree

unsupported :: Text -> Tree -> Either Text value
unsupported kind tree =
  Left ("The compiler does not support the " <> kind <> " " <> constructor <> " in a splice result.")
  where
    constructor =
      case tree of
        TreeNode name _ -> name
        TreeInteger _ -> "integer"
        TreeChar _ -> "character"
        TreeString _ -> "string"
        TreeRatio _ -> "ratio"

-- | Give a type variable with no unique number the text of a unique type
-- variable that binds the same occurrence name around it.
--
-- GHC finds a local binder by its occurrence name, also when the binder
-- has a unique name from @newName@ or from @reify@. Thus a binder
-- @a_123@ captures an occurrence @mkName "a"@. For example, the package
-- store makes an instance head from the reified type variables of an
-- instance and a method signature from @mkName@ variables. The text of a
-- unique name has its number, so this pass gives the captured occurrence
-- the same text.
--
-- These forms bind type variables: the type variables of an instance head
-- and of its context bind over the instance, the binders of a declaration
-- head bind over the declaration, and the binders of a @forall@ bind over
-- its body. A binder with no unique number hides a unique binder of the
-- same occurrence name.
captureTypeVariables :: (Data syntax) => syntax -> syntax
captureTypeVariables = capture Map.empty

capture :: forall syntax. (Data syntax) => Map Text Text -> syntax -> syntax
capture scope value
  | Just Refl <- eqT @syntax @Type =
      case value of
        TVar name
          | Just unique <- Map.lookup (unqualifiedNameText name) scope -> TVar name {unqualifiedNameText = unique}
        TForall telescope body ->
          let inner = bindTypeVariables (map tyVarBinderName (forallTelescopeBinders telescope)) scope
           in TForall (capture inner telescope) (capture inner body)
        _ -> descend scope
  | Just Refl <- eqT @syntax @InstanceDecl =
      let bound =
            map tyVarBinderName (instanceDeclForall value)
              <> typeVariableNames (instanceDeclContext value)
              <> typeVariableNames (instanceDeclHead value)
       in gmapT (capture (bindTypeVariables bound scope)) value
  | Just Refl <- eqT @syntax @DataDecl = withHead (dataDeclHead value)
  | Just Refl <- eqT @syntax @NewtypeDecl = withHead (newtypeDeclHead value)
  | Just Refl <- eqT @syntax @ClassDecl = withHead (classDeclHead value)
  | Just Refl <- eqT @syntax @TypeSynDecl = withHead (typeSynHead value)
  | Just Refl <- eqT @syntax @DataFamilyDecl = withHead (dataFamilyDeclHead value)
  -- The explicit binders and the unique variables of the left side of a
  -- type family equation bind over the equation. A plain variable of the
  -- left side does not hide an outer binder, because it can be a
  -- reference to a binder of the instance or class head. A unique
  -- variable does not capture a plain variable of the same left side.
  -- The two are different variables of the equation, as in GHC. The
  -- lambda symbols of singletons-th give @Apply (LamSym0 m m_1) x@, with
  -- a plain @m@ and a unique @m_1@ of the kind @m a@.
  | Just Refl <- eqT @syntax @TypeFamilyEq =
      withEquation (typeFamilyEqForall value) (typeFamilyEqLhs value)
  | Just Refl <- eqT @syntax @TypeFamilyInst =
      withEquation (typeFamilyInstForall value) (typeFamilyInstLhs value)
  -- The binders of a type family head bind over its result signature.
  -- The equations of a closed family bind their own variables.
  | Just Refl <- eqT @syntax @TypeFamilyDecl =
      let inner = bindTypeVariables (map tyVarBinderName (typeFamilyDeclParams value) <> resultBinder (typeFamilyDeclResultSig value)) scope
       in value
            { typeFamilyDeclParams = capture inner (typeFamilyDeclParams value),
              typeFamilyDeclResultSig = captureResult inner <$> typeFamilyDeclResultSig value,
              typeFamilyDeclEquations = capture scope (typeFamilyDeclEquations value)
            }
  | otherwise = descend scope
  where
    descend :: Map Text Text -> syntax
    descend scope' = gmapT (capture scope') value
    withHead :: BinderHead UnqualifiedName -> syntax
    withHead head' = descend (bindTypeVariables (map tyVarBinderName (headBinders head')) scope)
    withEquation :: [TyVarBinder] -> Type -> syntax
    withEquation binders left =
      let names = typeVariableNames left
          plains = filter (isNothing . uniqueOccurrence) names
          uniques = [name | name <- names, Just occurrence <- [uniqueOccurrence name], occurrence `notElem` plains]
       in descend (bindTypeVariables (map tyVarBinderName binders <> uniques) scope)
    headBinders head' =
      case head' of
        PrefixBinderHead _ binders -> binders
        InfixBinderHead left _ right rest -> left : right : rest
    resultBinder result =
      case result of
        Just (TypeFamilyTyVarSig binder) -> [tyVarBinderName binder]
        Just (TypeFamilyInjectiveSig binder _) -> [tyVarBinderName binder]
        _ -> []
    -- The variables of an injectivity annotation are texts, not types.
    -- They get the text of the binder that captures them.
    captureResult inner result =
      case result of
        TypeFamilyInjectiveSig binder annotation ->
          TypeFamilyInjectiveSig
            (capture inner binder)
            annotation
              { typeFamilyInjectivityResult = captured inner (typeFamilyInjectivityResult annotation),
                typeFamilyInjectivityDetermined = map (captured inner) (typeFamilyInjectivityDetermined annotation)
              }
        _ -> capture inner result
    captured inner name = Map.findWithDefault name name inner

-- | The scope after one group of binders with these texts.
--
-- A plain binder hides a unique binder of the same occurrence name in the
-- same group, in each order. For example, lens gives a lens of a data
-- family instance the signature @forall a a_0. ...@, where @a_0@ is from
-- @newName "a"@. There, an occurrence @a@ is the plain binder. Thus this
-- function binds the unique binders first and the plain binders last.
bindTypeVariables :: [Text] -> Map Text Text -> Map Text Text
bindTypeVariables names scope = foldl bind scope (uniques <> plains)
  where
    (uniques, plains) = List.partition (isJust . uniqueOccurrence) names
    bind current name =
      case uniqueOccurrence name of
        Just occurrence -> Map.insert occurrence name current
        Nothing -> Map.delete name current

-- | The texts of the type variables in a syntax tree.
typeVariableNames :: forall syntax. (Data syntax) => syntax -> [Text]
typeVariableNames syntax
  | Just Refl <- eqT @syntax @Type,
    TVar name <- syntax =
      [unqualifiedNameText name]
  | otherwise = concat (gmapQ typeVariableNames syntax)

-- | The occurrence name of the text of a unique name, as 'nameFromTree'
-- makes it.
uniqueOccurrence :: Text -> Maybe Text
uniqueOccurrence name =
  case T.breakOnEnd "#u" name of
    (prefix, number)
      | T.length prefix > 2,
        not (T.null number),
        T.all isDigit number ->
          Just (T.dropEnd 2 prefix)
    _ -> Nothing
