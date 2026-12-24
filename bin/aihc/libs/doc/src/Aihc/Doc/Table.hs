{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Doc.Table
-- Description : The documentation table of one module
--
-- The table has the documentation comments of a module with the name of
-- their declaration as the key. The compiler stores one table for each
-- module. The repl command @:doc@ and the Template Haskell function
-- @getDoc@ read the table.
--
-- 'moduleDocs' walks the parsed module and claims each comment by position,
-- see "Aihc.Doc.Comment". A parent claims a @-- |@ comment before its
-- children, and a @-- ^@ comment after them. This is the rule of Haddock:
-- the outermost node gets a comment before it, and the innermost node gets a
-- comment after it.
--
-- A declaration that a Template Haskell splice makes has no source span, so
-- it gets no comment. A splice gives documentation to such a declaration
-- with @putDoc@.
module Aihc.Doc.Table
  ( DocNamespace (..),
    ModuleDocs (..),
    emptyModuleDocs,
    moduleDocs,
    lookupDeclDoc,
    lookupArgDoc,
    lookupInstanceDoc,
    lookupInstanceDocWith,
    instanceHeadKey,
    instanceHeadKeyWith,
  )
where

import Aihc.Doc.Comment
import Aihc.Parser.SourceMap (SourceLocation (..))
import Aihc.Parser.Syntax
import Control.Applicative ((<|>))
import Control.Monad (forM, forM_, void)
import Control.Monad.Trans.State.Strict (State, evalState, execState, gets, modify', state)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | The namespace of a documented name. A data constructor, a field, and a
-- pattern synonym are terms. A class and a type family are types.
data DocNamespace
  = DocTerm
  | DocType
  deriving (Eq, Ord, Show)

-- | The documentation of one module. Each text has no comment syntax and no
-- marker.
data ModuleDocs = ModuleDocs
  { -- | The comment before the module header.
    moduleDocsHeader :: !(Maybe Text),
    -- | The documentation of each declaration of the module.
    moduleDocsDecls :: !(Map (DocNamespace, Text) Text),
    -- | The documentation of an argument of a declaration, by the position
    -- of the argument. The first argument has the position 0.
    moduleDocsArgs :: !(Map (DocNamespace, Text, Int) Text),
    -- | The documentation of each instance, with the key that
    -- 'instanceHeadKey' gives for its head.
    moduleDocsInstances :: !(Map Text Text)
  }
  deriving (Eq, Show)

emptyModuleDocs :: ModuleDocs
emptyModuleDocs = ModuleDocs Nothing Map.empty Map.empty Map.empty

lookupDeclDoc :: DocNamespace -> Text -> ModuleDocs -> Maybe Text
lookupDeclDoc namespace name = Map.lookup (namespace, name) . moduleDocsDecls

lookupArgDoc :: DocNamespace -> Text -> Int -> ModuleDocs -> Maybe Text
lookupArgDoc namespace name position = Map.lookup (namespace, name, position) . moduleDocsArgs

-- | The documentation of the instance with the head.
lookupInstanceDoc :: Type -> ModuleDocs -> Maybe Text
lookupInstanceDoc = lookupInstanceDocWith id

-- | The documentation of the instance with the head. The function changes
-- the text of each constructor name before the comparison.
lookupInstanceDocWith :: (Text -> Text) -> Type -> ModuleDocs -> Maybe Text
lookupInstanceDocWith rename head' = Map.lookup (instanceHeadKeyWith rename head') . moduleDocsInstances

-- | A key for the head of an instance. Two heads have the same key if they
-- are the same when you ignore these items: the qualifier of each name, the
-- name of each type variable, brackets, kind annotations, the context, and
-- the @forall@. Thus the head from a source file and the head from a
-- Template Haskell @Type@ value give the same key.
instanceHeadKey :: Type -> Text
instanceHeadKey = instanceHeadKeyWith id

-- | The key of 'instanceHeadKey', with a function that changes the text of
-- each constructor name. A caller uses the function if the text of a name
-- holds more than the name, as the text of a Template Haskell global name
-- does.
instanceHeadKeyWith :: (Text -> Text) -> Type -> Text
instanceHeadKeyWith rename head' = evalState (go head') Map.empty
  where
    go :: Type -> State (Map Text Int) Text
    go ty =
      case unwrap ty of
        TVar name -> variable (unqualifiedNameText name)
        TCon name _ -> pure (rename (nameText name))
        -- An application is one list of the function and all its
        -- arguments.
        application@(TApp _ _) ->
          let (function, arguments) = spine application []
           in node <$> go function <*> mapM go arguments
        TInfix left name _ right -> node (rename (nameText name)) <$> mapM go [left, right]
        TFun _ argument result -> node "->" <$> mapM go [argument, result]
        TTuple _ _ fields -> node "(,)" <$> mapM go fields
        TList _ elements -> node "[]" <$> mapM go elements
        TTypeLit literal -> pure (T.pack (show literal))
        TStar _ -> pure "Type"
        TWildcard -> pure "_"
        TBuiltinCon builtin _ -> pure (T.pack (show builtin))
        _ -> pure "?"
    unwrap ty =
      case ty of
        TSourceSpan _ inner -> unwrap inner
        TParen inner -> unwrap inner
        TForall _ inner -> unwrap inner
        TContext _ inner -> unwrap inner
        TKindSig inner _ -> unwrap inner
        TTypeApp function _ -> unwrap function
        _ -> ty
    spine ty arguments =
      case unwrap ty of
        TApp function argument -> spine function (argument : arguments)
        function -> (function, arguments)
    node function arguments = "(" <> T.unwords (function : arguments) <> ")"
    variable name =
      state $ \seen ->
        case Map.lookup name seen of
          Just index -> (label index, seen)
          Nothing -> (label (Map.size seen), Map.insert name (Map.size seen) seen)
    label index = "#" <> T.pack (show index)

-- Comment claiming -------------------------------------------------------------

data WalkState = WalkState
  { walkIndex :: !CommentIndex,
    walkDocs :: !ModuleDocs,
    -- | The column of the start of a span.
    walkColumn :: !(SourceSpan -> Int)
  }

type Walk = State WalkState

-- | The documentation table of a module from the name of its source, its
-- extensions, the text of the source, the location of a span in that text,
-- and the tree of that text.
moduleDocs :: FilePath -> [Extension] -> Text -> (SourceSpan -> Maybe SourceLocation) -> Module -> ModuleDocs
moduleDocs sourceName extensions source locate modu =
  walkDocs (execState walk (WalkState (buildCommentIndex comments) emptyModuleDocs (maybe 0 locationStartCol . locate)))
  where
    comments = declarationDocComments sourceName extensions source (mapMaybe (fst . peelDecl) (moduleDecls modu))
    walk = do
      let headSpan = moduleHead modu >>= known . moduleHeadSourceSpan
      header <- claimNext headSpan
      forM_ header $ \text -> modifyDocs (\docs -> docs {moduleDocsHeader = Just text})
      -- The comments in the export list are not documentation of a
      -- declaration.
      forM_ headSpan $ \span' ->
        modify' (\st -> st {walkIndex = snd (claimBetween span' (walkIndex st))})
      mapM_ topDecl (moduleDecls modu)

known :: SourceSpan -> Maybe SourceSpan
known span'
  | span' == noSourceSpan = Nothing
  | otherwise = Just span'

modifyDocs :: (ModuleDocs -> ModuleDocs) -> Walk ()
modifyDocs change = modify' (\st -> st {walkDocs = change (walkDocs st)})

commentsText :: [DocComment] -> Maybe Text
commentsText comments =
  case filter (not . T.null) (map docCommentPlainText comments) of
    [] -> Nothing
    texts -> Just (T.intercalate "\n\n" texts)

claimNext :: Maybe SourceSpan -> Walk (Maybe Text)
claimNext given =
  case given of
    Nothing -> pure Nothing
    Just span' ->
      state $ \st ->
        let (claimed, index) = claimNextAt (fst (spanOffsets span')) (walkIndex st)
         in (commentsText claimed, st {walkIndex = index})

claimPrev :: Int -> Maybe SourceSpan -> Walk (Maybe Text)
claimPrev parentColumn given =
  case given of
    Nothing -> pure Nothing
    Just span' ->
      state $ \st ->
        let (claimed, index) = claimPrevWithin parentColumn span' (walkIndex st)
         in (commentsText claimed, st {walkIndex = index})

-- | The documentation of a node: the @-- |@ comments before it, then its
-- children, then the @-- ^@ comments after it.
documented :: Int -> Maybe SourceSpan -> Walk a -> Walk (Maybe Text, a)
documented parentColumn span' children = do
  next <- claimNext span'
  result <- children
  prev <- claimPrev parentColumn span'
  pure (joinTexts next prev, result)

joinTexts :: Maybe Text -> Maybe Text -> Maybe Text
joinTexts first second =
  case (first, second) of
    (Just a, Just b) -> Just (a <> "\n\n" <> b)
    _ -> first <|> second

-- | Add the documentation of a name. A signature and the binding of the
-- same name can each have a comment, and the name gets the two texts.
record :: DocNamespace -> UnqualifiedName -> Maybe Text -> Walk ()
record namespace name doc =
  forM_ doc $ \text ->
    modifyDocs $ \docs ->
      docs {moduleDocsDecls = Map.insertWith (\new old -> old <> "\n\n" <> new) (namespace, unqualifiedNameText name) text (moduleDocsDecls docs)}

recordArgs :: DocNamespace -> UnqualifiedName -> [(Int, Text)] -> Walk ()
recordArgs namespace name args =
  modifyDocs $ \docs ->
    docs {moduleDocsArgs = foldr (\(position, text) -> Map.insert (namespace, unqualifiedNameText name, position) text) (moduleDocsArgs docs) args}

recordInstance :: Type -> Maybe Text -> Walk ()
recordInstance head' doc =
  forM_ doc $ \text ->
    modifyDocs (\docs -> docs {moduleDocsInstances = Map.insert (instanceHeadKey head') text (moduleDocsInstances docs)})

-- Declarations -----------------------------------------------------------------

peelDecl :: Decl -> (Maybe SourceSpan, Decl)
peelDecl decl =
  case decl of
    DeclSourceSpan span' inner ->
      let (found, inner') = peelDecl inner
       in (found <|> known span', inner')
    _ -> (Nothing, decl)

startColumn :: Maybe SourceSpan -> Walk Int
startColumn span' = gets (\st -> maybe 0 (walkColumn st) span')

topDecl :: Decl -> Walk ()
topDecl decl = do
  let (span', inner) = peelDecl decl
      simple namespace name = documented 0 span' (pure ()) >>= record namespace name . fst
  column <- startColumn span'
  case inner of
    DeclTypeSig names ty -> signature 0 column span' names ty
    DeclPatSynSig names ty -> signature 0 column span' names ty
    DeclValue valueDecl -> binding 0 span' valueDecl
    DeclPatSyn patSyn -> simple DocTerm (patSynDeclName patSyn)
    DeclForeign foreign'
      | foreignDirection foreign' == ForeignImport -> signature 0 column span' [foreignName foreign'] (foreignType foreign')
    DeclTypeSyn synonym -> simple DocType (binderHeadName (typeSynHead synonym))
    DeclData dataDecl -> dataLike span' column (dataDeclHead dataDecl) (dataDeclConstructors dataDecl)
    DeclTypeData dataDecl -> dataLike span' column (dataDeclHead dataDecl) (dataDeclConstructors dataDecl)
    DeclNewtype newtypeDecl -> dataLike span' column (newtypeDeclHead newtypeDecl) (maybe [] pure (newtypeDeclConstructor newtypeDecl))
    DeclClass classDecl -> do
      (doc, ()) <- documented 0 span' (mapM_ (classItem column) (classDeclItems classDecl))
      record DocType (binderHeadName (classDeclHead classDecl)) doc
    DeclInstance instanceDecl -> documented 0 span' (pure ()) >>= recordInstance (instanceDeclHead instanceDecl) . fst
    DeclStandaloneDeriving deriving' -> documented 0 span' (pure ()) >>= recordInstance (standaloneDerivingHead deriving') . fst
    DeclTypeFamilyDecl family' -> typeFamily 0 span' family'
    DeclDataFamilyDecl family' -> simple DocType (binderHeadName (dataFamilyDeclHead family'))
    _ -> pure ()

signature :: Int -> Int -> Maybe SourceSpan -> [UnqualifiedName] -> Type -> Walk ()
signature parentColumn column span' names ty = do
  (doc, args) <- documented parentColumn span' (argDocs column ty)
  forM_ names $ \name -> do
    record DocTerm name doc
    recordArgs DocTerm name args

binding :: Int -> Maybe SourceSpan -> ValueDecl -> Walk ()
binding parentColumn span' valueDecl =
  forM_ (bound valueDecl) $ \name ->
    documented parentColumn span' (pure ()) >>= record DocTerm name . fst
  where
    bound value =
      case value of
        FunctionBind name _ -> Just name
        PatternBind _ pattern' _ -> variable pattern'
    variable pattern' =
      case pattern' of
        PSourceSpan _ inner -> variable inner
        PVar name -> Just name
        _ -> Nothing

typeFamily :: Int -> Maybe SourceSpan -> TypeFamilyDecl -> Walk ()
typeFamily parentColumn span' family' = do
  (doc, ()) <- documented parentColumn span' (pure ())
  forM_ (headName (typeFamilyDeclHead family')) $ \name ->
    forM_ doc $ \text ->
      modifyDocs (\docs -> docs {moduleDocsDecls = Map.insert (DocType, name) text (moduleDocsDecls docs)})
  where
    headName ty =
      case ty of
        TSourceSpan _ inner -> headName inner
        TParen inner -> headName inner
        TCon name _ -> Just (nameText name)
        TApp function _ -> headName function
        TInfix _ name _ _ -> Just (nameText name)
        TKindSig inner _ -> headName inner
        _ -> Nothing

-- | The documentation of each argument of a signature, by position.
argDocs :: Int -> Type -> Walk [(Int, Text)]
argDocs column ty = positionDocs column (map typeSpan (functionArms ty))

positionDocs :: Int -> [Maybe SourceSpan] -> Walk [(Int, Text)]
positionDocs column spans = do
  docs <- forM (zip [0 ..] spans) $ \(position, span') -> do
    (doc, ()) <- documented column span' (pure ())
    pure ((,) position <$> doc)
  pure [found | Just found <- docs]

typeSpan :: Type -> Maybe SourceSpan
typeSpan ty =
  case ty of
    TSourceSpan span' _ -> known span'
    _ -> Nothing

-- | The arguments and the result of a function type.
functionArms :: Type -> [Type]
functionArms ty =
  case ty of
    TSourceSpan _ inner
      | isSpine inner -> functionArms inner
    TForall _ inner -> functionArms inner
    TContext _ inner -> functionArms inner
    TFun _ argument result -> argument : functionArms result
    _ -> [ty]
  where
    isSpine inner =
      case inner of
        TSourceSpan _ _ -> True
        TForall _ _ -> True
        TContext _ _ -> True
        TFun {} -> True
        _ -> False

dataLike :: Maybe SourceSpan -> Int -> BinderHead UnqualifiedName -> [DataConDecl] -> Walk ()
dataLike span' column head' constructors = do
  (doc, ()) <- documented 0 span' (mapM_ (constructor column) constructors)
  record DocType (binderHeadName head') doc

-- | A constructor, its arguments, and its fields are not layout items. Thus
-- a @-- ^@ comment at each column in the declaration can document them, and
-- the column check uses the column of the declaration. GHC ignores a
-- @-- ^@ comment after the closing brace of a record constructor, so a
-- record constructor gets only a @-- |@ comment.
constructor :: Int -> DataConDecl -> Walk ()
constructor column con = do
  let (span', inner) = peelCon con
      bangSpan bang = known (bangSourceSpan bang) <|> typeSpan (bangType bang)
      plain name bangs = do
        (doc, args) <- documented column span' (positionDocs column (map bangSpan bangs))
        record DocTerm name doc
        recordArgs DocTerm name args
  case inner of
    PrefixCon _ _ name bangs -> plain name bangs
    InfixCon _ _ left name right -> plain name [left, right]
    RecordCon _ _ name fields -> do
      doc <- claimNext span'
      mapM_ (field column) fields
      void (claimPrev column span')
      record DocTerm name doc
    GadtCon _ _ names body -> do
      (doc, args) <-
        documented column span' $
          case body of
            GadtRecordBody fields _ -> [] <$ mapM_ (field column) fields
            GadtPrefixBody arms _ -> positionDocs column (map (bangSpan . fst) arms)
      forM_ names $ \name -> do
        record DocTerm name doc
        recordArgs DocTerm name args
    _ -> void (documented column span' (pure ()))
  where
    peelCon given =
      case given of
        DataConSourceSpan span' inner ->
          let (found, inner') = peelCon inner
           in (found <|> known span', inner')
        _ -> (Nothing, given)

field :: Int -> FieldDecl -> Walk ()
field column fieldDecl = do
  (doc, ()) <- documented column (known (fieldSourceSpan fieldDecl)) (pure ())
  forM_ (fieldNames fieldDecl) $ \name -> record DocTerm name doc

classItem :: Int -> ClassDeclItem -> Walk ()
classItem classColumn item = do
  let (span', inner) = peel item
  case inner of
    ClassItemTypeSig names ty -> do
      column <- startColumn span'
      signature classColumn column span' names ty
    ClassItemDefault valueDecl -> binding classColumn span' valueDecl
    ClassItemTypeFamilyDecl family' -> typeFamily classColumn span' family'
    ClassItemDataFamilyDecl family' ->
      documented classColumn span' (pure ()) >>= record DocType (binderHeadName (dataFamilyDeclHead family')) . fst
    _ -> pure ()
  where
    peel given =
      case given of
        ClassItemSourceSpan span' inner ->
          let (found, inner') = peel inner
           in (found <|> known span', inner')
        _ -> (Nothing, given)
