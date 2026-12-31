-- | The source spans of declarations and types, for the code that finds
-- their documentation comments.
module Aihc.Doc.Span
  ( peelDecl,
    peelDataCon,
    peelClassItem,
    typeSpan,
    functionArms,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Types (knownSourceSpan)
import Control.Applicative ((<|>))

-- | The span of a declaration, and the declaration without its span.
peelDecl :: Decl -> (Maybe SourceSpan, Decl)
peelDecl decl =
  case decl of
    DeclSourceSpan span' inner ->
      let (found, inner') = peelDecl inner
       in (found <|> knownSourceSpan span', inner')
    _ -> (Nothing, decl)

-- | The span of a constructor, and the constructor without its span.
peelDataCon :: DataConDecl -> (Maybe SourceSpan, DataConDecl)
peelDataCon con =
  case con of
    DataConSourceSpan span' inner ->
      let (found, inner') = peelDataCon inner
       in (found <|> knownSourceSpan span', inner')
    _ -> (Nothing, con)

-- | The span of a class item, and the item without its span.
peelClassItem :: ClassDeclItem -> (Maybe SourceSpan, ClassDeclItem)
peelClassItem item =
  case item of
    ClassItemSourceSpan span' inner ->
      let (found, inner') = peelClassItem inner
       in (found <|> knownSourceSpan span', inner')
    _ -> (Nothing, item)

-- | The span of a type.
typeSpan :: Type -> Maybe SourceSpan
typeSpan ty =
  case ty of
    TSourceSpan span' _ -> knownSourceSpan span'
    _ -> Nothing

-- | The arguments and the result of a function type. Each one keeps its
-- own span, so that the code can find its comment.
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
