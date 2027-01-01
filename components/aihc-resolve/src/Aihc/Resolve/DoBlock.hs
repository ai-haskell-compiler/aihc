{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The analysis of do blocks for ApplicativeDo and RecursiveDo.
module Aihc.Resolve.DoBlock
  ( applicativeDo,
    segmentMdoStmts,
    doStmtUses,
    allocateDoStmtBinders,
  )
where

import Aihc.Parser.Syntax
import Aihc.Resolve.Binder (declBinderCandidates)
import Aihc.Resolve.Monad
import Aihc.Resolve.Name (resolvedNameTarget)
import Aihc.Resolve.Scope
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Syntax.Traverse (Walkable (..), collectResolutions)
import Aihc.Resolve.SyntaxName (DoQualifier, doRecMethods, syntaxTermAnnotation)
import Aihc.Resolve.Types
import Control.Monad (foldM)
import Data.Either (partitionEithers)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Rewrite a resolved do block with the Applicative methods when
-- ApplicativeDo is on. GHC does this rewrite in its renamer.
--
-- The rewrite applies only when the block has this form:
--
-- > do { p1 <- e1; ...; pn <- en; return e }
--
-- An expression statement is a bind with a wildcard pattern. Each pattern
-- is a variable, a wildcard, or a lazy pattern. No action uses a variable
-- that an earlier statement binds. The last statement applies @return@ or
-- @pure@, directly or with @$@. Then the block is
--
-- > fmap (\p1 ... pn -> e) e1 <*> ... <*> en
--
-- and it needs only a Functor or an Applicative instance. A block of a
-- different form stays a monadic do block.
--
-- The block can also have let statements between the binds. A let
-- statement must not use a variable that an earlier pattern binds. As in
-- GHC, the let statements then go around the applicative expression.
--
-- GHC also splits a block with dependencies into independent segments.
-- This rewrite does not do that.
--
-- The first list has the source statements, and the second list has the
-- resolved statements.
applicativeDo :: [DoStmt Expr] -> [R.DoStmt R.Expr] -> ResolveM (Maybe R.Expr)
applicativeDo sourceStmts stmts = do
  info <- currentModuleInfo
  fieldScope <- currentScope
  let extensions = moduleInfoExtensions info
      binderNames = concatMap (doStmtBinderKeys fieldScope) sourceStmts
  if ApplicativeDo `notElem` extensions
    || RebindableSyntax `elem` extensions
    || length binderNames /= Set.size (Set.fromList binderNames)
    then pure Nothing
    else case List.unsnoc (map R.peelDoStmtSourceSpan stmts) of
      Just (args, R.DoExpr _ final)
        | Just parts <- traverse applicativeArg args,
          (lets, actions@(_ : _)) <- partitionEithers parts,
          independentActions actions,
          independentLets parts,
          Just result <- returnedExpr info final ->
            Just . flip (foldr R.ELetDecls) lets <$> applicativeExpr actions result
      _ -> pure Nothing
  where
    applicativeArg stmt =
      case stmt of
        R.DoBind _ pat action | lazyPattern pat -> Just (Right (pat, action))
        R.DoExpr _ action -> Just (Right (R.PWildcard, action))
        R.DoLetDecls decls -> Just (Left decls)
        _ -> Nothing
    lazyPattern pat =
      case R.peelPatternSourceSpan pat of
        R.PParen inner -> lazyPattern inner
        R.PVar {} -> True
        R.PWildcard -> True
        R.PIrrefutable {} -> True
        _ -> False

-- | Whether no let statement uses a variable that an earlier pattern binds.
-- As in GHC, such let statements move to the start of the block. Thus they
-- go around the applicative expression, and each action and the result can
-- use their variables.
independentLets :: [Either [R.Decl] (R.Pattern, R.Expr)] -> Bool
independentLets = go Set.empty
  where
    go _ [] = True
    go bound (Left decls : rest) =
      Set.disjoint (localEntities decls) bound && go bound rest
    go bound (Right (pat, _) : rest) =
      go (Set.union bound (localEntities pat)) rest

-- | Whether no action or pattern uses a variable that an earlier pattern
-- binds.
independentActions :: [(R.Pattern, R.Expr)] -> Bool
independentActions = go Set.empty
  where
    go _ [] = True
    go bound ((pat, action) : rest) =
      let patLocals = localEntities pat
          uses = Set.union (localEntities action) patLocals
       in Set.disjoint uses bound && go (Set.union bound patLocals) rest

-- | The local entities that the resolutions of a resolved node name.
localEntities :: (Walkable a) => a -> Set.Set Entity
localEntities = Set.fromList . collectResolutions localEntity
  where
    localEntity result =
      case result of
        ResolutionOk Resolved {resolutionTarget = target@EntityLocal {}} -> Just target
        _ -> Nothing

-- | The argument of the last statement of an applicative do block. The
-- statement must be @return e@, @pure e@, @return $ e@, or @pure $ e@.
returnedExpr :: ModuleInfo -> R.Expr -> Maybe R.Expr
returnedExpr info expr =
  case peelExpr expr of
    R.EApp fun arg | isReturn fun -> Just arg
    R.EInfix fun op arg | isDollar op && isReturn fun -> Just arg
    _ -> Nothing
  where
    peelExpr e =
      case e of
        R.ESourceSpan _ inner -> peelExpr inner
        R.EParen inner -> peelExpr inner
        _ -> e
    builtinTarget name =
      case builtinTerm name (moduleInfoBuiltins info) of
        Found entity -> Just entity
        NotFound _ -> Nothing
    isReturn fun =
      case peelExpr fun of
        R.EVar name ->
          case resolvedNameTarget name of
            Just target -> Just target `elem` map builtinTarget ["return", "pure"]
            Nothing -> False
        _ -> False
    isDollar op =
      case resolvedNameTarget op of
        Just (EntityGlobal global) ->
          globalNameText global == "$" && globalNameModule global `elem` ["GHC.Base", "GHC.Internal.Base"]
        _ -> False

-- | Build @fmap (\p1 ... pn -> e) e1 <*> ... <*> en@.
applicativeExpr :: [(R.Pattern, R.Expr)] -> R.Expr -> ResolveM R.Expr
applicativeExpr actions result = do
  sp <- currentSpan
  fmapVar <- syntaxTermVar sp NameVarId "fmap"
  apVar <- syntaxTermVar sp NameVarSym "<*>"
  let lambda = R.EParen (R.ELambdaPats (map fst actions) result)
  case map snd actions of
    first : rest ->
      pure (foldl (R.EApp . R.EApp apVar) (R.EApp (R.EApp fmapVar lambda) first) rest)
    [] -> pure result
  where
    syntaxTermVar sp kind name = do
      ann <- syntaxTermAnnotation sp name
      pure (R.EVar ((R.mkName Nothing kind name) {R.nameResolution = Just ann}))

-- | Put each recursive segment of the resolved statements of an @mdo@ block
-- into a @rec@ statement. Each pair has the source statement and the
-- resolved statement. The set has the local variables that the last
-- statement of the block uses. Each @rec@ statement gets its
-- 'RecKnotVariables'.
segmentMdoStmts :: DoQualifier -> Scope -> Map.Map Text Entity -> Set.Set Entity -> [(DoStmt Expr, R.DoStmt R.Expr)] -> ResolveM [R.DoStmt R.Expr]
segmentMdoStmts qualifier fieldScope targets finalUses stmts = go indexed
  where
    indexed = zip [0 :: Int ..] (map snd stmts)
    stmtUses = Map.fromList [(index, doStmtUses stmt) | (index, stmt) <- indexed]
    usesOf index = maybe Set.empty fst (Map.lookup index stmtUses)
    -- The knot of the segment from the first index to the last index. It
    -- has each variable of the segment that a statement uses before the
    -- segment binds it, and each variable that a later statement uses.
    knotVariables first end =
      let segmentIndices = [first .. end]
          laterUses = Set.unions (finalUses : map usesOf [end + 1 .. length stmts - 1])
          earlyUse entity definer =
            or
              [ Set.member entity used && (index < definer || (selfUse && index == definer))
              | index <- segmentIndices,
                Just (used, selfUse) <- [Map.lookup index stmtUses]
              ]
       in Set.fromList
            [ entity
            | index <- segmentIndices,
              entity <- definitions !! index,
              Set.member entity laterUses || earlyUse entity index
            ]
    definitions =
      [ mapMaybe (`Map.lookup` targets) (doStmtBinderKeys fieldScope source)
      | (source, _) <- stmts
      ]
    definingIndex =
      Map.fromList [(entity, index) | (index, entities) <- zip [0 ..] definitions, entity <- entities]
    -- The last statement that the statement at an index uses before it binds
    -- the variable. A bind statement can use its own variables, but a let
    -- statement that uses its own variables is an ordinary recursive let.
    reach :: Int -> R.DoStmt R.Expr -> Maybe Int
    reach index stmt =
      let (uses, selfUse) = doStmtUses stmt
          laterUses =
            [ definer
            | entity <- Set.toList uses,
              Just definer <- [Map.lookup entity definingIndex],
              definer > index || (selfUse && definer == index)
            ]
       in if null laterUses then Nothing else Just (maximum laterUses)
    reaches = Map.fromList [(index, reach index stmt) | (index, stmt) <- indexed]
    reachOf index = Map.findWithDefault Nothing index reaches
    go [] = pure []
    go remaining@((index, stmt) : rest) =
      case reachOf index of
        Nothing -> (stmt :) <$> go rest
        Just firstEnd -> do
          let end = extend index firstEnd
              (segment, after) = splitAt (end - index + 1) remaining
              knot = RecKnotVariables (knotVariables index end)
          methods <- doRecMethods qualifier
          let recStmt = R.DoRecKnot knot (R.DoRecStmt (Just methods) (map snd segment))
          (recStmt :) <$> go after
    -- A statement inside the segment can reach further than the segment.
    extend index end =
      let end' = maximum (end : mapMaybe reachOf [index .. end])
       in if end' == end then end else extend index end'

-- | The local variables that a resolved statement uses, and whether the
-- statement can use its own variables recursively.
doStmtUses :: R.DoStmt R.Expr -> (Set.Set Entity, Bool)
doStmtUses stmt =
  case R.peelDoStmtSourceSpan stmt of
    R.DoBind _ _ body -> (localEntities body, True)
    R.DoExpr _ body -> (localEntities body, False)
    _ -> (localEntities stmt, False)

-- | Give one entity to each variable that the statements bind.
allocateDoStmtBinders :: [DoStmt body] -> ResolveM (Map.Map Text Entity, Binders)
allocateDoStmtBinders stmts = do
  fieldScope <- currentScope
  foldM addBinder (Map.empty, noBinders) (concatMap (doStmtBinderKeys fieldScope) stmts)
  where
    addBinder (targets, scope) key
      | Map.member key targets = pure (targets, scope)
      | otherwise = do
          entity <- freshLocal
          pure (Map.insert key entity targets, bindTerm key entity scope)

-- | The names of the variables that a statement binds, in source order.
-- The record fields give the variables of a record wildcard pattern.
doStmtBinderKeys :: Scope -> DoStmt body -> [Text]
doStmtBinderKeys fieldScope stmt =
  case stmt of
    DoSourceSpan _ inner -> doStmtBinderKeys fieldScope inner
    DoBind pat _ -> map (unqualifiedNameOccurrence . snd) (collectPatVarBinders fieldScope Nothing pat)
    DoLetDecls decls -> map (unqualifiedNameOccurrence . snd) (concatMap (declBinderCandidates fieldScope) decls)
    DoExpr _ -> []
    DoRecStmt stmts -> concatMap (doStmtBinderKeys fieldScope) stmts
