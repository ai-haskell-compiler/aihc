-- | The free variables of declarations and expressions, and the variables
-- that they bind.
module Aihc.Tc.Generate.Bind.FreeVars
  ( declTermReferences,
    declaredBinderKeys,
    valueDeclBinderKeys,
    freeVarsDecls,
    freeVarsDecl,
    freeVarsMatch,
    freeVarsExpr,
    freeVarsCompStmts,
    patternBinderKeyList,
  )
where

import Aihc.Resolve (Identifier (..), ResolutionNamespace (..), Resolved (..))
import Aihc.Tc.Generate.Pattern
import Aihc.Tc.Monad
import Aihc.Tc.Syntax
  ( ArithSeq (..),
    CaseAlt (..),
    CompStmt (..),
    Decl (..),
    DoStmt (..),
    Expr (..),
    GuardQualifier (..),
    GuardedRhs (..),
    LambdaCaseAlt (..),
    Match (..),
    Name (..),
    PatSynDecl (..),
    PatSynDir (..),
    Pattern (..),
    RecordField (..),
    ResolutionResult (..),
    Rhs (..),
    ValueDecl (..),
    arithSeqMethod,
    doBindMethodsNames,
    doRecMethodsNames,
    listMatchNames,
    literalMatchNames,
    literalSyntaxNames,
    nPlusKMatchNames,
    nameResolved,
    noSourceSpan,
    peelDeclSourceSpan,
    peelDoStmtSourceSpan,
  )
import Aihc.Tc.Syntax.Traverse (Collect, Walk (..), collected, idWalk, runCollect, walk)
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Maybe (mapMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)

-- | Every term that a declaration refers to, by resolved key. The walk
-- covers every syntax form, and it does not remove the binders of the
-- declaration, so the result is a superset of the free variables. The
-- dependency analysis only looks up the binders of the group in it.
declTermReferences :: Decl -> TcM (Set.Set Entity)
declTermReferences decl = do
  named <- mapM resolvedTermKey [name | name <- runCollect (walk collectNames) decl, hasTermResolution name]
  -- A record update names field labels and no head, so nothing above
  -- resolves the pattern synonym it rebuilds. Look its owner up by label.
  updated <- declaredRecordPatSynOwners (runCollect (walk collectUpdatedLabels) decl)
  pure (Set.fromList (named <> updated))
  where
    collectNames :: Walk (Collect Name)
    collectNames = idWalk {walkPlainNames = False, walkName = \children name -> collected [name] *> children name}
    collectUpdatedLabels :: Walk (Collect Text)
    collectUpdatedLabels = idWalk {walkPlainNames = False, walkExpr = \children expr -> collected (updatedLabels expr) *> children expr}
    updatedLabels expr =
      case expr of
        ERecordUpd _ fields -> map (nameText . recordFieldName) fields
        _ -> []
    -- The name of built-in list or tuple syntax is not a term.
    hasTermResolution name =
      case nameResolved name of
        Just resolution -> resolutionNamespace resolution == ResolutionNamespaceTerm && resolutionTarget resolution /= EntitySyntax
        Nothing -> False

-- | The binders that a declaration defines.
declaredBinderKeys :: Decl -> TcM [Entity]
declaredBinderKeys decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name _) -> (: []) <$> resolvedUnqualifiedTermKey name
    DeclValue (PatternBind _ pat _) -> Set.toList <$> patternBinderKeys pat
    DeclPatSyn patSyn -> (: []) <$> resolvedUnqualifiedTermKey (patSynDeclName patSyn)
    _ -> pure []

valueDeclBinderKeys :: ValueDecl -> TcM [Entity]
valueDeclBinderKeys valueDecl =
  case valueDecl of
    FunctionBind name _ -> (: []) <$> resolvedLocalTermKey name
    PatternBind _ pat _ -> patternBinderKeyList pat

freeVarsDecls :: [Decl] -> TcM (Set.Set Entity)
freeVarsDecls decls =
  Set.unions <$> mapM freeVarsDecl decls

freeVarsDecl :: Decl -> TcM (Set.Set Entity)
freeVarsDecl decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name matches) -> do
      vars <- Set.unions <$> mapM freeVarsMatch matches
      binder <- resolvedUnqualifiedTermKey name
      pure (Set.delete binder vars)
    DeclValue (PatternBind _ pat rhs) -> do
      vars <- freeVarsRhs rhs
      patVars <- freeVarsPattern pat
      binders <- patternBinderKeys pat
      pure (Set.difference (vars <> patVars) binders)
    DeclImplicitParam _ expr maybeDecls -> freeVarsRhs (UnguardedRhs noSourceSpan [] expr maybeDecls)
    DeclTypeSig {} -> pure Set.empty
    DeclPatSyn patSyn -> do
      patVars <- freeVarsPattern (patSynDeclPat patSyn)
      builderVars <-
        case patSynDeclDir patSyn of
          PatSynExplicitBidirectional matches -> Set.unions <$> mapM freeVarsMatch matches
          _ -> pure Set.empty
      binder <- resolvedUnqualifiedTermKey (patSynDeclName patSyn)
      pure (Set.delete binder (patVars <> builderVars))
    _ -> pure Set.empty

freeVarsMatch :: Match -> TcM (Set.Set Entity)
freeVarsMatch match = do
  vars <- freeVarsRhs (matchRhs match)
  patVars <- Set.unions <$> mapM freeVarsPattern (matchPats match)
  binders <- Set.unions <$> mapM patternBinderKeys (matchPats match)
  pure (Set.difference (vars <> patVars) binders)

-- | The term variables that a pattern uses: the view functions and the
-- constructors. A constructor can be a pattern synonym of the same group.
freeVarsPattern :: Pattern -> TcM (Set.Set Entity)
freeVarsPattern pat =
  case pat of
    PSourceSpan _ inner -> freeVarsPattern inner
    PTc _ inner -> freeVarsPattern inner
    PParen inner -> freeVarsPattern inner
    PAs _ inner -> freeVarsPattern inner
    PStrict inner -> freeVarsPattern inner
    PIrrefutable inner -> freeVarsPattern inner
    PTypeSig inner _ -> freeVarsPattern inner
    PList match items -> do
      itemVars <- Set.unions <$> mapM freeVarsPattern items
      foldM (flip insertSyntaxTermKey) itemVars (mapMaybe nameResolution (foldMap listMatchNames match))
    PLit match _ -> foldM (flip insertSyntaxTermKey) Set.empty (mapMaybe nameResolution (literalMatchNames match))
    PNegLit match _ -> foldM (flip insertSyntaxTermKey) Set.empty (mapMaybe nameResolution (literalMatchNames match))
    PNPlusK match _ _ -> foldM (flip insertSyntaxTermKey) Set.empty (mapMaybe nameResolution (nPlusKMatchNames match))
    PTuple _ items -> Set.unions <$> mapM freeVarsPattern items
    PUnboxedSum _ _ inner -> freeVarsPattern inner
    PCon name _ subPats -> Set.insert <$> resolvedTermKey name <*> (Set.unions <$> mapM freeVarsPattern subPats)
    PBuiltinCon _ _ subPats -> Set.unions <$> mapM freeVarsPattern subPats
    PInfix lhs name rhs -> Set.insert <$> resolvedTermKey name <*> (Set.union <$> freeVarsPattern lhs <*> freeVarsPattern rhs)
    -- The head of a record pattern is a free variable like the head of a
    -- constructor pattern: a record pattern synonym has to be checked
    -- before the pattern that matches through it.
    PRecord name fields _ -> Set.insert <$> resolvedTermKey name <*> (Set.unions <$> mapM (freeVarsPattern . recordFieldValue) fields)
    PView viewExpr inner -> Set.union <$> freeVarsExpr viewExpr <*> freeVarsPattern inner
    _ -> pure Set.empty

-- | The free variables of a right-hand side. The binders of its where block
-- scope over the body and the block, so they are not free.
freeVarsRhs :: Rhs Expr -> TcM (Set.Set Entity)
freeVarsRhs rhs =
  case rhs of
    UnguardedRhs _ _ expr maybeDecls -> withWhereDecls maybeDecls (freeVarsExpr expr)
    GuardedRhss _ _ alternatives maybeDecls -> withWhereDecls maybeDecls (Set.unions <$> mapM freeVarsGuardedRhs alternatives)
  where
    withWhereDecls maybeDecls bodyVars =
      case maybeDecls of
        Nothing -> bodyVars
        Just decls -> do
          vars <- bodyVars
          declVars <- freeVarsDecls decls
          localBinders <- declBinderKeys decls
          pure (Set.difference (vars <> declVars) localBinders)

freeVarsGuardedRhs :: GuardedRhs Expr -> TcM (Set.Set Entity)
freeVarsGuardedRhs alternative =
  freeVarsGuardQualifiers (guardedRhsGuards alternative) (freeVarsExpr (guardedRhsBody alternative))

-- | The free variables of guard qualifiers and of the body they scope over.
-- A pattern guard or a let guard binds names for the later qualifiers.
freeVarsGuardQualifiers :: [GuardQualifier] -> TcM (Set.Set Entity) -> TcM (Set.Set Entity)
freeVarsGuardQualifiers qualifiers bodyVars =
  case qualifiers of
    [] -> bodyVars
    GuardSourceSpan _ inner : rest -> freeVarsGuardQualifiers (inner : rest) bodyVars
    GuardExpr condition : rest ->
      Set.union <$> freeVarsExpr condition <*> freeVarsGuardQualifiers rest bodyVars
    GuardPat pat scrutinee : rest -> do
      scrutVars <- freeVarsExpr scrutinee
      patVars <- freeVarsPattern pat
      binders <- patternBinderKeys pat
      restVars <- freeVarsGuardQualifiers rest bodyVars
      pure (scrutVars <> patVars <> Set.difference restVars binders)
    GuardLet decls : rest -> do
      declVars <- freeVarsDecls decls
      localBinders <- declBinderKeys decls
      restVars <- freeVarsGuardQualifiers rest bodyVars
      pure (Set.difference (declVars <> restVars) localBinders)

freeVarsExpr :: Expr -> TcM (Set.Set Entity)
freeVarsExpr expr = do
  vars <- freeVarsExprChildren expr
  foldM (flip insertSyntaxTermKey) vars (mapMaybe nameResolution (exprSyntaxNames expr))

-- | The syntax names of an expression, such as @fromInteger@ for a literal.
exprSyntaxNames :: Expr -> [Name]
exprSyntaxNames expr =
  case expr of
    EInt _ syntax _ _ _ -> literalSyntaxNames syntax
    EFloat _ syntax _ _ _ -> literalSyntaxNames syntax
    ECharHash _ typeName _ _ -> [typeName]
    EString _ conversion _ _ -> maybeToList conversion
    EStringHash _ typeName _ _ -> [typeName]
    EIf _ method _ _ _ -> maybeToList method
    ENegate _ method _ -> [method]
    EStatic _ method _ -> [method]
    EOverloadedLabel _ method _ _ -> [method]
    EArithSeq _ method _ -> maybeToList method
    EGetField _ method _ _ -> [method]
    EGetFieldProjection _ method _ -> [method]
    EList _ syntax method _ -> syntax : maybeToList method
    ETuple _ syntax _ _ -> [syntax]
    _ -> []

freeVarsExprChildren :: Expr -> TcM (Set.Set Entity)
freeVarsExprChildren expr =
  case expr of
    EVar name -> Set.singleton <$> resolvedTermKey name
    ESourceSpan _ inner -> freeVarsExpr inner
    ETc _ inner -> freeVarsExpr inner
    EIf _ _ a b c -> Set.unions <$> mapM freeVarsExpr [a, b, c]
    EMultiWayIf _ alternatives -> Set.unions <$> mapM freeVarsGuardedRhs alternatives
    ELambdaCase _ alts -> Set.unions <$> mapM freeVarsAlt alts
    ELambdaCases _ alts -> Set.unions <$> mapM freeVarsLambdaCaseAlt alts
    EViewPat view inner -> Set.union <$> freeVarsExpr view <*> freeVarsExpr inner
    ELambdaPats _ pats body -> do
      bodyVars <- freeVarsExpr body
      patVars <- Set.unions <$> mapM freeVarsPattern pats
      binders <- Set.unions <$> mapM patternBinderKeys pats
      pure (Set.difference (bodyVars <> patVars) binders)
    EInfix lhs op rhs -> do
      lhsVars <- freeVarsExpr lhs
      rhsVars <- freeVarsExpr rhs
      opKey <- resolvedTermKey op
      pure (Set.insert opKey (lhsVars <> rhsVars))
    ENegate _ _ inner -> freeVarsExpr inner
    EStatic _ _ inner -> freeVarsExpr inner
    ESectionL _ inner op -> do
      innerVars <- freeVarsExpr inner
      opKey <- resolvedTermKey op
      pure (Set.insert opKey innerVars)
    ESectionR _ op inner -> do
      innerVars <- freeVarsExpr inner
      opKey <- resolvedTermKey op
      pure (Set.insert opKey innerVars)
    ELetDecls decls body -> do
      declVars <- freeVarsDecls decls
      bodyVars <- freeVarsExpr body
      localBinders <- declBinderKeys decls
      pure (Set.difference (declVars <> bodyVars) localBinders)
    ECase _ scrut alts -> do
      scrutVars <- freeVarsExpr scrut
      altVars <- Set.unions <$> mapM freeVarsAlt alts
      pure (scrutVars <> altVars)
    ETypeApp inner _ -> freeVarsExpr inner
    ETypeSig inner _ -> freeVarsExpr inner
    EParen inner -> freeVarsExpr inner
    EPragma _ inner -> freeVarsExpr inner
    EList _ _ _ items -> Set.unions <$> mapM freeVarsExpr items
    EArithSeq _ _ arithSeq -> freeVarsArithSeq arithSeq
    ETuple _ _ _ items -> Set.unions <$> mapM (maybe (pure Set.empty) freeVarsExpr) items
    EApp f a -> do
      fVars <- freeVarsExpr f
      aVars <- freeVarsExpr a
      pure (fVars <> aVars)
    EDo _ stmts _ -> freeVarsDoStmts stmts
    EListComp _ body stmts -> freeVarsCompStmts stmts (freeVarsExpr body)
    EListCompParallel _ body branches -> do
      bodyVars <- freeVarsExpr body
      branchVars <- mapM (\stmts -> freeVarsCompStmts stmts (pure Set.empty)) branches
      -- A parallel branch scopes over the body; its binders are removed
      -- from the body variables by the branches that bind them.
      binders <- Set.unions <$> mapM compStmtsBinderKeys branches
      pure (Set.unions branchVars <> Set.difference bodyVars binders)
    ERecordCon name fields _ ->
      Set.insert <$> resolvedTermKey name <*> (Set.unions <$> mapM (freeVarsExpr . recordFieldValue) fields)
    ERecordUpd record fields -> do
      recordVars <- freeVarsExpr record
      fieldVars <- Set.unions <$> mapM (freeVarsExpr . recordFieldValue) fields
      -- A record update names field labels and no head, so nothing else
      -- brings in the record pattern synonym it may rebuild. Its group has
      -- to be checked first for the expansion to find the builder.
      owners <- declaredRecordPatSynOwners (map (nameText . recordFieldName) fields)
      pure (Set.fromList owners <> recordVars <> fieldVars)
    EGetField _ _ record _ -> freeVarsExpr record
    EUnboxedSum _ _ _ inner -> freeVarsExpr inner
    _ -> pure Set.empty

freeVarsLambdaCaseAlt :: LambdaCaseAlt -> TcM (Set.Set Entity)
freeVarsLambdaCaseAlt alt = do
  vars <- freeVarsRhs (lambdaCaseAltRhs alt)
  patVars <- Set.unions <$> mapM freeVarsPattern (lambdaCaseAltPats alt)
  binders <- Set.unions <$> mapM patternBinderKeys (lambdaCaseAltPats alt)
  pure (Set.difference (vars <> patVars) binders)

-- | The free variables of comprehension statements and of the body they
-- scope over. A generator or a let statement binds names for the later
-- statements and the body.
freeVarsCompStmts :: [CompStmt] -> TcM (Set.Set Entity) -> TcM (Set.Set Entity)
freeVarsCompStmts stmts bodyVars =
  case stmts of
    [] -> bodyVars
    CompSourceSpan _ inner : rest -> freeVarsCompStmts (inner : rest) bodyVars
    CompGen _ pat source : rest -> do
      sourceVars <- freeVarsExpr source
      patVars <- freeVarsPattern pat
      binders <- patternBinderKeys pat
      restVars <- freeVarsCompStmts rest bodyVars
      pure (sourceVars <> patVars <> Set.difference restVars binders)
    CompGuard _ condition : rest ->
      Set.union <$> freeVarsExpr condition <*> freeVarsCompStmts rest bodyVars
    CompLetDecls _ decls : rest -> do
      declVars <- freeVarsDecls decls
      binders <- declBinderKeys decls
      restVars <- freeVarsCompStmts rest bodyVars
      pure (Set.difference (declVars <> restVars) binders)
    CompThen _ function : rest ->
      Set.union <$> freeVarsExpr function <*> freeVarsCompStmts rest bodyVars
    CompThenBy _ function key : rest ->
      Set.unions <$> sequence [freeVarsExpr function, freeVarsExpr key, freeVarsCompStmts rest bodyVars]
    CompGroupUsing _ function : rest ->
      Set.union <$> freeVarsExpr function <*> freeVarsCompStmts rest bodyVars
    CompGroupByUsing _ key function : rest ->
      Set.unions <$> sequence [freeVarsExpr key, freeVarsExpr function, freeVarsCompStmts rest bodyVars]

-- | The names that comprehension statements bind.
compStmtsBinderKeys :: [CompStmt] -> TcM (Set.Set Entity)
compStmtsBinderKeys stmts =
  Set.unions <$> mapM binderKeys stmts
  where
    binderKeys stmt =
      case stmt of
        CompSourceSpan _ inner -> compStmtsBinderKeys [inner]
        CompGen _ pat _ -> patternBinderKeys pat
        CompLetDecls _ decls -> declBinderKeys decls
        _ -> pure Set.empty

-- | Add the syntax term that a resolution names, if it names one.
--
-- RebindableSyntax can bind a syntax term such as @>>@ or @negate@ in the
-- same binding group, so the term is a dependency of the binding.
insertSyntaxTermKey :: ResolutionResult -> Set.Set Entity -> TcM (Set.Set Entity)
insertSyntaxTermKey result vars =
  case result of
    ResolutionOk resolution
      | resolutionNamespace resolution == ResolutionNamespaceTerm,
        IdentifierNamed methodName <- resolutionIdentifier resolution -> do
          methodKey <- resolvedTargetTermKey methodName (resolutionTarget resolution)
          pure (Set.insert methodKey vars)
    _ -> pure vars

-- | The free variables of statements. The method names of a statement
-- are syntax terms, and they are free variables of the statement.
freeVarsDoStmts :: [DoStmt Expr] -> TcM (Set.Set Entity)
freeVarsDoStmts stmts =
  case stmts of
    [] -> pure Set.empty
    stmt : rest -> do
      vars <- freeVarsDoStmtsChildren stmt rest
      foldM (flip insertSyntaxTermKey) vars (mapMaybe nameResolution (doStmtMethodNames stmt))

-- | The method names of a statement, under its wrappers.
doStmtMethodNames :: DoStmt body -> [Name]
doStmtMethodNames stmt =
  case peelDoStmtSourceSpan stmt of
    DoBind methods _ _ -> foldMap doBindMethodsNames methods
    DoExpr method _ -> maybeToList method
    DoRecStmt _ methods _ -> foldMap doRecMethodsNames methods
    _ -> []

freeVarsDoStmtsChildren :: DoStmt Expr -> [DoStmt Expr] -> TcM (Set.Set Entity)
freeVarsDoStmtsChildren stmt rest =
  case stmt of
    DoSourceSpan _ inner -> freeVarsDoStmtsChildren inner rest
    DoRecKnot _ inner -> freeVarsDoStmtsChildren inner rest
    DoExpr _ body -> Set.union <$> freeVarsExpr body <*> freeVarsDoStmts rest
    DoBind _ pat body -> do
      bodyVars <- freeVarsExpr body
      patVars <- freeVarsPattern pat
      restVars <- freeVarsDoStmts rest
      binders <- patternBinderKeys pat
      pure (bodyVars <> patVars <> Set.difference restVars binders)
    DoLetDecls decls -> do
      declVars <- freeVarsDecls decls
      restVars <- freeVarsDoStmts rest
      binders <- declBinderKeys decls
      pure (Set.difference (declVars <> restVars) binders)
    -- The variables of a recursive group are in scope in all of its
    -- statements and in the statements after it.
    DoRecStmt _ _ inner -> do
      innerVars <- freeVarsDoStmts inner
      restVars <- freeVarsDoStmts rest
      binders <- Set.fromList <$> mapM resolvedUnqualifiedTermKey (recStmtBinderNames inner)
      pure (Set.difference (innerVars <> restVars) binders)

-- | The free variables of an arithmetic sequence. The enumeration method is
-- a syntax term, and it is a free variable of the sequence.
freeVarsArithSeq :: ArithSeq -> TcM (Set.Set Entity)
freeVarsArithSeq arithSeq = do
  vars <- freeVarsArithSeqItems arithSeq
  foldM (flip insertSyntaxTermKey) vars (mapMaybe nameResolution (maybeToList (arithSeqMethod arithSeq)))

freeVarsArithSeqItems :: ArithSeq -> TcM (Set.Set Entity)
freeVarsArithSeqItems arithSeq =
  case arithSeq of
    ArithSeqSourceSpan _ inner -> freeVarsArithSeqItems inner
    ArithSeqFrom _ from -> freeVarsExpr from
    ArithSeqFromThen _ from thenExpr -> Set.union <$> freeVarsExpr from <*> freeVarsExpr thenExpr
    ArithSeqFromTo _ from to -> Set.union <$> freeVarsExpr from <*> freeVarsExpr to
    ArithSeqFromThenTo _ from thenExpr to -> Set.unions <$> mapM freeVarsExpr [from, thenExpr, to]

freeVarsAlt :: CaseAlt Expr -> TcM (Set.Set Entity)
freeVarsAlt (CaseAlt _ pat rhs) = do
  vars <- freeVarsRhs rhs
  patVars <- freeVarsPattern pat
  binders <- patternBinderKeys pat
  pure (Set.difference (vars <> patVars) binders)

declBinderKeys :: [Decl] -> TcM (Set.Set Entity)
declBinderKeys decls =
  Set.unions <$> mapM declBinderKeySet decls

declBinderKeySet :: Decl -> TcM (Set.Set Entity)
declBinderKeySet decl =
  case peelDeclSourceSpan decl of
    DeclValue (FunctionBind name _) -> Set.singleton <$> resolvedUnqualifiedTermKey name
    DeclValue (PatternBind _ pat _) -> patternBinderKeys pat
    _ -> pure Set.empty

patternBinderKeys :: Pattern -> TcM (Set.Set Entity)
patternBinderKeys pat = Set.fromList <$> mapM resolvedUnqualifiedTermKey (patternBinderNames pat)

patternBinderKeyList :: Pattern -> TcM [Entity]
patternBinderKeyList = mapM resolvedLocalTermKey . patternBinderNames
