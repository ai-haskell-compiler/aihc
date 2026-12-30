{-# LANGUAGE OverloadedStrings #-}

-- | The first pass of the check of "Aihc.Tc.Coverage".
--
-- Almost all matches are complete also without the outer matches. This pass
-- finds the declarations that have only such matches. It is a direct fold
-- to a 'Bool', because it reads each node of the module, and it must not
-- allocate for a node. Only the other declarations get the full check, which
-- keeps the models of the outer matches.
module Aihc.Tc.Coverage.Quick
  ( hasDoubtfulMatch,
    clauseAlwaysMatches,
    mergeEquations,
    mergeInstanceItems,
    mergeClassItems,
  )
where

import Aihc.Resolve (Entity (..), GlobalName (..))
import Aihc.Tc.Annotations (TcInstanceMethodAnnotation (..))
import Aihc.Tc.Coverage.Match (alwaysMatches, guardAlwaysHolds, patternType)
import Aihc.Tc.Coverage.Types
import Aihc.Tc.Env (DataConInfo (..), DataTypeInfo (..), TyConFlavor (..))
import Aihc.Tc.Syntax
import Aihc.Tc.Types
import Data.Maybe (isJust, listToMaybe, mapMaybe)

-- | Whether a declaration has a match that can have a missing value. The
-- first function is the test of the full check for one match, without the
-- outer models. It gets the type of the function and the clauses.
hasDoubtfulMatch :: Facts -> (Maybe TcType -> [([Pattern], Rhs Expr)] -> Bool) -> Decl -> Bool
hasDoubtfulMatch facts complete = declaration
  where
    doubtful ty clauses = not (anyOf clauseAlwaysMatches clauses || eachConstructor facts clauses || complete ty clauses)

    declaration decl =
      case decl of
        DeclSourceSpan _ inner -> declaration inner
        DeclTc ty inner | DeclValue value <- peelDeclSourceSpan inner -> valueDecl (Just ty) value
        DeclTc _ inner -> declaration inner
        DeclError _ inner -> declaration inner
        DeclValue value -> valueDecl Nothing value
        DeclImplicitParam _ expr decls -> expression expr || maybe False declarations decls
        DeclPatSyn patSyn
          | PatSynExplicitBidirectional _ <- patSynDeclDir patSyn -> True
          | otherwise -> patterned (patSynDeclPat patSyn)
        DeclClass classDecl -> anyOf classItem (mergeClassItems (classDeclItems classDecl))
        DeclInstance instanceDecl ->
          not (isJust (instanceDeclDerived instanceDecl)) && anyOf instanceItem (mergeInstanceItems (instanceDeclItems instanceDecl))
        DeclSplice expr -> expression expr
        _ -> False

    classItem item =
      case item of
        ClassItemSourceSpan _ inner -> classItem inner
        ClassItemError _ inner -> classItem inner
        ClassItemDefault info value -> valueDecl (tcInstanceMethodType <$> info) value
        _ -> False

    instanceItem item =
      case item of
        InstanceItemSourceSpan _ inner -> instanceItem inner
        InstanceItemError _ inner -> instanceItem inner
        InstanceItemBind info value -> valueDecl (tcInstanceMethodType <$> info) value
        _ -> False

    declarations = anyOf declaration . mergeEquations

    valueDecl ty value =
      case value of
        FunctionBind _ matches ->
          anyOf inMatch matches
            || not (anyOf matchAlwaysMatches matches)
              && doubtful ty [(matchPats match, matchRhs match) | match <- matches]
        PatternBind _ pat rhs -> patterned pat || not (rhsAlwaysMatches rhs) || rhsOf expression rhs
    inMatch match = anyOf patterned (matchPats match) || rhsOf expression (matchRhs match)
    matchAlwaysMatches match = allOf alwaysMatches (matchPats match) && rhsAlwaysMatches (matchRhs match)

    rhsOf :: (body -> Bool) -> Rhs body -> Bool
    rhsOf inBody rhs =
      case rhs of
        UnguardedRhs _ _ body decls -> inBody body || maybe False declarations decls
        GuardedRhss _ _ guarded decls -> anyOf (guardedOf inBody) guarded || maybe False declarations decls
    guardedOf :: (body -> Bool) -> GuardedRhs body -> Bool
    guardedOf inBody (GuardedRhs _ guards body) = anyOf qualified guards || inBody body

    qualified qualifier =
      case qualifier of
        GuardSourceSpan _ inner -> qualified inner
        GuardExpr expr -> expression expr
        GuardPat pat expr -> patterned pat || expression expr
        GuardLet decls -> declarations decls

    expression expr =
      case expr of
        ESourceSpan _ inner -> expression inner
        ETc _ inner -> expression inner
        EApp function argument -> expression function || expression argument
        EParen inner -> expression inner
        EInfix left _ right -> expression left || expression right
        EIf _ _ condition yes no -> expression condition || expression yes || expression no
        ECase _ scrutinee alternatives -> expression scrutinee || caseAlternatives alternatives
        ELambdaCase _ alternatives -> caseAlternatives alternatives
        ELambdaCases ty alternatives ->
          anyOf (\(LambdaCaseAlt _ pats rhs) -> anyOf patterned pats || rhsOf expression rhs) alternatives
            || doubtful ty [(pats, rhs) | LambdaCaseAlt _ pats rhs <- alternatives]
        EMultiWayIf _ guarded ->
          anyOf (guardedOf expression) guarded || not (anyOf (allOf guardAlwaysHolds . guardedRhsGuards) guarded)
        ELambdaPats _ pats body -> anyOf patterned pats || expression body
        EViewPat function argument -> expression function || expression argument
        ENegate _ _ inner -> expression inner
        ESectionL _ inner _ -> expression inner
        ESectionR _ _ inner -> expression inner
        ELetDecls decls body -> declarations decls || expression body
        EDo _ statements _ -> anyOf (statement expression) statements
        EListComp _ body statements -> expression body || anyOf compStatement statements
        EListCompParallel _ body branches -> expression body || anyOf (anyOf compStatement) branches
        EArithSeq _ _ arithSeq -> sequenceOf arithSeq
        ERecordCon _ fields _ -> anyOf (expression . recordFieldValue) fields
        ERecordUpd record fields -> expression record || anyOf (expression . recordFieldValue) fields
        EGetField _ _ record _ -> expression record
        ETypeSig inner _ -> expression inner
        EList _ _ _ items -> anyOf expression items
        ETuple _ _ _ items -> anyOf (maybe False expression) items
        EUnboxedSum _ _ _ inner -> expression inner
        ETypeApp function _ -> expression function
        ETHSplice inner -> expression inner
        ETHTypedSplice inner -> expression inner
        EProc _ _ pat body -> patterned pat || command body
        EStatic _ _ inner -> expression inner
        EPragma _ inner -> expression inner
        -- These have no expression, or the code of a quote.
        _ -> False

    caseAlternatives alternatives =
      anyOf (\(CaseAlt _ pat rhs) -> patterned pat || rhsOf expression rhs) alternatives
        || not (anyOf (\(CaseAlt _ pat rhs) -> alwaysMatches pat && rhsAlwaysMatches rhs) alternatives)
          && doubtful Nothing [([pat], rhs) | CaseAlt _ pat rhs <- alternatives]

    statement :: (body -> Bool) -> DoStmt body -> Bool
    statement inBody stmt =
      case stmt of
        DoSourceSpan _ inner -> statement inBody inner
        DoRecKnot _ inner -> statement inBody inner
        DoBind _ pat body -> patterned pat || inBody body
        DoLetDecls decls -> declarations decls
        DoExpr _ body -> inBody body
        DoRecStmt _ _ statements -> anyOf (statement inBody) statements

    compStatement stmt =
      case stmt of
        CompSourceSpan _ inner -> compStatement inner
        CompGen _ pat expr -> patterned pat || expression expr
        CompGuard _ expr -> expression expr
        CompLetDecls _ decls -> declarations decls
        CompThen _ expr -> expression expr
        CompThenBy _ expr by -> expression expr || expression by
        CompGroupUsing _ expr -> expression expr
        CompGroupByUsing _ by expr -> expression by || expression expr

    sequenceOf arithSeq =
      case arithSeq of
        ArithSeqSourceSpan _ inner -> sequenceOf inner
        ArithSeqFrom _ from -> expression from
        ArithSeqFromThen _ from next -> expression from || expression next
        ArithSeqFromTo _ from to -> expression from || expression to
        ArithSeqFromThenTo _ from next to -> expression from || expression next || expression to

    command cmd =
      case cmd of
        CmdSourceSpan _ inner -> command inner
        CmdTc _ inner -> command inner
        CmdArrApp function _ argument -> expression function || expression argument
        CmdTop _ inner -> command inner
        CmdInfix left operator right -> command left || expression operator || command right
        CmdDo statements -> anyOf (statement command) statements
        CmdIf condition yes no -> expression condition || command yes || command no
        CmdCase scrutinee alternatives ->
          expression scrutinee || anyOf (\(CaseAlt _ pat rhs) -> patterned pat || rhsOf command rhs) alternatives
        CmdLet decls body -> declarations decls || command body
        CmdLam pats body -> anyOf patterned pats || command body
        CmdApp function argument -> command function || expression argument
        CmdPar inner -> command inner
        CmdArrForm operator commands -> expression operator || anyOf command commands

    -- A pattern has an expression only below a view pattern or a splice.
    patterned pat =
      case pat of
        PSourceSpan _ inner -> patterned inner
        PTc _ inner -> patterned inner
        PParen inner -> patterned inner
        PAs _ inner -> patterned inner
        PStrict inner -> patterned inner
        PIrrefutable inner -> patterned inner
        PTypeSig inner _ -> patterned inner
        PTuple _ items -> anyOf patterned items
        PUnboxedSum _ _ inner -> patterned inner
        PList _ items -> anyOf patterned items
        PCon _ _ items -> anyOf patterned items
        PBuiltinCon _ _ items -> anyOf patterned items
        PInfix left _ right -> patterned left || patterned right
        PView function inner -> expression function || patterned inner
        POr alternatives -> anyOf patterned alternatives
        PRecord _ fields _ -> anyOf (patterned . recordFieldValue) fields
        PSplice expr -> expression expr
        _ -> False

rhsAlwaysMatches :: Rhs body -> Bool
rhsAlwaysMatches rhs =
  case rhs of
    UnguardedRhs {} -> True
    GuardedRhss _ _ guarded _ -> anyOf (allOf guardAlwaysHolds . guardedRhsGuards) guarded

-- The class methods for lists can make a thunk for each element. These
-- functions do not allocate.

anyOf :: (a -> Bool) -> [a] -> Bool
anyOf test = go
  where
    go items =
      case items of
        [] -> False
        item : rest -> test item || go rest

allOf :: (a -> Bool) -> [a] -> Bool
allOf test = go
  where
    go items =
      case items of
        [] -> True
        item : rest -> test item && go rest

-- | Whether a clause matches all values. The test uses only the syntax.
clauseAlwaysMatches :: ([Pattern], Rhs body) -> Bool
clauseAlwaysMatches (pats, rhs) = allOf alwaysMatches pats && rhsAlwaysMatches rhs

-- | Whether only one column has patterns that can fail, and the clauses
-- match each constructor of its type with each value of the fields.
eachConstructor :: Facts -> [([Pattern], Rhs Expr)] -> Bool
eachConstructor facts clauses =
  case clauses of
    (firstRow, _) : _
      | column <- doubtfulColumn 0 firstRow,
        column >= 0,
        allOf (onlyColumn column . fst) clauses,
        Just (TcTyConApp tyCon _ _) <- listToMaybe (mapMaybe (patternType . (!! column) . fst) clauses),
        Just info <- factDataType facts tyCon,
        dtiFlavor info `elem` [DataTyCon, NewtypeTyCon],
        constructors@(_ : _) <- dtiConstructors info ->
          allOf (\con -> anyOf (\(row, rhs) -> matchesAll con (row !! column) && rhsAlwaysMatches rhs) clauses) constructors
    _ -> False
  where
    -- The first column that can fail, or -1.
    doubtfulColumn :: Int -> [Pattern] -> Int
    doubtfulColumn column row =
      case row of
        [] -> -1
        pat : rest
          | alwaysMatches pat -> doubtfulColumn (column + 1) rest
          | otherwise -> column
    onlyColumn :: Int -> [Pattern] -> Bool
    onlyColumn column row =
      case row of
        [] -> False
        pat : rest
          | column == 0 -> allOf alwaysMatches rest
          | otherwise -> alwaysMatches pat && onlyColumn (column - 1) rest

-- | Whether a pattern matches each value of this constructor.
matchesAll :: DataConInfo -> Pattern -> Bool
matchesAll con pat =
  case pat of
    PSourceSpan _ inner -> matchesAll con inner
    PTc _ inner -> matchesAll con inner
    PParen inner -> matchesAll con inner
    PAs _ inner -> matchesAll con inner
    PStrict inner -> matchesAll con inner
    PTypeSig inner _ -> matchesAll con inner
    POr alternatives -> anyOf (matchesAll con) alternatives
    PCon name _ items -> isCon name && allOf alwaysMatches items
    PInfix left name right -> isCon name && alwaysMatches left && alwaysMatches right
    PRecord name fields _ -> isCon name && allOf (alwaysMatches . recordFieldValue) fields
    PList Nothing [] -> dciName con == "[]"
    _ -> False
  where
    isCon name =
      dciName con == nameText name
        && case resolvedNameEntity name of
          Just (EntityGlobal global) -> globalNameModule global == moduleIdentityName (dciOrigin con)
          _ -> False

-- The syntax tree has one declaration for each equation of a function.

-- | Merge the equations of each function into one declaration.
--
-- Most lists have no such function. The test for that does not allocate.
mergeEquations :: [Decl] -> [Decl]
mergeEquations decls
  | anyEquations decls = mergeAdjacent merge decls
  | otherwise = decls
  where
    anyEquations items =
      case items of
        first : rest@(second : _) -> sameFunction (peelDeclSourceSpan first) (peelDeclSourceSpan second) || anyEquations rest
        _ -> False
    sameFunction first second =
      case first of
        DeclValue (FunctionBind name _)
          | DeclValue (FunctionBind other _) <- second -> unqualifiedNameText name == unqualifiedNameText other
        _ -> False
    merge first second =
      case (peelDeclSourceSpan first, peelDeclSourceSpan second) of
        (DeclValue left, DeclValue right) | Just value <- mergeValues left right -> Just (replaceValue value first)
        _ -> Nothing
    replaceValue value decl =
      case decl of
        DeclSourceSpan location inner -> DeclSourceSpan location (replaceValue value inner)
        DeclTc ty inner -> DeclTc ty (replaceValue value inner)
        DeclError err inner -> DeclError err (replaceValue value inner)
        _ -> DeclValue value

mergeInstanceItems :: [InstanceDeclItem] -> [InstanceDeclItem]
mergeInstanceItems = mergeAdjacent merge
  where
    merge first second =
      case (first, second) of
        (InstanceItemSourceSpan location inner, _) -> InstanceItemSourceSpan location <$> merge inner second
        (_, InstanceItemSourceSpan _ inner) -> merge first inner
        (InstanceItemBind info left, InstanceItemBind _ right) -> InstanceItemBind info <$> mergeValues left right
        _ -> Nothing

mergeClassItems :: [ClassDeclItem] -> [ClassDeclItem]
mergeClassItems = mergeAdjacent merge
  where
    merge first second =
      case (first, second) of
        (ClassItemSourceSpan location inner, _) -> ClassItemSourceSpan location <$> merge inner second
        (_, ClassItemSourceSpan _ inner) -> merge first inner
        (ClassItemDefault info left, ClassItemDefault _ right) -> ClassItemDefault info <$> mergeValues left right
        _ -> Nothing

mergeValues :: ValueDecl -> ValueDecl -> Maybe ValueDecl
mergeValues left right =
  case (left, right) of
    (FunctionBind name matches, FunctionBind other more)
      | unqualifiedNameText name == unqualifiedNameText other -> Just (FunctionBind name (matches <> more))
    _ -> Nothing

-- | Merge each item with the items after it. The function gives the merged
-- item, or 'Nothing' for two items that do not belong together.
mergeAdjacent :: (a -> a -> Maybe a) -> [a] -> [a]
mergeAdjacent merge = foldr step []
  where
    step item (next : rest) | Just merged <- merge item next = merged : rest
    step item rest = item : rest
