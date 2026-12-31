-- | The type checker. It resolves the names of the surface program, checks the
-- types, and makes core terms.
module Cubical.Elaborate
  ( Failure (..),
    Output (..),
    elaborateDeclaration,
  )
where

import Control.Monad (foldM, unless, void, when)
import Cubical.Code (Code)
import Cubical.Convert
import Cubical.Core
import Cubical.Equivalence
import Cubical.Erase
import Cubical.Evaluate
import Cubical.Pretty
import Cubical.Signature
import Cubical.Surface
import Cubical.Univalent
import Data.List (find, tails, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)

data Failure = Failure Position String

-- | What a command gives.
data Output
  = -- | The text of a value.
    Shown String
  | -- | The code of a program that must run.
    ToRun Code

type Check = Either Failure

data Local
  = TermLocal Int
  | DimLocal Dim

data Context = Context
  { signature :: Signature,
    -- | A number that is larger than each variable of the context.
    next :: Int,
    locals :: Map Name Local,
    -- | The types of the free term variables.
    types :: Map Int Term,
    -- | The names of the free variables, for messages.
    printed :: Map Int Name
  }

failAt :: Position -> [String] -> Check a
failAt position = Left . Failure position . unlines

-- | The text of a term for a message. It is the value of the term, unless the
-- value is too long to read.
showTerm :: Context -> Term -> String
showTerm context term
  | null (drop 200 value) = value
  | otherwise = prettyTerm (printed context) (next context) term
  where
    value = showValue context term

showValue :: Context -> Term -> String
showValue context term = prettyTerm (printed context) (next context) (normalize (signature context) (next context) term)

evaluate :: Context -> Term -> Term
evaluate context = whnf (signature context) (next context)

equal :: Context -> Term -> Term -> Bool
equal context = convertible (signature context) (next context)

-- | Add a variable. The name @_@ is not in scope.
addTerm :: Name -> Term -> Context -> Context
addTerm name ty context =
  (addLocal name (TermLocal (next context)) context) {types = Map.insert (next context) ty (types context)}

addDim :: Name -> Context -> Context
addDim name context = addLocal name (DimLocal (DimFree (next context))) context

addLocal :: Name -> Local -> Context -> Context
addLocal name local context =
  context
    { next = next context + 1,
      locals = if name == "_" then locals context else Map.insert name local (locals context),
      printed = Map.insert (next context) name (printed context)
    }

-- | The context on a face. The face replaces interval variables.
restrictContext :: Restriction -> Context -> Context
restrictContext values context =
  context
    { locals = Map.map restrictLocal (locals context),
      types = Map.map (restrictTerm values) (types context)
    }
  where
    restrictLocal local =
      case local of
        TermLocal _ -> local
        DimLocal dim -> DimLocal (restrictDim values dim)

-- | Check a declaration. The result has the new signature, and the output of a
-- command.
elaborateDeclaration :: Signature -> Declaration -> Check (Signature, Maybe Output)
elaborateDeclaration known declaration =
  case declaration of
    Define position Partial _ name binders ty body -> do
      newName known position name
      (ty', _) <- inferType start (abstract Function binders ty)
      unless (givesPartial start ty') $
        failAt
          position
          [ "The type of the partial definition `" <> name <> "` must end in a partial data type.",
            "  Found type: " <> showTerm start ty'
          ]
      let recursive = insertEntry name (PartialDefinition ty' Nothing other) known
          other = otherForm known name ty' (Left ["The definition is partial."])
      body' <- check start {signature = recursive} (abstract lambda binders body) ty'
      code <- runTimeCode recursive position ("The definition `" <> name <> "`") body'
      Right (insertEntry name (PartialDefinition ty' (Just code) other) known, Nothing)
    Define position Total form name binders ty body -> do
      newName known position name
      (ty', _) <- inferType start (abstract Function binders ty)
      body' <- check start (abstract lambda binders body) ty'
      let runs = canRun position ("The definition `" <> name <> "`")
          separate = univalentCode known name body'
      (code, other) <-
        case form of
          Usual -> (\code -> (Right code, otherForm known name ty' separate)) <$> runs (eraseTerm known body')
          Univalent -> (\code -> (usualCode known name ty', Right code)) <$> runs separate
          NotRun -> let reason = ["The definition `" <> name <> "` is erased."] in Right (Left reason, Left reason)
      Right (insertEntry name (Definition ty' body' code other) known, Nothing)
    Declare position totality name binders level constructors -> do
      newName known position name
      signature' <- declareData start position (totality == Partial) name binders level constructors
      Right (signature', Nothing)
    Evaluate _ expr -> do
      (term, _) <- infer start expr
      Right (known, Just (Shown (showValue start term)))
    Execute position expr -> do
      (term, _) <- infer start expr
      code <- runTimeCode known position "This program" term
      Right (known, Just (ToRun code))
  where
    start = Context {signature = known, next = 0, locals = Map.empty, types = Map.empty, printed = Map.empty}
    lambda _ binder _ = Lambda binder
    abstract former binders body =
      foldr (\(Binder mode binder ty) inner -> Expr (exprPosition inner) (former mode binder ty inner)) body binders

-- | Is the type a partial data type, or a function type that ends in one?
givesPartial :: Context -> Term -> Bool
givesPartial context ty =
  case evaluate context ty of
    Pi _ _ domain codomain -> givesPartial (addTerm "_" domain context) (openTerm (Free (next context)) codomain)
    Data name _ -> dataPartial (lookupData (signature context) name)
    _ -> False

-- | The code of a closed term. The text says which term it is.
runTimeCode :: Signature -> Position -> String -> Term -> Check Code
runTimeCode known position what = canRun position what . eraseTerm known

-- | Give the reasons that a term has no code.
canRun :: Position -> String -> Either [String] a -> Check a
canRun position what = either (\reasons -> failAt position ((what <> " cannot run.") : map ("  " <>) reasons)) Right

newName :: Signature -> Position -> Name -> Check ()
newName known position name =
  when (Map.member name (entries known)) $
    failAt position ["The name `" <> name <> "` already has a definition."]

-- | Check a data type. Each recursive argument must be strictly positive, and
-- the universe of the data type must contain the type of each argument. A
-- constructor can use the constructors before it.
declareData :: Context -> Position -> Bool -> Name -> [Binder] -> Int -> [Constructor] -> Check Signature
declareData start position partial name binders level constructors = do
  (context, parameters) <- foldM addParameter (start, []) binders
  let withoutConstructors =
        DataInfo
          { dataParameters = [(mode, hint, ty) | (_, (mode, hint), ty) <- parameters],
            dataLevel = level,
            dataPartial = partial,
            dataHigher = or [not (null dims) | Constructor _ _ _ dims _ <- constructors],
            dataConstructors = []
          }
      variables = [(variable, binder) | (variable, binder, _) <- parameters]
      declare info constructor = do
        checked <- declareConstructor context {signature = insertData name info (signature context)} variables info constructor
        Right info {dataConstructors = dataConstructors info <> [checked]}
  info <- foldM declare withoutConstructors constructors
  Right (insertData name info (signature start))
  where
    addParameter (context, before) (Binder mode binder ty) = do
      (ty', _) <- inferType context ty
      let closed = closeTerms [(variable, found) | (variable, found, _) <- before] ty'
      Right (addTerm binder ty' context, before <> [(next context, (mode, Hint binder), closed)])

    declareConstructor own parameters info (Constructor place constructor arguments dims boundary) = do
      newName (signature own) place constructor
      let copy = copyElimination name (map (Free . fst) parameters) info
      (context, copy', _, checked) <- foldM (addArgument parameters (null dims)) (own, copy, [], []) arguments
      let inner = foldl (flip addDim) context dims
      ends <- concat <$> traverse (checkEnd parameters inner copy') boundary
      checkOverlaps inner place pure ends
      Right ConInfo {conName = constructor, conArguments = checked, conDims = map Hint dims, conBoundary = ends}

    addArgument parameters runs (context, copy, before, checked) (Binder mode binder ty) = do
      (ty', needed) <- inferType context ty
      when (needed > level) $
        failAt
          (exprPosition ty)
          [ "The type of the argument `" <> binder <> "` is too large for the data type.",
            "  Universe of the argument:  U " <> show needed,
            "  Universe of the data type: U " <> show level
          ]
      (positive, recursive) <- strictlyPositive context copy (map fst parameters) (exprPosition ty) ty'
      let argument =
            ArgInfo
              { argMode = mode,
                argHint = Hint binder,
                argType = closeTerms (parameters <> before) positive,
                argDependent = mentionsTerm (map fst before) positive,
                argRecursive = recursive
              }
      -- A value of the data type can run, thus `coe` can change this argument.
      when (runs && mode == Run) . void $
        runTimeCode (signature context) (exprPosition ty) ("The type of the argument `" <> binder <> "`") (argType argument)
      Right
        ( addTerm binder positive context,
          if recursive then addResult (next context) (Free (next context)) copy else copy,
          before <> [(next context, (mode, Hint binder))],
          checked <> [argument]
        )

    -- The value of a constructor of paths on one face.
    checkEnd parameters context copy (equations, body) = do
      (face, solution) <- checkFace context equations
      case solution of
        Nothing -> Right []
        Just values -> do
          let inside = restrictContext values context
              own = Data name (map (Free . fst) parameters)
          body' <- check inside body own
          checkPlain inside copy (exprPosition body) own body'
          Right [(face, body')]

    -- 'elim' must know its result for a value in a declaration. The declaration
    -- is not complete, thus the value cannot contain 'elim' for this data type.
    checkPlain context copy place ty value = do
      when (mentionsEliminator name value) $
        failAt place ["The declaration of `" <> name <> "` cannot use `elim` for `" <> name <> "`."]
      _ <- resultOf context place copy ty value
      Right ()

    -- A recursive argument is a value of the data type, or a function to it, or
    -- a path in it.
    strictlyPositive context copy parameters place ty
      | not (mentions ty) = Right (ty, False)
      | otherwise =
          case evaluate context ty of
            value | not (mentions value) -> Right (value, False)
            Data owner arguments | owner == name, arguments == map Free parameters -> Right (Data owner arguments, True)
            Pi mode hint domain codomain | not (mentions domain) -> do
              (codomain', recursive) <- strictlyPositive (addTerm "_" domain context) copy parameters place (openTerm (Free (next context)) codomain)
              Right (Pi mode hint domain (closeTerm (next context) codomain'), recursive)
            Path hint line left right -> do
              (line', recursive) <- strictlyPositive (addDim "_" context) copy parameters place (openDim (DimFree (next context)) line)
              unless recursive (wrongPosition place)
              let scope = closeDim (next context) line'
              checkPlain context copy place (openDim Zero scope) left
              checkPlain context copy place (openDim One scope) right
              Right (Path hint scope left right, True)
            _ -> wrongPosition place
      where
        mentions = mentionsNames (name : map conName (dataConstructors (lookupData (signature context) name)))

    wrongPosition place =
      failAt
        place
        [ "The data type `" <> name <> "` occurs in a position that is not permitted.",
          "A recursive argument must have the data type with the same parameters, or be a function or a path to it."
        ]

-- | Make a function of the free variables of a term.
closeTerms :: [(Int, (Mode, Hint))] -> Term -> Term
closeTerms variables term = foldr (\(variable, (mode, hint)) -> Lam mode hint . closeTerm variable) term variables

-- | Make a path of the free interval variables of a term.
closeDims :: [(Int, Hint)] -> Term -> Term
closeDims variables term = foldr (\(variable, hint) -> PathLam hint . closeDim variable) term variables

-- | Check a type, and find its universe.
inferType :: Context -> Expr -> Check (Term, Int)
inferType context expr = do
  (term, ty) <- infer context expr
  case evaluate context ty of
    Universe level -> Right (term, level)
    other -> failAt (exprPosition expr) ["Expected a type.", "  Found a value of type: " <> showTerm context other]

infer :: Context -> Expr -> Check (Term, Term)
infer context expr =
  case exprShape expr of
    Variable name -> inferVariable context position name
    Endpoint _ -> failAt position ["An interval expression is not a term."]
    UniverseAt level -> Right (Universe level, Universe (level + 1))
    Function mode binder domain codomain -> inferBinder (Pi mode) binder domain codomain
    Product binder left right -> inferBinder Sigma binder left right
    Apply function argument -> do
      typed <- infer context function
      applyTo context typed argument
    FirstOf pair -> do
      (pair', ty) <- infer context pair
      case evaluate context ty of
        Sigma _ left _ -> Right (First pair', left)
        other -> notPair pair other
    SecondOf pair -> do
      (pair', ty) <- infer context pair
      case evaluate context ty of
        Sigma _ _ right -> Right (Second pair', openTerm (First pair') right)
        other -> notPair pair other
    PathOver binder line left right -> do
      (line', level) <- inferType (addDim binder context) line
      let scope = closeDim (next context) line'
      left' <- check context left (openDim Zero scope)
      right' <- check context right (openDim One scope)
      Right (Path (Hint binder) scope left' right', Universe level)
    Equal left right -> do
      (left', ty) <- infer context left
      right' <- check context right ty
      Right (Path (Hint "_") (constantScope ty) left' right', Universe (levelOf context ty))
    Annotated term ty -> do
      (ty', _) <- inferType context ty
      term' <- check context term ty'
      Right (term', ty')
    Eliminate value (Just (binder, motive)) branches -> do
      (value', name, parameters) <- inferData context value
      (motive', _) <- inferType (addTerm binder (Data name parameters) context) motive
      let function = Lam Run (Hint binder) (closeTerm (next context) motive')
      term <- eliminator context position value' name parameters function branches
      Right (term, apply Run function value')
    Coercion from to binder line value -> do
      from' <- checkDim context from
      to' <- checkDim context to
      (line', _) <- inferType (addDim binder context) line
      let scope = closeDim (next context) line'
      value' <- check context value (openDim from' scope)
      Right (Coe from' to' (Hint binder) scope value', openDim to' scope)
    Composition from to ty tubes value -> inferComposition context from to ty tubes value
    GlueType base covers -> inferGlue context base covers
    UnglueValue value -> do
      (value', ty) <- infer context value
      case evaluate context ty of
        Glue base covers -> Right (Unglue covers value', base)
        other -> failAt position ["`unglue` needs a value of a `Glue` type.", "  Found type: " <> showTerm context other]
    Lambda _ _ -> unknownType "a function"
    Tuple _ _ -> unknownType "a pair"
    Reflexivity -> unknownType "`refl`"
    GlueValue _ _ -> unknownType "`glue`"
    Eliminate _ Nothing _ -> unknownType "`elim` without `return`"
  where
    position = exprPosition expr
    unknownType what = failAt position ["The checker cannot find the type of " <> what <> ". Write the type, for example `(term : type)`."]
    notPair pair other = failAt (exprPosition pair) ["Expected a pair.", "  Found type: " <> showTerm context other]
    inferBinder former binder left right = do
      (left', level) <- inferType context left
      (right', level') <- inferType (addTerm binder left' context) right
      Right (former (Hint binder) left' (closeTerm (next context) right'), Universe (max level level'))

inferVariable :: Context -> Position -> Name -> Check (Term, Term)
inferVariable context position name =
  case Map.lookup name (locals context) of
    Just (TermLocal variable) -> Right (Free variable, types context Map.! variable)
    Just (DimLocal _) -> failAt position ["The interval variable `" <> name <> "` is not a term."]
    Nothing ->
      case Map.lookup name (entries (signature context)) of
        Just (Definition {definitionType = ty}) -> Right (Global name, ty)
        Just (PartialDefinition {partialType = ty}) -> Right (Global name, ty)
        Just (DataType info) -> Right (dataFunction context name info)
        Just (ConstructorOf owner)
          | null (dataParameters info) -> Right (constructorFunction context owner [] constructor)
          | otherwise -> failAt position ["The checker cannot find the parameters of `" <> name <> "`. Write the type, for example `(term : type)`."]
          where
            info = lookupData (signature context) owner
            constructor = dataConstructors info !! constructorIndex info name
        Nothing -> failAt position ["The name `" <> name <> "` has no definition."]

-- | A data type as a function of its parameters, with the type of the function.
dataFunction :: Context -> Name -> DataInfo -> (Term, Term)
dataFunction context name info =
  telescopeFunction (next context) (dataParameters info) [] (\_ parameters -> (Data name parameters, Universe (dataLevel info)))

-- | A constructor as a function of its arguments, with the type of the function.
constructorFunction :: Context -> Name -> [Term] -> ConInfo -> (Term, Term)
constructorFunction context owner parameters constructor =
  telescopeFunction (next context) (map argumentBinder (conArguments constructor)) parameters $ \free arguments ->
    pathFunction free (conDims constructor) (Con (conName constructor) parameters arguments) (Data owner parameters)

-- | Make a path, a square, or a cube, with its type. The ends are the values at
-- 0 and 1.
pathFunction :: Int -> [Hint] -> ([Dim] -> Term) -> Term -> (Term, Term)
pathFunction start hints value ty = go start hints []
  where
    go _ [] found = (value found, ty)
    go free (hint : rest) found =
      let (body, line) = go (free + 1) rest (found <> [DimFree free])
          scope = closeDim free body
       in (PathLam hint scope, Path hint (closeDim free line) (openDim Zero scope) (openDim One scope))

-- | Make a function of a telescope. Each type in the telescope is a function of
-- the terms before it.
telescopeFunction :: Int -> [(Mode, Hint, Term)] -> [Term] -> (Int -> [Term] -> (Term, Term)) -> (Term, Term)
telescopeFunction start telescope before result = go start telescope []
  where
    go free [] found = result free found
    go free ((mode, hint, ty) : rest) found =
      let (body, codomain) = go (free + 1) rest (found <> [Free free])
       in (Lam mode hint (closeTerm free body), Pi mode hint (instantiate ty (before <> found)) (closeTerm free codomain))

-- | Apply a term to an argument. The type of the term selects a function or a path.
applyTo :: Context -> (Term, Term) -> Expr -> Check (Term, Term)
applyTo context (function, ty) argument =
  case evaluate context ty of
    Pi mode _ domain codomain -> do
      argument' <- check context argument domain
      Right (apply mode function argument', openTerm argument' codomain)
    Path _ line left right -> do
      dim <- checkDim context argument
      Right (PathApp left right function dim, openDim dim line)
    other -> failAt (exprPosition argument) ["There is an argument, but the term before it is not a function or a path.", "  Found type: " <> showTerm context other]

checkDim :: Context -> Expr -> Check Dim
checkDim context expr =
  case exprShape expr of
    Endpoint False -> Right Zero
    Endpoint True -> Right One
    Variable name
      | Just (DimLocal dim) <- Map.lookup name (locals context) -> Right dim
    _ -> failAt (exprPosition expr) ["Expected an interval expression: 0, 1, or an interval variable."]

check :: Context -> Expr -> Term -> Check Term
check context expr goal =
  case (exprShape expr, evaluate context goal) of
    (Lambda binder body, Pi mode _ domain codomain) -> do
      body' <- check (addTerm binder domain context) body (openTerm (Free (next context)) codomain)
      Right (Lam mode (Hint binder) (closeTerm (next context) body'))
    (Lambda binder body, Path _ line left right) -> do
      body' <- check (addDim binder context) body (openDim (DimFree (next context)) line)
      let scope = closeDim (next context) body'
      sameEnd "0" left (openDim Zero scope)
      sameEnd "1" right (openDim One scope)
      Right (PathLam (Hint binder) scope)
    (Tuple left right, Sigma _ first second) -> do
      left' <- check context left first
      right' <- check context right (openTerm left' second)
      Right (Pair left' right')
    (Reflexivity, Path _ line left right) -> do
      let inner = addDim "_" context
      unless (equal inner (openDim Zero line) (openDim (DimFree (next context)) line)) $
        failAt position ["`refl` needs a path in one type, but the type changes along the path."]
      unless (equal context left right) $
        failAt position ["The ends of the path are not equal by evaluation.", "  Left end:  " <> showTerm context left, "  Right end: " <> showTerm context right]
      Right (PathLam (Hint "_") (constantScope left))
    (GlueValue base given, Glue ty covers) -> checkGlue context position base given ty covers
    (Eliminate value Nothing branches, _) -> do
      (value', name, parameters) <- inferData context value
      eliminator context position value' name parameters (motiveFor value') branches
    (_, Data owner parameters)
      | (Expr place (Variable name), arguments) <- spine expr,
        Map.notMember name (locals context),
        Just (ConstructorOf owner') <- Map.lookup name (entries (signature context)),
        owner == owner' -> do
          let info = lookupData (signature context) owner
              function = constructorFunction context owner parameters (dataConstructors info !! constructorIndex info name)
          typed <- foldM (applyTo context) function arguments
          subsumed place typed
    _ -> infer context expr >>= subsumed position
  where
    position = exprPosition expr

    subsumed place (term, ty)
      | subtype (evaluate context ty) (evaluate context goal) = Right term
      | otherwise = failAt place ["The types are not equal.", "  Expected: " <> showTerm context goal, "  Found:    " <> showTerm context ty]
    -- A type of a universe is also a type of each larger universe.
    subtype (Universe level) (Universe level') = level <= level'
    subtype ty other = equal context ty other

    sameEnd end wanted found =
      unless (equal context wanted found) $
        failAt position ["The path has a wrong end at " <> end <> ".", "  Expected: " <> showTerm context wanted, "  Found:    " <> showTerm context found]

    -- If the value is a variable, the motive can use it. Then no other type in
    -- the context can contain the variable, because these types do not change.
    motiveFor value =
      Lam Run (Hint "x") $
        case value of
          Free variable | not (any (mentionsTerm [variable]) (types context)) -> closeTerm variable goal
          _ -> constantScope goal

    spine term =
      case exprShape term of
        Apply function argument -> (<> [argument]) <$> spine function
        _ -> (term, [])

-- | Check a term that must be a value of a data type.
inferData :: Context -> Expr -> Check (Term, Name, [Term])
inferData context expr = do
  (term, ty) <- infer context expr
  case evaluate context ty of
    Data name parameters -> Right (term, name, parameters)
    other -> failAt (exprPosition expr) ["`elim` needs a value of a data type.", "  Found type: " <> showTerm context other]

-- | Check the branches of @elim@. There is one branch for each constructor.
eliminator :: Context -> Position -> Term -> Name -> [Term] -> Term -> [Branch] -> Check Term
eliminator context position value name parameters motive branches = do
  let info = lookupData (signature context) name
      known = map conName (dataConstructors info)
      found = [constructor | Branch _ constructor _ _ <- branches]
  case (found \\ known, known \\ found) of
    (extra : _, _) -> failAt position ["The branch for `" <> extra <> "` is not correct. `" <> name <> "` has no such constructor, or there are two branches."]
    (_, missing : _) -> failAt position ["There is no branch for the constructor `" <> missing <> "`."]
    _ -> Right ()
  -- If not, a type or a proof could use a value that evaluation never gives.
  let inner = addTerm "x" (Data name parameters) context
      goal = apply Run motive (Free (next context))
  unless (not (dataPartial info) || givesPartial inner goal) $
    failAt
      position
      [ "`" <> name <> "` is a partial data type, thus the type of this `elim` must end in a partial data type.",
        "  Found type: " <> showTerm inner goal
      ]
  done <- foldM method Elimination {motiveOf = motive, methodsOf = Map.empty, resultsOf = Map.empty} (dataConstructors info)
  Right (Elim name parameters motive (map (methodsOf done Map.!) known) value)
  where
    method done constructor =
      case find (\(Branch _ found _ _) -> found == conName constructor) branches of
        Just (Branch place _ binders body) -> do
          let arguments = conArguments constructor
              recursive = [index | (index, ArgInfo {argRecursive = True}) <- zip [0 ..] arguments]
              needed = length arguments + length recursive + length (conDims constructor)
              (argumentNames, others) = splitAt (length arguments) binders
              (resultNames, dimNames) = splitAt (length recursive) others
          unless (length binders == needed) $
            failAt
              place
              [ "The branch for `" <> conName constructor <> "` needs " <> show needed <> " names, but it has " <> show (length binders) <> ".",
                "Write a name for each argument, then a name for the result of each recursive argument.",
                "After these names, write a name for each interval variable."
              ]
          let addArgument (inner, values) (binder, argument) =
                (addTerm binder (instantiate (argType argument) (parameters <> values)) inner, values <> [Free (next inner)])
              (withArguments, arguments') = foldl addArgument (context, []) (zip argumentNames arguments)
              addRecursive (inner, elimination) (binder, index) = do
                let variable = next context + index
                ty <- resultType inner place elimination (types inner Map.! variable) (Free variable)
                Right (addTerm binder ty inner, addResult variable (Free (next inner)) elimination)
          (withResults, elimination) <- foldM addRecursive (withArguments, done) (zip resultNames recursive)
          let inner = foldl (flip addDim) withResults dimNames
              dims = zip [next withResults ..] (map Hint dimNames)
              dims' = map (DimFree . fst) dims
          body' <- check inner body (apply Run motive (Con (conName constructor) parameters arguments' dims'))
          -- On each face, the branch must agree with the branches of the
          -- constructors before it.
          sequence_
            [ do
                let inside = restrictContext values inner
                    found = restrictTerm values body'
                wanted <- resultOf inside place elimination (Data name parameters) (restrictTerm values end)
                unless (equal inside wanted found) $
                  failAt
                    (exprPosition body)
                    [ "The branch for `" <> conName constructor <> "` has a wrong value on the face " <> prettyFace (printed inner) face <> ".",
                      "  Expected: " <> showTerm inside wanted,
                      "  Found:    " <> showTerm inside found
                    ]
            | (face, end) <- boundaryAt constructor parameters arguments' dims',
              Just values <- [solveFace face]
            ]
          -- The result for an erased argument is also erased.
          let modes = map argMode arguments <> [argMode argument | argument <- arguments, argRecursive argument]
              terms = zip [next context ..] (zip modes (map Hint (argumentNames <> resultNames)))
          Right done {methodsOf = Map.insert (conName constructor) (closeTerms terms (closeDims dims body')) (methodsOf done)}
        Nothing -> failAt position ["There is no branch for the constructor `" <> conName constructor <> "`."]

-- | The motive of an elimination, the methods that are complete, and the result
-- for each recursive argument.
data Elimination = Elimination
  { motiveOf :: Term,
    methodsOf :: Map Name Term,
    resultsOf :: Map Int Term
  }

addResult :: Int -> Term -> Elimination -> Elimination
addResult variable result elimination = elimination {resultsOf = Map.insert variable result (resultsOf elimination)}

-- | The elimination that replaces each constructor with itself.
copyElimination :: Name -> [Term] -> DataInfo -> Elimination
copyElimination name parameters info =
  Elimination
    { motiveOf = Lam Run (Hint "_") (constantScope (Data name parameters)),
      methodsOf = Map.fromList [(conName constructor, method constructor) | constructor <- dataConstructors info],
      resultsOf = Map.empty
    }
  where
    method constructor =
      closeTerms (arguments <> results) (closeDims dims (Con (conName constructor) parameters (map (Free . fst) arguments) (map (DimFree . fst) dims)))
      where
        start = length parameters
        named argument = (argMode argument, argHint argument)
        arguments = zip [start ..] (map named (conArguments constructor))
        results = zip [start + length arguments ..] [named argument | argument <- conArguments constructor, argRecursive argument]
        dims = zip [start + length arguments + length results ..] (conDims constructor)

-- | The type of the result for a recursive argument.
resultType :: Context -> Position -> Elimination -> Term -> Term -> Check Term
resultType context position elimination ty argument =
  case ty of
    Pi mode hint domain codomain ->
      Pi mode hint domain . closeTerm (next context)
        <$> resultType (addTerm "_" domain context) position elimination (openTerm (Free (next context)) codomain) (App mode argument (Free (next context)))
    Path hint line left right -> do
      let i = DimFree (next context)
      line' <- resultType (addDim "_" context) position elimination (openDim i line) (PathApp left right argument i)
      Path hint (closeDim (next context) line')
        <$> resultOf context position elimination (openDim Zero line) left
        <*> resultOf context position elimination (openDim One line) right
    _ -> Right (apply Run (motiveOf elimination) argument)

-- | The result of an elimination for a value of the type of a recursive
-- argument. The value can use only constructors, @hcom@, and arguments that
-- have a result.
resultOf :: Context -> Position -> Elimination -> Term -> Term -> Check Term
resultOf context position elimination = traverseShape (next context) result
  where
    result free value =
      case whnf (signature context) free value of
        Con name parameters arguments dims
          | Just method <- Map.lookup name (methodsOf elimination) -> do
              let info = snd (lookupConstructor (signature context) name)
              results <-
                sequenceA
                  [ traverseShape free result ty argument
                  | (ArgInfo {argRecursive = True}, ty, argument) <- zip3 (conArguments info) (argumentTypes info parameters arguments) arguments
                  ]
              Right (applyMethod method (arguments <> results) dims)
        HCom from to ty tubes base
          | Data name _ <- whnf (signature context) free ty,
            dataHigher (lookupData (signature context) name) -> do
              let tube (face, body) =
                    (\body' -> [(face, \_ i -> openDim i (closeDim free body')) | Just _ <- [solveFace face]])
                      <$> result (free + 1) (openDim (DimFree free) (maybe body (`restrictScope` body) (solveFace face)))
              tubes' <- concat <$> traverse tube tubes
              com free from to (\_ i -> apply Run (motiveOf elimination) (HCom from i ty tubes base)) tubes' <$> result free base
        neutral -> fst <$> argumentResult free neutral

    -- A recursive argument, applied to terms and interval expressions. The
    -- second part is the type before the elimination.
    argumentResult free term =
      case term of
        Free variable
          | Just known <- Map.lookup variable (resultsOf elimination) -> Right (known, types context Map.! variable)
        App mode function argument -> do
          (function', ty) <- argumentResult free function
          case ty of
            Pi _ _ _ codomain -> Right (App mode function' argument, openTerm argument codomain)
            _ -> unknown
        PathApp left right path dim -> do
          (path', ty) <- argumentResult free path
          case ty of
            Path _ line _ _ -> do
              left' <- traverseShape free result (openDim Zero line) left
              right' <- traverseShape free result (openDim One line) right
              Right (PathApp left' right' path' dim, openDim dim line)
            _ -> unknown
        _ -> unknown

    unknown = failAt position ["This value must use only constructors, `hcom`, and recursive arguments."]

-- | The interval expressions of a face, and the values that make it true.
checkFace :: Context -> [Equation] -> Check (Face, Maybe Restriction)
checkFace context equations = do
  face <- traverse (\(left, right) -> (,) <$> checkDim context left <*> checkDim context right) equations
  Right (face, solveFace face)

-- | Two branches must agree where their faces are both true.
checkOverlaps :: Context -> Position -> (a -> [Term]) -> System a -> Check ()
checkOverlaps context position parts branches =
  sequence_
    [ failAt position ["Two branches do not agree where their faces are both true.", "  First face:  " <> showFace face, "  Second face: " <> showFace face']
    | (face, one) : rest <- tails branches,
      (face', other) <- rest,
      not (and (zipWith (agreeOnFace (signature context) (next context) (face <> face')) (parts one) (parts other)))
    ]
  where
    showFace = prettyFace (printed context)

inferComposition :: Context -> Expr -> Expr -> Expr -> [([Equation], Name, Expr)] -> Expr -> Check (Term, Term)
inferComposition context from to ty tubes value = do
  from' <- checkDim context from
  to' <- checkDim context to
  (ty', _) <- inferType context ty
  value' <- check context value ty'
  let tube (equations, binder, body) = do
        (face, solution) <- checkFace context equations
        case solution of
          Nothing -> Right []
          Just values -> do
            let inside = restrictContext values context
            body' <- check (addDim binder inside) body (restrictTerm values ty')
            let scope = closeDim (next context) body'
                start = openDim (restrictDim values from') scope
            unless (equal inside start (restrictTerm values value')) $
              failAt
                (exprPosition body)
                [ "The branch does not start at the base.",
                  "  Base:   " <> showTerm inside (restrictTerm values value'),
                  "  Branch: " <> showTerm inside start
                ]
            Right [(face, scope)]
  tubes' <- concat <$> traverse tube tubes
  checkOverlaps (addDim "i" context) (exprPosition value) (\scope -> [openDim (DimFree (next context)) scope]) tubes'
  Right (HCom from' to' ty' tubes' value', ty')

inferGlue :: Context -> Expr -> [([Equation], Expr, Expr)] -> Check (Term, Term)
inferGlue context base covers = do
  (base', level) <- inferType context base
  let cover (equations, ty, equiv) = do
        (face, solution) <- checkFace context equations
        case solution of
          Nothing -> Right []
          Just values -> do
            let inside = restrictContext values context
            (ty', level') <- inferType inside ty
            equiv' <- check inside equiv (equivalence (next context) ty' (restrictTerm values base'))
            Right [((face, Cover ty' equiv'), level')]
  checked <- concat <$> traverse cover covers
  let covers' = map fst checked
  checkOverlaps context (exprPosition base) (\(Cover ty equiv) -> [ty, equiv]) covers'
  Right (Glue base' covers', Universe (maximum (level : map snd checked)))

-- | Check @glue@. The value needs one branch for each branch of the type.
checkGlue :: Context -> Position -> Expr -> [([Equation], Expr)] -> Term -> System Cover -> Check Term
checkGlue context position base given ty covers = do
  base' <- check context base ty
  branches <- traverse (\(equations, body) -> (,body) <$> checkFace context equations) given
  let live = [(index :: Int, face, body) | (index, ((face, solution), body)) <- zip [0 ..] branches, isJust solution]
      part (face, piece) =
        case solveFace face of
          Nothing -> Right []
          Just values ->
            case find (\(_, face', _) -> all (\(left, right) -> restrictDim values left == restrictDim values right) face') live of
              Nothing -> failAt position ["`glue` has no branch for the face " <> prettyFace (printed context) face <> "."]
              Just (index, _, body) -> do
                let inside = restrictContext values context
                    Cover ty' equiv = restrictCover values piece
                body' <- check inside body ty'
                let image = App Run (First equiv) body'
                unless (equal inside image (restrictTerm values base')) $
                  failAt
                    (exprPosition body)
                    [ "The equivalence does not move the branch to the base.",
                      "  Base:   " <> showTerm inside (restrictTerm values base'),
                      "  Branch: " <> showTerm inside image
                    ]
                Right [(index, (face, (piece, body')))]
  parts <- concat <$> traverse part covers
  case find (\(index, _, _) -> isNothing (lookup index parts)) live of
    Just (_, face, _) -> failAt position ["The type has no branch for the face " <> prettyFace (printed context) face <> "."]
    Nothing -> Right ()
  checkOverlaps context position (\(_, body) -> [body]) (map snd parts)
  Right (GlueTerm (map snd parts) base')

-- | The universe of a type that is already checked.
levelOf :: Context -> Term -> Int
levelOf context ty =
  case evaluate context ty of
    Universe level -> level + 1
    Pi _ _ domain codomain -> max (levelOf context domain) (belowTerm domain codomain)
    Sigma _ left right -> max (levelOf context left) (belowTerm left right)
    Path _ line _ _ -> levelOf (addDim "_" context) (openDim (DimFree (next context)) line)
    Data name _ -> dataLevel (lookupData (signature context) name)
    Glue base covers ->
      maximum $
        levelOf context base
          : [levelOf (restrictContext values context) (restrictTerm values (coverType cover)) | (face, cover) <- covers, Just values <- [solveFace face]]
    neutral ->
      case evaluate context (typeOfNeutral context neutral) of
        Universe level -> level
        _ -> error "aihc-cubical: a type has no universe"
  where
    belowTerm domain codomain = levelOf (addTerm "_" domain context) (openTerm (Free (next context)) codomain)

-- | The type of a term that an unknown variable stops.
typeOfNeutral :: Context -> Term -> Term
typeOfNeutral context term =
  case term of
    Free variable -> types context Map.! variable
    Global name
      | Just (PartialDefinition {partialType = ty}) <- Map.lookup name (entries (signature context)) -> ty
    App _ function argument
      | Pi _ _ _ codomain <- typeOf function -> openTerm argument codomain
    First pair
      | Sigma _ left _ <- typeOf pair -> left
    Second pair
      | Sigma _ _ right <- typeOf pair -> openTerm (First pair) right
    PathApp _ _ path dim
      | Path _ line _ _ <- typeOf path -> openDim dim line
    Elim _ _ motive _ value -> apply Run motive value
    Coe _ to _ line _ -> openDim to line
    HCom _ _ ty _ _ -> ty
    Unglue _ value
      | Glue base _ <- typeOf value -> base
    _ -> error "aihc-cubical: a term has no type"
  where
    typeOf = evaluate context . typeOfNeutral context
