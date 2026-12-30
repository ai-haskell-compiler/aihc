-- | The type checker. It resolves the names of the surface program, checks the
-- types, and makes core terms.
module Cubical.Elaborate
  ( Failure (..),
    elaborateDeclaration,
  )
where

import Control.Monad (foldM, unless, when)
import Cubical.Convert
import Cubical.Core
import Cubical.Equivalence
import Cubical.Evaluate
import Cubical.Pretty
import Cubical.Signature
import Cubical.Surface
import Data.List (find, tails, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)

data Failure = Failure Position String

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

-- | Check a declaration. The result has the new signature, and the text that
-- the declaration prints.
elaborateDeclaration :: Signature -> Declaration -> Check (Signature, [String])
elaborateDeclaration known declaration =
  case declaration of
    Define position name binders ty body -> do
      newName known position name
      (ty', _) <- inferType start (abstract Function binders ty)
      body' <- check start (abstract (\binder _ -> Lambda binder) binders body) ty'
      Right (insertEntry name (Definition ty' body') known, [])
    Declare position name binders level constructors -> do
      newName known position name
      signature' <- declareData start position name binders level constructors
      Right (signature', [])
    Evaluate _ expr -> do
      (term, _) <- infer start expr
      Right (known, [showValue start term])
  where
    start = Context {signature = known, next = 0, locals = Map.empty, types = Map.empty, printed = Map.empty}
    abstract former binders body =
      foldr (\(Binder binder ty) inner -> Expr (exprPosition inner) (former binder ty inner)) body binders

newName :: Signature -> Position -> Name -> Check ()
newName known position name =
  when (Map.member name (entries known)) $
    failAt position ["The name `" <> name <> "` already has a definition."]

insertEntry :: Name -> Entry -> Signature -> Signature
insertEntry name entry = Signature . Map.insert name entry . entries

-- | Check a data type. Each recursive argument must be strictly positive, and
-- the universe of the data type must contain the type of each argument.
declareData :: Context -> Position -> Name -> [Binder] -> Int -> [Constructor] -> Check Signature
declareData start position name binders level constructors = do
  (context, parameters) <- foldM addParameter (start, []) binders
  let info = DataInfo {dataParameters = [(hint, ty) | (_, hint, ty) <- parameters], dataLevel = level, dataConstructors = []}
      own = context {signature = insertEntry name (DataType info) (signature context)}
      variables = [(variable, hint) | (variable, hint, _) <- parameters]
  checked <- traverse (declareConstructor own variables) constructors
  case [conName constructor | constructor : rest <- tails checked, conName constructor `elem` name : map conName rest] of
    duplicate : _ -> failAt position ["The name `" <> duplicate <> "` occurs two times in this declaration."]
    [] ->
      Right $
        foldr
          (\constructor -> insertEntry (conName constructor) (ConstructorOf name))
          (insertEntry name (DataType info {dataConstructors = checked}) (signature start))
          checked
  where
    addParameter (context, before) (Binder binder ty) = do
      (ty', _) <- inferType context ty
      let closed = closeOver [(variable, hint) | (variable, hint, _) <- before] ty'
      Right (addTerm binder ty' context, before <> [(next context, Hint binder, closed)])

    declareConstructor own parameters (Constructor place constructor arguments) = do
      newName (signature own) place constructor
      (_, _, checked) <- foldM (addArgument parameters) (own, [], []) arguments
      Right ConInfo {conName = constructor, conArguments = checked}

    addArgument parameters (context, before, checked) (Binder binder ty) = do
      (ty', needed) <- inferType context ty
      when (needed > level) $
        failAt
          (exprPosition ty)
          [ "The type of the argument `" <> binder <> "` is too large for the data type.",
            "  Universe of the argument:  U " <> show needed,
            "  Universe of the data type: U " <> show level
          ]
      (positive, recursive) <- strictlyPositive context (map fst parameters) (exprPosition ty) ty'
      let argument =
            ArgInfo
              { argHint = Hint binder,
                argType = closeOver (parameters <> before) positive,
                argDependent = mentionsTerm (map fst before) positive,
                argRecursive = recursive
              }
      Right (addTerm binder positive context, before <> [(next context, Hint binder)], checked <> [argument])

    closeOver variables ty = foldr (\(variable, hint) -> Lam hint . closeTerm variable) ty variables

    -- A recursive argument is a value of the data type, or a function to it.
    -- The result has the number of the function arguments.
    strictlyPositive context parameters place ty
      | not (mentionsData name ty) = Right (ty, Nothing)
      | otherwise =
          case evaluate context ty of
            value | not (mentionsData name value) -> Right (value, Nothing)
            Data _ arguments | arguments == map Free parameters -> Right (Data name arguments, Just 0)
            Pi hint domain codomain | not (mentionsData name domain) -> do
              let variable = next context
              (codomain', count) <- strictlyPositive (addTerm "_" domain context) parameters place (openTerm (Free variable) codomain)
              Right (Pi hint domain (closeTerm variable codomain'), (+ 1) <$> count)
            _ ->
              failAt
                place
                [ "The data type `" <> name <> "` occurs in a position that is not permitted.",
                  "A recursive argument must have the data type with the same parameters, or be a function to it."
                ]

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
    Function binder domain codomain -> inferBinder Pi binder domain codomain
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
      let function = Lam (Hint binder) (closeTerm (next context) motive')
      term <- eliminator context position value' name parameters function branches
      Right (term, apply function value')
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
        Just (Definition ty _) -> Right (Global name, ty)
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
  telescopeFunction (next context) [(argHint info, argType info) | info <- conArguments constructor] parameters $ \_ arguments ->
    (Con (conName constructor) parameters arguments, Data owner parameters)

-- | Make a function of a telescope. Each type in the telescope is a function of
-- the terms before it.
telescopeFunction :: Int -> [(Hint, Term)] -> [Term] -> (Int -> [Term] -> (Term, Term)) -> (Term, Term)
telescopeFunction start telescope before result = go start telescope []
  where
    go free [] found = result free found
    go free ((hint, ty) : rest) found =
      let (body, codomain) = go (free + 1) rest (found <> [Free free])
       in (Lam hint (closeTerm free body), Pi hint (instantiate ty (before <> found)) (closeTerm free codomain))

-- | Apply a term to an argument. The type of the term selects a function or a path.
applyTo :: Context -> (Term, Term) -> Expr -> Check (Term, Term)
applyTo context (function, ty) argument =
  case evaluate context ty of
    Pi _ domain codomain -> do
      argument' <- check context argument domain
      Right (apply function argument', openTerm argument' codomain)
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
    (Lambda binder body, Pi _ domain codomain) -> do
      body' <- check (addTerm binder domain context) body (openTerm (Free (next context)) codomain)
      Right (Lam (Hint binder) (closeTerm (next context) body'))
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
      Lam (Hint "x") $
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
  methods <- traverse method (dataConstructors info)
  Right (Elim name parameters motive methods value)
  where
    method constructor =
      case find (\(Branch _ found _ _) -> found == conName constructor) branches of
        Just (Branch place _ binders body) -> do
          unless (length binders == methodCount constructor) $
            failAt
              place
              [ "The branch for `" <> conName constructor <> "` needs " <> show (methodCount constructor) <> " names, but it has " <> show (length binders) <> ".",
                "Write a name for each argument, and then a name for the result of each recursive argument."
              ]
          check context (foldr (\binder -> Expr place . Lambda binder) body binders) (methodType constructor)
        Nothing -> failAt position ["There is no branch for the constructor `" <> conName constructor <> "`."]

    methodType constructor =
      snd . telescopeFunction (next context) [(argHint info, argType info) | info <- arguments] parameters $ \free values ->
        let results =
              [ resultType free count (instantiate (argType info) (parameters <> take index values)) argument
              | (index, info@ArgInfo {argRecursive = Just count}, argument) <- zip3 [0 ..] arguments values
              ]
         in (Universe 0, foldr arrow (apply motive (Con (conName constructor) parameters values)) results)
      where
        arguments = conArguments constructor

    -- The type of the result for a recursive argument.
    resultType :: Int -> Int -> Term -> Term -> Term
    resultType free count ty argument =
      case ty of
        Pi hint domain codomain
          | count > 0 ->
              Pi hint domain (bindTerm free (\free' variable -> resultType free' (count - 1) (openTerm variable codomain) (App argument variable)))
        _ -> apply motive argument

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
                let image = App (First equiv) body'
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
    Pi _ domain codomain -> max (levelOf context domain) (belowTerm domain codomain)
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
    App function argument
      | Pi _ _ codomain <- typeOf function -> openTerm argument codomain
    First pair
      | Sigma _ left _ <- typeOf pair -> left
    Second pair
      | Sigma _ _ right <- typeOf pair -> openTerm (First pair) right
    PathApp _ _ path dim
      | Path _ line _ _ <- typeOf path -> openDim dim line
    Elim _ _ motive _ value -> apply motive value
    Coe _ to _ line _ -> openDim to line
    HCom _ _ ty _ _ -> ty
    Unglue _ value
      | Glue base _ <- typeOf value -> base
    _ -> error "aihc-cubical: a term has no type"
  where
    typeOf = evaluate context . typeOfNeutral context
