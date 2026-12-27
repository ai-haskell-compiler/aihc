{-# LANGUAGE OverloadedStrings #-}

-- | Lift closed constructor expressions into private constants.
module Aihc.Fc.ConstantLift (liftConstants) where

import Aihc.Fc.Imports (exprReferences, typeReferences)
import Aihc.Fc.Name
import Aihc.Fc.Simplify (collectSpine, isConstructorName)
import Aihc.Fc.Size (isLiftedType)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), lookupHeaderType, substType, typeEnvFromProgram, viewForAll, viewFun)
import Aihc.Resolve (PackageId)
import Control.Monad (foldM, guard)
import Control.Monad.Trans.State.Strict (State, get, modify', put, runState)
import Data.Char (isAlphaNum, isAscii, ord)
import Data.Either (rights)
import Data.Functor.Compose (Compose (..))
import Data.Functor.Identity (Identity (..))
import Data.IntSet qualified as IntSet
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Monoid (All (..))
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T
import Numeric (showHex)

data LiftState = LiftState
  { -- | The module that the new constants belong to.
    liftHome :: !Home,
    liftNext :: !Int,
    liftNames :: !(Set Name),
    liftKnown :: !(Map Expr Name),
    liftDecls :: ![Decl],
    liftSites :: !Int
  }

-- | Return the program, the number of new constants, and the number of sites.
-- The pass preserves lazy fields. It does not evaluate a constant early.
-- Local term, type, and coercion references prevent a lift.
liftConstants :: PackageId -> Home -> Program -> (Program, Int, Int)
liftConstants primPackage home program =
  let types = typeEnvFromProgram primPackage program
      -- The top-level values that are in weak-head normal form by
      -- their syntax: a strict field of a constant can hold one.
      env = types {teEvaluated = staticTopLevelValues types program}
      initial = LiftState home 0 (Map.keysSet (teHeaders env)) (earlierConstants env program) [] 0
      (decls, final) = runState (mapM (liftDecl env) (programDecls program)) initial
   in ( program {programDecls = decls <> reverse (liftDecls final)},
        length (liftDecls final),
        liftSites final
      )

liftDecl :: TypeEnv -> Decl -> State LiftState Decl
liftDecl env declaration =
  case declaration of
    DeclVal value -> do
      -- The existing declaration already shares its root expression,
      -- also under the casts around it. A lift of the application under
      -- the casts would leave the declaration a thunk that evaluates to
      -- the constant, in place of the value it is.
      body <- walkRoot (valBody value)
      pure (DeclVal value {valBody = body})
      where
        walkRoot expression =
          case expression of
            ExCast inner coercion -> (`ExCast` coercion) <$> walkRoot inner
            ExPack package witness inner -> ExPack package witness <$> walkRoot inner
            _ -> traverseChildren (\part -> liftExpr env (valName value) part >>= settle (valName value)) expression
    _ -> pure declaration

-- | An expression after the walk, with two facts for the expression around
-- it. Each fact comes from the facts of the parts, so the pass examines each
-- part one time. A long list has a constructor application in each tail.
-- The facts are lazy, because only a constructor application needs them.
data Walked = Walked
  { walkedExpr :: Expr,
    -- | Whether the expression has no local reference.
    walkedClosed :: Bool,
    -- | Whether each strict field of the constructor application, and of
    -- each constructor application in its fields, gets a static value. See
    -- 'constantType'.
    walkedStatic :: Bool,
    -- | The type of a constant that the pass did not lift yet, because it
    -- is no static object. A constant around it holds it, and then the two
    -- are one thunk. See 'settle'.
    walkedPending :: Maybe Type
  }

-- | Lift the constructor applications in an expression.
--
-- The pass lifts the applications in the fields first. A static object
-- holds only names and literals, so a field with an application would make
-- the constant a thunk. A field with a call makes each constant around it a
-- thunk. A lift of its parts would only give more thunks, so the outermost
-- constant keeps them.
liftExpr :: TypeEnv -> Name -> Expr -> State LiftState Walked
liftExpr env owner expression =
  case collectSpine expression of
    (ExVar constructor, arguments@(_ : _))
      | isConstructorName constructor -> do
          walked <- mapM (traverse (liftExpr env owner)) arguments
          let walkedArguments = fmap walkedExpr <$> walked
              closed = isTop constructor && all (either (all isTop . typeReferences) walkedClosed) walked
              static = strictFieldsStatic env constructor (rights arguments) && all walkedStatic (rights walked)
              rebuild = foldl' applyArgument (ExVar constructor)
          case guard (closed && static) *> constantType env constructor arguments of
            Nothing -> do
              settled <- mapM (traverse (settle owner)) walked
              pure (Walked (rebuild settled) closed static Nothing)
            Just ty
              | all (isOperand . walkedExpr) (rights walked) -> do
                  constant <- liftConstant owner ty (rebuild walkedArguments)
                  pure (Walked constant True True Nothing)
              | otherwise -> pure (Walked (rebuild walkedArguments) True True (Just ty))
    _ -> do
      (All closedParts, walked) <- getCompose (traverseChildren walkPart expression)
      pure (Walked walked (closedParts && all isTop ownReferences) True Nothing)
  where
    applyArgument function = either (ExTyApp function) (ExApp function)
    walkPart part = Compose $ do
      walked <- liftExpr env owner part
      settled <- settle owner walked
      pure (All (walkedClosed walked), settled)
    -- The references of the expression without its parts. The owner is a
    -- top-level name.
    ownReferences = exprReferences (runIdentity (traverseChildren (const (Identity (ExVar owner))) expression))

-- | Whether a field of a static object can hold the expression: a name or a
-- literal.
isOperand :: Expr -> Bool
isOperand expression =
  case expression of
    ExVar {} -> True
    ExLit {} -> True
    ExCoercion {} -> True
    ExTyApp body _ -> isOperand body
    ExCast body _ -> isOperand body
    ExPack _ _ payload -> isOperand payload
    _ -> False

-- | Lift a constant that no other constant holds.
settle :: Name -> Walked -> State LiftState Expr
settle owner walked =
  case walkedPending walked of
    Just ty -> liftConstant owner ty (walkedExpr walked)
    Nothing -> pure (walkedExpr walked)

-- | The name of the constant for a closed constructor application.
liftConstant :: Name -> Type -> Expr -> State LiftState Expr
liftConstant owner ty constant = do
  state <- get
  modify' (\current -> current {liftSites = liftSites current + 1})
  case Map.lookup constant (liftKnown state) of
    Just name -> pure (ExVar name)
    Nothing -> do
      name <- freshConstant (constantBaseName (liftHome state) owner constant)
      let declaration = DeclVal (ValDecl Private name ty constant (InlineNever NeverActive))
      modify' (\current -> current {liftKnown = Map.insert constant name (liftKnown current), liftDecls = declaration : liftDecls current})
      pure (ExVar name)

traverseChildren :: (Applicative f) => (Expr -> f Expr) -> Expr -> f Expr
traverseChildren walk expression =
  case expression of
    ExVar {} -> pure expression
    ExLit {} -> pure expression
    ExCoercion {} -> pure expression
    ExApp function argument -> ExApp <$> walk function <*> walk argument
    ExTyApp function ty -> (`ExTyApp` ty) <$> walk function
    ExLam binder body -> ExLam binder <$> walk body
    ExTyLam binder body -> ExTyLam binder <$> walk body
    ExLet binding body -> ExLet <$> walkBind binding <*> walk body
    ExRec bindings body -> ExRec <$> traverse walkBind bindings <*> walk body
    ExCase scrutinee binder alternatives -> (`ExCase` binder) <$> walk scrutinee <*> traverse walkAlt alternatives
    ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> walk scrutinee
    ExCast body coercion -> (`ExCast` coercion) <$> walk body
    ExPack package witness payload -> ExPack package witness <$> walk payload
    ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder <$> walk package <*> walk body
    ExForeignCall call types arguments -> ExForeignCall call types <$> traverse walk arguments
  where
    walkBind binding = (\rhs -> binding {bindRhs = rhs}) <$> walk (bindRhs binding)
    walkAlt alternative = (\rhs -> alternative {altRhs = rhs}) <$> walk (altRhs alternative)

isTop :: Name -> Bool
isTop name = case nameOrigin name of
  OriginTop {} -> True
  OriginLocal {} -> False

-- | The type of a constant: a saturated constructor application of a lifted
-- type. Nullary constructors already have static objects. Partial
-- constructors, unboxed results, and arbitrary calls are not candidates.
-- 'liftExpr' also requires that the application has no local reference.
--
-- A strict field of the constructor gets a value that is in weak-head
-- normal form by its syntax. The construction in the program evaluated
-- the field first, and a constant has no code that evaluates it: a
-- top-level thunk in a strict field would stay a thunk.
constantType :: TypeEnv -> Name -> [Either Type Expr] -> Maybe Type
constantType env constructor arguments = do
  guard (not (null (rights arguments)))
  header <- lookupHeaderType env constructor
  ty <- foldM applyArgument header arguments
  guard (isNothing (viewForAll env ty) && isNothing (viewFun env ty))
  guard (isLiftedType env ty && all isTop (typeReferences ty))
  pure ty
  where
    applyArgument ty argument =
      case argument of
        Left actual -> do
          (binder, body) <- viewForAll env ty
          pure (substType (binderName binder) actual body)
        Right _ -> do
          (_, _, _, result) <- viewFun env ty
          pure result

-- | Whether each strict field of a constructor gets a value that is in
-- weak-head normal form by its syntax.
strictFieldsStatic :: TypeEnv -> Name -> [Expr] -> Bool
strictFieldsStatic env constructor values =
  and
    [ isStaticValue env value
    | (position, value) <- zip [0 :: Int ..] values,
      position `IntSet.member` strict
    ]
  where
    strict = MonoidMap.get constructor (teConStrictFields env)

-- | The top-level values that are in weak-head normal form by their
-- syntax. A value whose body names another top-level value is not one:
-- GRIN lowers it to a thunk that evaluates to the other value.
staticTopLevelValues :: TypeEnv -> Program -> Set Name
staticTopLevelValues env program =
  Set.fromList [valName declaration | DeclVal declaration <- programDecls program, isStaticValue env (valBody declaration)]

-- | Whether an expression is in weak-head normal form by its syntax: a
-- literal, a function, a constructor application, or a top-level name
-- whose declaration is one of these.
isStaticValue :: TypeEnv -> Expr -> Bool
isStaticValue env expression =
  case expression of
    ExLit {} -> True
    ExCoercion {} -> True
    ExLam {} -> True
    ExTyLam _ body -> isStaticValue env body
    ExTyApp body _ -> isStaticValue env body
    ExCast body _ -> isStaticValue env body
    ExPack _ _ payload -> isStaticValue env payload
    ExVar name -> isConstructorName name || Set.member name (teEvaluated env)
    ExApp {} ->
      case collectSpine expression of
        (ExVar name, _) -> isConstructorName name
        _ -> False
    _ -> False

-- | The constants of an earlier lift. A program can get this pass more
-- than one time: each module gets it, and then the whole program gets it.
-- A new site of the same expression uses the constant that is there.
earlierConstants :: TypeEnv -> Program -> Map Expr Name
earlierConstants env program =
  Map.fromListWith
    (\_ first -> first)
    [ (valBody declaration, valName declaration)
    | DeclVal declaration <- programDecls program,
      valVis declaration == Private,
      valInline declaration == InlineNever NeverActive,
      (ExVar constructor, arguments) <- [collectSpine (valBody declaration)],
      isConstructorName constructor,
      isJust (constantType env constructor arguments)
    ]

-- | The name of a new constant, before the pass adds a number.
--
-- A box of one literal, such as @I# 3#@ or @C# '-'#@, gets a name from its
-- value, such as @$int_3@ or @$char_minus@. Many unrelated sites use the
-- same small value, so a name from the first site is not correct for the
-- other sites. Other constants get the name of the value that has the
-- first site, and @$constant$@.
constantBaseName :: Home -> Name -> Expr -> Name
constantBaseName home owner expression =
  case literalBoxName expression of
    Just text -> (derivedTopName home owner text) {nameSort = SortValue}
    Nothing -> (derivedTopName home owner (nameText owner <> constantInfix)) {nameSort = SortValue}

constantInfix :: T.Text
constantInfix = "$constant$"

-- | The name of a box of one integer or character literal, from the
-- constructor and the value.
literalBoxName :: Expr -> Maybe T.Text
literalBoxName expression = do
  (ExVar constructor, arguments) <- pure (collectSpine expression)
  [ExLit literal _] <- pure (rights arguments)
  kind <- boxKind (nameText constructor)
  value <- case literal of
    LitInt _ number
      | number < 0 -> Just ("minus" <> T.pack (show (negate number)))
      | otherwise -> Just (T.pack (show number))
    LitChar _ character -> Just (characterName character)
    LitAddr {} -> Nothing
  pure ("$" <> kind <> "_" <> value)
  where
    boxKind text =
      case lookup text boxKinds of
        Just kind -> Just kind
        Nothing
          | not (T.null stripped) && T.all (\character -> isAscii character && isAlphaNum character) stripped -> Just (T.toLower stripped)
          | otherwise -> Nothing
      where
        stripped = T.dropWhileEnd (== '#') text
    boxKinds =
      [ ("I#", "int"),
        ("W#", "word"),
        ("C#", "char"),
        ("I8#", "int8"),
        ("I16#", "int16"),
        ("I32#", "int32"),
        ("I64#", "int64"),
        ("W8#", "word8"),
        ("W16#", "word16"),
        ("W32#", "word32"),
        ("W64#", "word64"),
        ("IS", "integer"),
        ("NS", "natural")
      ]

-- | A name part for a character. An ASCII letter or digit is the
-- character itself.
characterName :: Char -> T.Text
characterName character
  | isAscii character && isAlphaNum character = T.singleton character
  | otherwise =
      case lookup character punctuation of
        Just name -> name
        Nothing -> "u" <> T.pack (showHex (ord character) "")
  where
    punctuation =
      [ (' ', "space"),
        ('-', "minus"),
        ('+', "plus"),
        ('.', "dot"),
        (',', "comma"),
        (':', "colon"),
        (';', "semicolon"),
        ('\n', "newline"),
        ('\t', "tab"),
        ('\r', "return"),
        ('\0', "nul"),
        ('(', "lparen"),
        (')', "rparen"),
        ('[', "lbracket"),
        (']', "rbracket"),
        ('{', "lbrace"),
        ('}', "rbrace"),
        ('"', "quote"),
        ('\'', "apostrophe"),
        ('_', "underscore"),
        ('=', "equals"),
        ('<', "less"),
        ('>', "greater"),
        ('/', "slash"),
        ('\\', "backslash"),
        ('#', "hash"),
        ('*', "star"),
        ('!', "bang"),
        ('?', "question"),
        ('@', "at"),
        ('%', "percent"),
        ('&', "ampersand"),
        ('|', "bar"),
        ('^', "caret"),
        ('~', "tilde"),
        ('$', "dollar"),
        ('`', "backquote")
      ]

-- | A name that no other declaration has. A literal box uses its name
-- with no number when it can. Other constants always get a number.
freshConstant :: Name -> State LiftState Name
freshConstant base = do
  state <- get
  if numberedBase || Set.member base (liftNames state)
    then numbered
    else claim base
  where
    -- The infix is at the end of the name, unless the name also keeps
    -- the origin of a value of another module apart.
    numberedBase = constantInfix `T.isInfixOf` nameText base
    separator = if numberedBase then "" else "$"
    numbered = do
      state <- get
      let index = liftNext state
          name = base {nameText = nameText base <> separator <> T.pack (show index)}
      put state {liftNext = index + 1}
      if Set.member name (liftNames state)
        then numbered
        else claim name
    claim name = do
      modify' (\current -> current {liftNames = Set.insert name (liftNames current)})
      pure name
