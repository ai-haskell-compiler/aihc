-- | Views of System FC expressions that several passes share: the spine
-- of an application, the value names an expression uses, and the largest
-- local unique of a program.
module Aihc.Fc.Views
  ( Arg,
    isConstructorName,
    collectSpine,
    spineHead,
    constructorSpine,
    castedSpine,
    exprValueNames,
    exprValueNamesIn,
    exprValuesIn,
    exprMentionsAny,
    exprMentions,
    maxLocalUnique,
    functionArity,
    coercionVariables,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Tc.Types (Unique (..))
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

-- | An argument of an application: a type or a value.
type Arg = Either Type Expr

-- | Whether a name is a data constructor. The sort of the name tells it,
-- in the desugarer's output and in a parsed program alike.
isConstructorName :: Name -> Bool
isConstructorName name = nameSort name == SortDataConstructor

collectSpine :: Expr -> (Expr, [Arg])
collectSpine = go []
  where
    go args expr =
      case expr of
        ExApp function argument -> go (Right argument : args) function
        ExTyApp function ty -> go (Left ty : args) function
        _ -> (expr, args)

-- | The head of an application spine: the first part of 'collectSpine',
-- without the list of the arguments.
spineHead :: Expr -> Expr
spineHead expr =
  case expr of
    ExApp function _ -> spineHead function
    ExTyApp function _ -> spineHead function
    _ -> expr

-- | The constructor and the arguments of a constructor application.
constructorSpine :: Expr -> Maybe (Name, [Arg])
constructorSpine expr =
  case spineHead expr of
    ExVar con | isConstructorName con -> Just (con, snd (collectSpine expr))
    _ -> Nothing

-- | Collect an application spine through the casts on its head. A cast
-- is erased in the lowered code, so it neither hides a call nor stands
-- between a function and the arguments a call gives it.
castedSpine :: Expr -> (Expr, [Arg])
castedSpine = go []
  where
    go args expr =
      case expr of
        ExApp function argument -> go (Right argument : args) function
        ExTyApp function ty -> go (Left ty : args) function
        ExCast body _ -> go args body
        -- A package is the payload at run time, as a cast is its body.
        ExPack _ _ payload -> go args payload
        _ -> (expr, args)

-- | The value-class names an expression uses.
exprValueNames :: Expr -> Set Name
exprValueNames = go Set.empty
  where
    -- A name that the set holds stays: an insert of an equal name would
    -- copy the path to it.
    go !names expr =
      case expr of
        ExVar name
          | Set.member name names -> names
          | otherwise -> Set.insert name names
        ExLit {} -> names
        ExCoercion {} -> names
        ExApp function argument -> go (go names function) argument
        ExTyApp function _ -> go names function
        ExLam _ body -> go names body
        ExTyLam _ body -> go names body
        ExLet bind body -> go (go names (bindRhs bind)) body
        ExRec binds body -> go (foldl' (\used bind -> go used (bindRhs bind)) names binds) body
        ExCase scrutinee _ alternatives -> foldl' (\used alternative -> go used (altRhs alternative)) (go names scrutinee) alternatives
        ExAbsurd scrutinee _ -> go names scrutinee
        ExCast body _ -> go names body
        ExPack _ _ payload -> go names payload
        ExUnpack _ _ package body -> go (go names package) body
        ExForeignCall _ _ arguments -> foldl' go names arguments

-- | The given names that an expression uses. This is
-- @Set.intersection names (exprValueNames expr)@ without the set of the
-- expression.
exprValueNamesIn :: Set Name -> Expr -> Set Name
exprValueNamesIn names = if Set.null names then const Set.empty else go Set.empty
  where
    go !found expr =
      case expr of
        ExVar name
          | Set.member name names -> Set.insert name found
          | otherwise -> found
        ExLit {} -> found
        ExCoercion {} -> found
        ExApp function argument -> go (go found function) argument
        ExTyApp function _ -> go found function
        ExLam _ body -> go found body
        ExTyLam _ body -> go found body
        ExLet bind body -> go (go found (bindRhs bind)) body
        ExRec binds body -> go (foldl' (\used bind -> go used (bindRhs bind)) found binds) body
        ExCase scrutinee _ alternatives -> foldl' (\used alternative -> go used (altRhs alternative)) (go found scrutinee) alternatives
        ExAbsurd scrutinee _ -> go found scrutinee
        ExCast body _ -> go found body
        ExPack _ _ payload -> go found payload
        ExUnpack _ _ package body -> go (go found package) body
        ExForeignCall _ _ arguments -> foldl' go found arguments

-- | The entries of the map for the value-class names that an expression
-- uses. This is @Map.restrictKeys entries (exprValueNames expr)@ without
-- the set of the expression.
exprValuesIn :: Map Name value -> Expr -> Map Name value
exprValuesIn entries = if Map.null entries then const Map.empty else go Map.empty
  where
    go !found expr =
      case expr of
        ExVar name ->
          case Map.lookup name entries of
            Just value | Map.notMember name found -> Map.insert name value found
            _ -> found
        ExLit {} -> found
        ExCoercion {} -> found
        ExApp function argument -> go (go found function) argument
        ExTyApp function _ -> go found function
        ExLam _ body -> go found body
        ExTyLam _ body -> go found body
        ExLet bind body -> go (go found (bindRhs bind)) body
        ExRec binds body -> go (foldl' (\used bind -> go used (bindRhs bind)) found binds) body
        ExCase scrutinee _ alternatives -> foldl' (\used alternative -> go used (altRhs alternative)) (go found scrutinee) alternatives
        ExAbsurd scrutinee _ -> go found scrutinee
        ExCast body _ -> go found body
        ExPack _ _ payload -> go found payload
        ExUnpack _ _ package body -> go (go found package) body
        ExForeignCall _ _ arguments -> foldl' go found arguments

-- | Whether an expression uses one of the given value-class names. This is
-- @not (Set.disjoint names (exprValueNames expr))@ without the set of the
-- expression: the walk stops at the first use.
exprMentionsAny :: Set Name -> Expr -> Bool
exprMentionsAny names = if Set.null names then const False else go
  where
    go expr =
      case expr of
        ExVar name -> Set.member name names
        ExLit {} -> False
        ExCoercion {} -> False
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) || go body
        ExRec binds body -> any (go . bindRhs) binds || go body
        ExCase scrutinee _ alternatives -> go scrutinee || any (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package || go body
        ExForeignCall _ _ arguments -> any go arguments

-- | Whether an expression uses a value-class name that passes the test.
-- This is @any test (exprValueNames expr)@ without the set of the
-- expression: the walk stops at the first use that passes.
exprMentions :: (Name -> Bool) -> Expr -> Bool
exprMentions test = go
  where
    go expr =
      case expr of
        ExVar name -> test name
        ExLit {} -> False
        ExCoercion {} -> False
        ExApp function argument -> go function || go argument
        ExTyApp function _ -> go function
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet bind body -> go (bindRhs bind) || go body
        ExRec binds body -> any (go . bindRhs) binds || go body
        ExCase scrutinee _ alternatives -> go scrutinee || any (go . altRhs) alternatives
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> go package || go body
        ExForeignCall _ _ arguments -> any go arguments

-- | The largest local unique of the program.
-- Compute the maximum directly. No set of names is necessary.
maxLocalUnique :: Program -> Int
maxLocalUnique program = List.foldl' declaration 0 (programDecls program)
  where
    -- Each step takes the largest unique so far and gives the new largest
    -- one, so the walk makes no list and no box. Each list has its own
    -- loop, which evaluates its accumulator before it looks at the list.
    -- The loop of @foldl'@ gives its accumulator back for an empty list
    -- without an evaluation, so the worker/wrapper split keeps the box of
    -- the accumulator and of the result. Each function that ends with such
    -- a loop then returns a box too.
    nameUnique !acc name = case nameOrigin name of
      OriginLocal (Unique unique) -> if unique > acc then unique else acc
      OriginTop {} -> acc
    declaration !acc decl = case decl of
      DeclVal value -> expression (ty True acc (valType value)) (valBody value)
      DeclRule rule -> expression (expression (ty True (binders True acc (ruleTypeBinders rule <> ruleBinders rule)) (ruleType rule)) (ruleLhs rule)) (ruleRhs rule)
      DeclType value -> constructors (ty False (binders False acc (typeBinders value)) (typeResult value)) (typeCons value)
      DeclSynonym value -> ty True (ty False (binders False acc (synBinders value)) (synResult value)) (synBody value)
      DeclAxiom value -> ty False (ty False (binders False acc (axiomBinders value)) (axiomLeft value)) (axiomRight value)
    binder includeTypes !acc value = ty includeTypes (nameUnique acc (binderName value)) (binderType value)
    -- Keep the same type-binder scope as the reference and binder walks.
    ty includeBinders !acc value = case value of
      TyVar name -> nameUnique acc name
      TyCon name -> nameUnique acc name
      TyLit name _ -> nameUnique acc name
      TyApp function argument -> ty includeBinders (ty includeBinders acc function) argument
      TyFun r1 r2 argument result -> ty includeBinders (ty includeBinders (ty includeBinders (ty includeBinders acc r1) r2) argument) result
      TyForAll bound body -> quantified includeBinders acc bound body
      TyExists bound body -> quantified includeBinders acc bound body
      TyEq left right -> ty includeBinders (ty includeBinders acc left) right
    quantified includeBinders !acc bound body =
      let withBinder = if includeBinders then nameUnique acc (binderName bound) else acc
       in ty includeBinders (ty includeBinders withBinder (binderType bound)) body
    expression !acc expr = case expr of
      ExVar name -> nameUnique acc name
      ExLit value resultType -> ty True (literal acc value) resultType
      ExCoercion proof -> coercion acc proof
      ExApp function argument -> expression (expression acc function) argument
      ExTyApp function argument -> ty True (expression acc function) argument
      ExLam bound body -> expression (binder True acc bound) body
      ExTyLam bound body -> expression (binder True acc bound) body
      ExLet bound body -> expression (binding acc bound) body
      ExRec binds body -> expression (bindings acc binds) body
      ExAbsurd scrutinee resultType -> ty True (expression acc scrutinee) resultType
      ExCase scrutinee bound (firstAlternative NE.:| otherAlternatives) -> caseAlternatives (alternative (caseBinder (expression acc scrutinee) bound) firstAlternative) otherAlternatives
      ExCast body proof -> coercion (expression acc body) proof
      ExPack package witness payload -> ty True (ty True (expression acc payload) package) witness
      ExUnpack typeBound bound package body -> expression (binder True (binder True (expression acc package) typeBound) bound) body
      ExForeignCall call typeArguments arguments -> expressions (types True (dependencies (ty True acc (foreignCallType call)) (foreignCallDependencies call)) typeArguments) arguments
    binding !acc value = expression (binder True acc (bindBinder value)) (bindRhs value)
    alternative !acc value = expression (binders True (binders True (patternUnique acc (altCon value)) (altTypeBinders value)) (altBinders value)) (altRhs value)
    patternUnique !acc con = case con of
      AltData name -> nameUnique acc name
      AltLit value -> literal acc value
      AltDefault -> acc
    literal !acc value = case value of
      LitInt representation _ -> ty False acc representation
      LitChar representation _ -> ty False acc representation
      LitAddr representation _ -> ty False acc representation
    dependency !acc value = case value of
      ForeignAxiom name -> nameUnique acc name
      ForeignConstructor name -> nameUnique acc name
    coercion !acc proof = case proof of
      CoVar name -> nameUnique acc name
      CoRefl value -> ty False acc value
      CoSym inner -> coercion acc inner
      CoTrans left right -> coercion (coercion acc left) right
      CoApp function argument -> coercion (coercion acc function) argument
      CoFun domain range -> coercion (coercion acc domain) range
      CoForAll bound body -> coercion (ty False acc (binderType bound)) body
      CoNth _ inner -> coercion acc inner
      CoLeft inner -> coercion acc inner
      CoRight inner -> coercion acc inner
      CoKind inner -> coercion acc inner
      CoTyConApp name arguments -> coercions (nameUnique acc name) arguments
      CoAxiom name arguments -> types False (nameUnique acc name) arguments
    binders includeBinders !acc values = case values of
      [] -> acc
      value : rest -> binders includeBinders (binder includeBinders acc value) rest
    types includeBinders !acc values = case values of
      [] -> acc
      value : rest -> types includeBinders (ty includeBinders acc value) rest
    constructors !acc values = case values of
      [] -> acc
      value : rest -> constructors (ty True acc (conType value)) rest
    expressions !acc values = case values of
      [] -> acc
      value : rest -> expressions (expression acc value) rest
    bindings !acc values = case values of
      [] -> acc
      value : rest -> bindings (binding acc value) rest
    caseAlternatives !acc values = case values of
      [] -> acc
      value : rest -> caseAlternatives (alternative acc value) rest
    dependencies !acc values = case values of
      [] -> acc
      value : rest -> dependencies (dependency acc value) rest
    coercions !acc values = case values of
      [] -> acc
      value : rest -> coercions (coercion acc value) rest
    caseBinder !acc bound = case bound of
      Nothing -> acc
      Just value -> binder True acc value

-- | The number of value lambdas at the start of an expression. A type
-- lambda does not count.
functionArity :: Expr -> Int
functionArity expr =
  case expr of
    ExLam _ body -> 1 + functionArity body
    ExTyLam _ body -> functionArity body
    _ -> 0

-- | The variables of a coercion, with a repetition for each occurrence.
coercionVariables :: Coercion -> [Name]
coercionVariables coercion =
  case coercion of
    CoVar name -> [name]
    CoRefl {} -> []
    CoSym inner -> coercionVariables inner
    CoTrans left right -> coercionVariables left <> coercionVariables right
    CoApp left right -> coercionVariables left <> coercionVariables right
    CoFun left right -> coercionVariables left <> coercionVariables right
    CoForAll _ body -> coercionVariables body
    CoNth _ inner -> coercionVariables inner
    CoLeft inner -> coercionVariables inner
    CoRight inner -> coercionVariables inner
    CoKind inner -> coercionVariables inner
    CoTyConApp _ inners -> concatMap coercionVariables inners
    CoAxiom {} -> []
