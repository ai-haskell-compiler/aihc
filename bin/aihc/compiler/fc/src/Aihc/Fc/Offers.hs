-- | The offered bodies of the interfaces of a unit, as an environment.
--
-- The graft of "Aihc.Fc.Interface" makes an offered body a declaration of
-- the program. Each pass then walks that declaration. Thus the graft gives
-- only the bodies near the values of the program.
--
-- The inliner also needs the bodies that are not near. A copy of an
-- offered body can name a value of a module below, and the copy of that
-- value can name the next one. The @vector@ package has such chains of
-- @INLINE@ values, and its fusion rules fire only at the end of a chain.
--
-- This module gives each offered body by its name. The inliner asks for a
-- body when a site names it, so a body that no site copies costs one
-- lookup. A program never declares these bodies, and no pass walks them.
--
-- A unit builds the environment one time. Each field that needs work is
-- lazy, so a module pays only for the values that its sites ask for.
module Aihc.Fc.Offers
  ( Offers (..),
    OfferedValue (..),
    offeredDiverging,
    emptyOffers,
    unitOffers,
    completeProgram,
    expandWrappersWith,
    expandDictionariesWith,
    isDictionaryApplication,
    isDictionaryFunction,
  )
where

import Aihc.Fc.Diverge (divergingArityWith)
import Aihc.Fc.Imports (addImportsOf, emptyImports, missingImports)
import Aihc.Fc.Name
import Aihc.Fc.Rules (ruleHeadName)
import Aihc.Fc.Simplify (Guidance, candidateGuidance, collectSpine, exprValueNames, functionArity, isConstructorName, isDictionaryType, isDictionaryValueBody, isInlinable, isKnownValue, maxLocalUnique, withoutKnownLoops)
import Aihc.Fc.Subst (freshenExprFrom)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), emptyTypeEnv, typeEnvFromPrograms)
import Aihc.Resolve (PackageId)
import Control.Monad.Trans.State.Strict (State, evalState, state)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

-- | The offered bodies and rules of the interfaces that a unit reads.
data Offers = Offers
  { -- | Whether the unit reads no interface.
    offersNull :: !Bool,
    -- | The facts of each name that an interface declares or imports. A
    -- copy of an offered body names only such names.
    offersEnv :: TypeEnv,
    -- | The values that the interfaces offer. If two interfaces declare
    -- one name, the first interface gives the value. The values of the
    -- map are lazy.
    offersValues :: Map Name OfferedValue,
    -- | The arity of each offered body. The values of the map are lazy.
    offersArities :: Map Name Int,
    -- | The offered rules, by the head of the left-hand side.
    offersRules :: Map Name [RuleDecl],
    -- | For each value that the left-hand side of an offered rule names,
    -- the activations of those rules.
    offersRuleNames :: Map Name [RuleActivation]
  }

-- | One offered value. The lazy fields need work, and a consumer that
-- does not ask for a field does not pay for it.
data OfferedValue = OfferedValue
  { -- | The declaration as the interface gives it.
    offeredDecl :: !ValDecl,
    -- | The place of the value in the source, if the interface has it.
    offeredLocation :: !(Maybe SourceLocation),
    -- | The body that a site copies: the body of the declaration with
    -- the constructor wrappers and the dictionary applications in it. The
    -- inliner makes the same change to each body of a program.
    offeredBody :: Expr,
    offeredGuidance :: Guidance,
    -- | Whether a site can copy the body. A recursive value and a
    -- dictionary function give no copy.
    offeredCopies :: Bool,
    -- | Whether the body is a known constructor application that a case
    -- can take apart, such as a dictionary.
    offeredKnown :: Bool,
    -- | The number of value arguments before the body diverges, for each
    -- depth of the search. At depth zero, only a body that raises by
    -- itself diverges. At each next depth, a call of a value that diverges
    -- at the depth before also diverges. See "Aihc.Fc.Diverge". The
    -- depths make the search end for a recursive value.
    offeredDivergingAt :: [Maybe Int]
  }

-- | The number of value arguments before the body of an offered value
-- diverges, if the search finds that it diverges. A program finds its
-- diverging values with a search that has no depth limit. The search
-- here has a limit, so that it does work only near the value.
offeredDiverging :: OfferedValue -> Maybe Int
offeredDiverging value = offeredDivergingAt value !! divergingDepth

-- | The depth of the search of 'offeredDiverging'. A function that makes
-- an error message and gives it to @error@ or to @throw@ is in this
-- depth.
divergingDepth :: Int
divergingDepth = 3

-- | The environment of a unit that reads no interface.
emptyOffers :: PackageId -> Offers
emptyOffers primPackage =
  Offers
    { offersNull = True,
      offersEnv = emptyTypeEnv primPackage,
      offersValues = Map.empty,
      offersArities = Map.empty,
      offersRules = Map.empty,
      offersRuleNames = Map.empty
    }

-- | The environment of the interfaces that a unit reads, in their order.
-- The map gives the declaration of each offered value, and the values
-- that its body names. If two interfaces declare one name, the map has
-- the declaration of the first interface.
unitOffers :: PackageId -> [Program] -> Map Name (ValDecl, Set Name) -> Offers
unitOffers primPackage interfaces declarations
  | null interfaces = emptyOffers primPackage
  | otherwise =
      Offers
        { offersNull = False,
          offersEnv = env,
          offersValues = values,
          offersArities = arities,
          offersRules = rules,
          offersRuleNames = ruleNames
        }
  where
    -- A later program replaces the facts of an earlier one, and the first
    -- interface must give the facts of a name.
    env = typeEnvFromPrograms primPackage (reverse interfaces)
    -- The map keeps the keys of the given map, so it compares no names.
    values = LazyMap.mapWithKey offered declarations
    arities = LazyMap.map (functionArity . offeredBody) values
    rules =
      LazyMap.fromListWith
        (flip (<>))
        [ (name, [prepareRule rule])
        | interface <- interfaces,
          DeclRule rule <- programDecls interface,
          Just name <- [ruleHeadName rule]
        ]
    ruleNames =
      Map.fromListWith
        (<>)
        [ (name, [ruleActivation rule])
        | interface <- interfaces,
          DeclRule rule <- programDecls interface,
          name <- Set.toList (exprValueNames (ruleLhs rule))
        ]
    offered name (declaration, used) =
      let body = prepare declaration
       in OfferedValue
            { offeredDecl = declaration,
              offeredLocation = listToMaybe [location | interface <- interfaces, Just location <- [Map.lookup name (programLocations interface)]],
              offeredBody = body,
              offeredGuidance = candidateGuidance env arities body,
              offeredCopies =
                isInlinable body
                  && not (isDictionaryFunction (valType declaration) body)
                  && not (recursive name used),
              offeredKnown = isKnownValue (valBody declaration) && Map.member name (withoutKnownLoops (reachableKnown name body)),
              offeredDivergingAt = [divergingArityWith env (divergingAt depth) body | depth <- [0 ..]]
            }
    -- The diverging values for a search at a depth: those of the depth
    -- before.
    divergingAt :: Int -> Name -> Maybe Int
    divergingAt depth name
      | depth <= 0 = Nothing
      | otherwise = Map.lookup name values >>= \value -> offeredDivergingAt value !! (depth - 1)
    raw name = fst <$> Map.lookup name declarations
    -- The module graph has no cycle, so a cycle of values is in one
    -- module. The modules of one unit can be in a cycle. A value of
    -- such a module that calls itself through another module is not
    -- found here. The simplifier does not copy an offered body into
    -- its own copy, so such a cycle also ends.
    sameModule left right =
      case (nameOrigin left, nameOrigin right) of
        (OriginTop leftPackage leftModule, OriginTop rightPackage rightModule) -> leftModule == rightModule && leftPackage == rightPackage
        _ -> False
    -- Whether a value names itself through the offered values of its
    -- module. The walk does work only for the values that the value
    -- reaches.
    recursive start used = go Set.empty (callees start used)
      where
        callees from names = [name | name <- Set.toList names, sameModule from name]
        go seen pending =
          case pending of
            [] -> False
            name : rest
              | name == start -> True
              | Set.member name seen -> go seen rest
              | otherwise -> go (Set.insert name seen) (maybe rest (\(_, names) -> callees name names <> rest) (Map.lookup name declarations))
    -- A known value and the known values of its module that it reaches,
    -- each with its body. 'withoutKnownLoops' needs no other value to
    -- decide the first one.
    reachableKnown start body = go (Map.singleton start body) [body]
      where
        go found pending =
          case pending of
            [] -> found
            current : rest ->
              let new =
                    [ (name, offeredBody value)
                    | name <- Set.toList (exprValueNames current),
                      sameModule start name,
                      Map.notMember name found,
                      Just value <- [Map.lookup name values],
                      isKnownValue (valBody (offeredDecl value))
                    ]
               in go (List.foldl' (\current' (name, known) -> Map.insert name known current') found new) (map snd new <> rest)
    wrapper name
      | isConstructorWrapperName name = valBody <$> raw name
      | otherwise = Nothing
    dictionary name = do
      declaration <- raw name
      if isDictionaryApplication declaration then Just (valBody declaration) else Nothing
    prepare declaration =
      prepareExpr (maxLocalUnique (Program emptyImports [DeclVal declaration] Map.empty) + 1) (valBody declaration)
    prepareRule rule =
      let supply = maxLocalUnique (Program emptyImports [DeclRule rule] Map.empty) + 1
       in rule {ruleLhs = prepareExpr supply (ruleLhs rule), ruleRhs = prepareExpr supply (ruleRhs rule)}
    -- Most bodies name no wrapper and no dictionary application. Such a
    -- body stays as it is, and no walk makes a copy of it.
    prepareExpr supply body
      | any (\name -> isConstructorWrapperName name || dictionaryName name) (exprValueNames body) =
          evalState (expandWrappersWith wrapper (expandDictionariesWith dictionary body)) supply
      | otherwise = body
    dictionaryName name = maybe False isDictionaryApplication (raw name)

-- | Whether a value is a dictionary function: its body is a dictionary
-- constructor under lambdas. A case on a call of such a value selects a
-- field through the known values, and no other site takes a copy.
isDictionaryFunction :: Type -> Expr -> Bool
isDictionaryFunction ty body =
  functionArity body > 0
    && isDictionaryValueBody body
    && isDictionaryType (typeResult ty)
  where
    typeResult current =
      case current of
        TyForAll _ inner -> typeResult inner
        TyFun _ _ _ result -> typeResult result
        _ -> current

-- | Whether a value is an @INLINE@ dictionary application: it applies
-- top-level values to types and to other top-level values only. The
-- desugarer gives each closed dictionary application of a module such a
-- value, and the inliner puts the application back at each use.
isDictionaryApplication :: ValDecl -> Bool
isDictionaryApplication declaration =
  isDictionaryType (valType declaration)
    && case (valInline declaration, collectSpine (valBody declaration)) of
      (InlineAlways _, (ExVar function, _ : _)) -> not (isConstructorName function) && closedApplication (valBody declaration)
      _ -> False

-- | Whether an expression applies top-level values to types and to other
-- top-level values only.
closedApplication :: Expr -> Bool
closedApplication expression =
  case expression of
    ExVar name ->
      case nameOrigin name of
        OriginTop {} -> True
        OriginLocal {} -> False
    ExTyApp function _ -> closedApplication function
    ExApp function argument -> closedApplication function && closedApplication argument
    _ -> False

-- | Put a fresh copy of the body of each constructor wrapper at its uses
-- in an expression. The function gives the body of a wrapper. A wrapper
-- body names no other wrapper, so one step expands all uses.
expandWrappersWith :: (Name -> Maybe Expr) -> Expr -> State Int Expr
expandWrappersWith wrapper = substitute
  where
    substitute expression =
      case expression of
        ExVar name
          | Just body <- wrapper name -> state (`freshenExprFrom` body)
          | otherwise -> pure expression
        ExApp function argument -> ExApp <$> substitute function <*> substitute argument
        ExTyApp function ty -> (`ExTyApp` ty) <$> substitute function
        ExLam binder body -> ExLam binder <$> substitute body
        ExTyLam binder body -> ExTyLam binder <$> substitute body
        ExLet binding body -> ExLet <$> substituteBind binding <*> substitute body
        ExRec bindings body -> ExRec <$> mapM substituteBind bindings <*> substitute body
        ExCase scrutinee binder alternatives -> ExCase <$> substitute scrutinee <*> pure binder <*> mapM substituteAlt alternatives
        ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> substitute scrutinee
        ExCast body coercion -> (`ExCast` coercion) <$> substitute body
        ExPack package witness payload -> ExPack package witness <$> substitute payload
        ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder <$> substitute package <*> substitute body
        ExForeignCall call types arguments -> ExForeignCall call types <$> mapM substitute arguments
        ExLit {} -> pure expression
        ExCoercion {} -> pure expression
    substituteBind binding = (\rhs -> binding {bindRhs = rhs}) <$> substitute (bindRhs binding)
    substituteAlt alternative = (\rhs -> alternative {altRhs = rhs}) <$> substitute (altRhs alternative)

-- | Put the application of each @INLINE@ dictionary application value at
-- its uses in an expression. The function gives the body of such a value.
-- A body names the values of its sub-dictionaries. The application is
-- closed, so the chain ends at values that are not such applications.
expandDictionariesWith :: (Name -> Maybe Expr) -> Expr -> Expr
expandDictionariesWith dictionary = substitute
  where
    substitute expression =
      case expression of
        ExVar name -> maybe expression substitute (dictionary name)
        ExApp function argument -> ExApp (substitute function) (substitute argument)
        ExTyApp function ty -> ExTyApp (substitute function) ty
        ExLam binder body -> ExLam binder (substitute body)
        ExTyLam binder body -> ExTyLam binder (substitute body)
        ExLet binding body -> ExLet (substituteBind binding) (substitute body)
        ExRec bindings body -> ExRec (map substituteBind bindings) (substitute body)
        ExCase scrutinee binder alternatives -> ExCase (substitute scrutinee) binder (NE.map substituteAlt alternatives)
        ExAbsurd scrutinee ty -> ExAbsurd (substitute scrutinee) ty
        ExCast body coercion -> ExCast (substitute body) coercion
        ExPack package witness payload -> ExPack package witness (substitute payload)
        ExUnpack typeBinder binder package body -> ExUnpack typeBinder binder (substitute package) (substitute body)
        ExForeignCall call types arguments -> ExForeignCall call types (map substitute arguments)
        ExLit {} -> expression
        ExCoercion {} -> expression
    substituteBind binding = binding {bindRhs = substitute (bindRhs binding)}
    substituteAlt alternative = alternative {altRhs = substitute (altRhs alternative)}

-- | Give a program each declaration and each import that a copy of an
-- offered body needs.
--
-- A copy can name a value, a type or an axiom that the program did not
-- use before. The program gets an import for each such name, from the
-- facts of the interfaces.
--
-- A copy can also name a value that its module keeps private. Nothing
-- outside that module can name such a value, so the program gets its own
-- declaration of it, as it does from a graft. See
-- 'Aihc.Fc.Interface.stripInterfaces'.
--
-- The predicate selects the declarations that the pass changed. See
-- 'missingImports'.
completeProgram :: Offers -> (Decl -> Bool) -> Program -> Program
completeProgram offers changed program0
  | offersNull offers = program0
  | otherwise = go program0 (missingFrom program0 (filter changed (programDecls program0)))
  where
    primPackage = tePrimPackage (offersEnv offers)
    missingFrom = missingImports primPackage
    -- The names that the program does not have. An added declaration gives
    -- the program one of them. Only the added declaration can bring more
    -- names, so each declaration gets one walk.
    go program missing
      | Set.null missing = program
      | null private = addImportsOf (offersEnv offers) missing program
      | otherwise =
          go completed (Set.difference missing (Set.fromList (map (valName . offeredDecl) private)) <> missingFrom completed added)
      where
        completed =
          program
            { programDecls = programDecls program <> added,
              programLocations =
                Map.union
                  (programLocations program)
                  (Map.fromList [(valName (offeredDecl value), location) | value <- private, Just location <- [offeredLocation value]])
            }
        added = map (DeclVal . offeredDecl) private
        private =
          [ value
          | name <- Set.toList missing,
            Just value <- [Map.lookup name (offersValues offers)],
            valVis (offeredDecl value) /= Pub
          ]
