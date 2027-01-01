-- | The optimizer interface of a module: what one module tells the
-- modules below it about its own values.
--
-- A plan that optimizes each module on its own sees one module at a time.
-- Without an interface, a call of an imported value is opaque: no pass
-- can copy the body of such a value, and no rule of the module that
-- declares it can fire. An interface carries the bodies and the rules
-- that the modules below the module need, so that the passes of each
-- module decide as they decide for a value of the module itself.
--
-- An interface is a System FC program. It holds the value declarations
-- that the module offers and the rules that it offers, and it names every
-- other declaration as an import. Thus one format, one reader and one
-- writer serve both a module and its interface, and
-- 'Aihc.Fc.Merge.mergePrograms' puts an interface into the program of a
-- consumer.
--
-- The steps are:
--
-- * 'exposeInterfaceHelpers' makes public each private value that an
--   offered body needs and that a consumer cannot copy.
-- * 'moduleInterface' selects what a module offers, from the program that
--   the desugarer gives. The bodies are thus the bodies of the source,
--   and not the result of the passes of the module, as the unfolding of
--   an @INLINE@ value is in GHC.
-- * 'startInterfaceSearch' and 'extendInterfaceSearch' find the
--   interfaces that a unit must read.
-- * 'interfaceSlice' makes one program from them, with only the parts that
--   the unit can use. The passes of the unit see nothing else of the
--   interfaces.
-- * 'graftIndexed' and 'graftMore' add the values and rules that a
--   program reaches. Each declaration keeps its visibility.
-- * 'stripInterfaces' removes them again, after the passes.
--
-- The graft gives only the bodies near the values of a program. The
-- inliner gets each other offered body by its name, when a site names
-- it. See 'indexOffers' and "Aihc.Fc.Offers".
--
-- No other pass reads an interface. An imported public value stays public.
-- Its source module keeps the original code, so its copy has the full cost.
-- A pass can make a specialized copy in the consumer module.
-- See 'Aihc.Fc.Name.derivedTopName'.
--
-- A grafted value that survives the passes is removed, and the call that
-- names it becomes a call of the value of the module that declares it.
-- The object of a module thus holds the values of that module alone.
module Aihc.Fc.Interface
  ( InterfacePolicy (..),
    defaultInterfacePolicy,
    moduleInterface,
    exposeInterfaceHelpers,
    Grafted (..),
    InterfaceRoots (..),
    interfaceRoots,
    InterfaceSearch,
    startInterfaceSearch,
    extendInterfaceSearch,
    interfaceSlice,
    InterfaceIndex,
    interfaceIndex,
    indexOffers,
    graftIndexed,
    graftMore,
    stripInterfaces,
    stripImportedValues,
  )
where

import Aihc.Fc.Demand (Signature (..), isStrict, topLevelSignatures)
import Aihc.Fc.Imports (declReferencesWithEquality, declTopReferences, emptyImports, exprReferences, equationsByName, mergeImports, pruneImports, reachedNames, restrictImports, restrictInterfaceWith, restrictProgram, restrictProgramWith)
import Aihc.Fc.Merge (mergePrograms)
import Aihc.Fc.Name
import Aihc.Fc.Offers (Offers, isDictionaryApplication, isDictionaryFunction, unitOffers)
import Aihc.Fc.Rules (ruleHeadName)
import Aihc.Fc.Simplify (isDictionaryType, isDictionaryValueBody, isInlinable, isTrivial)
import Aihc.Fc.Simplify.Alternatives (mergeProgramAlternatives)
import Aihc.Fc.Size (exprSize)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), exprType, typeEnvFromProgram, typeEnvFromPrograms)
import Aihc.Fc.Views (exprValueNames)
import Aihc.Fc.Wired (passTypeNames)
import Aihc.Resolve (PackageId)
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T

-- | What a module offers. Every limit is on the module itself: an
-- interface is the same whatever reads it.
data InterfacePolicy = InterfacePolicy
  { -- | The largest body of a value without a pragma that the module
    -- offers. A larger body is only a candidate for the module that
    -- declares it.
    policyBodyLimit :: !Int,
    -- | The largest total size of the bodies that the module offers. The
    -- smallest bodies go first, so that a module of many small values
    -- offers them all. The limit bounds both the size of the artifact and
    -- the work of each module that reads it.
    policyTotalLimit :: !Int,
    -- | The largest method of a public dictionary that each consumer
    -- copies. A larger method becomes public, and a consumer calls it. See
    -- 'exposeInterfaceHelpers'.
    policyMethodLimit :: !Int
  }
  deriving (Eq, Show)

-- | The limits of a build. The body limit is the callee limit of the
-- shrinking inliner: a larger body is one that no site of a consumer
-- takes without a pragma.
defaultInterfacePolicy :: InterfacePolicy
defaultInterfacePolicy = InterfacePolicy {policyBodyLimit = 80, policyTotalLimit = 20000, policyMethodLimit = 20}

-- | The interface of one module, from the program that the desugarer
-- gives for it.
--
-- A value is offered when the module makes it public, when its pragma
-- does not refuse a copy, and when a copy of it is safe and useful:
--
-- * A value whose pragma is @NOINLINE@ is never offered. The pragma is
--   the contract of a value that must stay one value, such as the result
--   of @unsafePerformIO@.
-- * Functions, aliases, literals, dictionary constructor values, and field
--   selections from a variable are candidates.
--   A dictionary fact lets a case select a known method.
--   The simplifier keeps costly dictionary fields shared.
--   Other constants stay in their source module.
-- * A public value whose pragma is @INLINE@ is a candidate too, whatever
--   its body. The body can be a call that gives a function under a
--   newtype. An example is the primitive @get@ of a parser library:
--
--   > get = Parser $ \env i s -> OK# (I# s) i s
--
--   The consumer simplifies the body. The inliner copies it only when it
--   becomes a lambda. Otherwise each site keeps the name, so that the
--   work of the value stays shared.
-- * A value whose pragma is @INLINE@ or @INLINABLE@ is offered whatever
--   its size, because the source asks for the copy. Another value is
--   offered when its body is within the body limit.
--
-- The body of an offered value can name a private value of the module.
-- Such a value is offered with it, under the same rules, and the
-- consumer gets its own private copy. A candidate that reaches a private
-- value that the rules refuse is not offered at all, because the
-- consumer could not name it.
--
-- A value that names a private constructor of the module is not offered
-- either. The module that declares a constructor defines its info table,
-- and it defines it for a public constructor only: nothing outside the
-- module can name a private one. A copy of such a body in a consumer
-- would name a symbol that no object has.
--
-- A rule is offered when the consumer can name every value of the rule.
-- Such a value is a public value of this module or a value of another
-- module. The consumer calls those values, and it needs no body to fire
-- the rule.
--
-- The interface also gives the strict parameters of each public value that
-- it does not offer. A consumer that calls such a value then evaluates a
-- strict argument before the call, and does not build a thunk of it. The
-- callers of a balance function of @containers@ are an example: each step
-- of an insert gives it the result of the next step.
moduleInterface :: PackageId -> InterfacePolicy -> Program -> Program
moduleInterface primPackage policy program = withStrictParameters (restrictProgram primPackage keep program)
  where
    withStrictParameters interface =
      let imports = programImports interface
       in interface {programImports = imports {importStrictParameters = Map.union strictParameters (importStrictParameters imports)}}
    strictParameters =
      Map.fromList
        [ (name, map isStrict demands)
        | (name, Signature demands) <- Map.toList (topLevelSignatures env (programDecls program)),
          Set.member name public,
          Set.notMember name selected,
          any isStrict demands
        ]
    env = typeEnvFromProgram primPackage program
    values = Map.fromList [(valName declaration, declaration) | DeclVal declaration <- programDecls program]
    public = Map.keysSet (Map.filter ((== Pub) . valVis) values)
    privateConstructors = Set.fromList [conName constructor | DeclType declaration <- programDecls program, constructor <- typeCons declaration, conVis constructor == Private]
    -- The smallest candidate goes first, and the name decides between two
    -- of one size, so that the selection is the same in every build.
    candidates = sortOn (\declaration -> (bodySize declaration, valName declaration)) [declaration | declaration <- Map.elems values, offers declaration]
    selected = select (policyTotalLimit policy) candidates Set.empty
    rules = [rule | DeclRule rule <- programDecls program, offersRule rule]
    keep decl =
      case decl of
        DeclVal declaration -> Set.member (valName declaration) selected
        DeclRule rule -> any (sameRule rule) rules
        _ -> False
    sameRule left right = ruleName left == ruleName right && ruleLhs left == ruleLhs right
    bodySize declaration = exprSize env (valBody declaration)
    -- A candidate and the private values that it reaches, or nothing when
    -- it reaches a private value that may not be copied. A public value
    -- that it reaches needs no body: the consumer calls it.
    -- Each private helper must fit the body limit, because each consumer keeps a copy.
    closure declaration =
      Set.insert (valName declaration) <$> go Set.empty (Set.toList (exprValueNames (valBody declaration)))
      where
        go done [] = Just done
        go done (name : rest)
          | Set.member name done || Set.member name public = go done rest
          | otherwise =
              case Map.lookup name values of
                -- A value of another module needs no body here.
                Nothing -> go done rest
                Just reached
                  | copies reached, bodySize reached <= policyBodyLimit policy -> go (Set.insert name done) (Set.toList (exprValueNames (valBody reached)) <> rest)
                  | otherwise -> Nothing
    select _ [] done = done
    select budget (declaration : rest) done =
      case closure declaration of
        Just reached
          | cost <= budget -> select (budget - cost) rest (done <> reached)
          | otherwise -> select budget rest done
          where
            cost = sum [bodySize value | name <- Set.toList (Set.difference reached done), Just value <- [Map.lookup name values]]
        Nothing -> select budget rest done
    offers declaration =
      Set.member (valName declaration) public
        && (copies declaration || offersConstant privateConstructors declaration)
        && (requested declaration || bodySize declaration <= policyBodyLimit policy)
    copies = copiesValue privateConstructors
    requested = requestsCopy
    -- The head can be a value of another module. GHC calls such a rule an
    -- orphan rule. An example is a rule of "GHC.Float" on 'realToFrac'.
    offersRule rule =
      case ruleHeadName rule of
        Just ruleHead
          | named ruleHead ->
              all named (exprValueNames (ruleLhs rule) <> exprValueNames (ruleRhs rule))
                && Set.disjoint privateConstructors (exprReferences (ruleLhs rule) <> exprReferences (ruleRhs rule))
        _ -> False
    -- A value the consumer can name: a public value of this module, or a
    -- value of another module.
    named name = Set.member name public || Map.notMember name values

-- | Whether a copy of the value in another module keeps the meaning of
-- the program and can pay. The set holds the private constructors of the
-- module.
copiesValue :: Set Name -> ValDecl -> Bool
copiesValue privateConstructors declaration =
  (isInlinable (valBody declaration) || isDictionaryValue declaration || isAtomApplication declaration || isFieldSelection (valBody declaration))
    && Set.disjoint privateConstructors (exprReferences (valBody declaration))
    && case valInline declaration of
      InlineNever _ -> False
      _ -> True

-- | Whether the interface offers a value only for its @INLINE@ pragma: the
-- body is no lambda. Only a public value is offered this way. A consumer
-- does not keep a copy of a public value, so the consumers share the work
-- of the body. The step 'exposeInterfaceHelpers' makes such a value public
-- when an offered body names it.
offersConstant :: Set Name -> ValDecl -> Bool
offersConstant privateConstructors declaration =
  case valInline declaration of
    InlineAlways _ -> Set.disjoint privateConstructors (exprReferences (valBody declaration))
    _ -> False

-- | Whether the pragma of a value asks for a copy at each call.
requestsCopy :: ValDecl -> Bool
requestsCopy declaration =
  case valInline declaration of
    InlineAlways _ -> True
    InlineWhenUseful _ -> True
    _ -> False

-- | Make public each private value that the interface of the module must
-- name and cannot copy.
--
-- An offered body can reach a private value that a consumer cannot copy.
-- Examples are a @NOINLINE@ helper that makes an error message, a method
-- with an @INLINE@ pragma that is larger than the body limit, and a
-- helper that names a private constructor. A rule is offered only when a
-- consumer can name each value of the rule, so the values of a rule
-- become public too. Without this step, such a
-- value refuses each body that reaches it, and one refused method refuses
-- the full dictionary. GHC gives such a value an external name for the
-- same reason.
--
-- The module keeps one definition of each such value, and a consumer
-- calls it. A value that the interface copies stays private.
--
-- A method of a public dictionary becomes public too when it is larger
-- than 'policyMethodLimit'. The dictionary keeps each method, so the
-- module has the code of the method in each case. Without this rule, a
-- consumer gets a private copy of the method. When the consumer selects
-- the method from the dictionary one time, this copy has one use, and the
-- inliner takes such a copy whatever its size. The derived methods of a
-- tree of types then went into the method of each type above them.
--
-- A smaller method stays private. A copy of it costs as much as a call,
-- and a dictionary of a newtype that derives the method then has the
-- function as its field. An alias of a public method is a static thunk.
--
-- The step first merges the equal alternatives of each case. A function
-- that names each constructor of a type often gives the same result for
-- most of them. Its body is small, but the program of the desugarer has
-- one alternative for each constructor, and the body limit would refuse
-- it. The passes do the same merge, so they have less work.
--
-- Run this step on the program of the desugarer, before 'moduleInterface'
-- and before the passes of the module. The passes then keep each such
-- value as a root, and the object of the module defines its symbol.
exposeInterfaceHelpers :: PackageId -> InterfacePolicy -> Program -> Program
exposeInterfaceHelpers primPackage policy source =
  program {programDecls = concatMap expose (programDecls program)}
  where
    -- The merge can remove the last use of an import.
    program = pruneImports (mergeProgramAlternatives primPackage source)
    env = typeEnvFromProgram primPackage split
    -- Each value takes its messages out of its body. Only a value that a
    -- consumer copies keeps this form. See 'nameMessages'.
    named =
      let env0 = typeEnvFromProgram primPackage program
       in Map.fromList
            [ (valName declaration, result)
            | DeclVal declaration <- programDecls program,
              copiesValue Set.empty declaration || offersConstant Set.empty declaration,
              let result = nameMessages env0 declaration,
              not (null (snd result))
            ]
    split =
      program
        { programDecls =
            [ decl'
            | decl <- programDecls program,
              decl' <- case decl of
                DeclVal declaration
                  | Just (declaration', messages) <- Map.lookup (valName declaration) named -> map DeclVal (declaration' : messages)
                _ -> [decl]
            ]
        }
    values = Map.fromList [(valName declaration, maybe declaration fst (Map.lookup (valName declaration) named)) | DeclVal declaration <- programDecls program]
    privateConstructors = Set.fromList [conName constructor | DeclType declaration <- programDecls program, constructor <- typeCons declaration, conVis constructor == Private]
    bodySize declaration = exprSize env (valBody declaration)
    -- A private constructor does not refuse a copy here: the step makes
    -- public each private constructor that a copied body names. See
    -- 'exposedConstructors'.
    copies = copiesValue Set.empty
    -- A private value that each consumer copies.
    copied declaration = copies declaration && bodySize declaration <= policyBodyLimit policy
    -- A value that the interface offers when it is public.
    offered declaration =
      (copies declaration && (requestsCopy declaration || bodySize declaration <= policyBodyLimit policy))
        || offersConstant Set.empty declaration
    reaches declaration = Set.toList (exprValueNames (valBody declaration))
    roots = concat [reaches declaration | declaration <- Map.elems values, valVis declaration == Pub, offered declaration]
    -- A rule names its head and the values of its right-hand side. A
    -- consumer fires the rule only when it can name each of them.
    ruleValues =
      Set.unions
        [ names
        | DeclRule rule <- programDecls program,
          Set.disjoint privateConstructors (exprReferences (ruleLhs rule) <> exprReferences (ruleRhs rule)),
          let names = Set.filter (`Map.member` values) (exprValueNames (ruleLhs rule) <> exprValueNames (ruleRhs rule))
        ]
    -- The private values that a public dictionary or a public dictionary
    -- function names.
    dictionaryValues =
      Set.fromList
        [ name
        | declaration <- Map.elems values,
          valVis declaration == Pub,
          isDictionaryValue declaration || isDictionaryFunction (valType declaration) (valBody declaration),
          name <- reaches declaration,
          Just value <- [Map.lookup name values],
          valVis value /= Pub,
          bodySize value > policyMethodLimit policy
        ]
    (visited, exposed) = walk Set.empty (ruleValues <> dictionaryValues) roots
    -- A copied value and an exposed value that is offered bring the
    -- private values that their bodies reach. The walk also gives the
    -- private values that it visited.
    walk seen found [] = (seen, found)
    walk seen found (name : rest)
      | Set.member name seen = walk seen found rest
      | otherwise =
          case Map.lookup name values of
            Just declaration
              | valVis declaration /= Pub ->
                  let seen' = Set.insert name seen
                   in if copied declaration
                        then walk seen' found (reaches declaration <> rest)
                        else
                          if offered declaration
                            then walk seen' (Set.insert name found) (reaches declaration <> rest)
                            else walk seen' (Set.insert name found) rest
            _ -> walk seen found rest
    -- The bodies that a consumer can copy: each value that the interface
    -- offers when it is public, and each private value that such a body
    -- brings.
    copiedValues =
      [ declaration
      | declaration <- Map.elems values,
        if valVis declaration == Pub || Set.member (valName declaration) exposed
          then offered declaration
          else Set.member (valName declaration) visited
      ]
    exposedConstructors =
      Set.intersection privateConstructors (foldMap (exprReferences . valBody) copiedValues)
    copiedNames = Set.fromList (map valName copiedValues)
    expose decl =
      case decl of
        DeclVal declaration
          | Set.member name copiedNames,
            Just (declaration', messages) <- Map.lookup name named ->
              DeclVal (exposeValue declaration') : map DeclVal messages
          | otherwise -> [DeclVal (exposeValue declaration)]
          where
            name = valName declaration
        DeclType declaration
          | any ((`Set.member` exposedConstructors) . conName) (typeCons declaration) ->
              [DeclType declaration {typeCons = map exposeConstructor (typeCons declaration)}]
        _ -> [decl]
    exposeValue declaration
      | Set.member (valName declaration) exposed = declaration {valVis = Pub}
      | otherwise = declaration
    exposeConstructor constructor
      | Set.member (conName constructor) exposedConstructors = constructor {conVis = Pub}
      | otherwise = constructor

-- | Take the messages of the run-time errors out of the body of a value.
--
-- A match that can fail calls a function such as @patError@ with a string
-- that has the line numbers of the match. In a body that a consumer
-- copies, a new line above the match would change the interface, and each
-- consumer would compile again. Thus each such call becomes a public
-- value of the module, and the body names the value:
--
-- > f$fail1 :: forall a. a = \@a -> patError @a "File.hs:(3,1)-(4,9)|function f"#
--
-- The interface gives only the name and the type of the value. The number
-- counts the messages of one body, so a change of another value does not
-- change the name. The type shows that the value diverges, see
-- "Aihc.Fc.Diverge".
nameMessages :: TypeEnv -> ValDecl -> (ValDecl, [ValDecl])
nameMessages env declaration =
  (declaration {valBody = body}, reverse messages)
  where
    (messages, body) = go [] (valBody declaration)
    go found expr =
      case expr of
        ExApp (ExTyApp callee@(ExVar function) result) message@(ExLit (LitAddr _ _) _)
          | Just (TyForAll binder (TyFun _ _ _ (TyVar variable))) <- exprType env (ExVar function),
            variable == binderName binder ->
              let name = messageName (length found + 1)
                  value =
                    ValDecl
                      { valVis = Pub,
                        valName = name,
                        valType = TyForAll binder (TyVar variable),
                        valBody = ExTyLam binder (ExApp (ExTyApp callee (TyVar variable)) message),
                        valInline = InlineNever NeverActive
                      }
               in (value : found, ExTyApp (ExVar name) result)
        ExVar {} -> (found, expr)
        ExLit {} -> (found, expr)
        ExCoercion {} -> (found, expr)
        ExApp function argument ->
          let (found1, function') = go found function
              (found2, argument') = go found1 argument
           in (found2, ExApp function' argument')
        ExTyApp function ty -> (`ExTyApp` ty) <$> go found function
        ExLam binder inner -> ExLam binder <$> go found inner
        ExTyLam binder inner -> ExTyLam binder <$> go found inner
        ExLet bind inner ->
          let (found1, bind') = goBind found bind
           in ExLet bind' <$> go found1 inner
        ExRec binds inner ->
          let (found1, binds') = List.mapAccumL goBind found binds
           in ExRec binds' <$> go found1 inner
        ExCase scrutinee binder alternatives ->
          let (found1, scrutinee') = go found scrutinee
           in ExCase scrutinee' binder <$> List.mapAccumL goAlternative found1 alternatives
        ExAbsurd scrutinee ty -> (`ExAbsurd` ty) <$> go found scrutinee
        ExCast inner coercion -> (`ExCast` coercion) <$> go found inner
        ExPack package witness inner -> ExPack package witness <$> go found inner
        ExUnpack typeBinder binder package inner ->
          let (found1, package') = go found package
           in ExUnpack typeBinder binder package' <$> go found1 inner
        ExForeignCall call types arguments -> ExForeignCall call types <$> List.mapAccumL go found arguments
    goBind found bind = (\rhs -> bind {bindRhs = rhs}) <$> go found (bindRhs bind)
    goAlternative found alternative = (\rhs -> alternative {altRhs = rhs}) <$> go found (altRhs alternative)
    messageName number =
      let name = valName declaration
       in name {nameText = nameText name <> "$fail" <> T.pack (show number)}

-- | Whether a value is a dictionary constructor application.
--
-- The type of an instance with a type variable and no context, such as
-- @Monad (ST s)@, is a quantified dictionary type, and its body is a
-- constructor application under a type lambda.
isDictionaryValue :: ValDecl -> Bool
isDictionaryValue declaration =
  dictionaryScheme (valType declaration) && isDictionaryValueBody (valBody declaration)
  where
    dictionaryScheme ty =
      case ty of
        TyForAll _ body -> dictionaryScheme body
        _ -> isDictionaryType ty

-- | Whether a value selects a field of a variable, under casts and type
-- lambdas.
--
-- A method of an instance that a newtype derives has this form. It takes
-- the method of the instance of the representation type apart, and casts
-- it to the newtype:
--
-- > $fOrdUnique$ccompare = (let! c$Dict$Ord … $ccompare … = $fOrdKey; $ccompare) ▷ co
--
-- A copy reads one field, which is no more work than the call that it
-- replaces. The consumer can then select the method from a dictionary
-- that it knows, and call it directly with the unboxed arguments.
isFieldSelection :: Expr -> Bool
isFieldSelection expr =
  case expr of
    ExTyLam _ body -> isFieldSelection body
    ExCast body _ -> isFieldSelection body
    ExPack _ _ body -> isFieldSelection body
    ExCase scrutinee _ (alternative NE.:| []) ->
      isTrivial scrutinee && (isTrivial (altRhs alternative) || isFieldSelection (altRhs alternative))
    _ -> False

-- | Whether a value is a function or a dictionary that applies a variable
-- to types and variables.
--
-- An instance method that the class default gives has this form, for
-- example @$fMonadSTs$creturn = $dmreturn \@(ST s) $fMonadSTs@. A copy
-- does no more work than the call that it replaces, and the consumer can
-- then see the default method. A value of another type, such as a table
-- that a function calculates, stays in its module, because each consumer
-- would calculate it again.
isAtomApplication :: ValDecl -> Bool
isAtomApplication declaration =
  functionOrDictionary (valType declaration) && application (valBody declaration)
  where
    functionOrDictionary ty =
      case ty of
        TyForAll _ body -> functionOrDictionary body
        TyFun {} -> True
        _ -> isDictionaryType ty
    application expr =
      case expr of
        ExTyLam _ body -> application body
        ExTyApp function _ -> application function
        ExApp function argument -> atom function && atom argument
        _ -> False
    atom expr =
      case expr of
        ExVar _ -> True
        ExTyApp function _ -> atom function
        ExApp function argument -> atom function && atom argument
        _ -> False

-- | What the interfaces of the imported modules gave a program.
data Grafted = Grafted
  { -- | The program with the values and the rules of the interfaces in
    -- it.
    graftedProgram :: !Program,
    -- | The values that the modules of the interfaces make public. A call
    -- of one of them is a call of that module, so 'stripInterfaces'
    -- removes the value again.
    graftedExported :: !(Set Name),
    -- | The values that the modules of the interfaces keep private.
    -- Nothing outside those modules can name one, so a program that still
    -- reaches such a value keeps its own copy of it.
    graftedPrivate :: !(Set Name),
    -- | The heads of the rules that came in. A later graft does not add
    -- these rules again.
    graftedHeads :: !(Set Name)
  }

-- | The search for the interfaces that a unit reads.
--
-- A unit reads the interface of each module that a graft can reach, to
-- any depth. The search gives the references of the declarations that
-- such a graft would give. The search keeps its state. When more
-- interfaces come in, it does work only for the new declarations and for
-- the names that they make reachable. Thus a unit that reads its
-- interfaces in many rounds does not walk the full closure again in each
-- round.
--
-- The walk follows the rules of 'graftWith' without a depth limit:
--
-- * Each value that the program names is pending. A value is also a
--   head, and each rule of a head fires.
-- * A value that an interface offers, and that the program does not
--   declare, comes in. The body of its first declaration gives the next
--   pending values. Each declaration of the value gives its references.
-- * A fired rule gives its references, and the values of its right
--   side are pending.
data InterfaceSearch = InterfaceSearch
  { searchOwn :: !(Set Name),
    -- | The value declarations of the interfaces, in the order the
    -- interfaces came in.
    searchOffers :: !(Map.Map Name [ValDecl]),
    -- | The rules of the interfaces, by the head of the left-hand side.
    searchRules :: !(Map.Map Name [RuleDecl]),
    -- | The values that were pending. Each one is a head.
    searchPending :: !(Set Name),
    -- | The values that came in.
    searchWalked :: !(Set Name),
    -- | The types and the constructors that the program of the unit
    -- imports.
    searchImported :: !(Set Name)
  }

-- | What the search for the interfaces of a unit starts from. It comes
-- only from the program of the unit. Thus a build can keep it, and it can do
-- the search again without the program.
--
-- The sets have only top-level names. No interface has a local name of the
-- unit.
data InterfaceRoots = InterfaceRoots
  { -- | The values that the program declares.
    rootsOwn :: !(Set Name),
    -- | The values that the program names.
    rootsValues :: !(Set Name),
    -- | The references of the declarations of the program.
    rootsReferences :: !(Set Name),
    -- | The types and the constructors that the program imports.
    rootsImported :: !(Set Name)
  }
  deriving (Eq, Show)

-- | The roots of the program of a unit.
interfaceRoots :: Program -> InterfaceRoots
interfaceRoots program =
  InterfaceRoots
    { rootsOwn = Set.filter isTopName (Set.fromList [valName declaration | DeclVal declaration <- decls]),
      rootsValues = Set.filter isTopName (foldMap declValueNames decls),
      rootsReferences = Set.filter isTopName (foldMap declTopReferences decls),
      rootsImported = Set.filter isTopName (Map.keysSet (importHeaders (programImports program)) <> Map.keysSet (importSynonyms (programImports program)))
    }
  where
    decls = programDecls program

-- | Start the search from the roots of a unit. The result also has the
-- references of the declarations of the unit.
startInterfaceSearch :: InterfaceRoots -> (InterfaceSearch, Set Name)
startInterfaceSearch roots =
  searchPush (rootsValues roots) (search, rootsReferences roots)
  where
    search =
      InterfaceSearch
        { searchOwn = rootsOwn roots,
          searchOffers = Map.empty,
          searchRules = Map.empty,
          searchPending = Set.empty,
          searchWalked = Set.empty,
          searchImported = rootsImported roots
        }

-- | Add interfaces to the search, in the order that they come in. The
-- result also has the references that the new declarations and the new
-- reachable values give.
extendInterfaceSearch :: [Program] -> InterfaceSearch -> (InterfaceSearch, Set Name)
extendInterfaceSearch interfaces search0 =
  List.foldl' visit (registered, Set.empty) decls
  where
    decls = concatMap programDecls interfaces
    -- All the declarations are known before the walk, so that the first
    -- declaration of a value is the declaration of the first interface.
    registered =
      search0
        { searchOffers = Map.unionWith (flip (<>)) (searchOffers search0) (Map.fromListWith (flip (<>)) [(valName declaration, [declaration]) | DeclVal declaration <- decls]),
          searchRules = Map.unionWith (flip (<>)) (searchRules search0) (Map.fromListWith (flip (<>)) [(name, [rule]) | DeclRule rule <- decls, Just name <- [ruleHeadName rule]])
        }
    visit state@(search, references) decl =
      case decl of
        DeclVal declaration
          | Set.member name (searchWalked search) -> (search, references <> declTopReferences decl)
          | Set.member name (searchPending search) -> searchWalk name state
          where
            name = valName declaration
        DeclRule rule
          | Just name <- ruleHeadName rule,
            Set.member name (searchPending search) ->
              searchPush (exprValueNames (ruleRhs rule)) (search, references <> declTopReferences decl)
        _ -> state

-- | Make values pending. Each new one fires its rules and comes in when an
-- interface offers it.
searchPush :: Set Name -> (InterfaceSearch, Set Name) -> (InterfaceSearch, Set Name)
searchPush names state0 = Set.foldl' push state0 names
  where
    push state@(search, references) name
      | Set.member name (searchPending search) = state
      | otherwise =
          let fired = Map.findWithDefault [] name (searchRules search)
              marked = (search {searchPending = Set.insert name (searchPending search)}, references <> foldMap (declTopReferences . DeclRule) fired)
              afterRules = searchPush (foldMap (exprValueNames . ruleRhs) fired) marked
           in searchWalk name afterRules

-- | Bring in a pending value, when an interface offers it and the program
-- does not declare it.
searchWalk :: Name -> (InterfaceSearch, Set Name) -> (InterfaceSearch, Set Name)
searchWalk name state@(search, references) =
  case Map.lookup name (searchOffers search) of
    Just declarations@(first : _)
      | Set.notMember name (searchOwn search),
        Set.notMember name (searchWalked search) ->
          searchPush
            (exprValueNames (valBody first))
            (search {searchWalked = Set.insert name (searchWalked search)}, references <> foldMap (declTopReferences . DeclVal) declarations)
    _ -> state

-- | The slice of a unit: one program with all that the unit can use of the
-- interfaces that it read. The search is the complete search of the unit
-- in these interfaces.
--
-- The slice is the only part of the interfaces that the passes of the unit
-- get. Thus the digest of the slice covers all that the interfaces give to
-- the objects, and an equal slice gives equal objects.
--
-- Many interfaces have the facts of one name, such as its type, because each
-- interface has the facts of the names that its bodies use. The slice has
-- each declaration and each fact one time. The first interface that has it
-- gives it. Thus an interface that gets or loses an equal copy of a fact
-- does not change the slice.
--
-- The slice has these declarations and facts:
--
-- * The values that the search reached, and the rules that can fire or that
--   name a reached value. The program of the unit names a reached value, or
--   a body or a rule that a graft can give names it. A rule that comes into
--   the program stays there, and it names the values of its left-hand side.
--   Thus the values of the left-hand side of each rule that can come in are
--   also reached. The search itself does not follow them: no unit reads an
--   interface only for them.
-- * The facts of each name that a type, a body or a rule of the unit can
--   lead to. The passes also ask for the facts of types and constructors.
--   These start from the imports of the unit, from the kept declarations,
--   and from 'passTypeNames'. One interface can name a type family while
--   only a different interface has an equation of it, so the names come from
--   all the interfaces together.
interfaceSlice :: PackageId -> [Program] -> InterfaceSearch -> Program
interfaceSlice primPackage interfaces search0 =
  Program
    { programDecls = kept,
      -- The facts of a declared value stay also. A body can name a value
      -- whose declaration a graft does not take, and only the interface of
      -- the module that declares a value has its strict parameters.
      programImports = List.foldr (mergeImports . restrictImports names . interfaceFacts) emptyImports interfaces,
      programLocations = Map.unions (map programLocations interfaces)
    }
  where
    values = Set.filter isTopName (valuesOf search0)
    valuesOf search
      | Set.isSubsetOf ruleValues reached = reached
      | otherwise = valuesOf (fst (searchPush ruleValues (search, Set.empty)))
      where
        reached = searchPending search
        ruleValues = foldMap (foldMap (exprValueNames . ruleLhs)) (Map.restrictKeys (searchRules search) reached)
    kept = firstDecls Set.empty [decl | interface <- interfaces, decl <- programDecls interface, inReach values decl]
    names = reachedNames env (Set.unions [values, searchImported search0, foldMap (declReferencesWithEquality env) kept, Set.fromList (passTypeNames primPackage)])
    -- A later program replaces the facts of an earlier one, and the first
    -- interface must give the facts of a name.
    env = typeEnvFromPrograms primPackage (reverse interfaces)
    interfaceFacts interface = withValueTypes (programDecls interface) (programImports interface)

-- | The declarations without the later declarations of a value.
firstDecls :: Set Name -> [Decl] -> [Decl]
firstDecls seen decls =
  case decls of
    [] -> []
    DeclVal declaration : rest
      | Set.member (valName declaration) seen -> firstDecls seen rest
      | otherwise -> DeclVal declaration : firstDecls (Set.insert (valName declaration) seen) rest
    decl : rest -> decl : firstDecls seen rest

-- | Whether the unit reached a declaration of an interface: an offered
-- value, or a value of the left-hand side of a rule. A rule can fire only
-- when the unit reached its head, but the inliner also asks for the rules
-- that name a value.
inReach :: Set Name -> Decl -> Bool
inReach values decl =
  case decl of
    DeclVal declaration -> Set.member (valName declaration) values
    DeclRule rule -> not (Set.disjoint (exprValueNames (ruleLhs rule)) values)
    _ -> True

-- | Add the types of the values that an interface offers to its imports.
-- A body can name a value whose own declaration is not in the part.
withValueTypes :: [Decl] -> Imports -> Imports
withValueTypes decls imports =
  imports {importHeaders = Map.union (Map.fromList [(valName declaration, valType declaration) | DeclVal declaration <- decls]) (importHeaders imports)}

-- | The interfaces that a unit reads, in a form that each module of the
-- unit can search. A unit builds this index one time. Each graft then
-- does work for the values that its module reaches, and not for the full
-- size of the interfaces.
data InterfaceIndex = InterfaceIndex
  { -- | The interfaces in their order, each with its type environment.
    -- An interface that gives a module no declaration does not come into
    -- that module, so its environment is not built for it.
    indexInterfaces :: ![IndexedInterface],
    -- | The value declarations of the interfaces. If two interfaces
    -- declare one name, the first interface gives the declaration.
    indexOffered :: !(Map.Map Name Offer),
    -- | The rules of the interfaces, by the head of the left-hand side. A
    -- rule without a head does not come in.
    indexRules :: !(Map.Map Name [IndexedRule]),
    -- | The strict parameters of the values of the interfaces.
    indexStrictParameters :: !(Map.Map Name [Bool]),
    -- | The offered bodies of the interfaces as an environment, for the
    -- bodies that the graft does not give. See "Aihc.Fc.Offers". The
    -- field is lazy: only a pass that copies bodies reads it.
    indexOffers :: Offers
  }

data IndexedInterface = IndexedInterface
  { indexedNumber :: !Int,
    indexedProgram :: !Program,
    indexedEnv :: TypeEnv,
    -- | The equations that the interface imports. See 'equationsByName'.
    indexedEquations :: Map.Map Name [Name]
  }

data Offer = Offer
  { offerDecl :: !ValDecl,
    -- | The values that the body names.
    offerNames :: Set Name,
    -- | Each interface that declares the value.
    offerSources :: ![Int]
  }

data IndexedRule = IndexedRule
  { ruleSource :: !Int,
    -- | The values that the rule brings. See 'ruleStartNames'.
    ruleNames :: Set Name
  }

-- | Index the interfaces that a unit reads.
interfaceIndex :: PackageId -> [Program] -> InterfaceIndex
interfaceIndex primPackage interfaces =
  InterfaceIndex
    { indexInterfaces = [IndexedInterface number interface (typeEnvFromProgram primPackage interface) (equationsByName (importAxioms (programImports interface))) | (number, interface) <- numbered],
      indexOffered = offeredValues,
      indexRules = Map.fromListWith (flip (<>)) [(name, [IndexedRule number (ruleStartNames offeredValues rule)]) | (number, interface) <- numbered, DeclRule rule <- programDecls interface, Just name <- [ruleHeadName rule]],
      indexStrictParameters = Map.unions [importStrictParameters (programImports interface) | interface <- interfaces],
      indexOffers = unitOffers primPackage interfaces (Map.map (\found -> (offerDecl found, offerNames found)) offeredValues)
    }
  where
    numbered = zip [0 ..] interfaces
    offeredValues = Map.unionsWith joinOffers [Map.fromList [(valName declaration, offer number declaration) | DeclVal declaration <- programDecls interface] | (number, interface) <- numbered]
    offer number declaration = Offer declaration (exprValueNames (valBody declaration)) [number]
    -- The first interface gives the declaration.
    joinOffers first later = first {offerSources = offerSources first <> offerSources later}

-- | The depth of a graft. A value that the program names has depth one.
-- A value that the body of a depth-one value names has depth two. The
-- inliner takes the candidates of a walk from the same two levels: the
-- values that a body names, and the values that their bodies name.
--
-- The depth limits the declarations that the passes walk. It does not
-- limit the depth of a chain of copies: a site that names a deeper value
-- gets its offered body from 'indexOffers'.
graftDepth :: Int
graftDepth = 2

-- | Put into a program the offered bodies that its passes can copy now.
--
-- The graft starts from the values of the program that did not come from
-- an interface, and it follows the offered bodies for 'graftDepth'
-- levels. A body that no site can copy does not bring its own callees,
-- so the passes do not walk the code of each module below the program.
-- After a pass copies a body, 'graftMore' adds the next levels.
--
-- A dictionary and the values that its body names get one more level.
-- Without the dictionary, the simplifier cannot select the method of the
-- instance, and the call of the method stays unknown.
--
-- A private value of an interface always comes in with the body that
-- names it, whatever its depth. A consumer cannot name such a value as
-- an import, so a body without it could not stay in the program.
--
-- A rule comes in when the program names the head of its left-hand side.
-- The values that the right-hand side of a rule
-- names come in at depth one: a rewrite puts calls of them in the code.
graftIndexed :: InterfaceIndex -> Program -> Grafted
graftIndexed index program = graftMore index (Grafted program Set.empty Set.empty Set.empty) program

-- | Add to the program of a pass the offered bodies that it can copy now:
-- those that its own values reach in 'graftDepth' levels, and that are
-- not in it. The given graft names the values that earlier grafts gave,
-- and the result names these values and the new ones. A value of an
-- earlier graft that a pass removed comes in again when the program
-- names it again.
graftMore :: InterfaceIndex -> Grafted -> Program -> Grafted
graftMore index earlier = graftWith index graftDepth earlier

-- | The graft of 'graftIndexed' and 'graftMore', to the given depth.
graftWith :: InterfaceIndex -> Int -> Grafted -> Program -> Grafted
graftWith index limit earlier program =
  Grafted
    { graftedProgram = withStrictParameters (mergePrograms (program : map restrict touched)),
      graftedExported = graftedExported earlier <> Set.filter exported wanted,
      graftedPrivate = graftedPrivate earlier <> Set.filter (not . exported) wanted,
      graftedHeads = graftedHeads earlier <> heads
    }
  where
    own = Set.fromList [valName declaration | DeclVal declaration <- programDecls program]
    -- The values of earlier grafts do not start a graft: only a copy of
    -- such a body in a value of the program makes its callees reachable.
    fromInterfaces = graftedExported earlier <> graftedPrivate earlier
    -- The strict parameters of each value of another module that the
    -- program or a grafted value names. An interface that gives the
    -- program no declaration does not come in, and a value that the
    -- program calls directly is not in the imports of a grafted value.
    -- Thus the index gives these facts too.
    withStrictParameters merged =
      let named = foldMap declValueNames (programDecls merged)
          declared = Set.fromList [valName declaration | DeclVal declaration <- programDecls merged]
          strict = Map.withoutKeys (Map.restrictKeys (indexStrictParameters index) named) declared
          imports = programImports merged
       in merged {programImports = imports {importStrictParameters = Map.union (importStrictParameters imports) strict}}
    -- The program keeps its own declaration of a name that an interface
    -- also declares.
    offered name
      | Set.member name own = Nothing
      | otherwise = Map.lookup name (indexOffered index)
    exported name = maybe False ((== Pub) . valVis . offerDecl) (offered name)
    reached = Set.toList (foldMap startNames (programDecls program))
    -- The rules of the program are the rules of the module and the rules
    -- of the earlier grafts. Only the head of a rule and its start names
    -- start a graft, see 'ruleStartNames'.
    startNames decl =
      case decl of
        DeclVal declaration | Set.member (valName declaration) fromInterfaces -> Set.empty
        DeclRule rule -> foldMap Set.singleton (ruleHeadName rule) <> ruleStartNames (indexOffered index) rule
        _ -> declValueNames decl
    -- The values that come in, and the heads that a rule may have. A head
    -- is a name the program itself uses, a value that came in with an
    -- interface, or a name that the body of such a value uses. An example
    -- of the last is a class method whose body calls a large function
    -- that is the head of a rule.
    --
    -- A kept rule adds the values that its right side names, because the
    -- rewrite brings calls of them into the program. An example is the
    -- rule "map", which rewrites a call of 'map' to 'foldr' and 'mapFB'.
    -- These values can make more rules applicable, so the sets grow until
    -- they do not change. Each of these values is also a head, also when
    -- the interface offers no body for it. An example is a NOINLINE value
    -- such as 'vBox' in brick: the rule "baseVbox" rewrites a call of
    -- '<=>' to a call of 'vBox', and then the rule "vboxL" can fire.
    --
    -- Each pending value has its depth. A public value deeper than the
    -- limit does not come in. A dictionary edge does not add a level, so
    -- the order of the queue does not give the smallest depth. The walk
    -- thus keeps the best depth at which it walked each body, and it walks
    -- a body again when it reaches the value at a better depth. A value
    -- comes in only one time.
    (wanted, heads, sources) = saturate Set.empty Map.empty Set.empty IntSet.empty reached (Seq.fromList [(name, 1, False) | name <- reached])
    -- A dictionary and the values that its body names count as one level
    -- more than the limit. A call of a method of a known dictionary is a
    -- call of the method of the instance, and only the body of the
    -- dictionary shows that method. The values that such a method names
    -- do not get this extra level.
    beyond depth viaDictionary declaration =
      depth > limit + extra
        && valVis declaration == Pub
      where
        extra = if viaDictionary || isDictionaryValue declaration then 1 else 0
    callee depth declaration name
      | isDictionaryValue declaration = (name, depth, True)
      | otherwise = (name, depth + 1, False)
    -- A walk at a smaller depth, or at the same depth through a
    -- dictionary, can reach more values.
    better (depth, viaDictionary) (walkedDepth, walkedVia) =
      depth < walkedDepth || (depth == walkedDepth && viaDictionary && not walkedVia)
    -- A value that an earlier graft gave is in the program already. A
    -- copy of its body can make it reachable from a value of the program
    -- again, so the walk goes through its body as the program has it now.
    -- It does not come in again.
    earlierBodies =
      Map.fromList
        [ (valName declaration, declaration)
        | DeclVal declaration <- programDecls program,
          Set.member (valName declaration) fromInterfaces
        ]
    node name =
      case Map.lookup name earlierBodies of
        Just declaration -> Just (declaration, Set.toList (exprValueNames (valBody declaration)), Nothing)
        Nothing -> (\found -> (offerDecl found, Set.toList (offerNames found), Just found)) <$> offered name
    saturate values walked headSet numbers pendingHeads pendingValues =
      case pendingHeads of
        name : rest
          | Set.member name headSet || Set.member name (graftedHeads earlier) -> saturate values walked headSet numbers rest pendingValues
          | otherwise ->
              let fired = Map.findWithDefault [] name (indexRules index)
                  brought = concatMap (Set.toList . ruleNames) fired
               in saturate
                    values
                    walked
                    (Set.insert name headSet)
                    (foldr (IntSet.insert . ruleSource) numbers fired)
                    (brought <> rest)
                    (pendingValues <> Seq.fromList [(value, 1, False) | value <- brought])
        [] ->
          case Seq.viewl pendingValues of
            Seq.EmptyL -> (values, headSet, numbers)
            (name, depth, viaDictionary) Seq.:< rest
              | maybe False (not . better (depth, viaDictionary)) (Map.lookup name walked) -> saturate values walked headSet numbers [] rest
              | otherwise ->
                  case node name of
                    Nothing -> saturate values walked headSet numbers [] rest
                    Just (declaration, names, found)
                      | beyond depth viaDictionary declaration -> saturate values walked headSet numbers [] rest
                      | otherwise ->
                          saturate
                            (maybe values (const (Set.insert name values)) found)
                            (Map.insert name (depth, viaDictionary) walked)
                            headSet
                            (maybe numbers (\offer -> foldr IntSet.insert numbers (offerSources offer)) found)
                            (name : names)
                            (rest <> Seq.fromList (map (callee depth declaration) names))
    -- An interface that gives no declaration is empty after
    -- 'restrictInterfaceWith', so it does not come in.
    touched = [interface | interface <- indexInterfaces index, IntSet.member (indexedNumber interface) sources]
    restrict interface = restrictInterfaceWith (indexedEnv interface) (indexedEquations interface) keep (indexedProgram interface)
    keep decl =
      case decl of
        DeclVal declaration -> Set.member (valName declaration) wanted
        DeclRule rule -> maybe False (`Set.member` heads) (ruleHeadName rule)
        _ -> False

-- | Remove the public values that the interfaces gave, and name each one
-- that a call still reaches as an import.
--
-- A value that the module of the interface keeps private stays when the
-- program still reaches it. Nothing outside that module can name such a
-- value, so this module keeps its own copy and defines it. A value that
-- the passes made from a grafted value stays on the same rule, such as a
-- specialised copy of an imported value. A private value that only a
-- removed value reached goes, such as the worker of a grafted value that
-- the passes split.
--
-- A rule that names a removed value goes too, because no call of that
-- value is left to fire it. A rule of an imported value stays; nothing
-- lowers a rule, so it reaches no object.
--
-- The declarations that are not values stay as they are. The types of a
-- module are its own, and the module emits them whether a value of it
-- names them or not.
stripInterfaces :: PackageId -> Grafted -> Program -> Program
stripInterfaces primPackage grafted program =
  removeValues (typeEnvFromProgram primPackage program) (graftedExported grafted) program

-- | Remove the given public values of other modules, as 'stripInterfaces'
-- does, before the last passes of a plan. The import of each removed
-- value gets the strict parameters that its body gives. Thus a demand
-- pass that comes later knows the same strict arguments as before.
stripImportedValues :: PackageId -> Set Name -> Program -> Program
stripImportedValues primPackage removed program =
  removeValues env {teStrictParameters = Map.union strictParameters (teStrictParameters env)} removed program
  where
    env = typeEnvFromProgram primPackage program
    strictParameters =
      Map.fromList
        [ (name, map isStrict demands)
        | (name, Signature demands) <- Map.toList (Map.restrictKeys (topLevelSignatures env (programDecls program)) removed),
          any isStrict demands
        ]

-- | Remove the given public values, and each private value and each rule
-- that only they need. See 'stripInterfaces'.
--
-- A plan can remove the public values before its last passes. Then the
-- program has none of them, and no declaration that stays names a
-- declaration that goes away. Thus no name needs a new import, and only
-- the prune of the imports is necessary.
removeValues :: TypeEnv -> Set Name -> Program -> Program
removeValues env removed program
  | any isRemoved (programDecls program) = restrictProgramWith env keep program
  | otherwise = pruneImports program {programDecls = filter keep (programDecls program)}
  where
    isRemoved decl =
      case decl of
        DeclVal declaration -> Set.member (valName declaration) removed
        _ -> False
    values = Map.fromList [(valName declaration, declaration) | DeclVal declaration <- programDecls program, Set.notMember (valName declaration) removed]
    -- The values that the module must keep: its public values, the values
    -- a kept rule names, and the private values that those reach.
    roots =
      Map.keysSet (Map.filter ((== Pub) . valVis) values)
        <> Set.unions [declValueNames (DeclRule rule) | DeclRule rule <- programDecls program, keepsRule rule]
    reachable = close Set.empty (Set.toList roots)
    close done [] = done
    close done (name : rest)
      | Set.member name done = close done rest
      | otherwise =
          case Map.lookup name values of
            Nothing -> close done rest
            Just declaration -> close (Set.insert name done) (Set.toList (exprValueNames (valBody declaration)) <> rest)
    keepsRule rule = maybe True (`Set.notMember` removed) (ruleHeadName rule)
    keep decl =
      case decl of
        DeclVal declaration -> Set.member (valName declaration) reachable
        DeclRule rule -> keepsRule rule
        _ -> True

-- | The values that a rule brings into a graft, other than its head.
--
-- The rewrite makes calls of the values that the right-hand side names.
-- Most values of the left-hand side do not come in, because a match only
-- compares their names. With all of them, a call of 'length' of @text@
-- would bring the bodies of @intersperse@ and @replicate@ into each
-- module.
--
-- The inliner puts the body of a constructor wrapper and of a dictionary
-- application at each use, also in a rule. Without the body, the
-- left-hand side keeps the name of the value. Then it does not match a
-- call that has the body. Thus these values come in.
ruleStartNames :: Map.Map Name Offer -> RuleDecl -> Set Name
ruleStartNames offers rule = exprValueNames (ruleRhs rule) <> Set.filter expanded (exprValueNames (ruleLhs rule))
  where
    expanded name = isConstructorWrapperName name || maybe False (isDictionaryApplication . offerDecl) (Map.lookup name offers)

-- | The value names that a declaration names.
declValueNames :: Decl -> Set Name
declValueNames decl =
  case decl of
    DeclVal declaration -> exprValueNames (valBody declaration)
    DeclRule rule -> exprValueNames (ruleLhs rule) <> exprValueNames (ruleRhs rule)
    _ -> Set.empty
