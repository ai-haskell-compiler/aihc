-- | Make System FC local names easier to read.
--
-- Each optimizer pass ends with a tidy, so a whole program goes through
-- this module many times. Two rules keep that cheap in memory. A part that
-- the tidy does not change stays the same heap object. The result is built
-- strictly, so no unevaluated tidy keeps the program of an earlier pass.
module Aihc.Fc.Tidy
  ( tidyProgram,
    tidyProgramImports,
    tidyDeclaration,
    tidyRewritten,
    tidyProgramWithTidiedImports,
    tidyTypeEnv,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..))
import Aihc.Tc.Types (Unique (..))
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (foldl')
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Text (Text)

data TidyEnv = TidyEnv
  { tidyNames :: !(Map Name Name),
    -- | The numbers that a binder cannot take. Only a binder reads them,
    -- and 'reserveNames' runs for each case. Most scrutinees have no
    -- binder, so the field is lazy.
    tidyUsed :: MonoidMap Text IntSet
  }

emptyTidyEnv :: TidyEnv
emptyTidyEnv = TidyEnv Map.empty MonoidMap.empty

-- | The tidy of one part: the part does not change, or it is a new object.
data Tidied a
  = Same
  | Changed !a

-- | The part after its tidy.
result :: a -> Tidied a -> a
result old part =
  case part of
    Same -> old
    Changed new -> new

-- | Keep a part that did not change, else tidy it.
tidied :: (a -> Tidied a) -> a -> a
tidied tidy old = result old (tidy old)

-- | Make a new object from its parts when a part changed. The parts go
-- into the object evaluated, so the object does not keep the old parts.
rebuild1 :: (a -> r) -> a -> Tidied a -> Tidied r
rebuild1 make _ ta =
  case ta of
    Same -> Same
    Changed a' -> Changed (make a')

rebuild2 :: (a -> b -> r) -> a -> Tidied a -> b -> Tidied b -> Tidied r
rebuild2 make a ta b tb =
  case (ta, tb) of
    (Same, Same) -> Same
    _ ->
      let !a' = result a ta
          !b' = result b tb
       in Changed (make a' b')

rebuild3 :: (a -> b -> c -> r) -> a -> Tidied a -> b -> Tidied b -> c -> Tidied c -> Tidied r
rebuild3 make a ta b tb c tc =
  case (ta, tb, tc) of
    (Same, Same, Same) -> Same
    _ ->
      let !a' = result a ta
          !b' = result b tb
          !c' = result c tc
       in Changed (make a' b' c')

rebuild4 :: (a -> b -> c -> d -> r) -> a -> Tidied a -> b -> Tidied b -> c -> Tidied c -> d -> Tidied d -> Tidied r
rebuild4 make a ta b tb c tc d td =
  case (ta, tb, tc, td) of
    (Same, Same, Same, Same) -> Same
    _ ->
      let !a' = result a ta
          !b' = result b tb
          !c' = result c tc
          !d' = result d td
       in Changed (make a' b' c' d')

tidyNonEmpty :: (a -> Tidied a) -> NE.NonEmpty a -> Tidied (NE.NonEmpty a)
tidyNonEmpty tidy (first NE.:| rest) = rebuild2 (NE.:|) first (tidy first) rest (tidyList tidy rest)

-- | Tidy each element of a list. The walk makes no list of the tidies.
-- The end of the list after the last changed element stays the same object.
tidyList :: (a -> Tidied a) -> [a] -> Tidied [a]
tidyList tidy = go
  where
    go olds =
      case olds of
        [] -> Same
        old : rest -> rebuild2 (:) old (tidy old) rest (go rest)

-- | Give each local name the lowest number that its lexical scope permits.
tidyProgram :: Program -> Program
tidyProgram program =
  let !imports = tidyImports (programImports program)
      !decls = tidyDecls (programDecls program)
   in program {programImports = imports, programDecls = decls}

-- | 'tidyProgram' for a program whose declarations are tidy.
tidyProgramImports :: Program -> Program
tidyProgramImports program =
  let !imports = tidyImports (programImports program)
   in program {programImports = imports}

-- | The tidy of one declaration. No declaration reads the local names of
-- another one. Thus a pass that walks the declarations in parallel can
-- also tidy them in parallel.
tidyDeclaration :: Decl -> Decl
tidyDeclaration = tidied tidyDecl

-- | The tidy of a declaration that a pass made from the first one. When
-- the two are equal, the result is the object of the first one.
--
-- A walk builds its result again, also when it changes nothing. Most
-- passes change only a small part of the declarations of a whole program.
-- The equal copies then go away as soon as the walk ends, and the heap
-- does not get one more copy of the program for each pass.
tidyRewritten :: Decl -> Decl -> Decl
tidyRewritten old new
  | new' == old = old
  | otherwise = new'
  where
    new' = tidyDeclaration new

tidyProgramWithTidiedImports :: Program -> Program
tidyProgramWithTidiedImports program =
  let !decls = tidyDecls (programDecls program)
   in program {programDecls = decls}

tidyDecls :: [Decl] -> [Decl]
tidyDecls decls = result decls (tidyList tidyDecl decls)

tidyTypeEnv :: TypeEnv -> TypeEnv
tidyTypeEnv env =
  let !headers = Map.map (tidied (tidyType emptyTidyEnv)) (teHeaders env)
      !synonyms = Map.map (tidied (tidyType emptyTidyEnv)) (teSynonyms env)
      !axioms = Map.map (tidied tidyAxiomDecl) (teAxioms env)
      !binders = Map.map (tidied (tidyType emptyTidyEnv)) (teBinders env)
   in env
        { teHeaders = headers,
          teSynonyms = synonyms,
          teAxioms = axioms,
          teBinders = binders
        }

tidyImports :: Imports -> Imports
tidyImports imports =
  let !headers = Map.map (tidied (tidyType emptyTidyEnv)) (importHeaders imports)
      !synonyms = Map.map (tidied (tidyType emptyTidyEnv)) (importSynonyms imports)
      !axioms = Map.map (tidied tidyAxiomDecl) (importAxioms imports)
      !binders = Map.map (tidied (tidyType emptyTidyEnv)) (importBinders imports)
   in imports
        { importHeaders = headers,
          importSynonyms = synonyms,
          importAxioms = axioms,
          importBinders = binders
        }

tidyDecl :: Decl -> Tidied Decl
tidyDecl decl =
  case decl of
    DeclType declaration ->
      let (binders, env) = tidyBinders emptyTidyEnv (typeBinders declaration)
       in rebuild3
            (\binders' result' constructors' -> DeclType declaration {typeBinders = binders', typeResult = result', typeCons = constructors'})
            (typeBinders declaration)
            binders
            (typeResult declaration)
            (tidyType env (typeResult declaration))
            (typeCons declaration)
            (tidyList tidyConDecl (typeCons declaration))
    DeclSynonym declaration ->
      let (binders, env) = tidyBinders emptyTidyEnv (synBinders declaration)
       in rebuild3
            (\binders' result' body' -> DeclSynonym declaration {synBinders = binders', synResult = result', synBody = body'})
            (synBinders declaration)
            binders
            (synResult declaration)
            (tidyType env (synResult declaration))
            (synBody declaration)
            (tidyType env (synBody declaration))
    DeclAxiom declaration -> rebuild1 DeclAxiom declaration (tidyAxiomDecl declaration)
    DeclVal declaration ->
      rebuild2
        (\type' body' -> DeclVal declaration {valType = type', valBody = body'})
        (valType declaration)
        (tidyType emptyTidyEnv (valType declaration))
        (valBody declaration)
        (tidyExpr emptyTidyEnv (valBody declaration))
    DeclRule declaration ->
      let !(typeBinders, typeEnv) = tidyBinders emptyTidyEnv (ruleTypeBinders declaration)
          (binders, env) = tidyBinders typeEnv (ruleBinders declaration)
          types = rebuild2 (,) (ruleTypeBinders declaration) typeBinders (ruleBinders declaration) binders
       in rebuild4
            ( \(typeBinders', binders') type' lhs' rhs' ->
                DeclRule
                  declaration
                    { ruleTypeBinders = typeBinders',
                      ruleBinders = binders',
                      ruleType = type',
                      ruleLhs = lhs',
                      ruleRhs = rhs'
                    }
            )
            (ruleTypeBinders declaration, ruleBinders declaration)
            types
            (ruleType declaration)
            (tidyType env (ruleType declaration))
            (ruleLhs declaration)
            (tidyExpr env (ruleLhs declaration))
            (ruleRhs declaration)
            (tidyExpr env (ruleRhs declaration))

tidyConDecl :: ConDecl -> Tidied ConDecl
tidyConDecl declaration =
  rebuild1 (\type' -> declaration {conType = type'}) (conType declaration) (tidyType emptyTidyEnv (conType declaration))

tidyAxiomDecl :: AxiomDecl -> Tidied AxiomDecl
tidyAxiomDecl declaration =
  let (binders, env) = tidyBinders emptyTidyEnv (axiomBinders declaration)
   in rebuild3
        (\binders' left' right' -> declaration {axiomBinders = binders', axiomLeft = left', axiomRight = right'})
        (axiomBinders declaration)
        binders
        (axiomLeft declaration)
        (tidyType env (axiomLeft declaration))
        (axiomRight declaration)
        (tidyType env (axiomRight declaration))

tidyType :: TidyEnv -> Type -> Tidied Type
tidyType env ty =
  case ty of
    TyVar name -> rebuild1 TyVar name (tidyUse env name)
    TyCon name -> rebuild1 TyCon name (tidyUse env name)
    TyApp function argument ->
      rebuild2 TyApp function (tidyType env function) argument (tidyType env argument)
    TyFun r1 r2 argument resultType ->
      rebuild4
        TyFun
        r1
        (tidyType env r1)
        r2
        (tidyType env r2)
        argument
        (tidyType env argument)
        resultType
        (tidyType env resultType)
    TyForAll binder body ->
      let !(binder', bodyEnv) = tidyBinder env binder
       in rebuild2 TyForAll binder binder' body (tidyType bodyEnv body)
    TyExists binder body ->
      let !(binder', bodyEnv) = tidyBinder env binder
       in rebuild2 TyExists binder binder' body (tidyType bodyEnv body)
    TyEq left right -> rebuild2 TyEq left (tidyType env left) right (tidyType env right)
    TyLit kindName literal -> rebuild1 (`TyLit` literal) kindName (tidyUse env kindName)

tidyExpr :: TidyEnv -> Expr -> Tidied Expr
tidyExpr env expr =
  case expr of
    ExVar name -> rebuild1 ExVar name (tidyUse env name)
    ExLit literal ty -> rebuild2 ExLit literal (tidyLiteral env literal) ty (tidyType env ty)
    ExApp function argument ->
      rebuild2 ExApp function (tidyExpr env function) argument (tidyExpr env argument)
    ExTyApp function argument ->
      rebuild2 ExTyApp function (tidyExpr env function) argument (tidyType env argument)
    ExForeignCall call types arguments ->
      rebuild3
        ExForeignCall
        call
        -- The foreign type is closed, but its binders take names that no
        -- enclosing binder has, so that no binder of the declaration repeats.
        (rebuild1 (\type' -> call {foreignCallType = type'}) (foreignCallType call) (tidyType env (foreignCallType call)))
        types
        (tidyList (tidyType env) types)
        arguments
        (tidyList (tidyExpr env) arguments)
    ExLam binder body ->
      let !(binder', bodyEnv) = tidyBinder env binder
       in rebuild2 ExLam binder binder' body (tidyExpr bodyEnv body)
    ExTyLam binder body ->
      let !(binder', bodyEnv) = tidyBinder env binder
       in rebuild2 ExTyLam binder binder' body (tidyExpr bodyEnv body)
    ExLet bind body ->
      let !(binder', bodyEnv) = tidyBinder env (bindBinder bind)
          -- The binder is not in scope in its right-hand side. But a binder
          -- there with the same name prints as if it shadows this one, so
          -- the right-hand side does not use the number of this binder.
          rhsEnv = env {tidyUsed = tidyUsed bodyEnv}
          bind' = rebuild2 Bind (bindBinder bind) binder' (bindRhs bind) (tidyExpr rhsEnv (bindRhs bind))
       in rebuild2 ExLet bind bind' body (tidyExpr bodyEnv body)
    ExRec binds body ->
      let !(binders, bodyEnv) = tidyRecBinders env binds
       in rebuild2 ExRec binds (tidyRecBinds bodyEnv binders binds) body (tidyExpr bodyEnv body)
    ExCase scrutinee binder alternatives ->
      let !(binder', caseEnv) = case binder of
            Nothing -> (Same, env)
            Just named
              | all (\alternative -> binderName named `elem` map binderName (altBinders alternative) || not (exprMentionsFree (binderName named) (altRhs alternative))) alternatives -> (Changed Nothing, env)
              | otherwise -> let (named', inner) = tidyBinder env named in (rebuild1 Just named named', inner)
          -- The binders of the case print after its scrutinee, as the binders
          -- of a let print after their right-hand side. Thus the scrutinee
          -- does not use their numbers either.
          scrutineeEnv = reserveNames env (caseBinderNames ++ concatMap (alternativeNames caseEnv) (NE.toList alternatives))
          caseBinderNames = case (binder, binder') of
            (Just named, Same) -> [tidyBinderName env (binderName named)]
            (Just named, Changed (Just _)) -> [tidyBinderName env (binderName named)]
            _ -> []
       in rebuild3
            ExCase
            scrutinee
            (tidyExpr scrutineeEnv scrutinee)
            binder
            binder'
            alternatives
            (tidyNonEmpty (tidyAlt caseEnv) alternatives)
    ExAbsurd scrutinee resultType -> rebuild2 ExAbsurd scrutinee (tidyExpr env scrutinee) resultType (tidyType env resultType)
    ExCoercion proof -> rebuild1 ExCoercion proof (tidyCoercion env proof)
    ExCast body coercion ->
      rebuild2 ExCast body (tidyExpr env body) coercion (tidyCoercion env coercion)
    ExPack package witness payload ->
      rebuild3 ExPack package (tidyType env package) witness (tidyType env witness) payload (tidyExpr env payload)
    ExUnpack typeBinder binder package body ->
      let !(typeBinder', typeEnv) = tidyBinder env typeBinder
          !(binder', bodyEnv) = tidyBinder typeEnv binder
          -- The binders are not in scope in the package. As for a let, the
          -- package does not use the numbers of the binders.
          packageEnv = env {tidyUsed = tidyUsed bodyEnv}
       in rebuild4
            ExUnpack
            typeBinder
            typeBinder'
            binder
            binder'
            package
            (tidyExpr packageEnv package)
            body
            (tidyExpr bodyEnv body)

-- | The new names of the binders of an alternative.
alternativeNames :: TidyEnv -> Alt -> [Name]
alternativeNames env alternative =
  newNames env (map binderName (altTypeBinders alternative) ++ map binderName (altBinders alternative))

-- | The new names of a sequence of binders, each in the scope of the
-- binders before it.
newNames :: TidyEnv -> [Name] -> [Name]
newNames env names =
  case names of
    [] -> []
    name : rest ->
      let name' = tidyBinderName env name
       in name' : newNames (bindName env name name') rest

-- | Make the numbers of the names unavailable to the binders in a scope,
-- but do not bind the names there.
reserveNames :: TidyEnv -> [Name] -> TidyEnv
reserveNames env names = env {tidyUsed = foldl' reserve (tidyUsed env) names}
  where
    reserve used name =
      case nameOrigin name of
        OriginLocal (Unique unique) -> MonoidMap.adjust (IntSet.insert unique) (nameText name) used
        OriginTop {} -> used

-- | Tidy the binders of a recursive group. The scope of each right-hand
-- side has all of them, so this walk comes before the right-hand sides.
tidyRecBinders :: TidyEnv -> [Bind] -> ([Tidied Binder], TidyEnv)
tidyRecBinders env binds =
  case binds of
    [] -> ([], env)
    bind : rest ->
      let !(binder, nextEnv) = tidyBinder env (bindBinder bind)
          !(binders, finalEnv) = tidyRecBinders nextEnv rest
       in (binder : binders, finalEnv)

tidyRecBinds :: TidyEnv -> [Tidied Binder] -> [Bind] -> Tidied [Bind]
tidyRecBinds env binders binds =
  case (binders, binds) of
    (binder : restBinders, bind : restBinds) ->
      rebuild2
        (:)
        bind
        (rebuild2 Bind (bindBinder bind) binder (bindRhs bind) (tidyExpr env (bindRhs bind)))
        restBinds
        (tidyRecBinds env restBinders restBinds)
    _ -> Same

tidyAlt :: TidyEnv -> Alt -> Tidied Alt
tidyAlt env alternative =
  let !(typeBinders, typeEnv) = tidyBinders env (altTypeBinders alternative)
      !(binders, rhsEnv) = tidyBinders typeEnv (altBinders alternative)
   in rebuild4
        Alt
        (altCon alternative)
        (tidyAltCon env (altCon alternative))
        (altTypeBinders alternative)
        typeBinders
        (altBinders alternative)
        binders
        (altRhs alternative)
        (tidyExpr rhsEnv (altRhs alternative))

tidyAltCon :: TidyEnv -> AltCon -> Tidied AltCon
tidyAltCon env alternative =
  case alternative of
    AltData name -> rebuild1 AltData name (tidyUse env name)
    AltLit literal -> rebuild1 AltLit literal (tidyLiteral env literal)
    AltDefault -> Same

tidyLiteral :: TidyEnv -> Literal -> Tidied Literal
tidyLiteral env literal =
  case literal of
    LitInt representation value -> rebuild1 (`LitInt` value) representation (tidyType env representation)
    LitChar representation value -> rebuild1 (`LitChar` value) representation (tidyType env representation)
    LitAddr representation value -> rebuild1 (`LitAddr` value) representation (tidyType env representation)

tidyCoercion :: TidyEnv -> Coercion -> Tidied Coercion
tidyCoercion env coercion =
  case coercion of
    CoVar name -> rebuild1 CoVar name (tidyUse env name)
    CoRefl ty -> rebuild1 CoRefl ty (tidyType env ty)
    CoSym inner -> rebuild1 CoSym inner (tidyCoercion env inner)
    CoTrans left right ->
      rebuild2 CoTrans left (tidyCoercion env left) right (tidyCoercion env right)
    CoApp function argument ->
      rebuild2 CoApp function (tidyCoercion env function) argument (tidyCoercion env argument)
    CoNth index proof -> rebuild1 (CoNth index) proof (tidyCoercion env proof)
    CoLeft proof -> rebuild1 CoLeft proof (tidyCoercion env proof)
    CoRight proof -> rebuild1 CoRight proof (tidyCoercion env proof)
    CoKind proof -> rebuild1 CoKind proof (tidyCoercion env proof)
    CoFun domain range ->
      rebuild2 CoFun domain (tidyCoercion env domain) range (tidyCoercion env range)
    CoForAll binder body ->
      let !(binder', bodyEnv) = tidyBinder env binder
       in rebuild2 CoForAll binder binder' body (tidyCoercion bodyEnv body)
    CoTyConApp name arguments ->
      rebuild2 CoTyConApp name (tidyUse env name) arguments (tidyList (tidyCoercion env) arguments)
    CoAxiom name arguments ->
      rebuild2 CoAxiom name (tidyUse env name) arguments (tidyList (tidyType env) arguments)

tidyBinders :: TidyEnv -> [Binder] -> (Tidied [Binder], TidyEnv)
tidyBinders env binders =
  case binders of
    [] -> (Same, env)
    binder : rest ->
      let !(binder', nextEnv) = tidyBinder env binder
          !(rest', finalEnv) = tidyBinders nextEnv rest
          !binders' = rebuild2 (:) binder binder' rest rest'
       in (binders', finalEnv)

tidyBinder :: TidyEnv -> Binder -> (Tidied Binder, TidyEnv)
tidyBinder env binder =
  let oldName = binderName binder
      newName = tidyBinderName env oldName
      name'
        | nameOrigin newName == nameOrigin oldName = Same
        | otherwise = Changed newName
      -- The record update keeps the place in the source of the binder.
      !binder' = rebuild2 (\name ty -> binder {binderName = name, binderType = ty}) oldName name' (binderType binder) (tidyType env (binderType binder))
      !env' = bindName env oldName newName
   in (binder', env')

tidyBinderName :: TidyEnv -> Name -> Name
tidyBinderName env name =
  case nameOrigin name of
    -- A name that keeps its number stays the same object.
    OriginLocal (Unique unique)
      | lowest == unique -> name
      | otherwise -> name {nameOrigin = OriginLocal (Unique lowest)}
      where
        used = MonoidMap.get (nameText name) (tidyUsed env)
        lowest = lowestUnused used
    OriginTop {} -> name

bindName :: TidyEnv -> Name -> Name -> TidyEnv
bindName env oldName newName =
  case nameOrigin newName of
    OriginLocal (Unique unique) ->
      env
        { -- A name that keeps its number needs no entry: a use finds
          -- none and stays as it is. An entry of an outer binder with the
          -- same name must still be hidden.
          tidyNames =
            if nameOrigin oldName == nameOrigin newName && Map.notMember oldName (tidyNames env)
              then tidyNames env
              else Map.insert oldName newName (tidyNames env),
          tidyUsed = MonoidMap.adjust (IntSet.insert unique) (nameText newName) (tidyUsed env)
        }
    OriginTop {} -> env

-- | A use of a name. The tidy changes only the unique of a local name, so
-- a use whose origin stays the same keeps its object.
tidyUse :: TidyEnv -> Name -> Tidied Name
tidyUse env name =
  case nameOrigin name of
    OriginLocal {} ->
      case Map.lookup name (tidyNames env) of
        Just new | nameOrigin new /= nameOrigin name -> Changed new
        _ -> Same
    OriginTop {} -> Same

lowestUnused :: IntSet -> Int
lowestUnused used = go 0
  where
    go candidate
      | candidate `IntSet.member` used = go (candidate + 1)
      | otherwise = candidate
