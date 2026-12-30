{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Substitution in System FC expressions, and copies of expressions with
-- fresh binders.
module Aihc.Fc.Subst
  ( -- * Substitution
    substExpr,
    substTypeExpr,

    -- * Fresh names
    freshenExprFrom,
  )
where

import Aihc.Fc.Diverge (exprTypeVariables)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (freshTypeVariableName, substTypes, typeVariableNames)
import Aihc.Tc.Types (Unique (..))
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

-- * Substitution

-- | Replace the free occurrences of names. A binder that binds one of the
-- names again hides it: the occurrences under that binder are its own.
-- The replacements are closed over the names they mention, as the caller
-- gives them, so no binder of the expression captures a replacement.
substExpr :: Map Name Expr -> Expr -> Expr
substExpr = go
  where
    -- A part without an occurrence of a name stays the same object, so
    -- the result shares every part of the input that does not change.
    go subst expr
      | Map.null subst = expr
      | otherwise =
          case expr of
            ExVar name -> Map.findWithDefault expr name subst
            ExLit {} -> expr
            ExApp function argument ->
              let !function' = go subst function
                  !argument' = go subst argument
               in if sameObject function function' && sameObject argument argument' then expr else ExApp function' argument'
            ExTyApp function ty ->
              let !function' = go subst function
               in if sameObject function function' then expr else ExTyApp function' ty
            ExLam binder body ->
              let !body' = go (hide [binder] subst) body
               in if sameObject body body' then expr else ExLam binder body'
            ExTyLam binder body ->
              let !body' = go (hide [binder] subst) body
               in if sameObject body body' then expr else ExTyLam binder body'
            ExLet bind body ->
              let !rhs' = go subst (bindRhs bind)
                  !body' = go (hide [bindBinder bind] subst) body
               in if sameObject (bindRhs bind) rhs' && sameObject body body' then expr else ExLet bind {bindRhs = rhs'} body'
            ExRec binds body ->
              let inner = hide (map bindBinder binds) subst
                  !binds' = sameList (\bind -> let !rhs' = go inner (bindRhs bind) in if sameObject (bindRhs bind) rhs' then bind else bind {bindRhs = rhs'}) binds
                  !body' = go inner body
               in if sameObject binds binds' && sameObject body body' then expr else ExRec binds' body'
            ExCase scrutinee binder alternatives ->
              let caseSubst = hide (foldr (:) [] binder) subst
                  !scrutinee' = go subst scrutinee
                  !alternatives' = sameNonEmpty (\alternative -> let !rhs' = go (hide (altTypeBinders alternative <> altBinders alternative) caseSubst) (altRhs alternative) in if sameObject (altRhs alternative) rhs' then alternative else alternative {altRhs = rhs'}) alternatives
               in if sameObject scrutinee scrutinee' && sameObject alternatives alternatives' then expr else ExCase scrutinee' binder alternatives'
            ExAbsurd scrutinee resultType ->
              let !scrutinee' = go subst scrutinee
               in if sameObject scrutinee scrutinee' then expr else ExAbsurd scrutinee' resultType
            ExCast body coercion ->
              let !body' = go subst body
                  !coercion' = substCoercion subst coercion
               in if sameObject body body' && sameObject coercion coercion' then expr else ExCast body' coercion'
            ExPack package witness payload ->
              let !payload' = go subst payload
               in if sameObject payload payload' then expr else ExPack package witness payload'
            ExUnpack typeBinder binder package body ->
              let !package' = go subst package
                  !body' = go (hide [typeBinder, binder] subst) body
               in if sameObject package package' && sameObject body body' then expr else ExUnpack typeBinder binder package' body'
            ExCoercion coercion ->
              let !coercion' = substCoercion subst coercion
               in if sameObject coercion coercion' then expr else ExCoercion coercion'
            ExForeignCall call types arguments ->
              let !arguments' = sameList (go subst) arguments
               in if sameObject arguments arguments' then expr else ExForeignCall call types arguments'
    hide binders subst = List.foldl' (flip (Map.delete . binderName)) subst binders
    substCoercion subst coercion =
      case coercion of
        CoVar name ->
          case Map.lookup name subst of
            Just (ExCoercion replacement) -> replacement
            Just (ExVar replacement) -> CoVar replacement
            _ -> coercion
        CoRefl {} -> coercion
        CoSym inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoSym inner'
        CoTrans left right ->
          let !left' = substCoercion subst left
              !right' = substCoercion subst right
           in if sameObject left left' && sameObject right right' then coercion else CoTrans left' right'
        CoApp left right ->
          let !left' = substCoercion subst left
              !right' = substCoercion subst right
           in if sameObject left left' && sameObject right right' then coercion else CoApp left' right'
        CoFun left right ->
          let !left' = substCoercion subst left
              !right' = substCoercion subst right
           in if sameObject left left' && sameObject right right' then coercion else CoFun left' right'
        CoForAll binder body ->
          let !body' = substCoercion (hide [binder] subst) body
           in if sameObject body body' then coercion else CoForAll binder body'
        CoNth index inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoNth index inner'
        CoLeft inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoLeft inner'
        CoRight inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoRight inner'
        CoKind inner ->
          let !inner' = substCoercion subst inner
           in if sameObject inner inner' then coercion else CoKind inner'
        CoTyConApp name inners ->
          let !inners' = sameList (substCoercion subst) inners
           in if sameObject inners inners' then coercion else CoTyConApp name inners'
        CoAxiom {} -> coercion

-- | Map a function over a list, and keep the list itself when the
-- function keeps every element. The function must give the same object
-- for an element that does not change.
sameList :: (a -> a) -> [a] -> [a]
sameList f = go
  where
    go list =
      case list of
        [] -> list
        x : rest ->
          let !x' = f x
              !rest' = go rest
           in if sameObject x x' && sameObject rest rest' then list else x' : rest'

-- | 'sameList' for a non-empty list.
sameNonEmpty :: (a -> a) -> NE.NonEmpty a -> NE.NonEmpty a
sameNonEmpty f list@(x NE.:| rest) =
  let !x' = f x
      !rest' = sameList f rest
   in if sameObject x x' && sameObject rest rest' then list else x' NE.:| rest'

-- | Replace type variables in every type of an expression. A type binder
-- hides its own name under it. A type binder whose name a replacement
-- mentions gets a fresh name first, so that the replacement keeps its
-- meaning under the binder. The bodies of two modules can bind the same
-- names, so a body that a call of another module's value instantiates
-- needs this.
substTypeExpr :: Map Name Type -> Expr -> Expr
substTypeExpr = go
  where
    go subst expr
      | Map.null subst = expr
      | otherwise =
          case expr of
            ExVar {} -> expr
            ExLit literal ty -> ExLit (onLiteral subst literal) (substTypes subst ty)
            ExApp function argument -> ExApp (go subst function) (go subst argument)
            ExTyApp function ty -> ExTyApp (go subst function) (substTypes subst ty)
            ExLam binder body -> ExLam (onBinder subst binder) (go subst body)
            ExTyLam binder body ->
              let (binder', rename, inner) = bindTypeVariable subst (Set.toList (exprTypeVariables body)) binder
               in ExTyLam binder' (go inner (go rename body))
            ExLet bind body -> ExLet (onBind subst bind) (go subst body)
            ExRec binds body -> ExRec (map (onBind subst) binds) (go subst body)
            ExAbsurd scrutinee resultType -> ExAbsurd (go subst scrutinee) (substTypes subst resultType)
            ExCase scrutinee binder alternatives ->
              ExCase (go subst scrutinee) (onBinder subst <$> binder) (fmap (onAlt subst) alternatives)
            ExCast body coercion -> ExCast (go subst body) (substCoercionTypes subst coercion)
            ExPack package witness payload -> ExPack (substTypes subst package) (substTypes subst witness) (go subst payload)
            ExUnpack typeBinder binder package body ->
              let used = typeVariableNames (binderType binder) <> Set.toList (exprTypeVariables body)
                  (typeBinder', rename, inner) = bindTypeVariable subst used typeBinder
               in ExUnpack typeBinder' (onBinder inner (onBinder rename binder)) (go subst package) (go inner (go rename body))
            ExCoercion coercion -> ExCoercion (substCoercionTypes subst coercion)
            ExForeignCall call types arguments -> ExForeignCall call (map (substTypes subst) types) (map (go subst) arguments)
    onBinder subst binder = binder {binderType = substTypes subst (binderType binder)}
    onBind subst bind = Bind (onBinder subst (bindBinder bind)) (go subst (bindRhs bind))
    onAlt subst alternative =
      let used = concatMap (typeVariableNames . binderType) (altBinders alternative) <> Set.toList (exprTypeVariables (altRhs alternative))
          (typeBinders, rename, inner) = bindTypeVariables subst used (altTypeBinders alternative)
       in alternative
            { altCon = onAltCon subst (altCon alternative),
              altTypeBinders = typeBinders,
              altBinders = map (onBinder inner . onBinder rename) (altBinders alternative),
              altRhs = go inner (go rename (altRhs alternative))
            }
    -- The binder with the substitution applied to its kind, the renaming
    -- of the binder when a replacement mentions its name, and the
    -- substitution under the binder. The used names are forced only when
    -- a fresh name is needed.
    bindTypeVariable subst used binder =
      let name = binderName binder
          inner = Map.delete name subst
          free = concatMap typeVariableNames (Map.elems inner)
          binder' = onBinder subst binder
       in if name `elem` free
            then
              let fresh = freshTypeVariableName name (Map.keys inner <> free <> used)
               in (binder' {binderName = fresh}, Map.singleton name (TyVar fresh), inner)
            else (binder', Map.empty, inner)
    bindTypeVariables subst used = foldr step ([], Map.empty, subst)
      where
        step binder (done, rename, inner) =
          let (binder', rename', inner') = bindTypeVariable inner used (onBinder rename binder)
           in (binder' : done, Map.union rename' rename, inner')
    onAltCon subst con =
      case con of
        AltLit literal -> AltLit (onLiteral subst literal)
        _ -> con
    onLiteral subst literal =
      case literal of
        LitInt ty value -> LitInt (substTypes subst ty) value
        LitChar ty value -> LitChar (substTypes subst ty) value
        LitAddr ty value -> LitAddr (substTypes subst ty) value

-- | Replace type variables in every type of a coercion. A quantifier of the
-- coercion hides the substitution of its own variable.
substCoercionTypes :: Map Name Type -> Coercion -> Coercion
substCoercionTypes subst coercion =
  case coercion of
    CoVar {} -> coercion
    CoRefl ty -> CoRefl (onType ty)
    CoSym inner -> CoSym (again inner)
    CoTrans left right -> CoTrans (again left) (again right)
    CoApp left right -> CoApp (again left) (again right)
    CoFun left right -> CoFun (again left) (again right)
    CoForAll binder body ->
      CoForAll binder {binderType = onType (binderType binder)} (substCoercionTypes (Map.delete (binderName binder) subst) body)
    CoNth index inner -> CoNth index (again inner)
    CoLeft inner -> CoLeft (again inner)
    CoRight inner -> CoRight (again inner)
    CoKind inner -> CoKind (again inner)
    CoTyConApp name inners -> CoTyConApp name (map again inners)
    CoAxiom name types -> CoAxiom name (map onType types)
  where
    onType = substTypes subst
    again = substCoercionTypes subst

-- * Fresh names

-- | A copy of an expression with fresh binders, from the given unique
-- on, and the next free unique.
freshenExprFrom :: Int -> Expr -> (Expr, Int)
freshenExprFrom supply expr =
  case renameExpr Map.empty supply expr of
    Renamed result next -> (result, next)

-- | A renamed part, and the next free unique. The rename threads the
-- supply as a value, so a step builds no closure.
data Renamed a = Renamed !a !Int

-- | A renamed binder, the names under it, and the next free unique.
data RenamedBinder = RenamedBinder !Binder !(Map Name Name) !Int

-- | Renamed binders, the names under them, and the next free unique.
data RenamedBinders = RenamedBinders [Binder] !(Map Name Name) !Int

-- | Rename the parts of a list from left to right.
renameEach :: (Int -> a -> Renamed a) -> Int -> [a] -> Renamed [a]
renameEach rename = go
  where
    go !supply parts =
      case parts of
        [] -> Renamed [] supply
        part : rest ->
          case rename supply part of
            Renamed part' supply' ->
              case go supply' rest of
                Renamed rest' supply'' -> Renamed (part' : rest') supply''

renameBinder :: Map Name Name -> Int -> Binder -> RenamedBinder
renameBinder renaming supply0 binder =
  case renameType renaming supply0 (binderType binder) of
    Renamed ty supply ->
      let name = binderName binder
          fresh = name {nameOrigin = OriginLocal (Unique supply)}
       in RenamedBinder binder {binderName = fresh, binderType = ty} (Map.insert name fresh renaming) (supply + 1)

renameBinders :: Map Name Name -> Int -> [Binder] -> RenamedBinders
renameBinders renaming supply binders =
  case binders of
    [] -> RenamedBinders [] renaming supply
    binder : rest ->
      case renameBinder renaming supply binder of
        RenamedBinder binder' inner supply' ->
          case renameBinders inner supply' rest of
            RenamedBinders rest' final supply'' -> RenamedBinders (binder' : rest') final supply''

renameUse :: Map Name Name -> Name -> Name
renameUse renaming name = Map.findWithDefault name name renaming

-- | Rename a type. A type that the rename does not change keeps its
-- object. Nearly all types in a copy are such types.
renameType :: Map Name Name -> Int -> Type -> Renamed Type
renameType renaming supply0 ty0
  | keepsType renaming ty0 = Renamed ty0 supply0
  | otherwise = go renaming supply0 ty0
  where
    go names supply ty =
      case ty of
        TyVar name -> Renamed (TyVar (renameUse names name)) supply
        TyCon {} -> Renamed ty supply
        TyLit {} -> Renamed ty supply
        TyApp function argument -> two names TyApp supply function argument
        TyFun r1 r2 argument result ->
          case go names supply r1 of
            Renamed r1' supply1 ->
              case go names supply1 r2 of
                Renamed r2' supply2 -> two names (TyFun r1' r2') supply2 argument result
        TyForAll binder body -> quantified names TyForAll supply binder body
        TyExists binder body -> quantified names TyExists supply binder body
        TyEq left right -> two names TyEq supply left right
    -- A forall type or an existential type. The first argument after the
    -- names makes the type again.
    quantified names quantifier supply binder body =
      case renameBinder names supply binder of
        RenamedBinder binder' inner supply1 ->
          case go inner supply1 body of
            Renamed body' supply2 -> Renamed (quantifier binder' body') supply2
    two names build supply left right =
      case go names supply left of
        Renamed left' supply1 ->
          case go names supply1 right of
            Renamed right' supply2 -> Renamed (build left' right') supply2

-- | Whether a rename does not change a type: the type has no binder, and
-- no variable that the rename replaces.
keepsType :: Map Name Name -> Type -> Bool
keepsType renaming = go
  where
    go ty =
      case ty of
        TyVar name -> Map.notMember name renaming
        TyCon {} -> True
        TyLit {} -> True
        TyApp function argument -> go function && go argument
        TyFun r1 r2 argument result -> go r1 && go r2 && go argument && go result
        TyForAll {} -> False
        TyExists {} -> False
        TyEq left right -> go left && go right

renameCoercion :: Map Name Name -> Int -> Coercion -> Renamed Coercion
renameCoercion renaming supply0 coercion =
  case coercion of
    CoVar name -> Renamed (CoVar (renameUse renaming name)) supply0
    CoRefl ty ->
      case renameType renaming supply0 ty of
        Renamed ty' supply -> Renamed (CoRefl ty') supply
    CoSym inner -> one CoSym inner
    CoTrans left right -> two CoTrans left right
    CoApp left right -> two CoApp left right
    CoFun left right -> two CoFun left right
    CoForAll binder body ->
      case renameBinder renaming supply0 binder of
        RenamedBinder binder' inner supply1 ->
          case renameCoercion inner supply1 body of
            Renamed body' supply2 -> Renamed (CoForAll binder' body') supply2
    CoNth index inner -> one (CoNth index) inner
    CoLeft inner -> one CoLeft inner
    CoRight inner -> one CoRight inner
    CoKind inner -> one CoKind inner
    CoTyConApp name inners ->
      case renameEach (renameCoercion renaming) supply0 inners of
        Renamed inners' supply -> Renamed (CoTyConApp name inners') supply
    CoAxiom name types ->
      case renameEach (renameType renaming) supply0 types of
        Renamed types' supply -> Renamed (CoAxiom name types') supply
  where
    one build inner =
      case renameCoercion renaming supply0 inner of
        Renamed inner' supply -> Renamed (build inner') supply
    two build left right =
      case renameCoercion renaming supply0 left of
        Renamed left' supply1 ->
          case renameCoercion renaming supply1 right of
            Renamed right' supply2 -> Renamed (build left' right') supply2

renameLiteral :: Map Name Name -> Int -> Literal -> Renamed Literal
renameLiteral renaming supply0 literal =
  case literal of
    LitInt ty value -> typed (`LitInt` value) ty
    LitChar ty value -> typed (`LitChar` value) ty
    LitAddr ty value -> typed (`LitAddr` value) ty
  where
    typed build ty =
      case renameType renaming supply0 ty of
        Renamed ty' supply -> Renamed (build ty') supply

-- | A copy of an expression with fresh binders, from the given unique on.
renameExpr :: Map Name Name -> Int -> Expr -> Renamed Expr
renameExpr renaming supply0 expr =
  case expr of
    ExVar name -> Renamed (ExVar (renameUse renaming name)) supply0
    ExLit literal ty ->
      case renameLiteral renaming supply0 literal of
        Renamed literal' supply1 ->
          case renameType renaming supply1 ty of
            Renamed ty' supply2 -> Renamed (ExLit literal' ty') supply2
    ExApp function argument ->
      case renameExpr renaming supply0 function of
        Renamed function' supply1 ->
          case renameExpr renaming supply1 argument of
            Renamed argument' supply2 -> Renamed (ExApp function' argument') supply2
    ExTyApp function ty ->
      case renameExpr renaming supply0 function of
        Renamed function' supply1 ->
          case renameType renaming supply1 ty of
            Renamed ty' supply2 -> Renamed (ExTyApp function' ty') supply2
    ExLam binder body ->
      case renameBinder renaming supply0 binder of
        RenamedBinder binder' inner supply1 ->
          case renameExpr inner supply1 body of
            Renamed body' supply2 -> Renamed (ExLam binder' body') supply2
    ExTyLam binder body ->
      case renameBinder renaming supply0 binder of
        RenamedBinder binder' inner supply1 ->
          case renameExpr inner supply1 body of
            Renamed body' supply2 -> Renamed (ExTyLam binder' body') supply2
    ExLet bind body ->
      case renameExpr renaming supply0 (bindRhs bind) of
        Renamed rhs supply1 ->
          case renameBinder renaming supply1 (bindBinder bind) of
            RenamedBinder binder' inner supply2 ->
              case renameExpr inner supply2 body of
                Renamed body' supply3 -> Renamed (ExLet (Bind binder' rhs) body') supply3
    ExRec binds body ->
      case renameBinders renaming supply0 (map bindBinder binds) of
        RenamedBinders binders inner supply1 ->
          case renameEach (renameExpr inner) supply1 (map bindRhs binds) of
            Renamed rhss supply2 ->
              case renameExpr inner supply2 body of
                Renamed body' supply3 -> Renamed (ExRec (zipWith Bind binders rhss) body') supply3
    ExCase scrutinee binder (alternative NE.:| rest) ->
      case renameExpr renaming supply0 scrutinee of
        Renamed scrutinee' supply1 ->
          let alternatives binder' inner supply2 =
                case renameAlt inner supply2 alternative of
                  Renamed alternative' supply3 ->
                    case renameEach (renameAlt inner) supply3 rest of
                      Renamed rest' supply4 -> Renamed (ExCase scrutinee' binder' (alternative' NE.:| rest')) supply4
           in case binder of
                Nothing -> alternatives Nothing renaming supply1
                Just named ->
                  case renameBinder renaming supply1 named of
                    RenamedBinder named' inner supply2 -> alternatives (Just named') inner supply2
    ExAbsurd scrutinee resultType ->
      case renameExpr renaming supply0 scrutinee of
        Renamed scrutinee' supply1 ->
          case renameType renaming supply1 resultType of
            Renamed resultType' supply2 -> Renamed (ExAbsurd scrutinee' resultType') supply2
    ExCast body coercion ->
      case renameExpr renaming supply0 body of
        Renamed body' supply1 ->
          case renameCoercion renaming supply1 coercion of
            Renamed coercion' supply2 -> Renamed (ExCast body' coercion') supply2
    ExPack package witness payload ->
      case renameType renaming supply0 package of
        Renamed package' supply1 ->
          case renameType renaming supply1 witness of
            Renamed witness' supply2 ->
              case renameExpr renaming supply2 payload of
                Renamed payload' supply3 -> Renamed (ExPack package' witness' payload') supply3
    ExUnpack typeBinder binder package body ->
      case renameExpr renaming supply0 package of
        Renamed package' supply1 ->
          case renameBinder renaming supply1 typeBinder of
            RenamedBinder typeBinder' typed supply2 ->
              case renameBinder typed supply2 binder of
                RenamedBinder binder' inner supply3 ->
                  case renameExpr inner supply3 body of
                    Renamed body' supply4 -> Renamed (ExUnpack typeBinder' binder' package' body') supply4
    ExCoercion coercion ->
      case renameCoercion renaming supply0 coercion of
        Renamed coercion' supply -> Renamed (ExCoercion coercion') supply
    ExForeignCall call types arguments ->
      -- The foreign type is closed. Its binders take fresh names so that
      -- no binder of the declaration repeats.
      case renameType Map.empty supply0 (foreignCallType call) of
        Renamed foreignType supply1 ->
          case renameEach (renameType renaming) supply1 types of
            Renamed types' supply2 ->
              case renameEach (renameExpr renaming) supply2 arguments of
                Renamed arguments' supply3 -> Renamed (ExForeignCall call {foreignCallType = foreignType} types' arguments') supply3

renameAlt :: Map Name Name -> Int -> Alt -> Renamed Alt
renameAlt renaming supply0 alternative =
  case renamedCon of
    Renamed con supply1 ->
      case renameBinders renaming supply1 (altTypeBinders alternative) of
        RenamedBinders typeBinders typeRenaming supply2 ->
          case renameBinders typeRenaming supply2 (altBinders alternative) of
            RenamedBinders binders rhsRenaming supply3 ->
              case renameExpr rhsRenaming supply3 (altRhs alternative) of
                Renamed rhs supply4 -> Renamed (Alt con typeBinders binders rhs) supply4
  where
    renamedCon =
      case altCon alternative of
        AltLit literal ->
          case renameLiteral renaming supply0 literal of
            Renamed literal' supply -> Renamed (AltLit literal') supply
        other -> Renamed other supply0
