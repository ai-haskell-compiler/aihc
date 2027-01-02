-- | Substitution of types for type variables, and the names in a type.
module Aihc.Fc.TypeOf.Substitute
  ( applyType,
    substType,
    substTypes,
    typeVariableNames,
    freshTypeVariableName,
    sameBinderBodies,
    hasTypeVariable,
    typeUsesName,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Tc.Types (Unique (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

applyType :: Type -> Type -> Maybe Type
applyType function argument =
  case function of
    TyForAll binder body ->
      Just (substType (binderName binder) argument body)
    TyFun _ _ _ result ->
      Just result
    _ ->
      Nothing

substType :: Name -> Type -> Type -> Type
substType target replacement = go
  where
    -- A part without the variable stays the same object, so the result
    -- shares every part of the input that does not change.
    go ty =
      case ty of
        TyVar name
          | name == target -> replacement
          | otherwise -> ty
        TyCon {} -> ty
        TyLit {} -> ty
        TyApp function argument ->
          let !function' = go function
              !argument' = go argument
           in if sameObject function function' && sameObject argument argument' then ty else TyApp function' argument'
        TyFun r1 r2 argument result ->
          let !r1' = go r1
              !r2' = go r2
              !argument' = go argument
              !result' = go result
           in if sameObject r1 r1' && sameObject r2 r2' && sameObject argument argument' && sameObject result result' then ty else TyFun r1' r2' argument' result'
        TyForAll binder body -> quantified TyForAll binder body
        TyExists binder body -> quantified TyExists binder body
        TyEq left right ->
          let !left' = go left
              !right' = go right
           in if sameObject left left' && sameObject right right' then ty else TyEq left' right'
      where
        -- A forall type or an existential type. The first argument makes
        -- the type again.
        quantified quantifier binder body
          | binderName binder == target = rebuildQuantified quantifier ty binder (go (binderType binder)) body
          | binderName binder `elem` typeVariableNames replacement =
              let freshName = freshTypeVariableName (binderName binder) (target : typeVariableNames replacement <> typeVariableNames body)
                  freshBinder = binder {binderName = freshName, binderType = go (binderType binder)}
                  freshBody = substType (binderName binder) (TyVar freshName) body
               in quantifier freshBinder (go freshBody)
          | otherwise =
              let !kind' = go (binderType binder)
                  !body' = go body
               in if sameObject (binderType binder) kind' && sameObject body body' then ty else quantifier binder {binderType = kind'} body'

-- | A quantified type whose body stays, with a new kind of its binder when
-- the kind changed.
rebuildQuantified :: (Binder -> Type -> Type) -> Type -> Binder -> Type -> Type -> Type
rebuildQuantified quantifier ty binder kind' body
  | sameObject (binderType binder) kind' = ty
  | otherwise = quantifier binder {binderType = kind'} body

-- | Substitute types at the same time.
substTypes :: Map Name Type -> Type -> Type
substTypes = go
  where
    go current ty
      | Map.null current = ty
      | otherwise =
          case ty of
            TyVar name -> Map.findWithDefault ty name current
            TyCon {} -> ty
            TyLit {} -> ty
            TyApp function argument ->
              let !function' = go current function
                  !argument' = go current argument
               in if sameObject function function' && sameObject argument argument' then ty else TyApp function' argument'
            TyFun r1 r2 argument result ->
              let !r1' = go current r1
                  !r2' = go current r2
                  !argument' = go current argument
                  !result' = go current result
               in if sameObject r1 r1' && sameObject r2 r2' && sameObject argument argument' && sameObject result result' then ty else TyFun r1' r2' argument' result'
            TyForAll binder body -> quantified TyForAll binder body
            TyExists binder body -> quantified TyExists binder body
            TyEq left right ->
              let !left' = go current left
                  !right' = go current right
               in if sameObject left left' && sameObject right right' then ty else TyEq left' right'
          where
            -- A forall type or an existential type. The first argument
            -- makes the type again.
            quantified quantifier binder body
              | binderName binder `elem` concatMap typeVariableNames (Map.elems bodySubstitutions) =
                  let usedNames = Map.keys current <> concatMap typeVariableNames (Map.elems current) <> typeVariableNames body
                      freshName = freshTypeVariableName (binderName binder) usedNames
                      freshBinder = binder {binderName = freshName, binderType = go current (binderType binder)}
                      freshBody = substType (binderName binder) (TyVar freshName) body
                   in quantifier freshBinder (go (Map.delete freshName bodySubstitutions) freshBody)
              | otherwise =
                  let !kind' = go current (binderType binder)
                      !body' = go bodySubstitutions body
                   in if sameObject (binderType binder) kind' && sameObject body body' then ty else quantifier binder {binderType = kind'} body'
              where
                bodySubstitutions = Map.delete (binderName binder) current

typeVariableNames :: Type -> [Name]
typeVariableNames ty =
  case ty of
    TyVar name -> [name]
    TyCon {} -> []
    TyLit {} -> []
    TyApp function argument -> typeVariableNames function <> typeVariableNames argument
    TyFun r1 r2 argument result -> concatMap typeVariableNames [r1, r2, argument, result]
    TyForAll binder body -> binderName binder : typeVariableNames (binderType binder) <> typeVariableNames body
    TyExists binder body -> binderName binder : typeVariableNames (binderType binder) <> typeVariableNames body
    TyEq left right -> typeVariableNames left <> typeVariableNames right

freshTypeVariableName :: Name -> [Name] -> Name
freshTypeVariableName name used =
  case nameOrigin name of
    OriginLocal (Unique initial) -> choose (initial + 1)
    OriginTop {} -> name
  where
    choose unique =
      let candidate = name {nameOrigin = OriginLocal (Unique unique)}
       in if candidate `elem` used then choose (unique + 1) else candidate

-- | The bodies of two quantified types with one name for the two binders,
-- and the binder with that name. The second body can name a free variable
-- that has the name of the first binder. Then the two binders get a new
-- name, thus that free variable does not become the bound variable.
sameBinderBodies :: Binder -> Type -> Binder -> Type -> (Binder, Type, Type)
sameBinderBodies binder1 body1 binder2 body2
  | name1 == name2 = (binder1, body1, body2)
  | typeUsesName name1 body2 =
      let fresh = freshTypeVariableName name1 (name2 : typeVariableNames body1 <> typeVariableNames body2)
       in (binder1 {binderName = fresh}, substType name1 (TyVar fresh) body1, substType name2 (TyVar fresh) body2)
  | otherwise = (binder1, body1, substType name2 (TyVar name1) body2)
  where
    name1 = binderName binder1
    name2 = binderName binder2

-- | Whether a type names a type variable, free or bound.
hasTypeVariable :: Type -> Bool
hasTypeVariable ty =
  case ty of
    TyVar {} -> True
    TyCon {} -> False
    TyLit {} -> False
    TyApp function argument -> hasTypeVariable function || hasTypeVariable argument
    TyFun r1 r2 argument result -> hasTypeVariable r1 || hasTypeVariable r2 || hasTypeVariable argument || hasTypeVariable result
    TyForAll {} -> True
    TyExists {} -> True
    TyEq left right -> hasTypeVariable left || hasTypeVariable right

typeUsesName :: Name -> Type -> Bool
typeUsesName target ty =
  case ty of
    TyVar name -> name == target
    TyCon {} -> False
    TyLit {} -> False
    TyApp function argument -> typeUsesName target function || typeUsesName target argument
    TyFun r1 r2 argument result -> any (typeUsesName target) [r1, r2, argument, result]
    TyForAll binder body -> quantified binder body
    TyExists binder body -> quantified binder body
    TyEq left right -> typeUsesName target left || typeUsesName target right
  where
    quantified binder body
      | binderName binder == target = typeUsesName target (binderType binder)
      | otherwise = typeUsesName target (binderType binder) || typeUsesName target body
