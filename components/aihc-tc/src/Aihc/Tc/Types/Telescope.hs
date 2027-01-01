{-# LANGUAGE PatternSynonyms #-}

-- | The dependent binders of a kind scheme, and the abstraction of a type
-- over variables.
module Aihc.Tc.Types.Telescope
  ( hasResultOnlyKindVariable,
    hasInvisibleKindVariable,
    visibleDependentPred,
    isVisibleDependentPred,
    visibleDependentBinders,
    nestedKindPred,
    nestedKindBinders,
    isKindSchemePred,
    typeAbstraction,
    splitKindArgument,
    typeAbstractionKind,
    isAbstractionKind,
    TelescopeParam (..),
    kindTelescope,
    telescopeArguments,
    visibleDependentSubst,
  )
where

import Aihc.Tc.Types.Core
  ( KindLookup,
    Pred (..),
    TcType (..),
    TyCon (..),
    TyLit (..),
    TyVarId (..),
    TypeScheme (..),
    Unique (..),
    sameTyVar,
    setTyVarKind,
    tvKind,
    tyConKey,
  )
import Aihc.Tc.Types.RuntimeRep (pattern KFun)
import Aihc.Tc.Types.Substitution (applySubst)
import Aihc.Tc.Types.Traversal (typeMentionsTyVar)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)

-- | Whether the visible arguments of a saturated application do not give
-- all kind arguments of a kind scheme: a variable of the scheme is in the
-- result kind only. Examples are @Any :: forall k. k@, @TypeError ::
-- forall b. ErrorMessage -> b@, and a data family @Tok :: Symbol -> k@. An
-- application of such a constructor must keep its kind arguments.
hasResultOnlyKindVariable :: TypeScheme -> Int -> Bool
hasResultOnlyKindVariable scheme@(ForAll variables _ kind) arity =
  any (\variable -> not (any (typeMentionsTyVar variable) formals)) (filter (`notElem` dependent) variables)
  where
    -- A visible argument gives a visible dependent binder.
    dependent = map snd (visibleDependentBinders scheme)
    formals = take arity (formalKinds kind)
    formalKinds (KFun formal result) = formal : formalKinds result
    formalKinds _ = []

-- | Whether a kind scheme quantifies a kind variable that is not a visible
-- dependent binder. A visible argument gives a visible dependent binder.
hasInvisibleKindVariable :: TypeScheme -> Bool
hasInvisibleKindVariable scheme@(ForAll variables _ _) =
  any (`notElem` map snd (visibleDependentBinders scheme)) variables

-- | The mark of a visible dependent binder in a kind scheme. The kind
-- @forall (a :: Type) -> TYPE (Rep a)@ has the scheme @forall (a :: Type).
-- Type -> TYPE (Rep a)@ and this mark for the argument position 0 and the
-- binder @a@. An application then gives the binder the visible argument of
-- that position, and not a type that the kinds of the arguments give.
--
-- The mark is a predicate of the scheme. A kind scheme has no other
-- predicate. Thus each operation that renames the binders of a scheme
-- keeps the mark correct, and an interface keeps it without a new field.
-- Read the marks only with 'visibleDependentBinders'.
visibleDependentPred :: Int -> TyVarId -> Pred
visibleDependentPred position binder =
  EqPred (TcTyVar binder) (TcTyLit (TyLitNat (fromIntegral position)))

-- | Whether a predicate of a kind scheme is a mark of
-- 'visibleDependentPred'.
isVisibleDependentPred :: Pred -> Bool
isVisibleDependentPred predicate =
  case predicate of
    EqPred (TcTyVar _) (TcTyLit (TyLitNat _)) -> True
    _ -> False

-- | The visible dependent binders of a kind scheme, each with the
-- position of the visible argument that gives it.
--
-- The result has the variables of the scheme, not the variables of the
-- marks. The kind of a variable in a mark can be older. In @data P k (a ::
-- k)@, the group infers the kind of @k@ after the mark exists. A search for
-- the variable of the mark in the scheme would then find nothing.
visibleDependentBinders :: TypeScheme -> [(Int, TyVarId)]
visibleDependentBinders (ForAll variables predicates _) =
  [ (fromIntegral position, fromMaybe binder (List.find ((== tvUnique binder) . tvUnique) variables))
  | EqPred (TcTyVar binder) (TcTyLit (TyLitNat position)) <- predicates
  ]

-- | The mark of a kind variable that a nested @forall@ of a kind binds. The
-- kind @forall ka. ka -> forall kb. kb -> Type@ has the scheme @forall ka
-- kb. ka -> kb -> Type@ and this mark for the position 1 and the variable
-- @kb@. The position is the number of the visible arguments before the
-- @forall@. The type constructor then takes the kind argument after these
-- visible arguments, and a partial application to them has the kind
-- @forall kb. kb -> Type@.
--
-- As the mark of 'visibleDependentPred', it is a predicate of the scheme.
-- The two sides are in the opposite order.
nestedKindPred :: Int -> TyVarId -> Pred
nestedKindPred position binder =
  EqPred (TcTyLit (TyLitNat (fromIntegral position))) (TcTyVar binder)

-- | The kind variables of a kind scheme that nested foralls bind, each
-- with its position. See 'nestedKindPred'.
nestedKindBinders :: TypeScheme -> [(Int, TyVarId)]
nestedKindBinders (ForAll _ predicates _) =
  [(fromIntegral position, binder) | EqPred (TcTyLit (TyLitNat position)) (TcTyVar binder) <- predicates]

-- | Whether a predicate of a kind scheme is a mark of
-- 'visibleDependentPred' or of 'nestedKindPred'.
isKindSchemePred :: Pred -> Bool
isKindSchemePred predicate =
  case predicate of
    EqPred (TcTyLit (TyLitNat _)) (TcTyVar _) -> True
    _ -> isVisibleDependentPred predicate

-- | Abstract a type over the last kind arguments that it takes. The result
-- has a @forall@ kind. For @HetEqual :: forall ka. ka -> forall kb. kb ->
-- Type@, the type @HetEqual \@ka a :: forall kb. kb -> Type@ is the
-- 'TcForAllTy' @forall kb. HetEqual \@ka \@kb a@. The body of such a
-- 'TcForAllTy' does not have a kind of values or constraints, thus it is
-- not a polytype (see 'typeAbstractionKind'). 'mkAppTy' applies it to a
-- kind argument.
--
-- A visible argument can come between two kind arguments. For @Push ::
-- (forall j k. j -> k -> Type) -> forall j. j -> forall k. k -> Type@, the
-- type @Push p :: forall j. j -> forall k. k -> Type@ is the abstraction
-- @forall j. forall (a :: j). forall k. Push \@j \@k p a@. The variable
-- @a@ stands for a visible argument, thus it gives an arrow in the kind.
--
-- There are no type-level functions. Thus the variables must be the last
-- arguments of the type, in order, and no other part of the type can name
-- them. A variable applied to its kind arguments, as @w \@k@, becomes @w@.
typeAbstraction :: KindLookup -> [TyVarId] -> TcType -> Maybe TcType
typeAbstraction lookupKind binders ty =
  case ty of
    TcTyConApp tyCon kindArguments arguments
      | Just ordered <- orderedArguments lookupKind tyCon kindArguments arguments,
        (first, final) <- splitAt (length ordered - length binders) (map (either snd id) ordered),
        length final == length binders,
        and (zipWith isBinder binders final),
        closed first ->
          Just (foldr TcForAllTy ty binders)
    _ -> stripApplications (reverse binders) ty
  where
    isBinder binder argument =
      case argument of
        TcTyVar variable -> sameTyVar variable binder
        _ -> False
    closed types = not (or [typeMentionsTyVar binder part | binder <- binders, part <- types])
    stripApplications remaining function =
      case (remaining, function) of
        ([], _) | closed [function] -> Just function
        (binder : rest, TcAppTy inner argument) | isBinder binder argument -> stripApplications rest inner
        _ -> Nothing

-- | Split the last argument from an application of a type constructor when
-- that argument is a kind argument. The type @HetEqual \@ka \@kb a@ gives
-- @kb@, and @HetEqual \@ka a@ as a type abstraction over the variable that
-- the caller gives.
--
-- A type abstraction already has its last arguments as binders. The split
-- gives the kind argument before them. With @T :: forall j k. j -> k ->
-- Type@, the type @forall k. T \@j \@k@ gives @j@ and an abstraction over
-- two variables. The argument before the binders can also be a visible
-- argument: the type @forall k. Push \@j \@k p a@ gives @a@. The kinds of
-- the binders then name the new variable in place of the kind argument.
splitKindArgument :: KindLookup -> TcType -> Maybe (TyVarId -> TcType, TcType)
splitKindArgument lookupKind = go []
  where
    go binders ty =
      case ty of
        TcForAllTy binder body -> go (binder : binders) body
        TcTyConApp tyCon kindArguments arguments
          | Just ordered <- orderedArguments lookupKind tyCon kindArguments arguments,
            (first@(_ : _), final) <- splitAt (length ordered - length binders) ordered,
            and (zipWith isBinder (reverse binders) (map (either snd id) final)) ->
              case last first of
                Left (index, kindArgument) ->
                  Just (\binder -> abstract tyCon (binder : reverse binders) (replaceAt index (TcTyVar binder) kindArguments) arguments, kindArgument)
                Right argument
                  | null binders -> Nothing
                  | otherwise ->
                      -- The visible arguments come in order, thus the count
                      -- of them gives the index of the last one.
                      let index = length [() | Right _ <- first] - 1
                       in Just (\binder -> abstract tyCon (binder : reverse binders) kindArguments (replaceAt index (TcTyVar binder) arguments), argument)
        _ -> Nothing
    replaceAt index new items = take index items <> [new] <> drop (index + 1) items
    -- The kind scheme gives the kind of each binder. A binder of a visible
    -- argument has the formal kind of its position.
    abstract tyCon binders kindArguments arguments =
      foldr TcForAllTy (applySubst renamed (TcTyConApp tyCon kindArguments arguments)) rekinded
      where
        (renamed, rekinded) = List.mapAccumL rekind Map.empty binders
        rekind known binder =
          let rekindedBinder = setTyVarKind (applySubst known (Map.findWithDefault (tvKind binder) (tvUnique binder) kinds)) binder
           in (Map.insert (tvUnique binder) (TcTyVar rekindedBinder) known, rekindedBinder)
        kinds =
          case lookupKind (tyConKey tyCon) of
            Just (ForAll variables _ body) ->
              let instantiate = applySubst (Map.fromList (zip (map tvUnique variables) kindArguments))
               in Map.fromList
                    ( [(tvUnique variable, instantiate (tvKind formal)) | (formal, TcTyVar variable) <- zip variables kindArguments]
                        <> [(tvUnique variable, instantiate formal) | (formal, TcTyVar variable) <- zip (formalKinds body) arguments]
                    )
            Nothing -> Map.empty
    formalKinds kind =
      case kind of
        TcFunTy formal result -> formal : formalKinds result
        _ -> []
    isBinder binder argument =
      case argument of
        TcTyVar variable -> sameTyVar variable binder
        _ -> False

-- | The arguments of an application of a type constructor in the order of
-- 'kindTelescope'. A 'Left' is a kind argument with its index. The result
-- is 'Nothing' when no nested @forall@ and no bare constructor can put a
-- kind argument at the end.
orderedArguments :: KindLookup -> TyCon -> [TcType] -> [TcType] -> Maybe [Either (Int, TcType) TcType]
orderedArguments lookupKind tyCon kindArguments arguments = do
  scheme@(ForAll variables _ _) <- if null kindArguments then Nothing else lookupKind (tyConKey tyCon)
  if length variables == length kindArguments && (null arguments || not (null (nestedKindBinders scheme)))
    then do
      let byVariable = Map.fromList (zip (map tvUnique variables) (zip [0 ..] kindArguments))
      sequence (telescopeArguments scheme (length arguments) (\variable -> Left <$> Map.lookup (tvUnique variable) byVariable) (map (Just . Right) arguments))
    else Nothing

-- | The kind of a 'TcForAllTy' with this binder, this body, and this kind
-- of the body. A polytype has the kind of its body. A type abstraction has
-- a @forall@ kind when the binder stands for a kind argument, and a
-- function kind when it stands for a visible argument. See
-- 'typeAbstraction'.
typeAbstractionKind :: TyVarId -> TcType -> TcType -> TcType
typeAbstractionKind binder body bodyKind
  | not isAbstraction = bodyKind
  | isVisible body && not (typeMentionsTyVar binder bodyKind) = TcFunTy (tvKind binder) bodyKind
  | otherwise = TcForAllTy binder bodyKind
  where
    isAbstraction =
      isAbstractionKind bodyKind || case bodyKind of
        TcTyVar variable -> sameTyVar variable binder
        _ -> False
    isVisible ty =
      case ty of
        TcForAllTy _ inner -> isVisible inner
        TcTyConApp _ _ arguments -> or [sameTyVar variable binder | TcTyVar variable <- arguments]
        _ -> False

-- | Whether a kind is the kind of a type that takes an argument. A
-- 'TcForAllTy' of such a kind is a type abstraction, not a polytype.
isAbstractionKind :: TcType -> Bool
isAbstractionKind kind =
  case kind of
    TcFunTy {} -> True
    TcForAllTy {} -> True
    _ -> False

-- | A parameter of a type constructor in System FC: a kind variable of the
-- kind scheme, or the visible argument at a position.
data TelescopeParam
  = TelescopeKind TyVarId
  | TelescopeVisible Int

-- | The parameters of a type constructor in the order of System FC. In
-- System FC, the parameters are one telescope: the kind of a parameter can
-- name only the parameters before it.
--
-- A kind variable comes directly after the last visible dependent binder
-- that its kind names. Thus @forall (n :: Name) -> forall (ks :: Params n).
-- Proxy ks -> Type@ gives @n@, then @ks@, then the visible argument at
-- position 1. A kind variable whose kind names no visible dependent binder
-- comes before all visible arguments. A nested @forall@ of the kind puts its
-- variables later (see 'nestedKindPred'). The list stops after the last kind
-- variable and the last visible dependent binder. The visible arguments
-- after the list follow in order.
kindTelescope :: TypeScheme -> [TelescopeParam]
kindTelescope scheme@(ForAll variables _ _) =
  map TelescopeKind (inSlot 0)
    <> concat [TelescopeVisible position : map TelescopeKind (inSlot (position + 1)) | position <- [0 .. visibleCount - 1]]
  where
    dependent = Map.fromList [(tvUnique binder, position) | (position, binder) <- visibleDependentBinders scheme]
    kindVariables = filter (\variable -> not (Map.member (tvUnique variable) dependent)) variables
    -- The slot of a kind variable is the number of visible arguments
    -- before it. The scheme gives each variable after the variables that
    -- its kind names.
    slots = foldl addSlot Map.empty kindVariables
    addSlot found variable =
      Map.insert
        (tvUnique variable)
        (maximum (Map.findWithDefault 0 (tvUnique variable) nested : [slotOf found other | other <- Map.elems dependentBinders <> kindVariables, tvUnique other /= tvUnique variable, typeMentionsTyVar other (tvKind variable)]))
        found
    nested = Map.fromList [(tvUnique binder, position) | (position, binder) <- nestedKindBinders scheme]
    dependentBinders = Map.fromList [(tvUnique binder, binder) | (_, binder) <- visibleDependentBinders scheme]
    slotOf found other =
      case Map.lookup (tvUnique other) dependent of
        Just position -> position + 1
        Nothing -> Map.findWithDefault 0 (tvUnique other) found
    visibleCount = maximum (0 : Map.elems slots <> [position + 1 | position <- Map.elems dependent])
    inSlot slot = [variable | variable <- kindVariables, Map.lookup (tvUnique variable) slots == Just slot]

-- | The arguments of an application of a type constructor, in the order of
-- 'kindTelescope'. The function gives the argument of a kind variable. The
-- list gives the visible arguments. The count tells how many first visible
-- positions the application covers. It is more than the number of visible
-- arguments when an argument comes separately, as in an application
-- coercion.
--
-- A visible dependent binder after the covered positions is a kind
-- argument, as the @s@ of a bare @Sigma :: forall s -> (s ~> Type) ->
-- Type@. The arguments stop at the first other position that the
-- application does not cover.
telescopeArguments :: TypeScheme -> Int -> (TyVarId -> a) -> [a] -> [a]
telescopeArguments scheme covered kindArgument visible =
  go (kindTelescope scheme)
  where
    dependent = Map.fromList (visibleDependentBinders scheme)
    given = length visible
    go params =
      case params of
        [] -> drop (length [() | TelescopeVisible _ <- kindTelescope scheme]) visible
        TelescopeKind variable : rest -> kindArgument variable : go rest
        TelescopeVisible position : rest
          | position < given -> (visible !! position) : go rest
          | position < covered -> []
          | Just binder <- Map.lookup position dependent -> kindArgument binder : go rest
          | otherwise -> []

-- | The binders that the visible argument of a position gives, each with
-- that argument.
visibleDependentSubst :: TypeScheme -> Int -> TcType -> Map Unique TcType
visibleDependentSubst scheme position argument =
  Map.fromList
    [ (tvUnique binder, argument)
    | (binderPosition, binder) <- visibleDependentBinders scheme,
      binderPosition == position
    ]
