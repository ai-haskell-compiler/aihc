{-# LANGUAGE OverloadedStrings #-}

-- | The types and the constructors that the compiler knows.
module Aihc.Tc.Monad.Wired
  ( wiredTupleTyCon,
    wiredTupleDataCon,
    wiredBuiltinDataCon,
    wiredDeclarationIdentity,
    wiredTyConIdentity,
    wiredTyCon,
    arrowType,
    lookupWiredTerm,
    boolType,
    charType,
    stringType,
    unitType,
    listTyConType,
    listTyConOfWiring,
    implicitParamType,
    mkWiredTyCon,
    registeredWiredTyCon,
    undeterminedTypeOfKind,
    anyTyConOfWiring,
  )
where

import Aihc.Tc.Env (TyConFlavor (..), TyConInfo (..))
import Aihc.Tc.Monad.Declaration (lookupTyConByIdentity)
import Aihc.Tc.Monad.Meta (freshSkolemTvOfKind)
import Aihc.Tc.Monad.State (TcBinder (..), TcDeclarations (..), TcM (..), abortTc, getKinds, getWiring, modifyDeclarations)
import Aihc.Tc.Monad.Term (lookupTermKey)
import Aihc.Tc.Syntax (TupleFlavor (..))
import Aihc.Tc.Types
import Aihc.Tc.Wiring (BuiltinDataCon, TcWiring (..), builtinDataCon, tupleDataCon, tupleTyCon)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | The tuple type constructor that one syntactic form denotes.
wiredTupleTyCon :: TupleFlavor -> Int -> TcM TyCon
wiredTupleTyCon flavor arity = do
  wiring <- getWiring
  pure (tupleTyCon wiring flavor arity)

-- | The tuple data constructor that one syntactic form denotes.
wiredTupleDataCon :: TupleFlavor -> Int -> TcM TyCon
wiredTupleDataCon flavor arity = do
  wiring <- getWiring
  pure (tupleDataCon wiring flavor arity)

-- | The data constructor that one built-in syntactic form denotes.
wiredBuiltinDataCon :: BuiltinDataCon -> TcM TyCon
wiredBuiltinDataCon builtin = do
  wiring <- getWiring
  pure (builtinDataCon wiring builtin)

-- | The identity a source declaration gets. The declaration of the list
-- type, which the wiring names, denotes the list type constructor rather
-- than the name its head spells; any other declaration is its own identity.
wiredDeclarationIdentity :: TyCon -> TcM TyCon
wiredDeclarationIdentity declared = do
  wiring <- getWiring
  pure $
    if tyConKey declared == tyConKey (tcWiringListDeclaration wiring)
      then tcWiringListTyCon wiring
      else declared

-- | The identity that one wiring entry names, without registering a kind.
wiredTyConIdentity :: (TcWiring -> TyCon) -> TcM TyCon
wiredTyConIdentity select = select <$> getWiring

-- | The type constructor that one wiring entry names, with its kind
-- registered on first use. The wiring gives the whole identity, so a
-- declaration of that identity is found by key; a declaration of the same
-- bare name elsewhere is not this constructor and does not take its place.
wiredTyCon :: (TcWiring -> TyCon) -> TcType -> TcM TyCon
wiredTyCon select kind = do
  wired <- wiredTyConIdentity select
  mkWiredTyCon wired kind

-- | The function arrow as a type, and the declaration that goes with it.
--
-- 'TcArrowTy' is a form rather than a type constructor, so the type
-- checker recognises an arrow without consulting the wiring. The
-- desugarer does not: a partially applied arrow reaches it as an ordinary
-- type constructor and the name has to be bound there. Every place that
-- builds an arrow goes through here, so the constructor is declared in
-- the interface of exactly the modules that can mention it.
arrowType :: TcM TcType
arrowType = do
  kinds <- getKinds
  let kind = KFun (typeKind kinds) (KFun (typeKind kinds) (typeKind kinds))
  _ <- wiredTyCon tcWiringArrowTyCon kind
  pure TcArrowTy

-- | The binder of a term that a wiring entry names. The wiring gives the
-- whole identity, so the term is found by key and never by scope.
lookupWiredTerm :: TyCon -> TcM (Maybe TcBinder)
lookupWiredTerm wired = lookupTermKey (tyConTermKey wired)

-- | The @Bool@ type that a guard and an @if@ condition have.
boolType :: TcM TcType
boolType = do
  kinds <- getKinds
  tyCon <- wiredTyCon tcWiringBoolTyCon (typeKind kinds)
  pure (TcTyCon tyCon [])

-- | The @Char@ type that a character literal has.
charType :: TcM TcType
charType = do
  kinds <- getKinds
  tyCon <- wiredTyCon tcWiringCharTyCon (typeKind kinds)
  pure (TcTyCon tyCon [])

-- | The @[Char]@ type that a string literal has without OverloadedStrings.
stringType :: TcM TcType
stringType = do
  listTyCon <- listTyConOfWiring
  elementType <- charType
  pure (TcTyCon listTyCon [elementType])

-- | The unit type @()@.
unitType :: TcM TcType
unitType = do
  kinds <- getKinds
  unitTyCon <- flip mkWiredTyCon (typeKind kinds) =<< wiredTupleTyCon Boxed 0
  pure (TcTyCon unitTyCon [])

-- | The list type constructor @[]@ with no argument.
listTyConType :: TcM TcType
listTyConType = do
  listTyCon <- listTyConOfWiring
  pure (TcTyCon listTyCon [])

-- | The list type constructor, for a list literal or a comprehension.
listTyConOfWiring :: TcM TyCon
listTyConOfWiring = do
  kinds <- getKinds
  wiredTyCon tcWiringListTyCon (KFun (typeKind kinds) (typeKind kinds))

-- | The constraint type for one implicit parameter, such as @?x :: Int@.
--
-- This type is @IP "x" Int@, as in GHC. The name keeps its @?@ prefix.
implicitParamType :: Text -> TcType -> TcM TcType
implicitParamType name payload = do
  wiring <- getWiring
  kinds <- getKinds
  let symbolKind = TcTyCon (kindsSymbolTyCon kinds) []
  tyCon <- mkWiredTyCon (tcWiringImplicitParamClass wiring) (KFun symbolKind (KFun (typeKind kinds) (constraintKind kinds)))
  pure (TcTyCon tyCon [TcTyLit (TyLitSymbol (fromMaybe name (T.stripPrefix "?" name))), payload])

-- | Register the kind of a type constructor whose identity is already
-- known, such as one that comes from the wiring tables. An identity that
-- already has a kind keeps it.
mkWiredTyCon :: TyCon -> TcType -> TcM TyCon
mkWiredTyCon tyCon kind = do
  maybeInfo <- lookupTyConByIdentity tyCon
  case maybeInfo of
    Just info -> pure (tciTyCon info)
    Nothing -> do
      let info = TyConInfo (tyConName tyCon) (tyConArity tyCon) tyCon (Scheme [] [] [] kind) DataTyCon Nothing Nothing
      modifyDeclarations $ \state -> state {tcsGlobalTyCons = Map.insert (tyConKey tyCon) info (tcsGlobalTyCons state)}
      pure tyCon

-- | A wired type constructor whose kind is already registered. A missing
-- registration is an internal error, so no stand-in kind hides it.
registeredWiredTyCon :: TyCon -> TcM TyCon
registeredWiredTyCon tyCon = do
  maybeInfo <- lookupTyConByIdentity tyCon
  case maybeInfo of
    Just info -> pure (tciTyCon info)
    Nothing -> abortTc ("The wired type constructor has no registered kind: " <> show (tyConName tyCon))

-- | The type that a type variable gets when nothing determines it, at the
-- kind of that variable.
--
-- A variable of kind @Type@ becomes the unit type. GHC uses @Any@ there
-- too, but the unit type is a data type with a known representation, so
-- the later stages need no special case for it. A representation becomes
-- the lifted one, and a levity becomes @Lifted@, as GHC defaults them. A
-- variable of each other kind, such as the @v :: Type -> Type@ that a
-- phantom parameter leaves open, becomes @Any@ at that kind. The checked
-- type retains its implicit kind argument.
undeterminedTypeOfKind :: TcType -> TcM TcType
undeterminedTypeOfKind kind = do
  kinds <- getKinds
  case kind of
    KType -> unitType
    KRuntimeRep -> pure (liftedRep kinds)
    KLevity -> pure (TcTyCon (kindsDataCon kinds "Lifted" 0) [])
    _ -> do
      anyTyCon <- anyTyConOfWiring
      -- No visible argument gives the kind of @Any@, thus the application
      -- keeps it, also when it gets arguments.
      pure (TcTyConApp (setTyConKeepsKindArguments True anyTyCon) [kind] [])

-- | Register the kind of the type family @Any :: forall k. k@ on first use.
anyTyConOfWiring :: TcM TyCon
anyTyConOfWiring = do
  wired <- wiredTyConIdentity tcWiringAnyTyCon
  maybeInfo <- lookupTyConByIdentity wired
  case maybeInfo of
    Just info -> pure (tciTyCon info)
    Nothing -> do
      kinds <- getKinds
      kindVar <- freshSkolemTvOfKind "k" (typeKind kinds)
      let scheme = Scheme [] [kindVar] [] (TcTyVar kindVar)
          info = TyConInfo (tyConName wired) (tyConArity wired) wired scheme TypeFamilyTyCon Nothing Nothing
      modifyDeclarations $ \state -> state {tcsGlobalTyCons = Map.insert (tyConKey wired) info (tcsGlobalTyCons state)}
      pure wired
