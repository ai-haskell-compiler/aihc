{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

-- | The kinds that the compiler knows, and the kind of a type.
module Aihc.Tc.Types.Kind
  ( TcKinds (..),
    isPlainKindTyCon,
    tyLitKind,
    tyLitKindTyCon,
    typeKind,
    constraintKind,
    runtimeRepKind,
    mkTYPEKind,
    liftedRep,
    intRep,
    wordRep,
    int8Rep,
    int16Rep,
    int32Rep,
    int64Rep,
    word8Rep,
    word16Rep,
    word32Rep,
    word64Rep,
    floatRep,
    doubleRep,
    addrRep,
    tupleRep,
    sumRep,
    familyEquationRightKindWith,
    typeKindInEnv,
    typeKindWith,
    argumentKindVariablesWith,
    runtimeRepOfTypeWith,
    isUnliftedTypeWith,
    TcTypeApplicationKinds (..),
    typeApplicationKindsWith,
  )
where

import Aihc.Tc.Types.Core (KindLookup, TcKindEnv, TcType (..), TyCon (..), TyLit (..), TyVarId (..), TypeScheme (..), Unique (..), tvKind, tyConKey)
import Aihc.Tc.Types.RuntimeRep (matchesLiftedRuntimeRep, pattern KTYPE, pattern KFun, runtimeRepFromKind)
import Aihc.Tc.Types.Substitution (applySubst, mkAppTy)
import Aihc.Tc.Types.Telescope (typeAbstractionKind, visibleDependentSubst)
import Aihc.Tc.Types.Traversal (tyVarUniquesOf)
import Control.Monad (foldM, zipWithM)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

-- | The kind vocabulary, resolved to the module that declares it.
--
-- The type checker knows the names GHC gives these constructors --
-- @TYPE@, @Constraint@, @BoxedRep@, @IntRep@ and the rest -- but not the
-- package or module that declares them, and it must not guess: a kind it
-- built and a kind it resolved from an interface have to be the same
-- type. 'Aihc.Tc.Wiring.mkTcKinds' builds this table from the compiler's
-- wiring, and every kind below is built from it.
data TcKinds = TcKinds
  { -- | A kind constructor of one name and arity, such as @TYPE@.
    kindsTyCon :: Text -> Int -> TyCon,
    -- | A promoted constructor of the kind vocabulary of one name and
    -- arity, such as @BoxedRep@, @Lifted@ or @IntRep@.
    kindsDataCon :: Text -> Int -> TyCon,
    -- | The nominal equality constraint @~@.
    kindsEqualityTyCon :: TyCon,
    -- | The class @IP@ of implicit parameters; see 'implicitParamClassPred'.
    kindsImplicitParamClass :: TyCon,
    -- | The constraint tuple of one arity; see 'constraintTypeToPreds'.
    kindsConstraintTupleTyCon :: Int -> TyCon,
    -- | The boxed tuple type of one arity, such as @Tuple2@ for @(a, b)@.
    kindsBoxedTupleTyCon :: Int -> TyCon,
    -- | The type constructor that 'TcArrowTy' denotes. Nothing inside the
    -- type checker needs it -- an arrow is recognised by its form -- but a
    -- partially applied arrow that leaves for the desugarer has to be
    -- named there like any other type constructor.
    kindsArrowTyCon :: TyCon,
    -- | The list type constructor, and the declaration that defines it.
    kindsListTyCon :: TyCon,
    kindsListDeclaration :: TyCon,
    -- | The promoted list constructors that a @TupleRep@ or @SumRep@ kind
    -- lists its fields with.
    kindsNilDataCon :: TyCon,
    kindsConsDataCon :: TyCon,
    -- | The kind of each sort of type-level literal: @Natural@, @Symbol@
    -- and @Char@.
    kindsNaturalTyCon :: TyCon,
    kindsSymbolTyCon :: TyCon,
    kindsCharTyCon :: TyCon,
    -- | The common kinds. Each is one object that all uses share. Thus a
    -- use allocates nothing, and a comparison of two uses compares two
    -- pointers. 'Aihc.Tc.Wiring.mkTcKinds' makes them from the names above.
    kindsLiftedRep :: TcType,
    kindsTypeKind :: TcType,
    kindsConstraintKind :: TcType,
    kindsRuntimeRepKind :: TcType,
    -- | The constructors that almost all kinds have. The wiring names data
    -- types, so none of them is a synonym. See 'isPlainKindTyCon'.
    kindsTYPETyCon :: TyCon,
    kindsConstraintTyCon :: TyCon,
    kindsRuntimeRepTyCon :: TyCon
  }

-- | Whether a constructor is one of the common kind constructors, which are
-- not synonyms and not families. A 'False' tells nothing. The test is
-- much cheaper than a lookup of the constructor.
isPlainKindTyCon :: TcKinds -> TyCon -> Bool
isPlainKindTyCon kinds tyCon =
  tyCon == kindsTYPETyCon kinds || tyCon == kindsRuntimeRepTyCon kinds || tyCon == kindsConstraintTyCon kinds || tyCon == kindsSymbolTyCon kinds

-- | The kind of a type-level literal, which its sort alone decides.
tyLitKind :: TcKinds -> TyLit -> TcType
tyLitKind kinds literal = TcTyCon (tyLitKindTyCon kinds literal) []

-- | The type constructor that is the kind of a type-level literal.
tyLitKindTyCon :: TcKinds -> TyLit -> TyCon
tyLitKindTyCon kinds literal =
  case literal of
    TyLitNat {} -> kindsNaturalTyCon kinds
    TyLitSymbol {} -> kindsSymbolTyCon kinds
    TyLitChar {} -> kindsCharTyCon kinds

-- | The tables are functions, so a table shows as its name alone, as
-- 'Aihc.Tc.Wiring.TcWiring' does.
instance Show TcKinds where
  show _ = "TcKinds"

-- | The kind of ordinary lifted types, @TYPE (BoxedRep Lifted)@.
typeKind :: TcKinds -> TcType
typeKind = kindsTypeKind

-- | The kind of constraints.
constraintKind :: TcKinds -> TcType
constraintKind = kindsConstraintKind

-- | The kind of runtime representations.
runtimeRepKind :: TcKinds -> TcType
runtimeRepKind = kindsRuntimeRepKind

-- | The kind of types of one runtime representation.
mkTYPEKind :: TcKinds -> TcType -> TcType
mkTYPEKind kinds representation =
  TcTyCon (kindsTyCon kinds "TYPE" 1) [representation]

nullaryRep :: TcKinds -> Text -> TcType
nullaryRep kinds name = TcTyCon (kindsDataCon kinds name 0) []

-- | The lifted runtime representation, @BoxedRep Lifted@.
liftedRep :: TcKinds -> TcType
liftedRep = kindsLiftedRep

intRep, int8Rep, int16Rep, int32Rep, int64Rep :: TcKinds -> TcType
intRep kinds = nullaryRep kinds "IntRep"
wordRep, word8Rep, word16Rep, word32Rep, word64Rep, floatRep, doubleRep, addrRep :: TcKinds -> TcType
wordRep kinds = nullaryRep kinds "WordRep"

int8Rep kinds = nullaryRep kinds "Int8Rep"
int16Rep kinds = nullaryRep kinds "Int16Rep"
int32Rep kinds = nullaryRep kinds "Int32Rep"
int64Rep kinds = nullaryRep kinds "Int64Rep"

word8Rep kinds = nullaryRep kinds "Word8Rep"

word16Rep kinds = nullaryRep kinds "Word16Rep"

word32Rep kinds = nullaryRep kinds "Word32Rep"

word64Rep kinds = nullaryRep kinds "Word64Rep"

floatRep kinds = nullaryRep kinds "FloatRep"

doubleRep kinds = nullaryRep kinds "DoubleRep"

addrRep kinds = nullaryRep kinds "AddrRep"

-- | The runtime representation of an unboxed tuple of these fields.
tupleRep :: TcKinds -> [TcType] -> TcType
tupleRep kinds fields =
  TcTyCon (kindsDataCon kinds "TupleRep" 1) [dataConstructorList kinds fields]

-- | The runtime representation of an unboxed sum of these fields.
sumRep :: TcKinds -> [TcType] -> TcType
sumRep kinds fields =
  TcTyCon (kindsDataCon kinds "SumRep" 1) [dataConstructorList kinds fields]

dataConstructorList :: TcKinds -> [TcType] -> TcType
dataConstructorList kinds = foldr cons nil
  where
    nil = TcTyCon (kindsNilDataCon kinds) []
    cons field rest = TcTyCon (kindsConsDataCon kinds) [field, rest]

-- | The kind of the right-hand side of a type family equation, when the
-- variables of the equation alone give that kind. Then the right-hand side
-- also gives the result kind of the left-hand side. For example, in
-- @Fst (x, y) = x@ of @Fst :: forall k k'. k -> k'@, the kind of @x@
-- gives @k'@ the value 'Type'. The type checker and the desugarer both use
-- this function, so they agree on the kind arguments of the left-hand side.
familyEquationRightKindWith :: TcKinds -> KindLookup -> [TyVarId] -> TcType -> Maybe TcType
familyEquationRightKindWith kinds lookupKind variables right =
  case typeKindWith kinds lookupKind right of
    Right kind | closed kind -> Just kind
    _ -> Nothing
  where
    bound = map tvUnique variables
    closed ty =
      case ty of
        TcTyVar tyVar -> tvUnique tyVar `elem` bound
        TcMetaTv {} -> False
        TcArrowTy -> True
        TcTyLit {} -> True
        TcKindedTyCon _ kindArguments -> all closed kindArguments
        TcTyConApp _ kindArguments arguments -> all closed kindArguments && all closed arguments
        TcFunTy argument result -> closed argument && closed result
        TcAppTy function argument -> closed function && closed argument
        TcForAllTy {} -> False
        TcQualTy {} -> False

-- | Get a type kind from the complete type-constructor identity table.
typeKindInEnv :: TcKinds -> TcKindEnv -> TcType -> Either String TcType
typeKindInEnv kinds kindEnv = typeKindWith kinds (`Map.lookup` kindEnv)

-- | 'typeKindInEnv' with a function that gives the kind scheme of a type
-- constructor.
typeKindWith :: TcKinds -> KindLookup -> TcType -> Either String TcType
typeKindWith kinds lookupKind = go
  where
    go rawType =
      case rawType of
        TcTyVar tyVar -> Right (tvKind tyVar)
        TcMetaTv {} -> Left "type still has a meta variable"
        -- The kind arguments give the kind of the constructor, and the
        -- visible arguments apply it.
        TcTyConApp tyCon kindArguments@(_ : _) arguments
          | Just (ForAll quantified _ body) <- lookupKind (tyConKey tyCon),
            length quantified == length kindArguments ->
              foldM applyKind (applySubst (Map.fromList (zip (map tvUnique quantified) kindArguments)) body) arguments
        TcTyCon tyCon arguments -> do
          scheme <-
            maybe
              (Left ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon)))
              Right
              (lookupKind (tyConKey tyCon))
          applyArguments scheme arguments
        TcKindedTyCon tyCon kindArguments -> do
          scheme <-
            maybe
              (Left ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon)))
              Right
              (lookupKind (tyConKey tyCon))
          let ForAll quantified _ body = scheme
          Right (applySubst (Map.fromList (zip (map tvUnique quantified) kindArguments)) body)
        TcArrowTy -> Right (KFun (typeKind kinds) (KFun (typeKind kinds) (typeKind kinds)))
        TcFunTy {} -> Right (typeKind kinds)
        TcForAllTy binder body -> do
          bodyKind <- go body
          Right (typeAbstractionKind binder body bodyKind)
        -- Dictionary arguments make a qualified type a lifted function.
        TcQualTy (_ : _) _ -> Right (typeKind kinds)
        TcQualTy [] body -> go body
        TcAppTy function argument -> do
          functionKind <- go function
          applyKind functionKind argument
        TcTyLit literal -> Right (tyLitKind kinds literal)

    applyArguments scheme@(ForAll quantified _ body) = applyMany scheme 0 (map tvUnique quantified) body

    -- An argument can leave a kind variable of its own constructor
    -- undetermined, as the @a@ of @'Right x :: Either a k@. A later
    -- argument can then determine it, so the variables of each argument
    -- stay open for the arguments after it.
    --
    -- A visible dependent binder takes the argument itself.
    applyMany _ _ _ kind [] = Right kind
    applyMany scheme position quantified kind (argument : rest) = do
      kind' <- applyKindWith quantified kind argument
      let dependent = visibleDependentSubst scheme (position :: Int) argument
      applyMany scheme (position + 1) (quantified <> argumentKindVariablesWith lookupKind argument) (applySubst dependent kind') rest

    applyKind = applyKindWith []

    -- When no variable of the formal kind is open, the kind of the
    -- argument binds nothing, and the argument of a checked type has the
    -- formal kind. Thus the walk of the argument is not necessary. The
    -- walk would find the kind of each argument of the argument, and a
    -- large type, as the representation of a large sum, would then cost a
    -- walk of the whole type at each node.
    applyKindWith quantified (TcFunTy formal result) _
      | not (any (`elem` quantified) (tyVarUniquesOf formal)) = Right result
    applyKindWith quantified (TcFunTy formal result) argument = do
      actual <- go argument
      substitution <- matchKinds quantified (argumentKindVariablesWith lookupKind argument) formal actual
      Right (applySubst substitution result)
    -- The argument of a @forall@ kind is a kind argument.
    applyKindWith _ (TcForAllTy binder kind) argument = Right (applySubst (Map.singleton (tvUnique binder) argument) kind)
    applyKindWith _ kind _ = Left ("type application uses a non-function kind: " <> show kind)

    matchKinds quantified argumentQuantified formal actual =
      case (formal, actual) of
        -- A variable also binds the variables of its kind, from the kind
        -- of the actual type: the @s@ of @(:&:) :: forall s t (fst :: s).
        -- Sing fst -> ...@ is only in the kind of @fst@.
        (TcTyVar tyVar, _)
          | tvUnique tyVar `elem` quantified ->
              Right . Map.insert (tvUnique tyVar) actual $
                case go actual of
                  Right actualKind
                    | Right found <- matchKinds (filter (/= tvUnique tyVar) quantified) argumentQuantified (tvKind tyVar) actualKind -> found
                  _ -> Map.empty
        (_, TcTyVar tyVar)
          | tvUnique tyVar `elem` argumentQuantified -> Right Map.empty
        (KTYPE formalRep, KTYPE actualRep) -> recur formalRep actualRep
        (TcFunTy left right, TcFunTy left' right') ->
          Map.union <$> recur left left' <*> recur right right'
        -- Two applied kind variables match part by part: the formal kind
        -- @f a c@ of @First@ and the kind @k2 k0 k3@ of an argument.
        (TcAppTy function argument, TcAppTy function' argument') ->
          Map.union <$> recur function function' <*> recur argument argument'
        (TcTyCon left leftArguments, TcTyCon right rightArguments)
          | left == right,
            length leftArguments == length rightArguments ->
              Map.unions <$> zipWithM recur leftArguments rightArguments
        -- A kind variable of a higher kind applied to an argument, as the
        -- @f a@ of @Map :: (a -> Exp b) -> f a -> Exp (f b)@, matches a
        -- saturated constructor application, as @[Type]@: the head takes
        -- all arguments but the last one.
        (TcAppTy function argument, TcTyConApp right rightKinds rightArguments@(_ : _)) ->
          Map.union <$> recur function (TcTyConApp right rightKinds (init rightArguments)) <*> recur argument (last rightArguments)
        _
          | formal == actual -> Right Map.empty
          | otherwise -> Left ("kind mismatch: expected " <> show formal <> ", got " <> show actual)
      where
        recur = matchKinds quantified argumentQuantified

-- | The quantified kind variables of the constructors in a type. When the
-- arguments of a constructor do not determine one of them, the kind of the
-- type can contain the variable itself: the kind of @'( '[ 'Unit ], '[] )@
-- contains the variable of @'[]@.
argumentKindVariablesWith :: KindLookup -> TcType -> [Unique]
argumentKindVariablesWith lookupKind argument =
  case argument of
    TcTyCon tyCon arguments ->
      schemeVariables tyCon <> concatMap (argumentKindVariablesWith lookupKind) arguments
    TcAppTy function functionArgument ->
      argumentKindVariablesWith lookupKind function <> argumentKindVariablesWith lookupKind functionArgument
    _ -> []
  where
    schemeVariables tyCon =
      case lookupKind (tyConKey tyCon) of
        Just (ForAll variables _ _) -> map tvUnique variables
        Nothing -> []

runtimeRepOfTypeWith :: TcKinds -> KindLookup -> TcType -> Either String TcType
runtimeRepOfTypeWith kinds lookupKind ty = typeKindWith kinds lookupKind ty >>= runtimeRepFromKind

isUnliftedTypeWith :: TcKinds -> KindLookup -> TcType -> Bool
isUnliftedTypeWith kinds lookupKind ty =
  case runtimeRepOfTypeWith kinds lookupKind ty of
    Right representation -> not (matchesLiftedRuntimeRep representation)
    Left _ -> False

-- | Kind arguments for a checked type constructor application.
data TcTypeApplicationKinds = TcTypeApplicationKinds
  { tcInvisibleKindSubstitution :: Map Unique TcType,
    tcVisibleArgumentKinds :: [TcType],
    -- | Why an argument contributed nothing to the substitution. An
    -- argument whose kind cannot be worked out is skipped rather than
    -- rejected, because the kinds of the other arguments often bind
    -- every variable on their own. When they do not, the caller reports
    -- a kind variable it cannot infer, and these are the reasons it
    -- could not: without them the report names a variable but not the
    -- argument that failed to bind it.
    tcSkippedArguments :: [String]
  }
  deriving (Eq, Show, Read)

typeApplicationKindsWith :: TcKinds -> KindLookup -> TyCon -> [TcType] -> Maybe TcType -> Either String TcTypeApplicationKinds
typeApplicationKindsWith kinds lookupKind tyCon arguments expectedKind = do
  scheme <- maybe (Left ("missing kind scheme for type constructor: " <> T.unpack (tyConName tyCon))) Right (lookupKind (tyConKey tyCon))
  let ForAll quantified _ resultKind = scheme
  let quantifiedUniques = map tvUnique quantified
      (argumentSubstitution, remainingKind, skipped, leftover, open) = go scheme quantifiedUniques [] 0 Map.empty resultKind arguments
      -- A kind variable in the place of an arrow, as in @Any :: forall k.
      -- k@, stands for the arrow from the kinds of the arguments that are
      -- left over to the kind of the whole application. The expected kind
      -- can also determine a kind that an argument left open: the @'[]@ in
      -- @'( '[ 'Unit ], '[] ) :: ([Unit], [k])@.
      resultSubstitution =
        case (expectedKind, mapM (typeKindWith kinds lookupKind) leftover) of
          (Just expected, Right leftoverKinds) -> matchKind (quantifiedUniques <> open) remainingKind (foldr KFun expected leftoverKinds)
          _ -> Map.empty
      substitution = Map.map (applySubst resultSubstitution) argumentSubstitution <> resultSubstitution
  pure (TcTypeApplicationKinds substitution (argumentKinds (applySubst substitution resultKind)) skipped)
  where
    argumentKinds (KFun argument result) = argument : argumentKinds result
    argumentKinds _ = []
    -- An earlier argument can leave a kind variable of its own constructor
    -- undetermined (see 'argumentKindVariablesWith'). A later argument can
    -- determine it, and the substitution then uses what it determines.
    --
    -- A visible dependent binder takes the argument itself, also when the
    -- kind of the argument is not known.
    go scheme quantifiedUniques open position substitution (KFun formal result) (argument : rest) =
      let dependent = visibleDependentSubst scheme position argument
          formal' = applySubst substitution formal
          -- No variable of the formal kind is open: the kind of the
          -- argument binds nothing, and its walk is not necessary. See
          -- 'typeKindWith'.
          closedFormal = not (any (`elem` (quantifiedUniques <> open)) (tyVarUniquesOf formal'))
          dependentSubstitution = Map.map (applySubst dependent) substitution <> dependent
       in if closedFormal
            then go scheme quantifiedUniques (open <> argumentKindVariablesWith lookupKind argument) (position + 1) dependentSubstitution (applySubst dependent result) rest
            else case typeKindWith kinds lookupKind argument of
              Right argumentKind ->
                let found = dependent <> matchKind (quantifiedUniques <> open) formal' argumentKind
                    substitution' = Map.map (applySubst found) substitution <> found
                 in go scheme quantifiedUniques (open <> argumentKindVariablesWith lookupKind argument) (position + 1) substitution' (applySubst found result) rest
              Left reason ->
                let (substitution', kind, skipped, leftover, open') = go scheme quantifiedUniques open (position + 1) dependentSubstitution (applySubst dependent result) rest
                 in (substitution', kind, skippedArgument position reason : skipped, leftover, open')
    go _ _ open _ substitution kind leftover = (substitution, applySubst substitution kind, [], leftover, open)

    -- The caller prints the arguments themselves, so name the one that
    -- failed by position rather than repeating it.
    skippedArgument position reason =
      "argument " <> show (position + 1 :: Int) <> " has no usable kind: " <> reason

    -- A variable binds the actual type, and its kind binds the kind of the
    -- actual type: the @k@ of @SWrappedSing :: forall k (a :: k).
    -- WrappedSing a -> Type@ is only in the kind of @a@.
    matchKind quantifiedUniques (TcTyVar tyVar) actual
      | tvUnique tyVar `elem` quantifiedUniques =
          Map.insert (tvUnique tyVar) actual $
            case typeKindWith kinds lookupKind actual of
              Right actualKind -> matchKind (filter (/= tvUnique tyVar) quantifiedUniques) (tvKind tyVar) actualKind
              Left _ -> Map.empty
    matchKind quantifiedUniques (KTYPE (TcTyVar tyVar)) (KTYPE runtimeRep)
      | tvUnique tyVar `elem` quantifiedUniques = Map.singleton (tvUnique tyVar) runtimeRep
    matchKind quantifiedUniques (KFun left right) (KFun left' right') =
      matchKind quantifiedUniques left left' <> matchKind quantifiedUniques right right'
    -- Two applied kind variables match part by part: the formal kind @f b
    -- c@ of a family result and the kind @k2 k1 k3@ of an equation.
    matchKind quantifiedUniques (TcAppTy function argument) (TcAppTy function' argument') =
      matchKind quantifiedUniques function function' <> matchKind quantifiedUniques argument argument'
    matchKind quantifiedUniques (TcTyCon left formalArguments) (TcTyCon right actualArguments)
      | left == right,
        length formalArguments == length actualArguments =
          Map.unions (zipWith (matchKind quantifiedUniques) formalArguments actualArguments)
    -- See 'typeKindInEnv': @f a@ matches @[Type]@ with @f := []@ and @a := Type@.
    matchKind quantifiedUniques (TcAppTy function argument) (TcTyConApp right actualKinds actualArguments@(_ : _)) =
      matchKind quantifiedUniques function (TcTyConApp right actualKinds (init actualArguments))
        <> matchKind quantifiedUniques argument (last actualArguments)
    -- An actual kind can have the application form of a constructor
    -- application. In @data L (f :: Type -> Type) (x :: f b)@ at @f := Any@,
    -- the formal kind is @Any b@. The kind of the argument for @x@ is the
    -- application of @Any@ to @Type@, and it gives @b@ its value.
    matchKind quantifiedUniques formal@TcTyConApp {} (TcAppTy function argument)
      | actual@TcTyConApp {} <- mkAppTy function argument = matchKind quantifiedUniques formal actual
    matchKind _ _ _ = Map.empty
