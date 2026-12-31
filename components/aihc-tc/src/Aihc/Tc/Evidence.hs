-- | Evidence terms and coercions.
--
-- Evidence should be a first-class IR concept from day one.
-- Class constraints elaborate to dictionaries, equality constraints
-- elaborate to coercions.
module Aihc.Tc.Evidence
  ( -- * Evidence variables
    EvVar (..),

    -- * Evidence terms
    EvTerm (..),
    CallSite (..),
    TypeableTyCon (..),
    TypeableKind (..),

    -- * Coercions
    Coercion (..),
    tyConAppCongruence,
    applySubstCoercion,
    mkTrans,
    mkSym,
  )
where

import Aihc.Tc.Types
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

-- | An evidence variable, uniquely identified.
newtype EvVar = EvVar {evVarUnique :: Unique}
  deriving (Eq, Ord, Show, Read)

-- | Evidence terms.
--
-- Every wanted constraint gets an evidence variable; the solver fills it.
-- The evidence is then used during elaboration to produce dictionary-passing
-- and coercion-carrying core.
data EvTerm
  = -- | Reference to an evidence variable (given or previously solved).
    EvVarTerm !EvVar
  | -- | Given dictionary from a qualified type.
    EvGiven !Pred
  | -- | Dictionary construction: origin, dictionary name, type args, sub-evidence.
    EvDict !TcModuleIdentity !Text ![TcType] ![EvTerm]
  | -- | A checked representation constraint with an empty dictionary.
    EvCoercible !TyCon !TcType !TcType
  | -- | Checked dictionary adapter, method type, target class, and method equality.
    EvWithDict !TyCon ![TcType] !TcType !TyCon ![TcType] !Coercion
  | -- | A lifted equality dictionary with its checked coercion.
    EvEqualityDict !TyCon !TcType !TcType !Coercion
  | -- | Coercion evidence (for equality constraints).
    EvCoercion !Coercion
  | -- | Superclass selection from a dictionary. The source class origin,
    -- predicate, and complete field layout make the projection explicit.
    EvSuperClass !EvTerm !(Maybe TcModuleIdentity) !Pred ![TcType] !Int
  | -- | Cast evidence through a coercion.
    EvCast !EvTerm !Coercion
  | -- | Compiler-synthesized structural runtime type representation.
    EvTypeable !(Maybe TcModuleIdentity) !TcType !TypeableTyCon ![(TcType, EvTerm)] ![EvTerm]
  | -- | A runtime type literal representation from its checked singleton
    -- dictionary: the class origin, the literal type, the package and the
    -- module of the helper, the helper name, and the singleton evidence.
    -- The helper can be in a package other than the class.
    EvTypeableLiteral !(Maybe TcModuleIdentity) !TcType !(Maybe TcModuleIdentity) !Text !EvTerm
  | -- | The representation of an application @f x@ whose head is not a
    -- type constructor: the class origin, @f@, @x@, and the evidence for
    -- @Typeable f@ and @Typeable x@.
    EvTypeableApp !(Maybe TcModuleIdentity) !TcType !TcType !EvTerm !EvTerm
  | -- | Compiler-synthesized evidence that a type-level literal is known:
    -- the class origin, the literal type, and the literal itself. The
    -- dictionary carries the literal's value, so the solver supplies the
    -- value and the desugarer builds the dictionary around it.
    EvTypeLit !(Maybe TcModuleIdentity) !TcType !TyLit
  | -- | Type abstraction for quantified evidence.
    EvTypeLam !TyVarId !EvTerm
  | -- | Dictionary abstraction with its checked binder type.
    EvDictLam !Pred !TcType !EvTerm
  | -- | Type application for quantified evidence.
    EvTypeApp !EvTerm !TcType
  | -- | Dictionary application for quantified evidence.
    EvDictApp !EvTerm !EvTerm
  | -- | A call-stack entry for one occurrence of a function with a
    -- @HasCallStack@ constraint: the origin of the @CallStack@ type, the
    -- function name, the call site, and the parent call stack.
    EvCallStackPush !TcModuleIdentity !Text !CallSite !EvTerm
  | -- | The empty call stack, with the origin of the @CallStack@ type.
    EvCallStackEmpty !TcModuleIdentity
  | -- | The empty exception context, with the origin of the
    -- @ExceptionContext@ type.
    EvExceptionContextEmpty !TcModuleIdentity
  | -- | A recursive dictionary for a class predicate, with its type. The
    -- body builds the dictionary from an instance. An 'EvGiven' of the
    -- same predicate in the body names the dictionary itself.
    EvRecursive !Pred !TcType !EvTerm
  | -- | A group of recursive dictionaries and the evidence that uses them.
    -- Each binding has a class predicate, the dictionary type, and the
    -- dictionary. An 'EvGiven' of a binding predicate, in a binding or in
    -- the body, names the dictionary of that binding. The solver makes one
    -- binding for each wanted of a cycle, so that two uses of a wanted share
    -- one dictionary.
    EvRecursiveGroup ![(Pred, TcType, EvTerm)] !EvTerm
  | -- | The built-in dictionary of @HasField x r a@ for a record field: the
    -- class, the class arguments, the record type, the field type, the
    -- field label, and the module and the name of each data
    -- constructor that has the field. The dictionary selects the field.
    EvHasField !TyCon ![TcType] !TcType !TcType !Text ![(TcModuleIdentity, Text)]
  deriving (Eq, Ord, Show, Read)

-- | Checked constructor metadata for runtime reflection.
data TypeableTyCon = TypeableTyCon !TyCon !Int !TypeableKind
  deriving (Eq, Ord, Show, Read)

-- | Checked kind structure. Variables index the constructor kind arguments.
data TypeableKind
  = TypeableKindVar !Int
  | TypeableKindType !TcType
  | TypeableKindFun !TypeableKind !TypeableKind
  | TypeableKindCon !TypeableTyCon ![TypeableKind]
  | TypeableKindApp !TypeableKind !TypeableKind
  | TypeableKindLit !TyLit
  deriving (Eq, Ord, Show, Read)

-- | The source position of one call site.
data CallSite = CallSite
  { callSiteFile :: !Text,
    callSiteStartLine :: !Int,
    callSiteStartColumn :: !Int,
    callSiteEndLine :: !Int,
    callSiteEndColumn :: !Int
  }
  deriving (Eq, Ord, Show, Read)

-- | Coercions for type equality evidence.
--
-- The solver preserves nominal evidence through symmetry, transitivity,
-- and congruence. Argument projections retain their source proof.
data Coercion
  = -- | Coercion variable.
    CoVar !EvVar
  | -- | A nominal equality from the current evidence scope.
    GivenCo !Pred
  | -- | Reflexivity: @t ~ t@.
    Refl !TcType
  | -- | Symmetry: if @co : t1 ~ t2@ then @Sym co : t2 ~ t1@.
    Sym !Coercion
  | -- | Transitivity: @Trans co1 co2 : t1 ~ t3@.
    Trans !Coercion !Coercion
  | -- | Lift through a type constructor. The argument types are the left
    -- side, and they determine the implicit kind arguments. The first list
    -- has one proof for each visible argument. The second list has one
    -- proof for each variable of the kind scheme, in the order of the
    -- scheme. A visible dependent binder is such a variable too. An empty
    -- second list makes each kind argument reflexive.
    TyConAppCo !TyCon ![TcType] ![Coercion] ![Coercion]
  | -- | Congruence for a type application.
    AppCo !Coercion !Coercion
  | -- | Congruence for a function domain and range.
    FunCo !Coercion !Coercion
  | -- | Congruence under a type quantifier: if @co : t1 ~ t2@, then
    -- @ForAllCo a co : (forall a. t1) ~ (forall a. t2)@. The variable is in
    -- scope in the coercion.
    ForAllCo !TyVarId !Coercion
  | -- | Project a nominal argument. Zero selects the last argument.
    NthCo !Int !Coercion
  | -- | The function part of an application: if @co : f a ~ g b@, then
    -- @LeftCo co : f ~ g@.
    LeftCo !Coercion
  | -- | The argument part of an application: if @co : f a ~ g b@, then
    -- @RightCo co : a ~ b@.
    RightCo !Coercion
  | -- | The equality of the kinds of the two sides: if @co : (a :: j) ~ (b
    -- :: k)@, then @KindCo co : j ~ k@.
    KindCo !Coercion
  | -- | Equality evidence from a dictionary field.
    EvidenceCo !Pred !EvTerm
  | -- | Type family / newtype axiom instantiation (future).
    AxiomInstCo !TcAxiomKey ![TcType]
  deriving (Eq, Ord, Show, Read)

-- | The congruence of a type constructor application. When each part is
-- reflexive, the proof is one reflexive proof of the application. The
-- System FC form of a partial application, as @M1 (K1 a)@, is then one
-- reflexive proof and not one application proof for each part and each
-- kind argument.
tyConAppCongruence :: TyCon -> [TcType] -> [Coercion] -> [Coercion] -> Coercion
tyConAppCongruence tyCon arguments argumentProofs kindProofs =
  case (traverse reflexiveType argumentProofs, traverse reflexiveType kindProofs) of
    (Just _, Just [])
      -- A saturated application of a constructor that keeps its kind
      -- arguments must name them, thus only a bare form is built here.
      | not (tyConKeepsKindArguments tyCon) || length arguments < tyConArity tyCon -> Refl (TcTyConApp tyCon [] arguments)
    (Just _, Just kinds@(_ : _))
      | tyConKeepsKindArguments tyCon -> Refl (TcTyConApp tyCon kinds arguments)
    _ -> TyConAppCo tyCon arguments argumentProofs kindProofs
  where
    reflexiveType proof = case proof of
      Refl ty -> Just ty
      _ -> Nothing

-- | Apply a substitution for type variables to the types of a coercion. A
-- given in the coercion stays as it is, so the variables must not occur in
-- the givens.
applySubstCoercion :: Map Unique TcType -> Coercion -> Coercion
applySubstCoercion substitution coercion =
  case coercion of
    CoVar {} -> coercion
    GivenCo {} -> coercion
    EvidenceCo {} -> coercion
    Refl ty -> Refl (applySubst substitution ty)
    Sym proof -> Sym (go proof)
    Trans first second -> Trans (go first) (go second)
    TyConAppCo tyCon arguments proofs kindProofs -> TyConAppCo tyCon (map (applySubst substitution) arguments) (map go proofs) (map go kindProofs)
    AppCo function argument -> AppCo (go function) (go argument)
    FunCo domain range -> FunCo (go domain) (go range)
    ForAllCo variable body ->
      let scoped = Map.delete (tvUnique variable) substitution
       in ForAllCo (setTyVarKind (applySubst scoped (tvKind variable)) variable) (applySubstCoercion scoped body)
    NthCo index proof -> NthCo index (go proof)
    LeftCo proof -> LeftCo (go proof)
    RightCo proof -> RightCo (go proof)
    KindCo proof -> KindCo (go proof)
    AxiomInstCo axiom arguments -> AxiomInstCo axiom (map (applySubst substitution) arguments)
  where
    go = applySubstCoercion substitution

-- | Compose two coercions. A reflexive coercion adds no step.
mkTrans :: Coercion -> Coercion -> Coercion
mkTrans (Refl _) proof = proof
mkTrans proof (Refl _) = proof
mkTrans first second = Trans first second

-- | Reverse a coercion. The reverse of a reflexive coercion is the same
-- coercion.
mkSym :: Coercion -> Coercion
mkSym proof =
  case proof of
    Refl {} -> proof
    Sym inner -> inner
    _ -> Sym proof
