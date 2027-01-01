{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnboxedTuples #-}

module Aihc.Resolve.Monad
  ( ResolveM,
    direct,
    pairOf,
    runResolveM,
    runResolveMWithWarnings,
    warnShadowing,
    recordLocalGroup,
    resolution,
    withResolution,
    resolveFailure,
    ModuleInfo (..),
    currentModuleInfo,
    currentModuleScope,
    currentScope,
    lookupCurrentTerm,
    lookupCurrentType,
    currentSpan,
    withScope,
    withModuleScope,
    extendBinders,
    extendScope,
    withAmbientSpan,
    withEffectiveSpan,
    withPushedSpan,
    freshLocal,
    withResetLocalSupply,
    withHeadTypeVariables,
    isHeadTypeVariable,
    inExpressionQuote,
    withExpressionQuote,
    QuoteExpansion,
    expandQuote,
    withStaticOperand,
    isStaticOuterLocal,
    localUsesRestricted,
    withOpenGroupLocals,
    StaticLocalUse (..),
    staticLocalUse,
    closeGroupLocals,
    closedLocals,
    withProcCommand,
    withArrowTail,
    isCommandLocal,
  )
where

import Aihc.Parser.Syntax
  ( Expr,
    Extension (NamedFieldPuns, RecordWildCards),
    SourceSpan,
    noSourceSpan,
  )
import Aihc.Resolve.Scope
import Aihc.Resolve.Span
import Aihc.Resolve.Syntax qualified as R
import Aihc.Resolve.Types
import Control.Applicative ((<|>))
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

data ResolveEnv = ResolveEnv
  { -- | The local binders. They shadow the names of 'envOuterScope'. Thus,
    -- most local binders need no union with the large scope of the module.
    envBinders :: !Binders,
    envOuterScope :: !Scope,
    -- | The scope of the module, without local binders. A record update
    -- label names a field, and a local binder cannot be a field.
    envModuleScope :: !Scope,
    envModuleInfo :: !ModuleInfo,
    -- | The type variables of the head of the class or the instance that
    -- the resolver is in. A term can name such a variable as a required
    -- type argument.
    envHeadTypeVariables :: !(Set.Set Text),
    -- | Whether the resolver is in the body of an expression quote, and not
    -- in a splice in that body.
    envInExpressionQuote :: !Bool,
    -- | The local binders in scope at the innermost @static@ form. The
    -- operand of a @static@ form must be closed, thus it cannot use them.
    envStaticOuterLocals :: !(Set.Set LocalId),
    -- | The binders of the @let@ and @where@ groups that the resolver is
    -- in. The resolver does not know if such a binder is closed until the
    -- end of its group.
    envOpenGroupLocals :: !(Set.Set LocalId),
    -- | The scope at the start of the innermost @proc@ expression.
    envProcScope :: !(Maybe Scope),
    -- | One pair for each arrow that the resolver is in: the scope at the
    -- start of its @proc@ expression and the scope at the arrow. The arrow
    -- cannot use a local binder that only the second scope has.
    envArrowTails :: ![(Scope, Scope)],
    -- | The change of a quote that 'expandQuote' applies. In a quote and
    -- in the new expression, there is no change.
    envQuoteExpansion :: !(Maybe QuoteExpansion)
  }

data ModuleInfo = ModuleInfo
  { moduleInfoExtensions :: ![Extension],
    -- | Whether some extensions are on. The resolver asks for them at
    -- each expression with a syntax term, and a module can have many
    -- extensions. Thus, it searches the list one time.
    moduleInfoRebindableSyntax :: !Bool,
    moduleInfoOverloadedStrings :: !Bool,
    moduleInfoOverloadedLists :: !Bool,
    moduleInfoLexicalNegation :: !Bool,
    moduleInfoRequiredTypeArguments :: !Bool,
    moduleInfoListTuplePuns :: !Bool,
    moduleInfoExplicitPreludeImport :: !Bool,
    moduleInfoBuiltins :: !Builtins,
    -- | Whether the resolution finds warnings.
    moduleInfoWarnings :: !Bool,
    -- | The change of the quotes of the module, if there is one.
    moduleInfoQuoteExpansion :: !(Maybe QuoteExpansion),
    -- | The unqualified term names of the declarations of the module and
    -- of its imports. A local binder with one of these names hides a
    -- top-level name. The builtin names are not in the map, because
    -- the module does not import them.
    moduleInfoTopLevelTerms :: Map.Map Text Entity,
    -- | The names of the record fields in 'moduleInfoTopLevelTerms'.
    moduleInfoFieldNames :: Set.Set Text
  }

data ResolveState = ResolveState
  { stateNextLocal :: !Int,
    -- | The resolutions that failed, most recent first. 'runResolveM' puts
    -- them back in source order.
    stateErrors :: ![ResolveError],
    -- | The warnings of the resolution, most recent first.
    stateWarnings :: ![ResolveWarning],
    -- | The resolved declarations of each @let@ and @where@ group, most
    -- recent first. The warnings about unused local bindings use them.
    stateLocalGroups :: [[R.Decl]],
    -- | The closed local binders. A binder is closed if a @let@ or @where@
    -- group binds it and each free variable of its binding is closed. The
    -- operand of a @static@ form can use a closed binder.
    stateClosedLocals :: !(Set.Set LocalId),
    -- | The uses, in the operand of a @static@ form, of a binder of
    -- 'envOpenGroupLocals'. The end of the group of the binder accepts or
    -- refuses each use.
    statePendingStaticUses :: ![(LocalId, Maybe SourceSpan)]
  }

-- | The state monad of the resolver. Each step runs before the next one,
-- and a step evaluates its result. Thus, a step leaves no suspended work
-- behind that keeps the environment or the parse tree. The unboxed tuple
-- keeps the pair of a step off the heap.
--
-- The second argument is the span of the innermost syntax with a known
-- span. It is not in the environment, because it changes at almost each
-- node, and each change of the environment copies the full record.
newtype ResolveM a = ResolveM
  { unResolveM :: ResolveEnv -> Maybe SourceSpan -> ResolveState -> (# a, ResolveState #)
  }

instance Functor ResolveM where
  fmap f action =
    ResolveM $ \env ambient state ->
      case unResolveM action env ambient state of
        (# result, state' #) -> let !result' = f result in (# result', state' #)

instance Applicative ResolveM where
  -- Most results are constructors with strict fields. Without the evaluation,
  -- each of them would be a suspended computation.
  pure result = ResolveM $ \_ _ state -> let !result' = result in (# result', state #)

  fun <*> arg =
    ResolveM $ \env ambient state ->
      case unResolveM fun env ambient state of
        (# f, state' #) ->
          case unResolveM arg env ambient state' of
            (# result, state'' #) -> let !result' = f result in (# result', state'' #)

instance Monad ResolveM where
  action >>= next =
    ResolveM $ \env ambient state ->
      case unResolveM action env ambient state of
        (# result, state' #) -> unResolveM (next result) env ambient state'

-- | Run a resolution, and give what it produced together with the next
-- unused local number and every resolution that failed, in source order.
runResolveM :: Scope -> ModuleInfo -> Int -> ResolveM a -> (Int, [ResolveError], a)
runResolveM scope moduleInfo nextLocal action =
  let (nextLocal', errors, _, _, result) = runResolveMWithWarnings scope moduleInfo nextLocal action
   in (nextLocal', errors, result)

-- | Run a resolution as 'runResolveM' does. Also give the warnings in source
-- order, and the resolved declarations of each local group.
runResolveMWithWarnings :: Scope -> ModuleInfo -> Int -> ResolveM a -> (Int, [ResolveError], [ResolveWarning], [[R.Decl]], a)
runResolveMWithWarnings scope moduleInfo nextLocal action =
  let initialEnv = ResolveEnv {envBinders = noBinders, envOuterScope = scope, envModuleScope = scope, envModuleInfo = moduleInfo, envHeadTypeVariables = Set.empty, envInExpressionQuote = False, envStaticOuterLocals = Set.empty, envOpenGroupLocals = Set.empty, envProcScope = Nothing, envArrowTails = [], envQuoteExpansion = moduleInfoQuoteExpansion moduleInfo}
      initialState = ResolveState {stateNextLocal = nextLocal, stateErrors = [], stateWarnings = [], stateLocalGroups = [], stateClosedLocals = Set.empty, statePendingStaticUses = []}
      (result, finalState) =
        case unResolveM action initialEnv Nothing initialState of
          (# value, state #) -> (value, state)
   in (stateNextLocal finalState, reverse (stateErrors finalState), reverse (stateWarnings finalState), stateLocalGroups finalState, result)

-- | Give a @-Wname-shadowing@ warning when a new local binder hides a name
-- that is in scope: a local binder, a declaration of the module, or an
-- unqualified import. Call it before the binder goes into the scope.
--
-- As in GHC, a name that starts with an underscore gets no warning. When
-- @NamedFieldPuns@ or @RecordWildCards@ is on, a binder can hide a record
-- field and get no warning. A binder in a quote gets no warning, and a
-- binder that a splice made gets no warning.
warnShadowing :: Maybe SourceSpan -> Text -> ResolveM ()
warnShadowing span' name =
  ResolveM $ \env _ state ->
    case shadowedBinding env of
      Nothing -> (# (), state #)
      Just origin ->
        let warning = ResolveWarning "name-shadowing" span' ("This binding for `" <> name <> "` shadows the existing binding " <> origin <> ".")
         in (# (), state {stateWarnings = warning : stateWarnings state} #)
  where
    shadowedBinding env
      | not (moduleInfoWarnings info) || T.isPrefixOf "_" name || T.isInfixOf "#u" name || envInExpressionQuote env = Nothing
      | otherwise =
          case Map.lookup name (binderTerms (envBinders env)) <|> Map.lookup name (scopeTerms (envOuterScope env)) of
            Just (EntityLocal _) -> Just "of a local variable"
            _ ->
              case Map.lookup name (moduleInfoTopLevelTerms info) of
                Just (EntityGlobal global)
                  | not (hidesField info) -> Just ("from module `" <> globalNameModule global <> "`")
                _ -> Nothing
      where
        info = envModuleInfo env
    hidesField info =
      Set.member name (moduleInfoFieldNames info)
        && any (`elem` moduleInfoExtensions info) [NamedFieldPuns, RecordWildCards]

-- | Keep the resolved declarations of a @let@ or @where@ group for the
-- warnings about unused bindings. A group in a quote is not kept.
recordLocalGroup :: [R.Decl] -> ResolveM ()
recordLocalGroup decls =
  ResolveM $ \env _ state ->
    if envInExpressionQuote env || not (moduleInfoWarnings (envModuleInfo env))
      then (# (), state #)
      else (# (), state {stateLocalGroups = decls : stateLocalGroups state} #)

-- | Attach a resolution result to a piece of syntax, and record the
-- resolution if it failed.
--
-- Every resolution result the resolver attaches to syntax is made here.
-- A failed resolution is thus collected as it is made, and nothing has to
-- walk the resolved syntax afterwards looking for one.
--
-- The caller passes what to attach the result to rather than taking the
-- result and attaching it itself. This runs on every name the
-- resolver looks at, and the state monad pays for a bind in allocation, so
-- the whole thing is one step.
withResolution ::
  Maybe SourceSpan ->
  Identifier ->
  ResolutionNamespace ->
  Resolution ->
  (ResolutionResult -> a) ->
  ResolveM a
withResolution span' identifier namespace target attach =
  ResolveM $ \_env _ state ->
    -- Settle whether this one failed now rather than leaving a thunk over
    -- the state behind for every name in the module.
    case target of
      Found entity ->
        let !resolved = ResolutionOk (Resolved span' identifier namespace entity)
            !result = attach resolved
         in (# result, state #)
      NotFound message ->
        let !resolveError = resolveErrorAt span' identifier namespace message
            !result = attach (ResolutionError resolveError)
            !state' = state {stateErrors = resolveError : stateErrors state}
         in (# result, state' #)
{-# INLINE withResolution #-}

-- | Record a resolution that failed, and give its error.
resolveFailure :: Maybe SourceSpan -> Identifier -> ResolutionNamespace -> String -> ResolveM ResolveError
resolveFailure span' identifier namespace message =
  ResolveM $ \_env _ state ->
    let resolveError = resolveErrorAt span' identifier namespace message
     in (# resolveError, state {stateErrors = resolveError : stateErrors state} #)
{-# INLINE resolveFailure #-}

-- | The result of one resolution, when the caller has nothing to attach
-- it to yet.
resolution :: Maybe SourceSpan -> Identifier -> ResolutionNamespace -> Resolution -> ResolveM ResolutionResult
resolution span' identifier namespace target =
  withResolution span' identifier namespace target id
{-# INLINE resolution #-}

asks :: (ResolveEnv -> a) -> ResolveM a
asks f = ResolveM $ \env _ state -> let !result = f env in (# result, state #)
{-# INLINE asks #-}

gets :: (ResolveState -> a) -> ResolveM a
gets f = ResolveM $ \_ _ state -> let !result = f state in (# result, state #)
{-# INLINE gets #-}

modify' :: (ResolveState -> ResolveState) -> ResolveM ()
modify' f =
  ResolveM $ \_ _ state ->
    let state' = f state
     in state' `seq` (# (), state' #)
{-# INLINE modify' #-}

-- | An action that the environment and the state give directly. The result
-- is the same action.
--
-- Without this function, a function such as @resolveExpr@ gives a closure
-- for each node, and its caller applies the closure. The arity analysis
-- keeps the closure because some case alternatives have work that is not
-- cheap before their first step. Each action runs one time, thus the
-- function does not repeat the work.
--
-- The argument is a function, because an action as an argument would be a
-- suspended computation that the result keeps.
direct :: (() -> ResolveM a) -> ResolveM a
direct action = ResolveM $ \env ambient state -> unResolveM (action ()) env ambient state
{-# INLINE direct #-}

-- | The pair of two evaluated values. A plain pair would keep a suspended
-- computation for each part, for example for each resolved pattern.
pairOf :: a -> b -> ResolveM (a, b)
pairOf first second =
  ResolveM $ \_ _ state -> let { !first' = first; !second' = second } in (# (first', second'), state #)
{-# INLINE pairOf #-}

local :: (ResolveEnv -> ResolveEnv) -> ResolveM a -> ResolveM a
local f action =
  ResolveM $ \env ambient state -> let !env' = f env in unResolveM action env' ambient state
{-# INLINE local #-}

-- The actions without a parameter are lambdas. The compiler copies a lambda
-- into its callers, but it does not copy an application of 'asks'. Each
-- lambda reads its field at once, because the field is already evaluated.
--
-- The scope is not evaluated. Do not use it for only one name: use
-- 'lookupCurrentTerm' or 'lookupCurrentType'.
currentScope :: ResolveM Scope
currentScope = ResolveM (\env _ state -> (# scopeInEnv env, state #))
{-# INLINE currentScope #-}

scopeInEnv :: ResolveEnv -> Scope
scopeInEnv env = envBinders env `withBinders` envOuterScope env

-- | The term that the current scope gives for a qualifier and an
-- occurrence.
lookupCurrentTerm :: Maybe Text -> Text -> ResolveM Resolution
lookupCurrentTerm qualifier name =
  ResolveM (\env _ state -> let !found = termInEnv env qualifier name in (# found, state #))
{-# INLINE lookupCurrentTerm #-}

termInEnv :: ResolveEnv -> Maybe Text -> Text -> Resolution
termInEnv env qualifier name =
  case qualifier of
    Nothing | Just entity <- Map.lookup name (binderTerms (envBinders env)) -> Found entity
    _ -> resolveTermOccurrence (envOuterScope env) qualifier name

-- | The type that the current scope gives for a qualifier and an
-- occurrence.
lookupCurrentType :: Maybe Text -> Text -> ResolveM Resolution
lookupCurrentType qualifier name =
  ResolveM (\env _ state -> let !found = typeInEnv env qualifier name in (# found, state #))
{-# INLINE lookupCurrentType #-}

typeInEnv :: ResolveEnv -> Maybe Text -> Text -> Resolution
typeInEnv env qualifier name =
  case qualifier of
    Nothing | Just entity <- Map.lookup name (binderTypes (envBinders env)) -> Found entity
    _ -> resolveTypeOccurrence (envOuterScope env) qualifier name

-- | The scope of the module, without local binders.
currentModuleScope :: ResolveM Scope
currentModuleScope = ResolveM (\env _ state -> let !scope = envModuleScope env in (# scope, state #))
{-# INLINE currentModuleScope #-}

currentModuleInfo :: ResolveM ModuleInfo
currentModuleInfo = ResolveM (\env _ state -> let !info = envModuleInfo env in (# info, state #))
{-# INLINE currentModuleInfo #-}

currentSpan :: ResolveM (Maybe SourceSpan)
currentSpan = ResolveM (\_ ambient state -> (# ambient, state #))
{-# INLINE currentSpan #-}

-- | Whether the resolver is in the body of an expression quote, and not in
-- a splice in that body.
inExpressionQuote :: ResolveM Bool
inExpressionQuote = ResolveM (\env _ state -> let !inQuote = envInExpressionQuote env in (# inQuote, state #))
{-# INLINE inExpressionQuote #-}

-- | Resolve the items of a class or an instance whose head has the given
-- type variables.
withHeadTypeVariables :: Set.Set Text -> ResolveM a -> ResolveM a
withHeadTypeVariables variables = local (\env -> env {envHeadTypeVariables = variables})
{-# INLINE withHeadTypeVariables #-}

-- | Whether the head of the class or the instance that the resolver is in
-- has the type variable.
isHeadTypeVariable :: Text -> ResolveM Bool
isHeadTypeVariable name = asks (Set.member name . envHeadTypeVariables)
{-# INLINE isHeadTypeVariable #-}

-- | Resolve the body of an expression quote (with 'True'), or a splice in
-- that body (with 'False').
withExpressionQuote :: Bool -> ResolveM a -> ResolveM a
withExpressionQuote inQuote =
  local $ \env ->
    env
      { envInExpressionQuote = inQuote,
        -- A splice runs when the compiler compiles the module. Its
        -- variables are not variables of the operand of a @static@ form.
        envStaticOuterLocals = if inQuote then envStaticOuterLocals env else Set.empty
      }
{-# INLINE withExpressionQuote #-}

-- | The change of a Template Haskell quote into an expression that builds
-- its syntax tree. The arguments are the parsed form and the resolved form
-- of the quote. The names of the new expression are not resolved.
type QuoteExpansion = Expr -> R.Expr -> Expr

-- | Resolve a quote, change it, and resolve the new expression in the scope
-- of the quote. Without a change for the module, the result is the resolved
-- quote. A quote also stays when a name of the module does not resolve.
--
-- The program has only the new expression. Thus, the resolution of the
-- quote gives no warnings, and only its local numbers stay in use: the
-- new expression can have names that contain these numbers.
expandQuote :: (Expr -> ResolveM R.Expr) -> Expr -> ResolveM R.Expr -> ResolveM R.Expr
expandQuote resolveExpanded quote resolveQuote =
  ResolveM $ \env ambient state ->
    case envQuoteExpansion env of
      Nothing -> unResolveM resolveQuote env ambient state
      Just expand ->
        let !inside = env {envQuoteExpansion = Nothing}
         in case unResolveM resolveQuote inside ambient state of
              (# resolved, state' #)
                | null (stateErrors state') ->
                    unResolveM (resolveExpanded (expand quote resolved)) inside ambient state {stateNextLocal = stateNextLocal state'}
                | otherwise -> (# resolved, state' #)

-- | Resolve the operand of a @static@ form. The local binders of the
-- current scope are outside the operand, thus the operand cannot use them.
-- A binder in the operand is a new local, and the operand can use it.
withStaticOperand :: ResolveM a -> ResolveM a
withStaticOperand =
  local $ \env ->
    env {envStaticOuterLocals = Set.fromList [localId | EntityLocal localId <- Map.elems (scopeTerms (scopeInEnv env))]}

-- | Whether the resolver is in a @static@ form or in the arrow of a
-- command. Only there, a use of a local binder can be an error.
localUsesRestricted :: ResolveM Bool
localUsesRestricted =
  ResolveM (\env _ state -> let !restricted = not (Set.null (envStaticOuterLocals env) && null (envArrowTails env)) in (# restricted, state #))
{-# INLINE localUsesRestricted #-}

-- | Whether a local binder is outside the innermost @static@ form.
isStaticOuterLocal :: LocalId -> ResolveM Bool
isStaticOuterLocal localId = asks (Set.member localId . envStaticOuterLocals)
{-# INLINE isStaticOuterLocal #-}

-- | Resolve the bindings of a @let@ or @where@ group with the given
-- binders.
withOpenGroupLocals :: Set.Set LocalId -> ResolveM a -> ResolveM a
withOpenGroupLocals binders =
  local (\env -> env {envOpenGroupLocals = Set.union binders (envOpenGroupLocals env)})

-- | What the operand of a @static@ form can do with a local binder from
-- outside the operand.
data StaticLocalUse
  = -- | The binder is closed, thus the operand can use it.
    StaticLocalClosed
  | -- | The group of the binder is not complete. The use is in
    -- 'statePendingStaticUses'.
    StaticLocalPending
  | -- | The binder is not closed, thus the operand cannot use it.
    StaticLocalOpen

-- | Find if the operand of a @static@ form can use a local binder from
-- outside the operand. The span is the span of the use.
staticLocalUse :: Maybe SourceSpan -> LocalId -> ResolveM StaticLocalUse
staticLocalUse span' localId =
  ResolveM $ \env _ state ->
    if Set.member localId (stateClosedLocals state)
      then (# StaticLocalClosed, state #)
      else
        if Set.member localId (envOpenGroupLocals env)
          then (# StaticLocalPending, state {statePendingStaticUses = (localId, span') : statePendingStaticUses state} #)
          else (# StaticLocalOpen, state #)

-- | The closed local binders.
closedLocals :: ResolveM (Set.Set LocalId)
closedLocals = gets stateClosedLocals
{-# INLINE closedLocals #-}

-- | Complete a @let@ or @where@ group. The first set has the binders of
-- the group, and the second set has its closed binders. The result has
-- the pending uses of the binders that are not closed.
closeGroupLocals :: Set.Set LocalId -> Set.Set LocalId -> ResolveM [(LocalId, Maybe SourceSpan)]
closeGroupLocals binders closed =
  ResolveM $ \_ _ state ->
    let (own, others) = List.partition (\(localId, _) -> Set.member localId binders) (statePendingStaticUses state)
        refused = filter (\(localId, _) -> Set.notMember localId closed) own
     in (# refused, state {stateClosedLocals = Set.union closed (stateClosedLocals state), statePendingStaticUses = others} #)

-- | Resolve the pattern and the command of a @proc@ expression. The
-- current scope is the scope outside the expression.
withProcCommand :: ResolveM a -> ResolveM a
withProcCommand = local (\env -> env {envProcScope = Just (scopeInEnv env)})

-- | Resolve the arrow of a command: the expression before @-\<@, or a
-- control operator. The value of the arrow cannot depend on the input of
-- the @proc@ expression. Thus the arrow cannot use a variable that the
-- pattern or the command of the @proc@ expression binds.
withArrowTail :: ResolveM a -> ResolveM a
withArrowTail =
  local $ \env ->
    case envProcScope env of
      Nothing -> env
      Just procScope -> env {envArrowTails = (procScope, scopeInEnv env) : envArrowTails env}

-- | Whether the current arrow cannot use a local binder, because a @proc@
-- expression around the arrow binds it. The text is the name of the use.
isCommandLocal :: Text -> LocalId -> ResolveM Bool
isCommandLocal name localId = asks (any hidden . envArrowTails)
  where
    binds scope = Map.lookup name (scopeTerms scope) == Just (EntityLocal localId)
    hidden (procScope, tailScope) = binds tailScope && not (binds procScope)
{-# INLINE isCommandLocal #-}

withScope :: Scope -> ResolveM a -> ResolveM a
withScope scope = local (replaceScope scope)
{-# INLINE withScope #-}

replaceScope :: Scope -> ResolveEnv -> ResolveEnv
replaceScope !scope env =
  env {envBinders = noBinders, envOuterScope = scope}

-- | Resolve with a different scope of the module, such as the scope of
-- one declaration group. The first scope must not have local binders. The
-- second scope has only the declarations and the imports of the module.
-- It gives the top-level names that a local binder can hide.
withModuleScope :: Scope -> Scope -> ResolveM a -> ResolveM a
withModuleScope scope topLevel =
  local
    ( \env ->
        (replaceScope scope env)
          { envModuleScope = scope,
            envModuleInfo =
              (envModuleInfo env)
                { moduleInfoTopLevelTerms = scopeTerms topLevel,
                  moduleInfoFieldNames = Set.fromList (concat (Map.elems (scopeRecordFields topLevel)))
                }
          }
    )

-- | Resolve with more local binders. Many patterns and signatures bind no
-- name, and they do not change the environment.
extendBinders :: Binders -> ResolveM a -> ResolveM a
extendBinders binders = local (\env -> if isNoBinders binders then env else env {envBinders = binders `joinBinders` envBinders env})
{-# INLINE extendBinders #-}

-- | Resolve with the names and the facts of a scope before the names of the
-- current scope.
extendScope :: Scope -> ResolveM a -> ResolveM a
extendScope scope = local (\env -> if isEmptyScope scope then env else replaceScope (scope `unionScope` scopeInEnv env) env)

withAmbientSpan :: Maybe SourceSpan -> ResolveM a -> ResolveM a
withAmbientSpan span' action =
  ResolveM $ \env _ state -> let !ambient = span' >>= knownSourceSpan in unResolveM action env ambient state
{-# INLINE withAmbientSpan #-}

-- | Resolve under @localSpan@ when the node carries one, and otherwise keep
-- the span already in force.
withEffectiveSpan :: Maybe SourceSpan -> ResolveM a -> ResolveM a
withEffectiveSpan localSpan action =
  case localSpan of
    Nothing -> action
    Just _ -> withAmbientSpan localSpan action
{-# INLINE withEffectiveSpan #-}

withPushedSpan :: SourceSpan -> ResolveM a -> ResolveM a
withPushedSpan ann action =
  ResolveM $ \env ambient state ->
    let !pushed = if ann == noSourceSpan then ambient else Just ann in unResolveM action env pushed state
{-# INLINE withPushedSpan #-}

freshLocal :: ResolveM Entity
freshLocal =
  ResolveM $ \_ _ state ->
    let currentId = stateNextLocal state
        !entity = EntityLocal (LocalId currentId)
        !state' = state {stateNextLocal = currentId + 1}
     in (# entity, state' #)
{-# INLINE freshLocal #-}

withResetLocalSupply :: ResolveM a -> ResolveM a
withResetLocalSupply action = do
  savedNextLocal <- gets stateNextLocal
  -- The action gives the numbers of the closed binders to new binders.
  -- Thus the action starts with no closed binders.
  savedClosedLocals <- gets stateClosedLocals
  modify' (\state -> state {stateNextLocal = 0, stateClosedLocals = Set.empty})
  result <- action
  modify' (\state -> state {stateNextLocal = savedNextLocal, stateClosedLocals = savedClosedLocals})
  pure result
