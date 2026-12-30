{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The case of a known constructor or literal.
module Aihc.Fc.Simplify.KnownCase
  ( readFieldsInside,
    constructorFields,
    loopDictionary,
    forcedConstructor,
    selectKnownFields,
    outsideFocus,
    simplifiedHead,
    caseOfKnown,
    caseOfKnownNews,
    knownNewtypeDictionary,
    matchesLiteral,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Simplify.Occurrence (Occurrences (..), occurrences, unused)
import Aihc.Fc.Simplify.View (castChain, constructorArgumentsReady, isCheapValue, isTrivial, peelCasts, rebuildSpine, splitForAlls, typeSpine)
import Aihc.Fc.Simplify.Env (Scoped (..), Simpl (..), SimplFixed (..), SimplM, SimplState (..), freshLocal, freshenExpr, isKnownConstructor, knownTop, opaqueVariable)
import Aihc.Fc.Simplify.Cast (expensiveField, pushCast, reduceCasts)
import Aihc.Fc.Simplify.Scope (focusMore, focusOnTrivials, isValue, unfocused)
import Aihc.Fc.Size (isLiftedBinder, isLiftedType)
import Aihc.Fc.Subst (substExpr, substTypeExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.TypeOf (TypeEnv (..), exprType, extendBinder, lookupHeaderType, reduceType, substType, substTypes, viewForAll, viewFun)
import Aihc.Fc.Views (collectSpine, exprMentionsAny, exprValueNames, exprValueNamesIn, exprValuesIn, freeTypeVariables, isConstructorName)
import Aihc.Tc.Types (Unique (..))
import Control.Applicative ((<|>))
import Control.Monad (foldM, guard, when)
import Control.Monad.Trans.State.Strict (modify')
import Data.Either (isRight, lefts, rights)
import Data.IntSet qualified as IntSet
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | Read the fields of a known constructor inside a lambda that uses both
-- the constructor and its fields: @λx. f b v@ where @b@ is @K v@ is
-- @λx. case b of K v' -> f b v'@. The closure of the lambda then holds
-- @b@ only, and does not hold each field beside it. The case selects the
-- fields of a value, so it reads them and evaluates nothing.
--
-- Such a lambda comes from a case of a known constructor inside it,
-- which put the field where the code read it from @b@. A chain of
-- continuation closures, such as the reads of the @Get@ monad, each hold
-- every earlier value, so each value held twice doubles every closure.
readFieldsInside :: Simpl -> Expr -> SimplM Expr
readFieldsInside env body0
  | Map.null (scopedEntries (spLocals env)) || null candidates = pure body0
  | otherwise = fst <$> foldM readFields (body0, usedNames body0) (List.sortOn (lexicalNameKey . (\(name, _, _, _) -> name)) candidates)
  where
    -- The known constructors that the body uses and whose fields are
    -- variables. Only these can give a read. The body uses few of the
    -- known constructors in scope, so its walk selects them first. A
    -- read adds only fresh names. Thus, it cannot add a candidate that
    -- the original body did not use.
    candidates =
      [ (name, con, args, fields)
      | (name, application) <- Map.toList (exprValuesIn (scopedEntries (spLocals env)) body0),
        (ExVar con, args) <- [collectSpine application],
        isConstructorName con,
        Just fields@(_ : _) <- [mapM fieldVariable (rights args)],
        name `notElem` fields
      ]
    -- The names that decide a read: each constructor and its fields. The
    -- walks of the body find only these names.
    deciding = Set.fromList (concat [name : fields | (name, _, _, fields) <- candidates])
    usedNames = exprValueNamesIn deciding
    -- The names of the body change only when a read is added, so the set
    -- is computed again only then.
    readFields (body, used) (name, con, args, fields)
      | Set.member name used,
        any (`Set.member` used) fields,
        Just (fieldTypes, conResult) <- constructorFields (spEnv env) con (lefts args),
        length fieldTypes == length fields,
        isLiftedType (spEnv env) conResult = do
          fresh <- mapM freshLocal fields
          binder <- freshLocal name
          let renamed = substExpr (Map.fromList (zip fields (map ExVar fresh))) body
              binders = zipWith Binder fresh fieldTypes
              result = ExCase (ExVar name) (Just (Binder binder conResult)) (Alt (AltData con) [] binders renamed NE.:| [])
          pure (result, usedNames result)
      | otherwise = pure (body, used)
    fieldVariable argument =
      case argument of
        ExVar var -> Just var
        _ -> Nothing

-- | The field types and the result type of a constructor at its type
-- arguments. A constructor with an existential type takes more type
-- arguments than its result type has, and gives nothing: the
-- alternative would have to bind the existential types.
constructorFields :: TypeEnv -> Name -> [Type] -> Maybe ([Type], Type)
constructorFields env con types = do
  conType <- lookupHeaderType env con
  instantiated <- foldM instantiate conType types
  (fieldTypes, result) <- split instantiated
  let (_, resultArgs) = typeSpine (reduceType env result)
  if length resultArgs == length types then Just (fieldTypes, result) else Nothing
  where
    instantiate ty argument = do
      (binder, inner) <- viewForAll env ty
      Just (substType (binderName binder) argument inner)
    split ty =
      case viewFun env ty of
        Just (_, _, argument, result) -> do
          (arguments, final) <- split result
          Just (argument : arguments, final)
        Nothing
          | Just _ <- viewForAll env ty -> Nothing
          | otherwise -> Just ([], ty)

-- | The field types and the result type of a constructor at the
-- arguments of its type constructor. The universal variables of a
-- constructor can come in an order that is not the order of the
-- parameters of its type: @HRefl :: forall k1 (a :: k1) k2 (b :: k2)@
-- builds @(:~~:) k1 k2 a b@. Thus the result type of the constructor maps
-- each argument to its universal variable. Each argument of the result
-- type must be a different universal variable, so that no argument is
-- refined and no type argument is existential.
constructorFieldsAtType :: TypeEnv -> Name -> [Type] -> Maybe ([Type], Type)
constructorFieldsAtType env con typeArgs = do
  conType <- lookupHeaderType env con
  let (foralls, result) = splitForAlls env conType
      (_, resultArgs) = typeSpine (reduceType env result)
      variables = [name | TyVar name <- resultArgs]
  guard (length variables == length resultArgs && length resultArgs == length typeArgs)
  guard (length (List.nub variables) == length variables)
  let values = Map.fromList (zip variables typeArgs)
  conArgs <- mapM ((`Map.lookup` values) . binderName) foralls
  constructorFields env con conArgs

-- | A class dictionary that the right-hand sides of a recursive group
-- take apart, when the dictionary is a local variable from outside the group
-- that the environment does not know and that is not evaluated yet. The result is the variable,
-- its constructor, the field types and the names of the fields of the
-- first such match.
--
-- The value of a dictionary does not change in a loop, so one match in
-- front of the loop gives its fields to every iteration, and the cases
-- in the loop then select them. The match evaluates the dictionary before
-- the loop starts. This is safe because a dictionary is never bottom:
-- the program builds each dictionary from a constructor, as GHC assumes
-- too. A loop that does not use the dictionary on some path then
-- evaluates it once, which is cheap.
loopDictionary :: Simpl -> [Bind] -> Maybe (Name, Name, [Type], [Name])
loopDictionary env binds =
  listToMaybe
    [ (dictionary, con, fieldTypes, map binderName fields)
    | (dictionary, con, fields) <- foldr (matches . bindRhs) [] binds,
      isLocalName dictionary,
      Map.notMember dictionary (scopedEntries (spLocals env)),
      Map.notMember dictionary (spLocalDictionaries env),
      -- The match in front of the loop marks the variable evaluated, also
      -- when the environment cannot record its constructor. The next walk
      -- over the group then does not match it again.
      Set.notMember dictionary (spEvaluated env),
      Just dictionaryType <- [exprType types (ExVar dictionary)],
      (TyCon tyCon, typeArgs) <- [typeSpine (reduceType types dictionaryType)],
      "$Dict$" `T.isPrefixOf` nameText tyCon,
      Map.lookup tyCon (teDataCons types) == Just [con],
      Just (fieldTypes, _) <- [constructorFieldsAtType types con typeArgs],
      length fieldTypes == length fields,
      -- The set of the bound names is a walk of the group. Thus the test
      -- comes last.
      Set.notMember dictionary bound
    ]
  where
    types = spEnv env
    bound = foldMap (boundNames . bindRhs) binds <> Set.fromList (map (binderName . bindBinder) binds)
    -- The matches of a variable with one constructor alternative, in
    -- front of the given ones.
    matches expr found =
      case expr of
        ExCase scrutinee _ (NE.toList -> alternatives) ->
          let inner = matches scrutinee (foldr (matches . altRhs) found alternatives)
           in case (scrutinee, alternatives) of
                (ExVar variable, [Alt (AltData con) [] fields _]) -> (variable, con, fields) : inner
                _ -> inner
        ExLam _ inner -> matches inner found
        ExTyLam _ inner -> matches inner found
        ExLet bind inner -> matches (bindRhs bind) (matches inner found)
        ExRec inner rest -> foldr (matches . bindRhs) (matches rest found) inner
        ExApp function argument -> matches function (matches argument found)
        ExTyApp function _ -> matches function found
        ExCast inner _ -> matches inner found
        ExPack _ _ payload -> matches payload found
        ExUnpack _ _ package inner -> matches package (matches inner found)
        ExForeignCall _ _ arguments -> foldr matches found arguments
        ExAbsurd inner _ -> matches inner found
        _ -> found

-- | The names that an expression binds anywhere inside it.
boundNames :: Expr -> Set Name
boundNames expr =
  case expr of
    ExLam binder inner -> Set.insert (binderName binder) (boundNames inner)
    ExTyLam binder inner -> Set.insert (binderName binder) (boundNames inner)
    ExLet bind inner -> Set.insert (binderName (bindBinder bind)) (boundNames (bindRhs bind) <> boundNames inner)
    ExRec binds inner -> Set.fromList (map (binderName . bindBinder) binds) <> foldMap (boundNames . bindRhs) binds <> boundNames inner
    ExCase scrutinee binder alternatives ->
      boundNames scrutinee
        <> foldMap (Set.singleton . binderName) binder
        <> foldMap (\alternative -> Set.fromList (map binderName (altTypeBinders alternative <> altBinders alternative)) <> boundNames (altRhs alternative)) alternatives
    ExApp function argument -> boundNames function <> boundNames argument
    ExTyApp function _ -> boundNames function
    ExCast inner _ -> boundNames inner
    ExPack _ _ payload -> boundNames payload
    ExUnpack typeBinder binder package inner ->
      Set.insert (binderName typeBinder) (Set.insert (binderName binder) (boundNames package <> boundNames inner))
    ExForeignCall _ _ arguments -> foldMap boundNames arguments
    ExAbsurd inner _ -> boundNames inner
    _ -> Set.empty

-- | The constructor, the field types and the field names of a case that
-- only evaluates its scrutinee, when the body of the case takes the
-- case binder or a variable scrutinee apart. The type of the variable has one
-- constructor, which binds no existential type. Such a case can take
-- the value apart at once: it evaluates the value at the same
-- point, and the case in the body then selects the fields. The names
-- come from the first case in the body that takes the value apart.
forcedConstructor :: Simpl -> Expr -> Binder -> Expr -> Maybe (Name, [Type], [Name])
forcedConstructor env scrutinee named rhs = do
  let names = binderName named : [variable | ExVar variable <- [scrutinee]]
      types = spEnv env
  guard (isLiftedBinder types named)
  (TyCon tyCon, typeArgs) <- Just (typeSpine (reduceType types (binderType named)))
  [con] <- Map.lookup tyCon (teDataCons types)
  guard (Map.lookup con (teConRepresentations types) /= Just UnboxedTupleConstructor)
  (fieldTypes, _) <- constructorFieldsAtType types con typeArgs
  hints <- firstMatch con names rhs
  guard (length hints == length fieldTypes)
  Just (con, fieldTypes, hints)
  where
    -- The binder names of the first case that takes one of the names
    -- apart with the constructor, in the order of a walk of the body.
    firstMatch con names = go
      where
        go expr =
          case expr of
            ExCase inner _ (NE.toList -> alternatives)
              | ExVar var <- fst (peelCasts inner),
                var `elem` names,
                Alt (AltData matched) [] fields _ : _ <- alternatives,
                matched == con ->
                  Just (map binderName fields)
              | otherwise -> go inner <|> List.foldr ((<|>) . go . altRhs) Nothing alternatives
            ExLam _ inner -> go inner
            ExTyLam _ inner -> go inner
            ExLet bind inner -> go (bindRhs bind) <|> go inner
            ExRec binds inner -> List.foldr ((<|>) . go . bindRhs) Nothing binds <|> go inner
            ExApp function argument -> go function <|> go argument
            ExTyApp function _ -> go function
            ExCast inner _ -> go inner
            ExPack _ _ payload -> go payload
            ExUnpack _ _ package inner -> go package <|> go inner
            ExForeignCall _ _ arguments -> List.foldr ((<|>) . go) Nothing arguments
            ExAbsurd inner _ -> go inner
            _ -> Nothing

-- | Select the fields of a known constructor in the simplified body of a
-- lambda that gets it as its argument. The body starts with a case on the
-- parameter, and possibly with more cases on the fields. The result is the
-- substitution for the parameter and the binders of these cases, the
-- variables that are news for the rest of the body, and that rest.
--
-- The first walk of the body knew the fields that these cases bind. Thus
-- the constructor is no news for the rest. A variable is news when the
-- scope knows more about it than the case told, or when the body mentions
-- it already, so that two names become one.
--
-- The bind of a newtype over a class dictionary, such as @Q@, gives the
-- rest of a @do@ block a dictionary that the code around it took apart.
selectKnownFields :: Simpl -> Name -> Expr -> Expr -> Maybe (Map Name Expr, Set Name, Expr)
selectKnownFields env parameter argument0 body0 =
  case go (Map.singleton parameter argument0) (exprValueNames argument0) Map.empty [] body0 of
    (_, _, selected, _, _) | Map.null selected -> Nothing
    (substitution, news, selected, positions, rest) ->
      let mentioned = exprValueNamesIn (foldMap exprValueNames substitution) rest
          used = exprValueNamesIn (Set.fromList (map fst positions)) rest
          counts = Map.fromListWith (+) [(value, 1 :: Int) | (field, value) <- positions, Set.member field used]
          -- Two fields with the same variable become one name. A field can
          -- also have the constructor that the cases took from another
          -- name. The first walk did not know that they are equal.
          joined = Map.keysSet (Map.filter (> 1) counts)
          again = Set.fromList [value | (field, value) <- positions, Set.member field used, Just names <- [Map.lookup value selected], Set.notMember field names]
       in Just (substitution, news <> mentioned <> joined <> again, rest)
  where
    -- 'selected' has the constructors that the cases took apart, with the
    -- names that the cases used for them. 'positions' has the fields.
    go substitution news selected positions expr =
      case expr of
        ExCase (ExVar scrutinee) caseBinder (Alt (AltData con) [] fields rhs NE.:| [])
          | Just argument@(ExVar var) <- Map.lookup scrutinee substitution,
            Just application <- Map.lookup var (scopedEntries (spLocals env)),
            (ExVar known, args) <- collectSpine application,
            known == con,
            length (rights args) == length fields,
            Just values <- mapM variable (rights args) ->
              let strict = MonoidMap.get con (teConStrictFields (spEnv env))
                  learned (index, field, value) =
                    not (opaqueVariable env value)
                      || (Set.member value (spEvaluated env) && index `IntSet.notMember` strict && isLiftedBinder (spEnv env) field)
                  more = Set.fromList [value | position@(_, _, value) <- zip3 [0 :: Int ..] fields values, learned position]
                  bound = Map.fromList ([(binderName named, argument) | Just named <- [caseBinder]] <> zip (map binderName fields) (map ExVar values))
               in go
                    (Map.union bound substitution)
                    (Set.delete var (news <> more))
                    (Map.insertWith Set.union var (Set.singleton scrutinee) selected)
                    (zip (map binderName fields) values <> positions)
                    rhs
        _ -> (substitution, news, selected, positions, expr)
    -- 'expensiveField' is not a variable of the program. A case that
    -- would select it stays.
    variable value =
      case value of
        ExVar name | value /= expensiveField -> Just name
        _ -> Nothing

-- | Whether a walk of simplified code has no news about an expression.
outsideFocus :: Simpl -> Expr -> Bool
outsideFocus env expr =
  case spFocus env of
    Nothing -> False
    Just names
      -- A let that binds a new name is itself news. A case of a known
      -- constructor makes one for each field, and the walk drops it when
      -- the body does not use the field.
      | ExLet bind _ <- expr, Set.member (binderName (bindBinder bind)) names -> False
      | otherwise -> not (exprMentionsAny names expr)

-- | The walk of the body of a lambda that is simplified already, when the
-- lambda gets its arguments. The only news is what the arguments bring.
--
-- The head was simplified with no credit and no case context, see
-- 'noOneShot'. A call with one of them, or in a scrutinee, can do more
-- than the first walk did, so it walks the whole body.
simplifiedHead :: Simpl -> Simpl
simplifiedHead env
  | spCredit env /= 0 || isJust (spCaseContext env) || spInScrutinee env = unfocused env
  | otherwise = env {spFocus = Just Set.empty}

-- | Select the alternative of a case whose scrutinee is a known
-- constructor application. The fields bind the alternative binders, and
-- the scrutinee binds the case binder when the alternative uses it.
caseOfKnown :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe Expr)
caseOfKnown env scrutinee binder alternatives = fmap fst <$> caseOfKnownNews env scrutinee binder alternatives

-- | 'caseOfKnown' with the news that the result has for a walk of
-- simplified code.
caseOfKnownNews :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Expr, Simpl -> Simpl))
caseOfKnownNews env scrutinee binder alternatives
  | ExLit literal _ <- scrutinee =
      pure $ do
        alternative <-
          List.find (matchesLiteral literal . altCon) alternatives
            <|> List.find ((== AltDefault) . altCon) alternatives
        Just (substExpr (foldMap (\named -> Map.singleton (binderName named) scrutinee) binder) (altRhs alternative), newBinders binder alternatives)
  | otherwise = caseOfKnownConstructor env scrutinee binder alternatives

-- | A let for a binder of a case is news.
newBinders :: Maybe Binder -> [Alt] -> Simpl -> Simpl
newBinders binder alternatives = focusMore (map binderName (foldr (:) [] binder <> concatMap altBinders alternatives))

caseOfKnownConstructor :: Simpl -> Expr -> Maybe Binder -> [Alt] -> SimplM (Maybe (Expr, Simpl -> Simpl))
caseOfKnownConstructor env scrutinee binder alternatives = do
  known <- knownConstructor env scrutinee
  -- The case built the application, and building it evaluates each
  -- unlifted field that is not an atom, such as the call in @I#
  -- (listLengthFrom xs 0#)@. A default alternative drops the fields, so
  -- such a field keeps a strict let of its own. A field whose type is not
  -- known keeps the case.
  evaluations <- case known of
    Just (_, _, _, fields) -> mapM evaluatedField fields
    Nothing -> pure []
  pure $ do
    (binds, con, types, fields) <- known
    alternative <- List.find ((== AltData con) . altCon) alternatives <|> List.find ((== AltDefault) . altCon) alternatives
    -- A top-level value can hold a field that is not a cheap value. A
    -- copy of such a field would do its work again, so the alternative
    -- must not use it, and the case binder takes the value itself.
    let shared = sharedValue scrutinee || localDictionary
        -- A local dictionary binding is shared like a top-level value.
        localDictionary =
          case scrutinee of
            ExVar name -> Map.member name (spLocalDictionaries env)
            _ -> False
        usesExpensiveField =
          or
            [ not (unused (binderName field) (altRhs alternative))
            | (field, value) <- zip (altBinders alternative) fields,
              value == expensiveField
            ]
    guard (not usesExpensiveField)
    -- A function call does not share a top-level constant. If the case
    -- uses its whole result, reconstruction needs every original field.
    guard (shared || expensiveField `notElem` fields || all (\named -> unused (binderName named) (altRhs alternative)) binder)
    let rhs = altRhs alternative
        -- The case evaluated the scrutinee, so the binder held a value.
        -- A scrutinee that is a value binds the binder as it is. A call
        -- of a local alias of the constructor is not a value: a let of
        -- it would be a thunk, so the binder gets the constructor
        -- application that the unfolding found. A cast on the scrutinee
        -- changes the type of that application, so the case stays.
        application = List.foldl' ExApp (List.foldl' ExTyApp (ExVar con) types)
        caseBinderBind copies fieldValues = case binder of
          Nothing -> Just []
          Just named
            | Occurrences 0 _ <- occurrences (binderName named) rhs -> Just []
            | not (isLiftedBinder (spEnv env) named) -> Nothing
            | shared || (copies && isValue env scrutinee) -> Just [Bind named scrutinee]
            | null (snd (peelCasts scrutinee)) -> Just [Bind named (application fieldValues)]
            | otherwise -> Nothing
    case altCon alternative of
      AltDefault -> do
        evaluated <- sequence evaluations
        let fieldLets = [Bind named field | (Just named, field) <- zip evaluated fields]
            fieldValues = zipWith (\named field -> maybe field (ExVar . binderName) named) evaluated fields
        caseBinds <- caseBinderBind True fieldValues
        Just (foldr ExLet rhs (binds <> fieldLets <> caseBinds), newBinders binder alternatives)
      _ -> do
        existentials <- existentialTypes (spEnv env) con types
        if length existentials /= length (altTypeBinders alternative) || length fields /= length (altBinders alternative)
          then Nothing
          else do
            let typeSubst = Map.fromList (zip (map binderName (altTypeBinders alternative)) existentials)
                -- The type of a field binder can name an existential type
                -- binder of the alternative, which the case no longer binds.
                fieldBinders = map (\field -> field {binderType = substTypes typeSubst (binderType field)}) (altBinders alternative)
                fieldBinds = zipWith Bind fieldBinders fields
                body = substTypeExpr typeSubst rhs
            if shared || all (isCheapValue (spArity (spFixed env))) fields
              then do
                caseBinds <- caseBinderBind True fields
                -- The trivial values replace their binders in one walk. A
                -- let for each of them gave one walk of the alternative
                -- for each field, and a dictionary has many fields.
                let fieldLets = caseBinds <> fieldBinds
                    values = Map.fromList [(binderName (bindBinder bind), bindRhs bind) | bind <- fieldLets]
                if all (isTrivial . bindRhs) fieldLets
                  then Just (foldr ExLet (substExpr values body) binds, focusOnTrivials fieldLets body)
                  else Just (foldr ExLet body (binds <> fieldLets), newBinders binder alternatives)
              else do
                -- A field that is not a cheap value is work, such as a
                -- call. A copy of it in the case binder and a copy in the
                -- field binder would do the work two times. Thus the case
                -- binder is the constructor applied to the field binders.
                caseBinds <- caseBinderBind False (map (ExVar . binderName) fieldBinders)
                Just (foldr ExLet body (binds <> fieldBinds <> caseBinds), newBinders binder alternatives)
  where
    -- 'Nothing' when the type of a field that needs a let is not known.
    -- Otherwise the binder of the let, or 'Nothing' inside for a field
    -- that building the application does not evaluate.
    evaluatedField field
      | constructorArgumentsReady (spEnv env) [Right field] = pure (Just Nothing)
      | Just ty <- exprType (spEnv env) field = do
          name <- freshLocal (Name "field" SortValue (OriginLocal (Unique 0)))
          pure (Just (Just (Binder name ty)))
      | otherwise = pure Nothing

-- | Whether a scrutinee names a top-level value, under casts and type
-- arguments. Each use of such a value shares its fields.
sharedValue :: Expr -> Bool
sharedValue expr =
  case collectSpine (fst (peelCasts expr)) of
    (ExVar name, args) -> all (either (const True) (const False)) args && not (isConstructorName name) && isTopName name
    _ -> False

-- | View a simplified expression as a constructor application. A variable
-- that a known value or a known local binds is unfolded first. The
-- bindings that the unfolding needs come back with the application.
--
-- The casts on the expression and the casts on the unfolded body form
-- one stack, which is reduced before any cast is pushed: a cast by a
-- coercion and a cast by its symmetry cancel, wherever a variable stood
-- between them. A newtype constant is a constructor application under
-- the symmetric axiom, and its use under the axiom is then the bare
-- application.
knownConstructor :: Simpl -> Expr -> SimplM (Maybe ([Bind], Name, [Type], [Expr]))
knownConstructor env expr = do
  known <-
    case collectSpine core of
      (ExVar name, args)
        | isConstructorName name -> pure (Just ([], name, lefts args, rights args, []))
        | Just body <- Map.lookup name (scopedEntries (spLocals env)) -> unfold body args
        | Just body <- knownTop env name -> unfoldShared body args >>= countKnown
        | null args,
          Just rhs <- Map.lookup name (spLocalDictionaries env),
          (ExVar function, callArgs) <- collectSpine rhs,
          Just body <- knownTop env function ->
            unfoldShared body callArgs >>= countKnown
      _ -> pure Nothing
  pure $ do
    (binds, con, types, fields, innerCasts) <- known
    foldM (flip (pushCast (spEnv env))) (binds, con, types, fields) (reduceCasts (spEnv env) (innerCasts <> casts))
  where
    (core, casts) = peelCasts expr
    countKnown found = do
      when (isJust found) (modify' (\st -> st {ssKnownUsed = ssKnownUsed st + 1}))
      pure found
    unfold body args = do
      copy <- freshenExpr body
      pure (peel [] copy args)
    -- A top-level value shares its fields that are not cheap. Each such
    -- field becomes 'expensiveField' before the copy, so the copy does
    -- not hold the field, and no alternative takes it.
    --
    --
    -- A call that gives a value argument shares nothing: each evaluation
    -- of the call builds every field again. A dictionary function, such as
    -- the instance of 'Monad' for 'ReaderT r m', is such a call, and its
    -- fields are mostly method workers applied to the dictionaries. The
    -- copy of a call thus also takes a field that is a call of a top-level
    -- function with cheap arguments. The case then builds the field that
    -- it selects once, as the call built it.
    unfoldShared body args
      | isKnownConstructor (spArity (spFixed env)) body = unfold body args
      | otherwise =
          case cheapFieldsOnly (any isRight args) (spEnv env) body of
            Just cheap -> unfold cheap args
            Nothing -> pure Nothing
    cheapFieldsOnly call scope body =
      case body of
        ExTyLam binder inner -> ExTyLam binder <$> cheapFieldsOnly call (extendBinder scope binder) inner
        ExLam binder inner -> ExLam binder <$> cheapFieldsOnly call (extendBinder scope binder) inner
        ExCast inner coercion -> (`ExCast` coercion) <$> cheapFieldsOnly call scope inner
        _ -> do
          let (headExpr, conArgs) = collectSpine body
              field value
                | isSelectingValue (spArity (spFixed env)) value = Just value
                | call, isTopLevelCall value = Just value
                | otherwise = do
                    ty <- exprType scope value
                    -- An unlifted field must run before the constructor
                    -- returns, even when the alternative does not use it.
                    guard (isLiftedType scope ty)
                    Just expensiveField
          rebuildSpine headExpr <$> traverse (traverse field) conArgs
    peel binds body args =
      case (body, args) of
        (ExTyLam binder inner, Left ty : rest) -> peel binds (substTypeExpr (Map.singleton (binderName binder) ty) inner) rest
        (ExLam binder inner, Right argument : rest)
          | isTrivial argument -> peel binds (substExpr (Map.singleton (binderName binder) argument) inner) rest
          | otherwise -> peel (Bind binder argument : binds) inner rest
        (ExLam {}, []) -> Nothing
        (ExTyLam {}, []) -> Nothing
        (ExCast inner coercion, []) -> do
          (binds', con, types, fields, innerCasts) <- peel binds inner []
          Just (binds', con, types, fields, innerCasts <> [coercion])
        _ ->
          case collectSpine body of
            (ExVar con, conArgs)
              | isConstructorName con,
                null args ->
                  Just (reverse binds, con, lefts conArgs, rights conArgs, [])
            _ -> Nothing

-- | The field of a known newtype dictionary under the cast by the axiom of
-- its class. This is 'knownConstructor' for the dictionary of a class with
-- one method and no superclass. The dictionary is a known value, a local
-- dictionary of a known call, or a call of a known dictionary function.
-- Its body casts the field with the symmetry of the axiom, and the two
-- casts cancel. The copy takes the field only when the field is cheap, so
-- the selection does no work again.
knownNewtypeDictionary :: Simpl -> Expr -> Coercion -> SimplM (Maybe Expr)
knownNewtypeDictionary env expr coercion =
  case castChain coercion of
    CoAxiom axiom _ : _
      | "$ax$Dict$" `T.isPrefixOf` nameText axiom,
        (ExVar name, args) <- collectSpine expr ->
          case known name args of
            Just (body, callArgs) -> do
              copy <- freshenExpr body
              case peel [] copy callArgs of
                Just (binds, dictionary)
                  | cheap (any isRight callArgs) dictionary -> do
                      modify' (\st -> st {ssKnownUsed = ssKnownUsed st + 1})
                      pure (Just (foldr ExLet (ExCast dictionary coercion) binds))
                _ -> pure Nothing
            Nothing -> pure Nothing
    _ -> pure Nothing
  where
    known name args
      | Just body <- Map.lookup name (scopedEntries (spLocals env)) = Just (body, args)
      | Just body <- knownTop env name = Just (body, args)
      | null args,
        Just rhs <- Map.lookup name (spLocalDictionaries env),
        (ExVar function, callArgs) <- collectSpine rhs,
        Just body <- knownTop env function =
          Just (body, callArgs)
      | otherwise = Nothing
    -- The copy keeps the cast of the body, and the cast of the selection
    -- cancels it.
    peel binds body args =
      case (body, args) of
        (ExTyLam binder inner, Left ty : rest) -> peel binds (substTypeExpr (Map.singleton (binderName binder) ty) inner) rest
        (ExLam binder inner, Right argument : rest)
          | isTrivial argument -> peel binds (substExpr (Map.singleton (binderName binder) argument) inner) rest
          | otherwise -> peel (Bind binder argument : binds) inner rest
        (ExCast _ (CoSym (CoAxiom axiom _)), [])
          | "$ax$Dict$" `T.isPrefixOf` nameText axiom -> Just (reverse binds, body)
        _ -> Nothing
    cheap call (ExCast field _) =
      isCheapValue (spArity (spFixed env)) field || (call && isTopLevelCall field)
    cheap _ _ = False

-- | A call of a top-level function whose arguments are cheap values, such
-- as a method worker applied to a dictionary.
--
-- An argument can also select a field of an atom. A dictionary function
-- gives its superclass field the superclass of its argument in this form:
-- the instance of 'Monad' for @StateT s m@ builds its 'Applicative' field
-- from the 'Functor' that it selects out of the 'Monad' of @m@.
isTopLevelCall :: Expr -> Bool
isTopLevelCall expr =
  case collectSpine expr of
    (ExVar name, args@(_ : _)) ->
      not (isConstructorName name)
        && isTopName name
        && all (either (const True) isFieldSelection) args
    _ -> False

-- | An atom, or a field of an atom that one-alternative cases select.
-- A copy of it does no work again: each case only reads a field of a
-- value that an update shares.
isFieldSelection :: Expr -> Bool
isFieldSelection expr =
  case expr of
    ExCase scrutinee Nothing (Alt (AltData _) [] _ rhs NE.:| []) -> isFieldSelection scrutinee && isFieldSelection rhs
    _ -> isTrivial expr

-- | A cheap value, under type abstractions and lets that select fields
-- of atoms. A method of a dictionary function can take this form: the
-- instance of 'Applicative' for @ReaderT r m@ selects 'pure' of @m@ and
-- then gives a lambda. A copy of the value repeats only the selections.
isSelectingValue :: Map Name Int -> Expr -> Bool
isSelectingValue arities expr =
  case expr of
    ExTyLam _ body -> isSelectingValue arities body
    ExLet (Bind _ rhs) body -> isFieldSelection rhs && isSelectingValue arities body
    _ -> isCheapValue arities expr

-- | The types of the existential binders of a constructor application: the
-- type arguments that the result type of the constructor does not fix.
existentialTypes :: TypeEnv -> Name -> [Type] -> Maybe [Type]
existentialTypes env con types = do
  conType <- lookupHeaderType env con
  let (foralls, result) = splitForAlls env conType
      free = freeTypeVariables result
  if length foralls /= length types
    then Nothing
    else Just [ty | (binder, ty) <- zip foralls types, binderName binder `Set.notMember` free]

matchesLiteral :: Literal -> AltCon -> Bool
matchesLiteral literal con =
  case (con, literal) of
    (AltLit (LitInt _ left), LitInt _ right) -> left == right
    (AltLit (LitChar _ left), LitChar _ right) -> left == right
    (AltLit (LitAddr _ left), LitAddr _ right) -> left == right
    _ -> False
