{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | Dictionary specialization for local loops and top-level functions.
--
-- The type checker generalizes a local function without a signature, so
-- a loop in a @where@ clause that uses a class method gets a type
-- parameter and a dictionary parameter:
--
-- > go : ∀a. $Dict$Storable a → ForeignPtr a → [a] → IO ()
-- > go = Λa. λ$d. λp. λxs. ... $d ... go @a $d p' xs' ...
-- >
-- > go @Word8 $fStorableWord8 p xs
--
-- Each recursive call passes the parameters on unchanged, and the one
-- call from outside gives a constant dictionary. The method selection in
-- the body stays a selection from a parameter, which is an unknown call
-- at each iteration. This pass copies such a function once for each
-- distinct static prefix that its calls give:
--
-- > $sgo : ForeignPtr Word8 → [Word8] → IO ()
-- > $sgo = λp. λxs. ... $fStorableWord8 ... $sgo p' xs' ...
-- >
-- > $sgo p xs
--
-- The dictionary is then a known constructor in the body, and the
-- simplifier resolves the selection to the instance method.
--
-- A local function without recursion gets the same copies. The type
-- checker generalizes it in the same way, and when it is too large to
-- inline at each call, its body otherwise keeps the dictionary parameter.
--
-- The static prefix of a binding is its leading type parameters and the
-- value parameters that follow them while their type is a dictionary.
-- A binding is specialised when it is alone in its group, has a
-- dictionary parameter, passes its own dictionaries on in every recursive
-- call (see 'recursiveAliases' for a parameter given to another slot, and
-- 'staticParameters' for a type that the recursion changes), and is
-- applied to its whole prefix at every call from outside. The
-- prefix that a call gives has to be in scope where the binding is: a
-- type variable or a dictionary that a case between the two binds cannot
-- move to the binding. A dictionary argument that is not a variable is
-- bound once before the copy, so the copy does not build it again on
-- each iteration. At most 'specialisationLimit' distinct prefixes get a
-- copy; a binding with more stays as it is.
module Aihc.Fc.Specialise
  ( SpecialiseReport (..),
    specialiseProgram,
    specialiseTopProgram,
  )
where

import Aihc.Fc.Lint (lintExpr, lintType)
import Aihc.Fc.Name
import Aihc.Fc.Simplify (isDictionaryType, isTrivial)
import Aihc.Fc.Size (exprSize, programSize)
import Aihc.Fc.Subst (freshenExprFrom, substExpr, substTypeExpr)
import Aihc.Fc.Syntax
import Aihc.Fc.Tidy (tidyProgram)
import Aihc.Fc.Traverse (mapSubexpressions)
import Aihc.Fc.TypeOf (extendBinders, kindsEqual, substType, substTypes, typeEnvFromProgram)
import Aihc.Fc.Views (collectSpine, exprMentionsAny, freeTypeVariables, isClosedApplication, maxLocalUnique)
import Aihc.Resolve (PackageId)
import Aihc.Tc.Types (Unique (..))
import Aihc.Util.Occurrences qualified as Occurrences
import Aihc.Util.Parallel (parallelMap)
import Control.Applicative ((<|>))
import Control.Monad (zipWithM)
import Control.DeepSeq (NFData (..))
import Control.Monad.Trans.State.Strict (State, get, modify', put, runState, state)
import Data.Either (isRight, lefts, rights)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Monoid (Sum (..))
import Data.MonoidMap (MonoidMap)
import Data.MonoidMap qualified as MonoidMap
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | What the pass did.
data SpecialiseReport = SpecialiseReport
  { -- | Bindings that got specialized copies.
    reportSpecialisedBindings :: !Int,
    -- | Copies made, one for each distinct static prefix.
    reportCopies :: !Int,
    -- | Calls that now name a copy.
    reportRewrittenCalls :: !Int
  }
  deriving (Eq, Show)

instance Semigroup SpecialiseReport where
  SpecialiseReport a b c <> SpecialiseReport d e f = SpecialiseReport (a + d) (b + e) (c + f)

-- | The fields are strict, so the normal form is the weak head normal form.
instance NFData SpecialiseReport where
  rnf report = report `seq` ()

instance Monoid SpecialiseReport where
  mempty = SpecialiseReport 0 0 0

-- | The most distinct static prefixes a binding gets copies for.
specialisationLimit :: Int
specialisationLimit = 4

-- | The most nodes of a copy of a top-level function. The author of a
-- function with an @INLINABLE@ pragma asks for copies in the modules that
-- call it, so such a function can be larger. The folds of @Seq@ have about
-- 280 nodes.
copySizeLimit :: ValDecl -> Int
copySizeLimit declaration =
  case valInline declaration of
    InlineWhenUseful _ -> 512
    _ -> 256

type Arg = Either Type Expr

-- | A fresh unique for each new binder, and the report so far.
type SpecM = State (Int, SpecialiseReport)

-- | Specialise every local function of the program that is alone in its
-- group, recursive or not.
specialiseProgram :: Program -> (Program, SpecialiseReport)
specialiseProgram program =
  let -- Each declaration gets its own supply from the same start. The
      -- tidy at the end gives the same names as one supply for all.
      supply = maxLocalUnique program + 1
      walkDecl decl =
        let (decl', (_, declReport)) = runState (onDecl decl) (supply, mempty)
         in (decl', declReport)
      walked = parallelMap walkDecl (programDecls program)
      decls = map fst walked
      report = foldMap snd walked
   in -- A pass that makes no copy leaves each body as it is, so it does
      -- not tidy the program again.
      if report == mempty then (program, report) else (tidyProgram program {programDecls = decls}, report)
  where
    onDecl decl =
      case decl of
        DeclVal declaration -> do
          body <- specialiseExpr Set.empty (valBody declaration)
          pure (DeclVal declaration {valBody = body})
        _ -> pure decl

-- | Specialize closed dictionary calls to top-level functions. Keep the
-- generic declarations for calls that do not match a selected prefix.
-- Each function gets at most four copies. Each copy costs at most 256
-- nodes. The total allowance is one quarter of the input size, or 32
-- nodes for a small program. Three rounds expose calls in new copies.
-- The pipeline runs this pass before the final fusion and worker/wrapper passes.
--
-- A copy is made for all the types and dictionaries of the prefix. When
-- the calls of a function give more distinct prefixes than the copies
-- that it can still get, its copies are made for the types that the
-- dictionaries name, see 'dictionaryTypes'.
specialiseTopProgram :: PackageId -> Home -> Program -> (Program, SpecialiseReport)
specialiseTopProgram primPackage home program =
  let initial = TopState (maxLocalUnique program + 1) names Map.empty MonoidMap.empty Set.empty allowance mempty Map.empty
      (decls, final) = runState (rounds 3 (programDecls program) >>= partialRounds 2) initial
      -- A copy has the location of its original.
      origins =
        Map.fromList
          ( [(copy, original) | ((original, _), copy) <- Map.toList (topCopies final)]
              <> [(copy, original) | (PartialKey original _ _ _, copy) <- Map.toList (topPartial final)]
          )
      locations = inheritLocations origins (programLocations program)
   in if topReport final == mempty then (program, topReport final) else (tidyProgram program {programDecls = decls, programLocations = locations}, topReport final)
  where
    names = Set.fromList [valName declaration | DeclVal declaration <- programDecls program]
    allowance = max 32 (programSize primPackage program `div` 4)
    env = typeEnvFromProgram primPackage program
    -- Dictionary producers remain shared inputs. Their specialization would
    -- change the keys of calls that consume those dictionaries.
    candidates = Map.fromList [(valName declaration, (declaration, prefix, inner)) | DeclVal declaration <- programDecls program, Just (prefix, inner) <- [staticPrefix (valBody declaration)], Just result <- [instantiate (valType declaration) (map (TyVar . binderName) (prefixTypes prefix)) (length (prefixDictionaries prefix))], not (isDictionaryType result)]
    -- A walk changes only the calls of the candidates and finds only these
    -- calls. A body that names no candidate thus needs no walk.
    onCaller :: (Monad m) => (Expr -> m Expr) -> Decl -> m Decl
    onCaller action = onValue (\body -> if exprMentionsAny candidateNames body then action body else pure body)
    -- The calls of the candidates in all the bodies.
    callsIn :: (Map.Map Name Binder -> Map.Map Name Expr -> Expr -> [Arg] -> found -> found) -> found -> [Decl] -> found
    callsIn action = List.foldl' caller
      where
        caller found decl =
          case decl of
            DeclVal declaration
              | exprMentionsAny candidateNames (valBody declaration) -> foldCalls action found (valBody declaration)
            _ -> found
    candidateNames = Map.keysSet candidates
    rounds :: Int -> [Decl] -> State TopState [Decl]
    rounds 0 decls = pure decls
    rounds remaining decls = do
      current <- get
      let full = callsIn (const (collect (const False))) MonoidMap.empty decls
          -- A function whose new prefixes do not fit its remaining copies
          -- gets copies for the types that its dictionaries name.
          crowded =
            MonoidMap.nonNullKeys
              ( MonoidMap.filterWithKey
                  (\name count -> count + MonoidMap.get name (topCounts current) > Sum specialisationLimit)
                  (Occurrences.count [name | (key@(name, _), _) <- MonoidMap.toList full, Map.notMember key (topCopies current)])
              )
          reduced = topReduced current <> crowded
          -- Without a reduced function, a second walk finds the same calls.
          calls
            | Set.null reduced = full
            | otherwise = callsIn (const (collect (`Set.member` reduced))) MonoidMap.empty decls
          requests = List.sortOn (\(key, count) -> (negate count, key)) (MonoidMap.toList calls)
          unseen = filter (\(key, _) -> Map.notMember key (topCopies current)) requests
      put current {topReduced = reduced}
      copies <- concat <$> mapM (makeCopy . fst) unseen
      if null copies
        then pure decls
        else do
          rewritten <- mapM (onCaller (walkCalls rewrite)) (decls <> copies)
          rounds (remaining - 1) rewritten
    collect :: (Name -> Bool) -> Map.Map Name Expr -> Expr -> [Arg] -> MonoidMap (Name, [Arg]) (Sum Int) -> MonoidMap (Name, [Arg]) (Sum Int)
    collect reduced aliases function arguments found =
      case function of
        ExVar name
          | Just (_, prefix, _) <- Map.lookup name candidates,
            let count = prefixLength prefix,
            length arguments >= count,
            let key = staticArguments (staticTypes (reduced name) prefix) prefix (map (fmap (substExpr aliases)) (take count arguments)),
            staticKey Set.empty key ->
              MonoidMap.adjust (+ 1) (name, key) found
        _ -> found
    makeCopy :: (Name, [Arg]) -> State TopState [Decl]
    makeCopy key@(name, arguments) = do
      current <- get
      case Map.lookup name candidates of
        Just (declaration, prefix, inner)
          | MonoidMap.get name (topCounts current) < Sum specialisationLimit,
            -- A key with fewer types than the prefix is for the types that
            -- the dictionaries name.
            let static = staticTypes (length (lefts arguments) < length (prefixTypes prefix)) prefix,
            Just copyType <- instantiateStatic static prefix (valType declaration) (lefts arguments) -> do
              let types = Map.fromList (zip (map binderName static) (lefts arguments))
                  -- A let preserves lazy dictionary evaluation and prevents
                  -- substitution from duplicating an argument inside a copy.
                  bound = zip (prefixDictionaries prefix) (rights arguments)
                  substitutions = Map.fromList [(binderName binder, argument) | (binder, argument) <- bound, isTrivial argument]
                  lets = [(binder, argument) | (binder, argument) <- bound, not (isTrivial argument)]
                  -- The type parameters that are not in the key stay
                  -- parameters of the copy.
                  kept = [binder {binderType = substTypes types (binderType binder)} | binder <- prefixTypes prefix, binderName binder `notElem` map binderName static]
                  body = foldr ExTyLam (substTypeExpr types (foldr (\(binder, argument) rest -> ExLet (Bind binder argument) rest) (substExpr substitutions inner) lets)) kept
                  cost = 1 + exprSize env body
              if cost > copySizeLimit declaration || cost > topBudget current
                then pure []
                else do
                  let copyName = freshTopName home (topNames current) name 0
                      (body', supply) = freshenExprFrom (topSupply current) body
                      first = MonoidMap.nullKey name (topCounts current)
                  put
                    current
                      { topSupply = supply,
                        topNames = Set.insert copyName (topNames current),
                        topCopies = Map.insert key copyName (topCopies current),
                        topCounts = MonoidMap.adjust (+ 1) name (topCounts current),
                        topBudget = topBudget current - cost,
                        topReport = topReport current <> SpecialiseReport (if first then 1 else 0) 1 0
                      }
                  pure [DeclVal declaration {valVis = Private, valName = copyName, valType = copyType, valBody = body'}]
        _ -> pure []
    -- A call takes the copy for all its types when there is one, and
    -- else the copy for the types that its dictionaries name.
    rewrite :: Map.Map Name Expr -> Expr -> [Arg] -> State TopState Expr
    rewrite aliases function arguments = do
      current <- get
      case function of
        ExVar name
          | Just (_, prefix, _) <- Map.lookup name candidates,
            let count = prefixLength prefix,
            length arguments >= count,
            let given = map (fmap (substExpr aliases)) (take count arguments)
                copyFor reduced = (,) reduced <$> Map.lookup (name, staticArguments (staticTypes reduced prefix) prefix given) (topCopies current),
            Just (reduced, copy) <- copyFor False <|> copyFor True -> do
              modify' (\st -> st {topReport = topReport st <> SpecialiseReport 0 0 1})
              pure (rebuildCall (ExVar copy) (keptArguments (staticTypes reduced prefix) prefix (take count arguments) <> drop count arguments))
        _ -> pure (rebuildCall function arguments)
    -- A call whose dictionary arguments are static up to the type
    -- variables of the caller gets a copy too. The copy fixes the static
    -- dictionaries and the types that they name, takes the type variables
    -- of the caller as its first type parameters, and keeps the other
    -- type and dictionary parameters. An instance method that calls a
    -- default method with its own dictionary is such a call:
    --
    -- > $cnewArray = Λs i. λ$dIx. $dmnewArray @(STUArray s) @Int @(ST s) @i ($fMArraySTUArray @s) $dIx
    --
    -- The copy knows the instance, so the simplifier resolves the methods
    -- of the dictionary, and the monad of the default method is known.
    -- A call whose key is closed is the business of 'rounds'.
    partialRounds :: Int -> [Decl] -> State TopState [Decl]
    partialRounds 0 decls = pure decls
    partialRounds remaining decls = do
      current <- get
      let found = callsIn partialCollect Map.empty decls
          unseen = [(key, binders) | (key, (binders, _)) <- List.sortOn (\(key, (_, count)) -> (negate count, key)) (Map.toList found), Map.notMember key (topPartial current)]
      copies <- concat <$> mapM (uncurry makePartialCopy) unseen
      if null copies
        then pure decls
        else do
          rewritten <- mapM (onCaller (walkCallsTyped partialRewrite)) (decls <> copies)
          partialRounds (remaining - 1) rewritten
    partialCollect :: Map.Map Name Binder -> Map.Map Name Expr -> Expr -> [Arg] -> Map.Map PartialKey ([Binder], Int) -> Map.Map PartialKey ([Binder], Int)
    partialCollect typeScope aliases function arguments found =
      case partialCall typeScope aliases function arguments of
        Just (key, binders, _) -> Map.insertWith (\_ (old, count) -> (old, count + 1)) key (binders, 1) found
        Nothing -> found
    partialRewrite :: Map.Map Name Binder -> Map.Map Name Expr -> Expr -> [Arg] -> State TopState Expr
    partialRewrite typeScope aliases function arguments = do
      current <- get
      case partialCall typeScope aliases function arguments of
        Just (key, _, actual)
          | Just copy <- Map.lookup key (topPartial current),
            ExVar name <- function,
            Just (_, prefix, _) <- Map.lookup name candidates -> do
              let PartialKey _ mask _ _ = key
                  count = prefixLength prefix
                  (typeArguments, dictionaryArguments) = splitAt (length (prefixTypes prefix)) (take count arguments)
                  determined = partialDetermined prefix mask
                  keptTypes = [argument | (binder, argument) <- zip (prefixTypes prefix) typeArguments, binderName binder `Set.notMember` determined]
                  keptDictionaries = [argument | (False, argument) <- zip mask dictionaryArguments]
              modify' (\st -> st {topReport = topReport st <> SpecialiseReport 0 0 1})
              pure (rebuildCall (ExVar copy) (map (Left . TyVar) actual <> keptTypes <> keptDictionaries <> drop count arguments))
        _ -> pure (rebuildCall function arguments)
    -- The key of a partial copy for a call, the binders of the canonical
    -- type variables, and the type variables of the caller in the order of
    -- the canonical ones.
    partialCall :: Map.Map Name Binder -> Map.Map Name Expr -> Expr -> [Arg] -> Maybe (PartialKey, [Binder], [Name])
    partialCall typeScope aliases function arguments = do
      ExVar name <- Just function
      (_, prefix, _) <- Map.lookup name candidates
      let typeCount = length (prefixTypes prefix)
          count = prefixLength prefix
      True <- Just (length arguments >= count)
      let (typeArguments, dictionaryArguments) = splitAt typeCount (take count arguments)
      types <- mapM (either Just (const Nothing)) typeArguments
      dictionaries <- mapM (either (const Nothing) (Just . substExpr aliases)) dictionaryArguments
      -- A closed call is the business of the closed copies.
      False <- Just (staticKey Set.empty (map Left types <> map Right dictionaries))
      let mask = map isClosedApplication dictionaries
      True <- Just (or mask)
      let determined = partialDetermined prefix mask
          content =
            [Left argument | (binder, argument) <- zip (prefixTypes prefix) types, binderName binder `Set.member` determined]
              <> [Right argument | (True, argument) <- zip mask dictionaries]
      named <- concat <$> mapM argumentTypeVariables content
      -- The kind of a variable can name a variable that the content does
      -- not name. The binder of that variable comes first.
      -- Visit each variable only one time, because kinds can share variables.
      let kindVariables variable = foldMap (typeVariablesInOrder . binderType) (Map.lookup variable typeScope)
          visit found variable
            | variable `elem` found = found
            | otherwise = variable : foldl' visit found (kindVariables variable)
          variables = reverse (foldl' visit [] named)
      kinds <- mapM (\variable -> binderType <$> Map.lookup variable typeScope) variables
      let canonical = [Name ("$t" <> T.pack (show index)) SortTypeVariable (OriginLocal (Unique (negate (index + 1)))) | index <- [0 .. length variables - 1]]
          renaming = Map.fromList (zip variables (map TyVar canonical))
          rename = either (Left . substTypes renaming) (Right . substTypeExpr renaming)
          binders = zipWith Binder canonical (map (substTypes renaming) kinds)
          canonicalContent = map rename content
      -- Evidence of the caller can refine a variable kind, for example with
      -- @k ~ Type@. A copy does not have that evidence. A call gets no copy
      -- when its arguments are ill-kinded without it. Only a kind that
      -- names a variable can need such evidence.
      let copyEnv = extendBinders env binders
          closedKinds = all (Set.null . freeTypeVariables . binderType) binders
          determinedBinders = [binder | binder <- prefixTypes prefix, binderName binder `Set.member` determined]
          fixedTypes = zip determinedBinders (lefts canonicalContent)
          fixedSubst = Map.fromList [(binderName binder, argument) | (binder, argument) <- fixedTypes]
          hasKind (binder, argument) = either (const False) (kindsEqual copyEnv (substTypes fixedSubst (binderType binder))) (lintType copyEnv argument)
      True <- Just (closedKinds || (all hasKind fixedTypes && all (isRight . lintExpr copyEnv) (rights canonicalContent)))
      pure (PartialKey name mask (map binderType binders) canonicalContent, binders, variables)
    makePartialCopy :: PartialKey -> [Binder] -> State TopState [Decl]
    makePartialCopy key@(PartialKey name mask _ content) binders = do
      current <- get
      case Map.lookup name candidates of
        Just (declaration, prefix, inner)
          | MonoidMap.get name (topCounts current) < Sum specialisationLimit,
            let determined = partialDetermined prefix mask
                determinedBinders = [binder | binder <- prefixTypes prefix, binderName binder `Set.member` determined]
                (typeContent, dictionaryContent) = splitAt (length determinedBinders) content
                typeSubst = Map.fromList (zip (map binderName determinedBinders) (lefts typeContent))
                kept = [binder {binderType = substTypes typeSubst (binderType binder)} | binder <- prefixTypes prefix, binderName binder `Set.notMember` determined]
                keptDictionaries = [binder {binderType = substTypes typeSubst (binderType binder)} | (False, binder) <- zip mask (prefixDictionaries prefix)]
                fixed = zip [binder | (True, binder) <- zip mask (prefixDictionaries prefix)] (rights dictionaryContent)
                substitutions = Map.fromList [(binderName binder, argument) | (binder, argument) <- fixed, isTrivial argument]
                lets = [(binder, argument) | (binder, argument) <- fixed, not (isTrivial argument)]
                inside = substTypeExpr typeSubst (foldr (\(binder, argument) rest -> ExLet (Bind binder argument) rest) (substExpr substitutions inner) lets)
                body = foldr ExTyLam (foldr ExTyLam (foldr ExLam inside keptDictionaries) kept) binders
                cost = 1 + exprSize env body,
            Just instantiated <- instantiatePartial prefix determined (lefts typeContent) mask (valType declaration),
            cost <= copySizeLimit declaration,
            cost <= topBudget current -> do
              let copyName = freshTopName home (topNames current) name 0
                  (body', supply) = freshenExprFrom (topSupply current) body
                  first = MonoidMap.nullKey name (topCounts current)
              put
                current
                  { topSupply = supply,
                    topNames = Set.insert copyName (topNames current),
                    topPartial = Map.insert key copyName (topPartial current),
                    topCounts = MonoidMap.adjust (+ 1) name (topCounts current),
                    topBudget = topBudget current - cost,
                    topReport = topReport current <> SpecialiseReport (if first then 1 else 0) 1 0
                  }
              pure [DeclVal declaration {valVis = Private, valName = copyName, valType = foldr TyForAll instantiated binders, valBody = body'}]
        _ -> pure []

-- | The type parameters of a prefix that the fixed dictionaries of a
-- partial copy name. See 'prefixVariables'.
partialDetermined :: Prefix -> [Bool] -> Set Name
partialDetermined prefix mask =
  prefixVariables prefix [binder | (True, binder) <- zip mask (prefixDictionaries prefix)]

-- | The type parameters of a prefix that the types of some dictionary
-- parameters name, and the ones that the kinds of these parameters name.
-- A copy that fixes a type parameter must also fix the parameters of its
-- kind.
prefixVariables :: Prefix -> [Binder] -> Set Name
prefixVariables prefix dictionaries =
  -- The kind of a parameter names only parameters in front of it.
  foldr addKind named (prefixTypes prefix) `Set.intersection` Set.fromList (map binderName (prefixTypes prefix))
  where
    named = Set.unions (map (freeTypeVariables . binderType) dictionaries)
    addKind binder found
      | binderName binder `Set.member` found = found <> freeTypeVariables (binderType binder)
      | otherwise = found

-- | The local type variables of an argument of a partial key, in the order
-- they first occur. 'Nothing' for an argument that a partial key does not
-- take.
argumentTypeVariables :: Arg -> Maybe [Name]
argumentTypeVariables argument =
  case argument of
    Left ty -> Just (typeVariablesInOrder ty)
    Right expr -> exprVariables expr
  where
    exprVariables expr =
      case expr of
        ExVar _ -> Just []
        ExTyApp function ty -> (<> typeVariablesInOrder ty) <$> exprVariables function
        ExApp function inner -> (<>) <$> exprVariables function <*> exprVariables inner
        _ -> Nothing

-- | The local type variables of a type, in the order they first occur.
typeVariablesInOrder :: Type -> [Name]
typeVariablesInOrder = List.nub . go Set.empty
  where
    go bound ty =
      case ty of
        TyVar name
          | Set.member name bound -> []
          | isLocalName name -> [name]
          | otherwise -> []
        TyCon _ -> []
        TyLit _ _ -> []
        TyApp function argument -> go bound function <> go bound argument
        TyFun left right argument result -> concatMap (go bound) [left, right, argument, result]
        TyForAll binder body -> go bound (binderType binder) <> go (Set.insert (binderName binder) bound) body
        TyExists binder body -> go bound (binderType binder) <> go (Set.insert (binderName binder) bound) body
        TyEq left right -> go bound left <> go bound right

-- | The type of a partial copy without the quantifiers of the canonical
-- type variables: the type of the function at the fixed types, with the
-- other quantifiers kept, and without the arrows of the fixed
-- dictionaries.
instantiatePartial :: Prefix -> Set Name -> [Type] -> [Bool] -> Type -> Maybe Type
instantiatePartial prefix determined = go (prefixTypes prefix)
  where
    go binders types mask ty =
      case (binders, ty) of
        (parameter : rest, TyForAll binder body)
          | binderName parameter `Set.member` determined,
            argument : more <- types ->
              go rest more mask (substType (binderName binder) argument body)
          | binderName parameter `Set.member` determined -> Nothing
          | otherwise -> TyForAll binder <$> go rest types mask body
        ([], _) | null types -> arrows mask ty
        _ -> Nothing
    arrows mask ty =
      case (mask, ty) of
        ([], _) -> Just ty
        (True : rest, TyFun _ _ _ result) -> arrows rest result
        (False : rest, TyFun left right argument result) -> TyFun left right argument <$> arrows rest result
        _ -> Nothing

-- | 'walkCalls' with the type binders in scope at each call.
walkCallsTyped :: (Monad m) => (Map.Map Name Binder -> Map.Map Name Expr -> Expr -> [Arg] -> m Expr) -> Expr -> m Expr
walkCallsTyped action = go Map.empty Map.empty
  where
    go types aliases expr = case expr of
      ExVar {} -> pure expr
      ExLit {} -> pure expr
      ExCoercion {} -> pure expr
      ExApp {} -> spine types aliases expr
      ExTyApp {} -> spine types aliases expr
      ExLam binder body -> ExLam binder <$> go types (forget [binder] aliases) body
      ExTyLam binder body -> ExTyLam binder <$> go (Map.insert (binderName binder) binder types) (forget [binder] aliases) body
      ExLet (Bind binder rhs) body -> do
        rhs' <- go types aliases rhs
        let argument = substExpr aliases rhs'
            inner = forget [binder] aliases
            next
              | isDictionaryType (binderType binder), staticKey Set.empty [Right argument] = Map.insert (binderName binder) argument inner
              | otherwise = inner
        ExLet (Bind binder rhs') <$> go types next body
      -- The value binder does not become an alias of the package.
      ExUnpack typeBinder binder package body -> do
        package' <- go types aliases package
        ExUnpack typeBinder binder package' <$> go (Map.insert (binderName typeBinder) typeBinder types) (forget [typeBinder, binder] aliases) body
      ExRec binds body -> do
        let inner = forget (map bindBinder binds) aliases
        ExRec <$> mapM (\(Bind binder rhs) -> Bind binder <$> go types inner rhs) binds <*> go types inner body
      ExCase scrutinee binder alternatives -> do
        let inner = forget (maybe [] pure binder) aliases
            onAlt alternative = do
              let altTypes = List.foldl' (\scope typeBinder -> Map.insert (binderName typeBinder) typeBinder scope) types (altTypeBinders alternative)
              rhs <- go altTypes (forget (altTypeBinders alternative <> altBinders alternative) inner) (altRhs alternative)
              pure alternative {altRhs = rhs}
        ExCase <$> go types aliases scrutinee <*> pure binder <*> traverse onAlt alternatives
      ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> go types aliases scrutinee
      ExCast body coercion -> (`ExCast` coercion) <$> go types aliases body
      ExPack package witness payload -> ExPack package witness <$> go types aliases payload
      ExForeignCall call types' arguments -> ExForeignCall call types' <$> mapM (go types aliases) arguments
    spine types aliases expr = do
      let (function, arguments) = collectSpine expr
      function' <- go types aliases function
      arguments' <- mapM (traverse (go types aliases)) arguments
      action types aliases function' arguments'
    forget binders aliases = foldr (Map.delete . binderName) aliases binders

-- | State shared by all rounds, so each limit applies to the whole pass.
data TopState = TopState
  { topSupply :: Int,
    topNames :: Set Name,
    topCopies :: Map.Map (Name, [Arg]) Name,
    topCounts :: MonoidMap Name (Sum Int),
    -- | The functions whose copies are for the types that their
    -- dictionaries name.
    topReduced :: Set Name,
    topBudget :: Int,
    topReport :: SpecialiseReport,
    -- | The copies for calls whose static dictionaries name type
    -- variables of the caller. See 'partialRounds'.
    topPartial :: Map.Map PartialKey Name
  }

-- | The key of a copy for a call whose dictionary arguments are static up
-- to the type variables of the caller: the function, which dictionary
-- slots the copy fixes, the kinds of the type variables of the caller, and
-- the type and dictionary arguments of those slots. The type variables have
-- canonical names. Without the kinds, a call at @f a@ with
-- @f : Natural -> Type@ would take the copy for @f : Type -> Type@.
data PartialKey = PartialKey !Name ![Bool] ![Type] ![Arg]
  deriving (Eq, Ord)

-- | The type parameters of a prefix that a copy is made for: all of them,
-- or with 'True' the ones that a dictionary parameter names. The other
-- type parameters stay parameters of the copy, so that the calls of a
-- function such as @pBind@ at many result types share one copy for each
-- dictionary.
staticTypes :: Bool -> Prefix -> [Binder]
staticTypes reduced prefix
  | reduced = dictionaryTypes prefix
  | otherwise = prefixTypes prefix

-- | The type parameters of a prefix that a dictionary parameter names.
dictionaryTypes :: Prefix -> [Binder]
dictionaryTypes prefix =
  [binder | binder <- prefixTypes prefix, Set.member (binderName binder) named]
  where
    named = prefixVariables prefix (prefixDictionaries prefix)

-- | The arguments of a call for the given static types and the
-- dictionaries of a prefix: the key of a top-level copy.
staticArguments :: [Binder] -> Prefix -> [Arg] -> [Arg]
staticArguments static prefix arguments =
  [argument | (binder, argument) <- zip (prefixTypes prefix) arguments, binderName binder `elem` names]
    <> drop (length (prefixTypes prefix)) arguments
  where
    names = map binderName static

-- | The type arguments of a call for the type parameters that a top-level
-- copy keeps: the ones that are not static.
keptArguments :: [Binder] -> Prefix -> [Arg] -> [Arg]
keptArguments static prefix arguments =
  [argument | (binder, argument) <- zip (prefixTypes prefix) arguments, binderName binder `notElem` names]
  where
    names = map binderName static

-- | The type of a top-level copy: the type of the function at the static
-- types of the prefix, with the other quantifiers kept and without the
-- arrows of the dictionaries. The quantifiers of the type and the type
-- lambdas of the body are in the same order.
instantiateStatic :: [Binder] -> Prefix -> Type -> [Type] -> Maybe Type
instantiateStatic static prefix ty0 = go ty0 (prefixTypes prefix)
  where
    names = map binderName static
    go ty binders types =
      case (ty, binders) of
        (TyForAll binder body, parameter : rest)
          | binderName parameter `elem` names,
            argument : more <- types ->
              go (substType (binderName binder) argument body) rest more
          | binderName parameter `elem` names -> Nothing
          | otherwise -> TyForAll binder <$> go body rest types
        (_, []) | null types -> instantiate ty [] (length (prefixDictionaries prefix))
        _ -> Nothing

-- | Select a name that no value declaration uses.
freshTopName :: Home -> Set Name -> Name -> Int -> Name
freshTopName home used original index =
  let candidate = derivedTopName home original ("$s" <> nameText original <> "_" <> T.pack (show index))
   in if Set.member candidate used
        then freshTopName home used original (index + 1)
        else candidate

onValue :: (Monad m) => (Expr -> m Expr) -> Decl -> m Decl
onValue action (DeclVal declaration) = do
  body <- action (valBody declaration)
  pure (DeclVal declaration {valBody = body})
onValue _ declaration = pure declaration

-- | Visit complete call spines once. Track closed dictionary aliases so
-- recursive calls can reuse a copy with a compound dictionary argument.
walkCalls :: (Monad m) => (Map.Map Name Expr -> Expr -> [Arg] -> m Expr) -> Expr -> m Expr
walkCalls action = go Map.empty
  where
    go aliases expr = case expr of
      ExVar {} -> pure expr
      ExLit {} -> pure expr
      ExCoercion {} -> pure expr
      ExApp {} -> spine aliases expr
      ExTyApp {} -> spine aliases expr
      ExLam binder body -> ExLam binder <$> go (forget [binder] aliases) body
      ExTyLam binder body -> ExTyLam binder <$> go (forget [binder] aliases) body
      ExLet (Bind binder rhs) body -> do
        rhs' <- go aliases rhs
        let argument = substExpr aliases rhs'
            inner = forget [binder] aliases
            next
              | isDictionaryType (binderType binder), staticKey Set.empty [Right argument] = Map.insert (binderName binder) argument inner
              | otherwise = inner
        ExLet (Bind binder rhs') <$> go next body
      -- The value binder does not become an alias of the package.
      ExUnpack typeBinder binder package body -> do
        package' <- go aliases package
        ExUnpack typeBinder binder package' <$> go (forget [typeBinder, binder] aliases) body
      ExRec binds body -> do
        let inner = forget (map bindBinder binds) aliases
        ExRec <$> mapM (\(Bind binder rhs) -> Bind binder <$> go inner rhs) binds <*> go inner body
      ExCase scrutinee binder alternatives -> do
        let inner = forget (maybe [] pure binder) aliases
            onAlt alternative = do
              rhs <- go (forget (altTypeBinders alternative <> altBinders alternative) inner) (altRhs alternative)
              pure alternative {altRhs = rhs}
        ExCase <$> go aliases scrutinee <*> pure binder <*> traverse onAlt alternatives
      ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> go aliases scrutinee
      ExCast body coercion -> (`ExCast` coercion) <$> go aliases body
      ExPack package witness payload -> ExPack package witness <$> go aliases payload
      ExForeignCall call types arguments -> ExForeignCall call types <$> mapM (go aliases) arguments
    spine aliases expr = do
      let (function, arguments) = collectSpine expr
      function' <- go aliases function
      arguments' <- mapM (traverse (go aliases)) arguments
      action aliases function' arguments'
    forget binders aliases = foldr (Map.delete . binderName) aliases binders

-- | Visit the calls that 'walkCalls' and 'walkCallsTyped' visit, in the
-- same order, to find something. The walk makes no new expression.
foldCalls :: (Map.Map Name Binder -> Map.Map Name Expr -> Expr -> [Arg] -> found -> found) -> found -> Expr -> found
foldCalls action = go Map.empty Map.empty
  where
    go types aliases !found expr = case expr of
      ExVar {} -> found
      ExLit {} -> found
      ExCoercion {} -> found
      ExApp {} -> spine types aliases found expr
      ExTyApp {} -> spine types aliases found expr
      ExLam binder body -> go types (forget binder aliases) found body
      ExTyLam binder body -> go (Map.insert (binderName binder) binder types) (forget binder aliases) found body
      ExLet (Bind binder rhs) body ->
        let argument = substExpr aliases rhs
            inner = forget binder aliases
            next
              | isDictionaryType (binderType binder), staticKey Set.empty [Right argument] = Map.insert (binderName binder) argument inner
              | otherwise = inner
         in go types next (go types aliases found rhs) body
      ExUnpack typeBinder binder package body ->
        go (Map.insert (binderName typeBinder) typeBinder types) (forget binder (forget typeBinder aliases)) (go types aliases found package) body
      ExRec binds body ->
        let inner = List.foldl' (flip (forget . bindBinder)) aliases binds
         in go types inner (List.foldl' (\current bind -> go types inner current (bindRhs bind)) found binds) body
      ExCase scrutinee binder alternatives ->
        let inner = foldl' (flip forget) aliases binder
            onAlt current alternative =
              go
                (List.foldl' (\scope typeBinder -> Map.insert (binderName typeBinder) typeBinder scope) types (altTypeBinders alternative))
                (List.foldl' (flip forget) (List.foldl' (flip forget) inner (altTypeBinders alternative)) (altBinders alternative))
                current
                (altRhs alternative)
         in foldl' onAlt (go types aliases found scrutinee) alternatives
      ExAbsurd scrutinee _ -> go types aliases found scrutinee
      ExCast body _ -> go types aliases found body
      ExPack _ _ payload -> go types aliases found payload
      ExForeignCall _ _ arguments -> List.foldl' (go types aliases) found arguments
    spine types aliases found expr =
      let (function, arguments) = collectSpine expr
          inside = List.foldl' (\current -> either (const current) (go types aliases current)) (go types aliases found function) arguments
       in action types aliases function arguments inside
    forget = Map.delete . binderName

rebuildCall :: Expr -> [Arg] -> Expr
rebuildCall = List.foldl' (\function argument -> either (ExTyApp function) (ExApp function) argument)

-- | Walk an expression with the local names in scope at each point, and
-- specialise each recursive group after its parts.
specialiseExpr :: Set Name -> Expr -> SpecM Expr
specialiseExpr scope expr =
  case expr of
    ExVar {} -> pure expr
    ExLit {} -> pure expr
    ExCoercion {} -> pure expr
    ExApp function argument -> ExApp <$> specialiseExpr scope function <*> specialiseExpr scope argument
    ExTyApp function ty -> (`ExTyApp` ty) <$> specialiseExpr scope function
    ExLam binder body -> ExLam binder <$> specialiseExpr (bind binder scope) body
    ExTyLam binder body -> ExTyLam binder <$> specialiseExpr (bind binder scope) body
    ExLet (Bind binder rhs) body -> do
      rhs' <- specialiseExpr scope rhs
      body' <- specialiseExpr (bind binder scope) body
      specialiseBinding False scope (Bind binder rhs') body'
    -- The package is not a function, thus it gets no copy.
    ExUnpack typeBinder binder package body ->
      ExUnpack typeBinder binder <$> specialiseExpr scope package <*> specialiseExpr (bind binder (bind typeBinder scope)) body
    ExRec binds body -> do
      let inner = List.foldl' (flip (bind . bindBinder)) scope binds
      binds' <- mapM (\(Bind binder rhs) -> Bind binder <$> specialiseExpr inner rhs) binds
      body' <- specialiseExpr inner body
      case binds' of
        [one] -> specialiseBinding True scope one body'
        _ -> pure (ExRec binds' body')
    ExCase scrutinee binder alternatives -> do
      scrutinee' <- specialiseExpr scope scrutinee
      let withBinder = foldl' (flip bind) scope binder
          onAlt alternative = do
            let altScope = List.foldl' (flip bind) withBinder (altTypeBinders alternative <> altBinders alternative)
            rhs <- specialiseExpr altScope (altRhs alternative)
            pure alternative {altRhs = rhs}
      ExCase scrutinee' binder <$> mapM onAlt alternatives
    ExAbsurd scrutinee resultType -> (`ExAbsurd` resultType) <$> specialiseExpr scope scrutinee
    ExCast body coercion -> (`ExCast` coercion) <$> specialiseExpr scope body
    ExPack package witness payload -> ExPack package witness <$> specialiseExpr scope payload
    ExForeignCall call types arguments -> ExForeignCall call types <$> mapM (specialiseExpr scope) arguments
  where
    bind binder = Set.insert (binderName binder)

-- | Specialise one binding that is alone in its group, when its calls
-- permit it. The flag tells whether the group is recursive. A local
-- function without recursion gets copies too: the type checker generalizes
-- it in the same way, and a copy that is too large to inline at each call
-- otherwise keeps a dictionary parameter. The scope is the one at the
-- group, without the binding.
specialiseBinding :: Bool -> Set Name -> Bind -> Expr -> SpecM Expr
specialiseBinding isRecursive scope binding@(Bind binder rhs) body =
  case plan of
    Nothing -> pure (group binding body)
    Just (prefix, static, inner, calls, keys) -> do
      copies <- mapM (makeCopy prefix static inner) keys
      let names = Map.fromList [(key, binderName (bindBinder copy)) | (key, _, copy) <- copies]
          choose arguments = (names Map.! staticArguments static prefix arguments, keptArguments static prefix arguments)
          body' = rewriteCalls name (prefixLength prefix) choose body
          wrap (_, lets, copy) rest = foldr ExLet (group copy rest) lets
      state (\(supply, report) -> ((), (supply, report <> SpecialiseReport 1 (length copies) (length calls))))
      pure (foldr wrap body' copies)
  where
    group one rest = if isRecursive then ExRec [one] rest else ExLet one rest
    name = binderName binder
    plan = do
      (prefix, inner) <- staticPrefix rhs
      let count = prefixLength prefix
      recursive <- if isRecursive then occurrences name count inner else Just []
      static <- staticParameters prefix recursive
      aliases <- concat <$> mapM (recursiveAliases prefix static) recursive
      calls <- occurrences name count body
      if null calls then Nothing else Just ()
      let given = map (staticArguments static prefix) calls
      if all (staticKey scope) given then Just () else Nothing
      if all (\call -> all (\(slot, source) -> call !! slot == call !! source) aliases) calls then Just () else Nothing
      let keys = List.nub given
      if length keys <= specialisationLimit then Just () else Nothing
      types <- mapM (instantiateStatic static prefix (binderType binder) . lefts) keys
      pure (prefix, static, inner, calls, zip keys types)
    makeCopy prefix static inner (key, copyType) = do
      let typeSubst = Map.fromList (zip (map binderName static) (lefts key))
          kept = [parameter {binderType = substTypes typeSubst (binderType parameter)} | parameter <- prefixTypes prefix, parameter `notElem` static]
      copyName <- fresh name {nameText = derivedLocalText "$s" (nameText name)}
      bound <- mapM bindDictionary (zip (prefixDictionaries prefix) (rights key))
      let valueSubst = Map.fromList [(binderName dictionary, replacement) | (dictionary, replacement, _) <- bound]
          lets = [Bind (Binder bindName (substTypes typeSubst (binderType dictionary))) argument | (dictionary, ExVar bindName, Just argument) <- bound]
          recursed = rewriteCalls name (prefixLength prefix) (\arguments -> (copyName, keptArguments static prefix arguments)) inner
      copyBody <- freshen (foldr ExTyLam recursed kept)
      let copy = Bind (Binder copyName copyType) (substExpr valueSubst (substTypeExpr typeSubst copyBody))
      pure (key, lets, copy)
    -- A trivial argument goes into the copy as it is. Any other argument
    -- is bound once before the copy, so the copy does not build it again
    -- on each iteration.
    -- A coercion goes into the coercions of the copy, so it is never bound.
    bindDictionary (dictionary, argument)
      | isTrivial argument = pure (dictionary, argument, Nothing)
      | ExCoercion {} <- argument = pure (dictionary, argument, Nothing)
      | otherwise = do
          bindName <- fresh (binderName dictionary)
          pure (dictionary, ExVar bindName, Just argument)

-- | The leading type parameters of a function and the dictionary
-- parameters that follow them, with the body under them.
data Prefix = Prefix
  { prefixTypes :: [Binder],
    prefixDictionaries :: [Binder]
  }

prefixLength :: Prefix -> Int
prefixLength prefix = length (prefixTypes prefix) + length (prefixDictionaries prefix)

-- | Whether a type is an equality, the type of a coercion parameter.
isEqualityType :: Type -> Bool
isEqualityType ty =
  case ty of
    TyEq {} -> True
    _ -> False

-- | The type parameters of a prefix that each recursive call passes on
-- unchanged. The others stay parameters of the copy. The fold over the
-- spine of a @Seq@ is such a loop: it calls itself at the type of its
-- nodes, and with the same monoid.
--
-- > foldMapTree @m @(Node a) $dMonoid (foldMapNode f) middle
--
-- 'Nothing' when a dictionary or the kind of a parameter that stays the
-- same names a type parameter that changes.
staticParameters :: Prefix -> [[Arg]] -> Maybe [Binder]
staticParameters prefix recursive
  | any (`Set.member` changed) (Set.toList fixedNames) = Nothing
  | otherwise = Just static
  where
    unchanged (slot, parameter) = all (\arguments -> arguments !! slot == Left (TyVar (binderName parameter))) recursive
    static = [parameter | (slot, parameter) <- zip [0 ..] (prefixTypes prefix), unchanged (slot, parameter)]
    changed = Set.fromList [binderName parameter | parameter <- prefixTypes prefix, parameter `notElem` static]
    fixedNames = prefixVariables prefix (prefixDictionaries prefix) <> foldMap (freeTypeVariables . binderType) static

-- | Which parameter a recursive call gives for each slot of the prefix.
-- A static type slot has to get its own type variable, and another type
-- slot can get each type. A dictionary slot can get
-- any dictionary parameter: the type checker gives a loop one parameter
-- for each constraint it collects, with the same class more than once,
-- and the recursive call then gives the first parameter of a class for
-- every slot of that class. The pairs of a slot and the parameter it gets
-- are the aliases of the call. A copy is right when every call from
-- outside gives the two slots of each alias the same argument.
-- 'Nothing' when a slot gets anything else.
recursiveAliases :: Prefix -> [Binder] -> [Arg] -> Maybe [(Int, Int)]
recursiveAliases prefix static = zipWithM alias [0 ..]
  where
    staticNames = map binderName static
    types = map binderName (prefixTypes prefix)
    dictionaries = map binderName (prefixDictionaries prefix)
    alias slot argument =
      case argument of
        Left ty
          | slot < length types, types !! slot `notElem` staticNames || ty == TyVar (types !! slot) -> Just (slot, slot)
        Right (ExVar variable)
          | slot >= length types, Just source <- List.elemIndex variable dictionaries -> Just (slot, length types + source)
        Right (ExCoercion (CoVar variable))
          | slot >= length types, Just source <- List.elemIndex variable dictionaries -> Just (slot, length types + source)
        _ -> Nothing

-- | Peel the static prefix off a right-hand side. 'Nothing' when there is
-- no dictionary parameter, because a copy at a type alone changes no code.
--
-- A parameter of an equality is part of the prefix too. The type checker
-- gives a local binding such a parameter when it abstracts over a part of
-- an equality that it cannot solve, as in @PrimState m ~ s@ next to the
-- dictionaries of @m@. A copy gets the coercion of the call in its place.
staticPrefix :: Expr -> Maybe (Prefix, Expr)
staticPrefix rhs =
  let (types, afterTypes) = peelTypes rhs
      (dictionaries, inner) = peelDictionaries afterTypes
   in if not (any (isDictionaryType . binderType) dictionaries) then Nothing else Just (Prefix types dictionaries, inner)
  where
    peelTypes expr =
      case expr of
        ExTyLam binder body -> let (more, rest) = peelTypes body in (binder : more, rest)
        _ -> ([], expr)
    peelDictionaries expr =
      case expr of
        ExLam binder body
          | isDictionaryType (binderType binder) || isEqualityType (binderType binder) ->
              let (more, rest) = peelDictionaries body in (binder : more, rest)
        _ -> ([], expr)

-- | The first arguments of every call of a name, or 'Nothing' when some
-- occurrence of the name is not a call with that many arguments.
occurrences :: Name -> Int -> Expr -> Maybe [[Arg]]
occurrences target count = go
  where
    go expr =
      case expr of
        ExVar name
          | name == target -> if count == 0 then Just [[]] else Nothing
          | otherwise -> Just []
        ExLit {} -> Just []
        ExCoercion {} -> Just []
        ExApp {} -> spine expr
        ExTyApp {} -> spine expr
        ExLam _ body -> go body
        ExTyLam _ body -> go body
        ExLet (Bind _ rhs) body -> (<>) <$> go rhs <*> go body
        ExRec binds body -> concat <$> mapM go (map bindRhs binds <> [body])
        ExCase scrutinee _ (NE.toList -> alternatives) -> (<>) <$> go scrutinee <*> (concat <$> mapM (go . altRhs) alternatives)
        ExAbsurd scrutinee _ -> go scrutinee
        ExCast body _ -> go body
        ExPack _ _ payload -> go payload
        ExUnpack _ _ package body -> (<>) <$> go package <*> go body
        ExForeignCall _ _ arguments -> concat <$> mapM go arguments
    spine expr =
      let (function, arguments) = collectSpine expr
          inArguments = concat <$> mapM (either (const (Just [])) go) arguments
       in case function of
            ExVar name
              | name == target ->
                  if length arguments >= count then (take count arguments :) <$> inArguments else Nothing
            _ -> (<>) <$> go function <*> inArguments

-- | Replace every call of a name that gives at least the prefix by a call
-- of the name chosen for the prefix. The call then starts with the
-- arguments of the prefix that the copy keeps.
rewriteCalls :: Name -> Int -> ([Arg] -> (Name, [Arg])) -> Expr -> Expr
rewriteCalls target count choose = go
  where
    go expr =
      case expr of
        ExApp {} -> spine expr
        ExTyApp {} -> spine expr
        _ -> mapSubexpressions go expr
    spine expr =
      let (function, arguments) = collectSpine expr
          arguments' = map (fmap go) arguments
       in case function of
            ExVar name
              | name == target,
                length arguments >= count ->
                  let (chosen, kept) = choose (take count arguments)
                   in rebuild (ExVar chosen) (kept <> drop count arguments')
            _ -> rebuild (go function) arguments'
    rebuild = List.foldl' (\function argument -> either (ExTyApp function) (ExApp function) argument)

-- | Whether every name a prefix uses is in scope at the binding. A type
-- constructor or a top-level value always is; a local name has to be in
-- the set. A dictionary argument is an application of dictionaries to
-- types and dictionaries, under casts; any other shape is not static.
staticKey :: Set Name -> [Arg] -> Bool
staticKey scope = all static
  where
    static argument =
      case argument of
        Left ty -> typeStatic ty
        Right expr -> exprStatic expr
    exprStatic expr =
      case expr of
        ExVar name -> nameStatic name
        ExTyApp function ty -> exprStatic function && typeStatic ty
        ExApp function argument -> exprStatic function && exprStatic argument
        ExCast body coercion -> exprStatic body && coercionStatic coercion
        ExPack package witness payload -> exprStatic payload && typeStatic package && typeStatic witness
        ExCoercion coercion -> coercionStatic coercion
        _ -> False
    nameStatic name = isTopName name || Set.member name scope
    typeStatic ty = all nameStatic (Set.toList (freeTypeVariables ty))
    coercionStatic coercion =
      case coercion of
        CoVar name -> nameStatic name
        CoRefl ty -> typeStatic ty
        CoSym inner -> coercionStatic inner
        CoTrans left right -> coercionStatic left && coercionStatic right
        CoApp left right -> coercionStatic left && coercionStatic right
        CoFun left right -> coercionStatic left && coercionStatic right
        CoForAll binder body -> typeStatic (binderType binder) && coercionStatic body
        CoNth _ inner -> coercionStatic inner
        CoLeft inner -> coercionStatic inner
        CoRight inner -> coercionStatic inner
        CoKind inner -> coercionStatic inner
        CoTyConApp _ inners -> all coercionStatic inners
        CoAxiom _ types -> all typeStatic types

-- | The type of a copy: the type of the binding at the types of the
-- prefix, without the arrows of its dictionaries. 'Nothing' when the
-- type does not show the quantifiers and arrows of the prefix.
instantiate :: Type -> [Type] -> Int -> Maybe Type
instantiate ty types dictionaries =
  case (ty, types) of
    (TyForAll binder body, argument : rest) -> instantiate (substType (binderName binder) argument body) rest dictionaries
    (_, []) | dictionaries == 0 -> Just ty
    (TyFun _ _ _ result, []) -> instantiate result [] (dictionaries - 1)
    _ -> Nothing

fresh :: Name -> SpecM Name
fresh name = state (\(supply, report) -> (name {nameOrigin = OriginLocal (Unique supply)}, (supply + 1, report)))

freshen :: Expr -> SpecM Expr
freshen expr = state (\(supply, report) -> let (copy, supply') = freshenExprFrom supply expr in (copy, (supply', report)))
