
-- | The occurrences in one body that do not apply a result closure at most
-- once.
module Aihc.Fc.Arity.Occurrence
  ( Version (..),
    Body,
    OneShotKey (..),
    localCandidates,
    occurrenceViolations,
    isParameter,
  )
where

import Aihc.Fc.Arity.JoinPoint (foldValueArguments, joinBody, joinVerdicts, spine, valueCount)
import Aihc.Fc.Arity.Type (Env (..), manifestArity, typeArityExceeds)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Traverse (anySubexpression, foldMapSubexpressions)
import Aihc.Fc.Views (exprMentionsAny)
import Control.DeepSeq (NFData (..))
import Data.Either (rights)
import Data.List (foldl')
import Data.List qualified as List
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set

-- | How often a path runs an expression: zero times, once, or more.
data Count = Zero | One | Many
  deriving (Eq, Ord, Show)

addCount :: Count -> Count -> Count
addCount Zero count = count
addCount count Zero = count
addCount _ _ = Many

-- | The two versions of the body of a candidate. In the one-shot version,
-- the result lambdas are one-shot. The shared version is the body as it
-- is. A value that is not a candidate has the shared version only.
data Version = OnceVersion | SharedVersion
  deriving (Eq, Ord, Show)

instance NFData Version where
  rnf version = version `seq` ()

-- | A version of the body of a top-level value.
type Body = (Name, Version)

-- | A fact that the analysis assumes until an occurrence breaks it. A body
-- calls the one-shot version of a candidate, a local function in a body
-- has one-shot results, or a value parameter of a version of a top-level
-- function applies each value that it gets at most once, for values that
-- need that number of arguments before their result. The result of a
-- body is a position only, and no occurrence breaks it.
data OneShotKey
  = UsesOnce !Body !Name
  | LocalValue !Body !Name
  | Parameter !Body !Int !Int
  | BodyResult !Body
  deriving (Eq, Ord, Show)

instance NFData OneShotKey where
  rnf key =
    case key of
      UsesOnce body name -> rnf body `seq` rnf name
      LocalValue body name -> rnf body `seq` rnf name
      Parameter body _ _ -> rnf body
      BodyResult body -> rnf body

-- | Where an expression stands. In the tail of a value of the set, a
-- lambda is a lambda of the result of that value.
data Position = Tail !OneShotKey | Applied | Inner
  deriving (Eq, Show)

-- | The local functions in the body of a top-level value whose types show
-- more arrows than their lambdas.
localCandidates :: Env -> Name -> Expr -> [(Name, Name)]
localCandidates env owner = go
  where
    go expr =
      case expr of
        ExLet bind inner -> here bind <> go (bindRhs bind) <> go inner
        ExRec binds inner -> foldMap here binds <> foldMap (go . bindRhs) binds <> go inner
        _ -> foldMapSubexpressions go expr
    here bind = [(owner, binderName (bindBinder bind)) | isLocalCandidate env bind]

-- | Whether a local binding is a lambda whose type shows more arrows than
-- its lambdas.
isLocalCandidate :: Env -> Bind -> Bool
isLocalCandidate env bind =
  let manifest = manifestArity env (bindRhs bind)
   in manifest > 0 && typeArityExceeds env (binderType (bindBinder bind)) manifest

-- | The keys with an occurrence in a body that 'oneShotResults' does not
-- accept, and the parameters that the body gives a partial application
-- to. Without a parameter, the walk checks the body of a top-level value.
-- With a parameter, it checks only the occurrences of that parameter, for
-- a value that needs the given number of arguments.
occurrenceViolations :: Env -> Map Name Int -> Set Name -> Set OneShotKey -> Body -> Maybe (Int, Int) -> Expr -> (Set OneShotKey, Set OneShotKey)
occurrenceViolations env arities candidates rejected self parameter body =
  case parameter of
    Nothing -> foundKeys (walk Map.empty (Tail (BodyResult self)) (afterManifest body) nothingFound)
    Just (position, needed) ->
      case drop position (valueBinders body) of
        binder : _
          -- A closure: each path of the body applies it at most once.
          | needed == 0 ->
              let (once, asked) = appliedOnce 1 (Tail (BodyResult self)) (binderName binder) (afterManifest body)
               in (if once then Set.empty else Set.singleton (Parameter self position needed), asked)
          | otherwise ->
              let Found violations asked = walk (Map.singleton (binderName binder) (Parameter self position needed, needed)) (Tail (BodyResult self)) (afterManifest body) nothingFound
               in (Set.filter isParameter violations, asked)
        [] -> (Set.singleton (Parameter self position needed), Set.empty)
  where
    -- A candidate whose one-shot version this body calls, a local function
    -- of the set, a parameter that the walk checks, or a local partial
    -- application of one of them, with its key and the number of
    -- arguments that the manifest lambdas still need.
    candidate aliases name
      | Just found' <- Map.lookup name aliases = Just found'
      | Set.member name candidates,
        accepted (UsesOnce self name) =
          Just (UsesOnce self name, arity name)
      | otherwise = Nothing
    -- The version of a top-level function that this body calls.
    calledBody function
      | Set.member function candidates && accepted (UsesOnce self function) = (function, OnceVersion)
      | otherwise = (function, SharedVersion)
    accepted key = Set.notMember key rejected
    walkAll aliases position exprs acc = List.foldl' (flip (walk aliases position)) acc exprs
    walk aliases position expr acc =
      case spine expr of
        (ExVar name, arguments)
          | Just (key, needed) <- candidate aliases name ->
              let ok =
                    valueCount arguments > needed
                      || (valueCount arguments <= needed && isResultTail position)
               in walkArguments aliases name arguments (if ok then acc else violate key acc)
        (ExVar name, arguments) -> walkArguments aliases name arguments acc
        (function, arguments@(_ : _)) -> walkAll aliases Inner (rights arguments) (walk aliases Inner function acc)
        _ -> case expr of
          ExLet bind inner ->
            let binder = binderName (bindBinder bind)
                rhs = bindRhs bind
                (acc', aliases') = case spine (uncast rhs) of
                  -- A partial application that the manifest lambdas still
                  -- need arguments for does no work. Each use of its
                  -- binder is a use of the value with those arguments.
                  (ExVar name, arguments)
                    | Just (key, needed) <- candidate aliases name,
                      valueCount arguments < needed ->
                        (walkArguments aliases name arguments acc, Map.insert binder (key, needed - valueCount arguments) aliases)
                  (ExVar name, arguments)
                    | Just (key, needed) <- candidate aliases name,
                      valueCount arguments == needed ->
                        let (once, asked) = appliedOnce 1 position binder inner
                         in (walkArguments aliases name arguments (if once then askAll asked acc else violate key acc), aliases)
                  _
                    | Just (joinBody', over) <- joinBody verdicts binder rhs inner ->
                        let joinPosition = if over then Applied else position
                            -- A join point returns what the let returns.
                            -- Its results are one-shot only where the
                            -- result of the let is.
                            shared = if isLocalCandidate env bind && not (isResultTail joinPosition) then violate (localKey bind) acc else acc
                         in (walk aliases joinPosition joinBody' shared, aliases)
                    | isLocalCandidate env bind -> local aliases bind acc
                    -- A value that the body applies at most once: each
                    -- closure that a tail of the right side gives is
                    -- applied at most once.
                    | positional aliases rhs,
                      (True, asked) <- appliedOnce 1 position binder inner ->
                        (walk aliases Applied rhs (askAll asked acc), aliases)
                    | otherwise -> (walk aliases Inner rhs acc, aliases)
             in walk aliases' position inner acc'
          ExUnpack _ _ package inner -> walk aliases position inner (walk aliases Inner package acc)
          ExRec binds inner ->
            let members = [bind | bind <- binds, isLocalCandidate env bind, accepted (localKey bind)]
                aliases' = List.foldl' (\current bind -> Map.insert (binderName (bindBinder bind)) (localKey bind, manifestArity env (bindRhs bind)) current) aliases members
                rhsResult current bind
                  | bind `elem` members = walk aliases' (Tail (localKey bind)) (afterManifest (bindRhs bind)) current
                  | otherwise = walk aliases' Inner (bindRhs bind) current
             in walk aliases' position inner (List.foldl' rhsResult acc binds)
          -- A strict let of a value that the body applies at most once:
          -- each closure that a tail of the scrutinee gives is applied at
          -- most once.
          ExCase scrutinee (Just binder) (Alt AltDefault [] [] rhs NE.:| [])
            | positional aliases scrutinee,
              (True, asked) <- appliedOnce 1 position (binderName binder) rhs ->
                walk aliases position rhs (walk aliases Applied scrutinee (askAll asked acc))
          ExCase scrutinee _ alternatives -> walkAll aliases position (map altRhs (NE.toList alternatives)) (walk aliases Inner scrutinee acc)
          ExCast inner _ -> walk aliases position inner acc
          -- The code that opens a package can apply the payload more than
          -- once. Thus, the payload is not in the tail.
          ExPack _ _ inner -> walk aliases Inner inner acc
          ExTyLam _ inner -> walk aliases position inner acc
          -- A result lambda of a value of the set is entered at most once,
          -- and its body is in the tail of the value too.
          ExLam _ inner -> walk aliases (if isResultTail position then position else Inner) inner acc
          ExAbsurd scrutinee _ -> walk aliases Inner scrutinee acc
          ExForeignCall _ _ arguments -> walkAll aliases Inner arguments acc
          _ -> acc
    -- Whether the walk of an expression can find another violation in
    -- the 'Applied' position than in the 'Inner' position: the expression
    -- names a candidate or an alias, or it binds a name of its own. Else
    -- the walk finds the same violations in the two positions, and it
    -- asks about the same parameters, other than the parameters that a
    -- let or a case of the expression asks about.
    --
    -- The walk asks 'appliedOnce' about the binder of a let only when the
    -- right-hand side is such an expression. That question walks the body
    -- of the let, and in a chain of n lets the n walks were quadratic. The
    -- instance of @Read@ that is derived for a type of n constructors has
    -- such a chain. A parameter that the question asks about changes no
    -- result, because each walk that reads the key of a parameter also
    -- asks about it.
    positional aliases = go
      where
        go expr =
          case expr of
            ExVar name -> isJust (candidate aliases name)
            ExLet {} -> True
            ExUnpack {} -> True
            ExRec {} -> True
            _ -> anySubexpression go expr
    -- A local function of the set: its body is in the tail of the
    -- function, and each use of its binder is a use of the function.
    local aliases bind acc
      | accepted key = (walk aliases (Tail key) (afterManifest (bindRhs bind)) acc, Map.insert (binderName (bindBinder bind)) (key, manifestArity env (bindRhs bind)) aliases)
      | otherwise = (walk aliases Inner (bindRhs bind) acc, aliases)
      where
        key = localKey bind
    localKey bind = LocalValue self (binderName (bindBinder bind))
    -- An argument of a top-level function that is a partial application of
    -- a candidate is accepted when the parameter at its position is in the
    -- set for the missing arguments.
    walkArguments aliases function arguments acc0 = foldValueArguments step acc0 arguments
      where
        step acc index argument =
          case spine (uncast argument) of
            (ExVar name, inner)
              | Just (key, needed) <- candidate aliases name,
                valueCount inner < needed,
                index < Map.findWithDefault 0 function arities ->
                  let asked = Parameter (calledBody function) index (needed - valueCount inner)
                   in walkAll aliases Inner (rights inner) (if accepted asked then ask asked acc else violate key acc)
              -- A closure that a call of a top-level function with its
              -- manifest arguments gets is applied as that function
              -- applies the parameter.
              | Just (key, needed) <- candidate aliases name,
                valueCount inner == needed,
                Just asked <- closureParameter function (valueCount arguments) index ->
                  walkAll aliases Inner (rights inner) (if accepted asked then ask asked acc else violate key acc)
            -- A lambda that a top-level function gets is applied as that
            -- function applies the parameter. Its body is in the tail of
            -- the parameter when the parameter is in the set for the
            -- lambdas of the argument.
            (ExLam {}, [])
              | Just manifest <- Map.lookup function arities,
                index < manifest,
                let asked = Parameter (calledBody function) index (manifestArity env argument),
                accepted asked ->
                  walk aliases (Tail asked) (afterManifest argument) (ask asked acc)
            _ -> walk aliases Inner argument acc
    arity name = Map.findWithDefault 0 name arities
    isResultTail position = case position of
      Tail key -> case key of
        BodyResult (_, version) -> version == OnceVersion
        _ -> accepted key
      Applied -> True
      Inner -> False
    -- Whether each path applies the binder at most once, and every use
    -- applies it, with the parameters that such a use gives the binder to.
    appliedOnce = appliedOnceWith True
    -- With 'False', a let in the walk does not ask whether its own binder
    -- is applied once. This keeps the walk of nested lets from growing
    -- with the depth of the nesting.
    appliedOnceWith deep needed position binder inner =
      let Occ count applied asked = occurrences deep (Map.singleton binder needed) position inner (Occ Zero True Set.empty)
       in (count <= One && applied, asked)
    -- The occurrences of the targets, added to the count, the flag and the
    -- parameters in hand. Each target has the number of arguments that a
    -- use must give it outside a result tail. The count of a part that a
    -- case alternative or a lambda bounds starts from zero, so that the
    -- part can set it.
    occurrences deep targets position expr acc@(Occ countIn appliedIn askedIn) =
      case spine expr of
        (ExVar name, arguments)
          | Just needed <- Map.lookup name targets ->
              let Occ count applied asked = occurrencesAll deep targets (rights arguments) acc
                  -- A use in a result tail gives the binder to a caller
                  -- that applies the result at most once.
                  used = valueCount arguments >= needed || isResultTail position
               in Occ (addCount One count) (applied && used) asked
        (ExVar name, arguments) -> foldValueArguments (\current index argument -> given name (valueCount arguments) index argument current) acc arguments
        (function, arguments@(_ : _)) -> occurrencesAll deep targets (rights arguments) (occurrences deep targets Inner function acc)
        _ -> case expr of
          ExLet bind inner ->
            let binder = binderName (bindBinder bind)
                rhs = bindRhs bind
                visible = Map.delete binder targets
             in case joinBody verdicts binder rhs inner of
                  Just (joinBody', over) ->
                    occurrences deep visible position inner (occurrences deep targets (if over then Applied else position) joinBody' acc)
                  Nothing
                    -- A value that the body applies at most once gives
                    -- each closure of a tail of its right side to one
                    -- application, as in 'walk'.
                    | not deep || Map.member binder targets || not (mentionsTargets [rhs]) -> occurrences deep visible position inner (occurrences deep targets Inner rhs acc)
                    | (True, asked) <- appliedOnceWith False 1 position binder inner ->
                        let Occ count applied asked' = occurrences deep targets Applied rhs acc
                         in occurrences deep visible position inner (Occ count applied (Set.union asked asked'))
                    | otherwise -> occurrences deep visible position inner (occurrences deep targets Inner rhs acc)
          ExUnpack _ binder package inner ->
            occurrences deep (Map.delete (binderName binder) targets) position inner (occurrences deep targets Inner package acc)
          ExRec binds inner ->
            let visible = List.foldl' (flip (Map.delete . binderName . bindBinder)) targets binds
                Occ count applied asked = occurrencesAll deep visible (map bindRhs binds) (Occ Zero True askedIn)
             in if count == Zero
                  then occurrences deep visible position inner (Occ countIn (appliedIn && applied) asked)
                  else case linearGroup deep visible binds askedIn of
                    Just (members, asked') -> occurrences deep (Map.union visible members) position inner (Occ countIn appliedIn asked')
                    Nothing -> occurrences deep visible position inner (Occ (addCount countIn Many) (appliedIn && applied) asked)
          ExCase scrutinee caseBinder alternatives ->
            let visible = maybe targets (\named -> Map.delete (binderName named) targets) caseBinder
                Occ count0 applied0 asked0 = occurrences deep targets Inner scrutinee acc
                branch (Occ best appliedAll asked) alternative =
                  let Occ count applied asked' = occurrences deep (List.foldl' (flip (Map.delete . binderName)) visible (altBinders alternative)) position (altRhs alternative) (Occ Zero True asked)
                   in Occ (max best count) (appliedAll && applied) asked'
                Occ count1 applied1 asked1 = List.foldl' branch (Occ Zero True asked0) (NE.toList alternatives)
             in Occ (addCount count0 count1) (applied0 && applied1) asked1
          ExCast inner _ -> occurrences deep targets position inner acc
          ExPack _ _ inner -> occurrences deep targets Inner inner acc
          ExTyLam _ inner -> occurrences deep targets position inner acc
          ExLam lambda inner ->
            let Occ count applied asked = occurrences deep (Map.delete (binderName lambda) targets) Inner inner (Occ Zero True askedIn)
             in Occ (addCount countIn (if isResultTail position || count == Zero then count else Many)) (appliedIn && applied) asked
          ExAbsurd scrutinee _ -> occurrences deep targets Inner scrutinee acc
          ExForeignCall _ _ arguments -> occurrencesAll deep targets arguments acc
          _ -> acc
      where
        mentionsTargets = any (exprMentionsAny (Map.keysSet targets))
        -- A target itself as an argument of a call of a top-level
        -- function with its manifest arguments is one use, when the
        -- function applies its parameter at most once.
        given function count index argument current@(Occ countNow appliedNow askedNow)
          | ExVar name <- uncast argument,
            Map.lookup name targets == Just 1,
            Just asked <- closureParameter function count index =
              Occ (addCount countNow One) (appliedNow && accepted asked) (Set.insert asked askedNow)
          | otherwise = occurrences deep targets Inner argument current
    occurrencesAll deep targets exprs acc = List.foldl' (flip (occurrences deep targets Inner)) acc exprs
    -- A recursive group of local functions with one-shot results, whose
    -- right sides use the targets only in a chain. On each path of a right
    -- side, the result closure applies at most one target or calls at most
    -- one function of the group, and only in its tail:
    --
    -- > let rest = ... in rec { go = λx. let next = case .. of { 0 → go (x + 1); _ → rest } in λacc. next acc } in go 0
    --
    -- Then each application of a result of the group applies the targets
    -- at most once, and each use of a function of the group in the body of
    -- the group is a use of the targets. The result has the functions of
    -- the group as new targets, with the parameters that the walk asks
    -- about.
    linearGroup deep targets binds askedIn
      | all (isLocalCandidate env) binds,
        all (accepted . localKey) binds =
          let members = Map.fromList [(binderName (bindBinder bind), manifestArity env (bindRhs bind) + 1) | bind <- binds]
              chained = Map.union targets members
              check (Just asked) bind =
                let Occ count applied asked' = occurrences deep chained (Tail (localKey bind)) (afterManifest (bindRhs bind)) (Occ Zero True asked)
                 in if count <= One && applied then Just asked' else Nothing
              check Nothing _ = Nothing
           in (,) members <$> List.foldl' check (Just askedIn) binds
      | otherwise = Nothing
    -- The parameter that a call of a top-level function with its manifest
    -- arguments gives a closure to.
    closureParameter function count index
      | Just manifest <- Map.lookup function arities,
        count >= manifest,
        index < manifest =
          Just (Parameter (calledBody function) index 0)
      | otherwise = Nothing
    verdicts = joinVerdicts body

-- | The start of a walk. The walk threads the violations and the
-- parameters it asks about through the expression, and adds to them as it
-- finds them.
nothingFound :: Found
nothingFound = Found Set.empty Set.empty

-- | The violations and the parameters that a walk found.
foundKeys :: Found -> (Set OneShotKey, Set OneShotKey)
foundKeys (Found violations asked) = (violations, asked)

-- | Add a violation.
violate :: OneShotKey -> Found -> Found
violate key (Found violations asked) = Found (Set.insert key violations) asked

-- | Add a parameter that the walk asks about.
ask :: OneShotKey -> Found -> Found
ask key (Found violations asked) = Found violations (Set.insert key asked)

-- | Add parameters that the walk asks about.
askAll :: Set OneShotKey -> Found -> Found
askAll keys (Found violations asked) = Found violations (Set.union asked keys)

-- | Whether a key is for a parameter of a function.
isParameter :: OneShotKey -> Bool
isParameter key = case key of
  Parameter {} -> True
  _ -> False

-- | The expression under its manifest lambdas, through casts.
afterManifest :: Expr -> Expr
afterManifest expr =
  case expr of
    ExTyLam _ inner -> afterManifest inner
    ExLam _ inner -> afterManifest inner
    ExCast inner _ -> afterManifest inner
    _ -> expr

-- | The binders of the manifest value lambdas, through casts.
valueBinders :: Expr -> [Binder]
valueBinders expr =
  case expr of
    ExTyLam _ inner -> valueBinders inner
    ExLam binder inner -> binder : valueBinders inner
    ExCast inner _ -> valueBinders inner
    _ -> []

-- | A cast has no run-time content.
uncast :: Expr -> Expr
uncast expr = case expr of
  ExCast inner _ -> uncast inner
  _ -> expr

-- | What 'occurrenceViolations' found so far: the keys with an occurrence
-- that the set does not accept, and the parameters the walk asks about.
data Found = Found !(Set OneShotKey) !(Set OneShotKey)

-- | The occurrences of the targets so far: the count, whether every use
-- applies it, and the parameters the walk asks about.
data Occ = Occ !Count !Bool !(Set OneShotKey)
