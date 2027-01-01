-- The functions that make a binder get a new number with the name of the old
-- number. Thus the code below the binder cannot use the old number.
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- | The evaluation of terms, with the rules of @coe@ and @hcom@ for each type.
--
-- Each function gets the signature, and a number that is larger than each free
-- variable of the term.
module Cubical.Evaluate
  ( whnf,
    normalize,
    com,
    traverseShape,
    applyMethod,
  )
where

import Cubical.Core
import Cubical.Equivalence
import Cubical.Signature
import Data.Functor.Identity (Identity (..))
import Data.Map.Strict qualified as Map

-- | Evaluate a term until its first constructor is known, or until a variable
-- stops the evaluation.
whnf :: Signature -> Int -> Term -> Term
whnf signature next = go
  where
    go term =
      case term of
        Global name
          | Just (Definition {definitionValue = value}) <- Map.lookup name (entries signature) -> go value
        App mode function argument ->
          case go function of
            Lam _ _ body -> go (openTerm argument body)
            stuck -> App mode stuck argument
        First pair ->
          case go pair of
            Pair left _ -> go left
            stuck -> First stuck
        Second pair ->
          case go pair of
            Pair _ right -> go right
            stuck -> Second stuck
        PathApp left _ _ Zero -> go left
        PathApp _ right _ One -> go right
        PathApp left right path dim ->
          case go path of
            PathLam _ body -> go (openDim dim body)
            stuck -> PathApp left right stuck dim
        Con name parameters arguments dims
          | not (null dims),
            Just value <- activeBranch (boundaryAt (snd (lookupConstructor signature name)) parameters arguments dims) ->
              go value
        Elim name parameters motive methods value ->
          case go value of
            Con constructor _ arguments dims ->
              go (eliminate signature next name parameters motive methods constructor arguments dims)
            HCom from to ty tubes base
              | dataHigher (lookupData signature name) ->
                  let along _ i = App Run motive (HCom from i ty tubes base)
                      recur = Elim name parameters motive methods
                   in go (com next from to along [(face, \_ i -> recur (openDim i tube)) | (face, tube) <- tubes] (recur base))
            stuck -> Elim name parameters motive methods stuck
        Coe from to hint line value
          | from == to -> go value
          | otherwise -> maybe (Coe from to hint line value) go (coe signature next from to line value)
        HCom from to ty tubes value
          | from == to -> go value
          | Just tube <- activeBranch tubes -> go (openDim to tube)
          | otherwise -> maybe (HCom from to ty (liveBranches tubes) value) go (hcom signature next from to ty (liveBranches tubes) value)
        Glue base covers
          | Just cover <- activeBranch covers -> go (coverType cover)
          | otherwise -> Glue base (liveBranches covers)
        GlueTerm parts base
          | Just (_, value) <- activeBranch parts -> go value
          | otherwise -> GlueTerm (liveBranches parts) base
        Unglue covers value
          | Just cover <- activeBranch covers -> go (App Run (First (coverEquiv cover)) value)
          | otherwise ->
              case go value of
                GlueTerm _ base -> go base
                stuck -> Unglue (liveBranches covers) stuck
        _ -> term

-- | Apply the method of the constructor to its arguments, to the results for its
-- recursive arguments, and to its interval arguments. This is the only recursion
-- of the language.
eliminate :: Signature -> Int -> Name -> [Term] -> Term -> [Term] -> Name -> [Term] -> [Dim] -> Term
eliminate signature next name parameters motive methods constructor arguments =
  applyMethod (methods !! constructorIndex (lookupData signature name) constructor) (arguments <> results)
  where
    info = snd (lookupConstructor signature constructor)
    results =
      [ runIdentity (traverseShape next (\_ value -> Identity (Elim name parameters motive methods value)) ty argument)
      | (ArgInfo {argRecursive = True}, ty, argument) <- zip3 (conArguments info) (argumentTypes info parameters arguments) arguments
      ]

-- | Apply a method. The elaborator makes a method with one binder for each
-- argument, for each result, and for each interval argument.
applyMethod :: Term -> [Term] -> [Dim] -> Term
applyMethod method = foldl applyDim . instantiate method
  where
    applyDim (PathLam _ body) dim = openDim dim body
    applyDim _ _ = error "aihc-cubical: a method has too few binders"

-- | Change a value of the type of a recursive argument. The type is the data
-- type, or it is a function type or a path type that ends in the data type. The
-- function changes the values of the data type.
traverseShape :: (Applicative f) => Int -> (Int -> Term -> f Term) -> Term -> Term -> f Term
traverseShape next change ty value =
  case ty of
    Pi mode hint _ codomain ->
      Lam mode hint . closeTerm next
        <$> traverseShape (next + 1) change (openTerm (Free next) codomain) (App mode value (Free next))
    Path hint line left right ->
      let i = DimFree next
       in PathLam hint . closeDim next
            <$> traverseShape (next + 1) change (openDim i line) (PathApp left right value i)
    _ -> change next value

-- | A term for each interval expression. The number has the usual meaning.
type Line = Int -> Dim -> Term

-- | A composition along a line of types.
com :: Int -> Dim -> Dim -> Line -> System Line -> Term -> Term
com next from to line tubes value =
  HCom
    from
    to
    (line next to)
    [(face, bindDim next (\next i -> Coe i to (Hint "i") (bindDim next line) (tube next i))) | (face, tube) <- tubes]
    (Coe from to (Hint "i") (bindDim next line) value)

-- | One step of @coe@. There is no result if the type or the value is unknown.
coe :: Signature -> Int -> Dim -> Dim -> Scope -> Term -> Maybe Term
coe signature variable from to line value =
  case whnf signature next (openDim (DimFree variable) line) of
    Universe _ -> Just value
    Pi mode hint domain codomain ->
      Just . Lam mode hint . bindTerm next $ \next argument ->
        Coe
          from
          to
          (Hint "i")
          (bindDim next (\_ i -> openTerm (Coe to i (Hint "i") (along domain) argument) (atScope i codomain)))
          (App mode value (Coe to from (Hint "i") (along domain) argument))
    Sigma _ left right ->
      Just $
        Pair
          (Coe from to (Hint "i") (along left) (First value))
          ( Coe
              from
              to
              (Hint "i")
              (bindDim next (\_ i -> openTerm (Coe from i (Hint "i") (along left) (First value)) (atScope i right)))
              (Second value)
          )
    Path hint ty left right ->
      Just . PathLam hint . bindDim next $ \next j ->
        com
          next
          from
          to
          (\_ i -> openDim j (atScope i ty))
          [([(j, Zero)], \_ i -> at i left), ([(j, One)], \_ i -> at i right)]
          (PathApp (at from left) (at from right) value j)
    Data _ [] -> Just value
    Data name parameters ->
      let moved = Data name (map (at to) parameters)
       in case whnf signature next value of
            Con constructor _ arguments dims ->
              let info = snd (lookupConstructor signature constructor)
                  parametersAt i = map (at i) parameters
                  step _ ty argument () next i = Coe from i (Hint "i") (bindDim next ty) argument
                  argumentsAt next = transportArguments next (conArguments info) parametersAt step (map (,()) arguments)
                  result = Con constructor (parametersAt to) (argumentsAt next to) dims
                  -- The boundary of the result is not the result of the
                  -- boundary. The tubes connect them.
                  tube next i pick = Coe i to (Hint "i") line (pick (boundaryAt info (parametersAt i) (argumentsAt next i) dims))
               in Just $
                    if null dims
                      then result
                      else
                        HCom
                          to
                          from
                          moved
                          [ (face, bindDim next (\next i -> tube next i (snd . (!! index))))
                          | (index, (face, _)) <- zip [0 ..] (boundaryAt info (parametersAt to) arguments dims)
                          ]
                          result
            HCom from' to' _ tubes base
              | dataHigher (lookupData signature name) ->
                  let move = Coe from to (Hint "i") line
                   in Just (HCom from' to' moved [(face, bindDim next (\_ j -> move (openDim j tube))) | (face, tube) <- tubes] (move base))
            _ -> Nothing
    Glue base covers -> Just (coeGlue next)
      where
        coeGlue = glueCoercion variable from to base covers value
    _ -> Nothing
  where
    next = variable + 1
    at i = restrictTerm (replaceDim variable i)
    atScope i = restrictScope (replaceDim variable i)
    along = closeDim variable

-- | Move the arguments of a constructor. The type of an argument can use the
-- arguments before it, thus each argument becomes a line. The step gets the
-- type line of the argument, the argument, and its extra data.
transportArguments :: Int -> [ArgInfo] -> (Dim -> [Term]) -> (ArgInfo -> Line -> Term -> a -> Line) -> [(Term, a)] -> Dim -> [Term]
transportArguments next telescope parameters step arguments to =
  [line next to | line <- go [] (zip telescope arguments)]
  where
    go _ [] = []
    go before ((info, (argument, extra)) : rest) = line : go (before <> [line]) rest
      where
        ty next i = instantiate (argType info) (parameters i <> [value next i | value <- before])
        line = step info ty argument extra

-- | @coe@ for a @Glue@ type. The variable is the direction of the type line.
glueCoercion :: Int -> Dim -> Dim -> Term -> System Cover -> Term -> Int -> Term
glueCoercion variable from to base covers value next =
  GlueTerm
    [(face, (cover, First element)) | (face, cover, element) <- parts]
    ( HCom
        One
        Zero
        (at to base)
        ( [(face, bindDim next (\_ j -> PathApp (App Run (First (coverEquiv cover)) (First element)) moved (Second element) j)) | (face, cover, element) <- parts]
            <> [([(from, to)], constantScope moved)]
        )
        moved
    )
  where
    at i = restrictTerm (replaceDim variable i)
    along = closeDim variable
    -- The branches that exist on the full line.
    full = [(face, cover) | (face, cover) <- covers, not (faceMentions variable face)]
    -- The value in the base at the target. On a full branch, it is the image
    -- of the value that moved in that branch.
    moved =
      com
        next
        from
        to
        (\_ i -> at i base)
        [(face, \_ i -> App Run (First (at i (coverEquiv cover))) (Coe from i (Hint "i") (along (coverType cover)) value)) | (face, cover) <- full]
        (Unglue (restrictSystem restrictCover (replaceDim variable from) covers) value)
    -- For each branch at the target, an element of the fiber of the moved value.
    parts = [(face, cover, fiberElement cover) | (face, cover) <- restrictSystem restrictCover (replaceDim variable to) covers]
    fiberElement cover =
      HCom
        Zero
        One
        (fiber next (coverType cover) (at to base) (First (coverEquiv cover)) moved)
        ( [(face, reach (Coe from to (Hint "i") (along (coverType whole)) value)) | (face, whole) <- full]
            <> [([(from, to)], reach value)]
        )
        (First centre)
      where
        centre = App Run (Second (coverEquiv cover)) moved
        -- The path from the centre to a known element of the fiber.
        reach known =
          let element = Pair known (PathLam (Hint "_") (constantScope moved))
           in bindDim next (\_ j -> PathApp (First centre) element (App Run (Second centre) element) j)

-- | One step of @hcom@. No branch is active, and the two ends are different.
hcom :: Signature -> Int -> Dim -> Dim -> Term -> System Scope -> Term -> Maybe Term
hcom signature next from to ty tubes value =
  case whnf signature next ty of
    Universe _ ->
      Just . Glue value $
        [ ( face,
            Cover
              (openDim to tube)
              (Coe from to (Hint "i") (bindDim next (\next i -> equivalence next (openDim i tube) value)) (identityEquivalence next value))
          )
        | (face, tube) <- tubes
        ]
          <> [([(from, to)], Cover value (identityEquivalence next value))]
    Pi mode hint _ codomain ->
      Just . Lam mode hint . bindTerm next $ \next argument ->
        HCom from to (openTerm argument codomain) (each next (\function -> App mode function argument)) (App mode value argument)
    Sigma _ left right ->
      let firstAt i = HCom from i left (each next First) (First value)
       in Just $
            Pair
              (firstAt to)
              (com next from to (\_ i -> openTerm (firstAt i) right) [(face, \_ i -> Second (openDim i tube)) | (face, tube) <- tubes] (Second value))
    Path hint line left right ->
      Just . PathLam hint . bindDim next $ \next j ->
        HCom
          from
          to
          (openDim j line)
          (each next (\path -> PathApp left right path j) <> [([(j, Zero)], constantScope left), ([(j, One)], constantScope right)])
          (PathApp left right value j)
    Data name parameters
      | not (dataHigher (lookupData signature name)),
        Con constructor _ arguments _ <- whnf signature next value -> do
          branches <- traverse (constructorTube constructor) tubes
          let telescope = conArguments (snd (lookupConstructor signature constructor))
              columns = [[(face, line !! index) | (face, line) <- branches] | index <- [0 .. length arguments - 1]]
              step argInfo ty argument column next i
                | argDependent argInfo = com next from i ty [(face, \_ j -> openDim j tube) | (face, tube) <- column] argument
                | otherwise = HCom from i (ty next i) column argument
          Just (Con constructor parameters (transportArguments next telescope (const parameters) step (zip arguments columns) to) [])
    Glue base covers ->
      let inside cover i = HCom from i (coverType cover) tubes value
       in Just $
            GlueTerm
              [(face, (cover, inside cover to)) | (face, cover) <- covers]
              ( HCom
                  from
                  to
                  base
                  ( each next (Unglue covers)
                      <> [(face, bindDim next (\_ i -> App Run (First (coverEquiv cover)) (inside cover i))) | (face, cover) <- covers]
                  )
                  (Unglue covers value)
              )
    _ -> Nothing
  where
    each next change = [(face, bindDim next (\_ i -> change (openDim i tube))) | (face, tube) <- tubes]
    -- The arguments of a tube that has the same constructor as the value.
    constructorTube constructor (face, tube) = do
      values <- solveFace face
      case whnf signature (next + 1) (restrictTerm values (openDim (DimFree next) tube)) of
        Con other _ arguments _ | other == constructor -> Just (face, map (closeDim next) arguments)
        _ -> Nothing

-- | Evaluate all parts of a term.
normalize :: Signature -> Int -> Term -> Term
normalize signature = go
  where
    go next term =
      case whnf signature next term of
        Pi mode hint domain codomain -> Pi mode hint (go next domain) (belowTerm next codomain)
        Lam mode hint body -> Lam mode hint (belowTerm next body)
        App mode function argument -> App mode (go next function) (go next argument)
        Sigma hint left right -> Sigma hint (go next left) (belowTerm next right)
        Pair left right -> Pair (go next left) (go next right)
        First pair -> First (go next pair)
        Second pair -> Second (go next pair)
        Path hint line left right -> Path hint (belowDim next line) (go next left) (go next right)
        PathLam hint body -> PathLam hint (belowDim next body)
        PathApp left right path dim -> PathApp (go next left) (go next right) (go next path) dim
        Data name parameters -> Data name (map (go next) parameters)
        Con name parameters arguments dims -> Con name (map (go next) parameters) (map (go next) arguments) dims
        Elim name parameters motive methods value ->
          Elim name (map (go next) parameters) (go next motive) (map (go next) methods) (go next value)
        Coe from to hint line value -> Coe from to hint (belowDim next line) (go next value)
        HCom from to ty tubes value -> HCom from to (go next ty) (system next restrictScope belowDim tubes) (go next value)
        Glue base covers -> Glue (go next base) (system next restrictCover cover covers)
        GlueTerm parts base -> GlueTerm (system next restrictPart part parts) (go next base)
        Unglue covers value -> Unglue (system next restrictCover cover covers) (go next value)
        done -> done
    belowTerm next body = bindTerm next (\next variable -> go next (openTerm variable body))
    belowDim next body = bindDim next (\next variable -> go next (openDim variable body))
    cover next (Cover ty equiv) = Cover (go next ty) (go next equiv)
    restrictPart values (piece, value) = (restrictCover values piece, restrictTerm values value)
    part next (piece, value) = (cover next piece, go next value)
    system :: Int -> (Restriction -> a -> a) -> (Int -> a -> a) -> System a -> System a
    system next restrict change branches =
      [(face, change next (restrict values body)) | (face, body) <- branches, Just values <- [solveFace face]]
