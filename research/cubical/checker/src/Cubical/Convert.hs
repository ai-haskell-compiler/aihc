-- The functions that open a binder use a new number with the name of the old
-- number. Thus the code below the binder cannot use the old number.
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- | The comparison of terms. Two terms are equal if evaluation makes them equal.
module Cubical.Convert
  ( convertible,
    agreeOnFace,
  )
where

import Cubical.Core
import Cubical.Evaluate
import Cubical.Signature

-- | Compare two terms of the same type.
convertible :: Signature -> Int -> Term -> Term -> Bool
convertible signature = go
  where
    go next one other = one == other || compareValues next (whnf signature next one) (whnf signature next other)

    compareValues next one other =
      case (one, other) of
        (Universe level, Universe level') -> level == level'
        (Pi mode _ domain codomain, Pi mode' _ domain' codomain') ->
          mode == mode' && go next domain domain' && belowTerm next codomain codomain'
        (Sigma _ left right, Sigma _ left' right') -> go next left left' && belowTerm next right right'
        (Path _ line left right, Path _ line' left' right') ->
          belowDim next line line' && go next left left' && go next right right'
        (Data name parameters, Data name' parameters') -> name == name' && every next parameters parameters'
        (Glue base covers, Glue base' covers') -> go next base base' && systems next cover covers covers'
        -- Each value of these types is equal to its expansion.
        (Lam mode _ body, function) -> appliedLike mode function body
        (function, Lam mode _ body) -> appliedLike mode function body
        (Pair left right, pair) -> go next left (First pair) && go next right (Second pair)
        (pair, Pair left right) -> go next (First pair) left && go next (Second pair) right
        (PathLam _ body, path) -> path `pathLike` body
        (path, PathLam _ body) -> path `pathLike` body
        (GlueTerm parts base, value) -> glued parts base value
        (value, GlueTerm parts base) -> glued parts base value
        -- Constructors, and terms that an unknown variable stops.
        (Con name _ arguments dims, Con name' _ arguments' dims') -> name == name' && dims == dims' && every next arguments arguments'
        (Free variable, Free variable') -> variable == variable'
        (Global name, Global name') -> name == name'
        (App _ function argument, App _ function' argument') -> go next function function' && go next argument argument'
        (First pair, First pair') -> go next pair pair'
        (Second pair, Second pair') -> go next pair pair'
        (PathApp _ _ path dim, PathApp _ _ path' dim') -> dim == dim' && go next path path'
        (Elim name _ motive methods value, Elim name' _ motive' methods' value') ->
          name == name' && go next value value' && go next motive motive' && every next methods methods'
        (Coe from to _ line value, Coe from' to' _ line' value') ->
          from == from' && to == to' && belowDim next line line' && go next value value'
        (HCom from to ty tubes value, HCom from' to' ty' tubes' value') ->
          from == from'
            && to == to'
            && go next ty ty'
            && go next value value'
            && systems next restrictedScope tubes tubes'
        (Unglue _ value, Unglue _ value') -> go next value value'
        _ -> False
      where
        appliedLike mode function body =
          go (next + 1) (openTerm (Free next) body) (App mode function (Free next))
        path `pathLike` body =
          let i = DimFree next
           in go (next + 1) (openDim i body) (PathApp (openDim Zero body) (openDim One body) path i)
        glued parts base value =
          go next base (Unglue [(face, piece) | (face, (piece, _)) <- parts] value)
            && and [agreeOnFace signature next face part value | (face, (_, part)) <- parts]

    belowTerm next one other = go (next + 1) (openTerm (Free next) one) (openTerm (Free next) other)
    belowDim next one other = go (next + 1) (openDim (DimFree next) one) (openDim (DimFree next) other)
    every next ones others = length ones == length others && and (zipWith (go next) ones others)

    cover next values (Cover ty equiv) (Cover ty' equiv') =
      go next (restrictTerm values ty) (restrictTerm values ty') && go next (restrictTerm values equiv) (restrictTerm values equiv')
    restrictedScope next values one other = belowDim next (restrictScope values one) (restrictScope values other)

    -- Each branch of one system has an equal branch in the other system. A face
    -- is a conjunction, thus one branch of the other system must cover it fully.
    systems :: Int -> (Int -> Restriction -> a -> a -> Bool) -> System a -> System a -> Bool
    systems next compareBodies ones others = ones `coveredBy` others && others `coveredBy` ones
      where
        left `coveredBy` right =
          and
            [ or [compareBodies next values body body' | (face', body') <- right, trueOn values face']
            | (face, body) <- left,
              Just values <- [solveFace face]
            ]
        trueOn values = all (\(left, right) -> restrictDim values left == restrictDim values right)

-- | Compare two terms on a face. On a face that is never true, all terms agree.
agreeOnFace :: Signature -> Int -> Face -> Term -> Term -> Bool
agreeOnFace signature next face one other =
  case solveFace face of
    Nothing -> True
    Just values -> convertible signature next (restrictTerm values one) (restrictTerm values other)
