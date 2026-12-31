-- The functions that make a binder get a new number with the name of the old
-- number. Thus the code below the binder cannot use the old number.
{-# OPTIONS_GHC -Wno-name-shadowing #-}

-- | The equivalences that @Glue@ uses. A function is an equivalence if each of
-- its fibers has one element, and each other element of the fiber is equal to it.
--
-- The first argument of each function is a number that is larger than each free
-- variable of the other arguments.
module Cubical.Equivalence
  ( equivalence,
    fiber,
    identityEquivalence,
  )
where

import Cubical.Core

-- | The type of the equivalences between two types.
equivalence :: Int -> Term -> Term -> Term
equivalence next source target =
  Sigma (Hint "f") (arrow source target) . bindTerm next $ \next function ->
    Pi Run (Hint "y") target . bindTerm next $ \next point ->
      contractible next (fiber next source target function point)

-- | One element, and a path from it to each element.
contractible :: Int -> Term -> Term
contractible next ty =
  Sigma (Hint "c") ty . bindTerm next $ \next centre ->
    Pi Run (Hint "z") ty . bindTerm next $ \_ other ->
      Path (Hint "_") (constantScope ty) centre other

-- | The elements of the source that the function moves to the point.
fiber :: Int -> Term -> Term -> Term -> Term -> Term
fiber next source target function point =
  Sigma (Hint "x") source . bindTerm next $ \_ element ->
    Path (Hint "_") (constantScope target) (App Run function element) point

identityEquivalence :: Int -> Term -> Term
identityEquivalence next ty =
  Pair (Lam Run (Hint "x") (bindTerm next (\_ element -> element))) . Lam Run (Hint "y") . bindTerm next $ \next point ->
    Pair (Pair point (PathLam (Hint "_") (constantScope point))) . Lam Run (Hint "z") . bindTerm next $ \next other ->
      PathLam (Hint "i") . bindDim next $ \next i ->
        let -- A square: the constant path at i = 0, and the path of the other
            -- element at i = 1. It ends in the point.
            square next j =
              HCom
                One
                j
                ty
                [ ([(i, Zero)], constantScope point),
                  ([(i, One)], bindDim next (\_ k -> PathApp (First other) point (Second other) k))
                ]
                point
         in Pair (square next Zero) (PathLam (Hint "j") (bindDim next square))
