-- | Parallel evaluation for the System FC passes.
--
-- A pass is a pure function, so the result of a parallel evaluation is the
-- result of a sequential evaluation. The functions here only choose where
-- the work runs. The chunks of the work do not depend on the number of
-- capabilities, and the results come back in the order of the input. Thus
-- the output of a pass does not depend on the number of capabilities.
--
-- A pass that takes fresh uniques from one supply gives each value the
-- uniques that follow the uniques of the values before it. A parallel walk
-- cannot know where its supply starts. Thus each walk starts from the
-- same unique, and 'shiftFreshExpr' moves the fresh uniques of each result
-- to the place where a sequential walk puts them. The move keeps the order
-- of all the names of the result, because every name that the walk did not
-- make has a unique below the start of the supply.
module Aihc.Fc.Parallel
  ( parallelMap,
    parallelEnabled,
    mapWithSupply,
    shiftFreshExpr,
    shiftFreshDecl,
  )
where

import Aihc.Fc.Name (Name (..), Origin (..))
import Aihc.Fc.Syntax
import Aihc.Tc.Types (Unique (..))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (replicateConcurrently_)
import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List qualified as List
import Data.Primitive.Array (indexArray, newArray, unsafeFreezeArray, writeArray)
import System.IO.Unsafe (unsafePerformIO)

-- | Whether 'parallelMap' can use more than one capability. A caller can
-- skip the preparation of parallel work when this is 'False'. The answer
-- changes no result.
parallelEnabled :: Bool
parallelEnabled = unsafePerformIO ((> 1) <$> getNumCapabilities)
{-# NOINLINE parallelEnabled #-}

-- | The number of elements in one unit of parallel work. The value is
-- fixed, so the units do not depend on the number of capabilities.
chunkSize :: Int
chunkSize = 8

-- | 'map', with the elements in normal form, on all the capabilities.
--
-- One worker for each capability takes the next chunk until no chunk is
-- left. Each result goes to the position of its chunk. With one
-- capability, or with one chunk only, this is 'map' on the calling thread.
parallelMap :: (NFData b) => (a -> b) -> [a] -> [b]
parallelMap function inputs
  | not parallelEnabled = map function inputs
  | otherwise =
      case chunksOf chunkSize inputs of
        [] -> []
        [chunk] -> map function chunk
        chunks -> unsafePerformIO (runChunks function chunks)
{-# NOINLINE parallelMap #-}

runChunks :: (NFData b) => (a -> b) -> [[a]] -> IO [b]
runChunks function chunks = do
  capabilities <- getNumCapabilities
  let count = length chunks
  slots <- newArray count []
  pending <- newIORef (zip [0 ..] chunks)
  let worker = do
        claimed <- atomicModifyIORef' pending (\queue -> (List.drop 1 queue, take 1 queue))
        case claimed of
          [] -> pure ()
          (index, chunk) : _ -> do
            results <- evaluate (force (map function chunk))
            writeArray slots index results
            worker
  replicateConcurrently_ (min capabilities count) worker
  frozen <- unsafeFreezeArray slots
  pure (concat [indexArray frozen index | index <- [0 .. count - 1]])

chunksOf :: Int -> [a] -> [[a]]
chunksOf size values =
  case values of
    [] -> []
    _ -> let (chunk, rest) = List.splitAt size values in chunk : chunksOf size rest

-- | A walk of each element that takes fresh uniques from one supply, as
-- 'Data.List.mapAccumL' does, with the elements in parallel.
--
-- The walk takes the first free unique and gives its result and the next
-- free unique. The shift moves the uniques at or above a base by an
-- offset. The result is the result of the sequential walk when the walk
-- of an element reads the supply only to make names.
mapWithSupply :: (NFData b) => (Int -> a -> (b, Int)) -> (Int -> Int -> b -> b) -> Int -> [a] -> ([b], Int)
mapWithSupply walk shift supply0 inputs
  | not parallelEnabled = swap (List.mapAccumL (\supply input -> swap (walk supply input)) supply0 inputs)
  | otherwise =
      let results = parallelMap (\input -> let (result, supply') = walk supply0 input in (result, supply' - supply0)) inputs
          place supply (result, used)
            | used == 0 || supply == supply0 = (supply + used, result)
            | otherwise = (supply + used, shift supply0 (supply - supply0) result)
       in swap (List.mapAccumL place supply0 results)
  where
    swap (left, right) = (right, left)

-- | Move each local unique at or above the base by the offset.
shiftFreshExpr :: Int -> Int -> Expr -> Expr
shiftFreshExpr base offset = expr
  where
    name current =
      case nameOrigin current of
        OriginLocal (Unique unique)
          | unique >= base -> current {nameOrigin = OriginLocal (Unique (unique + offset))}
        _ -> current
    binder current@(Binder binderName' binderType')
      | freshName binderName' || freshType binderType' = Binder (name binderName') (ty binderType')
      | otherwise = current
    freshName current =
      case nameOrigin current of
        OriginLocal (Unique unique) -> unique >= base
        _ -> False
    freshType current =
      case current of
        TyVar variable -> freshName variable
        TyCon {} -> False
        TyLit {} -> False
        TyApp function argument -> freshType function || freshType argument
        TyFun r1 r2 argument result -> freshType r1 || freshType r2 || freshType argument || freshType result
        TyForAll bound body -> freshName (binderName bound) || freshType (binderType bound) || freshType body
        TyEq left right -> freshType left || freshType right
    -- A type with no fresh name stays the same object, so that the types
    -- that the program shares stay shared.
    ty current
      | freshType current = shiftType current
      | otherwise = current
    shiftType current =
      case current of
        TyVar variable -> TyVar (name variable)
        TyCon {} -> current
        TyLit {} -> current
        TyApp function argument -> TyApp (ty function) (ty argument)
        TyFun r1 r2 argument result -> TyFun (ty r1) (ty r2) (ty argument) (ty result)
        TyForAll bound body -> TyForAll (binder bound) (ty body)
        TyEq left right -> TyEq (ty left) (ty right)
    coercion current =
      case current of
        CoVar variable -> CoVar (name variable)
        CoRefl inner -> CoRefl (ty inner)
        CoSym inner -> CoSym (coercion inner)
        CoTrans left right -> CoTrans (coercion left) (coercion right)
        CoApp left right -> CoApp (coercion left) (coercion right)
        CoFun left right -> CoFun (coercion left) (coercion right)
        CoForAll bound inner -> CoForAll (binder bound) (coercion inner)
        CoNth index inner -> CoNth index (coercion inner)
        CoLeft inner -> CoLeft (coercion inner)
        CoRight inner -> CoRight (coercion inner)
        CoTyConApp constructor inners -> CoTyConApp constructor (map coercion inners)
        CoAxiom axiom types -> CoAxiom axiom (map ty types)
    literal current =
      case current of
        LitInt literalType value -> LitInt (ty literalType) value
        LitChar literalType value -> LitChar (ty literalType) value
        LitAddr literalType value -> LitAddr (ty literalType) value
    bind (Bind bound rhs) = Bind (binder bound) (expr rhs)
    alt (Alt con typeBinders binders rhs) =
      Alt
        ( case con of
            AltLit value -> AltLit (literal value)
            _ -> con
        )
        (map binder typeBinders)
        (map binder binders)
        (expr rhs)
    expr current =
      case current of
        ExVar variable -> ExVar (name variable)
        ExLit value literalType -> ExLit (literal value) (ty literalType)
        ExApp function argument -> ExApp (expr function) (expr argument)
        ExTyApp function argument -> ExTyApp (expr function) (ty argument)
        ExLam bound body -> ExLam (binder bound) (expr body)
        ExTyLam bound body -> ExTyLam (binder bound) (expr body)
        ExLet binding body -> ExLet (bind binding) (expr body)
        ExRec bindings body -> ExRec (map bind bindings) (expr body)
        ExCase scrutinee caseBinder alternatives -> ExCase (expr scrutinee) (fmap binder caseBinder) (fmap alt alternatives)
        ExAbsurd scrutinee resultType -> ExAbsurd (expr scrutinee) (ty resultType)
        ExCast body inner -> ExCast (expr body) (coercion inner)
        ExCoercion inner -> ExCoercion (coercion inner)
        ExForeignCall call types arguments ->
          ExForeignCall call {foreignCallType = ty (foreignCallType call)} (map ty types) (map expr arguments)

-- | 'shiftFreshExpr' on the body of a value. Other declarations have no
-- local uniques that a walk makes.
shiftFreshDecl :: Int -> Int -> Decl -> Decl
shiftFreshDecl base offset decl =
  case decl of
    DeclVal declaration -> DeclVal declaration {valBody = shiftFreshExpr base offset (valBody declaration)}
    _ -> decl
