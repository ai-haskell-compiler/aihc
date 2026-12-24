-- | Which parameters a function always evaluates, and which functions never
-- return.
--
-- The Lean code evaluates an argument before a call. A caller can do this
-- without a change of the meaning only for a parameter that the function
-- always evaluates.
module Whole.Strict
  ( Signature (..),
    Signatures,
    Demand (..),
    signatures,
    demand,
    valueParameters,
    isUnlifted,
    isDictionary,
  )
where

import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Fc.Views (castedSpine)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as T

-- | What the evaluation of an expression does: it never returns, or it
-- evaluates at least these variables.
data Demand
  = Diverges
  | Forces !(Set Name)
  deriving stock (Eq, Show)

data Signature = Signature
  { signatureArity :: !Int,
    signatureStrict :: ![Bool],
    signatureDiverges :: !Bool
  }
  deriving stock (Eq, Show)

type Signatures = Map Name Signature

both :: Demand -> Demand -> Demand
both left right =
  case (left, right) of
    (Forces a, Forces b) -> Forces (a <> b)
    _ -> Diverges

either' :: Demand -> Demand -> Demand
either' left right =
  case (left, right) of
    (Diverges, _) -> right
    (_, Diverges) -> left
    (Forces a, Forces b) -> Forces (Set.intersection a b)

nothing :: Demand
nothing = Forces Set.empty

demand :: Signatures -> Expr -> Demand
demand known = go
  where
    go expr =
      case expr of
        ExVar name -> call name []
        ExLit {} -> nothing
        ExCoercion {} -> nothing
        ExApp {} -> spine (castedSpine expr)
        ExTyApp {} -> spine (castedSpine expr)
        ExLam {} -> nothing
        ExTyLam _ body -> go body
        ExLet (Bind binder rhs) body ->
          case go body of
            Diverges -> Diverges
            Forces names
              | binderName binder `Set.member` names -> both (go rhs) (Forces names)
              | otherwise -> Forces names
        ExRec _ body -> go body
        ExCase scrutinee _ alternatives -> go scrutinee `both` foldr1 either' (map (go . altRhs) (toList alternatives))
        ExAbsurd {} -> Diverges
        ExCast body _ -> go body
        ExForeignCall foreign' _ arguments
          | nameText (foreignCallName foreign') == "raise#" -> Diverges
          | otherwise -> foldr (both . strictArgument) nothing arguments
    -- An argument of a foreign call can have a lifted type. Then the call
    -- does not evaluate it.
    strictArgument argument =
      case go argument of
        Diverges -> nothing
        other -> other
    spine (function, arguments) =
      case function of
        ExVar name -> call name [argument | Right argument <- arguments]
        ExLam binder body | first : rest <- [argument | Right argument <- arguments] ->
          case (go (ExLet (Bind binder first) body), rest) of
            (Diverges, _) -> Diverges
            (forced, []) -> forced
            (forced, _) -> forced
        _ -> go function
    call name arguments =
      case Map.lookup name known of
        Just signature
          | length arguments >= signatureArity signature ->
              if signatureDiverges signature
                then Diverges
                else foldr both nothing [go argument | (True, argument) <- zip (signatureStrict signature) arguments]
          | otherwise -> nothing
        Nothing
          -- The methods of a dictionary are functions.
          | isDictionary name -> nothing
          -- The Lean code evaluates each field when it makes the value.
          | nameSort name == SortDataConstructor -> foldr (both . go) nothing arguments
          | otherwise -> Forces (Set.singleton name)

-- | The parameters of the leading lambdas, and the body below them.
valueParameters :: Expr -> ([Binder], Expr)
valueParameters expr =
  case expr of
    ExLam binder body -> let (rest, inner) = valueParameters body in (binder : rest, inner)
    ExTyLam _ body -> valueParameters body
    ExCast body@(ExLam {}) _ -> valueParameters body
    _ -> ([], expr)

-- | The signatures of all values. The first approximation is that no function
-- returns, and each step removes what is not correct.
signatures :: [ValDecl] -> Signatures
signatures declarations = settle (Map.fromList [(valName declaration, first declaration) | declaration <- declarations])
  where
    first declaration =
      let arity = length (fst (valueParameters (valBody declaration)))
       in Signature arity (replicate arity True) True
    settle current =
      let next = Map.fromList [(valName declaration, one current declaration) | declaration <- declarations]
       in if next == current then current else settle next
    one current declaration =
      let (binders, body) = valueParameters (valBody declaration)
       in case demand current body of
            Diverges -> Signature (length binders) (map (const True) binders) True
            Forces names -> Signature (length binders) [binderName binder `Set.member` names || isUnlifted (binderType binder) | binder <- binders] False

-- | Whether the head of a type is a primitive type. A caller always evaluates
-- an argument of such a type.
isUnlifted :: Type -> Bool
isUnlifted ty =
  case ty of
    TyCon name -> "#" `T.isSuffixOf` nameText name
    TyApp function _ -> isUnlifted function
    _ -> False

isDictionary :: Name -> Bool
isDictionary name = "$Dict$" `T.isPrefixOf` nameText name || "$ax$Dict$" `T.isPrefixOf` nameText name
