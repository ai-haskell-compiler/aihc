{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

-- | The environment of arrow commands.
module Aihc.Fc.Desugar.Value.Arrow
  ( ArrowEnv (..),
    arrowPairType,
    arrowPairMatch,
    arrowMethod,
    cmdVariables,
    cmdEnvironmentType,
    withCmdEnvironment,
    cmdFunction,
    cmdChecked,
    cmdChoice,
    recTupleSelections,
    recTupleValue,
    recTupleConstructor,
  )
where

import Aihc.Fc.Desugar.Value.Monad (ValueM, ValueState (..), convertCheckedType, failValue, freshBinder, freshBinderFromType, tupleConstructorText, withLocals)
import Aihc.Fc.Desugar.Value.Group (CmdVariable)
import Aihc.Fc.Name
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..))
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcType (..), TyCon, tyConModuleName, tyConPackageId)
import Control.Monad.Trans.State.Strict (gets)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

-- | The facts of one @proc@ expression that the desugaring of its command
-- uses.
data ArrowEnv = ArrowEnv
  { -- | The arrow type @a@.
    arrowType :: !TcType,
    arrowUnitType :: !TcType,
    arrowPairTyCon :: !TyCon,
    -- | The checked methods. Each one is a function of the type variables
    -- of its polytype.
    arrowArr :: !Expr,
    arrowCompose :: !Expr,
    arrowFirst :: !Expr,
    arrowApp :: !(Maybe Expr),
    arrowLoop :: !(Maybe Expr),
    -- | The @|||@ method, the @Left@ constructor, the @Right@ constructor,
    -- and the type constructor @Either@.
    arrowChoice :: !(Maybe (Expr, Expr, Expr, TyCon)),
    -- | The local variables in scope outside the @proc@ expression. The
    -- other local variables are the variables of the command.
    arrowOuterLocals :: !(Set Entity)
  }

-- | The type @(left, right)@.
arrowPairType :: ArrowEnv -> TcType -> TcType -> TcType
arrowPairType env left right = TcTyCon (arrowPairTyCon env) [left, right]

-- | Match a binder of a pair type. The function gets the binders of the
-- two fields and gives the body of the match.
arrowPairMatch :: ArrowEnv -> Binder -> (Text, TcType) -> (Text, TcType) -> TcType -> (Binder -> Binder -> ValueM Expr) -> ValueM Expr
arrowPairMatch env scrutinee (leftName, leftType) (rightName, rightType) resultType body = do
  let pairType = arrowPairType env leftType rightType
  constructor <- recTupleConstructor pairType 2
  pairType' <- convertCheckedType pairType
  resultType' <- convertCheckedType resultType
  left <- freshBinder leftName leftType
  right <- freshBinder rightName rightType
  caseBinder <- freshBinderFromType "_cmd_case" pairType'
  body' <- body left right
  pure (caseFromList (ExVar (binderName scrutinee)) (Just caseBinder) resultType' [Alt (AltData constructor) [] [left, right] body'])

-- | Apply a checked method to the types of one use.
arrowMethod :: Expr -> [TcType] -> ValueM Expr
arrowMethod method types = foldl ExTyApp method <$> mapM convertCheckedType types

-- | The variables of the command that are in scope, in the order of the
-- environment.
cmdVariables :: ArrowEnv -> ValueM [CmdVariable]
cmdVariables env = do
  locals <- gets vsLocals
  pure
    [ (key, nameText (binderName binder), ty)
    | (key, (binder, ty)) <- Map.toAscList locals,
      not (Set.member key (arrowOuterLocals env))
    ]

-- | The type of the environment: nested pairs that end in the unit type.
cmdEnvironmentType :: ArrowEnv -> [CmdVariable] -> TcType
cmdEnvironmentType env =
  foldr (\(_, _, ty) rest -> arrowPairType env ty rest) (arrowUnitType env)

-- | Bind the variables of an environment value for a body of the given
-- type.
withCmdEnvironment :: ArrowEnv -> [CmdVariable] -> Binder -> TcType -> ValueM Expr -> ValueM Expr
withCmdEnvironment env variables environment resultType body =
  case variables of
    [] -> body
    (key, name, ty) : rest ->
      arrowPairMatch env environment (name, ty) ("_cmd_env", cmdEnvironmentType env rest) resultType $ \binder restBinder ->
        withLocals [(key, (binder, ty))] (withCmdEnvironment env rest restBinder resultType body)

-- | The function @\(env, stk) -> body@ of the input of a command. The body
-- sees the variables of the environment, and it gets the binder of the
-- input and the binder of the stack.
cmdFunction :: ArrowEnv -> [CmdVariable] -> TcType -> TcType -> (Binder -> Binder -> ValueM Expr) -> ValueM Expr
cmdFunction env variables stackType resultType body = do
  let environmentType = cmdEnvironmentType env variables
  input <- freshBinder "_cmd_input" (arrowPairType env environmentType stackType)
  matched <-
    arrowPairMatch env input ("_cmd_env", environmentType) ("_cmd_stack", stackType) resultType $ \environment stack ->
      withCmdEnvironment env variables environment resultType (body input stack)
  pure (ExLam input matched)

-- | The checked types of a command.
cmdChecked :: Syn.Cmd -> ValueM (Syn.TcCmd, Syn.Cmd)
cmdChecked command =
  case command of
    Syn.CmdSourceSpan _ inner -> cmdChecked inner
    Syn.CmdTop _ inner -> cmdChecked inner
    Syn.CmdTc checked inner -> pure (checked, inner)
    _ -> failValue "arrow command does not have its checked types"

-- | Join the arrows of the branches of a choice. Each branch has the type
-- of its input and its arrow. The result has the type of the input of the
-- joined arrow, the function that sends an input to each branch, and the
-- joined arrow:
--
-- > branch1 ||| (branch2 ||| branch3)
--
-- The input of that arrow has the type @Either input1 (Either input2 input3)@.
cmdChoice :: ArrowEnv -> TcType -> [(TcType, Expr)] -> ValueM (TcType, [Expr -> ValueM Expr], Expr)
cmdChoice env resultType branches =
  case branches of
    [] -> failValue "the choice of an arrow command has no branch"
    [(inputType, arrow)] -> pure (inputType, [pure], arrow)
    (inputType, arrow) : rest -> do
      (method, left, right, eitherTyCon) <-
        maybe (failValue "arrow command with a choice does not have its checked choice method") pure (arrowChoice env)
      (restType, restInjections, restArrow) <- cmdChoice env resultType rest
      method' <- arrowMethod method [inputType, restType, resultType]
      left' <- arrowMethod left [inputType, restType]
      right' <- arrowMethod right [inputType, restType]
      pure
        ( TcTyCon eitherTyCon [inputType, restType],
          (pure . ExApp left') : map (\inject value -> ExApp right' <$> inject value) restInjections,
          ExApp (ExApp method' arrow) restArrow
        )

-- | Bind each group variable lazily to its field of a knot value. A group
-- with one variable binds the variable to the knot value itself.
recTupleSelections :: Binder -> TcType -> [(Entity, TcType)] -> ValueM ([Bind], [(Entity, (Binder, TcType))])
recTupleSelections knot tupleType variables =
  case variables of
    [(key, ty)] -> pure ([], [(key, (knot, ty))])
    _ -> do
      constructor <- recTupleConstructor tupleType (length variables)
      tupleType' <- convertCheckedType tupleType
      fields <- mapM (freshBinder "_rec_field" . snd) variables
      selections <-
        mapM
          ( \((key, ty), field) -> do
              variable <- freshBinder "_rec_var" ty
              caseBinder <- freshBinderFromType "_rec_case" tupleType'
              let selection = caseFromList (ExVar (binderName knot)) (Just caseBinder) (binderType field) [Alt (AltData constructor) [] fields (ExVar (binderName field))]
              pure (Bind variable selection, (key, (variable, ty)))
          )
          (zip variables fields)
      pure (map fst selections, map snd selections)

-- | The tuple of the group variables. A group with one variable uses the
-- variable itself.
recTupleValue :: TcType -> [TcType] -> [Expr] -> ValueM Expr
recTupleValue tupleType types values =
  case values of
    [value] -> pure value
    _ -> do
      constructor <- recTupleConstructor tupleType (length values)
      converted <- mapM convertCheckedType types
      pure (foldl ExApp (foldl ExTyApp (ExVar constructor) converted) values)

recTupleConstructor :: TcType -> Int -> ValueM Name
recTupleConstructor tupleType arity =
  case tupleType of
    TcTyCon tyCon _ ->
      pure (Name (tupleConstructorText Syn.Boxed arity) SortDataConstructor (OriginTop (tyConPackageId tyCon) (tyConModuleName tyCon)))
    _ -> failValue ("rec statement tuple has an invalid type: " <> show tupleType)
