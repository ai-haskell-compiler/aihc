{-# LANGUAGE OverloadedStrings #-}

-- | The values that an arrow command uses.
module Aihc.Fc.Desugar.Value.Expr.Command
  ( arrowOfType,
    arrowPairValue,
    arrowUnitValue,
    arrowArrValue,
    arrowComposeValue,
    arrowFirstValue,
    withCmdVariables,
    cmdInputType,
    cmdEnvironmentValue,
    cmdResultType,
    cmdRecSpecs,
    cmdKnotSelections,
  )
where

import Aihc.Fc.Desugar.Value.Arrow
  ( ArrowEnv (..),
    arrowMethod,
    arrowPairMatch,
    arrowPairType,
    cmdChecked,
    cmdEnvironmentType,
    recTupleConstructor,
    recTupleValue,
  )
import Aihc.Fc.Desugar.Value.Expr.Statement (peelDoStatement)
import Aihc.Fc.Desugar.Value.Group (CmdVariable, localDeclSpecs)
import Aihc.Fc.Desugar.Value.Monad (ValueM, freshBinder, lookupLocal, withLocals)
import Aihc.Fc.Desugar.Value.Pattern (patternBinderSpecs)
import Aihc.Fc.Syntax
import Aihc.Resolve (Entity (..))
import Aihc.Tc.Syntax qualified as Syn
import Aihc.Tc.Types (TcType (..))
import Aihc.Tc.Types qualified as Tc

-- | The type @a input output@.
arrowOfType :: ArrowEnv -> TcType -> TcType -> TcType
arrowOfType env input = Tc.mkAppTy (Tc.mkAppTy (arrowType env) input)

arrowPairValue :: ArrowEnv -> (Expr, TcType) -> (Expr, TcType) -> ValueM Expr
arrowPairValue env (left, leftType) (right, rightType) =
  recTupleValue (arrowPairType env leftType rightType) [leftType, rightType] [left, right]

arrowUnitValue :: ArrowEnv -> ValueM Expr
arrowUnitValue env = ExVar <$> recTupleConstructor (arrowUnitType env) 0

-- | @arr f@ for @f :: input -> output@.
arrowArrValue :: ArrowEnv -> TcType -> TcType -> Expr -> ValueM Expr
arrowArrValue env input output function = do
  method <- arrowMethod (arrowArr env) [input, output]
  pure (ExApp method function)

-- | @left >>> right@ for @left :: a input middle@ and @right :: a middle output@.
arrowComposeValue :: ArrowEnv -> TcType -> TcType -> TcType -> Expr -> Expr -> ValueM Expr
arrowComposeValue env input middle output left right = do
  method <- arrowMethod (arrowCompose env) [input, middle, output]
  pure (ExApp (ExApp method left) right)

-- | @first arrow@ for @arrow :: a input output@ beside a value of the type
-- @other@.
arrowFirstValue :: ArrowEnv -> TcType -> TcType -> TcType -> Expr -> ValueM Expr
arrowFirstValue env input output other arrow = do
  method <- arrowMethod (arrowFirst env) [input, output, other]
  pure (ExApp method arrow)

-- | Put variables of a command in scope for the code that makes the arrows
-- after their binder. That code is not in the scope of the binder itself.
-- Thus each function of the environment binds the variables again, and no
-- expression uses the binders that this function makes.
withCmdVariables :: [CmdVariable] -> ValueM a -> ValueM a
withCmdVariables specs action = do
  locals <- mapM (\(key, name, ty) -> (\binder -> (key, (binder, ty))) <$> freshBinder name ty) specs
  withLocals locals action

-- | The type @(env, stk)@ of the input of the arrow of a command.
cmdInputType :: ArrowEnv -> [CmdVariable] -> TcType -> TcType
cmdInputType env variables = arrowPairType env (cmdEnvironmentType env variables)

-- | The environment value of the variables, from the binders in scope.
cmdEnvironmentValue :: ArrowEnv -> [CmdVariable] -> ValueM Expr
cmdEnvironmentValue env variables =
  case variables of
    [] -> arrowUnitValue env
    (key, name, ty) : rest -> do
      (binder, _) <- lookupLocal key name
      rest' <- cmdEnvironmentValue env rest
      arrowPairValue env (ExVar (binderName binder), ty) (rest', cmdEnvironmentType env rest)

cmdResultType :: Syn.Cmd -> ValueM TcType
cmdResultType command = Syn.tcCmdResult . fst <$> cmdChecked command

-- | The variables that the statements of a @rec@ statement bind.
cmdRecSpecs :: [Syn.DoStmt Syn.Cmd] -> ValueM [CmdVariable]
cmdRecSpecs statements = concat <$> mapM statementSpecs statements
  where
    statementSpecs statement =
      case peelDoStatement statement of
        Syn.DoBind _ pattern' _ -> patternBinderSpecs pattern'
        Syn.DoLetDecls declarations -> localDeclSpecs declarations
        Syn.DoRecStmt _ _ inner -> cmdRecSpecs inner
        _ -> pure []

-- | Bind each variable of a knot lazily to its field of the knot value.
-- The knot value has the type of an environment of the variables.
cmdKnotSelections :: ArrowEnv -> Binder -> [CmdVariable] -> ValueM ([Bind], [(Entity, (Binder, TcType))])
cmdKnotSelections env knot variables =
  case variables of
    [] -> pure ([], [])
    (key, name, ty) : rest -> do
      let restType = cmdEnvironmentType env rest
          select resultType field = arrowPairMatch env knot (name, ty) ("_rec_knot", restType) resultType (\value restKnot -> pure (ExVar (binderName (field value restKnot))))
      variable <- freshBinder name ty
      restKnot <- freshBinder "_rec_knot" restType
      variableValue <- select ty const
      restValue <- select restType (\_ second -> second)
      (binds, locals) <- cmdKnotSelections env restKnot rest
      pure (Bind variable variableValue : Bind restKnot restValue : binds, (key, (variable, ty)) : locals)
