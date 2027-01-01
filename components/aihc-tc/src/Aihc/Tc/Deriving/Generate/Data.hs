{-# LANGUAGE OverloadedStrings #-}

-- | The derived methods of Data and Lift.
module Aihc.Tc.Deriving.Generate.Data
  ( liftItems,
    dataItems,
  )
where

import Aihc.Tc.Deriving.Generate.Syntax
  ( Gen (..),
    applyN,
    at,
    atPattern,
    caseOf,
    constructorExpr,
    constructorNameExpr,
    constructorPattern,
    fieldLocals,
    freshLocal,
    intHashLiteral,
    intHashPattern,
    intLiteral,
    isSymbolic,
    lambda,
    listExpr,
    localExpr,
    methodApp,
    methodBind,
    referenceExpr,
    referenceSyntax,
    simpleMatch,
    stringExpr,
  )
import Aihc.Tc.Deriving.References
import Aihc.Tc.Env (DataConFieldInfo (..), DataConInfo (..), DataTypeInfo (..))
import Aihc.Tc.Monad
import Aihc.Tc.Syntax (Decl (..), Expr (..), InstanceDeclItem (..), Pattern (..), ValueDecl (..))
import Aihc.Tc.Types

-- * Lift

-- | @lift@ rebuilds the value as a Template Haskell expression: the
-- constructor by its package, module and spelling, applied to the lifted
-- fields. The fields are lifted in the quoting monad, which the @Quote@
-- constraint of the method makes a @Monad@, and the expression itself is
-- built from the constructors of @Exp@. @liftTyped@ is the same expression,
-- coerced.
liftItems :: Gen -> [DataConInfo] -> TcM [InstanceDeclItem]
liftItems gen constructors = do
  matches <-
    if null constructors
      then do
        -- An empty datatype has no constructor to match. As in GHC, @lift@
        -- takes its argument apart with an empty case.
        emptyValue <- freshLocal gen "x"
        pure [simpleMatch gen [atPattern gen (PVar emptyValue)] (caseOf gen (localExpr gen emptyValue) [])]
      else mapM constructorMatch constructors
  value <- freshLocal gen "x"
  pure
    [ methodBind gen "lift" matches,
      methodBind
        gen
        "liftTyped"
        [ simpleMatch
            gen
            [atPattern gen (PVar value)]
            (applyN gen (referenceExpr gen derivingLiftCodeCoerce) [methodApp gen "lift" [localExpr gen value]])
        ]
    ]
  where
    constructorMatch constructor = do
      fields <- fieldLocals gen "a" constructor
      lifted <- mapM (const (freshLocal gen "e")) fields
      let application = foldl applyLifted (liftedConstructor constructor) lifted
          delivered = applyN gen (referenceExpr gen derivingPure) [application]
      pure
        ( simpleMatch
            gen
            [constructorPattern gen constructor (map Just fields)]
            (foldr liftField delivered (zip fields lifted))
        )
    -- Each field is lifted before the expression is assembled, because a
    -- lift happens in the quoting monad.
    liftField (field, binder) rest =
      applyN
        gen
        (referenceExpr gen derivingBind)
        [methodApp gen "lift" [localExpr gen field], lambda gen binder rest]
    applyLifted function argument =
      applyN gen (referenceExpr gen derivingLiftAppE) [function, localExpr gen argument]
    liftedConstructor constructor =
      applyN gen (referenceExpr gen derivingLiftConE) [constructorNameExpr gen constructor]

-- * Data

-- | The @Data@ methods of a datatype, in the shape GHC derives them.
--
-- @gfoldl@ applies the constructor to its fields one at a time, and
-- @gunfold@ does the same for the constructor that a description selects.
-- @dataTypeOf@ describes the datatype by its qualified name and its
-- constructors, each of which names the description that lists it, and
-- @toConstr@ selects the description of a value from that list.
--
-- A type constructor of kind @Type -> Type@ or @Type -> Type -> Type@ also
-- gets @dataCast1@ or @dataCast2@, as in GHC, so that a generic function
-- can take a special case at the type constructor.
--
-- An empty datatype has no constructor. As in GHC, @gfoldl@ and @toConstr@
-- then take their argument apart with an empty case, @gunfold@ examines the
-- constructor index with an empty case, and @dataTypeOf@ gives an empty
-- list of constructors.
dataItems :: Gen -> DataTypeInfo -> TcM (Maybe [InstanceDeclItem])
dataItems gen dataType = do
  gfoldlMatches <- gfoldlEquations
  unfoldCombine <- freshLocal gen "k"
  unfoldWrap <- freshLocal gen "z"
  description <- freshLocal gen "c"
  tag <- freshLocal gen "t"
  value <- freshLocal gen "x"
  dataTypeBinder <- freshLocal gen "d"
  castItems <- dataCastItems
  let unfold constructor =
        iterate (\inner -> applyN gen (localExpr gen unfoldCombine) [inner]) (applyN gen (localExpr gen unfoldWrap) [constructorExpr gen constructor])
          !! length (dciFields constructor)
      gunfoldBody =
        case constructors of
          [] -> caseOf gen (applyN gen (dataReference dataConstrIndex) [localExpr gen description]) []
          [constructor] -> unfold constructor
          _ ->
            caseOf
              gen
              (applyN gen (dataReference dataConstrIndex) [localExpr gen description])
              [ ( atPattern gen (PCon (referenceSyntax gen derivingIntCon) [] [atPattern gen (PVar tag)]),
                  caseOf
                    gen
                    (localExpr gen tag)
                    ( [(intHashPattern gen index, unfold constructor) | (index, constructor) <- init indexed]
                        <> [(atPattern gen PWildcard, unfold (last constructors))]
                    )
                )
              ]
      -- With two or more constructors, the index of the constructor
      -- description is the constructor index plus one. One alternative for
      -- each constructor would make the code linear in the number of
      -- constructors. A newtype has one constructor, and its value has the
      -- representation of its field, so it does not read the index.
      toConstrBody
        | length constructors < 2 =
            caseOf
              gen
              (localExpr gen value)
              [ ( constructorPattern gen constructor (map (const Nothing) (dciFields constructor)),
                  applyN gen (dataReference dataIndexConstr) [methodApp gen "dataTypeOf" [localExpr gen value], intLiteral gen index]
                )
              | (index, constructor) <- indexed
              ]
        | otherwise =
            applyN
              gen
              (dataReference dataIndexConstr)
              [ methodApp gen "dataTypeOf" [localExpr gen value],
                applyN
                  gen
                  (referenceExpr gen derivingIntCon)
                  [applyN gen (referenceExpr gen derivingIntPlus) [applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value], intHashLiteral gen 1]]
              ]
      -- The description of the datatype is a knot: each constructor
      -- description names the datatype description, which takes the
      -- index of the constructor from the position of its name.
      dataTypeBody =
        at gen $
          ELetDecls
            [DeclValue (FunctionBind dataTypeBinder [simpleMatch gen [] (describeDataType dataTypeBinder)])]
            (localExpr gen dataTypeBinder)
  pure
    ( Just
        ( [ methodBind gen "gfoldl" gfoldlMatches,
            methodBind gen "gunfold" [simpleMatch gen [atPattern gen (PVar unfoldCombine), atPattern gen (PVar unfoldWrap), atPattern gen (PVar description)] gunfoldBody],
            methodBind gen "toConstr" [simpleMatch gen [atPattern gen (PVar value)] toConstrBody],
            methodBind gen "dataTypeOf" [simpleMatch gen [atPattern gen PWildcard] dataTypeBody]
          ]
            <> castItems
        )
    )
  where
    constructors = dtiConstructors dataType
    indexed = zip [1 :: Integer ..] constructors
    dataReference select = referenceExpr gen (select . derivingData)
    gfoldlEquations
      | null constructors = do
          emptyValue <- freshLocal gen "x"
          pure [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard, atPattern gen (PVar emptyValue)] (caseOf gen (localExpr gen emptyValue) [])]
      -- Each constructor without fields gives @z@ the value itself. One
      -- equation for all of them keeps the case small. The strict pattern
      -- keeps the evaluation of the value.
      | length (filter (null . dciFields) constructors) >= 2 = do
          wrap <- freshLocal gen "z"
          other <- freshLocal gen "x"
          matches <- mapM gfoldlMatch (filter (not . null . dciFields) constructors)
          let shared =
                simpleMatch
                  gen
                  [atPattern gen PWildcard, atPattern gen (PVar wrap), atPattern gen (PStrict (atPattern gen (PVar other)))]
                  (applyN gen (localExpr gen wrap) [localExpr gen other])
          pure (matches <> [shared])
      | otherwise = mapM gfoldlMatch constructors
    gfoldlMatch constructor = do
      combine <- freshLocal gen "k"
      wrap <- freshLocal gen "z"
      fields <- fieldLocals gen "a" constructor
      let body =
            foldl
              (\inner field -> applyN gen (localExpr gen combine) [inner, localExpr gen field])
              (applyN gen (localExpr gen wrap) [constructorExpr gen constructor])
              fields
      pure
        ( simpleMatch
            gen
            [atPattern gen (PVar combine), atPattern gen (PVar wrap), constructorPattern gen constructor (map Just fields)]
            body
        )
    describeDataType dataTypeBinder =
      applyN
        gen
        (dataReference dataMkDataType)
        [ stringExpr gen (tyConModuleName (dtiTyCon dataType) <> "." <> dtiName dataType),
          at gen (listExpr gen (map (describeConstructor dataTypeBinder) constructors))
        ]
    describeConstructor dataTypeBinder constructor =
      applyN
        gen
        (dataReference dataMkConstr)
        [ localExpr gen dataTypeBinder,
          stringExpr gen (dciName constructor),
          at gen (listExpr gen [stringExpr gen label | Just label <- map dcfiLabel (dciFields constructor)]),
          dataReference (if isSymbolic (dciName constructor) then dataInfix else dataPrefix)
        ]
    -- GHC gives the casts only to a type constructor whose parameters and
    -- result all have kind 'Type'.
    dataCastItems
      | all (isLiftedTypeKind . tvKind) (dtiTyVars dataType) && isLiftedTypeKind (dtiResultKind dataType) =
          case length (dtiTyVars dataType) of
            1 -> castItem "dataCast1" dataGcast1
            2 -> castItem "dataCast2" dataGcast2
            _ -> pure []
      | otherwise = pure []
    castItem name select = do
      function <- freshLocal gen "f"
      pure [methodBind gen name [simpleMatch gen [atPattern gen (PVar function)] (applyN gen (dataReference select) [localExpr gen function])]]
    isLiftedTypeKind kind =
      case kind of
        KType -> True
        _ -> False
