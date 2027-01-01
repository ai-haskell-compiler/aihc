{-# LANGUAGE OverloadedStrings #-}

-- | The derived methods of the classes of the Haskell report: Eq, Ord,
-- Show, Read, Bounded, Enum, and Ix.
module Aihc.Tc.Deriving.Generate.Report
  ( eqItems,
    ordItems,
    showItems,
    readItems,
    boundedItems,
    enumItems,
    ixItems,
  )
where

import Aihc.Resolve (OperatorFixity (..))
import Aihc.Tc.Deriving.Generate.Syntax
  ( Gen (..),
    applyN,
    at,
    atPattern,
    caseOf,
    constructorExpr,
    constructorPattern,
    fieldLocals,
    freshLocal,
    intHashLiteral,
    intHashPattern,
    intLiteral,
    isSymbolic,
    lambda,
    letExpr,
    listExpr,
    localExpr,
    methodApp,
    methodBind,
    methodExpr,
    prefixConstructorText,
    referenceExpr,
    referenceExprOf,
    referencePattern,
    referenceSyntax,
    simpleMatch,
    stringExpr,
    tupleExpr,
    tuplePattern,
  )
import Aihc.Tc.Deriving.Generate.Table (showParts, unliftedFieldOperators)
import Aihc.Tc.Deriving.References
import Aihc.Tc.Env (DataConFieldInfo (..), DataConInfo (..), DataConSourceForm (..))
import Aihc.Tc.Error (TcErrorKind (..))
import Aihc.Tc.Monad
import Aihc.Tc.Syntax (Decl (..), Expr (..), InstanceDeclItem (..), Pattern (..), TupleFlavor (..), ValueDecl (..))
import Aihc.Tc.Types
import Control.Monad (foldM)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T

-- * Eq

-- | The equality equations. A lifted field compares with @(==)@ of its
-- instance; an unlifted field has no instance and compares with the
-- primitive operator of its type, as GHC does.
--
-- An enumeration with many constructors compares the constructor indices,
-- as GHC does. One equation for each constructor would make the code
-- linear in the number of constructors. The threshold is the one of
-- 'ordItems'.
eqItems :: Gen -> [(DataConInfo, [TcType])] -> TcM [InstanceDeclItem]
eqItems gen constructors
  -- An empty datatype has no value to compare. As in GHC, @(==)@ is
  -- 'True' and does not force its arguments.
  | null constructors =
      pure [methodBind gen "==" [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard] (referenceExpr gen derivingTrue)]]
  | length constructors >= 4,
    all (null . dciFields . fst) constructors = do
      left <- freshLocal gen "x"
      right <- freshLocal gen "y"
      leftIndex <- freshLocal gen "i"
      rightIndex <- freshLocal gen "j"
      let less first second = applyN gen (referenceExpr gen derivingIntLess) [localExpr gen first, localExpr gen second]
          bindIndex index value inner =
            caseOf gen (applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value]) [(atPattern gen (PVar index), inner)]
          false = (atPattern gen PWildcard, referenceExpr gen derivingFalse)
          body =
            bindIndex leftIndex left $
              bindIndex rightIndex right $
                caseOf
                  gen
                  (less leftIndex rightIndex)
                  [ (intHashPattern gen 0, caseOf gen (less rightIndex leftIndex) [(intHashPattern gen 0, referenceExpr gen derivingTrue), false]),
                    false
                  ]
      pure [methodBind gen "==" [simpleMatch gen [atPattern gen (PVar left), atPattern gen (PVar right)] body]]
  | otherwise = do
      matches <- mapM constructorMatch constructors
      let fallback = [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard] (referenceExpr gen derivingFalse) | length constructors > 1]
      pure [methodBind gen "==" (matches <> fallback)]
  where
    constructorMatch (constructor, fieldTypes) = do
      lefts <- fieldLocals gen "a" constructor
      rights <- fieldLocals gen "b" constructor
      pure
        ( simpleMatch
            gen
            [constructorPattern gen constructor (map Just lefts), constructorPattern gen constructor (map Just rights)]
            (conjunction (zipWith3 fieldEquality lefts rights fieldTypes))
        )
    fieldEquality left right fieldType =
      case unliftedFieldOperators gen fieldType of
        Just operators -> primitiveTest gen (applyN gen (referenceExprOf gen (unliftedFieldEq operators)) [localExpr gen left, localExpr gen right])
        Nothing -> methodApp gen "==" [localExpr gen left, localExpr gen right]
    conjunction tests =
      case tests of
        [] -> referenceExpr gen derivingTrue
        [test] -> test
        test : rest ->
          caseOf
            gen
            test
            [ (referencePattern gen derivingTrue, conjunction rest),
              (referencePattern gen derivingFalse, referenceExpr gen derivingFalse)
            ]

-- | The 'Bool' of a primitive comparison, whose @Int#@ result is @0#@ for
-- false and any other value for true.
primitiveTest :: Gen -> Expr -> Expr
primitiveTest gen test =
  caseOf
    gen
    test
    [ (intHashPattern gen 0, referenceExpr gen derivingFalse),
      (atPattern gen PWildcard, referenceExpr gen derivingTrue)
    ]

-- * Ord

-- | The @compare@ equations. A lifted field compares with @compare@ of its
-- instance; an unlifted field compares with the less-than and equality
-- operators of its type, as GHC does.
--
-- A datatype with many constructors compares the constructor indices of two
-- different constructors, as GHC does. A case with one alternative for each
-- earlier constructor would make the code quadratic in the number of
-- constructors. An enumeration only compares the indices.
ordItems :: Gen -> [(DataConInfo, [TcType])] -> TcM [InstanceDeclItem]
ordItems gen constructors =
  case constructors of
    -- An empty datatype has no value to compare. As in GHC, @compare@ is
    -- 'EQ' and does not force its arguments.
    [] ->
      pure [methodBind gen "compare" [simpleMatch gen [atPattern gen PWildcard, atPattern gen PWildcard] (referenceExpr gen derivingEQ)]]
    [(constructor, fieldTypes)] -> do
      lefts <- fieldLocals gen "a" constructor
      rights <- fieldLocals gen "b" constructor
      pure
        [ methodBind
            gen
            "compare"
            [simpleMatch gen [constructorPattern gen constructor (map Just lefts), constructorPattern gen constructor (map Just rights)] (compareFields (zip3 lefts rights fieldTypes))]
        ]
    _
      | useIndices,
        all (null . dciFields . fst) constructors -> do
          left <- freshLocal gen "x"
          right <- freshLocal gen "y"
          leftIndex <- freshLocal gen "i"
          rightIndex <- freshLocal gen "j"
          let less first second = applyN gen (referenceExpr gen derivingIntLess) [localExpr gen first, localExpr gen second]
              body =
                bindIndex leftIndex left $
                  bindIndex rightIndex right $
                    caseOf
                      gen
                      (less leftIndex rightIndex)
                      [ (intHashPattern gen 0, caseOf gen (less rightIndex leftIndex) [(intHashPattern gen 0, referenceExpr gen derivingEQ), (atPattern gen PWildcard, referenceExpr gen derivingGT)]),
                        (atPattern gen PWildcard, referenceExpr gen derivingLT)
                      ]
          pure [methodBind gen "compare" [simpleMatch gen [atPattern gen (PVar left), atPattern gen (PVar right)] body]]
    _ -> do
      left <- freshLocal gen "x"
      right <- freshLocal gen "y"
      alternatives <- mapM (outerAlternative right) (zip [0 :: Int ..] constructors)
      pure [methodBind gen "compare" [simpleMatch gen [atPattern gen (PVar left), atPattern gen (PVar right)] (caseOf gen (localExpr gen left) alternatives)]]
  where
    lastIndex = length constructors - 1
    -- The threshold is the one at which a case selects its alternative from
    -- the constructor index.
    useIndices = length constructors >= 4
    constructorIndex value = applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value]
    bindIndex index value body = caseOf gen (constructorIndex value) [(atPattern gen (PVar index), body)]
    -- The constructors before this one compare greater, the same
    -- constructor compares its fields, and every later one compares less.
    outerAlternative right (index, (constructor, fieldTypes)) = do
      lefts <- fieldLocals gen "a" constructor
      rights <- fieldLocals gen "b" constructor
      let earlier =
            [ (constructorPattern gen other (map (const Nothing) (dciFields other)), referenceExpr gen derivingGT)
            | (other, _) <- take index constructors
            ]
          same = (constructorPattern gen constructor (map Just rights), compareFields (zip3 lefts rights fieldTypes))
          later = [(atPattern gen PWildcard, referenceExpr gen derivingLT) | index < lastIndex]
          -- The other constructor is earlier when its index is less.
          different =
            ( atPattern gen PWildcard,
              caseOf
                gen
                (applyN gen (referenceExpr gen derivingIntLess) [constructorIndex right, intHashLiteral gen (toInteger index)])
                [ (intHashPattern gen 0, referenceExpr gen derivingLT),
                  (atPattern gen PWildcard, referenceExpr gen derivingGT)
                ]
            )
          others
            | useIndices && index > 0 && index < lastIndex = [different]
            | otherwise = earlier <> later
      pure (constructorPattern gen constructor (map Just lefts), caseOf gen (localExpr gen right) (same : others))
    compareFields fields =
      case fields of
        [] -> referenceExpr gen derivingEQ
        [field] -> compareField field
        field : rest ->
          caseOf
            gen
            (compareField field)
            [ (referencePattern gen derivingLT, referenceExpr gen derivingLT),
              (referencePattern gen derivingGT, referenceExpr gen derivingGT),
              (referencePattern gen derivingEQ, compareFields rest)
            ]
    compareField (left, right, fieldType) =
      case unliftedFieldOperators gen fieldType of
        Just operators ->
          let operator select = applyN gen (referenceExprOf gen (select operators)) [localExpr gen left, localExpr gen right]
              orderingWhenNotLess =
                caseOf
                  gen
                  (operator unliftedFieldEq)
                  [ (intHashPattern gen 0, referenceExpr gen derivingGT),
                    (atPattern gen PWildcard, referenceExpr gen derivingEQ)
                  ]
           in caseOf
                gen
                (operator unliftedFieldLt)
                [ (intHashPattern gen 0, orderingWhenNotLess),
                  (atPattern gen PWildcard, referenceExpr gen derivingLT)
                ]
        Nothing -> methodApp gen "compare" [localExpr gen left, localExpr gen right]

-- * Show

showItems :: Gen -> [(DataConInfo, [TcType])] -> TcM [InstanceDeclItem]
showItems gen constructors
  -- An empty datatype has no constructor to match. As in GHC, @showsPrec@
  -- takes its argument apart with an empty case.
  | null constructors = do
      value <- freshLocal gen "x"
      pure [methodBind gen "showsPrec" [simpleMatch gen [atPattern gen PWildcard, atPattern gen (PVar value)] (caseOf gen (localExpr gen value) [])]]
  | otherwise = do
      matches <- mapM constructorMatch constructors
      pure [methodBind gen "showsPrec" matches]
  where
    constructorMatch (constructor, fieldTypes)
      | null (dciFields constructor) = do
          body <- showStringExpr (prefixConstructorText constructor)
          pure (simpleMatch gen [atPattern gen PWildcard, constructorPattern gen constructor []] body)
      | otherwise = do
          precedence <- freshLocal gen "d"
          fields <- fieldLocals gen "a" constructor
          suffix <- freshLocal gen "s"
          rendering <- freshLocal gen "k"
          tail' <- freshLocal gen "t"
          let (parenPrecedence, parts) = showParts constructor (zip fields fieldTypes)
              pieces = map (either showStringPiece (uncurry showsPrecPiece)) parts
          rendered <- chainPieces pieces (localExpr gen tail')
          let -- @showParen (d >= p) k s@, with the rendering @k@ bound once
              -- so the pieces are not written out for both branches.
              body =
                lambda gen suffix $
                  applyN
                    gen
                    ( lambda gen rendering $
                        caseOf
                          gen
                          (applyN gen (referenceExpr gen derivingGreaterOrEqual) [localExpr gen precedence, intLiteral gen parenPrecedence])
                          [ (referencePattern gen derivingTrue, cons '(' (applyN gen (localExpr gen rendering) [cons ')' (localExpr gen suffix)])),
                            (referencePattern gen derivingFalse, applyN gen (localExpr gen rendering) [localExpr gen suffix])
                          ]
                    )
                    [lambda gen tail' rendered]
          pure (simpleMatch gen [atPattern gen (PVar precedence), constructorPattern gen constructor (map Just fields)] body)
    -- Apply each piece to the rest of the output, from the last piece to
    -- the first. The rest of the output is the lazy argument of a
    -- @showsPrec@ piece. If the rest is not a variable, a @let@ binds it
    -- before the piece uses it. The binding of each piece refers only to
    -- its field and to the binding of the next piece. Without the @let@,
    -- the argument of each @showsPrec@ is a thunk that contains all of
    -- the later fields, and the code of a record grows with the square of
    -- the number of fields.
    chainPieces pieces tailExpr = do
      (bindings, rendered, _) <- foldM addPiece ([], tailExpr, True) (reverse pieces)
      pure (foldr (\(name, value) body -> letExpr gen name value body) rendered bindings)
    addPiece (bindings, rest, restIsVariable) (lazyRest, piece)
      | lazyRest && not restIsVariable = do
          name <- freshLocal gen "r"
          pure (bindings <> [(name, rest)], piece (localExpr gen name), False)
      | otherwise = pure (bindings, piece rest, False)
    -- @showString text@ as a chain of list constructors, so the rendering
    -- needs nothing beyond the primitive package.
    showStringPiece text = (False, \rest -> showStringText text rest)
    showStringText text rest = foldr cons rest (T.unpack text)
    showsPrecPiece precedence (field, fieldType) = (True, showsPrecText precedence (field, fieldType))
    showsPrecText precedence (field, fieldType) rest =
      case unliftedFieldShow =<< unliftedFieldOperators gen fieldType of
        Just (boxConstructor, suffix) ->
          methodApp gen "showsPrec" [intLiteral gen 0, applyN gen (referenceExprOf gen boxConstructor) [localExpr gen field], showStringText suffix rest]
        Nothing -> methodApp gen "showsPrec" [intLiteral gen precedence, localExpr gen field, rest]
    showStringExpr text = do
      suffix <- freshLocal gen "s"
      pure (lambda gen suffix (showStringText text (localExpr gen suffix)))
    cons character rest = applyN gen (referenceExpr gen derivingCons) [at gen (EChar Nothing character (T.pack (show character))), rest]

-- * Read

-- | The @Read@ methods of a datatype, in the shape GHC derives: one
-- @readPrec@ alternative for each constructor, and the list methods that
-- break the mutual recursion of the class defaults.
readItems :: Gen -> [DataConInfo] -> TcM [InstanceDeclItem]
readItems gen constructors = do
  alternatives <- mapM constructorParser constructors
  let body =
        case alternatives of
          [] -> referenceExpr gen derivingReadFail
          first : rest -> foldl alternative first rest
  -- The class defaults give the other three methods. They do not call each
  -- other, so @readPrec@ alone is a complete instance.
  pure [methodBind gen "readPrec" [simpleMatch gen [] (applyN gen (referenceExpr gen derivingReadParens) [body])]]
  where
    alternative left right = applyN gen (referenceExpr gen derivingReadAlternative) [left, right]

    -- The parser of one constructor. A nullary constructor needs no
    -- precedence context, because it consumes one lexeme.
    constructorParser constructor
      | null (dciFields constructor) =
          pure (constructorStart constructor)
      | otherwise = do
          fields <- fieldLocals gen "a" constructor
          let (precedence, parser) = constructorBody constructor fields
          pure (atPrecedence precedence parser)

    -- The precedence context of the alternative, and the parser inside it.
    -- The parser reads the constructor and applies it to one field at a
    -- time. With a function for each field, each function would hold all of
    -- the fields before it, and the code of a record would grow with the
    -- square of the number of fields.
    constructorBody constructor fields =
      case dciSourceForm constructor of
        RecordDataCon ->
          ( 11,
            applyN gen (referenceExpr gen derivingReadRecordEnd) [foldl recordField (constructorStart constructor) (zip ("{" : repeat ",") (map dcfiLabel (dciFields constructor)))]
          )
        InfixDataCon fixity
          | [left, right] <- fields ->
              ( toInteger (operatorFixityPrecedence fixity),
                bindParse
                  stepReadPrec
                  left
                  ( thenParse
                      (expectInfixName constructor)
                      (bindParse stepReadPrec right (returnParse (applyN gen (constructorExpr gen constructor) (map (localExpr gen) fields))))
                  )
              )
        _ -> (10, foldl argument (constructorStart constructor) fields)
    argument parser _ = applyN gen (referenceExpr gen derivingReadArgument) [parser, methodExpr gen "readPrec"]
    recordField parser (punctuation, label) =
      let text = fromMaybe "" label
          reader = if isSymbolic text then derivingReadSymRecordField else derivingReadRecordField
       in applyN gen (referenceExpr gen reader) [parser, stringExpr gen punctuation, stringExpr gen text, methodExpr gen "readPrec"]
    -- The parser of the constructor name, which gives the constructor.
    constructorStart constructor
      | isSymbolic (dciName constructor) = thenParse (expectConstructorName constructor) (returnParse (constructorExpr gen constructor))
      | otherwise = applyN gen (referenceExpr gen derivingReadConstructor) [stringExpr gen (dciName constructor), constructorExpr gen constructor]

    -- A symbolic constructor in prefix position keeps its parentheses,
    -- which lex as separate tokens.
    expectConstructorName constructor
      | isSymbolic (dciName constructor) =
          thenParse
            (expectPunc "(")
            (thenParse (expectLexeme derivingLexemeSymbol (dciName constructor)) (expectPunc ")"))
      | otherwise = expectIdent (dciName constructor)

    -- A backquoted constructor lexes as three tokens, an operator as one.
    expectInfixName constructor
      | isSymbolic (dciName constructor) = expectLexeme derivingLexemeSymbol (dciName constructor)
      | otherwise =
          thenParse
            (expectPunc "`")
            (thenParse (expectLexeme derivingLexemeIdent (dciName constructor)) (expectPunc "`"))

    atPrecedence precedence parser =
      applyN gen (referenceExpr gen derivingReadPrecContext) [intLiteral gen precedence, parser]
    stepReadPrec = applyN gen (referenceExpr gen derivingReadStep) [methodExpr gen "readPrec"]
    expectIdent = expectLexeme derivingLexemeIdent
    expectPunc = expectLexeme derivingLexemePunc
    expectLexeme select text =
      applyN gen (referenceExpr gen derivingReadExpect) [applyN gen (referenceExpr gen select) [stringExpr gen text]]
    thenParse first rest = applyN gen (referenceExpr gen derivingThen) [first, rest]
    bindParse parser binder rest =
      applyN gen (referenceExpr gen derivingBind) [parser, lambda gen binder rest]
    returnParse value = applyN gen (referenceExpr gen derivingReturn) [value]

-- * Bounded

boundedItems :: Gen -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
boundedItems gen constructors
  | all (null . dciFields) constructors,
    first : _ <- constructors =
      pure (Just [bound "minBound" (constructorExpr gen first), bound "maxBound" (constructorExpr gen (last constructors))])
  | [constructor] <- constructors =
      pure
        ( Just
            [ bound "minBound" (applyN gen (constructorExpr gen constructor) (map (const (methodExpr gen "minBound")) (dciFields constructor))),
              bound "maxBound" (applyN gen (constructorExpr gen constructor) (map (const (methodExpr gen "maxBound")) (dciFields constructor)))
            ]
        )
  | otherwise = do
      emitError (genSpan gen) (OtherError "stock Bounded deriving requires an enumeration or a single-constructor type")
      pure Nothing
  where
    bound name body = methodBind gen name [simpleMatch gen [] body]

-- * Enum

-- | The @Enum@ methods of an enumeration, in the shape GHC derives them.
--
-- Only a datatype whose constructors all have no fields can be enumerated,
-- so a constructor with a field is reported rather than given a body it
-- could not write. The constructors are numbered from zero in declaration
-- order, which is the numbering 'Bounded' and 'Ord' already agree with.
--
-- The tag is unboxed on both sides, so neither direction needs a numeric
-- class: @fromEnum@ boxes the constructor index of the value, and @toEnum@
-- switches on the unboxed tag. Neither is a chain of comparisons, so a
-- @200@-constructor enumeration costs at most a single switch.
--
-- An argument outside the enumeration matches no equation, which is the
-- runtime failure the compiler already reports for a case without a
-- matching alternative: @toEnum@ leaves the tags beside the enumeration
-- unmatched, and @succ@ and @pred@ the two ends. A datatype with a single
-- constructor has no step between neighbours at all, so it takes the class
-- defaults for @succ@ and @pred@, which fail through @toEnum@ instead.
--
-- @enumFrom@ and @enumFromThen@ are the two methods whose class defaults
-- run to the bounds of 'Int' rather than to the last constructor, so both
-- are written here against the constructors of the datatype.
enumItems :: Gen -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
enumItems gen constructors
  | first : _ <- constructors,
    all (null . dciFields) constructors = do
      let lastConstructor = last constructors
      toEnumTag <- freshLocal gen "t"
      fromEnumValue <- freshLocal gen "x"
      fromValue <- freshLocal gen "x"
      thenFirst <- freshLocal gen "x"
      thenSecond <- freshLocal gen "y"
      pure
        ( Just
            ( [ methodBind
                  gen
                  "fromEnum"
                  [ simpleMatch
                      gen
                      [atPattern gen (PVar fromEnumValue)]
                      (applyN gen (referenceExpr gen derivingIntCon) [applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen fromEnumValue]])
                  ],
                methodBind
                  gen
                  "toEnum"
                  [ simpleMatch
                      gen
                      [atPattern gen (PCon (referenceSyntax gen derivingIntCon) [] [atPattern gen (PVar toEnumTag)])]
                      ( caseOf
                          gen
                          (localExpr gen toEnumTag)
                          [(intHashPattern gen index, constructorExpr gen constructor) | (index, constructor) <- indexed]
                      )
                  ]
              ]
                <> step "succ" (zip constructors (drop 1 constructors))
                <> step "pred" (zip (drop 1 constructors) constructors)
                <> [ methodBind
                       gen
                       "enumFrom"
                       [ simpleMatch
                           gen
                           [atPattern gen (PVar fromValue)]
                           (methodApp gen "enumFromTo" [localExpr gen fromValue, constructorExpr gen lastConstructor])
                       ],
                     methodBind
                       gen
                       "enumFromThen"
                       [ simpleMatch
                           gen
                           [atPattern gen (PVar thenFirst), atPattern gen (PVar thenSecond)]
                           ( caseOf
                               gen
                               ( applyN
                                   gen
                                   (referenceExpr gen derivingGreaterOrEqual)
                                   [methodApp gen "fromEnum" [localExpr gen thenSecond], methodApp gen "fromEnum" [localExpr gen thenFirst]]
                               )
                               [ (referencePattern gen derivingTrue, enumFromThenToward thenFirst thenSecond lastConstructor),
                                 (referencePattern gen derivingFalse, enumFromThenToward thenFirst thenSecond first)
                               ]
                           )
                       ]
                   ]
            )
        )
  | otherwise = do
      emitError (genSpan gen) (OtherError "stock Enum deriving requires an enumeration: a datatype with at least one constructor, none of which has a field")
      pure Nothing
  where
    indexed = zip [0 :: Integer ..] constructors
    -- One equation per neighbouring pair. A datatype with a single
    -- constructor has no pair, and then the method is left to the class
    -- default rather than written as an equation group without equations.
    step name pairs =
      [ methodBind gen name [simpleMatch gen [constructorPattern gen from []] (constructorExpr gen to) | (from, to) <- pairs]
      | not (null pairs)
      ]
    enumFromThenToward from second limit =
      methodApp gen "enumFromThenTo" [localExpr gen from, localExpr gen second, constructorExpr gen limit]

-- * Ix

-- | The @Ix@ methods of an enumeration or of a datatype with one
-- constructor, in the shape GHC derives them.
--
-- For an enumeration, the methods read the constructor index of each value, which is the
-- numbering of the derived @Ord@ and @Enum@ instances. @unsafeIndex@ is the
-- difference of two indices. @inRange@ compares the index of the value with
-- the two bounds. @range@ walks from the lower bound to the upper bound with
-- one local function. Each equation of that function gives one constructor
-- and the walk from the next one, so the code is linear in the number of
-- constructors. @index@, @rangeSize@ and @unsafeRangeSize@ keep their class
-- defaults, as in GHC.
ixItems :: Gen -> [DataConInfo] -> TcM (Maybe [InstanceDeclItem])
ixItems gen constructors
  | _ : _ <- constructors,
    all (null . dciFields) constructors = do
      rangeLower <- freshLocal gen "l"
      rangeUpper <- freshLocal gen "u"
      lowerIndex <- freshLocal gen "i"
      upperIndex <- freshLocal gen "j"
      walk <- freshLocal gen "walk"
      indexLower <- freshLocal gen "l"
      indexValue <- freshLocal gen "x"
      inLower <- freshLocal gen "l"
      inUpper <- freshLocal gen "u"
      inValue <- freshLocal gen "x"
      inLowerIndex <- freshLocal gen "i"
      inUpperIndex <- freshLocal gen "j"
      inValueIndex <- freshLocal gen "k"
      let walkMatch (index, constructor) following =
            simpleMatch gen [constructorPattern gen constructor []] $
              case following of
                Just next ->
                  applyN
                    gen
                    (referenceExpr gen derivingCons)
                    [ constructorExpr gen constructor,
                      caseOf
                        gen
                        (less (intHashLiteral gen index) (localExpr gen upperIndex))
                        [ (intHashPattern gen 0, at gen (listExpr gen [])),
                          (atPattern gen PWildcard, applyN gen (localExpr gen walk) [constructorExpr gen next])
                        ]
                    ]
                Nothing -> at gen (listExpr gen [constructorExpr gen constructor])
          rangeBody =
            bindIndex lowerIndex rangeLower $
              bindIndex upperIndex rangeUpper $
                caseOf
                  gen
                  (less (localExpr gen upperIndex) (localExpr gen lowerIndex))
                  [ ( intHashPattern gen 0,
                      at gen $
                        ELetDecls
                          [DeclValue (FunctionBind walk (zipWith walkMatch indexed (map Just (drop 1 constructors) <> [Nothing])))]
                          (applyN gen (localExpr gen walk) [localExpr gen rangeLower])
                    ),
                    (atPattern gen PWildcard, at gen (listExpr gen []))
                  ]
          indexBody =
            applyN
              gen
              (referenceExpr gen derivingIntCon)
              [applyN gen (referenceExpr gen derivingIntMinus) [tag indexValue, tag indexLower]]
          false = referenceExpr gen derivingFalse
          inRangeBody =
            bindIndex inLowerIndex inLower $
              bindIndex inUpperIndex inUpper $
                bindIndex inValueIndex inValue $
                  caseOf
                    gen
                    (less (localExpr gen inValueIndex) (localExpr gen inLowerIndex))
                    [ ( intHashPattern gen 0,
                        caseOf
                          gen
                          (less (localExpr gen inUpperIndex) (localExpr gen inValueIndex))
                          [(intHashPattern gen 0, referenceExpr gen derivingTrue), (atPattern gen PWildcard, false)]
                      ),
                      (atPattern gen PWildcard, false)
                    ]
      pure
        ( Just
            [ methodBind gen "range" [simpleMatch gen [tuplePattern gen [rangeLower, rangeUpper]] rangeBody],
              methodBind
                gen
                "unsafeIndex"
                [simpleMatch gen [atPattern gen (PTuple Boxed [atPattern gen (PVar indexLower), atPattern gen PWildcard]), atPattern gen (PVar indexValue)] indexBody],
              methodBind gen "inRange" [simpleMatch gen [tuplePattern gen [inLower, inUpper], atPattern gen (PVar inValue)] inRangeBody]
            ]
        )
  | [constructor] <- constructors = Just <$> productIxItems gen constructor
  | otherwise = do
      emitError (genSpan gen) (OtherError "stock Ix deriving requires an enumeration or a datatype with one constructor")
      pure Nothing
  where
    indexed = zip [0 :: Integer ..] constructors
    less first second = applyN gen (referenceExpr gen derivingIntLess) [first, second]
    tag value = applyN gen (referenceExpr gen derivingDataToTag) [localExpr gen value]
    bindIndex index value body = caseOf gen (tag value) [(atPattern gen (PVar index), body)]

-- | The @Ix@ methods of a datatype with one constructor that has fields.
--
-- Each field is an index of its own, and the value is the tuple of these
-- indices. @range@ varies the last field fastest. @unsafeIndex@ adds the
-- index of each field to the index of the earlier fields times the size of
-- the range of the field, so that the last field has the factor one.
-- @inRange@ asks each field. These are the equations of GHC. @index@,
-- @rangeSize@ and @unsafeRangeSize@ keep their class defaults.
productIxItems :: Gen -> DataConInfo -> TcM [InstanceDeclItem]
productIxItems gen constructor = do
  rangeLowers <- fieldLocals gen "l" constructor
  rangeUppers <- fieldLocals gen "u" constructor
  rangeValues <- fieldLocals gen "i" constructor
  indexLowers <- fieldLocals gen "l" constructor
  indexUppers <- fieldLocals gen "u" constructor
  indexValues <- fieldLocals gen "i" constructor
  inLowers <- fieldLocals gen "l" constructor
  inUppers <- fieldLocals gen "u" constructor
  inValues <- fieldLocals gen "i" constructor
  boxedParts <- mapM (const (freshLocal gen "a")) indexValues
  boxedSizes <- mapM (const (freshLocal gen "s")) indexValues
  let bounds lowers uppers = atPattern gen (PTuple Boxed [constructorPattern gen constructor (map Just lowers), constructorPattern gen constructor (map Just uppers)])
      valuePattern values = constructorPattern gen constructor (map Just values)
      fieldBounds lower upper = tupleExpr gen [localExpr gen lower, localExpr gen upper]
      -- [C i1 .. in | i1 <- range (l1, u1), ..., in <- range (ln, un)]
      rangeBody =
        foldr
          ( \(lower, upper, value) rest ->
              applyN
                gen
                (referenceExpr gen derivingBind)
                [methodApp gen "range" [fieldBounds lower upper], lambda gen value rest]
          )
          (applyN gen (referenceExpr gen derivingReturn) [applyN gen (constructorExpr gen constructor) (map (localExpr gen) rangeValues)])
          (zip3 rangeLowers rangeUppers rangeValues)
      -- Unbox the index and the range size of each field, then combine
      -- them on Int#.
      unbox expression name body =
        caseOf gen expression [(atPattern gen (PCon (referenceSyntax gen derivingIntCon) [] [atPattern gen (PVar name)]), body)]
      fields = zip3 (zip indexLowers indexUppers) indexValues (zip boxedParts boxedSizes)
      combined =
        foldl
          ( \accumulated ((_, _), _, (part, size)) ->
              applyN
                gen
                (referenceExpr gen derivingIntPlus)
                [localExpr gen part, applyN gen (referenceExpr gen derivingIntTimes) [localExpr gen size, accumulated]]
          )
          (intHashLiteral gen 0)
          fields
      indexBody =
        foldr
          ( \((lower, upper), value, (part, size)) rest ->
              unbox (methodApp gen "unsafeIndex" [fieldBounds lower upper, localExpr gen value]) part $
                unbox (methodApp gen "unsafeRangeSize" [fieldBounds lower upper]) size rest
          )
          (applyN gen (referenceExpr gen derivingIntCon) [combined])
          fields
      inRangeBody =
        foldr
          ( \(lower, upper, value) rest ->
              caseOf
                gen
                (methodApp gen "inRange" [fieldBounds lower upper, localExpr gen value])
                [ (referencePattern gen derivingTrue, rest),
                  (referencePattern gen derivingFalse, referenceExpr gen derivingFalse)
                ]
          )
          (referenceExpr gen derivingTrue)
          (zip3 inLowers inUppers inValues)
  pure
    [ methodBind gen "range" [simpleMatch gen [bounds rangeLowers rangeUppers] rangeBody],
      methodBind gen "unsafeIndex" [simpleMatch gen [bounds indexLowers indexUppers, valuePattern indexValues] indexBody],
      methodBind gen "inRange" [simpleMatch gen [bounds inLowers inUppers, valuePattern inValues] inRangeBody]
    ]
