-- | The run-time library: the rules of @coe@ and @hcom@ for each type.
--
-- The rules are those of "Cubical.Evaluate", but here a type is a value. The
-- program does not know the types when the compiler makes the code.
--
-- The program has these nodes:
--
-- * @$0@, @$1@, and @$dim n@ are interval expressions. The variable has the
--   number @n@.
-- * @$function call again@ is a function, a path, or a line. Refer to
--   "Cubical.Open".
-- * @$U@, @$Pi A B@, @$Sigma A B@, @$Path A a b@, and @$Glue B covers@ are types.
-- * @$data coe hcom parameters@ is a data type, with its two operations.
-- * @$glue parts base@ is a value of a @Glue@ type that has no active face.
-- * @$composition from to tubes base@ is an @hcom@ in a data type with a
--   constructor of paths. Such a node, and also a constructor of paths, can have
--   a true face. Only the operations of the type and @elim@ examine the node.
--   They give the result for the value of the face, because the checker compared
--   the two results.
-- * @$none@, @$active x@, and @$branch face x rest@ are systems. If a face is
--   true, the system is only the value of that face.
-- * @$always@ and @$equal r s rest@ are faces. In a system, each @r@ is a
--   variable, and the value of the branch does not contain it.
module Cubical.Library
  ( library,
    nodes,
    com,
    first,
    second,
    pair,
    parameter,
    keepValue,
    keepBase,
    keepComposition,
    each,
  )
where

import Cubical.Core (Name)
import Cubical.Open

-- | The library, for the constructors of the program. For each constructor, the
-- list has the number of its fields. It also says if a field can contain an
-- interval variable.
library :: [(Name, Int, Bool)] -> [(Name, [Name], Open)]
library constructors =
  [ ("$replace", ["number", "dim", "value"], replaceIn constructors),
    ("$replaceAll", ["face", "value"], replaceFace),
    ("$same", ["one", "other"], sameDim),
    ("$equalNumber", ["one", "other"], equalNumber),
    ("$larger", ["one", "other"], largerNumber),
    ("$solve", ["face"], solve),
    ("$mentions", ["number", "face"], mentions),
    ("$extend", ["face", "onFace", "rest"], extend),
    ("$attach", ["face", "value", "rest"], attach),
    ("$append", ["system", "more"], append),
    ("$map", ["change", "system"], mapSystem),
    ("$bind", ["bound", "body"], bindValue),
    ("$constant", ["function"], Node "$function" [Var "function", Operation ["number", "dim"] (Direct "$constant" [Var "function"])]),
    ("$typeOfGlue", ["base", "covers"], typeOfGlue),
    ("$valueOfGlue", ["parts", "base"], valueOfGlue),
    ("$unglue", ["covers", "value"], unglue),
    ("$coe", ["from", "to", "line", "value"], coe),
    ("$hcom", ["from", "to", "type", "tubes", "value"], hcom),
    (keepValue, ["from", "to", "parameters", "value"], Var "value"),
    (keepBase, ["from", "to", "parameters", "tubes", "value"], Var "value"),
    (keepComposition, ["from", "to", "parameters", "tubes", "value"], Node "$composition" [Var "from", Var "to", Var "tubes", Var "value"]),
    ("$full", ["number", "system"], fullBranches),
    ("$coeGlue", ["from", "to", "value", "baseLine", "coversLine", "full"], coeGlue)
  ]

-- | The constructors that only the library has, and the number of their fields.
nodes :: [(Name, Int)]
nodes =
  [("$" <> name, 0) | name <- ["0", "1", "zero", "yes", "no", "always", "never", "none", "end", "erased", "U"]]
    <> [("$" <> name, 1) | name <- ["dim", "next", "when", "active"]]
    <> [("$" <> name, 2) | name <- ["function", "Pi", "Sigma", "Glue", "cover", "glue", "more"]]
    <> [("$" <> name, 3) | name <- ["Path", "data", "equal", "branch"]]
    <> [("$composition", 4)]

-- | The operations of a data type that has no parameters. A value moves without
-- a change. If the type is plain, a composition is its base. If the type has a
-- constructor of paths, a composition is a value.
keepValue, keepBase, keepComposition :: Name
keepValue = "$keepValue"
keepBase = "$keepBase"
keepComposition = "$keepComposition"

-- Numbers, interval expressions, and faces

yes, no, zero, always, never, none :: Open
yes = Node "$yes" []
no = Node "$no" []
zero = Node "$0" []
always = Node "$always" []
never = Node "$never" []
none = Node "$none" []

one :: Open
one = Node "$1" []

next :: Open -> Open
next number = Node "$next" [number]

test :: Open -> Open -> Open -> Open
test condition true false = Match condition [("$yes", [], true), ("$no", [], false)]

equalNumber :: Open
equalNumber =
  Match
    (Var "one")
    [ ("$zero", [], Match (Var "other") [("$zero", [], yes), ("$next", ["y"], no)]),
      ("$next", ["x"], Match (Var "other") [("$zero", [], no), ("$next", ["y"], Direct "$equalNumber" [Var "x", Var "y"])])
    ]

largerNumber :: Open
largerNumber =
  Match
    (Var "one")
    [ ("$zero", [], Var "other"),
      ("$next", ["x"], Match (Var "other") [("$zero", [], Var "one"), ("$next", ["y"], next (Direct "$larger" [Var "x", Var "y"]))])
    ]

dimCase :: Open -> Open -> Open -> (Name, Open) -> Open
dimCase dim atZero atOne (number, atVariable) =
  Match dim [("$0", [], atZero), ("$1", [], atOne), ("$dim", [number], atVariable)]

sameDim :: Open
sameDim =
  dimCase
    (Var "one")
    (dimCase (Var "other") yes no ("y", no))
    (dimCase (Var "other") no yes ("y", no))
    ("x", dimCase (Var "other") no no ("y", Direct "$equalNumber" [Var "x", Var "y"]))

-- | Change the equations of a face until each left side is a variable that the
-- later equations and the values do not contain.
solve :: Open
solve =
  Match
    (Var "face")
    [ ("$always", [], Node "$when" [always]),
      ("$equal", ["left", "right", "rest"], test (Direct "$same" [Var "left", Var "right"]) continue different)
    ]
  where
    continue = Direct "$solve" [Var "rest"]
    different = dimCase (Var "left") (constant "right") (constant "right") ("number", solution "left" "right")
    constant side = dimCase (Var side) never never ("number", solution side (if side == "right" then "left" else "right"))
    solution variable value =
      Match
        (Direct "$solve" [Direct "$replace" [Var "number", Var value, Var "rest"]])
        [("$never", [], never), ("$when", ["solved"], Node "$when" [Node "$equal" [Var variable, Var value, Var "solved"]])]

mentions :: Open
mentions =
  Match
    (Var "face")
    [ ("$always", [], no),
      ("$equal", ["left", "right", "rest"], among "left" (among "right" (Direct "$mentions" [Var "number", Var "rest"])))
    ]
  where
    among side more = dimCase (Var side) more more ("found", test (Direct "$equalNumber" [Var "found", Var "number"]) yes more)

-- Replacements

replace :: Open -> Open -> Open -> Open
replace number dim value = Direct "$replace" [number, dim, value]

replaceIn :: [(Name, Int, Bool)] -> Open
replaceIn constructors =
  Match (Var "value") $
    [ ("$function", ["call", "again"], Enter (Var "again") [Var "number", Var "dim"]),
      ("$0", [], Var "value"),
      ("$1", [], Var "value"),
      ("$dim", ["found"], test (Direct "$equalNumber" [Var "found", Var "number"]) (Var "dim") (Var "value")),
      parts "$Glue" 2 (Direct "$typeOfGlue"),
      parts "$glue" 2 (Direct "$valueOfGlue"),
      ("$branch", ["face", "a", "rest"], Direct "$extend" [inside "face", Operation ["solved"] (Direct "$replaceAll" [Var "solved", inside "a"]), inside "rest"])
    ]
      <> [ parts name count (Node name)
         | (name, count) <-
             [("$pair", 2), ("$U", 0), ("$Pi", 2), ("$Sigma", 2), ("$Path", 3), ("$cover", 2), ("$none", 0), ("$active", 1), ("$always", 0), ("$equal", 3), ("$end", 0), ("$more", 2), ("$erased", 0), ("$composition", 4)]
         ]
      <> [("$data", ["coe", "hcom", "a"], Node "$data" [Var "coe", Var "hcom", inside "a"])]
      <> [if open then parts name count (Node name) else (name, fields count, Var "value") | (name, count, open) <- constructors]
  where
    inside name = replace (Var "number") (Var "dim") (Var name)
    parts name count make = (name, fields count, if count == 0 then Var "value" else make (map inside (fields count)))
    fields count = ["field" <> show index | index <- [1 .. count]]

-- | Do the replacements of a solved face.
replaceFace :: Open
replaceFace =
  Match
    (Var "face")
    [ ("$always", [], Var "value"),
      ("$equal", ["left", "right", "rest"], Match (Var "left") [("$dim", ["number"], Direct "$replaceAll" [Var "rest", replace (Var "number") (Var "right") (Var "value")])])
    ]

-- | A line that is the body with a replacement for a variable. The variable gets
-- a new number if the line gets a replacement. Thus no replacement can put a
-- different variable with the same number into the body. At the variable itself,
-- the value is the body. This case is frequent, and without it, the cost of a
-- type in a type grows with each level.
bindValue :: Open
bindValue =
  Node
    "$function"
    [ Operation ["dim"] $
        test
          (Direct "$same" [Var "bound", Var "dim"])
          (Var "body")
          (Match (Var "bound") [("$dim", ["own"], replace (Var "own") (Var "dim") (Var "body"))]),
      Operation ["number", "dim"] $
        Match
          (Var "bound")
          [ ( "$dim",
              ["own"],
              Let "new" (Direct "$larger" [Stage, next (Var "number")]) $
                AtStage (next (Var "new")) $
                  Let "renamed" (replace (Var "own") (Node "$dim" [Var "new"]) (Var "body")) $
                    Direct "$bind" [Node "$dim" [Var "new"], replace (Var "number") (Var "dim") (Var "renamed")]
            )
          ]
    ]

-- Systems

systemCase :: Open -> Open -> (Name, Open) -> (Name, Name, Name, Open) -> Open
systemCase system empty (value, active) (face, body, rest, branch) =
  Match system [("$none", [], empty), ("$active", [value], active), ("$branch", [face, body, rest], branch)]

-- | Add a branch, but only if its face is possible.
extend :: Open
extend =
  Match
    (Direct "$solve" [Var "face"])
    [ ("$never", [], Var "rest"),
      ("$when", ["solved"], Direct "$attach" [Var "solved", Enter (Var "onFace") [Var "solved"], Var "rest"])
    ]

-- | Add a branch with a solved face.
attach :: Open
attach =
  Match
    (Var "face")
    [ ("$always", [], Node "$active" [Var "value"]),
      ("$equal", ["left", "right", "more"], systemCase (Var "rest") add ("other", Node "$active" [Var "other"]) ("a", "b", "c", add))
    ]
  where
    add = Node "$branch" [Var "face", Var "value", Var "rest"]

append :: Open
append =
  systemCase
    (Var "system")
    (Var "more")
    ("found", Node "$active" [Var "found"])
    ("face", "value", "rest", Direct "$attach" [Var "face", Var "value", Direct "$append" [Var "rest", Var "more"]])

-- | Apply a function to the value of each branch.
mapSystem :: Open
mapSystem =
  systemCase
    (Var "system")
    none
    ("found", Node "$active" [At (Var "change") (Var "found")])
    ( "face",
      "value",
      "rest",
      Node "$branch" [Var "face", At (Direct "$replaceAll" [Var "face", Var "change"]) (Var "value"), Direct "$map" [Var "change", Var "rest"]]
    )

each :: Open -> Name -> Open -> Open
each system name body = Direct "$map" [Lambda name body, system]

appendTo :: Open -> Open -> Open
appendTo system more = Direct "$append" [system, more]

-- Pairs, types, and equivalences

pair :: Open -> Open -> Open
pair left right = Node "$pair" [left, right]

first, second :: Open -> Open
first value = Match value [("$pair", ["left", "right"], Var "left")]
second value = Match value [("$pair", ["left", "right"], Var "right")]

coverType, coverEquiv :: Open -> Open
coverType cover = Match cover [("$cover", ["coverType", "coverEquiv"], Var "coverType")]
coverEquiv cover = Match cover [("$cover", ["coverType", "coverEquiv"], Var "coverEquiv")]

-- | One parameter of the parameters of a data type.
parameter :: Int -> Open -> Open
parameter index parameters =
  Match parameters [("$more", ["head", "tail"], if index == 0 then Var "head" else parameter (index - 1) (Var "tail"))]

typeOfGlue :: Open
typeOfGlue = systemCase (Var "covers") glue ("cover", coverType (Var "cover")) ("a", "b", "c", glue)
  where
    glue = Node "$Glue" [Var "base", Var "covers"]

valueOfGlue :: Open
valueOfGlue = systemCase (Var "parts") glue ("part", Var "part") ("a", "b", "c", glue)
  where
    glue = Node "$glue" [Var "parts", Var "base"]

unglue :: Open
unglue = systemCase (Var "covers") base ("cover", At (first (coverEquiv (Var "cover"))) (Var "value")) ("a", "b", "c", base)
  where
    base = Match (Var "value") [("$glue", ["parts", "base"], Var "base")]

-- The operations

coeAlong :: Open -> Open -> Open -> Open -> Open
coeAlong from to line value = Direct "$coe" [from, to, line, value]

compose :: Open -> Open -> Open -> Open -> Open -> Open
compose from to ty tubes value = Direct "$hcom" [from, to, ty, tubes, value]

-- | A composition along a line of types.
com :: Open -> Open -> Open -> Open -> Open -> Open
com from to line tubes value =
  Let "comTo" to . Let "comLine" line $
    compose
      from
      (Var "comTo")
      (At (Var "comLine") (Var "comTo"))
      (each tubes "tube" (Lambda "k" (coeAlong (Var "k") (Var "comTo") (Var "comLine") (At (Var "tube") (Var "k")))))
      (coeAlong from (Var "comTo") (Var "comLine") value)

-- | The line of a part of the type. The value of the part at the variable
-- @direction@ is known, and for each other point, the program gets the part from
-- the type at this point. The type at each point has the same form, unless it is
-- a @Glue@ type.
part :: Name -> [Name] -> Name -> Open
part former fields field =
  Lambda "k" $
    test (Direct "$same" [Var "k", Var "direction"]) (Var field) (Match (At (Var "line") (Var "k")) [(former, fields, Var field)])

coe :: Open
coe =
  test (Direct "$same" [Var "from", Var "to"]) (Var "value") . Let "direction" (Node "$dim" [Stage]) $
    Match
      (AtStage (next Stage) (At (Var "line") (Var "direction")))
      [ ("$U", [], Var "value"),
        ("$Pi", ["a", "b"], coeFunction),
        ("$Sigma", ["a", "b"], coePair),
        ("$Path", ["a", "b", "c"], coePath),
        ("$data", ["move", "b", "c"], Enter (Var "move") [Var "from", Var "to", part "$data" ["a", "b", "c"] "c", Var "value"]),
        ( "$Glue",
          ["base", "covers"],
          Direct
            "$coeGlue"
            [ Var "from",
              Var "to",
              Var "value",
              Direct "$bind" [Var "direction", Var "base"],
              Direct "$bind" [Var "direction", Var "covers"],
              Direct "$full" [Stage, Var "covers"]
            ]
        )
      ]

coeFunction :: Open
coeFunction =
  Let "domain" (part "$Pi" ["a", "b"] "a") . Let "codomain" (part "$Pi" ["a", "b"] "b") . Lambda "x" $
    coeAlong
      (Var "from")
      (Var "to")
      (Lambda "k" (At (At (Var "codomain") (Var "k")) (coeAlong (Var "to") (Var "k") (Var "domain") (Var "x"))))
      (At (Var "value") (coeAlong (Var "to") (Var "from") (Var "domain") (Var "x")))

coePair :: Open
coePair =
  Let "leftLine" (part "$Sigma" ["a", "b"] "a")
    . Let "rightLine" (part "$Sigma" ["a", "b"] "b")
    . Let "firstLine" (Lambda "k" (coeAlong (Var "from") (Var "k") (Var "leftLine") (first (Var "value"))))
    $ pair
      (At (Var "firstLine") (Var "to"))
      (coeAlong (Var "from") (Var "to") (Lambda "k" (At (At (Var "rightLine") (Var "k")) (At (Var "firstLine") (Var "k")))) (second (Var "value")))

coePath :: Open
coePath =
  Let "types" (part "$Path" ["a", "b", "c"] "a")
    . Let "lefts" (part "$Path" ["a", "b", "c"] "b")
    . Let "rights" (part "$Path" ["a", "b", "c"] "c")
    . Lambda "j"
    $ com
      (Var "from")
      (Var "to")
      (Lambda "k" (At (At (Var "types") (Var "k")) (Var "j")))
      (System [([(Var "j", zero)], Var "lefts"), ([(Var "j", one)], Var "rights")])
      (At (Var "value") (Var "j"))

hcom :: Open
hcom =
  test (Direct "$same" [Var "from", Var "to"]) (Var "value") $
    systemCase (Var "tubes") open ("tube", At (Var "tube") (Var "to")) ("a", "b", "c", open)
  where
    open =
      Match
        (Var "type")
        [ ("$U", [], hcomType),
          ("$Pi", ["domain", "codomain"], hcomFunction),
          ("$Sigma", ["left", "right"], hcomPair),
          ("$Path", ["types", "left", "right"], hcomPath),
          ("$data", ["move", "compose", "parameters"], Enter (Var "compose") [Var "from", Var "to", Var "parameters", Var "tubes", Var "value"]),
          ("$Glue", ["base", "covers"], hcomGlue)
        ]

-- | Change the value of each tube.
eachTube :: (Open -> Open) -> Open
eachTube change = each (Var "tubes") "tube" (Lambda "k" (change (At (Var "tube") (Var "k"))))

hcomType :: Open
hcomType =
  Direct
    "$typeOfGlue"
    [ Var "value",
      appendTo
        ( each (Var "tubes") "tube" $
            Node
              "$cover"
              [ At (Var "tube") (Var "to"),
                coeAlong (Var "from") (Var "to") (Lambda "k" (At (At (Known "$equivalence") (At (Var "tube") (Var "k"))) (Var "value"))) identity
              ]
        )
        (System [([(Var "from", Var "to")], Node "$cover" [Var "value", identity])])
    ]
  where
    identity = At (Known "$identity") (Var "value")

hcomFunction :: Open
hcomFunction =
  Lambda "x" $
    compose (Var "from") (Var "to") (At (Var "codomain") (Var "x")) (eachTube (`At` Var "x")) (At (Var "value") (Var "x"))

hcomPair :: Open
hcomPair =
  Let "firstLine" (Lambda "m" (compose (Var "from") (Var "m") (Var "left") (eachTube first) (first (Var "value")))) $
    pair
      (At (Var "firstLine") (Var "to"))
      (com (Var "from") (Var "to") (Lambda "k" (At (Var "right") (At (Var "firstLine") (Var "k")))) (eachTube second) (second (Var "value")))

hcomPath :: Open
hcomPath =
  Lambda "j" $
    compose
      (Var "from")
      (Var "to")
      (At (Var "types") (Var "j"))
      (appendTo (eachTube (`At` Var "j")) (System [([(Var "j", zero)], Lambda "k" (Var "left")), ([(Var "j", one)], Lambda "k" (Var "right"))]))
      (At (Var "value") (Var "j"))

hcomGlue :: Open
hcomGlue =
  Direct
    "$valueOfGlue"
    [ each (Var "covers") "cover" (inside (Var "to")),
      compose
        (Var "from")
        (Var "to")
        (Var "base")
        (appendTo (eachTube unglued) (each (Var "covers") "cover" (Lambda "m" (At (first (coverEquiv (Var "cover"))) (inside (Var "m"))))))
        (unglued (Var "value"))
    ]
  where
    inside to = compose (Var "from") to (coverType (Var "cover")) (Var "tubes") (Var "value")
    unglued value = Direct "$unglue" [Var "covers", value]

-- | The branches that exist on the full type line. Each value has a line of
-- types and a line of equivalences.
fullBranches :: Open
fullBranches =
  systemCase
    (Var "system")
    none
    ("cover", Node "$active" [lines' (Var "cover")])
    ( "face",
      "cover",
      "rest",
      Let "others" (Direct "$full" [Var "number", Var "rest"]) $
        test (Direct "$mentions" [Var "number", Var "face"]) (Var "others") (Node "$branch" [Var "face", lines' (Var "cover"), Var "others"])
    )
  where
    lines' cover = Node "$cover" [line (coverType cover), line (coverEquiv cover)]
    line body = Direct "$bind" [Node "$dim" [Var "number"], body]

-- | The rule of @coe@ for @Glue@, as in 'Cubical.Evaluate.glueCoercion'.
coeGlue :: Open
coeGlue =
  Let "base" (At (Var "baseLine") (Var "to"))
    . Let "moved" moved
    . Let "elements" (each (At (Var "coversLine") (Var "to")) "cover" element)
    $ Direct
      "$valueOfGlue"
      [ each (Var "elements") "element" (first (Var "element")),
        compose one zero (Var "base") (appendTo (each (Var "elements") "element" (second (Var "element"))) (ifEqual (Lambda "k" (Var "moved")))) (Var "moved")
      ]
  where
    ifEqual body = System [([(Var "from", Var "to")], body)]
    known to = coeAlong (Var "from") to (coverType (Var "whole")) (Var "value")
    -- The value in the base at the target.
    moved =
      com
        (Var "from")
        (Var "to")
        (Var "baseLine")
        (each (Var "full") "whole" (Lambda "m" (At (first (At (coverEquiv (Var "whole")) (Var "m"))) (known (Var "m")))))
        (Direct "$unglue" [At (Var "coversLine") (Var "from"), Var "value"])
    -- An element of the fiber of the moved value.
    element =
      Let "centre" (At (second (coverEquiv (Var "cover"))) (Var "moved")) $
        compose
          zero
          one
          (foldl At (Known "$fiber") [coverType (Var "cover"), Var "base", first (coverEquiv (Var "cover")), Var "moved"])
          (appendTo (each (Var "full") "whole" (reach (known (Var "to")))) (ifEqual (reach (Var "value"))))
          (first (Var "centre"))
    -- The path from the centre to a known element of the fiber.
    reach value = At (second (Var "centre")) (pair value (Lambda "k" (Var "moved")))
