module Lesson.Resolution exposing (Model, Msg, dpExample, init, puzzles, update, view)

import Dict
import GraphViz as G exposing (str)
import Html exposing (Html, button, div, li, span, text, ul)
import Html.Attributes exposing (class, classList, style)
import Html.Events exposing (onClick)
import Random
import Sat.Formula as F exposing (Clause, Formula)
import Sat.Generate as Gen
import Sat.Resolution as R exposing (Elimination, PairTable)
import Ui exposing (em, insight, p, strong, t, wiki)
import Undo



-- PROOF PLAYGROUND


type alias Puzzle =
    { name : String
    , formula : Formula
    , about : List (Html Never)
    , hint : String
    }


{-| Small unsatisfiable formulas to refute by hand.
-}
puzzles : List Puzzle
puzzles =
    [ { name = "A cycle"
      , formula = { numVars = 3, clauses = [ [ 1, 2, 3 ], [ -1, 2 ], [ -2, 3 ], [ 1, -3 ], [ -1, -2, -3 ] ] }
      , about = [ t "The three middle clauses say x₁ → x₂ → x₃ → x₁, so all three variables are equal. The first clause rules out all false, the last one all true." ]
      , hint = "Aim for (x₁) and (¬x₁). For (x₁): resolve the first clause with (x₁ ∨ ¬x₃), then keep going around the cycle. For (¬x₁): first chain (¬x₁ ∨ x₂) and (¬x₂ ∨ x₃) into (¬x₁ ∨ x₃)."
      }
    , { name = "All 8 clauses"
      , formula =
            { numVars = 3
            , clauses = [ [ 1, 2, 3 ], [ 1, 2, -3 ], [ 1, -2, 3 ], [ 1, -2, -3 ], [ -1, 2, 3 ], [ -1, 2, -3 ], [ -1, -2, 3 ], [ -1, -2, -3 ] ]
            }
      , about = [ t "Each of the 8 clauses on x₁, x₂, x₃ rules out exactly one of the 8 assignments, so together they rule out everything." ]
      , hint = "Resolve pairs that differ only in the sign of x₃: four clauses of width 2. Then pairs of those differing in x₂: two unit clauses. Then □. That is 7 resolutions, and the proof graph is a perfect binary tree."
      }
    , { name = "3 pigeons, 2 holes"
      , formula =
            { numVars = 6
            , clauses = [ [ 1, 2 ], [ 3, 4 ], [ 5, 6 ], [ -1, -3 ], [ -1, -5 ], [ -3, -5 ], [ -2, -4 ], [ -2, -6 ], [ -4, -6 ] ]
            }
      , about =
            [ t "Pigeon 1 sits in hole 1 or 2 (x₁ or x₂), pigeon 2 likewise (x₃ or x₄), and pigeon 3 (x₅ or x₆). Odd variables mean hole 1, even ones hole 2. The first three clauses put every pigeon in a hole, the other six forbid two pigeons in the same hole. Obviously impossible, but resolution cannot count: it has to argue clause by clause. This is the smallest member of a famous family, see below." ]
      , hint = "Assume pigeon 1 takes hole 1: then (¬x₁ ∨ …) clauses push pigeons 2 and 3 into hole 2, where they clash. Try (x₃ ∨ x₄) with (¬x₁ ∨ ¬x₃) to get (¬x₁ ∨ x₄), likewise (¬x₁ ∨ x₆), then combine them with (¬x₄ ∨ ¬x₆) to get (¬x₁). Then do the same for x₂."
      }
    ]


puzzleAt : Int -> Puzzle
puzzleAt i =
    List.drop i puzzles |> List.head |> Maybe.withDefault { name = "", formula = { numVars = 0, clauses = [] }, about = [], hint = "" }


type alias Derived =
    { clause : Clause, left : Clause, right : Clause, pivot : Int }


type Message
    = Intro
    | Picked Clause
    | Added Derived
    | Rejected Clause Clause R.Rejection
    | Duplicate Clause


type alias Playground =
    { state : List Derived -- oldest first
    , past : List (List Derived)
    , puzzle : Int
    , selected : Maybe Clause
    , message : Message
    , showHint : Bool
    }



-- DAVIS–PUTNAM


type alias DpState =
    { clauses : List Clause
    , eliminations : List Elimination -- newest first
    }


type alias Dp =
    { state : DpState
    , past : List DpState
    , formula : Formula
    , seed : Random.Seed
    , selected : Maybe Int
    }


type alias Model =
    { playground : Playground
    , dp : Dp
    , dpMaximized : Bool
    }


type Msg
    = PickPuzzle Int
    | Pick Clause
    | PickNode String
    | ProofBack
    | ProofReset
    | ToggleHint
    | SelectVar Int
    | EliminateSelected
    | EliminateCheapest
    | DpBack
    | DpReset
    | DpNewUnsat
    | DpNewSat
    | ToggleDpMaximized


dpN : Int
dpN =
    8


dpM : Int
dpM =
    34


init : Random.Seed -> Model
init seed0 =
    let
        ( formula, seed ) =
            Random.step (Gen.formula dpN dpM 3) seed0
    in
    { playground = freshPlayground 0
    , dp = freshDp formula seed
    , dpMaximized = False
    }


freshPlayground : Int -> Playground
freshPlayground i =
    { state = [], past = [], puzzle = i, selected = Nothing, message = Intro, showHint = False }


freshDp : Formula -> Random.Seed -> Dp
freshDp f seed =
    { state = { clauses = List.map R.normalize f.clauses, eliminations = [] }, past = [], formula = f, seed = seed, selected = Nothing }


allClauses : Playground -> List Clause
allClauses pg =
    (puzzleAt pg.puzzle).formula.clauses ++ List.map .clause pg.state


nodeName : Clause -> String
nodeName c =
    "c" ++ String.join "," (List.map String.fromInt c)


update : Msg -> Model -> Model
update msg m =
    let
        pg =
            m.playground

        dp =
            m.dp
    in
    case msg of
        PickPuzzle i ->
            { m | playground = freshPlayground i }

        Pick c ->
            { m | playground = pick c pg }

        PickNode name ->
            case List.filter (\c -> nodeName c == name) (allClauses pg) of
                c :: _ ->
                    { m | playground = pick c pg }

                [] ->
                    m

        ProofBack ->
            { m | playground = Undo.back { pg | selected = Nothing, message = Intro } }

        ProofReset ->
            { m | playground = freshPlayground pg.puzzle }

        ToggleHint ->
            { m | playground = { pg | showHint = not pg.showHint } }

        SelectVar v ->
            { m
                | dp =
                    { dp
                        | selected =
                            if dp.selected == Just v then
                                Nothing

                            else
                                Just v
                    }
            }

        EliminateSelected ->
            case dp.selected of
                Just v ->
                    { m | dp = Undo.advance (eliminate v) { dp | selected = Nothing } }

                Nothing ->
                    m

        EliminateCheapest ->
            case cheapest dp.state.clauses of
                Just v ->
                    { m | dp = Undo.advance (eliminate v) { dp | selected = Nothing } }

                Nothing ->
                    m

        DpBack ->
            { m | dp = Undo.back { dp | selected = Nothing } }

        DpReset ->
            { m | dp = freshDp dp.formula dp.seed }

        DpNewUnsat ->
            let
                ( f, seed ) =
                    Random.step (Gen.unsatisfiable dpN dpM 3) dp.seed
            in
            { m | dp = freshDp f seed }

        DpNewSat ->
            let
                ( ( f, _ ), seed ) =
                    Random.step (Gen.planted dpN dpM 3) dp.seed
            in
            { m | dp = freshDp f seed }

        ToggleDpMaximized ->
            { m | dpMaximized = not m.dpMaximized }


pick : Clause -> Playground -> Playground
pick c pg =
    if List.member [] (allClauses pg) then
        pg

    else
        case pg.selected of
            Nothing ->
                { pg | selected = Just c, message = Picked c }

            Just first ->
                if first == c then
                    { pg | selected = Nothing, message = Intro }

                else
                    case R.resolve first c of
                        Ok r ->
                            if List.member r.clause (allClauses pg) then
                                { pg | selected = Nothing, message = Duplicate r.clause }

                            else
                                let
                                    d =
                                        { clause = r.clause, left = first, right = c, pivot = r.pivot }
                                in
                                Undo.advance (\ds -> ds ++ [ d ]) { pg | selected = Nothing, message = Added d }

                        Err why ->
                            { pg | selected = Nothing, message = Rejected first c why }


eliminate : Int -> DpState -> DpState
eliminate v s =
    if done s then
        s

    else
        let
            e =
                R.eliminate v s.clauses
        in
        { clauses = e.clauses, eliminations = e :: s.eliminations }


done : DpState -> Bool
done s =
    List.isEmpty s.clauses || List.member [] s.clauses


occurrences : List Clause -> Int -> ( Int, Int )
occurrences clauses v =
    ( List.length (List.filter (List.member v) clauses)
    , List.length (List.filter (List.member (negate v)) clauses)
    )


{-| The variable whose elimination adds the fewest clauses (at most p·q
added, p + q removed): the rule real preprocessors use.
-}
cheapest : List Clause -> Maybe Int
cheapest clauses =
    remainingVars clauses
        |> List.sortBy
            (\v ->
                let
                    ( pos, neg ) =
                        occurrences clauses v
                in
                pos * neg - pos - neg
            )
        |> List.head


remainingVars : List Clause -> List Int
remainingVars clauses =
    List.concat clauses |> List.map abs |> List.sort |> dedupeSorted


dedupeSorted : List Int -> List Int
dedupeSorted xs =
    List.foldr
        (\x acc ->
            case acc of
                y :: _ ->
                    if x == y then
                        acc

                    else
                        x :: acc

                [] ->
                    [ x ]
        )
        []
        xs



-- VIEW


view : Model -> Html Msg
view m =
    div []
        [ p
            [ t "Every solver so far has been searching: guess, propagate, back up. There is a second, older way to attack a formula: derive new clauses from the old ones until the answer is obvious. It needs just one rule, "
            , Html.strong [] [ wiki "Resolution (logic)" "resolution" ]
            , t ", and that rule turns out to sit underneath the search algorithms too."
            ]
        , Ui.h3 "One rule"
        , p [ t "Suppose a formula contains (x₁ ∨ x₂) and (¬x₁ ∨ x₃). If x₁ is false, the first clause needs x₂. If x₁ is true, the second needs x₃. Either way, (x₂ ∨ x₃) must hold. In general:" ]
        , div [ class "rule mono" ] [ text "(A ∨ x)   (B ∨ ¬x)", Html.br [] [], text "─────────────────", Html.br [] [], text "(A ∨ B)" ]
        , p
            [ t "where A and B stand for the rest of each clause. The two clauses are the "
            , em "parents"
            , t ", x is the "
            , em "pivot"
            , t ", and (A ∨ B) is the "
            , em "resolvent"
            , t ". Resolution is case analysis on one variable, packed into a single clause. Several steps you have already seen are special cases of it:"
            ]
        , ul []
            [ li [] [ wiki "Modus ponens" "Modus ponens", t ": (x) and (¬x ∨ y) give (y). From x, and x → y, conclude y." ]
            , li [] [ strong "Unit propagation", t ": resolving a unit clause (ℓ) with a clause containing ℓ̄ deletes ℓ̄ from it. Forcing the last literal of a clause is exactly this, repeated." ]
            , li [] [ strong "Chaining implications", t ": (¬a ∨ b) and (¬b ∨ c) give (¬a ∨ c). From a → b and b → c, conclude a → c. This is the heart of 2-SAT, later in the journey." ]
            , li [] [ strong "Conflict analysis", t ": every step of CDCL, in the next chapter, is one resolution." ]
            ]
        , p
            [ t "Two details matter. First, resolve on "
            , em "exactly one"
            , t " variable. The clauses (x ∨ y) and (¬x ∨ ¬y) clash on both variables, but cancelling both to get the empty clause would be wrong: x = T, y = F satisfies them. Resolving on just x gives (y ∨ ¬y), a tautology, which is true under every assignment and says nothing. Second, a literal that occurs in both parents is written once: (x ∨ y) and (¬x ∨ y) give (y)."
            ]
        , p
            [ t "Resolve (x) with (¬x) and nothing is left: the "
            , strong "empty clause"
            , t " □. A clause is true when one of its literals is true, so □ can never be true. Deriving it proves the formula unsatisfiable, and such a derivation is a "
            , em "refutation"
            , t ". Resolution is "
            , em "sound"
            , t ": every resolvent holds in every model, so a satisfiable formula never yields □. It is also "
            , em "refutation complete"
            , t ": for every unsatisfiable formula some sequence of resolutions reaches □. (It cannot derive every consequence directly: from (x) there is no way to get (x ∨ y). But it can always derive a clause that implies the consequence, and for refutations that is enough.)"
            ]
        , Ui.h3 "Find a refutation"
        , p [ t "Tap two clauses to resolve them. The resolvent is added to the list and to the proof graph, with arrows from its parents labelled by the pivot. You can also tap the clauses in the graph. Your goal is □." ]
        , playgroundView m.playground
        , Ui.h3 "Davis–Putnam: eliminate a variable"
        , p
            [ t "The hard part is choosing which pairs to resolve. In 1960 Martin Davis and Hilary Putnam proposed a systematic way, the "
            , wiki "Davis–Putnam algorithm" "Davis–Putnam procedure"
            , t " mentioned in the DPLL chapter. Pick a variable x. Add every resolvent of a clause containing x with a clause containing ¬x, then delete all clauses that mention x. The new formula has one variable fewer, and it is satisfiable exactly when the old one was. Repeat until no variables are left. Either □ has appeared (UNSAT), or no clauses are left at all (SAT)."
            ]
        , p
            [ t "Picture one elimination as a table. If p clauses contain x and q contain ¬x, there is one row for each of the p and one column for each of the q. Each cell is a pair of clauses that clash on x, so every pair can be resolved on x. Not every pair gives something new, though:"
            ]
        , ul []
            [ li []
                [ strong "Clash on x only"
                , t ": a real resolvent. Two cells can give the same clause, and a resolvent can equal a clause that was in the formula all along. Either way it is kept only once. If the parents are the unit clauses (x) and (¬x), the resolvent is □."
                ]
            , li []
                [ strong "Clash on x and on another variable y"
                , t ": the resolvent contains both y and ¬y. It is a tautology and is dropped. This is the “exactly one variable” rule from above: a pair that clashes on two variables, or on all of them, still resolves on x alone, so it never gives □."
                ]
            ]
        , p [ t "Here x₁ is eliminated from seven clauses. Rows are the clauses with x₁, columns the clauses with ¬x₁, and cells with the same colour hold the same resolvent:" ]
        , pairTableView (R.pairTable 1 dpExample)
        , p [ t "Nine pairs leave four new clauses, and the formula shrinks from seven clauses to five. Even (x₂ ∨ x₃ ∨ x₄) isn't needed, because (x₂ ∨ x₄) already implies it. Real preprocessors also delete such ", em "subsumed", t " clauses. The widget below doesn't." ]
        , p [ t "Now eliminate the variables of a random formula, in any order. Each button shows p / q: how many clauses contain x and how many contain ¬x. Tap a variable to see its table, then eliminate it. That deletes its p + q clauses and adds the distinct resolvents that aren't tautologies, at most p·q of them." ]
        , dpView m.dpMaximized m.dp
        , insight "Why elimination preserves satisfiability"
            [ p [ t "Every resolvent follows from its parents, so a model of the old formula is a model of the new one. Conversely, take a model of the new formula, which doesn't mention x. If every clause (A ∨ x) already has A true, set x = F: that satisfies all clauses with ¬x too. Otherwise some A is false. Each resolvent (A ∨ B) is in the new formula, so every B from a clause (B ∨ ¬x) is true, and x = T satisfies everything. Doing this for the eliminated variables in reverse order is how the widget above rebuilds a model." ]
            ]
        , Ui.h3 "Where resolution struggles"
        , problem "Clauses multiply"
            [ t "Each elimination can replace p + q clauses by p·q, and the clauses get wider as they go. Davis and Putnam's programs ran out of memory, which is why the 1962 DPLL replaced elimination with splitting. The idea survived, though: modern solvers eliminate a variable only when that "
            , em "doesn't"
            , t " grow the formula (bounded variable elimination, popularised by the SatELite preprocessor in 2005), and it often removes a large share of the variables before search begins. The “Eliminate cheapest” button uses the same rule of thumb."
            ]
        , problem "Some refutations are enormous"
            [ t "In 1985 Armin Haken proved that any resolution refutation of the "
            , wiki "Pigeonhole principle" "pigeonhole formulas"
            , t ", n + 1 pigeons in n holes as in the third puzzle above, has exponentially many clauses. Other families followed: Tseitin's parity formulas on expander graphs (Urquhart, 1987) and random 3-SAT well above the threshold (Chvátal and Szemerédi, 1988). When DPLL or CDCL answers UNSAT, its run can be turned into a resolution refutation, so on these formulas both need exponential time, however good their heuristics. Stronger "
            , wiki "Proof complexity" "proof systems"
            , t " escape some of these traps: cutting planes, which reasons with inequalities, can count pigeons and has short refutations of them."
            ]
        , problem "Short refutations are hard to find"
            [ t "Even when a short refutation exists, finding one is hard. Atserias and Müller proved in 2019 that, unless P = NP, no polynomial-time algorithm finds a resolution refutation of size polynomial in the shortest one. Any practical solver is a heuristic for a problem that can't be solved efficiently in general." ]
        , problem "Trees versus graphs"
            [ t "Read bottom-up, a DPLL search tree is a refutation in which every derived clause is used exactly once: "
            , em "tree-like"
            , t " resolution. If two branches need the same lemma, the tree derives it twice. General resolution may reuse a clause as often as it likes, which makes the proof a graph like the one you built above, and some formulas have short refutations only when reuse is allowed. CDCL's learned clauses are exactly reusable lemmas, and with restarts CDCL can simulate general resolution (Pipatsrisawat and Darwiche, 2009)."
            ]
        , insight "Search meets deduction"
            [ p [ t "Davis–Putnam deduces blindly and drowns in clauses. DPLL searches and forgets every lesson. The next chapter combines the two: search runs into a conflict, and conflict analysis resolves exactly the clauses that explain it. Those are the only lemmas worth keeping." ]
            ]
        ]


problem : String -> List (Html msg) -> Html msg
problem title body =
    div [ class "panel card" ] [ Ui.h3 title, p body ]


playgroundView : Playground -> Html Msg
playgroundView pg =
    let
        puzzle =
            puzzleAt pg.puzzle

        clauses =
            allClauses pg

        refuted =
            List.member [] clauses

        clauseButton derived c =
            button
                [ class "pick"
                , classList [ ( "on", pg.selected == Just c ) ]
                , onClick (Pick c)
                , Html.Attributes.disabled refuted
                ]
                [ if List.isEmpty c then
                    span [ class "clause c-false empty-clause" ] [ text "□" ]

                  else
                    Ui.viewClause Dict.empty
                        (if derived then
                            Ui.Learned

                         else
                            Ui.NoMark
                        )
                        c
                ]
    in
    div []
        [ div [ class "chooser" ]
            (span [ class "chooser-l" ] [ text "formula" ]
                :: List.indexedMap
                    (\i pz -> button [ class "chip", classList [ ( "on", i == pg.puzzle ) ], onClick (PickPuzzle i) ] [ text pz.name ])
                    puzzles
            )
        , Html.map never (p puzzle.about)
        , div [ class "picks" ] (List.map (clauseButton False) puzzle.formula.clauses)
        , if List.isEmpty pg.state then
            text ""

          else
            div [ class "picks" ] (List.map (.clause >> clauseButton True) pg.state)
        , Ui.eventLine [ messageText pg.message ]
        , if refuted then
            Ui.banner "good" [ strong "Refuted. ", t ("□ derived in " ++ String.fromInt (List.length pg.state) ++ " resolution steps: the formula is unsatisfiable.") ]

          else
            text ""
        , Ui.row
            [ Ui.btnIf (Undo.canBack pg) "Back" ProofBack
            , Ui.btn "Reset" ProofReset
            , Ui.btn
                (if pg.showHint then
                    "Hide hint"

                 else
                    "Hint"
                )
                ToggleHint
            ]
        , if pg.showHint then
            Html.p [ class "caption" ] [ text puzzle.hint ]

          else
            text ""
        , proofGraph pg
        , Ui.stats
            [ Ui.stat "resolutions" (String.fromInt (List.length pg.state))
            , Ui.stat "longest clause" (String.fromInt (List.map List.length clauses |> List.maximum |> Maybe.withDefault 0))
            ]
        ]


messageText : Message -> Html msg
messageText msg =
    case msg of
        Intro ->
            text "Tap a clause to start."

        Picked c ->
            text (Ui.clauseText c ++ " selected. Now tap a clause to resolve it with (or tap it again to deselect).")

        Added d ->
            text ("Resolved on " ++ Ui.varName d.pivot ++ ": " ++ Ui.clauseText d.left ++ " and " ++ Ui.clauseText d.right ++ " give " ++ Ui.clauseText d.clause ++ ".")

        Duplicate c ->
            text ("That gives " ++ Ui.clauseText c ++ ", which you already have.")

        Rejected a b why ->
            case why of
                R.NoClash ->
                    text (Ui.clauseText a ++ " and " ++ Ui.clauseText b ++ " share no variable with opposite signs, so there is nothing to resolve on.")

                R.ManyClashes vs ->
                    text (Ui.clauseText a ++ " and " ++ Ui.clauseText b ++ " clash on " ++ String.join " and " (List.map Ui.varName vs) ++ ". Resolving on one of them leaves the other as a tautology like (y ∨ ¬y), which says nothing.")


clauseLabel : Clause -> String
clauseLabel c =
    if List.isEmpty c then
        "□"

    else
        String.join " ∨ " (List.map Ui.litName c)


proofGraph : Playground -> Html Msg
proofGraph pg =
    let
        puzzle =
            puzzleAt pg.puzzle

        classes c base =
            String.join " "
                (base
                    :: List.filterMap identity
                        [ if pg.selected == Just c then
                            Just "n-sel"

                          else
                            Nothing
                        , if List.isEmpty c then
                            Just "n-empty"

                          else
                            Nothing
                        ]
                )

        node base c =
            { name = nodeName c
            , attributes =
                [ ( "label", str (clauseLabel c) )
                , ( "class", str (classes c base) )
                , ( "shape", str "box" )
                , ( "style", str "rounded" )
                ]
            }

        edges d =
            [ d.left, d.right ]
                |> List.map
                    (\parent ->
                        { tail = nodeName parent
                        , head = nodeName d.clause
                        , attributes = [ ( "label", str (" " ++ Ui.varName d.pivot) ), ( "class", str "e-proof" ) ]
                        }
                    )

        graph =
            { graphAttributes =
                [ ( "bgcolor", str "transparent" )
                , ( "nodesep", str "0.2" )
                , ( "ranksep", str "0.35" )
                ]
            , nodeAttributes = [ ( "fontname", str "JetBrains Mono" ), ( "fontsize", str "12" ), ( "height", str "0.3" ), ( "margin", str "0.08,0.03" ) ]
            , edgeAttributes = [ ( "arrowsize", str "0.6" ), ( "fontname", str "JetBrains Mono" ), ( "fontsize", str "10" ) ]
            , nodes = List.map (.clause >> node "n-derived") pg.state
            , edges = List.concatMap edges pg.state
            , subgraphs =
                [ { name = "originals"
                  , graphAttributes = [ ( "rank", str "same" ) ]
                  , nodes = List.map (node "n-orig") puzzle.formula.clauses
                  }
                ]
            }
    in
    div [ class "fig" ]
        [ G.graphvizClickable "ig pg" PickNode graph
        , Html.p [ class "caption" ] [ text "Original clauses on top, each resolvent below its parents." ]
        ]


{-| The worked example for eliminating x₁: three clauses with x₁, three
with ¬x₁, and one bystander that one of the resolvents duplicates.
-}
dpExample : List Clause
dpExample =
    [ [ 1, 2 ], [ 1, 3 ], [ 1, -4 ], [ -1, -2 ], [ -1, 4 ], [ -1, 2, 4 ], [ 3, 4 ] ]


{-| The p × q grid of pairs resolved when eliminating a variable. Equal
resolvents share a colour, tautologies are greyed out, and resolvents that
were already in the formula get a dashed border.
-}
pairTableView : PairTable -> Html msg
pairTableView tbl =
    let
        x =
            Ui.varName tbl.var

        p_ =
            List.length tbl.positive

        q_ =
            List.length tbl.negative

        outcomes =
            List.concat tbl.cells

        derived =
            List.filterMap
                (\o ->
                    case o of
                        R.Derived c ->
                            Just c

                        R.Tautology _ ->
                            Nothing
                )
                outcomes

        -- distinct resolvents numbered by first appearance, row by row
        index =
            List.foldl
                (\c d ->
                    if Dict.member c d then
                        d

                    else
                        Dict.insert c (Dict.size d) d
                )
                Dict.empty
                derived

        count c =
            List.length (List.filter ((==) c) derived)

        old c =
            List.member c tbl.rest

        cell pc nc o =
            case o of
                R.Tautology vs ->
                    Html.td
                        [ class "dp-cell dp-taut"
                        , Html.Attributes.title (pairText pc nc ++ " clash on " ++ String.join " and " (List.map Ui.varName (tbl.var :: vs)) ++ ": a tautology, dropped.")
                        ]
                        [ text ("taut. on " ++ String.join ", " (List.map Ui.varName vs)) ]

                R.Derived [] ->
                    Html.td [ class "dp-cell dp-empty", Html.Attributes.title (pairText pc nc ++ " give □.") ] [ text "□" ]

                R.Derived c ->
                    let
                        hue =
                            String.fromFloat (toFloat (modBy 360 (round (toFloat (Maybe.withDefault 0 (Dict.get c index)) * 137.508))))

                        n =
                            count c
                    in
                    Html.td
                        [ class "dp-cell dp-res"
                        , classList [ ( "dp-old", old c ) ]
                        , style "background-color" ("light-dark(hsl(" ++ hue ++ " 75% 91%), hsl(" ++ hue ++ " 40% 22%))")
                        , style "border-color" ("light-dark(hsl(" ++ hue ++ " 45% 55%), hsl(" ++ hue ++ " 45% 50%))")
                        , Html.Attributes.title
                            (pairText pc nc
                                ++ " give "
                                ++ Ui.clauseText c
                                ++ (if old c then
                                        ", which was already in the formula."

                                    else
                                        "."
                                   )
                            )
                        ]
                        (text (clauseLabel c)
                            :: (if n > 1 then
                                    [ span [ class "dp-times" ] [ text ("×" ++ String.fromInt n) ] ]

                                else
                                    []
                               )
                        )

        header c =
            Html.th [ class "mono" ] [ text (clauseLabel c) ]

        plural k one many =
            String.fromInt k
                ++ " "
                ++ (if k == 1 then
                        one

                    else
                        many
                   )
    in
    if p_ == 0 || q_ == 0 then
        Html.p [ class "caption" ]
            [ text
                (x
                    ++ " occurs only "
                    ++ (if p_ == 0 then
                            "negated"

                        else
                            "positively"
                       )
                    ++ ", so there are no pairs to resolve: eliminating it just deletes its "
                    ++ plural (p_ + q_) "clause" "clauses"
                    ++ ". This is the pure literal rule from the DPLL chapter."
                )
            ]

    else
        let
            distinct =
                Dict.size index

            alreadyThere =
                Dict.keys index |> List.filter old |> List.length

            added =
                distinct - alreadyThere

            table =
                Html.table [ class "dp-table" ]
                    (Html.tr [] (Html.th [ class "dp-corner mono" ] [ text (x ++ " ╲ ¬" ++ x) ] :: List.map header tbl.negative)
                        :: List.map2
                            (\pc row -> Html.tr [] (header pc :: List.map2 (cell pc) tbl.negative row))
                            tbl.positive
                            tbl.cells
                    )
        in
        div [ class "fig" ]
            [ div [ class "dp-scroll" ] [ table ]
            , div [ class "legend" ]
                [ span [ class "key k-res" ] [ text "same colour = same resolvent" ]
                , span [ class "key k-old" ] [ text "already in the formula" ]
                , span [ class "key k-taut" ] [ text "tautology, dropped" ]
                ]
            , Html.p [ class "caption" ]
                [ text
                    (String.fromInt p_
                        ++ " · "
                        ++ String.fromInt q_
                        ++ " = "
                        ++ plural (p_ * q_) "pair" "pairs"
                        ++ ": "
                        ++ plural (p_ * q_ - List.length derived) "tautology" "tautologies"
                        ++ ", "
                        ++ plural (List.length derived) "resolvent" "resolvents"
                        ++ ", "
                        ++ String.fromInt distinct
                        ++ " distinct"
                        ++ (if alreadyThere > 0 then
                                ", " ++ String.fromInt alreadyThere ++ " already in the formula"

                            else
                                ""
                           )
                        ++ ". Eliminating "
                        ++ x
                        ++ " removes "
                        ++ plural (p_ + q_) "clause" "clauses"
                        ++ " and adds "
                        ++ String.fromInt added
                        ++ ": net "
                        ++ signedInt (added - p_ - q_)
                        ++ "."
                        ++ (if List.member [] derived then
                                " □ is among them, so the formula is unsatisfiable."

                            else
                                ""
                           )
                    )
                ]
            ]


pairText : Clause -> Clause -> String
pairText a b =
    Ui.clauseText a ++ " and " ++ Ui.clauseText b


dpView : Bool -> Dp -> Html Msg
dpView maximized dp =
    let
        s =
            dp.state

        vars =
            List.range 1 dp.formula.numVars

        present =
            remainingVars s.clauses

        varButton v =
            let
                gone =
                    not (List.member v present)
            in
            button
                [ class "chip dp-var"
                , classList [ ( "gone", gone ), ( "on", dp.selected == Just v ) ]
                , onClick (SelectVar v)
                , Html.Attributes.disabled (gone || done s)
                ]
                [ span [ class "mono" ] [ text (Ui.varName v) ]
                , span [ class "dp-occ" ]
                    [ text
                        (if gone then
                            "gone"

                         else
                            let
                                ( pos, neg ) =
                                    occurrences s.clauses v
                            in
                            String.fromInt pos ++ " / " ++ String.fromInt neg
                        )
                    ]
                ]

        history =
            ( "start", List.length dp.formula.clauses )
                :: (List.reverse s.eliminations |> List.map (\e -> ( "−" ++ Ui.varName e.var, List.length e.clauses )))

        maxCount =
            List.map Tuple.second history |> List.maximum |> Maybe.withDefault 1 |> max 1
    in
    div [ class "dp-widget", classList [ ( "max", maximized ) ] ]
        [ div [ class "dp-bar" ]
            [ button
                [ class "btn dp-max"
                , onClick ToggleDpMaximized
                , Html.Attributes.title
                    (if maximized then
                        "Back to the normal column width"

                     else
                        "Use the full width of the window"
                    )
                ]
                [ text
                    (if maximized then
                        "⤡ Restore"

                     else
                        "⤢ Maximize"
                    )
                ]
            ]
        , div [ class "chooser" ] (span [ class "chooser-l" ] [ text "x: p / q" ] :: List.map varButton vars)
        , Ui.row
            [ case dp.selected of
                Just v ->
                    Ui.btnPrimary ("Eliminate " ++ Ui.varName v) EliminateSelected

                Nothing ->
                    text ""
            , case ( done s, cheapest s.clauses ) of
                ( False, Just v ) ->
                    Ui.btn ("Eliminate cheapest (" ++ Ui.varName v ++ ")") EliminateCheapest

                _ ->
                    Ui.btnIf False "Eliminate cheapest" EliminateCheapest
            , Ui.btnIf (Undo.canBack dp) "Back" DpBack
            , Ui.btn "Reset" DpReset
            , Ui.btn "New unsatisfiable formula" DpNewUnsat
            , Ui.btn "New satisfiable formula" DpNewSat
            ]
        , Ui.eventLine
            [ case s.eliminations of
                e :: _ ->
                    text
                        ("Eliminated "
                            ++ Ui.varName e.var
                            ++ ": deleted "
                            ++ String.fromInt (List.length e.positive)
                            ++ " + "
                            ++ String.fromInt (List.length e.negative)
                            ++ " clauses, formed "
                            ++ String.fromInt (List.length e.positive * List.length e.negative)
                            ++ " resolvents ("
                            ++ String.fromInt e.tautologies
                            ++ " tautologies), net "
                            ++ signedInt e.added
                            ++ " new clauses after merging duplicates."
                        )

                [] ->
                    text ("A random 3-SAT formula with " ++ String.fromInt dp.formula.numVars ++ " variables and " ++ String.fromInt (List.length dp.formula.clauses) ++ " clauses. Pick a variable to eliminate.")
            ]
        , case dp.selected of
            Just v ->
                pairTableView (R.pairTable v s.clauses)

            Nothing ->
                text ""
        , dpBanner dp
        , Ui.stats
            [ Ui.stat "clauses" (String.fromInt (List.length s.clauses))
            , Ui.stat "longest clause" (String.fromInt (List.map List.length s.clauses |> List.maximum |> Maybe.withDefault 0))
            , Ui.stat "variables left" (String.fromInt (List.length present))
            ]
        , div [ class "bars" ]
            (List.map
                (\( label, count ) ->
                    div [ class "bar-row" ]
                        [ span [ class "bar-l mono" ] [ text label ]
                        , span [ class "bar", style "width" (String.fromFloat (100 * toFloat count / toFloat maxCount) ++ "%") ] []
                        , span [ class "bar-v" ] [ text (String.fromInt count) ]
                        ]
                )
                history
            )
        , Ui.viewClauses Dict.empty (always Ui.NoMark) s.clauses
        ]


signedInt : Int -> String
signedInt i =
    if i >= 0 then
        "+" ++ String.fromInt i

    else
        "−" ++ String.fromInt (abs i)


dpBanner : Dp -> Html msg
dpBanner dp =
    let
        s =
            dp.state
    in
    if List.member [] s.clauses then
        Ui.banner "bad" [ strong "UNSAT. ", t "The empty clause appeared: the original formula is unsatisfiable." ]

    else if List.isEmpty s.clauses then
        let
            model =
                R.rebuildModel dp.formula.numVars s.eliminations

            value v =
                Ui.varName v
                    ++ " = "
                    ++ (if Dict.get v model == Just True then
                            "T"

                        else
                            "F"
                       )
        in
        Ui.banner "good"
            [ strong "SAT. "
            , t "No clauses left, so nothing can go wrong. Undoing the eliminations in reverse order gives "
            , span [ class "mono" ] [ text (String.join ", " (List.map value (List.range 1 dp.formula.numVars))) ]
            , t
                (if F.satisfies dp.formula model then
                    ", which satisfies all original clauses."

                 else
                    ", which should satisfy the original clauses but does not (a bug!)."
                )
            ]

    else
        text ""
