module Lesson.Tractable exposing (Model, Msg, hornExample, init, subscriptions, twoSatExample, update, view)

import Dict
import Html exposing (Html, button, div, span, text)
import Html.Attributes exposing (class, classList)
import Html.Events exposing (onClick)
import Random
import Sat.Formula as F exposing (Clause, Formula, Literal)
import Sat.Generate as G
import Sat.Horn as H
import Sat.Resolution as R
import Sat.TwoSat as T
import Set
import Time
import TwoSatGraph
import Ui exposing (em, insight, p, strong, t, wiki)
import Undo



-- MODEL


type Focus
    = Overview
    | Assume Literal
    | OneClause Clause


type alias TwoSat =
    { formula : Formula
    , focus : Focus
    }


type alias Horn =
    { state : H.State
    , past : List H.State
    , playing : Bool
    , base : Formula
    , broken : Bool
    }


type alias Model =
    { two : TwoSat
    , horn : Horn
    , seed : Random.Seed
    }


type Msg
    = TwoExample
    | TwoNew
    | TwoNewSat
    | TwoNewUnsat
    | AssumeLit Literal
    | FocusClause Clause
    | ClearFocus
    | HornStep
    | HornBack
    | HornPlay
    | HornPause
    | HornTick
    | HornReset
    | HornFinish
    | HornNew
    | HornExample
    | ToggleBroken


{-| x₁ → x₂ → x₃ → ¬x₁ and ¬x₁ → x₄ → x₁: x₁ can be neither true nor false.
-}
twoSatExample : Formula
twoSatExample =
    { numVars = 4, clauses = [ [ -1, 2 ], [ -2, 3 ], [ -1, -3 ], [ 1, 4 ], [ 1, -4 ], [ 2, -4 ] ] }


{-| Forward chaining fires x₁, x₂, x₃, x₄ and stops: the least model leaves
x₅ and x₆ false. Adding (x₅ ∨ x₆) gives two minimal models.
-}
hornExample : Formula
hornExample =
    { numVars = 6, clauses = [ [ -1, -2, 3 ], [ -3, 4 ], [ 1 ], [ -1, 2 ], [ -2, 4, -5 ], [ -5, -6 ] ] }


twoN : Int
twoN =
    5


twoM : Int
twoM =
    7


hornN : Int
hornN =
    6


hornM : Int
hornM =
    8


init : Random.Seed -> Model
init seed =
    { two = { formula = twoSatExample, focus = Overview }
    , horn = freshHorn hornExample False
    , seed = seed
    }


freshHorn : Formula -> Bool -> Horn
freshHorn base broken =
    { state = H.init (withBreak broken base), past = [], playing = False, base = base, broken = broken }


breakClause : Formula -> Clause
breakClause f =
    [ f.numVars - 1, f.numVars ]


withBreak : Bool -> Formula -> Formula
withBreak broken f =
    if broken then
        { f | clauses = f.clauses ++ [ breakClause f ] }

    else
        f


{-| Random 2-CNF without duplicate clauses.
-}
twoCnf : Random.Generator Formula
twoCnf =
    G.formula twoN twoM 2
        |> Random.map (\f -> { f | clauses = List.map R.normalize f.clauses |> Set.fromList |> Set.toList })


isSat2 : Formula -> Bool
isSat2 f =
    case T.solve f of
        Ok _ ->
            True

        Err _ ->
            False


{-| Draw formulas until one satisfies `wanted`, giving up after 60 tries.
-}
twoCnfWhere : (Formula -> Bool) -> Random.Generator Formula
twoCnfWhere wanted =
    Random.list 60 twoCnf
        |> Random.map
            (\fs ->
                case List.filter wanted fs of
                    f :: _ ->
                        f

                    [] ->
                        List.head fs |> Maybe.withDefault twoSatExample
            )


update : Msg -> Model -> Model
update msg m =
    let
        two =
            m.two

        horn =
            m.horn

        newTwo gen =
            let
                ( f, seed ) =
                    Random.step gen m.seed
            in
            { m | two = { formula = f, focus = Overview }, seed = seed }

        running =
            horn.state.status == H.Running
    in
    case msg of
        TwoExample ->
            { m | two = { formula = twoSatExample, focus = Overview } }

        TwoNew ->
            newTwo twoCnf

        TwoNewSat ->
            newTwo (twoCnfWhere isSat2)

        TwoNewUnsat ->
            newTwo (twoCnfWhere (not << isSat2))

        AssumeLit l ->
            { m
                | two =
                    { two
                        | focus =
                            if two.focus == Assume l || l == 0 then
                                Overview

                            else
                                Assume l
                    }
            }

        FocusClause c ->
            { m
                | two =
                    { two
                        | focus =
                            if two.focus == OneClause c then
                                Overview

                            else
                                OneClause c
                    }
            }

        ClearFocus ->
            { m | two = { two | focus = Overview } }

        HornStep ->
            { m | horn = Undo.advance H.step horn }

        HornBack ->
            { m | horn = Undo.back { horn | playing = False } }

        HornPlay ->
            { m | horn = { horn | playing = True } }

        HornPause ->
            { m | horn = { horn | playing = False } }

        HornTick ->
            if running then
                { m | horn = Undo.advance H.step horn }

            else
                { m | horn = { horn | playing = False } }

        HornReset ->
            { m | horn = freshHorn horn.base horn.broken }

        HornFinish ->
            if running then
                { m | horn = Undo.advanceUntil (\s -> s.status /= H.Running) H.step { horn | playing = False } }

            else
                m

        HornNew ->
            let
                ( f, seed ) =
                    Random.step (G.horn hornN hornM) m.seed
            in
            { m | horn = freshHorn f False, seed = seed }

        HornExample ->
            { m | horn = freshHorn hornExample False }

        ToggleBroken ->
            { m | horn = freshHorn horn.base (not horn.broken) }


subscriptions : Model -> Sub Msg
subscriptions m =
    if m.horn.playing then
        Time.every 500 (\_ -> HornTick)

    else
        Sub.none



-- VIEW


view : Model -> Html Msg
view m =
    div []
        [ p
            [ t "The phase transition showed that random 3-SAT is hard only near one density. Another way to get easy instances is to restrict the "
            , em "shape"
            , t " of the clauses. Two restrictions are classics, and both come with linear-time algorithms: at most two literals per clause ("
            , wiki "2-satisfiability" "2-SAT"
            , t "), or at most one positive literal per clause ("
            , wiki "Horn-satisfiability" "Horn-SAT"
            , t "). Seeing why they are easy also shows what makes 3-SAT hard."
            ]
        , Ui.h3 "2-SAT: follow the arrows"
        , p
            [ t "A 2-clause (a ∨ b) is two implications: ¬a → b and ¬b → a. As soon as one literal is false, the other is forced. Draw one node per literal, 2n of them, and both arrows for every clause. This is the "
            , wiki "Implication graph" "implication graph"
            , t " of the formula (not to be confused with CDCL's graph, which records one particular run). It has a twisted symmetry: whenever u → v is an arrow, so is v̄ → ū."
            ]
        , p
            [ t "Follow a path from ℓ, and every literal on it is forced once ℓ is true: unit propagation, read off a graph. If a path leads from x to ¬x, then x cannot be true. If another path leads from ¬x back to x, then x cannot be false either, and the formula is unsatisfiable. The surprise is the converse, proved by Aspvall, Plass and Tarjan in 1979: if no variable has paths in both directions, the formula is satisfiable."
            ]
        , p
            [ t "Literals that all reach each other form a "
            , wiki "Strongly connected component" "strongly connected component"
            , t " (SCC), and they must all get the same value. So the algorithm is: compute the SCCs (linear time, with "
            , wiki "Tarjan%27s strongly connected components algorithm" "Tarjan's algorithm"
            , t "). If some x and ¬x share one, the answer is UNSAT. Otherwise list the components in "
            , wiki "Topological sorting" "topological order"
            , t ", so that all arrows point forwards, and make a literal true when its component comes after its complement's. Then no arrow leads from a true literal to a false one, so every clause is satisfied."
            ]
        , p [ t "Below, the boxes are SCCs with more than one literal, and a red box holds a variable together with its negation. Tap a literal, in the graph or in the row below it, to see everything it forces. Tap a clause to see its two arrows." ]
        , twoSatView m.two
        , insight "The resolution view"
            [ p [ t "In terms of the resolution interlude, a path a → b → c is a chain of resolutions: (¬a ∨ b) and (¬b ∨ c) give (¬a ∨ c). Resolving two 2-clauses never produces more than two literals, so at most about (2n)² different clauses can ever be derived, and resolving until nothing new appears takes polynomial time. A cycle x → … → ¬x → … → x is a refutation: one half derives (¬x), the other half derives (x), and together they give □." ]
            , p [ t "Random 2-SAT has a phase transition too, at m/n = 1 (Chvátal and Reed; Goerdt, 1992). But unlike 3-SAT it has no hard region around the threshold, because there is no exponential search to get lost in." ]
            ]
        , Ui.h3 "Horn-SAT: follow the rules"
        , p
            [ t "A "
            , wiki "Horn clause" "Horn clause"
            , t " has at most one positive literal. Read as an implication, it is a rule: (¬x₁ ∨ ¬x₂ ∨ x₃) says x₁ ∧ x₂ → x₃. A lone positive literal (x₁) is a fact, written ⊤ → x₁ below. A clause with no positive literal, (¬x₁ ∨ ¬x₂), is a constraint: x₁ ∧ x₂ → ⊥. "
            , wiki "Logic programming" "Logic programming"
            , t " languages such as Prolog and Datalog are built on exactly this format."
            ]
        , p
            [ t "To solve a Horn formula, start with every variable false. Any clause that is false now is a rule whose premises hold but whose conclusion doesn't, so make the conclusion true. Repeat. If a constraint becomes false, stop: UNSAT. If no clause is false, you have a model. Variables only ever go from false to true, so there are at most n firings. Keeping a count of unmet premises for each rule makes the whole run linear (Dowling and Gallier, 1984). This is unit propagation once more: propagate from the empty assignment, then set whatever is left to false."
            ]
        , hornView m.horn
        , p
            [ t "Why does greed work here? Every variable that was made true was forced, by a chain of rules starting from facts, so it is true in "
            , em "every"
            , t " model. The result is the "
            , strong "least model"
            , t ": it is contained in every other model. A satisfiable Horn formula always has one, because the intersection of two models (true only where both are true) is again a model. To see this, suppose the intersection falsified a rule x₁ ∧ x₂ → y. Then both models have x₁ and x₂ true, so both have y true, and so does the intersection."
            ]
        , insight "What breaks it"
            [ p [ t "Add a clause with two positive literals, such as (x₅ ∨ x₆) in the example: try the button above. Now one model has x₅ but not x₆, another has x₆ but not x₅, and their intersection has neither, so it is not a model. Without a least model, forward chaining reaches a clause where it has to guess. Guessing means backtracking, and possibly exponential time." ]
            , p [ t "The same happens when 2-clauses grow a third literal. (a ∨ b ∨ c) says ¬a ∧ ¬b → c, an arrow with two tails that fires only once both are in place. That is the 3-clause that “stays silent” from the Propagation chapter, and there is no graph to read the answer from." ]
            , p [ t "Mirror images work too. Dual-Horn formulas (at most one negative literal) are solved by starting from all true. And whether some choice of variables to flip turns a formula into Horn form (renamable Horn) can be decided in linear time, by solving a 2-SAT formula." ]
            ]
        , insight "Schaefer's dichotomy"
            [ p
                [ t "These islands are no accident. "
                , wiki "Schaefer's dichotomy theorem" "Schaefer's dichotomy theorem"
                , t " (1978) classifies every way of building formulas from a fixed set of Boolean constraint types. The problem is polynomial if all the constraints are Horn, all dual-Horn, all 2-clauses, all affine ("
                , wiki "Exclusive or" "XOR"
                , t " equations, solved by "
                , wiki "Gaussian elimination" "Gaussian elimination"
                , t "), all satisfied by setting everything false (0-valid), or all satisfied by setting everything true (1-valid). In every other case it is NP-complete, with nothing in between. 3-clauses fit none of the six classes."
                ]
            , p [ t "The next chapter looks at the other side of that coin: since 3-SAT is NP-complete, any problem in NP can be written as a SAT formula." ]
            ]
        ]



-- 2-SAT VIEW


twoSatView : TwoSat -> Html Msg
twoSatView two =
    let
        f =
            two.formula

        g =
            T.build f

        result =
            T.solve f

        highlight =
            case two.focus of
                Assume l ->
                    TwoSatGraph.Assumed l

                OneClause c ->
                    TwoSatGraph.ClauseEdges c

                Overview ->
                    case result of
                        Err c ->
                            TwoSatGraph.Contradiction c

                        Ok a ->
                            TwoSatGraph.Model a

        clauseButton c =
            button [ class "pick", classList [ ( "on", two.focus == OneClause c ) ], onClick (FocusClause c) ]
                [ Ui.viewClause
                    (case ( two.focus, result ) of
                        ( Overview, Ok a ) ->
                            a

                        _ ->
                            Dict.empty
                    )
                    Ui.NoMark
                    c
                ]

        litChip l =
            button [ class "chip mono", classList [ ( "on", two.focus == Assume l ) ], onClick (AssumeLit l) ] [ text (Ui.litName l) ]
    in
    div []
        [ Ui.row
            [ Ui.btn "Example" TwoExample
            , Ui.btn "New formula" TwoNew
            , Ui.btn "New satisfiable" TwoNewSat
            , Ui.btn "New unsatisfiable" TwoNewUnsat
            ]
        , div [ class "picks" ] (List.map clauseButton f.clauses)
        , TwoSatGraph.view { graph = g, highlight = highlight, onNode = AssumeLit }
        , div [ class "chooser" ]
            (span [ class "chooser-l" ] [ text "assume" ]
                :: List.concatMap (\v -> [ litChip v, litChip (negate v) ]) (List.range 1 f.numVars)
            )
        , case two.focus of
            Overview ->
                overviewText result

            Assume l ->
                assumeText g l

            OneClause c ->
                case c of
                    [ a, b ] ->
                        Ui.eventLine [ text (Ui.clauseText c ++ " gives " ++ Ui.litName (negate a) ++ " → " ++ Ui.litName b ++ " and " ++ Ui.litName (negate b) ++ " → " ++ Ui.litName a ++ ".") ]

                    [ a ] ->
                        Ui.eventLine [ text (Ui.clauseText c ++ " is read as (" ++ Ui.litName a ++ " ∨ " ++ Ui.litName a ++ "), the single arrow " ++ Ui.litName (negate a) ++ " → " ++ Ui.litName a ++ ".") ]

                    _ ->
                        text ""
        , if two.focus == Overview then
            text ""

          else
            Ui.row [ Ui.btn "Back to the overview" ClearFocus ]
        ]


chain : List T.Edge -> String
chain edges =
    case edges of
        [] ->
            ""

        first :: _ ->
            String.join " → " (Ui.litName first.from :: List.map (.to >> Ui.litName) edges)


reasons : List T.Edge -> String
reasons edges =
    String.join ", " (List.map (.clause >> Ui.clauseText) edges)


overviewText : Result T.Contradiction F.Assignment -> Html msg
overviewText result =
    case result of
        Err c ->
            let
                x =
                    Ui.varName c.var

                nx =
                    Ui.litName (negate c.var)
            in
            Ui.banner "bad"
                [ strong "UNSAT. "
                , t (x ++ " and " ++ nx ++ " are in the same component. ")
                , Html.br [] []
                , span [ class "mono" ] [ text (chain c.toNeg) ]
                , t (" (using " ++ reasons c.toNeg ++ "), so " ++ x ++ " cannot be true. ")
                , Html.br [] []
                , span [ class "mono" ] [ text (chain c.toPos) ]
                , t (" (using " ++ reasons c.toPos ++ "), so " ++ x ++ " cannot be false either.")
                ]

        Ok a ->
            Ui.banner "good"
                [ strong "SAT. "
                , t "No variable shares a component with its negation. Making each literal true when its component comes later than its complement's gives "
                , span [ class "mono" ]
                    [ text
                        (Dict.toList a
                            |> List.map
                                (\( v, b ) ->
                                    Ui.varName v
                                        ++ " = "
                                        ++ (if b then
                                                "T"

                                            else
                                                "F"
                                           )
                                )
                            |> String.join ", "
                        )
                    ]
                , t ", and the clauses above are coloured by it: all of them are satisfied."
                ]


assumeText : T.Graph -> Literal -> Html msg
assumeText g l =
    let
        forced =
            T.reachable g l |> Set.remove l |> Set.toList |> List.sortBy (\x -> ( abs x, x ))

        clash =
            List.member (negate l) forced
    in
    Ui.eventLine
        [ text
            (if List.isEmpty forced then
                "Assuming " ++ Ui.litName l ++ " forces nothing else: no arrow leaves it."

             else
                "Assuming " ++ Ui.litName l ++ " forces " ++ String.join ", " (List.map Ui.litName forced) ++ "."
            )
        , if clash then
            span []
                [ text " That includes "
                , strong (Ui.litName (negate l))
                , text (", so " ++ Ui.litName l ++ " is impossible and " ++ Ui.litName (negate l) ++ " must hold.")
                ]

          else
            text ""
        ]



-- HORN VIEW


ruleText : Clause -> String
ruleText c =
    let
        heads =
            List.filter (\l -> l > 0) c |> List.map Ui.litName

        body =
            List.filter (\l -> l < 0) c |> List.map (abs >> Ui.varName)

        lhs =
            if List.isEmpty body then
                "⊤"

            else
                String.join " ∧ " body

        rhs =
            if List.isEmpty heads then
                "⊥"

            else
                String.join " ∨ " heads
    in
    lhs ++ " → " ++ rhs


hornView : Horn -> Html Msg
hornView horn =
    let
        s =
            horn.state

        a =
            s.assignment

        focus =
            case s.event of
                H.Fired c _ ->
                    Just c

                H.Violated c ->
                    Just c

                H.Stuck c ->
                    Just c

                _ ->
                    Nothing

        rule c =
            span
                [ class "clause mono"
                , classList
                    [ ( "c-sat", F.isSatisfiedBy a c )
                    , ( "c-false", not (F.isSatisfiedBy a c) )
                    , ( "c-focus", focus == Just c )
                    , ( "c-learned", not (H.isHorn c) )
                    ]
                ]
                [ text (ruleText c) ]
    in
    div []
        [ div [ class "clauses" ] (List.map rule s.formula.clauses)
        , div [ class "clauses" ] (List.map (Ui.viewLit a) (List.range 1 s.formula.numVars))
        , Ui.playControls
            { running = s.status == H.Running
            , playing = horn.playing
            , canBack = Undo.canBack horn
            , onBack = HornBack
            , onStep = HornStep
            , onPlay = HornPlay
            , onPause = HornPause
            , onReset = HornReset
            , onFinish = HornFinish
            }
        , Ui.eventLine
            [ case s.event of
                H.Started ->
                    text "Every variable starts false. Red rules are false right now; Step fires the first of them."

                H.Fired c v ->
                    text ("The rule " ++ ruleText c ++ " was false: its premises hold, its conclusion didn't. Made " ++ Ui.varName v ++ " true.")

                H.Violated c ->
                    text ("The constraint " ++ ruleText c ++ " is false, and there is nothing to make true.")

                H.Stuck c ->
                    text ("The clause " ++ ruleText c ++ " is false, but it is not Horn: it has two possible conclusions. Which one? Forward chaining cannot tell.")

                H.Finished ->
                    text "No rule is false any more."
            ]
        , case s.status of
            H.Sat ->
                let
                    trueVars =
                        Dict.toList a |> List.filter Tuple.second |> List.map (Tuple.first >> Ui.varName)
                in
                Ui.banner "good"
                    [ strong "SAT. "
                    , t
                        ("Least model: "
                            ++ (if List.isEmpty trueVars then
                                    "everything false"

                                else
                                    String.join ", " trueVars ++ " true, the rest false"
                               )
                            ++ ". Every model of the formula makes at least these "
                            ++ String.fromInt (List.length trueVars)
                            ++ " variables true. "
                            ++ String.fromInt s.fired
                            ++ " rules fired."
                        )
                    ]

            H.Unsat ->
                Ui.banner "bad" [ strong "UNSAT. ", t "Everything made true was forced, so every model would violate this constraint. There is no model." ]

            H.GaveUp ->
                Ui.banner "bad" [ strong "Stuck. ", t "Here a solver would have to guess one of the conclusions and be ready to backtrack: the search from the earlier chapters is back." ]

            H.Running ->
                text ""
        , Ui.row
            [ Ui.btn "Example" HornExample
            , Ui.btn "New Horn formula" HornNew
            , Ui.btn
                (if horn.broken then
                    "Remove " ++ Ui.clauseText (breakClause horn.base)

                 else
                    "Add the non-Horn " ++ Ui.clauseText (breakClause horn.base)
                )
                ToggleBroken
            ]
        ]
