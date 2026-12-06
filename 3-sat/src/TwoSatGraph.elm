module TwoSatGraph exposing (Config, Highlight(..), view)

{-| The implication graph of a 2-CNF formula, rendered with Graphviz.

One node per literal, two arrows per clause. Strongly connected components
with more than one literal are boxed; a box holding both x and ¬x is the
reason the formula is unsatisfiable.

Styling is done in index.html via the `class` attributes set here.

-}

import Dict
import GraphViz as G exposing (str)
import Html exposing (Html, div, span, text)
import Html.Attributes exposing (class)
import Sat.Formula exposing (Assignment, Clause, Literal)
import Sat.TwoSat as T
import Set
import Ui


{-| What to emphasise.

  - `Contradiction`: the cycle x → … → ¬x → … → x.
  - `Model`: colour every literal by its value.
  - `Assumed`: everything reachable from a literal.
  - `ClauseEdges`: the two arrows of one clause.

-}
type Highlight
    = Contradiction T.Contradiction
    | Model Assignment
    | Assumed Literal
    | ClauseEdges Clause


type alias Config msg =
    { graph : T.Graph
    , highlight : Highlight
    , onNode : Literal -> msg
    }


nodeId : Literal -> String
nodeId l =
    if l < 0 then
        "n" ++ String.fromInt (abs l)

    else
        "p" ++ String.fromInt l


literalFromNode : String -> Maybe Literal
literalFromNode s =
    case String.uncons s of
        Just ( 'p', rest ) ->
            String.toInt rest

        Just ( 'n', rest ) ->
            String.toInt rest |> Maybe.map negate

        _ ->
            Nothing


view : Config msg -> Html msg
view cfg =
    let
        g =
            cfg.graph

        lits =
            List.concatMap (\v -> [ v, negate v ]) (List.range 1 g.numVars)

        reach =
            case cfg.highlight of
                Assumed l ->
                    T.reachable g l

                _ ->
                    Set.empty

        onPath edges =
            List.map (\e -> ( e.from, e.to )) edges

        ( pathA, pathB ) =
            case cfg.highlight of
                Contradiction c ->
                    ( onPath c.toNeg, onPath c.toPos )

                _ ->
                    ( [], [] )

        nodeClasses l =
            String.join " "
                ("n-lit"
                    :: List.filterMap identity
                        [ case cfg.highlight of
                            Model a ->
                                Just
                                    (if Dict.get (abs l) a == Just (l > 0) then
                                        "n-true"

                                     else
                                        "n-false"
                                    )

                            Assumed start ->
                                if l == start then
                                    Just "n-sel"

                                else if l == negate start && Set.member l reach then
                                    Just "n-clash"

                                else if Set.member l reach then
                                    Just "n-reach"

                                else
                                    Nothing

                            Contradiction c ->
                                if abs l == c.var then
                                    Just "n-key"

                                else if List.any (\( a, b ) -> a == l || b == l) (pathA ++ pathB) then
                                    Just "n-onpath"

                                else
                                    Nothing

                            ClauseEdges c ->
                                if List.member l c || List.member (negate l) c then
                                    Just "n-reach"

                                else
                                    Nothing
                        ]
                )

        node l =
            { name = nodeId l
            , attributes =
                [ ( "label", str (Ui.litName l) )
                , ( "class", str (nodeClasses l) )
                , ( "tooltip", str ("assume " ++ Ui.litName l) )
                ]
            }

        edgeClass e =
            if List.member ( e.from, e.to ) pathA then
                "e-path-a"

            else if List.member ( e.from, e.to ) pathB then
                "e-path-b"

            else
                case cfg.highlight of
                    Assumed _ ->
                        if Set.member e.from reach then
                            "e-reach"

                        else
                            "e-plain"

                    ClauseEdges c ->
                        if e.clause == c then
                            "e-reach"

                        else
                            "e-plain"

                    _ ->
                        "e-plain"

        edge e =
            { tail = nodeId e.from
            , head = nodeId e.to
            , attributes =
                [ ( "class", str (edgeClass e) )
                , ( "tooltip", str (Ui.litName e.from ++ " → " ++ Ui.litName e.to ++ " from " ++ Ui.clauseText e.clause) )
                ]
            }

        comps =
            T.components g |> List.filter (\c -> List.length c > 1)

        inComponent l =
            List.any (List.member l) comps

        cluster i c =
            let
                bad =
                    List.any (\l -> List.member (negate l) c) c
            in
            { name = "cluster_scc" ++ String.fromInt i
            , graphAttributes =
                [ ( "class"
                  , str
                        (if bad then
                            "scc-bad"

                         else
                            "scc"
                        )
                  )
                , ( "label", str "" )
                ]
            , nodes = List.map node c
            }

        graph =
            { graphAttributes =
                [ ( "rankdir", str "LR" )
                , ( "bgcolor", str "transparent" )
                , ( "nodesep", str "0.25" )
                , ( "ranksep", str "0.4" )
                ]
            , nodeAttributes = [ ( "fontname", str "JetBrains Mono" ), ( "fontsize", str "13" ), ( "height", str "0.35" ), ( "margin", str "0.06,0.03" ), ( "shape", str "ellipse" ) ]
            , edgeAttributes = [ ( "arrowsize", str "0.6" ) ]
            , nodes = lits |> List.filter (not << inComponent) |> List.map node
            , edges = List.map edge g.edges
            , subgraphs = List.indexedMap cluster comps
            }
    in
    div [ class "fig" ]
        [ G.graphvizClickable "ig ts" (literalFromNode >> Maybe.withDefault 0 >> cfg.onNode) graph
        , div [ class "legend" ] (legend cfg.highlight)
        ]


legend : Highlight -> List (Html msg)
legend h =
    let
        base =
            [ key "k-scc" "strongly connected component", key "k-scc-bad" "contains x and ¬x" ]
    in
    base
        ++ (case h of
                Contradiction _ ->
                    [ key "k-path-a" "x → ¬x", key "k-path-b" "¬x → x" ]

                Model _ ->
                    [ key "k-true" "true", key "k-false" "false" ]

                Assumed _ ->
                    [ key "k-reach" "forced by the assumption", key "k-clash" "the complement: contradiction" ]

                ClauseEdges _ ->
                    [ key "k-reach" "the clause's two arrows" ]
           )


key : String -> String -> Html msg
key cls label =
    span [ class "ig-key" ] [ span [ class ("ig-swatch " ++ cls) ] [], text label ]
