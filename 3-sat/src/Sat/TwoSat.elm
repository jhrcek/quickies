module Sat.TwoSat exposing
    ( Contradiction
    , Edge
    , Graph
    , build
    , components
    , reachable
    , solve
    )

{-| 2-SAT through the implication graph.

A clause (a ∨ b) says ¬a → b and ¬b → a. Put both arrows into a graph on
the 2n literals. The formula is unsatisfiable exactly when some x and ¬x
reach each other.

Everything here is written for clarity, not speed: strongly connected
components come from pairwise reachability, which is quadratic. Tarjan's
or Kosaraju's algorithm does the same in linear time.

-}

import Dict exposing (Dict)
import Sat.Formula exposing (Assignment, Clause, Formula, Literal)
import Set exposing (Set)


{-| An arrow `from → to`, and the clause it came from.
-}
type alias Edge =
    { from : Literal, to : Literal, clause : Clause }


type alias Graph =
    { numVars : Int
    , edges : List Edge
    , successors : Dict Literal (List Edge)
    }


literals : Int -> List Literal
literals n =
    List.concatMap (\v -> [ v, negate v ]) (List.range 1 n)


{-| The implication graph. A unit clause (a) is read as (a ∨ a), the
single arrow ¬a → a. Clauses with more than two literals are ignored.
-}
build : Formula -> Graph
build f =
    let
        edgesOf c =
            case c of
                [ a ] ->
                    [ { from = negate a, to = a, clause = c } ]

                [ a, b ] ->
                    [ { from = negate a, to = b, clause = c }, { from = negate b, to = a, clause = c } ]

                _ ->
                    []

        edges =
            List.concatMap edgesOf f.clauses
    in
    { numVars = f.numVars
    , edges = edges
    , successors =
        List.foldr (\e -> Dict.update e.from (\es -> Just (e :: Maybe.withDefault [] es))) Dict.empty edges
    }


next : Graph -> Literal -> List Edge
next g l =
    Dict.get l g.successors |> Maybe.withDefault []


{-| Every literal reachable from `start`, `start` included: everything that
assuming `start` forces.
-}
reachable : Graph -> Literal -> Set Literal
reachable g start =
    let
        go stack seen =
            case stack of
                [] ->
                    seen

                l :: rest ->
                    let
                        new =
                            next g l |> List.map .to |> List.filter (\x -> not (Set.member x seen))
                    in
                    go (new ++ rest) (List.foldl Set.insert seen new)
    in
    go [ start ] (Set.singleton start)


{-| A shortest path from `start` to `goal` (breadth-first search), as the
list of edges along it.
-}
path : Graph -> Literal -> Literal -> Maybe (List Edge)
path g start goal =
    let
        -- `parent` maps a visited literal to the edge it was reached by.
        go queue parent =
            case queue of
                [] ->
                    Nothing

                l :: rest ->
                    if l == goal then
                        Just (unwind l parent [])

                    else
                        let
                            new =
                                next g l |> List.filter (\e -> e.to /= start && not (Dict.member e.to parent))

                            parent2 =
                                List.foldl (\e -> Dict.update e.to (\old -> Just (Maybe.withDefault e old))) parent new
                        in
                        go (rest ++ List.map .to new) parent2

        unwind l parent acc =
            case Dict.get l parent of
                Just e ->
                    unwind e.from parent (e :: acc)

                Nothing ->
                    acc
    in
    go [ start ] Dict.empty


{-| Strongly connected components (literals that all reach each other),
listed in a topological order: if one component reaches another, it comes
first. Literals inside a component are sorted.
-}
components : Graph -> List (List Literal)
components g =
    let
        lits =
            literals g.numVars

        reach =
            List.map (\l -> ( l, reachable g l )) lits |> Dict.fromList

        reaches a b =
            Dict.get a reach |> Maybe.map (Set.member b) |> Maybe.withDefault False

        size l =
            Dict.get l reach |> Maybe.map Set.size |> Maybe.withDefault 0

        ( comps, _ ) =
            List.foldl
                (\l ( acc, done ) ->
                    if Set.member l done then
                        ( acc, done )

                    else
                        let
                            comp =
                                List.filter (\x -> reaches l x && reaches x l) lits |> List.sort
                        in
                        ( comp :: acc, List.foldl Set.insert done comp )
                )
                ( [], Set.empty )
                lits
    in
    -- If A reaches B (and they differ), A reaches strictly more literals than
    -- B. So sorting by reachable-set size, largest first, is topological.
    comps
        |> List.sortBy
            (\c ->
                ( negate (List.head c |> Maybe.map size |> Maybe.withDefault 0)
                , List.head c |> Maybe.withDefault 0
                )
            )


{-| Proof that the formula is unsatisfiable: x and ¬x lie on a common
cycle, x → … → ¬x → … → x.
-}
type alias Contradiction =
    { var : Int
    , toNeg : List Edge
    , toPos : List Edge
    }


{-| Either a contradiction or a model. The model follows Aspvall, Plass and
Tarjan: make x true when its component comes after ¬x's in topological
order. Arrows only lead forwards, so a true literal never points at a
false one.
-}
solve : Formula -> Result Contradiction Assignment
solve f =
    let
        g =
            build f

        comps =
            components g

        position =
            comps
                |> List.indexedMap (\i c -> List.map (\l -> ( l, i )) c)
                |> List.concat
                |> Dict.fromList

        pos l =
            Dict.get l position |> Maybe.withDefault 0

        contradiction =
            List.range 1 f.numVars
                |> List.filter (\v -> pos v == pos (negate v))
                |> List.head
    in
    case contradiction of
        Just v ->
            -- Same component, so both paths exist.
            Err
                { var = v
                , toNeg = path g v (negate v) |> Maybe.withDefault []
                , toPos = path g (negate v) v |> Maybe.withDefault []
                }

        Nothing ->
            List.range 1 f.numVars
                |> List.map (\v -> ( v, pos v > pos (negate v) ))
                |> Dict.fromList
                |> Ok
