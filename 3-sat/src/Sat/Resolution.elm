module Sat.Resolution exposing
    ( Elimination
    , Outcome(..)
    , PairTable
    , Rejection(..)
    , Resolvent
    , eliminate
    , normalize
    , pairTable
    , rebuildModel
    , resolve
    )

{-| The resolution rule, and Davis–Putnam variable elimination built on it.

From (A ∨ x) and (B ∨ ¬x) derive (A ∨ B). Clauses are kept normalized
(no duplicate literals, sorted by variable), so equal clauses compare equal.

-}

import Dict
import Sat.Formula as F exposing (Assignment, Clause)
import Set


{-| Remove duplicate literals and sort by variable (negative before positive).
-}
normalize : Clause -> Clause
normalize c =
    Set.fromList c |> Set.toList |> List.sortBy (\l -> ( abs l, l ))


isTautology : Clause -> Bool
isTautology c =
    List.any (\l -> List.member (negate l) c) c


type Rejection
    = NoClash
    | ManyClashes (List Int)


type alias Resolvent =
    { pivot : Int, clause : Clause }


{-| Resolve two clauses. This only works if they clash on exactly one
variable: with two clashes the result would contain some y and ¬y, a
tautology that says nothing.
-}
resolve : Clause -> Clause -> Result Rejection Resolvent
resolve a b =
    case List.filter (\l -> List.member (negate l) b) a |> List.map abs |> Set.fromList |> Set.toList of
        [] ->
            Err NoClash

        [ v ] ->
            Ok
                { pivot = v
                , clause = normalize (List.filter (\l -> abs l /= v) a ++ List.filter (\l -> abs l /= v) b)
                }

        vs ->
            Err (ManyClashes vs)


{-| One Davis–Putnam step. `positive` and `negative` are the clauses that
contained x and ¬x; they are replaced by every resolvent of a positive
with a negative clause, except tautologies. Duplicates are merged.
-}
type alias Elimination =
    { var : Int
    , positive : List Clause
    , negative : List Clause
    , tautologies : Int
    , added : Int
    , clauses : List Clause
    }


{-| What resolving one clause with x and one clause with ¬x on x gives.
Every such pair clashes on x. If it also clashes on other variables (listed
in `Tautology`), the result contains some y and ¬y and is dropped.
-}
type Outcome
    = Tautology (List Int)
    | Derived Clause


{-| All p·q pairs considered when eliminating `var`: one row per clause with
x (`positive`), one column per clause with ¬x (`negative`). `rest` are the
clauses that don't mention x and survive unchanged.
-}
type alias PairTable =
    { var : Int
    , positive : List Clause
    , negative : List Clause
    , rest : List Clause
    , cells : List (List Outcome)
    }


pairTable : Int -> List Clause -> PairTable
pairTable v clauses0 =
    let
        clauses =
            List.map normalize clauses0

        positive =
            List.filter (List.member v) clauses

        negative =
            List.filter (List.member (negate v)) clauses

        outcome pc nc =
            let
                r =
                    normalize (List.filter ((/=) v) pc ++ List.filter ((/=) (negate v)) nc)
            in
            if isTautology r then
                Tautology (List.filter (\l -> l > 0 && List.member (negate l) r) r)

            else
                Derived r
    in
    { var = v
    , positive = positive
    , negative = negative
    , rest = List.filter (\c -> not (List.member v c || List.member (negate v) c)) clauses
    , cells = List.map (\pc -> List.map (outcome pc) negative) positive
    }


eliminate : Int -> List Clause -> Elimination
eliminate v clauses =
    let
        table =
            pairTable v clauses

        outcomes =
            List.concat table.cells

        useful =
            List.filterMap
                (\o ->
                    case o of
                        Derived c ->
                            Just c

                        Tautology _ ->
                            Nothing
                )
                outcomes

        ( kept, _ ) =
            List.foldl
                (\c ( acc, seen ) ->
                    if Set.member c seen then
                        ( acc, seen )

                    else
                        ( c :: acc, Set.insert c seen )
                )
                ( [], Set.empty )
                (table.rest ++ useful)
    in
    { var = v
    , positive = table.positive
    , negative = table.negative
    , tautologies = List.length outcomes - List.length useful
    , added = List.length kept - List.length table.rest
    , clauses = List.reverse kept
    }


{-| After eliminating down to no clauses at all, rebuild a model of the
original formula. Undo the eliminations newest first: every clause that
mentioned x then only mentions variables that already have values, so
set x to whatever its removed clauses need (resolution guarantees the
positive and negative ones never both need it).
-}
rebuildModel : Int -> List Elimination -> Assignment
rebuildModel numVars newestFirst =
    List.foldl
        (\e a ->
            let
                withFalse =
                    Dict.insert e.var False a
            in
            if List.all (F.isSatisfiedBy withFalse) e.positive then
                withFalse

            else
                Dict.insert e.var True a
        )
        (F.completeWith False numVars Dict.empty)
        newestFirst
