module Sat.Horn exposing
    ( Event(..)
    , State
    , Status(..)
    , init
    , isHorn
    , run
    , step
    )

{-| Horn-SAT by forward chaining.

A Horn clause has at most one positive literal, so it reads as a rule:
(¬x₁ ∨ ¬x₂ ∨ y) is x₁ ∧ x₂ → y, a lone (y) is a fact, and a clause with no
positive literal at all, x₁ ∧ x₂ → ⊥, is a constraint.

Start with every variable false. Any clause that is false right now is a
rule whose body holds but whose head does not: make the head true. A false
constraint means there is no model. When no clause is false, the current
assignment is a model, and in fact the least one: every variable made true
was forced to be.

-}

import Dict
import Sat.Formula as F exposing (Assignment, Clause, Formula)


isHorn : Clause -> Bool
isHorn c =
    List.length (List.filter (\l -> l > 0) c) <= 1


type Event
    = Started
    | Fired Clause Int
    | Violated Clause
    | Stuck Clause
    | Finished


type Status
    = Running
    | Sat
    | Unsat
    | GaveUp


type alias State =
    { formula : Formula
    , assignment : Assignment
    , event : Event
    , status : Status
    , fired : Int
    }


init : Formula -> State
init f =
    { formula = f
    , assignment = F.completeWith False f.numVars Dict.empty
    , event = Started
    , status = Running
    , fired = 0
    }


{-| Fire one rule. A false clause with two or more positive literals is not
Horn: forward chaining cannot tell which of them to make true, so it gives up.
-}
step : State -> State
step s =
    if s.status /= Running then
        s

    else
        case List.filter (\c -> not (F.isSatisfiedBy s.assignment c)) s.formula.clauses |> List.head of
            Nothing ->
                { s | event = Finished, status = Sat }

            Just c ->
                case List.filter (\l -> l > 0) c of
                    [] ->
                        { s | event = Violated c, status = Unsat }

                    [ head ] ->
                        { s | assignment = Dict.insert head True s.assignment, event = Fired c head, fired = s.fired + 1 }

                    _ ->
                        { s | event = Stuck c, status = GaveUp }


run : Formula -> State
run f =
    let
        go s =
            if s.status == Running then
                go (step s)

            else
                s
    in
    go (init f)
