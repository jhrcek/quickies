module Sat.Generate exposing (formula, horn, planted, unsatisfiable)

{-| Random k-SAT instances.

  - `formula n m k`: the classic uniform random model — each of the m
    clauses picks k distinct variables and random signs.
  - `planted n m k`: same, but only clauses satisfied by a hidden random
    assignment are kept, so the formula is guaranteed satisfiable.
  - `unsatisfiable n m k`: uniform random formulas, redrawn until one has
    no model. Checked by brute force, so only for small n, and m/n should
    be near or above the threshold (about 4.27 for 3-SAT) or it rarely ends.
  - `horn n m`: random Horn clauses (at most one positive literal): a mix
    of facts, rules with one or two premises, and constraints.

-}

import Dict
import Random exposing (Generator)
import Sat.Formula as F exposing (Assignment, Clause, Formula)


distinctVars : Int -> Int -> List Int -> Generator (List Int)
distinctVars n k chosen =
    -- IGNORE TCO: recursion happens lazily inside Random.andThen, not on the stack
    if k <= 0 || List.length chosen >= n then
        Random.constant (List.reverse chosen)

    else
        Random.int 1 n
            |> Random.andThen
                (\v ->
                    if List.member v chosen then
                        distinctVars n k chosen

                    else
                        distinctVars n (k - 1) (v :: chosen)
                )


clause : Int -> Int -> Generator Clause
clause n k =
    distinctVars n k []
        |> Random.andThen
            (\vars ->
                Random.list (List.length vars) (Random.uniform True [ False ])
                    |> Random.map
                        (List.map2
                            (\v positive ->
                                if positive then
                                    v

                                else
                                    negate v
                            )
                            vars
                        )
            )
        |> Random.map (List.sortBy abs)


formula : Int -> Int -> Int -> Generator Formula
formula n m k =
    Random.list m (clause n k) |> Random.map (Formula n)


planted : Int -> Int -> Int -> Generator ( Formula, Assignment )
planted n m k =
    Random.list n (Random.uniform True [ False ])
        |> Random.andThen
            (\bits ->
                let
                    hidden =
                        List.indexedMap (\i b -> ( i + 1, b )) bits |> Dict.fromList

                    goodClause () =
                        clause n k
                            |> Random.andThen
                                (\c ->
                                    if F.isSatisfiedBy hidden c then
                                        Random.constant c

                                    else
                                        goodClause ()
                                )
                in
                Random.list m (goodClause ())
                    |> Random.map (\cs -> ( Formula n cs, hidden ))
            )


unsatisfiable : Int -> Int -> Int -> Generator Formula
unsatisfiable n m k =
    Random.map (firstUnsat (formula n m k)) Random.independentSeed


firstUnsat : Generator Formula -> Random.Seed -> Formula
firstUnsat gen seed0 =
    let
        ( f, seed ) =
            Random.step gen seed0
    in
    if List.any (F.satisfies f) (F.allAssignments f.numVars) then
        firstUnsat gen seed

    else
        f


horn : Int -> Int -> Generator Formula
horn n m =
    let
        -- (number of premises, has a head)
        shape =
            Random.weighted ( 2, ( 0, True ) ) [ ( 4, ( 1, True ) ), ( 5, ( 2, True ) ), ( 2, ( 2, False ) ) ]

        hornClause =
            shape
                |> Random.andThen
                    (\( premises, hasHead ) ->
                        let
                            k =
                                if hasHead then
                                    premises + 1

                                else
                                    premises
                        in
                        distinctVars n k []
                            |> Random.map
                                (\vars ->
                                    if hasHead then
                                        List.take 1 vars ++ List.map negate (List.drop 1 vars)

                                    else
                                        List.map negate vars
                                )
                            |> Random.map (List.sortBy abs)
                    )
    in
    Random.list m hornClause |> Random.map (Formula n)
