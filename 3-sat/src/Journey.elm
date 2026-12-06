module Journey exposing (Info, Step(..), all, index, info, next, prev)

{-| The ordered list of lessons.

To add a lesson: add a constructor to `Step`, then follow the compiler.
`index` and `info` are exhaustive `case` expressions, so they cannot be
forgotten; the test suite checks that `all` lists every step in index order.

-}


type Step
    = Welcome
    | Literals
    | Clauses
    | Formulas
    | BruteForce
    | Backtracking
    | UnitPropagation
    | Dpll
    | Resolution
    | Cdcl
    | LocalSearch
    | PhaseTransition
    | Tractable
    | Reductions
    | Beyond


all : List Step
all =
    [ Welcome, Literals, Clauses, Formulas, BruteForce, Backtracking, UnitPropagation, Dpll, Resolution, Cdcl, LocalSearch, PhaseTransition, Tractable, Reductions, Beyond ]


index : Step -> Int
index s =
    case s of
        Welcome ->
            0

        Literals ->
            1

        Clauses ->
            2

        Formulas ->
            3

        BruteForce ->
            4

        Backtracking ->
            5

        UnitPropagation ->
            6

        Dpll ->
            7

        Resolution ->
            8

        Cdcl ->
            9

        LocalSearch ->
            10

        PhaseTransition ->
            11

        Tractable ->
            12

        Reductions ->
            13

        Beyond ->
            14


type alias Info =
    { title : String
    , short : String
    , slug : String
    }


info : Step -> Info
info s =
    case s of
        Welcome ->
            Info "What is 3-SAT?" "Start" "start"

        Literals ->
            Info "Variables and literals" "Literals" "literals"

        Clauses ->
            Info "Clauses: disjunctions as vetoes" "Clauses" "clauses"

        Formulas ->
            Info "CNF formulas and satisfiability" "Formulas" "formulas"

        BruteForce ->
            Info "Brute force and the wall of 2ⁿ" "Brute force" "brute-force"

        Backtracking ->
            Info "Backtracking: prune early" "Backtracking" "backtracking"

        UnitPropagation ->
            Info "Unit propagation: forced moves" "Propagation" "propagation"

        Dpll ->
            Info "DPLL: search plus propagation" "DPLL" "dpll"

        Resolution ->
            Info "Interlude: resolution" "Resolution" "resolution"

        Cdcl ->
            Info "CDCL: learning from conflicts" "CDCL" "cdcl"

        LocalSearch ->
            Info "Local search: WalkSAT" "WalkSAT" "walksat"

        PhaseTransition ->
            Info "The phase transition" "Phase transition" "phase"

        Tractable ->
            Info "Islands of tractability: 2-SAT and Horn" "Easy cases" "easy"

        Reductions ->
            Info "Everything becomes SAT" "Reductions" "reductions"

        Beyond ->
            Info "Inside real solvers" "Beyond" "beyond"


fromIndex : Int -> Maybe Step
fromIndex i =
    List.drop i all |> List.head


next : Step -> Maybe Step
next s =
    fromIndex (index s + 1)


prev : Step -> Maybe Step
prev s =
    if index s == 0 then
        Nothing

    else
        fromIndex (index s - 1)
