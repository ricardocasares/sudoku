module Sudoku exposing (Board, Puzzle, at, candidates, conflicts, generate, peers, solutionCount, validSolution)

import Array exposing (Array)
import Set


type alias Board = Array Int


type alias Puzzle = { givens : Board, solution : Board }


at : Int -> Board -> Int
at index board = Array.get index board |> Maybe.withDefault 0


peers : Int -> Int -> Bool
peers a b =
    a /= b && (a // 9 == b // 9 || modBy 9 a == modBy 9 b || (a // 27 == b // 27 && modBy 9 a // 3 == modBy 9 b // 3))


candidates : Board -> Int -> List Int
candidates board index =
    List.range 1 9 |> List.filter (\n -> not (List.any (\i -> peers index i && at i board == n) (List.range 0 80)))


conflicts : Board -> Int -> Bool
conflicts board index =
    at index board /= 0 && List.any (\i -> peers index i && at i board == at index board) (List.range 0 80)


validSolution : Board -> Bool
validSolution board =
    Array.length board == 81 && List.all (\i -> at i board >= 1 && at i board <= 9 && not (conflicts board i)) (List.range 0 80)


solutionCount : Board -> Int
solutionCount = count 2


count : Int -> Board -> Int
count limit board =
    let
        empty = List.range 0 80 |> List.filter (\i -> at i board == 0)
        choices = empty |> List.map (\i -> ( i, candidates board i )) |> List.sortBy (Tuple.second >> List.length)
    in
    case List.head choices of
        Nothing -> if validSolution board then 1 else 0
        Just ( index, options ) ->
            List.foldl (\n total -> if total >= limit then total else total + count (limit - total) (Array.set index n board)) 0 options


-- Removing a clue is accepted only while the puzzle retains exactly one solution.
generate : Int -> String -> Puzzle
generate seed difficulty =
    let
        base = "534678912672195348198342567859761423426853791713924856961537284287419635345286179"
            |> String.toList |> List.map (String.fromChar >> String.toInt >> Maybe.withDefault 0) |> Array.fromList
        solution = Array.initialize 81 (\i ->
            let
                row = i // 9
                col = modBy 9 i
                source = if modBy 2 seed == 0 then col * 9 + row else (8 - row) * 9 + col
            in
            modBy 9 (at source base - 1 + modBy 9 seed) + 1)
        target = if difficulty == "Easy" then 42 else if difficulty == "Hard" then 27 else 34
        order = List.range 0 80 |> List.sortBy (\i -> modBy 104729 ((i + 1) * (modBy 997 seed + 31) * 7919))
        remove index ( board, clues ) =
            if clues <= target then ( board, clues )
            else
                let attempt = Array.set index 0 board in
                if solutionCount attempt == 1 then ( attempt, clues - 1 ) else ( board, clues )
        ( givens, _ ) = List.foldl remove ( solution, 81 ) order
    in
    { givens = givens, solution = solution }
