module Support exposing (answer, clueAt, digitFromInt, firstClue, flags, isOpen, positions, saved, solutionCount, solveAllBut, validGrid)

{-| Test helpers. They read a puzzle through its public save format, and check
generated puzzles with an independent solver.
-}

import Array exposing (Array)
import Json.Decode as D
import Json.Encode as E
import Sudoku exposing (Digit, Position, Puzzle, Square(..))


positions : List Position
positions =
    List.concat Sudoku.rows


index : Position -> Int
index p =
    Sudoku.row p * 9 + Sudoku.column p


digitFromInt : Int -> Maybe Digit
digitFromInt n =
    if n >= 1 then List.head (List.drop (n - 1) Sudoku.digits) else Nothing


{-| The `givens`, `solution`, and `board` arrays of a puzzle's save.
-}
saved : Puzzle -> { givens : List Int, solution : List Int, board : List Int }
saved puzzle =
    D.decodeString
        (D.map3 (\g s b -> { givens = g, solution = s, board = b })
            (D.field "givens" (D.list D.int))
            (D.field "solution" (D.list D.int))
            (D.field "board" (D.list D.int))
        )
        (Sudoku.encode puzzle)
        |> Result.withDefault { givens = [], solution = [], board = [] }


answer : Position -> Puzzle -> Digit
answer p puzzle =
    (saved puzzle).solution |> List.drop (index p) |> List.head |> Maybe.andThen digitFromInt |> Maybe.withDefault Sudoku.One


isOpen : Position -> Puzzle -> Bool
isOpen p puzzle =
    clueAt p puzzle == Nothing


clueAt : Position -> Puzzle -> Maybe Digit
clueAt p puzzle =
    case Sudoku.square p puzzle of
        Clue d -> Just d
        _ -> Nothing


firstClue : Puzzle -> Position
firstClue puzzle =
    positions |> List.filter (\p -> not (isOpen p puzzle)) |> List.head |> Maybe.withDefault (Sudoku.firstOpen puzzle)


{-| Inks the right answer into every open square except `skipped`.
-}
solveAllBut : Maybe Position -> Puzzle -> Puzzle
solveAllBut skipped puzzle =
    positions
        |> List.filter (\p -> isOpen p puzzle && Just p /= skipped)
        |> List.foldl (\p acc -> Sudoku.write p (answer p puzzle) acc) puzzle


flags : Int -> Maybe String -> String -> E.Value
flags seed save theme =
    E.object
        [ ( "seed", E.int seed )
        , ( "saved", Maybe.map E.string save |> Maybe.withDefault E.null )
        , ( "theme", E.string theme )
        ]



-- ORACLE


units : List (List Int)
units =
    List.concat
        [ List.range 0 8 |> List.map (\r -> List.range 0 8 |> List.map (\c -> r * 9 + c))
        , List.range 0 8 |> List.map (\c -> List.range 0 8 |> List.map (\r -> r * 9 + c))
        , List.range 0 8 |> List.map (\b -> List.range 0 8 |> List.map (\k -> (b // 3 * 3 + k // 3) * 9 + modBy 3 b * 3 + modBy 3 k))
        ]


{-| Every row, column, and box holds 1 to 9 exactly once.
-}
validGrid : List Int -> Bool
validGrid cells =
    let
        grid =
            Array.fromList cells
    in
    List.length cells == 81 && List.all (\unit -> List.sort (List.filterMap (\i -> Array.get i grid) unit) == List.range 1 9) units


{-| Solutions of a 0-means-empty grid, counting no further than 2.
-}
solutionCount : List Int -> Int
solutionCount cells =
    search (Array.fromList cells)


search : Array Int -> Int
search grid =
    let
        at i =
            Array.get i grid |> Maybe.withDefault 0

        candidates i =
            let
                used =
                    units |> List.filter (List.member i) |> List.concat |> List.map at
            in
            List.filter (\n -> not (List.member n used)) (List.range 1 9)

        best =
            List.range 0 80
                |> List.filter (\i -> at i == 0)
                |> List.map (\i -> ( i, candidates i ))
                |> List.sortBy (Tuple.second >> List.length)
                |> List.head
    in
    case best of
        Nothing ->
            1

        Just ( i, options ) ->
            List.foldl (\n total -> if total >= 2 then total else total + search (Array.set i n grid)) 0 options
