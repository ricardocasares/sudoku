module SudokuTest exposing (suite)

import Expect
import Fuzz exposing (Fuzzer)
import Json.Decode as D
import Json.Encode as E
import Sudoku exposing (Difficulty(..), Digit, Direction(..), Position, Puzzle, Square(..))
import Support exposing (answer, firstClue, isOpen, positions, saved, solutionCount, solveAllBut, validGrid)
import Test exposing (Test, describe, fuzz, fuzz2, test)


puzzle : Puzzle
puzzle =
    Sudoku.generate 71 Medium


open : Position
open =
    Sudoku.firstOpen puzzle


right : Digit
right =
    answer open puzzle


{-| A digit that no clue forbids at `open` but is not its answer.
-}
wrong : Digit
wrong =
    Sudoku.allowed open puzzle |> List.filter ((/=) right) |> List.head |> Maybe.withDefault right


clue : Position
clue =
    firstClue puzzle


{-| An open peer of `open` where `right` is allowed too.
-}
peer : Position
peer =
    positions
        |> List.filter (\p -> Sudoku.isPeer open p && isOpen p puzzle && List.member right (Sudoku.allowed p puzzle))
        |> List.head
        |> Maybe.withDefault open


position : Fuzzer Position
position =
    Fuzz.oneOfValues positions


suite : Test
suite =
    describe "Sudoku" [ generating, board, editing, history, saving ]


generating : Test
generating =
    let
        seeds =
            [ 1, 71, 18293 ]

        levels =
            [ ( Easy, 42 ), ( Medium, 34 ), ( Hard, 27 ) ]
    in
    describe "generate"
        [ describe "every puzzle has one valid solution, matching clues, and the target clue count"
            (seeds
                |> List.concatMap (\seed -> List.map (\( level, clues ) -> ( seed, level, clues )) levels)
                |> List.map
                    (\( seed, level, clues ) ->
                        test (Debug.toString level ++ " #" ++ String.fromInt seed) <|
                            \_ ->
                                let
                                    generated =
                                        Sudoku.generate seed level

                                    save =
                                        saved generated
                                in
                                Expect.all
                                    [ \_ -> validGrid save.solution |> Expect.equal True |> Expect.onFail "invalid solution"
                                    , \_ -> solutionCount save.givens |> Expect.equal 1 |> Expect.onFail "not exactly one solution"
                                    , \_ -> List.map2 (\g s -> g == 0 || g == s) save.givens save.solution |> List.all identity |> Expect.equal True |> Expect.onFail "a clue disagrees with the solution"
                                    , \_ -> List.filter ((/=) 0) save.givens |> List.length |> Expect.equal clues
                                    , \_ -> save.board |> Expect.equal save.givens |> Expect.onFail "open squares are not blank"
                                    , \_ -> Sudoku.difficulty generated |> Expect.equal level
                                    ]
                                    ()
                    )
            )
        , test "the same seed gives the same puzzle" <|
            \_ -> Sudoku.generate 71 Medium |> Expect.equal puzzle
        , test "different seeds give different puzzles" <|
            \_ -> Sudoku.generate 1 Medium |> Expect.notEqual (Sudoku.generate 2 Medium)
        , test "negative seeds work" <|
            \_ -> Sudoku.generate -5 Easy |> saved |> .solution |> validGrid |> Expect.equal True
        ]


board : Test
board =
    describe "board"
        [ test "rows cover 81 distinct squares" <|
            \_ -> List.map (\p -> ( Sudoku.row p, Sudoku.column p )) positions |> Expect.equal (List.concatMap (\r -> List.map (Tuple.pair r) (List.range 0 8)) (List.range 0 8))
        , fuzz position "every square has 20 peers" <|
            \p -> List.filter (Sudoku.isPeer p) positions |> List.length |> Expect.equal 20
        , fuzz2 position position "being a peer is symmetric and never reflexive" <|
            \a b -> Expect.all [ \_ -> Sudoku.isPeer a b |> Expect.equal (Sudoku.isPeer b a), \_ -> Sudoku.isPeer a a |> Expect.equal False ] ()
        , fuzz position "opposite moves cancel" <|
            \p -> Expect.all [ Sudoku.move Up >> Sudoku.move Down >> Expect.equal p, Sudoku.move Left >> Sudoku.move Right >> Expect.equal p ] p
        , fuzz position "moves wrap around the edges" <|
            \p -> List.foldl (\_ -> Sudoku.move Down) p (List.range 1 9) |> Expect.equal p
        , test "firstOpen is the first square that is not a clue" <|
            \_ -> positions |> List.filter (\p -> isOpen p puzzle) |> List.head |> Expect.equal (Just open)
        , test "a clue allows nothing" <|
            \_ -> Sudoku.allowed clue puzzle |> Expect.equal []
        , test "an open square allows its answer and no digit a peer clue uses" <|
            \_ ->
                let
                    clues =
                        List.filterMap (\p -> if Sudoku.isPeer open p then Support.clueAt p puzzle else Nothing) positions
                in
                Expect.all
                    [ List.member right >> Expect.equal True
                    , List.filter (\d -> List.member d clues) >> Expect.equal []
                    ]
                    (Sudoku.allowed open puzzle)
        , test "a new puzzle has no conflicts and is not solved" <|
            \_ -> ( List.filter (\p -> Sudoku.conflicts p puzzle) positions, Sudoku.isSolved puzzle ) |> Expect.equal ( [], False )
        , test "inking every answer solves it" <|
            \_ -> solveAllBut Nothing puzzle |> Sudoku.isSolved |> Expect.equal True
        , test "one wrong digit leaves it unsolved" <|
            \_ -> solveAllBut Nothing puzzle |> Sudoku.write open wrong |> Sudoku.isSolved |> Expect.equal False
        ]


editing : Test
editing =
    describe "editing"
        [ test "write inks a digit" <|
            \_ -> Sudoku.write open wrong puzzle |> Sudoku.square open |> Expect.equal (Inked wrong)
        , test "write on a clue does nothing" <|
            \_ -> Sudoku.write clue right puzzle |> Expect.equal puzzle
        , test "write does nothing when a peer clue uses the digit" <|
            \_ ->
                Sudoku.digits
                    |> List.filter (\d -> not (List.member d (Sudoku.allowed open puzzle)))
                    |> List.map (\d -> Sudoku.write open d puzzle)
                    |> List.filter ((/=) puzzle)
                    |> Expect.equal []
        , test "write replaces notes" <|
            \_ -> puzzle |> Sudoku.toggleNote open wrong |> Sudoku.write open right |> Sudoku.square open |> Expect.equal (Inked right)
        , test "write removes the digit from peer notes, and only from peers" <|
            \_ ->
                let
                    far =
                        positions
                            |> List.filter (\p -> p /= open && not (Sudoku.isPeer open p) && isOpen p puzzle && List.member right (Sudoku.allowed p puzzle))
                            |> List.head
                            |> Maybe.withDefault open

                    result =
                        puzzle |> Sudoku.toggleNote peer right |> Sudoku.toggleNote far right |> Sudoku.write open right
                in
                ( Sudoku.square peer result, Sudoku.square far result ) |> Expect.equal ( Pencilled [], Pencilled [ right ] )
        , test "repeating a player's digit is allowed and shows as a conflict on both squares" <|
            \_ ->
                let
                    result =
                        puzzle |> Sudoku.write peer right |> Sudoku.write open right
                in
                ( Sudoku.conflicts open result, Sudoku.conflicts peer result ) |> Expect.equal ( True, True )
        , test "notes toggle on, in order, and off" <|
            \_ ->
                let
                    both =
                        puzzle |> Sudoku.toggleNote open wrong |> Sudoku.toggleNote open right

                    sorted =
                        List.filter (\d -> d == wrong || d == right) Sudoku.digits
                in
                Expect.all
                    [ Sudoku.square open >> Expect.equal (Pencilled sorted)
                    , Sudoku.toggleNote open wrong >> Sudoku.toggleNote open right >> Sudoku.square open >> Expect.equal (Pencilled [])
                    ]
                    both
        , test "a note replaces an inked digit" <|
            \_ -> puzzle |> Sudoku.write open right |> Sudoku.toggleNote open wrong |> Sudoku.square open |> Expect.equal (Pencilled [ wrong ])
        , test "notes on a clue do nothing" <|
            \_ -> Sudoku.toggleNote clue right puzzle |> Expect.equal puzzle
        , test "erase clears ink and notes" <|
            \_ ->
                ( puzzle |> Sudoku.write open wrong |> Sudoku.erase open |> Sudoku.square open
                , puzzle |> Sudoku.toggleNote open wrong |> Sudoku.erase open |> Sudoku.square open
                )
                    |> Expect.equal ( Pencilled [], Pencilled [] )
        , test "erase on a clue does nothing" <|
            \_ -> Sudoku.erase clue puzzle |> Expect.equal puzzle
        ]


history : Test
history =
    describe "undo"
        [ test "a new puzzle has nothing to undo" <|
            \_ -> ( Sudoku.canUndo puzzle, Sudoku.undo puzzle ) |> Expect.equal ( False, puzzle )
        , test "undo reverses the last edit" <|
            \_ -> puzzle |> Sudoku.write open wrong |> Sudoku.toggleNote peer right |> Sudoku.undo |> Expect.equal (Sudoku.write open wrong puzzle)
        , test "undoing every edit returns to the start" <|
            \_ -> puzzle |> Sudoku.write open wrong |> Sudoku.erase open |> Sudoku.undo |> Sudoku.undo |> Expect.equal puzzle
        , test "edits that change nothing add no undo step" <|
            \_ -> puzzle |> Sudoku.erase open |> Sudoku.write clue right |> Sudoku.canUndo |> Expect.equal False
        , test "the last 150 edits can be undone" <|
            \_ ->
                let
                    edited =
                        List.foldl (\_ -> Sudoku.toggleNote open wrong) puzzle (List.range 1 200)

                    undoAll p count =
                        if Sudoku.canUndo p then undoAll (Sudoku.undo p) (count + 1) else count
                in
                undoAll edited 0 |> Expect.equal 150
        ]


saving : Test
saving =
    let
        played =
            puzzle |> Sudoku.write open wrong |> Sudoku.toggleNote peer right

        roundTrip =
            Sudoku.encode >> Sudoku.decode

        -- Replaces one field of a save.
        edit field value raw =
            case D.decodeString (D.keyValuePairs D.value) raw of
                Ok fields -> E.encode 0 (E.object (List.map (\( k, v ) -> if k == field then ( k, value ) else ( k, v )) fields))
                Err _ -> raw

        ints =
            E.list E.int

        setAt i n =
            List.indexedMap (\j x -> if j == i then n else x)

        indexOf p =
            Sudoku.row p * 9 + Sudoku.column p

        clueValue =
            List.drop (indexOf clue) (saved puzzle).givens |> List.head |> Maybe.withDefault 1

        other n =
            modBy 9 n + 1

        rejects raw =
            Sudoku.decode raw |> Expect.equal Nothing
    in
    describe "saving"
        [ test "ink, notes, and difficulty round-trip" <|
            \_ -> roundTrip played |> Maybe.map Sudoku.encode |> Expect.equal (Just (Sudoku.encode played))
        , test "undo history is not saved" <|
            \_ -> roundTrip played |> Maybe.map Sudoku.canUndo |> Expect.equal (Just False)
        , test "saves from the previous version, with extra fields, still load" <|
            \_ ->
                Sudoku.encode played
                    |> edit "version" (E.int 1)
                    |> D.decodeString (D.keyValuePairs D.value)
                    |> Result.map (\fields -> E.encode 0 (E.object (fields ++ [ ( "seconds", E.int 12 ), ( "hints", E.int 1 ), ( "seed", E.int 71 ) ])))
                    |> Result.toMaybe
                    |> Maybe.andThen Sudoku.decode
                    |> Maybe.map Sudoku.encode
                    |> Expect.equal (Just (Sudoku.encode played))
        , test "malformed saves are rejected" <|
            \_ -> List.filterMap Sudoku.decode [ "", "broken", "{}", "null", "[]" ] |> Expect.equal []
        , test "an unknown version is rejected" <|
            \_ -> Sudoku.encode puzzle |> edit "version" (E.int 2) |> rejects
        , test "an unknown difficulty is rejected" <|
            \_ -> Sudoku.encode puzzle |> edit "difficulty" (E.string "Expert") |> rejects
        , test "a clue that disagrees with the solution is rejected" <|
            \_ ->
                Sudoku.encode puzzle
                    |> edit "givens" (ints (setAt (indexOf clue) (other clueValue) (saved puzzle).givens))
                    |> edit "board" (ints (setAt (indexOf clue) (other clueValue) (saved puzzle).board))
                    |> rejects
        , test "a board that overwrites a clue is rejected" <|
            \_ -> Sudoku.encode puzzle |> edit "board" (ints (setAt (indexOf clue) (other clueValue) (saved puzzle).board)) |> rejects
        , test "an invalid solution is rejected" <|
            \_ ->
                -- Changing one answer of an open square repeats a digit in its row.
                Sudoku.encode puzzle
                    |> edit "solution" (ints (List.indexedMap (\i n -> if i == indexOf open then other n else n) (saved puzzle).solution))
                    |> rejects
        , test "an out-of-range digit is rejected" <|
            \_ -> Sudoku.encode puzzle |> edit "board" (ints (setAt (indexOf open) 10 (saved puzzle).board)) |> rejects
        , test "an out-of-range note is rejected" <|
            \_ -> Sudoku.encode puzzle |> edit "notes" (E.list ints (List.map (\i -> if i == indexOf open then [ 0 ] else []) (List.range 0 80))) |> rejects
        , test "a board of the wrong size is rejected" <|
            \_ -> Sudoku.encode puzzle |> edit "board" (ints (List.drop 1 (saved puzzle).board)) |> rejects
        ]
