module MainTest exposing (suite)

import Expect
import InteropDefinitions as Interop
import Json.Encode as E
import Main exposing (Mode(..), Model, Msg(..))
import Sudoku exposing (Difficulty(..), Digit, Direction(..), Position, Square(..))
import Support exposing (answer, firstClue, flags, isOpen, solveAllBut)
import Test exposing (Test, describe, test)


start : Model
start =
    Main.init (flags 71 Nothing "system") |> Tuple.first


apply : Msg -> Model -> Model
apply msg model =
    Main.update msg model |> Tuple.first


open : Position
open =
    start.selected


right : Digit
right =
    answer open start.puzzle


wrong : Digit
wrong =
    Sudoku.allowed open start.puzzle |> List.filter ((/=) right) |> List.head |> Maybe.withDefault right


clue : Position
clue =
    firstClue start.puzzle


squareAtOpen : Model -> Square
squareAtOpen m =
    Sudoku.square open m.puzzle


finger : { id : Int, x : Float, y : Float }
finger =
    { id = 1, x = 0, y = 0 }


pressed : Model
pressed =
    apply (PressKey wrong finger 100) start


held : Model
held =
    apply (KeyHeld 100) pressed


suite : Test
suite =
    describe "Main" [ starting, playing, keypad, newGame, winning, settings ]


starting : Test
starting =
    describe "starting"
        [ test "a new game selects an open square with the pen" <|
            \_ -> ( isOpen start.selected start.puzzle, start.mode, start.prompt ) |> Expect.equal ( True, Pen, Nothing )
        , test "a saved game and the theme are restored" <|
            \_ ->
                let
                    played =
                        apply (Enter wrong) start

                    restored =
                        Main.init (flags 5 (Just (Sudoku.encode played.puzzle)) "dark") |> Tuple.first
                in
                ( Sudoku.encode restored.puzzle, restored.theme ) |> Expect.equal ( Sudoku.encode played.puzzle, Interop.Dark )
        , test "an invalid save starts a new game" <|
            \_ -> Main.init (flags 71 (Just "broken") "system") |> Tuple.first |> Expect.equal start
        , test "a finished save starts a new game" <|
            \_ ->
                Main.init (flags 71 (Just (Sudoku.encode (solveAllBut Nothing start.puzzle))) "system")
                    |> Tuple.first
                    |> Expect.equal start
        , test "invalid flags fall back to defaults" <|
            \_ -> Main.init (E.string "nope") |> Tuple.first |> .puzzle |> Expect.equal (Sudoku.generate 1 Medium)
        ]


playing : Test
playing =
    describe "playing"
        [ test "Select and Move change the selection" <|
            \_ -> ( (apply (Select clue) start).selected, (apply (Move Down) start).selected ) |> Expect.equal ( clue, Sudoku.move Down open )
        , test "the pen inks digits" <|
            \_ -> apply (Enter wrong) start |> squareAtOpen |> Expect.equal (Inked wrong)
        , test "the pencil toggles notes" <|
            \_ -> start |> apply ToggleMode |> apply (Enter wrong) |> squareAtOpen |> Expect.equal (Pencilled [ wrong ])
        , test "ToggleMode switches back" <|
            \_ -> start |> apply ToggleMode |> apply ToggleMode |> .mode |> Expect.equal Pen
        , test "Erase and Undo edit the selected square" <|
            \_ ->
                ( start |> apply (Enter wrong) |> apply Erase |> squareAtOpen
                , start |> apply (Enter wrong) |> apply Undo |> .puzzle
                )
                    |> Expect.equal ( Pencilled [], start.puzzle )
        ]


keypad : Test
keypad =
    describe "keypad press and hold"
        [ test "a tap enters the digit" <|
            \_ -> pressed |> apply (ReleaseKey 1) |> apply (ClickKey wrong) |> squareAtOpen |> Expect.equal (Inked wrong)
        , test "holding switches to the pencil" <|
            \_ -> held.mode |> Expect.equal Pencil
        , test "holding swallows the click that follows" <|
            \_ -> held |> apply (ClickKey wrong) |> .puzzle |> Expect.equal start.puzzle
        , test "only that one click is swallowed" <|
            \_ -> held |> apply (ClickKey wrong) |> apply (ClickKey wrong) |> squareAtOpen |> Expect.equal (Pencilled [ wrong ])
        , test "a click on another key is not swallowed" <|
            \_ -> held |> apply (ClickKey right) |> squareAtOpen |> Expect.equal (Pencilled [ right ])
        , test "keyboard activation is never swallowed" <|
            \_ -> held |> apply (Enter wrong) |> squareAtOpen |> Expect.equal (Pencilled [ wrong ])
        , test "dragging off the key cancels it" <|
            \_ -> pressed |> apply (DragKey { finger | x = 40 }) |> apply (ClickKey wrong) |> Expect.all [ .puzzle >> Expect.equal start.puzzle, .mode >> Expect.equal Pen ]
        , test "a small wobble does not cancel it" <|
            \_ -> pressed |> apply (DragKey { finger | x = 5, y = 5 }) |> Expect.equal pressed
        , test "leaving the key cancels it" <|
            \_ -> pressed |> apply (AbandonKey 1) |> apply (ClickKey wrong) |> .puzzle |> Expect.equal start.puzzle
        , test "the hold timer of a lifted press does nothing" <|
            \_ -> pressed |> apply (ReleaseKey 1) |> (\m -> apply (KeyHeld 100) m |> Expect.equal m)
        , test "the hold timer of an earlier press does nothing" <|
            \_ -> pressed |> apply (PressKey wrong finger 200) |> (\m -> apply (KeyHeld 100) m |> Expect.equal m)
        , test "another pointer's events are ignored" <|
            \_ -> pressed |> apply (AbandonKey 2) |> apply (ReleaseKey 2) |> Expect.equal pressed
        ]


newGame : Test
newGame =
    let
        played =
            start |> apply (Enter wrong) |> apply ToggleMode |> apply (ChangeTheme Interop.Dark)

        prompting =
            apply (RequestNew Hard) played

        started =
            apply (StartNew Hard) prompting
    in
    describe "new game"
        [ test "requesting only opens the prompt" <|
            \_ -> ( prompting.prompt, prompting.puzzle ) |> Expect.equal ( Just Hard, played.puzzle )
        , test "the prompt locks the board" <|
            \_ -> prompting |> apply (Enter right) |> apply Erase |> apply Undo |> apply (Move Down) |> Expect.equal prompting
        , test "picking another difficulty updates the prompt" <|
            \_ -> apply (RequestNew Easy) prompting |> .prompt |> Expect.equal (Just Easy)
        , test "cancelling keeps the game" <|
            \_ -> apply CancelNew prompting |> Expect.equal played
        , test "starting deals the next seed at that difficulty" <|
            \_ -> ( started.puzzle, started.seed ) |> Expect.equal ( Sudoku.generate 72 Hard, 72 )
        , test "starting resets the pen and selection but keeps the theme" <|
            \_ -> ( started.mode, started.selected, started.theme ) |> Expect.equal ( Pen, Sudoku.firstOpen started.puzzle, Interop.Dark )
        , test "a new game has nothing to undo" <|
            \_ -> Sudoku.canUndo started.puzzle |> Expect.equal False
        ]


winning : Test
winning =
    let
        almost =
            { start | puzzle = solveAllBut (Just open) start.puzzle }

        won =
            apply (Enter right) almost
    in
    describe "winning"
        [ test "the last right digit solves the puzzle" <|
            \_ -> ( Sudoku.isSolved almost.puzzle, Sudoku.isSolved won.puzzle ) |> Expect.equal ( False, True )
        , test "a solved board is locked" <|
            \_ -> won |> apply Erase |> apply Undo |> apply (Enter wrong) |> apply ToggleMode |> Expect.equal won
        , test "a new game can follow" <|
            \_ -> won |> apply (RequestNew Easy) |> apply (StartNew Easy) |> .puzzle |> Sudoku.isSolved |> Expect.equal False
        ]


settings : Test
settings =
    describe "settings"
        [ test "the theme can change while locked" <|
            \_ -> start |> apply (RequestNew Easy) |> apply (ChangeTheme Interop.Light) |> .theme |> Expect.equal Interop.Light
        , test "a storage error is kept for display" <|
            \_ -> apply (GotInterop (Ok (Interop.StorageError "Full"))) start |> .storageError |> Expect.equal (Just "Full")
        ]
