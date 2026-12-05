port module Checks exposing (main)

import Array
import InteropDefinitions as Interop
import Json.Encode as E
import Main
import Platform
import Set
import Sudoku

port results : E.Value -> Cmd msg

main = Platform.worker
    { init = \() -> ( (), results (E.list check checks) )
    , update = \_ state -> ( state, Cmd.none )
    , subscriptions = \_ -> Sub.none
    }

check ( name, passed ) = E.object [ ( "name", E.string name ), ( "passed", E.bool passed ) ]

checks =
    let
        m = Main.fresh 71 "Medium"
        index = m.selected
        correct = Sudoku.at index m.puzzle.solution
        apply msg model = Main.update msg model |> Tuple.first
        entered = apply (Main.Enter correct) m
        noted = m |> apply Main.ToggleNotes |> apply (Main.Enter correct)
        candidates = Sudoku.candidates m.puzzle.givens index
        candidate = candidates |> List.filter ((/=) correct) |> List.head |> Maybe.withDefault correct
        blocked = List.range 1 9 |> List.filter (\n -> not (List.member n candidates)) |> List.head |> Maybe.withDefault 0
        playerPeer = List.range 0 80 |> List.filter (\i -> Sudoku.peers index i && Sudoku.at i m.puzzle.givens == 0) |> List.head |> Maybe.withDefault -1
        withPlayerConflict = apply (Main.Enter correct) { m | board = Array.set playerPeer correct m.board }
        replacedWithNote = entered |> apply Main.ToggleNotes |> apply (Main.Enter candidate)
        undoneNote = apply Main.Undo replacedWithNote
        startPress = apply (Main.StartKeyPress candidate { id = 1, x = 0, y = 0 })
        pressing = startPress m
        held = apply (Main.KeyHeld pressing.pressSerial) pressing
        releasedHold = apply (Main.ClickNumber candidate True) held
        nextPress = startPress pressing
        zeroToggled = apply (Main.CellInput index "0") m
        hinted = apply Main.Hint m
        paused = apply Main.Pause m
        replaced = m |> apply (Main.RequestNew "Hard") |> apply Main.ConfirmNew
        darkReplacement = m |> apply (Main.ChangeTheme Interop.Dark) |> apply (Main.RequestNew "Hard") |> apply Main.ConfirmNew
        restored = Main.restore (Main.encode entered)
        almostSolved = { m | board = Array.set index 0 m.puzzle.solution }
        won = apply (Main.Enter correct) almostSolved
        puzzles = List.concatMap (\seed -> List.map (Sudoku.generate seed) [ "Easy", "Medium", "Hard" ]) [ 1, 71, 18293 ]
        clue = List.range 0 80 |> List.filter (\i -> Sudoku.at i m.puzzle.givens /= 0) |> List.head |> Maybe.withDefault 0
        conflicted = Array.set index (Sudoku.at clue m.board) m.board
    in
    [ ( "Generated puzzles have valid solutions", List.all (.solution >> Sudoku.validSolution) puzzles )
    , ( "Generated puzzles have exactly one solution", List.all (.givens >> Sudoku.solutionCount >> (==) 1) puzzles )
    , ( "Every given agrees with its solution", List.all (\p -> List.all (\i -> Sudoku.at i p.givens == 0 || Sudoku.at i p.givens == Sudoku.at i p.solution) (List.range 0 80)) puzzles )
    , ( "Different seeds produce different puzzles", (Sudoku.generate 1 "Medium").givens /= (Sudoku.generate 2 "Medium").givens )
    , ( "Number entry works", Sudoku.at index entered.board == correct )
    , ( "Native input fills its target cell", Sudoku.at index (apply (Main.CellInput index (String.fromInt correct)) m).board == correct )
    , ( "Native input rejects other symbols and pasted sequences", List.all (\raw -> apply (Main.CellInput index raw) m == m) [ "", "x", "#", "*", "+", "12", "-1", "1.5", "00", "01" ] )
    , ( "Zero toggles notes without editing the puzzle", zeroToggled.pencil && zeroToggled.board == m.board && zeroToggled.notes == m.notes && zeroToggled.history == m.history )
    , ( "A second zero turns notes off", not (apply (Main.CellInput index "0") zeroToggled).pencil )
    , ( "Digits after zero enter notes", (zeroToggled |> apply (Main.CellInput index (String.fromInt correct))).notes == noted.notes )
    , ( "Zero preserves an entered value", (apply (Main.CellInput index "0") entered).board == entered.board )
    , ( "Erase still clears an entered value", (apply (Main.Enter 0) entered).board == m.board )
    , ( "Repeated native note input toggles the note off", (noted |> apply (Main.CellInput index (String.fromInt correct))).notes == m.notes )
    , ( "Turning notes off enters a value and clears notes", let filled = noted |> apply Main.ToggleNotes |> apply (Main.CellInput index (String.fromInt correct)) in Sudoku.at index filled.board == correct && Array.get index filled.notes == Just Set.empty )
    , ( "Erase clears notes", (noted |> apply (Main.Enter 0)).notes == m.notes )
    , ( "Undo restores board", (apply Main.Undo entered).board == m.board )
    , ( "Clues cannot be edited", (m |> apply (Main.Select clue) |> apply (Main.Enter 0)).board == m.board )
    , ( "Notes do not fill the cell", noted.board == m.board && (Array.get index noted.notes |> Maybe.withDefault Set.empty |> Set.member correct) )
    , ( "A note replaces a previously entered number", replacedWithNote.board == m.board && Array.get index replacedWithNote.notes == Just (Set.singleton candidate) )
    , ( "A replacement note can be toggled off", (apply (Main.Enter candidate) replacedWithNote).notes == m.notes )
    , ( "Undo restores a number replaced by a note", undoneNote.board == entered.board && undoneNote.notes == entered.notes )
    , ( "Notes cannot replace clues", let onClue = m |> apply (Main.Select clue) |> apply Main.ToggleNotes |> apply (Main.Enter candidate) in onClue.board == m.board && onClue.notes == m.notes )
    , ( "Clue conflicts block entry and notes", blocked > 0 && (apply (Main.Enter blocked) m).board == m.board && (m |> apply Main.ToggleNotes |> apply (Main.Enter blocked)).notes == m.notes )
    , ( "Player entries do not block matching digits in peer cells", playerPeer >= 0 && Sudoku.at index withPlayerConflict.board == correct && Sudoku.conflicts withPlayerConflict.board index )
    , ( "A long press toggles notes and consumes the click", releasedHold.pencil && releasedHold.board == m.board && releasedHold.notes == m.notes )
    , ( "A timer from an earlier press does not affect a new press", apply (Main.KeyHeld pressing.pressSerial) nextPress == nextPress )
    , ( "Hints reveal the correct value", Sudoku.at index hinted.board == correct && hinted.hints == 1 )
    , ( "Pause blocks edits", (apply (Main.Enter correct) paused).board == m.board )
    , ( "New puzzle requires confirmation", (apply (Main.RequestNew "Hard") entered).board == entered.board )
    , ( "Confirmed puzzle resets progress", replaced.difficulty == "Hard" && replaced.seconds == 0 && replaced.seed == m.seed + 1 )
    , ( "Starting a new puzzle retains the selected theme", darkReplacement.theme == Interop.Dark )
    , ( "Saved games round-trip", Maybe.map .board restored == Just entered.board )
    , ( "Invalid saves are rejected", Main.restore "{}" == Nothing && Main.restore "broken" == Nothing )
    , ( "Solution validator rejects conflicts", not (Sudoku.validSolution conflicted) )
    , ( "Completed board rejects edits", (apply (Main.Enter 0) { m | board = m.puzzle.solution }).board == m.puzzle.solution )
    , ( "Confetti starts only on the winning move", won.celebrating && not entered.celebrating )
    , ( "Confetti ends without changing the solved board", let finished = apply (Main.ConfettiFinished won.seed) won in not finished.celebrating && finished.board == won.board )
    , ( "A restored completed puzzle does not replay confetti", Main.restore (Main.encode won) |> Maybe.map .celebrating |> (==) (Just False) )
    ]
