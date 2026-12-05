module Main exposing (Model, Msg(..), fresh, init, main, update, encode, restore)

import Array exposing (Array)
import Browser
import Browser.Dom
import Browser.Events
import Html exposing (Html, div, footer, h1, h2, header, main_, p, span, text)
import Html.Attributes exposing (alt, attribute, class, classList, disabled, id, readonly, src, tabindex, type_)
import Html.Events exposing (on, onClick, onFocus, preventDefaultOn, targetValue)
import InteropDefinitions as Interop
import InteropPorts
import Json.Decode as D
import Json.Encode as E
import Process
import Set exposing (Set)
import Sudoku exposing (Board, at)
import Task
import Time
import UI.Button as Button
import UI.Input as Input
import UI.Tabs as Tabs


type alias Snapshot = { board : Board, notes : Array (Set Int) }


type alias Pointer =
    { id : Int, x : Float, y : Float }


type PressPhase
    = Holding
    | Released
    | Consumed


type alias KeyPress =
    { digit : Int, pointer : Pointer, phase : PressPhase }


type alias Model =
    { puzzle : Sudoku.Puzzle
    , board : Board
    , notes : Array (Set Int)
    , selected : Int
    , pencil : Bool
    , keyPress : Maybe KeyPress
    , pressSerial : Int
    , history : List Snapshot
    , seconds : Int
    , paused : Bool
    , difficulty : String
    , seed : Int
    , hints : Int
    , pending : Maybe String
    , celebrating : Bool
    , theme : Interop.Theme
    , notice : String
    , storageError : Maybe String
    }


type Msg
    = Select Int
    | Enter Int
    | CellInput Int String
    | ToggleNotes
    | StartKeyPress Int Pointer
    | MoveKeyPress Pointer
    | FinishKeyPress Int PressPhase
    | KeyHeld Int
    | ClickNumber Int Bool
    | Undo
    | Hint
    | Pause
    | Tick Time.Posix
    | Move Int Int
    | RequestNew String
    | ConfirmNew
    | CancelNew
    | ConfettiFinished Int
    | ChangeTheme Interop.Theme
    | Visibility Browser.Events.Visibility
    | GotInterop (Result D.Error Interop.ToElm)
    | NoOp


main : Program D.Value Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \m -> Sub.batch
            [ if m.paused || complete m || m.pending /= Nothing then Sub.none else Time.every 1000 Tick
            , Browser.Events.onVisibilityChange Visibility
            , Sub.map GotInterop InteropPorts.toElm
            ]
        }


fresh : Int -> String -> Model
fresh seed difficulty =
    let puzzle = Sudoku.generate seed difficulty in
    { puzzle = puzzle, board = puzzle.givens, notes = Array.repeat 81 Set.empty
    , selected = List.range 0 80 |> List.filter (\i -> at i puzzle.givens == 0) |> List.head |> Maybe.withDefault 0
    , pencil = False, keyPress = Nothing, pressSerial = 0, history = [], seconds = 0, paused = False, difficulty = difficulty
    , seed = seed, hints = 0, pending = Nothing, celebrating = False, theme = Interop.System
    , notice = "A little focus. A fresh perspective.", storageError = Nothing
    }


init : D.Value -> ( Model, Cmd Msg )
init flags =
    let
        config = InteropPorts.decodeFlags flags |> Result.withDefault { seed = 1, saved = Nothing, theme = Interop.System }
        loaded = config.saved |> Maybe.andThen restore |> Maybe.withDefault (fresh config.seed "Medium")
        model = { loaded | theme = config.theme }
    in
    ( model, save model )


complete : Model -> Bool
complete model = model.board == model.puzzle.solution


save : Model -> Cmd Msg
save model = InteropPorts.fromElm (Interop.SaveGame (encode model))


encode : Model -> String
encode m =
    E.object
        [ ( "version", E.int 1 ), ( "givens", E.array E.int m.puzzle.givens ), ( "solution", E.array E.int m.puzzle.solution )
        , ( "board", E.array E.int m.board ), ( "notes", E.array (Set.toList >> E.list E.int) m.notes )
        , ( "seconds", E.int m.seconds ), ( "difficulty", E.string m.difficulty ), ( "seed", E.int m.seed ), ( "hints", E.int m.hints )
        ] |> E.encode 0


restore : String -> Maybe Model
restore raw =
    let
        decoder = D.map8 (\givens solution board notes seconds difficulty seed hints ->
            { puzzle = { givens = givens, solution = solution }, board = board, notes = notes
            , selected = 0, pencil = False, keyPress = Nothing, pressSerial = 0, history = [], seconds = seconds, paused = False
            , difficulty = difficulty, seed = seed, hints = hints, pending = Nothing, celebrating = False, theme = Interop.System
            , notice = "Right where you left off.", storageError = Nothing })
            (D.field "givens" (D.array D.int)) (D.field "solution" (D.array D.int))
            (D.field "board" (D.array D.int)) (D.field "notes" (D.array (D.map Set.fromList (D.list D.int))))
            (D.field "seconds" D.int) (D.field "difficulty" D.string) (D.field "seed" D.int) (D.field "hints" D.int)
        valid m =
            Array.length m.board == 81 && Array.length m.puzzle.givens == 81 && Array.length m.notes == 81
            && Sudoku.validSolution m.puzzle.solution && m.seconds >= 0 && m.hints >= 0
            && List.member m.difficulty [ "Easy", "Medium", "Hard" ]
            && List.all (\i ->
                let given = at i m.puzzle.givens in
                at i m.board >= 0 && at i m.board <= 9
                && (given == 0 || (given == at i m.puzzle.solution && at i m.board == given))
                && (Array.get i m.notes |> Maybe.withDefault Set.empty |> Set.toList |> List.all (\n -> n >= 1 && n <= 9))) (List.range 0 80)
    in
    case D.decodeString (D.field "version" D.int) raw of
        Ok 1 -> D.decodeString decoder raw |> Result.toMaybe |> Maybe.andThen (\m -> if valid m then Just m else Nothing)
        _ -> Nothing


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        stepped = step msg model
        won = not (complete model) && complete stepped
        next = if won then { stepped | celebrating = True } else stepped
        changed = next.board /= model.board || next.notes /= model.notes || next.seed /= model.seed || next.seconds /= model.seconds || next.hints /= model.hints
        celebration =
            -- The longest fall and its delay take up to 4.1 seconds.
            if won then Process.sleep 4300 |> Task.perform (\_ -> ConfettiFinished next.seed)
            else Cmd.none
        effect = case msg of
            Move _ _ -> Task.attempt (\_ -> NoOp) (Browser.Dom.focus ("cell-" ++ String.fromInt next.selected))
            StartKeyPress _ _ ->
                if next.pressSerial /= model.pressSerial then
                    Process.sleep 500 |> Task.perform (\_ -> KeyHeld next.pressSerial)
                else Cmd.none
            ChangeTheme theme ->
                if next.theme /= model.theme then
                    Cmd.batch
                        [ InteropPorts.fromElm (Interop.SetTheme theme)
                        , Task.attempt (\_ -> NoOp) (Browser.Dom.focus (Tabs.tabId themeTabsId (themeTabIndex theme)))
                        ]
                else Cmd.none
            _ -> Cmd.none
    in
    ( next, Cmd.batch [ if changed then save next else Cmd.none, effect, celebration ] )


step : Msg -> Model -> Model
step msg m =
    case msg of
        GotInterop (Ok (Interop.StorageError message)) -> { m | storageError = Just message }
        Visibility Browser.Events.Hidden -> { m | paused = m.paused || not (complete m), keyPress = Nothing }
        RequestNew difficulty -> { m | pending = Just difficulty, keyPress = Nothing }
        CancelNew -> { m | pending = Nothing }
        ConfettiFinished seed -> if seed == m.seed then { m | celebrating = False } else m
        ChangeTheme theme -> { m | theme = theme }
        ConfirmNew ->
            case m.pending of
                Just difficulty ->
                    let newGame = fresh (m.seed + 1) difficulty in
                    { newGame | pressSerial = m.pressSerial, theme = m.theme }
                Nothing -> m
        Tick _ -> if m.paused || complete m || m.pending /= Nothing then m else { m | seconds = m.seconds + 1 }
        Pause -> if complete m then m else { m | paused = not m.paused, keyPress = Nothing }
        _ ->
            if m.paused || complete m || m.pending /= Nothing then m
            else
                case msg of
                    Select index -> { m | selected = clamp 0 80 index }
                    Move row col -> { m | selected = modBy 9 (m.selected // 9 + row) * 9 + modBy 9 (modBy 9 m.selected + col) }
                    ToggleNotes -> { m | pencil = not m.pencil, notice = if m.pencil then "Number mode. Make your move." else "Pencil mode. Explore the possibilities." }
                    StartKeyPress digit pointer ->
                        { m | keyPress = Just { digit = digit, pointer = pointer, phase = Holding }, pressSerial = m.pressSerial + 1 }
                    MoveKeyPress pointer ->
                        case m.keyPress of
                            Just press ->
                                if (pointer.x - press.pointer.x) ^ 2 + (pointer.y - press.pointer.y) ^ 2 > 12 ^ 2 then
                                    finishKeyPress pointer.id Consumed m
                                else m
                            Nothing -> m
                    FinishKeyPress pointerId phase ->
                        finishKeyPress pointerId phase m
                    KeyHeld serial ->
                        case m.keyPress of
                            Just press ->
                                if serial == m.pressSerial && press.phase == Holding then
                                    step ToggleNotes { m | keyPress = Just { press | phase = Consumed } }
                                else m
                            Nothing -> m
                    ClickNumber digit fromPointer ->
                        -- A hold consumes the pointer click, but keyboard activation still enters the digit.
                        case m.keyPress of
                            Just press ->
                                if fromPointer && press.digit == digit then
                                    if press.phase == Consumed then { m | keyPress = Nothing }
                                    else step (Enter digit) { m | keyPress = Nothing }
                                else step (Enter digit) m
                            Nothing -> step (Enter digit) m
                    Undo ->
                        case m.history of
                            previous :: rest -> { m | board = previous.board, notes = previous.notes, history = rest, notice = "One step back. A new possibility." }
                            [] -> m
                    CellInput index raw ->
                        if raw == "0" then
                            step ToggleNotes m
                        else if String.length raw == 1 then
                            case String.toInt raw of
                                Just n -> if n >= 0 && n <= 9 then place False n { m | selected = clamp 0 80 index } else m
                                Nothing -> m
                        else m
                    Enter n -> if n >= 0 && n <= 9 then place False n m else m
                    Hint ->
                        let
                            index = if at m.selected m.board /= at m.selected m.puzzle.solution then Just m.selected
                                else List.range 0 80 |> List.filter (\i -> at i m.board /= at i m.puzzle.solution) |> List.head
                        in
                        case index of
                            Just i ->
                                place True (at i m.puzzle.solution) { m | selected = i, hints = m.hints + 1 }
                                    |> (\next -> { next | notice = "A little nudge: row " ++ String.fromInt (i // 9 + 1) ++ ", column " ++ String.fromInt (modBy 9 i + 1) ++ " is " ++ String.fromInt (at i m.puzzle.solution) ++ "." })
                            Nothing -> m
                    _ -> m


finishKeyPress : Int -> PressPhase -> Model -> Model
finishKeyPress pointerId phase m =
    case m.keyPress of
        Just press ->
            if press.pointer.id == pointerId && press.phase == Holding then
                { m | keyPress = Just { press | phase = phase } }
            else m
        Nothing -> m


place : Bool -> Int -> Model -> Model
place reveal n m =
    if at m.selected m.puzzle.givens /= 0 then { m | notice = "That number is a clue. Choose another cell." }
    else if n /= 0 && not (List.member n (Sudoku.candidates m.puzzle.givens m.selected)) then
        { m | notice = "A clue already uses that number in this row, column, or box." }
    else
        let
            noteMode = m.pencil && not reveal && n /= 0
            oldNotes = Array.get m.selected m.notes |> Maybe.withDefault Set.empty
            newNotes = if Set.member n oldNotes then Set.remove n oldNotes else Set.insert n oldNotes
            board = Array.set m.selected (if noteMode then 0 else n) m.board
            notes =
                if noteMode then
                    Array.set m.selected newNotes m.notes
                else Array.indexedMap (\i entries -> if i == m.selected then Set.empty else if n /= 0 && Sudoku.peers i m.selected then Set.remove n entries else entries) m.notes
        in
        if board == m.board && notes == m.notes then m
        else
            { m | board = board, notes = notes
            , history = { board = m.board, notes = m.notes } :: m.history |> List.take 150
            , notice = if Sudoku.conflicts board m.selected then "A number repeats in this row, column, or box." else if noteMode then "Possibilities, pencilled in." else "One number closer."
            }


keyDecoder : D.Decoder ( Msg, Bool )
keyDecoder =
    D.map3 (\key ctrl meta -> ( key, ctrl || meta )) (D.field "key" D.string) (D.field "ctrlKey" D.bool) (D.field "metaKey" D.bool)
        |> D.andThen (\( key, modifier ) ->
            let
                msg = if modifier then if String.toLower key == "z" then Just Undo else Nothing
                    else case key of
                        "ArrowLeft" -> Just (Move 0 -1)
                        "ArrowRight" -> Just (Move 0 1)
                        "ArrowUp" -> Just (Move -1 0)
                        "ArrowDown" -> Just (Move 1 0)
                        "Backspace" -> Just (Enter 0)
                        "Delete" -> Just (Enter 0)
                        "n" -> Just ToggleNotes
                        "N" -> Just ToggleNotes
                        "0" -> Just ToggleNotes
                        "z" -> Just Undo
                        "Escape" -> Just CancelNew
                        _ ->
                            case String.toInt key of
                                Just n -> if n >= 1 && n <= 9 then Just (Enter n) else Nothing
                                Nothing -> Nothing
            in
            case msg of
                Just message -> D.succeed ( message, True )
                Nothing -> D.fail "Not a game shortcut")


pointerIdDecoder : D.Decoder Int
pointerIdDecoder =
    D.field "pointerId" D.int


pointerDecoder : D.Decoder Pointer
pointerDecoder =
    D.map3 Pointer pointerIdDecoder (D.field "clientX" D.float) (D.field "clientY" D.float)


pressStartDecoder : Int -> D.Decoder Msg
pressStartDecoder digit =
    D.map2 (\primary button -> primary && button == 0) (D.field "isPrimary" D.bool) (D.field "button" D.int)
        |> D.andThen (\allowed -> if allowed then D.map (StartKeyPress digit) pointerDecoder else D.fail "Not a primary press")


pressMoveDecoder : D.Decoder Msg
pressMoveDecoder =
    D.field "buttons" D.int
        |> D.andThen (\buttons -> if buttons /= 0 then D.map MoveKeyPress pointerDecoder else D.fail "No button pressed")


actionButton : String -> String -> Msg -> Bool -> Html Msg
actionButton icon label msg locked =
    Button.new
        |> Button.text label
        |> Button.startIcon (Html.img [ src ("icons/" ++ icon ++ ".svg"), alt "", class "size-4 shrink-0 brightness-0 dark:invert" ] [])
        |> Button.outline
        |> Button.small
        |> Button.toHtml [ class "action-key min-h-11", onClick msg, disabled locked ]


themeTabsId : String
themeTabsId =
    "theme-tabs"


themeOptions : Array ( Interop.Theme, String, String )
themeOptions =
    Array.fromList
        [ ( Interop.Light, "sun", "Light" )
        , ( Interop.Dark, "moon", "Dark" )
        , ( Interop.System, "monitor", "System" )
        ]


themeTabIndex : Interop.Theme -> Int
themeTabIndex theme =
    themeOptions
        |> Array.toIndexedList
        |> List.filter (\( _, ( option, _, _ ) ) -> option == theme)
        |> List.head
        |> Maybe.map Tuple.first
        |> Maybe.withDefault 0


themeTabKeys : Interop.Theme -> D.Decoder ( Msg, Bool )
themeTabKeys current =
    let
        index = themeTabIndex current
        count = Array.length themeOptions
    in
    D.field "key" D.string
        |> D.andThen
            (\key ->
                let
                    target =
                        case key of
                            "ArrowLeft" -> modBy count (index - 1)
                            "ArrowRight" -> modBy count (index + 1)
                            "Home" -> 0
                            "End" -> count - 1
                            _ -> -1
                in
                case Array.get target themeOptions of
                    Just ( theme, _, _ ) -> D.succeed ( ChangeTheme theme, True )
                    Nothing -> D.fail "Not a theme shortcut"
            )


themeSelector : Interop.Theme -> Html Msg
themeSelector current =
    let
        option ( theme, icon, label ) =
            Tabs.tab theme
                [ Html.img [ src ("icons/" ++ icon ++ ".svg"), alt label, class "size-4 dark:invert", attribute "title" label ] [] ]
                []
    in
    Tabs.new
        |> Tabs.id themeTabsId
        |> Tabs.onSelect ChangeTheme
        |> Tabs.value current
        |> Tabs.tabs (List.map option (Array.toList themeOptions))
        |> Tabs.toHtml
            [ attribute "role" "group"
            , attribute "aria-label" "Theme"
            , preventDefaultOn "keydown" (themeTabKeys current)
            ]


view : Model -> Html Msg
view m =
    let
        solved = complete m
        locked = m.paused || solved || m.pending /= Nothing
    in
    main_ [ class "app" ]
        [ div [ class "game" ]
            [ header []
                [ div [ class "flex items-center justify-between gap-3" ]
                    [ h1 [ class "text-lg font-semibold tracking-tight" ] [ text "Sudoku" ]
                    , themeSelector m.theme
                    ]
                , case m.storageError of
                    Just message -> p [ class "mt-1 text-xs text-destructive", attribute "role" "status" ] [ text message ]
                    Nothing -> text ""
                ]
            , div [ class "board-space", preventDefaultOn "keydown" keyDecoder ]
                [ div [ class "board-stage" ]
                    [ div [ class "sudoku-board", attribute "role" "group", attribute "aria-label" "Sudoku board" ]
                        (List.range 0 8 |> List.map (\row -> div [ class "board-row" ] (List.range 0 8 |> List.map (\col -> cellView m (row * 9 + col)))))
                    , if m.pending /= Nothing then
                        div [ class "board-overlay", attribute "role" "group", attribute "aria-label" "New game" ]
                            [ h2 [ class "text-lg font-semibold" ] [ text "New game?" ]
                            , p [ class "text-sm text-muted-foreground" ] [ text "This replaces your current puzzle." ]
                            , div [ class "flex flex-wrap justify-center gap-1" ]
                                (List.map
                                    (\level ->
                                        Button.new
                                            |> Button.text level
                                            |> (if m.pending == Just level then Button.secondary else Button.outline)
                                            |> Button.toHtml
                                                [ onClick (RequestNew level)
                                                , attribute "aria-pressed" (if m.pending == Just level then "true" else "false")
                                                ]
                                    )
                                    [ "Easy", "Medium", "Hard" ]
                                )
                            , div [ class "flex flex-wrap justify-center gap-2" ]
                                [ Button.new
                                    |> Button.text "Start game"
                                    |> Button.toHtml [ onClick ConfirmNew ]
                                , Button.new
                                    |> Button.text "Cancel"
                                    |> Button.outline
                                    |> Button.toHtml [ onClick CancelNew ]
                                ]
                            ]
                      else if m.paused then
                        div [ class "board-overlay" ]
                            [ Button.new
                                |> Button.text "Resume"
                                |> Button.toHtml [ onClick Pause ]
                            ]
                      else if solved then
                        div [ class "board-overlay", attribute "role" "status" ]
                            [ h2 [ class "text-lg font-semibold" ] [ text "Puzzle complete" ]
                            , Button.new
                                |> Button.text "New game"
                                |> Button.toHtml [ onClick (RequestNew m.difficulty) ]
                            ]
                      else text ""
                    ]
                ]
            , footer [ class "grid gap-1.5", preventDefaultOn "keydown" keyDecoder ]
                [ keypad locked m
                , div [ class "grid grid-cols-3 gap-1.5", attribute "role" "group", attribute "aria-label" "Game controls" ]
                    [ actionButton "undo" "Undo" Undo (locked || List.isEmpty m.history)
                    , actionButton "erase" "Erase" (Enter 0) locked
                    , actionButton "new-game" "New game" (RequestNew m.difficulty) False
                    ]
                ]
            ]
        , if m.celebrating then winConfetti else text ""
        ]


winConfetti : Html Msg
winConfetti =
    div [ class "win-confetti", attribute "aria-hidden" "true" ]
        (List.range 0 63
            |> List.map
                (\i ->
                    let
                        start = 2 + modBy 96 (i * 37)
                        drift = modBy 97 (i * 41) - 48
                        delay = modBy 900 (i * 53)
                        duration = 2500 + modBy 700 (i * 137)
                        hue = modBy 360 (i * 137)
                    in
                    span
                        [ attribute "style"
                            (String.join "; "
                                [ "left: " ++ String.fromInt start ++ "%"
                                , "--drift: " ++ String.fromInt drift ++ "px"
                                , "--delay: " ++ String.fromInt delay ++ "ms"
                                , "--duration: " ++ String.fromInt duration ++ "ms"
                                , "background-color: hsl(" ++ String.fromInt hue ++ " 85% 54%)"
                                ]
                            )
                        ]
                        []
                )
        )


keypad : Bool -> Model -> Html Msg
keypad locked m =
    let
        candidates = Sudoku.candidates m.puzzle.givens m.selected
        cellLocked = locked || at m.selected m.puzzle.givens /= 0
    in
    div [ class "grid gap-1.5", attribute "role" "group", attribute "aria-label" "Numeric keypad" ]
        [ span [ class "sr-only", attribute "role" "status" ] [ text (if m.pencil then "Notes on" else "Number mode") ]
        , p [ class "text-xs text-muted-foreground" ] [ text "Hold a number to toggle notes" ]
        , div [ class "grid grid-cols-3 gap-1.5" ]
            (List.range 1 9
                |> List.map
                    (\n ->
                        Button.new
                            |> Button.text (String.fromInt n)
                            |> (if m.pencil then identity else Button.outline)
                            |> Button.large
                            |> Button.toHtml
                                [ classList
                                    [ ( "number-key", True )
                                    , ( "dark:border-ring dark:bg-background dark:text-foreground dark:hover:bg-muted", m.pencil )
                                    ]
                                , disabled (cellLocked || not (List.member n candidates))
                                , on "click" (D.field "detail" D.int |> D.map (\detail -> ClickNumber n (detail > 0)))
                                , on "pointerdown" (pressStartDecoder n)
                                , on "pointermove" pressMoveDecoder
                                , on "pointerup" (D.map (\pointerId -> FinishKeyPress pointerId Released) pointerIdDecoder)
                                , on "pointerleave" (D.map (\pointerId -> FinishKeyPress pointerId Consumed) pointerIdDecoder)
                                , on "pointercancel" (D.map (\pointerId -> FinishKeyPress pointerId Consumed) pointerIdDecoder)
                                , preventDefaultOn "contextmenu" (D.succeed ( NoOp, True ))
                                ]
                    )
            )
        ]


cellView : Model -> Int -> Html Msg
cellView m index =
    let
        n = at index m.board
        given = at index m.puzzle.givens /= 0
        selectedValue = at m.selected m.board
        notes = Array.get index m.notes |> Maybe.withDefault Set.empty
        conflict = Sudoku.conflicts m.board index
        label = "Row " ++ String.fromInt (index // 9 + 1) ++ ", column " ++ String.fromInt (modBy 9 index + 1) ++ ": "
            ++ (if n == 0 then if Set.isEmpty notes then "empty" else "notes " ++ String.join ", " (List.map String.fromInt (Set.toList notes)) else String.fromInt n)
            ++ (if given then ", clue" else "") ++ (if conflict then ", conflict" else "")
    in
    div
        [ classList [ ( "cell", True ), ( "given", given ), ( "selected", index == m.selected )
            , ( "peer", Sudoku.peers index m.selected ), ( "matching", n /= 0 && n == selectedValue ), ( "conflict", conflict )
            , ( "box-right", List.member (modBy 9 index) [ 2, 5 ] ), ( "box-bottom", List.member (index // 9) [ 2, 5 ] ) ]
        ]
        [ Input.view
            [ id ("cell-" ++ String.fromInt index), type_ "text"
            , attribute "inputmode" "none", attribute "autocomplete" "off", attribute "spellcheck" "false"
            , onFocus (Select index), onClick (Select index), on "input" (D.map (CellInput index) targetValue)
            , preventDefaultOn "beforeinput"
                (D.field "inputType" D.string |> D.andThen (\kind ->
                    if String.startsWith "delete" kind then D.succeed ( Enter 0, True ) else D.fail "Number input"))
            , tabindex (if index == m.selected then 0 else -1)
            , readonly given, disabled (m.paused || complete m || m.pending /= Nothing)
            , attribute "aria-label" label, attribute "aria-invalid" (if conflict then "true" else "false")
            ]
        , if n /= 0 then span [ class "cell-value", attribute "aria-hidden" "true" ] [ text (String.fromInt n) ]
          else div [ class "pencil-grid", attribute "aria-hidden" "true" ] (List.range 1 9 |> List.map (\v -> span [] [ text (if Set.member v notes then String.fromInt v else "") ]))
        ]
