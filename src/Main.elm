module Main exposing (Model, Mode(..), Msg(..), init, main, update)

import Browser
import Browser.Dom
import Html exposing (Html, div, footer, h1, h2, header, main_, p, span, text)
import Html.Attributes exposing (alt, attribute, class, classList, disabled, id, readonly, src, tabindex, type_)
import Html.Events exposing (custom, on, onClick, onFocus, preventDefaultOn, targetValue)
import InteropDefinitions as Interop
import InteropPorts
import Json.Decode as D
import Process
import Sudoku exposing (Difficulty(..), Digit, Direction(..), Position, Puzzle, Square(..))
import Task
import UI.Button as Button
import UI.Input as Input
import UI.Tabs as Tabs



-- MODEL


type alias Model =
    { puzzle : Puzzle
    , selected : Position
    , mode : Mode
    , press : Press
    , prompt : Maybe Difficulty
    , seed : Int
    , theme : Interop.Theme
    , storageError : Maybe String
    }


{-| Whether the keypad inks digits or toggles pencil notes.
-}
type Mode
    = Pen
    | Pencil


{-| Press-and-hold on a keypad key. A press that is lifted in time becomes an ordinary
click. A press that is held, or that wanders off the key, toggles the mode or is
cancelled, and the click that follows it is swallowed.
-}
type Press
    = Idle
    | Holding { digit : Digit, pointer : Pointer, since : Float }
    | Swallowing Digit


type alias Pointer =
    { id : Int, x : Float, y : Float }


init : D.Value -> ( Model, Cmd Msg )
init flags =
    let
        config =
            InteropPorts.decodeFlags flags |> Result.withDefault { seed = 1, saved = Nothing, theme = Interop.System }

        puzzle =
            -- A finished puzzle has nothing left to play, so it is replaced.
            case config.saved |> Maybe.andThen Sudoku.decode of
                Just saved ->
                    if Sudoku.isSolved saved then Sudoku.generate config.seed Medium else saved

                Nothing ->
                    Sudoku.generate config.seed Medium
    in
    ( { puzzle = puzzle
      , selected = Sudoku.firstOpen puzzle
      , mode = Pen
      , press = Idle
      , prompt = Nothing
      , seed = config.seed
      , theme = config.theme
      , storageError = Nothing
      }
    , save puzzle
    )


{-| The board takes no moves while the new-game prompt is open or once it is solved.
-}
locked : Model -> Bool
locked m =
    m.prompt /= Nothing || Sudoku.isSolved m.puzzle



-- UPDATE


type Msg
    = Select Position
    | Move Direction
    | Enter Digit
    | Erase
    | Undo
    | ToggleMode
    | PressKey Digit Pointer Float
    | DragKey Pointer
    | ReleaseKey Int
    | AbandonKey Int
    | KeyHeld Float
    | ClickKey Digit
    | RequestNew Difficulty
    | CancelNew
    | StartNew Difficulty
    | ChangeTheme Interop.Theme
    | GotInterop (Result D.Error Interop.ToElm)
    | NoOp


main : Program D.Value Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.map GotInterop InteropPorts.toElm
        }


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    let
        next =
            step msg model

        effect =
            case ( msg, next.press ) of
                ( Move _, _ ) ->
                    if next.selected /= model.selected then focusSelected next else Cmd.none

                ( PressKey _ _ since, Holding _ ) ->
                    Process.sleep 500 |> Task.perform (\_ -> KeyHeld since)

                ( ChangeTheme theme, _ ) ->
                    Cmd.batch [ InteropPorts.fromElm (Interop.SetTheme theme), focus (Tabs.tabId themeTabsId (indexOf theme themes)) ]

                -- Opening the prompt or picking a difficulty focuses the chosen tab.
                ( RequestNew level, _ ) ->
                    focus (Tabs.tabId difficultyTabsId (indexOf level difficulties))

                -- Closing the prompt hands focus back to the board.
                ( StartNew _, _ ) ->
                    focusSelected next

                ( CancelNew, _ ) ->
                    if model.prompt /= Nothing then focusSelected next else Cmd.none

                _ ->
                    Cmd.none
    in
    ( next, Cmd.batch [ if next.puzzle /= model.puzzle then save next.puzzle else Cmd.none, effect ] )


step : Msg -> Model -> Model
step msg m =
    case msg of
        RequestNew level ->
            { m | prompt = Just level, press = Idle }

        CancelNew ->
            { m | prompt = Nothing }

        StartNew level ->
            let
                puzzle =
                    Sudoku.generate (m.seed + 1) level
            in
            { m | puzzle = puzzle, selected = Sudoku.firstOpen puzzle, mode = Pen, press = Idle, prompt = Nothing, seed = m.seed + 1 }

        ChangeTheme theme ->
            { m | theme = theme }

        GotInterop (Ok (Interop.StorageError message)) ->
            { m | storageError = Just message }

        GotInterop (Err _) ->
            m

        NoOp ->
            m

        _ ->
            if locked m then m else play msg m


play : Msg -> Model -> Model
play msg m =
    case msg of
        Select position ->
            { m | selected = position }

        Move direction ->
            { m | selected = Sudoku.move direction m.selected }

        Enter digit ->
            case m.mode of
                Pen -> { m | puzzle = Sudoku.write m.selected digit m.puzzle }
                Pencil -> { m | puzzle = Sudoku.toggleNote m.selected digit m.puzzle }

        Erase ->
            { m | puzzle = Sudoku.erase m.selected m.puzzle }

        Undo ->
            { m | puzzle = Sudoku.undo m.puzzle }

        ToggleMode ->
            { m | mode = if m.mode == Pen then Pencil else Pen }

        PressKey digit pointer since ->
            { m | press = Holding { digit = digit, pointer = pointer, since = since } }

        DragKey pointer ->
            case m.press of
                Holding held ->
                    if held.pointer.id == pointer.id && (pointer.x - held.pointer.x) ^ 2 + (pointer.y - held.pointer.y) ^ 2 > 12 ^ 2 then
                        { m | press = Swallowing held.digit }

                    else
                        m

                _ ->
                    m

        ReleaseKey pointerId ->
            case m.press of
                Holding held -> if held.pointer.id == pointerId then { m | press = Idle } else m
                _ -> m

        AbandonKey pointerId ->
            case m.press of
                Holding held -> if held.pointer.id == pointerId then { m | press = Swallowing held.digit } else m
                _ -> m

        KeyHeld since ->
            case m.press of
                Holding held -> if held.since == since then play ToggleMode { m | press = Swallowing held.digit } else m
                _ -> m

        ClickKey digit ->
            case m.press of
                Swallowing swallowed ->
                    if swallowed == digit then { m | press = Idle } else play (Enter digit) m

                _ ->
                    play (Enter digit) { m | press = Idle }

        _ ->
            m


save : Puzzle -> Cmd Msg
save puzzle =
    InteropPorts.fromElm (Interop.SaveGame (Sudoku.encode puzzle))


{-| Focuses the selected square. Reporting back with Select, rather than NoOp, keeps the
selection on the focused square even when several moves land in one frame.
-}
focusSelected : Model -> Cmd Msg
focusSelected m =
    Task.attempt (\_ -> Select m.selected) (Browser.Dom.focus (cellId m.selected))


focus : String -> Cmd Msg
focus domId =
    Task.attempt (\_ -> NoOp) (Browser.Dom.focus domId)


cellId : Position -> String
cellId position =
    "cell-" ++ String.fromInt (Sudoku.row position) ++ "-" ++ String.fromInt (Sudoku.column position)



-- EVENTS


digitFromString : String -> Maybe Digit
digitFromString raw =
    List.filter (\d -> Sudoku.digitToString d == raw) Sudoku.digits |> List.head


succeedWith : Maybe a -> D.Decoder a
succeedWith =
    Maybe.map D.succeed >> Maybe.withDefault (D.fail "Ignored")


keyDecoder : D.Decoder ( Msg, Bool )
keyDecoder =
    D.map3 (\key ctrl meta -> ( key, ctrl || meta )) (D.field "key" D.string) (D.field "ctrlKey" D.bool) (D.field "metaKey" D.bool)
        |> D.andThen
            (\( key, modifier ) ->
                (if modifier then
                    if String.toLower key == "z" then Just Undo else Nothing

                 else
                    case key of
                        "ArrowLeft" -> Just (Move Left)
                        "ArrowRight" -> Just (Move Right)
                        "ArrowUp" -> Just (Move Up)
                        "ArrowDown" -> Just (Move Down)
                        "Backspace" -> Just Erase
                        "Delete" -> Just Erase
                        "n" -> Just ToggleMode
                        "N" -> Just ToggleMode
                        "0" -> Just ToggleMode
                        "z" -> Just Undo
                        "Escape" -> Just CancelNew
                        _ -> digitFromString key |> Maybe.map Enter
                )
                    |> Maybe.map (\m -> ( m, True ))
                    |> succeedWith
            )


pointerDecoder : D.Decoder Pointer
pointerDecoder =
    D.map3 Pointer (D.field "pointerId" D.int) (D.field "clientX" D.float) (D.field "clientY" D.float)


{-| Pointer events for one keypad key. Moves and leaves only count while a button is
held, so hovering over the keypad sends nothing.
-}
keyEvents : Digit -> List (Html.Attribute Msg)
keyEvents digit =
    let
        pointerId =
            D.field "pointerId" D.int

        whilePressed decoder =
            D.field "buttons" D.int |> D.andThen (\buttons -> if buttons /= 0 then decoder else D.fail "No button pressed")
    in
    [ on "pointerdown"
        (D.map2 (\primary button -> primary && button == 0) (D.field "isPrimary" D.bool) (D.field "button" D.int)
            |> D.andThen (\ok -> if ok then D.map2 (PressKey digit) pointerDecoder (D.field "timeStamp" D.float) else D.fail "Not a primary press")
        )
    , on "pointermove" (whilePressed (D.map DragKey pointerDecoder))
    , on "pointerup" (D.map ReleaseKey pointerId)
    , on "pointerleave" (whilePressed (D.map AbandonKey pointerId))
    , on "pointercancel" (D.map AbandonKey pointerId)

    -- Keyboard activation (detail 0) is never swallowed by a press.
    , on "click" (D.field "detail" D.int |> D.map (\detail -> if detail == 0 then Enter digit else ClickKey digit))
    , preventDefaultOn "contextmenu" (D.succeed ( NoOp, True ))
    ]



-- SELECTORS


themeTabsId : String
themeTabsId =
    "theme-tabs"


themes : List Interop.Theme
themes =
    [ Interop.Light, Interop.Dark, Interop.System ]


difficultyTabsId : String
difficultyTabsId =
    "difficulty-tabs"


difficulties : List Difficulty
difficulties =
    [ Easy, Medium, Hard ]


themeSelector : Interop.Theme -> Html Msg
themeSelector current =
    choiceTabs
        { id = themeTabsId
        , label = "Theme"
        , options = themes
        , current = current
        , onSelect = ChangeTheme
        , size = identity
        , content =
            \theme ->
                let
                    ( icon, label ) =
                        case theme of
                            Interop.Light -> ( "sun", "Light" )
                            Interop.Dark -> ( "moon", "Dark" )
                            Interop.System -> ( "monitor", "System" )
                in
                [ Html.img [ src ("icons/" ++ icon ++ ".svg"), alt label, class "size-4 dark:invert", attribute "title" label ] [] ]
        }


difficultySelector : Difficulty -> Html Msg
difficultySelector current =
    choiceTabs
        { id = difficultyTabsId
        , label = "Difficulty"
        , options = difficulties
        , current = current
        , onSelect = RequestNew
        , size = Tabs.large
        , content =
            \level ->
                case level of
                    Easy -> [ text "Easy" ]
                    Medium -> [ text "Medium" ]
                    Hard -> [ text "Hard" ]
        }


{-| Tabs that pick one of `options`. The arrow keys, Home, and End move the choice too,
and stop there, so they never reach the board's arrow-key navigation.
-}
choiceTabs :
    { id : String
    , label : String
    , options : List a
    , current : a
    , onSelect : a -> Msg
    , size : Tabs.Tabs a Tabs.Ready Tabs.Ready Msg -> Tabs.Tabs a Tabs.Ready Tabs.Ready Msg
    , content : a -> List (Html Msg)
    }
    -> Html Msg
choiceTabs config =
    let
        count =
            List.length config.options

        at i =
            List.head (List.drop (modBy count i) config.options)

        index =
            indexOf config.current config.options

        keys =
            D.field "key" D.string
                |> D.andThen
                    (\key ->
                        (case key of
                            "ArrowLeft" -> at (index - 1)
                            "ArrowRight" -> at (index + 1)
                            "Home" -> at 0
                            "End" -> at (count - 1)
                            _ -> Nothing
                        )
                            |> Maybe.map (\option -> { message = config.onSelect option, stopPropagation = True, preventDefault = True })
                            |> succeedWith
                    )
    in
    Tabs.new
        |> Tabs.id config.id
        |> Tabs.onSelect config.onSelect
        |> Tabs.value config.current
        |> Tabs.tabs (List.map (\option -> Tabs.tab option (config.content option) []) config.options)
        |> config.size
        |> Tabs.toHtml [ attribute "role" "group", attribute "aria-label" config.label, custom "keydown" keys ]


indexOf : a -> List a -> Int
indexOf x list =
    case list of
        y :: rest ->
            if x == y then 0 else 1 + indexOf x rest

        [] ->
            0



-- VIEW


view : Model -> Html Msg
view m =
    let
        isLocked =
            locked m

        solved =
            Sudoku.isSolved m.puzzle

        selected =
            Sudoku.square m.selected m.puzzle

        -- Squares showing the same digit as the selected one are highlighted.
        selectedDigit =
            case selected of
                Clue d -> Just d
                Inked d -> Just d
                Pencilled _ -> Nothing

        erasable =
            case selected of
                Inked _ -> True
                Pencilled notes -> not (List.isEmpty notes)
                Clue _ -> False
    in
    main_ [ class "app" ]
        [ div [ class "game" ]
            [ header [ class "shrink-0" ]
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
                        (List.map (\row -> div [ class "board-row" ] (List.map (cellView m isLocked selectedDigit) row)) Sudoku.rows)
                    , case m.prompt of
                        Just level ->
                            promptView level

                        Nothing ->
                            if solved then
                                div [ class "board-overlay", attribute "role" "status" ]
                                    [ h2 [ class "text-lg font-semibold" ] [ text "Puzzle complete" ]
                                    , Button.new
                                        |> Button.text "New game"
                                        |> Button.toHtml [ onClick (RequestNew (Sudoku.difficulty m.puzzle)) ]
                                    ]

                            else
                                text ""
                    ]
                ]
            -- The controls sit in a frame that turns dashed while the pencil is on.
            -- Both borders are 2px so switching modes doesn't shift the buttons.
            , footer
                [ class "flex shrink-0 grow flex-col gap-1.5 rounded-xl border-2 p-1.5"
                , classList [ ( "border-dashed border-muted-foreground", m.mode == Pencil ) ]
                , preventDefaultOn "keydown" keyDecoder
                ]
                [ keypad isLocked m
                , div [ class "grid grid-cols-3 gap-1.5", attribute "role" "group", attribute "aria-label" "Game controls" ]
                    [ actionButton "undo" "Undo" Undo (isLocked || not (Sudoku.canUndo m.puzzle))
                    , actionButton "erase" "Erase" Erase (isLocked || not erasable)
                    , actionButton "new-game" "New game" (RequestNew (Sudoku.difficulty m.puzzle)) (m.prompt /= Nothing)
                    ]
                ]
            ]

        -- The pieces fall once and stay below the screen.
        , if solved then confetti else text ""
        ]


promptView : Difficulty -> Html Msg
promptView chosen =
    div [ class "board-overlay", attribute "role" "group", attribute "aria-label" "New game" ]
        [ h2 [ class "text-lg font-semibold" ] [ text "New game?" ]
        , p [ class "text-sm text-muted-foreground" ] [ text "This replaces your current puzzle." ]
        , difficultySelector chosen
        , div [ class "flex flex-wrap justify-center gap-2" ]
            [ Button.new
                |> Button.text "Start game"
                |> Button.toHtml [ onClick (StartNew chosen) ]
            , Button.new
                |> Button.text "Cancel"
                |> Button.outline
                |> Button.toHtml [ onClick CancelNew ]
            ]
        ]


actionButton : String -> String -> Msg -> Bool -> Html Msg
actionButton icon label msg isDisabled =
    Button.new
        |> Button.text label
        |> Button.startIcon (Html.img [ src ("icons/" ++ icon ++ ".svg"), alt "", class "size-4 shrink-0 brightness-0 dark:invert" ] [])
        |> Button.outline
        |> Button.small
        |> Button.toHtml [ class "action-key min-h-11", onClick msg, disabled isDisabled ]


keypad : Bool -> Model -> Html Msg
keypad isLocked m =
    let
        allowed =
            Sudoku.allowed m.selected m.puzzle

        pencil =
            m.mode == Pencil
    in
    div [ class "flex grow flex-col", attribute "role" "group", attribute "aria-label" "Numeric keypad" ]
        [ span [ class "sr-only", attribute "role" "status" ] [ text (if pencil then "Notes on" else "Number mode") ]
        , div [ class "grid grow auto-rows-fr grid-cols-3 gap-1.5" ]
            (Sudoku.digits
                |> List.map
                    (\digit ->
                        let
                            usable =
                                not isLocked && List.member digit allowed
                        in
                        Button.new
                            |> Button.text (Sudoku.digitToString digit)
                            |> (if usable then identity else Button.secondary)
                            |> Button.extraLarge
                            |> Button.toHtml (class "number-key" :: disabled (not usable) :: keyEvents digit)
                    )
            )
        ]


cellView : Model -> Bool -> Maybe Digit -> Position -> Html Msg
cellView m isLocked selectedDigit position =
    let
        content =
            Sudoku.square position m.puzzle

        ( digit, given ) =
            case content of
                Clue d -> ( Just d, True )
                Inked d -> ( Just d, False )
                Pencilled _ -> ( Nothing, False )

        conflict =
            Sudoku.conflicts position m.puzzle

        description =
            case content of
                Clue d -> Sudoku.digitToString d ++ ", clue"
                Inked d -> Sudoku.digitToString d
                Pencilled [] -> "empty"
                Pencilled notes -> "notes " ++ String.join ", " (List.map Sudoku.digitToString notes)

        label =
            "Row " ++ String.fromInt (Sudoku.row position + 1) ++ ", column " ++ String.fromInt (Sudoku.column position + 1)
                ++ ": " ++ description
                ++ (if conflict then ", conflict" else "")
    in
    div
        [ classList
            [ ( "cell", True )
            , ( "given", given )
            , ( "selected", position == m.selected )
            , ( "peer", Sudoku.isPeer position m.selected )
            , ( "matching", digit /= Nothing && digit == selectedDigit )
            , ( "conflict", conflict )
            , ( "box-right", List.member (Sudoku.column position) [ 2, 5 ] )
            , ( "box-bottom", List.member (Sudoku.row position) [ 2, 5 ] )
            ]
        ]
        [ Input.view
            ([ id (cellId position)
             , type_ "text"
             , attribute "inputmode" "none"
             , attribute "autocomplete" "off"
             , attribute "spellcheck" "false"

             -- The input is focused, and so selected, before anything can be typed into it.
             , on "input" (targetValue |> D.andThen (\raw -> succeedWith (if raw == "0" then Just ToggleMode else Maybe.map Enter (digitFromString raw))))
             , preventDefaultOn "beforeinput"
                (D.field "inputType" D.string |> D.andThen (\kind -> succeedWith (if String.startsWith "delete" kind then Just ( Erase, True ) else Nothing)))
             , tabindex (if position == m.selected then 0 else -1)
             , readonly given
             , disabled isLocked
             , attribute "aria-label" label
             , attribute "aria-invalid" (if conflict then "true" else "false")
             ]
                -- Focusing a square selects it: clicking, tapping, and tabbing all focus.
                -- The selected square needs no handler, so the focus that follows an
                -- arrow key, which has already selected it, sends nothing.
                ++ (if position == m.selected then [] else [ onFocus (Select position) ])
            )
        , case content of
            Pencilled notes ->
                div [ class "pencil-grid", attribute "aria-hidden" "true" ]
                    (List.map (\d -> span [] [ text (if List.member d notes then Sudoku.digitToString d else "") ]) Sudoku.digits)

            _ ->
                span [ class "cell-value", attribute "aria-hidden" "true" ] [ text (Maybe.map Sudoku.digitToString digit |> Maybe.withDefault "") ]
        ]


confetti : Html Msg
confetti =
    div [ class "win-confetti", attribute "aria-hidden" "true" ]
        (List.range 0 63
            |> List.map
                (\i ->
                    span
                        [ attribute "style"
                            (String.join "; "
                                [ "left: " ++ String.fromInt (2 + modBy 96 (i * 37)) ++ "%"
                                , "--drift: " ++ String.fromInt (modBy 97 (i * 41) - 48) ++ "px"
                                , "--delay: " ++ String.fromInt (modBy 900 (i * 53)) ++ "ms"
                                , "--duration: " ++ String.fromInt (2500 + modBy 700 (i * 137)) ++ "ms"
                                , "background-color: hsl(" ++ String.fromInt (modBy 360 (i * 137)) ++ " 85% 54%)"
                                ]
                            )
                        ]
                        []
                )
        )
