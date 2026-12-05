module Sudoku exposing
    ( Puzzle, Difficulty(..), generate, difficulty
    , Digit(..), digits, digitToString
    , Position, Direction(..), rows, row, column, isPeer, move, firstOpen
    , Square(..), square, allowed, conflicts, isSolved
    , write, toggleNote, erase, undo, canUndo
    , encode, decode
    )

{-| The game: a puzzle, its rules, and its undo history.

`Puzzle` is opaque. Every square knows its answer, so clues always agree with the
solution, a clue can never be edited, and a square holds either one inked digit or
pencil notes, never both. Undo history belongs to the puzzle, so a new puzzle never
inherits it. Whether a puzzle is solved is computed from its squares, never stored.

Edits that break a rule, such as writing on a clue, return the puzzle unchanged.

-}

import Array exposing (Array)
import Bitwise
import Json.Decode as D
import Json.Encode as E



-- DIGITS


type Digit
    = One
    | Two
    | Three
    | Four
    | Five
    | Six
    | Seven
    | Eight
    | Nine


digits : List Digit
digits =
    [ One, Two, Three, Four, Five, Six, Seven, Eight, Nine ]


digitToInt : Digit -> Int
digitToInt digit =
    case digit of
        One -> 1
        Two -> 2
        Three -> 3
        Four -> 4
        Five -> 5
        Six -> 6
        Seven -> 7
        Eight -> 8
        Nine -> 9


digitToString : Digit -> String
digitToString =
    digitToInt >> String.fromInt


digitFromInt : Int -> Maybe Digit
digitFromInt n =
    if n >= 1 then
        List.head (List.drop (n - 1) digits)

    else
        Nothing


{-| Wraps any integer onto a digit: 0 is `One`, 8 is `Nine`, 9 is `One` again.
-}
wrapDigit : Int -> Digit
wrapDigit n =
    case modBy 9 n of
        0 -> One
        1 -> Two
        2 -> Three
        3 -> Four
        4 -> Five
        5 -> Six
        6 -> Seven
        7 -> Eight
        _ -> Nine



-- POSITIONS


{-| One of the 81 squares.
-}
type Position
    = Position Int


type Direction
    = Up
    | Down
    | Left
    | Right


{-| Every square, as nine rows of nine.
-}
rows : List (List Position)
rows =
    List.range 0 8 |> List.map (\r -> List.range 0 8 |> List.map (\c -> Position (r * 9 + c)))


{-| Zero-based.
-}
row : Position -> Int
row (Position i) =
    i // 9


{-| Zero-based.
-}
column : Position -> Int
column (Position i) =
    modBy 9 i


{-| Two different squares that share a row, column, or box.
-}
isPeer : Position -> Position -> Bool
isPeer (Position a) (Position b) =
    peerIndex a b


peerIndex : Int -> Int -> Bool
peerIndex a b =
    a /= b && (a // 9 == b // 9 || modBy 9 a == modBy 9 b || (a // 27 == b // 27 && modBy 9 a // 3 == modBy 9 b // 3))


peerTable : Array (List Int)
peerTable =
    Array.initialize 81 (\i -> List.filter (peerIndex i) (List.range 0 80))


peersOf : Int -> List Int
peersOf i =
    Array.get i peerTable |> Maybe.withDefault []


{-| Moves one square, wrapping around the edges.
-}
move : Direction -> Position -> Position
move direction (Position i) =
    let
        ( dr, dc ) =
            case direction of
                Up -> ( -1, 0 )
                Down -> ( 1, 0 )
                Left -> ( 0, -1 )
                Right -> ( 0, 1 )
    in
    Position (modBy 9 (i // 9 + dr) * 9 + modBy 9 (modBy 9 i + dc))



-- PUZZLES


type Puzzle
    = Puzzle { cells : Array Cell, past : List (Array Cell), difficulty : Difficulty }


type Cell
    = Given Digit
    | Open Digit Entry


{-| Notes are kept sorted and free of duplicates.
-}
type Entry
    = Ink Digit
    | Pencil (List Digit)


type Difficulty
    = Easy
    | Medium
    | Hard


difficulty : Puzzle -> Difficulty
difficulty (Puzzle p) =
    p.difficulty


cellAt : Int -> Array Cell -> Cell
cellAt i cells =
    -- Every Puzzle has 81 cells and every Position is below 81.
    Array.get i cells |> Maybe.withDefault unreachableCell


{-| Built once, since `Maybe.withDefault` evaluates its fallback on every call.
-}
unreachableCell : Cell
unreachableCell =
    Open One (Pencil [])


shown : Cell -> Maybe Digit
shown cell =
    case cell of
        Given d -> Just d
        Open _ (Ink d) -> Just d
        Open _ (Pencil _) -> Nothing



-- READING


{-| What a square shows. `Pencilled []` is a blank square.
-}
type Square
    = Clue Digit
    | Inked Digit
    | Pencilled (List Digit)


square : Position -> Puzzle -> Square
square (Position i) (Puzzle p) =
    case cellAt i p.cells of
        Given d -> Clue d
        Open _ (Ink d) -> Inked d
        Open _ (Pencil notes) -> Pencilled notes


{-| Digits that can go in a square: none for a clue, otherwise every digit that no clue
in the same row, column, or box already uses.
-}
allowed : Position -> Puzzle -> List Digit
allowed (Position i) (Puzzle p) =
    case cellAt i p.cells of
        Given _ ->
            []

        Open _ _ ->
            let
                clues =
                    List.foldl
                        (\j mask ->
                            case cellAt j p.cells of
                                Given d -> Bitwise.or (bit (digitToInt d)) mask
                                Open _ _ -> mask
                        )
                        0
                        (peersOf i)
            in
            List.filter (\d -> Bitwise.and (bit (digitToInt d)) clues == 0) digits


{-| The square's digit repeats in its row, column, or box.
-}
conflicts : Position -> Puzzle -> Bool
conflicts (Position i) (Puzzle p) =
    case shown (cellAt i p.cells) of
        Just d -> List.any (\j -> shown (cellAt j p.cells) == Just d) (peersOf i)
        Nothing -> False


isSolved : Puzzle -> Bool
isSolved (Puzzle p) =
    Array.foldl
        (\cell solved ->
            solved
                && (case cell of
                        Given _ -> True
                        Open answer (Ink d) -> d == answer
                        Open _ (Pencil _) -> False
                   )
        )
        True
        p.cells


{-| The first square that is not a clue.
-}
firstOpen : Puzzle -> Position
firstOpen (Puzzle p) =
    let
        from i =
            case cellAt i p.cells of
                Given _ ->
                    if i < 80 then from (i + 1) else Position 0

                Open _ _ ->
                    Position i
    in
    from 0



-- EDITING


{-| Inks a digit, removing it from the notes of every peer.
-}
write : Position -> Digit -> Puzzle -> Puzzle
write ((Position i) as position) digit ((Puzzle p) as puzzle) =
    if List.member digit (allowed position puzzle) then
        p.cells
            |> setEntry i (Ink digit)
            |> (\cells -> List.foldl (\j -> mapNotes j (List.filter ((/=) digit))) cells (peersOf i))
            |> commit puzzle

    else
        puzzle


{-| Adds or removes a pencil note. Notes replace an inked digit.
-}
toggleNote : Position -> Digit -> Puzzle -> Puzzle
toggleNote ((Position i) as position) digit ((Puzzle p) as puzzle) =
    if List.member digit (allowed position puzzle) then
        let
            notes =
                case cellAt i p.cells of
                    Open _ (Pencil existing) -> existing
                    _ -> []

            toggled =
                if List.member digit notes then
                    List.filter ((/=) digit) notes

                else
                    List.sortBy digitToInt (digit :: notes)
        in
        commit puzzle (setEntry i (Pencil toggled) p.cells)

    else
        puzzle


{-| Clears an inked digit or notes.
-}
erase : Position -> Puzzle -> Puzzle
erase (Position i) ((Puzzle p) as puzzle) =
    commit puzzle (setEntry i (Pencil []) p.cells)


undo : Puzzle -> Puzzle
undo ((Puzzle p) as puzzle) =
    case p.past of
        previous :: rest -> Puzzle { p | cells = previous, past = rest }
        [] -> puzzle


canUndo : Puzzle -> Bool
canUndo (Puzzle p) =
    not (List.isEmpty p.past)


setEntry : Int -> Entry -> Array Cell -> Array Cell
setEntry i entry cells =
    case cellAt i cells of
        Open answer _ -> Array.set i (Open answer entry) cells
        Given _ -> cells


mapNotes : Int -> (List Digit -> List Digit) -> Array Cell -> Array Cell
mapNotes i f cells =
    case cellAt i cells of
        Open answer (Pencil notes) -> Array.set i (Open answer (Pencil (f notes))) cells
        _ -> cells


{-| Records an edit as one undo step, unless it changed nothing.
-}
commit : Puzzle -> Array Cell -> Puzzle
commit ((Puzzle p) as puzzle) cells =
    if cells == p.cells then
        puzzle

    else
        Puzzle { p | cells = cells, past = List.take 150 (p.cells :: p.past) }



-- GENERATING


{-| A puzzle with exactly one solution. Starting from a seeded valid grid, clues are
removed in a seeded order, each only if the puzzle still has a single solution.
-}
generate : Int -> Difficulty -> Puzzle
generate seed level =
    let
        k =
            abs seed

        target =
            case level of
                Easy -> 42
                Medium -> 34
                Hard -> 27

        -- Shuffling rows within bands, columns within stacks, and bands, transposing,
        -- and relabelling digits all keep the grid valid.
        answer i =
            let
                ( r0, c0 ) =
                    if modBy 2 (k // 243) == 1 then ( modBy 9 i, i // 9 ) else ( i // 9, modBy 9 i )

                r =
                    modBy 3 (r0 // 3 + modBy 3 (k // 9)) * 3 + modBy 3 (r0 + modBy 3 k)

                c =
                    (c0 // 3) * 3 + modBy 3 (c0 + modBy 3 (k // 3))
            in
            modBy 9 (3 * modBy 3 r + r // 3 + c + k // 27) + 1

        solution =
            Array.initialize 81 answer

        order =
            List.range 0 80 |> List.sortBy (\i -> modBy 104729 ((i + 1) * (modBy 997 k + 31) * 7919))

        removeClue i ( board, clues ) =
            if clues <= target then
                ( board, clues )

            else
                let
                    attempt =
                        Array.set i 0 board
                in
                if countSolutions 2 attempt == 1 then ( attempt, clues - 1 ) else ( board, clues )

        ( givens, _ ) =
            List.foldl removeClue ( solution, 81 ) order
    in
    Puzzle
        { cells =
            Array.indexedMap
                (\i g ->
                    if g == 0 then
                        Open (wrapDigit (answer i - 1)) (Pencil [])

                    else
                        Given (wrapDigit (answer i - 1))
                )
                givens
        , past = []
        , difficulty = level
        }


{-| Counts the solutions of a consistent board of 0–9 values, stopping at `limit`.
-}
countSolutions : Int -> Array Int -> Int
countSolutions limit board =
    search limit (Array.foldl (\n ( i, acc ) -> ( i + 1, if n == 0 then acc else place i n acc )) ( 0, { values = board, used = Array.repeat 27 0 } ) board |> Tuple.second)


{-| A board being searched: each square's value, 0 when empty, and for each of the 27
rows, columns, and boxes a bitmask of the digits it holds, bit `n - 1` for digit `n`.
A square's candidates are then a single bitwise operation.
-}
type alias Search =
    { values : Array Int, used : Array Int }


type Choice
    = Complete
    | DeadEnd
    | Branch Int Int


{-| The row, column, and box of a square, as indexes into `used`.
-}
unitsOf : Int -> ( Int, Int, Int )
unitsOf i =
    ( i // 9, 9 + modBy 9 i, 18 + (i // 27) * 3 + modBy 9 i // 3 )


bit : Int -> Int
bit n =
    Bitwise.shiftLeftBy (n - 1) 1


intAt : Int -> Array Int -> Int
intAt i masks =
    Array.get i masks |> Maybe.withDefault 0


place : Int -> Int -> Search -> Search
place i n s =
    let
        ( r, c, b ) =
            unitsOf i

        mark unit used =
            Array.set unit (Bitwise.or (bit n) (intAt unit used)) used
    in
    { values = Array.set i n s.values, used = s.used |> mark r |> mark c |> mark b }


{-| Digits no unit of the square holds yet, as a bitmask.
-}
candidates : Int -> Search -> Int
candidates i s =
    let
        ( r, c, b ) =
            unitsOf i
    in
    Bitwise.and 511 (Bitwise.complement (Bitwise.or (intAt r s.used) (Bitwise.or (intAt c s.used) (intAt b s.used))))


popCount : Int -> Int
popCount mask =
    if mask == 0 then 0 else 1 + popCount (Bitwise.and mask (mask - 1))


search : Int -> Search -> Int
search limit s =
    case mostConstrained s 0 Nothing of
        Complete ->
            1

        DeadEnd ->
            0

        Branch i mask ->
            tryDigits limit i mask 1 0 s


{-| The empty square with the fewest candidates. A square with none ends the search
early, and one with a single candidate cannot be beaten.
-}
mostConstrained : Search -> Int -> Maybe ( Int, Int, Int ) -> Choice
mostConstrained s i best =
    if i > 80 then
        case best of
            Just ( j, mask, _ ) -> Branch j mask
            Nothing -> Complete

    else if intAt i s.values /= 0 then
        mostConstrained s (i + 1) best

    else
        let
            mask =
                candidates i s

            count =
                popCount mask
        in
        if count == 0 then
            DeadEnd

        else if count == 1 then
            Branch i mask

        else
            case best of
                Just ( _, _, fewest ) ->
                    if fewest <= count then
                        mostConstrained s (i + 1) best

                    else
                        mostConstrained s (i + 1) (Just ( i, mask, count ))

                Nothing ->
                    mostConstrained s (i + 1) (Just ( i, mask, count ))


tryDigits : Int -> Int -> Int -> Int -> Int -> Search -> Int
tryDigits limit i mask n total s =
    if n > 9 || total >= limit then
        total

    else if Bitwise.and mask (bit n) == 0 then
        tryDigits limit i mask (n + 1) total s

    else
        tryDigits limit i mask (n + 1) (total + search (limit - total) (place i n s)) s



-- SAVING


difficultyName : Difficulty -> String
difficultyName level =
    case level of
        Easy -> "Easy"
        Medium -> "Medium"
        Hard -> "Hard"


{-| Four parallel 81-entry arrays, where 0 means none, plus the difficulty. Undo
history is not saved.
-}
encode : Puzzle -> String
encode (Puzzle p) =
    let
        int =
            Maybe.map digitToInt >> Maybe.withDefault 0 >> E.int

        field name f =
            ( name, E.array f p.cells )
    in
    E.object
        [ ( "version", E.int 1 )
        , field "givens"
            (\c ->
                case c of
                    Given d -> int (Just d)
                    Open _ _ -> int Nothing
            )
        , field "solution" (answerOf >> Just >> int)
        , field "board" (shown >> int)
        , field "notes"
            (\c ->
                case c of
                    Open _ (Pencil notes) -> E.list (Just >> int) notes
                    _ -> E.list int []
            )
        , ( "difficulty", E.string (difficultyName p.difficulty) )
        ]
        |> E.encode 0


{-| Restores a saved puzzle, rejecting anything that breaks the rules above.
-}
decode : String -> Maybe Puzzle
decode raw =
    let
        level =
            D.string
                |> D.andThen
                    (\name ->
                        case List.filter (\l -> difficultyName l == name) [ Easy, Medium, Hard ] of
                            l :: _ -> D.succeed l
                            [] -> D.fail "Unknown difficulty"
                    )

        puzzle =
            D.map5 fromSave
                (D.field "givens" (D.list D.int))
                (D.field "solution" (D.list D.int))
                (D.field "board" (D.list D.int))
                (D.field "notes" (D.list (D.list D.int)))
                (D.field "difficulty" level)
                |> D.andThen (Maybe.map D.succeed >> Maybe.withDefault (D.fail "Not a valid puzzle"))
    in
    D.field "version" D.int
        |> D.andThen (\v -> if v == 1 then puzzle else D.fail "Unknown version")
        |> (\decoder -> D.decodeString decoder raw)
        |> Result.toMaybe


fromSave : List Int -> List Int -> List Int -> List (List Int) -> Difficulty -> Maybe Puzzle
fromSave givens solution board notes level =
    let
        sizes =
            List.map List.length [ givens, solution, board ] ++ [ List.length notes ]

        cell given answer value marks =
            digitFromInt answer
                |> Maybe.andThen
                    (\a ->
                        if given /= 0 then
                            if given == answer && value == given then Just (Given a) else Nothing

                        else if value /= 0 then
                            digitFromInt value |> Maybe.map (Ink >> Open a)

                        else
                            List.map digitFromInt marks
                                |> combine
                                |> Maybe.map (List.sortBy digitToInt >> dedupe >> Pencil >> Open a)
                    )

        validSolution cells =
            List.range 0 80 |> List.all (\i -> List.all (\j -> answerOf (cellAt i cells) /= answerOf (cellAt j cells)) (peersOf i))
    in
    if List.all ((==) 81) sizes then
        List.map4 cell givens solution board notes
            |> combine
            |> Maybe.map Array.fromList
            |> Maybe.andThen (\cells -> if validSolution cells then Just (Puzzle { cells = cells, past = [], difficulty = level }) else Nothing)

    else
        Nothing


answerOf : Cell -> Digit
answerOf cell =
    case cell of
        Given d -> d
        Open a _ -> a


combine : List (Maybe a) -> Maybe (List a)
combine =
    List.foldr (Maybe.map2 (::)) (Just [])


dedupe : List a -> List a
dedupe =
    List.foldr (\x acc -> if List.head acc == Just x then acc else x :: acc) []
