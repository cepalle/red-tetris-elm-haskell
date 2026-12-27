module View.Board exposing
    ( colored
    , empty
    , grid
    , preview
    , silhouette
    )

{-| Drawing boards. A board is a list of strings, one per row and one character
per square. Rows are drawn lazily, and strings are compared by value, so only
the rows that really changed are ever diffed.
-}

import Html exposing (Html, div)
import Html.Attributes exposing (attribute, class)
import Html.Lazy exposing (lazy)
import Protocol exposing (Game)


{-| A board with these rows, in squares of so many pixels.
-}
grid : Int -> List String -> Html msg
grid squareSize rows =
    div
        [ class "grid"

        -- Html.Attributes.style can't set custom properties
        , attribute "style" ("--square: " ++ String.fromInt squareSize ++ "px")
        ]
        (List.map (lazy row) rows)


row : String -> Html msg
row squares =
    div [ class "row" ] (List.map square (String.toList squares))


{-| Capitals are blocks, small letters are ghosts, a dot is an empty square and
a space is no square at all.
-}
square : Char -> Html msg
square kind =
    Html.i
        [ class
            (if kind == ' ' then
                ""

             else if kind == '.' then
                "square"

             else if Char.isLower kind then
                "ghost ghost-" ++ String.fromChar kind

             else
                "block block-" ++ String.fromChar kind
            )
        ]
        []


empty : Int -> List String
empty rows =
    List.repeat rows ".........."


{-| The board in colour, with the falling piece and optionally its ghost.
-}
colored : { ghost : Bool } -> Game -> List String
colored config game =
    case game.piece of
        Just piece ->
            game.board
                |> (if config.ghost then
                        overlay (Char.toLower piece) game.ghost

                    else
                        identity
                   )
                |> overlay piece game.cells

        Nothing ->
            game.board


overlay : Char -> List ( Int, Int ) -> List String -> List String
overlay mark squares =
    List.indexedMap
        (\y line ->
            case List.filter (\( _, squareY ) -> squareY == y) squares of
                [] ->
                    line

                here ->
                    String.toList line
                        |> List.indexedMap
                            (\x current ->
                                if List.member ( x, y ) here then
                                    mark

                                else
                                    current
                            )
                        |> String.fromList
        )


{-| What opponents get to see: only how high each column is.
-}
silhouette : Game -> List String
silhouette game =
    let
        rows =
            List.length game.board
    in
    List.range 1 rows
        |> List.map
            (\y ->
                game.spectrum
                    |> List.map
                        (\height ->
                            if height > rows - y then
                                'R'

                            else
                                '.'
                        )
                    |> String.fromList
            )


{-| A single piece, as shown in the hold box and the queue.
-}
preview : Int -> Maybe Char -> Html msg
preview squareSize piece =
    case Maybe.map shape piece of
        Just rows ->
            grid squareSize rows

        Nothing ->
            div [ class "no-piece" ] [ Html.text "—" ]


shape : Char -> List String
shape piece =
    case piece of
        'I' ->
            [ "IIII" ]

        'J' ->
            [ "J  ", "JJJ" ]

        'L' ->
            [ "  L", "LLL" ]

        'O' ->
            [ "OO", "OO" ]

        'S' ->
            [ " SS", "SS " ]

        'T' ->
            [ " T ", "TTT" ]

        _ ->
            [ "ZZ ", " ZZ" ]
