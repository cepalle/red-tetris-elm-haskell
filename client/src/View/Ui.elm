module View.Ui exposing
    ( Look(..)
    , badge
    , button
    , checkbox
    , choice
    , duration
    , grouped
    , problem
    , slider
    , smallButton
    )

{-| The arcade look: small building blocks shared by every screen.
-}

import Html exposing (Attribute, Html, div, input, label, option, select, span, text)
import Html.Attributes exposing (checked, class, disabled, selected, step, type_, value)
import Html.Events exposing (onCheck, onClick, onInput)


type Look
    = Neutral
    | Red
    | Cyan
    | Green


button : List (Attribute msg) -> Look -> msg -> String -> Html msg
button attributes look msg caption =
    Html.button ([ type_ "button", class ("button " ++ lookClass look), onClick msg ] ++ attributes) [ text caption ]


smallButton : Look -> msg -> String -> Html msg
smallButton =
    button [ class "small" ]


lookClass : Look -> String
lookClass look =
    case look of
        Neutral ->
            ""

        Red ->
            "red"

        Cyan ->
            "cyan"

        Green ->
            "green"


badge : String -> String -> Html msg
badge kind caption =
    span [ class ("badge " ++ kind) ] [ text caption ]


checkbox : { on : Bool, enabled : Bool, toggle : Bool -> msg } -> String -> Html msg
checkbox config caption =
    label [ class "checkbox" ]
        [ input
            [ type_ "checkbox"
            , checked config.on
            , disabled (not config.enabled)
            , onCheck config.toggle
            ]
            []
        , text caption
        ]


{-| A drop-down list for picking one of a few values.
-}
choice : { value : a, options : List ( a, String ), enabled : Bool, pick : a -> msg } -> Html msg
choice config =
    let
        pick text =
            config.options
                |> List.filter (\( _, caption ) -> caption == text)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault config.value
                |> config.pick
    in
    select [ class "field", disabled (not config.enabled), onInput pick ]
        (List.map
            (\( candidate, caption ) ->
                option [ value caption, selected (candidate == config.value) ] [ text caption ]
            )
            config.options
        )


slider : { value : Float, min : Float, max : Float, step : Float, enabled : Bool, slide : Float -> msg } -> Html msg
slider config =
    input
        [ type_ "range"
        , Html.Attributes.min (String.fromFloat config.min)
        , Html.Attributes.max (String.fromFloat config.max)
        , step (String.fromFloat config.step)
        , value (String.fromFloat config.value)
        , disabled (not config.enabled)
        , onInput (String.toFloat >> Maybe.withDefault config.value >> config.slide)
        ]
        []


{-| The current error message, if any.
-}
problem : { dismiss : msg } -> Maybe String -> Html msg
problem config message =
    case message of
        Just reason ->
            div [ class "problem panel" ]
                [ span [] [ text ("⚠ " ++ reason) ]
                , smallButton Neutral config.dismiss "OK"
                ]

        Nothing ->
            text ""


{-| Milliseconds as mm:ss.t
-}
duration : Int -> String
duration milliseconds =
    let
        tenths =
            max 0 milliseconds // 100

        pad =
            String.fromInt >> String.padLeft 2 '0'
    in
    pad (tenths // 600) ++ ":" ++ pad (modBy 60 (tenths // 10)) ++ "." ++ String.fromInt (modBy 10 tenths)


{-| A number with its thousands separated.
-}
grouped : Int -> String
grouped number =
    if number < 1000 then
        String.fromInt number

    else
        grouped (number // 1000) ++ "," ++ String.padLeft 3 '0' (String.fromInt (modBy 1000 number))
