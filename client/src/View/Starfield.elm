module View.Starfield exposing (view)

{-| The night sky: three layers of stars drifting at different speeds, and the
odd shooting star. It is drawn once; CSS animations do the rest.
-}

import Html exposing (Html, div, i)
import Html.Attributes exposing (class, style)
import Random exposing (Generator)


type alias Star =
    { x : Float
    , y : Float
    , tint : String
    , alpha : Float
    }


view : Html msg
view =
    div [ class "sky" ]
        [ layer "far" 1
        , layer "middle" 2
        , layer "near" 3
        , i [ class "shooting-star" ] []
        , i [ class "shooting-star late" ] []
        ]


{-| Stars twinkle in groups, so that a few animations serve them all.
-}
layer : String -> Int -> Html msg
layer name seed =
    let
        groups =
            Random.step (Random.list 3 (Random.list 14 star)) (Random.initialSeed seed)
                |> Tuple.first
    in
    div [ class ("stars " ++ name) ]
        (List.map (\stars -> div [ class "twinkling" ] (List.concatMap twice stars)) groups)


{-| Each layer is two screens tall with the same stars on both halves, which
makes its movement loop seamlessly.
-}
twice : Star -> List (Html msg)
twice s =
    let
        at y =
            i
                [ style "left" (String.fromFloat s.x ++ "%")
                , style "top" (String.fromFloat y ++ "%")
                , style "background" s.tint
                , style "opacity" (String.fromFloat s.alpha)
                ]
                []
    in
    [ at (s.y / 2), at (50 + s.y / 2) ]


star : Generator Star
star =
    Random.map4 Star
        (Random.float 0 100)
        (Random.float 0 100)
        (Random.uniform "#f8fafc" [ "#bae6fd", "#fde68a", "#fca5a5", "#c4b5fd" ])
        (Random.float 0.35 0.95)
