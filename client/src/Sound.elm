module Sound exposing
    ( Tone
    , Voice
    , countdown
    , forAction
    , forFx
    , go
    , korobeiniki
    , scaled
    )

{-| Every sound in the game, as data. The browser side only knows how to play a
`Tone` and how to loop a `Voice`.
-}

import Protocol exposing (Action(..), ClearStyle(..), Fx(..))


type alias Tone =
    { frequency : Float
    , glideTo : Maybe Float
    , wave : String
    , volume : Float

    -- In seconds
    , delay : Float
    , duration : Float
    }


{-| One instrument's part. Notes are pairs of a frequency (0 for a rest) and a
length in beats; `gate` is the fraction of that length that actually sounds.
-}
type alias Voice =
    { wave : String
    , volume : Float
    , gate : Float
    , notes : List ( Float, Float )
    }


tone : String -> Float -> Float -> Float -> Tone
tone wave volume duration frequency =
    { frequency = frequency, glideTo = Nothing, wave = wave, volume = volume, delay = 0, duration = duration }


glide : Float -> Tone -> Tone
glide target from =
    { from | glideTo = Just target }


{-| The same tone at several pitches, each a little later than the last.
-}
arpeggio : Float -> (Float -> Tone) -> List Float -> List Tone
arpeggio gap instrument =
    List.indexedMap
        (\index frequency ->
            let
                note =
                    instrument frequency
            in
            { note | delay = toFloat index * gap }
        )


scaled : Float -> List Tone -> List Tone
scaled factor =
    List.map (\t -> { t | volume = t.volume * factor })


forAction : Action -> List Tone
forAction action =
    case action of
        MoveLeft ->
            move

        MoveRight ->
            move

        SoftDrop ->
            [ tone "triangle" 0.08 0.025 170 ]

        HardDrop ->
            [ tone "sawtooth" 0.25 0.075 190 |> glide 75 ]

        Hold ->
            arpeggio 0.045 (tone "square" 0.18 0.05) [ 330, 495 ]

        _ ->
            [ tone "triangle" 0.18 0.055 440 |> glide 580 ]


move : List Tone
move =
    [ tone "square" 0.14 0.035 260 |> glide 290 ]


forFx : Fx -> List Tone
forFx fx =
    case fx of
        Cleared clear ->
            case clear.style of
                Spin ->
                    arpeggio 0.04 (tone "sawtooth" 0.22 0.09) [ 587.33, 739.99, 880, 1174.66 ]

                Perfect ->
                    arpeggio 0.06 (tone "square" 0.28 0.14) [ 523.25, 659.25, 783.99, 1046.5, 1318.5 ]

                _ ->
                    chordFor clear.lines
                        |> List.map ((*) (min 1.6 (1 + toFloat clear.combo * 0.08)))
                        |> arpeggio 0.055 (tone "square" 0.24 0.11)

        HardDropped ->
            []

        GarbageLanded _ ->
            [ tone "sawtooth" 0.26 0.14 140 |> glide 58 ]

        LevelUp _ ->
            arpeggio 0.05 (tone "triangle" 0.22 0.08) [ 440, 554.37, 659.25, 880 ]

        KnockedOut _ ->
            arpeggio 0.1 (tone "sawtooth" 0.25 0.16) [ 392, 349.23, 311.13, 261.63 ]

        Victory _ ->
            arpeggio 0.09 (tone "square" 0.26 0.14) [ 523.25, 659.25, 783.99, 1046.5, 783.99, 1046.5 ]


chordFor : Int -> List Float
chordFor lines =
    case lines of
        1 ->
            [ 392, 523.25 ]

        2 ->
            [ 440, 659.25 ]

        3 ->
            [ 493.88, 659.25, 880 ]

        _ ->
            [ 523.25, 659.25, 783.99, 1046.5 ]


countdown : List Tone
countdown =
    [ tone "square" 0.24 0.1 440 ]


go : List Tone
go =
    [ tone "square" 0.24 0.22 880 ]



-- MUSIC


{-| The tune everybody knows, for two voices.
-}
korobeiniki : List Voice
korobeiniki =
    [ { wave = "square", volume = 0.12, gate = 0.86, notes = lead }
    , { wave = "triangle", volume = 0.16, gate = 0.78, notes = bass }
    ]


lead : List ( Float, Float )
lead =
    let
        ( a4, b4, c5 ) =
            ( 440, 493.88, 523.25 )

        ( d5, e5, f5 ) =
            ( 587.33, 659.25, 698.46 )

        ( g5, a5, rest ) =
            ( 783.99, 880, 0 )
    in
    [ ( e5, 1 ), ( b4, 0.5 ), ( c5, 0.5 ), ( d5, 1 ), ( c5, 0.5 ), ( b4, 0.5 ) ]
        ++ [ ( a4, 1 ), ( a4, 0.5 ), ( c5, 0.5 ), ( e5, 1 ), ( d5, 0.5 ), ( c5, 0.5 ) ]
        ++ [ ( b4, 1.5 ), ( c5, 0.5 ), ( d5, 1 ), ( e5, 1 ) ]
        ++ [ ( c5, 1 ), ( a4, 1 ), ( a4, 2 ) ]
        ++ [ ( rest, 0.5 ), ( d5, 1 ), ( f5, 0.5 ), ( a5, 1 ), ( g5, 0.5 ), ( f5, 0.5 ) ]
        ++ [ ( e5, 1.5 ), ( c5, 0.5 ), ( e5, 1 ), ( d5, 0.5 ), ( c5, 0.5 ) ]
        ++ [ ( b4, 1 ), ( b4, 0.5 ), ( c5, 0.5 ), ( d5, 1 ), ( e5, 1 ) ]
        ++ [ ( c5, 1 ), ( a4, 1 ), ( a4, 2 ) ]


bass : List ( Float, Float )
bass =
    let
        -- Alternate a root and its octave, twice.
        half root =
            [ ( root, 0.5 ), ( root * 2, 0.5 ), ( root, 0.5 ), ( root * 2, 0.5 ) ]

        ( a2, c3 ) =
            ( 110, 130.81 )

        ( d3, e3 ) =
            ( 146.83, 164.81 )
    in
    List.concatMap half [ e3, e3, a2, a2, e3, a2, d3 ]
        ++ List.take 2 (half c3)
        ++ List.take 2 (half a2)
        ++ List.concatMap half [ e3, a2, e3, a2 ]
