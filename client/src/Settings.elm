module Settings exposing
    ( OpponentView(..)
    , Settings
    , actionFor
    , bind
    , codeFor
    , codes
    , decoder
    , default
    , encode
    )

{-| Personal preferences, kept in the browser.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode
import Protocol exposing (Action(..))


type alias Settings =
    { delayedShift : Int
    , repeatRate : Int
    , softDropRate : Int
    , ghost : Bool
    , opponents : OpponentView
    , scanlines : Bool
    , shake : Bool
    , music : Bool
    , sound : Bool
    , musicVolume : Float
    , soundVolume : Float
    , keys : List ( Action, String )
    }


type OpponentView
    = Spectrum
    | Boards


default : Settings
default =
    { delayedShift = 145
    , repeatRate = 32
    , softDropRate = 30
    , ghost = True
    , opponents = Spectrum
    , scanlines = False
    , shake = True
    , music = True
    , sound = True
    , musicVolume = 0.35
    , soundVolume = 0.65
    , keys =
        [ ( MoveLeft, "ArrowLeft" )
        , ( MoveRight, "ArrowRight" )
        , ( SoftDrop, "ArrowDown" )
        , ( HardDrop, "Space" )
        , ( RotateClockwise, "ArrowUp" )
        , ( RotateCounterClockwise, "KeyZ" )
        , ( RotateHalf, "KeyA" )
        , ( Hold, "KeyC" )
        ]
    }


{-| Alternatives that always work, unless bound to something else.
-}
extraKeys : List ( Action, String )
extraKeys =
    [ ( RotateClockwise, "KeyX" )
    , ( Hold, "KeyS" )
    , ( Hold, "ShiftLeft" )
    ]


actionFor : Settings -> String -> Maybe Action
actionFor settings code =
    (settings.keys ++ extraKeys)
        |> List.filter (\( _, bound ) -> bound == code)
        |> List.head
        |> Maybe.map Tuple.first


{-| Every key that does something in the game.
-}
codes : Settings -> List String
codes settings =
    List.map Tuple.second (settings.keys ++ extraKeys)


codeFor : Action -> Settings -> String
codeFor action settings =
    settings.keys
        |> List.filter (\( bound, _ ) -> bound == action)
        |> List.head
        |> Maybe.map Tuple.second
        |> Maybe.withDefault ""


{-| Bind a key to an action. If another action had that key, the two swap, so
that nothing is ever left without a key.
-}
bind : Action -> String -> Settings -> Settings
bind action code settings =
    let
        previous =
            codeFor action settings

        rebind ( candidate, bound ) =
            if candidate == action then
                ( candidate, code )

            else if bound == code then
                ( candidate, previous )

            else
                ( candidate, bound )
    in
    { settings | keys = List.map rebind settings.keys }



-- STORAGE


encode : Settings -> Encode.Value
encode settings =
    Encode.object
        ([ ( "delayedShift", Encode.int settings.delayedShift )
         , ( "repeatRate", Encode.int settings.repeatRate )
         , ( "softDropRate", Encode.int settings.softDropRate )
         , ( "ghost", Encode.bool settings.ghost )
         , ( "boards", Encode.bool (settings.opponents == Boards) )
         , ( "scanlines", Encode.bool settings.scanlines )
         , ( "shake", Encode.bool settings.shake )
         , ( "music", Encode.bool settings.music )
         , ( "sound", Encode.bool settings.sound )
         , ( "musicVolume", Encode.float settings.musicVolume )
         , ( "soundVolume", Encode.float settings.soundVolume )
         ]
            ++ List.map (\( action, code ) -> ( keyField action, Encode.string code )) settings.keys
        )


{-| Never fails: anything missing or unreadable gets its default.
-}
decoder : Decoder Settings
decoder =
    let
        with name valueDecoder fallback =
            Decode.map2 (|>)
                (Decode.oneOf [ Decode.field name valueDecoder, Decode.succeed fallback ])

        key ( action, fallback ) =
            Decode.oneOf [ Decode.field (keyField action) Decode.string, Decode.succeed fallback ]
                |> Decode.map (Tuple.pair action)
    in
    Decode.succeed Settings
        |> with "delayedShift" Decode.int default.delayedShift
        |> with "repeatRate" Decode.int default.repeatRate
        |> with "softDropRate" Decode.int default.softDropRate
        |> with "ghost" Decode.bool default.ghost
        |> with "boards" (Decode.map viewFromBool Decode.bool) default.opponents
        |> with "scanlines" Decode.bool default.scanlines
        |> with "shake" Decode.bool default.shake
        |> with "music" Decode.bool default.music
        |> with "sound" Decode.bool default.sound
        |> with "musicVolume" Decode.float default.musicVolume
        |> with "soundVolume" Decode.float default.soundVolume
        |> Decode.map2 (|>) (combine (List.map key default.keys))


viewFromBool : Bool -> OpponentView
viewFromBool boards =
    if boards then
        Boards

    else
        Spectrum


combine : List (Decoder a) -> Decoder (List a)
combine =
    List.foldr (Decode.map2 (::)) (Decode.succeed [])


keyField : Action -> String
keyField action =
    case action of
        MoveLeft ->
            "keyLeft"

        MoveRight ->
            "keyRight"

        SoftDrop ->
            "keySoftDrop"

        HardDrop ->
            "keyHardDrop"

        RotateClockwise ->
            "keyClockwise"

        RotateCounterClockwise ->
            "keyCounterClockwise"

        RotateHalf ->
            "keyHalfTurn"

        Hold ->
            "keyHold"
