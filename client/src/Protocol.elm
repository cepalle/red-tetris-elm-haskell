module Protocol exposing
    ( Action(..)
    , ChatLine
    , ClearStyle(..)
    , Difficulty(..)
    , Fx(..)
    , Game
    , GarbageMode(..)
    , Mode(..)
    , Options
    , OptionsPatch(..)
    , Phase(..)
    , Player
    , Request(..)
    , Room
    , ServerMessage(..)
    , Status(..)
    , Summary
    , Targeting(..)
    , difficultyName
    , encodeRequest
    , modeName
    , parseName
    , serverMessage
    )

{-| The JSON messages exchanged with the server.
-}

import Json.Decode as Decode exposing (Decoder)
import Json.Encode as Encode



-- FROM THE SERVER


type ServerMessage
    = Welcome String
    | Rooms (List Summary)
    | Joined { room : String, chat : List ChatLine }
    | State Room
    | ChatSaid ChatLine
    | BackToLobby (Maybe String)
    | Failure { code : String, message : String }


type alias Summary =
    { name : String
    , phase : String
    , mode : Mode
    , humans : Int
    , players : List String
    }


type alias ChatLine =
    { id : Int
    , sender : Maybe String
    , text : String
    }


type alias Room =
    { name : String
    , phase : Phase
    , elapsed : Int
    , rows : Int
    , options : Options
    , players : List Player
    }


type Phase
    = Lobby
    | Countdown Int
    | Playing
    | Finished (Maybe String)


type alias Options =
    { mode : Mode
    , startLevel : Int
    , garbage : GarbageMode
    , targeting : Targeting
    , groundResizer : Bool
    }


type Mode
    = Battle
    | Marathon
    | Sprint


type GarbageMode
    = Holes
    | Indestructible
    | NoGarbage


type Targeting
    = Everyone
    | Random
    | Leader


type Difficulty
    = Easy
    | Medium
    | Hard
    | Master


type alias Player =
    { id : String
    , name : String
    , host : Bool
    , bot : Maybe Difficulty
    , status : Status
    , wins : Int
    , fxSerial : Int
    , fx : List Fx
    , game : Maybe Game
    }


type Status
    = Spectating
    | Ready
    | InPlay
    | Won
    | Lost


{-| Boards are rows of characters: a piece's letter, `G` for garbage, `X` for
steel, `.` for nothing.
-}
type alias Game =
    { board : List String
    , piece : Maybe Char
    , cells : List ( Int, Int )
    , ghost : List ( Int, Int )
    , hold : Maybe Char
    , canHold : Bool
    , next : String
    , incoming : List { lines : Int, delay : Int }
    , score : Int
    , level : Int
    , lines : Int
    , combo : Int
    , backToBack : Bool
    , piecesPerSecond : Float
    , attackPerMinute : Float
    , spectrum : List Int
    , finishedAt : Maybe Int
    }


type Fx
    = Cleared
        { label : String
        , style : ClearStyle
        , rows : List Int
        , lines : Int
        , combo : Int
        , backToBack : Bool
        , attack : Int
        }
    | HardDropped
    | GarbageLanded Int
    | LevelUp Int
    | KnockedOut String
    | Victory String


type ClearStyle
    = Plain
    | Tetris
    | Spin
    | Perfect


serverMessage : Decoder ServerMessage
serverMessage =
    tagged
        [ ( "welcome", Decode.map Welcome (Decode.field "id" Decode.string) )
        , ( "rooms", Decode.map Rooms (Decode.field "rooms" (Decode.list summary)) )
        , ( "joined"
          , Decode.map2 (\room chat -> Joined { room = room, chat = chat })
                (Decode.field "room" Decode.string)
                (Decode.field "chat" (Decode.list chatLine))
          )
        , ( "state", Decode.map State roomState )
        , ( "chat", Decode.map ChatSaid (Decode.field "line" chatLine) )
        , ( "left", Decode.map BackToLobby (Decode.field "reason" (Decode.nullable Decode.string)) )
        , ( "error"
          , Decode.map2 (\code message -> Failure { code = code, message = message })
                (Decode.field "code" Decode.string)
                (Decode.field "message" Decode.string)
          )
        ]


{-| Pick a decoder by the value of the "type" field.
-}
tagged : List ( String, Decoder a ) -> Decoder a
tagged decoders =
    Decode.field "type" (enum decoders)
        |> Decode.andThen identity


enum : List ( String, a ) -> Decoder a
enum values =
    Decode.string
        |> Decode.andThen
            (\text ->
                case List.filter (\( name, _ ) -> name == text) values of
                    ( _, value ) :: _ ->
                        Decode.succeed value

                    [] ->
                        Decode.fail ("Unexpected value: " ++ text)
            )


{-| Decode the next field of a record.
-}
with : String -> Decoder a -> Decoder (a -> b) -> Decoder b
with name decoder =
    andMap (Decode.field name decoder)


andMap : Decoder a -> Decoder (a -> b) -> Decoder b
andMap =
    Decode.map2 (|>)


summary : Decoder Summary
summary =
    Decode.succeed Summary
        |> with "name" Decode.string
        |> with "phase" Decode.string
        |> with "mode" (enum modes)
        |> with "humans" Decode.int
        |> with "players" (Decode.list Decode.string)


chatLine : Decoder ChatLine
chatLine =
    Decode.succeed ChatLine
        |> with "id" Decode.int
        |> with "sender" (Decode.nullable Decode.string)
        |> with "text" Decode.string


roomState : Decoder Room
roomState =
    Decode.succeed Room
        |> with "name" Decode.string
        |> andMap phase
        |> with "elapsed" Decode.int
        |> with "rows" Decode.int
        |> with "options" options
        |> with "players" (Decode.list player)


phase : Decoder Phase
phase =
    Decode.field "phase"
        (enum
            [ ( "lobby", Decode.succeed Lobby )
            , ( "countdown", Decode.map Countdown (Decode.field "countdown" Decode.int) )
            , ( "playing", Decode.succeed Playing )
            , ( "finished", Decode.map Finished (Decode.field "winner" (Decode.nullable Decode.string)) )
            ]
        )
        |> Decode.andThen identity


options : Decoder Options
options =
    Decode.succeed Options
        |> with "mode" (enum modes)
        |> with "startLevel" Decode.int
        |> with "garbage" (enum garbageModes)
        |> with "targeting" (enum targetings)
        |> with "groundResizer" Decode.bool


player : Decoder Player
player =
    Decode.succeed Player
        |> with "id" Decode.string
        |> with "name" Decode.string
        |> with "host" Decode.bool
        |> with "bot" (Decode.nullable (enum difficulties))
        |> with "status"
            (enum
                [ ( "spectator", Spectating )
                , ( "ready", Ready )
                , ( "playing", InPlay )
                , ( "won", Won )
                , ( "lost", Lost )
                ]
            )
        |> with "wins" Decode.int
        |> with "fx" (Decode.field "serial" Decode.int)
        |> with "fx" (Decode.field "events" (Decode.list fx))
        |> with "game" (Decode.nullable game)


game : Decoder Game
game =
    Decode.succeed Game
        |> with "board" (Decode.list Decode.string)
        |> with "piece" (Decode.nullable char)
        |> with "cells" (Decode.list cell)
        |> with "ghost" (Decode.list cell)
        |> with "hold" (Decode.nullable char)
        |> with "canHold" Decode.bool
        |> with "next" Decode.string
        |> with "incoming"
            (Decode.list
                (Decode.map2 (\lines delay -> { lines = lines, delay = delay })
                    (Decode.field "lines" Decode.int)
                    (Decode.field "delay" Decode.int)
                )
            )
        |> with "score" Decode.int
        |> with "level" Decode.int
        |> with "lines" Decode.int
        |> with "combo" Decode.int
        |> with "backToBack" Decode.bool
        |> with "piecesPerSecond" Decode.float
        |> with "attackPerMinute" Decode.float
        |> with "spectrum" (Decode.list Decode.int)
        |> with "finishedAt" (Decode.nullable Decode.int)


cell : Decoder ( Int, Int )
cell =
    Decode.map2 Tuple.pair (Decode.index 0 Decode.int) (Decode.index 1 Decode.int)


char : Decoder Char
char =
    Decode.string
        |> Decode.andThen
            (\text ->
                case String.uncons text of
                    Just ( first, "" ) ->
                        Decode.succeed first

                    _ ->
                        Decode.fail "Expected a single character"
            )


fx : Decoder Fx
fx =
    tagged
        [ ( "clear"
          , Decode.succeed
                (\label style rows lines combo backToBack attack ->
                    Cleared
                        { label = label
                        , style = style
                        , rows = rows
                        , lines = lines
                        , combo = combo
                        , backToBack = backToBack
                        , attack = attack
                        }
                )
                |> with "label" Decode.string
                |> with "style" (enum [ ( "plain", Plain ), ( "tetris", Tetris ), ( "spin", Spin ), ( "perfect", Perfect ) ])
                |> with "rows" (Decode.list Decode.int)
                |> with "lines" Decode.int
                |> with "combo" Decode.int
                |> with "backToBack" Decode.bool
                |> with "attack" Decode.int
          )
        , ( "hardDrop", Decode.succeed HardDropped )
        , ( "garbage", Decode.map GarbageLanded (Decode.field "lines" Decode.int) )
        , ( "levelUp", Decode.map LevelUp (Decode.field "level" Decode.int) )
        , ( "knockout", Decode.map KnockedOut (Decode.field "label" Decode.string) )
        , ( "victory", Decode.map Victory (Decode.field "label" Decode.string) )
        ]



-- TO THE SERVER


type Request
    = Join { room : String, player : String, spectate : Bool }
    | Leave
    | SetOptions (List OptionsPatch)
    | ToggleSpectate
    | AddBot Difficulty
    | Kick String
    | Start
    | Move Action
    | Chat String


type OptionsPatch
    = SetMode Mode
    | SetStartLevel Int
    | SetGarbage GarbageMode
    | SetTargeting Targeting
    | SetGroundResizer Bool


type Action
    = MoveLeft
    | MoveRight
    | SoftDrop
    | HardDrop
    | RotateClockwise
    | RotateCounterClockwise
    | RotateHalf
    | Hold


encodeRequest : Request -> Encode.Value
encodeRequest request =
    let
        message kind fields =
            Encode.object (( "type", Encode.string kind ) :: fields)
    in
    case request of
        Join join ->
            message "join"
                [ ( "room", Encode.string join.room )
                , ( "player", Encode.string join.player )
                , ( "spectate", Encode.bool join.spectate )
                ]

        Leave ->
            message "leave" []

        SetOptions patches ->
            message "options" (List.map encodePatch patches)

        ToggleSpectate ->
            message "toggleSpectate" []

        AddBot difficulty ->
            message "addBot" [ ( "difficulty", Encode.string (difficultyName difficulty) ) ]

        Kick id ->
            message "kick" [ ( "id", Encode.string id ) ]

        Start ->
            message "start" []

        Move action ->
            message "move" [ ( "action", Encode.string (actionName action) ) ]

        Chat text ->
            message "chat" [ ( "text", Encode.string text ) ]


encodePatch : OptionsPatch -> ( String, Encode.Value )
encodePatch patch =
    case patch of
        SetMode mode ->
            ( "mode", Encode.string (modeName mode) )

        SetStartLevel level ->
            ( "startLevel", Encode.int level )

        SetGarbage garbage ->
            ( "garbage", Encode.string (garbageName garbage) )

        SetTargeting targeting ->
            ( "targeting", Encode.string (targetingName targeting) )

        SetGroundResizer on ->
            ( "groundResizer", Encode.bool on )


actionName : Action -> String
actionName action =
    case action of
        MoveLeft ->
            "left"

        MoveRight ->
            "right"

        SoftDrop ->
            "down"

        HardDrop ->
            "drop"

        RotateClockwise ->
            "cw"

        RotateCounterClockwise ->
            "ccw"

        RotateHalf ->
            "180"

        Hold ->
            "hold"


{-| Room and player names: 2-16 letters, digits, underscores or dashes.
-}
parseName : String -> Maybe String
parseName raw =
    let
        name =
            String.trim raw
    in
    if String.length name >= 2 && String.length name <= 16 && String.all isNameChar name then
        Just name

    else
        Nothing


isNameChar : Char -> Bool
isNameChar c =
    Char.isAlphaNum c || c == '_' || c == '-'



-- NAMES OF THINGS


{-| Every mode with its name on the wire. The other lists are alike.
-}
modes : List ( String, Mode )
modes =
    List.map (\mode -> ( modeName mode, mode )) [ Battle, Sprint, Marathon ]


modeName : Mode -> String
modeName mode =
    case mode of
        Battle ->
            "battle"

        Marathon ->
            "marathon"

        Sprint ->
            "sprint"


garbageModes : List ( String, GarbageMode )
garbageModes =
    List.map (\mode -> ( garbageName mode, mode )) [ Holes, Indestructible, NoGarbage ]


garbageName : GarbageMode -> String
garbageName garbage =
    case garbage of
        Holes ->
            "holes"

        Indestructible ->
            "indestructible"

        NoGarbage ->
            "off"


targetings : List ( String, Targeting )
targetings =
    List.map (\targeting -> ( targetingName targeting, targeting )) [ Everyone, Random, Leader ]


targetingName : Targeting -> String
targetingName targeting =
    case targeting of
        Everyone ->
            "all"

        Random ->
            "random"

        Leader ->
            "leader"


difficulties : List ( String, Difficulty )
difficulties =
    List.map (\difficulty -> ( difficultyName difficulty, difficulty )) [ Easy, Medium, Hard, Master ]


difficultyName : Difficulty -> String
difficultyName difficulty =
    case difficulty of
        Easy ->
            "easy"

        Medium ->
            "medium"

        Hard ->
            "hard"

        Master ->
            "master"
