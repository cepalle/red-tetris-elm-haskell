module Model exposing
    ( Form
    , KeyPress
    , Model
    , Msg(..)
    , Panel(..)
    , Place(..)
    , Visit
    , Window
    , isPlaying
    , self
    )

import Effects exposing (Effects)
import Input exposing (Held)
import Json.Encode exposing (Value)
import Protocol exposing (Action, ChatLine, Mode, Phase(..), Player, Request, Room, Status(..), Summary)
import Settings exposing (Settings)


type alias Model =
    { place : Place
    , rooms : List Summary
    , form : Form

    -- Whether the address bar asked us to join a room right away
    , invited : Bool
    , problem : Maybe String
    , settings : Settings
    , panel : Panel
    , held : Held
    , effects : Effects
    , draft : String
    , copied : Bool
    , origin : String
    , window : Window

    -- What the browser was last told to do; see `Main.synchronise`
    , tempo : Maybe { beatsPerMinute : Float, volume : Float }
    , captured : List String
    }


type Place
    = Offline
    | InLobby { me : String }
    | InRoom Visit


type alias Visit =
    { me : String
    , name : String
    , chat : List ChatLine

    -- Nothing until the first picture of the room arrives
    , state : Maybe Room
    }


type alias Window =
    { width : Int
    , height : Int
    }


type alias Form =
    { room : String
    , player : String
    , spectate : Bool
    }


type Panel
    = Closed
    | Open
    | Rebinding Action


type alias KeyPress =
    { code : String
    , repeat : Bool

    -- Typed into a text field, or part of a shortcut
    , meantElsewhere : Bool
    }


type Msg
    = Received Value
    | SocketClosed
    | Ask Request
    | AskAll (List Request)
    | FormChanged Form
    | FormSubmitted
    | RoomPicked { name : String, spectate : Bool }
    | QuickPlay Mode
    | DraftChanged String
    | DraftSubmitted
    | InviteCopied
    | InviteForgotten
    | ProblemDismissed
    | PanelChanged Panel
    | SettingsChanged Settings
    | KeyPressed KeyPress
    | KeyReleased String
    | Blurred
    | Perform Action
    | Frame Float
    | Resized Window
    | Done


self : String -> Room -> Maybe Player
self me room =
    room.players |> List.filter (\player -> player.id == me) |> List.head


{-| Whether game keys should do anything.
-}
isPlaying : Model -> Bool
isPlaying model =
    case model.place of
        InRoom { me, state } ->
            case state of
                Just room ->
                    room.phase == Playing && Maybe.map .status (self me room) == Just InPlay

                Nothing ->
                    False

        _ ->
            False
