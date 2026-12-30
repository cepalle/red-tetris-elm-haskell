module Main exposing (main)

import Browser
import Browser.Dom
import Browser.Events
import Effects
import Html exposing (Html, div, h1, p, text)
import Html.Attributes exposing (class)
import Input
import Json.Decode as Decode exposing (Decoder)
import Json.Encode exposing (Value)
import Model exposing (..)
import Ports
import Process
import Protocol exposing (Action(..), ChatLine, Difficulty(..), GarbageMode(..), Mode(..), OptionsPatch(..), Phase(..), Player, Request(..), Room, ServerMessage(..))
import Random
import Settings exposing (Settings)
import Sound
import Task
import View.Arena
import View.Home
import View.Settings
import View.Starfield


type alias Flags =
    { settings : Value
    , hash : String
    , origin : String
    , window : Window
    , seed : Int
    }


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , subscriptions = subscriptions
        , view = view
        }


init : Flags -> ( Model, Cmd Msg )
init flags =
    let
        invitation =
            parseInvitation flags.hash
    in
    ( { place = Offline
      , rooms = []
      , form =
            { room = Maybe.map .room invitation |> Maybe.withDefault "arena"
            , player = Maybe.andThen .player invitation |> Maybe.withDefault ""
            , spectate = False
            }
      , invited = Maybe.andThen .player invitation /= Nothing
      , problem = Nothing
      , settings =
            Decode.decodeValue Settings.decoder flags.settings
                |> Result.withDefault Settings.default
      , panel = Closed
      , held = Input.nothingHeld
      , effects = Effects.init flags.seed
      , draft = ""
      , copied = False
      , origin = flags.origin
      , window = flags.window
      , tempo = Nothing
      , captured = []
      }
    , Cmd.none
    )


{-| Read an address like `#room` or `#room[player]`.
-}
parseInvitation : String -> Maybe { room : String, player : Maybe String }
parseInvitation hash =
    case String.split "[" (String.dropLeft 1 hash) of
        [ room ] ->
            Protocol.parseName room |> Maybe.map (\name -> { room = name, player = Nothing })

        [ room, rest ] ->
            if String.endsWith "]" rest then
                Maybe.map2 (\name player -> { room = name, player = Just player })
                    (Protocol.parseName room)
                    (Protocol.parseName (String.dropRight 1 rest))

            else
                Nothing

        _ ->
            Nothing



-- UPDATE


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    step msg model |> synchronise


step : Msg -> Model -> ( Model, Cmd Msg )
step msg model =
    case msg of
        Received value ->
            case Decode.decodeValue Protocol.serverMessage value of
                Ok message ->
                    receive message model

                Err _ ->
                    ( { model | problem = Just "The server sent something this page doesn't understand. Try reloading." }
                    , Cmd.none
                    )

        SocketClosed ->
            ( { model | place = Offline, rooms = [] }, Cmd.none )

        Ask request ->
            ( model, ask [ request ] )

        AskAll requests ->
            ( { model | problem = Nothing }
            , Cmd.batch [ Ports.unlockAudio (), ask requests ]
            )

        FormChanged form ->
            ( { model | form = form }, Cmd.none )

        FormSubmitted ->
            submit model

        RoomPicked { name, spectate } ->
            ( model
            , playerNameOr "Pilot" model.form.player
                |> Random.map (\player -> [ Join { room = name, player = player, spectate = spectate } ])
                |> Random.generate AskAll
            )

        QuickPlay mode ->
            ( model
            , Random.map2 (quickPlay mode) roomSuffix (playerNameOr "Player" model.form.player)
                |> Random.generate AskAll
            )

        DraftChanged draft ->
            ( { model | draft = draft }, Cmd.none )

        DraftSubmitted ->
            if String.isEmpty (String.trim model.draft) then
                ( model, Cmd.none )

            else
                ( { model | draft = "" }, ask [ Chat model.draft ] )

        InviteCopied ->
            case model.place of
                InRoom visit ->
                    ( { model | copied = True }
                    , Cmd.batch
                        [ Ports.copyText (model.origin ++ "/#" ++ visit.name)
                        , Process.sleep 1800 |> Task.perform (always InviteForgotten)
                        ]
                    )

                _ ->
                    ( model, Cmd.none )

        InviteForgotten ->
            ( { model | copied = False }, Cmd.none )

        ProblemDismissed ->
            ( { model | problem = Nothing }, Cmd.none )

        PanelChanged panel ->
            ( { model | panel = panel, held = Input.nothingHeld }, Cmd.none )

        SettingsChanged settings ->
            changeSettings settings model

        KeyPressed key ->
            pressKey key model

        KeyReleased code ->
            case Settings.actionFor model.settings code of
                Just action ->
                    ( { model | held = Input.release model.settings action model.held }, Cmd.none )

                Nothing ->
                    ( model, Cmd.none )

        Blurred ->
            ( { model | held = Input.nothingHeld }, Cmd.none )

        Perform action ->
            ( model, perform model.settings [ action ] )

        Frame elapsed ->
            let
                -- A tab that was in the background doesn't get to catch up.
                delta =
                    min 50 elapsed

                ( held, actions ) =
                    if isPlaying model then
                        Input.advance model.settings delta model.held

                    else
                        ( model.held, [] )
            in
            ( { model | held = held, effects = Effects.advance delta model.effects }
            , perform model.settings actions
            )

        Resized window ->
            ( { model | window = window }, Cmd.none )

        Done ->
            ( model, Cmd.none )


receive : ServerMessage -> Model -> ( Model, Cmd Msg )
receive message model =
    case ( message, model.place ) of
        ( Welcome id, _ ) ->
            let
                greeted =
                    { model | place = InLobby { me = id }, invited = False }
            in
            if model.invited then
                submit greeted

            else
                ( greeted, Cmd.none )

        ( Rooms rooms, _ ) ->
            ( { model | rooms = rooms }, Cmd.none )

        ( Joined { room, chat }, place ) ->
            ( { model
                | place = InRoom { me = idIn place, name = room, chat = chat, state = Nothing }
                , problem = Nothing
              }
            , scrollChat
            )

        ( State room, InRoom visit ) ->
            enterState visit room model

        ( ChatSaid line, InRoom visit ) ->
            ( { model | place = InRoom { visit | chat = List.drop (List.length visit.chat - 49) visit.chat ++ [ line ] } }
            , scrollChat
            )

        ( BackToLobby reason, place ) ->
            ( { model | place = InLobby { me = idIn place }, problem = reason }
            , Ports.setHash ""
            )

        ( Failure failure, _ ) ->
            ( { model | problem = Just failure.message }, Cmd.none )

        _ ->
            ( model, Cmd.none )


idIn : Place -> String
idIn place =
    case place of
        InLobby { me } ->
            me

        InRoom { me } ->
            me

        Offline ->
            ""


{-| Take in a new picture of the room, noticing what changed since the last.
-}
enterState : Visit -> Room -> Model -> ( Model, Cmd Msg )
enterState visit room model =
    let
        before =
            Maybe.map .phase visit.state

        player =
            self visit.me room

        seen =
            visit.state |> Maybe.andThen (self visit.me) |> Maybe.map .fxSerial |> Maybe.withDefault 0

        news =
            case player of
                Just { fxSerial, fx } ->
                    if fxSerial /= seen then
                        fx

                    else
                        []

                Nothing ->
                    []

        beep =
            case ( before, room.phase ) of
                ( Just (Countdown _), Playing ) ->
                    Sound.go

                ( previous, Countdown _ ) ->
                    if previous /= Just room.phase then
                        Sound.countdown

                    else
                        []

                _ ->
                    []

        matchBegins =
            case ( before, room.phase ) of
                ( Just (Countdown _), Countdown _ ) ->
                    False

                ( _, Countdown _ ) ->
                    True

                _ ->
                    False
    in
    ( { model
        | place = InRoom { visit | state = Just room }
        , effects =
            if List.isEmpty news then
                model.effects

            else
                Effects.trigger { rows = room.rows, shake = model.settings.shake } news model.effects
      }
    , Cmd.batch
        [ play model.settings (beep ++ List.concatMap Sound.forFx news)
        , if visit.state == Nothing then
            Ports.setHash (visit.name ++ Maybe.withDefault "" (Maybe.map (\{ name } -> "[" ++ name ++ "]") player))

          else
            Cmd.none
        , if matchBegins then
            -- Game keys go nowhere while the chat has the focus.
            Browser.Dom.blur View.Arena.chatInputId |> Task.attempt (always Done)

          else
            Cmd.none
        ]
    )


submit : Model -> ( Model, Cmd Msg )
submit model =
    case ( Protocol.parseName model.form.room, Protocol.parseName model.form.player ) of
        ( Just room, Just player ) ->
            step (AskAll [ Join { room = room, player = player, spectate = model.form.spectate } ]) model

        _ ->
            ( { model | problem = Just "Use 2-16 letters, numbers, _ or - for both Room and Player name." }, Cmd.none )


{-| The server handles requests in order, so there is no need to wait until we
are in before setting the room up.
-}
quickPlay : Mode -> String -> String -> List Request
quickPlay mode suffix player =
    let
        begin prefix setup =
            Join { room = prefix ++ "-" ++ suffix, player = player, spectate = False } :: setup ++ [ Start ]
    in
    case mode of
        Battle ->
            begin "VS" [ AddBot Medium ]

        Sprint ->
            begin "40L" [ SetOptions [ SetMode Sprint, SetGarbage NoGarbage ] ]

        Marathon ->
            begin "MAR" [ SetOptions [ SetMode Marathon, SetGarbage NoGarbage ] ]


roomSuffix : Random.Generator String
roomSuffix =
    Random.uniform 'A' (String.toList "BCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
        |> Random.list 4
        |> Random.map String.fromList


{-| The name in the form if it will do, or else one made up.
-}
playerNameOr : String -> String -> Random.Generator String
playerNameOr prefix typed =
    case Protocol.parseName typed of
        Just name ->
            Random.constant name

        Nothing ->
            Random.int 10 99 |> Random.map (\n -> prefix ++ String.fromInt n)


changeSettings : Settings -> Model -> ( Model, Cmd Msg )
changeSettings settings model =
    ( { model | settings = settings }, Ports.saveSettings (Settings.encode settings) )


pressKey : KeyPress -> Model -> ( Model, Cmd Msg )
pressKey key model =
    case ( model.panel, Settings.actionFor model.settings key.code ) of
        ( Rebinding action, _ ) ->
            if key.code == "Escape" then
                ( { model | panel = Open }, Cmd.none )

            else
                changeSettings (Settings.bind action key.code model.settings) { model | panel = Open }

        ( Open, _ ) ->
            if key.code == "Escape" then
                ( { model | panel = Closed }, Cmd.none )

            else
                ( model, Cmd.none )

        ( Closed, Just action ) ->
            if key.repeat || key.meantElsewhere || not (isPlaying model) then
                ( model, Cmd.none )

            else
                ( { model | held = Input.press model.settings action model.held }
                , perform model.settings [ action ]
                )

        ( Closed, Nothing ) ->
            ( model, Cmd.none )



-- COMMANDS


ask : List Request -> Cmd msg
ask requests =
    if List.isEmpty requests then
        Cmd.none

    else
        Ports.send (List.map Protocol.encodeRequest requests)


{-| Make moves, with one sound per kind of move however many there are.
-}
perform : Settings -> List Action -> Cmd msg
perform settings actions =
    let
        distinct =
            List.foldl
                (\action seen ->
                    if List.member action seen then
                        seen

                    else
                        action :: seen
                )
                []
                actions
    in
    Cmd.batch
        [ ask (List.map Move actions)
        , play settings (List.concatMap Sound.forAction distinct)
        ]


play : Settings -> List Sound.Tone -> Cmd msg
play settings tones =
    if settings.sound && settings.soundVolume > 0 && not (List.isEmpty tones) then
        Ports.tones (Sound.scaled settings.soundVolume tones)

    else
        Cmd.none


scrollChat : Cmd Msg
scrollChat =
    Browser.Dom.setViewportOf View.Arena.chatLogId 0 1.0e6 |> Task.attempt (always Done)


{-| Music and captured keys follow from the rest of the model. After every
update, tell the browser about them if they are not what they were.
-}
synchronise : ( Model, Cmd Msg ) -> ( Model, Cmd Msg )
synchronise ( model, commands ) =
    let
        tempo =
            tempoFor model

        captured =
            case model.panel of
                Rebinding _ ->
                    [ "*" ]

                Open ->
                    []

                Closed ->
                    if isPlaying model then
                        Settings.codes model.settings

                    else
                        []
    in
    ( { model | tempo = tempo, captured = captured }
    , Cmd.batch
        [ commands
        , if tempo /= model.tempo then
            Ports.music
                (Maybe.map
                    (\{ beatsPerMinute, volume } ->
                        { voices = Sound.korobeiniki, beatsPerMinute = beatsPerMinute, volume = volume }
                    )
                    tempo
                )

          else
            Cmd.none
        , if captured /= model.captured then
            Ports.captureKeys captured

          else
            Cmd.none
        ]
    )


{-| Music plays during matches, faster when the stack gets high.
-}
tempoFor : Model -> Maybe { beatsPerMinute : Float, volume : Float }
tempoFor model =
    case model.place of
        InRoom { me, state } ->
            state
                |> Maybe.andThen
                    (\room ->
                        if model.settings.music && model.settings.musicVolume > 0 && isUnderWay room.phase then
                            Just
                                { beatsPerMinute =
                                    if stackHeight (self me room) >= max 12 (room.rows - 6) then
                                        164

                                    else
                                        144
                                , volume = model.settings.musicVolume
                                }

                        else
                            Nothing
                    )

        _ ->
            Nothing


isUnderWay : Phase -> Bool
isUnderWay phase =
    case phase of
        Countdown _ ->
            True

        Playing ->
            True

        _ ->
            False


stackHeight : Maybe Player -> Int
stackHeight player =
    player
        |> Maybe.andThen .game
        |> Maybe.andThen (.spectrum >> List.maximum)
        |> Maybe.withDefault 0



-- SUBSCRIPTIONS


subscriptions : Model -> Sub Msg
subscriptions model =
    Sub.batch
        [ Ports.received Received
        , Ports.socketClosed (always SocketClosed)
        , Ports.blurred (always Blurred)
        , Browser.Events.onResize (\width height -> Resized { width = width, height = height })
        , Browser.Events.onKeyDown (Decode.map KeyPressed keyPress)
        , Browser.Events.onKeyUp (Decode.map KeyReleased (Decode.field "code" Decode.string))
        , if Effects.isActive model.effects || (Input.isHolding model.held && isPlaying model) then
            Browser.Events.onAnimationFrameDelta Frame

          else
            Sub.none
        ]


keyPress : Decoder KeyPress
keyPress =
    Decode.map3 KeyPress
        (Decode.field "code" Decode.string)
        (Decode.field "repeat" Decode.bool)
        (Decode.map4 (\field ctrl alt meta -> field || ctrl || alt || meta)
            (Decode.oneOf
                [ Decode.at [ "target", "tagName" ] Decode.string
                    |> Decode.map (\tag -> List.member tag [ "INPUT", "TEXTAREA", "SELECT" ])
                , Decode.succeed False
                ]
            )
            (Decode.field "ctrlKey" Decode.bool)
            (Decode.field "altKey" Decode.bool)
            (Decode.field "metaKey" Decode.bool)
        )



-- VIEW


view : Model -> Html Msg
view model =
    div []
        [ View.Starfield.view
        , if model.settings.scanlines then
            div [ class "scanlines" ] []

          else
            text ""
        , div [ class "app" ]
            [ case model.place of
                Offline ->
                    div [ class "offline panel" ]
                        [ h1 [ class "arcade" ] [ text "CONNECTING TO SERVER..." ]
                        , p [] [ text "Waiting for WebSocket link to Red Tetris (Elm & Haskell) server." ]
                        ]

                InLobby _ ->
                    View.Home.view model

                InRoom visit ->
                    View.Arena.view model visit
            ]
        , View.Settings.view model.panel model.settings
        ]
