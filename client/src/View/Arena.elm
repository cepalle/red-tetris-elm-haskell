module View.Arena exposing (chatInputId, chatLogId, view)

{-| Inside a room: the player's board in the middle, their numbers and the chat
on the left, opponents and room settings on the right.
-}

import Effects exposing (Effects)
import Html exposing (Html, aside, div, em, form, header, input, label, section, span, strong, text)
import Html.Attributes exposing (class, classList, id, maxlength, placeholder, style, title, type_, value)
import Html.Events exposing (onInput, onSubmit)
import Html.Keyed as Keyed
import Html.Lazy exposing (lazy, lazy2, lazy3)
import Model exposing (Model, Msg(..), Panel(..), Visit)
import Protocol exposing (Action(..), ChatLine, Difficulty(..), Game, GarbageMode(..), Mode(..), OptionsPatch(..), Phase(..), Player, Request(..), Room, Status(..), Targeting(..))
import Settings exposing (OpponentView(..), Settings)
import Svg
import Svg.Attributes
import View.Board as Board
import View.Ui as Ui exposing (Look(..))


chatInputId : String
chatInputId =
    "chat-input"


chatLogId : String
chatLogId =
    "chat-log"


view : Model -> Visit -> Html Msg
view model visit =
    case visit.state |> Maybe.andThen (\room -> Maybe.map (Tuple.pair room) (Model.self visit.me room)) of
        Just ( room, me ) ->
            div [ class "arena" ]
                [ topBar model room
                , Ui.problem { dismiss = ProblemDismissed } model.problem
                , div [ class "arena-columns" ]
                    [ aside [ class "side stack" ]
                        [ holdBox model.settings me
                        , telemetry room me
                        , lazy2 comms visit.chat model.draft
                        ]
                    , stage model room me
                    , aside [ class "side stack" ]
                        [ opponents model.settings room.rows (List.filter (\player -> player.id /= me.id) room.players)
                        , controls room me
                        ]
                    ]
                ]

        Nothing ->
            div [ class "offline panel arcade" ] [ text "LOADING ROOM..." ]


topBar : Model -> Room -> Html Msg
topBar { settings, copied } room =
    let
        toggle on look caption changed =
            Ui.smallButton
                (if on then
                    look

                 else
                    Neutral
                )
                (SettingsChanged changed)
                caption

        onOff on =
            if on then
                "ON"

            else
                "OFF"
    in
    header [ class "panel spread top-bar" ]
        [ div [ class "inline" ]
            [ Ui.smallButton Neutral (Ask Leave) "← LOBBY"
            , span [ class "arcade red-text" ] [ text ("#" ++ room.name) ]
            , Ui.smallButton Neutral
                InviteCopied
                (if copied then
                    "COPIED!"

                 else
                    "INVITE LINK"
                )
            , Ui.badge "blue" (Protocol.modeName room.options.mode)
            , span [ class "hint clock" ] [ text (Ui.duration room.elapsed) ]
            ]
        , div [ class "inline" ]
            [ toggle settings.music Cyan ("MUSIC: " ++ onOff settings.music) { settings | music = not settings.music }
            , toggle settings.sound Cyan ("SFX: " ++ onOff settings.sound) { settings | sound = not settings.sound }
            , toggle settings.scanlines Red "CRT" { settings | scanlines = not settings.scanlines }
            , Ui.smallButton Neutral (PanelChanged Open) "⚙ SETTINGS"
            ]
        ]



-- LEFT


holdBox : Settings -> Player -> Html Msg
holdBox settings me =
    div [ class "panel stack tight" ]
        [ div [ class "spread" ]
            [ span [ class "arcade heading cyan-text" ] [ text "HOLD" ]
            , span [ class "hint" ] [ text (Settings.codeFor Hold settings) ]
            ]
        , div
            [ class "subpanel piece-box"
            , classList [ ( "dimmed", Maybe.map .canHold me.game == Just False ) ]
            ]
            [ lazy2 Board.preview 16 (Maybe.andThen .hold me.game) ]
        ]


telemetry : Room -> Player -> Html Msg
telemetry room me =
    let
        number field =
            me.game |> Maybe.map field |> Maybe.withDefault 0

        line caption content =
            [ span [ class "caption" ] [ text caption ], strong [] [ text content ] ]

        rate digits field =
            me.game |> Maybe.map field |> Maybe.withDefault 0 |> fixed digits

        combo =
            number .combo

        backToBack =
            Maybe.map .backToBack me.game == Just True
    in
    div [ class "panel stack tight" ]
        [ span [ class "arcade heading gold-text" ] [ text "TELEMETRY" ]
        , div [ class "telemetry" ]
            (List.concat
                [ line "SCORE" (Ui.grouped (number .score))
                , line "LEVEL" (String.fromInt (Maybe.map .level me.game |> Maybe.withDefault room.options.startLevel))
                , if room.options.mode == Sprint then
                    line "LEFT" (String.fromInt (max 0 (40 - number .lines)))

                  else
                    line "LINES" (String.fromInt (number .lines))
                , line "PPS / APM" (rate 1 .piecesPerSecond ++ " / " ++ rate 0 .attackPerMinute)
                , line "WINS" (String.fromInt me.wins)
                ]
            )
        , if combo > 0 || backToBack then
            div [ class "inline" ]
                [ if combo > 0 then
                    Ui.badge "gold" ("COMBO x" ++ String.fromInt combo)

                  else
                    text ""
                , if backToBack then
                    Ui.badge "blue" "BACK-TO-BACK"

                  else
                    text ""
                ]

          else
            text ""
        ]


fixed : Int -> Float -> String
fixed digits number =
    let
        scale =
            10 ^ digits

        rounded =
            round (number * toFloat scale)
    in
    if digits == 0 then
        String.fromInt rounded

    else
        String.fromInt (rounded // scale) ++ "." ++ String.padLeft digits '0' (String.fromInt (modBy scale rounded))


comms : List ChatLine -> String -> Html Msg
comms chat draft =
    div [ class "panel stack tight" ]
        [ span [ class "arcade heading" ] [ text "COMMS" ]
        , Keyed.node "div"
            [ class "subpanel chat-log", id chatLogId ]
            (List.map (\line -> ( String.fromInt line.id, lazy chatLine line )) chat)
        , div [ class "inline reactions" ]
            (List.map (\pill -> Ui.smallButton Neutral (Ask (Chat pill)) pill) [ "GG!", "NICE!", "OOPS!", "REMATCH!" ])
        , form [ class "inline nowrap", onSubmit DraftSubmitted ]
            [ input
                [ id chatInputId
                , class "field"
                , maxlength 140
                , placeholder "Message..."
                , value draft
                , onInput DraftChanged
                ]
                []
            , Html.button [ type_ "submit", class "button small" ] [ text "SEND" ]
            ]
        ]


chatLine : ChatLine -> Html msg
chatLine line =
    case line.sender of
        Just sender ->
            div [] [ strong [] [ text (sender ++ ": ") ], text line.text ]

        Nothing ->
            div [ class "announcement" ] [ em [] [ text ("* " ++ line.text) ] ]



-- CENTRE


stage : Model -> Room -> Player -> Html Msg
stage model room me =
    let
        squareSize =
            min (clamp 16 27 ((model.window.height - 195) // room.rows))
                -- Phones: what the meter, the queue and the margins leave
                (max 12 ((model.window.width - 180) // 10))

        rows =
            case me.game of
                Just game ->
                    Board.colored { ghost = model.settings.ghost } game

                Nothing ->
                    Board.empty room.rows

        inDanger =
            me.status == InPlay && stackHeight me.game >= room.rows - 5
    in
    section [ class "centre" ]
        [ garbageMeter (squareSize * room.rows) squareSize me.game
        , div [ class "stack tight centred" ]
            [ div
                [ class "frame"
                , classList
                    [ ( "won", me.status == Won )
                    , ( "lost", me.status == Lost )
                    , ( "danger", inDanger )

                    -- Two names for one animation: switching restarts it
                    , ( "shake", model.effects.shakes > 0 && modBy 2 model.effects.shakes == 0 )
                    , ( "shake-again", modBy 2 model.effects.shakes == 1 )
                    ]
                ]
                [ Board.grid squareSize rows
                , lazy2 fireworks room.rows model.effects
                , overlay room me
                ]
            , nameplate me
            , touchControls
            ]
        , lazy queue (Maybe.map .next me.game |> Maybe.withDefault "")
        ]


stackHeight : Maybe Game -> Int
stackHeight =
    Maybe.andThen (.spectrum >> List.maximum) >> Maybe.withDefault 0


garbageMeter : Int -> Int -> Maybe Game -> Html msg
garbageMeter height squareSize game =
    let
        lines =
            game |> Maybe.map .incoming |> Maybe.withDefault [] |> List.concatMap (\attack -> List.repeat attack.lines (attack.delay <= 120))

        pip imminent =
            div
                [ classList [ ( "pip", True ), ( "imminent", imminent ) ]
                , style "height" (String.fromInt (squareSize - 2) ++ "px")
                ]
                []
    in
    div
        [ class "garbage-meter"
        , style "height" (String.fromInt (height + 8) ++ "px")
        , title ("Incoming garbage: " ++ String.fromInt (List.length lines) ++ " lines")
        ]
        (List.map pip lines)


fireworks : Int -> Effects -> Html msg
fireworks rows effects =
    div [ class "effects" ]
        [ Svg.svg [ Svg.Attributes.viewBox ("0 0 10 " ++ String.fromInt rows) ] (List.map particle effects.particles)
        , Keyed.node "div" [ class "callouts" ] (List.map (\c -> ( String.fromInt c.id, lazy3 callout c.title c.details c.color )) effects.callouts)
        ]


particle : Effects.Particle -> Svg.Svg msg
particle p =
    Svg.rect
        [ Svg.Attributes.x (String.fromFloat p.x)
        , Svg.Attributes.y (String.fromFloat p.y)
        , Svg.Attributes.width (String.fromFloat p.size)
        , Svg.Attributes.height (String.fromFloat p.size)
        , Svg.Attributes.fill p.color
        , Svg.Attributes.opacity (String.fromFloat (1 - p.age / p.lifetime))
        ]
        []


callout : String -> List String -> String -> Html msg
callout caption details color =
    div [ class "callout arcade" ]
        [ div [ style "color" color ] [ text caption ]
        , if List.isEmpty details then
            text ""

          else
            div [ class "details" ] [ text (String.join " · " details) ]
        ]


{-| What covers the board when the player isn't playing.
-}
overlay : Room -> Player -> Html Msg
overlay room me =
    let
        cover =
            div [ class "overlay" ]

        heading color caption =
            div [ class ("arcade " ++ color) ] [ text caption ]

        startButton caption =
            if me.host && hasPlayers room then
                Ui.button [] Red (AskAll [ Start ]) caption

            else
                text ""
    in
    case ( room.phase, me.status ) of
        ( Countdown value, _ ) ->
            cover
                [ div [ class "arcade countdown" ] [ text (String.fromInt value) ]
                , div [ class "arcade heading" ] [ text "GET READY!" ]
                ]

        ( Lobby, status ) ->
            cover
                [ heading "cyan-text"
                    (if status == Spectating then
                        "SPECTATOR MODE"

                     else
                        "READY IN LOBBY"
                    )
                , div []
                    [ text
                        (if me.host then
                            "Configure options or add bots on the right, then press PLAY!"

                         else
                            "Waiting for the room host to start the match..."
                        )
                    ]
                , startButton "PLAY!"
                ]

        ( Finished winner, status ) ->
            cover
                [ heading
                    (if status == Won then
                        "big green-text"

                     else
                        "big gold-text"
                    )
                    (case ( winner, status ) of
                        ( Just name, _ ) ->
                            name ++ " WINS!"

                        ( Nothing, Lost ) ->
                            "GAME OVER"

                        _ ->
                            "MATCH COMPLETE"
                    )
                , case me.game of
                    Just game ->
                        div []
                            [ text "Score: "
                            , strong [] [ text (Ui.grouped game.score) ]
                            , text " · Lines: "
                            , strong [] [ text (String.fromInt game.lines) ]
                            , text " · Time: "
                            , strong [] [ text (Ui.duration (Maybe.withDefault room.elapsed game.finishedAt)) ]
                            ]

                    Nothing ->
                        text ""
                , startButton "PLAY AGAIN!"
                ]

        ( Playing, InPlay ) ->
            text ""

        ( Playing, Lost ) ->
            cover [ heading "big red-text" "KNOCKED OUT", div [] [ text "Watching remaining players..." ] ]

        ( Playing, _ ) ->
            cover [ heading "purple-text" "SPECTATING MATCH" ]


hasPlayers : Room -> Bool
hasPlayers room =
    List.any (\player -> player.status /= Spectating) room.players


nameplate : Player -> Html msg
nameplate me =
    div [ class "inline" ]
        [ span [ class "arcade heading" ] [ text me.name ]
        , hostBadge me
        , statusBadge "VIEWER" me.status
        ]


hostBadge : Player -> Html msg
hostBadge player =
    if player.host then
        Ui.badge "gold" "HOST"

    else
        text ""


statusBadge : String -> Status -> Html msg
statusBadge spectator status =
    case status of
        Won ->
            Ui.badge "green" "WIN"

        Lost ->
            Ui.badge "red" "KO"

        Spectating ->
            Ui.badge "purple" spectator

        _ ->
            text ""


touchControls : Html Msg
touchControls =
    let
        key look action caption =
            Ui.smallButton look (Perform action) caption
    in
    div [ class "touch-controls" ]
        [ key Neutral MoveLeft "◀"
        , key Neutral SoftDrop "▼"
        , key Neutral MoveRight "▶"
        , key Cyan RotateClockwise "↻"
        , key Neutral RotateCounterClockwise "↺"
        , key Neutral Hold "HOLD"
        , key Red HardDrop "HARD DROP"
        ]


queue : String -> Html msg
queue next =
    let
        slots =
            if String.isEmpty next then
                List.repeat 5 Nothing

            else
                List.map Just (String.toList next)

        slot index piece =
            div [ class "subpanel piece-box" ]
                [ Board.preview
                    (if index == 0 then
                        15

                     else
                        12
                    )
                    piece
                ]
    in
    div [ class "panel stack tight queue" ]
        (span [ class "arcade heading cyan-text" ] [ text "NEXT" ] :: List.indexedMap slot slots)



-- RIGHT


opponents : Settings -> Int -> List Player -> Html Msg
opponents settings rows players =
    if List.isEmpty players then
        text ""

    else
        let
            pick look opponentView caption =
                Ui.smallButton
                    (if settings.opponents == opponentView then
                        look

                     else
                        Neutral
                    )
                    (SettingsChanged { settings | opponents = opponentView })
                    caption

            squareSize =
                if List.length players > 4 then
                    7

                else
                    9
        in
        div [ class "panel stack tight" ]
            [ div [ class "spread" ]
                [ span [ class "arcade heading red-text" ] [ text ("OPPONENTS (" ++ String.fromInt (List.length players) ++ ")") ]
                , div [ class "inline" ]
                    [ pick Red Spectrum "RED SPECTRUM"
                    , pick Cyan Boards "COLOR BOARDS"
                    ]
                ]
            , Keyed.node "div" [ class "opponents" ] (List.map (\player -> ( player.id, opponent squareSize settings.opponents rows player )) players)
            ]


opponent : Int -> OpponentView -> Int -> Player -> Html msg
opponent squareSize opponentView rows player =
    let
        board =
            case ( player.game, opponentView ) of
                ( Just game, Spectrum ) ->
                    Board.silhouette game

                ( Just game, Boards ) ->
                    Board.colored { ghost = False } game

                ( Nothing, _ ) ->
                    Board.empty rows

        number field =
            player.game |> Maybe.map field |> Maybe.withDefault 0 |> String.fromInt

        incoming =
            player.game |> Maybe.map (.incoming >> List.map .lines >> List.sum) |> Maybe.withDefault 0
    in
    div [ class "subpanel stack tight centred", classList [ ( "faded", player.status == Lost ) ] ]
        [ div [ class "inline" ]
            [ strong [] [ text player.name ]
            , botBadge player
            , hostBadge player
            , statusBadge "VIEW" player.status
            ]
        , div [ class "frame", classList [ ( "won", player.status == Won ), ( "lost", player.status == Lost ) ] ]
            [ Board.grid squareSize board ]
        , div [ class "spread wide hint" ]
            [ span [] [ text ("SCR " ++ number .score) ], span [] [ text ("L " ++ number .lines) ] ]
        , if incoming > 0 then
            strong [ class "red-text hint" ] [ text ("⚠ +" ++ String.fromInt incoming ++ " INCOMING") ]

          else
            text ""
        ]


botBadge : Player -> Html msg
botBadge player =
    case player.bot of
        Just difficulty ->
            Ui.badge "blue" (Protocol.difficultyName difficulty)

        Nothing ->
            text ""


controls : Room -> Player -> Html Msg
controls room me =
    let
        idle =
            case room.phase of
                Lobby ->
                    True

                Finished _ ->
                    True

                _ ->
                    False

        mayChange =
            me.host && idle

        change patch =
            Ask (SetOptions [ patch ])

        pick caption current values patch =
            label [ class "stack caption" ]
                [ text caption
                , Ui.choice { value = current, options = values, enabled = mayChange, pick = patch >> change }
                ]
    in
    div [ class "panel stack tight" ]
        [ div [ class "spread" ]
            [ span [ class "arcade heading gold-text" ] [ text ("ROOM CONTROLS (" ++ String.fromInt (List.length room.players) ++ ")") ]
            , if idle then
                Ui.smallButton Neutral
                    (Ask ToggleSpectate)
                    (if me.status == Spectating then
                        "SWITCH TO PLAYER"

                     else
                        "GO SPECTATOR"
                    )

              else
                text ""
            ]
        , div [ class "subpanel stack tight" ]
            [ div [ class "halves" ]
                [ pick "MODE"
                    room.options.mode
                    [ ( Battle, "Battle Royale" ), ( Sprint, "Sprint 40L" ), ( Marathon, "Marathon" ) ]
                    SetMode
                , label [ class "stack caption" ]
                    [ text ("START LVL (" ++ String.fromInt room.options.startLevel ++ ")")
                    , Ui.slider
                        { value = toFloat room.options.startLevel
                        , min = 1
                        , max = 15
                        , step = 1
                        , enabled = mayChange
                        , slide = round >> SetStartLevel >> change
                        }
                    ]
                , pick "GARBAGE"
                    room.options.garbage
                    [ ( Holes, "Clearable Holes" ), ( Indestructible, "Steel (Classic V1)" ), ( NoGarbage, "Off" ) ]
                    SetGarbage
                , pick "TARGET"
                    room.options.targeting
                    [ ( Everyone, "All Opponents" ), ( Random, "Random" ), ( Leader, "Leader" ) ]
                    SetTargeting
                ]
            , Ui.checkbox
                { on = room.options.groundResizer, enabled = mayChange, toggle = SetGroundResizer >> change }
                "Ground Resizer (+2 rows/opponent)"
            ]
        , if mayChange then
            div [ class "subpanel stack tight" ]
                [ span [ class "caption" ] [ text "ADD AI BOT" ]
                , div [ class "quarters" ]
                    (List.map
                        (\difficulty -> Ui.smallButton Neutral (Ask (AddBot difficulty)) ("+" ++ Protocol.difficultyName difficulty))
                        [ Easy, Medium, Hard, Master ]
                    )
                ]

          else
            text ""
        , Keyed.node "div" [ class "roster" ] (List.map (\player -> ( player.id, rosterEntry mayChange me player )) room.players)
        , if mayChange && hasPlayers room then
            Ui.button [ class "wide" ]
                Red
                (AskAll [ Start ])
                (if room.phase == Lobby then
                    "START MATCH!"

                 else
                    "PLAY AGAIN!"
                )

          else
            text ""
        ]


rosterEntry : Bool -> Player -> Player -> Html Msg
rosterEntry mayRemove me player =
    div [ class "roster-entry" ]
        [ div [ class "inline" ]
            [ if player.id == me.id then
                strong [] [ text player.name ]

              else
                text player.name
            , hostBadge player
            , botBadge player
            , if player.status == Spectating then
                Ui.badge "purple" "SPEC"

              else
                text ""
            ]
        , if mayRemove && player.id /= me.id then
            Ui.smallButton Neutral
                (Ask (Kick player.id))
                (if player.bot == Nothing then
                    "KICK"

                 else
                    "DEL"
                )

          else
            text ""
        ]
