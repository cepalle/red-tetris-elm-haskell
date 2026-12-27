module View.Home exposing (view)

import Html exposing (Html, code, div, form, h1, h2, input, label, p, span, strong, text)
import Html.Attributes exposing (attribute, autofocus, class, classList, disabled, for, id, maxlength, placeholder, type_, value)
import Html.Events exposing (onInput, onSubmit)
import Model exposing (Form, Model, Msg(..), Panel(..))
import Protocol exposing (Mode(..), Summary)
import View.Board as Board
import View.Ui as Ui exposing (Look(..))


view : Model -> Html Msg
view model =
    div [ class "home" ]
        [ marquee
        , Ui.problem { dismiss = ProblemDismissed } model.problem
        , div [ class "home-columns" ]
            [ div [ class "panel stack" ]
                [ h2 [ class "arcade cyan-text" ] [ text "ENTER ARENA" ]
                , entrance model.form
                , quickPlay
                ]
            , div [ class "panel stack" ] (roomBrowser model.rooms)
            ]
        ]


marquee : Html Msg
marquee =
    div [ class "panel marquee" ]
        [ div [ class "marquee-line" ]
            [ Board.preview 13 (Just 'T')
            , h1 [ class "arcade" ] [ text "RED TETRIS V3" ]
            , Board.preview 13 (Just 'I')
            ]
        , div [ class "marquee-line" ]
            [ Ui.badge "red" "RETRO SPACE-ARCADE"
            , Ui.badge "blue" "SRS + T-SPIN + 7-BAG"
            , Ui.badge "gold" "MULTIPLAYER & AI BOTS"
            , Ui.smallButton Neutral (PanelChanged Open) "⚙ SETTINGS"
            ]
        ]


entrance : Form -> Html Msg
entrance fields =
    let
        valid =
            Protocol.parseName fields.room /= Nothing && Protocol.parseName fields.player /= Nothing
    in
    form [ class "stack tight", onSubmit FormSubmitted ]
        [ div []
            [ label [ class "caption", for "room" ] [ text "# ROOM NAME" ]
            , input
                [ id "room"
                , class "field"
                , maxlength 16
                , placeholder "arena"
                , value fields.room
                , onInput (\room -> FormChanged { fields | room = room })
                ]
                []
            ]
        , div []
            [ label [ class "caption", for "player" ] [ text "[ PLAYER NAME ]" ]
            , input
                [ id "player"
                , class "field"
                , maxlength 16
                , placeholder "Your handle (2-16 chars)"
                , attribute "autocomplete" "nickname"
                , autofocus True
                , value fields.player
                , onInput (\player -> FormChanged { fields | player = player })
                ]
                []
            ]
        , Ui.checkbox
            { on = fields.spectate
            , enabled = True
            , toggle = \spectate -> FormChanged { fields | spectate = spectate }
            }
            "Join as Spectator (watch only)"
        , if valid then
            text ""

          else
            p [ class "hint warning" ]
                [ text "Names require 2–16 chars: letters, digits, "
                , code [] [ text "_" ]
                , text " or "
                , code [] [ text "-" ]
                , text "."
                ]
        , Html.button [ type_ "submit", class "button red wide", disabled (not valid) ]
            [ text
                (if fields.spectate then
                    "WATCH ROOM"

                 else
                    "JOIN / CREATE ROOM"
                )
            ]
        ]


quickPlay : Html Msg
quickPlay =
    div [ class "subpanel stack tight" ]
        [ div [ class "arcade heading gold-text" ] [ text "QUICK PLAY (INSTANT START)" ]
        , div [ class "thirds" ]
            [ Ui.smallButton Cyan (QuickPlay Battle) "SOLO VS BOT"
            , Ui.smallButton Green (QuickPlay Sprint) "SPRINT 40L"
            , Ui.smallButton Neutral (QuickPlay Marathon) "MARATHON"
            ]
        ]


roomBrowser : List Summary -> List (Html Msg)
roomBrowser rooms =
    [ div [ class "spread" ]
        [ h2 [ class "arcade red-text" ] [ text ("ACTIVE ROOMS (" ++ String.fromInt (List.length rooms) ++ ")") ]
        , span [ class "hint" ] [ text "LIVE" ]
        ]
    , if List.isEmpty rooms then
        div [ class "subpanel no-rooms" ]
            [ p [] [ text "No active rooms right now." ]
            , p [] [ text "Create one on the left or hit ", strong [] [ text "SOLO VS BOT" ], text "!" ]
            ]

      else
        div [ class "stack tight room-list" ] (List.map listedRoom rooms)
    , p [ class "hint bottom" ]
        [ text "Tip: Share direct URLs like "
        , code [] [ text "/#arena[Player1]" ]
        , text " to jump straight into a room."
        ]
    ]


listedRoom : Summary -> Html Msg
listedRoom room =
    let
        busy =
            List.member room.phase [ "playing", "countdown" ]

        bots =
            List.length room.players - room.humans
    in
    div [ class "subpanel stack tight" ]
        [ div [ class "spread" ]
            [ div [ class "inline" ]
                [ span [ class "arcade heading" ] [ text ("#" ++ room.name) ]
                , Ui.badge "blue" (Protocol.modeName room.mode)
                , span [ classList [ ( "badge", True ), ( "red", busy ), ( "green", not busy ) ] ] [ text room.phase ]
                ]
            , span [ class "hint" ]
                [ text
                    (String.fromInt room.humans
                        ++ "H"
                        ++ (if bots > 0 then
                                " + " ++ String.fromInt bots ++ "BOT"

                            else
                                ""
                           )
                    )
                ]
            ]
        , div [ class "inline" ] (List.map (\name -> span [ class "chip" ] [ text name ]) room.players)
        , div [ class "inline end" ]
            [ Ui.smallButton Neutral (RoomPicked { name = room.name, spectate = True }) "SPECTATE"
            , Ui.smallButton Cyan (RoomPicked { name = room.name, spectate = False }) "JOIN"
            ]
        ]
