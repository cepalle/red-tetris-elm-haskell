module View.Settings exposing (view)

import Html exposing (Html, div, h2, label, span, text)
import Html.Attributes exposing (class)
import Html.Events exposing (on)
import Json.Decode as Decode
import Model exposing (Msg(..), Panel(..))
import Protocol exposing (Action(..))
import Settings exposing (OpponentView(..), Settings)
import View.Ui as Ui exposing (Look(..))


view : Panel -> Settings -> Html Msg
view panel settings =
    case panel of
        Closed ->
            text ""

        Open ->
            dialog Nothing settings

        Rebinding action ->
            dialog (Just action) settings


dialog : Maybe Action -> Settings -> Html Msg
dialog rebinding settings =
    let
        toggle on change =
            Ui.checkbox { on = on, enabled = True, toggle = change >> SettingsChanged }
    in
    div [ class "backdrop", onClickItself (PanelChanged Closed) ]
        [ div [ class "panel stack dialog" ]
            [ div [ class "spread" ]
                [ h2 [ class "arcade cyan-text" ] [ text "SETTINGS & CONTROLS" ]
                , Ui.smallButton Neutral (PanelChanged Closed) "CLOSE"
                ]
            , section "HANDLING (DAS / ARR / SDF)"
                [ rate ("DAS (Auto-Shift Delay): " ++ milliseconds settings.delayedShift)
                    { value = settings.delayedShift, min = 60, max = 300, step = 5 }
                    (\value -> { settings | delayedShift = value })
                , rate
                    ("ARR (Auto-Repeat Rate): "
                        ++ (if settings.repeatRate == 0 then
                                "INSTANT"

                            else
                                milliseconds settings.repeatRate
                           )
                    )
                    { value = settings.repeatRate, min = 0, max = 80, step = 2 }
                    (\value -> { settings | repeatRate = value })
                , rate ("SDF (Soft Drop Interval): " ++ milliseconds settings.softDropRate)
                    { value = settings.softDropRate, min = 15, max = 90, step = 5 }
                    (\value -> { settings | softDropRate = value })
                ]
            , section "AUDIO & VISUALS"
                [ div [ class "halves" ]
                    [ toggle settings.music (\on -> { settings | music = on }) "Chiptune Music"
                    , toggle settings.sound (\on -> { settings | sound = on }) "Sound FX"
                    , toggle settings.ghost (\on -> { settings | ghost = on }) "Ghost Piece"
                    , toggle settings.shake (\on -> { settings | shake = on }) "Screen Shake"
                    , toggle settings.scanlines (\on -> { settings | scanlines = on }) "CRT Scanlines"
                    , label [ class "inline nowrap" ]
                        [ text "Opponents:"
                        , Ui.choice
                            { value = settings.opponents
                            , options = [ ( Spectrum, "Red Spectrum" ), ( Boards, "Color Boards" ) ]
                            , enabled = True
                            , pick = \opponents -> SettingsChanged { settings | opponents = opponents }
                            }
                        ]
                    ]
                , volume "Music Volume" settings.musicVolume (\value -> { settings | musicVolume = value })
                , volume "SFX Volume" settings.soundVolume (\value -> { settings | soundVolume = value })
                ]
            , div [ class "subpanel stack tight" ]
                [ div [ class "spread" ]
                    [ span [ class "arcade heading gold-text" ] [ text "KEY BINDINGS" ]
                    , span [ class "hint" ] [ text "Also active: X=CW, S/Shift=Hold" ]
                    ]
                , div [ class "halves" ] (List.map (keyBinding rebinding settings) actions)
                ]
            , div [ class "spread" ]
                [ Ui.smallButton Neutral (SettingsChanged Settings.default) "RESET DEFAULTS"
                , Ui.button [] Cyan (PanelChanged Closed) "DONE"
                ]
            ]
        ]


{-| React to clicks on the backdrop but not on the dialog inside it.

Stopping the propagation of the latter would be a trap: Elm then renders in the
middle of the click, which puts checkboxes back before their change is reported.

-}
onClickItself : msg -> Html.Attribute msg
onClickItself msg =
    Decode.at [ "target", "className" ] Decode.string
        |> Decode.andThen
            (\name ->
                if name == "backdrop" then
                    Decode.succeed msg

                else
                    Decode.fail "inside"
            )
        |> on "click"


section : String -> List (Html msg) -> Html msg
section title content =
    div [ class "subpanel stack tight" ]
        (div [ class "arcade heading gold-text" ] [ text title ] :: content)


rate : String -> { value : Int, min : Float, max : Float, step : Float } -> (Int -> Settings) -> Html Msg
rate caption range change =
    label [ class "spread" ]
        [ span [] [ text caption ]
        , Ui.slider
            { value = toFloat range.value
            , min = range.min
            , max = range.max
            , step = range.step
            , enabled = True
            , slide = round >> change >> SettingsChanged
            }
        ]


volume : String -> Float -> (Float -> Settings) -> Html Msg
volume caption value change =
    label [ class "spread" ]
        [ span [] [ text (caption ++ ": " ++ String.fromInt (round (value * 100)) ++ "%") ]
        , Ui.slider { value = value, min = 0, max = 1, step = 0.05, enabled = True, slide = change >> SettingsChanged }
        ]


milliseconds : Int -> String
milliseconds value =
    String.fromInt value ++ " ms"


keyBinding : Maybe Action -> Settings -> ( Action, String ) -> Html Msg
keyBinding rebinding settings ( action, caption ) =
    div [ class "key-binding" ]
        [ span [] [ text caption ]
        , if rebinding == Just action then
            Ui.smallButton Red (PanelChanged Open) "PRESS KEY..."

          else
            Ui.smallButton Neutral (PanelChanged (Rebinding action)) (Settings.codeFor action settings)
        ]


actions : List ( Action, String )
actions =
    [ ( MoveLeft, "Move Left" )
    , ( MoveRight, "Move Right" )
    , ( SoftDrop, "Soft Drop" )
    , ( HardDrop, "Hard Drop" )
    , ( RotateClockwise, "Rotate CW" )
    , ( RotateCounterClockwise, "Rotate CCW" )
    , ( RotateHalf, "Rotate 180°" )
    , ( Hold, "Hold Piece" )
    ]
