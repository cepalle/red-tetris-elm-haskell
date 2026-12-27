module SettingsTest exposing (suite)

import Expect
import Json.Decode as Decode
import Protocol exposing (Action(..))
import Settings exposing (OpponentView(..), Settings)
import Test exposing (Test, describe, test)


customised : Settings
customised =
    let
        default =
            Settings.default
    in
    { default | delayedShift = 90, repeatRate = 0, opponents = Boards, scanlines = True, music = False, soundVolume = 0.1 }
        |> Settings.bind Hold "KeyV"


suite : Test
suite =
    describe "Settings"
        [ test "survive being saved and loaded" <|
            \_ ->
                Settings.encode customised
                    |> Decode.decodeValue Settings.decoder
                    |> Expect.equal (Ok customised)
        , test "missing or unreadable parts get their defaults" <|
            \_ ->
                """{ "delayedShift": "soon", "music": false }"""
                    |> Decode.decodeString Settings.decoder
                    |> Expect.equal
                        (let
                            default =
                                Settings.default
                         in
                         Ok { default | music = False }
                        )
        , test "a key taken from another action is swapped, never lost" <|
            \_ ->
                Settings.default
                    |> Settings.bind MoveLeft "Space"
                    |> Expect.all
                        [ Settings.codeFor MoveLeft >> Expect.equal "Space"
                        , Settings.codeFor HardDrop >> Expect.equal "ArrowLeft"
                        , \settings -> Settings.actionFor settings "Space" |> Expect.equal (Just MoveLeft)
                        ]
        , test "the extra keys work, unless the player gave them another use" <|
            \_ ->
                Expect.all
                    [ \_ -> Settings.actionFor Settings.default "ShiftLeft" |> Expect.equal (Just Hold)
                    , \_ ->
                        Settings.actionFor (Settings.bind MoveLeft "KeyS" Settings.default) "KeyS"
                            |> Expect.equal (Just MoveLeft)
                    ]
                    ()
        ]
