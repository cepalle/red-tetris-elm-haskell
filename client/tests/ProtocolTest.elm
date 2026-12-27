module ProtocolTest exposing (suite)

import Expect
import Json.Decode as Decode
import Json.Encode as Encode
import Protocol exposing (..)
import Test exposing (Test, describe, test)


suite : Test
suite =
    describe "Protocol"
        [ test "reads a real picture of a match" <|
            \_ ->
                case Decode.decodeString Protocol.serverMessage recorded of
                    Ok (State room) ->
                        Expect.all
                            [ .name >> Expect.equal "cap"
                            , .phase >> Expect.equal Playing
                            , .options >> Expect.equal { mode = Battle, startLevel = 1, garbage = Holes, targeting = Everyone, groundResizer = False }
                            , .players >> List.map .bot >> Expect.equal [ Nothing, Just Master ]
                            , .players >> List.map .status >> Expect.equal [ InPlay, InPlay ]
                            , .players >> List.concatMap .fx >> List.length >> Expect.equal 1
                            , .players >> List.filterMap .game >> List.concatMap .incoming >> List.length >> Expect.equal 1
                            ]
                            room

                    other ->
                        Expect.fail ("Got " ++ Debug.toString other)
        , test "turns requests into the server's format" <|
            \_ ->
                [ Join { room = "arena", player = "Al", spectate = True }
                , SetOptions [ SetMode Sprint, SetGarbage NoGarbage ]
                , AddBot Hard
                , Move RotateHalf
                ]
                    |> List.map (Protocol.encodeRequest >> Encode.encode 0)
                    |> Expect.equal
                        [ """{"type":"join","room":"arena","player":"Al","spectate":true}"""
                        , """{"type":"options","mode":"sprint","garbage":"off"}"""
                        , """{"type":"addBot","difficulty":"hard"}"""
                        , """{"type":"move","action":"180"}"""
                        ]
        , test "accepts the same names as the server" <|
            \_ ->
                [ "a", "Alice Bob", "élan", "abcdefghijklmnopq", "", " ab ", "abcdefghijklmnop", "Al-1_" ]
                    |> List.filterMap Protocol.parseName
                    |> Expect.equal [ "ab", "abcdefghijklmnop", "Al-1_" ]
        ]


{-| Sent by the server during a match against a bot, with the boards cut short.
-}
recorded : String
recorded =
    """
    {
      "countdown": 0,
      "elapsed": 3000,
      "name": "cap",
      "options": {
        "garbage": "holes",
        "groundResizer": false,
        "mode": "battle",
        "startLevel": 1,
        "targeting": "all"
      },
      "phase": "playing",
      "players": [
        {
          "bot": null,
          "fx": {
            "events": [],
            "serial": 0
          },
          "game": {
            "attackPerMinute": 0,
            "backToBack": false,
            "board": [
              "..........",
              "..........",
              "..........",
              ".........."
            ],
            "canHold": true,
            "cells": [
              [4, 2],
              [5, 2],
              [4, 3],
              [5, 3]
            ],
            "combo": 0,
            "finishedAt": null,
            "ghost": [
              [4, 18],
              [5, 18],
              [4, 19],
              [5, 19]
            ],
            "hold": null,
            "incoming": [
              {
                "delay": 500,
                "lines": 2
              }
            ],
            "level": 1,
            "lines": 0,
            "next": "JIZTL",
            "piece": "O",
            "piecesPerSecond": 0,
            "score": 0,
            "spectrum": [ 0, 0, 0, 0, 0, 0, 0, 0, 0, 0 ]
          },
          "host": true,
          "id": "player-5",
          "name": "Cap",
          "status": "playing",
          "wins": 0
        },
        {
          "bot": "master",
          "fx": {
            "events": [
              {
                "attack": 2,
                "backToBack": false,
                "combo": 0,
                "label": "TRIPLE",
                "lines": 3,
                "rows": [
                  17,
                  18,
                  19
                ],
                "style": "plain",
                "type": "clear"
              }
            ],
            "serial": 17
          },
          "game": {
            "attackPerMinute": 40,
            "backToBack": false,
            "board": [
              "....SZZ...",
              "..OOSSLLL.",
              "..OOTSLOO.",
              "IZZTTTJOO."
            ],
            "canHold": true,
            "cells": [],
            "combo": 0,
            "finishedAt": null,
            "ghost": [
              [4, 13],
              [3, 14],
              [4, 14],
              [5, 14]
            ],
            "hold": "Z",
            "incoming": [],
            "level": 1,
            "lines": 4,
            "next": "LJSZO",
            "piece": "T",
            "piecesPerSecond": 5.67,
            "score": 1192,
            "spectrum": [ 1, 1, 3, 3, 5, 5, 4, 3, 3, 0 ]
          },
          "host": false,
          "id": "bot-2",
          "name": "BOT-MAS-1",
          "status": "playing",
          "wins": 0
        }
      ],
      "rows": 20,
      "type": "state",
      "winner": null
    }
    """
