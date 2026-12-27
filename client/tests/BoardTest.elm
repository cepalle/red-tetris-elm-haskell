module BoardTest exposing (suite)

import Expect
import Html
import Protocol exposing (Game)
import Test exposing (Test, describe, test)
import Test.Html.Query as Query
import Test.Html.Selector as Selector
import View.Board as Board


game : Game
game =
    { board = [ "....", "....", "Z..G" ]
    , piece = Just 'O'
    , cells = [ ( 1, 0 ), ( 2, 0 ) ]
    , ghost = [ ( 1, 2 ), ( 2, 2 ) ]
    , hold = Nothing
    , canHold = True
    , next = ""
    , incoming = []
    , score = 0
    , level = 1
    , lines = 0
    , combo = 0
    , backToBack = False
    , piecesPerSecond = 0
    , attackPerMinute = 0
    , spectrum = [ 1, 0, 0, 3 ]
    , finishedAt = Nothing
    }


suite : Test
suite =
    describe "Board"
        [ test "draws the piece and its ghost over the stack" <|
            \_ -> Board.colored { ghost = True } game |> Expect.equal [ ".OO.", "....", "ZooG" ]
        , test "the ghost is optional" <|
            \_ -> Board.colored { ghost = False } game |> Expect.equal [ ".OO.", "....", "Z..G" ]
        , test "the piece covers its own ghost" <|
            \_ ->
                Board.colored { ghost = True } { game | ghost = [ ( 1, 0 ), ( 2, 0 ) ] }
                    |> Expect.equal [ ".OO.", "....", "Z..G" ]
        , test "a silhouette only shows how high the columns are" <|
            \_ -> Board.silhouette game |> Expect.equal [ "...R", "...R", "R..R" ]
        , test "every square gets its look" <|
            \_ ->
                Html.div [] [ Board.grid 10 [ "Zo. " ] ]
                    |> Query.fromHtml
                    |> Expect.all
                        [ Query.findAll [ Selector.tag "i" ] >> Query.count (Expect.equal 4)
                        , Query.has [ Selector.class "block-Z" ]
                        , Query.has [ Selector.class "ghost-o" ]
                        , Query.has [ Selector.class "square" ]
                        ]
        ]
