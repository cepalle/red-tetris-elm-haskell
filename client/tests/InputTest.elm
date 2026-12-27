module InputTest exposing (suite)

import Expect
import Fuzz
import Input exposing (Held)
import Protocol exposing (Action(..))
import Test exposing (Test, describe, fuzz, test)


handling : { delayedShift : Int, repeatRate : Int, softDropRate : Int }
handling =
    { delayedShift = 150, repeatRate = 30, softDropRate = 50 }


{-| Let time pass in steps, collecting every move made.
-}
after : List Float -> Held -> List Action
after steps held =
    List.foldl
        (\step ( current, moves ) ->
            Input.advance handling step current |> Tuple.mapSecond ((++) moves)
        )
        ( held, [] )
        steps
        |> Tuple.second


suite : Test
suite =
    describe "Input"
        [ test "a direction repeats only after the delay, then at a fixed rate" <|
            \_ ->
                Input.nothingHeld
                    |> Input.press handling MoveLeft
                    |> Expect.all
                        [ after [ 149 ] >> Expect.equal []
                        , after [ 150 ] >> Expect.equal [ MoveLeft ]
                        , after [ 150, 30, 30 ] >> Expect.equal [ MoveLeft, MoveLeft, MoveLeft ]
                        ]
        , fuzz (Fuzz.listOfLengthBetween 1 60 (Fuzz.floatRange 1 50)) "the frame rate doesn't matter" <|
            \steps ->
                let
                    held =
                        Input.nothingHeld |> Input.press handling MoveRight |> Input.press handling SoftDrop

                    count action =
                        List.filter ((==) action) >> List.length

                    -- Rounding may tip a move over into the next frame
                    close a b =
                        abs (a - b) |> Expect.atMost 1
                in
                Expect.all
                    [ \_ -> close (count MoveRight (after steps held)) (count MoveRight (after [ List.sum steps ] held))
                    , \_ -> close (count SoftDrop (after steps held)) (count SoftDrop (after [ List.sum steps ] held))
                    ]
                    ()
        , test "the last direction pressed wins, and gives way when released" <|
            \_ ->
                let
                    both =
                        Input.nothingHeld |> Input.press handling MoveLeft |> Input.press handling MoveRight
                in
                Expect.all
                    [ \_ -> after [ 150 ] both |> Expect.equal [ MoveRight ]
                    , \_ -> both |> Input.release handling MoveRight |> after [ 149 ] |> Expect.equal []
                    , \_ -> both |> Input.release handling MoveRight |> after [ 150 ] |> Expect.equal [ MoveLeft ]
                    ]
                    ()
        , test "a repeat rate of zero crosses the whole board at once" <|
            \_ ->
                Input.nothingHeld
                    |> Input.press { handling | repeatRate = 0 } MoveLeft
                    |> Input.advance { handling | repeatRate = 0 } 150
                    |> Tuple.second
                    |> Expect.equal (List.repeat 9 MoveLeft)
        , test "rotations and hard drops don't repeat" <|
            \_ ->
                List.foldl (Input.press handling) Input.nothingHeld [ RotateClockwise, HardDrop, Hold ]
                    |> Input.isHolding
                    |> Expect.equal False
        ]
