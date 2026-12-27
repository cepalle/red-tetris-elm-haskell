module Input exposing
    ( Handling
    , Held
    , advance
    , isHolding
    , nothingHeld
    , press
    , release
    )

{-| What holding a key down does.

A direction key moves once when pressed, then repeats after a delay (DAS) at a
fixed rate (ARR). Soft drop repeats right away. All times are in milliseconds.

-}

import Protocol exposing (Action(..))


type alias Handling a =
    { a
        | delayedShift : Int
        , repeatRate : Int
        , softDropRate : Int
    }


{-| The held keys that repeat, most recently pressed first, each with the time
left until it does.
-}
type Held
    = Held { sideways : List ( Action, Float ), down : Maybe Float }


nothingHeld : Held
nothingHeld =
    Held { sideways = [], down = Nothing }


isHolding : Held -> Bool
isHolding held =
    held /= nothingHeld


press : Handling a -> Action -> Held -> Held
press handling action (Held held) =
    if isSideways action then
        Held { held | sideways = ( action, toFloat handling.delayedShift ) :: without action held.sideways }

    else if action == SoftDrop then
        Held { held | down = Just (interval handling.softDropRate) }

    else
        Held held


{-| Releasing one direction gives way to the other if that is still held, with
its delay starting over.
-}
release : Handling a -> Action -> Held -> Held
release handling action (Held held) =
    if isSideways action then
        Held
            { held
                | sideways =
                    List.map (Tuple.mapSecond (always (toFloat handling.delayedShift))) (without action held.sideways)
            }

    else if action == SoftDrop then
        Held { held | down = Nothing }

    else
        Held held


{-| Let time pass, and find out which actions repeat.
-}
advance : Handling a -> Float -> Held -> ( Held, List Action )
advance handling elapsed (Held held) =
    let
        ( sideways, slides ) =
            case held.sideways of
                ( action, wait ) :: others ->
                    if handling.repeatRate == 0 then
                        -- Instant: enough to cross the board, again and again
                        -- in case the way was blocked.
                        let
                            ( left, bursts ) =
                                countdown 50 (wait - elapsed)
                        in
                        ( ( action, left ) :: others, List.repeat (9 * min 1 bursts) action )

                    else
                        let
                            ( left, count ) =
                                countdown (toFloat handling.repeatRate) (wait - elapsed)
                        in
                        ( ( action, left ) :: others, List.repeat count action )

                [] ->
                    ( [], [] )

        ( down, drops ) =
            case held.down of
                Just wait ->
                    countdown (interval handling.softDropRate) (wait - elapsed)
                        |> Tuple.mapBoth Just (\count -> List.repeat count SoftDrop)

                Nothing ->
                    ( Nothing, [] )
    in
    ( Held { sideways = sideways, down = down }, slides ++ drops )


{-| How many times something came due, and the time left until the next.
-}
countdown : Float -> Float -> ( Float, Int )
countdown every left =
    if left > 0 then
        ( left, 0 )

    else
        countdown every (left + every) |> Tuple.mapSecond ((+) 1)


interval : Int -> Float
interval =
    toFloat >> max 12


isSideways : Action -> Bool
isSideways action =
    action == MoveLeft || action == MoveRight


without : Action -> List ( Action, a ) -> List ( Action, a )
without action =
    List.filter (\( held, _ ) -> held /= action)
