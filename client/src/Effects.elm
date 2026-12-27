module Effects exposing
    ( Callout
    , Effects
    , Particle
    , advance
    , init
    , isActive
    , trigger
    )

{-| Particles, floating captions and screen shake. Positions are in board
squares, so nothing here depends on how large the board is drawn.
-}

import Protocol exposing (ClearStyle(..), Fx(..))
import Random exposing (Generator)


type alias Effects =
    { particles : List Particle
    , callouts : List Callout
    , -- How often the board has shaken; the view restarts its animation
      -- whenever this changes.
      shakes : Int
    , nextId : Int
    , seed : Random.Seed
    }


type alias Particle =
    { x : Float
    , y : Float
    , dx : Float
    , dy : Float
    , size : Float
    , color : String
    , age : Float
    , lifetime : Float
    }


type alias Callout =
    { id : Int
    , title : String
    , details : List String
    , color : String
    , age : Float
    }


init : Int -> Effects
init seed =
    { particles = []
    , callouts = []
    , shakes = 0
    , nextId = 0
    , seed = Random.initialSeed seed
    }


{-| Whether there is anything left to animate.
-}
isActive : Effects -> Bool
isActive effects =
    not (List.isEmpty effects.particles && List.isEmpty effects.callouts)


advance : Float -> Effects -> Effects
advance milliseconds effects =
    let
        seconds =
            milliseconds / 1000

        fly p =
            { p
                | x = p.x + p.dx * seconds
                , y = p.y + p.dy * seconds
                , dy = p.dy + 13 * seconds
                , age = p.age + seconds
            }

        float c =
            { c | age = c.age + seconds }
    in
    { effects
        | particles = effects.particles |> List.map fly |> List.filter (\p -> p.age < p.lifetime)
        , callouts = effects.callouts |> List.map float |> List.filter (\c -> c.age < 1.15)
    }


{-| Dramatise some events on a board with this many rows.
-}
trigger : { rows : Int, shake : Bool } -> List Fx -> Effects -> Effects
trigger config events effects =
    let
        ( particles, seed ) =
            Random.step (Random.map List.concat (sequence (List.map (burst config.rows) events))) effects.seed

        callouts =
            List.filterMap callout events
                |> List.indexedMap (\index make -> make (effects.nextId + index))
    in
    { effects
        | particles = particles ++ effects.particles
        , callouts = effects.callouts ++ callouts
        , shakes =
            if config.shake && List.any isHeavy events then
                effects.shakes + 1

            else
                effects.shakes
        , nextId = effects.nextId + List.length callouts
        , seed = seed
    }


isHeavy : Fx -> Bool
isHeavy fx =
    case fx of
        HardDropped ->
            True

        GarbageLanded _ ->
            True

        Cleared clear ->
            clear.style /= Plain

        _ ->
            False


callout : Fx -> Maybe (Int -> Callout)
callout fx =
    let
        say color title details id =
            { id = id, title = title, details = details, color = color, age = 0 }
    in
    case fx of
        Cleared clear ->
            Just
                (say (clearColor clear.style)
                    clear.label
                    (List.filterMap identity
                        [ when clear.backToBack "BACK-TO-BACK"
                        , when (clear.combo > 0) ("COMBO x" ++ String.fromInt clear.combo)
                        , when (clear.attack > 0) ("+" ++ String.fromInt clear.attack ++ " GARBAGE")
                        ]
                    )
                )

        HardDropped ->
            Nothing

        GarbageLanded lines ->
            Just (say "#f87171" ("+" ++ String.fromInt lines ++ " GARBAGE") [])

        LevelUp level ->
            Just (say "#4ade80" ("LEVEL " ++ String.fromInt level) [])

        KnockedOut label ->
            Just (say "#f8fafc" label [])

        Victory label ->
            Just (say "#f8fafc" label [])


when : Bool -> a -> Maybe a
when condition value =
    if condition then
        Just value

    else
        Nothing


clearColor : ClearStyle -> String
clearColor style =
    case style of
        Plain ->
            "#f8fafc"

        Tetris ->
            "#22d3ee"

        Spin ->
            "#c084fc"

        Perfect ->
            "#fde047"


burst : Int -> Fx -> Generator (List Particle)
burst rows fx =
    case fx of
        Cleared clear ->
            clear.rows
                |> List.map (\row -> Random.list 18 (spark (toFloat row + 0.5)))
                |> sequence
                |> Random.map List.concat

        HardDropped ->
            Random.list 6 (dust (toFloat rows * 0.75))

        _ ->
            Random.constant []


spark : Float -> Generator Particle
spark y =
    Random.map5
        (\x ( dx, dy ) size color lifetime -> Particle x y dx dy size color 0 lifetime)
        (Random.float 0 10)
        (Random.pair (Random.float -3.75 3.75) (Random.float -7.5 -1.7))
        (Random.float 0.12 0.26)
        (Random.uniform "#67e8f9" [ "#fde047", "#f87171", "#c084fc", "#4ade80", "#ffffff" ])
        (Random.float 0.45 0.8)


dust : Float -> Generator Particle
dust y =
    Random.map2
        (\x ( dx, dy ) -> Particle x y dx dy 0.12 "#cbd5e1" 0 0.28)
        (Random.float 2.5 7.5)
        (Random.pair (Random.float -1.5 1.5) (Random.float -2.5 -0.8))


sequence : List (Generator a) -> Generator (List a)
sequence =
    List.foldr (Random.map2 (::)) (Random.constant [])
