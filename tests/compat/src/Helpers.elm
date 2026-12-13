module Helpers exposing (score)

import Basics.Extra as Extra


difference : Int -> Int -> Int
difference x y =
    x - y


join : ( Int, Int ) -> Int
join ( x, y ) =
    x * 10 + y


score : Int -> Int
score input =
    let
        clipped =
            input |> Extra.atLeast -100 |> Extra.atMost 100

        delta =
            Extra.uncurry (Extra.flip difference) (Extra.swap ( clipped, 2 ))

        joined =
            Extra.curry join delta 2

        quotient =
            Extra.safeIntegerDivide joined clipped |> Maybe.withDefault 0

        fraction =
            Extra.fractionalModBy 5 (toFloat delta + 0.75)
                |> Extra.atMost 3.5
    in
    if Extra.isSafeInteger input && Extra.atLeast "a" "Z" == "a" then
        quotient + round fraction

    else
        -1
