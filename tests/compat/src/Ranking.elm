module Ranking exposing (score)

import Dict
import Dict.Extra as Extra
import Set


score : Int -> Int
score n =
    let
        labels =
            Dict.fromList [ ( 2, "apple" ), ( 10, "pear" ), ( 1, "banana" ) ]

        byName =
            Extra.invert labels

        byId =
            Extra.mapKeys String.fromInt labels

        lengths =
            Set.map String.length (Set.fromList (Dict.keys byName))
    in
    case ( Dict.get (String.fromInt n) byId, Set.toList lengths ) of
        ( Just label, [ 4, 5, 6 ] ) ->
            Maybe.withDefault -1 (Dict.get label byName)

        _ ->
            -1
