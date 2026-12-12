module Example exposing (score, rank)

import Array
import Maybe.Extra as Extra
import Ranking


rank : Int -> Int
rank n =
    Ranking.score n


score : Int -> Int
score n =
    let
        values =
            Array.fromList [ Extra.filter (\x -> x >= 0) (Just n), Extra.andMap (Just 1) (Just (\x -> x + 1)) ]
    in
    Extra.combineArray values
        |> Maybe.map (Array.foldl (\x total -> x + total) 0)
        |> Maybe.withDefault -1
