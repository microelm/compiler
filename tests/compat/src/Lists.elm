module Lists exposing (score)

import List.Extra as Extra


score : Int -> Int
score n =
    let
        values =
            [ n, 2, n, 1, 2 ]

        names =
            List.map String.fromInt values

        rows =
            List.indexedMap (\i name -> { key = name, position = i }) names

        uniqueRows =
            Extra.uniqueBy .key rows

        groups =
            Extra.gatherEqualsBy .key rows

        frequencies =
            Extra.frequencies names

        sorted =
            Extra.stableSortWith (\a b -> compare a.key b.key) rows
    in
    if not (Extra.isPermutationOf names (List.reverse names)) then
        -1

    else if Extra.stripPrefix [ n, 2 ] values /= Just [ n, 1, 2 ] then
        -2

    else if Extra.unique names /= List.map .key uniqueRows then
        -3

    else if List.length groups /= List.length frequencies then
        -4

    else
        List.sum (Extra.elemIndices n values)
            + 10 * List.sum (List.map .position uniqueRows)
            + 100 * List.sum (List.indexedMap (\i row -> i * row.position) sorted)
            + 10000 * List.length (Extra.group values)
