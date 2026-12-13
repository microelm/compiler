module Parsing exposing (advanced, locate, point, total)

import Parser as P exposing ((|.), (|=))
import Parser.Advanced as A


number : P.Parser Int
number =
    P.number
        { int = Just identity
        , hex = Just identity
        , binary = Just identity
        , octal = Just identity
        , float = Just round
        }


total : String -> Int
total text =
    let
        values =
            P.sequence
                { start = "[", end = "]", separator = ","
                , spaces = P.spaces, item = number, trailing = P.Optional
                }
    in
    P.run (P.succeed List.sum |= values |. P.end) text
        |> Result.withDefault -1


locate : String -> Int
locate text =
    let
        position : Int -> Int -> Int -> Int
        position row col offset =
            row * 10000 + col * 100 + offset

        parser =
            P.succeed position
                |. P.chompWhile Char.isAlpha
                |. P.symbol ":"
                |. P.chompUntil "!"
                |. P.symbol "!"
                |= P.getRow
                |= P.getCol
                |= P.getOffset
    in
    case P.run parser text of
        Ok value ->
            value

        Err (first :: _) ->
            0 - (first.row * 100 + first.col)

        Err [] ->
            -1


type Point
    = Point Int Int


point : String -> Int
point text =
    let
        parser =
            P.succeed Point
                |= P.int
                |. P.symbol ","
                |= P.int
                |. P.end
    in
    case P.run parser text of
        Ok (Point x y) ->
            10 * x + y

        Err _ ->
            -1


advanced : String -> Int
advanced text =
    A.run (A.int "expected" "invalid") text |> Result.withDefault -1
