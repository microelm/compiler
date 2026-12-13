module Elm.Kernel.Parser exposing (chompBase10, consumeBase, consumeBase16, findSubString, isAsciiCode, isSubChar, isSubString)

{-| Private implementation for elm/parser 1.1.0, compiled to Wasm like the
package itself. Offsets count UTF-16 units, columns count characters.
-}


at : Int -> String -> Maybe Char
at offset source =
    String.slice offset (offset + 2) source |> String.uncons |> Maybe.map Tuple.first


width : Char -> Int
width char =
    if Char.toCode char > 65535 then
        2

    else
        1


isAsciiCode : Int -> Int -> String -> Bool
isAsciiCode code offset source =
    case at offset source of
        Just char ->
            Char.toCode char == code

        Nothing ->
            False


isSubChar : (Char -> Bool) -> Int -> String -> Int
isSubChar predicate offset source =
    case at offset source of
        Just char ->
            if not (predicate char) then
                -1

            else if char == '\n' then
                -2

            else
                offset + width char

        Nothing ->
            -1


digit : Int -> Int
digit code =
    if code >= 48 && code <= 57 then
        code - 48

    else if code >= 65 && code <= 70 then
        code - 55

    else if code >= 97 && code <= 102 then
        code - 87

    else
        16


consume : Int -> Int -> String -> Int -> ( Int, Int )
consume base offset source value =
    case at offset source of
        Just char ->
            let
                next = digit (Char.toCode char)
            in
            if next < base then
                consume base (offset + 1) source (value * base + next)

            else
                ( offset, value )

        Nothing ->
            ( offset, value )


consumeBase : Int -> Int -> String -> ( Int, Int )
consumeBase base offset source =
    consume base offset source 0


consumeBase16 : Int -> String -> ( Int, Int )
consumeBase16 offset source =
    consumeBase 16 offset source


chompBase10 : Int -> String -> Int
chompBase10 offset source =
    Tuple.first (consumeBase 10 offset source)


advance : Int -> Int -> Int -> Int -> String -> ( Int, Int, Int )
advance end offset row col source =
    if offset >= end then
        ( end, row, col )

    else
        case at offset source of
            Just char ->
                if char == '\n' then
                    advance end (offset + 1) (row + 1) 1 source

                else
                    advance end (offset + width char) row (col + 1) source

            Nothing ->
                ( -1, row, col )


isSubString : String -> Int -> Int -> Int -> String -> ( Int, Int, Int )
isSubString needle offset row col source =
    let
        end = offset + String.length needle
    in
    if String.slice offset end source == needle then
        advance end offset row col source

    else
        ( -1, row, col )


findSubString : String -> Int -> Int -> Int -> String -> ( Int, Int, Int )
findSubString needle offset row col source =
    case List.head (String.indexes needle (String.dropLeft offset source)) of
        Just index ->
            -- elm/parser returns the start offset but reports the position
            -- after the delimiter, even if a subsequent token consumes it.
            let
                start = offset + index
                ( _, nextRow, nextCol ) = advance (start + String.length needle) offset row col source
            in
            ( start, nextRow, nextCol )

        Nothing ->
            let
                ( _, finalRow, finalCol ) = advance (String.length source) offset row col source
            in
            ( -1, finalRow, finalCol )
