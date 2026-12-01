module Wasm.Core.Bytes exposing
    ( Encoding
    , Word64
    , byte
    , bytes
    , checked
    , empty
    , finish
    , flag
    , little32
    , little64
    , name
    , optional
    , signed
    , signed64
    , sized
    , together
    , uint32
    , unsigned64
    , vector
    )

{-| Binary building blocks. Chunks cache their size, so length prefixes do not
require traversing or copying their payloads. The sink sees only checked bytes.
-}

import Bitwise


type alias Encoding =
    Result String Chunk


type Chunk
    = Chunk Int (List Part)


type Part
    = Byte Int
    | Nested Chunk


{-| An exact 64-bit bit pattern. Each half is an unsigned 32-bit integer.
-}
type alias Word64 =
    { high : Int, low : Int }


finish : (Int -> state -> state) -> state -> Encoding -> Result String state
finish addByte initial =
    let
        walk lists state =
            case lists of
                [] ->
                    state

                [] :: rest ->
                    walk rest state

                ((Byte n) :: parts) :: rest ->
                    walk (parts :: rest) (addByte n state)

                ((Nested (Chunk _ child)) :: parts) :: rest ->
                    walk (child :: parts :: rest) state
    in
    Result.map (\(Chunk _ parts) -> walk [ parts ] initial)


empty : Encoding
empty =
    Ok (Chunk 0 [])


checked : String -> Int -> Int -> Int -> (Int -> Encoding) -> Encoding
checked label minimum maximum value encode =
    if value < minimum || value > maximum then
        Err (label ++ " out of range: " ++ String.fromInt value)

    else
        encode value


byte : Int -> Encoding
byte n =
    checked "byte" 0 255 n (\v -> Ok (Chunk 1 [ Byte v ]))


bytes : List Int -> Encoding
bytes values =
    let
        collect remaining size parts =
            case remaining of
                [] ->
                    Ok (Chunk size (List.reverse parts))

                n :: rest ->
                    if n < 0 || n > 255 then
                        Err ("byte out of range: " ++ String.fromInt n)

                    else
                        collect rest (size + 1) (Byte n :: parts)
    in
    collect values 0 []


flag : Bool -> Encoding
flag enabled =
    byte
        (if enabled then
            1

         else
            0
        )


together : List Encoding -> Encoding
together encodings =
    let
        collect remaining size parts =
            case remaining of
                [] ->
                    Ok (Chunk size (List.reverse parts))

                (Err error) :: _ ->
                    Err error

                (Ok ((Chunk length _) as chunk)) :: rest ->
                    collect rest (size + length) (Nested chunk :: parts)
    in
    collect encodings 0 []


sized : Encoding -> Encoding
sized payload =
    payload |> Result.andThen (\(Chunk length _) -> together [ uint32 length, payload ])


vector : (a -> Encoding) -> List a -> Encoding
vector encode items =
    together [ uint32 (List.length items), together (List.map encode items) ]


optional : (a -> Encoding) -> Maybe a -> Encoding
optional encode =
    Maybe.map encode >> Maybe.withDefault empty


uint32 : Int -> Encoding
uint32 value =
    checked "u32" 0 4294967295 value (\n -> leb False 0 n)


signed : Int -> Int -> Int -> Encoding
signed minimum maximum value =
    checked "signed LEB128"
        minimum
        maximum
        value
        (\n ->
            leb True
                (if n < 0 then
                    -1

                 else
                    0
                )
                (Bitwise.shiftRightZfBy 0 n)
        )


unsigned64 : Word64 -> Encoding
unsigned64 word =
    withWord64 word (leb False)


signed64 : Word64 -> Encoding
signed64 word =
    withWord64 word (\high low -> leb True (Bitwise.or 0 high) low)


withWord64 : Word64 -> (Int -> Int -> Encoding) -> Encoding
withWord64 { high, low } encode =
    checked "64-bit high word" 0 4294967295 high <|
        \hi -> checked "64-bit low word" 0 4294967295 low (encode hi)


leb : Bool -> Int -> Int -> Encoding
leb isSigned high low =
    let
        nextHigh =
            if isSigned then
                Bitwise.shiftRightBy 7 high

            else
                Bitwise.shiftRightZfBy 7 high

        nextLow =
            Bitwise.or (Bitwise.shiftRightZfBy 7 low) (Bitwise.shiftLeftBy 25 high)
                |> Bitwise.shiftRightZfBy 0

        digit =
            Bitwise.and 127 low

        done =
            if isSigned then
                (nextHigh == 0 && nextLow == 0 && digit < 64)
                    || (nextHigh == -1 && nextLow == 4294967295 && digit >= 64)

            else
                nextHigh == 0 && nextLow == 0
    in
    if done then
        byte digit

    else
        together [ byte (128 + digit), leb isSigned nextHigh nextLow ]


little32 : Int -> Encoding
little32 value =
    checked "32-bit bit pattern" 0 4294967295 value <|
        \n -> bytes (List.map (\shift -> Bitwise.and 255 (Bitwise.shiftRightZfBy shift n)) [ 0, 8, 16, 24 ])


little64 : Word64 -> Encoding
little64 word =
    together [ little32 word.low, little32 word.high ]


name : String -> Encoding
name value =
    let
        continuation n =
            128 + modBy 64 n

        utf8 char =
            let
                n =
                    Char.toCode char
            in
            if n < 128 then
                byte n

            else if n < 2048 then
                bytes [ 192 + n // 64, continuation n ]

            else if n >= 55296 && n <= 57343 then
                Err "invalid Unicode scalar in Wasm name"

            else if n < 65536 then
                bytes [ 224 + n // 4096, continuation (n // 64), continuation n ]

            else
                bytes [ 240 + n // 262144, continuation (n // 4096), continuation (n // 64), continuation n ]
    in
    value |> String.toList |> List.map utf8 |> together |> sized
