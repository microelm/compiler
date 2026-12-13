module Bytes.Decode exposing (Decoder, decode, signedInt8, signedInt16, signedInt32, unsignedInt8, unsignedInt16, unsignedInt32, float32, float64, string, bytes, map, map2, map3, map4, map5, andThen, succeed, fail, Step(..), loop)

{-| MicroElm's import-free implementation of the elm/bytes 1.0.8 decoder API.
Carry failure explicitly instead of catching host exceptions. Check the slice
before any native load, including the loads made by a composed decoder.
-}

import Bytes exposing (Bytes, Endianness(..))


type Decoder a
    = Decoder (Bytes -> Int -> Maybe ( Int, a ))


decode : Decoder a -> Bytes -> Maybe a
decode (Decoder run) input =
    Maybe.map Tuple.second (run input 0)


read : Int -> (Bytes -> Int -> a) -> Decoder a
read count get =
    Decoder (\input pos ->
        if count < 0 || count > Bytes.width input - pos then
            Nothing
        else
            Just ( pos + count, get input pos )
    )


signedInt8 : Decoder Int
signedInt8 =
    read 1 (\b p -> Elm.Kernel.Bytes.read_i8 b p)


signedInt16 : Endianness -> Decoder Int
signedInt16 e =
    read 2 (\b p -> Elm.Kernel.Bytes.read_i16 b p (e == LE))


signedInt32 : Endianness -> Decoder Int
signedInt32 e =
    read 4 (\b p -> Elm.Kernel.Bytes.read_i32 b p (e == LE))


unsignedInt8 : Decoder Int
unsignedInt8 =
    read 1 (\b p -> Elm.Kernel.Bytes.read_u8 b p)


unsignedInt16 : Endianness -> Decoder Int
unsignedInt16 e =
    read 2 (\b p -> Elm.Kernel.Bytes.read_u16 b p (e == LE))


unsignedInt32 : Endianness -> Decoder Int
unsignedInt32 e =
    read 4 (\b p -> Elm.Kernel.Bytes.read_u32 b p (e == LE))


float32 : Endianness -> Decoder Float
float32 e =
    read 4 (\b p -> Elm.Kernel.Bytes.read_f32 b p (e == LE))


float64 : Endianness -> Decoder Float
float64 e =
    read 8 (\b p -> Elm.Kernel.Bytes.read_f64 b p (e == LE))


bytes : Int -> Decoder Bytes
bytes n =
    read n (\b p -> Elm.Kernel.Bytes.slice b p n)


succeed : a -> Decoder a
succeed value =
    Decoder (\_ pos -> Just ( pos, value ))


fail : Decoder a
fail =
    Decoder (\_ _ -> Nothing)


andThen : (a -> Decoder b) -> Decoder a -> Decoder b
andThen next (Decoder run) =
    Decoder (\input pos ->
        case run input pos of
            Nothing ->
                Nothing

            Just ( offset, value ) ->
                case next value of
                    Decoder follow ->
                        follow input offset
    )


map : (a -> b) -> Decoder a -> Decoder b
map f a =
    andThen (\x -> succeed (f x)) a


map2 : (a -> b -> c) -> Decoder a -> Decoder b -> Decoder c
map2 f a b =
    andThen (\x -> map (\y -> f x y) b) a


map3 : (a -> b -> c -> d) -> Decoder a -> Decoder b -> Decoder c -> Decoder d
map3 f a b c =
    andThen (\x -> map2 (\y z -> f x y z) b c) a


map4 : (a -> b -> c -> d -> e) -> Decoder a -> Decoder b -> Decoder c -> Decoder d -> Decoder e
map4 f a b c d =
    andThen (\w -> map3 (\x y z -> f w x y z) b c d) a


map5 : (a -> b -> c -> d -> e -> f) -> Decoder a -> Decoder b -> Decoder c -> Decoder d -> Decoder e -> Decoder f
map5 fn a b c d e =
    andThen (\v -> map4 (\w x y z -> fn v w x y z) b c d e) a


type Step state a
    = Loop state
    | Done a


loop : state -> (state -> Decoder (Step state a)) -> Decoder a
loop state step =
    Decoder (walk state step)


walk : state -> (state -> Decoder (Step state a)) -> Bytes -> Int -> Maybe ( Int, a )
walk state step input pos =
    case step state of
        Decoder run ->
            case run input pos of
                Nothing ->
                    Nothing

                Just ( offset, Done result ) ->
                    Just ( offset, result )

                Just ( offset, Loop next ) ->
                    walk next step input offset


string : Int -> Decoder String
string n =
    Decoder (\input pos ->
        if n < 0 || n > Bytes.width input - pos then
            Nothing
        else
            utf8 input pos (pos + n) [] 0 0 0
    )


utf8 : Bytes -> Int -> Int -> List Char -> Int -> Int -> Int -> Maybe ( Int, String )
utf8 input pos end chars remaining code minimum =
    if pos == end then
        if remaining == 0 then
            Just ( end, String.fromList (List.reverse chars) )
        else
            Nothing
    else
        let
            next = Elm.Kernel.Bytes.read_u8 input pos
            point = code * 64 + next - 128
        in
        if remaining > 0 then
            if next < 128 || next >= 192 then
                Nothing
            else if remaining > 1 then
                utf8 input (pos + 1) end chars (remaining - 1) point minimum
            else if point < minimum || point > 1114111 || (point >= 55296 && point <= 57343) then
                Nothing
            else
                utf8 input (pos + 1) end (Char.fromCode point :: chars) 0 0 0
        else if next < 128 then
            utf8 input (pos + 1) end (Char.fromCode next :: chars) 0 0 0
        else if next < 194 || next > 244 then
            Nothing
        else if next < 224 then
            utf8 input (pos + 1) end chars 1 (next - 192) 128
        else if next < 240 then
            utf8 input (pos + 1) end chars 2 (next - 224) 2048
        else
            utf8 input (pos + 1) end chars 3 (next - 240) 65536
