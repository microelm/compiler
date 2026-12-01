module Wasm.Core.Immediate exposing (Catch(..), MemArg, castBranch, encodeCatch, lane, memArg, shuffle, v128)

import Wasm.Core.Bytes as Bytes exposing (Encoding, byte, together, uint32)
import Wasm.Core.Type exposing (RefType, Word64, encodeHeap)


{-| Alignment is a base-two exponent. The offset is an unsigned 64-bit word.
-}
type alias MemArg =
    { memory : Int, alignment : Int, offset : Word64 }


type Catch
    = CatchTag Int Int
    | CatchTagRef Int Int
    | CatchAll Int
    | CatchAllRef Int


memArg : MemArg -> Encoding
memArg { memory, alignment, offset } =
    Bytes.checked "memory alignment exponent" 0 63 alignment <|
        \align ->
            together
                [ uint32
                    (if memory == 0 then
                        align

                     else
                        align + 64
                    )
                , if memory == 0 then
                    Bytes.empty

                  else
                    uint32 memory
                , Bytes.unsigned64 offset
                ]


encodeCatch : Catch -> Encoding
encodeCatch handler =
    case handler of
        CatchTag tag label ->
            together [ byte 0, uint32 tag, uint32 label ]

        CatchTagRef tag label ->
            together [ byte 1, uint32 tag, uint32 label ]

        CatchAll label ->
            together [ byte 2, uint32 label ]

        CatchAllRef label ->
            together [ byte 3, uint32 label ]


castBranch : Int -> RefType -> RefType -> Encoding
castBranch label from to =
    let
        bit weight nullable =
            if nullable then
                weight

            else
                0
    in
    together
        [ byte (bit 1 from.nullable + bit 2 to.nullable)
        , uint32 label
        , encodeHeap from.heap
        , encodeHeap to.heap
        ]


lane : Int -> Int -> Encoding
lane count value =
    Bytes.checked "SIMD lane" 0 (count - 1) value byte


shuffle : List Int -> Encoding
shuffle lanes =
    if List.length lanes == 16 then
        together (List.map (lane 32) lanes)

    else
        Err "i8x16.shuffle requires exactly 16 lanes"


v128 : List Int -> Encoding
v128 raw =
    if List.length raw == 16 then
        Bytes.bytes raw

    else
        Err "v128.const requires exactly 16 bytes"
