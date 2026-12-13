module MicroElm.Trigonometry exposing (angle, circular, inverse)

import MicroElm.CustomRuntime as Runtime exposing (int)
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type as Type


get : Int -> List Instruction
get slot =
    [ LocalGet slot, F64ReinterpretI64 ]


set : Int -> List Instruction
set slot =
    [ I64ReinterpretF64, LocalSet slot ]


one =
    F64Const { high = 0x3FF00000, low = 0 }


halfPi =
    F64Const { high = 0x3FF921FB, low = 0x54442D18 }


quarterPi =
    F64Const { high = 0x3FE921FB, low = 0x54442D18 }


-- Little-endian base-1024 digits of floor(2^1200 * 2/pi). Reproducible
-- with pi = 16 atan(1/5) - 4 atan(1/239) at 405 decimal digits.
reciprocal : List Int
reciprocal =
    [ 123, 447, 772, 12, 86, 834, 213, 126, 945, 727, 703, 937, 658, 660, 888
    , 231, 263, 719, 791, 919, 1003, 689, 635, 468, 557, 1018, 485, 410, 575, 977
    , 884, 38, 971, 969, 1004, 217, 877, 839, 166, 360, 395, 964, 754, 63, 408
    , 897, 1021, 607, 1016, 711, 643, 996, 957, 994, 69, 626, 500, 206, 53, 230
    , 470, 612, 19, 505, 95, 429, 770, 625, 233, 289, 948, 186, 501, 141, 648
    , 251, 423, 74, 459, 940, 541, 831, 289, 838, 521, 954, 146, 25, 736, 884
    , 36, 233, 110, 457, 539, 789, 699, 759, 570, 325, 510, 16, 57, 241, 409
    , 165, 438, 771, 221, 333, 287, 351, 39, 639, 338, 272, 590, 219, 920, 651
    ]


{-| Payne-Hanek reduction for the entire finite binary64 range. Multiply
 the 53-bit mantissa by ten bits at a time; even with carry this fits i64.
 Read the quadrant and 120 fractional bits around the binary point. When
 rounding up, complement before conversion to avoid cancellation near pi/2.
-}
reduce : Int -> List Instruction
reduce allocator =
    let
        product i digit =
            [ LocalGet 4, I32WrapI64, LocalGet 5, int digit, I64Mul, LocalGet 6, I64Add, LocalTee 6
            , int 1023, I64And, Runtime.storeField i, LocalGet 6, int 10, I64ShrU, LocalSet 6 ]

        readBits width slot =
            [ int width, LocalSet 8, int 0, LocalSet slot
            , Loop Type.EmptyBlock
                [ LocalGet slot, int 1, I64Shl, LocalGet 4, LocalGet 7, int 10, I64DivU, int 8, I64Mul, I64Add, I32WrapI64
                , I64Load { memory = 0, alignment = 3, offset = { high = 0, low = 8 } }
                , LocalGet 7, int 10, I64RemU, I64ShrU, int 1, I64And, I64Or, LocalSet slot
                , LocalGet 7, int 1, I64Sub, LocalSet 7, LocalGet 8, int 1, I64Sub, LocalTee 8, I64Eqz, I32Eqz, BrIf 0 ] ]

        complement slot =
            [ LocalGet slot, int 1, int 60, I64Shl, int 1, I64Sub, I64Xor, LocalSet slot ]

        scale =
            F64Const { high = 0x3C300000, low = 0 }
    in
    [ int 1016, Call allocator, LocalSet 4, LocalGet 2, int 12, I64Shl, int 12, I64ShrU, int 1, int 52, I64Shl, I64Or, LocalSet 5 ]
        ++ List.concat (List.indexedMap product (reciprocal ++ List.repeat 6 0))
        ++ [ int 2276, LocalGet 2, int 52, I64ShrU, I64Sub, LocalSet 7 ]
        ++ readBits 2 3 ++ readBits 60 9 ++ readBits 60 10
        ++ [ LocalGet 4, I32WrapI64, GlobalSet 0, LocalGet 9, int 59, I64ShrU, LocalTee 6, I32WrapI64
           , If Type.EmptyBlock (complement 9 ++ complement 10 ++ [ LocalGet 3, int 1, I64Add, LocalSet 3 ]) []
           , LocalGet 10, F64ConvertI64U, scale, F64Mul, LocalGet 9, F64ConvertI64U, F64Add, scale, F64Mul, halfPi, F64Mul
           , I64ReinterpretF64, LocalGet 6, int 63, I64Shl, I64Xor, LocalSet 2 ]


-- Horner evaluation of 1 - x^2/d1 + x^4/d2 - ... on a reduced interval.
series : Int -> List Int -> List Instruction
series square denominators =
    List.foldr (\d tail -> [ one, int d, F64ConvertI64U, F64Div ] ++ tail ++ get square ++ [ F64Mul, F64Sub ])
        [ F64Const { high = 0, low = 0 } ] (1 :: denominators)


circular : Int -> { locals : Int, body : List Instruction }
circular allocator =
    let
        -- 0 input, 1 selector (sin/cos/tan), 2 residual, 3 quadrant.
        -- After reduction reuse scratch locals for x^2, sine and cosine.
        component offset =
            [ LocalGet 3, int offset, I64Add, LocalTee 7, int 1, I64And, LocalSet 8
            , LocalGet 6, LocalGet 5, LocalGet 8, I32WrapI64, Select, LocalGet 7, int 1, I64ShrU, int 63, I64Shl, I64Xor ]
    in
    { locals = 9
    , body = get 0 ++ [ F64Abs, I64ReinterpretF64, LocalTee 2, int 52, I64ShrU, int 2047, I64Eq
             , If Type.EmptyBlock [ F64Const { high = 0x7FF80000, low = 0 }, I64ReinterpretF64, Return ] [] ]
        ++ get 2 ++ [ quarterPi, F64Gt, If Type.EmptyBlock (reduce allocator) [] ]
        ++ get 2 ++ get 2 ++ [ F64Mul ] ++ set 4
        ++ series 4 [ 6, 120, 5040, 362880, 39916800, 6227020800, 1307674368000, 355687428096000 ]
        ++ get 2 ++ [ F64Mul ] ++ set 5
        ++ series 4 [ 2, 24, 720, 40320, 3628800, 479001600, 87178291200, 20922789888000 ] ++ set 6
        ++ [ LocalGet 1, int 1, I64Eq, If Type.EmptyBlock (component 1 ++ [ Return ]) [] ]
        ++ component 0 ++ [ LocalGet 0, int 63, I64ShrU, int 63, I64Shl, I64Xor, LocalSet 9
        , LocalGet 1, I64Eqz, If Type.EmptyBlock [ LocalGet 9, Return ] [] ]
        ++ get 9 ++ component 1 ++ [ F64ReinterpretI64, F64Div, I64ReinterpretF64 ]
    }


{-| atan2(y,x). Reduce by octant first, then around pi/4 so the series
 argument never exceeds tan(pi/8). Handle equal magnitudes before division
 for the two-infinity case, and preserve the sign of either zero axis.
-}
angle : { locals : Int, body : List Instruction }
angle =
    let
        steep =
            get 2 ++ get 3 ++ [ F64Gt ]

        rotate =
            [ one ] ++ get 4 ++ [ F64Add ] ++ set 5 ++ get 4 ++ [ one, F64Sub ] ++ get 5 ++ [ F64Div ] ++ set 4
    in
    { locals = 6
    , body = get 0 ++ [ F64Abs ] ++ set 2 ++ get 1 ++ [ F64Abs ] ++ set 3
        ++ get 2 ++ get 3 ++ [ F64Max ] ++ set 5
        ++ get 5 ++ get 5 ++ [ F64Ne, If Type.EmptyBlock [ LocalGet 5, Return ] []
        , LocalGet 5, I64Eqz, If Type.EmptyBlock [ int 0, LocalSet 4 ]
            (get 2 ++ get 3 ++ [ F64Eq, If Type.EmptyBlock ([ one ] ++ set 4)
                (get 2 ++ get 3 ++ [ F64Min ] ++ get 5 ++ [ F64Div ] ++ set 4) ]) ]
        ++ get 4 ++ [ F64Const { high = 0x3FDA8279, low = 0x99FCEF32 }, F64Gt, I64ExtendI32U, LocalTee 6, I32WrapI64, If Type.EmptyBlock rotate [] ]
        ++ get 4 ++ get 4 ++ [ F64Mul ] ++ set 5
        ++ series 5 (List.map (\i -> 2 * i + 1) (List.range 1 22)) ++ get 4 ++ [ F64Mul ] ++ set 7
        ++ [ LocalGet 6, I32WrapI64, If Type.EmptyBlock (get 7 ++ [ quarterPi, F64Add ] ++ set 7) [] ]
        ++ steep ++ [ If Type.EmptyBlock ([ halfPi ] ++ get 7 ++ [ F64Sub ] ++ set 7) []
        , LocalGet 1, int 0, I64LtS, If Type.EmptyBlock ([ halfPi, halfPi, F64Add ] ++ get 7 ++ [ F64Sub ] ++ set 7) [] ]
        ++ get 7 ++ get 0 ++ [ F64Copysign, I64ReinterpretF64 ]
    }


inverse : String -> Int -> { locals : Int, body : List Instruction }
inverse name key =
    let
        adjacent =
            [ one ] ++ get 0 ++ [ F64Sub, one ] ++ get 0 ++ [ F64Add, F64Mul, F64Sqrt, I64ReinterpretF64 ]

        arguments =
            case name of
                "atan" ->
                    [ LocalGet 0, one, I64ReinterpretF64 ]

                "asin" ->
                    [ LocalGet 0 ] ++ adjacent

                _ ->
                    adjacent ++ [ LocalGet 0 ]
    in
    { locals = 0, body = arguments ++ [ Call key ] }
