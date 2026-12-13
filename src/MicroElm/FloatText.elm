module MicroElm.FloatText exposing (format, parse)

{-| Import-free binary64 conversions. A scratch vector holds one decimal
 digit per byte, most significant first, with units at index 330. Scaling
 by two in either direction is exact: even 800 significant input digits
 followed by 1024 halvings fit in 2048 bytes. Only the active span is read.
-}

import MicroElm.CustomRuntime as CustomRuntime exposing (int, loadTag)
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type as Type


-- Shared locals: digits, first, last, position, carry, temporary.
byte =
    { memory = 0, alignment = 0, offset = { high = 0, low = 0 } }


address : Int -> List Instruction
address index =
    [ LocalGet 1, LocalGet index, I64Add, I32WrapI64 ]


units : List Instruction
units =
    [ LocalGet 1, int 330, I64Add, I32WrapI64 ]


change : Int -> Int -> List Instruction
change slot delta =
    [ LocalGet slot, int delta, I64Add, LocalSet slot ]


scale : Bool -> List Instruction
scale double =
    let
        start =
            if double then 3 else 2

        finish =
            if double then 2 else 3

        step =
            if double then -1 else 1

        multiply =
            if double then 2 else 1

        divisor =
            if double then 10 else 2
    in
    [ int 0, LocalSet 5, LocalGet start, LocalSet 4
    , Loop Type.EmptyBlock
        (address 4 ++ address 4
            ++ [ I64Load8U byte, int multiply, I64Mul, LocalGet 5, I64Add, LocalTee 6
               , int divisor, if double then I64RemU else I64DivU, I64Store8 byte
               , LocalGet 6, int divisor, if double then I64DivU else I64RemU
               , int (if double then 1 else 10), I64Mul, LocalSet 5
               , LocalGet 4, LocalGet finish, I64Ne
               ] ++ change 4 step ++ [ BrIf 0 ]
        )
    , LocalGet 5, I64Eqz, If Type.EmptyBlock []
        (change finish step ++ address finish ++ [ int (if double then 1 else 5), I64Store8 byte ])
    ] ++ address start ++ [ I64Load8U byte, I64Eqz, If Type.EmptyBlock (change start step) [] ]


parse : Int -> Int -> Int -> { locals : Int, body : List Instruction }
parse allocator nothing just =
    let
        -- 7 cursor, 8 length, 9 character, 10 sign, 11 dot, 12 digit count,
        -- 13 decimal order, 14 exponent, 15 exponent sign, 16 sticky,
        -- 17 binary exponent, 18 significand, 19 bits remaining.
        reject =
            If Type.EmptyBlock [ LocalGet 20, I32WrapI64, GlobalSet 0, Call nothing, Return ] []

        peek =
            [ LocalGet 0, LocalGet 7, int 1, I64Add, int 8, I64Mul, I64Add ] ++ loadTag ++ [ LocalSet 9 ]

        matches code =
            [ LocalGet 9, int code, I64Eq ]

        sign slot =
            peek ++ matches 45 ++ [ I64ExtendI32U, LocalSet slot ] ++ matches 43
                ++ [ I64ExtendI32U, LocalGet slot, I64Or, LocalGet 7, I64Add, LocalTee 7, LocalGet 8, I64Eq, reject ]

        accept =
            [ LocalGet 10, int 63, I64Shl, I64Or, LocalGet 20, I32WrapI64, GlobalSet 0, Call just, Return ]

        infinity =
            [ int 2047, int 52, I64Shl ] ++ accept

        checkLetter c =
            peek ++ [ LocalGet 9, int (Char.toCode c), I64Ne, reject ] ++ change 7 1

        digit =
            [ LocalGet 9, int 48, I64Sub, LocalTee 9, int 9, I64GtU, reject ]

        -- Stock elm/core rejects lowercase x, b and o anywhere, but
        -- accepts unsigned uppercase radix prefixes through JS coercion.
        -- Retain the leading 54 bits (including guard) and a sticky bit.
        radix =
            change 7 1 ++ peek ++ matches 88 ++ [ If Type.EmptyBlock [ int 4, LocalSet 11 ] [] ]
                ++ matches 66 ++ [ If Type.EmptyBlock [ int 1, LocalSet 11 ] [] ]
                ++ matches 79 ++ [ If Type.EmptyBlock [ int 3, LocalSet 11 ] []
                , LocalGet 11, I64Eqz, If Type.EmptyBlock [ int 0, LocalSet 7 ]
                    (change 7 1 ++ [ Loop Type.EmptyBlock
                        (peek ++ matches 98 ++ [ reject, LocalGet 9, int 32, I64Or, int 97, I64Sub, LocalTee 6, int 5, I64LeU
                        , If Type.EmptyBlock [ LocalGet 6, int 10, I64Add, LocalSet 9 ] digit
                        , LocalGet 9, int 1, LocalGet 11, I64Shl, I64GeU, reject
                        , LocalGet 11, LocalSet 4
                        , Loop Type.EmptyBlock
                            (change 4 -1 ++ [ LocalGet 9, LocalGet 4, I64ShrU, int 1, I64And, LocalSet 5
                            , LocalGet 12, int 54, I64LtU, If Type.EmptyBlock
                                [ LocalGet 18, int 1, I64Shl, LocalGet 5, I64Or, LocalSet 18 ]
                                [ LocalGet 16, LocalGet 5, I64Or, LocalSet 16 ]
                            , LocalGet 18, I64Eqz, If Type.EmptyBlock [] (change 12 1)
                            , LocalGet 4, I64Eqz, I32Eqz, BrIf 0 ])
                        ] ++ change 7 1 ++ [ LocalGet 7, LocalGet 8, I64LtU, BrIf 0 ])
                    , LocalGet 12, int 1024, I64GtU, If Type.EmptyBlock infinity []
                    , LocalGet 12, int 54, I64LtU, If Type.EmptyBlock ([ LocalGet 18, F64ConvertI64U, I64ReinterpretF64 ] ++ accept) []
                    , LocalGet 12, int 1021, I64Add, int 52, I64Shl, LocalGet 18, int 1, I64ShrU, I64Add
                    , LocalGet 18, int 1, I64And, LocalGet 18, int 2, I64And, LocalGet 16, I64Or, I64Eqz, I32Eqz, I64ExtendI32U, I64And, I64Add
                    ] ++ accept) ]

        collect =
            digit ++ change 12 1 ++ [ LocalGet 13, LocalGet 11, I64Sub, LocalSet 13
            , LocalGet 3, LocalGet 9, I64Or, I64Eqz, If Type.EmptyBlock []
                (change 13 1 ++ [ LocalGet 3, int 800, I64LtU
                , If Type.EmptyBlock (address 3 ++ [ LocalGet 9, I64Store8 byte ] ++ change 3 1)
                    [ LocalGet 16, LocalGet 9, I64Or, LocalSet 16 ] ])
            ]

        exponent =
            change 7 1 ++ [ LocalGet 7, LocalGet 8, I64Eq, reject ] ++ sign 15
                ++ [ Loop Type.EmptyBlock
                        (peek ++ digit ++ [ LocalGet 14, int 10000000, I64LtU
                        , If Type.EmptyBlock [ LocalGet 14, int 10, I64Mul, LocalGet 9, I64Add, LocalSet 14 ] [] ]
                            ++ change 7 1 ++ [ LocalGet 7, LocalGet 8, I64LtU, BrIf 0 ])
                   , LocalGet 13, int 0, LocalGet 14, I64Sub, LocalGet 14, LocalGet 15, I32WrapI64, Select, I64Add, LocalSet 13 ]

        readUnits =
            units ++ [ I64Load8U byte ]

        normalize =
            [ Block Type.EmptyBlock [ Loop Type.EmptyBlock
                ([ LocalGet 2, int 330, I64LtS ] ++ readUnits ++ [ int 2, I64GeU, I32Or, I32Eqz, BrIf 1 ]
                    ++ scale False ++ change 17 1 ++ [ Br 0 ]) ]
            , Block Type.EmptyBlock [ Loop Type.EmptyBlock
                (readUnits ++ [ I64Eqz, I32Eqz, BrIf 1, LocalGet 17, int -1022, I64Eq, BrIf 1 ]
                    ++ scale True ++ change 17 -1 ++ [ Br 0 ]) ]
            ]

        -- Keep the units cell active while extracting fractional bits.
        extract =
            [ int 330, LocalSet 2, int 53, LocalSet 19
            , Loop Type.EmptyBlock
                ([ LocalGet 18, int 1, I64Shl ] ++ readUnits ++ [ I64Or, LocalSet 18 ]
                    ++ units ++ [ int 0, I64Store8 byte, LocalGet 3, int 330, I64GtS
                    , If Type.EmptyBlock (scale True) [] ] ++ change 19 -1 ++ [ LocalGet 19, I64Eqz, I32Eqz, BrIf 0 ])
            , LocalGet 17, int 1022, I64Add, int 52, I64Shl, LocalGet 18, I64Add
            ] ++ readUnits ++ [ LocalGet 18, int 1, I64And, LocalGet 16, I64Or, LocalGet 3, int 330, I64GtS, I64ExtendI32U, I64Or
            , I64Eqz, I32Eqz, I64ExtendI32U, I64And, I64Add ] ++ accept
    in
    { locals = 20
    , body = [ GlobalGet 0, I64ExtendI32U, LocalSet 20, LocalGet 0 ] ++ loadTag ++ [ LocalTee 8, I64Eqz, reject ] ++ sign 10 ++ peek ++ matches 73
        ++ [ If Type.EmptyBlock ([ LocalGet 8, LocalGet 7, I64Sub, int 8, I64Ne, reject ]
                ++ List.concatMap checkLetter (String.toList "Infinity") ++ infinity) []
           , LocalGet 7, I64Eqz, LocalGet 8, int 2, I64GtU, I32And, LocalGet 9, int 48, I64Eq, I32And, If Type.EmptyBlock radix []
           , int 2048, Call allocator, LocalSet 1, int -1, LocalSet 13
           , Block Type.EmptyBlock [ Loop Type.EmptyBlock
                (peek ++ [ LocalGet 9, int 32, I64Or, int 101, I64Eq, If Type.EmptyBlock (exponent ++ [ Br 2 ]) [] ]
                    ++ matches 46 ++ [ If Type.EmptyBlock [ LocalGet 11, I32WrapI64, reject, int 1, LocalSet 11 ] collect ]
                    ++ change 7 1 ++ [ LocalGet 7, LocalGet 8, I64LtU, BrIf 0 ]) ]
           , LocalGet 12, I64Eqz, reject, LocalGet 3, I64Eqz, LocalGet 13, int -324, I64LtS, I32Or
           , If Type.EmptyBlock ([ int 0 ] ++ accept) [], LocalGet 13, int 308, I64GtS, If Type.EmptyBlock infinity []
           , int 330, LocalGet 13, I64Sub, LocalTee 2, LocalGet 1, I64Add, I32WrapI64
           , LocalGet 1, I32WrapI64, LocalGet 3, I32WrapI64, MemoryCopy 0 0
           , LocalGet 1, I32WrapI64, I32Const 0, LocalGet 2, I32WrapI64, MemoryFill 0
           , LocalGet 2, LocalGet 3, I64Add, LocalTee 3, LocalGet 1, I64Add, I32WrapI64, I32Const 0, I32Const 2048, LocalGet 3, I32WrapI64, I32Sub, MemoryFill 0
           ] ++ change 3 -1 ++ [ Block Type.EmptyBlock [ Loop Type.EmptyBlock (address 3 ++ [ I64Load8U byte, I64Eqz, I32Eqz, BrIf 1 ] ++ change 3 -1 ++ [ Br 0 ]) ] ]
           ++ normalize ++ [ LocalGet 17, int 1023, I64GtS, If Type.EmptyBlock infinity [] ] ++ extract ++ [ Unreachable ]
    }

{-| Form the exact value and both adjacent rounding midpoints as decimal
vectors. The first prefix differing from the lower bound permits rounding
down; the first differing from the upper permits rounding up. At the first
usable width choose the closer candidate, breaking decimal ties to even.
-}
format : Int -> { locals : Int, body : List Instruction }
format allocator =
    let
        -- 7 output, 8 length, 9 vector base, 10 exponent field, 11 mantissa,
        -- 12 vector number, 13 numerator, 14 shift, 15/16 exact first/last,
        -- 17/18 first lower/upper differences, 19 end, 20 decimal exponent.
        special text =
            CustomRuntime.stringLiteral allocator 7 text ++ [ Return ]

        negative =
            [ LocalGet 0, int 0, I64LtS ]

        emit code =
            [ LocalGet 7, LocalGet 8, int 1, I64Add, int 8, I64Mul, I64Add, I32WrapI64 ]
                ++ code ++ [ CustomRuntime.storeTag ] ++ change 8 1

        -- Four times the significand lets the lower boundary at an exact
        -- power of two use the smaller spacing below it (except min normal).
        numerator =
            [ LocalGet 11, int 2, I64Shl, LocalSet 13
            , LocalGet 12, int 1, I64Eq, If Type.EmptyBlock
                [ LocalGet 13, int 1, int 2, LocalGet 11, int 1, int 52, I64Shl, I64Eq
                , LocalGet 10, int 1, I64GtU, I32And, Select, I64Sub, LocalSet 13 ] []
            , LocalGet 12, int 2, I64Eq, If Type.EmptyBlock (change 13 2) []
            , int 331, LocalSet 2, int 330, LocalSet 3
            , Loop Type.EmptyBlock (change 2 -1 ++ address 2 ++ [ LocalGet 13, int 10, I64RemU, I64Store8 byte
                , LocalGet 13, int 10, I64DivU, LocalTee 13, I64Eqz, I32Eqz, BrIf 0 ])
            , LocalGet 10, int 1077, I64Sub, LocalSet 14
            , Block Type.EmptyBlock [ Loop Type.EmptyBlock [ LocalGet 14, I64Eqz, BrIf 1
                , LocalGet 14, int 0, I64GtS, If Type.EmptyBlock (scale True ++ change 14 -1) (scale False ++ change 14 1), Br 0 ] ]
            , Block Type.EmptyBlock [ Loop Type.EmptyBlock (address 3 ++ [ I64Load8U byte, I64Eqz, I32Eqz, BrIf 1 ] ++ change 3 -1 ++ [ Br 0 ]) ]
            ]

        -- Subtract one unit at the far end of the vector for inclusive
        -- lower and exclusive upper bounds. Midpoints belong to even floats.
        adjust =
            [ LocalGet 12, LocalGet 11, I64Xor, int 1, I64And, I32WrapI64
            , If Type.EmptyBlock (address 3 ++ address 3 ++ [ I64Load8U byte, int 1, I64Sub, I64Store8 byte ]
                ++ address 3 ++ [ I32Const 1, I32Add, I32Const 9, I32Const 2047, LocalGet 3, I32WrapI64, I32Sub, MemoryFill 0 ]) [] ]

        comparePrefix =
            [ int 0, LocalSet 4, Block Type.EmptyBlock [ Loop Type.EmptyBlock
                (address 4 ++ [ I64Load8U byte, LocalGet 9, LocalGet 4, I64Add, I32WrapI64, I64Load8U byte, I64Ne, BrIf 1 ]
                    ++ change 4 1 ++ [ Br 0 ]) ]
            , LocalGet 12, int 1, I64Eq, If Type.EmptyBlock [ LocalGet 4, LocalSet 17 ] [ LocalGet 4, LocalSet 18 ] ]

        vectors =
            [ int 4096, Call allocator, LocalSet 9
            , Loop Type.EmptyBlock
                ([ LocalGet 9, LocalGet 9, int 2048, I64Add, LocalGet 12, I64Eqz, Select, LocalTee 1
                 , I32WrapI64, I32Const 0, I32Const 2048, MemoryFill 0 ] ++ numerator
                    ++ [ LocalGet 12, I64Eqz, If Type.EmptyBlock [ LocalGet 2, LocalSet 15, LocalGet 3, LocalSet 16 ] (adjust ++ comparePrefix) ]
                    ++ change 12 1 ++ [ LocalGet 12, int 3, I64LtU, BrIf 0 ])
            , LocalGet 9, LocalSet 1, LocalGet 17, LocalGet 18, LocalGet 17, LocalGet 18, I64LtU, Select, LocalSet 19
            , LocalGet 19, LocalGet 15, I64LtU, If Type.EmptyBlock [ LocalGet 15, LocalSet 19 ] [] ]

        increment =
            [ LocalGet 19, LocalSet 4, Block Type.EmptyBlock [ Loop Type.EmptyBlock
                (address 4 ++ address 4 ++ [ I64Load8U byte, int 1, I64Add, LocalTee 6, int 10, I64RemU, I64Store8 byte
                , LocalGet 6, int 10, I64Ne, BrIf 1 ] ++ change 4 -1 ++ [ Br 0 ]) ]
            , LocalGet 4, LocalGet 15, I64LtU, If Type.EmptyBlock [ LocalGet 4, LocalSet 15 ] [] ]

        roundDigits =
            [ LocalGet 18, LocalGet 19, I64LeU, LocalGet 17, LocalGet 19, I64GtU ]
                ++ address 19 ++ [ I32Const 1, I32Add, I64Load8U byte, LocalTee 6, int 5, I64GtU
                , LocalGet 6, int 5, I64Eq, LocalGet 16, LocalGet 19, int 1, I64Add, I64GtU ]
                ++ address 19 ++ [ I64Load8U byte, int 1, I64And, I32WrapI64, I32Or, I32And, I32Or, I32Or, I32And
                , If Type.EmptyBlock increment []
                , Block Type.EmptyBlock [ Loop Type.EmptyBlock (address 19 ++ [ I64Load8U byte, I64Eqz, I32Eqz, BrIf 1 ] ++ change 19 -1 ++ [ Br 0 ]) ] ]

        writeDigits point =
            [ Loop Type.EmptyBlock
                (emit (address 4 ++ [ I64Load8U byte, int 48, I64Add ])
                    ++ [ LocalGet 4, LocalGet 19, I64LtU, LocalGet 4, LocalGet point, I64Eq, I32And, If Type.EmptyBlock (emit [ int 46 ]) [] ]
                    ++ change 4 1 ++ [ LocalGet 4, LocalGet 19, I64LeU, BrIf 0 ]) ]

        plain =
            [ int 330, LocalSet 6, LocalGet 15, int 330, LocalGet 15, int 330, I64LtU, Select, LocalSet 4
            , LocalGet 19, int 330, I64LtU, If Type.EmptyBlock
                (address 19 ++ [ I32Const 1, I32Add, I32Const 0, I32Const 330, LocalGet 19, I32WrapI64, I32Sub, MemoryFill 0, int 330, LocalSet 19 ]) [] ]
                ++ writeDigits 6

        exponentDigit divisor =
            emit [ LocalGet 20, int divisor, I64DivU, int 10, I64RemU, int 48, I64Add ]

        scientific =
            [ LocalGet 15, LocalSet 4 ] ++ writeDigits 15 ++ emit [ int 101 ]
                ++ [ LocalGet 20, int 0, I64LtS, If Type.EmptyBlock
                        (emit [ int 45 ] ++ [ int 0, LocalGet 20, I64Sub, LocalSet 20 ]) (emit [ int 43 ])
                   , LocalGet 20, int 100, I64GeU, If Type.EmptyBlock (exponentDigit 100) []
                   , LocalGet 20, int 10, I64GeU, If Type.EmptyBlock (exponentDigit 10) [] ] ++ exponentDigit 1
    in
    { locals = 20
    , body = [ LocalGet 0, int 1, I64Shl, I64Eqz, If Type.EmptyBlock (special "0") []
             , LocalGet 0, int 52, I64ShrU, int 2047, I64And, LocalSet 10
             , LocalGet 0, int 12, I64Shl, int 12, I64ShrU, LocalSet 11
             , LocalGet 10, int 2047, I64Eq, If Type.EmptyBlock
                ([ LocalGet 11, I64Eqz, I32Eqz, If Type.EmptyBlock (special "NaN") [] ] ++ negative
                    ++ [ If Type.EmptyBlock (special "-Infinity") (special "Infinity") ]) []
             , LocalGet 10, I64Eqz, If Type.EmptyBlock [ int 1, LocalSet 10 ] [ LocalGet 11, int 1, int 52, I64Shl, I64Or, LocalSet 11 ]
             , int 208, Call allocator, LocalSet 7 ] ++ vectors ++ roundDigits ++ negative ++ [ If Type.EmptyBlock (emit [ int 45 ]) []
             , int 330, LocalGet 15, I64Sub, LocalTee 20, int 6, I64Add, int 26, I64GtU, If Type.EmptyBlock scientific plain
             , LocalGet 9, I32WrapI64, GlobalSet 0, LocalGet 7, I32WrapI64, LocalGet 8, CustomRuntime.storeTag, LocalGet 7 ]
    }
