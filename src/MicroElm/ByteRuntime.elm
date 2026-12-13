module MicroElm.ByteRuntime exposing (kernel)

import MicroElm.CustomRuntime as Runtime exposing (int, loadTag, storeTag)
import MicroElm.Kind exposing (Kind(..))
import Wasm.Core.Immediate exposing (MemArg)
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type as Type


type alias Kernel =
    { key : Int, params : List Kind, result : Kind, locals : Int, body : List Instruction }


bytes : Kind
bytes =
    Custom "Bytes.Bytes" []


byte : MemArg
byte =
    { memory = 0, alignment = 0, offset = { high = 0, low = 8 } }


-- All offsets into the packed payload are relative to its eight-byte length tag.
address : Int -> List Instruction
address slot =
    [ LocalGet slot, I32WrapI64, I32Const 8, I32Add ]


allocate : Int -> Int -> Int -> List Instruction
allocate allocator size pointer =
    [ LocalGet size, int 8, I64Add, Call allocator, LocalTee pointer, I32WrapI64, LocalGet size, storeTag ]


kernel : Int -> String -> Maybe Kernel
kernel allocator name =
    case name of
        "width" ->
            Just { key = 54, params = [ bytes ], result = Integer, locals = 0, body = [ LocalGet 0 ] ++ loadTag }

        "allocate" ->
            Just { key = 55, params = [ Integer ], result = bytes, locals = 1, body = allocate allocator 0 1 ++ [ LocalGet 1 ] }

        "write_bytes" ->
            Just
                { key = 56, params = [ bytes, Integer, bytes ], result = Integer, locals = 1
                , body = address 0 ++ [ LocalGet 1, I32WrapI64, I32Add ] ++ address 2 ++ [ LocalGet 2 ] ++ loadTag
                    ++ [ LocalTee 3, I32WrapI64, MemoryCopy 0 0, LocalGet 1, LocalGet 3, I64Add ]
                }

        "finish" ->
            Just
                { key = 76, params = [ bytes, Integer ], result = bytes, locals = 0
                , body = [ LocalGet 0 ] ++ loadTag ++ [ LocalGet 1, I64Ne, If Type.EmptyBlock [ Unreachable ] [], LocalGet 0 ]
                }

        "slice" ->
            Just
                { key = 57, params = [ bytes, Integer, Integer ], result = bytes, locals = 1
                , body = allocate allocator 2 3 ++ address 3 ++ address 0
                    ++ [ LocalGet 1, I32WrapI64, I32Add, LocalGet 2, I32WrapI64, MemoryCopy 0 0, LocalGet 3 ]
                }

        "getStringWidth" ->
            Just (utf8 False)

        "write_string" ->
            Just (utf8 True)

        _ ->
            let
                formats =
                    [ ( "i8", 1 ), ( "i16", 2 ), ( "i32", 4 ), ( "u8", 1 ), ( "u16", 2 ), ( "u32", 4 ), ( "f32", 4 ), ( "f64", 8 ) ]

                find : Int -> List ( String, Int ) -> Maybe Kernel
                find index remaining =
                    case remaining of
                        [] ->
                            Nothing

                        ( format, size ) :: rest ->
                            if name == "write_" ++ format then
                                Just (numeric (60 + index) format size True)

                            else if name == "read_" ++ format then
                                Just (numeric (68 + index) format size False)

                            else
                                find (index + 1) rest
            in
            find 0 formats


numeric : Int -> String -> Int -> Bool -> Kernel
numeric key format size writing =
    let
        kind =
            if String.startsWith "f" format then Floating else Integer

        params =
            [ bytes, Integer ] ++ (if writing then [ kind ] else []) ++ (if size == 1 then [] else [ Boolean ])

        part : Int -> List Instruction
        part index =
            let
                shift =
                    if size == 1 then
                        [ int 0 ]

                    else
                        [ LocalGet (List.length params - 1), I32WrapI64
                        , If (Type.ResultBlock Type.I64) [ int (8 * index) ] [ int (8 * (size - 1 - index)) ]
                        ]

                location =
                    { byte | offset = { high = 0, low = 8 + index } }
            in
            [ LocalGet 0, LocalGet 1, I64Add, I32WrapI64 ]
                ++ (if writing then
                        [ LocalGet 2 ] ++ shift ++ [ I64ShrU, I64Store8 location ]

                    else
                        [ I64Load8U location ] ++ shift ++ [ I64Shl, I64Or ]
                   )

        finish =
            case format of
                "i8" ->
                    [ I64Extend8S ]

                "i16" ->
                    [ I64Extend16S ]

                "i32" ->
                    [ I64Extend32S ]

                "f32" ->
                    [ I32WrapI64, F32ReinterpretI32, F64PromoteF32, I64ReinterpretF64 ]

                _ ->
                    []

        parts =
            List.concatMap part (List.range 0 (size - 1))
    in
    { key = key, params = params, result = if writing then Integer else kind, locals = 0
    , body =
        if writing then
            (if format == "f32" then [ LocalGet 2, F64ReinterpretI64, F32DemoteF64, I32ReinterpretF32, I64ExtendI32U, LocalSet 2 ] else [])
                ++ parts ++ [ LocalGet 1, int size, I64Add ]

        else
            [ int 0 ] ++ parts ++ finish
    }


{-| Measure and write with the same UTF-16 traversal. Substitute U+FFFD for
unpaired surrogates, which do not have a UTF-8 encoding.
-}
utf8 : Bool -> Kernel
utf8 writing =
    let
        source =
            if writing then 2 else 0

        cursor =
            3

        code =
            4

        low =
            5

        next =
            [ LocalGet source, LocalGet cursor, int 3, I64Shl, I64Add ] ++ Runtime.loadField 0

        advance =
            [ LocalGet cursor, int 1, I64Add, LocalSet cursor ]

        replacement =
            [ int 65533, LocalSet code ]

        surrogate =
            [ LocalGet code, int 0xDC00, I64LtU, LocalGet cursor, LocalGet source ] ++ loadTag
                ++ [ I64LtU, I32And
                   , If Type.EmptyBlock
                        (next ++ [ LocalTee low, int 0xDC00, I64Sub, int 1024, I64LtU
                                 , If Type.EmptyBlock
                                    ([ LocalGet code, int 0xD800, I64Sub, int 10, I64Shl, LocalGet low, int 0xDC00, I64Sub, I64Add, int 65536, I64Add, LocalSet code ] ++ advance)
                                    replacement
                                 ])
                        replacement
                   ]

        emit : Int -> Int -> List Instruction
        emit prefix shift =
            [ LocalGet 0, LocalGet 1, I64Add, I32WrapI64, LocalGet code, int shift, I64ShrU
            , int (if prefix == 128 then 63 else 127), I64And, int prefix, I64Or, I64Store8 byte
            , LocalGet 1, int 1, I64Add, LocalSet 1
            ]

        write : Int -> Int -> List Instruction
        write count prefix =
            if writing then
                emit prefix (6 * (count - 1)) ++ List.concatMap (\i -> emit 128 (6 * (count - 1 - i))) (List.range 1 (count - 1))

            else
                [ LocalGet 1, int count, I64Add, LocalSet 1 ]

        choose : Int -> List Instruction -> List Instruction -> List Instruction
        choose limit yes no =
            [ LocalGet code, int limit, I64LtU, If Type.EmptyBlock yes no ]
    in
    { key = if writing then 59 else 58
    , params = if writing then [ bytes, Integer, Text ] else [ Text ]
    , result = Integer
    , locals = if writing then 3 else 5
    , body =
        [ Block Type.EmptyBlock
            [ Loop Type.EmptyBlock
                ([ LocalGet cursor, LocalGet source ] ++ loadTag ++ [ I64GeU, BrIf 1 ]
                    ++ next ++ [ LocalSet code ] ++ advance
                    ++ [ LocalGet code, int 0xD800, I64Sub, int 2048, I64LtU, If Type.EmptyBlock surrogate [] ]
                    ++ choose 128 (write 1 0) (choose 2048 (write 2 192) (choose 65536 (write 3 224) (write 4 240)))
                    ++ [ Br 0 ]
                )
            ]
        , LocalGet 1
        ]
    }
