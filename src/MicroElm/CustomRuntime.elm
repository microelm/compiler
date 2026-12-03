module MicroElm.CustomRuntime exposing (BootstrapEntry, appendStrings, arrayAppend, arrayFold, arrayMap, arrayUpdate, attach, attachBootstrap, compareValues, comparisonDescriptor, formatInt, initializeArray, initializeArrayFromList, int, loadField, loadTag, naturalLog, openRecordRead, storeField, storeTag, stringChars, stringCons, stringIndexes, stringJoin, stringLiteral, stringPattern, stringSplit, stringStartsWith, valueSignature, vectorSlice)

{-| Custom values are private pointers to a tag followed by zero or more
64-bit fields. Records leave the tag slot unused; closures store their table index there.
Internal values use the same i64 lane, including i32 memory pointers and table indices.
The arena is shared by internal calls but reset for each host invocation of Elm.
No pointer crosses either host ABI.
-}

import Bitwise
import Wasm.Core as Core exposing (External(..))
import Wasm.Core.Immediate exposing (MemArg)
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type as Type


type alias Entry =
    { name : String, function : Int, arity : Int }


type alias ConstructorLayout =
    { tag : Int, arity : Int }


attachArena : Int -> Int -> List ConstructorLayout -> Core.Module -> Core.Module
attachArena minimumPages allocatorIndex constructors mod =
    { mod
        | types = mod.types ++ [ valueSignature 1 ] ++ List.map (.arity >> valueSignature) constructors
        , functions = mod.functions ++ [ allocator allocatorIndex ] ++ List.indexedMap (\offset -> construct allocatorIndex (allocatorIndex + 1 + offset)) constructors
        , memories = [ Type.Limits32 { minimum = minimumPages, maximum = Just arenaPages } ]
        , globals = [ mutableWord 0 ]
    }


mutableWord : Int -> Core.Global
mutableWord initial =
    { globalType = { value = Type.I32, mutable = True }, initializer = [ I32Const initial ] }


attach : Bool -> Int -> List ConstructorLayout -> List Entry -> Core.Module -> Core.Module
attach usesArena allocatorIndex constructors entries mod =
    let
        runtime =
            if usesArena then
                attachArena 1 allocatorIndex constructors mod

            else
                mod

        wrappers =
            List.indexedMap (\offset -> wrap usesArena (List.length runtime.functions + offset)) entries
    in
    { runtime
        | types = runtime.types ++ List.map (.arity >> signature Type.I32) entries
        , functions = runtime.functions ++ List.map Tuple.first wrappers
        , exports = List.map Tuple.second wrappers
    }


type alias BootstrapEntry =
    { function : Int, nilTag : Int, consTag : Int }


attachBootstrap : Int -> List ConstructorLayout -> BootstrapEntry -> Core.Module -> ( Core.Module, List { name : String, parameters : List String } )
attachBootstrap allocatorIndex constructors entry mod =
    let
        runtime =
            attachArena mailboxPages allocatorIndex constructors mod

        endpoints =
            [ { name = "begin", parameters = [ "unitCount" ], locals = [], body = bootstrapBegin }
            , { name = "pushUnit", parameters = [ "unit" ], locals = [], body = bootstrapPushUnit }
            , { name = "run", parameters = [], locals = [ Type.I32, Type.I32, Type.I64, Type.I64 ], body = bootstrapRun allocatorIndex entry }
            , { name = "resultLen", parameters = [], locals = [], body = [ GlobalGet resultLength ] }
            , { name = "resultAt", parameters = [ "index" ], locals = [], body = bootstrapResultAt }
            ]

        first =
            List.length runtime.functions

        functions =
            List.indexedMap (\offset endpoint -> { typeIndex = first + offset, locals = endpoint.locals, body = endpoint.body }) endpoints

        exports =
            List.indexedMap (\offset endpoint -> { name = endpoint.name, description = FunctionRef (first + offset) }) endpoints
    in
    ( { runtime
        | types = runtime.types ++ List.map (.parameters >> List.length >> signature Type.I32) endpoints
        , functions = runtime.functions ++ functions
        , globals = runtime.globals ++ [ mutableWord unavailable, mutableWord 0, mutableWord unavailable ]
        , exports = exports
      }
    , List.map (\endpoint -> { name = endpoint.name, parameters = endpoint.parameters }) endpoints
    )


-- The packed mailbox is preallocated; the rest of the regular arena is still grown on demand.
inputUnitCapacity : Int
inputUnitCapacity =
    524288


resultByteCapacity : Int
resultByteCapacity =
    524288


resultBase : Int
resultBase =
    2 * inputUnitCapacity


mailboxPages : Int
mailboxPages =
    (resultBase + resultByteCapacity + 65535) // 65536


scratchBase : Int
scratchBase =
    mailboxPages * 65536


packedInput : MemArg
packedInput =
    { memory = 0, alignment = 1, offset = { high = 0, low = 0 } }


packedResult : MemArg
packedResult =
    { memory = 0, alignment = 0, offset = { high = 0, low = resultBase } }


-- Global 0 is the allocator cursor; these words contain only counts, never scratch pointers.
inputLength : Int
inputLength =
    1


inputReceived : Int
inputReceived =
    2


resultLength : Int
resultLength =
    3


unavailable : Int
unavailable =
    -1


invalidArgument : Int
invalidArgument =
    -2


outputTooLarge : Int
outputTooLarge =
    -3


nonByteResult : Int
nonByteResult =
    -4


bootstrapBegin : List Instruction
bootstrapBegin =
    [ I32Const unavailable, GlobalSet resultLength
    , I32Const unavailable, GlobalSet inputLength
    , LocalGet 0, I32Const inputUnitCapacity, I32GtU, If Type.EmptyBlock [ I32Const invalidArgument, Return ] []
    , LocalGet 0, GlobalSet inputLength
    , I32Const 0, GlobalSet inputReceived
    , I32Const 0
    ]


bootstrapPushUnit : List Instruction
bootstrapPushUnit =
    [ GlobalGet inputReceived, GlobalGet inputLength, I32GeS, If Type.EmptyBlock [ I32Const unavailable, Return ] []
    , LocalGet 0, I32Const 65535, I32GtU, If Type.EmptyBlock [ I32Const invalidArgument, Return ] []
    , GlobalGet inputReceived, I32Const 1, I32Shl, LocalGet 0, I32Store16 packedInput
    , GlobalGet inputReceived, I32Const 1, I32Add, GlobalSet inputReceived
    , I32Const 0
    ]


bootstrapRun : Int -> BootstrapEntry -> List Instruction
bootstrapRun allocatorIndex entry =
    let
        width =
            0

        cursor =
            1

        value =
            2

        word =
            3

        advance =
            [ LocalGet cursor, I32Const 1, I32Add, LocalSet cursor, Br 0 ]

        unpack =
            [ LocalGet cursor, LocalGet width, I32GeU, BrIf 1
            , LocalGet value, I32WrapI64, LocalGet cursor, I32Const 3, I32Shl, I32Add
            , LocalGet cursor, I32Const 1, I32Shl, I64Load16U packedInput, storeField 0
            ]
                ++ advance

        pack =
            [ LocalGet value ]
                ++ loadTag
                ++ [ LocalTee word, int entry.nilTag, I64Eq, BrIf 1
                   , LocalGet word, int entry.consTag, I64Ne, If Type.EmptyBlock [ Unreachable ] []
                   , LocalGet cursor, I32Const resultByteCapacity, I32GeU, If Type.EmptyBlock [ I32Const outputTooLarge, Return ] []
                   , LocalGet value
                   ]
                ++ loadField 0
                ++ [ LocalTee word, int 255, I64GtU, If Type.EmptyBlock [ I32Const nonByteResult, Return ] []
                   , LocalGet cursor, LocalGet word, I64Store8 packedResult
                   , LocalGet value
                   ]
                ++ loadField 1
                ++ [ LocalSet value ]
                ++ advance
    in
    [ GlobalGet inputLength, LocalTee width, GlobalGet inputReceived, I32Ne, If Type.EmptyBlock [ I32Const unavailable, Return ] []
    , I32Const unavailable, GlobalSet inputLength
    , I32Const scratchBase, GlobalSet 0
    , LocalGet width, I64ExtendI32U, int 1, I64Add, int 3, I64Shl, Call allocatorIndex, LocalTee value, I32WrapI64
    , LocalGet width, I64ExtendI32U, storeTag
    , Block Type.EmptyBlock [ Loop Type.EmptyBlock unpack ]
    , LocalGet value, Call entry.function, LocalSet value
    , I32Const 0, LocalSet cursor
    , Block Type.EmptyBlock [ Loop Type.EmptyBlock pack ]
    , LocalGet cursor, GlobalSet resultLength
    , I32Const 0
    ]


bootstrapResultAt : List Instruction
bootstrapResultAt =
    [ GlobalGet resultLength, I32Const unavailable, I32Eq, If Type.EmptyBlock [ I32Const unavailable, Return ] []
    , LocalGet 0, GlobalGet resultLength, I32GeU, If Type.EmptyBlock [ I32Const invalidArgument, Return ] []
    , LocalGet 0, I32Load8U packedResult
    ]


signature : Type.ValueType -> Int -> List Type.Subtype
signature lane arity =
    [ { final = True, supertype = Nothing, composite = Type.FunctionType (List.repeat arity lane) [ lane ] } ]


valueSignature : Int -> List Type.Subtype
valueSignature =
    signature Type.I64


wrap : Bool -> Int -> Entry -> ( Core.Function, Core.Export )
wrap usesArena index entry =
    let
        reset =
            if usesArena then
                [ I32Const 0, GlobalSet 0 ]

            else
                []
    in
    ( { typeIndex = index
      , locals = []
      , body = reset ++ List.concatMap (\slot -> [ LocalGet slot, I64ExtendI32S ]) (List.range 0 (entry.arity - 1)) ++ [ Call entry.function, I32WrapI64 ]
      }
    , { name = entry.name, description = FunctionRef index }
    )


construct : Int -> Int -> { tag : Int, arity : Int } -> Core.Function
construct allocatorIndex index { tag, arity } =
    let
        store slot =
            [ LocalGet arity, I32WrapI64, LocalGet slot, storeField slot ]
    in
    { typeIndex = index
    , locals = [ Type.I64 ]
    , body =
        [ int (8 * (arity + 1)), Call allocatorIndex, LocalTee arity, I32WrapI64, int tag, storeTag ]
            ++ List.concatMap store (List.range 0 (arity - 1))
            ++ [ LocalGet arity ]
    }


utf16Units : String -> List Int
utf16Units value =
    let
        units char =
            let
                code =
                    Char.toCode char
            in
            if code < 0x00010000 then
                [ code ]

            else
                let
                    supplementary =
                        code - 0x00010000
                in
                [ 0xD800 + supplementary // 1024, 0xDC00 + modBy 1024 supplementary ]

    in
    String.toList value |> List.concatMap units


{-| A string stores its UTF-16 length followed by the code units in value slots.
-}
stringLiteral : Int -> Int -> String -> List Instruction
stringLiteral allocatorIndex slot value =
    let
        words =
            utf16Units value

        length =
            List.length words

        store index unit =
            [ LocalGet slot, I32WrapI64, int unit, storeField index ]
    in
    [ int (8 * (length + 1)), Call allocatorIndex, LocalTee slot, I32WrapI64, int length, storeTag ]
        ++ List.concat (List.indexedMap store words)
        ++ [ LocalGet slot ]


stringPattern : List Instruction -> String -> List (List Instruction)
stringPattern read value =
    let
        units =
            utf16Units value
    in
    (read ++ loadTag ++ [ int (List.length units), I64Eq ])
        :: List.indexedMap (\index unit -> read ++ loadField index ++ [ int unit, I64Eq ]) units


{-| Consume two string pointers and allocate a string with both UTF-16 payloads.
-}
appendStrings : Int -> Int -> List Instruction
appendStrings allocatorIndex slot =
    let
        left =
            slot

        right =
            slot + 1

        leftBytes =
            slot + 2

        rightBytes =
            slot + 3

        result =
            slot + 4

        payload pointer =
            [ LocalGet pointer, I32WrapI64, I32Const 8, I32Add ]

        byteLength pointer length =
            [ LocalGet pointer ] ++ loadTag ++ [ int 3, I64Shl, LocalSet length ]

        totalBytes =
            [ LocalGet leftBytes, LocalGet rightBytes, I64Add ]
    in
    [ LocalSet right, LocalSet left ]
        ++ byteLength left leftBytes
        ++ byteLength right rightBytes
        ++ totalBytes
        ++ [ int 8, I64Add, Call allocatorIndex, LocalTee result, I32WrapI64 ]
        ++ totalBytes
        ++ [ int 3, I64ShrU, storeTag ]
        ++ payload result
        ++ payload left
        ++ [ LocalGet leftBytes, I32WrapI64, MemoryCopy 0 0 ]
        ++ payload result
        ++ [ LocalGet leftBytes, I32WrapI64, I32Add ]
        ++ payload right
        ++ [ LocalGet rightBytes, I32WrapI64, MemoryCopy 0 0, LocalGet result ]


{-| Format a signed i64 as decimal, using an unsigned magnitude so even the minimum fits.
-}
formatInt : Int -> { locals : Int, body : List Instruction }
formatInt allocatorIndex =
    let
        magnitude =
            1

        width =
            2

        result =
            3

        cursor =
            4

        negative =
            [ LocalGet 0, int 0, I64LtS ]

        shiftDigit slot =
            [ LocalGet slot, int 10, I64DivU, LocalTee slot, I64Eqz, BrIf 1, Br 0 ]

        countDigits =
            [ Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet width, int 1, I64Add, LocalSet width ] ++ shiftDigit cursor)
                ]
            ]

        writeDigits =
            [ Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet result, LocalGet cursor, int 8, I64Mul, I64Add, I32WrapI64
                     , LocalGet magnitude, int 10, I64RemU, int 48, I64Add, storeTag
                     , LocalGet cursor, int 1, I64Sub, LocalSet cursor
                     ]
                        ++ shiftDigit magnitude
                    )
                ]
            ]
    in
    { locals = 4
    , body =
        negative
            ++ [ If (Type.ResultBlock Type.I64) [ int 0, LocalGet 0, I64Sub ] [ LocalGet 0 ]
               , LocalTee magnitude, LocalSet cursor
               ]
            ++ countDigits
            ++ [ LocalGet width ]
            ++ negative
            ++ [ I64ExtendI32U, I64Add, LocalTee cursor, int 1, I64Add, int 8, I64Mul
               , Call allocatorIndex, LocalTee result, I32WrapI64, LocalGet cursor, storeTag
               ]
            ++ writeDigits
            ++ negative
            ++ [ If Type.EmptyBlock [ LocalGet result, I32WrapI64, int 45, storeField 0 ] []
               , LocalGet result
               ]
    }


{-| Decode UTF-16 back to front so prepending yields a list in source order.
-}
stringChars : Int -> Int -> { locals : Int, body : List Instruction }
stringChars nil cons =
    let
        cursor =
            1

        chars =
            2

        trailing =
            3

        leading =
            4

        codeUnit =
            [ LocalGet 0, LocalGet cursor, int 8, I64Mul, I64Add ] ++ loadTag

        retreat =
            [ LocalGet cursor, int 1, I64Sub, LocalSet cursor ]

        inRange slot from to =
            [ LocalGet slot, int from, I64Sub, int (to - from), I64LeU ]

        pair =
            [ LocalGet leading, int 55296, I64Sub, int 10, I64Shl
            , LocalGet trailing, int 56320, I64Sub, I64Add, int 65536, I64Add, LocalSet trailing
            ]
                ++ retreat
    in
    { locals = 4
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalSet cursor, Call nil, LocalSet chars
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, I64Eqz, BrIf 1 ]
                            ++ codeUnit
                            ++ [ LocalSet trailing ]
                            ++ retreat
                            ++ inRange trailing 56320 57343
                            ++ [ LocalGet cursor, I64Eqz, I32Eqz, I32And
                               , If Type.EmptyBlock
                                    (codeUnit
                                        ++ [ LocalSet leading ]
                                        ++ inRange leading 55296 56319
                                        ++ [ If Type.EmptyBlock pair [] ]
                                    )
                                    []
                               , LocalGet trailing, LocalGet chars, Call cons, LocalSet chars, Br 0
                               ]
                        )
                    ]
               , LocalGet chars
               ]
    }


{-| Return -1, 0, or 1. Scalar witnesses order signed Ints and UTF-16 text.
Negative witnesses point to a descriptor for lexicographic list or tuple ordering.
-}
compareValues : Int -> { locals : Int, body : List Instruction }
compareValues index =
    let
        left =
            4

        right =
            5

        cursor =
            3

        a =
            6

        b =
            7

        order x y =
            [ LocalGet x, LocalGet y, I64GtS, I64ExtendI32U
            , LocalGet x, LocalGet y, I64LtS, I64ExtendI32U, I64Sub
            ]

        readUnit slot =
            [ LocalGet slot, LocalGet cursor, int 8, I64Mul, I64Add ] ++ loadTag

        descriptor =
            cursor

        element =
            right

        readIndexed pointer =
            [ LocalGet pointer, LocalGet element, int 8, I64Mul, I64Add ] ++ loadTag

        stopIfDifferent =
            [ Call index, LocalTee a, I64Eqz, I32Eqz, If Type.EmptyBlock [ LocalGet a, Return ] [] ]

        emptyList slot =
            [ LocalGet slot ] ++ loadTag ++ [ LocalGet descriptor ] ++ loadField 1 ++ [ I64Eq, I64ExtendI32U ]

        lists =
            [ Loop Type.EmptyBlock
                (emptyList 0
                    ++ [ LocalSet a ]
                    ++ emptyList 1
                    ++ [ LocalTee b, LocalGet a, I64Or, I32WrapI64, If Type.EmptyBlock (order b a ++ [ Return ]) []
                       , LocalGet 0
                       ]
                    ++ loadField 0
                    ++ [ LocalGet 1 ]
                    ++ loadField 0
                    ++ [ LocalGet descriptor ]
                    ++ loadField 0
                    ++ stopIfDifferent
                    ++ [ LocalGet 0 ]
                    ++ loadField 1
                    ++ [ LocalSet 0, LocalGet 1 ]
                    ++ loadField 1
                    ++ [ LocalSet 1, Br 0 ]
                )
            , Unreachable
            ]

        tuples =
            [ int 1, LocalSet element
            , Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet element, LocalGet left, I64GtU, BrIf 1 ]
                        ++ readIndexed 0
                        ++ readIndexed 1
                        ++ readIndexed descriptor
                        ++ stopIfDifferent
                        ++ [ LocalGet element, int 1, I64Add, LocalSet element, Br 0 ]
                    )
                ]
            , int 0, Return
            ]

        composite =
            [ int -1, LocalGet 2, I64Sub, LocalTee descriptor ]
                ++ loadTag
                ++ [ LocalTee left, int 1, I64Eq, If Type.EmptyBlock lists tuples ]

        charKey slot =
            let
                relative =
                    [ LocalGet slot, int 65536, I64Sub ]
            in
            [ LocalGet slot, int 65536, I64LtU
            , If (Type.ResultBlock Type.I64)
                [ LocalGet slot, int 16, I64Shl ]
                (relative
                    ++ [ int 10, I64ShrU, int 55296, I64Add, int 16, I64Shl ]
                    ++ relative
                    ++ [ int 1023, I64And, int 56320, I64Add, I64Or ]
                )
            ]
    in
    { locals = 5
    , body =
        [ LocalGet 2, int 0, I64LtS, If Type.EmptyBlock composite []
        , Block (Type.ResultBlock Type.I64)
            ([ LocalGet 2, I64Eqz, If Type.EmptyBlock (order 0 1 ++ [ Br 1 ]) []
             , LocalGet 2, int 2, I64Eq
             , If Type.EmptyBlock (charKey 0 ++ [ LocalSet a ] ++ charKey 1 ++ [ LocalSet b ] ++ order a b ++ [ Br 1 ]) []
             , LocalGet 0
             ]
                ++ loadTag
                ++ [ LocalSet left, LocalGet 1 ]
                ++ loadTag
                ++ [ LocalSet right, int 1, LocalSet cursor
                   , Block Type.EmptyBlock
                        [ Loop Type.EmptyBlock
                            ([ LocalGet cursor, LocalGet left, I64GtU
                             , LocalGet cursor, LocalGet right, I64GtU, I32Or, BrIf 1
                             ]
                                ++ readUnit 0
                                ++ [ LocalSet a ]
                                ++ readUnit 1
                                ++ [ LocalSet b, LocalGet a, LocalGet b, I64Ne
                                   , If Type.EmptyBlock (order a b ++ [ Br 3 ]) []
                                   , LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0
                                   ]
                            )
                        ]
                   ]
                ++ order left right
            )
        ]
    }


{-| Store the shape and child witnesses in the arena. Negative descriptors cannot
be confused with the scalar witnesses 0, 1, and 2, even at arena address zero.
-}
comparisonDescriptor : Int -> { locals : Int, body : List Instruction }
comparisonDescriptor allocatorIndex =
    { locals = 1
    , body =
        [ int 32, Call allocatorIndex, LocalTee 4, I32WrapI64, LocalGet 0, storeTag
        , LocalGet 4, I32WrapI64, LocalGet 1, storeField 0
        , LocalGet 4, I32WrapI64, LocalGet 2, storeField 1
        , LocalGet 4, I32WrapI64, LocalGet 3, storeField 2
        , int -1, LocalGet 4, I64Sub
        ]
    }


{-| Slice a length-prefixed vector of values (also used by UTF-16 strings).
-}
vectorSlice : Int -> { locals : Int, body : List Instruction }
vectorSlice allocatorIndex =
    let
        length =
            3

        width =
            4

        output =
            5

        normalize slot =
            [ LocalGet slot, int 0, I64LtS
            , If Type.EmptyBlock [ LocalGet slot, LocalGet length, I64Add, LocalSet slot ] []
            , LocalGet slot, int 0, I64LtS
            , If Type.EmptyBlock [ int 0, LocalSet slot ]
                [ LocalGet slot, LocalGet length, I64GtS
                , If Type.EmptyBlock [ LocalGet length, LocalSet slot ] []
                ]
            ]
    in
    { locals = 3
    , body =
        [ LocalGet 2 ]
            ++ loadTag
            ++ [ LocalSet length ]
            ++ normalize 0
            ++ normalize 1
            ++ [ LocalGet 1, LocalGet 0, I64Sub, LocalTee width, int 0, I64LtS
               , If Type.EmptyBlock [ int 0, LocalSet width ] []
               , LocalGet width, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, I32WrapI64, LocalGet width, storeTag
               , LocalGet output, int 8, I64Add, I32WrapI64
               , LocalGet 2, LocalGet 0, int 1, I64Add, int 8, I64Mul, I64Add, I32WrapI64
               , LocalGet width, int 8, I64Mul, I32WrapI64, MemoryCopy 0 0
               , LocalGet output
               ]
    }


stringStartsWith : { locals : Int, body : List Instruction }
stringStartsWith =
    let
        width =
            2

        cursor =
            3

        unit slot =
            [ LocalGet slot, LocalGet cursor, int 8, I64Mul, I64Add ] ++ loadTag
    in
    { locals = 2
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee width, LocalGet 1 ]
            ++ loadTag
            ++ [ I64GtU, If Type.EmptyBlock [ int 0, Return ] []
               , int 1, LocalSet cursor
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, LocalGet width, I64GtU, BrIf 1 ]
                            ++ unit 0
                            ++ unit 1
                            ++ [ I64Ne, If Type.EmptyBlock [ int 0, Return ] []
                               , LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0
                               ]
                        )
                    ]
               , int 1
               ]
    }


{-| Return non-overlapping match offsets in UTF-16 units, as in Elm's String.indexes.
-}
stringIndexes : Int -> Int -> { locals : Int, body : List Instruction }
stringIndexes nilIndex consIndex =
    let
        width =
            2

        limit =
            3

        start =
            4

        offset =
            5

        nil =
            6

        head =
            7

        tail =
            8

        next =
            9

        unit indices =
            indices ++ [ int 1, I64Add, int 8, I64Mul, I64Add ] ++ loadTag

        save =
            [ LocalGet start, LocalGet nil, Call consIndex, LocalSet next
            , LocalGet tail, LocalGet nil, I64Eq
            , If Type.EmptyBlock [ LocalGet next, LocalSet head ]
                [ LocalGet tail, I32WrapI64, LocalGet next, storeField 1 ]
            , LocalGet next, LocalSet tail, LocalGet width
            ]
    in
    { locals = 8
    , body =
        [ Call nilIndex, LocalTee nil, LocalTee head, LocalSet tail, LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee width, I64Eqz, If Type.EmptyBlock [ LocalGet nil, Return ] [], LocalGet 1 ]
            ++ loadTag
            ++ [ LocalGet width, I64Sub, LocalSet limit
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        [ LocalGet start, LocalGet limit, I64GtS, BrIf 1, int 0, LocalSet offset
                        , Block Type.EmptyBlock
                            [ Loop Type.EmptyBlock
                                ([ LocalGet offset, LocalGet width, I64Eq, BrIf 1 ]
                                    ++ unit [ LocalGet 0, LocalGet offset ]
                                    ++ unit [ LocalGet 1, LocalGet start, LocalGet offset, I64Add ]
                                    ++ [ I64Ne, BrIf 1, LocalGet offset, int 1, I64Add, LocalSet offset, Br 0 ]
                                )
                            ]
                        , LocalGet start, LocalGet offset, LocalGet width, I64Eq
                        , If (Type.ResultBlock Type.I64) save [ int 1 ]
                        , I64Add, LocalSet start, Br 0
                        ]
                    ]
               , LocalGet head
               ]
    }


{-| The String projection uses a list for the split kernel's JS array result.
-}
stringSplit : Int -> Int -> Int -> Int -> Int -> { locals : Int, body : List Instruction }
stringSplit sliceIndex indexesIndex nilIndex nilTag consIndex =
    let
        separatorLength =
            2

        textLength =
            3

        nil =
            4

        head =
            5

        cursor =
            6

        start =
            7

        end =
            8

        tail =
            9

        last =
            10

        sliceTo stop =
            [ LocalGet start, LocalGet stop, LocalGet 1, Call sliceIndex ]

        isNil slot =
            [ LocalGet slot ] ++ loadTag ++ [ int nilTag, I64Eq ]

        codeUnits =
            [ LocalGet nil, LocalSet head, LocalGet textLength, LocalSet end
            , Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet end, I64Eqz, BrIf 1, LocalGet end, int 1, I64Sub, LocalSet start ]
                        ++ sliceTo end
                        ++ [ LocalGet head, Call consIndex, LocalSet head, LocalGet start, LocalSet end, Br 0 ]
                    )
                ]
            , LocalGet head
            ]

        -- The offsets are private, fresh cons cells; reuse them for the chunks.
        chunks =
            [ LocalGet 0, LocalGet 1, Call indexesIndex, LocalTee head, LocalSet cursor
            , Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    (isNil cursor
                        ++ [ BrIf 1, LocalGet cursor ]
                        ++ loadField 0
                        ++ [ LocalSet end, LocalGet cursor, I32WrapI64 ]
                        ++ sliceTo end
                        ++ [ storeField 0, LocalGet end, LocalGet separatorLength, I64Add, LocalSet start
                           , LocalGet cursor, LocalTee tail
                           ]
                        ++ loadField 1
                        ++ [ LocalSet cursor, Br 0 ]
                    )
                ]
            ]
                ++ sliceTo textLength
                ++ [ LocalGet nil, Call consIndex, LocalSet last ]
                ++ isNil head
                ++ [ If (Type.ResultBlock Type.I64)
                        [ LocalGet last ]
                        [ LocalGet tail, I32WrapI64, LocalGet last, storeField 1, LocalGet head ]
                   ]
    in
    { locals = 9
    , body =
        [ LocalGet 1 ]
            ++ loadTag
            ++ [ LocalSet textLength, Call nilIndex, LocalSet nil, LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee separatorLength, I64Eqz, If (Type.ResultBlock Type.I64) codeUnits chunks ]
    }


{-| Count the UTF-16 slots first, then copy chunks and separators into one vector.
-}
stringJoin : Int -> Int -> { locals : Int, body : List Instruction }
stringJoin allocatorIndex nilTag =
    let
        cursor =
            2

        length =
            3

        output =
            4

        destination =
            5

        chunk =
            6

        bytes =
            7

        walk emit =
            [ LocalGet 1, LocalSet cursor
            , Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet cursor ]
                        ++ loadTag
                        ++ [ int nilTag, I64Eq, BrIf 1, LocalGet cursor, LocalGet 1, I64Ne
                           , If Type.EmptyBlock (emit [ LocalGet 0 ]) []
                           ]
                        ++ emit ([ LocalGet cursor ] ++ loadField 0)
                        ++ [ LocalGet cursor ]
                        ++ loadField 1
                        ++ [ LocalSet cursor, Br 0 ]
                    )
                ]
            ]

        count getChunk =
            getChunk ++ loadTag ++ [ LocalGet length, I64Add, LocalSet length ]

        copy getChunk =
            getChunk
                ++ [ LocalTee chunk ]
                ++ loadTag
                ++ [ int 8, I64Mul, LocalSet bytes, LocalGet destination, I32WrapI64
                   , LocalGet chunk, int 8, I64Add, I32WrapI64, LocalGet bytes, I32WrapI64, MemoryCopy 0 0
                   , LocalGet destination, LocalGet bytes, I64Add, LocalSet destination
                   ]
    in
    { locals = 6
    , body =
        walk count
            ++ [ LocalGet length, int ((arenaPages * 65536 // 8) - 1), I64GtU, If Type.EmptyBlock [ Unreachable ] []
               , LocalGet length, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, I32WrapI64, LocalGet length, storeTag
               , LocalGet output, int 8, I64Add, LocalSet destination
               ]
            ++ walk copy
            ++ [ LocalGet output ]
    }


stringCons : Int -> { locals : Int, body : List Instruction }
stringCons allocatorIndex =
    let
        width =
            2

        tail =
            3

        output =
            4

        relative =
            [ LocalGet 0, int 65536, I64Sub ]
    in
    { locals = 3
    , body =
        [ LocalGet 0, int 65536, I64LtU, If (Type.ResultBlock Type.I64) [ int 1 ] [ int 2 ], LocalSet width
        , LocalGet 1
        ]
            ++ loadTag
            ++ [ LocalTee tail, LocalGet width, I64Add, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, I32WrapI64, LocalGet width, LocalGet tail, I64Add, storeTag
               , LocalGet width, int 1, I64Eq
               , If Type.EmptyBlock [ LocalGet output, I32WrapI64, LocalGet 0, storeField 0 ]
                    ([ LocalGet output, I32WrapI64 ]
                        ++ relative
                        ++ [ int 10, I64ShrU, int 55296, I64Add, storeField 0, LocalGet output, I32WrapI64 ]
                        ++ relative
                        ++ [ int 1023, I64And, int 56320, I64Add, storeField 1 ]
                    )
               , LocalGet output, LocalGet width, int 1, I64Add, int 8, I64Mul, I64Add, I32WrapI64
               , LocalGet 1, int 8, I64Add, I32WrapI64
               , LocalGet tail, int 8, I64Mul, I32WrapI64, MemoryCopy 0 0
               , LocalGet output
               ]
    }


{-| Compute ln(x) in a standalone module. Inputs, outputs and locals use the i64
value lane; floating-point operations use f64 on the operand stack.
-}
naturalLog : { locals : Int, body : List Instruction }
naturalLog =
    let
        f64 hi lo =
            F64Const { high = hi, low = lo }

        bits hi =
            [ f64 hi 0, I64ReinterpretF64 ]

        get slot =
            [ LocalGet slot, F64ReinterpretI64 ]

        set slot =
            [ I64ReinterpretF64, LocalSet slot ]

        exponent =
            [ LocalGet 0, int 52, I64ShrU, int 2047, I64And ]

        scale =
            1

        s =
            2

        square =
            3

        one =
            f64 0x3FF00000 0

        two =
            f64 0x40000000 0

        -- For m in [sqrt(1/2), sqrt(2)], s = (m-1)/(m+1) has |s| < 0.172.
        -- The omitted tail of 2*atanh(s) is below 7e-21 before f64 rounding.
        coefficients =
            [ one
            , f64 0x3FD55555 0x55555555
            , f64 0x3FC99999 0x9999999A
            , f64 0x3FC24924 0x92492492
            , f64 0x3FBC71C7 0x1C71C71C
            , f64 0x3FB745D1 0x745D1746
            , f64 0x3FB3B13B 0x13B13B14
            , f64 0x3FB11111 0x11111111
            , f64 0x3FAE1E1E 0x1E1E1E1E
            , f64 0x3FAAF286 0xBCA1AF28
            , f64 0x3FA86186 0x18618618
            ]

        -- Generate Horner evaluation for 1 + s²/3 + ... + s^22/23.
        polynomial =
            [ f64 0x3FA642C8 0x590B2164 ]
                ++ List.concatMap (\coefficient -> get square ++ [ F64Mul, coefficient, F64Add ]) (List.reverse coefficients)
    in
    { locals = 3
    , body =
        get 0
            ++ [ f64 0 0, F64Eq, If Type.EmptyBlock (bits 0xFFF00000 ++ [ Return ]) [] ]
            ++ get 0
            ++ [ f64 0 0, F64Lt, If Type.EmptyBlock (bits 0x7FF80000 ++ [ Return ]) [] ]
            ++ exponent
            ++ [ int 2047, I64Eq, If Type.EmptyBlock [ LocalGet 0, Return ] [] ]
            ++ exponent
            ++ [ I64Eqz
               , If Type.EmptyBlock
                    (get 0 ++ [ f64 0x43500000 0, F64Mul ] ++ set 0 ++ [ int -54, LocalSet scale ])
                    []
               ]
            ++ exponent
            ++ [ int 1023, I64Sub, LocalGet scale, I64Add, LocalSet scale
               , LocalGet 0, int 4503599627370495, I64And, one, I64ReinterpretF64, I64Or, LocalSet 0
               ]
            ++ get 0
            ++ [ f64 0x3FF6A09E 0x667F3BCD, F64Gt
               , If Type.EmptyBlock
                    (get 0 ++ [ f64 0x3FE00000 0, F64Mul ] ++ set 0 ++ [ LocalGet scale, int 1, I64Add, LocalSet scale ])
                    []
               ]
            ++ get 0
            ++ [ one, F64Sub ]
            ++ set 0
            ++ get 0
            ++ get 0
            ++ [ two, F64Add, F64Div ]
            ++ set s
            ++ get s
            ++ get s
            ++ [ F64Mul ]
            ++ set square
            ++ [ LocalGet scale, F64ConvertI64S, f64 0x3FE62E42 0, F64Mul
               , LocalGet scale, F64ConvertI64S, f64 0x3E9FDF47 0x3DE6AF28, F64Mul
               ]
            ++ get s
            ++ [ two, F64Mul ]
            ++ polynomial
            ++ [ F64Mul, F64Add, F64Add, I64ReinterpretF64 ]
    }


{-| Build a fixed array by calling the initializer once for each offset in order.
-}
initializeArray : Int -> { locals : Int, body : List Instruction }
initializeArray allocatorIndex =
    let
        output =
            3

        cursor =
            4
    in
    { locals = 2
    , body =
        allocateArray allocatorIndex output
            ++ [ LocalGet output, I32WrapI64, LocalGet 0, storeTag
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, LocalGet 0, I64GeU, BrIf 1
                         , LocalGet output, LocalGet cursor, int 8, I64Mul, I64Add, I32WrapI64
                         , LocalGet 2, LocalGet 1, LocalGet cursor, I64Add
                         , LocalGet 2
                         ]
                            ++ loadTag
                            ++ [ I32WrapI64, CallIndirect 2 0, storeField 0
                               , LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0
                               ]
                        )
                    ]
               , LocalGet output
               ]
    }


{-| Build a prefix array and return the unconsumed list, using the original tail.
-}
initializeArrayFromList : Int -> Int -> Int -> { locals : Int, body : List Instruction }
initializeArrayFromList allocatorIndex nilTag pairIndex =
    let
        output =
            2

        cursor =
            3
    in
    { locals = 2
    , body =
        allocateArray allocatorIndex output
            ++ [ Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, LocalGet 0, I64GeU, BrIf 1, LocalGet 1 ]
                            ++ loadTag
                            ++ [ int nilTag, I64Eq, BrIf 1
                               , LocalGet output, LocalGet cursor, int 8, I64Mul, I64Add, I32WrapI64, LocalGet 1
                               ]
                            ++ loadField 0
                            ++ [ storeField 0, LocalGet 1 ]
                            ++ loadField 1
                            ++ [ LocalSet 1, LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0 ]
                        )
                    ]
               , LocalGet output, I32WrapI64, LocalGet cursor, storeTag
               , LocalGet output, LocalGet 1, Call pairIndex
               ]
    }


{-| Fold in element order or in reverse, passing Elm's (element, accumulator) pair of arguments.
-}
arrayFold : Bool -> { locals : Int, body : List Instruction }
arrayFold reverse =
    let
        width =
            3

        cursor =
            4

        start =
            if reverse then
                [ LocalGet width, LocalSet cursor ]

            else
                []

        before =
            if reverse then
                [ LocalGet cursor, I64Eqz, BrIf 1, LocalGet cursor, int 1, I64Sub, LocalSet cursor ]

            else
                [ LocalGet cursor, LocalGet width, I64GeU, BrIf 1 ]

        after =
            if reverse then
                []

            else
                [ LocalGet cursor, int 1, I64Add, LocalSet cursor ]
    in
    { locals = 2
    , body =
        [ LocalGet 2 ]
            ++ loadTag
            ++ [ LocalSet width ]
            ++ start
            ++ [ Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        (before
                            ++ [ LocalGet 0, LocalGet 2, LocalGet cursor, int 8, I64Mul, I64Add ]
                            ++ loadField 0
                            ++ [ LocalGet 1, LocalGet 0 ]
                            ++ loadTag
                            ++ [ I32WrapI64, CallIndirect 3 0, LocalSet 1 ]
                            ++ after
                            ++ [ Br 0 ]
                        )
                    ]
               , LocalGet 1
               ]
    }


{-| Map into a fresh array, optionally supplying each element's offset index.
-}
arrayMap : Int -> Bool -> { locals : Int, body : List Instruction }
arrayMap allocatorIndex indexed =
    let
        source =
            if indexed then
                2

            else
                1

        width =
            source + 1

        output =
            source + 2

        cursor =
            source + 3

        position =
            [ LocalGet cursor, int 8, I64Mul, I64Add ]

        index =
            if indexed then
                [ LocalGet 1, LocalGet cursor, I64Add ]

            else
                []
    in
    { locals = 3
    , body =
        [ LocalGet source ]
            ++ loadTag
            ++ [ LocalTee width, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, I32WrapI64, LocalGet width, storeTag
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, LocalGet width, I64GeU, BrIf 1, LocalGet output ]
                            ++ position
                            ++ [ I32WrapI64, LocalGet 0 ]
                            ++ index
                            ++ [ LocalGet source ]
                            ++ position
                            ++ loadField 0
                            ++ [ LocalGet 0 ]
                            ++ loadTag
                            ++ [ I32WrapI64, CallIndirect (source + 1) 0, storeField 0
                               , LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0
                               ]
                        )
                    ]
               , LocalGet output
               ]
    }


{-| Append up to the requested total length while keeping the entire first array.
-}
arrayAppend : Int -> { locals : Int, body : List Instruction }
arrayAppend allocatorIndex =
    let
        left =
            3

        right =
            4

        output =
            5

        words slot =
            [ LocalGet slot, int 8, I64Mul, I32WrapI64 ]
    in
    { locals = 3
    , body =
        [ LocalGet 0, int 0, I64LtS, If Type.EmptyBlock [ Unreachable ] []
        , LocalGet 1
        ]
            ++ loadTag
            ++ [ LocalSet left, LocalGet 2 ]
            ++ loadTag
            ++ [ LocalSet right
               , LocalGet 0, LocalGet left, I64Sub, LocalTee 0, int 0, I64LtS
               , If Type.EmptyBlock [ int 0, LocalSet right ]
                    [ LocalGet 0, LocalGet right, I64LtU
                    , If Type.EmptyBlock [ LocalGet 0, LocalSet right ] []
                    ]
               , LocalGet left, LocalGet right, I64Add, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, I32WrapI64, LocalGet left, LocalGet right, I64Add, storeTag
               , LocalGet output, int 8, I64Add, I32WrapI64, LocalGet 1, int 8, I64Add, I32WrapI64
               ]
            ++ words left
            ++ [ MemoryCopy 0 0
               , LocalGet output, LocalGet left, int 1, I64Add, int 8, I64Mul, I64Add, I32WrapI64
               , LocalGet 2, int 8, I64Add, I32WrapI64
               ]
            ++ words right
            ++ [ MemoryCopy 0 0, LocalGet output ]
    }


{-| Copy an array before setting an element or appending one.
-}
arrayUpdate : Int -> Bool -> { locals : Int, body : List Instruction }
arrayUpdate allocatorIndex push =
    let
        arity =
            if push then
                2

            else
                3

        source =
            arity - 1

        width =
            arity

        output =
            arity + 1

        checkedIndex =
            if push then
                []

            else
                [ LocalGet 0, LocalGet width, I64GeU, If Type.EmptyBlock [ Unreachable ] [] ]

        index =
            if push then
                width

            else
                0

        extra =
            if push then
                1

            else
                0
    in
    { locals = 2
    , body =
        [ LocalGet source ]
            ++ loadTag
            ++ [ LocalSet width ]
            ++ checkedIndex
            ++ [ LocalGet width, int (extra + 1), I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, I32WrapI64, LocalGet source, I32WrapI64
               , LocalGet width, int 1, I64Add, int 8, I64Mul, I32WrapI64, MemoryCopy 0 0
               , LocalGet output, I32WrapI64, LocalGet width, int extra, I64Add, storeTag
               , LocalGet output, LocalGet index, int 8, I64Mul, I64Add, I32WrapI64
               , LocalGet (arity - 2), storeField 0, LocalGet output
               ]
    }


allocateArray : Int -> Int -> List Instruction
allocateArray allocatorIndex output =
    [ LocalGet 0, int ((arenaPages * 65536 // 8) - 1), I64GtU, If Type.EmptyBlock [ Unreachable ] []
    , LocalGet 0, int 1, I64Add, int 8, I64Mul, Call allocatorIndex, LocalSet output
    ]


arenaPages : Int
arenaPages =
    256


allocator : Int -> Core.Function
allocator index =
    { typeIndex = index
    , locals = [ Type.I32, Type.I32, Type.I32 ]
    , body =
        [ GlobalGet 0
        , LocalTee 1
        , LocalGet 0
        , I32WrapI64
        , I32Add
        , LocalTee 2
        , I32Const (arenaPages * 65536)
        , I32GtU
        , If Type.EmptyBlock [ Unreachable ] []
        , LocalGet 2
        , I32Const 65535
        , I32Add
        , I32Const 16
        , I32ShrU
        , LocalTee 3
        , MemorySize 0
        , I32GtU
        , If Type.EmptyBlock
            [ LocalGet 3, MemorySize 0, I32Sub, MemoryGrow 0, I32Const -1, I32Eq, If Type.EmptyBlock [ Unreachable ] [] ]
            []
        , LocalGet 2
        , GlobalSet 0
        , LocalGet 1
        , I64ExtendI32U
        ]
    }


{-| Split a literal exactly within Elm's safe integer range, without an i32 coercion of the low word.
-}
int : Int -> Instruction
int value =
    let
        base =
            4294967296

        low =
            modBy base value
    in
    I64Const { high = Bitwise.shiftRightZfBy 0 ((value - low) // base), low = low }


field : Int -> MemArg
field offset =
    { memory = 0, alignment = 3, offset = { high = 0, low = offset } }


{-| Layout for modules using open records: field count, sorted values, matching
field IDs. A closed access still uses its ordinary static value offset.
-}
openRecordRead : { locals : Int, body : List Instruction }
openRecordRead =
    let
        width =
            2

        keys =
            3

        cursor =
            4

        read slot =
            [ LocalGet slot, LocalGet cursor, int 8, I64Mul, I64Add ] ++ loadField 0
    in
    { locals = 3
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee width, int 8, I64Mul, LocalGet 0, I64Add, LocalSet keys
               , Loop Type.EmptyBlock
                    ([ LocalGet cursor, LocalGet width, I64GeU, If Type.EmptyBlock [ Unreachable ] [] ]
                        ++ read keys
                        ++ [ LocalGet 1, I64Eq, If Type.EmptyBlock (read 0 ++ [ Return ]) []
                           , LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0
                           ]
                    )
               , Unreachable
               ]
    }


loadTag : List Instruction
loadTag =
    [ I32WrapI64, I64Load (field 0) ]


storeTag : Instruction
storeTag =
    I64Store (field 0)


storeField : Int -> Instruction
storeField index =
    I64Store (field (8 * (index + 1)))


loadField : Int -> List Instruction
loadField index =
    [ I32WrapI64, I64Load (field (8 * (index + 1))) ]
