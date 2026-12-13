module MicroElm.CustomRuntime exposing (BootstrapEntry, appendStrings, appendStringsCached, arrayAppend, arrayFold, arrayMap, arrayUpdate, attach, attachBootstrap, charFromCode, charToCode, charToLower, charToUpper, caseClass, clearAppendCache, compareValues, comparisonDescriptor, compactCacheFloor, floatPower, formatInt, initializeArray, initializeArrayFromList, int, intPower, listMapN, listSort, ListOrdering(..), loadField, loadTag, naturalLog, openRecordAddress, copyRecord, staticStringBase, staticStringBytes, expandedByteCount, storeField, storeTag, stringChars, stringCons, stringContains, StringOperation(..), stringWalk, stringFromList, stringIndexes, stringJoin, stringLines, stringLiteral, stringPattern, stringSplit, stringStartsWith, stringStartsWithAt, stringToInt, stringTrim, stringUncons, stringWhitespace, stringWords, utf16CharAt, valueSignature, vectorSlice)

{-| Custom values are private pointers to a tag followed by zero or more
64-bit fields. Open-record layouts use the tag for field offsets; closures store their table index there.
Internal values use the same i64 lane, including i32 memory pointers and table indices.
Scalar-only exports reset the arena on invocation. Buffer hosts reset it explicitly.
Only packed transfer buffers cross the library ABI, never internal Elm values.
-}

import Bitwise
import Wasm.Core as Core exposing (External(..))
import Wasm.Core.Immediate exposing (MemArg)
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type as Type


type alias Entry =
    { name : String, function : Int, inputs : List String, result : String }


type alias ConstructorLayout =
    { tag : Int, arity : Int }


attachArena : Int -> Int -> Int -> List ConstructorLayout -> Core.Module -> Core.Module
attachArena minimumPages maximumPages allocatorIndex constructors mod =
    { mod
        | types = mod.types ++ [ valueSignature 1 ] ++ List.map (.arity >> valueSignature) constructors
        , functions = mod.functions ++ [ allocator maximumPages allocatorIndex ] ++ List.indexedMap (\offset -> construct allocatorIndex (allocatorIndex + 1 + offset)) constructors
        , memories = [ Type.Limits32 { minimum = minimumPages, maximum = Just maximumPages } ]
        , globals = [ mutableWord 0 ]
    }


mutableWord : Int -> Core.Global
mutableWord initial =
    { globalType = { value = Type.I32, mutable = True }, initializer = [ I32Const initial ] }


attach : Bool -> Int -> List ConstructorLayout -> List Entry -> Core.Module -> Core.Module
attach usesArena allocatorIndex constructors entries mod =
    let
        buffers =
            List.any (\entry -> List.any isBuffer (entry.result :: entry.inputs)) entries

        runtime =
            if usesArena || buffers then
                attachArena 1 arenaPages allocatorIndex constructors mod

            else
                mod

        first =
            List.length runtime.functions

        reset =
            [ I32Const 0, GlobalSet 0 ]

        support =
            if buffers then
                [ { name = "__microelm_reset", inputs = [], outputs = [], locals = [], body = reset }
                , { name = "__microelm_alloc", inputs = [ Type.I32 ], outputs = [ Type.I32 ], locals = []
                  , body = [ LocalGet 0, I64ExtendI32U, Call allocatorIndex, I32WrapI64 ]
                  }
                ]

            else
                []

        endpoints =
            List.map (wrap allocatorIndex (if usesArena && not buffers then reset else [])) entries ++ support

        functions : List Core.Function
        functions =
            List.indexedMap (\offset endpoint -> { typeIndex = first + offset, locals = endpoint.locals, body = endpoint.body }) endpoints

        exports : List Core.Export
        exports =
            List.indexedMap (\offset endpoint -> { name = endpoint.name, description = FunctionRef (first + offset) }) endpoints
    in
    { runtime
        | types = runtime.types ++ List.map (\endpoint -> [ { final = True, supertype = Nothing, composite = Type.FunctionType endpoint.inputs endpoint.outputs } ]) endpoints
        , functions = runtime.functions ++ functions
        , exports = exports ++ (if buffers then [ { name = "memory", description = MemoryRef 0 } ] else [])
    }


type alias BootstrapEntry =
    { function : Int, nilTag : Int, consTag : Int }


attachBootstrap : Int -> List ConstructorLayout -> BootstrapEntry -> List Int -> Core.Module -> ( Core.Module, List { name : String, parameters : List String, inputs : List String, result : String } )
attachBootstrap allocatorIndex constructors entry staticBytes mod =
    let
        cache =
            memoizeBootstrap mod

        scratchStart =
            staticStringBase + expandedByteCount staticBytes

        runtime =
            attachArena ((scratchStart + 65535) // 65536) bootstrapArenaPages allocatorIndex constructors { mod | functions = List.reverse cache.functions }

        endpoints =
            [ { name = "begin", parameters = [ "unitCount" ], locals = [], body = bootstrapBegin }
            , { name = "pushUnit", parameters = [ "unit" ], locals = [], body = bootstrapPushUnit }
            , { name = "run", parameters = [], locals = [ Type.I32, Type.I32, Type.I64, Type.I64 ], body = bootstrapRun allocatorIndex scratchStart cache.flags entry }
            , { name = "resultLen", parameters = [], locals = [], body = [ GlobalGet resultLength ] }
            , { name = "resultAt", parameters = [ "index" ], locals = [], body = bootstrapResultAt }
            ]

        first =
            List.length runtime.functions

        functions : List Core.Function
        functions =
            List.indexedMap (\offset endpoint -> { typeIndex = first + offset, locals = endpoint.locals, body = endpoint.body }) endpoints

        exports : List Core.Export
        exports =
            List.indexedMap (\offset endpoint -> { name = endpoint.name, description = FunctionRef (first + offset) }) endpoints

        startIndex =
            first + List.length endpoints

        initializer =
            { typeIndex = startIndex, locals = [ Type.I32 ], body = expandStaticStrings (List.length staticBytes) }
    in
    ( { runtime
        | types = runtime.types ++ List.map (.parameters >> List.length >> signature Type.I32) endpoints ++ [ [ { final = True, supertype = Nothing, composite = Type.FunctionType [] [] } ] ]
        , functions = runtime.functions ++ functions ++ [ initializer ]
        , start = Just startIndex
        , globals = runtime.globals ++ [ mutableWord unavailable, mutableWord 0, mutableWord unavailable, mutableWord 0 ] ++ List.reverse cache.globals
        , data =
            if List.isEmpty staticBytes then
                runtime.data

            else
                runtime.data ++ [ { mode = Core.ActiveData 0 [ I32Const staticStringBase ], bytes = staticBytes } ]
        , exports = exports
      }
    , List.map (\endpoint -> { name = endpoint.name, parameters = endpoint.parameters, inputs = List.repeat (List.length endpoint.parameters) "Int", result = "Int" }) endpoints
    )


type alias BootstrapCache =
    { next : Int, functions : List Core.Function, globals : List Core.Global, flags : List Int }


{-| Constants such as the parsed compiler grammar are pure but expensive. Memoize
zero-argument internal functions for one invocation of the bootstrap entry only.
-}
memoizeBootstrap : Core.Module -> BootstrapCache
memoizeBootstrap mod =
    let
        add : ( List Type.Subtype, Core.Function ) -> BootstrapCache -> BootstrapCache
        add ( signatureGroup, function ) cache =
            case signatureGroup of
                [ { composite } ] ->
                    case composite of
                        Type.FunctionType [] [ Type.I64 ] ->
                            let
                                ready =
                                    cache.next

                                stored =
                                    ready + 1

                                value =
                                    { globalType = { value = Type.I64, mutable = True }, initializer = [ int 0 ] }

                                wrapped =
                                    { function
                                        | body =
                                            [ GlobalGet ready, I32Eqz, I32Eqz
                                            , GlobalGet compactCacheFloor, I32Eqz
                                            , GlobalGet ready, GlobalGet compactCacheFloor, I32LeU, I32Or, I32And
                                            , If (Type.ResultBlock Type.I64) [ GlobalGet stored ]
                                                (function.body ++ [ GlobalSet stored, GlobalGet 0, GlobalSet ready, GlobalGet stored ])
                                            ]
                                    }
                            in
                            { next = stored + 1, functions = wrapped :: cache.functions, globals = value :: mutableWord 0 :: cache.globals, flags = ready :: cache.flags }

                        _ ->
                            { cache | functions = function :: cache.functions }

                _ ->
                    { cache | functions = function :: cache.functions }
    in
    List.foldl add { next = compactCacheFloor + 1, functions = [], globals = [], flags = [] } (List.map2 Tuple.pair mod.types mod.functions)


-- The packed mailbox is preallocated; the rest of the regular arena is still grown on demand.
inputUnitCapacity : Int
inputUnitCapacity =
    1048576


resultByteCapacity : Int
resultByteCapacity =
    1048576


resultBase : Int
resultBase =
    2 * inputUnitCapacity


mailboxPages : Int
mailboxPages =
    (resultBase + resultByteCapacity + 65535) // 65536


appendCacheBase : Int
appendCacheBase =
    mailboxPages * 65536


appendCacheEntries : Int
appendCacheEntries =
    8192


clearAppendCache : List Instruction
clearAppendCache =
    [ I32Const appendCacheBase, I32Const 0, I32Const (32 * appendCacheEntries), MemoryFill 0 ]


staticStringBase : Int
staticStringBase =
    appendCacheBase + 32 * appendCacheEntries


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


compactCacheFloor : Int
compactCacheFloor =
    4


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


bootstrapRun : Int -> Int -> List Int -> BootstrapEntry -> List Instruction
bootstrapRun allocatorIndex scratchStart cacheFlags entry =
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
    , I32Const scratchStart, GlobalSet 0
    , I32Const 0, GlobalSet compactCacheFloor
    ]
        ++ clearAppendCache
        ++ List.concatMap (\flag -> [ I32Const 0, GlobalSet flag ]) cacheFlags
        ++ [ LocalGet width, I64ExtendI32U, int 1, I64Add, int 3, I64Shl, Call allocatorIndex, LocalTee value, I32WrapI64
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


isBuffer : String -> Bool
isBuffer kind =
    kind == "String" || kind == "Bytes"


hostLanes : String -> List Type.ValueType
hostLanes kind =
    if isBuffer kind then
        [ Type.I32, Type.I32 ]

    else if kind == "()" then
        []

    else if kind == "Float" then
        [ Type.F64 ]

    else
        [ Type.I32 ]


type alias Endpoint =
    { name : String, inputs : List Type.ValueType, outputs : List Type.ValueType, locals : List Type.ValueType, body : List Instruction }


wrap : Int -> List Instruction -> Entry -> Endpoint
wrap allocatorIndex reset entry =
    let
        inputs =
            List.concatMap hostLanes entry.inputs

        slot =
            List.length inputs

        read : String -> ( Int, List (List Instruction) ) -> ( Int, List (List Instruction) )
        read kind ( index, reversed ) =
            let
                code =
                    case kind of
                        "()" ->
                            [ int 0 ]

                        "Float" ->
                            [ LocalGet index, I64ReinterpretF64 ]

                        _ ->
                            if isBuffer kind then
                                [ LocalGet index, LocalSet (slot + 1), LocalGet (index + 1), LocalSet (slot + 2) ]
                                    ++ transferBuffer allocatorIndex slot kind True

                            else
                                [ LocalGet index, I64ExtendI32S ]
            in
            ( index + List.length (hostLanes kind), code :: reversed )

        arguments =
            List.foldl read ( 0, [] ) entry.inputs |> Tuple.second |> List.reverse |> List.concat

        result =
            case entry.result of
                "()" ->
                    [ Drop ]

                "Float" ->
                    [ F64ReinterpretI64 ]

                _ ->
                    if isBuffer entry.result then
                        transferBuffer allocatorIndex slot entry.result False

                    else
                        [ I32WrapI64 ]
    in
    { name = entry.name
    , inputs = inputs
    , outputs = hostLanes entry.result
    , locals = if List.any isBuffer (entry.result :: entry.inputs) then [ Type.I64, Type.I32, Type.I32, Type.I32 ] else []
    , body = reset ++ arguments ++ [ Call entry.function ] ++ result
    }


{-| Host strings are packed little-endian UTF-16. Internal strings use one
i64 per unit; internal Bytes have a length tag and a packed payload.
-}
transferBuffer : Int -> Int -> String -> Bool -> List Instruction
transferBuffer allocatorIndex value kind incoming =
    let
        pointer =
            value + 1

        length =
            value + 2

        cursor =
            value + 3

        width =
            [ LocalGet length, I64ExtendI32U ]

        size shift =
            if kind == "String" then
                width ++ [ int shift, I64Shl ]

            else
                width

        host =
            [ LocalGet pointer, LocalGet cursor, I32Const 1, I32Shl, I32Add ]

        internal =
            [ LocalGet value, I32WrapI64, LocalGet cursor, I32Const 3, I32Shl, I32Add ]

        unit =
            if incoming then
                internal ++ host ++ [ I64Load16U packedInput, storeField 0 ]

            else
                host ++ internal ++ [ I64Load (field 8), I64Store16 packedInput ]

        payload =
            [ LocalGet value, I32WrapI64, I32Const 8, I32Add ]

        copy =
            if kind == "Bytes" then
                (if incoming then payload ++ [ LocalGet pointer ] else [ LocalGet pointer ] ++ payload)
                    ++ [ LocalGet length, MemoryCopy 0 0 ]

            else
                [ I32Const 0, LocalSet cursor
                , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, LocalGet length, I32GeU, BrIf 1 ]
                            ++ unit
                            ++ [ LocalGet cursor, I32Const 1, I32Add, LocalSet cursor, Br 0 ]
                        )
                    ]
                ]
    in
    if incoming then
        size 3 ++ [ int 8, I64Add, Call allocatorIndex, LocalTee value, I32WrapI64 ]
            ++ width ++ [ storeTag ] ++ copy ++ [ LocalGet value ]

    else
        [ LocalTee value ] ++ loadTag ++ [ I32WrapI64, LocalSet length ]
            ++ size 1 ++ [ Call allocatorIndex, I32WrapI64, LocalSet pointer ]
            ++ copy ++ [ LocalGet pointer, LocalGet length ]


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


charFromCode : { locals : Int, body : List Instruction }
charFromCode =
    { locals = 0
    , body =
        -- The unsigned test also rejects negative inputs.
        [ LocalGet 0, int 0x0010FFFF, I64GtU
        , If (Type.ResultBlock Type.I64) [ int 0xFFFD ] [ LocalGet 0 ]
        ]
    }


charToCode : { locals : Int, body : List Instruction }
charToCode =
    { locals = 0
    , body =
        [ LocalGet 0, int 0x0010FFFF, I64GtU
        , If (Type.ResultBlock Type.I64) [ LocalGet 0, int 32, I64ShrU ] [ LocalGet 0 ]
        ]
    }


charToLower : { locals : Int, body : List Instruction }
charToLower =
    caseMapping lowercaseRanges


charToUpper : { locals : Int, body : List Instruction }
charToUpper =
    caseMapping uppercaseRanges


{-| Case expansions are packed in three big-endian BMP units, with zero
padding. All such keys are above the largest ordinary code point.
-}
caseMapping : List Int -> { locals : Int, body : List Instruction }
caseMapping ranges =
    let
        emit : List Int -> List (List Instruction) -> List Instruction
        emit remaining chunks =
            case remaining of
                first :: last :: stride :: delta :: rest ->
                    let
                        matches =
                            [ LocalGet 0, int first, I64GeU ]
                                ++ (if stride == 2 then
                                        [ LocalGet 0, int 1, I64And, int (modBy 2 first), I64Eq, I32And ]

                                    else
                                        []
                                   )

                        branch =
                            [ LocalGet 0, int last, I64LeU
                            , If Type.EmptyBlock
                                (matches
                                    ++ [ If (Type.ResultBlock Type.I64) [ LocalGet 0, int delta, I64Add ] [ LocalGet 0 ], Return ]
                                )
                                []
                            ]
                    in
                    emit rest (branch :: chunks)

                _ ->
                    List.concat (List.reverse ([ LocalGet 0 ] :: chunks))
    in
    { locals = 0, body = emit ranges [] }


{-| Binary search the Unicode boundaries for Final_Sigma. Class zero
breaks a word, one is cased, two is case-ignorable.
-}
caseClass : { locals : Int, body : List Instruction }
caseClass =
    let
        tree : Int -> List Int -> List Instruction
        tree fallback entries =
            let
                middle =
                    (List.length entries // 4) * 2
            in
            case List.drop middle entries of
                point :: category :: rest ->
                    [ LocalGet 0, int point, I64LtU
                    , If (Type.ResultBlock Type.I64)
                        (tree fallback (List.take middle entries))
                        (tree category rest)
                    ]

                _ ->
                    [ int fallback ]
    in
    { locals = 0, body = tree 0 caseBoundaries }


charSortKey : Int -> List Instruction
charSortKey slot =
    let
        relative =
            [ LocalGet slot, int 0x00010000, I64Sub ]
    in
    [ LocalGet slot, int 0x00010000, I64LtU
    , If (Type.ResultBlock Type.I64)
        [ LocalGet slot, int 32, I64Shl ]
        [ LocalGet slot, int 0x0010FFFF, I64GtU
        , If (Type.ResultBlock Type.I64)
            [ LocalGet slot ]
            (relative
                ++ [ int 10, I64ShrU, int 0xD800, I64Add, int 16, I64Shl ]
                ++ relative
                ++ [ int 1023, I64And, int 0xDC00, I64Add, I64Or, int 16, I64Shl ]
            )
        ]
    ]


charWidth : Int -> List Instruction
charWidth slot =
    [ LocalGet slot, int 0x00010000, I64LtU
    , If (Type.ResultBlock Type.I64) [ int 1 ]
        [ LocalGet slot, int 0x0010FFFF, I64GtU, LocalGet slot, int 0xFFFF, I64And, int 0, I64Ne, I32And
        , I64ExtendI32U, int 2, I64Add
        ]
    ]


storeCharUnits : Int -> Int -> Int -> List Instruction
storeCharUnits address char width =
    [ LocalGet width, int 1, I64Eq
    , If Type.EmptyBlock [ LocalGet address, I32WrapI64, LocalGet char, storeField 0 ]
        (charSortKey char
            ++ [ LocalSet char
               , LocalGet address, I32WrapI64, LocalGet char, int 32, I64ShrU, storeField 0
               , LocalGet address, I32WrapI64, LocalGet char, int 16, I64ShrU, int 0xFFFF, I64And, storeField 1
               , LocalGet width, int 3, I64Eq
               , If Type.EmptyBlock [ LocalGet address, I32WrapI64, LocalGet char, int 0xFFFF, I64And, storeField 2 ] []
               ]
        )
    ]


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


{-| Keep both lengths and UTF-16 units as u32 in the Wasm data segment.
The start function widens them in place, backwards so no unread slot is
overwritten. All compiled addresses point at the expanded i64 slots.
-}
expandedByteCount : List Int -> Int
expandedByteCount bytes =
    2 * List.length bytes


expandStaticStrings : Int -> List Instruction
expandStaticStrings packedLength =
    let
        packed =
            { memory = 0, alignment = 2, offset = { high = 0, low = staticStringBase } }
    in
    [ I32Const packedLength, LocalSet 0
    , Block Type.EmptyBlock
        [ Loop Type.EmptyBlock
            [ LocalGet 0, I32Eqz, BrIf 1
            , LocalGet 0, I32Const 4, I32Sub, LocalTee 0, I32Const 1, I32Shl
            , LocalGet 0, I64Load32U packed, I64Store (field staticStringBase)
            , Br 0
            ]
        ]
    ]


staticStringBytes : String -> List Int
staticStringBytes value =
    let
        units =
            utf16Units value

        word : Int -> List Int
        word number =
            List.map (\shift -> Bitwise.and 255 (Bitwise.shiftRightZfBy shift number)) [ 0, 8, 16, 24 ]
    in
    word (List.length units) ++ List.concatMap word units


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


{-| Reuse repeated concatenations of immutable strings within one bootstrap run.
PEG often builds the same error text while backtracking against a literal.
-}
appendStringsCached : Int -> Int -> List Instruction
appendStringsCached allocatorIndex slot =
    let
        right =
            slot + 1

        result =
            slot + 4

        row =
            slot + 5

        key wordSlot multiplier =
            [ LocalGet wordSlot, int 3, I64ShrU, int multiplier, I64Mul ]

        read index wordSlot =
            [ LocalGet row ] ++ loadField index ++ [ LocalGet wordSlot, I64Eq ]

        write index wordSlot =
            [ LocalGet row, I32WrapI64, LocalGet wordSlot, storeField index ]

        miss =
            [ LocalGet slot, LocalGet right ]
                ++ appendStrings allocatorIndex slot
                ++ [ LocalSet result ]
                ++ write 0 slot
                ++ write 1 right
                ++ write 2 result
                ++ [ LocalGet result ]
    in
    [ LocalSet right, LocalSet slot ]
        ++ key slot 31
        ++ key right 131
        ++ [ I64Xor, int (appendCacheEntries - 1), I64And, int 32, I64Mul, int appendCacheBase, I64Add, LocalSet row ]
        ++ read 0 slot
        ++ read 1 right
        ++ [ I32And, If (Type.ResultBlock Type.I64) ([ LocalGet row ] ++ loadField 2) miss ]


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


{-| Return -1, 0, or 1. Scalar witnesses: Int 0, String 1, Char 2, Float 3.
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

        floatOrder =
            [ LocalGet 0, F64ReinterpretI64, LocalGet 1, F64ReinterpretI64, F64Eq
            , If Type.EmptyBlock [ int 0, Return ] []
            , LocalGet 0, F64ReinterpretI64, LocalGet 1, F64ReinterpretI64, F64Lt
            , If (Type.ResultBlock Type.I64) [ int -1 ] [ int 1 ], Return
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

    in
    { locals = 5
    , body =
        [ LocalGet 2, int 0, I64LtS, If Type.EmptyBlock composite []
        , LocalGet 2, int 3, I64Eq, If Type.EmptyBlock floatOrder []
        , Block (Type.ResultBlock Type.I64)
            ([ LocalGet 2, I64Eqz, If Type.EmptyBlock (order 0 1 ++ [ Br 1 ]) []
             , LocalGet 2, int 2, I64Eq
             , If Type.EmptyBlock (charSortKey 0 ++ [ LocalSet a ] ++ charSortKey 1 ++ [ LocalSet b ] ++ order a b ++ [ Br 1 ]) []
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


{-| Zip the input lists up to the shortest length, applying the closure in order.
-}
listMapN : Int -> Int -> Int -> Int -> { locals : Int, body : List Instruction }
listMapN arity nilIndex nilTag consIndex =
    let
        inputs =
            List.range 1 arity

        nil =
            arity + 1

        head =
            arity + 2

        tail =
            arity + 3

        next =
            arity + 4

        stop slot =
            [ LocalGet slot ] ++ loadTag ++ [ int nilTag, I64Eq, BrIf 1 ]

        advance slot =
            [ LocalGet slot ] ++ loadField 1 ++ [ LocalSet slot ]
    in
    { locals = 4
    , body =
        [ Call nilIndex, LocalTee nil, LocalTee head, LocalSet tail
        , Block Type.EmptyBlock
            [ Loop Type.EmptyBlock
                (List.concatMap stop inputs
                    ++ [ LocalGet 0 ]
                    ++ List.concatMap (\slot -> [ LocalGet slot ] ++ loadField 0) inputs
                    ++ [ LocalGet 0 ]
                    ++ loadTag
                    ++ [ I32WrapI64, CallIndirect (arity + 1) 0, LocalGet nil, Call consIndex, LocalSet next
                       , LocalGet tail, LocalGet nil, I64Eq
                       , If Type.EmptyBlock [ LocalGet next, LocalSet head ]
                            [ LocalGet tail, I32WrapI64, LocalGet next, storeField 1 ]
                       , LocalGet next, LocalSet tail
                       ]
                    ++ List.concatMap advance inputs
                    ++ [ Br 0 ]
                )
            ]
        , LocalGet head
        ]
    }


type ListOrdering
    = SortBy Int
    | SortWith Int


{-| Stable bottom-up merge sort. Cache keys once for sortBy; sortWith
compares values directly. Take from the left run on ties.
-}
listSort : Int -> Int -> Int -> ListOrdering -> { locals : Int, body : List Instruction }
listSort allocatorIndex nilTag consIndex ordering =
    let
        callback =
            0

        input =
            1

        witness =
            2

        node =
            3

        size =
            4

        source =
            5

        target =
            6

        width =
            7

        output =
            8

        left =
            9

        right =
            10

        middle =
            11

        end =
            12

        entryBytes =
            case ordering of
                SortBy _ ->
                    16

                SortWith _ ->
                    8

        at buffer offset =
            [ LocalGet buffer, LocalGet offset, I64Add ]

        advance offset =
            [ LocalGet offset, int entryBytes, I64Add, LocalSet offset ]

        isNil slot =
            [ LocalGet slot ] ++ loadTag ++ [ int nilTag, I64Eq ]

        nextNode =
            [ LocalGet node ] ++ loadField 1 ++ [ LocalSet node ]

        until body =
            Block Type.EmptyBlock [ Loop Type.EmptyBlock (body ++ [ Br 0 ]) ]

        measure =
            until (isNil node ++ [ BrIf 1 ] ++ advance size ++ nextNode)

        entry =
            case ordering of
                SortBy _ ->
                    [ I32WrapI64, LocalGet callback, LocalGet node ]
                        ++ loadField 0
                        ++ [ LocalGet callback ]
                        ++ loadTag
                        ++ [ I32WrapI64, CallIndirect 2 0, storeTag ]
                        ++ at source output
                        ++ [ I32WrapI64, LocalGet node ]
                        ++ loadField 0
                        ++ [ storeField 0 ]

                SortWith _ ->
                    [ I32WrapI64, LocalGet node ] ++ loadField 0 ++ [ storeTag ]

        decorate =
            until
                ([ LocalGet output, LocalGet size, I64GeU, BrIf 1 ]
                    ++ at source output
                    ++ entry
                    ++ advance output
                    ++ nextNode
                )

        bound start limit =
            [ LocalGet start, LocalGet width, I64Add, LocalTee limit, LocalGet size, I64GtU
            , If Type.EmptyBlock [ LocalGet size, LocalSet limit ] []
            ]

        precedes =
            let
                pair =
                    at source left ++ loadTag ++ at source right ++ loadTag
            in
            case ordering of
                SortBy compareIndex ->
                    pair ++ [ LocalGet witness, Call compareIndex, int 0, I64LeS ]

                SortWith greaterTag ->
                    [ LocalGet callback ]
                        ++ pair
                        ++ [ LocalGet callback ]
                        ++ loadTag
                        ++ [ I32WrapI64, CallIndirect 3 0 ]
                        ++ loadTag
                        ++ [ int greaterTag, I64Ne ]

        takeLeft =
            [ LocalGet right, LocalGet end, I64GeU
            , If (Type.ResultBlock Type.I32)
                [ I32Const 1 ]
                [ LocalGet left, LocalGet middle, I64LtU
                , If (Type.ResultBlock Type.I32)
                    precedes
                    [ I32Const 0 ]
                ]
            ]

        readEntry offset =
            at source offset ++ [ I32WrapI64 ] ++ advance offset

        mergeRuns =
            until
                ([ LocalGet output, LocalGet size, I64GeU, BrIf 1, LocalGet output, LocalSet left ]
                    ++ bound left middle
                    ++ bound middle end
                    ++ [ LocalGet middle, LocalSet right
                       , until
                            ([ LocalGet output, LocalGet end, I64GeU, BrIf 1 ]
                                ++ at target output
                                ++ [ I32WrapI64 ]
                                ++ takeLeft
                                ++ [ If (Type.ResultBlock Type.I32) (readEntry left) (readEntry right)
                                   , I32Const entryBytes, MemoryCopy 0 0
                                   ]
                                ++ advance output
                            )
                       ]
                )

        mergePasses =
            until
                [ LocalGet width, LocalGet size, I64GeU, BrIf 1, int 0, LocalSet output
                , mergeRuns
                , LocalGet source, LocalGet target, LocalSet source, LocalSet target
                , LocalGet width, int 2, I64Mul, LocalSet width
                ]

        rebuild =
            until
                ([ LocalGet size, I64Eqz, BrIf 1, LocalGet size, int entryBytes, I64Sub, LocalSet size ]
                    ++ at source size
                    ++ (if entryBytes == 8 then loadTag else loadField 0)
                    ++ [ LocalGet node, Call consIndex, LocalSet node ]
                )
    in
    { locals = if entryBytes == 8 then 11 else 10
    , body =
        [ LocalGet input, LocalSet node, measure
        , LocalGet size, int entryBytes, I64LeU, If Type.EmptyBlock [ LocalGet input, Return ] []
        , LocalGet size, int 2, I64Mul, Call allocatorIndex, LocalTee source, LocalGet size, I64Add, LocalSet target
        , LocalGet input, LocalSet node, decorate
        , int entryBytes, LocalSet width, mergePasses, rebuild, LocalGet node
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


{-| Test a prefix on a suffix without allocating a copy of the input.
-}
stringStartsWithAt : { locals : Int, body : List Instruction }
stringStartsWithAt =
    let
        length =
            3

        width =
            4

        cursor =
            5

        unit indices =
            indices ++ [ int 8, I64Mul, I64Add ] ++ loadTag
    in
    { locals = 3
    , body =
        [ LocalGet 2 ]
            ++ loadTag
            ++ [ LocalSet length
               , LocalGet 1, int 0, I64LtS, If Type.EmptyBlock [ int 0, LocalSet 1 ] []
               , LocalGet 1, LocalGet length, I64GtU, If Type.EmptyBlock [ LocalGet length, LocalSet 1 ] []
               , LocalGet 0
               ]
            ++ loadTag
            ++ [ LocalTee width, LocalGet length, LocalGet 1, I64Sub, I64GtU
               , If Type.EmptyBlock [ int 0, Return ] []
               , int 1, LocalSet cursor
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, LocalGet width, I64GtU, BrIf 1 ]
                            ++ unit [ LocalGet 0, LocalGet cursor ]
                            ++ unit [ LocalGet 2, LocalGet 1, LocalGet cursor, I64Add ]
                            ++ [ I64Ne, If Type.EmptyBlock [ int 0, Return ] []
                               , LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0
                               ]
                        )
                    ]
               , int 1
               ]
    }


stringStartsWith : Bool -> { locals : Int, body : List Instruction }
stringStartsWith suffix =
    let
        width =
            2

        cursor =
            3

        offset =
            4

        unit slot =
            [ LocalGet slot, LocalGet cursor ]
                ++ (if suffix && slot == 1 then
                        [ LocalGet offset, I64Add ]

                    else
                        []
                   )
                ++ [ int 8, I64Mul, I64Add ] ++ loadTag
    in
    { locals = 3
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee width, LocalGet 1 ]
            ++ loadTag
            ++ [ I64GtU, If Type.EmptyBlock [ int 0, Return ] [] ]
            ++ (if suffix then
                    [ LocalGet 1 ] ++ loadTag ++ [ LocalGet width, I64Sub, LocalSet offset ]

                else
                    []
               )
            ++ [ int 1, LocalSet cursor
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


utf16Unit : Int -> List Instruction -> List Instruction
utf16Unit text index =
    [ LocalGet text ] ++ index ++ [ int 1, I64Add, int 8, I64Mul, I64Add ] ++ loadTag


{-| Read a Char at a known valid UTF-16 offset. Unlike the stock JS kernels,
only consume two units for an actual surrogate pair, as in MicroElm's toList.
-}
utf16CharAt : { locals : Int, body : List Instruction }
utf16CharAt =
    let
        leading =
            3

        trailing =
            4
    in
    { locals = 2
    , body =
        utf16Unit 0 [ LocalGet 1 ]
            ++ [ LocalTee leading, int 0xD800, I64Sub, int 0x03FF, I64LeU
               , LocalGet 1, int 1, I64Add, LocalTee 1, LocalGet 2, I64LtU, I32And
               , If Type.EmptyBlock
                    (utf16Unit 0 [ LocalGet 1 ]
                        ++ [ LocalTee trailing, int 0xDC00, I64Sub, int 0x03FF, I64LeU
                           , If Type.EmptyBlock
                                [ LocalGet leading, int 0xD800, I64Sub, int 10, I64Shl
                                , LocalGet trailing, int 0xDC00, I64Sub, I64Add, int 0x00010000, I64Add, Return
                                ]
                                []
                           ]
                    )
                    []
               , LocalGet leading
               ]
    }


{-| Read an optional ASCII sign and at least one decimal digit directly
from the UTF-16 buffer. Accumulate in the same i64 lane as Elm arithmetic.
-}
stringToInt : Int -> Int -> { locals : Int, body : List Instruction }
stringToInt nothingIndex justIndex =
    let
        length =
            1

        cursor =
            2

        sign =
            3

        digit =
            4

        total =
            5

        reject =
            If Type.EmptyBlock [ Call nothingIndex, Return ] []
    in
    { locals = 5
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee length, I64Eqz, reject ]
            ++ utf16Unit 0 [ int 0 ]
            ++ [ LocalTee sign, int 45, I64Eq, LocalGet sign, int 43, I64Eq, I32Or
               , I64ExtendI32U, LocalTee cursor, LocalGet length, I64Eq, reject
               , Loop Type.EmptyBlock
                    (utf16Unit 0 [ LocalGet cursor ]
                        ++ [ int 48, I64Sub, LocalTee digit, int 9, I64GtU, reject
                           , LocalGet total, int 10, I64Mul, LocalGet digit, I64Add, LocalSet total
                           , LocalGet cursor, int 1, I64Add, LocalTee cursor, LocalGet length, I64LtU, BrIf 0
                           ]
                    )
               , int 0, LocalGet total, I64Sub, LocalGet total, LocalGet sign, int 45, I64Eq, Select
               , Call justIndex
               ]
    }


stringUncons : Int -> Int -> Int -> Int -> Int -> { locals : Int, body : List Instruction }
stringUncons charAt sliceIndex nothingIndex justIndex pairIndex =
    let
        width =
            1

        head =
            2
    in
    { locals = 2
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee width, I64Eqz, If Type.EmptyBlock [ Call nothingIndex, Return ] []
               , LocalGet 0, int 0, LocalGet width, Call charAt, LocalTee head
               ]
            ++ charWidth head
            ++ [ LocalGet width, LocalGet 0, Call sliceIndex, Call pairIndex, Call justIndex ]
    }


type StringOperation
    = FoldLeft
    | FoldRight
    | Reverse
    | MapChars
    | FilterChars
    | AnyChar
    | AllChars
    | Uppercase Int
    | Lowercase Int Int


{-| Walk the original UTF-16 buffer without building a list. A backwards
step only joins a low surrogate to an immediately preceding high surrogate.
Advance before invoking a callback: a mapped Char can have a different width.
-}
stringWalk : Int -> Int -> StringOperation -> { locals : Int, body : List Instruction }
stringWalk allocatorIndex charAt operation =
    let
        text =
            case operation of
                Uppercase _ ->
                    0

                Lowercase _ _ ->
                    0

                Reverse ->
                    0

                FoldLeft ->
                    2

                FoldRight ->
                    2

                _ ->
                    1

        length =
            text + 1

        cursor =
            text + 2

        char =
            text + 3

        output =
            text + 4

        destination =
            text + 5

        width =
            text + 6

        backwards =
            operation == FoldRight || operation == Reverse

        step =
            if backwards then
                [ LocalGet cursor, I64Eqz, BrIf 1
                , LocalGet cursor, int 1, I64Sub, LocalSet cursor
                ]
                    ++ utf16Unit text [ LocalGet cursor ]
                    ++ [ LocalTee char, int 0xDC00, I64Sub, int 0x03FF, I64LeU
                       , LocalGet cursor, int 0, I64GtU, I32And
                       , If Type.EmptyBlock
                            (utf16Unit text [ LocalGet cursor, int 1, I64Sub ]
                                ++ [ int 0xD800, I64Sub, int 0x03FF, I64LeU
                                   , If Type.EmptyBlock
                                        [ LocalGet text, LocalGet cursor, int 1, I64Sub, LocalTee cursor, LocalGet length, Call charAt, LocalSet char ]
                                        []
                                   ]
                            )
                            []
                       ]

            else
                [ LocalGet cursor, LocalGet length, I64GeU, BrIf 1
                , LocalGet text, LocalGet cursor, LocalGet length, Call charAt, LocalSet char
                , LocalGet cursor
                ]
                    ++ charWidth char
                    ++ [ I64Add, LocalSet cursor ]

        walk visit =
            [ Block Type.EmptyBlock [ Loop Type.EmptyBlock (step ++ visit ++ [ Br 0 ]) ] ]

        invoke arguments =
            [ LocalGet 0, LocalGet char ] ++ arguments ++ [ LocalGet 0 ] ++ loadTag
                ++ [ I32WrapI64, CallIndirect (2 + List.length arguments) 0 ]

        write =
            charWidth char
                ++ [ LocalSet width ]
                ++ storeCharUnits destination char width
                ++ [ LocalGet destination, LocalGet width, int 8, I64Mul, I64Add, LocalSet destination ]

        -- Allocate once, then publish the exact number of units written.
        build capacity visit =
            [ LocalGet length, int capacity, I64Mul, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
            , LocalTee output, LocalSet destination
            ]
                ++ walk visit
                ++ [ LocalGet output, I32WrapI64, LocalGet destination, LocalGet output, I64Sub, int 3, I64ShrU, storeTag, LocalGet output ]

        -- A capital sigma after a cased character is provisionally final.
        -- A later cased character can correct it in the unpublished output,
        -- even across case-ignorable characters. No lookahead or rescanning.
        lowercase convert classify =
            let
                previous =
                    text + 7

                pending =
                    text + 8

                category =
                    text + 9

                update =
                    [ LocalGet pending, I64Eqz, I32Eqz, LocalGet category, I32WrapI64, I32And
                    , If Type.EmptyBlock [ LocalGet pending, I32WrapI64, int 0x03C3, storeTag ] []
                    , int 0, LocalSet pending
                    , LocalGet char, int 0x03A3, I64Eq, LocalGet previous, I32WrapI64, I32And
                    , If Type.EmptyBlock
                        [ LocalGet destination, int 8, I64Add, LocalSet pending
                        , int 0x03C2, LocalSet char
                        ]
                        []
                    , LocalGet category, LocalSet previous
                    ]
            in
            build 2
                ([ LocalGet char, Call classify, LocalTee category, int 2, I64Ne
                 , If Type.EmptyBlock update []
                 , LocalGet char, Call convert, LocalSet char
                 ]
                    ++ write
                )

        body =
            case operation of
                Uppercase convert ->
                    build 3 ([ LocalGet char, Call convert, LocalSet char ] ++ write)

                Lowercase convert classify ->
                    lowercase convert classify

                Reverse ->
                    build 1 write

                MapChars ->
                    build 3 (invoke [] ++ [ LocalSet char ] ++ write)

                FilterChars ->
                    build 1 (invoke [] ++ [ I32WrapI64, If Type.EmptyBlock write [] ])

                AnyChar ->
                    walk (invoke [] ++ [ I32WrapI64, If Type.EmptyBlock [ int 1, Return ] [] ]) ++ [ int 0 ]

                AllChars ->
                    walk (invoke [] ++ [ I64Eqz, If Type.EmptyBlock [ int 0, Return ] [] ]) ++ [ int 1 ]

                _ ->
                    walk (invoke [ LocalGet 1 ] ++ [ LocalSet 1 ]) ++ [ LocalGet 1 ]
    in
    { locals =
        case operation of
            Lowercase _ _ ->
                9

            _ ->
                6
    , body =
        [ LocalGet text ] ++ loadTag ++ [ LocalSet length ]
            ++ (if backwards then
                    [ LocalGet length, LocalSet cursor ]

                else
                    []
               )
            ++ body
    }


{-| ECMAScript's WhiteSpace and LineTerminator code points, all in the BMP.
-}
stringWhitespace : { locals : Int, body : List Instruction }
stringWhitespace =
    let
        equal unit =
            [ LocalGet 0, int unit, I64Eq, I32Or ]

        range first last =
            [ LocalGet 0, int first, I64Sub, int (last - first), I64LeU, I32Or ]
    in
    { locals = 0
    , body =
        [ LocalGet 0, int 0x0009, I64Sub, int 4, I64LeU ]
            ++ equal 0x0020
            ++ equal 0x00A0
            ++ equal 0x1680
            ++ range 0x2000 0x200A
            ++ range 0x2028 0x2029
            ++ equal 0x202F
            ++ equal 0x205F
            ++ equal 0x3000
            ++ equal 0xFEFF
            ++ [ I64ExtendI32U ]
    }


stringTrim : Bool -> Bool -> Int -> Int -> { locals : Int, body : List Instruction }
stringTrim left right sliceIndex whitespaceIndex =
    let
        end =
            1

        start =
            2

        skip slot move index =
            [ Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet start, LocalGet end, I64GeU, BrIf 1 ]
                        ++ utf16Unit 0 index
                        ++ [ Call whitespaceIndex, I64Eqz, BrIf 1
                           , LocalGet slot, int 1, move, LocalSet slot, Br 0
                           ]
                    )
                ]
            ]
    in
    { locals = 2
    , body =
        [ LocalGet 0 ] ++ loadTag ++ [ LocalSet end ]
            ++ (if left then
                    skip start I64Add [ LocalGet start ]

                else
                    []
               )
            ++ (if right then
                    skip end I64Sub [ LocalGet end, int 1, I64Sub ]

                else
                    []
               )
            ++ [ LocalGet start, I64Eqz, LocalGet end, LocalGet 0 ]
            ++ loadTag
            ++ [ I64Eq, I32And
               , If (Type.ResultBlock Type.I64)
                    [ LocalGet 0 ]
                    [ LocalGet start, LocalGet end, LocalGet 0, Call sliceIndex ]
               ]
    }


{-| Scan backward so we can prepend each line, including empty lines. An LF
separates lines on its own unless it consumes the immediately preceding CR.
-}
stringLines : Int -> Int -> Int -> { locals : Int, body : List Instruction }
stringLines sliceIndex nilIndex consIndex =
    let
        cursor =
            1

        end =
            2

        lines =
            3

        unit =
            4

        retreat =
            [ LocalGet cursor, int 1, I64Sub, LocalSet cursor ]

        prepend start =
            start ++ [ LocalGet end, LocalGet 0, Call sliceIndex, LocalGet lines, Call consIndex ]

        consumeCR =
            [ LocalGet unit, int 10, I64Eq, LocalGet cursor, I64Eqz, I32Eqz, I32And
            , If Type.EmptyBlock
                (utf16Unit 0 [ LocalGet cursor, int 1, I64Sub ]
                    ++ [ int 13, I64Eq, If Type.EmptyBlock retreat [] ]
                )
                []
            ]
    in
    { locals = 4
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee cursor, LocalSet end, Call nilIndex, LocalSet lines
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        ([ LocalGet cursor, I64Eqz, BrIf 1 ]
                            ++ retreat
                            ++ utf16Unit 0 [ LocalGet cursor ]
                            ++ [ LocalTee unit, int 10, I64Eq, LocalGet unit, int 13, I64Eq, I32Or
                               , If Type.EmptyBlock
                                    (prepend [ LocalGet cursor, int 1, I64Add ]
                                        ++ [ LocalSet lines ]
                                        ++ consumeCR
                                        ++ [ LocalGet cursor, LocalSet end ]
                                    )
                                    []
                               , Br 0
                               ]
                        )
                    ]
               ]
            ++ prepend [ int 0 ]
    }


{-| Match `str.trim().split(/\s+/g)`: whitespace-only text yields one empty word.
-}
stringWords : Int -> Int -> Int -> Int -> { locals : Int, body : List Instruction }
stringWords sliceIndex whitespaceIndex nilIndex consIndex =
    let
        cursor =
            1

        end =
            2

        nil =
            3

        words =
            4

        scanBack whitespaceRun =
            let
                stop =
                    if whitespaceRun then
                        I64Eqz

                    else
                        I32WrapI64
            in
            Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet cursor, I64Eqz, BrIf 1 ]
                        ++ utf16Unit 0 [ LocalGet cursor, int 1, I64Sub ]
                        ++ [ Call whitespaceIndex, stop, BrIf 1
                           , LocalGet cursor, int 1, I64Sub, LocalSet cursor, Br 0
                           ]
                    )
                ]
    in
    { locals = 4
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalSet cursor, Call nilIndex, LocalTee nil, LocalSet words
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        [ scanBack True, LocalGet cursor, I64Eqz, BrIf 1
                        , LocalGet cursor, LocalSet end, scanBack False
                        , LocalGet cursor, LocalGet end, LocalGet 0, Call sliceIndex
                        , LocalGet words, Call consIndex, LocalSet words, Br 0
                        ]
                    ]
               , LocalGet words, LocalGet nil, I64Eq
               , If (Type.ResultBlock Type.I64)
                    [ int 0, int 0, LocalGet 0, Call sliceIndex, LocalGet nil, Call consIndex ]
                    [ LocalGet words ]
               ]
    }


{-| Leave the number of matching UTF-16 units in `offset` for the candidate at `start`.
-}
matchStringUnits : Int -> Int -> Int -> Instruction
matchStringUnits width start offset =
    Block Type.EmptyBlock
        [ int 0, LocalSet offset
        , Loop Type.EmptyBlock
            ([ LocalGet offset, LocalGet width, I64Eq, BrIf 1 ]
                ++ utf16Unit 0 [ LocalGet offset ]
                ++ utf16Unit 1 [ LocalGet start, LocalGet offset, I64Add ]
                ++ [ I64Ne, BrIf 1, LocalGet offset, int 1, I64Add, LocalSet offset, Br 0 ]
            )
        ]


stringContains : { locals : Int, body : List Instruction }
stringContains =
    let
        width =
            2

        limit =
            3

        start =
            4

        offset =
            5
    in
    { locals = 4
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalSet width, LocalGet 1 ]
            ++ loadTag
            ++ [ LocalGet width, I64Sub, LocalSet limit
               , Block Type.EmptyBlock
                    [ Loop Type.EmptyBlock
                        [ LocalGet start, LocalGet limit, I64GtS, BrIf 1
                        , matchStringUnits width start offset
                        , LocalGet offset, LocalGet width, I64Eq, If Type.EmptyBlock [ int 1, Return ] []
                        , LocalGet start, int 1, I64Add, LocalSet start, Br 0
                        ]
                    ]
               , int 0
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
                        [ LocalGet start, LocalGet limit, I64GtS, BrIf 1
                        , matchStringUnits width start offset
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


{-| Count UTF-16 units first so the entire list becomes one string allocation.
-}
stringFromList : Int -> Int -> { locals : Int, body : List Instruction }
stringFromList allocatorIndex nilTag =
    let
        node =
            1

        length =
            2

        char =
            3

        width =
            4

        output =
            5

        destination =
            6

        walk visit =
            [ LocalGet 0, LocalSet node
            , Block Type.EmptyBlock
                [ Loop Type.EmptyBlock
                    ([ LocalGet node ]
                        ++ loadTag
                        ++ [ int nilTag, I64Eq, BrIf 1, LocalGet node ]
                        ++ loadField 0
                        ++ [ LocalSet char ]
                        ++ charWidth char
                        ++ [ LocalSet width ]
                        ++ visit
                        ++ [ LocalGet node ]
                        ++ loadField 1
                        ++ [ LocalSet node, Br 0 ]
                    )
                ]
            ]
    in
    { locals = 6
    , body =
        walk [ LocalGet length, LocalGet width, I64Add, LocalSet length ]
            ++ [ LocalGet length, int (arenaPages * 65536 // 8 - 1), I64GtU, If Type.EmptyBlock [ Unreachable ] []
               , LocalGet length, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, LocalTee destination, I32WrapI64, LocalGet length, storeTag
               ]
            ++ walk
                (storeCharUnits destination char width
                    ++ [ LocalGet destination, LocalGet width, int 8, I64Mul, I64Add, LocalSet destination ]
                )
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
    in
    { locals = 3
    , body =
        charWidth 0
            ++ [ LocalSet width, LocalGet 1 ]
            ++ loadTag
            ++ [ LocalTee tail, LocalGet width, I64Add, int 1, I64Add, int 8, I64Mul, Call allocatorIndex
               , LocalTee output, I32WrapI64, LocalGet width, LocalGet tail, I64Add, storeTag
               ]
            ++ storeCharUnits output 0 width
            ++ [ LocalGet output, LocalGet width, int 1, I64Add, int 8, I64Mul, I64Add, I32WrapI64
               , LocalGet 1, int 8, I64Add, I32WrapI64
               , LocalGet tail, int 8, I64Mul, I32WrapI64, MemoryCopy 0 0
               , LocalGet output
               ]
    }


{-| Exponentiation by squaring. The caller puts the unsigned exponent in
slot 1, the base in slot 0 and the multiplicative identity in slot 2.
-}
powerLoop : (Int -> List Instruction) -> List Instruction
powerLoop multiply =
    [ Block Type.EmptyBlock
        [ Loop Type.EmptyBlock
            ([ LocalGet 1, I64Eqz, BrIf 1
             , LocalGet 1, int 1, I64And, I32WrapI64, If Type.EmptyBlock (multiply 2) []
             ]
                ++ multiply 0
                ++ [ LocalGet 1, int 1, I64ShrU, LocalSet 1, Br 0 ]
            )
        ]
    , LocalGet 2
    ]


intPower : { locals : Int, body : List Instruction }
intPower =
    { locals = 1
    , body =
        -- Negative powers outside +/-1 have no integral result. As with
        -- integer division, truncate fractions and return zero on division by zero.
        [ LocalGet 1, int 0, I64LtS
        , If Type.EmptyBlock
            [ LocalGet 0, int 1, I64Add, int 2, I64GtU, If Type.EmptyBlock [ int 0, Return ] [] ]
            []
        , int 1, LocalSet 2
        ]
            ++ powerLoop (\i -> [ LocalGet i, LocalGet 0, I64Mul, LocalSet i ])
    }


{-| Use squaring for exactly representable integral powers below 2^53. Otherwise evaluate exp(y * ln x)
with the existing log helper. All parameters and results use i64 lanes.
-}
floatPower : Int -> { locals : Int, body : List Instruction }
floatPower logKey =
    let
        f64 hi lo =
            F64Const { high = hi, low = lo }

        one =
            f64 0x3FF00000 0

        zero =
            f64 0 0

        infinity =
            f64 0x7FF00000 0

        get i =
            [ LocalGet i, F64ReinterpretI64 ]

        set i =
            [ I64ReinterpretF64, LocalSet i ]

        finish =
            [ I64ReinterpretF64, Return ]

        early value =
            If Type.EmptyBlock (value ++ finish) []

        integral =
            get 1
                ++ [ zero, F64Lt, If Type.EmptyBlock ([ one ] ++ get 0 ++ [ F64Div ] ++ set 0) [] ]
                ++ get 1
                ++ [ F64Abs, I64TruncF64S, LocalSet 1, one ]
                ++ set 2
                ++ powerLoop (\i -> get i ++ get 0 ++ [ F64Mul ] ++ set i)
                ++ [ Return ]

        -- Reduce t = y * ln x to r = t - k * ln 2, |r| <= ln 2 / 2.
        -- Split ln 2 to retain low bits during cancellation. Round k to nearest.
        exponential =
            [ LocalGet 0, Call logKey, F64ReinterpretI64 ]
                ++ get 1
                ++ [ F64Mul ]
                ++ set 2
                ++ get 2
                ++ [ f64 0x40880000 0, F64Gt, early [ infinity ] ]
                ++ get 2
                ++ [ f64 0xC0880000 0, F64Lt, early [ zero ] ]
                ++ get 2
                ++ get 2
                ++ [ F64Ne, early (get 2) ]
                ++ get 2
                ++ [ f64 0x3FF71547 0x652B82FE, F64Mul, F64Nearest, I64TruncF64S, LocalSet 3 ]
                ++ get 2
                ++ [ LocalGet 3, F64ConvertI64S, f64 0x3FE62E42 0, F64Mul, F64Sub
                   , LocalGet 3, F64ConvertI64S, f64 0x3E9FDF47 0x3DE6AF28, F64Mul, F64Sub
                   ]
                ++ set 2
                ++ [ one ]
                ++ List.concatMap (\n -> get 2 ++ [ F64Mul, int n, F64ConvertI64S, F64Div, one, F64Add ]) (List.reverse (List.range 1 14))
                -- Scale in two normal factors, even for subnormal results.
                ++ [ LocalGet 3, int 1, I64ShrS, LocalTee 4, int 1023, I64Add, int 52, I64Shl, F64ReinterpretI64, F64Mul
                   , LocalGet 3, LocalGet 4, I64Sub, int 1023, I64Add, int 52, I64Shl, F64ReinterpretI64, F64Mul
                   , I64ReinterpretF64
                   ]
    in
    { locals = 3
    , body =
        get 1
            ++ [ zero, F64Eq, early [ one ] ]
            ++ get 1 ++ get 1 ++ [ F64Ne, early (get 1) ]
            ++ get 1 ++ get 1 ++ [ F64Trunc, F64Eq ]
            ++ get 1 ++ [ F64Abs, f64 0x43400000 0, F64Lt, I32And, If Type.EmptyBlock integral [] ]
            -- Non-integral powers of negative finite bases are NaN. Infinite
            -- exponents and even integers beyond 2^53 use the magnitude.
            ++ get 1 ++ [ F64Abs, f64 0x43400000 0, F64Ge ]
            ++ get 0 ++ [ F64Abs, infinity, F64Eq, I32Or ]
            ++ get 0 ++ [ zero, F64Eq, I32Or, If Type.EmptyBlock (get 0 ++ [ F64Abs ] ++ set 0) [] ]
            ++ get 1 ++ [ f64 0x3FE00000 0, F64Eq, early (get 0 ++ [ F64Sqrt ]) ]
            ++ exponential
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


bootstrapArenaPages : Int
bootstrapArenaPages =
    61440


allocator : Int -> Int -> Core.Function
allocator maximumPages index =
    { typeIndex = index
    , locals = [ Type.I32, Type.I64, Type.I32 ]
    , body =
        [ LocalGet 0, int (maximumPages * 65536), I64GtU
        , If Type.EmptyBlock [ Unreachable ] []
        , GlobalGet 0
        , LocalTee 1
        , I64ExtendI32U
        , LocalGet 0
        , I64Add
        , LocalTee 2
        , int (maximumPages * 65536)
        , I64GtU
        , If Type.EmptyBlock [ Unreachable ] []
        , LocalGet 2
        , int 65535
        , I64Add
        , int 16
        , I64ShrU
        , I32WrapI64
        ]
            ++ (if maximumPages > arenaPages then
                    -- Grow the bootstrap arena in 2 MiB batches instead of one page at a time.
                    [ I32Const 31, I32Add, I32Const -32, I32And ]

                else
                    []
               )
            ++ [ LocalTee 3
        , MemorySize 0
        , I32GtU
        , If Type.EmptyBlock
            [ LocalGet 3, MemorySize 0, I32Sub, MemoryGrow 0, I32Const -1, I32Eq, If Type.EmptyBlock [ Unreachable ] [] ]
            []
        , LocalGet 2
        , I32WrapI64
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


{-| Open record offsets fit in the tag for narrow layouts. Negative tags mark
a wide layout with a trailing field-ID table. Closed reads use static offsets.
-}
openRecordAddress : { locals : Int, body : List Instruction }
openRecordAddress =
    let
        width =
            2

        keys =
            3

        cursor =
            4

        read slot =
            [ LocalGet slot, LocalGet cursor, int 8, I64Mul, I64Add ] ++ loadField 0

        address =
            [ LocalGet 0, LocalGet cursor, int 8, I64Mul, I64Add, Return ]

        packed =
            [ LocalGet width, LocalGet 1, int 1, I64Sub, int 8, I64Mul, I64ShrU, int 255, I64And
            , LocalTee cursor, I64Eqz, If Type.EmptyBlock [ Unreachable ] []
            , LocalGet cursor, int 1, I64Sub, LocalSet cursor
            ]
                ++ address
    in
    { locals = 3
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee width, int 0, I64GeS, If Type.EmptyBlock packed []
               , int 0, LocalGet width, I64Sub, LocalTee width, int 8, I64Mul, LocalGet 0, I64Add, LocalSet keys
               , Loop Type.EmptyBlock
                    ([ LocalGet cursor, LocalGet width, I64GeU, If Type.EmptyBlock [ Unreachable ] [] ]
                        ++ read keys
                        ++ [ LocalGet 1, I64Eq, If Type.EmptyBlock address []
                           , LocalGet cursor, int 1, I64Add, LocalSet cursor, Br 0
                           ]
                    )
               , Unreachable
               ]
    }


-- Copy the entire layout, including fields unknown to the updating function.
-- Packed tags store width above the six offset bytes; wide tags use -width.
copyRecord : Int -> { locals : Int, body : List Instruction }
copyRecord allocatorIndex =
    { locals = 2
    , body =
        [ LocalGet 0 ]
            ++ loadTag
            ++ [ LocalTee 1, int 0, I64LtS
               , If (Type.ResultBlock Type.I64)
                    [ int 0, LocalGet 1, I64Sub, int 2, I64Mul ]
                    [ LocalGet 1, int 48, I64ShrU ]
               , int 1, I64Add, int 8, I64Mul, LocalTee 1
               , Call allocatorIndex, LocalTee 2, I32WrapI64
               , LocalGet 0, I32WrapI64, LocalGet 1, I32WrapI64, MemoryCopy 0 0
               , LocalGet 2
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


-- Generated by tools/generate-char-lowercase.mjs (Unicode 16.0).
-- Mapping rows: first, last, stride, delta. Property rows: start, class.
lowercaseRanges : List Int
lowercaseRanges =
    String.words
        """
65 90 1 32 192 214 1 32 216 222 1 32 256 302 2 1 304 304 1 451022356176 306 310 2 1
313 327 2 1 330 374 2 1 376 376 1 -121 377 381 2 1 385 385 1 210 386 388 2 1
390 390 1 206 391 391 1 1 393 394 1 205 395 395 1 1 398 398 1 79 399 399 1 202
400 400 1 203 401 401 1 1 403 403 1 205 404 404 1 207 406 406 1 211 407 407 1 209
408 408 1 1 412 412 1 211 413 413 1 213 415 415 1 214 416 420 2 1 422 422 1 218
423 423 1 1 425 425 1 218 428 428 1 1 430 430 1 218 431 431 1 1 433 434 1 217
435 437 2 1 439 439 1 219 440 440 1 1 444 444 1 1 452 452 1 2 453 453 1 1
455 455 1 2 456 456 1 1 458 458 1 2 459 475 2 1 478 494 2 1 497 497 1 2
498 500 2 1 502 502 1 -97 503 503 1 -56 504 542 2 1 544 544 1 -130 546 562 2 1
570 570 1 10795 571 571 1 1 573 573 1 -163 574 574 1 10792 577 577 1 1 579 579 1 -195
580 580 1 69 581 581 1 71 582 590 2 1 880 882 2 1 886 886 1 1 895 895 1 116
902 902 1 38 904 906 1 37 908 908 1 64 910 911 1 63 913 929 1 32 931 939 1 32
975 975 1 8 984 1006 2 1 1012 1012 1 -60 1015 1015 1 1 1017 1017 1 -7 1018 1018 1 1
1021 1023 1 -130 1024 1039 1 80 1040 1071 1 32 1120 1152 2 1 1162 1214 2 1 1216 1216 1 15
1217 1229 2 1 1232 1326 2 1 1329 1366 1 48 4256 4293 1 7264 4295 4295 1 7264 4301 4301 1 7264
5024 5103 1 38864 5104 5109 1 8 7305 7305 1 1 7312 7354 1 -3008 7357 7359 1 -3008 7680 7828 2 1
7838 7838 1 -7615 7840 7934 2 1 7944 7951 1 -8 7960 7965 1 -8 7976 7983 1 -8 7992 7999 1 -8
8008 8013 1 -8 8025 8031 2 -8 8040 8047 1 -8 8072 8079 1 -8 8088 8095 1 -8 8104 8111 1 -8
8120 8121 1 -8 8122 8123 1 -74 8124 8124 1 -9 8136 8139 1 -86 8140 8140 1 -9 8152 8153 1 -8
8154 8155 1 -100 8168 8169 1 -8 8170 8171 1 -112 8172 8172 1 -7 8184 8185 1 -128 8186 8187 1 -126
8188 8188 1 -9 8486 8486 1 -7517 8490 8490 1 -8383 8491 8491 1 -8262 8498 8498 1 28 8544 8559 1 16
8579 8579 1 1 9398 9423 1 26 11264 11311 1 48 11360 11360 1 1 11362 11362 1 -10743 11363 11363 1 -3814
11364 11364 1 -10727 11367 11371 2 1 11373 11373 1 -10780 11374 11374 1 -10749 11375 11375 1 -10783 11376 11376 1 -10782
11378 11378 1 1 11381 11381 1 1 11390 11391 1 -10815 11392 11490 2 1 11499 11501 2 1 11506 11506 1 1
42560 42604 2 1 42624 42650 2 1 42786 42798 2 1 42802 42862 2 1 42873 42875 2 1 42877 42877 1 -35332
42878 42886 2 1 42891 42891 1 1 42893 42893 1 -42280 42896 42898 2 1 42902 42920 2 1 42922 42922 1 -42308
42923 42923 1 -42319 42924 42924 1 -42315 42925 42925 1 -42305 42926 42926 1 -42308 42928 42928 1 -42258 42929 42929 1 -42282
42930 42930 1 -42261 42931 42931 1 928 42932 42946 2 1 42948 42948 1 -48 42949 42949 1 -42307 42950 42950 1 -35384
42951 42953 2 1 42955 42955 1 -42343 42956 42956 1 1 42960 42960 1 1 42966 42970 2 1 42972 42972 1 -42561
42997 42997 1 1 65313 65338 1 32 66560 66599 1 40 66736 66771 1 40 66928 66938 1 39 66940 66954 1 39
66956 66962 1 39 66964 66965 1 39 68736 68786 1 64 68944 68965 1 32 71840 71871 1 32 93760 93791 1 32
125184 125217 1 34 279218880512 279218880512 1 137438953472 300652298240 300652298240 1 137441050624 300652298313 300652298313 1 137441050656 300652298316 300652298316 1 137441050656 300652494848 300652494848 1 137441050624
300652691456 300652691456 1 137441050624 309291188224 309291188224 1 137438953472 313583403008 313583403008 1 137438953472 317878697984 317878697984 1 137438953472 356487725056 356487725056 1 137441050624 356487790592 356487790592 1 137441050624
360828108800 360828108800 1 137438953472 373713141760 373713141760 1 137438953472 382303076352 382303076352 1 137438953472 3006482219008 3006482219008 1 2097152 3874120859648 3874120859648 1 163210854400 3887005761536 3887005761536 1 158915887104
3912775565312 3912775565312 1 270585036800 3921359798272 3921359798272 1 137438953472 3921359799193 3921359799193 1 137438953504 3921365499904 3921365499904 1 137441050624 3947129602048 3947129602048 1 137438953472 3947129602969 3947129602969 1 137438953504
3947135303680 3947135303680 1 137441050624 3955715736320 3955715736321 1 137438953472 3955715736386 3955715736386 1 137438953472 3955719536640 3955719536640 1 137438953472 3990076194816 3990076194816 1 137438953472 4007255343872 4007255343873 1 137438953472
4007255343938 4007255343938 1 137438953472 4007256064000 4007256064000 1 137438953472 4007256064768 4007256064769 1 137438953472 4007256064834 4007256064834 1 137438953472 4007259144192 4007259144192 1 137438953472 4024439013376 4024439013376 1 137438953472
4024439014297 4024439014297 1 137438953504 4024444715008 4024444715008 1 137441050624 5725280665600 5725280665600 1 206161575936 5789703274496 5789703274496 1 206161575936 5789703667712 5789703667712 1 206161575936 5789703798784 5789703798784 1 206161575936
5789704388608 5789704388608 1 206161575936 5832654061568 5832654061568 1 206161575936 34119280558080 34119280558080 1 -34357641216 34123575525376 34123575525376 1 -34357641216 34127870492672 34127870492672 1 -34357641216 34132165459968 34132165459968 1 -34357641216
34136460427264 34136460427264 1 -34357641216 34140755394560 34140755394560 1 -34357641216 34145050361856 34145050361856 1 -34357641216 34149345329152 34149345329152 1 -34357641216 34256719511552 34256719511552 1 -34357641216 34261014478848 34261014478848 1 -34357641216
34265309446144 34265309446144 1 -34357641216 34269604413440 34269604413440 1 -34357641216 34273899380736 34273899380736 1 -34357641216 34278194348032 34278194348032 1 -34357641216 34282489315328 34282489315328 1 -34357641216 34286784282624 34286784282624 1 -34357641216
34531597418496 34531597418496 1 -34357641216 34535892385792 34535892385792 1 -34357641216 34540187353088 34540187353088 1 -34357641216 34544482320384 34544482320384 1 -34357641216 34548777287680 34548777287680 1 -34357641216 34553072254976 34553072254976 1 -34357641216
34557367222272 34557367222272 1 -34357641216 34561662189568 34561662189568 1 -34357641216 34883784736768 34883784736768 1 -317825482752 34952504213504 34952504213504 1 -369365090304 35158662643712 35158662643712 1 -541163782144
"""
        |> List.filterMap String.toInt


uppercaseRanges : List Int
uppercaseRanges =
    String.words
        """
97 122 1 -32 181 181 1 743 223 223 1 356487724833 224 246 1 -32 248 254 1 -32 255 255 1 121
257 303 2 -1 305 305 1 -232 307 311 2 -1 314 328 2 -1 329 329 1 3006482218679 331 375 2 -1
378 382 2 -1 383 383 1 -300 384 384 1 195 387 389 2 -1 392 392 1 -1 396 396 1 -1
402 402 1 -1 405 405 1 97 409 409 1 -1 410 410 1 163 411 411 1 42561 414 414 1 130
417 421 2 -1 424 424 1 -1 429 429 1 -1 432 432 1 -1 436 438 2 -1 441 441 1 -1
445 445 1 -1 447 447 1 56 453 453 1 -1 454 454 1 -2 456 456 1 -1 457 457 1 -2
459 459 1 -1 460 460 1 -2 462 476 2 -1 477 477 1 -79 479 495 2 -1 496 496 1 317878697488
498 498 1 -1 499 499 1 -2 501 501 1 -1 505 543 2 -1 547 563 2 -1 572 572 1 -1
575 576 1 10815 578 578 1 -1 583 591 2 -1 592 592 1 10783 593 593 1 10780 594 594 1 10782
595 595 1 -210 596 596 1 -206 598 599 1 -205 601 601 1 -202 603 603 1 -203 604 604 1 42319
608 608 1 -205 609 609 1 42315 611 611 1 -207 612 612 1 42343 613 613 1 42280 614 614 1 42308
616 616 1 -209 617 617 1 -211 618 618 1 42308 619 619 1 10743 620 620 1 42305 623 623 1 -211
625 625 1 10749 626 626 1 -213 629 629 1 -214 637 637 1 10727 640 640 1 -218 642 642 1 42307
643 643 1 -218 647 647 1 42282 648 648 1 -218 649 649 1 -69 650 651 1 -217 652 652 1 -71
658 658 1 -219 669 669 1 42261 670 670 1 42258 837 837 1 84 881 883 2 -1 887 887 1 -1
891 893 1 130 912 912 1 3955715735409 940 940 1 -38 941 943 1 -37 944 944 1 4007255342929 945 961 1 -32
962 962 1 -31 963 971 1 -32 972 972 1 -64 973 974 1 -63 976 976 1 -62 977 977 1 -57
981 981 1 -47 982 982 1 -54 983 983 1 -8 985 1007 2 -1 1008 1008 1 -86 1009 1009 1 -80
1010 1010 1 7 1011 1011 1 -116 1013 1013 1 -96 1016 1016 1 -1 1019 1019 1 -1 1072 1103 1 -32
1104 1119 1 -80 1121 1153 2 -1 1163 1215 2 -1 1218 1230 2 -1 1231 1231 1 -15 1233 1327 2 -1
1377 1414 1 -48 1415 1415 1 5725280664185 4304 4346 1 3008 4349 4351 1 3008 5112 5117 1 -8 7296 7296 1 -6254
7297 7297 1 -6253 7298 7298 1 -6244 7299 7300 1 -6242 7301 7301 1 -6243 7302 7302 1 -6236 7303 7303 1 -6181
7304 7304 1 35266 7306 7306 1 -1 7545 7545 1 35332 7549 7549 1 3814 7566 7566 1 35384 7681 7829 2 -1
7830 7830 1 309291180394 7831 7831 1 360828100969 7832 7832 1 373713133928 7833 7833 1 382303068519 7834 7834 1 279218872678 7835 7835 1 -59
7841 7935 2 -1 7936 7943 1 8 7952 7957 1 8 7968 7975 1 8 7984 7991 1 8 8000 8005 1 8
8016 8016 1 4007256055984 8017 8017 1 8 8018 8018 1 4007256056750 8019 8019 1 8 8020 8020 1 4007256056749 8021 8021 1 8
8022 8022 1 4007256056812 8023 8023 1 8 8032 8039 1 8 8048 8049 1 74 8050 8053 1 86 8054 8055 1 100
8056 8057 1 128 8058 8059 1 112 8060 8061 1 126 8064 8064 1 34119280550016 8065 8065 1 34123575517311 8066 8066 1 34127870484606
8067 8067 1 34132165451901 8068 8068 1 34136460419196 8069 8069 1 34140755386491 8070 8070 1 34145050353786 8071 8071 1 34149345321081 8072 8072 1 34119280550008
8073 8073 1 34123575517303 8074 8074 1 34127870484598 8075 8075 1 34132165451893 8076 8076 1 34136460419188 8077 8077 1 34140755386483 8078 8078 1 34145050353778
8079 8079 1 34149345321073 8080 8080 1 34256719503472 8081 8081 1 34261014470767 8082 8082 1 34265309438062 8083 8083 1 34269604405357 8084 8084 1 34273899372652
8085 8085 1 34278194339947 8086 8086 1 34282489307242 8087 8087 1 34286784274537 8088 8088 1 34256719503464 8089 8089 1 34261014470759 8090 8090 1 34265309438054
8091 8091 1 34269604405349 8092 8092 1 34273899372644 8093 8093 1 34278194339939 8094 8094 1 34282489307234 8095 8095 1 34286784274529 8096 8096 1 34531597410400
8097 8097 1 34535892377695 8098 8098 1 34540187344990 8099 8099 1 34544482312285 8100 8100 1 34548777279580 8101 8101 1 34553072246875 8102 8102 1 34557367214170
8103 8103 1 34561662181465 8104 8104 1 34531597410392 8105 8105 1 34535892377687 8106 8106 1 34540187344982 8107 8107 1 34544482312277 8108 8108 1 34548777279572
8109 8109 1 34553072246867 8110 8110 1 34557367214162 8111 8111 1 34561662181457 8112 8113 1 8 8114 8114 1 34883784728654 8115 8115 1 3921365491789
8116 8116 1 3874120851532 8118 8118 1 3921359790154 8119 8119 1 3921359791074 8124 8124 1 3921365491780 8126 8126 1 -7205 8130 8130 1 34952504205374
8131 8131 1 3947135295549 8132 8132 1 3887005753404 8134 8134 1 3947129593914 8135 8135 1 3947129594834 8140 8140 1 3947135295540 8144 8145 1 8
8146 8147 1 3955715728174 8150 8150 1 3955719528490 8151 8151 1 3955715728235 8160 8161 1 8 8162 8163 1 4007255335710 8164 8164 1 3990076186652
8165 8165 1 7 8166 8166 1 4007259136026 8167 8167 1 4007255335771 8178 8178 1 35158662635534 8179 8179 1 4024444706829 8180 8180 1 3912775557132
8182 8182 1 4024439005194 8183 8183 1 4024439006114 8188 8188 1 4024444706820 8526 8526 1 -28 8560 8575 1 -16 8580 8580 1 -1
9424 9449 1 -26 11312 11359 1 -48 11361 11361 1 -1 11365 11365 1 -10795 11366 11366 1 -10792 11368 11372 2 -1
11379 11379 1 -1 11382 11382 1 -1 11393 11491 2 -1 11500 11502 2 -1 11507 11507 1 -1 11520 11557 1 -7264
11559 11559 1 -7264 11565 11565 1 -7264 42561 42605 2 -1 42625 42651 2 -1 42787 42799 2 -1 42803 42863 2 -1
42874 42876 2 -1 42879 42887 2 -1 42892 42892 1 -1 42897 42899 2 -1 42900 42900 1 48 42903 42921 2 -1
42933 42947 2 -1 42952 42954 2 -1 42957 42957 1 -1 42961 42961 1 -1 42967 42971 2 -1 42998 42998 1 -1
43859 43859 1 -928 43888 43967 1 -38864 64256 64256 1 300652233984 64257 64257 1 300652430591 64258 64258 1 300652627198 64259 64259 1 300652234054
64260 64260 1 300652234056 64261 64261 1 356487726331 64262 64262 1 356487726330 64275 64275 1 5789704324333 64276 64276 1 5789703210220 64277 64277 1 5789703603435
64278 64278 1 5832653997290 64279 64279 1 5789703734505 65345 65370 1 -32 66600 66639 1 -40 66776 66811 1 -40 66967 66977 1 -39
66979 66993 1 -39 66995 67001 1 -39 67003 67004 1 -39 68800 68850 1 -64 68976 68997 1 -32 71872 71903 1 -32
93792 93823 1 -32 125218 125251 1 -34 416657833984 416657833984 1 -137438953472 438093348864 438093348864 1 -137441050624 438093348969 438093348969 1 -137441050656 438093348972 438093348972 1 -137441050656
438093545472 438093545472 1 -137441050624 438093742080 438093742080 1 -137441050624 446730141696 446730141696 1 -137438953472 451022356480 451022356480 1 -137438953472 455317651456 455317651456 1 -137438953472 493928775680 493928775680 1 -137441050624
493928841216 493928841216 1 -137441050624 498267062272 498267062272 1 -137438953472 511152095232 511152095232 1 -137438953472 519742029824 519742029824 1 -137438953472 3006484316160 3006484316160 1 -2097152 4037331714048 4037331714048 1 -163210854400
4045921648640 4045921648640 1 -158915887104 4058798751744 4058798751744 1 -137438953472 4058798752697 4058798752697 1 -137438953504 4058806550528 4058806550528 1 -137441050624 4084568555520 4084568555520 1 -137438953472 4084568556473 4084568556473 1 -137438953504
4084576354304 4084576354304 1 -137441050624 4093154689792 4093154689793 1 -137438953472 4093154689858 4093154689858 1 -137438953472 4093158490112 4093158490112 1 -137438953472 4127515148288 4127515148288 1 -137438953472 4144694297344 4144694297345 1 -137438953472
4144694297410 4144694297410 1 -137438953472 4144695017472 4144695017472 1 -137438953472 4144695018240 4144695018241 1 -137438953472 4144695018306 4144695018306 1 -137438953472 4144698097664 4144698097664 1 -137438953472 4161877966848 4161877966848 1 -137438953472
4161877967801 4161877967801 1 -137438953504 4161885765632 4161885765632 1 -137441050624 4183360602112 4183360602112 1 -270585036800 5931442241536 5931442241536 1 -206161575936 5995864850432 5995864850432 1 -206161575936 5995865243648 5995865243648 1 -206161575936
5995865374720 5995865374720 1 -206161575936 5995865964544 5995865964544 1 -206161575936 6038815637504 6038815637504 1 -206161575936 34084922916864 34084922916864 1 34357641216 34089217884160 34089217884160 1 34357641216 34093512851456 34093512851456 1 34357641216
34097807818752 34097807818752 1 34357641216 34102102786048 34102102786048 1 34357641216 34106397753344 34106397753344 1 34357641216 34110692720640 34110692720640 1 34357641216 34114987687936 34114987687936 1 34357641216 34222361870336 34222361870336 1 34357641216
34226656837632 34226656837632 1 34357641216 34230951804928 34230951804928 1 34357641216 34235246772224 34235246772224 1 34357641216 34239541739520 34239541739520 1 34357641216 34243836706816 34243836706816 1 34357641216 34248131674112 34248131674112 1 34357641216
34252426641408 34252426641408 1 34357641216 34497239777280 34497239777280 1 34357641216 34501534744576 34501534744576 1 34357641216 34505829711872 34505829711872 1 34357641216 34510124679168 34510124679168 1 34357641216 34514419646464 34514419646464 1 34357641216
34518714613760 34518714613760 1 34357641216 34523009581056 34523009581056 1 34357641216 34527304548352 34527304548352 1 34357641216 34565959254016 34565959254016 1 317825482752 34583139123200 34583139123200 1 369365090304 34617498861568 34617498861568 1 541163782144
"""
        |> List.filterMap String.toInt


caseBoundaries : List Int
caseBoundaries =
    String.words
        """
39 2 40 0 46 2 47 0 58 2 59 0 65 1 91 0 94 2 95 0 96 2 97 1
123 0 168 2 169 0 170 1 171 0 173 2 174 0 175 2 176 0 180 2 181 1 182 0
183 2 185 0 186 1 187 0 192 1 215 0 216 1 247 0 248 1 443 0 444 1 448 0
452 1 660 0 661 1 688 2 880 1 884 2 886 1 888 0 890 2 891 1 894 0 895 1
896 0 900 2 902 1 903 2 904 1 907 0 908 1 909 0 910 1 930 0 931 1 1014 0
1015 1 1154 0 1155 2 1162 1 1328 0 1329 1 1367 0 1369 2 1370 0 1375 2 1376 1 1417 0
1425 2 1470 0 1471 2 1472 0 1473 2 1475 0 1476 2 1478 0 1479 2 1480 0 1524 2 1525 0
1536 2 1542 0 1552 2 1563 0 1564 2 1565 0 1600 2 1601 0 1611 2 1632 0 1648 2 1649 0
1750 2 1758 0 1759 2 1769 0 1770 2 1774 0 1807 2 1808 0 1809 2 1810 0 1840 2 1867 0
1958 2 1969 0 2027 2 2038 0 2042 2 2043 0 2045 2 2046 0 2070 2 2094 0 2137 2 2140 0
2184 2 2185 0 2192 2 2194 0 2199 2 2208 0 2249 2 2307 0 2362 2 2363 0 2364 2 2365 0
2369 2 2377 0 2381 2 2382 0 2385 2 2392 0 2402 2 2404 0 2417 2 2418 0 2433 2 2434 0
2492 2 2493 0 2497 2 2501 0 2509 2 2510 0 2530 2 2532 0 2558 2 2559 0 2561 2 2563 0
2620 2 2621 0 2625 2 2627 0 2631 2 2633 0 2635 2 2638 0 2641 2 2642 0 2672 2 2674 0
2677 2 2678 0 2689 2 2691 0 2748 2 2749 0 2753 2 2758 0 2759 2 2761 0 2765 2 2766 0
2786 2 2788 0 2810 2 2816 0 2817 2 2818 0 2876 2 2877 0 2879 2 2880 0 2881 2 2885 0
2893 2 2894 0 2901 2 2903 0 2914 2 2916 0 2946 2 2947 0 3008 2 3009 0 3021 2 3022 0
3072 2 3073 0 3076 2 3077 0 3132 2 3133 0 3134 2 3137 0 3142 2 3145 0 3146 2 3150 0
3157 2 3159 0 3170 2 3172 0 3201 2 3202 0 3260 2 3261 0 3263 2 3264 0 3270 2 3271 0
3276 2 3278 0 3298 2 3300 0 3328 2 3330 0 3387 2 3389 0 3393 2 3397 0 3405 2 3406 0
3426 2 3428 0 3457 2 3458 0 3530 2 3531 0 3538 2 3541 0 3542 2 3543 0 3633 2 3634 0
3636 2 3643 0 3654 2 3663 0 3761 2 3762 0 3764 2 3773 0 3782 2 3783 0 3784 2 3791 0
3864 2 3866 0 3893 2 3894 0 3895 2 3896 0 3897 2 3898 0 3953 2 3967 0 3968 2 3973 0
3974 2 3976 0 3981 2 3992 0 3993 2 4029 0 4038 2 4039 0 4141 2 4145 0 4146 2 4152 0
4153 2 4155 0 4157 2 4159 0 4184 2 4186 0 4190 2 4193 0 4209 2 4213 0 4226 2 4227 0
4229 2 4231 0 4237 2 4238 0 4253 2 4254 0 4256 1 4294 0 4295 1 4296 0 4301 1 4302 0
4304 1 4347 0 4348 2 4349 1 4352 0 4957 2 4960 0 5024 1 5110 0 5112 1 5118 0 5906 2
5909 0 5938 2 5940 0 5970 2 5972 0 6002 2 6004 0 6068 2 6070 0 6071 2 6078 0 6086 2
6087 0 6089 2 6100 0 6103 2 6104 0 6109 2 6110 0 6155 2 6160 0 6211 2 6212 0 6277 2
6279 0 6313 2 6314 0 6432 2 6435 0 6439 2 6441 0 6450 2 6451 0 6457 2 6460 0 6679 2
6681 0 6683 2 6684 0 6742 2 6743 0 6744 2 6751 0 6752 2 6753 0 6754 2 6755 0 6757 2
6765 0 6771 2 6781 0 6783 2 6784 0 6823 2 6824 0 6832 2 6863 0 6912 2 6916 0 6964 2
6965 0 6966 2 6971 0 6972 2 6973 0 6978 2 6979 0 7019 2 7028 0 7040 2 7042 0 7074 2
7078 0 7080 2 7082 0 7083 2 7086 0 7142 2 7143 0 7144 2 7146 0 7149 2 7150 0 7151 2
7154 0 7212 2 7220 0 7222 2 7224 0 7288 2 7294 0 7296 1 7307 0 7312 1 7355 0 7357 1
7360 0 7376 2 7379 0 7380 2 7393 0 7394 2 7401 0 7405 2 7406 0 7412 2 7413 0 7416 2
7418 0 7424 1 7468 2 7531 1 7544 2 7545 1 7579 2 7680 1 7958 0 7960 1 7966 0 7968 1
8006 0 8008 1 8014 0 8016 1 8024 0 8025 1 8026 0 8027 1 8028 0 8029 1 8030 0 8031 1
8062 0 8064 1 8117 0 8118 1 8125 2 8126 1 8127 2 8130 1 8133 0 8134 1 8141 2 8144 1
8148 0 8150 1 8156 0 8157 2 8160 1 8173 2 8176 0 8178 1 8181 0 8182 1 8189 2 8191 0
8203 2 8208 0 8216 2 8218 0 8228 2 8229 0 8231 2 8232 0 8234 2 8239 0 8288 2 8293 0
8294 2 8304 0 8305 2 8306 0 8319 2 8320 0 8336 2 8349 0 8400 2 8433 0 8450 1 8451 0
8455 1 8456 0 8458 1 8468 0 8469 1 8470 0 8473 1 8478 0 8484 1 8485 0 8486 1 8487 0
8488 1 8489 0 8490 1 8494 0 8495 1 8501 0 8505 1 8506 0 8508 1 8512 0 8517 1 8522 0
8526 1 8527 0 8544 1 8576 0 8579 1 8581 0 9398 1 9450 0 11264 1 11388 2 11390 1 11493 0
11499 1 11503 2 11506 1 11508 0 11520 1 11558 0 11559 1 11560 0 11565 1 11566 0 11631 2 11632 0
11647 2 11648 0 11744 2 11776 0 11823 2 11824 0 12293 2 12294 0 12330 2 12334 0 12337 2 12342 0
12347 2 12348 0 12441 2 12447 0 12540 2 12543 0 40981 2 40982 0 42232 2 42238 0 42508 2 42509 0
42560 1 42606 0 42607 2 42611 0 42612 2 42622 0 42623 2 42624 1 42652 2 42656 0 42736 2 42738 0
42752 2 42786 1 42864 2 42865 1 42888 2 42891 1 42895 0 42896 1 42958 0 42960 1 42962 0 42963 1
42964 0 42965 1 42973 0 42994 2 42997 1 42999 0 43000 2 43002 1 43003 0 43010 2 43011 0 43014 2
43015 0 43019 2 43020 0 43045 2 43047 0 43052 2 43053 0 43204 2 43206 0 43232 2 43250 0 43263 2
43264 0 43302 2 43310 0 43335 2 43346 0 43392 2 43395 0 43443 2 43444 0 43446 2 43450 0 43452 2
43454 0 43471 2 43472 0 43493 2 43495 0 43561 2 43567 0 43569 2 43571 0 43573 2 43575 0 43587 2
43588 0 43596 2 43597 0 43632 2 43633 0 43644 2 43645 0 43696 2 43697 0 43698 2 43701 0 43703 2
43705 0 43710 2 43712 0 43713 2 43714 0 43741 2 43742 0 43756 2 43758 0 43763 2 43765 0 43766 2
43767 0 43824 1 43867 2 43872 1 43881 2 43884 0 43888 1 43968 0 44005 2 44006 0 44008 2 44009 0
44013 2 44014 0 64256 1 64263 0 64275 1 64280 0 64286 2 64287 0 64434 2 64451 0 65024 2 65040 0
65043 2 65044 0 65056 2 65072 0 65106 2 65107 0 65109 2 65110 0 65279 2 65280 0 65287 2 65288 0
65294 2 65295 0 65306 2 65307 0 65313 1 65339 0 65342 2 65343 0 65344 2 65345 1 65371 0 65392 2
65393 0 65438 2 65440 0 65507 2 65508 0 65529 2 65532 0 66045 2 66046 0 66272 2 66273 0 66422 2
66427 0 66560 1 66640 0 66736 1 66772 0 66776 1 66812 0 66928 1 66939 0 66940 1 66955 0 66956 1
66963 0 66964 1 66966 0 66967 1 66978 0 66979 1 66994 0 66995 1 67002 0 67003 1 67005 0 67456 2
67462 0 67463 2 67505 0 67506 2 67515 0 68097 2 68100 0 68101 2 68103 0 68108 2 68112 0 68152 2
68155 0 68159 2 68160 0 68325 2 68327 0 68736 1 68787 0 68800 1 68851 0 68900 2 68904 0 68942 2
68943 0 68944 1 68966 0 68969 2 68974 0 68975 2 68976 1 68998 0 69291 2 69293 0 69372 2 69376 0
69446 2 69457 0 69506 2 69510 0 69633 2 69634 0 69688 2 69703 0 69744 2 69745 0 69747 2 69749 0
69759 2 69762 0 69811 2 69815 0 69817 2 69819 0 69821 2 69822 0 69826 2 69827 0 69837 2 69838 0
69888 2 69891 0 69927 2 69932 0 69933 2 69941 0 70003 2 70004 0 70016 2 70018 0 70070 2 70079 0
70089 2 70093 0 70095 2 70096 0 70191 2 70194 0 70196 2 70197 0 70198 2 70200 0 70206 2 70207 0
70209 2 70210 0 70367 2 70368 0 70371 2 70379 0 70400 2 70402 0 70459 2 70461 0 70464 2 70465 0
70502 2 70509 0 70512 2 70517 0 70587 2 70593 0 70606 2 70607 0 70608 2 70609 0 70610 2 70611 0
70625 2 70627 0 70712 2 70720 0 70722 2 70725 0 70726 2 70727 0 70750 2 70751 0 70835 2 70841 0
70842 2 70843 0 70847 2 70849 0 70850 2 70852 0 71090 2 71094 0 71100 2 71102 0 71103 2 71105 0
71132 2 71134 0 71219 2 71227 0 71229 2 71230 0 71231 2 71233 0 71339 2 71340 0 71341 2 71342 0
71344 2 71350 0 71351 2 71352 0 71453 2 71454 0 71455 2 71456 0 71458 2 71462 0 71463 2 71468 0
71727 2 71736 0 71737 2 71739 0 71840 1 71904 0 71995 2 71997 0 71998 2 71999 0 72003 2 72004 0
72148 2 72152 0 72154 2 72156 0 72160 2 72161 0 72193 2 72203 0 72243 2 72249 0 72251 2 72255 0
72263 2 72264 0 72273 2 72279 0 72281 2 72284 0 72330 2 72343 0 72344 2 72346 0 72752 2 72759 0
72760 2 72766 0 72767 2 72768 0 72850 2 72872 0 72874 2 72881 0 72882 2 72884 0 72885 2 72887 0
73009 2 73015 0 73018 2 73019 0 73020 2 73022 0 73023 2 73030 0 73031 2 73032 0 73104 2 73106 0
73109 2 73110 0 73111 2 73112 0 73459 2 73461 0 73472 2 73474 0 73526 2 73531 0 73536 2 73537 0
73538 2 73539 0 73562 2 73563 0 78896 2 78913 0 78919 2 78934 0 90398 2 90410 0 90413 2 90416 0
92912 2 92917 0 92976 2 92983 0 92992 2 92996 0 93504 2 93507 0 93547 2 93549 0 93760 1 93824 0
94031 2 94032 0 94095 2 94112 0 94176 2 94178 0 94179 2 94181 0 110576 2 110580 0 110581 2 110588 0
110589 2 110591 0 113821 2 113823 0 113824 2 113828 0 118528 2 118574 0 118576 2 118599 0 119143 2 119146 0
119155 2 119171 0 119173 2 119180 0 119210 2 119214 0 119362 2 119365 0 119808 1 119893 0 119894 1 119965 0
119966 1 119968 0 119970 1 119971 0 119973 1 119975 0 119977 1 119981 0 119982 1 119994 0 119995 1 119996 0
119997 1 120004 0 120005 1 120070 0 120071 1 120075 0 120077 1 120085 0 120086 1 120093 0 120094 1 120122 0
120123 1 120127 0 120128 1 120133 0 120134 1 120135 0 120138 1 120145 0 120146 1 120486 0 120488 1 120513 0
120514 1 120539 0 120540 1 120571 0 120572 1 120597 0 120598 1 120629 0 120630 1 120655 0 120656 1 120687 0
120688 1 120713 0 120714 1 120745 0 120746 1 120771 0 120772 1 120780 0 121344 2 121399 0 121403 2 121453 0
121461 2 121462 0 121476 2 121477 0 121499 2 121504 0 121505 2 121520 0 122624 1 122634 0 122635 1 122655 0
122661 1 122667 0 122880 2 122887 0 122888 2 122905 0 122907 2 122914 0 122915 2 122917 0 122918 2 122923 0
122928 2 122990 0 123023 2 123024 0 123184 2 123198 0 123566 2 123567 0 123628 2 123632 0 124139 2 124144 0
124398 2 124400 0 125136 2 125143 0 125184 1 125252 2 125260 0 127280 1 127306 0 127312 1 127338 0 127344 1
127370 0 127995 2 128000 0 917505 2 917506 0 917536 2 917632 0 917760 2 918000 0
"""
        |> List.filterMap String.toInt
