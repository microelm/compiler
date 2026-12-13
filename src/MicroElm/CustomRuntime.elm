module MicroElm.CustomRuntime exposing (BootstrapEntry, appendStrings, appendStringsCached, arrayAppend, arrayFold, arrayMap, arrayUpdate, attach, attachBootstrap, charFromCode, charToCode, charToLower, clearAppendCache, compareValues, comparisonDescriptor, compactCacheFloor, floatPower, formatInt, initializeArray, initializeArrayFromList, int, intPower, listMapN, listSort, ListOrdering(..), loadField, loadTag, naturalLog, openRecordAddress, copyRecord, staticStringBase, staticStringBytes, storeField, storeTag, stringChars, stringCons, stringContains, StringOperation(..), stringWalk, stringFromList, stringIndexes, stringJoin, stringLines, stringLiteral, stringPattern, stringSplit, stringStartsWith, stringStartsWithAt, stringToInt, stringTrim, stringUncons, stringWhitespace, stringWords, utf16CharAt, valueSignature, vectorSlice)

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
            staticStringBase + List.length staticBytes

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
    in
    ( { runtime
        | types = runtime.types ++ List.map (.parameters >> List.length >> signature Type.I32) endpoints
        , functions = runtime.functions ++ functions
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


{-| Unicode lowercase expands U+0130 to `i` followed by U+0307. Reserve a
private Char value outside the range that `fromCode` accepts.
-}
expandedDottedI : Int
expandedDottedI =
    0x00110000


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
        -- Keep a lone high surrogate's code unit: the i64 Int lane has no JS NaN.
        [ LocalGet 0, int expandedDottedI, I64Eq
        , If (Type.ResultBlock Type.I64) [ int 0x69 ] [ LocalGet 0 ]
        ]
    }


charToLower : { locals : Int, body : List Instruction }
charToLower =
    let
        lowerRange : LowercaseRange -> List Instruction
        lowerRange range =
            let
                matches =
                    [ LocalGet 0, int range.first, I64GeU ]
                        ++ (if range.stride == 2 then
                                [ LocalGet 0, int 1, I64And, int (modBy 2 range.first), I64Eq, I32And ]

                            else
                                []
                           )
            in
            [ LocalGet 0, int range.last, I64LeU
            , If Type.EmptyBlock
                (matches
                    ++ [ If (Type.ResultBlock Type.I64) [ LocalGet 0, int range.delta, I64Add ] [ LocalGet 0 ], Return ]
                )
                []
            ]
    in
    { locals = 0
    , body =
        [ LocalGet 0, int 0x0130, I64Eq, If Type.EmptyBlock [ int expandedDottedI, Return ] [] ]
            ++ List.concatMap lowerRange lowercaseRanges
            ++ [ LocalGet 0 ]
    }


{-| Pack the Char's UTF-16 units from high to low for lexicographic comparison.
-}
charSortKey : Int -> List Instruction
charSortKey slot =
    let
        relative =
            [ LocalGet slot, int 0x00010000, I64Sub ]
    in
    [ LocalGet slot, int 0x00010000, I64LtU
    , If (Type.ResultBlock Type.I64)
        [ LocalGet slot, int 16, I64Shl ]
        [ LocalGet slot, int expandedDottedI, I64Eq
        , If (Type.ResultBlock Type.I64)
            [ int 0x00690307 ]
            (relative
                ++ [ int 10, I64ShrU, int 0xD800, I64Add, int 16, I64Shl ]
                ++ relative
                ++ [ int 1023, I64And, int 0xDC00, I64Add, I64Or ]
            )
        ]
    ]


charWidth : Int -> List Instruction
charWidth slot =
    [ LocalGet slot, int 0x00010000, I64GeU, I64ExtendI32U, int 1, I64Add ]


{-| Store UTF-16 at the first field of the given address, reusing the Char slot as scratch.
-}
storeCharUnits : Int -> Int -> Int -> List Instruction
storeCharUnits address char width =
    [ LocalGet width, int 1, I64Eq
    , If Type.EmptyBlock [ LocalGet address, I32WrapI64, LocalGet char, storeField 0 ]
        (charSortKey char
            ++ [ LocalSet char
               , LocalGet address, I32WrapI64, LocalGet char, int 16, I64ShrU, storeField 0
               , LocalGet address, I32WrapI64, LocalGet char, int 0xFFFF, I64And, storeField 1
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


staticStringBytes : String -> List Int
staticStringBytes value =
    let
        units =
            utf16Units value

        word : Int -> List Int
        word number =
            List.map (\shift -> Bitwise.and 255 (Bitwise.shiftRightZfBy shift number)) [ 0, 8, 16, 24 ] ++ [ 0, 0, 0, 0 ]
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


{-| Walk the original UTF-16 buffer without building a list. A backwards
step only joins a low surrogate to an immediately preceding high surrogate.
Advance before invoking a callback: a mapped Char can have a different width.
-}
stringWalk : Int -> Int -> StringOperation -> { locals : Int, body : List Instruction }
stringWalk allocatorIndex charAt operation =
    let
        text =
            case operation of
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

        body =
            case operation of
                Reverse ->
                    build 1 write

                MapChars ->
                    build 2 (invoke [] ++ [ LocalSet char ] ++ write)

                FilterChars ->
                    build 1 (invoke [] ++ [ I32WrapI64, If Type.EmptyBlock write [] ])

                AnyChar ->
                    walk (invoke [] ++ [ I32WrapI64, If Type.EmptyBlock [ int 1, Return ] [] ]) ++ [ int 0 ]

                AllChars ->
                    walk (invoke [] ++ [ I64Eqz, If Type.EmptyBlock [ int 0, Return ] [] ]) ++ [ int 1 ]

                _ ->
                    walk (invoke [ LocalGet 1 ] ++ [ LocalSet 1 ]) ++ [ LocalGet 1 ]
    in
    { locals = 6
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


type alias LowercaseRange =
    { first : Int, last : Int, stride : Int, delta : Int }


{-| Single-code-point lowercase mappings from Unicode 16.0. Regenerate this
table with `node tools/generate-char-lowercase.mjs`.
-}
lowercaseRanges : List LowercaseRange
lowercaseRanges =
    let
        range : Int -> Int -> Int -> Int -> LowercaseRange
        range first last stride delta =
            { first = first, last = last, stride = stride, delta = delta }
    in
    [ range 0x0041 0x005A 1 32
    , range 0x00C0 0x00D6 1 32
    , range 0x00D8 0x00DE 1 32
    , range 0x0100 0x012E 2 1
    , range 0x0132 0x0136 2 1
    , range 0x0139 0x0147 2 1
    , range 0x014A 0x0176 2 1
    , range 0x0178 0x0178 1 (-121)
    , range 0x0179 0x017D 2 1
    , range 0x0181 0x0181 1 210
    , range 0x0182 0x0184 2 1
    , range 0x0186 0x0186 1 206
    , range 0x0187 0x0187 1 1
    , range 0x0189 0x018A 1 205
    , range 0x018B 0x018B 1 1
    , range 0x018E 0x018E 1 79
    , range 0x018F 0x018F 1 202
    , range 0x0190 0x0190 1 203
    , range 0x0191 0x0191 1 1
    , range 0x0193 0x0193 1 205
    , range 0x0194 0x0194 1 207
    , range 0x0196 0x0196 1 211
    , range 0x0197 0x0197 1 209
    , range 0x0198 0x0198 1 1
    , range 0x019C 0x019C 1 211
    , range 0x019D 0x019D 1 213
    , range 0x019F 0x019F 1 214
    , range 0x01A0 0x01A4 2 1
    , range 0x01A6 0x01A6 1 218
    , range 0x01A7 0x01A7 1 1
    , range 0x01A9 0x01A9 1 218
    , range 0x01AC 0x01AC 1 1
    , range 0x01AE 0x01AE 1 218
    , range 0x01AF 0x01AF 1 1
    , range 0x01B1 0x01B2 1 217
    , range 0x01B3 0x01B5 2 1
    , range 0x01B7 0x01B7 1 219
    , range 0x01B8 0x01B8 1 1
    , range 0x01BC 0x01BC 1 1
    , range 0x01C4 0x01C4 1 2
    , range 0x01C5 0x01C5 1 1
    , range 0x01C7 0x01C7 1 2
    , range 0x01C8 0x01C8 1 1
    , range 0x01CA 0x01CA 1 2
    , range 0x01CB 0x01DB 2 1
    , range 0x01DE 0x01EE 2 1
    , range 0x01F1 0x01F1 1 2
    , range 0x01F2 0x01F4 2 1
    , range 0x01F6 0x01F6 1 (-97)
    , range 0x01F7 0x01F7 1 (-56)
    , range 0x01F8 0x021E 2 1
    , range 0x0220 0x0220 1 (-130)
    , range 0x0222 0x0232 2 1
    , range 0x023A 0x023A 1 10795
    , range 0x023B 0x023B 1 1
    , range 0x023D 0x023D 1 (-163)
    , range 0x023E 0x023E 1 10792
    , range 0x0241 0x0241 1 1
    , range 0x0243 0x0243 1 (-195)
    , range 0x0244 0x0244 1 69
    , range 0x0245 0x0245 1 71
    , range 0x0246 0x024E 2 1
    , range 0x0370 0x0372 2 1
    , range 0x0376 0x0376 1 1
    , range 0x037F 0x037F 1 116
    , range 0x0386 0x0386 1 38
    , range 0x0388 0x038A 1 37
    , range 0x038C 0x038C 1 64
    , range 0x038E 0x038F 1 63
    , range 0x0391 0x03A1 1 32
    , range 0x03A3 0x03AB 1 32
    , range 0x03CF 0x03CF 1 8
    , range 0x03D8 0x03EE 2 1
    , range 0x03F4 0x03F4 1 (-60)
    , range 0x03F7 0x03F7 1 1
    , range 0x03F9 0x03F9 1 (-7)
    , range 0x03FA 0x03FA 1 1
    , range 0x03FD 0x03FF 1 (-130)
    , range 0x0400 0x040F 1 80
    , range 0x0410 0x042F 1 32
    , range 0x0460 0x0480 2 1
    , range 0x048A 0x04BE 2 1
    , range 0x04C0 0x04C0 1 15
    , range 0x04C1 0x04CD 2 1
    , range 0x04D0 0x052E 2 1
    , range 0x0531 0x0556 1 48
    , range 0x10A0 0x10C5 1 7264
    , range 0x10C7 0x10C7 1 7264
    , range 0x10CD 0x10CD 1 7264
    , range 0x13A0 0x13EF 1 38864
    , range 0x13F0 0x13F5 1 8
    , range 0x1C89 0x1C89 1 1
    , range 0x1C90 0x1CBA 1 (-3008)
    , range 0x1CBD 0x1CBF 1 (-3008)
    , range 0x1E00 0x1E94 2 1
    , range 0x1E9E 0x1E9E 1 (-7615)
    , range 0x1EA0 0x1EFE 2 1
    , range 0x1F08 0x1F0F 1 (-8)
    , range 0x1F18 0x1F1D 1 (-8)
    , range 0x1F28 0x1F2F 1 (-8)
    , range 0x1F38 0x1F3F 1 (-8)
    , range 0x1F48 0x1F4D 1 (-8)
    , range 0x1F59 0x1F5F 2 (-8)
    , range 0x1F68 0x1F6F 1 (-8)
    , range 0x1F88 0x1F8F 1 (-8)
    , range 0x1F98 0x1F9F 1 (-8)
    , range 0x1FA8 0x1FAF 1 (-8)
    , range 0x1FB8 0x1FB9 1 (-8)
    , range 0x1FBA 0x1FBB 1 (-74)
    , range 0x1FBC 0x1FBC 1 (-9)
    , range 0x1FC8 0x1FCB 1 (-86)
    , range 0x1FCC 0x1FCC 1 (-9)
    , range 0x1FD8 0x1FD9 1 (-8)
    , range 0x1FDA 0x1FDB 1 (-100)
    , range 0x1FE8 0x1FE9 1 (-8)
    , range 0x1FEA 0x1FEB 1 (-112)
    , range 0x1FEC 0x1FEC 1 (-7)
    , range 0x1FF8 0x1FF9 1 (-128)
    , range 0x1FFA 0x1FFB 1 (-126)
    , range 0x1FFC 0x1FFC 1 (-9)
    , range 0x2126 0x2126 1 (-7517)
    , range 0x212A 0x212A 1 (-8383)
    , range 0x212B 0x212B 1 (-8262)
    , range 0x2132 0x2132 1 28
    , range 0x2160 0x216F 1 16
    , range 0x2183 0x2183 1 1
    , range 0x24B6 0x24CF 1 26
    , range 0x2C00 0x2C2F 1 48
    , range 0x2C60 0x2C60 1 1
    , range 0x2C62 0x2C62 1 (-10743)
    , range 0x2C63 0x2C63 1 (-3814)
    , range 0x2C64 0x2C64 1 (-10727)
    , range 0x2C67 0x2C6B 2 1
    , range 0x2C6D 0x2C6D 1 (-10780)
    , range 0x2C6E 0x2C6E 1 (-10749)
    , range 0x2C6F 0x2C6F 1 (-10783)
    , range 0x2C70 0x2C70 1 (-10782)
    , range 0x2C72 0x2C72 1 1
    , range 0x2C75 0x2C75 1 1
    , range 0x2C7E 0x2C7F 1 (-10815)
    , range 0x2C80 0x2CE2 2 1
    , range 0x2CEB 0x2CED 2 1
    , range 0x2CF2 0x2CF2 1 1
    , range 0xA640 0xA66C 2 1
    , range 0xA680 0xA69A 2 1
    , range 0xA722 0xA72E 2 1
    , range 0xA732 0xA76E 2 1
    , range 0xA779 0xA77B 2 1
    , range 0xA77D 0xA77D 1 (-35332)
    , range 0xA77E 0xA786 2 1
    , range 0xA78B 0xA78B 1 1
    , range 0xA78D 0xA78D 1 (-42280)
    , range 0xA790 0xA792 2 1
    , range 0xA796 0xA7A8 2 1
    , range 0xA7AA 0xA7AA 1 (-42308)
    , range 0xA7AB 0xA7AB 1 (-42319)
    , range 0xA7AC 0xA7AC 1 (-42315)
    , range 0xA7AD 0xA7AD 1 (-42305)
    , range 0xA7AE 0xA7AE 1 (-42308)
    , range 0xA7B0 0xA7B0 1 (-42258)
    , range 0xA7B1 0xA7B1 1 (-42282)
    , range 0xA7B2 0xA7B2 1 (-42261)
    , range 0xA7B3 0xA7B3 1 928
    , range 0xA7B4 0xA7C2 2 1
    , range 0xA7C4 0xA7C4 1 (-48)
    , range 0xA7C5 0xA7C5 1 (-42307)
    , range 0xA7C6 0xA7C6 1 (-35384)
    , range 0xA7C7 0xA7C9 2 1
    , range 0xA7CB 0xA7CB 1 (-42343)
    , range 0xA7CC 0xA7CC 1 1
    , range 0xA7D0 0xA7D0 1 1
    , range 0xA7D6 0xA7DA 2 1
    , range 0xA7DC 0xA7DC 1 (-42561)
    , range 0xA7F5 0xA7F5 1 1
    , range 0xFF21 0xFF3A 1 32
    , range 0x00010400 0x00010427 1 40
    , range 0x000104B0 0x000104D3 1 40
    , range 0x00010570 0x0001057A 1 39
    , range 0x0001057C 0x0001058A 1 39
    , range 0x0001058C 0x00010592 1 39
    , range 0x00010594 0x00010595 1 39
    , range 0x00010C80 0x00010CB2 1 64
    , range 0x00010D50 0x00010D65 1 32
    , range 0x000118A0 0x000118BF 1 32
    , range 0x00016E40 0x00016E5F 1 32
    , range 0x0001E900 0x0001E921 1 34
    ]
