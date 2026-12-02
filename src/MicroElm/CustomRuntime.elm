module MicroElm.CustomRuntime exposing (appendStrings, attach, loadField, loadTag, storeField, storeTag, stringLiteral)

{-| Custom values are private pointers to a tag followed by zero or more
32-bit fields. Records leave the tag slot unused; closures store their table index there.
The arena is shared by internal calls but reset at every host entry point.
No pointer crosses the exported Int-only ABI.
-}

import Wasm.Core as Core exposing (External(..))
import Wasm.Core.Immediate exposing (MemArg)
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type as Type


type alias Entry =
    { name : String, function : Int, arity : Int }


attach : Int -> List { tag : Int, arity : Int } -> List Entry -> Core.Module -> Core.Module
attach allocatorIndex constructors entries mod =
    let
        constructorFunctions =
            List.indexedMap (\offset -> construct allocatorIndex (allocatorIndex + 1 + offset)) constructors

        wrappers =
            List.indexedMap (\offset -> wrap (allocatorIndex + 1 + List.length constructors + offset)) entries
    in
    { mod
        | types = mod.types ++ [ signature 1 ] ++ List.map (.arity >> signature) constructors ++ List.map (.arity >> signature) entries
        , functions = mod.functions ++ [ allocator allocatorIndex ] ++ constructorFunctions ++ List.map Tuple.first wrappers
        , exports = List.map Tuple.second wrappers
        , memories = [ Type.Limits32 { minimum = 1, maximum = Just 256 } ]
        , globals = [ { globalType = { value = Type.I32, mutable = True }, initializer = [ I32Const 0 ] } ]
    }


signature : Int -> List Type.Subtype
signature arity =
    [ { final = True, supertype = Nothing, composite = Type.FunctionType (List.repeat arity Type.I32) [ Type.I32 ] } ]


wrap : Int -> Entry -> ( Core.Function, Core.Export )
wrap index entry =
    ( { typeIndex = index
      , locals = []
      , body = [ I32Const 0, GlobalSet 0 ] ++ List.map LocalGet (List.range 0 (entry.arity - 1)) ++ [ Call entry.function ]
      }
    , { name = entry.name, description = FunctionRef index }
    )


construct : Int -> Int -> { tag : Int, arity : Int } -> Core.Function
construct allocatorIndex index { tag, arity } =
    let
        store slot =
            [ LocalGet arity, LocalGet slot, storeField slot ]
    in
    { typeIndex = index
    , locals = [ Type.I32 ]
    , body =
        [ I32Const (4 * (arity + 1)), Call allocatorIndex, LocalTee arity, I32Const tag, storeTag ]
            ++ List.concatMap store (List.range 0 (arity - 1))
            ++ [ LocalGet arity ]
    }


{-| A string stores its UTF-16 length followed by the code units in i32 slots.
-}
stringLiteral : Int -> Int -> String -> List Instruction
stringLiteral allocatorIndex slot value =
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

        words =
            String.toList value |> List.concatMap units

        length =
            List.length words

        store index unit =
            [ LocalGet slot, I32Const unit, storeField index ]
    in
    [ I32Const (4 * (length + 1)), Call allocatorIndex, LocalTee slot, I32Const length, storeTag ]
        ++ List.concat (List.indexedMap store words)
        ++ [ LocalGet slot ]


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
            [ LocalGet pointer, I32Const 4, I32Add ]

        byteLength pointer length =
            [ LocalGet pointer, loadTag, I32Const 2, I32Shl, LocalSet length ]

        totalBytes =
            [ LocalGet leftBytes, LocalGet rightBytes, I32Add ]
    in
    [ LocalSet right, LocalSet left ]
        ++ byteLength left leftBytes
        ++ byteLength right rightBytes
        ++ totalBytes
        ++ [ I32Const 4, I32Add, Call allocatorIndex, LocalTee result ]
        ++ totalBytes
        ++ [ I32Const 2, I32ShrU, storeTag ]
        ++ payload result
        ++ payload left
        ++ [ LocalGet leftBytes, MemoryCopy 0 0 ]
        ++ payload result
        ++ [ LocalGet leftBytes, I32Add ]
        ++ payload right
        ++ [ LocalGet rightBytes, MemoryCopy 0 0, LocalGet result ]


allocator : Int -> Core.Function
allocator index =
    { typeIndex = index
    , locals = [ Type.I32, Type.I32, Type.I32 ]
    , body =
        [ GlobalGet 0
        , LocalTee 1
        , LocalGet 0
        , I32Add
        , LocalTee 2
        , I32Const (256 * 65536)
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
        ]
    }


field : Int -> MemArg
field offset =
    { memory = 0, alignment = 2, offset = { high = 0, low = offset } }


loadTag : Instruction
loadTag =
    I32Load (field 0)


storeTag : Instruction
storeTag =
    I32Store (field 0)


storeField : Int -> Instruction
storeField index =
    I32Store (field (4 * (index + 1)))


loadField : Int -> Instruction
loadField index =
    I32Load (field (4 * (index + 1)))
