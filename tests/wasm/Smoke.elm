port module Smoke exposing (main)

import Wasm.Core as Core exposing (External(..))
import Wasm.Core.Bytes as Bytes
import Wasm.Core.Immediate exposing (Catch(..))
import Wasm.Core.Instruction as Instruction exposing (Instruction(..))
import Wasm.Core.Type exposing (BlockType(..), Composite(..), HeapType(..), Limits(..), Storage(..), ValueType(..))


port report : List { name : String, bytes : List Int, error : Maybe String } -> Cmd msg


main : Program () () Never
main =
    Platform.worker
        { init = \_ -> ( (), report cases )
        , update = \_ state -> ( state, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


cases : List { name : String, bytes : List Int, error : Maybe String }
cases =
    [ moduleCase "empty" Core.empty
    , moduleCase "numeric" numeric
    , moduleCase "imports-and-locals" importsAndLocals
    , moduleCase "indices-and-names" indicesAndNames
    , moduleCase "segments" segments
    , moduleCase "gc-and-exceptions" gcAndExceptions
    , moduleCase "memory64-and-initialized-table" memory64AndInitializedTable
    , instructionCase "wide-block-type" (Block (TypeBlock 4294967295) [])
    , instructionCase "wide-memory-offset" (I32Load { memory = 2, alignment = 2, offset = { high = 4294967295, low = 4294967295 } })
    , instructionCase "relaxed-opcode" I8x16RelaxedSwizzle
    , instructionCase "indirect-and-cast" (Block EmptyBlock [ ReturnCallIndirect 2 3, BrOnCast 4 { nullable = True, heap = AnyHeap } { nullable = False, heap = TypeHeap 5 } ])
    , instructionCase "saturating-opcode" I32TruncSatF32S
    , instructionCase "invalid-index" (Call -1)
    , instructionCase "invalid-word" (I64Const { high = 4294967296, low = 0 })
    , instructionCase "invalid-lane" (I16x8ExtractLaneS 8)
    , instructionCase "invalid-shuffle" (I8x16Shuffle [ 0 ])
    , moduleCase "invalid-data" { empty | data = [ { mode = Core.PassiveData, bytes = [ 256 ] } ] }
    ]


empty : Core.Module
empty =
    Core.empty


moduleCase name mod =
    resultCase name (Core.encode mod)


instructionCase name instruction =
    resultCase name (Instruction.encode instruction |> Bytes.finish (::) [] |> Result.map List.reverse)


resultCase name result =
    case result of
        Ok bytes ->
            { name = name, bytes = bytes, error = Nothing }

        Err error ->
            { name = name, bytes = [], error = Just error }


finalType composite =
    [ { composite = composite, final = True, supertype = Nothing } ]


function typeIndex locals body =
    { typeIndex = typeIndex, locals = locals, body = body }


export name description =
    { name = name, description = description }


numeric =
    { empty
        | types = List.map (FunctionType [] >> finalType) [ [ I32 ], [ I64 ], [ F64 ] ]
        , functions =
            [ function 0 [] [ I32Const 0 ]
            , function 0 [] [ I32Const 1, I32Const 2, I32Add, Return, Unreachable ]
            , function 1 [] [ I64Const { high = 1, low = 1 } ]
            , function 1 [] [ I64Const { high = 0x80000000, low = 0 } ]
            , function 1 [] [ I64Const { high = 0x7FFFFFFF, low = 0xFFFFFFFF } ]
            , function 2 [] [ F64Const { high = 0x80000000, low = 0 } ]
            , function 0 [] [ V128Const (249 :: 255 :: List.repeat 14 0), I16x8Abs, I16x8ExtractLaneS 0 ]
            ]
        , exports = List.indexedMap (\index name -> export name (FunctionRef index)) [ "zero", "add", "large", "min", "max", "negativeZero", "simd" ]
    }


importsAndLocals =
    { empty
        | types = [ finalType (FunctionType [ I32 ] [ I32 ]), finalType (FunctionType [] []) ]
        , imports = [ { moduleName = "host", name = "bump", description = FunctionRef 0 } ]
        , globals = [ { globalType = { value = I32, mutable = True }, initializer = [ I32Const 0 ] } ]
        , functions =
            [ function 0 [ I32, I32, I64 ] [ LocalGet 0, Call 0, LocalSet 2, LocalGet 2 ]
            , function 1 [] [ I32Const 42, GlobalSet 0 ]
            ]
        , start = Just 2
        , exports = [ export "bump" (FunctionRef 1), export "global" (GlobalRef 0) ]
    }


indicesAndNames =
    { empty
        | types = List.repeat 129 (finalType (FunctionType [] [ I32 ]))
        , functions = List.range 0 128 |> List.map (\index -> function index [] [ I32Const index ])
        , exports = [ export (String.repeat 128 "a" ++ "é😀") (FunctionRef 128) ]
        , custom = [ { name = "µ", bytes = [ 0, 255 ] } ]
    }


segments =
    let
        limits =
            Limits32 { minimum = 1, maximum = Nothing }

        funcref =
            { nullable = True, heap = FuncHeap }

        address =
            { memory = 1, alignment = 0, offset = { high = 0, low = 0 } }
    in
    { empty
        | types = [ finalType (FunctionType [] [ I32 ]) ]
        , memories = [ limits, limits ]
        , tables = [ { tableType = { element = funcref, limits = limits }, initializer = Nothing } ]
        , functions =
            [ function 0 [] [ I32Const 9 ]
            , function 0 [] [ I32Const 0, CallIndirect 0 0 ]
            , function 0 [] [ I32Const 2, I32Const 0, I32Const 1, MemoryInit 1 1, DataDrop 1, I32Const 2, I32Load8U address ]
            ]
        , elements = [ { mode = Core.ActiveElement 0 [ I32Const 0 ], elementType = funcref, initializers = [ [ RefFunc 0 ] ] } ]
        , data = [ { mode = Core.ActiveData 1 [ I32Const 0 ], bytes = [ 11 ] }, { mode = Core.PassiveData, bytes = [ 42 ] } ]
        , exports = [ export "indirect" (FunctionRef 1), export "init" (FunctionRef 2), export "memory" (MemoryRef 1) ]
    }


gcAndExceptions =
    { empty
        | types =
            [ [ { composite = StructType [ { storage = PackedI8, mutable = False } ], final = True, supertype = Nothing }
              , { composite = ArrayType { storage = ValueStorage (Ref { nullable = True, heap = TypeHeap 0 }), mutable = True }, final = True, supertype = Nothing }
              ]
            , finalType (FunctionType [] [ I32 ])
            , finalType (FunctionType [] [])
            ]
        , tags = [ 3 ]
        , functions =
            [ function 2 [] [ I32Const -7, StructNew 0, StructGetS 0 0 ]
            , function 2 [] [ Block EmptyBlock [ TryTable EmptyBlock [ CatchTag 0 0 ] [ Throw 0 ], Unreachable ], I32Const 19 ]
            ]
        , exports = [ export "gc" (FunctionRef 0), export "catch" (FunctionRef 1) ]
    }


memory64AndInitializedTable =
    let
        one =
            { high = 0, low = 1 }

        tableLimits =
            Limits32 { minimum = 1, maximum = Just 1 }
    in
    { empty
        | types = [ finalType (FunctionType [] [ I64 ]) ]
        , memories = [ Limits64 { minimum = one, maximum = Just one } ]
        , tables =
            [ { tableType = { element = { nullable = True, heap = FuncHeap }, limits = tableLimits }
              , initializer = Just [ RefFunc 0 ]
              }
            ]
        , functions =
            [ function 0 [] [ MemorySize 0 ]
            , function 0 [] [ I32Const 0, CallIndirect 0 0 ]
            ]
        , exports = [ export "call" (FunctionRef 1), export "size" (FunctionRef 0) ]
    }
