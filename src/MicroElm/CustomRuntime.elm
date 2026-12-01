module MicroElm.CustomRuntime exposing (attach, loadPayload, loadTag)

{-| Custom values are private pointers to an eight-byte `{ tag, payload }`
record. The arena is shared by internal calls but reset at every host entry
point. No pointer crosses the exported Int-only ABI.
-}

import Wasm.Core as Core exposing (External(..))
import Wasm.Core.Immediate exposing (MemArg)
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type as Type


type alias Entry =
    { name : String, function : Int, arity : Int }


attach : Int -> List Entry -> Core.Module -> Core.Module
attach allocatorIndex entries mod =
    let
        wrappers =
            List.indexedMap (\offset -> wrap (allocatorIndex + 1 + offset)) entries
    in
    { mod
        | types = mod.types ++ [ signature 2 ] ++ List.map (.arity >> signature) entries
        , functions = mod.functions ++ [ allocator allocatorIndex ] ++ List.map Tuple.first wrappers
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


allocator : Int -> Core.Function
allocator index =
    { typeIndex = index
    , locals = [ Type.I32 ]
    , body =
        [ GlobalGet 0
        , LocalTee 2
        , I32Const 8
        , I32Add
        , GlobalSet 0
        , GlobalGet 0
        , MemorySize 0
        , I32Const 16
        , I32Shl
        , I32GtU
        , If Type.EmptyBlock [ I32Const 1, MemoryGrow 0, I32Const -1, I32Eq, If Type.EmptyBlock [ Unreachable ] [] ] []
        , LocalGet 2
        , LocalGet 0
        , I32Store (field 0)
        , LocalGet 2
        , LocalGet 1
        , I32Store (field 4)
        , LocalGet 2
        ]
    }


field : Int -> MemArg
field offset =
    { memory = 0, alignment = 2, offset = { high = 0, low = offset } }


loadTag : Instruction
loadTag =
    I32Load (field 0)


loadPayload : Instruction
loadPayload =
    I32Load (field 4)
