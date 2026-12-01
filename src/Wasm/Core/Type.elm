module Wasm.Core.Type exposing
    ( BlockType(..)
    , Composite(..)
    , Field
    , HeapType(..)
    , Limits(..)
    , RefType
    , Storage(..)
    , Subtype
    , TableType
    , ValueType(..)
    , Word64
    , encodeBlock
    , encodeField
    , encodeHeap
    , encodeLimits
    , encodeRef
    , encodeTable
    , encodeTypeGroup
    , encodeValue
    )

import Wasm.Core.Bytes as Bytes exposing (Encoding, byte, flag, together, uint32, vector)


type alias Word64 =
    Bytes.Word64


type ValueType
    = I32
    | I64
    | F32
    | F64
    | V128
    | Ref RefType


type alias RefType =
    { nullable : Bool, heap : HeapType }


type HeapType
    = FuncHeap
    | ExternHeap
    | AnyHeap
    | EqHeap
    | I31Heap
    | StructHeap
    | ArrayHeap
    | ExnHeap
    | NoneHeap
    | NoFuncHeap
    | NoExternHeap
    | NoExnHeap
    | TypeHeap Int


type BlockType
    = EmptyBlock
    | ResultBlock ValueType
    | TypeBlock Int


type Storage
    = ValueStorage ValueType
    | PackedI8
    | PackedI16


type alias Field =
    { mutable : Bool, storage : Storage }


type Composite
    = FunctionType (List ValueType) (List ValueType)
    | StructType (List Field)
    | ArrayType Field


type alias Subtype =
    { final : Bool, supertype : Maybe Int, composite : Composite }


type Limits
    = Limits32 { minimum : Int, maximum : Maybe Int }
    | Limits64 { minimum : Word64, maximum : Maybe Word64 }


type alias TableType =
    { element : RefType, limits : Limits }


encodeValue : ValueType -> Encoding
encodeValue value =
    case value of
        I32 ->
            byte 0x7F

        I64 ->
            byte 0x7E

        F32 ->
            byte 0x7D

        F64 ->
            byte 0x7C

        V128 ->
            byte 0x7B

        Ref ref ->
            encodeRef ref


encodeRef : RefType -> Encoding
encodeRef { nullable, heap } =
    if not nullable then
        together [ byte 0x64, encodeHeap heap ]

    else
        case heap of
            TypeHeap _ ->
                together [ byte 0x63, encodeHeap heap ]

            _ ->
                encodeHeap heap


encodeHeap : HeapType -> Encoding
encodeHeap heap =
    case heap of
        FuncHeap ->
            byte 0x70

        ExternHeap ->
            byte 0x6F

        AnyHeap ->
            byte 0x6E

        EqHeap ->
            byte 0x6D

        I31Heap ->
            byte 0x6C

        StructHeap ->
            byte 0x6B

        ArrayHeap ->
            byte 0x6A

        ExnHeap ->
            byte 0x69

        NoneHeap ->
            byte 0x71

        NoFuncHeap ->
            byte 0x73

        NoExternHeap ->
            byte 0x72

        NoExnHeap ->
            byte 0x74

        TypeHeap index ->
            Bytes.signed 0 4294967295 index


encodeBlock : BlockType -> Encoding
encodeBlock block =
    case block of
        EmptyBlock ->
            byte 0x40

        ResultBlock value ->
            encodeValue value

        TypeBlock index ->
            Bytes.signed 0 4294967295 index


encodeField : Field -> Encoding
encodeField { mutable, storage } =
    together
        [ case storage of
            ValueStorage value ->
                encodeValue value

            PackedI8 ->
                byte 0x78

            PackedI16 ->
                byte 0x77
        , flag mutable
        ]


encodeComposite : Composite -> Encoding
encodeComposite composite =
    case composite of
        FunctionType parameters results ->
            together [ byte 0x60, vector encodeValue parameters, vector encodeValue results ]

        StructType fields ->
            together [ byte 0x5F, vector encodeField fields ]

        ArrayType element ->
            together [ byte 0x5E, encodeField element ]


encodeSubtype : Subtype -> Encoding
encodeSubtype { final, supertype, composite } =
    case ( final, supertype ) of
        ( True, Nothing ) ->
            encodeComposite composite

        _ ->
            together
                [ byte
                    (if final then
                        0x4F

                     else
                        0x50
                    )
                , vector uint32 (Maybe.map List.singleton supertype |> Maybe.withDefault [])
                , encodeComposite composite
                ]


encodeTypeGroup : List Subtype -> Encoding
encodeTypeGroup types =
    case types of
        [ subtype ] ->
            encodeSubtype subtype

        _ ->
            together [ byte 0x4E, vector encodeSubtype types ]


encodeLimits : Limits -> Encoding
encodeLimits limits =
    case limits of
        Limits32 { minimum, maximum } ->
            encodeBounds 0 uint32 minimum maximum

        Limits64 { minimum, maximum } ->
            encodeBounds 4 Bytes.unsigned64 minimum maximum


encodeBounds : Int -> (a -> Encoding) -> a -> Maybe a -> Encoding
encodeBounds addressFlag encode minimum maximum =
    case maximum of
        Nothing ->
            together [ byte addressFlag, encode minimum ]

        Just max ->
            together [ byte (addressFlag + 1), encode minimum, encode max ]


encodeTable : TableType -> Encoding
encodeTable { element, limits } =
    together [ encodeRef element, encodeLimits limits ]
