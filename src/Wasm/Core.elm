module Wasm.Core exposing
    ( CustomSection
    , Data
    , DataMode(..)
    , Element
    , ElementMode(..)
    , Export
    , External(..)
    , Function
    , Global
    , GlobalType
    , Import
    , Module
    , Table
    , empty
    , encode
    , encodeInto
    )

{-| An index-based Core WebAssembly 3.0 module AST and binary encoder.
Imports precede definitions within each index space. Exports, type uses and
instructions refer to those indices directly. Encoding checks binary operand
ranges and widths; it does not type-check the Wasm program.
-}

import Wasm.Core.Bytes as Bytes exposing (Encoding, byte, flag, name, optional, sized, together, uint32, vector)
import Wasm.Core.Instruction exposing (Instruction, expression)
import Wasm.Core.Type as Type exposing (Limits, RefType, Subtype, TableType, ValueType)


type alias Module =
    { types : List (List Subtype)
    , imports : List Import
    , functions : List Function
    , tables : List Table
    , memories : List Limits
    , tags : List Int
    , globals : List Global
    , exports : List Export
    , start : Maybe Int
    , elements : List Element
    , data : List Data
    , custom : List CustomSection
    }


type alias Function =
    { typeIndex : Int, locals : List ValueType, body : List Instruction }


type alias Table =
    { tableType : TableType, initializer : Maybe (List Instruction) }


type alias Global =
    { globalType : GlobalType, initializer : List Instruction }


type alias GlobalType =
    { value : ValueType, mutable : Bool }


type External func table memory global tag
    = FunctionRef func
    | TableRef table
    | MemoryRef memory
    | GlobalRef global
    | TagRef tag


type alias Import =
    { moduleName : String
    , name : String
    , description : External Int TableType Limits GlobalType Int
    }


type alias Export =
    { name : String, description : External Int Int Int Int Int }


type alias Element =
    { mode : ElementMode, elementType : RefType, initializers : List (List Instruction) }


type ElementMode
    = ActiveElement Int (List Instruction)
    | PassiveElement
    | DeclarativeElement


type alias Data =
    { mode : DataMode, bytes : List Int }


type DataMode
    = ActiveData Int (List Instruction)
    | PassiveData


type alias CustomSection =
    { name : String, bytes : List Int }


empty : Module
empty =
    { types = []
    , imports = []
    , functions = []
    , tables = []
    , memories = []
    , tags = []
    , globals = []
    , exports = []
    , start = Nothing
    , elements = []
    , data = []
    , custom = []
    }


{-| Return binary bytes in file order. No JavaScript, ports, or external tools
are needed for encoding.
-}
encode : Module -> Result String (List Int)
encode =
    encodeInto { initialState = [], addByte = (::) } >> Result.map List.reverse


{-| Send bytes to a caller-supplied sink only after encoding succeeds.
-}
encodeInto : { initialState : state, addByte : Int -> state -> state } -> Module -> Result String state
encodeInto { initialState, addByte } mod =
    together
        [ Bytes.bytes [ 0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00 ]
        , sectionVector 1 Type.encodeTypeGroup mod.types
        , sectionVector 2 encodeImport mod.imports
        , sectionVector 3 (.typeIndex >> uint32) mod.functions
        , sectionVector 4 encodeTable mod.tables
        , sectionVector 5 Type.encodeLimits mod.memories
        , sectionVector 13 encodeTag mod.tags
        , sectionVector 6 encodeGlobal mod.globals
        , sectionVector 7 encodeExport mod.exports
        , optional (uint32 >> section 8) mod.start
        , sectionVector 9 encodeElement mod.elements
        , if List.isEmpty mod.data then
            Bytes.empty

          else
            section 12 (uint32 (List.length mod.data))
        , sectionVector 10 encodeCode mod.functions
        , sectionVector 11 encodeData mod.data
        , together (List.map encodeCustom mod.custom)
        ]
        |> Bytes.finish addByte initialState


section : Int -> Encoding -> Encoding
section id contents =
    together [ byte id, sized contents ]


sectionVector : Int -> (a -> Encoding) -> List a -> Encoding
sectionVector id encodeItem items =
    if List.isEmpty items then
        Bytes.empty

    else
        section id (vector encodeItem items)


encodeTable : Table -> Encoding
encodeTable { tableType, initializer } =
    case initializer of
        Nothing ->
            Type.encodeTable tableType

        Just instructions ->
            together [ byte 0x40, byte 0, Type.encodeTable tableType, expression instructions ]


encodeGlobalType : GlobalType -> Encoding
encodeGlobalType { value, mutable } =
    together [ Type.encodeValue value, flag mutable ]


encodeGlobal : Global -> Encoding
encodeGlobal { globalType, initializer } =
    together [ encodeGlobalType globalType, expression initializer ]


encodeTag : Int -> Encoding
encodeTag typeIndex =
    together [ byte 0, uint32 typeIndex ]


encodeExternal : (func -> Encoding) -> (table -> Encoding) -> (memory -> Encoding) -> (global -> Encoding) -> (tag -> Encoding) -> External func table memory global tag -> Encoding
encodeExternal func table memory global tag description =
    case description of
        FunctionRef item ->
            together [ byte 0, func item ]

        TableRef item ->
            together [ byte 1, table item ]

        MemoryRef item ->
            together [ byte 2, memory item ]

        GlobalRef item ->
            together [ byte 3, global item ]

        TagRef item ->
            together [ byte 4, tag item ]


encodeImport : Import -> Encoding
encodeImport item =
    together
        [ name item.moduleName
        , name item.name
        , encodeExternal uint32 Type.encodeTable Type.encodeLimits encodeGlobalType encodeTag item.description
        ]


encodeExport : Export -> Encoding
encodeExport item =
    together [ name item.name, encodeExternal uint32 uint32 uint32 uint32 uint32 item.description ]


encodeCode : Function -> Encoding
encodeCode { locals, body } =
    let
        group value groups =
            case groups of
                ( count, previous ) :: rest ->
                    if value == previous then
                        ( count + 1, previous ) :: rest

                    else
                        ( 1, value ) :: groups

                [] ->
                    [ ( 1, value ) ]

        local ( count, value ) =
            together [ uint32 count, Type.encodeValue value ]
    in
    sized (together [ vector local (List.foldr group [] locals), expression body ])


encodeElement : Element -> Encoding
encodeElement { mode, elementType, initializers } =
    let
        values =
            vector expression initializers

        reference =
            Type.encodeRef elementType
    in
    case mode of
        ActiveElement table offset ->
            together [ byte 6, uint32 table, expression offset, reference, values ]

        PassiveElement ->
            together [ byte 5, reference, values ]

        DeclarativeElement ->
            together [ byte 7, reference, values ]


encodeData : Data -> Encoding
encodeData segment =
    let
        payload =
            sized (Bytes.bytes segment.bytes)
    in
    case segment.mode of
        ActiveData 0 offset ->
            together [ byte 0, expression offset, payload ]

        ActiveData memory offset ->
            together [ byte 2, uint32 memory, expression offset, payload ]

        PassiveData ->
            together [ byte 1, payload ]


encodeCustom : CustomSection -> Encoding
encodeCustom custom =
    section 0 (together [ name custom.name, Bytes.bytes custom.bytes ])
