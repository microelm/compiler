module MicroElm.Bootstrap exposing (run)

{-| One complete compiler request, decoded inside the Wasm transport. The wire
uses decimal-length-prefixed UTF-16 strings; artifact bytes and diagnostics
leave the compiler through the same packed byte buffer.
-}

import MicroElm.Compiler as Compiler
import Wasm.Core.Bytes as Bytes


type alias Source =
    { name : String, source : String }


type alias Request =
    { bootstrap : Bool, prelude : String, trusted : List Source, libraries : List Source, entry : String }


type alias Cursor =
    { input : String, offset : Int, length : Int }


run : String -> List Int
run wire =
    case decode wire of
        Err _ ->
            [ 2 ]

        Ok request ->
            let
                compile =
                    if request.bootstrap then
                        Compiler.compileBootstrapWithModules

                    else
                        Compiler.compileWithModules
            in
            case compile { prelude = request.prelude, modules = request.trusted } request.libraries request.entry of
                Ok artifact ->
                    0 :: artifact.bytes

                Err error ->
                    diagnostic error


decode : String -> Result String Request
decode wire =
    let
        cursor =
            { input = wire, offset = 0, length = String.length wire }
    in
    readCount cursor
        |> Result.andThen
            (\( version, afterVersion ) ->
                if version == 1 then
                    readCount afterVersion

                else
                    Err "Unsupported request version"
            )
        |> Result.andThen
            (\( mode, afterMode ) ->
                if mode == 0 || mode == 1 then
                    decodeBody (mode == 1) afterMode

                else
                    Err "Unsupported compilation profile"
            )


decodeBody : Bool -> Cursor -> Result String Request
decodeBody bootstrap cursor =
    readText cursor
        |> Result.andThen
            (\( prelude, afterPrelude ) ->
                readSources afterPrelude
                    |> Result.andThen
                        (\( trusted, afterTrusted ) ->
                            readSources afterTrusted
                                |> Result.andThen
                                    (\( libraries, afterLibraries ) ->
                                        readText afterLibraries
                                            |> Result.andThen
                                                (\( entry, end ) ->
                                                    if end.offset == end.length then
                                                        Ok { bootstrap = bootstrap, prelude = prelude, trusted = trusted, libraries = libraries, entry = entry }

                                                    else
                                                        Err "Trailing request input"
                                                )
                                    )
                        )
            )


readSources : Cursor -> Result String ( List Source, Cursor )
readSources cursor =
    readCount cursor |> Result.andThen (\( count, rest ) -> collectSources count [] rest)


collectSources : Int -> List Source -> Cursor -> Result String ( List Source, Cursor )
collectSources remaining sources cursor =
    if remaining == 0 then
        Ok ( List.reverse sources, cursor )

    else
        case readText cursor of
            Err nameProblem ->
                Err nameProblem

            Ok ( name, afterName ) ->
                case readText afterName of
                    Err sourceProblem ->
                        Err sourceProblem

                    Ok ( code, afterSource ) ->
                        collectSources (remaining - 1) ({ name = name, source = code } :: sources) afterSource


readText : Cursor -> Result String ( String, Cursor )
readText cursor =
    readCount cursor
        |> Result.andThen
            (\( width, start ) ->
                if width <= start.length - start.offset then
                    let
                        finish =
                            start.offset + width
                    in
                    Ok ( String.slice start.offset finish start.input, { start | offset = finish } )

                else
                    Err "Truncated request text"
            )


readCount : Cursor -> Result String ( Int, Cursor )
readCount cursor =
    readDigits 0 False cursor


readDigits : Int -> Bool -> Cursor -> Result String ( Int, Cursor )
readDigits count nonempty cursor =
    if cursor.offset >= cursor.length then
        Err "Truncated request length"

    else
        let
            next =
                { cursor | offset = cursor.offset + 1 }
        in
        case String.toList (String.slice cursor.offset next.offset cursor.input) of
            [ ':' ] ->
                if nonempty then
                    Ok ( count, next )

                else
                    Err "Missing request length"

            [ char ] ->
                let
                    digit =
                        Char.toCode char - 48
                in
                if digit < 0 || digit > 9 || count > 214748364 then
                    Err "Invalid request length"

                else
                    readDigits (count * 10 + digit) True next

            _ ->
                Err "Invalid request length"


diagnostic : Compiler.Error -> List Int
diagnostic error =
    let
        position offset =
            offset
                |> Maybe.map (\index -> index + 1)
                |> Maybe.withDefault 0
                |> Bytes.uint32
    in
    Bytes.together
        [ Bytes.byte 1
        , Bytes.name error.stage
        , position error.offset
        , position error.endOffset
        , Bytes.name error.message
        ]
        |> Bytes.finish (::) []
        |> Result.map List.reverse
        |> Result.withDefault [ 2 ]
