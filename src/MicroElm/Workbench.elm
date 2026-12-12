port module MicroElm.Workbench exposing (main)

import MicroElm.Compiler as Compiler
import MicroElm.Parser as Parser


port inspectSource : (String -> msg) -> Sub msg


port inspected : { name : String, imports : List String, error : Maybe String } -> Cmd msg


port compileSource : (String -> msg) -> Sub msg


type alias ModuleRequest =
    { entry : String, modules : List { name : String, source : String } }


port compileModules : (ModuleRequest -> msg) -> Sub msg


port compileBootstrapModules : (ModuleRequest -> msg) -> Sub msg


port compiled : { bytes : List Int, exports : List Compiler.FunctionExport, error : Maybe Compiler.Error } -> Cmd msg


type Msg
    = InspectSource String
    | CompileSource String
    | CompileModules ModuleRequest
    | CompileBootstrapModules ModuleRequest


main : Program Compiler.CoreSources Compiler.CoreSources Msg
main =
    Platform.worker
        { init = \core -> ( core, Cmd.none )
        , subscriptions = \_ -> Sub.batch [ inspectSource InspectSource, compileSource CompileSource, compileModules CompileModules, compileBootstrapModules CompileBootstrapModules ]
        , update = \msg core -> ( core, update core msg )
        }


update : Compiler.CoreSources -> Msg -> Cmd msg
update core msg =
    let
        send result =
            case result of
                Ok artifact ->
                    compiled { bytes = artifact.bytes, exports = artifact.exports, error = Nothing }

                Err error ->
                    compiled { bytes = [], exports = [], error = Just error }
    in
    case msg of
        InspectSource source ->
            case Parser.parse source of
                Ok parsed ->
                    inspected { name = parsed.name.text, imports = List.map (.name >> .text) parsed.imports, error = Nothing }

                Err error ->
                    inspected { name = "", imports = [], error = Just (error.message ++ " at UTF-16 offset " ++ String.fromInt error.position) }
        CompileSource source ->
            send (Compiler.compile core source)

        CompileModules request ->
            send (Compiler.compileWithModules core request.modules request.entry)

        CompileBootstrapModules request ->
            send (Compiler.compileBootstrapWithModules core request.modules request.entry)
