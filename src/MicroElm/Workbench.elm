port module MicroElm.Workbench exposing (main)

import MicroElm.Compiler as Compiler


port compileSource : (String -> msg) -> Sub msg


type alias ModuleRequest =
    { entry : String, modules : List { name : String, source : String } }


port compileModules : (ModuleRequest -> msg) -> Sub msg


port compileBootstrapModules : (ModuleRequest -> msg) -> Sub msg


port compiled : { bytes : List Int, exports : List Compiler.FunctionExport, error : Maybe Compiler.Error } -> Cmd msg


type Msg
    = CompileSource String
    | CompileModules ModuleRequest
    | CompileBootstrapModules ModuleRequest


main : Program Compiler.CoreSources Compiler.CoreSources Msg
main =
    Platform.worker
        { init = \core -> ( core, Cmd.none )
        , subscriptions = \_ -> Sub.batch [ compileSource CompileSource, compileModules CompileModules, compileBootstrapModules CompileBootstrapModules ]
        , update = \msg core -> ( core, update core msg )
        }


update : Compiler.CoreSources -> Msg -> Cmd msg
update core msg =
    let
        result =
            case msg of
                CompileSource source ->
                    Compiler.compile core source

                CompileModules request ->
                    Compiler.compileWithModules core request.modules request.entry

                CompileBootstrapModules request ->
                    Compiler.compileBootstrapWithModules core request.modules request.entry
    in
    case result of
        Ok artifact ->
            compiled { bytes = artifact.bytes, exports = artifact.exports, error = Nothing }

        Err error ->
            compiled { bytes = [], exports = [], error = Just error }
