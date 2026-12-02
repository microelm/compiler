port module MicroElm.Workbench exposing (main)

import MicroElm.Compiler as Compiler


port compileSource : (String -> msg) -> Sub msg


port compiled : { bytes : List Int, exports : List Compiler.FunctionExport, error : Maybe Compiler.Error } -> Cmd msg


main : Program Compiler.CoreSources Compiler.CoreSources String
main =
    Platform.worker
        { init = \core -> ( core, Cmd.none )
        , subscriptions = \_ -> compileSource identity
        , update = \source core -> ( core, compile core source )
        }


compile : Compiler.CoreSources -> String -> Cmd msg
compile core source =
    case Compiler.compile core source of
        Ok artifact ->
            compiled { bytes = artifact.bytes, exports = artifact.exports, error = Nothing }

        Err error ->
            compiled { bytes = [], exports = [], error = Just error }
