port module MicroElm.Workbench exposing (main)

import MicroElm.Compiler as Compiler


port compileSource : (String -> msg) -> Sub msg


port compiled : { bytes : List Int, exports : List Compiler.FunctionExport, error : Maybe Compiler.Error } -> Cmd msg


main : Program () () String
main =
    Platform.worker
        { init = \_ -> ( (), Cmd.none )
        , subscriptions = \_ -> compileSource identity
        , update = \source _ -> ( (), compile source )
        }


compile : String -> Cmd msg
compile source =
    case Compiler.compile source of
        Ok artifact ->
            compiled { bytes = artifact.bytes, exports = artifact.exports, error = Nothing }

        Err error ->
            compiled { bytes = [], exports = [], error = Just error }
