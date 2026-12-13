port module ParserOracle exposing (main)

import Parsing


port results : List ( Int, Int, Int ) -> Cmd msg


main : Program (List String) () Never
main =
    Platform.worker
        { init = \inputs -> ( (), results (List.map parse inputs) )
        , update = \msg _ -> never msg
        , subscriptions = \_ -> Sub.none
        }


parse : String -> ( Int, Int, Int )
parse text =
    ( Parsing.total text, Parsing.locate text, Parsing.advanced text )
