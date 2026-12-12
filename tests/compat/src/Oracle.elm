port module Oracle exposing (main)

import Example


port results : List ( Int, Int, Int ) -> Cmd msg


main : Program (List Int) () Never
main =
    Platform.worker
        { init = \inputs -> ( (), results (List.map (\n -> ( n, Example.score n, Example.rank n )) inputs) )
        , update = \msg _ -> never msg
        , subscriptions = \_ -> Sub.none
        }
