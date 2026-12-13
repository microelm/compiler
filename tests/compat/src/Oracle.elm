port module Oracle exposing (main)

import Example
import Helpers
import Lists


port results : List (List Int) -> Cmd msg


main : Program (List Int) () Never
main =
    Platform.worker
        { init = \inputs -> ( (), results (List.map (\n -> [ n, Example.score n, Example.rank n, Helpers.score n, Lists.score n ]) inputs) )
        , update = \msg _ -> never msg
        , subscriptions = \_ -> Sub.none
        }
