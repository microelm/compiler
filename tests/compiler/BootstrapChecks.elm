port module BootstrapChecks exposing (main)

import MicroElm.Bootstrap as Bootstrap
import Platform


port bootstrapReport : List Int -> Cmd msg


main : Program String () Never
main =
    Platform.worker
        { init = \wire -> ( (), bootstrapReport (Bootstrap.run wire) )
        , update = \message _ -> never message
        , subscriptions = \_ -> Sub.none
        }
