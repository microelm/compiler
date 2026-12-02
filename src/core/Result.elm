module Result exposing (Result(..))


type Result error value
    = Ok value
    | Err error
