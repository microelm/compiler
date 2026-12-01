port module PegChecks exposing (main)

import Peg
import Peg.Rule exposing (Rule(..))


port report : List { name : String, passed : Bool } -> Cmd msg


main : Program () () Never
main =
    Platform.worker
        { init = \_ -> ( (), report cases )
        , update = \_ state -> ( state, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }


cases : List { name : String, passed : Bool }
cases =
    let
        check name passed =
            { name = name, passed = passed }
    in
    [ check "lookahead consumes neither input nor state" <|
        parse (Sequence [ PositiveLookahead (Sequence [ MatchLiteral "a", Action "change" ]), MatchLiteral "ab", NegativeLookahead MatchAny ]) "ab"
            == Ok "initial"
    , check "optional rules preserve critical errors" <|
        hasError "action failure" (parse (Optional (Action "fail")) "")
    , check "star stops on empty matches" <|
        hasError "without consuming" (parse (ZeroOrMore (MatchLiteral "")) "")
    , check "plus stops on empty matches" <|
        hasError "without consuming" (parse (OneOrMore (MatchLiteral "")) "")
    , check "negated character classes stop at end-of-input" <|
        parse (Sequence [ ZeroOrMore (MatchNot 'x'), NegativeLookahead MatchAny ]) "abc"
            == Ok "initial"
    , check "ordered choice reports the furthest failure" <|
        case parse (Choice [ Sequence [ MatchLiteral "abc", MatchLiteral "!" ], MatchLiteral "q" ]) "abc?" of
            Err error ->
                error.position == 3 && error.message == "Expected !"

            Ok _ ->
                False
    ]


parse : Rule -> String -> Result Peg.Error String
parse rule =
    Peg.parse [ ( "Start", rule ) ]
        "initial"
        (\name _ _ ->
            if name == "fail" then
                Err "action failure"

            else
                Ok "changed"
        )
        (\_ _ state -> ( True, state ))


hasError : String -> Result Peg.Error a -> Bool
hasError message result =
    case result of
        Err error ->
            String.contains message error.message

        Ok _ ->
            False
