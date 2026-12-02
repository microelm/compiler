module MicroElm.Infer exposing (Signature, signature)

import Dict exposing (Dict)
import MicroElm.Kind as Kind exposing (Kind(..))
import MicroElm.Parser exposing (Definition, Expr, Expression(..), Name, Operator(..))
import Set


type alias Signature =
    { params : List Kind, result : Kind }


type alias State =
    { next : Int, solutions : Dict String Kind }


type alias Infer a =
    State -> Maybe ( a, State )


type alias Environment =
    { params : Dict String Kind, global : Name -> Maybe Signature }


{-| Infer a signature in a fresh context. Unsolved variables become the parameters
of the signature, which the caller instantiates independently at every call.
-}
signature : (Name -> Maybe Signature) -> Definition -> Maybe Signature
signature global definition =
    collect (always fresh) definition.params { next = 0, solutions = Dict.empty }
        |> Maybe.andThen
            (\( params, state ) ->
                let
                    environment =
                        { params = Dict.fromList (List.map2 (\name kind -> ( name.text, kind )) definition.params params)
                        , global = global
                        }
                in
                infer environment definition.body state
                    |> Maybe.map
                        (\( body, solved ) ->
                            { params = List.map (normalize solved) params, result = normalize solved body }
                        )
            )


infer : Environment -> Expr -> Infer Kind
infer env expr =
    case expr.node of
        IntLiteral _ ->
            succeed Integer

        BoolLiteral _ ->
            succeed Boolean

        StringLiteral _ ->
            succeed Text

        CharLiteral _ ->
            succeed Character

        Apply name args ->
            case Dict.get name.text env.params of
                Just param ->
                    if List.isEmpty args then
                        succeed param

                    else
                        fail

                Nothing ->
                    case ( String.startsWith "." name.text, args ) of
                        ( True, [ base ] ) ->
                            inferField env base (String.dropLeft 1 name.text)

                        _ ->
                            case env.global name of
                                Just target ->
                                    inferCall env target args

                                Nothing ->
                                    fail

        Binary operator left right ->
            let
                ( operand, result ) =
                    case operator of
                        And ->
                            ( Boolean, Boolean )

                        Or ->
                            ( Boolean, Boolean )

                        Add ->
                            ( Integer, Integer )

                        Subtract ->
                            ( Integer, Integer )

                        Multiply ->
                            ( Integer, Integer )

                        Divide ->
                            ( Integer, Integer )

                        Append ->
                            ( Text, Text )

                        _ ->
                            ( Integer, Boolean )
            in
            infer env left
                |> andThen (unify operand)
                |> andThen (\_ -> infer env right)
                |> andThen (unify operand)
                |> andThen (\_ -> succeed result)

        If condition yes no ->
            infer env condition
                |> andThen (unify Boolean)
                |> andThen (\_ -> infer env yes)
                |> andThen
                    (\left ->
                        infer env no
                            |> andThen (unify left)
                            |> andThen (\_ -> succeed left)
                    )

        RecordExpr Nothing fields ->
            collect
                (\( field, value ) -> infer env value |> andThen (Tuple.pair field.text >> succeed))
                fields
                |> andThen (Dict.fromList >> Record >> succeed)

        FieldAccess base field ->
            inferField env base field.text

        -- shortcut: the first pass does not infer case, let, or record updates.
        -- Keep their existing checking rules until inference handles their scopes and constraints.
        _ ->
            fail


inferField : Environment -> Expr -> String -> Infer Kind
inferField env base field =
    infer env base
        |> andThen
            (\kind state ->
                case normalize state kind of
                    Record fields ->
                        Dict.get field fields |> Maybe.map (\found -> ( found, state ))

                    _ ->
                        Nothing
            )


inferCall : Environment -> Signature -> List Expr -> Infer Kind
inferCall env target args =
    if List.length args > List.length target.params || (List.isEmpty args && not (List.isEmpty target.params)) then
        fail

    else
        let
            names =
                List.foldl (Kind.parameters >> Set.union) Set.empty (target.result :: target.params) |> Set.toList

            check ( template, arg ) =
                infer env arg |> andThen (unify template)
        in
        collect (always fresh) names
            |> andThen
                (\variables ->
                    let
                        instantiate =
                            Kind.instantiate (Dict.fromList (List.map2 Tuple.pair names variables))
                    in
                    collect check (List.map2 Tuple.pair (List.map instantiate target.params) args)
                        |> andThen
                            (\_ ->
                                case List.drop (List.length args) target.params of
                                    [] ->
                                        succeed (instantiate target.result)

                                    remaining ->
                                        succeed (Function (List.map instantiate remaining) (instantiate target.result))
                            )
                )


normalize : State -> Kind -> Kind
normalize state =
    Kind.mapParameters
        (\name ->
            case Dict.get name state.solutions of
                Just kind ->
                    normalize state kind

                Nothing ->
                    Parameter name
        )


unify : Kind -> Kind -> Infer ()
unify left right state =
    let
        a =
            normalize state left

        b =
            normalize state right

        bind name kind =
            if Set.member name (Kind.parameters kind) then
                Nothing

            else
                Just ( (), { state | solutions = Dict.insert name kind state.solutions } )

        children leftKinds rightKinds =
            collect (\( x, y ) -> unify x y) (List.map2 Tuple.pair leftKinds rightKinds) state
                |> Maybe.map (Tuple.mapFirst (always ()))
    in
    if a == b then
        succeed () state

    else
        case ( a, b ) of
            ( Parameter name, _ ) ->
                bind name b

            ( _, Parameter name ) ->
                bind name a

            ( Custom name leftKinds, Custom other rightKinds ) ->
                if name == other && List.length leftKinds == List.length rightKinds then
                    children leftKinds rightKinds

                else
                    Nothing

            ( Function leftParams leftResult, Function rightParams rightResult ) ->
                if List.length leftParams == List.length rightParams then
                    children (leftParams ++ [ leftResult ]) (rightParams ++ [ rightResult ])

                else
                    Nothing

            ( Record leftFields, Record rightFields ) ->
                if Dict.keys leftFields == Dict.keys rightFields then
                    children (Dict.values leftFields) (Dict.values rightFields)

                else
                    Nothing

            _ ->
                Nothing


fresh : Infer Kind
fresh state =
    Just ( Parameter ("t" ++ String.fromInt state.next), { state | next = state.next + 1 } )


succeed : a -> Infer a
succeed value state =
    Just ( value, state )


fail : Infer a
fail _ =
    Nothing


andThen : (a -> Infer b) -> Infer a -> Infer b
andThen next step state =
    step state |> Maybe.andThen (\( value, updated ) -> next value updated)


collect : (a -> Infer b) -> List a -> Infer (List b)
collect step items state =
    let
        walk pending reversed current =
            case pending of
                [] ->
                    Just ( List.reverse reversed, current )

                first :: rest ->
                    case step first current of
                        Just ( value, updated ) ->
                            walk rest (value :: reversed) updated

                        Nothing ->
                            Nothing
    in
    walk items [] state
