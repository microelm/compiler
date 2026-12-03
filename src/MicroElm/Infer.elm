module MicroElm.Infer exposing (Environment, Signature, localSignature, signature)

import Dict exposing (Dict)
import MicroElm.Bindings as Bindings
import MicroElm.Kind as Kind exposing (Kind(..))
import MicroElm.Parser exposing (Binding, Definition, Expr, Expression(..), Name, Operator(..), Pattern(..))
import Set


type alias Signature =
    { params : List Kind, result : Kind }


type alias State =
    { next : Int, solutions : Dict String Kind }


type alias Infer a =
    State -> Maybe ( a, State )


type alias Environment =
    { locals : Dict String Kind, global : Name -> Maybe Signature, constructor : Name -> Maybe Signature }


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
                        { locals = parameterBindings definition.params params
                        , global = global
                        , constructor = always Nothing
                        }
                in
                infer environment definition.body state
                    |> Maybe.map
                        (\( body, solved ) ->
                            { params = List.map (normalize solved) params, result = normalize solved body }
                        )
            )


localSignature : Environment -> Binding -> Maybe Signature
localSignature outer binding =
    let
        solve params =
            fresh
                |> andThen
                    (\result ->
                        let
                            locals =
                                Dict.insert binding.name.text (Function params result) (parameterBindings binding.params params)

                            env =
                                { outer | locals = Dict.union locals outer.locals }
                        in
                        infer env binding.value
                            |> andThen (unify result)
                            |> andThen
                                (\_ state ->
                                    let
                                        scoped kind =
                                            normalize state kind
                                                |> Kind.mapParameters (\name -> Parameter ("$local" ++ String.fromInt binding.name.span.start ++ ":" ++ name))

                                        solved =
                                            { params = List.map scoped params, result = scoped result }

                                        parameterVariables =
                                            List.foldl (Kind.parameters >> Set.union) Set.empty solved.params

                                        resultVariables =
                                            Kind.parameters solved.result
                                    in
                                    -- Generalize input variables, but require the result to be fixed by the body or inputs.
                                    if Set.isEmpty (Set.diff resultVariables parameterVariables) && List.all (Kind.rigidify >> Kind.isResolved) (solved.result :: solved.params) then
                                        succeed solved state

                                    else
                                        Nothing
                                )
                    )
    in
    (collect (always fresh) binding.params |> andThen solve) { next = 0, solutions = Dict.empty }
        |> Maybe.map Tuple.first


parameterBindings : List Name -> List Kind -> Dict String Kind
parameterBindings names params =
    List.map2 (\name kind -> ( name.text, kind )) names params |> Dict.fromList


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
            case Dict.get name.text env.locals of
                Just param ->
                    inferApplied env param args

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

        Invoke callee args ->
            infer env callee |> andThen (\kind -> inferApplied env kind args)

        Binary operator left right ->
            let
                operand =
                    case operator of
                        And ->
                            Just Boolean

                        Or ->
                            Just Boolean

                        Add ->
                            Just Integer

                        Subtract ->
                            Just Integer

                        Multiply ->
                            Just Integer

                        Divide ->
                            Just Integer

                        Append ->
                            Just Text

                        _ ->
                            Nothing
            in
            case operand of
                Just kind ->
                    infer env left
                        |> andThen (unify kind)
                        |> andThen (\_ -> infer env right)
                        |> andThen (unify kind)
                        |> andThen (\_ -> succeed kind)

                Nothing ->
                    infer env left
                        |> andThen
                            (\first ->
                                infer env right
                                    |> andThen (unify first)
                                    |> andThen (\_ -> inferComparison operator first)
                            )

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

        Case subject arms ->
            infer env subject
                |> andThen
                    (\kind ->
                        fresh
                            |> andThen
                                (\result ->
                                    collect
                                        (\arm ->
                                            inferPattern env kind arm.pattern
                                                |> andThen (\locals -> infer { env | locals = Dict.union locals env.locals } arm.body)
                                                |> andThen (unify result)
                                        )
                                        arms
                                        |> andThen (\_ -> succeed result)
                                )
                    )

        Let [] bindings body ->
            inferLet env bindings body

        -- shortcut: annotated lets, record updates, and standalone lambdas still require checking context.
        _ ->
            fail


inferComparison : Operator -> Kind -> Infer Kind
inferComparison operator kind state =
    let
        resolved =
            normalize state kind
    in
    case resolved of
        Parameter _ ->
            -- shortcut: infer constrained metavariables instead of defaulting unknown operands to Int.
            (unify Integer kind |> andThen (\_ -> succeed Boolean)) state

        _ ->
            if Kind.comparable resolved || (resolved == Boolean && (operator == Equal || operator == NotEqual)) then
                succeed Boolean state

            else
                Nothing


inferLet : Environment -> List Binding -> Expr -> Infer Kind
inferLet env bindings body =
    let
        byName =
            List.map (\binding -> ( binding.name.text, binding )) bindings |> Dict.fromList

        valuesOnly binding =
            List.isEmpty binding.params && binding.pattern == Nothing

        initialize binding current =
            infer current binding.value
                |> andThen (\kind -> succeed { current | locals = Dict.insert binding.name.text kind current.locals })
    in
    if List.all valuesOnly bindings then
        case Bindings.order byName bindings of
            Ok ordered ->
                List.foldl (\binding -> andThen (initialize binding)) (succeed env) ordered
                    |> andThen (\scope -> infer scope body)

            Err _ ->
                fail

    else
        fail


inferPattern : Environment -> Kind -> Pattern -> Infer (Dict String Kind)
inferPattern env kind pattern =
    case pattern of
        Ignore _ ->
            succeed Dict.empty

        Bind name ->
            succeed (Dict.singleton name.text kind)

        Alias inner name ->
            inferPattern env kind inner
                |> andThen (Dict.insert name.text kind >> succeed)

        Match name fields ->
            case env.constructor name of
                Just target ->
                    if List.length target.params == List.length fields then
                        instantiateSignature target
                            |> andThen
                                (\signature_ ->
                                    unify kind signature_.result
                                        |> andThen (\_ -> collect (\( fieldKind, child ) -> inferPattern env fieldKind child) (List.map2 Tuple.pair signature_.params fields))
                                        |> andThen (List.foldl Dict.union Dict.empty >> succeed)
                                )

                    else
                        fail

                Nothing ->
                    fail

        RecordPattern _ _ ->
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
    if (List.isEmpty args && not (List.isEmpty target.params)) || List.any (Kind.parameters >> Set.member "comparable") (target.result :: target.params) then
        fail

    else
        instantiateSignature target
            |> andThen (\instance -> applySignature env instance args)


instantiateSignature : Signature -> Infer Signature
instantiateSignature target =
    let
        names =
            List.foldl (Kind.parameters >> Set.union) Set.empty (target.result :: target.params) |> Set.toList
    in
    collect (always fresh) names
        |> andThen
            (\variables ->
                let
                    instantiate =
                        Kind.instantiate (Dict.fromList (List.map2 Tuple.pair names variables))
                in
                succeed { params = List.map instantiate target.params, result = instantiate target.result }
            )


inferApplied : Environment -> Kind -> List Expr -> Infer Kind
inferApplied env kind args state =
    if List.isEmpty args then
        succeed kind state

    else
        case normalize state kind of
            Function params result ->
                applySignature env { params = params, result = result } args state

            _ ->
                Nothing


applySignature : Environment -> Signature -> List Expr -> Infer Kind
applySignature env target args =
    let
        check ( template, arg ) =
            infer env arg |> andThen (unify template)
    in
    collect check (List.map2 Tuple.pair target.params args)
        |> andThen
            (\_ ->
                case List.drop (List.length args) target.params of
                    [] ->
                        inferApplied env target.result (List.drop (List.length target.params) args)

                    remaining ->
                        succeed (Function remaining target.result)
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
