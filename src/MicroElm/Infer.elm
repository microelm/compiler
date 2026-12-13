module MicroElm.Infer exposing (Environment, Signature, applicationKinds, groupSignatures, lambdaKind, letSignatures, localSignature, signature)

import Dict exposing (Dict)
import MicroElm.Bindings as Bindings
import MicroElm.Kind as Kind exposing (Kind(..))
import MicroElm.Parser exposing (Binding, Definition, Expr, Expression(..), Name, Operator(..), Pattern(..))
import Set


type alias Signature =
    { params : List Kind, result : Kind }


type alias State =
    { next : Int
    , solutions : Dict String Kind
    , numbers : List Kind
    , comparisons : List ( Bool, Kind )
    , projections : List Projection
    , appends : List Kind
    }


type alias Projection =
    { base : Kind, field : String, result : Kind }


initial : State
initial =
    { next = 0, solutions = Dict.empty, numbers = [], comparisons = [], projections = [], appends = [] }


type alias Infer a =
    State -> Maybe ( a, State )


type alias Environment =
    { locals : Dict String Kind
    , global : Name -> Maybe Signature
    , constructor : Name -> Maybe Signature
    }


{-| Infer a signature in a fresh context. Unsolved variables become the parameters
of the signature, which the caller instantiates independently at every call.
-}
signature : Bool -> Environment -> Definition -> Maybe Signature
signature generalize outer definition =
    collect (always fresh) definition.params initial
        |> Maybe.andThen
            (\( params, state ) ->
                let
                    environment =
                        { outer | locals = parameterBindings definition.params params }
                in
                (infer environment definition.body |> andThen (\body -> solveConstraints generalize |> after (succeed body))) state
                    |> Maybe.map
                        (\( body, solved ) ->
                            { params = List.map (normalize solved) params, result = normalize solved body }
                        )
            )


localSignature : Environment -> Binding -> Maybe Signature
localSignature outer binding =
    let
        finish : List Kind -> Kind -> () -> Infer Signature
        finish params result _ =
            \state ->
                let
                    scoped : Kind -> Kind
                    scoped kind =
                        normalize state kind
                            |> Kind.mapParameters (\name -> Parameter ("$local" ++ String.fromInt binding.name.span.start ++ ":" ++ name))

                    solved =
                        { params = List.map scoped params, result = scoped result }

                    parameterVariables =
                        List.foldl (\child knownNames -> Set.union (Kind.parameters child) knownNames) Set.empty solved.params

                    resultVariables =
                        Kind.parameters solved.result
                in
                -- Generalize input variables, but require the result to be fixed by the body or inputs.
                if Set.isEmpty (Set.diff resultVariables parameterVariables) && List.all (Kind.rigidify >> Kind.isResolved) (solved.result :: solved.params) then
                    succeed solved state

                else
                    Nothing

        solve : List Kind -> Infer Signature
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
                            |> after solveDeferred
                            |> andThen (finish params result)
                    )
    in
    (collect (always fresh) binding.params |> andThen solve) initial
        |> Maybe.map Tuple.first


{-| Recover closed layouts from uses in the same let. This is a checking fallback,
not the generalization pass: only fully solved helper signatures go back to lowering.
-}
letSignatures : Environment -> Kind -> Dict String Signature -> List Binding -> Expr -> Maybe (Dict String Signature)
letSignatures outer expected annotated bindings body =
    let
        declare : Binding -> Infer ( String, Signature )
        declare binding =
            case Dict.get binding.name.text annotated of
                Just known ->
                    succeed ( binding.name.text, known )

                Nothing ->
                    collect (always fresh) binding.params
                        |> andThen (\params -> fresh |> andThen (\result -> succeed ( binding.name.text, { params = params, result = result } )))

        check : Environment -> Signature -> Binding -> Infer Environment
        check scope signature_ binding =
            let
                local =
                    parameterBindings binding.params signature_.params
            in
            infer { scope | locals = Dict.union local scope.locals } binding.value
                |> andThen (unify signature_.result)
                |> after (succeed scope)

        solve : List ( String, Signature ) -> Infer (Dict String Signature)
        solve predeclared =
            let
                entries =
                    Dict.fromList predeclared

                withFunctions =
                    { outer | locals = Dict.union (Dict.map (\_ item -> Function item.params item.result) entries) outer.locals }

                initialize : Binding -> Environment -> Infer Environment
                initialize binding scope =
                    case Dict.get binding.name.text entries of
                        Just provisional ->
                            check scope provisional binding

                        Nothing ->
                            inferValueBinding (Dict.get binding.name.text annotated) binding scope

                collectSolved : Infer (Dict String Signature)
                collectSolved state =
                    let
                        finish : ( String, Signature ) -> Maybe ( String, Signature )
                        finish ( name, provisional ) =
                            let
                                item =
                                    { params = List.map (normalize state) provisional.params, result = normalize state provisional.result }
                            in
                            if not (Dict.member name annotated) && List.all Kind.isResolved (item.result :: item.params) then
                                Just ( name, item )

                            else
                                Nothing
                    in
                    succeed (List.filterMap finish predeclared |> Dict.fromList) state
            in
            List.foldl (\binding -> andThen (initialize binding)) (succeed withFunctions) bindings
                |> andThen (\scope -> infer scope body)
                |> andThen
                    (\actual ->
                        if Kind.isResolved expected then
                            unify expected actual

                        else
                            succeed ()
                    )
                |> after solveDeferred
                |> after collectSolved
    in
    (collect declare (List.filter (.params >> List.isEmpty >> not) bindings) |> andThen solve) initial
        |> Maybe.map Tuple.first


{-| Check pending top-level signatures together, so sibling calls can constrain
closed record layouts. Known functions still instantiate separately at each call.
-}
groupSignatures : Environment -> List Definition -> List ( Definition, Signature ) -> Dict String Signature
groupSignatures outer pending callers =
    let
        declare : Definition -> Infer ( Definition, Signature )
        declare definition =
            collect (always fresh) definition.params
                |> andThen (\params -> fresh |> andThen (\result -> succeed ( definition, { params = params, result = result } )))

        solve : List ( Definition, Signature ) -> Infer (Dict String Signature)
        solve entries =
            let
                local : ( Definition, Signature ) -> ( String, Kind )
                local ( definition, item ) =
                    ( definition.name.text
                    , if List.isEmpty item.params then
                        item.result

                      else
                        Function item.params item.result
                    )

                scope =
                    { outer | locals = Dict.union (Dict.fromList (List.map local entries)) outer.locals }

                check : ( Definition, Signature ) -> Infer ()
                check ( definition, item ) =
                    \state ->
                        let
                            env =
                                { scope | locals = Dict.union (parameterBindings definition.params item.params) scope.locals }
                        in
                        -- An expression outside the inference subset contributes no constraints;
                        -- lowering still checks every declaration against its published type.
                        Just (Maybe.withDefault ( (), state ) (inferAs env item.result definition.body state))

                collectSolved : Infer (Dict String Signature)
                collectSolved state =
                    let
                        finish : ( Definition, Signature ) -> Maybe ( String, Signature )
                        finish ( definition, item ) =
                            let
                                params =
                                    List.map (normalize state >> Kind.generalize) item.params

                                result =
                                    Kind.generalize (normalize state item.result)

                                inputs =
                                    List.foldl (\child knownNames -> Set.union (Kind.parameters child) knownNames) Set.empty params

                                outputs =
                                    Kind.parameters result
                            in
                            -- Do not publish a function that still has an unconstrained output.
                            if Set.isEmpty (Set.diff outputs inputs) && List.all (Kind.rigidify >> Kind.isResolved) (result :: params) then
                                Just ( definition.name.text, { params = params, result = result } )

                            else
                                Nothing
                    in
                    succeed (List.filterMap finish entries |> Dict.fromList) state
            in
            collect check (entries ++ callers)
                |> after solveDeferred
                |> after collectSolved
    in
    (collect declare pending |> andThen solve) initial
        |> Maybe.map Tuple.first
        |> Maybe.withDefault Dict.empty


applicationKinds : Environment -> Kind -> List Name -> Expr -> List Expr -> Maybe (List Kind)
applicationKinds env expected params body args =
    let
        finish : List Kind -> () -> Infer (List Kind)
        finish kinds _ =
            \state ->
                let
                    known =
                        List.map (normalize state) kinds
                in
                if List.all Kind.isResolved known then
                    succeed known state

                else
                    Nothing

        solve : List Kind -> Infer (List Kind)
        solve kinds =
            let
                local =
                    { env | locals = Dict.union (parameterBindings params kinds) env.locals }

                result =
                    if Kind.isResolved expected then
                        inferAs local expected body

                    else
                        infer local body |> after (succeed ())
            in
            result
                |> after solveDeferred
                |> andThen (finish kinds)
    in
    (collect (infer env) args |> andThen solve) initial |> Maybe.map Tuple.first


lambdaKind : Environment -> List Kind -> Kind -> List Name -> Expr -> Maybe Kind
lambdaKind outer templateParams templateResult names body =
    let
        hydrate : Kind -> Infer Kind
        hydrate kind =
            case kind of
                Unresolved ->
                    fresh

                Custom owner args ->
                    collect hydrate args |> andThen (Custom owner >> succeed)

                Record fields ->
                    collect (\( field, value ) -> hydrate value |> andThen (Tuple.pair field >> succeed)) (Dict.toList fields)
                        |> andThen (Dict.fromList >> Record >> succeed)

                Function params result ->
                    collect hydrate params |> andThen (\args -> hydrate result |> andThen (Function args >> succeed))

                _ ->
                    succeed kind

        finish : List Kind -> Kind -> () -> Infer Kind
        finish params result _ =
            \state ->
                let
                    known =
                        normalize state (Function params result)
                in
                if Kind.isResolved known then
                    succeed known state

                else
                    Nothing

        check : List Kind -> Kind -> Infer Kind
        check params result =
            let
                env =
                    { outer | locals = Dict.union (parameterBindings names params) outer.locals }

                bodyResult =
                    case List.drop (List.length names) params of
                        [] ->
                            result

                        remaining ->
                            Function remaining result
            in
            inferAs env bodyResult body
                |> after solveDeferred
                |> andThen (finish params result)
    in
    if List.length names <= List.length templateParams then
        (collect hydrate templateParams |> andThen (\params -> hydrate templateResult |> andThen (check params))) initial
            |> Maybe.map Tuple.first

    else
        Nothing


parameterBindings : List Name -> List Kind -> Dict String Kind
parameterBindings names params =
    List.map2 (\name kind -> ( name.text, kind )) names params |> Dict.fromList


infer : Environment -> Expr -> Infer Kind
infer env expr =
    case expr.node of
        FloatLiteral _ ->
            succeed Floating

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

                        ( True, [] ) ->
                            fresh
                                |> andThen (\record -> projectField (String.dropLeft 1 name.text) record |> andThen (Function [ record ] >> succeed))

                        _ ->
                            case env.global name of
                                Just target ->
                                    inferCall env target args

                                Nothing ->
                                    fail

        Invoke callee args ->
            case callee.node of
                Lambda _ params body ->
                    if List.length params == List.length args then
                        collect (infer env) args
                            |> andThen (\kinds -> infer { env | locals = Dict.union (parameterBindings params kinds) env.locals } body)

                    else
                        fail

                _ ->
                    infer env callee |> andThen (\kind -> inferApplied env kind args)

        Lambda _ params body ->
            collect (always fresh) params
                |> andThen
                    (\kinds ->
                        infer { env | locals = Dict.union (parameterBindings params kinds) env.locals } body
                            |> andThen (Function kinds >> succeed)
                    )

        Compose forward left right ->
            let
                ( first, second ) =
                    if forward then
                        ( left, right )

                    else
                        ( right, left )
            in
            fresh
                |> andThen
                    (\input ->
                        fresh
                            |> andThen
                                (\middle ->
                                    fresh
                                        |> andThen
                                            (\output ->
                                                inferAs env (Function [ input ] middle) first
                                                    |> after (inferAs env (Function [ middle ] output) second)
                                                    |> after (succeed (Function [ input ] output))
                                            )
                                )
                    )

        Negate value ->
            infer env value |> andThen requireNumber

        Binary operator left right ->
            let
                operands : Kind -> Infer Kind
                operands kind =
                    inferAs env kind left
                        |> after (inferAs env kind right)
                        |> after (succeed kind)

                numeric : () -> Infer Kind
                numeric () =
                    case ( left.node, right.node ) of
                        ( IntLiteral _, _ ) ->
                            infer env right |> andThen requireNumber

                        ( _, IntLiteral _ ) ->
                            infer env left |> andThen requireNumber

                        _ ->
                            infer env left
                                |> andThen
                                    (\kind ->
                                        inferAs env kind right |> after (requireNumber kind)
                                    )
            in
            case operator of
                And ->
                    operands Boolean

                Or ->
                    operands Boolean

                Add ->
                    numeric ()

                Subtract ->
                    numeric ()

                Multiply ->
                    numeric ()

                Power ->
                    numeric ()

                Divide ->
                    operands Integer

                FloatDivide ->
                    operands Floating

                _ ->
                    infer env left
                        |> andThen
                            (\first ->
                                infer env right
                                    |> andThen (unify first)
                                    |> andThen
                                        (\_ ->
                                            if operator == Append then
                                                requireAppend first

                                            else
                                                inferComparison operator first
                                        )
                            )

        If condition yes no ->
            infer env condition
                |> andThen (unify Boolean)
                |> after (infer env yes)
                |> andThen
                    (\left ->
                        infer env no
                            |> andThen (unify left)
                            |> after (succeed left)
                    )

        RecordExpr Nothing fields ->
            collect
                (\( field, value ) -> infer env value |> andThen (Tuple.pair field.text >> succeed))
                fields
                |> andThen (Dict.fromList >> Record >> succeed)

        RecordExpr (Just name) fields ->
            infer env { node = Apply name [], span = name.span }
                |> andThen
                    (\base ->
                        collect
                            (\( field, value ) ->
                                projectField field.text base |> andThen (\kind -> inferAs env kind value)
                            )
                            fields
                            |> after (succeed base)
                    )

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
                                        |> after (succeed result)
                                )
                    )

        Let [] bindings body ->
            inferLet env bindings body

        -- shortcut: local functions inside this expression still need contextual checking during lowering.
        _ ->
            fail


inferComparison : Operator -> Kind -> Infer Kind
inferComparison operator kind =
    requireComparison (operator == Equal || operator == NotEqual) kind
        |> after (succeed Boolean)


requireComparison : Bool -> Kind -> Infer ()
requireComparison allowBool kind =
    \state ->
        Just ( (), { state | comparisons = ( allowBool, kind ) :: state.comparisons } )


requireNumber : Kind -> Infer Kind
requireNumber kind =
    \state ->
        case normalize state kind of
            Parameter _ ->
                Just ( kind, { state | numbers = kind :: state.numbers } )

            resolved ->
                if resolved == Integer || resolved == Floating || Kind.isNumberVariable resolved then
                    Just ( resolved, state )

                else
                    Nothing


solveDeferred : Infer ()
solveDeferred =
    solveConstraints False


solveConstraints : Bool -> Infer ()
solveConstraints generalize =
    solveProjections generalize
        |> after (solveAppends generalize)
        |> after (solveNumbers generalize)
        |> after (solveComparisons generalize)


-- Defer defaulting until other uses have had a chance to require Float.
-- Non-entry top-level helpers can pass numeric evidence through the existing
-- number calling convention; concrete ABI exports still default to Int.
solveNumbers : Bool -> Infer ()
solveNumbers generalize state =
    let
        check : Kind -> Infer ()
        check kind =
            \current ->
                case normalize current kind of
                    Parameter name ->
                        if not generalize then
                            unify kind Integer current

                        else if Kind.isNumberName name then
                            succeed () current

                        else
                            unify kind (Parameter ("number" ++ name)) current

                    resolved ->
                        (requireNumber resolved |> after (succeed ())) current
    in
    (collect check state.numbers |> after (succeed ())) state


requireAppend : Kind -> Infer Kind
requireAppend kind =
    \state -> Just ( kind, { state | appends = kind :: state.appends } )


solveAppends : Bool -> Infer ()
solveAppends generalize state =
    let
        check kind =
            \current ->
                case normalize current kind of
                    Text ->
                        succeed () current

                    Custom "List" [ _ ] ->
                        succeed () current

                    Parameter name ->
                        if not generalize then
                            unify Text kind current

                        else if Kind.isAppendableName name then
                            succeed () current

                        else if List.any (\( equality, other ) -> not equality && normalize current other == Parameter name) state.comparisons then
                            unify kind (Parameter ("compappend" ++ name)) current

                        else
                            unify kind (Parameter ("appendable" ++ name)) current

                    _ ->
                        Nothing
    in
    (collect check state.appends |> after (succeed ())) state


solveProjections : Bool -> Infer ()
solveProjections generalize state =
    let
        -- Leave concrete sibling constraints first refusal. Only unresolved
        -- projections in a generalized signature introduce a fresh row tail.
        extend : Projection -> Kind -> Infer ()
        extend projection tail =
            fresh |> andThen (\rest -> unify tail (OpenRecord rest (Dict.singleton projection.field projection.result)))

        resolve : Projection -> Infer ()
        resolve projection =
            \current ->
                case normalize current projection.base of
                    Parameter _ ->
                        extend projection projection.base current

                    OpenRecord tail fields ->
                        case Dict.get projection.field fields of
                            Just kind ->
                                unify kind projection.result current

                            Nothing ->
                                extend projection tail current

                    Record fields ->
                        Dict.get projection.field fields |> Maybe.andThen (\kind -> unify kind projection.result current)

                    _ ->
                        Nothing

        pass pending delayed solved current =
            case pending of
                [] ->
                    if List.isEmpty delayed then
                        succeed () current

                    else if solved then
                        pass (List.reverse delayed) [] False current

                    else if generalize then
                        (collect resolve delayed |> after (succeed ())) current

                    else
                        Nothing

                projection :: rest ->
                    case normalize current projection.base of
                        Parameter _ ->
                            pass rest (projection :: delayed) solved current

                        _ ->
                            resolve projection current
                                |> Maybe.andThen (\( _, updated ) -> pass rest delayed True updated)
    in
    pass (List.reverse state.projections) [] False state


solveComparisons : Bool -> Infer ()
solveComparisons generalize state =
    let
        structural kind =
            case kind of
                Rigid _ ->
                    True

                Boolean ->
                    True

                Unit ->
                    True

                Custom _ _ ->
                    True

                Record _ ->
                    True

                _ ->
                    False

        check ( equality, kind ) =
            \current ->
                case normalize current kind of
                    Parameter name ->
                        if Kind.isNumberName name || Kind.isComparableName name then
                            succeed () current

                        else if generalize then
                            if equality then
                                succeed () current

                            else
                                unify kind (Parameter ("comparable" ++ name)) current

                        else
                            unify Integer kind current

                    resolved ->
                        if resolved == Floating || Kind.comparable resolved || (equality && structural resolved) then
                            succeed () current

                        else
                            Nothing
    in
    (collect check (List.reverse state.comparisons) |> after (succeed ())) state


inferLet : Environment -> List Binding -> Expr -> Infer Kind
inferLet env bindings body =
    let
        byName =
            List.concatMap (\binding -> List.map (\name -> ( name.text, binding )) (Bindings.bindingNames binding)) bindings
                |> Dict.fromList

        bind : Binding -> Environment -> Infer Environment
        bind binding scope =
            if List.isEmpty binding.params then
                inferValueBinding Nothing binding scope

            else
                let
                    name =
                        binding.name.text

                    check params result =
                        let
                            kind =
                                Function params result

                            nested =
                                Dict.insert name kind scope.locals
                        in
                        inferAs { scope | locals = Dict.union (parameterBindings binding.params params) nested } result binding.value
                            |> after (succeed { scope | locals = nested })

                    -- Independent bindings can be instantiated afresh at each use.
                    -- Captures must instead share the enclosing inference variables.
                    independent =
                        if List.any (\ref -> Dict.member ref.text scope.locals) (Bindings.free binding.params binding.value) then
                            Nothing

                        else
                            localSignature { scope | locals = Dict.empty } binding
                in
                case independent of
                    Just scheme ->
                        succeed
                            { scope
                                | global =
                                    \ref ->
                                        if ref.text == name then
                                            Just scheme

                                        else
                                            scope.global ref
                            }

                    Nothing ->
                        collect (always fresh) binding.params
                            |> andThen (\params -> fresh |> andThen (check params))
    in
    case Bindings.order byName bindings of
        Ok ordered ->
            List.foldl (\binding -> andThen (bind binding)) (succeed env) ordered
                |> andThen (\scope -> infer scope body)

        Err _ ->
            fail


inferValueBinding : Maybe Signature -> Binding -> Environment -> Infer Environment
inferValueBinding annotation binding env =
    let
        bind kind =
            case binding.pattern of
                Just pattern ->
                    inferPattern env kind pattern

                Nothing ->
                    succeed (Dict.singleton binding.name.text kind)

        check actual =
            case annotation of
                Just known ->
                    unify known.result actual |> after (succeed known.result)

                Nothing ->
                    succeed actual
    in
    infer env binding.value
        |> andThen check
        |> andThen bind
        |> andThen (\locals -> succeed { env | locals = Dict.union locals env.locals })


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
                                        |> after (collect (\( fieldKind, child ) -> inferPattern env fieldKind child) (List.map2 Tuple.pair signature_.params fields))
                                        |> andThen (List.foldl Dict.union Dict.empty >> succeed)
                                )

                    else
                        fail

                Nothing ->
                    fail

        IntPattern _ _ ->
            unify Integer kind |> after (succeed Dict.empty)

        CharPattern _ _ ->
            unify Character kind |> after (succeed Dict.empty)

        TextPattern _ _ ->
            unify Text kind |> after (succeed Dict.empty)

        BoolPattern _ _ ->
            unify Boolean kind |> after (succeed Dict.empty)

        RecordPattern _ names ->
            collect (\name -> projectField name.text kind |> andThen (Tuple.pair name.text >> succeed)) names
                |> andThen (Dict.fromList >> succeed)


inferField : Environment -> Expr -> String -> Infer Kind
inferField env base field =
    infer env base |> andThen (projectField field)


projectField : String -> Kind -> Infer Kind
projectField field kind =
    \state ->
        case normalize state kind of
            Record fields ->
                Dict.get field fields |> Maybe.map (\found -> ( found, state ))

            OpenRecord tail fields ->
                case Dict.get field fields of
                    Just found ->
                        Just ( found, state )

                    Nothing ->
                        projectField field tail state

            Parameter _ ->
                (fresh
                    |> andThen
                        (\result -> \current ->
                            Just ( result, { current | projections = { base = kind, field = field, result = result } :: current.projections } )
                        )
                ) state

            _ ->
                Nothing


inferCall : Environment -> Signature -> List Expr -> Infer Kind
inferCall env target args =
    instantiateSignature target
        |> andThen (\instance -> applySignature env instance args)


instantiateSignature : Signature -> Infer Signature
instantiateSignature target =
    let
        names =
            List.foldl (\child knownNames -> Set.union (Kind.parameters child) knownNames) Set.empty (target.result :: target.params) |> Set.toList
    in
    collect (always fresh) names
        |> andThen
            (\variables ->
                let
                    substitutions =
                        Dict.fromList (List.map2 Tuple.pair names variables)

                    instantiate =
                        Kind.instantiate substitutions

                    instance_ =
                        { params = List.map instantiate target.params, result = instantiate target.result }
                in
                Dict.toList substitutions
                    |> List.filter (Tuple.first >> Kind.isComparableName)
                    |> collect (Tuple.second >> requireComparison False)
                    |> after (collect (Tuple.second >> requireAppend) (List.filter (Tuple.first >> Kind.isAppendableName) (Dict.toList substitutions)))
                    |> after (collect (Tuple.second >> requireNumber) (List.filter (Tuple.first >> Kind.isNumberName) (Dict.toList substitutions)))
                    |> after (succeed instance_)
            )


inferApplied : Environment -> Kind -> List Expr -> Infer Kind
inferApplied env kind args =
    \state ->
        if List.isEmpty args then
            succeed kind state

        else
            case normalize state kind of
                Function params result ->
                    applySignature env { params = params, result = result } args state

                Parameter _ ->
                    (collect (infer env) args
                        |> andThen (\params -> fresh |> andThen (\result -> unify kind (Function params result) |> after (succeed result)))
                    ) state

                _ ->
                    Nothing


applySignature : Environment -> Signature -> List Expr -> Infer Kind
applySignature env target args =
    let
        check ( template, arg ) =
            inferAs env template arg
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


inferAs : Environment -> Kind -> Expr -> Infer ()
inferAs env expected expr =
    \state ->
        case ( normalize state expected, expr.node ) of
            ( Floating, IntLiteral _ ) ->
                succeed () state

            ( Floating, Negate value ) ->
                inferAs env Floating value state

            ( Floating, Binary operator left right ) ->
                if List.member operator [ Add, Subtract, Multiply, Power ] then
                    (inferAs env Floating left |> after (inferAs env Floating right)) state

                else
                    (infer env expr |> andThen (unify expected)) state

            _ ->
                (infer env expr |> andThen (unify expected)) state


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
unify left right =
    \state ->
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

            matchFields required actual =
                let
                    check ( field, kind ) =
                        case Dict.get field actual of
                            Just found ->
                                unify kind found

                            Nothing ->
                                fail
                in
                collect check (Dict.toList required)

            matchRow tail required actual =
                (matchFields required actual
                    |> after (unify tail (Record (Dict.diff actual required)))
                ) state

            extend tail fields =
                if Dict.isEmpty fields then
                    tail

                else
                    OpenRecord tail fields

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
                    let
                        width =
                            min (List.length leftParams) (List.length rightParams)

                        split params result =
                            case List.drop width params of
                                [] ->
                                    params ++ [ result ]

                                remaining ->
                                    List.take width params ++ [ Function remaining result ]
                    in
                    if width == 0 then
                        Nothing

                    else
                        children (split leftParams leftResult) (split rightParams rightResult)

                ( OpenRecord first xs, OpenRecord second ys ) ->
                    let
                        common =
                            Dict.intersect xs ys

                        join tail =
                            unify first (extend tail (Dict.diff ys xs))
                                |> after (unify second (extend tail (Dict.diff xs ys)))
                    in
                    (matchFields common ys
                        |> after
                            (if first == second then
                                if Dict.size common == Dict.size xs && Dict.size xs == Dict.size ys then
                                    succeed ()

                                else
                                    fail

                             else
                                fresh |> andThen join
                            )
                    ) state

                ( OpenRecord tail required, Record actual ) ->
                    matchRow tail required actual

                ( Record actual, OpenRecord tail required ) ->
                    matchRow tail required actual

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
succeed value =
    \state ->
        Just ( value, state )


fail : Infer a
fail =
    \_ -> Nothing


andThen : (a -> Infer b) -> Infer a -> Infer b
andThen next step =
    \state ->
        step state |> Maybe.andThen (\( value, updated ) -> next value updated)


after : Infer b -> Infer a -> Infer b
after next =
    andThen (\_ -> next)


collect : (a -> Infer b) -> List a -> Infer (List b)
collect step items =
    \state ->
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
