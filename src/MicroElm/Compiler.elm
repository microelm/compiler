module MicroElm.Compiler exposing (Artifact, CoreSources, Error, FunctionExport, compile)

import Dict exposing (Dict)
import MicroElm.Bindings as Bindings
import MicroElm.CustomRuntime as CustomRuntime
import MicroElm.Kind as Kind exposing (Kind(..))
import MicroElm.Parser as Parser exposing (Binding, CaseArm, CustomType, Definition, Exports(..), Expr, Expression(..), Name, Operator(..), Source, Span, TypeRef(..))
import MicroElm.Patterns as Patterns exposing (Pattern(..))
import Set exposing (Set)
import Wasm.Core as Core exposing (External(..))
import Wasm.Core.Instruction as Wasm exposing (Instruction)
import Wasm.Core.Type as Type


type alias CoreSources =
    { prelude : String, modules : List { name : String, source : String } }


type alias Error =
    { stage : String, message : String, offset : Maybe Int, endOffset : Maybe Int }


type alias FunctionExport =
    { name : String, parameters : List String }


type alias Artifact =
    { bytes : List Int, exports : List FunctionExport }


type alias Functions =
    Dict String TopFunction


type alias TopFunction =
    { index : Int, definition : Definition, signature : Signature }


type alias Constructor =
    { owner : String, params : List String, tag : Int, fields : List Kind, index : Int }


type alias TypeInfo =
    { arity : Int, constructors : List String }


type alias DataContext =
    { constructors : Dict String Constructor
    , variants : Dict String TypeInfo
    , allocatorIndex : Int
    }


type alias Local =
    { index : Int, kind : Kind }


type alias LocalFunction =
    { index : Int, params : List Kind, kind : Kind, captures : List String }


type alias Scope =
    { locals : Dict String Local
    , localFunctions : Dict String LocalFunction
    , liftIndices : Dict Int Int
    , dataContext : DataContext
    , names : Set String
    , nextSlot : Int
    }


type alias IndexedFunction =
    ( Int, { arity : Int, function : Core.Function } )


type alias Typed =
    { kind : Kind, code : List Instruction, localLimit : Int, lifted : List IndexedFunction }


type alias LetSetup =
    { scope : Scope, reversed : List (List Instruction), localLimit : Int, lifted : List IndexedFunction }


type alias CallTarget =
    { params : List Kind, kind : Kind, prefix : List Instruction, instruction : Instruction }


compile : CoreSources -> String -> Result Error Artifact
compile core source =
    Result.map2 Tuple.pair
        (Parser.parsePrelude core.prelude
            |> Result.mapError (\error -> problem "Core" Nothing ("Prelude.elm: " ++ error.message))
        )
        (Parser.parse source
            |> Result.mapError (\error -> { stage = "Parse", message = error.message, offset = Just error.position, endOffset = Nothing })
        )
        |> Result.andThen
            (\( imports, parsed ) ->
                let
                    modules =
                        List.map (\item -> ( item.name, item.source )) core.modules |> Dict.fromList

                    load parser name =
                        Dict.get name modules
                            |> Result.fromMaybe (coreError name "Module source was not provided")
                            |> Result.andThen (\text -> parser text |> Result.mapError (.message >> coreError name))

                    listModule =
                        if not parsed.usesLists then
                            Ok Nothing

                        else if List.member "List" imports then
                            load Parser.parseCore "List" |> Result.map Just

                        else
                            Err (problem "Compile" Nothing "List syntax and types require a List import in Prelude.elm")

                    dataModules =
                        imports
                            |> List.filter ((/=) "List")
                            |> traverse (\name -> load (Parser.parseCoreData name) name)
                in
                Result.map2 Tuple.pair listModule dataModules
                    |> Result.andThen (\( list, types ) -> lower parsed list types)
            )
        |> Result.andThen
            (\( mod, exports ) ->
                Core.encode mod
                    |> Result.map (\bytes -> { bytes = bytes, exports = exports })
                    |> Result.mapError (problem "Encode" Nothing)
            )


problem : String -> Maybe Span -> String -> Error
problem stage span message =
    { stage = stage, message = message, offset = Maybe.map .start span, endOffset = Maybe.map .end span }


at : Span -> String -> Error
at span =
    problem "Compile" (Just span)


coreError : String -> String -> Error
coreError name message =
    problem "Core" Nothing (name ++ ".elm: " ++ message)


lower : Source -> Maybe Source -> List CustomType -> Result Error ( Core.Module, List FunctionExport )
lower source core importedTypes =
    if List.isEmpty source.definitions then
        Err (problem "Compile" Nothing "Define at least one function or integer value")

    else
        let
            appCount =
                List.length source.definitions

            coreCount =
                core |> Maybe.map (.definitions >> List.length) |> Maybe.withDefault 0

            appLifts =
                localIndices (appCount + coreCount) source

            coreLifts =
                core |> Maybe.map (localIndices (appCount + coreCount + Dict.size appLifts)) |> Maybe.withDefault Dict.empty

            coreTypes =
                (core |> Maybe.map .customTypes |> Maybe.withDefault []) ++ importedTypes

            appTypes =
                source.customTypes ++ List.map builtinTuple source.tuples
        in
        collectDataContext (appCount + coreCount + Dict.size appLifts + Dict.size coreLifts) appTypes coreTypes
            |> Result.andThen
                (\dataContext ->
                    prepareFunctions dataContext 0 source
                        |> Result.andThen
                            (\functions ->
                                selectExports functions source
                                    |> Result.andThen
                                        (\exports ->
                                            lowerCore dataContext coreLifts appCount core
                                                |> Result.andThen
                                                    (\( operators, coreGroups ) ->
                                                        traverse (lowerFunction (Dict.union operators functions) appLifts dataContext) (List.sortBy .index (Dict.values functions))
                                                            |> Result.map (\groups -> assemble dataContext (groups ++ coreGroups) exports)
                                                    )
                                        )
                            )
                )


localIndices : Int -> Source -> Dict Int Int
localIndices start source =
    List.foldl (\definition -> Bindings.localFunctionOffsets definition.body) [] source.definitions
        |> List.reverse
        |> List.indexedMap (\i offset -> ( offset, start + i ))
        |> Dict.fromList


prepareFunctions : DataContext -> Int -> Source -> Result Error Functions
prepareFunctions dataContext start source =
    List.indexedMap (\i definition -> ( definition.name, ( start + i, definition ) )) source.definitions
        |> unique "definition"
        |> Result.andThen
            (\definitions ->
                validateSignatures "signature"
                    isOrdinaryTypeVariable
                    dataContext.variants
                    (\name -> Dict.get name definitions |> Maybe.map (Tuple.second >> .params >> List.length))
                    source.signatures
                    |> Result.map (\annotations -> Dict.map (\_ -> toTopFunction annotations) definitions)
            )


lowerCore : DataContext -> Dict Int Int -> Int -> Maybe Source -> Result Error ( Functions, List (List IndexedFunction) )
lowerCore dataContext liftIndices start core =
    case core of
        Nothing ->
            Ok ( Dict.empty, [] )

        Just source ->
            let
                ownTypes =
                    Set.fromList (List.map (.name >> .text) source.customTypes)

                scope =
                    { dataContext
                        | variants = Dict.filter (\name _ -> Set.member name ownTypes) dataContext.variants
                        , constructors = Dict.filter (\_ constructor -> Set.member constructor.owner ownTypes) dataContext.constructors
                    }
            in
            prepareFunctions scope start source
                |> Result.andThen
                    (\functions ->
                        source.consOperator
                            |> Maybe.andThen (\name -> Dict.get name.text functions)
                            |> Result.fromMaybe (problem "Core" Nothing "Declare (::) and define its target function")
                            |> Result.andThen
                                (\cons ->
                                    let
                                        operators =
                                            Dict.singleton "(::)" cons
                                    in
                                    traverse (lowerFunction (Dict.union operators functions) liftIndices scope) (Dict.values functions)
                                        |> Result.map (Tuple.pair operators)
                                )
                    )
                |> Result.mapError (.message >> coreError "List")


{-| Each tuple arity is a private product type with one constructor. The names
cannot be written as ordinary Elm type or constructor identifiers.
-}
builtinTuple : ( Name, Int ) -> CustomType
builtinTuple ( name, arity ) =
    let
        params =
            List.range 1 arity |> List.map (\index -> { name | text = "field" ++ String.fromInt index })
    in
    { name = name, params = params, variants = [ { name = name, fields = List.map (\param -> TypeRef param []) params } ] }


collectDataContext : Int -> List CustomType -> List CustomType -> Result Error DataContext
collectDataContext allocatorIndex declarations coreTypes =
    let
        types =
            coreTypes ++ declarations

        typeInfo decl =
            { arity = List.length decl.params, constructors = List.map (.name >> .text) decl.variants }

        variants =
            List.map (\decl -> ( decl.name.text, typeInfo decl )) types |> Dict.fromList

        collect visible decl =
            let
                params =
                    List.map .text decl.params

                variant tag item =
                    traverse (resolveKind visible (\name -> List.member name params)) item.fields
                        |> Result.map (\fields -> ( item.name, { owner = decl.name.text, params = params, tag = tag, fields = fields, index = 0 } ))
            in
            unique "type parameter" (List.map (\param -> ( param, () )) decl.params)
                |> Result.andThen (\_ -> traverse identity (List.indexedMap variant decl.variants))

        collectCore decl =
            collect (Dict.singleton decl.name.text (typeInfo decl)) decl
                |> Result.mapError (.message >> coreError decl.name.text)

        checkType decl =
            if List.member decl.name.text [ "Int", "Bool", "List" ] then
                Err (at decl.name.span ("Cannot redefine built-in type: " ++ decl.name.text))

            else
                Ok ()
    in
    traverse checkType declarations
        |> Result.andThen (\_ -> unique "custom type" (List.map (\decl -> ( decl.name, decl )) types))
        |> Result.andThen (\_ -> Result.map2 (++) (traverse collectCore coreTypes) (traverse (collect variants) declarations))
        |> Result.andThen (List.concat >> unique "constructor")
        |> Result.map
            (\constructors ->
                { constructors =
                    Dict.toList constructors
                        |> List.indexedMap (\i ( name, constructor ) -> ( name, { constructor | index = allocatorIndex + 1 + i } ))
                        |> Dict.fromList
                , variants = variants
                , allocatorIndex = allocatorIndex
                }
            )


isOrdinaryTypeVariable : String -> Bool
isOrdinaryTypeVariable name =
    (String.uncons name |> Maybe.map (Tuple.first >> Char.isLower) |> Maybe.withDefault False)
        && not (List.any (\constraint -> String.startsWith constraint name) [ "number", "comparable", "appendable", "compappend" ])


resolveKind : Dict String TypeInfo -> (String -> Bool) -> TypeRef -> Result Error Kind
resolveKind variants isParameter (TypeRef name args) =
    let
        check arity =
            if List.length args == arity then
                Ok ()

            else
                Err (at name.span (name.text ++ " expects " ++ String.fromInt arity ++ " type argument(s), got " ++ String.fromInt (List.length args)))

        atom kind =
            check 0 |> Result.map (always kind)
    in
    case name.text of
        "Int" ->
            atom Integer

        "Bool" ->
            atom Boolean

        other ->
            if isParameter other then
                atom (Parameter other)

            else
                case Dict.get other variants of
                    Just info ->
                        check info.arity
                            |> Result.andThen (\_ -> traverse (resolveKind variants isParameter) args)
                            |> Result.map (Custom other)

                    Nothing ->
                        Err (at name.span ("Unknown type: " ++ other))


assemble : DataContext -> List (List IndexedFunction) -> List ( Int, FunctionExport ) -> ( Core.Module, List FunctionExport )
assemble dataContext groups exports =
    let
        mod =
            Core.empty

        -- Each function uses a type with the same index, including private lifts.
        functions =
            List.concat groups |> List.sortBy Tuple.first |> List.map Tuple.second

        signature { arity } =
            [ { final = True, supertype = Nothing, composite = Type.FunctionType (List.repeat arity Type.I32) [ Type.I32 ] } ]

        compiled =
            { mod
                | types = List.map signature functions
                , functions = List.map .function functions
                , exports = List.map (\( index, info ) -> { name = info.name, description = FunctionRef index }) exports
            }

        entry ( index, info ) =
            { name = info.name, function = index, arity = List.length info.parameters }
    in
    ( if Dict.isEmpty dataContext.constructors then
        compiled

      else
        CustomRuntime.attach dataContext.allocatorIndex
            (Dict.values dataContext.constructors |> List.map (\constructor -> { tag = constructor.tag, arity = List.length constructor.fields }))
            (List.map entry exports)
            compiled
    , List.map Tuple.second exports
    )


toTopFunction : Dict String Signature -> ( Int, Definition ) -> TopFunction
toTopFunction annotations ( index, definition ) =
    { index = index
    , definition = definition
    , signature = Dict.get definition.name.text annotations |> Maybe.withDefault (integerSignature (List.length definition.params))
    }


integerSignature : Int -> Signature
integerSignature arity =
    { params = List.repeat arity Integer, result = Integer }


selectExports : Functions -> Source -> Result Error (List ( Int, FunctionExport ))
selectExports functions source =
    let
        names =
            case source.exports of
                All ->
                    List.map .name source.definitions

                Only declared ->
                    declared

        select name =
            case Dict.get name.text functions of
                Just function ->
                    if function.signature == integerSignature (List.length function.definition.params) then
                        Ok ( function.index, { name = name.text, parameters = List.map .text function.definition.params } )

                    else
                        Err (at name.span ("Export " ++ name.text ++ " must take and return only Int values"))

                Nothing ->
                    Err (at name.span ("Export is not defined: " ++ name.text))
    in
    unique "export" (List.map (\name -> ( name, () )) names)
        |> Result.andThen (\_ -> traverse select names)


lowerFunction : Functions -> Dict Int Int -> DataContext -> TopFunction -> Result Error (List IndexedFunction)
lowerFunction functions liftIndices dataContext { index, definition, signature } =
    let
        paramCount =
            List.length definition.params
    in
    unique "parameter" (List.map2 Tuple.pair definition.params signature.params |> List.indexedMap (\i ( param, kind ) -> ( param, { index = i, kind = Kind.rigidify kind } )))
        |> Result.andThen
            (\locals ->
                lowerAs (Kind.rigidify signature.result)
                    functions
                    { locals = locals
                    , localFunctions = Dict.empty
                    , liftIndices = liftIndices
                    , dataContext = dataContext
                    , names = Set.fromList (Dict.keys locals)
                    , nextSlot = paramCount
                    }
                    definition.body
            )
        |> Result.map (\body -> indexedFunction index paramCount body :: body.lifted)
        |> Result.mapError (\error -> { error | message = definition.name.text ++ ": " ++ error.message })


indexedFunction : Int -> Int -> Typed -> IndexedFunction
indexedFunction index paramCount body =
    ( index
    , { arity = paramCount
      , function = { typeIndex = index, locals = List.repeat (body.localLimit - paramCount) Type.I32, body = body.code }
      }
    )


lowerAs : Kind -> Functions -> Scope -> Expr -> Result Error Typed
lowerAs expected functions scope expr =
    lowerExpr functions scope expr
        |> Result.andThen (expectKind expected expr.span)


expectKind : Kind -> Span -> Typed -> Result Error Typed
expectKind expected span typed =
    unifyKind span expected typed.kind |> Result.map (\kind -> { typed | kind = kind })


unifyKind : Span -> Kind -> Kind -> Result Error Kind
unifyKind span expected actual =
    Kind.merge expected actual
        |> Result.fromMaybe (typeMismatch span expected actual)


typeMismatch : Span -> Kind -> Kind -> Error
typeMismatch span expected actual =
    at span ("Expected " ++ Kind.text expected ++ ", got " ++ Kind.text actual)


lowerExpr : Functions -> Scope -> Expr -> Result Error Typed
lowerExpr functions scope expr =
    let
        integer =
            lowerAs Integer functions scope

        emit kind code =
            { kind = kind, code = code, localLimit = scope.nextSlot, lifted = [] }
    in
    case expr.node of
        IntLiteral number ->
            Ok (emit Integer [ Wasm.I32Const number ])

        BoolLiteral value ->
            Ok
                (emit Boolean
                    [ Wasm.I32Const
                        (if value then
                            1

                         else
                            0
                        )
                    ]
                )

        Apply name args ->
            resolve functions scope name
                |> Result.andThen (lowerCall functions scope name args)

        Binary operator left right ->
            let
                ( kind, instruction ) =
                    binary operator
            in
            Result.map2
                (\a b -> { kind = kind, code = a.code ++ b.code ++ [ instruction ], localLimit = max a.localLimit b.localLimit, lifted = a.lifted ++ b.lifted })
                (integer left)
                (integer right)

        If condition yes no ->
            lowerAs Boolean functions scope condition
                |> Result.andThen
                    (\test ->
                        lowerExpr functions scope yes
                            |> Result.andThen
                                (\branch ->
                                    lowerAs branch.kind functions scope no
                                        |> Result.map
                                            (\otherwise ->
                                                { kind = otherwise.kind
                                                , code = test.code ++ [ Wasm.If (Type.ResultBlock Type.I32) branch.code otherwise.code ]
                                                , localLimit = max test.localLimit (max branch.localLimit otherwise.localLimit)
                                                , lifted = test.lifted ++ branch.lifted ++ otherwise.lifted
                                                }
                                            )
                                )
                    )

        Let signatures bindings body ->
            lowerLet functions scope signatures bindings body

        Case subject arms ->
            lowerCase functions scope expr.span subject arms


emitCall : Int -> Kind -> List Instruction -> Instruction -> List Typed -> Typed
emitCall nextSlot kind prefix instruction arguments =
    { kind = kind
    , code = List.concat (prefix :: List.map .code arguments ++ [ [ instruction ] ])
    , localLimit = List.foldl (.localLimit >> max) nextSlot arguments
    , lifted = List.concatMap .lifted arguments
    }


lowerCall : Functions -> Scope -> Name -> List Expr -> CallTarget -> Result Error Typed
lowerCall functions scope name args target =
    let
        check ( template, arg ) ( substitutions, reversed ) =
            lowerExpr functions scope arg
                |> Result.andThen
                    (\value ->
                        Kind.constrain template value.kind substitutions
                            |> Result.fromMaybe (typeMismatch arg.span (Kind.instantiate substitutions template) value.kind)
                            |> Result.map (\updated -> ( updated, value :: reversed ))
                    )

        finish ( substitutions, reversed ) =
            emitCall scope.nextSlot (Kind.instantiate substitutions target.kind) target.prefix target.instruction (List.reverse reversed)
    in
    checkArity name (List.length target.params) (List.length args)
        |> Result.andThen
            (\_ ->
                List.map2 Tuple.pair target.params args
                    |> List.foldl (\field -> Result.andThen (check field)) (Ok ( Dict.empty, [] ))
            )
        |> Result.map finish


type alias LoweredArm =
    { checks : List (List Instruction), span : Span, result : Typed }


lowerCase : Functions -> Scope -> Span -> Expr -> List CaseArm -> Result Error Typed
lowerCase functions scope span subject arms =
    let
        slot =
            scope.nextSlot

        armScope =
            { scope | nextSlot = slot + 1 }

        finish value branches =
            case branches of
                [] ->
                    Err (at span "Expected at least one case branch")

                first :: rest ->
                    List.foldl
                        (\branch -> Result.andThen (\kind -> unifyKind branch.span kind branch.result.kind))
                        (Ok first.result.kind)
                        rest
                        |> Result.map
                            (\kind ->
                                { kind = kind
                                , code = value.code ++ [ Wasm.LocalSet slot ] ++ dispatchCase branches
                                , localLimit = List.foldl (\branch -> max branch.result.localLimit) (max value.localLimit armScope.nextSlot) branches
                                , lifted = value.lifted ++ List.concatMap (.result >> .lifted) branches
                                }
                            )
    in
    lowerExpr functions scope subject
        |> Result.andThen
            (\value ->
                case value.kind of
                    Custom _ _ ->
                        -- shortcut: an ambiguous subject needs a concrete annotation until we infer types across case arms.
                        if Kind.isResolved value.kind then
                            resolveArms scope.dataContext value.kind subject.span arms
                                |> Result.andThen (traverse (lowerArm functions armScope slot))
                                |> Result.andThen (finish value)

                        else
                            Err (at subject.span ("Case subject needs a concrete type annotation: " ++ Kind.text value.kind))

                    _ ->
                        Err (at subject.span ("Case expects a custom type, got " ++ Kind.text value.kind))
            )


resolveArms : DataContext -> Kind -> Span -> List CaseArm -> Result Error (List ( Pattern, Expr ))
resolveArms dataContext kind span arms =
    let
        constructors =
            constructorsFor dataContext

        add arm previous =
            resolvePattern dataContext kind arm.pattern
                |> Result.andThen
                    (\pattern ->
                        if Patterns.useful constructors kind (List.map Tuple.first previous) pattern then
                            Ok (( pattern, arm.body ) :: previous)

                        else
                            Err (at (Parser.patternSpan arm.pattern) "Duplicate case branch or unreachable pattern")
                    )

        finish branches =
            if Patterns.useful constructors kind (List.map Tuple.first branches) Ignore then
                let
                    seen =
                        List.filterMap
                            (\( pattern, _ ) ->
                                case pattern of
                                    Match tag _ ->
                                        Just tag

                                    _ ->
                                        Nothing
                            )
                            branches

                    missing =
                        namedConstructors dataContext kind
                            |> List.filter (\( _, constructor ) -> not (List.member constructor.tag seen))
                            |> List.map Tuple.first
                in
                Err
                    (at span
                        (if List.isEmpty missing then
                            "Missing case branches: nested patterns do not cover every value"

                         else
                            "Missing case branches: " ++ String.join ", " missing
                        )
                    )

            else
                Ok (List.reverse branches)
    in
    List.foldl (\arm -> Result.andThen (add arm)) (Ok []) arms
        |> Result.andThen finish


namedConstructors : DataContext -> Kind -> List ( String, Constructor )
namedConstructors dataContext kind =
    case kind of
        Custom owner _ ->
            Dict.get owner dataContext.variants
                |> Maybe.map .constructors
                |> Maybe.withDefault []
                |> List.filterMap (\name -> Dict.get name dataContext.constructors |> Maybe.map (Tuple.pair name))

        _ ->
            []


constructorsFor : DataContext -> Kind -> List Patterns.Constructor
constructorsFor dataContext kind =
    case kind of
        Custom _ args ->
            namedConstructors dataContext kind
                |> List.map (\( _, constructor ) -> { tag = constructor.tag, fields = patternFields constructor args })

        _ ->
            []


patternFields : Constructor -> List Kind -> List Kind
patternFields constructor args =
    let
        substitutions =
            List.map2 Tuple.pair constructor.params args |> Dict.fromList
    in
    List.map (Kind.instantiate substitutions) constructor.fields


resolvePattern : DataContext -> Kind -> Parser.Pattern -> Result Error Pattern
resolvePattern dataContext kind pattern =
    case pattern of
        Parser.Ignore _ ->
            Ok Ignore

        Parser.Bind name ->
            Ok (Bind name kind)

        Parser.Match name fields ->
            case ( kind, Dict.get name.text dataContext.constructors ) of
                ( _, Nothing ) ->
                    Err (at name.span ("Unknown constructor: " ++ name.text))

                ( Custom owner args, Just constructor ) ->
                    if constructor.owner /= owner then
                        if String.startsWith "(" name.text then
                            Err (at name.span ("Tuple pattern has " ++ String.fromInt (List.length fields) ++ " fields; subject has type " ++ Kind.text kind))

                        else
                            Err (at name.span ("Constructor " ++ name.text ++ " belongs to " ++ constructor.owner ++ ", not " ++ owner))

                    else if List.length constructor.fields /= List.length fields then
                        Err
                            (at name.span
                                (name.text
                                    ++ (case List.length constructor.fields of
                                            0 ->
                                                " has no field to match"

                                            1 ->
                                                " needs a field pattern"

                                            count ->
                                                " needs " ++ String.fromInt count ++ " field patterns"
                                       )
                                )
                            )

                    else
                        traverse (\( fieldKind, field ) -> resolvePattern dataContext fieldKind field) (List.map2 Tuple.pair (patternFields constructor args) fields)
                            |> Result.map (Match constructor.tag)

                ( _, Just constructor ) ->
                    Err (at name.span ("Constructor " ++ name.text ++ " belongs to " ++ constructor.owner ++ ", not " ++ Kind.text kind))


type alias PatternPlan =
    { checks : List (List Instruction)
    , bindings : List { name : Name, kind : Kind, read : List Instruction }
    }


planPattern : List Instruction -> Pattern -> PatternPlan -> PatternPlan
planPattern access pattern plan =
    case pattern of
        Ignore ->
            plan

        Bind name kind ->
            { plan | bindings = { name = name, kind = kind, read = access } :: plan.bindings }

        Match tag fields ->
            let
                children =
                    List.indexedMap (\index field -> planPattern (access ++ [ CustomRuntime.loadField index ]) field) fields
                        |> List.foldr (<|) plan
            in
            { children | checks = (access ++ [ CustomRuntime.loadTag, Wasm.I32Const tag, Wasm.I32Eq ]) :: children.checks }


lowerArm : Functions -> Scope -> Int -> ( Pattern, Expr ) -> Result Error LoweredArm
lowerArm functions scope slot ( pattern, expr ) =
    let
        plan =
            planPattern [ Wasm.LocalGet slot ] pattern { checks = [], bindings = [] }

        bind binding ( current, stores ) =
            let
                index =
                    current.nextSlot

                name =
                    binding.name
            in
            checkUnshadowed "Pattern name" functions current name
                |> Result.map
                    (\_ ->
                        ( { current
                            | locals = Dict.insert name.text { index = index, kind = binding.kind } current.locals
                            , names = Set.insert name.text current.names
                            , nextSlot = index + 1
                          }
                        , (binding.read ++ [ Wasm.LocalSet index ]) :: stores
                        )
                    )
    in
    List.foldl (\binding -> Result.andThen (bind binding)) (Ok ( scope, [] )) plan.bindings
        |> Result.andThen
            (\( bodyScope, stores ) ->
                lowerExpr functions bodyScope expr
                    |> Result.map (\body -> { checks = plan.checks, span = expr.span, result = { body | code = List.concat (List.reverse stores) ++ body.code } })
            )


dispatchCase : List LoweredArm -> List Instruction
dispatchCase branches =
    case branches of
        [] ->
            [ Wasm.Unreachable ]

        [ last ] ->
            -- Exhaustiveness guarantees the final arm after all previous failures.
            last.result.code

        first :: rest ->
            testPattern first.checks ++ [ Wasm.If (Type.ResultBlock Type.I32) first.result.code (dispatchCase rest) ]


testPattern : List (List Instruction) -> List Instruction
testPattern checks =
    case checks of
        [] ->
            [ Wasm.I32Const 1 ]

        [ last ] ->
            last

        first :: rest ->
            -- A child pointer must not be read before its parent's tag matches.
            first ++ [ Wasm.If (Type.ResultBlock Type.I32) (testPattern rest) [ Wasm.I32Const 0 ] ]


type alias Signature =
    { params : List Kind, result : Kind }


lowerLet : Functions -> Scope -> List ( Name, List TypeRef ) -> List Binding -> Expr -> Result Error Typed
lowerLet functions outer signatures bindings body =
    unique "local binding" (List.map (\binding -> ( binding.name, binding )) bindings)
        |> Result.andThen
            (\byName ->
                traverse (checkUnshadowed "Local binding" functions outer << .name) bindings
                    |> Result.andThen
                        (\_ ->
                            validateSignatures "local annotation"
                                (always False)
                                outer.dataContext.variants
                                (\name -> Dict.get name byName |> Maybe.map (.params >> List.length))
                                signatures
                        )
                    |> Result.andThen
                        (\annotated ->
                            Bindings.order byName bindings
                                |> Result.mapError (\name -> at name.span ("Cyclic local binding: " ++ name.text))
                                |> Result.andThen (initializeBindings functions outer (Dict.keys byName) annotated)
                        )
            )
        |> Result.andThen
            (\setup ->
                lowerExpr functions setup.scope body
                    |> Result.map
                        (\value ->
                            { value
                                | code = List.concat (List.reverse (value.code :: setup.reversed))
                                , localLimit = max setup.localLimit value.localLimit
                                , lifted = setup.lifted ++ value.lifted
                            }
                        )
            )


validateSignatures : String -> (String -> Bool) -> Dict String TypeInfo -> (String -> Maybe Int) -> List ( Name, List TypeRef ) -> Result Error (Dict String Signature)
validateSignatures label isParameter variants arityOf signatures =
    let
        check ( name, names ) =
            case ( arityOf name.text, List.reverse names ) of
                ( Nothing, _ ) ->
                    Err (at name.span (label ++ " has no definition: " ++ name.text))

                ( Just arity, result :: reversedParams ) ->
                    checkArity name (List.length reversedParams) arity
                        |> Result.andThen
                            (\_ ->
                                Result.map2 (\params kind -> ( name.text, { params = params, result = kind } ))
                                    (traverse (resolveKind variants isParameter) (List.reverse reversedParams))
                                    (resolveKind variants isParameter result)
                            )

                ( _, [] ) ->
                    Err (at name.span "Missing signature result type")
    in
    unique label signatures
        |> Result.andThen (\_ -> traverse check signatures)
        |> Result.map Dict.fromList


checkUnshadowed : String -> Functions -> Scope -> Name -> Result Error ()
checkUnshadowed label functions scope name =
    if Set.member name.text scope.names || Dict.member name.text functions then
        Err (at name.span (label ++ " shadows an existing name: " ++ name.text))

    else
        Ok ()


initializeBindings : Functions -> Scope -> List String -> Dict String Signature -> List Binding -> Result Error LetSetup
initializeBindings functions outer names annotated bindings =
    let
        initial =
            { scope = { outer | names = Set.union outer.names (Set.fromList names) }
            , reversed = []
            , localLimit = outer.nextSlot
            , lifted = []
            }
    in
    List.foldl
        (\binding -> Result.andThen (initializeBinding functions (Dict.get binding.name.text annotated) binding))
        (Ok initial)
        bindings


initializeBinding : Functions -> Maybe Signature -> Binding -> LetSetup -> Result Error LetSetup
initializeBinding functions annotated binding setup =
    if List.isEmpty binding.params then
        initializeValue functions annotated binding setup

    else
        initializeFunction functions annotated binding setup


lowerBinding : Maybe Signature -> Functions -> Scope -> Binding -> Result Error Typed
lowerBinding annotated functions scope binding =
    case annotated of
        Just signature ->
            lowerAs signature.result functions scope binding.value

        Nothing ->
            lowerExpr functions scope binding.value


initializeValue : Functions -> Maybe Signature -> Binding -> LetSetup -> Result Error LetSetup
initializeValue functions annotated binding setup =
    let
        scope =
            setup.scope

        index =
            scope.nextSlot
    in
    -- RHS temporaries can reuse this slot; the binding is stored after they finish.
    lowerBinding annotated functions scope binding
        |> Result.map
            (\value ->
                { scope = { scope | locals = Dict.insert binding.name.text { index = index, kind = value.kind } scope.locals, nextSlot = index + 1 }
                , reversed = (value.code ++ [ Wasm.LocalSet index ]) :: setup.reversed
                , localLimit = max setup.localLimit (max value.localLimit (index + 1))
                , lifted = value.lifted ++ setup.lifted
                }
            )


initializeFunction : Functions -> Maybe Signature -> Binding -> LetSetup -> Result Error LetSetup
initializeFunction functions annotated binding setup =
    let
        outer =
            setup.scope

        references =
            Bindings.free binding.params binding.value

        captures =
            captureNames outer references

        checkRecursion =
            case ( annotated, List.filter (\name -> name.text == binding.name.text) references |> List.head ) of
                ( Nothing, Just reference ) ->
                    Err (at reference.span ("Recursive local function needs a type annotation: " ++ reference.text))

                _ ->
                    Ok ()

        captureCount =
            List.length captures

        parameterKinds =
            Maybe.map .params annotated |> Maybe.withDefault (List.repeat (List.length binding.params) Integer)

        paramCount =
            captureCount + List.length parameterKinds

        captureParams =
            traverse
                (\( slot, name ) ->
                    lookupCapture outer binding.name name
                        |> Result.map (\local -> ( name, { local | index = slot } ))
                )
                (List.indexedMap Tuple.pair captures)
                |> Result.map Dict.fromList

        explicitParams =
            unique "parameter" (List.map2 Tuple.pair binding.params parameterKinds |> List.indexedMap (\slot ( param, kind ) -> ( param, { index = captureCount + slot, kind = kind } )))
                |> Result.andThen
                    (\params ->
                        traverse (checkUnshadowed "Local parameter" functions outer) binding.params
                            |> Result.map (always params)
                    )

        withFunction index kind scope =
            { scope | localFunctions = Dict.insert binding.name.text { index = index, params = parameterKinds, kind = kind, captures = captures } scope.localFunctions }

        lowerBody index locals =
            let
                scope =
                    { outer
                        | locals = locals
                        , names = Set.union outer.names (Set.fromList (Dict.keys locals))
                        , nextSlot = paramCount
                    }
            in
            -- The annotated result is known before lowering any recursive call.
            case annotated of
                Just signature ->
                    lowerBinding annotated functions (withFunction index signature.result scope) binding

                Nothing ->
                    lowerBinding Nothing functions scope binding
    in
    case Dict.get binding.name.span.start outer.liftIndices of
        Nothing ->
            Err (at binding.name.span "Missing index for local function")

        Just index ->
            checkRecursion
                |> Result.andThen (\_ -> Result.map2 Dict.union explicitParams captureParams)
                |> Result.andThen (lowerBody index)
                |> Result.map
                    (\body ->
                        { setup
                            | scope = withFunction index body.kind outer
                            , lifted = indexedFunction index paramCount body :: (body.lifted ++ setup.lifted)
                        }
                    )


{-| A call to an enclosing local function implicitly uses that function's
captures too. A deterministic order makes caller and callee agree on slots.
-}
captureNames : Scope -> List Name -> List String
captureNames scope references =
    let
        collect name found =
            if Dict.member name.text scope.locals then
                Set.insert name.text found

            else
                case Dict.get name.text scope.localFunctions of
                    Just target ->
                        List.foldl Set.insert found target.captures

                    Nothing ->
                        found
    in
    List.foldl collect Set.empty references |> Set.toList


lookupCapture : Scope -> Name -> String -> Result Error Local
lookupCapture scope callee name =
    Dict.get name scope.locals
        |> Result.fromMaybe (at callee.span ("Missing captured value: " ++ name))


resolve : Functions -> Scope -> Name -> Result Error CallTarget
resolve functions scope name =
    let
        target arity kind instruction =
            { params = List.repeat arity Integer, kind = kind, instruction = instruction, prefix = [] }
    in
    case Dict.get name.text scope.locals of
        Just local ->
            Ok (target 0 local.kind (Wasm.LocalGet local.index))

        Nothing ->
            case Dict.get name.text scope.localFunctions of
                Just local ->
                    traverse (lookupCapture scope name) local.captures
                        |> Result.map
                            (\captures ->
                                { params = local.params
                                , kind = local.kind
                                , instruction = Wasm.Call local.index
                                , prefix = List.map (.index >> Wasm.LocalGet) captures
                                }
                            )

                Nothing ->
                    case prefixOperator name.text of
                        Just instruction ->
                            Ok (target 2 Integer instruction)

                        Nothing ->
                            case Dict.get name.text functions of
                                Just function ->
                                    Ok { params = function.signature.params, kind = function.signature.result, prefix = [], instruction = Wasm.Call function.index }

                                Nothing ->
                                    case Dict.get name.text scope.dataContext.constructors of
                                        Just constructor ->
                                            Ok
                                                { params = constructor.fields
                                                , kind = Custom constructor.owner (List.map Parameter constructor.params)
                                                , prefix = []
                                                , instruction = Wasm.Call constructor.index
                                                }

                                        Nothing ->
                                            Err (at name.span ("Unknown name: " ++ name.text))


prefixOperator : String -> Maybe Instruction
prefixOperator name =
    case name of
        "(+)" ->
            Just Wasm.I32Add

        "(-)" ->
            Just Wasm.I32Sub

        "(*)" ->
            Just Wasm.I32Mul

        _ ->
            Nothing


binary : Operator -> ( Kind, Instruction )
binary operator =
    case operator of
        Add ->
            ( Integer, Wasm.I32Add )

        Subtract ->
            ( Integer, Wasm.I32Sub )

        Multiply ->
            ( Integer, Wasm.I32Mul )

        Equal ->
            ( Boolean, Wasm.I32Eq )

        NotEqual ->
            ( Boolean, Wasm.I32Ne )

        Less ->
            ( Boolean, Wasm.I32LtS )

        LessOrEqual ->
            ( Boolean, Wasm.I32LeS )

        Greater ->
            ( Boolean, Wasm.I32GtS )

        GreaterOrEqual ->
            ( Boolean, Wasm.I32GeS )


checkArity : Name -> Int -> Int -> Result Error ()
checkArity name expected actual =
    if expected == actual then
        Ok ()

    else
        Err (at name.span (name.text ++ " expects " ++ String.fromInt expected ++ " argument(s), got " ++ String.fromInt actual))


unique : String -> List ( Name, a ) -> Result Error (Dict String a)
unique label entries =
    List.foldl
        (\( name, value ) result ->
            result
                |> Result.andThen
                    (\items ->
                        if Dict.member name.text items then
                            Err (at name.span ("Duplicate " ++ label ++ ": " ++ name.text))

                        else
                            Ok (Dict.insert name.text value items)
                    )
        )
        (Ok Dict.empty)
        entries


traverse : (a -> Result error b) -> List a -> Result error (List b)
traverse transform items =
    let
        step pending finished =
            case pending of
                [] ->
                    Ok (List.reverse finished)

                first :: rest ->
                    case transform first of
                        Ok value ->
                            step rest (value :: finished)

                        Err error ->
                            Err error
    in
    step items []
