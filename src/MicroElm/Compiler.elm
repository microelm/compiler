module MicroElm.Compiler exposing (Artifact, Error, FunctionExport, compile)

import Dict exposing (Dict)
import MicroElm.Bindings as Bindings
import MicroElm.CustomRuntime as CustomRuntime
import MicroElm.Parser as Parser exposing (Binding, CaseArm, CustomType, Definition, Exports(..), Expr, Expression(..), Name, Operator(..), PatternField(..), Source, Span)
import Set exposing (Set)
import Wasm.Core as Core exposing (External(..))
import Wasm.Core.Instruction as Wasm exposing (Instruction)
import Wasm.Core.Type as Type


type alias Error =
    { stage : String, message : String, offset : Maybe Int, endOffset : Maybe Int }


type alias FunctionExport =
    { name : String, parameters : List String }


type alias Artifact =
    { bytes : List Int, exports : List FunctionExport }


type alias Functions =
    Dict String ( Int, Definition )


type Kind
    = Integer
    | Boolean
    | Custom String


type alias Constructor =
    { owner : String, tag : Int, hasPayload : Bool }


type alias DataContext =
    { constructors : Dict String Constructor
    , variants : Dict String (List String)
    , allocatorIndex : Int
    }


type alias Local =
    { index : Int, kind : Kind }


type alias LocalFunction =
    { index : Int, arity : Int, kind : Kind, captures : List String }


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
    { arity : Int, kind : Kind, prefix : List Instruction, instruction : Instruction }


compile : String -> Result Error Artifact
compile source =
    Parser.parse source
        |> Result.mapError (\error -> { stage = "Parse", message = error.message, offset = Just error.position, endOffset = Nothing })
        |> Result.andThen lower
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


lower : Source -> Result Error ( Core.Module, List FunctionExport )
lower source =
    if List.isEmpty source.definitions then
        Err (problem "Compile" Nothing "Define at least one function or integer value")

    else
        let
            indexed =
                List.indexedMap (\index definition -> ( definition.name, ( index, definition ) )) source.definitions

            topCount =
                List.length indexed

            liftIndices =
                List.foldl (\definition -> Bindings.localFunctionOffsets definition.body) [] source.definitions
                    |> List.reverse
                    |> List.indexedMap (\i offset -> ( offset, topCount + i ))
                    |> Dict.fromList
        in
        unique "definition" indexed
            |> Result.andThen
                (\functions ->
                    validateSignatures functions source.signatures
                        |> Result.andThen (\_ -> collectDataContext (topCount + Dict.size liftIndices) source.customTypes)
                        |> Result.andThen
                            (\dataContext ->
                                Result.map2 (assemble dataContext)
                                    (traverse (lowerFunction functions liftIndices dataContext << Tuple.second) indexed)
                                    (selectExports functions source)
                            )
                )


collectDataContext : Int -> List CustomType -> Result Error DataContext
collectDataContext allocatorIndex types =
    let
        collect decl =
            List.indexedMap (\tag variant -> ( variant.name, { owner = decl.name.text, tag = tag, hasPayload = variant.hasPayload } )) decl.variants

        checkType decl =
            if List.member decl.name.text [ "Int", "Bool" ] then
                Err (at decl.name.span ("Cannot redefine built-in type: " ++ decl.name.text))

            else
                Ok ()
    in
    unique "custom type" (List.map (\decl -> ( decl.name, decl )) types)
        |> Result.andThen (\_ -> traverse checkType types)
        |> Result.andThen (\_ -> unique "constructor" (List.concatMap collect types))
        |> Result.map
            (\constructors ->
                { constructors = constructors
                , variants = List.map (\decl -> ( decl.name.text, List.map (.name >> .text) decl.variants )) types |> Dict.fromList
                , allocatorIndex = allocatorIndex
                }
            )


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
        CustomRuntime.attach dataContext.allocatorIndex (List.map entry exports) compiled
    , List.map Tuple.second exports
    )


validateSignatures : Functions -> List ( Name, Int ) -> Result Error ()
validateSignatures functions signatures =
    let
        check ( name, arity ) =
            case Dict.get name.text functions of
                Just ( _, definition ) ->
                    checkArity name arity (List.length definition.params)

                Nothing ->
                    Err (at name.span ("Signature has no definition: " ++ name.text))
    in
    unique "signature" signatures
        |> Result.andThen (\_ -> traverse check signatures)
        |> Result.map (always ())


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
                Just ( index, definition ) ->
                    Ok ( index, { name = name.text, parameters = List.map .text definition.params } )

                Nothing ->
                    Err (at name.span ("Export is not defined: " ++ name.text))
    in
    unique "export" (List.map (\name -> ( name, () )) names)
        |> Result.andThen (\_ -> traverse select names)


lowerFunction : Functions -> Dict Int Int -> DataContext -> ( Int, Definition ) -> Result Error (List IndexedFunction)
lowerFunction functions liftIndices dataContext ( index, definition ) =
    let
        paramCount =
            List.length definition.params
    in
    unique "parameter" (List.indexedMap (\i param -> ( param, { index = i, kind = Integer } )) definition.params)
        |> Result.andThen
            (\locals ->
                lowerAs Integer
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
    if expected == typed.kind then
        Ok typed

    else
        Err (at span ("Expected " ++ kindName expected ++ ", got " ++ kindName typed.kind))


kindName : Kind -> String
kindName kind =
    case kind of
        Integer ->
            "Int"

        Boolean ->
            "Bool"

        Custom name ->
            name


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
                |> Result.andThen
                    (\target ->
                        checkArity name target.arity (List.length args)
                            |> Result.andThen (\_ -> traverse integer args)
                            |> Result.map
                                (\arguments ->
                                    { kind = target.kind
                                    , code = List.concat (target.prefix :: List.map .code arguments ++ [ [ target.instruction ] ])
                                    , localLimit = List.foldl (.localLimit >> max) scope.nextSlot arguments
                                    , lifted = List.concatMap .lifted arguments
                                    }
                                )
                    )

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
                                                { kind = branch.kind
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


type alias LoweredArm =
    { tag : Int, span : Span, result : Typed }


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
                    let
                        kind =
                            first.result.kind
                    in
                    traverse (\branch -> expectKind kind branch.span branch.result) rest
                        |> Result.map
                            (\_ ->
                                { kind = kind
                                , code = value.code ++ [ Wasm.LocalSet slot ] ++ dispatchCase slot branches
                                , localLimit = List.foldl (\branch -> max branch.result.localLimit) (max value.localLimit armScope.nextSlot) branches
                                , lifted = value.lifted ++ List.concatMap (.result >> .lifted) branches
                                }
                            )
    in
    lowerExpr functions scope subject
        |> Result.andThen
            (\value ->
                case value.kind of
                    Custom owner ->
                        resolveArms scope.dataContext owner subject.span arms
                            |> Result.andThen (traverse (lowerArm functions armScope slot))
                            |> Result.andThen (finish value)

                    _ ->
                        Err (at subject.span ("Case expects a custom type, got " ++ kindName value.kind))
            )


resolveArms : DataContext -> String -> Span -> List CaseArm -> Result Error (List ( Constructor, CaseArm ))
resolveArms dataContext owner span arms =
    let
        known =
            Dict.get owner dataContext.variants |> Maybe.withDefault []

        resolveArm arm =
            let
                name =
                    arm.constructor
            in
            case Dict.get name.text dataContext.constructors of
                Nothing ->
                    Err (at name.span ("Unknown constructor: " ++ name.text))

                Just constructor ->
                    if constructor.owner /= owner then
                        Err (at name.span ("Constructor " ++ name.text ++ " belongs to " ++ constructor.owner ++ ", not " ++ owner))

                    else if constructor.hasPayload /= (arm.field /= NoField) then
                        Err
                            (at name.span
                                (name.text
                                    ++ (if constructor.hasPayload then
                                            " needs a field pattern"

                                        else
                                            " has no field to match"
                                       )
                                )
                            )

                    else
                        Ok ( constructor, arm )
    in
    unique "case branch" (List.map (\arm -> ( arm.constructor, () )) arms)
        |> Result.andThen
            (\seen ->
                traverse resolveArm arms
                    |> Result.andThen
                        (\resolved ->
                            case List.filter (\name -> not (Dict.member name seen)) known of
                                [] ->
                                    Ok resolved

                                missing ->
                                    Err (at span ("Missing case branches: " ++ String.join ", " missing))
                        )
            )


lowerArm : Functions -> Scope -> Int -> ( Constructor, CaseArm ) -> Result Error LoweredArm
lowerArm functions scope slot ( constructor, arm ) =
    let
        lowerBody bodyScope prefix =
            lowerExpr functions bodyScope arm.body
                |> Result.map (\body -> { tag = constructor.tag, span = arm.body.span, result = { body | code = prefix ++ body.code } })
    in
    case arm.field of
        BindField name ->
            let
                index =
                    scope.nextSlot

                withField =
                    { scope
                        | locals = Dict.insert name.text { index = index, kind = Integer } scope.locals
                        , names = Set.insert name.text scope.names
                        , nextSlot = index + 1
                    }
            in
            checkUnshadowed "Pattern name" functions scope name
                |> Result.andThen (\_ -> lowerBody withField [ Wasm.LocalGet slot, CustomRuntime.loadPayload, Wasm.LocalSet index ])

        _ ->
            lowerBody scope []


dispatchCase : Int -> List LoweredArm -> List Instruction
dispatchCase slot branches =
    case branches of
        [] ->
            []

        [ last ] ->
            -- Exhaustiveness and distinct tags were checked before lowering.
            last.result.code

        first :: rest ->
            [ Wasm.LocalGet slot
            , CustomRuntime.loadTag
            , Wasm.I32Const first.tag
            , Wasm.I32Eq
            , Wasm.If (Type.ResultBlock Type.I32) first.result.code (dispatchCase slot rest)
            ]


lowerLet : Functions -> Scope -> List ( Name, Int ) -> List Binding -> Expr -> Result Error Typed
lowerLet functions outer signatures bindings body =
    unique "local binding" (List.map (\binding -> ( binding.name, binding )) bindings)
        |> Result.andThen
            (\byName ->
                traverse (checkUnshadowed "Local binding" functions outer << .name) bindings
                    |> Result.andThen (\_ -> validateLocalSignatures byName signatures)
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


validateLocalSignatures : Dict String Binding -> List ( Name, Int ) -> Result Error (Set String)
validateLocalSignatures bindings signatures =
    let
        check ( name, arity ) =
            case Dict.get name.text bindings of
                Just binding ->
                    checkArity name arity (List.length binding.params)

                Nothing ->
                    Err (at name.span ("Local annotation has no definition: " ++ name.text))
    in
    unique "local annotation" signatures
        |> Result.andThen (\byName -> traverse check signatures |> Result.map (\_ -> Set.fromList (Dict.keys byName)))


checkUnshadowed : String -> Functions -> Scope -> Name -> Result Error ()
checkUnshadowed label functions scope name =
    if Set.member name.text scope.names || Dict.member name.text functions then
        Err (at name.span (label ++ " shadows an existing name: " ++ name.text))

    else
        Ok ()


initializeBindings : Functions -> Scope -> List String -> Set String -> List Binding -> Result Error LetSetup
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
        (\binding -> Result.andThen (initializeBinding functions (Set.member binding.name.text annotated) binding))
        (Ok initial)
        bindings


initializeBinding : Functions -> Bool -> Binding -> LetSetup -> Result Error LetSetup
initializeBinding functions annotated binding setup =
    if List.isEmpty binding.params then
        initializeValue functions annotated binding setup

    else
        initializeFunction functions annotated binding setup


lowerBinding : Bool -> Functions -> Scope -> Binding -> Result Error Typed
lowerBinding annotated functions scope binding =
    if annotated then
        lowerAs Integer functions scope binding.value

    else
        lowerExpr functions scope binding.value


initializeValue : Functions -> Bool -> Binding -> LetSetup -> Result Error LetSetup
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


initializeFunction : Functions -> Bool -> Binding -> LetSetup -> Result Error LetSetup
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
                ( False, Just reference ) ->
                    Err (at reference.span ("Recursive local function needs an Int annotation: " ++ reference.text))

                _ ->
                    Ok ()

        captureCount =
            List.length captures

        arity =
            List.length binding.params

        paramCount =
            captureCount + arity

        captureParams =
            traverse
                (\( slot, name ) ->
                    lookupCapture outer binding.name name
                        |> Result.map (\local -> ( name, { local | index = slot } ))
                )
                (List.indexedMap Tuple.pair captures)
                |> Result.map Dict.fromList

        explicitParams =
            unique "parameter" (List.indexedMap (\slot param -> ( param, { index = captureCount + slot, kind = Integer } )) binding.params)
                |> Result.andThen
                    (\params ->
                        traverse (checkUnshadowed "Local parameter" functions outer) binding.params
                            |> Result.map (always params)
                    )

        withFunction index kind scope =
            { scope | localFunctions = Dict.insert binding.name.text { index = index, arity = arity, kind = kind, captures = captures } scope.localFunctions }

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
            if annotated then
                lowerBinding True functions (withFunction index Integer scope) binding

            else
                lowerBinding False functions scope binding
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
            { arity = arity, kind = kind, instruction = instruction, prefix = [] }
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
                                { arity = local.arity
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
                                Just ( index, function ) ->
                                    Ok (target (List.length function.params) Integer (Wasm.Call index))

                                Nothing ->
                                    resolveConstructor scope.dataContext name


resolveConstructor : DataContext -> Name -> Result Error CallTarget
resolveConstructor dataContext name =
    case Dict.get name.text dataContext.constructors of
        Just constructor ->
            let
                ( arity, arguments ) =
                    if constructor.hasPayload then
                        ( 1, [ Wasm.I32Const constructor.tag ] )

                    else
                        ( 0, [ Wasm.I32Const constructor.tag, Wasm.I32Const 0 ] )
            in
            Ok { arity = arity, kind = Custom constructor.owner, prefix = arguments, instruction = Wasm.Call dataContext.allocatorIndex }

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
