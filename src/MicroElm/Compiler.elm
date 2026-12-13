module MicroElm.Compiler exposing (Artifact, CoreSources, Error, FunctionExport, compile, compileBootstrapWithModules, compileWithModules)

import Dict exposing (Dict)
import MicroElm.Bindings as Bindings
import MicroElm.ByteRuntime as ByteRuntime
import MicroElm.CustomRuntime as CustomRuntime
import MicroElm.Decimal as Decimal
import MicroElm.FloatText as FloatText
import MicroElm.Trigonometry as Trig
import MicroElm.Infer as Infer exposing (Signature)
import MicroElm.Kind as Kind exposing (Kind(..))
import MicroElm.Parser as Parser exposing (Binding, CaseArm, CustomType, Definition, Exports(..), Expr, Expression(..), Name, Operator(..), Source, Span, TypeAlias, TypeExposure, TypeRef(..))
import MicroElm.Patterns as Patterns exposing (Pattern(..))
import Set exposing (Set)
import Wasm.Core as Core
import Wasm.Core.Instruction as Wasm exposing (Instruction)
import Wasm.Core.Type as Type


type alias CoreSources =
    { prelude : String, modules : List { name : String, source : String } }


type alias Error =
    { stage : String, message : String, offset : Maybe Int, endOffset : Maybe Int }


type alias FunctionExport =
    { name : String, parameters : List String, inputs : List String, result : String }


type alias Artifact =
    { bytes : List Int, exports : List FunctionExport }


type alias Functions =
    Dict String TopFunction


type alias TopFunction =
    { index : Int, definition : Definition, signature : Signature, implicit : Bool }


type alias Constructor =
    { owner : String, params : List String, tag : Int, fields : List Kind, index : Int }


type alias TypeInfo =
    { arity : Int, identity : String }


type alias TypeContext =
    { variants : Dict String TypeInfo
    , aliases : Dict String AliasInfo
    , pendingAliases : Dict String TypeAlias
    }


type alias AliasInfo =
    { params : List String, kind : Kind, constructor : Maybe RecordInfo }


type alias RecordInfo =
    { index : Int, fields : List ( String, Kind ) }


type alias DataContext =
    { constructors : Dict String Constructor
    , types : TypeContext
    , catalog : Dict String (List ( String, Constructor ))
    , recordKeys : Dict String Int
    , staticStrings : Dict String Int
    , compactParses : Bool
    , nextConstructor : Int
    , nextAlias : Int
    , importedQualifiers : Set String
    , basics : Bool
    , basicsQualifier : Maybe String
    , basicsKernel : Bool
    , listKernel : Bool
    , stringKernel : Bool
    , fuseStringSuffix : Bool
    , charKernel : Bool
    , jsArrayKernel : Bool
    , byteKernel : Bool
    , allocatorIndex : Int
    }


type PublicType
    = PublicCustom TypeInfo (Dict String Constructor)
    | PublicAlias AliasInfo


type alias ModuleExports =
    { functions : Functions, types : Dict String PublicType }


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
    , enclosingTypes : Set String
    , nextSlot : Int
    , functionIndex : Int
    }


type alias IndexedFunction =
    ( Int, { arity : Int, function : Core.Function } )


type alias Typed =
    { kind : Kind, code : List Instruction, localLimit : Int, lifted : List IndexedFunction }


type alias LetSetup =
    { scope : Scope, reversed : List (List Instruction), localLimit : Int, lifted : List IndexedFunction }


type alias CallTarget =
    { params : List Kind, kind : Kind, environment : List (List Instruction), invocation : Invocation }


type Invocation
    = Direct (List Instruction)
    | DirectOrdered Int
    | DirectEquality Int
    | DirectHelper Int { locals : Int, body : List Instruction }
    | LinkedHelper Int { locals : Int, body : List Instruction } (List IndexedFunction)
    | OrderedHelper Int { locals : Int, body : List Instruction }
    | Indirect


type ExportProfile
    = LibraryProfile
    | BootstrapProfile


type ExportPlan
    = LibraryExports (List ( Int, FunctionExport ))
    | BootstrapExport CustomRuntime.BootstrapEntry


compile : CoreSources -> String -> Result Error Artifact
compile core =
    compileWithModules core []


compileWithModules : CoreSources -> List { name : String, source : String } -> String -> Result Error Artifact
compileWithModules =
    compileFor LibraryProfile


{-| Compile an exposed `run : String -> List Int` to the private bootstrap mailbox ABI.
-}
compileBootstrapWithModules : CoreSources -> List { name : String, source : String } -> String -> Result Error Artifact
compileBootstrapWithModules =
    compileFor BootstrapProfile


compileFor : ExportProfile -> CoreSources -> List { name : String, source : String } -> String -> Result Error Artifact
compileFor profile core applicationModules source =
    Parser.parsePrelude core.prelude
        |> Result.mapError (\error -> problem "Core" Nothing ("Prelude.elm: " ++ error.message))
        |> Result.andThen
            (\imports ->
                parseSource source
                    |> Result.andThen
                        (\entry ->
                            case entry.fixities of
                                ( symbol, _ ) :: _ ->
                                    Err (at symbol.span "Application modules cannot declare infix operators")

                                [] ->
                                    loadImports (Set.fromList ("Bitwise" :: imports)) core.modules applicationModules entry |> Result.map (Tuple.pair entry)
                        )
                    |> Result.map (Tuple.pair imports)
            )
        |> Result.andThen
            (\( imports, ( parsed, libraries ) ) ->
                let
                    modules =
                        List.map (\item -> ( item.name, item.source )) core.modules |> Dict.fromList

                    fuseStringSuffix =
                        Dict.get "String" modules
                            |> Maybe.map (String.contains "\ndropLeft n string =\n  if n < 1 then\n    string\n  else\n    slice n (length string) string\n\n")
                            |> Maybe.withDefault False

                    stringNeeds : List String -> Bool
                    stringNeeds names =
                        List.member "String" imports && List.any (referencesCoreValues "String" names) (parsed :: libraries)

                    strings =
                        { lists = stringNeeds stringListValues
                        , uncons = stringNeeds [ "uncons" ]
                        , lower = stringNeeds [ "toLower" ]
                        , upper = stringNeeds [ "toUpper" ]
                        , toInt = stringNeeds [ "toInt" ]
                        , toFloat = stringNeeds [ "toFloat" ]
                        , fromFloat = stringNeeds [ "fromFloat" ]
                        , repeat = stringNeeds [ "repeat", "pad", "padLeft", "padRight" ]
                        }

                    hasMaybe =
                        List.member "Maybe" imports

                    reductions =
                        listReductions
                            |> List.filter (\( name, _ ) -> List.any (referencesCoreValues "List" [ name ]) (parsed :: libraries))

                    listModule =
                        if not (strings.lists || List.any (\item -> item.usesLists || List.any (\dependency -> dependency.name.text == "List") item.imports) (parsed :: libraries)) then
                            Ok Nothing

                        else if List.member "List" imports then
                            loadCoreSource modules (readList hasMaybe (List.member "Basics" imports) (List.map Tuple.first reductions)) "List" |> Result.map Just

                        else
                            Err (problem "Compile" Nothing "List syntax and types require a List import in Prelude.elm")

                    dataModules =
                        imports
                            |> List.filter (\name -> name /= "List" && name /= "Basics")
                            |> traverse
                                (\name ->
                                    loadCoreSource modules
                                        (case name of
                                            "String" ->
                                                readString strings

                                            "Char" ->
                                                readChar
                                                    (List.any (referencesCoreValues "Char" [ "toLower", "toLocaleLower" ]) (parsed :: libraries))
                                                    (List.any (referencesCoreValues "Char" [ "toUpper", "toLocaleUpper" ]) (parsed :: libraries))

                                            _ ->
                                                readPreludeData hasMaybe name
                                        )
                                        name
                                )
                            |> Result.andThen
                                (\decls ->
                                    let
                                        needed =
                                            (List.map Tuple.second reductions ++ List.concatMap referencesBasics (parsed :: libraries)) |> Set.fromList |> Set.toList
                                    in
                                    if List.member "Basics" imports && not (List.isEmpty needed) then
                                        loadCoreSource modules (readBasicsBodies needed) "Basics" |> Result.map (\decl -> decl :: decls)

                                    else
                                        Ok decls
                                )

                    basics =
                        if List.member "Basics" imports then
                            loadCoreSource modules readBasics "Basics" |> Result.map (always True)

                        else
                            Ok False
                    bitwise =
                        if strings.repeat || List.any (.imports >> List.any (\dependency -> dependency.name.text == "Bitwise")) (parsed :: libraries) then
                            loadCoreSource modules readBitwise "Bitwise"

                        else
                            Ok []
                in
                if strings.toInt && not hasMaybe then
                    Err (problem "Compile" Nothing "String.toInt requires a Maybe import in Prelude.elm")

                else if strings.toFloat && not hasMaybe then
                    Err (problem "Compile" Nothing "String.toFloat requires a Maybe import in Prelude.elm")

                else if strings.uncons && not hasMaybe then
                    Err (problem "Compile" Nothing "String.uncons requires a Maybe import in Prelude.elm")

                else
                    Result.map4 (lower profile fuseStringSuffix parsed libraries) listModule dataModules basics bitwise
                        |> Result.andThen identity
            )
        |> Result.andThen
            (\( mod, exports ) ->
                Core.encode mod
                    |> Result.map (\bytes -> { bytes = bytes, exports = exports })
                    |> Result.mapError (problem "Encode" Nothing)
            )


loadCoreSource : Dict String String -> (String -> Result { message : String } a) -> String -> Result Error a
loadCoreSource modules parse name =
    Dict.get name modules
        |> Result.fromMaybe (coreError name "Module source was not provided")
        |> Result.andThen (\text -> parse text |> Result.mapError (\error -> coreError name error.message))


listReductions : List ( String, String )
listReductions =
    [ ( "sum", "(+)" ), ( "product", "(*)" ), ( "minimum", "min" ), ( "maximum", "max" ) ]


listHelpers : List String
listHelpers =
    [ "all", "any", "append", "concat", "concatMap", "drop", "filter", "filterMap", "foldl", "foldr", "head", "indexedMap", "intersperse", "isEmpty", "length", "map", "map2", "map3", "map4", "map5", "member", "partition", "range", "repeat", "reverse", "singleton", "sort", "sortBy", "sortWith", "tail", "take", "unzip" ]


type alias ListModule =
    { source : Source, stock : Bool, usesMaybe : Bool }


readList : Bool -> Bool -> List String -> String -> Result { message : String } ListModule
readList hasMaybe hasBasics reductions source =
    let
        parse =
            Parser.parseCore >> Result.mapError (\error -> { message = error.message })

        header =
            stockHeader source

        helpers =
            (listHelpers ++ reductions)
                |> List.filter (\helper -> hasBasics || helper /= "sortWith")
                |> List.filter (\helper -> hasMaybe || not (List.member helper [ "head", "tail", "filterMap", "minimum", "maximum" ]))

        natives =
            [ ( "sortBy", "sortBy : (a -> comparable) -> List a -> List a", "key xs" )
            , ( "map2", "map2 : (a -> b -> result) -> List a -> List b -> List result", "fn xs ys" )
            , ( "map3", "map3 : (a -> b -> c -> result) -> List a -> List b -> List c -> List result", "fn xs ys zs" )
            , ( "map4", "map4 : (a -> b -> c -> d -> result) -> List a -> List b -> List c -> List d -> List result", "fn xs ys zs ws" )
            , ( "map5", "map5 : (a -> b -> c -> d -> e -> result) -> List a -> List b -> List c -> List d -> List e -> List result", "fn xs ys zs ws vs" )
            , ( "sortWith", "sortWith : (a -> a -> Order) -> List a -> List a", "compareItems xs" )
            ]
                |> List.filter (\( name, _, _ ) -> List.member name helpers)

        kernelValid ( name, signature, _ ) =
            usesKernel "List" name source && String.contains ("\n" ++ signature ++ "\n") source

        private =
            [ "foldrHelper", "rangeHelp", "repeatHelp", "takeFast", "takeTailRec", "takeReverse" ]
                ++ (if hasMaybe then
                        [ "maybeCons" ]

                    else
                        []
                   )
    in
    if not (String.contains "\nimport Elm.Kernel.List\n" source) then
        -- Continue accepting an explicit trusted list implementation supplied by the caller.
        parse source |> Result.map (\parsed -> { source = parsed, stock = False, usesMaybe = False })

    else if List.take 3 header /= [ "module", "List", "exposing" ] || not (List.all (\name -> List.member name header) ("(::)" :: helpers)) then
        Err { message = "Expected the upstream List module and its exports" }

    else if not (String.contains "\ninfix right 5 (::) = cons\n" source && usesKernel "List" "cons" source) then
        Err { message = "Expected the upstream (::) fixity and kernel binding" }

    else if not (List.all kernelValid natives) then
        Err { message = "Expected the upstream List sorting and mapping signatures and kernel bindings" }

    else
        traverse (stockDeclaration "List" source) (private ++ List.filter (\helper -> not (List.any (\( name, _, _ ) -> name == helper) natives)) helpers)
            |> Result.andThen
                (\bodies ->
                    parse
                        (String.join "\n\n"
                            ("module List exposing (..)"
                                :: "type List a = Nil | Cons a (List a)"
                                :: "infix right 5 (::) = cons"
                                :: "cons : a -> List a -> List a\ncons head tail = Cons head tail"
                                -- The projected sort body uses identity even without Basics in Prelude.
                                :: "identity : a -> a\nidentity x =\n  x"
                                :: (List.map (\( name, signature, args ) -> signature ++ "\n" ++ name ++ " " ++ args ++ " = Elm.Kernel.List." ++ name ++ " " ++ args) natives ++ bodies)
                            )
                        )
                        |> Result.map (\parsed -> { source = parsed, stock = True, usesMaybe = hasMaybe })
                )


stockHeader : String -> List String
stockHeader source =
    String.split "{-|" source
        |> List.head
        |> Maybe.withDefault ""
        |> String.replace "," " "
        |> String.words


{-| Extract complete one-line signatures and their unchanged Elm bodies.
This is a projection of the pinned source until all its declarations can parse.
-}
stockDeclaration : String -> String -> String -> Result { message : String } String
stockDeclaration moduleName source name =
    let
        prefix =
            name ++ " : "

        missing =
            Err { message = "Expected the upstream " ++ moduleName ++ " declaration for " ++ name }

        takeBody lines =
            case lines of
                line :: rest ->
                    if String.isEmpty line || String.startsWith " " line || String.startsWith "\t" line then
                        line :: takeBody rest

                    else
                        []

                [] ->
                    []
    in
    case String.split ("\n" ++ prefix) source of
        [ _, tail ] ->
            case String.lines tail of
                signature :: definition :: rest ->
                    if String.startsWith (name ++ " ") definition then
                        Ok (String.join "\n" ((prefix ++ signature) :: definition :: takeBody rest))

                    else
                        missing

                _ ->
                    missing

        _ ->
            missing


basicsOperators : Dict String String
basicsOperators =
    Dict.fromList
        [ ( "apR", "(|>)" ), ( "apL", "(<|)" ), ( "composeR", "(>>)" ), ( "composeL", "(<<)" )
        , ( "add", "(+)" ), ( "sub", "(-)" ), ( "mul", "(*)" ), ( "fdiv", "(/)" )
        , ( "idiv", "(//)" ), ( "pow", "(^)" )
        , ( "eq", "(==)" ), ( "neq", "(/=)" ), ( "lt", "(<)" ), ( "gt", "(>)" )
        , ( "le", "(<=)" ), ( "ge", "(>=)" )
        , ( "and", "(&&)" ), ( "or", "(||)" ), ( "append", "(++)" )
        ]


basicsBodies : List String
basicsBodies =
    [ "abs", "always", "clamp", "degrees", "identity", "logBase", "max", "min", "negate", "never", "radians", "turns", "toPolar", "fromPolar" ]


referencesBasics : Source -> List String
referencesBasics source =
    let
        qualifier =
            source.imports
                |> List.filter (\item -> item.name.text == "Basics")
                |> List.head
                |> Maybe.map (.qualifier >> .text)
                |> Maybe.withDefault "Basics"

        references =
            List.concatMap (\definition -> Bindings.free definition.params definition.body) source.definitions
                |> List.map .text
                |> Set.fromList

        needed symbol =
            Set.member (qualifier ++ "." ++ symbol) references
                || (Set.member symbol references && not (List.any (\definition -> definition.name.text == symbol) source.definitions))
    in
    List.filter needed (Dict.values basicsOperators ++ basicsBodies)
        ++ (if needed "toPolar" then
                [ "(*)", "(+)" ]

            else if needed "degrees" || needed "turns" || needed "fromPolar" then
                [ "(*)" ]

            else
                []
           )


readBasicsBodies : List String -> String -> Result { message : String } PreludeData
readBasicsBodies names source =
    let
        implementation name =
            Dict.toList basicsOperators
                |> List.filter (\( _, symbol ) -> symbol == name)
                |> List.head
                |> Maybe.map Tuple.first
                |> Maybe.withDefault name

        declaration name =
            if not (List.member name (stockHeader source)) then
                Err { message = "Expected the upstream Basics." ++ name ++ " export" }

            else
                let
                    target =
                        implementation name

                    kernel =
                        case target of
                            "eq" ->
                                "Utils.equal"

                            "neq" ->
                                "Utils.notEqual"

                            _ ->
                                if List.member target [ "lt", "gt", "le", "ge", "append" ] then
                                    "Utils." ++ target

                                else
                                    "Basics." ++ target

                    -- Preserve the upstream type but implement kernel operators
                    -- through the same lowering as the corresponding infix use.
                    project body =
                        if not (Dict.member target basicsOperators) || List.member target [ "apR", "apL", "composeR", "composeL" ] then
                            Ok body

                        else if String.contains ("\n" ++ target ++ " =\n  Elm.Kernel." ++ kernel ++ "\n") body then
                            let
                                signature =
                                    String.lines body |> List.head |> Maybe.withDefault ""
                            in
                            Ok (signature ++ "\n" ++ target ++ " x y = x " ++ String.slice 1 -1 name ++ " y")

                        else
                            Err { message = "Expected the upstream operator binding for " ++ name }
                in
                stockDeclaration "Basics" source target |> Result.andThen project
    in
    if List.any (\name -> List.member name names) [ "min", "abs", "clamp" ] && not (usesKernel "Utils" "lt" source) then
        Err { message = "Expected the upstream lt kernel binding" }

    else if (List.member "max" names || List.member "clamp" names) && not (usesKernel "Utils" "gt" source) then
        Err { message = "Expected the upstream gt kernel binding" }

    else
        traverse declaration names
            |> Result.andThen
                (\bodies ->
                    Parser.parse (String.join "\n\n" (("module Basics exposing (" ++ String.join ", " (List.map implementation names) ++ ")") :: bodies))
                        |> Result.map (\parsed -> { types = [], implementation = Just parsed })
                        |> Result.mapError (\error -> { message = error.message })
                )


readJsArray : String -> Result Error Source
readJsArray source =
    let
        header =
            stockHeader source

        supported =
            [ ( "empty", "JsArray a", [] )
            , ( "singleton", "a -> JsArray a", [ "value" ] )
            , ( "length", "JsArray a -> Int", [ "array" ] )
            , ( "initialize", "Int -> Int -> (Int -> a) -> JsArray a", [ "size", "offset", "fn" ] )
            , ( "initializeFromList", "Int -> List a -> ( JsArray a, List a )", [ "size", "list" ] )
            , ( "unsafeGet", "Int -> JsArray a -> a", [ "index", "array" ] )
            , ( "unsafeSet", "Int -> a -> JsArray a -> JsArray a", [ "index", "value", "array" ] )
            , ( "push", "a -> JsArray a -> JsArray a", [ "value", "array" ] )
            , ( "foldl", "(a -> b -> b) -> b -> JsArray a -> b", [ "fn", "initial", "array" ] )
            , ( "foldr", "(a -> b -> b) -> b -> JsArray a -> b", [ "fn", "initial", "array" ] )
            , ( "map", "(a -> b) -> JsArray a -> JsArray b", [ "fn", "array" ] )
            , ( "indexedMap", "(Int -> a -> b) -> Int -> JsArray a -> JsArray b", [ "fn", "offset", "array" ] )
            , ( "slice", "Int -> Int -> JsArray a -> JsArray a", [ "start", "end", "array" ] )
            , ( "appendN", "Int -> JsArray a -> JsArray a -> JsArray a", [ "limit", "left", "right" ] )
            ]

        project ( name, signature, params ) =
            if List.member name header && String.contains ("\n" ++ name ++ " : " ++ signature ++ "\n" ++ name ++ " =\n    Elm.Kernel.JsArray." ++ name ++ "\n") source then
                Ok (name ++ " : " ++ signature ++ "\n" ++ String.join " " (name :: params ++ [ "=", "Elm.Kernel.JsArray." ++ name ] ++ params))

            else
                Err (coreError "Elm.JsArray" ("Expected the upstream export and kernel binding for " ++ name))

        projectedModule declarations =
            String.join "\n\n"
                (("module Elm.JsArray exposing (JsArray, " ++ String.join ", " (List.map (\( name, _, _ ) -> name) supported) ++ ")")
                    :: "type JsArray a = JsArray a"
                    :: declarations
                )
    in
    if List.take 3 header /= [ "module", "Elm.JsArray", "exposing" ] || not (String.contains "\ntype JsArray a\n    = JsArray a\n" source) then
        Err (coreError "Elm.JsArray" "Expected the upstream Elm.JsArray module and opaque type")

    else
        traverse project supported
            |> Result.andThen (projectedModule >> parseSource >> Result.mapError (.message >> coreError "Elm.JsArray"))


stringListBodies : List String
stringListBodies =
    [ "replace", "split", "join", "concat" ]


stringListKernels : List ( String, String, String )
stringListKernels =
    [ ( "indexes", "String -> String -> List Int", "needle text" )
    , ( "indices", "String -> String -> List Int", "needle text" )
    , ( "lines", "String -> List String", "text" )
    , ( "words", "String -> List String", "text" )
    , ( "fromList", "List Char -> String", "chars" )
    ]


stringListValues : List String
stringListValues =
    stringListBodies ++ List.map (\( name, _, _ ) -> name) stringListKernels


referencesCoreValues : String -> List String -> Source -> Bool
referencesCoreValues moduleName names source =
    let
        imports =
            List.filter (\dependency -> dependency.name.text == moduleName) source.imports

        qualifiers =
            List.map (.qualifier >> .text) imports
                ++ (if List.any (\dependency -> dependency.qualifier.text == moduleName) source.imports then
                        []

                    else
                        [ moduleName ]
                   )

        referenced =
            List.concatMap (\definition -> Bindings.free definition.params definition.body) source.definitions
                |> List.map .text
                |> Set.fromList

        needs name =
            List.any (\qualifier -> Set.member (qualifier ++ "." ++ name) referenced) qualifiers
                || List.any (\item -> List.any (\selected -> selected.text == name) item.exposed) imports
                || (List.any .all imports && Set.member name referenced && not (List.any (\definition -> definition.name.text == name) source.definitions))
    in
    List.any needs names


readString : { lists : Bool, uncons : Bool, toInt : Bool, toFloat : Bool, fromFloat : Bool, repeat : Bool, lower : Bool, upper : Bool } -> String -> Result { message : String } PreludeData
readString needs source =
    let
        header =
            stockHeader source

        pure =
            [ "dropLeft", "dropRight", "left", "right", "fromChar", "isEmpty" ]
                ++ (if needs.lists then
                        stringListBodies

                    else
                        []
                   )
                ++ (if needs.repeat then
                        [ "repeat", "pad", "padLeft", "padRight" ]

                    else
                        []
                   )

        private =
            if needs.repeat then
                [ "repeatHelp" ]

            else
                []

        natives =
            [ ( "fromInt", "Int -> String", "value" )
            , ( "append", "String -> String -> String", "leftText rightText" )
            , ( "slice", "Int -> Int -> String -> String", "start end text" )
            , ( "startsWith", "String -> String -> Bool", "prefix text" )
            , ( "cons", "Char -> String -> String", "char text" )
            , ( "length", "String -> Int", "text" )
            , ( "trimLeft", "String -> String", "text" )
            , ( "trimRight", "String -> String", "text" )
            , ( "trim", "String -> String", "text" )
            , ( "endsWith", "String -> String -> Bool", "suffix text" )
            , ( "reverse", "String -> String", "text" )
            , ( "map", "(Char -> Char) -> String -> String", "fn text" )
            , ( "filter", "(Char -> Bool) -> String -> String", "fn text" )
            , ( "any", "(Char -> Bool) -> String -> Bool", "fn text" )
            , ( "all", "(Char -> Bool) -> String -> Bool", "fn text" )
            , ( "foldr", "(Char -> b -> b) -> b -> String -> b", "step state text" )
            , ( "contains", "String -> String -> Bool", "needle text" )
            , ( "foldl", "(Char -> b -> b) -> b -> String -> b", "step state text" )
            ]
                ++ (if needs.lower then
                        [ ( "toLower", "String -> String", "text" ) ]

                    else
                        []
                   )
                ++ (if needs.upper then
                        [ ( "toUpper", "String -> String", "text" ) ]

                    else
                        []
                   )
                ++ (if needs.lists then
                        stringListKernels

                    else
                        []
                   )
                ++ (if needs.fromFloat then
                        [ ( "fromFloat", "Float -> String", "value" ) ]

                    else
                        []
                   )
                ++ (if needs.toFloat then
                        [ ( "toFloat", "String -> Maybe Float", "text" ) ]

                    else
                        []
                   )
                ++ (if needs.toInt then
                        [ ( "toInt", "String -> Maybe Int", "text" ) ]

                    else
                        []
                   )
                ++ (if needs.uncons then
                        [ ( "uncons", "String -> Maybe (Char, String)", "text" ) ]

                    else
                        []
                   )

        public =
            pure ++ List.map (\( name, _, _ ) -> name) natives

        projection =
            "module String exposing (" ++ String.join ", " public ++ ")"
                ++ (if needs.repeat then
                        "\nimport Bitwise"

                    else
                        ""
                   )

        native ( name, signature, args ) =
            let
                kernel =
                    case name of
                        "fromInt" ->
                            "fromNumber"

                        "fromFloat" ->
                            "fromNumber"

                        "indices" ->
                            "indexes"

                        _ ->
                            name

                declaration =
                    name ++ " : " ++ signature

                binding =
                    "\n" ++ name ++ " =\n  Elm.Kernel.String." ++ kernel ++ "\n"
            in
            if String.contains binding source && String.contains ("\n" ++ declaration ++ "\n") source then
                if name == "append" then
                    Ok (declaration ++ "\nappend x y = x ++ y")

                else if name == "fromFloat" then
                    Ok (declaration ++ "\nfromFloat value = Elm.Kernel.String.fromFloat value")

                else
                    Ok (declaration ++ "\n" ++ name ++ " " ++ args ++ " = Elm.Kernel.String." ++ kernel ++ " " ++ args)

            else
                Err { message = "Expected the upstream String kernel binding for " ++ name }
    in
    if List.take 3 header /= [ "module", "String", "exposing" ] || not (List.all (\name -> List.member name header) public) then
        Err { message = "Expected the upstream String module and its exports" }

    else if not (List.member "indexes" header && usesKernel "String" "indexes" source && String.contains "\nindexes : String -> String -> List Int\n" source) then
        Err { message = "Expected the upstream String.indexes export and kernel binding" }

    else
        Result.map2 List.append (traverse (stockDeclaration "String" source) (pure ++ private)) (traverse native natives)
            |> Result.andThen
                (\bodies ->
                    Parser.parse (String.join "\n\n" (projection :: bodies))
                        |> Result.map (\parsed -> { types = [], implementation = Just parsed })
                        |> Result.mapError (\error -> { message = error.message })
                )


readChar : Bool -> Bool -> String -> Result { message : String } PreludeData
readChar withToLower withToUpper source =
    let
        header =
            stockHeader source

        pure =
            [ "isAlpha", "isAlphaNum", "isDigit", "isHexDigit", "isLower", "isOctDigit", "isUpper" ]

        natives =
            [ ( "toCode", "Char -> Int" )
            , ( "fromCode", "Int -> Char" )
            , ( "toLower", "Char -> Char" )
            , ( "toLocaleLower", "Char -> Char" )
            , ( "toUpper", "Char -> Char" )
            , ( "toLocaleUpper", "Char -> Char" )
            ]

        native ( name, signature ) =
            if not (usesKernel "Char" name source && String.contains ("\n" ++ name ++ " : " ++ signature ++ "\n") source) then
                Err { message = "Expected the upstream Char signature and kernel binding for " ++ name }

            else if List.member name [ "toLower", "toLocaleLower" ] && not withToLower then
                Ok Nothing

            else if List.member name [ "toUpper", "toLocaleUpper" ] && not withToUpper then
                Ok Nothing

            else
                Ok (Just (name ++ " : " ++ signature ++ "\n" ++ name ++ " value = Elm.Kernel.Char." ++ name ++ " value"))
    in
    if List.take 3 header /= [ "module", "Char", "exposing" ] || not (List.all (\name -> List.member name header) ("Char" :: pure ++ List.map Tuple.first natives)) then
        Err { message = "Expected the upstream Char module and its exports" }

    else if not (String.contains "\ntype Char = Char -- NOTE: The compiler provides the real implementation.\n" source && String.contains "\nimport Basics exposing (Bool, Int, (&&), (||), (>=), (<=))\nimport Elm.Kernel.Char\n" source) then
        Err { message = "Expected the upstream Char type and imports" }

    else
        Result.map2 (\bodies wrappers -> bodies ++ List.filterMap identity wrappers)
            (traverse (stockDeclaration "Char" source) pure)
            (traverse native natives)
            |> Result.andThen
                (\bodies ->
                    Parser.parse (String.join "\n\n" ("module Char exposing (..)" :: bodies))
                        |> Result.map (\parsed -> { types = [], implementation = Just parsed })
                        |> Result.mapError (\error -> { message = error.message })
                )


type alias PreludeData =
    { types : List CustomType, implementation : Maybe Source }


readPreludeData : Bool -> String -> String -> Result { message : String } PreludeData
readPreludeData hasMaybe name source =
    let
        supported =
            case name of
                "Maybe" ->
                    [ "andThen", "map", "map2", "map3", "map4", "map5", "withDefault" ]

                "Result" ->
                    [ "andThen", "map", "map2", "map3", "map4", "map5", "mapError", "withDefault" ]
                        ++ (if hasMaybe then
                                [ "fromMaybe", "toMaybe" ]

                            else
                                []
                           )

                "Tuple" ->
                    [ "first", "mapBoth", "mapFirst", "mapSecond", "pair", "second" ]

                _ ->
                    []
    in
    if List.isEmpty supported then
        Parser.parseCoreData name source
            |> Result.map (\decl -> { types = [ decl ], implementation = Nothing })
            |> Result.mapError (\error -> { message = error.message })

    else
        Parser.parse source
            |> Result.mapError (\error -> { message = error.message })
            |> Result.andThen
                (\parsed ->
                    let
                        typeNames =
                            if name == "Tuple" then
                                []

                            else
                                [ name ]

                        exposed =
                            List.all (\typeName -> List.any (\item -> item.name.text == typeName && item.open) parsed.exportedTypes) typeNames

                        selected item =
                            List.member item.text supported

                        exports =
                            exportNames parsed |> List.filter selected

                        definitions =
                            List.filter (.name >> selected) parsed.definitions
                    in
                    if parsed.name.text /= name || not exposed || List.map (.name >> .text) parsed.customTypes /= typeNames then
                        Err { message = "Expected the upstream " ++ name ++ " type and module" }

                    else if List.sort (List.map .text exports) /= List.sort supported || List.sort (List.map (.name >> .text) definitions) /= List.sort supported then
                        Err { message = "Expected definitions and exports for " ++ String.join ", " supported }

                    else
                        Ok
                            { types = parsed.customTypes
                            , implementation =
                                Just
                                    { parsed
                                        | definitions = definitions
                                        , signatures = List.filter (Tuple.first >> selected) parsed.signatures
                                    }
                            }
                )


{-| Read the supported interface from the pinned upstream module. Its other
exports and bodies stay intact but are not compiled by this subset yet.
-}
readBasics : String -> Result { message : String } ()
readBasics source =
    let
        header =
            String.split "{-|" source |> List.head |> Maybe.withDefault ""

        declarations =
            String.lines source
                |> List.filter (String.startsWith "infix ")
                |> List.map String.words

        check ( symbol, fixity, target ) =
            let
                operator =
                    "(" ++ symbol ++ ")"

                matches =
                    List.filter (\words -> List.head (List.drop 3 words) == Just operator) declarations
            in
            if not (String.contains operator header) then
                Err { message = "Missing exported operator " ++ operator }

            else if matches /= [ "infix" :: fixity ++ [ operator, "=", target ] ] then
                Err { message = "Expected the upstream fixity and binding for " ++ operator }

            else
                Ok target

        checkKernel target =
            if usesKernel "Basics" target source then
                Ok ()

            else
                Err { message = "Expected " ++ target ++ " to use Elm.Kernel.Basics." ++ target }

        verifyComposition =
            traverse check [ ( "<<", [ "left", "9" ], "composeL" ), ( ">>", [ "right", "9" ], "composeR" ) ]
                |> Result.andThen
                    (\_ ->
                        if String.contains "\ncomposeL g f x =\n  g (f x)\n" source && String.contains "\ncomposeR f g x =\n  g (f x)\n" source then
                            Ok ()

                        else
                            Err { message = "Expected the upstream << and >> implementations" }
                    )

        verifyPipeDefinitions =
            traverse check [ ( "|>", [ "left", "0" ], "apR" ), ( "<|", [ "right", "0" ], "apL" ) ]
                |> Result.andThen
                    (\_ ->
                        if String.contains "\napR x f =\n  f x\n" source && String.contains "\napL f x =\n  f x\n" source then
                            Ok ()

                        else
                            Err { message = "Expected the upstream |> and <| implementations" }
                    )
    in
    if not (List.member "Never" (stockHeader source) && String.contains "\ntype Never = JustOneMore Never\n" source) then
        Err { message = "Expected the upstream opaque Never type" }

    else if String.startsWith "module Basics exposing" header then
        traverse check [ ( "+", [ "left", "6" ], "add" ), ( "-", [ "left", "6" ], "sub" ), ( "*", [ "left", "7" ], "mul" ), ( "^", [ "right", "8" ], "pow" ), ( "//", [ "left", "7" ], "idiv" ), ( "/", [ "left", "7" ], "fdiv" ), ( "&&", [ "right", "3" ], "and" ), ( "||", [ "right", "2" ], "or" ) ]
            |> Result.andThen (traverse checkKernel)
            |> Result.andThen
                (\_ ->
                    traverse check
                        [ ( "==", [ "non", "4" ], "eq" ), ( "/=", [ "non", "4" ], "neq" )
                        , ( "<", [ "non", "4" ], "lt" ), ( ">", [ "non", "4" ], "gt" )
                        , ( "<=", [ "non", "4" ], "le" ), ( ">=", [ "non", "4" ], "ge" )
                        ]
                )
            |> Result.andThen
                (\_ ->
                    let
                        verify ( name, signature ) =
                            if usesKernel "Basics" name source && String.contains ("\n" ++ name ++ " : " ++ signature ++ "\n") source && List.member name (stockHeader source) then
                                Ok ()

                            else
                                Err { message = "Expected the upstream " ++ name ++ " export and kernel binding" }
                    in
                    traverse verify [ ( "toFloat", "Int -> Float" ), ( "floor", "Float -> Int" ), ( "ceiling", "Float -> Int" )
                        , ( "pi", "Float" ), ( "e", "Float" ), ( "round", "Float -> Int" ), ( "truncate", "Float -> Int" ), ( "sqrt", "Float -> Float" )
                        , ( "isNaN", "Float -> Bool" ), ( "isInfinite", "Float -> Bool" ), ( "xor", "Bool -> Bool -> Bool" )
                        , ( "remainderBy", "Int -> Int -> Int" )
                        , ( "cos", "Float -> Float" ), ( "sin", "Float -> Float" ), ( "tan", "Float -> Float" )
                        , ( "acos", "Float -> Float" ), ( "asin", "Float -> Float" ), ( "atan", "Float -> Float" )
                        , ( "atan2", "Float -> Float -> Float" ) ]
                )
            |> Result.andThen (\_ -> check ( "++", [ "right", "5" ], "append" ))
            |> Result.andThen
                (\target ->
                    if not (usesKernel "Utils" target source) then
                        Err { message = "Expected append to use Elm.Kernel.Utils.append" }

                    else if not (usesKernel "Basics" "modBy" source && String.contains "\nmodBy : Int -> Int -> Int\n" source && List.member "modBy" (String.words (String.replace "," " " header))) then
                        Err { message = "Expected the upstream modBy export and kernel binding" }

                    else if not (usesKernel "Basics" "not" source && String.contains "\nnot : Bool -> Bool\n" source && List.member "not" (String.words (String.replace "," " " header))) then
                        Err { message = "Expected the upstream not export and kernel binding" }

                    else
                        verifyPipeDefinitions
                            |> Result.andThen (\_ -> verifyComposition)
                            |> Result.andThen
                                (\_ ->
                                    let
                                        exports =
                                            String.words (String.replace "," " " header)
                                    in
                                    if List.member "compare" exports && List.member "Order(..)" exports && usesKernel "Utils" "compare" source && String.contains "\ncompare : comparable -> comparable -> Order\n" source && String.contains "\ntype Order = LT | EQ | GT\n" source then
                                        Ok ()

                                    else
                                        Err { message = "Expected the upstream Basics.compare and Order declarations" }
                                )
                )

    else
        Err { message = "Expected the upstream Basics module" }


usesKernel : String -> String -> String -> Bool
usesKernel moduleName name source =
    String.contains ("\n" ++ name ++ " =\n  Elm.Kernel." ++ moduleName ++ "." ++ name ++ "\n") source


type alias NativeFunction =
    { name : String, arity : Int, body : List Instruction }


readBitwise : String -> Result { message : String } (List NativeFunction)
readBitwise source =
    let
        header =
            String.split "{-|" source |> List.head |> Maybe.withDefault ""

        exports =
            String.replace "," " " header
                |> String.words
                |> List.drop 3
                |> List.filter (\word -> word /= "(" && word /= ")")
                |> List.sort

        loadWord slot =
            [ Wasm.LocalGet slot, Wasm.I32WrapI64 ]

        binary name instruction =
            { name = name, arity = 2, body = loadWord 0 ++ loadWord 1 ++ [ instruction, Wasm.I64ExtendI32S ] }

        shift name instruction extend =
            -- Elm takes the shift count first; Wasm takes the value first.
            { name = name, arity = 2, body = loadWord 1 ++ loadWord 0 ++ [ instruction, extend ] }

        functions =
            [ binary "and" Wasm.I32And
            , binary "or" Wasm.I32Or
            , binary "xor" Wasm.I32Xor
            , { name = "complement", arity = 1, body = loadWord 0 ++ [ Wasm.I32Const -1, Wasm.I32Xor, Wasm.I64ExtendI32S ] }
            , shift "shiftLeftBy" Wasm.I32Shl Wasm.I64ExtendI32S
            , shift "shiftRightBy" Wasm.I32ShrS Wasm.I64ExtendI32S
            , shift "shiftRightZfBy" Wasm.I32ShrU Wasm.I64ExtendI32U
            ]

        check function =
            let
                signature =
                    String.join " -> " (List.repeat (function.arity + 1) "Int")
            in
            if usesKernel "Bitwise" function.name source && String.contains ("\n" ++ function.name ++ " : " ++ signature ++ "\n") source then
                Ok function

            else
                Err { message = "Expected the upstream signature and Elm.Kernel.Bitwise binding for " ++ function.name }
    in
    if String.startsWith "module Bitwise exposing" header && exports == List.sort (List.map .name functions) then
        traverse check functions

    else
        Err { message = "Expected the upstream Bitwise export list" }


isBytesModule : String -> Bool
isBytesModule name =
    List.member name [ "Bytes", "Bytes.Encode", "Bytes.Decode" ]


readBytes : String -> String -> Result Error Source
readBytes name source =
    let
        parse text =
            parseSource text |> Result.mapError (inModule name)
    in
    case name of
        "Bytes" ->
            if String.contains "\ntype Bytes = Bytes\n" source && String.contains "\ntype Endianness = LE | BE\n" source && String.contains "\nwidth : Bytes -> Int\nwidth =\n  Elm.Kernel.Bytes.width\n" source then
                parse "module Bytes exposing (Bytes, width, Endianness(..))\ntype Bytes = Bytes\ntype Endianness = LE | BE\nwidth : Bytes -> Int\nwidth value = Elm.Kernel.Bytes.width value"

            else
                Err (coreError name "Expected elm/bytes 1.0.8 declarations")

        "Bytes.Encode" ->
            let
                binding =
                    "\nencode =\n  Elm.Kernel.Bytes.encode\n"

                implementation =
                    "\nencode builder =\n    let\n        target = Elm.Kernel.Bytes.allocate (getWidth builder)\n    in\n    Elm.Kernel.Bytes.finish target (write builder target 0)\n"
            in
            if String.contains binding source then
                source
                    |> String.replace binding implementation
                    |> String.replace "\ngetStringWidth =\n  Elm.Kernel.Bytes.getStringWidth\n" "\ngetStringWidth str =\n  Elm.Kernel.Bytes.getStringWidth str\n"
                    |> parse

            else
                Err (coreError name "Expected the upstream Bytes.Encode binding")

        _ ->
            parse source


readSet : String -> Result Error Source
readSet source =
    parseSource source
        |> Result.mapError (inModule "Set")
        |> Result.andThen
            (\parsed ->
                case parsed.exports of
                    Only values ->
                        if parsed.name.text == "Set" && List.any (\value -> value.text == "map") values then
                            Ok parsed

                        else
                            Err (coreError "Set" "Expected the upstream Set module and its exports")

                    All ->
                        Err (coreError "Set" "Expected the upstream Set module and its exports")
            )


parseSource : String -> Result Error Source
parseSource source =
    Parser.parse source
        |> Result.mapError (\error -> { stage = "Parse", message = error.message, offset = Just error.position, endOffset = Nothing })


inModule : String -> Error -> Error
inModule name error =
    { error | message = name ++ ".elm: " ++ error.message }


locateImport : Bool -> String -> Result Error a -> Result Error a
locateImport root owner result =
    if root then
        result

    else
        Result.mapError (inModule owner) result


loadImports : Set String -> List { name : String, source : String } -> List { name : String, source : String } -> Source -> Result Error (List Source)
loadImports trusted core inputs entry =
    let
        supplied =
            Dict.fromList (List.map (\item -> ( item.name, item.source )) inputs)

        walk : Set String -> Source -> Bool -> ( Set String, List Source ) -> Result Error ( Set String, List Source )
        walk active current root state =
            let
                visit : Parser.Import -> ( Set String, List Source ) -> Result Error ( Set String, List Source )
                visit dependency (( seen, _ ) as existing) =
                    let
                        name =
                            dependency.name

                        loadCore : (String -> Result Error Source) -> Result Error Source
                        loadCore reader =
                            core
                                |> List.filter (\moduleSource -> moduleSource.name == name.text)
                                |> List.head
                                |> Maybe.map .source
                                |> Result.fromMaybe (coreError name.text "Module source was not provided")
                                |> Result.andThen reader

                        load =
                            (if name.text == "Elm.JsArray" then
                                loadCore readJsArray

                             else if isBytesModule name.text then
                                loadCore (readBytes name.text)

                             else if name.text == "Set" then
                                loadCore readSet

                             else
                                Dict.get name.text supplied
                                    |> Result.fromMaybe (at name.span ("Missing module: " ++ name.text))
                                    |> locateImport root current.name.text
                                    |> Result.andThen (\text -> parseSource text |> Result.mapError (inModule name.text))
                            )
                                |> Result.andThen
                                    (\parsed ->
                                        if parsed.name.text == name.text then
                                            Ok parsed

                                        else
                                            Err (inModule name.text (at parsed.name.span ("Expected module " ++ name.text ++ ", got " ++ parsed.name.text)))
                                    )
                    in
                    if Set.member name.text active then
                        Err (at name.span ("Cyclic module import: " ++ name.text)) |> locateImport root current.name.text

                    else if Set.member name.text trusted || Set.member name.text seen then
                        Ok existing

                    else
                        load
                            |> Result.andThen (\parsed -> walk (Set.insert name.text active) parsed False existing)
                            |> Result.map (Tuple.mapFirst (Set.insert name.text))
            in
            Result.map2 (\_ _ -> ())
                (unique "module import" (List.map (\item -> ( item.name, () )) current.imports))
                (unique "import qualifier" (List.map (\item -> ( item.qualifier, () )) current.imports))
                |> locateImport root current.name.text
                |> Result.andThen (\_ -> List.foldl (\dependency -> Result.andThen (visit dependency)) (Ok state) current.imports)
                |> Result.map
                    (\( seen, ordered ) ->
                        if root then
                            ( seen, ordered )

                        else
                            ( seen, current :: ordered )
                    )
    in
    if Dict.size supplied /= List.length inputs then
        Err (problem "Compile" Nothing "Duplicate supplied module name")

    else
        case List.filter (\item -> Set.member item.name trusted || item.name == "Elm.JsArray" || item.name == "Set" || isBytesModule item.name) inputs |> List.head of
            Just item ->
                Err (problem "Compile" Nothing ("Supply " ++ item.name ++ " as a trusted core module, not an application module"))

            Nothing ->
                walk (Set.singleton entry.name.text) entry True ( Set.empty, [] )
                    |> Result.map (Tuple.second >> List.reverse)


problem : String -> Maybe Span -> String -> Error
problem stage span message =
    { stage = stage, message = message, offset = Maybe.map .start span, endOffset = Maybe.map .end span }


at : Span -> String -> Error
at span =
    problem "Compile" (Just span)


coreError : String -> String -> Error
coreError name message =
    problem "Core" Nothing (name ++ ".elm: " ++ message)


type alias StaticStrings =
    { offsets : Dict String Int, chunks : List (List Int), next : Int }


staticStrings : ExportProfile -> List Source -> StaticStrings
staticStrings profile sources =
    let
        initial =
            { offsets = Dict.empty, chunks = [], next = CustomRuntime.staticStringBase }

        add : String -> StaticStrings -> StaticStrings
        add text pool =
            let
                bytes =
                    CustomRuntime.staticStringBytes text
            in
            { offsets = Dict.insert text pool.next pool.offsets, chunks = bytes :: pool.chunks, next = pool.next + CustomRuntime.expandedByteCount bytes }
    in
    case profile of
        BootstrapProfile ->
            List.concatMap .textLiterals sources |> Set.fromList |> Set.toList |> List.foldl add initial

        _ ->
            initial


lower : ExportProfile -> Bool -> Source -> List Source -> Maybe ListModule -> List PreludeData -> Bool -> List NativeFunction -> Result Error ( Core.Module, List FunctionExport )
lower profile fuseStringSuffix source libraries listModule importedData basics bitwise =
    if List.isEmpty source.definitions then
        Err (problem "Compile" Nothing "Define at least one function or integer value")

    else
        let
            appSources =
                source :: libraries

            core =
                Maybe.map .source listModule

            listImports =
                if Maybe.map .usesMaybe listModule == Just True then
                    List.filter (\decl -> decl.name.text == "Maybe") coreTypes

                else
                    []

            appCount =
                List.foldl (\item count -> List.length item.definitions + count) 0 appSources

            listCount =
                core |> Maybe.map (.definitions >> List.length) |> Maybe.withDefault 0

            dataSources =
                List.filterMap .implementation importedData

            coreCount =
                List.foldl (\item count -> List.length item.definitions + count) listCount dataSources

            ( nativeModules, nativeFunctions ) =
                linkBitwise (appCount + coreCount) bitwise

            liftStart =
                appCount + coreCount + List.length nativeFunctions

            entryLifts =
                localIndices liftStart source

            plan library ( nextFunction, nextLift, reversed ) =
                let
                    lifts =
                        localIndices nextLift library
                in
                ( nextFunction + List.length library.definitions, nextLift + Dict.size lifts, { source = library, start = nextFunction, lifts = lifts } :: reversed )

            ( _, coreLiftStart, reversedPlans ) =
                List.foldl plan ( List.length source.definitions, liftStart + Dict.size entryLifts, [] ) libraries

            coreLifts =
                core |> Maybe.map (localIndices coreLiftStart) |> Maybe.withDefault Dict.empty

            ( _, allocatorIndex, dataPlans ) =
                List.foldl plan ( appCount + listCount, coreLiftStart + Dict.size coreLifts, [] ) dataSources

            coreTypes =
                (if basics then
                    [ builtinOrder, builtinNever ]

                 else
                    []
                )
                    ++ (core |> Maybe.map .customTypes |> Maybe.withDefault [])
                    ++ List.concatMap .types importedData

            tuples =
                List.concatMap .tuples (dataSources ++ appSources ++ (Maybe.map List.singleton core |> Maybe.withDefault []))
                    |> List.map (\( name, arity ) -> ( arity, ( name, arity ) ))
                    |> Dict.fromList
                    |> Dict.values
                    |> List.map builtinTuple

            usesRecords =
                List.any .usesRecords appSources || (Maybe.map .usesRecords core == Just True)

            pool =
                staticStrings profile (appSources ++ dataSources ++ (Maybe.map List.singleton core |> Maybe.withDefault []))

            recordKeys =
                if List.any .usesRows appSources then
                    List.concatMap .recordKeys (appSources ++ dataSources ++ (Maybe.map List.singleton core |> Maybe.withDefault []))
                        |> Set.fromList
                        |> Set.toList
                        |> List.indexedMap (\index field -> ( field, index + 1 ))
                        |> Dict.fromList

                else
                    Dict.empty
        in
        checkPipes basics source libraries
            |> Result.andThen (\_ -> baseDataContext allocatorIndex coreTypes tuples basics recordKeys)
            |> Result.map (\base -> { base | fuseStringSuffix = fuseStringSuffix, staticStrings = pool.offsets, compactParses = profile == BootstrapProfile })
            |> Result.andThen
                (\base ->
                    lowerCore base dataPlans listImports coreLifts appCount listModule
                        |> Result.andThen
                            (\( operators, coreGroups ) ->
                                lowerPreludeFunctions base nativeModules operators dataPlans
                                    |> Result.map (\( helpers, dataGroups ) -> ( Dict.union operators helpers, coreGroups ++ dataGroups ))
                            )
                        |> Result.andThen
                            (\( operators, coreGroups ) ->
                                List.foldl (\library -> Result.andThen (lowerLibrary base operators library))
                                    (Ok ( Dict.union nativeModules (preludeExports basics coreTypes dataSources base operators), base, nativeFunctions :: coreGroups ))
                                    (List.reverse reversedPlans)
                                    |> Result.andThen
                                        (\( public, latest, dependencyGroups ) ->
                                            moduleDataScope base latest public source
                                                |> Result.andThen (declareTypes "" source)
                                                |> Result.andThen
                                                    (\context ->
                                                        prepareFunctions context 0 source
                                                            |> Result.andThen (lowerEntry profile context operators public source entryLifts)
                                                            |> Result.map
                                                                (\( exports, groups ) ->
                                                                    assemble usesRecords context (List.concat (List.reverse pool.chunks)) (groups ++ dependencyGroups) exports
                                                                )
                                                    )
                                        )
                            )
                )


checkPipes : Bool -> Source -> List Source -> Result Error ()
checkPipes basics entry libraries =
    if basics then
        Ok ()

    else
        let
            missing span =
                at span "Pipe operators require a Basics import in Prelude.elm"
        in
        case entry.firstPipe of
            Just span ->
                Err (missing span)

            Nothing ->
                case List.filterMap (\source -> Maybe.map (missing >> inModule source.name.text) source.firstPipe) libraries |> List.head of
                    Just error ->
                        Err error

                    Nothing ->
                        Ok ()


linkBitwise : Int -> List NativeFunction -> ( Dict String ModuleExports, List IndexedFunction )
linkBitwise start functions =
    let
        link offset function =
            let
                index =
                    start + offset

                name =
                    { text = function.name, span = { start = 0, end = 0 } }

                -- Native functions have a normal callable signature but no source body to lower.
                definition =
                    { name = name, params = List.repeat function.arity name, body = { span = name.span, node = IntLiteral 0 } }
            in
            ( ( function.name, { index = index, definition = definition, signature = integerSignature function.arity, implicit = False } )
            , indexedFunction index function.arity { kind = Integer, code = function.body, localLimit = function.arity, lifted = [] }
            )

        ( names, bodies ) =
            List.indexedMap link functions |> List.unzip
    in
    ( if List.isEmpty names then
        Dict.empty

      else
        Dict.singleton "Bitwise" { functions = Dict.fromList names, types = Dict.empty }
    , bodies
    )


type alias ModulePlan =
    { source : Source, start : Int, lifts : Dict Int Int }


restrictTypes : List String -> DataContext -> DataContext
restrictTypes allowed context =
    let
        names =
            Set.fromList allowed
    in
    { context
        | types = { variants = Dict.filter (\name _ -> Set.member name names) context.types.variants, aliases = Dict.empty, pendingAliases = Dict.empty }
        , constructors = Dict.filter (\_ constructor -> Set.member constructor.owner names) context.constructors
    }


preludeExports : Bool -> List CustomType -> List Source -> DataContext -> Functions -> Dict String ModuleExports
preludeExports basics types sources context functions =
    let
        exportsOf owner =
            let
                prefix =
                    owner ++ "."
            in
            Dict.toList functions
                |> List.filter (Tuple.first >> String.startsWith prefix)
                |> List.map (Tuple.mapFirst (String.dropLeft (String.length prefix)))
                |> Dict.fromList

        expose : CustomType -> Dict String ModuleExports -> Dict String ModuleExports
        expose decl modules =
            let
                name =
                    decl.name.text

                owner =
                    if basics && List.member name [ "Order", "Never" ] then
                        "Basics"

                    else
                        name

                constructors =
                    if name == "List" || (basics && name == "Never") then
                        Dict.empty

                    else
                        Dict.get name context.catalog |> Maybe.withDefault [] |> Dict.fromList

                previous =
                    Dict.get owner modules |> Maybe.map .types |> Maybe.withDefault Dict.empty
            in
            case Dict.get name context.types.variants of
                Just info ->
                    Dict.insert owner { functions = exportsOf owner, types = Dict.insert name (PublicCustom info constructors) previous } modules

                Nothing ->
                    modules

        exposeSource source =
            let
                name =
                    source.name.text

                typeExports =
                    if name == "Char" then
                        Dict.singleton "Char" (PublicAlias { params = [], kind = Character, constructor = Nothing })

                    else
                        Dict.empty
            in
            ( name, { functions = exportsOf name, types = typeExports } )
    in
    Dict.union
        (List.foldl expose Dict.empty types)
        (List.map exposeSource sources |> Dict.fromList)


basicsFunctions : List String
basicsFunctions =
    [ "ceiling", "compare", "e", "floor", "isInfinite", "isNaN", "modBy", "not", "pi", "remainderBy", "round", "sqrt", "toFloat", "truncate", "xor", "cos", "sin", "tan", "acos", "asin", "atan", "atan2" ] ++ basicsBodies


moduleDataScope : DataContext -> DataContext -> Dict String ModuleExports -> Source -> Result Error DataContext
moduleDataScope base latest modules source =
    let
        add : Parser.Import -> DataContext -> Result Error DataContext
        add item current =
            let
                public =
                    Dict.get item.name.text modules |> Maybe.map .types |> Maybe.withDefault Dict.empty

                prefix =
                    item.qualifier.text ++ "."

                qualify : String -> PublicType -> DataContext -> DataContext
                qualify name binding scope =
                    bindType (prefix ++ name) (\key -> prefix ++ key) binding scope

                expose : TypeExposure -> DataContext -> Result Error DataContext
                expose selection scope =
                    let
                        name =
                            selection.name

                        attach : PublicType -> Result Error DataContext
                        attach binding =
                            let
                                selected =
                                    case binding of
                                        PublicCustom info constructors ->
                                            PublicCustom info
                                                (if selection.open then
                                                    constructors

                                                 else
                                                    Dict.empty
                                                )

                                        PublicAlias _ ->
                                            binding

                                alreadyImported =
                                    case selected of
                                        PublicCustom info _ ->
                                            Dict.get name.text scope.types.variants == Just info

                                        PublicAlias _ ->
                                            False
                            in
                            if selection.open && Dict.isEmpty (typeConstructors binding) then
                                Err (at name.span (item.name.text ++ " does not expose constructors of " ++ name.text))

                            else if alreadyImported then
                                Ok scope

                            else if hasType name.text scope.types then
                                Err (at name.span ("Ambiguous imported type: " ++ name.text))

                            else
                                let
                                    constructorNames =
                                        case selected of
                                            PublicCustom _ constructors ->
                                                Dict.keys constructors

                                            PublicAlias alias_ ->
                                                Maybe.map (always [ name.text ]) alias_.constructor |> Maybe.withDefault []
                                in
                                case List.filter (\key -> hasConstructor key scope) constructorNames of
                                    collision :: _ ->
                                        Err (at name.span ("Ambiguous imported constructor: " ++ collision))

                                    [] ->
                                        Ok (bindType name.text identity selected scope)
                    in
                    if item.name.text == "Basics" && Dict.member "Basics" modules && not selection.open && List.member name.text [ "Bool", "Int", "Float" ] then
                        Ok scope

                    else
                        Dict.get name.text public
                            |> Result.fromMaybe (at name.span (item.name.text ++ " does not expose type " ++ name.text))
                            |> Result.andThen attach

                selectedTypes =
                    if item.all then
                        Dict.toList public
                            |> List.map
                                (\( key, binding ) ->
                                    { name = { text = key, span = item.name.span }, open = not (Dict.isEmpty (typeConstructors binding)) }
                                )

                    else
                        List.reverse item.types
            in
            List.foldl (\itemType -> Result.andThen (expose itemType))
                (Ok (Dict.foldl qualify current public))
                selectedTypes

        qualifiers =
            Set.fromList (List.map (.qualifier >> .text) source.imports)

        basicsQualifier =
            case List.filter (\item -> item.name.text == "Basics") source.imports |> List.head of
                Just item ->
                    Just item.qualifier.text

                Nothing ->
                    if Set.member "Basics" qualifiers then
                        Nothing

                    else
                        Just "Basics"

        initial =
            if basicsQualifier == Just "Basics" && not (Set.member "Basics" qualifiers) then
                let
                    qualify : String -> PublicType -> DataContext -> DataContext
                    qualify name binding scope =
                        bindType ("Basics." ++ name) (\key -> "Basics." ++ key) binding scope
                in
                Dict.get "Basics" modules |> Maybe.map (\public -> Dict.foldl qualify base public.types) |> Maybe.withDefault base

            else
                base
    in
    List.foldl (\item -> Result.andThen (add item))
        (Ok
            { initial
                | constructors = if base.basics then Dict.remove "JustOneMore" initial.constructors else initial.constructors
                , catalog = latest.catalog
                , nextConstructor = latest.nextConstructor
                , nextAlias = latest.nextAlias
                , importedQualifiers = qualifiers
                , basicsQualifier = basicsQualifier
            }
        )
        source.imports


hasType : String -> TypeContext -> Bool
hasType name context =
    Dict.member name context.variants || Dict.member name context.aliases


hasConstructor : String -> DataContext -> Bool
hasConstructor name context =
    Dict.member name context.constructors || (recordAlias name context.types /= Nothing)


recordAlias : String -> TypeContext -> Maybe RecordInfo
recordAlias name context =
    Dict.get name context.aliases |> Maybe.andThen .constructor


typeConstructors : PublicType -> Dict String Constructor
typeConstructors binding =
    case binding of
        PublicCustom _ constructors ->
            constructors

        PublicAlias _ ->
            Dict.empty


bindType : String -> (String -> String) -> PublicType -> DataContext -> DataContext
bindType name qualify binding scope =
    let
        types =
            scope.types
    in
    case binding of
        PublicCustom info constructors ->
            { scope
                | types = { types | variants = Dict.insert name info types.variants }
                , constructors =
                    Dict.toList constructors
                        |> List.foldl (\( key, constructor ) -> Dict.insert (qualify key) constructor) scope.constructors
            }

        PublicAlias alias_ ->
            { scope | types = { types | aliases = Dict.insert name alias_ types.aliases } }


publicTypes : DataContext -> Source -> Result Error (Dict String PublicType)
publicTypes context source =
    let
        declarations =
            Set.fromList (List.map (.name >> .text) source.customTypes)

        aliases =
            Set.fromList (List.map (.name >> .text) source.aliases)

        selected =
            case source.exports of
                All ->
                    List.map (\decl -> { name = decl.name, open = True }) source.customTypes
                        ++ List.map (\alias_ -> { name = alias_.name, open = False }) source.aliases

                Only _ ->
                    source.exportedTypes

        expose : TypeExposure -> Result Error ( String, PublicType )
        expose item =
            let
                name =
                    item.name

                unavailable =
                    at name.span ("Exported type is not defined: " ++ name.text)
            in
            if Set.member name.text declarations then
                Dict.get name.text context.types.variants
                    |> Result.fromMaybe unavailable
                    |> Result.map
                        (\info ->
                            ( name.text
                            , PublicCustom info
                                (if item.open then
                                    Dict.get info.identity context.catalog |> Maybe.withDefault [] |> Dict.fromList

                                 else
                                    Dict.empty
                                )
                            )
                        )

            else if Set.member name.text aliases then
                if item.open then
                    Err (at name.span ("Expose type alias " ++ name.text ++ " without (..)"))

                else
                    Dict.get name.text context.types.aliases
                        |> Result.fromMaybe unavailable
                        |> Result.map (PublicAlias >> Tuple.pair name.text)

            else
                Err unavailable
    in
    unique "type export" (List.map (\item -> ( item.name, () )) selected)
        |> Result.andThen (\_ -> traverse expose selected)
        |> Result.map Dict.fromList


importedFunctions : Dict String ModuleExports -> Source -> Result Error Functions
importedFunctions modules source =
    let
        locals =
            List.map (.name >> .text) source.definitions |> Set.fromList

        references =
            source.definitions
                |> List.concatMap (\definition -> Bindings.free definition.params definition.body)
                |> List.map .text
                |> Set.fromList

        add : Parser.Import -> Functions -> Result Error Functions
        add item names =
            let
                public =
                    Dict.get item.name.text modules |> Maybe.map .functions |> Maybe.withDefault Dict.empty

                qualified =
                    Dict.toList public
                        |> List.map (Tuple.mapFirst (\name -> item.qualifier.text ++ "." ++ name))
                        |> Dict.fromList

                expose : Name -> Functions -> Result Error Functions
                expose name imported =
                    if Dict.member name.text imported then
                        Err (at name.span ("Ambiguous imported value: " ++ name.text))

                    else if item.name.text == "Basics" && Dict.member "Basics" modules && List.member name.text basicsFunctions then
                        Ok imported

                    else if item.name.text == "List" && name.text == "::" && Dict.member "List" modules then
                        Ok imported

                    else
                        Dict.get name.text public
                            |> Result.fromMaybe (at name.span (item.name.text ++ " does not expose " ++ name.text))
                            |> Result.map (\function -> Dict.insert name.text { function | implicit = True } imported)
                selected =
                    if item.all then
                        Dict.keys public
                            |> List.filter (\key -> Set.member key references && not (Set.member key locals))
                            |> List.map (\key -> { text = key, span = item.name.span })

                    else
                        List.reverse item.exposed
            in
            List.foldl (\name -> Result.andThen (expose name)) (Ok (Dict.union qualified names)) selected
    in
    List.foldl (\item -> Result.andThen (add item)) (Ok Dict.empty) source.imports


lowerLibrary : DataContext -> Functions -> ModulePlan -> ( Dict String ModuleExports, DataContext, List (List IndexedFunction) ) -> Result Error ( Dict String ModuleExports, DataContext, List (List IndexedFunction) )
lowerLibrary base operators plan ( modules, latest, lowered ) =
    let
        source =
            plan.source
    in
    moduleDataScope base latest modules source
        |> Result.map
            (\context ->
                { context
                    | jsArrayKernel = source.name.text == "Elm.JsArray"
                    , byteKernel = isBytesModule source.name.text
                    , compactParses = context.compactParses && source.name.text == "MicroElm.Compiler"
                }
            )
        |> Result.andThen (declareTypes (source.name.text ++ ".") source)
        |> Result.andThen
            (\context ->
                prepareFunctions context plan.start source
                    |> Result.andThen (lowerApplication Set.empty context operators modules source plan.lifts)
                    |> Result.andThen
                        (\( inferred, groups ) ->
                            Result.map2
                                (\functions types ->
                                    ( Dict.insert source.name.text { functions = functions, types = types } modules
                                    , context
                                    , groups ++ lowered
                                    )
                                )
                                (publicFunctions source inferred)
                                (publicTypes context source)
                        )
            )
        |> Result.mapError (inModule source.name.text)


-- The two elm/parser operators are aliases, not additional Wasm functions.
packageOperators : Source -> Functions -> Result Error Functions
packageOperators source functions =
    let
        operator ( symbol, target ) =
            case Dict.get target.text functions of
                Just function ->
                    checkArity target 2 (List.length function.signature.params)
                        |> Result.map (always ( symbol.text, function ))

                Nothing ->
                    Err (at target.span ("Missing operator implementation: " ++ target.text))
    in
    traverse operator source.fixities |> Result.map Dict.fromList


publicFunctions : Source -> Functions -> Result Error Functions
publicFunctions source functions =
    let
        expose visible name =
            Dict.get name.text visible
                |> Result.fromMaybe (at name.span ("Export is not defined: " ++ name.text))
                |> Result.map (Tuple.pair name.text)
    in
    unique "export" (List.map (\name -> ( name, () )) (exportNames source))
        |> Result.andThen (\_ -> packageOperators source functions)
        |> Result.andThen (\aliases -> traverse (expose (Dict.union aliases functions)) (exportNames source))
        |> Result.map Dict.fromList


lowerApplication : Set String -> DataContext -> Functions -> Dict String ModuleExports -> Source -> Dict Int Int -> Functions -> Result Error ( Functions, List (List IndexedFunction) )
lowerApplication exports context operators modules source lifts functions =
    let
        targets =
            List.foldl (\( _, target ) names -> Set.insert target.text names) exports source.fixities

        prepare name function =
            -- A constrained alias like atMost = min must receive the
            -- witness at the call site, before it creates any closure.
            if Set.member name targets || (List.isEmpty function.definition.params && needsComparison function.signature) then
                expandFunctionValue function

            else
                function

        declared =
            Dict.map prepare functions
    in
    Result.map2 Tuple.pair (importedFunctions modules source) (packageOperators source declared)
        |> Result.andThen
            (\( imported, aliases ) ->
                let
                    -- Parser forwards the operators it imports from Parser.Advanced.
                    environment =
                        Dict.union imported (Dict.union aliases operators)

                    inferred =
                        inferFunctions exports context environment source declared |> Dict.map prepare
                in
                lowerWithEquality environment lifts context inferred Dict.empty
            )


-- A generic helper may compare a type parameter directly, or indirectly
-- through another helper. Retry a failed body with the private equality
-- parameter, then revisit callers if the hidden calling convention changed.
lowerWithEquality : Functions -> Dict Int Int -> DataContext -> Functions -> Dict String (List IndexedFunction) -> Result Error ( Functions, List (List IndexedFunction) )
lowerWithEquality environment lifts context functions previous =
    let
        visible =
            Dict.union functions environment

        retry : TopFunction -> Error -> Result Error ( Maybe TopFunction, List IndexedFunction )
        retry function original =
            let
                signature =
                    function.signature

                try : List String -> Result Error ( Maybe TopFunction, List IndexedFunction )
                try names =
                    case names of
                        [] ->
                            Err original

                        name :: rest ->
                            let
                                mark kind =
                                    Kind.mapParameters (\key -> Parameter (if key == name then equalityType else key)) kind

                                updated =
                                    expandFunctionValue { function | signature = { params = List.map mark signature.params, result = mark signature.result } }
                            in
                            case lowerFunction (Dict.insert function.definition.name.text updated visible) lifts context updated of
                                Ok group ->
                                    Ok ( Just updated, group )

                                Err _ ->
                                    try rest
            in
            if needsComparison signature || needsEquality signature then
                Err original

            else
                try (Set.toList (Kind.parameters (Function signature.params signature.result)))

        attempt : TopFunction -> Result Error ( Maybe TopFunction, List IndexedFunction )
        attempt function =
            case Dict.get function.definition.name.text previous of
                Just group ->
                    Ok ( Nothing, group )

                Nothing ->
                    case lowerFunction visible lifts context function of
                        Ok group ->
                            Ok ( Nothing, group )

                        Err original ->
                            retry function original

        ordered =
            List.sortBy .index (Dict.values functions)
    in
    traverse attempt ordered
        |> Result.andThen
            (\results ->
                case List.filterMap Tuple.first results of
                    [] ->
                        Ok ( functions, List.map Tuple.second results )

                    changed ->
                        let
                            updated =
                                List.map (\function -> ( function.definition.name.text, function )) changed |> Dict.fromList

                            -- Only direct callers need a new body. If one of
                            -- them gains a witness, its callers follow next.
                            reusable : TopFunction -> ( Maybe TopFunction, List IndexedFunction ) -> Maybe ( String, List IndexedFunction )
                            reusable function ( _, group ) =
                                if Bindings.free function.definition.params function.definition.body |> List.any (\ref -> Dict.member ref.text updated) then
                                    Nothing

                                else
                                    Just ( function.definition.name.text, group )
                        in
                        lowerWithEquality environment lifts context (Dict.union updated functions)
                            (List.map2 reusable ordered results |> List.filterMap identity |> Dict.fromList)
            )


-- Give a function-valued export ordinary arguments instead of exposing a
-- closure pointer. Ordinary private values keep their original calling form.
expandFunctionValue : TopFunction -> TopFunction
expandFunctionValue function =
    let
        definition =
            function.definition

        body =
            definition.body
    in
    case ( definition.params, function.signature.result ) of
        ( [], Function params result ) ->
            let
                names =
                    List.indexedMap (\i _ -> { text = "$ignore" ++ String.fromInt i, span = definition.name.span }) params

                args =
                    List.map (\name -> { node = Apply name [], span = name.span }) names

                call =
                    case body.node of
                        Apply name given ->
                            Apply name (given ++ args)

                        _ ->
                            Invoke body args
            in
            { function
                | definition = { definition | params = names, body = { body | node = call } }
                , signature = { params = params, result = result }
            }

        _ ->
            function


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
                    (\name -> hasTypeWitness name || isOrdinaryTypeVariable name)
                    dataContext.types
                    (\name -> Dict.get name definitions |> Maybe.map (Tuple.second >> .params >> List.length))
                    source.signatures
                    |> Result.map (\annotations -> Dict.map (\_ -> toTopFunction annotations) definitions)
            )


inferFunctions : Set String -> DataContext -> Functions -> Source -> Functions -> Functions
inferFunctions exports dataContext imported source defaults =
    let
        fixed =
            Set.fromList (List.map (Tuple.first >> .text) source.signatures)

        candidates =
            Dict.filter (\name _ -> not (Set.member name fixed)) defaults

        lookup functions name =
            case recordAlias name.text dataContext.types of
                Just alias_ ->
                    Just { params = List.map Tuple.second alias_.fields, result = Record (Dict.fromList alias_.fields) }

                Nothing ->
                    resolveGlobal (Dict.union functions imported) dataContext name
                        |> Result.toMaybe
                        |> Maybe.map (\target -> { params = target.params, result = target.kind })

        environment functions =
            { locals = Dict.empty, global = lookup functions, constructor = inferenceConstructor dataContext }

        references function =
            Bindings.free function.definition.params function.definition.body |> List.map .text

        visit active name (( functions, visited, solved ) as current) =
            case Dict.get name candidates of
                Nothing ->
                    current

                Just function ->
                    if Dict.member name visited then
                        current

                    else if Set.member name active then
                        ( functions, Dict.insert name False visited, solved )

                    else
                        let
                            dependencies =
                                references function

                            ( ready, seen, known ) =
                                List.foldl (visit (Set.insert name active)) current dependencies

                            acyclic =
                                List.all (\dependency -> Dict.get dependency seen /= Just False) dependencies

                            inferred =
                                if acyclic && List.all (\dependency -> not (Dict.member dependency candidates) || Set.member dependency known) dependencies then
                                    Infer.signature (not (Set.member name exports)) (environment ready) function.definition

                                else
                                    Nothing
                        in
                        case inferred of
                            Just signature ->
                                ( Dict.insert name { function | signature = signature } ready, Dict.insert name True seen, Set.insert name known )

                            Nothing ->
                                ( ready, Dict.insert name acyclic seen, known )

        ( independent, _, generalized ) =
            List.foldl (visit Set.empty) ( defaults, Dict.empty, Set.empty ) (Dict.keys candidates)

        pending =
            Dict.filter (\name _ -> not (Set.member name generalized)) candidates

        callers =
            Dict.values independent
                |> List.filter (\function -> Set.member function.definition.name.text fixed && List.any (\name -> Dict.member name pending) (references function))
                |> List.map (\function -> ( function.definition, rigidSignature function.signature ))

        shared =
            if Dict.isEmpty pending then
                Dict.empty

            else
                Infer.groupSignatures (environment independent) (List.map .definition (Dict.values pending)) callers
    in
    -- The shared pass includes cycles. Lowering still checks each body against its inferred signature.
    Dict.map
        (\name function ->
            case Dict.get name shared of
                Just signature ->
                    { function | signature = signature }

                Nothing ->
                    function
        )
        independent


lowerCore : DataContext -> List ModulePlan -> List CustomType -> Dict Int Int -> Int -> Maybe ListModule -> Result Error ( Functions, List (List IndexedFunction) )
lowerCore dataContext plans imports liftIndices start core =
    case core of
        Nothing ->
            Ok ( Dict.empty, [] )

        Just { source, stock } ->
            let
                scope =
                    restrictTypes (List.map (.name >> .text) (source.customTypes ++ imports) ++ List.map (Tuple.first >> .text) source.tuples ++ (if stock then [ "Order" ] else []))
                        { dataContext | basics = stock, listKernel = stock }

                -- List uses Basics callbacks, while Basics.(++) needs List.append.
                -- Resolve their signatures before lowering either module.
                callbacks =
                    case List.head (List.filter (\plan -> plan.source.name.text == "Basics") plans) of
                        Just plan ->
                            if stock then
                                prepareFunctions dataContext plan.start plan.source
                                    |> Result.map
                                        (Dict.foldl
                                            (\name function acc ->
                                                Dict.insert (Dict.get name basicsOperators |> Maybe.withDefault name) function acc
                                            )
                                            Dict.empty
                                        )

                            else
                                Ok Dict.empty

                        Nothing ->
                            Ok Dict.empty

                checked =
                    case source.imports of
                        dependency :: _ ->
                            Err (at dependency.name.span "The trusted List module cannot import application modules")

                        [] ->
                            case source.firstPipe of
                                Just span ->
                                    Err (at span "The trusted List module does not import Basics operators")

                                Nothing ->
                                    prepareFunctions scope start source
                                        |> Result.map
                                            (\functions ->
                                                if stock then
                                                    Dict.update "member" (Maybe.map (\function -> { function | signature = { params = [ Parameter equalityType, Custom "List" [ Parameter equalityType ] ], result = Boolean } })) functions

                                                else
                                                    functions
                                            )
            in
            Result.map2 Tuple.pair checked callbacks
                |> Result.andThen
                    (\( functions, basics ) ->
                        source.consOperator
                            |> Maybe.andThen (\name -> Dict.get name.text functions)
                            |> Result.fromMaybe (problem "Core" Nothing "Declare (::) and define its target function")
                            |> Result.andThen
                                (\cons ->
                                    let
                                        operators =
                                            Dict.singleton "(::)" cons
                                    in
                                    traverse (lowerFunction (Dict.union operators (Dict.union functions basics)) liftIndices scope) (Dict.values functions)
                                        |> Result.map
                                            (Tuple.pair
                                                (List.filterMap (\name -> Dict.get name functions |> Maybe.map (Tuple.pair ("List." ++ name))) (listHelpers ++ List.map Tuple.first listReductions)
                                                    |> Dict.fromList
                                                    |> Dict.union operators
                                                )
                                            )
                                )
                    )
                |> Result.mapError (.message >> coreError "List")


lowerPreludeFunctions : DataContext -> Dict String ModuleExports -> Functions -> List ModulePlan -> Result Error ( Functions, List (List IndexedFunction) )
lowerPreludeFunctions base nativeModules listFunctions plans =
    let
        lowerModule : ModulePlan -> Result Error ( Functions, List (List IndexedFunction) )
        lowerModule plan =
            let
                source =
                    plan.source

                stringKernel =
                    source.name.text == "String"

                allowed =
                    List.map (.name >> .text) source.customTypes ++ List.map (Tuple.first >> .text) source.tuples

                charKernel =
                    source.name.text == "Char"

                typeImports =
                    case source.name.text of
                        "Basics" ->
                            [ "Never" ]

                        "String" ->
                            [ "List", "Maybe" ]

                        "Result" ->
                            [ "Maybe" ]

                        _ ->
                            []

                context =
                    restrictTypes (typeImports ++ allowed)
                        { base | basicsKernel = source.name.text == "Basics", basics = base.basics || charKernel || stringKernel, stringKernel = stringKernel, charKernel = charKernel }

                imports =
                    if stringKernel then
                        importedFunctions nativeModules source

                    else if context.basicsKernel then
                        Ok listFunctions

                    else
                        Ok Dict.empty

                prepare : String -> TopFunction -> TopFunction
                prepare name function =
                    if context.basicsKernel && List.member name [ "eq", "neq" ] then
                        { function | signature = { params = [ Parameter equalityType, Parameter equalityType ], result = Boolean } }

                    else
                        function

                public : Functions -> Functions
                public functions =
                    let
                        expose : String -> TopFunction -> Functions -> Functions
                        expose name function visible =
                            let
                                qualified =
                                    Dict.insert (source.name.text ++ "." ++ name) function visible
                            in
                            if context.basicsKernel then
                                case Dict.get name basicsOperators of
                                    Just operator ->
                                        Dict.insert operator { function | implicit = True } visible

                                    Nothing ->
                                        Dict.insert name { function | implicit = True } qualified

                            else
                                qualified
                    in
                    Dict.foldl expose Dict.empty functions
            in
            Result.map2 Tuple.pair (prepareFunctions context plan.start source |> Result.map (Dict.map prepare)) imports
                |> Result.andThen
                    (\( functions, imported ) ->
                        Result.map2 Tuple.pair
                            (if stringKernel then
                                publicFunctions source functions |> Result.map public

                             else
                                Ok (public functions)
                            )
                            (traverse (lowerFunction (Dict.union functions imported) plan.lifts context) (Dict.values functions))
                    )
                |> Result.mapError (.message >> coreError source.name.text)
    in
    traverse lowerModule plans
        |> Result.map (\modules -> ( List.foldl (\( names, _ ) collected -> Dict.union names collected) Dict.empty modules, List.concatMap Tuple.second modules ))


-- Only the pinned Basics.never implementation can see JustOneMore.
builtinNever : CustomType
builtinNever =
    let
        name text =
            { text = text, span = { start = 0, end = 0 } }
    in
    { name = name "Never", params = [], variants = [ { name = name "JustOneMore", fields = [ TypeRef (name "Never") [] ] } ] }


builtinOrder : CustomType
builtinOrder =
    let
        name text =
            { text = text, span = { start = 0, end = 0 } }
    in
    { name = name "Order", params = [], variants = List.map (\tag -> { name = name tag, fields = [] }) [ "LT", "EQ", "GT" ] }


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


typeInfo : String -> CustomType -> TypeInfo
typeInfo prefix decl =
    { arity = List.length decl.params, identity = prefix ++ decl.name.text }


collectConstructors : TypeContext -> TypeInfo -> CustomType -> Result Error (List ( Name, Constructor ))
collectConstructors visible info decl =
    let
        params =
            List.map .text decl.params

        variant tag item =
            traverse (resolveKind visible (\name -> List.member name params)) item.fields
                |> Result.map (\fields -> ( item.name, { owner = info.identity, params = params, tag = tag, fields = fields, index = 0 } ))
    in
    unique "type parameter" (List.map (\param -> ( param, () )) decl.params)
        |> Result.andThen (\_ -> traverse identity (List.indexedMap variant decl.variants))


registerConstructors : Dict String Constructor -> DataContext -> DataContext
registerConstructors declarations context =
    let
        indexed =
            Dict.toList declarations
                |> List.indexedMap (\offset ( name, constructor ) -> ( name, { constructor | index = context.nextConstructor + offset } ))

        catalog =
            List.foldr
                (\( name, constructor ) -> Dict.update constructor.owner (\old -> Just (( name, constructor ) :: Maybe.withDefault [] old)))
                context.catalog
                (List.sortBy (Tuple.second >> .tag) indexed)
    in
    { context
        | constructors = Dict.union (Dict.fromList indexed) context.constructors
        , catalog = catalog
        , nextConstructor = context.nextConstructor + List.length indexed
    }


baseDataContext : Int -> List CustomType -> List CustomType -> Bool -> Dict String Int -> Result Error DataContext
baseDataContext allocatorIndex coreTypes tuples basics recordKeys =
    let
        variants =
            List.map (\decl -> ( decl.name.text, typeInfo "" decl )) (coreTypes ++ tuples) |> Dict.fromList

        context =
            { variants = variants, aliases = Dict.empty, pendingAliases = Dict.empty }

        collectCore decl =
            let
                info =
                    typeInfo "" decl
            in
            collectConstructors { variants = Dict.singleton decl.name.text info, aliases = Dict.empty, pendingAliases = Dict.empty } info decl
                |> Result.mapError (.message >> coreError decl.name.text)
    in
    Result.map2 List.append (traverse collectCore coreTypes) (traverse (\decl -> collectConstructors context (typeInfo "" decl) decl) tuples)
        |> Result.andThen (List.concat >> unique "constructor")
        |> Result.map
            (\constructors ->
                registerConstructors constructors
                    { constructors = Dict.empty
                    , types = context
                    , catalog = Dict.empty
                    , recordKeys = recordKeys
                    , staticStrings = Dict.empty
                    , compactParses = False
                    , nextConstructor = allocatorIndex + 1
                    , nextAlias = 0
                    , importedQualifiers = Set.empty
                    , basics = basics
                    , basicsQualifier = Just "Basics"
                    , basicsKernel = False
                    , listKernel = False
                    , stringKernel = False
                    , fuseStringSuffix = False
                    , charKernel = False
                    , jsArrayKernel = False
                    , byteKernel = False
                    , allocatorIndex = allocatorIndex
                    }
            )


declareTypes : String -> Source -> DataContext -> Result Error DataContext
declareTypes prefix source outer =
    let
        aliases =
            source.aliases

        declarations =
            source.customTypes

        names =
            List.map .name declarations ++ List.map .name aliases

        checkType : Name -> Result Error ()
        checkType name =
            if List.member name.text [ "Int", "Bool", "List", "String", "Char" ] then
                Err (at name.span ("Cannot redefine built-in type: " ++ name.text))

            else if hasType name.text outer.types then
                Err (at name.span ("Duplicate custom type: " ++ name.text))

            else
                Ok ()

        context =
            { variants = Dict.union (Dict.fromList (List.map (\decl -> ( decl.name.text, typeInfo prefix decl )) declarations)) outer.types.variants
            , aliases = outer.types.aliases
            , pendingAliases = Dict.fromList (List.map (\alias_ -> ( alias_.name.text, alias_ )) aliases)
            }

        checkConstructor : Name -> Dict String Constructor -> Result Error ()
        checkConstructor name constructors =
            if Dict.member name.text constructors then
                Err (at name.span ("Duplicate constructor: " ++ name.text))

            else
                Ok ()

        validateAlias : Dict String Constructor -> Int -> TypeAlias -> Result Error ( String, AliasInfo )
        validateAlias constructors index alias_ =
            let
                params =
                    List.map .text alias_.params

                expanding =
                    Set.singleton alias_.name.text

                resolveRef =
                    resolveType context expanding (\param -> List.member param params)

                result : Result Error AliasInfo
                result =
                    case alias_.body of
                        RecordType _ Nothing fields ->
                            checkConstructor alias_.name constructors
                                |> Result.andThen (\_ -> resolveRecordFields resolveRef fields)
                                |> Result.map
                                    (\resolved ->
                                        { params = params
                                        , kind = Record (Dict.fromList resolved)
                                        , constructor = Just { index = outer.nextAlias + index, fields = resolved }
                                        }
                                    )

                        _ ->
                            resolveRef alias_.body
                                |> Result.map (\kind -> { params = params, kind = kind, constructor = Nothing })
            in
            unique "type parameter" (List.map (\param -> ( param, () )) alias_.params)
                |> Result.andThen (\_ -> result)
                |> Result.map (Tuple.pair alias_.name.text)
    in
    traverse checkType names
        |> Result.andThen (\_ -> unique "custom type" (List.map (\name -> ( name, () )) names))
        |> Result.andThen (\_ -> traverse (\decl -> collectConstructors context (typeInfo prefix decl) decl) declarations)
        |> Result.andThen
            (\groups ->
                let
                    entries =
                        List.concat groups
                in
                traverse
                    (\( name, _ ) ->
                        if hasConstructor name.text outer then
                            Err (at name.span ("Duplicate constructor: " ++ name.text))

                        else
                            Ok ()
                    )
                    entries
                    |> Result.andThen (\_ -> unique "constructor" entries)
            )
        |> Result.andThen
            (\constructors ->
                traverse identity (List.indexedMap (validateAlias (Dict.union constructors outer.constructors)) aliases)
                    |> Result.map
                        (\resolved ->
                            registerConstructors constructors
                                { outer
                                    | types = { context | aliases = Dict.union (Dict.fromList resolved) context.aliases, pendingAliases = Dict.empty }
                                    , nextAlias = outer.nextAlias + List.length resolved
                                }
                        )
            )


resolveRecordFields : (TypeRef -> Result Error Kind) -> List ( Name, TypeRef ) -> Result Error (List ( String, Kind ))
resolveRecordFields resolveField fields =
    unique "record field" fields
        |> Result.andThen (\_ -> traverse (\( name, ref ) -> resolveField ref |> Result.map (Tuple.pair name.text)) fields)


isOrdinaryTypeVariable : String -> Bool
isOrdinaryTypeVariable name =
    (String.uncons name |> Maybe.map (Tuple.first >> Char.isLower) |> Maybe.withDefault False)
        && not (List.any (\constraint -> String.startsWith constraint name) [ "number", "comparable", "appendable", "compappend" ])


resolveKind : TypeContext -> (String -> Bool) -> TypeRef -> Result Error Kind
resolveKind context =
    resolveType context Set.empty


resolveType : TypeContext -> Set String -> (String -> Bool) -> TypeRef -> Result Error Kind
resolveType context expanding isParameter ref =
    let
        resolveRef =
            resolveType context expanding isParameter
    in
    case ref of
        RecordType _ row fields ->
            resolveRecordFields resolveRef fields
                |> Result.andThen
                    (\items ->
                        case row of
                            Nothing ->
                                Ok (Record (Dict.fromList items))

                            Just name ->
                                if isParameter name.text then
                                    Ok (OpenRecord (Parameter name.text) (Dict.fromList items))

                                else
                                    Err (at name.span ("Expected a type variable for record extension: " ++ name.text))
                    )

        FunctionType _ params result ->
            Result.map2 Function (traverse resolveRef params) (resolveRef result)

        TypeRef name args ->
            let
                check arity =
                    if List.length args == arity then
                        Ok ()

                    else
                        Err (at name.span (name.text ++ " expects " ++ String.fromInt arity ++ " type argument(s), got " ++ String.fromInt (List.length args)))

                atom kind =
                    check 0 |> Result.map (always kind)

                applyAlias params template =
                    check (List.length params)
                        |> Result.andThen (\_ -> traverse resolveRef args)
                        |> Result.andThen
                            (\kinds ->
                                template ()
                                    |> Result.map (Kind.instantiate (Dict.fromList (List.map2 Tuple.pair params kinds)))
                            )
            in
            case name.text of
                "()" ->
                    atom Unit

                "Int" ->
                    atom Integer

                "Float" ->
                    atom Floating

                "Bool" ->
                    atom Boolean

                "String" ->
                    atom Text

                "Char" ->
                    atom Character

                other ->
                    if isParameter other then
                        atom (Parameter other)

                    else
                        case ( Dict.get other context.variants, Dict.get other context.aliases ) of
                            ( Just info, _ ) ->
                                check info.arity
                                    |> Result.andThen (\_ -> traverse resolveRef args)
                                    |> Result.map (Custom info.identity)

                            ( _, Just alias_ ) ->
                                applyAlias alias_.params (\_ -> Ok alias_.kind)

                            _ ->
                                case Dict.get other context.pendingAliases of
                                    Just alias_ ->
                                        if Set.member other expanding then
                                            Err (at name.span ("Recursive type alias: " ++ other))

                                        else
                                            let
                                                params =
                                                    List.map .text alias_.params
                                            in
                                            applyAlias params
                                                (\_ -> resolveType context (Set.insert other expanding) (\param -> List.member param params) alias_.body)

                                    Nothing ->
                                        Err (at name.span ("Unknown type: " ++ other))


assemble : Bool -> DataContext -> List Int -> List (List IndexedFunction) -> ExportPlan -> ( Core.Module, List FunctionExport )
assemble usesRecords dataContext staticBytes groups exportPlan =
    let
        mod =
            Core.empty

        fieldHelpers =
            if Dict.isEmpty dataContext.recordKeys then
                []

            else
                [ runtimeFunction (runtimeHelperKey dataContext 30) 2 Integer CustomRuntime.openRecordAddress ]

        ( generated, ordinary ) =
            List.partition (\( index, _ ) -> index < 0) (fieldHelpers ++ List.concat groups)

        -- Each function uses a type with the same index, including private lifts.
        functions =
            List.sortBy Tuple.first ordinary |> List.map Tuple.second

        compiled =
            { mod
                | types = List.map (.arity >> CustomRuntime.valueSignature) functions
                , functions = List.map .function functions
            }

        constructors =
            Dict.values dataContext.catalog |> List.concat |> List.map Tuple.second |> List.sortBy .index |> List.map (\constructor -> { tag = constructor.tag, arity = List.length constructor.fields })

        ( wrapped, exports ) =
            case exportPlan of
                LibraryExports entries ->
                    let
                        entry ( index, info ) =
                            { name = info.name, function = index, inputs = info.inputs, result = info.result }

                        usesArena =
                            usesRecords || not (List.isEmpty generated) || not (Dict.isEmpty dataContext.catalog) || List.any (.body >> needsArena dataContext.allocatorIndex) compiled.functions
                    in
                    ( CustomRuntime.attach usesArena dataContext.allocatorIndex constructors (List.map entry entries) compiled
                    , List.map Tuple.second entries
                    )

                BootstrapExport entry ->
                    CustomRuntime.attachBootstrap dataContext.allocatorIndex constructors entry staticBytes compiled
    in
    ( linkFunctionTable (Dict.fromList generated) wrapped, exports )


needsArena : Int -> List Instruction -> Bool
needsArena allocatorIndex =
    List.any
        (\instruction ->
            case instruction of
                Wasm.Call index ->
                    index == allocatorIndex

                Wasm.I64Load _ ->
                    True

                Wasm.If _ yes no ->
                    needsArena allocatorIndex yes || needsArena allocatorIndex no

                _ ->
                    False
        )


linkFunctionTable : Dict Int { arity : Int, function : Core.Function } -> Core.Module -> Core.Module
linkFunctionTable generated mod =
    let
        firstHelper =
            List.length mod.functions

        helpers =
            Dict.toList generated
                |> List.indexedMap (\offset ( key, entry ) -> ( key, firstHelper + offset, entry ))

        helperIndices =
            List.map (\( key, index, _ ) -> ( key, index )) helpers |> Dict.fromList

        helperTypes =
            List.map (\( _, _, entry ) -> CustomRuntime.valueSignature entry.arity) helpers

        functions =
            mod.functions ++ List.map (\( _, index, entry ) -> (\function -> { function | typeIndex = index }) entry.function) helpers

        base =
            List.length mod.types + List.length helpers

        functionCount =
            List.length functions

        linkFunction function ( reversed, indices ) =
            let
                ( body, updated ) =
                    linkCallbackInstructions base helperIndices function.body indices
            in
            ( { function | body = body } :: reversed, updated )

        ( reversedFunctions, signatureIndices ) =
            List.foldl linkFunction ( [], Dict.empty ) functions

        funcref =
            { nullable = True, heap = Type.FuncHeap }
    in
    if Dict.isEmpty signatureIndices && Dict.isEmpty generated then
        mod

    else
        { mod
            | types = mod.types ++ helperTypes ++ (Dict.toList signatureIndices |> List.sortBy Tuple.second |> List.map (Tuple.first >> CustomRuntime.valueSignature))
            , functions = List.reverse reversedFunctions
            , tables = [ { tableType = { element = funcref, limits = Type.Limits32 { minimum = functionCount, maximum = Just functionCount } }, initializer = Nothing } ]
            , elements =
                [ { mode = Core.ActiveElement 0 [ Wasm.I32Const 0 ]
                  , elementType = funcref
                  , initializers = List.map (Wasm.RefFunc >> List.singleton) (List.range 0 (functionCount - 1))
                  }
                ]
        }


{-| Lowering keys indirect calls by arity. References and direct calls to generated
helpers carry negative keys, resolved after ordinary functions and runtime helpers.
-}
linkCallbackInstructions : Int -> Dict Int Int -> List Instruction -> Dict Int Int -> ( List Instruction, Dict Int Int )
linkCallbackInstructions base helperIndices instructions indices =
    let
        link instruction ( reversed, known ) =
            case instruction of
                Wasm.CallIndirect arity table ->
                    case Dict.get arity known of
                        Just index ->
                            ( Wasm.CallIndirect index table :: reversed, known )

                        Nothing ->
                            let
                                index =
                                    base + Dict.size known
                            in
                            ( Wasm.CallIndirect index table :: reversed, Dict.insert arity index known )

                Wasm.RefFunc key ->
                    ( (Dict.get key helperIndices |> Maybe.map CustomRuntime.int |> Maybe.withDefault instruction) :: reversed, known )

                Wasm.Call key ->
                    ( (Dict.get key helperIndices |> Maybe.map Wasm.Call |> Maybe.withDefault instruction) :: reversed, known )

                Wasm.Block block body ->
                    let
                        ( linked, updated ) =
                            linkCallbackInstructions base helperIndices body known
                    in
                    ( Wasm.Block block linked :: reversed, updated )

                Wasm.Loop block body ->
                    let
                        ( linked, updated ) =
                            linkCallbackInstructions base helperIndices body known
                    in
                    ( Wasm.Loop block linked :: reversed, updated )

                Wasm.If block yes no ->
                    let
                        ( left, afterLeft ) =
                            linkCallbackInstructions base helperIndices yes known

                        ( right, afterRight ) =
                            linkCallbackInstructions base helperIndices no afterLeft
                    in
                    ( Wasm.If block left right :: reversed, afterRight )

                _ ->
                    ( instruction :: reversed, known )
    in
    List.foldl link ( [], indices ) instructions |> Tuple.mapFirst List.reverse


toTopFunction : Dict String Signature -> ( Int, Definition ) -> TopFunction
toTopFunction annotations ( index, definition ) =
    { index = index
    , definition = definition
    , implicit = False
    , signature = Dict.get definition.name.text annotations |> Maybe.withDefault (integerSignature (List.length definition.params))
    }


integerSignature : Int -> Signature
integerSignature arity =
    { params = List.repeat arity Integer, result = Integer }


exportNames : Source -> List Name
exportNames source =
    case source.exports of
        All ->
            List.map .name source.definitions

        Only declared ->
            declared


lowerEntry : ExportProfile -> DataContext -> Functions -> Dict String ModuleExports -> Source -> Dict Int Int -> Functions -> Result Error ( ExportPlan, List (List IndexedFunction) )
lowerEntry profile context operators modules source lifts declared =
    let
        lowerBodies () =
            lowerApplication (Set.fromList (List.map .text (exportNames source))) context operators modules source lifts declared
    in
    publicTypes context source
        |> Result.andThen
            (\_ ->
                case profile of
                    LibraryProfile ->
                        -- Report invalid bodies before asking whether their inferred types can cross the ABI.
                        lowerBodies ()
                            |> Result.andThen
                                (\( inferred, groups ) ->
                                    selectExports inferred source |> Result.map (\entries -> ( LibraryExports entries, groups ))
                                )

                    BootstrapProfile ->
                        -- The private mailbox still requires an explicit run annotation.
                        selectBootstrapEntry context declared source
                            |> Result.andThen
                                (\entry -> lowerBodies () |> Result.map (\( _, groups ) -> ( BootstrapExport entry, groups )))
            )


selectBootstrapEntry : DataContext -> Functions -> Source -> Result Error CustomRuntime.BootstrapEntry
selectBootstrapEntry context functions source =
    let
        names =
            exportNames source

        check name =
            if Dict.member name.text functions then
                Ok ()

            else
                Err (at name.span ("Export is not defined: " ++ name.text))

        missing =
            at source.name.span "Bootstrap entry must expose run : String -> List Int"

        select name =
            let
                wrongType =
                    Err (at name.span "Bootstrap entry must have type run : String -> List Int")
            in
            case Dict.get "run" functions of
                Just function ->
                    if function.signature == { params = [ Text ], result = Custom "List" [ Integer ] } then
                        bootstrapListEntry context function.index

                    else
                        wrongType

                Nothing ->
                    wrongType
    in
    unique "export" (List.map (\name -> ( name, name )) names)
        |> Result.andThen (\exposed -> traverse check names |> Result.map (always exposed))
        |> Result.andThen (Dict.get "run" >> Result.fromMaybe missing)
        |> Result.andThen select


bootstrapListEntry : DataContext -> Int -> Result Error CustomRuntime.BootstrapEntry
bootstrapListEntry context function =
    let
        variants =
            Dict.get "List" context.catalog |> Maybe.withDefault [] |> Dict.fromList

        incompatible =
            coreError "List" "Bootstrap requires Nil and Cons with the standard List layout"
    in
    case ( Dict.size variants, Dict.get "[]" variants, Dict.get "::" variants ) of
        ( 2, Just nil, Just cons ) ->
            case ( nil.fields, cons.params ) of
                ( [], [ param ] ) ->
                    if cons.fields == [ Parameter param, Custom "List" [ Parameter param ] ] then
                        Ok { function = function, nilTag = nil.tag, consTag = cons.tag }

                    else
                        Err incompatible

                _ ->
                    Err incompatible

        _ ->
            Err incompatible


selectExports : Functions -> Source -> Result Error (List ( Int, FunctionExport ))
selectExports functions source =
    let
        names =
            exportNames source

        hostType : Kind -> String
        hostType kind =
            if kind == Custom "Bytes.Bytes" [] then
                "Bytes"

            else
                Kind.text kind

        select : Name -> Result Error ( Int, FunctionExport )
        select name =
            case Dict.get name.text functions of
                Just function ->
                    let
                        signature =
                            function.signature

                        supported : Kind -> Bool
                        supported kind =
                            List.member kind [ Integer, Floating, Boolean, Unit, Text, Custom "Bytes.Bytes" [] ]
                    in
                    if List.all supported (signature.result :: signature.params) then
                        Ok
                            ( function.index
                            , { name = name.text
                              , parameters = List.map (\param -> if String.startsWith "$ignore" param.text then "_" else param.text) function.definition.params
                              , inputs = List.map hostType signature.params
                              , result = hostType signature.result
                              }
                            )

                    else
                        Err (at name.span ("Export " ++ name.text ++ " must take and return only Int, Float, Bool, (), String or Bytes values"))

                Nothing ->
                    Err (at name.span ("Export is not defined: " ++ name.text))
    in
    unique "export" (List.map (\name -> ( name, () )) names)
        |> Result.andThen (\_ -> traverse select names)
        |> Result.andThen
            (\entries ->
                case List.filter (\name -> name.text == "memory") names |> List.head of
                    Just name ->
                        if List.any (\( _, info ) -> List.any (\kind -> kind == "String" || kind == "Bytes") (info.result :: info.inputs)) entries then
                            Err (at name.span "Export memory is reserved for buffer transfers")

                        else
                            Ok entries

                    Nothing ->
                        Ok entries
            )


lowerFunction : Functions -> Dict Int Int -> DataContext -> TopFunction -> Result Error (List IndexedFunction)
lowerFunction functions liftIndices dataContext { index, definition, signature } =
    let
        sourceArity =
            List.length definition.params

        witnessSlot =
            if needsComparison signature then
                Just comparisonSlot

            else if needsEquality signature then
                Just equalitySlot

            else
                Nothing

        paramCount =
            sourceArity + (if witnessSlot == Nothing then 0 else 1)

        withWitness locals =
            Maybe.map (\key -> Dict.insert key { index = sourceArity, kind = Integer } locals) witnessSlot
                |> Maybe.withDefault locals
    in
    unique "parameter" (List.map2 Tuple.pair definition.params signature.params |> List.indexedMap (\i ( param, kind ) -> ( param, { index = i, kind = Kind.rigidify kind } )))
        |> Result.andThen
            (\locals ->
                lowerAs (Kind.rigidify signature.result)
                    functions
                    { locals = withWitness locals
                    , localFunctions = Dict.empty
                    , liftIndices = liftIndices
                    , dataContext = dataContext
                    , names = Set.fromList (Dict.keys locals)
                    , enclosingTypes = List.foldl (\child knownNames -> Set.union (Kind.parameters child) knownNames) Set.empty (signature.result :: signature.params)
                    , nextSlot = paramCount
                    , functionIndex = index
                    }
                    definition.body
            )
        |> Result.andThen
            (\body ->
                if dataContext.compactParses && definition.name.text == "parseSource" then
                    compactParseResult dataContext definition.name.span index body

                else
                    Ok body
            )
        |> Result.map (\body -> indexedFunction index paramCount body :: body.lifted)
        |> Result.mapError (\error -> { error | message = definition.name.text ++ ": " ++ error.message })


indexedFunction : Int -> Int -> Typed -> IndexedFunction
indexedFunction index paramCount body =
    ( index
    , { arity = paramCount
      , function =
            { typeIndex = index
            , locals = List.repeat (body.localLimit - paramCount) Type.I64
            , body =
                case tailSelfCalls index paramCount 0 body.code of
                    Just loop ->
                        [ Wasm.Loop (Type.ResultBlock Type.I64) loop ]

                    Nothing ->
                        body.code
            }
      }
    )


{-| Replace a direct self call in a tail position with a loop backedge. All
arguments are already evaluated on the stack before any parameter is overwritten.
-}
tailSelfCalls : Int -> Int -> Int -> List Instruction -> Maybe (List Instruction)
tailSelfCalls index arity depth code =
    case List.reverse code of
        Wasm.Call target :: rest ->
            if target == index then
                Just (List.reverse rest ++ List.map Wasm.LocalSet (List.reverse (List.range 0 (arity - 1))) ++ [ Wasm.Br depth ])

            else
                Nothing

        Wasm.If block yes no :: rest ->
            let
                nextYes =
                    tailSelfCalls index arity (depth + 1) yes

                nextNo =
                    tailSelfCalls index arity (depth + 1) no
            in
            case ( nextYes, nextNo ) of
                ( Nothing, Nothing ) ->
                    Nothing

                _ ->
                    Just (List.reverse rest ++ [ Wasm.If block (Maybe.withDefault yes nextYes) (Maybe.withDefault no nextNo) ])

        _ ->
            Nothing


lowerAs : Kind -> Functions -> Scope -> Expr -> Result Error Typed
lowerAs expected functions scope expr =
    lowerWithExpected expected functions scope expr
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
lowerExpr =
    lowerWithExpected Unresolved


lowerWithExpected : Kind -> Functions -> Scope -> Expr -> Result Error Typed
lowerWithExpected expected functions scope expr =
    let
        emit : Kind -> List Instruction -> Typed
        emit kind code =
            { kind = kind, code = code, localLimit = scope.nextSlot, lifted = [] }
    in
    case expr.node of
        FloatLiteral literal ->
            Ok (emit Floating [ Wasm.F64Const (Decimal.bits literal), Wasm.I64ReinterpretF64 ])

        IntLiteral number ->
            if Kind.isNumberVariable expected then
                numberChoice scope expr.span expected
                    [ CustomRuntime.int number ]
                    [ CustomRuntime.int number, Wasm.F64ConvertI64S, Wasm.I64ReinterpretF64 ]
                    |> Result.map (emit expected)

            else if expected == Floating then
                Ok (emit Floating [ CustomRuntime.int number, Wasm.F64ConvertI64S, Wasm.I64ReinterpretF64 ])

            else
                Ok (emit Integer [ CustomRuntime.int number ])

        BoolLiteral value ->
            Ok
                (emit Boolean
                    [ CustomRuntime.int
                        (if value then
                            1

                         else
                            0
                        )
                    ]
                )

        StringLiteral value ->
            case Dict.get value scope.dataContext.staticStrings of
                Just address ->
                    Ok (emit Text [ CustomRuntime.int address ])

                Nothing ->
                    Ok { kind = Text, code = CustomRuntime.stringLiteral scope.dataContext.allocatorIndex scope.nextSlot value, localLimit = scope.nextSlot + 1, lifted = [] }

        CharLiteral value ->
            Ok (emit Character [ CustomRuntime.int (Char.toCode value) ])

        Apply name args ->
            if String.startsWith "." name.text then
                let
                    field =
                        { name | text = String.dropLeft 1 name.text }
                in
                case args of
                    [] ->
                        lowerAccessorCallback scope expected field

                    [ base ] ->
                        lowerField functions scope base field

                    _ ->
                        Err (arityError name 1 (List.length args))

            else
                case recordAlias name.text scope.dataContext.types of
                    Just alias_ ->
                        if List.isEmpty args && not (List.isEmpty alias_.fields) then
                            lowerAliasCallback scope expected name alias_

                        else
                            lowerRecordConstructor expected functions scope name args alias_

                    Nothing ->
                        let
                            direct () =
                                resolve functions scope name (List.length args)
                                    |> Result.andThen (lowerCall expected functions scope name args)
                        in
                        if List.isEmpty args then
                            case namedCallback expected functions scope name of
                                Just callback ->
                                    callback

                                Nothing ->
                                    direct ()

                        else
                            direct ()

        Invoke callee args ->
            case callee.node of
                Lambda _ params body ->
                    if List.length params == List.length args then
                        lowerImmediateLambda expected functions scope params body args

                    else
                        Err (at callee.span "An immediately applied lambda needs all its arguments")

                _ ->
                    lowerExpr functions scope callee
                        |> Result.andThen (applyReturned expected functions scope { text = "function expression", span = callee.span } args)

        Lambda marker params body ->
            lowerLambda expected functions scope marker params body

        RecordExpr base fields ->
            lowerRecord expected functions scope base fields

        FieldAccess base field ->
            lowerField functions scope base field

        Negate operand ->
            lowerWithExpected expected functions scope operand
                |> Result.andThen
                    (\value ->
                        case value.kind of
                            Integer ->
                                Ok { value | code = CustomRuntime.int 0 :: value.code ++ [ Wasm.I64Sub ] }

                            Floating ->
                                Ok { value | code = value.code ++ [ Wasm.F64ReinterpretI64, Wasm.F64Neg, Wasm.I64ReinterpretF64 ] }

                            _ ->
                                if Kind.isNumberVariable value.kind then
                                    numberChoice scope expr.span value.kind
                                        [ Wasm.LocalGet scope.nextSlot, CustomRuntime.int -1, Wasm.I64Mul ]
                                        [ Wasm.LocalGet scope.nextSlot, Wasm.F64ReinterpretI64, Wasm.F64Neg, Wasm.I64ReinterpretF64 ]
                                        |> Result.map
                                            (\code ->
                                                { value
                                                    | code = value.code ++ [ Wasm.LocalSet scope.nextSlot ] ++ code
                                                    , localLimit = max value.localLimit (scope.nextSlot + 1)
                                                }
                                            )

                                else
                                    Err (at operand.span ("Expected Int or Float, got " ++ Kind.text value.kind))
                    )

        Binary operator left right ->
            lowerBinary expected functions scope expr.span operator left right

        Compose forward left right ->
            if scope.dataContext.basics then
                lowerComposition expected functions scope forward left right

            else
                Err (at expr.span "Composition requires a Basics import in Prelude.elm")

        If condition yes no ->
            lowerAs Boolean functions scope condition
                |> Result.andThen
                    (\test ->
                        lowerWithExpected expected functions scope yes
                            |> Result.andThen
                                (\branch ->
                                    lowerAs branch.kind functions scope no
                                        |> Result.map
                                            (\otherwise ->
                                                { kind = otherwise.kind
                                                , code = test.code ++ [ Wasm.I32WrapI64, Wasm.If (Type.ResultBlock Type.I64) branch.code otherwise.code ]
                                                , localLimit = max test.localLimit (max branch.localLimit otherwise.localLimit)
                                                , lifted = test.lifted ++ branch.lifted ++ otherwise.lifted
                                                }
                                            )
                                )
                    )

        Let signatures bindings body ->
            lowerLet expected functions scope signatures bindings body

        Case subject arms ->
            lowerCase expected functions scope expr.span subject arms


lowerImmediateLambda : Kind -> Functions -> Scope -> List Name -> Expr -> List Expr -> Result Error Typed
lowerImmediateLambda expected functions outer params body args =
    let
        bodyStart =
            outer.nextSlot + List.length params

        bind : ( Name, Typed ) -> ( Scope, List (List Instruction) ) -> Result Error ( Scope, List (List Instruction) )
        bind ( param, value ) ( scope, stores ) =
            let
                slot =
                    scope.nextSlot
            in
            checkUnshadowed "Lambda parameter" functions scope param
                |> Result.map
                    (\_ ->
                        ( { scope
                            | locals = Dict.insert param.text { index = slot, kind = value.kind } scope.locals
                            , names = Set.insert param.text scope.names
                            , nextSlot = slot + 1
                          }
                        , (value.code ++ [ Wasm.LocalSet slot ]) :: stores
                        )
                    )

        argumentScope =
            { outer | nextSlot = bodyStart }

        lowerArguments =
            case traverse (lowerExpr functions argumentScope) args of
                Ok values ->
                    Ok values

                Err original ->
                    case Infer.applicationKinds (localInference functions outer) expected params body args of
                        Just kinds ->
                            traverse (\( kind, expr ) -> lowerAs kind functions argumentScope expr) (List.map2 Tuple.pair kinds args)
                                |> Result.mapError (always original)

                        Nothing ->
                            Err original
    in
    lowerArguments
        |> Result.andThen
            (\values ->
                List.foldl (\entry -> Result.andThen (bind entry)) (Ok ( outer, [] )) (List.map2 Tuple.pair params values)
                    |> Result.andThen
                        (\( scope, stores ) ->
                            lowerWithExpected expected functions scope body
                                |> Result.map
                                    (\result ->
                                        { result
                                            | code = List.concat (List.reverse stores) ++ result.code
                                            , localLimit = List.foldl (\child ceilingSlot -> max child.localLimit ceilingSlot) result.localLimit values
                                            , lifted = List.concatMap .lifted values ++ result.lifted
                                        }
                                    )
                        )
            )


lowerLambda : Kind -> Functions -> Scope -> Name -> List Name -> Expr -> Result Error Typed
lowerLambda expected functions scope marker params body =
    case expected of
        Function parameterKinds result ->
            if List.length params > List.length parameterKinds then
                Err (at marker.span ("Lambda expects " ++ String.fromInt (List.length parameterKinds) ++ " parameter(s), got " ++ String.fromInt (List.length params)))

            else if List.all Kind.isResolved parameterKinds then
                let
                    forwarded =
                        List.range (List.length params) (List.length parameterKinds - 1)
                            |> List.map (\index -> { text = "$lambdaArg" ++ String.fromInt marker.span.start ++ ":" ++ String.fromInt index, span = marker.span })

                    expanded =
                        if List.isEmpty forwarded then
                            body

                        else
                            { body | node = Invoke body (List.map (\name -> { span = name.span, node = Apply name [] }) forwarded) }
                in
                initializeFunction functions
                    (Just { params = parameterKinds, result = result })
                    { name = marker, params = params ++ forwarded, pattern = Nothing, value = expanded }
                    { scope = scope, reversed = [], localLimit = scope.nextSlot, lifted = [] }
                    |> Result.andThen
                        (\setup ->
                            Dict.get marker.text setup.scope.localFunctions
                                |> Result.fromMaybe (at marker.span "Missing lifted lambda")
                                |> Result.andThen (localCallback expected setup.scope marker)
                                |> Result.map (\callback -> { callback | lifted = callback.lifted ++ setup.lifted })
                        )

            else
                case Infer.lambdaKind (localInference functions scope) parameterKinds result params body of
                    Just solved ->
                        lowerLambda solved functions scope marker params body

                    Nothing ->
                        Err (at marker.span "Lambda needs known parameter types")

        Unresolved ->
            case Infer.lambdaKind (localInference functions scope) (List.repeat (List.length params) Unresolved) Unresolved params body of
                Just solved ->
                    lowerLambda solved functions scope marker params body

                Nothing ->
                    Err (at marker.span "Lambda needs an expected function type")

        _ ->
            Err (at marker.span "Lambda needs an expected function type")


lowerComposition : Kind -> Functions -> Scope -> Bool -> Expr -> Expr -> Result Error Typed
lowerComposition expected functions scope forward left right =
    let
        ( input, output ) =
            case expected of
                Function [ param ] result ->
                    ( param, result )

                _ ->
                    ( Unresolved, Unresolved )

        ( first, second, firstField ) =
            if forward then
                ( left, right, 0 )

            else
                ( right, left, 1 )

        secondField =
            1 - firstField

        operands =
            { scope | nextSlot = scope.nextSlot + 1 }

        readAdapterField index =
            Wasm.LocalGet 0 :: CustomRuntime.loadField index

        callUnary field =
            readAdapterField field ++ CustomRuntime.loadTag ++ [ Wasm.I32WrapI64, Wasm.CallIndirect 2 0 ]

        body =
            readAdapterField secondField
                ++ readAdapterField firstField
                ++ [ Wasm.LocalGet 1 ]
                ++ callUnary firstField
                ++ callUnary secondField

        key =
            runtimeHelperKey scope.dataContext firstField

        finish : Kind -> Typed -> Typed -> Result Error Typed
        finish param a b =
            case b.kind of
                Function [ _ ] result ->
                    let
                        captures =
                            if forward then
                                [ a, b ]

                            else
                                [ b, a ]

                        closure =
                            generatedCallback scope key (Function [ param ] result) 2 (List.map .code captures)
                                { kind = result, code = body, localLimit = 2, lifted = [] }
                    in
                    Ok
                        { closure
                            | localLimit = max closure.localLimit (max a.localLimit b.localLimit)
                            , lifted = closure.lifted ++ a.lifted ++ b.lifted
                        }

                _ ->
                    Err (at second.span "Expected a unary function for composition")

        fromInput =
            lowerAs (Function [ input ] Unresolved) functions operands first
                |> Result.andThen
                    (\a ->
                        case a.kind of
                            Function [ param ] middle ->
                                lowerAs (Function [ middle ] output) functions operands second
                                    |> Result.andThen (finish param a)

                            _ ->
                                Err (at first.span "Expected a unary function for composition")
                    )

        fromOutput : () -> Result Error Typed
        fromOutput () =
            lowerAs (Function [ Unresolved ] output) functions operands second
                |> Result.andThen
                    (\b ->
                        case b.kind of
                            Function [ middle ] _ ->
                                lowerAs (Function [ input ] middle) functions operands first
                                    |> Result.andThen
                                        (\a ->
                                            case a.kind of
                                                Function [ param ] _ ->
                                                    finish param a b

                                                _ ->
                                                    Err (at first.span "Expected a unary function for composition")
                                        )

                            _ ->
                                Err (at second.span "Expected a unary function for composition")
                    )
    in
    case fromInput of
        Err error ->
            if Kind.isResolved output then
                fromOutput () |> Result.mapError (always error)

            else
                Err error

        Ok value ->
            Ok value


{-| Reserve the part of the named-adapter key range above all source function indices.
-}
runtimeHelperKey : DataContext -> Int -> Int
runtimeHelperKey context helper =
    generatedKey (context.allocatorIndex + helper) 3


generatedKey : Int -> Int -> Int
generatedKey slot family =
    -(8 * slot + family)


emitCall : Int -> Kind -> List Instruction -> List Instruction -> List Typed -> Typed
emitCall nextSlot kind prefix suffix arguments =
    { kind = kind
    , code = List.concat (prefix :: List.map .code arguments ++ [ suffix ])
    , localLimit = List.foldl (\child ceilingSlot -> max child.localLimit ceilingSlot) nextSlot arguments
    , lifted = List.concatMap .lifted arguments
    }


lowerCall : Kind -> Functions -> Scope -> Name -> List Expr -> CallTarget -> Result Error Typed
lowerCall expected functions scope name args target =
    case fuseSuffix scope name args of
        Just fused ->
            lowerCall expected functions scope { name | text = "$startsWithSuffix" } fused
                { params = [ Text, Integer, Text ], kind = Boolean, environment = []
                , invocation = DirectHelper (runtimeHelperKey scope.dataContext 53) CustomRuntime.stringStartsWithAt
                }

        Nothing ->
            lowerUnfusedCall expected functions scope name args target


{-| PEG checks one literal at each input offset. Avoid copying the remaining
input for a prefix test, but only for the verified default core implementation.
-}
fuseSuffix : Scope -> Name -> List Expr -> Maybe (List Expr)
fuseSuffix scope name args =
    if scope.dataContext.fuseStringSuffix && name.text == "String.startsWith" && not (Set.member "String" scope.dataContext.importedQualifiers) then
        case args of
            [ prefix, { node } ] ->
                case node of
                    Apply drop [ offset, text ] ->
                        if drop.text == "String.dropLeft" then
                            Just [ prefix, offset, text ]

                        else
                            Nothing

                    _ ->
                        Nothing

            _ ->
                Nothing

    else
        Nothing


lowerUnfusedCall : Kind -> Functions -> Scope -> Name -> List Expr -> CallTarget -> Result Error Typed
lowerUnfusedCall expected functions scope name args target =
    let
        count =
            List.length args

        remaining =
            List.drop count target.params
    in
    if count > 0 && not (List.isEmpty remaining) then
        lowerPartial expected functions scope name args target remaining

    else
        let
            arity =
                List.length target.params

            invoke : Bool -> Kind -> List Expr -> Result Error Typed
            invoke applyingResult resultContext applied =
                let
                    specialize : Dict String Kind -> Dict String Kind
                    specialize solutions =
                        Kind.constrain target.kind resultContext solutions |> Maybe.withDefault solutions

                    callback kind =
                        case kind of
                            Function [ _ ] _ ->
                                True

                            _ ->
                                False

                    check : Dict String Kind -> Result Error ( Dict String Kind, List Typed )
                    check initial =
                        checkArgumentsWith initial specialize functions scope name target.params applied

                    contextualize : Error -> Result Error ( Dict String Kind, List Typed )
                    contextualize original =
                        let
                            initial =
                                specialize Dict.empty
                        in
                        if List.any (\kind -> kind /= Unresolved) (Dict.values initial) then
                            check initial |> Result.mapError (always original)

                        else
                            Err original
                in
                check
                    (if List.any Kind.isNumberName (Set.toList (Kind.parameters target.kind))
                        || (Dict.member name.text scope.dataContext.constructors && List.member Floating (Dict.values (specialize Dict.empty)))
                        || List.any callback (Dict.values (specialize Dict.empty)) then
                        specialize Dict.empty

                     else
                        Dict.empty
                    )
                    |> (\checked ->
                            case checked of
                                Ok _ ->
                                    checked

                                Err original ->
                                    contextualize original
                       )
                    |> Result.andThen
                        (\( solved, values ) ->
                            let
                                substitutions =
                                    if applyingResult then
                                        solved

                                    else
                                        List.foldl defaultNumber solved (Set.toList (Kind.parameters target.kind))
                            in
                            witnessArgument scope name target substitutions
                                |> Result.map
                                    (\witness ->
                                        let
                                            kind =
                                                if applyingResult then
                                                    -- The remaining arguments can still specialize any unbound parameters.
                                                    Kind.mapParameters (\param -> Dict.get param substitutions |> Maybe.withDefault (Parameter param)) target.kind

                                                else
                                                    Kind.instantiate substitutions target.kind

                                            value =
                                                emitCall scope.nextSlot kind (List.concat target.environment) (witness.code ++ callSuffix target target.environment) values
                                        in
                                        linkDirectHelper scope.dataContext target { value | lifted = value.lifted ++ witness.lifted, localLimit = max value.localLimit witness.localLimit }
                                    )
                        )
        in
        if count <= arity then
            invoke False expected args

        else
            let
                continue closure =
                    case closure.kind of
                        Function _ _ ->
                            applyReturned expected functions scope name (List.drop arity args) closure

                        _ ->
                            Err (arityError name arity count)
            in
            invoke True Unresolved (List.take arity args) |> Result.andThen continue


linkDirectHelper : DataContext -> CallTarget -> Typed -> Typed
linkDirectHelper context target value =
    let
        link : Int -> Int -> { locals : Int, body : List Instruction } -> Typed
        link key arity helper =
            { value
                | lifted =
                    runtimeFunction key arity target.kind helper :: value.lifted
            }
    in
    case target.invocation of
        DirectHelper key helper ->
            link key (List.length target.params) helper

        LinkedHelper key helper dependencies ->
            link key (List.length target.params) helper
                |> (\linked -> { linked | lifted = dependencies ++ linked.lifted })

        OrderedHelper key helper ->
            link key (1 + List.length target.params) helper
                |> (\linked -> { linked | lifted = comparisonFunction context :: linked.lifted })

        _ ->
            value


hasTypeWitness : String -> Bool
hasTypeWitness name =
    Kind.isComparableName name || Kind.isNumberName name || Kind.isAppendableName name


needsComparison : Signature -> Bool
needsComparison signature =
    List.any (Kind.parameters >> Set.toList >> List.any hasTypeWitness) (signature.result :: signature.params)


comparisonNames : Set String -> List String
comparisonNames names =
    Set.toList names |> List.filter hasTypeWitness


{-| Keep one hidden argument even for multiple constrained variables. Only
multi-witness calls need a vector, indexed in the signature's sorted name order.
-}
comparisonArguments : Scope -> Span -> List Kind -> Dict String Kind -> Result Error Witness
comparisonArguments scope span kinds substitutions =
    let
        names =
            List.foldl (\kind acc -> Set.union (Kind.parameters kind) acc) Set.empty kinds |> comparisonNames

        slot =
            scope.nextSlot

        store : Int -> Witness -> List Instruction
        store index part =
            [ Wasm.LocalGet slot, Wasm.I32WrapI64 ] ++ part.code ++ [ CustomRuntime.storeField index ]

        pack : List Witness -> Witness
        pack parts =
            case parts of
                [ single ] ->
                    single

                _ ->
                    { code =
                        [ CustomRuntime.int (8 * (1 + List.length parts)), Wasm.Call scope.dataContext.allocatorIndex, Wasm.LocalSet slot ]
                            ++ List.concat (List.indexedMap store parts)
                            ++ [ Wasm.LocalGet slot ]
                    , localLimit = slot + 1
                    , lifted = List.concatMap .lifted parts
                    }

        argument key =
            let
                actual =
                    Dict.get key substitutions |> Maybe.withDefault Unresolved
            in
            -- A plain appendable list needs no evidence about its elements.
            -- compappend instead carries the full ordering descriptor.
            case actual of
                Custom "List" [ _ ] ->
                    if Kind.isAppendableName key && not (Kind.isComparableName key) then
                        Ok { code = [ CustomRuntime.int 0 ], lifted = [], localLimit = 0 }

                    else
                        comparisonWitness scope span actual

                _ ->
                    comparisonWitness scope span actual
    in
    traverse argument names
        |> Result.map pack


comparisonSlot : String
comparisonSlot =
    "$comparison"


equalitySlot : String
equalitySlot =
    "$equality"


equalityType : String
equalityType =
    "$equatable"


needsEquality : Signature -> Bool
needsEquality signature =
    List.any (Kind.parameters >> Set.member equalityType) (signature.result :: signature.params)


type alias Witness =
    { code : List Instruction, lifted : List IndexedFunction, localLimit : Int }


comparisonFunction : DataContext -> IndexedFunction
comparisonFunction context =
    let
        key =
            runtimeHelperKey context 5

        helper =
            CustomRuntime.compareValues key
    in
    indexedFunction key 3 { kind = Integer, code = helper.body, localLimit = 3 + helper.locals, lifted = [] }


orderingError : Span -> Kind -> Error
orderingError span kind =
    at span ("Expected comparable Int, Float, String, Char, list, or tuple, got " ++ Kind.text kind)


comparisonWitness : Scope -> Span -> Kind -> Result Error Witness
comparisonWitness scope span kind =
    let
        single : Instruction -> Witness
        single code =
            { code = [ code ], lifted = [], localLimit = 0 }

        unsupported =
            Err (orderingError span kind)

        descriptor : Int -> List Instruction -> List Kind -> Result Error Witness
        descriptor count fixed children =
            let
                key =
                    runtimeHelperKey scope.dataContext 7

                helper =
                    CustomRuntime.comparisonDescriptor scope.dataContext.allocatorIndex

                pack : List Witness -> Witness
                pack parts =
                    { code = [ CustomRuntime.int count ] ++ List.concatMap .code parts ++ fixed ++ [ Wasm.Call key ]
                    , lifted = indexedFunction key 4 { kind = Integer, code = helper.body, localLimit = 4 + helper.locals, lifted = [] } :: List.concatMap .lifted parts
                    , localLimit = 0
                    }
            in
            traverse (comparisonWitness scope span) children |> Result.map pack
    in
    case kind of
        Integer ->
            Ok (single (CustomRuntime.int 0))

        Text ->
            Ok (single (CustomRuntime.int 1))

        Character ->
            Ok (single (CustomRuntime.int 2))

        Floating ->
            Ok (single (CustomRuntime.int 3))

        Rigid name ->
            let
                names =
                    comparisonNames scope.enclosingTypes
            in
            case Dict.get comparisonSlot scope.locals of
                Just slot ->
                    if not (List.member name names) then
                        unsupported

                    else if List.length names == 1 then
                        Ok (single (Wasm.LocalGet slot.index))

                    else
                        Ok
                            { code = Wasm.LocalGet slot.index :: CustomRuntime.loadField (List.length (List.filter (\key -> key < name) names))
                            , lifted = []
                            , localLimit = 0
                            }

                Nothing ->
                    unsupported

        Custom "List" [ item ] ->
            case Dict.get "[]" scope.dataContext.constructors of
                Just nil ->
                    descriptor 1 [ CustomRuntime.int nil.tag, CustomRuntime.int 0 ] [ item ]

                Nothing ->
                    unsupported

        Custom "(,)" ([ _, _ ] as items) ->
            descriptor 2 [ CustomRuntime.int 0 ] items

        Custom "(,,)" ([ _, _, _ ] as items) ->
            descriptor 3 [] items

        _ ->
            unsupported


witnessArgument : Scope -> Name -> CallTarget -> Dict String Kind -> Result Error Witness
witnessArgument scope name target substitutions =
    let
        resolveWitness () =
            comparisonArguments scope name.span (target.kind :: target.params) substitutions
    in
    case target.invocation of
        DirectOrdered _ ->
            resolveWitness ()

        DirectEquality _ ->
            equalityWitness scope name.span (Dict.get equalityType substitutions |> Maybe.withDefault Unresolved)

        OrderedHelper _ _ ->
            resolveWitness ()

        _ ->
            Ok { code = [], lifted = [], localLimit = 0 }


applyReturned : Kind -> Functions -> Scope -> Name -> List Expr -> Typed -> Result Error Typed
applyReturned expected functions scope name args closure =
    case closure.kind of
        Function params result ->
            let
                slot =
                    scope.nextSlot

                target =
                    { params = params, kind = result, environment = [ [ Wasm.LocalGet slot ] ], invocation = Indirect }
            in
            lowerCall expected functions { scope | nextSlot = slot + 1 } name args target
                |> Result.map
                    (\call ->
                        { call
                            | code = closure.code ++ [ Wasm.LocalSet slot ] ++ call.code
                            , localLimit = max closure.localLimit call.localLimit
                            , lifted = closure.lifted ++ call.lifted
                        }
                    )

        _ ->
            Err (at name.span "Expected a returned function to apply")


callSuffix : CallTarget -> List (List Instruction) -> List Instruction
callSuffix target environment =
    case target.invocation of
        Direct instructions ->
            instructions

        DirectOrdered index ->
            [ Wasm.Call index ]

        DirectEquality index ->
            [ Wasm.Call index ]

        OrderedHelper key _ ->
            [ Wasm.Call key ]

        DirectHelper key _ ->
            [ Wasm.Call key ]

        LinkedHelper key _ _ ->
            [ Wasm.Call key ]

        Indirect ->
            List.concat environment ++ CustomRuntime.loadTag ++ [ Wasm.I32WrapI64, Wasm.CallIndirect (1 + List.length target.params) 0 ]


lowerPartial : Kind -> Functions -> Scope -> Name -> List Expr -> CallTarget -> List Kind -> Result Error Typed
lowerPartial expected functions scope name args target remaining =
    let
        provided =
            List.take (List.length args) target.params

        -- Slot zero in the adapter is the closure pointer; its fields start with the target environment.
        captures =
            List.length target.environment

        captured index =
            Wasm.LocalGet 0 :: CustomRuntime.loadField index

        savedEnvironment =
            List.indexedMap (\index _ -> captured index) target.environment

        arity =
            1 + List.length remaining

        signature =
            Function remaining target.kind

        finish : Dict String Kind -> List Typed -> Witness -> Result Error Typed
        finish substitutions values witness =
            let
                kind =
                    Kind.instantiate substitutions signature

                extra =
                    if List.isEmpty witness.code then
                        []

                    else
                        captured (captures + List.length values)

                code =
                    List.concat savedEnvironment
                        ++ List.concat (List.indexedMap (\index _ -> captured (captures + index)) values)
                        ++ List.map Wasm.LocalGet (List.range 1 (arity - 1))
                        ++ extra
                        ++ callSuffix target savedEnvironment

                -- Pair the source offset with a unique function index, including across modules.
                key =
                    generatedKey (name.span.start * scope.dataContext.allocatorIndex + scope.functionIndex + 1) 0

                closure =
                    generatedCallback scope key kind arity (target.environment ++ List.map .code values ++ (if List.isEmpty witness.code then [] else [ witness.code ]))
                        { kind = target.kind, code = code, localLimit = arity, lifted = [] }
            in
            -- Constructor callbacks may leave an unused result parameter
            -- open (e.g. the error type of Ok in Result.andThen Ok).
            if Kind.isResolved kind || (Dict.member name.text scope.dataContext.constructors && List.all (Kind.instantiate substitutions >> Kind.isResolved) remaining) then
                Ok
                    (linkDirectHelper scope.dataContext target
                        { closure
                            | localLimit = List.foldl (\child ceilingSlot -> max child.localLimit ceilingSlot) (max closure.localLimit witness.localLimit) values
                            , lifted = closure.lifted ++ List.concatMap .lifted values ++ witness.lifted
                        }
                    )

            else
                Err (at name.span ("Partial application needs a known remaining function type: " ++ name.text))

        contextual =
            case expected of
                Function _ _ ->
                    Kind.constrain signature expected Dict.empty
                        |> Result.fromMaybe (typeMismatch name.span expected signature)

                _ ->
                    Ok Dict.empty
    in
    contextual
        |> Result.andThen
            (\initial ->
                checkArgumentsFrom initial functions { scope | nextSlot = scope.nextSlot + 1 } name provided args
                    |> Result.andThen
                        (\( substitutions, values ) ->
                            witnessArgument { scope | nextSlot = scope.nextSlot + 1 } name target substitutions |> Result.andThen (finish substitutions values)
                        )
            )


{-| A combinator taking (a -> b) invokes a unary closure even when b
is another function. Keep normal multi-argument calls flat, but at this
boundary capture the original closure once, then one argument per step.
The adapter code depends only on arity and the number of saved arguments.
-}
adaptCallback : Scope -> Kind -> Typed -> Typed
adaptCallback scope expected value =
    case ( expected, value.kind ) of
        ( Function [ _ ] _, Function ((first :: second :: rest) as inputs) result ) ->
            let
                arity =
                    List.length inputs

                field i =
                    Wasm.LocalGet 0 :: CustomRuntime.loadField i

                step index param remaining =
                    let
                        captures =
                            if index == 0 then
                                [ value.code ]

                            else
                                List.map field (List.range 0 (index - 1)) ++ [ [ Wasm.LocalGet 1 ] ]

                        slot =
                            if index == 0 then
                                value.localLimit

                            else
                                2

                        body =
                            case remaining of
                                next :: tail ->
                                    step (index + 1) next tail

                                [] ->
                                    { kind = result, localLimit = 2, lifted = []
                                    , code = List.concatMap field (List.range 0 index) ++ [ Wasm.LocalGet 1 ]
                                        ++ field 0 ++ CustomRuntime.loadTag ++ [ Wasm.I32WrapI64, Wasm.CallIndirect (arity + 1) 0 ]
                                    }

                        key =
                            generatedKey (arity * arity + index) 7

                        closure =
                            generatedCallback { scope | nextSlot = slot } key (Function [ param ] body.kind) 2 captures body
                    in
                    { closure | lifted = closure.lifted ++ body.lifted }

                adapted =
                    step 0 first (second :: rest)
            in
            { adapted | lifted = value.lifted ++ adapted.lifted }

        _ ->
            value


checkArgumentsFrom : Dict String Kind -> Functions -> Scope -> Name -> List Kind -> List Expr -> Result Error ( Dict String Kind, List Typed )
checkArgumentsFrom initial =
    checkArgumentsWith initial identity


checkArgumentsWith : Dict String Kind -> (Dict String Kind -> Dict String Kind) -> Functions -> Scope -> Name -> List Kind -> List Expr -> Result Error ( Dict String Kind, List Typed )
checkArgumentsWith initial specialize functions scope name params args =
    let
        check : ( Int, ( Kind, Expr ) ) -> ( Dict String Kind, List ( Int, Typed ) ) -> Result Error ( Dict String Kind, List ( Int, Typed ) )
        check ( index, ( template, arg ) ) ( substitutions, checked ) =
            let
                expected =
                    Kind.instantiate substitutions template
                argument =
                    case ( expected, lowerWithExpected expected functions scope arg ) of
                        ( Function [ _ ] _, Err original ) ->
                            -- Constructors and lambdas check their flat arity
                            -- before producing a closure. Recover that shape.
                            lowerWithExpected Unresolved functions scope arg
                                |> Result.mapError (always original)

                        ( _, checkedArg ) ->
                            checkedArg
            in
            argument
                |> Result.map (adaptCallback scope expected)
                |> Result.andThen
                    (\value ->
                        let
                            specialized =
                                Kind.instantiate substitutions template

                            wanted =
                                if specialized == Unresolved && needsComparison { params = [], result = template } then
                                    template

                                else
                                    specialized
                        in
                        Kind.constrain template value.kind substitutions
                            |> Result.fromMaybe (typeMismatch arg.span wanted value.kind)
                            |> Result.map (\updated -> ( updated, ( index, value ) :: checked ))
                    )

        needsContext : ( Int, ( Kind, Expr ) ) -> Bool
        needsContext ( _, ( template, arg ) ) =
            case arg.node of
                IntLiteral _ ->
                    List.any Kind.isNumberName (Set.toList (Kind.parameters template))

                Lambda _ _ _ ->
                    True

                Compose _ _ _ ->
                    True

                Apply callee applied ->
                    let
                        partial targetParams targetResult =
                            List.length targetParams > List.length applied && not (Kind.isResolved (Function targetParams targetResult))
                    in
                    (List.isEmpty applied && String.startsWith "." callee.text)
                        || (Dict.get callee.text scope.localFunctions
                                |> Maybe.map (\local -> partial local.params local.kind)
                                |> Maybe.withDefault False
                           )
                        || (resolveGlobal functions scope.dataContext callee
                                |> Result.toMaybe
                                |> Maybe.map (\target -> partial target.params target.kind)
                                |> Maybe.withDefault False
                           )
                        || (Dict.get callee.text scope.dataContext.types.aliases
                                |> Maybe.map (\alias_ -> not (List.isEmpty alias_.params) && (alias_.constructor |> Maybe.map (.fields >> List.length >> (\arity -> arity > List.length applied)) |> Maybe.withDefault False))
                                |> Maybe.withDefault False
                           )

                _ ->
                    False
    in
    checkArity name (List.length params) (List.length args)
        |> Result.andThen
            (\_ ->
                let
                    ( contextual, ordinary ) =
                        List.map2 Tuple.pair params args |> List.indexedMap Tuple.pair |> List.partition needsContext
                in
                -- Let ordinary arguments establish their types before using result context.
                List.foldl (\field -> Result.andThen (check field)) (Ok ( initial, [] )) ordinary
                    |> Result.map (Tuple.mapFirst specialize)
                    |> (\checked -> List.foldl (\field -> Result.andThen (check field)) checked contextual)
            )
        |> Result.map (Tuple.mapSecond (List.sortBy Tuple.first >> List.map Tuple.second))


lowerAccessorCallback : Scope -> Kind -> Name -> Result Error Typed
lowerAccessorCallback scope expected field =
    case expected of
        Function [ Record fields ] _ ->
            lookupField field fields
                |> Result.map
                    (\kind ->
                        let
                            index =
                                fieldIndex field.text fields

                            -- Accessor code depends only on the canonical field offset.
                            key =
                                generatedKey index 1
                        in
                        generatedCallback scope key (Function [ Record fields ] kind) 2 []
                            { kind = kind, code = Wasm.LocalGet 1 :: CustomRuntime.loadField index, localLimit = 2, lifted = [] }
                    )

        _ ->
            -- shortcut: an accessor callback needs a known closed record; infer its shape when row types are supported.
            Err (at field.span ("Accessor ." ++ field.text ++ " needs a callback type with a known record argument"))


lowerAliasCallback : Scope -> Kind -> Name -> RecordInfo -> Result Error Typed
lowerAliasCallback scope expected name alias_ =
    let
        fields =
            alias_.fields

        signature =
            Function (List.map Tuple.second fields) (Record (Dict.fromList fields))
    in
    Kind.constrain signature expected Dict.empty
        |> Result.fromMaybe (typeMismatch name.span expected signature)
        |> Result.andThen
            (\substitutions ->
                let
                    specialized =
                        Kind.instantiate substitutions signature
                in
                if Kind.isResolved specialized then
                    Ok (generatedCallback scope (aliasHelperKey alias_) specialized (1 + List.length fields) [] (aliasHelperBody scope fields))

                else
                    Err (at name.span ("Record constructor " ++ name.text ++ " needs a concrete callback type"))
            )


aliasHelperKey : RecordInfo -> Int
aliasHelperKey alias_ =
    generatedKey alias_.index 2


aliasHelperBody : Scope -> List ( String, Kind ) -> Typed
aliasHelperBody scope fields =
    let
        arity =
            1 + List.length fields

        load : Int -> ( String, Kind ) -> ( String, Typed )
        load index ( field, kind ) =
            ( field, { kind = kind, code = [ Wasm.LocalGet (index + 1) ], localLimit = arity, lifted = [] } )
    in
    emitRecord { scope | nextSlot = arity } (List.indexedMap load fields)


{-| A function value is an arena pointer to a table index and its captures.
Every indirect entry takes that pointer before the explicit arguments.
Generated keys separate accessors, alias constructors, named adapters, and partial calls.
-}
generatedCallback : Scope -> Int -> Kind -> Int -> List (List Instruction) -> Typed -> Typed
generatedCallback scope key kind arity captures body =
    let
        slot =
            scope.nextSlot

        store : Int -> List Instruction -> List Instruction
        store index code =
            [ Wasm.LocalGet slot, Wasm.I32WrapI64 ] ++ code ++ [ CustomRuntime.storeField index ]
    in
    { kind = kind
    , code =
        [ CustomRuntime.int (8 * (1 + List.length captures)), Wasm.Call scope.dataContext.allocatorIndex, Wasm.LocalTee slot, Wasm.I32WrapI64, Wasm.RefFunc key, CustomRuntime.storeTag ]
            ++ List.concat (List.indexedMap store captures)
            ++ [ Wasm.LocalGet slot ]
    , localLimit = slot + 1
    , lifted = [ indexedFunction key arity body ]
    }


fieldIndex : String -> Dict String a -> Int
fieldIndex field fields =
    List.length (List.filter (\key -> key < field) (Dict.keys fields))


recordFields : Span -> Kind -> Result Error (Dict String Kind)
recordFields span kind =
    case kind of
        Record fields ->
            Ok fields

        OpenRecord _ fields ->
            Ok fields

        _ ->
            Err (at span ("Expected a record, got " ++ Kind.text kind))


lookupField : Name -> Dict String Kind -> Result Error Kind
lookupField field fields =
    Dict.get field.text fields
        |> Result.fromMaybe (at field.span ("Record has no field: " ++ field.text))


fieldAddress : DataContext -> Name -> Result Error (List Instruction)
fieldAddress context field =
    Dict.get field.text context.recordKeys
        |> Result.fromMaybe (at field.span "Missing record field key")
        |> Result.map (\id -> [ CustomRuntime.int id, Wasm.Call (runtimeHelperKey context 30) ])


fieldRead : DataContext -> Kind -> Dict String Kind -> Name -> Result Error (List Instruction)
fieldRead context kind fields field =
    case kind of
        OpenRecord _ _ ->
            fieldAddress context field |> Result.map (\address -> address ++ CustomRuntime.loadField 0)

        _ ->
            Ok (CustomRuntime.loadField (fieldIndex field.text fields))


lowerField : Functions -> Scope -> Expr -> Name -> Result Error Typed
lowerField functions scope base field =
    lowerExpr functions scope base
        |> Result.andThen
            (\value ->
                recordFields base.span value.kind
                    |> Result.andThen
                        (\fields ->
                            Result.map2 (\kind read -> { value | kind = kind, code = value.code ++ read })
                                (lookupField field fields)
                                (fieldRead scope.dataContext value.kind fields field)
                        )
            )


lowerRecord : Kind -> Functions -> Scope -> Maybe Name -> List ( Name, Expr ) -> Result Error Typed
lowerRecord expected functions scope base fields =
    let
        slot =
            scope.nextSlot

        fieldKind : String -> Kind
        fieldKind name =
            case expected of
                Record kinds ->
                    Dict.get name kinds |> Maybe.withDefault Unresolved

                _ ->
                    Unresolved

        lowerItem : Scope -> ( Name, Expr ) -> Result Error ( String, Typed )
        lowerItem fieldScope ( name, expr ) =
            lowerWithExpected (fieldKind name.text) functions fieldScope expr |> Result.map (Tuple.pair name.text)

        construct =
            traverse (lowerItem { scope | nextSlot = slot + 1 }) fields
                |> Result.map (emitRecord scope)

        update : Name -> Dict String Expr -> Result Error Typed
        update name replacements =
            lowerExpr functions scope { span = name.span, node = Apply name [] }
                |> Result.andThen
                    (\old ->
                        recordFields name.span old.kind
                            |> Result.andThen
                                (\kinds ->
                                    let
                                        replace : ( Name, Expr ) -> Result Error ( String, Typed )
                                        replace ( field, expr ) =
                                            lookupField field kinds
                                                |> Result.andThen (\kind -> lowerAs kind functions { scope | nextSlot = slot + 2 } expr)
                                                |> Result.map (Tuple.pair field.text)

                                        keep : Int -> ( String, Kind ) -> Maybe ( String, Typed )
                                        keep index ( field, kind ) =
                                            if Dict.member field replacements then
                                                Nothing

                                            else
                                                Just ( field, { kind = kind, code = Wasm.LocalGet slot :: CustomRuntime.loadField index, localLimit = slot + 2, lifted = [] } )

                                        finishClosed : List ( String, Typed ) -> Typed
                                        finishClosed changed =
                                            let
                                                unchanged =
                                                    List.indexedMap keep (Dict.toList kinds) |> List.filterMap identity

                                                new =
                                                    emitRecord { scope | nextSlot = slot + 1 } (changed ++ unchanged)
                                            in
                                            { new
                                                | code = old.code ++ [ Wasm.LocalSet slot ] ++ new.code
                                                , localLimit = max old.localLimit new.localLimit
                                                , lifted = old.lifted ++ new.lifted
                                            }
                                    in
                                    case old.kind of
                                        OpenRecord _ _ ->
                                            Result.map2 (emitOpenUpdate scope old)
                                                (traverse replace fields)
                                                (traverse (Tuple.first >> fieldAddress scope.dataContext) fields)

                                        _ ->
                                            traverse replace fields |> Result.map finishClosed
                                )
                    )
    in
    unique "record field" fields
        |> Result.andThen
            (\replacements ->
                case base of
                    Nothing ->
                        construct

                    Just name ->
                        update name replacements
            )


lowerRecordConstructor : Kind -> Functions -> Scope -> Name -> List Expr -> RecordInfo -> Result Error Typed
lowerRecordConstructor expected functions scope name args alias_ =
    let
        fields =
            alias_.fields

        params =
            List.map Tuple.second fields

        remaining =
            List.drop (List.length args) params
    in
    if not (List.isEmpty args) && not (List.isEmpty remaining) then
        let
            key =
                aliasHelperKey alias_

            target =
                { params = params
                , kind = Record (Dict.fromList fields)
                , environment = [ [ CustomRuntime.int 0 ] ]
                , invocation = Direct [ Wasm.Call key ]
                }
        in
        lowerPartial expected functions scope name args target remaining
            |> Result.map (\partial -> { partial | lifted = indexedFunction key (1 + List.length fields) (aliasHelperBody scope fields) :: partial.lifted })

    else
        checkArgumentsFrom Dict.empty functions { scope | nextSlot = scope.nextSlot + 1 } name params args
            |> Result.map
                (\( substitutions, values ) ->
                    List.map2
                        (\( field, template ) value -> ( field, { value | kind = Kind.instantiate substitutions template } ))
                        fields
                        values
                        |> emitRecord scope
                )


emitOpenUpdate : Scope -> Typed -> List ( String, Typed ) -> List (List Instruction) -> Typed
emitOpenUpdate scope old changes addresses =
    let
        slot =
            scope.nextSlot

        key =
            runtimeHelperKey scope.dataContext 79

        helper =
            runtimeFunction key 1 old.kind (CustomRuntime.copyRecord scope.dataContext.allocatorIndex)

        store address ( _, value ) =
            [ Wasm.LocalGet slot ] ++ address ++ [ Wasm.I32WrapI64 ] ++ value.code ++ [ CustomRuntime.storeField 0 ]
    in
    { kind = old.kind
    , code =
        old.code ++ [ Wasm.Call key, Wasm.LocalSet slot ]
            ++ List.concat (List.map2 store addresses changes)
            ++ [ Wasm.LocalGet slot ]
    , localLimit = List.foldl (\( _, value ) limit -> max value.localLimit limit) (max old.localLimit (slot + 1)) changes
    , lifted = helper :: old.lifted ++ List.concatMap (Tuple.second >> .lifted) changes
    }


emitRecord : Scope -> List ( String, Typed ) -> Typed
emitRecord scope items =
    let
        slot =
            scope.nextSlot

        store : ( Int, Typed ) -> List Instruction
        store ( index, value ) =
            [ Wasm.LocalGet slot, Wasm.I32WrapI64 ] ++ value.code ++ [ CustomRuntime.storeField index ]

        -- Assign canonical offsets, but evaluate the field expressions in source order.
        sorted =
            items
                |> List.indexedMap (\order ( name, value ) -> ( name, order, value ))
                |> List.sortBy (\( name, _, _ ) -> name)

        stores =
            sorted
                |> List.indexedMap (\index ( _, order, value ) -> ( order, ( index, value ) ))
                |> List.sortBy Tuple.first
                |> List.concatMap (Tuple.second >> store)

        width =
            List.length items

        keys =
            scope.dataContext.recordKeys

        keyed =
            not (Dict.isEmpty keys)

        extended =
            (Dict.size keys > 6 || width > 255) && List.any (\( field, _, _ ) -> Dict.member field keys) sorted

        position : Int -> ( String, Int, Typed ) -> Int
        position index ( field, _, _ ) =
            case Dict.get field keys of
                Just id ->
                    List.foldl (\_ factor -> factor * 256) (index + 1) (List.repeat (id - 1) ())

                Nothing ->
                    0

        metadata =
            if extended then
                [ Wasm.LocalGet slot, Wasm.I32WrapI64, CustomRuntime.int (0 - width), CustomRuntime.storeTag ]
                    ++ List.concat
                        (List.indexedMap
                            (\index ( field, _, _ ) ->
                                [ Wasm.LocalGet slot, Wasm.I32WrapI64, CustomRuntime.int (Dict.get field keys |> Maybe.withDefault 0), CustomRuntime.storeField (width + index) ]
                            )
                            sorted
                        )

            else if keyed then
                let
                    packed =
                        List.indexedMap position sorted |> List.foldl (+) 0
                in
                [ Wasm.LocalGet slot, Wasm.I32WrapI64, CustomRuntime.int width, CustomRuntime.int 48, Wasm.I64Shl, CustomRuntime.int packed, Wasm.I64Or, CustomRuntime.storeTag ]

            else
                []
    in
    { kind = Record (Dict.fromList (List.map (Tuple.mapSecond .kind) items))
    , code =
        [ CustomRuntime.int (8 * (width + 1 + (if extended then width else 0))), Wasm.Call scope.dataContext.allocatorIndex, Wasm.LocalSet slot ]
            ++ stores
            ++ metadata
            ++ [ Wasm.LocalGet slot ]
    , localLimit = List.foldl (\( _, child ) ceilingSlot -> max child.localLimit ceilingSlot) (slot + 1) items
    , lifted = List.concatMap (Tuple.second >> .lifted) items
    }


type alias LoweredArm =
    { checks : List (List Instruction), span : Span, result : Typed }


lowerCase : Kind -> Functions -> Scope -> Span -> Expr -> List CaseArm -> Result Error Typed
lowerCase expected functions scope span subject arms =
    let
        slot =
            scope.nextSlot

        armScope =
            { scope | nextSlot = slot + 1 }

        finish : Typed -> List LoweredArm -> Result Error Typed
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

        lowerBranches : Typed -> Result Error Typed
        lowerBranches value =
            resolveArms scope.dataContext value.kind subject.span arms
                |> Result.andThen (traverse (lowerArm expected functions armScope slot))
                |> Result.andThen (finish value)
    in
    lowerExpr functions scope subject
        |> Result.andThen
            (\value ->
                case value.kind of
                    Custom _ _ ->
                        -- shortcut: an ambiguous subject needs a concrete annotation until we infer types across case arms.
                        if Kind.isResolved value.kind then
                            lowerBranches value

                        else
                            Err (at subject.span ("Case subject needs a concrete type annotation: " ++ Kind.text value.kind))

                    Integer ->
                        lowerBranches value

                    Boolean ->
                        lowerBranches value

                    Character ->
                        lowerBranches value

                    Text ->
                        lowerBranches value

                    Unit ->
                        lowerBranches value

                    _ ->
                        Err (at subject.span ("Case expects a custom type, Int, Bool, Char, String, or (), got " ++ Kind.text value.kind))
            )


resolveArms : DataContext -> Kind -> Span -> List CaseArm -> Result Error (List ( Pattern, Expr ))
resolveArms dataContext kind span arms =
    let
        constructors =
            constructorsFor dataContext

        add : CaseArm -> List ( Pattern, Expr ) -> Result Error (List ( Pattern, Expr ))
        add arm previous =
            resolvePattern dataContext kind arm.pattern
                |> Result.andThen
                    (\pattern ->
                        if Patterns.useful constructors kind (List.map Tuple.first previous) pattern then
                            Ok (( pattern, arm.body ) :: previous)

                        else
                            Err (at (Parser.patternSpan arm.pattern) "Duplicate case branch or unreachable pattern")
                    )

        finish : List ( Pattern, Expr ) -> Result Error (List ( Pattern, Expr ))
        finish branches =
            if Patterns.useful constructors kind (List.map Tuple.first branches) Ignore then
                let
                    seen =
                        List.filterMap
                            (\( pattern, _ ) ->
                                case pattern of
                                    Match tag _ ->
                                        Just tag

                                    Flag flag ->
                                        Just flag

                                    _ ->
                                        Nothing
                            )
                            branches

                    missing =
                        namedConstructors dataContext kind
                            |> List.filter (\( _, constructor ) -> not (List.member constructor.tag seen))

                    visible =
                        Dict.toList dataContext.constructors
                            |> List.map (\( name, constructor ) -> ( constructor.index, name ))
                            |> Dict.fromList

                    spellings =
                        List.filterMap (Tuple.second >> .index >> (\index -> Dict.get index visible)) missing
                in
                Err
                    (at span
                        (if kind == Integer then
                            "Missing case branches: add a fallback for other integers"

                         else if kind == Character then
                            "Missing case branches: add a fallback for other characters"

                         else if kind == Text then
                            "Missing case branches: add a fallback for other strings"

                         else if kind == Boolean then
                            "Missing case branches: "
                                ++ (List.filter (\( tag, _ ) -> not (List.member tag seen)) [ ( 0, "False" ), ( 1, "True" ) ]
                                        |> List.map Tuple.second
                                        |> String.join ", "
                                   )

                         else if List.isEmpty missing then
                            "Missing case branches: nested patterns do not cover every value"

                         else if List.length spellings /= List.length missing then
                            "Missing case branches: add a fallback pattern for hidden constructors"

                         else
                            "Missing case branches: " ++ String.join ", " spellings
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
            Dict.get owner dataContext.catalog |> Maybe.withDefault []

        _ ->
            []


isEnum : DataContext -> Kind -> Bool
isEnum context kind =
    let
        constructors =
            namedConstructors context kind
    in
    not (List.isEmpty constructors) && List.all (Tuple.second >> .fields >> List.isEmpty) constructors


constructorsFor : DataContext -> Kind -> List Patterns.Constructor
constructorsFor dataContext kind =
    case kind of
        Custom _ args ->
            namedConstructors dataContext kind
                |> List.map (\( _, constructor ) -> { tag = constructor.tag, fields = patternFields constructor args })

        Boolean ->
            [ { tag = 0, fields = [] }, { tag = 1, fields = [] } ]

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

        Parser.Alias inner name ->
            resolvePattern dataContext kind inner
                |> Result.map (\resolved -> Alias resolved name kind)

        Parser.IntPattern span number ->
            unifyKind span Integer kind |> Result.map (always (Number number))

        Parser.CharPattern span char ->
            unifyKind span Character kind |> Result.map (always (Number (Char.toCode char)))

        Parser.TextPattern span value ->
            unifyKind span Text kind |> Result.map (always (Chars value))

        Parser.BoolPattern span value ->
            unifyKind span Boolean kind
                |> Result.map
                    (always
                        (Flag
                            (if value then
                                1

                             else
                                0
                            )
                        )
                    )

        Parser.RecordPattern span names ->
            recordFields span kind
                |> Result.andThen
                    (\fields ->
                        traverse
                            (\name ->
                                Result.map2 (\fieldKind read -> ( read, name, fieldKind ))
                                    (lookupField name fields)
                                    (fieldRead dataContext kind fields name)
                            )
                            names
                    )
                |> Result.map Fields

        Parser.Match name fields ->
            case ( kind, Dict.get name.text dataContext.constructors ) of
                ( _, Nothing ) ->
                    if name.text == "()" && List.isEmpty fields then
                        unifyKind name.span Unit kind |> Result.map (always Ignore)

                    else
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
    , bindings : List PatternBinding
    }


type alias PatternBinding =
    { name : Name, kind : Kind, read : List Instruction }


planPattern : List Instruction -> Pattern -> PatternPlan -> PatternPlan
planPattern access pattern plan =
    case pattern of
        Ignore ->
            plan

        Bind name kind ->
            { plan | bindings = { name = name, kind = kind, read = access } :: plan.bindings }

        Alias inner name kind ->
            planPattern access inner (planPattern access (Bind name kind) plan)

        Number number ->
            { plan | checks = (access ++ [ CustomRuntime.int number, Wasm.I64Eq ]) :: plan.checks }

        Chars value ->
            { plan | checks = CustomRuntime.stringPattern access value ++ plan.checks }

        Flag flag ->
            planPattern access (Number flag) plan

        Fields fields ->
            List.foldr
                (\( read, name, kind ) -> planPattern (access ++ read) (Bind name kind))
                plan
                fields

        Match tag fields ->
            let
                children =
                    List.indexedMap (\index field -> planPattern (access ++ CustomRuntime.loadField index) field) fields
                        |> List.foldr (\step acc -> step acc) plan
            in
            { children | checks = (access ++ CustomRuntime.loadTag ++ [ CustomRuntime.int tag, Wasm.I64Eq ]) :: children.checks }


lowerArm : Kind -> Functions -> Scope -> Int -> ( Pattern, Expr ) -> Result Error LoweredArm
lowerArm expected functions scope slot ( pattern, expr ) =
    let
        plan =
            planPattern [ Wasm.LocalGet slot ] pattern { checks = [], bindings = [] }
    in
    installPatternBindings (checkUnshadowed "Pattern name" functions) scope plan.bindings
        |> Result.andThen
            (\( bodyScope, stores ) ->
                lowerWithExpected expected functions bodyScope expr
                    |> Result.map (\body -> { checks = plan.checks, span = expr.span, result = { body | code = stores ++ body.code } })
            )


installPatternBindings : (Scope -> Name -> Result Error ()) -> Scope -> List PatternBinding -> Result Error ( Scope, List Instruction )
installPatternBindings check scope bindings =
    let
        bind : PatternBinding -> ( Scope, List (List Instruction) ) -> Result Error ( Scope, List (List Instruction) )
        bind binding ( current, stores ) =
            let
                index =
                    current.nextSlot

                name =
                    binding.name
            in
            check current name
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
    List.foldl (\binding -> Result.andThen (bind binding)) (Ok ( scope, [] )) bindings
        |> Result.map (Tuple.mapSecond (List.reverse >> List.concat))


dispatchCase : List LoweredArm -> List Instruction
dispatchCase branches =
    case branches of
        [] ->
            [ Wasm.Unreachable ]

        [ last ] ->
            -- Exhaustiveness guarantees the final arm after all previous failures.
            last.result.code

        first :: rest ->
            testPattern first.checks ++ [ Wasm.If (Type.ResultBlock Type.I64) first.result.code (dispatchCase rest) ]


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


lowerLet : Kind -> Functions -> Scope -> List ( Name, List TypeRef ) -> List Binding -> Expr -> Result Error Typed
lowerLet expected functions outer signatures bindings body =
    let
        entries =
            List.concatMap (\binding -> List.map (\name -> ( name, binding )) (Bindings.bindingNames binding)) bindings
    in
    unique "local binding" entries
        |> Result.andThen
            (\byName ->
                traverse (Tuple.first >> checkUnshadowed "Local binding" functions outer) entries
                    |> Result.andThen
                        (\_ ->
                            validateSignatures "local annotation"
                                (\name -> Set.member name outer.enclosingTypes || isOrdinaryTypeVariable name)
                                outer.dataContext.types
                                (\name ->
                                    Dict.get name byName
                                        |> Maybe.andThen
                                            (\binding ->
                                                if binding.pattern == Nothing then
                                                    Just (List.length binding.params)

                                                else
                                                    Nothing
                                            )
                                )
                                signatures
                                |> Result.map (Dict.map (\_ -> scopeSignature outer.enclosingTypes))
                        )
                    |> Result.andThen
                        (\annotated ->
                            Bindings.order byName bindings
                                |> Result.mapError (\name -> at name.span ("Cyclic local binding: " ++ name.text))
                                |> Result.andThen (lowerLetBody expected functions outer (Dict.keys byName) annotated body)
                        )
            )


lowerLetBody : Kind -> Functions -> Scope -> List String -> Dict String Signature -> Expr -> List Binding -> Result Error Typed
lowerLetBody expected functions outer names annotated body ordered =
    let
        attempt : Dict String Signature -> Result Error Typed
        attempt signatures =
            initializeBindings functions outer names signatures ordered
                |> Result.andThen
                    (\setup ->
                        lowerWithExpected expected functions setup.scope body
                            |> Result.map
                                (\value ->
                                    { value
                                        | code = List.concat (List.reverse (value.code :: setup.reversed))
                                        , localLimit = max setup.localLimit value.localLimit
                                        , lifted = setup.lifted ++ value.lifted
                                    }
                                )
                    )

        canRetry : Binding -> Bool
        canRetry binding =
            not (List.isEmpty binding.params) && not (Dict.member binding.name.text annotated)
    in
    case attempt annotated of
        Ok value ->
            Ok value

        Err original ->
            if List.any canRetry ordered then
                case Infer.letSignatures (localInference functions outer) expected annotated ordered body of
                    Just solved ->
                        if Dict.isEmpty solved then
                            Err original

                        else
                            attempt (Dict.union annotated solved) |> Result.mapError (always original)

                    Nothing ->
                        Err original

            else
                Err original


validateSignatures : String -> (String -> Bool) -> TypeContext -> (String -> Maybe Int) -> List ( Name, List TypeRef ) -> Result Error (Dict String Signature)
validateSignatures label isParameter variants arityOf signatures =
    let
        check ( name, names ) =
            case ( arityOf name.text, List.reverse names ) of
                ( Nothing, _ ) ->
                    Err (at name.span (label ++ " has no definition: " ++ name.text))

                ( Just arity, result :: reversedParams ) ->
                    Result.map2 (signatureForArity arity)
                        (traverse (resolveKind variants isParameter) (List.reverse reversedParams))
                        (resolveKind variants isParameter result)
                        |> Result.andThen
                            (\signature ->
                                checkArity name (List.length signature.params) arity
                                    |> Result.map (always ( name.text, signature ))
                            )

                ( _, [] ) ->
                    Err (at name.span "Missing signature result type")
    in
    unique label signatures
        |> Result.andThen (\_ -> traverse check signatures)
        |> Result.map Dict.fromList


{-| References to the enclosing function's type variables stay rigid.
New variables on a local function are checked rigidly by lowerLocalFunction
and instantiated independently by each caller.
-}
scopeSignature : Set String -> Signature -> Signature
scopeSignature enclosing signature =
    let
        variable name =
            if Set.member name enclosing || List.isEmpty signature.params then
                Rigid name

            else
                Parameter name
    in
    { params = List.map (Kind.mapParameters variable) signature.params
    , result = Kind.mapParameters variable signature.result
    }


rigidSignature : Signature -> Signature
rigidSignature signature =
    { params = List.map Kind.rigidify signature.params, result = Kind.rigidify signature.result }


{-| Arrows not consumed by declared parameters describe a returned function.
Expand aliases in the result only when there are parameters left to account for.
-}
signatureForArity : Int -> List Kind -> Kind -> Signature
signatureForArity arity params result =
    let
        missing =
            arity - List.length params
    in
    if missing < 0 then
        { params = List.take arity params, result = Function (List.drop arity params) result }

    else if missing == 0 then
        { params = params, result = result }

    else
        case result of
            Function more rest ->
                signatureForArity arity (params ++ more) rest

            _ ->
                { params = params, result = result }


checkUnshadowed : String -> Functions -> Scope -> Name -> Result Error ()
checkUnshadowed label functions scope name =
    if Set.member name.text scope.names || (Dict.get name.text functions |> Maybe.map (.implicit >> not) |> Maybe.withDefault False) then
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
    case binding.pattern of
        Just pattern ->
            initializeDestructuring functions pattern binding.value setup

        Nothing ->
            if List.isEmpty binding.params then
                initializeValue functions annotated binding setup

            else
                initializeFunction functions annotated binding setup


initializeDestructuring : Functions -> Parser.Pattern -> Expr -> LetSetup -> Result Error LetSetup
initializeDestructuring functions pattern expression setup =
    let
        scope =
            setup.scope

        index =
            scope.nextSlot

        finish value resolved =
            if Patterns.useful (constructorsFor scope.dataContext) value.kind [ resolved ] Ignore then
                Err (at (Parser.patternSpan pattern) "Destructuring pattern must match every value; use case for alternatives")

            else
                let
                    plan =
                        planPattern [ Wasm.LocalGet index ] resolved { checks = [], bindings = [] }
                in
                -- lowerLet already checked every name introduced by the pattern.
                installPatternBindings (\_ _ -> Ok ()) { scope | nextSlot = index + 1 } plan.bindings
                    |> Result.map
                        (\( withFields, stores ) ->
                            { scope = withFields
                            , reversed = (value.code ++ [ Wasm.LocalSet index ] ++ stores) :: setup.reversed
                            , localLimit = max withFields.nextSlot (max setup.localLimit value.localLimit)
                            , lifted = value.lifted ++ setup.lifted
                            }
                        )
    in
    lowerExpr functions scope expression
        |> Result.andThen
            (\value ->
                resolvePattern scope.dataContext value.kind pattern
                    |> Result.andThen (finish value)
            )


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
        references =
            Bindings.free binding.params binding.value
    in
    case annotated of
        Just _ ->
            lowerLocalFunction functions annotated binding references setup

        Nothing ->
            let
                inferred =
                    Infer.localSignature (localInference functions setup.scope) binding

                selfReference =
                    List.filter (\name -> name.text == binding.name.text) references |> List.head
            in
            case ( inferred, selfReference ) of
                ( Nothing, Just reference ) ->
                    Err (at reference.span ("Recursive local function needs a type annotation: " ++ reference.text))

                _ ->
                    lowerLocalFunction functions inferred binding references setup


localInference : Functions -> Scope -> Infer.Environment
localInference functions scope =
    { locals = Dict.map (\_ local -> local.kind) scope.locals
    , global =
        \name ->
            case Dict.get name.text scope.localFunctions of
                Just local ->
                    Just { params = local.params, result = local.kind }

                Nothing ->
                    resolveGlobal functions scope.dataContext name
                        |> Result.toMaybe
                        |> Maybe.map (\target -> { params = target.params, result = target.kind })
    , constructor = inferenceConstructor scope.dataContext
    }


inferenceConstructor : DataContext -> Name -> Maybe Signature
inferenceConstructor context name =
    if name.text == "()" then
        Just { params = [], result = Unit }

    else
        Dict.get name.text context.constructors
            |> Maybe.map
                (\constructor ->
                    { params = constructor.fields
                    , result = Custom constructor.owner (List.map Parameter constructor.params)
                    }
                )


lowerLocalFunction : Functions -> Maybe Signature -> Binding -> List Name -> LetSetup -> Result Error LetSetup
lowerLocalFunction functions annotated binding references setup =
    let
        outer =
            setup.scope

        captures =
            let
                used =
                    captureNames outer references
            in
            List.foldr
                (\slot captured ->
                    if Dict.member slot outer.locals && not (List.member slot used) then
                        slot :: captured

                    else
                        captured
                )
                used
                [ comparisonSlot, equalitySlot ]

        captureCount =
            List.length captures

        checked =
            Maybe.map rigidSignature annotated

        parameterKinds =
            Maybe.map .params checked |> Maybe.withDefault (List.repeat (List.length binding.params) Integer)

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

        withFunction : Int -> List Kind -> Kind -> Scope -> Scope
        withFunction index params kind scope =
            { scope | localFunctions = Dict.insert binding.name.text { index = index, params = params, kind = kind, captures = captures } scope.localFunctions }

        publicSignature : Typed -> Signature
        publicSignature body =
            case annotated of
                Just signature ->
                    { params = signature.params
                    , result =
                        if Set.isEmpty (Kind.parameters signature.result) then
                            body.kind

                        else
                            signature.result
                    }

                Nothing ->
                    { params = parameterKinds, result = body.kind }

        lowerBody : Int -> Dict String Local -> Result Error Typed
        lowerBody index locals =
            let
                scope =
                    { outer
                        | locals = locals
                        , names = Set.union outer.names (Set.fromList (Dict.keys locals))
                        , nextSlot = paramCount
                    }
            in
            -- Recursive calls share the rigid types used to check the body.
            case checked of
                Just signature ->
                    lowerBinding checked functions (withFunction index signature.params signature.result scope) binding

                Nothing ->
                    lowerBinding Nothing functions scope binding
    in
    case Dict.get binding.name.span.start outer.liftIndices of
        Nothing ->
            Err (at binding.name.span "Missing index for local function")

        Just index ->
            Result.map2 Dict.union explicitParams captureParams
                |> Result.andThen (lowerBody index)
                |> Result.map
                    (\body ->
                        let
                            signature =
                                publicSignature body
                        in
                        { setup
                            | scope = withFunction index signature.params signature.result outer
                            , lifted = indexedFunction index paramCount body :: (body.lifted ++ setup.lifted)
                        }
                    )


{-| A reference to an enclosing local function implicitly uses that function's
captures too. A deterministic order makes the caller and closure adapter agree on slots.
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


resolve : Functions -> Scope -> Name -> Int -> Result Error CallTarget
resolve functions scope name argumentCount =
    case Dict.get name.text scope.locals of
        Just local ->
            case ( argumentCount, local.kind ) of
                ( 0, _ ) ->
                    Ok { params = [], kind = local.kind, invocation = Direct [ Wasm.LocalGet local.index ], environment = [] }

                ( _, Function params result ) ->
                    Ok
                        { params = params
                        , kind = result
                        , environment = [ [ Wasm.LocalGet local.index ] ]
                        , invocation = Indirect
                        }

                _ ->
                    Err (arityError name 0 argumentCount)

        Nothing ->
            case Dict.get name.text scope.localFunctions of
                Just local ->
                    traverse (lookupCapture scope name) local.captures
                        |> Result.map
                            (\captures ->
                                { params = local.params
                                , kind = local.kind
                                , invocation = Direct [ Wasm.Call local.index ]
                                , environment = List.map (.index >> Wasm.LocalGet >> List.singleton) captures
                                }
                            )

                Nothing ->
                    resolveGlobal functions scope.dataContext name


namedCallback : Kind -> Functions -> Scope -> Name -> Maybe (Result Error Typed)
namedCallback expected functions scope name =
    if Dict.member name.text scope.locals then
        Nothing

    else
        case Dict.get name.text scope.localFunctions of
            Just local ->
                Just (localCallback expected scope name local)

            Nothing ->
                case Dict.get name.text functions of
                    Just function ->
                        if List.isEmpty function.signature.params then
                            Nothing

                        else
                            Just (functionValue expected scope name function.index function.signature.params function.signature.result [])

                    Nothing ->
                        resolveGlobal functions scope.dataContext name
                            |> Result.toMaybe
                            |> Maybe.andThen
                                (\target ->
                                    if List.isEmpty target.params then
                                        Nothing

                                    else
                                        Just (lowerPartial expected functions scope name [] target target.params)
                                )


localCallback : Kind -> Scope -> Name -> LocalFunction -> Result Error Typed
localCallback expected scope name local =
    traverse (lookupCapture scope name) local.captures
        |> Result.andThen (functionValue expected scope name local.index local.params local.kind)


-- When no argument or result supplies numeric evidence (e.g. List.sum []),
-- use the same default for the result type and its runtime witness.
defaultNumber : String -> Dict String Kind -> Dict String Kind
defaultNumber variable solved =
    if Kind.isNumberName variable && (Dict.get variable solved |> Maybe.withDefault Unresolved) == Unresolved then
        Dict.insert variable Integer solved

    else
        solved


functionValue : Kind -> Scope -> Name -> Int -> List Kind -> Kind -> List Local -> Result Error Typed
functionValue expected scope name index params result captures =
    let
        template =
            Function params result

        substitutions =
            Kind.constrain template expected Dict.empty
                |> Maybe.withDefault Dict.empty
                |> Dict.map (\_ -> defaultUnresolved)
                |> (\solved -> List.foldl defaultNumber solved (Set.toList (Kind.parameters template)))

        kind =
            if Kind.isResolved template then
                template

            else
                Kind.instantiate substitutions template

        witness =
            if needsComparison { params = params, result = result } then
                comparisonArguments { scope | nextSlot = scope.nextSlot + 1 } name.span (result :: params) substitutions

            else if needsEquality { params = params, result = result } then
                Dict.get equalityType substitutions
                    |> Maybe.withDefault Unresolved
                    |> equalityWitness { scope | nextSlot = scope.nextSlot + 1 } name.span

            else
                Ok { code = [], lifted = [], localLimit = 0 }

        captureCodes =
            List.map (.index >> Wasm.LocalGet >> List.singleton) captures

        loadCapture slot =
            Wasm.LocalGet 0 :: CustomRuntime.loadField slot

        arity =
            1 + List.length params

        generate : Witness -> Typed
        generate extra =
            let
                capturedWitness =
                    if List.isEmpty extra.code then
                        []

                    else
                        [ extra.code ]

                code =
                    List.concatMap loadCapture (List.range 0 (List.length captures - 1))
                        ++ List.map Wasm.LocalGet (List.range 1 (arity - 1))
                        ++ (if List.isEmpty capturedWitness then [] else loadCapture (List.length captures))
                        ++ [ Wasm.Call index ]

                closure =
                    generatedCallback scope (generatedKey index 3) kind arity (captureCodes ++ capturedWitness) { kind = result, code = code, localLimit = arity, lifted = [] }
            in
            { closure | lifted = closure.lifted ++ extra.lifted, localLimit = max closure.localLimit extra.localLimit }
        -- A lifted lambda has already checked its body. A variant such as
        -- Done can leave the other variant's payload open for sibling calls.
        openVariant =
            case kind of
                Function inputs (Custom _ _) ->
                    name.text == "$lambda" && List.all Kind.isResolved inputs

                _ ->
                    False
    in
    if Kind.isResolved kind || openVariant then
        Result.map generate witness

    else
        Err (at name.span ("A callback needs a concrete signature" ++ (if name.text == "$lambda" then "" else ": " ++ name.text)))


defaultUnresolved : Kind -> Kind
defaultUnresolved kind =
    case kind of
        Unresolved ->
            Integer

        Custom owner parameters ->
            Custom owner (List.map defaultUnresolved parameters)

        Record fields ->
            Record (Dict.map (\_ -> defaultUnresolved) fields)

        OpenRecord row fields ->
            OpenRecord row (Dict.map (\_ -> defaultUnresolved) fields)

        Function params result ->
            Function (List.map defaultUnresolved params) (defaultUnresolved result)

        _ ->
            kind


resolveGlobal : Functions -> DataContext -> Name -> Result Error CallTarget
resolveGlobal functions dataContext name =
    case Dict.get name.text functions of
        Just function ->
            Ok
                { params = function.signature.params
                , kind = function.signature.result
                , environment = []
                , invocation =
                    if needsComparison function.signature then
                        DirectOrdered function.index

                    else if needsEquality function.signature then
                        DirectEquality function.index

                    else
                        Direct [ Wasm.Call function.index ]
                }

        Nothing ->
            case Dict.get name.text dataContext.constructors of
                Just constructor ->
                    Ok
                        { params = constructor.fields
                        , kind = Custom constructor.owner (List.map Parameter constructor.params)
                        , environment = []
                        , invocation = Direct [ Wasm.Call constructor.index ]
                        }

                Nothing ->
                    case builtinFunction dataContext name.text of
                        Just target ->
                            Ok target

                        Nothing ->
                            if String.contains "." name.text then
                                Err (at name.span ("Unknown or unexposed name: " ++ name.text))

                            else
                                Err (at name.span ("Unknown name: " ++ name.text))


builtinFunction : DataContext -> String -> Maybe CallTarget
builtinFunction context name =
    let
        primitive : String -> Kind -> Kind -> Invocation -> Maybe CallTarget
        primitive qualifier argument kind invocation =
            if not (Set.member qualifier context.importedQualifiers) then
                Just { params = [ argument ], kind = kind, environment = [], invocation = invocation }

            else
                Nothing

        constant literal =
            if context.basics then
                Just { params = [], kind = Floating, environment = [], invocation = Direct [ Wasm.F64Const (Decimal.bits literal), Wasm.I64ReinterpretF64 ] }

            else
                Nothing

        listMap key arity =
            if context.listKernel then
                Maybe.map2
                    (\nil cons ->
                        let
                            inputs =
                                List.map Parameter (List.take arity [ "a", "b", "c", "d", "e" ])

                            output =
                                Parameter "result"
                        in
                        { params = Function inputs output :: List.map (\kind -> Custom "List" [ kind ]) inputs
                        , kind = Custom "List" [ output ]
                        , environment = []
                        , invocation = DirectHelper (runtimeHelperKey context key) (CustomRuntime.listMapN arity nil.index nil.tag cons.index)
                        }
                    )
                    (Dict.get "[]" context.constructors)
                    (Dict.get "::" context.constructors)

            else
                Nothing

        basicsOrdering key comparison =
            if context.basicsKernel then
                Just
                    { params = List.repeat 2 (Parameter "comparable")
                    , kind = Boolean
                    , environment = []
                    , invocation =
                        OrderedHelper (runtimeHelperKey context key)
                            { locals = 0
                            , body =
                                [ Wasm.LocalGet 0, Wasm.LocalGet 1, Wasm.LocalGet 2, Wasm.Call (runtimeHelperKey context 5)
                                , CustomRuntime.int 0, comparison, Wasm.I64ExtendI32U
                                ]
                            }
                    }

            else
                Nothing

        basicsUnary : Kind -> Kind -> List Instruction -> Maybe CallTarget
        basicsUnary param kind instructions =
            if context.basics then
                Just { params = [ param ], kind = kind, environment = [], invocation = Direct instructions }

            else
                Nothing

        stringKernel : List Kind -> Kind -> Invocation -> Maybe CallTarget
        stringKernel params kind invocation =
            if context.stringKernel then
                Just { params = params, kind = kind, environment = [], invocation = invocation }

            else
                Nothing

        charKernel : Int -> Kind -> Kind -> { locals : Int, body : List Instruction } -> Maybe CallTarget
        charKernel key param kind helper =
            if context.charKernel then
                Just { params = [ param ], kind = kind, environment = [], invocation = DirectHelper (runtimeHelperKey context key) helper }

            else
                Nothing

        jsArray : List Kind -> Kind -> Invocation -> Maybe CallTarget
        jsArray params kind invocation =
            if context.jsArrayKernel then
                Just { params = params, kind = kind, environment = [], invocation = invocation }

            else
                Nothing

        stringList =
            Custom "List" [ Text ]

        slice =
            runtimeHelperKey context 8

        whitespace =
            runtimeHelperKey context 35

        stringSliceHelper : Int -> { locals : Int, body : List Instruction } -> List IndexedFunction -> Invocation
        stringSliceHelper key helper dependencies =
            LinkedHelper (runtimeHelperKey context key) helper
                (runtimeFunction slice 3 Text (CustomRuntime.vectorSlice context.allocatorIndex) :: dependencies)

        stringWhitespaceHelper : Int -> { locals : Int, body : List Instruction } -> Invocation
        stringWhitespaceHelper key helper =
            stringSliceHelper key helper [ runtimeFunction whitespace 1 Boolean CustomRuntime.stringWhitespace ]

        readCharAt =
            runtimeHelperKey context 45

        charReader =
            runtimeFunction readCharAt 3 Character CustomRuntime.utf16CharAt

        walk key operation params result =
            stringKernel params result
                (LinkedHelper (runtimeHelperKey context key) (CustomRuntime.stringWalk context.allocatorIndex readCharAt operation) [ charReader ])

        foldChars key operation =
            let
                accumulator =
                    Parameter "b"
            in
            walk key operation [ Function [ Character, accumulator ] accumulator, accumulator, Text ] accumulator

        predicate =
            [ Function [ Character ] Boolean, Text ]

        stringChunks : (Int -> Int -> Invocation) -> Maybe CallTarget
        stringChunks helper =
            Maybe.map2 (\nil cons -> helper nil.index cons.index) (Dict.get "[]" context.constructors) (Dict.get "::" context.constructors)
                |> Maybe.andThen (stringKernel [ Text ] stringList)

        element =
            Parameter "a"

        array =
            Custom "Elm.JsArray.JsArray" [ element ]

        foldArray : Int -> Bool -> Maybe CallTarget
        foldArray key reverse =
            let
                accumulator =
                    Parameter "b"
            in
            jsArray [ Function [ element, accumulator ] accumulator, accumulator, array ] accumulator
                (DirectHelper (runtimeHelperKey context key) (CustomRuntime.arrayFold reverse))

        mapArray : Int -> Bool -> Maybe CallTarget
        mapArray key indexed =
            let
                output =
                    Parameter "b"

                offset =
                    if indexed then
                        [ Integer ]

                    else
                        []
            in
            jsArray (Function (offset ++ [ element ]) output :: offset ++ [ array ]) (Custom "Elm.JsArray.JsArray" [ output ])
                (DirectHelper (runtimeHelperKey context key) (CustomRuntime.arrayMap context.allocatorIndex indexed))

        createArray : Int -> Invocation
        createArray length =
            let
                store =
                    if length == 0 then
                        []

                    else
                        [ Wasm.LocalGet length, Wasm.I32WrapI64, Wasm.LocalGet 0, CustomRuntime.storeField 0 ]
            in
            DirectHelper (runtimeHelperKey context (11 + length))
                { locals = 1
                , body =
                    [ CustomRuntime.int (8 * (length + 1)), Wasm.Call context.allocatorIndex
                    , Wasm.LocalTee length, Wasm.I32WrapI64, CustomRuntime.int length, CustomRuntime.storeTag
                    ]
                        ++ store
                        ++ [ Wasm.LocalGet length ]
                }

        trig arity invocation =
            if context.basics then
                Just { params = List.repeat arity Floating, kind = Floating, environment = [], invocation = invocation }

            else
                Nothing

        circular mode =
            let
                key =
                    runtimeHelperKey context 103
            in
            trig 1 (LinkedHelper (runtimeHelperKey context (104 + mode))
                { locals = 0, body = [ Wasm.LocalGet 0, CustomRuntime.int mode, Wasm.Call key ] }
                [ runtimeFunction key 2 Floating (Trig.circular context.allocatorIndex) ])

        angleKey =
            runtimeHelperKey context 107

        inverse index =
            trig 1 (LinkedHelper (runtimeHelperKey context index) (Trig.inverse localName angleKey)
                [ runtimeFunction angleKey 2 Floating Trig.angle ])

        localName =
            case context.basicsQualifier of
                Just qualifier ->
                    basicsFunctions
                        |> List.filter (\candidate -> qualifier ++ "." ++ candidate == name)
                        |> List.head
                        |> Maybe.withDefault name

                Nothing ->
                    name
    in
    case localName of
        "()" ->
            Just { params = [], kind = Unit, invocation = Direct [ CustomRuntime.int 0 ], environment = [] }

        "compare" ->
            coreCompare context

        "not" ->
            basicsUnary Boolean Boolean [ Wasm.I64Eqz, Wasm.I64ExtendI32U ]

        "toFloat" ->
            basicsUnary Integer Floating [ Wasm.F64ConvertI64S, Wasm.I64ReinterpretF64 ]

        "xor" ->
            if context.basics then
                Just { params = [ Boolean, Boolean ], kind = Boolean, invocation = Direct [ Wasm.I64Xor ], environment = [] }

            else
                Nothing

        "pi" ->
            constant "3.141592653589793"

        "e" ->
            constant "2.718281828459045"

        "sin" ->
            circular 0

        "cos" ->
            circular 1

        "tan" ->
            circular 2

        "atan2" ->
            trig 2 (DirectHelper angleKey Trig.angle)

        "asin" ->
            inverse 108

        "acos" ->
            inverse 109

        "atan" ->
            inverse 110

        "sqrt" ->
            basicsUnary Floating Floating [ Wasm.F64ReinterpretI64, Wasm.F64Sqrt, Wasm.I64ReinterpretF64 ]

        "isInfinite" ->
            basicsUnary Floating Boolean [ Wasm.F64ReinterpretI64, Wasm.F64Abs, Wasm.F64Const { high = 0x7FF00000, low = 0 }, Wasm.F64Eq, Wasm.I64ExtendI32U ]

        "isNaN" ->
            -- After clearing the sign, only NaNs have bits above +infinity.
            basicsUnary Floating Boolean [ Wasm.F64ReinterpretI64, Wasm.F64Abs, Wasm.I64ReinterpretF64, Wasm.F64Const { high = 0x7FF00000, low = 0 }, Wasm.I64ReinterpretF64, Wasm.I64GtU, Wasm.I64ExtendI32U ]

        "round" ->
            if context.basics then
                -- Compare the fraction instead of adding 0.5, which can
                -- round the predecessor of 0.5 up to 1 before flooring.
                Just
                    { params = [ Floating ], kind = Integer, environment = []
                    , invocation =
                        DirectHelper (runtimeHelperKey context 80)
                            { locals = 0
                            , body =
                                [ Wasm.LocalGet 0, Wasm.F64ReinterpretI64, Wasm.F64Floor, Wasm.I64TruncF64S
                                , Wasm.LocalGet 0, Wasm.F64ReinterpretI64, Wasm.LocalGet 0, Wasm.F64ReinterpretI64, Wasm.F64Floor, Wasm.F64Sub
                                , Wasm.F64Const { high = 0x3FE00000, low = 0 }, Wasm.F64Ge, Wasm.I64ExtendI32U, Wasm.I64Add
                                ]
                            }
                    }

            else
                Nothing

        "truncate" ->
            if context.basics then
                -- Stock Elm narrows to signed i32. Remove whole multiples
                -- of 2^32 before conversion; non-finite remainders become NaN.
                let
                    modulus =
                        Wasm.F64Const { high = 0x41F00000, low = 0 }
                in
                Just
                    { params = [ Floating ], kind = Integer, environment = []
                    , invocation =
                        DirectHelper (runtimeHelperKey context 81)
                            { locals = 0
                            , body =
                                [ Wasm.LocalGet 0, Wasm.F64ReinterpretI64, Wasm.LocalGet 0, Wasm.F64ReinterpretI64
                                , modulus, Wasm.F64Div, Wasm.F64Trunc, modulus, Wasm.F64Mul, Wasm.F64Sub
                                , Wasm.I64TruncSatF64S, Wasm.I64Extend32S
                                ]
                            }
                    }

            else
                Nothing

        "floor" ->
            basicsUnary Floating Integer [ Wasm.F64ReinterpretI64, Wasm.F64Floor, Wasm.I64TruncF64S ]

        "ceiling" ->
            basicsUnary Floating Integer [ Wasm.F64ReinterpretI64, Wasm.F64Ceil, Wasm.I64TruncF64S ]

        "remainderBy" ->
            if context.basics then
                Just
                    { params = [ Integer, Integer ]
                    , kind = Integer
                    , environment = []
                    , invocation = DirectHelper (runtimeHelperKey context 16) { locals = 0, body = [ Wasm.LocalGet 1, Wasm.LocalGet 0, Wasm.I64RemS ] }
                    }

            else
                Nothing

        "modBy" ->
            if context.basics then
                Just
                    { params = [ Integer, Integer ]
                    , kind = Integer
                    , environment = []
                    , invocation =
                        DirectHelper (runtimeHelperKey context 3)
                            { locals = 1
                            , body =
                                [ Wasm.LocalGet 1, Wasm.LocalGet 0, Wasm.I64RemS, Wasm.LocalTee 2, Wasm.I64Eqz
                                , Wasm.If (Type.ResultBlock Type.I64)
                                    [ CustomRuntime.int 0 ]
                                    -- A nonzero remainder takes the sign of the modulus.
                                    [ Wasm.LocalGet 2, Wasm.LocalGet 0, Wasm.I64Xor, CustomRuntime.int 0, Wasm.I64LtS
                                    , Wasm.If (Type.ResultBlock Type.I64)
                                        [ Wasm.LocalGet 2, Wasm.LocalGet 0, Wasm.I64Add ]
                                        [ Wasm.LocalGet 2 ]
                                    ]
                                ]
                            }
                    }

            else
                Nothing

        "lt" ->
            basicsOrdering 82 Wasm.I64LtS

        "gt" ->
            basicsOrdering 26 Wasm.I64GtS

        "Elm.Kernel.Basics.log" ->
            if context.basicsKernel then
                Just { params = [ Floating ], kind = Floating, environment = [], invocation = DirectHelper (runtimeHelperKey context 14) CustomRuntime.naturalLog }

            else
                Nothing

        "fdiv" ->
            if context.basicsKernel then
                let
                    -- Both operands arrive in the uniform i64 lane.
                    body =
                        [ Wasm.LocalGet 0, Wasm.F64ReinterpretI64, Wasm.LocalGet 1, Wasm.F64ReinterpretI64, Wasm.F64Div, Wasm.I64ReinterpretF64 ]
                in
                Just { params = [ Floating, Floating ], kind = Floating, environment = [], invocation = DirectHelper (runtimeHelperKey context 15) { locals = 0, body = body } }

            else
                Nothing

        "Elm.Kernel.JsArray.empty" ->
            jsArray [] array (createArray 0)

        "Elm.Kernel.JsArray.singleton" ->
            jsArray [ element ] array (createArray 1)

        "Elm.Kernel.JsArray.length" ->
            jsArray [ array ] Integer (Direct CustomRuntime.loadTag)

        "Elm.Kernel.JsArray.initialize" ->
            jsArray [ Integer, Integer, Function [ Integer ] element ] array
                (DirectHelper (runtimeHelperKey context 17) (CustomRuntime.initializeArray context.allocatorIndex))

        "Elm.Kernel.JsArray.initializeFromList" ->
            Maybe.map2 (\nil pair -> CustomRuntime.initializeArrayFromList context.allocatorIndex nil.tag pair.index)
                (Dict.get "[]" context.constructors)
                (Dict.get "(,)" context.constructors)
                |> Maybe.andThen
                    (\body ->
                        let
                            list =
                                Custom "List" [ element ]
                        in
                        jsArray [ Integer, list ] (Custom "(,)" [ array, list ]) (DirectHelper (runtimeHelperKey context 18) body)
                    )

        "Elm.Kernel.JsArray.unsafeGet" ->
            jsArray [ Integer, array ] element
                (DirectHelper (runtimeHelperKey context 13)
                    { locals = 0
                    , body =
                        [ Wasm.LocalGet 0, Wasm.LocalGet 1 ]
                            ++ CustomRuntime.loadTag
                            ++ [ Wasm.I64GeU, Wasm.If Type.EmptyBlock [ Wasm.Unreachable ] []
                               , Wasm.LocalGet 1, Wasm.LocalGet 0, CustomRuntime.int 8, Wasm.I64Mul, Wasm.I64Add
                               ]
                            ++ CustomRuntime.loadField 0
                    }
                )

        "Elm.Kernel.JsArray.unsafeSet" ->
            jsArray [ Integer, element, array ] array
                (DirectHelper (runtimeHelperKey context 19) (CustomRuntime.arrayUpdate context.allocatorIndex False))

        "Elm.Kernel.JsArray.push" ->
            jsArray [ element, array ] array
                (DirectHelper (runtimeHelperKey context 20) (CustomRuntime.arrayUpdate context.allocatorIndex True))

        "Elm.Kernel.JsArray.foldl" ->
            foldArray 21 False

        "Elm.Kernel.JsArray.foldr" ->
            foldArray 22 True

        "Elm.Kernel.JsArray.map" ->
            mapArray 23 False

        "Elm.Kernel.JsArray.indexedMap" ->
            mapArray 24 True

        "Elm.Kernel.JsArray.slice" ->
            jsArray [ Integer, Integer, array ] array
                (DirectHelper (runtimeHelperKey context 8) (CustomRuntime.vectorSlice context.allocatorIndex))

        "Elm.Kernel.JsArray.appendN" ->
            jsArray [ Integer, array, array ] array
                (DirectHelper (runtimeHelperKey context 25) (CustomRuntime.arrayAppend context.allocatorIndex))

        "Elm.Kernel.List.sortBy" ->
            if context.listKernel then
                Maybe.map2
                    (\nil cons ->
                        let
                            list =
                                Custom "List" [ element ]
                        in
                        { params = [ Function [ element ] (Parameter "comparable"), list ]
                        , kind = list
                        , environment = []
                        , invocation =
                            OrderedHelper (runtimeHelperKey context 34)
                                (CustomRuntime.listSort context.allocatorIndex nil.tag cons.index (CustomRuntime.SortBy (runtimeHelperKey context 5)))
                        }
                    )
                    (Dict.get "[]" context.constructors)
                    (Dict.get "::" context.constructors)

            else
                Nothing

        "Elm.Kernel.List.sortWith" ->
            if context.listKernel then
                Maybe.map3
                    (\nil cons gt ->
                        let
                            list =
                                Custom "List" [ element ]
                        in
                        { params = [ Function [ element, element ] (Custom "Order" []), list ]
                        , kind = list
                        , environment = []
                        , invocation =
                            DirectHelper (runtimeHelperKey context 84)
                                (CustomRuntime.listSort context.allocatorIndex nil.tag cons.index (CustomRuntime.SortWith gt.tag))
                        }
                    )
                    (Dict.get "[]" context.constructors)
                    (Dict.get "::" context.constructors)
                    (Dict.get "GT" context.constructors)

            else
                Nothing

        "Elm.Kernel.List.map2" ->
            listMap 43 2

        "Elm.Kernel.List.map3" ->
            listMap 85 3

        "Elm.Kernel.List.map4" ->
            listMap 86 4

        "Elm.Kernel.List.map5" ->
            listMap 87 5

        "Elm.Kernel.String.slice" ->
            stringKernel [ Integer, Integer, Text ] Text (DirectHelper (runtimeHelperKey context 8) (CustomRuntime.vectorSlice context.allocatorIndex))

        "Elm.Kernel.String.startsWith" ->
            stringKernel [ Text, Text ] Boolean (DirectHelper (runtimeHelperKey context 9) (CustomRuntime.stringStartsWith False))

        "Elm.Kernel.String.endsWith" ->
            stringKernel [ Text, Text ] Boolean (DirectHelper (runtimeHelperKey context 88) (CustomRuntime.stringStartsWith True))

        "Elm.Kernel.String.cons" ->
            stringKernel [ Character, Text ] Text (DirectHelper (runtimeHelperKey context 10) (CustomRuntime.stringCons context.allocatorIndex))

        "Elm.Kernel.String.fromList" ->
            Dict.get "[]" context.constructors
                |> Maybe.andThen
                    (\nil ->
                        stringKernel [ Custom "List" [ Character ] ] Text
                            (DirectHelper (runtimeHelperKey context 44) (CustomRuntime.stringFromList context.allocatorIndex nil.tag))
                    )

        "Elm.Kernel.String.toFloat" ->
            Maybe.map2 (\nothing just -> FloatText.parse context.allocatorIndex nothing.index just.index)
                (Dict.get "Nothing" context.constructors)
                (Dict.get "Just" context.constructors)
                |> Maybe.andThen
                    (\helper -> stringKernel [ Text ] (Custom "Maybe" [ Floating ]) (DirectHelper (runtimeHelperKey context 101) helper))

        "Elm.Kernel.String.toInt" ->
            Maybe.map2 (\nothing just -> CustomRuntime.stringToInt nothing.index just.index)
                (Dict.get "Nothing" context.constructors)
                (Dict.get "Just" context.constructors)
                |> Maybe.andThen
                    (\helper -> stringKernel [ Text ] (Custom "Maybe" [ Integer ]) (DirectHelper (runtimeHelperKey context 83) helper))

        "Elm.Kernel.String.uncons" ->
            Maybe.map3 (\nothing just pair -> CustomRuntime.stringUncons readCharAt slice nothing.index just.index pair.index)
                (Dict.get "Nothing" context.constructors)
                (Dict.get "Just" context.constructors)
                (Dict.get "(,)" context.constructors)
                |> Maybe.andThen
                    (\helper -> stringKernel [ Text ] (Custom "Maybe" [ Custom "(,)" [ Character, Text ] ]) (stringSliceHelper 46 helper [ charReader ]))

        "Elm.Kernel.String.foldl" ->
            foldChars 47 CustomRuntime.FoldLeft

        "Elm.Kernel.String.foldr" ->
            foldChars 89 CustomRuntime.FoldRight

        "Elm.Kernel.String.toUpper" ->
            let
                convert =
                    runtimeHelperKey context 97
            in
            stringKernel [ Text ] Text
                (LinkedHelper (runtimeHelperKey context 100)
                    (CustomRuntime.stringWalk context.allocatorIndex readCharAt (CustomRuntime.Uppercase convert))
                    [ charReader, runtimeFunction convert 1 Character CustomRuntime.charToUpper ]
                )

        "Elm.Kernel.String.toLower" ->
            let
                convert =
                    runtimeHelperKey context 33

                classify =
                    runtimeHelperKey context 98
            in
            stringKernel [ Text ] Text
                (LinkedHelper (runtimeHelperKey context 99)
                    (CustomRuntime.stringWalk context.allocatorIndex readCharAt (CustomRuntime.Lowercase convert classify))
                    [ charReader, runtimeFunction convert 1 Character CustomRuntime.charToLower, runtimeFunction classify 1 Integer CustomRuntime.caseClass ]
                )

        "Elm.Kernel.String.reverse" ->
            walk 90 CustomRuntime.Reverse [ Text ] Text

        "Elm.Kernel.String.map" ->
            walk 91 CustomRuntime.MapChars [ Function [ Character ] Character, Text ] Text

        "Elm.Kernel.String.filter" ->
            walk 92 CustomRuntime.FilterChars predicate Text

        "Elm.Kernel.String.any" ->
            walk 93 CustomRuntime.AnyChar predicate Boolean

        "Elm.Kernel.String.all" ->
            walk 94 CustomRuntime.AllChars predicate Boolean

        "Elm.Kernel.String.length" ->
            stringKernel [ Text ] Integer (Direct CustomRuntime.loadTag)

        "Elm.Kernel.String.trimLeft" ->
            stringKernel [ Text ] Text
                (stringWhitespaceHelper 36 (CustomRuntime.stringTrim True False slice whitespace))

        "Elm.Kernel.String.trimRight" ->
            stringKernel [ Text ] Text (stringWhitespaceHelper 95 (CustomRuntime.stringTrim False True slice whitespace))

        "Elm.Kernel.String.trim" ->
            stringKernel [ Text ] Text (stringWhitespaceHelper 96 (CustomRuntime.stringTrim True True slice whitespace))

        "Elm.Kernel.String.lines" ->
            stringChunks (\nil cons -> stringSliceHelper 37 (CustomRuntime.stringLines slice nil cons) [])

        "Elm.Kernel.String.words" ->
            stringChunks (\nil cons -> stringWhitespaceHelper 38 (CustomRuntime.stringWords slice whitespace nil cons))

        "Elm.Kernel.String.contains" ->
            stringKernel [ Text, Text ] Boolean (DirectHelper (runtimeHelperKey context 39) CustomRuntime.stringContains)

        "Elm.Kernel.String.split" ->
            Maybe.map2 (stringSplitHelper context) (Dict.get "[]" context.constructors) (Dict.get "::" context.constructors)
                |> Maybe.andThen (stringKernel [ Text, Text ] stringList)

        "Elm.Kernel.String.join" ->
            Dict.get "[]" context.constructors
                |> Maybe.andThen
                    (\nil -> stringKernel [ Text, stringList ] Text (DirectHelper (runtimeHelperKey context 29) (CustomRuntime.stringJoin context.allocatorIndex nil.tag)))

        -- The String projection represents the kernel's intermediate JS arrays as lists.
        "Elm.Kernel.List.fromArray" ->
            stringKernel [ stringList ] stringList (Direct [])

        "Elm.Kernel.List.toArray" ->
            stringKernel [ stringList ] stringList (Direct [])

        "String.length" ->
            primitive "String" Text Integer (Direct CustomRuntime.loadTag)

        "Elm.Kernel.String.fromFloat" ->
            stringKernel [ Floating ] Text (DirectHelper (runtimeHelperKey context 102) (FloatText.format context.allocatorIndex))

        "Elm.Kernel.String.fromNumber" ->
            stringKernel [ Integer ] Text (DirectHelper (runtimeHelperKey context 2) (CustomRuntime.formatInt context.allocatorIndex))

        "Elm.Kernel.String.indexes" ->
            Maybe.map2 (\nil cons -> CustomRuntime.stringIndexes nil.index cons.index)
                (Dict.get "[]" context.constructors)
                (Dict.get "::" context.constructors)
                |> Maybe.andThen
                    (\helper -> stringKernel [ Text, Text ] (Custom "List" [ Integer ]) (DirectHelper (runtimeHelperKey context 27) helper))

        "String.toList" ->
            Maybe.map2 (\nil cons -> CustomRuntime.stringChars nil.index cons.index)
                (Dict.get "[]" context.constructors)
                (Dict.get "::" context.constructors)
                |> Maybe.andThen (DirectHelper (runtimeHelperKey context 4) >> primitive "String" Text (Custom "List" [ Character ]))

        "Elm.Kernel.Char.toCode" ->
            charKernel 31 Character Integer CustomRuntime.charToCode

        "Elm.Kernel.Char.fromCode" ->
            charKernel 32 Integer Character CustomRuntime.charFromCode

        "Elm.Kernel.Char.toUpper" ->
            charKernel 97 Character Character CustomRuntime.charToUpper

        -- Standalone libraries have no ambient locale: use Unicode default casing.
        "Elm.Kernel.Char.toLocaleUpper" ->
            charKernel 97 Character Character CustomRuntime.charToUpper

        "Elm.Kernel.Char.toLocaleLower" ->
            charKernel 33 Character Character CustomRuntime.charToLower

        "Elm.Kernel.Char.toLower" ->
            charKernel 33 Character Character CustomRuntime.charToLower

        "Char.toCode" ->
            primitive "Char" Character Integer (Direct [])

        _ ->
            if context.byteKernel && String.startsWith "Elm.Kernel.Bytes." name then
                ByteRuntime.kernel context.allocatorIndex (String.dropLeft 17 name)
                    |> Maybe.map
                        (\helper ->
                            { params = helper.params, kind = helper.result, environment = []
                            , invocation = DirectHelper (runtimeHelperKey context helper.key) { locals = helper.locals, body = helper.body }
                            }
                        )

            else
                Nothing


stringSplitHelper : DataContext -> Constructor -> Constructor -> Invocation
stringSplitHelper context nil cons =
    let
        slice =
            runtimeHelperKey context 8

        indexes =
            runtimeHelperKey context 27
    in
    LinkedHelper (runtimeHelperKey context 28) (CustomRuntime.stringSplit slice indexes nil.index nil.tag cons.index)
        [ runtimeFunction slice 3 Text (CustomRuntime.vectorSlice context.allocatorIndex)
        , runtimeFunction indexes 2 (Custom "List" [ Integer ]) (CustomRuntime.stringIndexes nil.index cons.index)
        ]


runtimeFunction : Int -> Int -> Kind -> { locals : Int, body : List Instruction } -> IndexedFunction
runtimeFunction key arity kind helper =
    indexedFunction key arity { kind = kind, code = helper.body, localLimit = arity + helper.locals, lifted = [] }


coreCompare : DataContext -> Maybe CallTarget
coreCompare context =
    if context.basics then
        Maybe.map3
            (\lt eq gt ->
                { params = List.repeat 2 (Parameter "comparable")
                , kind = Custom "Order" []
                , environment = []
                , invocation =
                    OrderedHelper (runtimeHelperKey context 6)
                        { locals = 1
                        , body =
                            [ Wasm.LocalGet 0, Wasm.LocalGet 1, Wasm.LocalGet 2
                            , Wasm.Call (runtimeHelperKey context 5), Wasm.LocalTee 3, CustomRuntime.int 0, Wasm.I64LtS
                            , Wasm.If (Type.ResultBlock Type.I64)
                                [ Wasm.Call lt.index ]
                                [ Wasm.LocalGet 3, Wasm.I64Eqz
                                , Wasm.If (Type.ResultBlock Type.I64) [ Wasm.Call eq.index ] [ Wasm.Call gt.index ]
                                ]
                            ]
                        }
                }
            )
            (Dict.get "LT" context.constructors)
            (Dict.get "EQ" context.constructors)
            (Dict.get "GT" context.constructors)

    else
        Nothing


equalityWitness : Scope -> Span -> Kind -> Result Error Witness
equalityWitness scope span kind =
    if kind == Rigid equalityType then
        Dict.get equalitySlot scope.locals
            |> Maybe.map (\slot -> { code = [ Wasm.LocalGet slot.index ], lifted = [], localLimit = 0 })
            |> Result.fromMaybe (at span "Missing equality witness")

    else
        let
            site =
                span.start * scope.dataContext.allocatorIndex + scope.functionIndex

            ( locals, captures, load ) =
                case Dict.get comparisonSlot scope.locals of
                    Just witness ->
                        ( Dict.singleton comparisonSlot { kind = Integer, index = 3 }
                        , [ [ Wasm.LocalGet witness.index ] ]
                        , [ Wasm.LocalGet 0 ] ++ CustomRuntime.loadField 0 ++ [ Wasm.LocalSet 3 ]
                        )

                    Nothing ->
                        ( Dict.empty, [], [] )

            finish : ( List Instruction, EqualityGraph ) -> Witness
            finish ( body, graph ) =
                let
                    closure =
                        generatedCallback scope (generatedKey site 5) (Function [ kind, kind ] Boolean) 3 captures
                            { kind = Boolean
                            , code = load ++ body ++ [ Wasm.I64ExtendI32U ]
                            , localLimit = 3 + List.length captures
                            , lifted = []
                            }
                in
                { code = closure.code, lifted = closure.lifted ++ graph.lifted, localLimit = closure.localLimit }
        in
        equalityPlan { scope | locals = locals } span site 0 [ Wasm.LocalGet 1 ] [ Wasm.LocalGet 2 ] kind { entries = [], lifted = [] }
            |> Result.map finish


{-| Keep a parsed module but discard its PEG scratch. The result is a closed,
acyclic Elm value; a layout-directed copy writes final pointer addresses before
moving the compact block back to the checkpoint.
-}
compactParseResult : DataContext -> Span -> Int -> Typed -> Result Error Typed
compactParseResult context span site body =
    let
        mark =
            body.localLimit

        end =
            mark + 1

        saved =
            mark + 2

        finish : ( Maybe Int, EqualityGraph ) -> Typed
        finish ( copier, graph ) =
            let
                copy =
                    case copier of
                        Nothing ->
                            []

                        Just key ->
                            [ Wasm.LocalGet mark, Wasm.LocalGet end, Wasm.LocalGet mark, Wasm.I64Sub, Wasm.Call key ]

                cursor =
                    [ Wasm.GlobalGet 0, Wasm.I64ExtendI32U ]

                bytes =
                    cursor ++ [ Wasm.LocalGet end, Wasm.I64Sub ]
            in
            { body
                | code =
                    cursor ++ [ Wasm.LocalSet mark ] ++ body.code
                        ++ cursor ++ [ Wasm.LocalSet end ]
                        ++ copy ++ [ Wasm.LocalSet saved ]
                        ++ [ Wasm.LocalGet mark, Wasm.I32WrapI64, Wasm.LocalGet end, Wasm.I32WrapI64 ]
                        ++ bytes ++ [ Wasm.I32WrapI64, Wasm.MemoryCopy 0 0, Wasm.LocalGet mark ]
                        ++ bytes ++ [ Wasm.I64Add, Wasm.I32WrapI64, Wasm.GlobalSet 0 ]
                        ++ [ Wasm.GlobalGet CustomRuntime.compactCacheFloor, Wasm.I32Eqz
                           , Wasm.If Type.EmptyBlock [ Wasm.LocalGet mark, Wasm.I32WrapI64, Wasm.GlobalSet CustomRuntime.compactCacheFloor ] []
                           ]
                        ++ CustomRuntime.clearAppendCache ++ [ Wasm.LocalGet saved ]
                , localLimit = saved + 1
                , lifted = body.lifted ++ graph.lifted
            }
    in
    copyLayout context span site 0 body.kind { entries = [], lifted = [] }
        |> Result.map finish


copyLayout : DataContext -> Span -> Int -> Int -> Kind -> EqualityGraph -> Result Error ( Maybe Int, EqualityGraph )
copyLayout context span site depth kind graph =
    let
        clone : List Instruction -> List Instruction -> List Instruction
        clone words children =
            words
                ++ [ CustomRuntime.int 8, Wasm.I64Mul, Wasm.LocalTee 4, Wasm.Call context.allocatorIndex
                   , Wasm.LocalTee 3, Wasm.I32WrapI64, Wasm.LocalGet 0, Wasm.I32WrapI64
                   , Wasm.LocalGet 4, Wasm.I32WrapI64, Wasm.MemoryCopy 0 0
                   ]
                ++ children
                ++ [ Wasm.LocalGet 3, Wasm.LocalGet 2, Wasm.I64Sub ]

        fields : List Kind -> EqualityGraph -> Result Error ( List Instruction, EqualityGraph )
        fields kinds start =
            let
                child : ( Int, Kind ) -> ( List (List Instruction), EqualityGraph ) -> Result Error ( List (List Instruction), EqualityGraph )
                child ( index, field ) ( reversed, current ) =
                    copyLayout context span site (depth + 1) field current
                        |> Result.map
                            (\( definition, next ) ->
                                case definition of
                                    Nothing ->
                                        ( reversed, next )

                                    Just key ->
                                        ( ([ Wasm.LocalGet 3, Wasm.I32WrapI64, Wasm.LocalGet 0 ]
                                            ++ CustomRuntime.loadField index
                                            ++ [ Wasm.LocalGet 1, Wasm.LocalGet 2, Wasm.Call key, CustomRuntime.storeField index ]
                                           )
                                            :: reversed
                                        , next
                                        )
                            )
            in
            List.indexedMap Tuple.pair kinds
                |> List.foldl (\item -> Result.andThen (child item)) (Ok ( [], start ))
                |> Result.map (Tuple.mapFirst (List.reverse >> List.concat))

        object : (EqualityGraph -> Result Error ( List Instruction, EqualityGraph )) -> Result Error ( Maybe Int, EqualityGraph )
        object build =
            case List.filter (\( previous, _ ) -> previous == kind) graph.entries |> List.head of
                Just ( _, key ) ->
                    Ok ( Just key, graph )

                Nothing ->
                    let
                        index =
                            List.length graph.entries

                        key =
                            generatedKey (site * 4096 + index) 6
                    in
                    if index >= 4096 || depth >= 128 then
                        Err (at span "Parser compaction needs a finite type layout")

                    else
                        build { graph | entries = ( kind, key ) :: graph.entries }
                            |> Result.map
                                (\( code, next ) ->
                                    let
                                        helper =
                                            indexedFunction key 3
                                                { kind = kind
                                                , code =
                                                    [ Wasm.LocalGet 0, Wasm.LocalGet 1, Wasm.I64LtU, Wasm.If Type.EmptyBlock [ Wasm.LocalGet 0, Wasm.Return ] [] ]
                                                        ++ code
                                                , localLimit = 5
                                                , lifted = []
                                                }
                                    in
                                    ( Just key, { next | lifted = helper :: next.lifted } )
                                )

        custom : List Kind -> EqualityGraph -> Result Error ( List Instruction, EqualityGraph )
        custom args start =
            let
                branch : ( String, Constructor ) -> ( List ( Int, List Instruction ), EqualityGraph ) -> Result Error ( List ( Int, List Instruction ), EqualityGraph )
                branch ( _, constructor ) ( reversed, current ) =
                    let
                        kinds =
                            patternFields constructor args
                    in
                    fields kinds current
                        |> Result.map (\( body, next ) -> ( ( constructor.tag, clone [ CustomRuntime.int (1 + List.length kinds) ] body ) :: reversed, next ))

                dispatch : ( Int, List Instruction ) -> List Instruction -> List Instruction
                dispatch ( label, thenCopy ) rest =
                    [ Wasm.LocalGet 0 ] ++ CustomRuntime.loadTag ++ [ CustomRuntime.int label, Wasm.I64Eq, Wasm.If (Type.ResultBlock Type.I64) thenCopy rest ]
            in
            List.foldl (\item -> Result.andThen (branch item)) (Ok ( [], start )) (namedConstructors context kind)
                |> Result.map (Tuple.mapFirst (List.foldl dispatch [ Wasm.Unreachable ]))
    in
    case kind of
        Integer ->
            Ok ( Nothing, graph )

        Boolean ->
            Ok ( Nothing, graph )

        Unit ->
            Ok ( Nothing, graph )

        Character ->
            Ok ( Nothing, graph )

        Floating ->
            Ok ( Nothing, graph )

        Text ->
            object (\current -> Ok ( clone ([ Wasm.LocalGet 0 ] ++ CustomRuntime.loadTag ++ [ CustomRuntime.int 1, Wasm.I64Add ]) [], current ))

        Record layout ->
            let
                width =
                    Dict.size layout

                words =
                    [ Wasm.LocalGet 0 ] ++ CustomRuntime.loadTag
                        ++ [ CustomRuntime.int 0, Wasm.I64LtS
                           , Wasm.If (Type.ResultBlock Type.I64) [ CustomRuntime.int (2 * width + 1) ] [ CustomRuntime.int (width + 1) ]
                           ]
            in
            object (\current -> fields (Dict.values layout) current |> Result.map (Tuple.mapFirst (clone words)))

        Custom owner args ->
            if owner == "Elm.JsArray.JsArray" || owner == "Bytes.Bytes" then
                Err (at span "Parser compaction does not support native arrays or byte buffers in its result")

            else
                object (custom args)

        _ ->
            Err (at span ("Parser compaction does not support " ++ Kind.text kind))


lowerStructuralEquality : Scope -> Span -> Instruction -> Typed -> Typed -> Result Error Typed
lowerStructuralEquality scope span instruction left right =
    let
        slot =
            max scope.nextSlot (max left.localLimit right.localLimit)

        site =
            span.start * scope.dataContext.allocatorIndex + scope.functionIndex

        finish : ( List Instruction, EqualityGraph ) -> Typed
        finish ( code, graph ) =
            { kind = Boolean
            , code =
                left.code ++ [ Wasm.LocalSet slot ] ++ right.code ++ [ Wasm.LocalSet (slot + 1) ]
                    ++ code
                    ++ (if instruction == Wasm.I64Ne then
                            [ Wasm.I32Eqz ]

                        else
                            []
                       )
                    ++ [ Wasm.I64ExtendI32U ]
            , localLimit = slot + 2
            , lifted = left.lifted ++ right.lifted ++ graph.lifted
            }
    in
    -- lowerAs has merged both operand types on the right. Any holes
    -- remaining in that type are unconstrained on both sides, as with
    -- the absent Err payload in Ok 1 == Ok 1. Rigid types stay rigid.
    equalityPlan scope span site 0 [ Wasm.LocalGet slot ] [ Wasm.LocalGet (slot + 1) ] (defaultUnresolved right.kind) { entries = [], lifted = [] }
        |> Result.map finish


type alias EqualityGraph =
    { entries : List ( Kind, Int ), lifted : List IndexedFunction }


equalityPlan : Scope -> Span -> Int -> Int -> List Instruction -> List Instruction -> Kind -> EqualityGraph -> Result Error ( List Instruction, EqualityGraph )
equalityPlan scope span site depth left right kind graph =
    let
        unsupported =
            Err (at span ("Unsupported equality for " ++ Kind.text kind))

        call : Int -> List Instruction
        call key =
            let
                witness =
                    Dict.get comparisonSlot scope.locals
                        |> Maybe.map (.index >> Wasm.LocalGet)
                        |> Maybe.withDefault (CustomRuntime.int 0)
            in
            left ++ right ++ [ witness, Wasm.Call key, Wasm.I32WrapI64 ]

        compound : (Scope -> EqualityGraph -> Result Error ( List Instruction, EqualityGraph )) -> Result Error ( List Instruction, EqualityGraph )
        compound build =
            case List.filter (\( previous, _ ) -> previous == kind) graph.entries |> List.head of
                Just ( _, key ) ->
                    Ok ( call key, graph )

                Nothing ->
                    let
                        index =
                            List.length graph.entries

                        key =
                            generatedKey (site * 4096 + index) 4

                        inner =
                            { scope | locals = Dict.singleton comparisonSlot { kind = Integer, index = 2 } }

                        registered =
                            { graph | entries = ( kind, key ) :: graph.entries }
                    in
                    if index >= 4096 || depth >= 128 then
                        Err (at span "Equality needs a finite type layout")

                    else
                        build inner registered
                            |> Result.map
                                (\( body, next ) ->
                                    ( call key
                                    , { next
                                        | lifted =
                                            indexedFunction key 3
                                                { kind = Boolean, code = body ++ [ Wasm.I64ExtendI32U ], localLimit = 3, lifted = [] }
                                                :: next.lifted
                                      }
                                    )
                                )

        checks : Scope -> List Kind -> EqualityGraph -> Result Error ( List Instruction, EqualityGraph )
        checks inner fields start =
            let
                next : ( Int, Kind ) -> ( List (List Instruction), EqualityGraph ) -> Result Error ( List (List Instruction), EqualityGraph )
                next ( index, field ) ( reversed, current ) =
                    equalityPlan inner span site (depth + 1)
                        (Wasm.LocalGet 0 :: CustomRuntime.loadField index)
                        (Wasm.LocalGet 1 :: CustomRuntime.loadField index)
                        field
                        current
                        |> Result.map (\( code, updated ) -> ( code :: reversed, updated ))
            in
            List.indexedMap Tuple.pair fields
                |> List.foldl (\field -> Result.andThen (next field)) (Ok ( [], start ))
                |> Result.map (Tuple.mapFirst (List.reverse >> testPattern))

        custom : Scope -> List Kind -> EqualityGraph -> Result Error ( List Instruction, EqualityGraph )
        custom inner args start =
            let
                branch : ( String, Constructor ) -> ( List ( Int, List Instruction ), EqualityGraph ) -> Result Error ( List ( Int, List Instruction ), EqualityGraph )
                branch ( _, constructor ) ( reversed, current ) =
                    checks inner (patternFields constructor args) current
                        |> Result.map (\( test, updated ) -> ( ( constructor.tag, test ) :: reversed, updated ))

                tag slot =
                    Wasm.LocalGet slot :: CustomRuntime.loadTag

                dispatch : ( Int, List Instruction ) -> List Instruction -> List Instruction
                dispatch ( label, test ) rest =
                    tag 0 ++ [ CustomRuntime.int label, Wasm.I64Eq, Wasm.If (Type.ResultBlock Type.I32) test rest ]
            in
            List.foldl (\constructor -> Result.andThen (branch constructor)) (Ok ( [], start )) (namedConstructors scope.dataContext kind)
                |> Result.map
                    (Tuple.mapFirst
                        (\branches ->
                            tag 0 ++ tag 1 ++ [ Wasm.I64Eq, Wasm.If (Type.ResultBlock Type.I32) (List.foldl dispatch [ Wasm.Unreachable ] branches) [ Wasm.I32Const 0 ] ]
                        )
                    )
    in
    if kind == Integer || kind == Boolean || kind == Character || kind == Unit then
        Ok ( left ++ right ++ [ Wasm.I64Eq ], graph )

    else if kind == Custom "Bytes.Bytes" [] then
        -- Its runtime tag is a byte count, not the opaque source constructor.
        unsupported

    else if isEnum scope.dataContext kind then
        Ok ( left ++ CustomRuntime.loadTag ++ right ++ CustomRuntime.loadTag ++ [ Wasm.I64Eq ], graph )

    else if Kind.comparable kind then
        comparisonWitness scope span kind
            |> Result.map
                (\witness ->
                    ( left ++ right ++ witness.code ++ [ Wasm.Call (runtimeHelperKey scope.dataContext 5), Wasm.I64Eqz ]
                    , { graph | lifted = comparisonFunction scope.dataContext :: (witness.lifted ++ graph.lifted) }
                    )
                )

    else
        case kind of
            Record fields ->
                compound (\inner -> checks inner (Dict.values fields))

            Custom owner args ->
                if owner == "Elm.JsArray.JsArray" then
                    unsupported

                else
                    compound (\inner -> custom inner args)

            _ ->
                unsupported


{-| The numeric witness is 0 for Int, 3 for Float, matching ordering. Only constrained bodies
need this branch; concrete expressions emit their native operations directly.
-}
numberChoice : Scope -> Span -> Kind -> List Instruction -> List Instruction -> Result Error (List Instruction)
numberChoice scope span kind integers floats =
    comparisonWitness scope span kind
        |> Result.map (\flag -> flag.code ++ [ Wasm.I32WrapI64, Wasm.If (Type.ResultBlock Type.I64) floats integers ])


lowerBinary : Kind -> Functions -> Scope -> Span -> Operator -> Expr -> Expr -> Result Error Typed
lowerBinary expected functions scope span operator left right =
    let
        combine : Kind -> (List Instruction -> List Instruction -> List Instruction) -> Typed -> Typed -> Typed
        combine kind code a b =
            { kind = kind
            , code = code a.code b.code
            , localLimit = max a.localLimit b.localLimit
            , lifted = a.lifted ++ b.lifted
            }

        floatOperation : Kind -> Instruction -> Typed -> Typed -> Typed
        floatOperation kind operation =
            let
                pack =
                    if kind == Boolean then
                        Wasm.I64ExtendI32U

                    else
                        Wasm.I64ReinterpretF64
            in
            combine kind (\a b -> a ++ [ Wasm.F64ReinterpretI64 ] ++ b ++ [ Wasm.F64ReinterpretI64, operation, pack ])

        -- A literal on the left may have defaulted to Int. If the right
        -- side supplies stronger numeric evidence, recheck the left with it.
        matchingOperands : () -> Result Error ( Typed, Typed )
        matchingOperands () =
            lowerExpr functions scope left
                |> Result.andThen
                    (\a ->
                        case lowerAs a.kind functions scope right of
                            Ok b ->
                                Ok ( a, b )

                            Err original ->
                                if a.kind == Integer then
                                    lowerExpr functions scope right
                                        |> Result.andThen
                                            (\b ->
                                                if b.kind == Floating || Kind.isNumberVariable b.kind then
                                                    lowerAs b.kind functions scope left |> Result.map (\x -> ( x, b ))

                                                else
                                                    Err original
                                            )
                                        |> Result.mapError (always original)

                                else
                                    Err original
                    )

        -- Evaluate each operand exactly once, before selecting its representation.
        -- Reusing the slots after both evaluations also bounds code size for nested operators.
        dynamic : Kind -> (Kind -> Typed -> Typed -> Typed) -> Typed -> Typed -> Result Error Typed
        dynamic result operation a b =
            let
                slot =
                    scope.nextSlot

                local kind index =
                    { kind = kind, code = [ Wasm.LocalGet index ], lifted = [], localLimit = slot + 2 }

                branch kind =
                    operation kind (local kind slot) (local kind (slot + 1))

                integers =
                    branch Integer

                floats =
                    branch Floating
            in
            numberChoice scope span a.kind integers.code floats.code
                |> Result.map
                    (\choice ->
                        { kind = result
                        , code = a.code ++ b.code ++ [ Wasm.LocalSet (slot + 1), Wasm.LocalSet slot ] ++ choice
                        , localLimit = max (slot + 2) (max a.localLimit b.localLimit)
                        , lifted = a.lifted ++ b.lifted ++ integers.lifted ++ floats.lifted
                        }
                    )

        numeric : (Kind -> Typed -> Typed -> Typed) -> Result Error Typed
        numeric operation =
            let
                operands =
                    if expected == Unresolved then
                        matchingOperands ()

                    else
                        let
                            kind =
                                if expected == Floating || Kind.isNumberVariable expected then
                                    expected

                                else
                                    Integer
                        in
                        Result.map2 Tuple.pair (lowerAs kind functions scope left) (lowerAs kind functions scope right)
            in
            operands
                |> Result.andThen
                    (\( a, b ) ->
                        if Kind.isNumberVariable a.kind then
                            dynamic a.kind operation a b

                        else if a.kind == Integer || a.kind == Floating then
                            Ok (operation a.kind a b)

                        else
                            Err (typeMismatch left.span Integer a.kind)
                    )

        arithmetic : Instruction -> Instruction -> Result Error Typed
        arithmetic intOp floatOp =
            numeric
                (\kind ->
                    if kind == Floating then
                        floatOperation Floating floatOp

                    else
                        combine Integer (\a b -> a ++ b ++ [ intOp ])
                )

        power : Kind -> Typed -> Typed -> Typed
        power kind a b =
            let
                logKey =
                    runtimeHelperKey scope.dataContext 14

                index =
                    runtimeHelperKey scope.dataContext (if kind == Floating then 78 else 77)

                helpers =
                    if kind == Floating then
                        [ runtimeFunction index 2 Floating (CustomRuntime.floatPower logKey)
                        , runtimeFunction logKey 1 Floating CustomRuntime.naturalLog
                        ]

                    else
                        [ runtimeFunction index 2 Integer CustomRuntime.intPower ]

                value =
                    combine kind (\x y -> x ++ y ++ [ Wasm.Call index ]) a b
            in
            { value | lifted = helpers ++ value.lifted }

        compareBy : Bool -> Instruction -> Instruction -> Result Error Typed
        compareBy equality instruction floatOp =
            matchingOperands ()
                |> Result.andThen
                    (\( a, b ) ->
                        if Kind.isNumberVariable b.kind then
                            dynamic Boolean
                                (\kind ->
                                    if kind == Floating then
                                        floatOperation Boolean floatOp

                                    else
                                        combine Boolean (\x y -> x ++ y ++ [ instruction, Wasm.I64ExtendI32U ])
                                )
                                a
                                b

                        else if b.kind == Floating then
                            Ok (floatOperation Boolean floatOp a b)

                        else
                            let
                                flag =
                                    [ instruction, Wasm.I64ExtendI32U ]
                            in
                            if equality && b.kind == Rigid equalityType then
                                Dict.get equalitySlot scope.locals
                                    |> Result.fromMaybe (at span "Missing equality witness")
                                    |> Result.map
                                        (\slot ->
                                            let
                                                pointer =
                                                    [ Wasm.LocalGet slot.index ]

                                                invert =
                                                    if instruction == Wasm.I64Ne then
                                                        [ Wasm.I64Eqz, Wasm.I64ExtendI32U ]

                                                    else
                                                        []
                                            in
                                            combine Boolean
                                                (\first second -> pointer ++ first ++ second ++ pointer ++ CustomRuntime.loadTag ++ [ Wasm.I32WrapI64, Wasm.CallIndirect 3 0 ] ++ invert)
                                                a
                                                b
                                        )

                            else if b.kind == Integer || (equality && (b.kind == Boolean || b.kind == Unit)) then
                                Ok (combine Boolean (\first second -> first ++ second ++ flag) a b)

                            else if not equality && not (Kind.comparable b.kind) then
                                Err (orderingError left.span b.kind)

                            else if equality && not (Kind.comparable b.kind) then
                                lowerStructuralEquality scope left.span instruction a b

                            else
                                comparisonWitness scope left.span b.kind
                                    |> Result.map
                                        (\witness ->
                                            let
                                                key =
                                                    runtimeHelperKey scope.dataContext 5

                                                value =
                                                    combine Boolean (\first second -> first ++ second ++ witness.code ++ [ Wasm.Call key, CustomRuntime.int 0 ] ++ flag) a b
                                            in
                                            { value
                                                | lifted =
                                                    comparisonFunction scope.dataContext :: (value.lifted ++ witness.lifted)
                                            }
                                        )
                    )

        fromBasics : String -> (() -> Result Error Typed) -> Result Error Typed
        fromBasics symbol lowerOperation =
            if scope.dataContext.basics then
                lowerOperation ()

            else
                Err (at span (symbol ++ " requires a Basics import in Prelude.elm"))

        appendGeneric : Typed -> Typed -> Result Error Typed
        appendGeneric a b =
            let
                slot =
                    scope.nextSlot

                load =
                    [ Wasm.LocalGet slot, Wasm.LocalGet (slot + 1) ]

                strings =
                    load ++ CustomRuntime.appendStrings scope.dataContext.allocatorIndex slot

                select witness =
                    case Dict.get "List.append" functions of
                        Nothing ->
                            -- No List source is linked in a string-only program.
                            strings

                        Just function ->
                            witness.code
                                ++ [ CustomRuntime.int 1, Wasm.I64Eq
                                   , Wasm.If (Type.ResultBlock Type.I64) strings (load ++ [ Wasm.Call function.index ])
                                   ]
            in
            comparisonWitness scope span a.kind
                |> Result.map
                    (\witness ->
                        { kind = a.kind
                        , code = a.code ++ b.code ++ [ Wasm.LocalSet (slot + 1), Wasm.LocalSet slot ] ++ select witness
                        , localLimit = max (slot + 5) (max a.localLimit b.localLimit)
                        , lifted = a.lifted ++ b.lifted
                        }
                    )

        append : () -> Result Error Typed
        append () =
            lowerExpr functions scope left
                |> Result.andThen
                    (\a ->
                        case a.kind of
                            Text ->
                                lowerAs Text functions scope right
                                    |> Result.map
                                        (\b ->
                                            let
                                                ( locals, instructions ) =
                                                    if Dict.isEmpty scope.dataContext.staticStrings then
                                                        ( 5, CustomRuntime.appendStrings scope.dataContext.allocatorIndex scope.nextSlot )

                                                    else
                                                        ( 6, CustomRuntime.appendStringsCached scope.dataContext.allocatorIndex scope.nextSlot )

                                                value =
                                                    combine Text (\first second -> first ++ second ++ instructions) a b
                                            in
                                            { value | localLimit = max value.localLimit (scope.nextSlot + locals) }
                                        )

                            Custom "List" [ _ ] ->
                                Dict.get "List.append" functions
                                    |> Result.fromMaybe (at span "List append requires the upstream List.append function")
                                    |> Result.andThen
                                        (\function ->
                                            lowerAs a.kind functions scope right
                                                |> Result.map (\b -> combine b.kind (\first second -> first ++ second ++ [ Wasm.Call function.index ]) a b)
                                        )

                            Rigid variable ->
                                if Kind.isAppendableName variable then
                                    lowerAs a.kind functions scope right |> Result.andThen (appendGeneric a)

                                else
                                    Err (at left.span ("Expected String or List, got " ++ Kind.text a.kind))

                            _ ->
                                Err (at left.span ("Expected String or List, got " ++ Kind.text a.kind))
                    )

        logical : Bool -> () -> Result Error Typed
        logical shortValue () =
            let
                code a b =
                    a
                        ++ [ Wasm.I32WrapI64
                           , if shortValue then
                                Wasm.If (Type.ResultBlock Type.I64) [ CustomRuntime.int 1 ] b

                             else
                                Wasm.If (Type.ResultBlock Type.I64) b [ CustomRuntime.int 0 ]
                           ]
            in
            Result.map2 (combine Boolean code)
                (lowerAs Boolean functions scope left)
                (lowerAs Boolean functions scope right)

        divide : () -> Result Error Typed
        divide () =
            let
                numerator =
                    scope.nextSlot

                denominator =
                    numerator + 1

                operands =
                    { scope | nextSlot = denominator + 1 }

                code a b =
                    a
                        ++ [ Wasm.LocalSet numerator ]
                        ++ b
                        ++ [ Wasm.LocalTee denominator
                           , Wasm.I64Eqz
                           , Wasm.If (Type.ResultBlock Type.I64)
                                [ CustomRuntime.int 0 ]
                                [ Wasm.LocalGet denominator
                                , CustomRuntime.int -1
                                , Wasm.I64Eq
                                , Wasm.If (Type.ResultBlock Type.I64)
                                    -- Negate directly so minimum i64 divided by -1 wraps rather than trapping.
                                    [ CustomRuntime.int 0, Wasm.LocalGet numerator, Wasm.I64Sub ]
                                    [ Wasm.LocalGet numerator, Wasm.LocalGet denominator, Wasm.I64DivS ]
                                ]
                           ]
            in
            Result.map2 (combine Integer code)
                (lowerAs Integer functions operands left)
                (lowerAs Integer functions operands right)
    in
    case operator of
        Add ->
            arithmetic Wasm.I64Add Wasm.F64Add

        Subtract ->
            arithmetic Wasm.I64Sub Wasm.F64Sub

        Multiply ->
            arithmetic Wasm.I64Mul Wasm.F64Mul

        Power ->
            fromBasics "^" (\_ -> numeric power)

        Divide ->
            fromBasics "//" divide

        FloatDivide ->
            fromBasics "/"
                (\_ ->
                    Result.map2 (floatOperation Floating Wasm.F64Div)
                        (lowerAs Floating functions scope left)
                        (lowerAs Floating functions scope right)
                )

        Append ->
            fromBasics "++" append

        And ->
            fromBasics "&&" (logical False)

        Or ->
            fromBasics "||" (logical True)

        Equal ->
            compareBy True Wasm.I64Eq Wasm.F64Eq

        NotEqual ->
            compareBy True Wasm.I64Ne Wasm.F64Ne

        Less ->
            compareBy False Wasm.I64LtS Wasm.F64Lt

        LessOrEqual ->
            compareBy False Wasm.I64LeS Wasm.F64Le

        Greater ->
            compareBy False Wasm.I64GtS Wasm.F64Gt

        GreaterOrEqual ->
            compareBy False Wasm.I64GeS Wasm.F64Ge


checkArity : Name -> Int -> Int -> Result Error ()
checkArity name expected actual =
    if expected == actual then
        Ok ()

    else
        Err (arityError name expected actual)


arityError : Name -> Int -> Int -> Error
arityError name expected actual =
    at name.span (name.text ++ " expects " ++ String.fromInt expected ++ " argument(s), got " ++ String.fromInt actual)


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
