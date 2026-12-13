module MicroElm.Kind exposing (Kind(..), comparable, constrain, instantiate, isAppendableName, isComparableName, isNumberName, isNumberVariable, isResolved, generalize, mapParameters, merge, parameters, rigidify, text)

import Dict exposing (Dict)
import Set exposing (Set)


type Kind
    = Integer
    | Floating
    | Boolean
    | Unit
    | Text
    | Character
    | Custom String (List Kind)
    | Record (Dict String Kind)
    | OpenRecord Kind (Dict String Kind)
    | Function (List Kind) Kind
    | Parameter String
    | Rigid String
    | Unresolved


{-| A missing argument (for example the element type of `End`) can refine
against a known type. A rigid parameter is known within a generic function body
but only matches itself, not a specific type such as Int.
-}
merge : Kind -> Kind -> Maybe Kind
merge left right =
    case ( left, right ) of
        ( Unresolved, _ ) ->
            Just right

        ( _, Unresolved ) ->
            Just left

        ( Custom name leftArgs, Custom other rightArgs ) ->
            if name == other && List.length leftArgs == List.length rightArgs then
                List.foldr (Maybe.map2 (::)) (Just []) (List.map2 merge leftArgs rightArgs)
                    |> Maybe.map (Custom name)

            else
                Nothing

        ( Function params result, Function otherParams otherResult ) ->
            if List.length params == List.length otherParams then
                Maybe.map2 Function
                    (List.foldr (Maybe.map2 (::)) (Just []) (List.map2 merge params otherParams))
                    (merge result otherResult)

            else
                Nothing

        ( Record leftFields, Record rightFields ) ->
            pairedFields leftFields rightFields
                |> Maybe.andThen (List.foldr (\( name, a, b ) -> Maybe.map2 (Dict.insert name) (merge a b)) (Just Dict.empty))
                |> Maybe.map Record

        _ ->
            if left == right then
                Just left

            else
                Nothing


constrain : Kind -> Kind -> Dict String Kind -> Maybe (Dict String Kind)
constrain template actual substitutions =
    case ( template, actual ) of
        ( Parameter parameter, _ ) ->
            if isNumberName parameter && not (actual == Integer || actual == Floating || actual == Unresolved || isNumberVariable actual) then
                Nothing

            else if isAppendableName parameter && not (appendable actual) then
                Nothing

            else if isComparableName parameter && not (comparableWithHoles True actual) then
                Nothing

            else
                merge (Dict.get parameter substitutions |> Maybe.withDefault Unresolved) actual
                    |> Maybe.map (\kind -> Dict.insert parameter kind substitutions)

        ( _, Unresolved ) ->
            Just substitutions

        ( Custom name fields, Custom other args ) ->
            if name == other && List.length fields == List.length args then
                List.map2 Tuple.pair fields args
                    |> List.foldl (\( field, arg ) -> Maybe.andThen (constrain field arg)) (Just substitutions)

            else
                Nothing

        ( Function params result, Function otherParams otherResult ) ->
            if List.length params == List.length otherParams then
                List.map2 Tuple.pair (result :: params) (otherResult :: otherParams)
                    |> List.foldl (\( field, arg ) -> Maybe.andThen (constrain field arg)) (Just substitutions)

            else
                Nothing

        ( Record fields, Record args ) ->
            pairedFields fields args
                |> Maybe.andThen (List.foldl (\( _, field, arg ) -> Maybe.andThen (constrain field arg)) (Just substitutions))

        ( OpenRecord (Parameter row) fields, Record args ) ->
            constrainFields fields args substitutions
                |> Maybe.andThen (constrain (Parameter row) actual)

        ( OpenRecord row fields, OpenRecord actualRow args ) ->
            constrainFields fields args substitutions
                |> Maybe.andThen
                    (case row of
                        Parameter _ ->
                            constrain row actual

                        _ ->
                            constrain row actualRow
                    )

        _ ->
            merge template actual |> Maybe.map (always substitutions)


constrainFields : Dict String Kind -> Dict String Kind -> Dict String Kind -> Maybe (Dict String Kind)
constrainFields required provided substitutions =
    Dict.foldl
        (\name field ->
            Maybe.andThen
                (\known -> Dict.get name provided |> Maybe.andThen (\actual -> constrain field actual known))
        )
        (Just substitutions)
        required


isNumberName : String -> Bool
isNumberName =
    String.startsWith "number"


isNumberVariable : Kind -> Bool
isNumberVariable kind =
    case kind of
        Rigid name ->
            isNumberName name

        _ ->
            False


isComparableName : String -> Bool
isComparableName name =
    String.startsWith "comparable" name || String.startsWith "compappend" name


isAppendableName : String -> Bool
isAppendableName name =
    String.startsWith "appendable" name || String.startsWith "compappend" name


appendable : Kind -> Bool
appendable kind =
    case kind of
        Custom "List" [ _ ] ->
            True

        Rigid name ->
            isAppendableName name

        _ ->
            kind == Text || kind == Unresolved


comparable : Kind -> Bool
comparable =
    comparableWithHoles False


comparableWithHoles : Bool -> Kind -> Bool
comparableWithHoles allowHoles kind =
    case kind of
        Custom name args ->
            (name == "List" || isTuple name) && List.all (comparableWithHoles allowHoles) args

        Unresolved ->
            allowHoles

        Rigid name ->
            isComparableName name || isNumberName name

        _ ->
            List.member kind [ Integer, Floating, Text, Character ]


pairedFields : Dict String Kind -> Dict String Kind -> Maybe (List ( String, Kind, Kind ))
pairedFields left right =
    if Dict.keys left == Dict.keys right then
        Just (List.map2 (\( name, a ) b -> ( name, a, b )) (Dict.toList left) (Dict.values right))

    else
        Nothing


instantiate : Dict String Kind -> Kind -> Kind
instantiate substitutions =
    mapParameters (\name -> Dict.get name substitutions |> Maybe.withDefault Unresolved)


{-| Check a function body without specializing its signature.
-}
rigidify : Kind -> Kind
rigidify =
    mapParameters Rigid


mapParameters : (String -> Kind) -> Kind -> Kind
mapParameters =
    mapVariables Rigid


generalize : Kind -> Kind
generalize =
    mapVariables Parameter Parameter


mapVariables : (String -> Kind) -> (String -> Kind) -> Kind -> Kind
mapVariables rigid replace kind =
    case kind of
        Parameter name ->
            replace name

        Rigid name ->
            rigid name

        Custom name args ->
            Custom name (List.map (mapVariables rigid replace) args)

        Record fields ->
            Record (Dict.map (\_ -> mapVariables rigid replace) fields)

        OpenRecord row fields ->
            let
                mapped =
                    Dict.map (\_ -> mapVariables rigid replace) fields
            in
            case mapVariables rigid replace row of
                Record rest ->
                    Record (Dict.union mapped rest)

                OpenRecord tail rest ->
                    OpenRecord tail (Dict.union mapped rest)

                tail ->
                    OpenRecord tail mapped

        Function params result ->
            Function (List.map (mapVariables rigid replace) params) (mapVariables rigid replace result)

        _ ->
            kind


parameters : Kind -> Set String
parameters kind =
    case kind of
        Parameter name ->
            Set.singleton name

        Custom _ args ->
            List.foldl (\child knownNames -> Set.union (parameters child) knownNames) Set.empty args

        Record fields ->
            List.foldl (\child knownNames -> Set.union (parameters child) knownNames) Set.empty (Dict.values fields)

        OpenRecord row fields ->
            List.foldl (\child knownNames -> Set.union (parameters child) knownNames) (parameters row) (Dict.values fields)

        Function params result ->
            List.foldl (\child knownNames -> Set.union (parameters child) knownNames) (parameters result) params

        _ ->
            Set.empty


isResolved : Kind -> Bool
isResolved kind =
    case kind of
        Unresolved ->
            False

        Parameter _ ->
            False

        Custom _ args ->
            List.all isResolved args

        Record fields ->
            List.all isResolved (Dict.values fields)

        OpenRecord row fields ->
            isResolved row && List.all isResolved (Dict.values fields)

        Function params result ->
            List.all isResolved (result :: params)

        _ ->
            True


text : Kind -> String
text kind =
    case kind of
        Integer ->
            "Int"

        Floating ->
            "Float"

        Boolean ->
            "Bool"

        Unit ->
            "()"

        Text ->
            "String"

        Character ->
            "Char"

        Parameter name ->
            name

        Rigid name ->
            name

        Unresolved ->
            "?"

        Function params result ->
            "(" ++ String.join " -> " (List.map text params ++ [ text result ]) ++ ")"

        Record fields ->
            if Dict.isEmpty fields then
                "{}"

            else
                "{ " ++ String.join ", " (List.map (\( name, field ) -> name ++ " : " ++ text field) (Dict.toList fields)) ++ " }"

        OpenRecord row fields ->
            "{ " ++ text row ++ " | " ++ String.join ", " (List.map (\( name, field ) -> name ++ " : " ++ text field) (Dict.toList fields)) ++ " }"

        Custom name args ->
            let
                argument arg =
                    case arg of
                        Custom child (_ :: _) ->
                            if isTuple child then
                                text arg

                            else
                                "(" ++ text arg ++ ")"

                        _ ->
                            text arg
            in
            if isTuple name then
                "(" ++ String.join ", " (List.map text args) ++ ")"

            else
                String.join " " (name :: List.map argument args)


isTuple : String -> Bool
isTuple name =
    name == "(,)" || name == "(,,)"
