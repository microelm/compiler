module MicroElm.Kind exposing (Kind(..), comparable, constrain, instantiate, isResolved, mapParameters, merge, parameters, rigidify, text)

import Dict exposing (Dict)
import Set exposing (Set)


type Kind
    = Integer
    | Floating
    | Boolean
    | Text
    | Character
    | Custom String (List Kind)
    | Record (Dict String Kind)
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
            if parameter == "comparable" && not (comparableWithHoles True actual) then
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

        _ ->
            merge template actual |> Maybe.map (always substitutions)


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

        _ ->
            List.member kind [ Integer, Text, Character, Rigid "comparable" ]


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
mapParameters replace kind =
    case kind of
        Parameter name ->
            replace name

        Custom name args ->
            Custom name (List.map (mapParameters replace) args)

        Record fields ->
            Record (Dict.map (\_ -> mapParameters replace) fields)

        Function params result ->
            Function (List.map (mapParameters replace) params) (mapParameters replace result)

        _ ->
            kind


parameters : Kind -> Set String
parameters kind =
    case kind of
        Parameter name ->
            Set.singleton name

        Custom _ args ->
            List.foldl (parameters >> Set.union) Set.empty args

        Record fields ->
            List.foldl (parameters >> Set.union) Set.empty (Dict.values fields)

        Function params result ->
            List.foldl (parameters >> Set.union) (parameters result) params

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
