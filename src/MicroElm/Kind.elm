module MicroElm.Kind exposing (Kind(..), constrain, instantiate, isResolved, merge, rigidify, text)

import Dict exposing (Dict)


type Kind
    = Integer
    | Boolean
    | Custom String (List Kind)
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

        _ ->
            if left == right then
                Just left

            else
                Nothing


constrain : Kind -> Kind -> Dict String Kind -> Maybe (Dict String Kind)
constrain template actual substitutions =
    case ( template, actual ) of
        ( Parameter parameter, _ ) ->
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

        _ ->
            merge template actual |> Maybe.map (always substitutions)


instantiate : Dict String Kind -> Kind -> Kind
instantiate substitutions template =
    case template of
        Parameter name ->
            Dict.get name substitutions |> Maybe.withDefault Unresolved

        Custom name args ->
            Custom name (List.map (instantiate substitutions) args)

        _ ->
            template


{-| Check an annotated function body without specializing its signature.
-}
rigidify : Kind -> Kind
rigidify kind =
    case kind of
        Parameter name ->
            Rigid name

        Custom name args ->
            Custom name (List.map rigidify args)

        _ ->
            kind


isResolved : Kind -> Bool
isResolved kind =
    case kind of
        Unresolved ->
            False

        Parameter _ ->
            False

        Custom _ args ->
            List.all isResolved args

        _ ->
            True


text : Kind -> String
text kind =
    case kind of
        Integer ->
            "Int"

        Boolean ->
            "Bool"

        Parameter name ->
            name

        Rigid name ->
            name

        Unresolved ->
            "?"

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
