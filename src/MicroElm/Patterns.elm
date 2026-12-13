module MicroElm.Patterns exposing (Constructor, Pattern(..), useful)

import MicroElm.Kind exposing (Kind)
import MicroElm.Parser exposing (Name)
import Set
import Wasm.Core.Instruction exposing (Instruction)


type Pattern
    = Ignore
    | Bind Name Kind
    | Alias Pattern Name Kind
    | Fields (List ( List Instruction, Name, Kind ))
    | Number Int
    | Chars String
    | Flag Int
    | Match Int (List Pattern)


type alias Constructor =
    { tag : Int, fields : List Kind }


{-| Could `candidate` match a value that the previous patterns miss?
Specialize the first matrix column by a constructor, or drop it when only
wildcards can match a missing constructor. The latter also stops recursive
custom types from expanding beyond the patterns in the source.
-}
useful : (Kind -> List Constructor) -> Kind -> List Pattern -> Pattern -> Bool
useful constructors kind previous candidate =
    search constructors [ kind ] (List.map (coveragePattern >> List.singleton) previous) [ coveragePattern candidate ]


coveragePattern : Pattern -> Pattern
coveragePattern pattern =
    case pattern of
        Alias inner _ _ ->
            coveragePattern inner

        Fields _ ->
            Ignore

        Flag value ->
            Match value []

        Match tag fields ->
            Match tag (List.map coveragePattern fields)

        _ ->
            pattern


search : (Kind -> List Constructor) -> List Kind -> List (List Pattern) -> List Pattern -> Bool
search constructors kinds rows candidate =
    case ( kinds, candidate ) of
        ( kind :: otherKinds, first :: rest ) ->
            let
                available =
                    constructors kind

                descend : Constructor -> List Pattern -> Bool
                descend constructor fields =
                    search constructors
                        (constructor.fields ++ otherKinds)
                        (List.filterMap (specialize constructor) rows)
                        (fields ++ rest)

                literal : (Pattern -> Bool) -> Bool
                literal matches =
                    let
                        matching : List Pattern -> Maybe (List Pattern)
                        matching row =
                            case row of
                                previous :: tail ->
                                    if matches previous then
                                        Just tail

                                    else
                                        defaultRow row

                                [] ->
                                    Nothing
                    in
                    search constructors otherKinds (List.filterMap matching rows) rest
            in
            case first of
                Match tag fields ->
                    List.any (\constructor -> constructor.tag == tag && descend constructor fields) available

                Number number ->
                    literal
                        (\previous ->
                            case previous of
                                Number value ->
                                    value == number

                                _ ->
                                    False
                        )

                Chars string ->
                    literal
                        (\previous ->
                            case previous of
                                Chars value ->
                                    value == string

                                _ ->
                                    False
                        )

                _ ->
                    let
                        heads =
                            rows |> List.filterMap headTag |> Set.fromList
                    in
                    if not (List.isEmpty available) && List.all (\constructor -> Set.member constructor.tag heads) available then
                        List.any (\constructor -> descend constructor (List.map (always Ignore) constructor.fields)) available

                    else
                        search constructors otherKinds (List.filterMap defaultRow rows) rest

        _ ->
            List.isEmpty rows


headTag : List Pattern -> Maybe Int
headTag row =
    case row of
        (Match tag _) :: _ ->
            Just tag

        _ ->
            Nothing


defaultRow : List Pattern -> Maybe (List Pattern)
defaultRow row =
    case row of
        (Match _ _) :: _ ->
            Nothing

        Number _ :: _ ->
            Nothing

        Chars _ :: _ ->
            Nothing

        _ :: rest ->
            Just rest

        [] ->
            Nothing


specialize : Constructor -> List Pattern -> Maybe (List Pattern)
specialize constructor row =
    case row of
        (Match tag fields) :: rest ->
            if constructor.tag == tag then
                Just (fields ++ rest)

            else
                Nothing

        Number _ :: _ ->
            Nothing

        Chars _ :: _ ->
            Nothing

        _ :: rest ->
            Just (List.map (always Ignore) constructor.fields ++ rest)

        [] ->
            Nothing
