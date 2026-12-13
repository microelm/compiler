module MicroElm.Bindings exposing (bindingNames, free, localFunctionOffsets, order)

import Dict exposing (Dict)
import MicroElm.Parser exposing (Binding, Expr, Expression(..), Name, Pattern(..))
import Set exposing (Set)


type alias BindingOrder =
    { done : Set String, reversed : List Binding }


{-| Order local declarations so every dependency is available before its users.
On a cycle, return the reference that closes it.
-}
order : Dict String Binding -> List Binding -> Result Name (List Binding)
order bindings sourceOrder =
    let
        walk : Set String -> List Name -> BindingOrder -> Result Name BindingOrder
        walk active pending state =
            case pending of
                [] ->
                    Ok state

                reference :: rest ->
                    case Dict.get reference.text bindings of
                        Nothing ->
                            walk active rest state

                        Just binding ->
                            let
                                key =
                                    binding.name.text
                            in
                            if Set.member key active then
                                Err reference

                            else if Set.member key state.done then
                                walk active rest state

                            else
                                walk (Set.insert key active) (dependencies binding) state
                                    |> Result.andThen
                                        (\ordered ->
                                            walk active rest
                                                { done = Set.insert key ordered.done
                                                , reversed = binding :: ordered.reversed
                                                }
                                        )
    in
    walk Set.empty (List.map .name sourceOrder) { done = Set.empty, reversed = [] }
        |> Result.map (.reversed >> List.reverse)


bindingNames : Binding -> List Name
bindingNames binding =
    let
        names pattern =
            case pattern of
                Bind name ->
                    [ name ]

                Match _ fields ->
                    List.concatMap names fields

                Alias inner name ->
                    name :: names inner

                RecordPattern _ fields ->
                    fields

                IntPattern _ _ ->
                    []

                CharPattern _ _ ->
                    []

                TextPattern _ _ ->
                    []

                BoolPattern _ _ ->
                    []

                Ignore _ ->
                    []
    in
    binding.name :: (Maybe.map names binding.pattern |> Maybe.withDefault [])


dependencies : Binding -> List Name
dependencies binding =
    let
        names =
            free binding.params binding.value
    in
    if List.isEmpty binding.params then
        names

    else
        -- Function bodies are not evaluated when the declaration is initialized.
        -- The compiler checks the signature and resolves direct self-calls later.
        List.filter (\name -> name.text /= binding.name.text) names


free : List Name -> Expr -> List Name
free parameters expr =
    references (bindNames parameters Set.empty) expr [] |> List.reverse


bindNames : List Name -> Set String -> Set String
bindNames names bound =
    List.foldl (\name -> Set.insert name.text) bound names


references : Set String -> Expr -> List Name -> List Name
references bound expr found =
    case expr.node of
        FloatLiteral _ ->
            found

        IntLiteral _ ->
            found

        BoolLiteral _ ->
            found

        StringLiteral _ ->
            found

        CharLiteral _ ->
            found

        Apply name args ->
            List.foldl (references bound)
                (if Set.member name.text bound then
                    found

                 else
                    name :: found
                )
                args

        Invoke callee args ->
            List.foldl (references bound) (references bound callee found) args

        Lambda _ params body ->
            references (bindNames params bound) body found

        RecordExpr base fields ->
            let
                initial =
                    case base of
                        Just name ->
                            references bound { span = name.span, node = Apply name [] } found

                        Nothing ->
                            found
            in
            List.foldl (\( _, field ) foundNames -> references bound field foundNames) initial fields

        FieldAccess base _ ->
            references bound base found

        Negate value ->
            references bound value found

        Binary _ left right ->
            references bound right (references bound left found)

        Compose _ left right ->
            references bound right (references bound left found)

        If condition yes no ->
            references bound no (references bound yes (references bound condition found))

        Let _ locals body ->
            let
                nested =
                    bindNames (List.concatMap bindingNames locals) bound

                inBindings =
                    List.foldl (\binding -> references (bindNames binding.params nested) binding.value) found locals
            in
            references nested body inBindings

        Case subject arms ->
            List.foldl (\arm -> references (bindPattern arm.pattern bound) arm.body) (references bound subject found) arms


bindPattern : Pattern -> Set String -> Set String
bindPattern pattern bound =
    case pattern of
        Match _ fields ->
            List.foldl bindPattern bound fields

        Bind name ->
            Set.insert name.text bound

        Alias inner name ->
            Set.insert name.text (bindPattern inner bound)

        RecordPattern _ fields ->
            bindNames fields bound

        IntPattern _ _ ->
            bound

        CharPattern _ _ ->
            bound

        TextPattern _ _ ->
            bound

        BoolPattern _ _ ->
            bound

        Ignore _ ->
            bound


{-| Source offsets are unique per declaration and give lifted functions stable IDs.
-}
localFunctionOffsets : Expr -> List Int -> List Int
localFunctionOffsets expr found =
    case expr.node of
        FloatLiteral _ ->
            found

        IntLiteral _ ->
            found

        BoolLiteral _ ->
            found

        StringLiteral _ ->
            found

        CharLiteral _ ->
            found

        Apply _ args ->
            List.foldl localFunctionOffsets found args

        Invoke callee args ->
            let
                nested =
                    case callee.node of
                        Lambda _ _ body ->
                            body

                        _ ->
                            callee
            in
            List.foldl localFunctionOffsets (localFunctionOffsets nested found) args

        Lambda marker _ body ->
            localFunctionOffsets body (marker.span.start :: found)

        RecordExpr _ fields ->
            List.foldl (\( _, field ) offsets -> localFunctionOffsets field offsets) found fields

        FieldAccess base _ ->
            localFunctionOffsets base found

        Negate value ->
            localFunctionOffsets value found

        Binary _ left right ->
            localFunctionOffsets right (localFunctionOffsets left found)

        Compose _ left right ->
            localFunctionOffsets right (localFunctionOffsets left found)

        If condition yes no ->
            localFunctionOffsets no (localFunctionOffsets yes (localFunctionOffsets condition found))

        Let _ locals body ->
            let
                gather binding offsets =
                    localFunctionOffsets binding.value
                        (if List.isEmpty binding.params then
                            offsets

                         else
                            binding.name.span.start :: offsets
                        )
            in
            localFunctionOffsets body (List.foldl gather found locals)

        Case subject arms ->
            List.foldl (\arm -> localFunctionOffsets arm.body) (localFunctionOffsets subject found) arms
