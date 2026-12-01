module MicroElm.Parser exposing (Binding, CaseArm, CustomType, Definition, Exports(..), Expr, Expression(..), Name, Operator(..), PatternField(..), Source, Span, Variant, grammar, parse)

import Array exposing (Array)
import Peg


{-| Half-open UTF-16 offsets into the original source, including for CRLF files.
-}
type alias Span =
    { start : Int, end : Int }


type alias Name =
    { text : String, span : Span }


type alias Source =
    { exports : Exports
    , definitions : List Definition
    , signatures : List ( Name, Int )
    , customTypes : List CustomType
    }


type alias CustomType =
    { name : Name, variants : List Variant }


type alias Variant =
    { name : Name, hasPayload : Bool }


type Exports
    = All
    | Only (List Name)


type alias Definition =
    { name : Name, params : List Name, body : Expr }


type alias Expr =
    { span : Span, node : Expression }


type Expression
    = IntLiteral Int
    | BoolLiteral Bool
    | Apply Name (List Expr)
    | Binary Operator Expr Expr
    | If Expr Expr Expr
    | Let (List ( Name, Int )) (List Binding) Expr
    | Case Expr (List CaseArm)


type alias CaseArm =
    { constructor : Name, field : PatternField, body : Expr }


type PatternField
    = NoField
    | IgnoreField
    | BindField Name


type alias Binding =
    { name : Name, params : List Name, value : Expr }


type Operator
    = Add
    | Subtract
    | Multiply
    | Equal
    | NotEqual
    | Less
    | LessOrEqual
    | Greater
    | GreaterOrEqual


grammar : String
grammar =
    """
File          <- Gap Header Gap Declaration* (!. / {expectedDeclaration})
Header        <- 'module' Gap1 Upper ('.' Upper)* Gap1 'exposing' Gap '(' Gap Exports Gap ')'
Exports       <- '..' {exportAll} / Export (Gap ',' Gap Export)*
Export        <- <Name> {export}
Declaration   <- &{topLevel} (CustomType / Signature / Definition) H LineComment? (Eol / !. / {expectedLineEnd}) Gap
CustomType    <- 'type' !IdentTail H1 (<Upper> {typeName} / {expectedTypeName}) Gap ('=' / {expectedTypeEquals}) Gap Variant (Gap '|' Gap Variant)* {typeEnd}
Variant       <- (<ConstructorName> {variantName} / {expectedVariant}) (H1 'Int' !IdentTail {variantPayload})? (H &Upper {unsupportedField})? {variantEnd}
Signature     <- <Name> {name} Gap ':' Gap IntType (Gap '->' Gap IntType {arrow})* {signature}
IntType       <- 'Int' !IdentTail / {expectedInt}
Definition    <- <Name> {name} (H1 <Name> {param})* Gap '=' {bodyStart} Gap (&{bodyIndent} / {expectedBodyIndent}) (Expr / {expectedBody}) {definition}
Expr          <- Case / If / Let / Comparison
Case          <- <'case'> !IdentTail {caseStart} Gap (Expr / {expectedScrutinee}) Gap ('of' !IdentTail / {expectedOf}) {ofEnd} Gap (&{firstArmIndent} / {expectedArmIndent}) CaseArm (Gap &{nextArmIndent} &ConstructorName CaseArm)* {caseEnd}
CaseArm       <- (<ConstructorName> {armStart} / {expectedPattern}) (H1 (<Name> {armBinder} / '_' !IdentTail {armIgnore}))? H ('->' / {expectedArmArrow}) {armBodyStart} Gap (&{armBodyIndent} / {expectedArmBodyIndent}) (Expr / {expectedArmBody}) {armEnd}
If            <- <'if'> !IdentTail {ifStart} Gap (Expr / {expectedCondition}) Gap ('then' !IdentTail / {expectedThen}) Branch {thenEnd} Gap (&('else' !IdentTail) / {expectedElse}) (&{elseIndent} / {expectedElseIndent}) 'else' Branch {ifEnd}
Branch        <- {branchStart} Gap (&{branchIndent} / {expectedBranchIndent}) (Expr / {expectedBranch})
Let           <- <'let'> !IdentTail {letStart} Gap (&{firstBindingIndent} / {expectedLetIndent}) LocalEntry (Gap &Name (&{nextBindingIndent} / {expectedBindingAlignment}) LocalEntry)* Gap (&InKeyword / {expectedIn}) (&{inIndent} / {expectedInAlignment}) InKeyword {inStart} Gap (&{letBodyIndent} / {expectedLetBodyIndent}) (Expr / {expectedLetBody}) {letEnd}
LocalEntry    <- LocalSignature / LocalBinding
LocalSignature <- <Name> {localName} H ':' H IntType (H '->' H IntType {localArrow})* {localSignatureEnd}
LocalBinding  <- (<Name> {localName} / {expectedBinding}) (H1 <Name> {localParam})* H ('=' !'=' / {expectedBindingEquals}) {localValueStart} Gap (&{localValueIndent} / {expectedLocalValueIndent}) (Expr / {expectedLocalValue}) {localValueEnd}
InKeyword     <- 'in' !IdentTail
Comparison    <- Sum (H ( '==' H Compared {equal} / '/=' H Compared {notEqual} / '<=' H Compared {lessOrEqual} / '>=' H Compared {greaterOrEqual} / '<' H Compared {less} / '>' H Compared {greater} ))?
Compared      <- Sum / {expectedOperand}
Sum           <- Product (H ('+' H (Product / {expectedOperand}) {add} / '-' !'-' H (Product / {expectedOperand}) {subtract}))*
Product       <- Value (H '*' H (Value / {expectedOperand}) {multiply})*
Value         <- Application / <'-' [0-9]+> {integer} / Atom
Application   <- (<(Name / ConstructorName)> / <('(+)' / '(-)' / '(*)')>) {callStart} (H1 Atom {callArg})* {callEnd}
Atom          <- Group / <[0-9]+> {integer} / <('True' / 'False')> !IdentTail {boolean} / <(Name / ConstructorName)> {reference}
Group         <- <'('> {groupStart} H Expr H ')' {groupEnd}
Name          <- !Keyword [a-z] IdentTail*
Keyword       <- ('if' / 'then' / 'else' / 'let' / 'in' / 'case' / 'of' / 'module' / 'import' / 'exposing' / 'type' / 'port' / 'as') !IdentTail
Upper         <- [A-Z] IdentTail*
ConstructorName <- !(('True' / 'False') !IdentTail) Upper
IdentTail     <- [a-zA-Z0-9_']
H             <- (' ' / '\\t' / BlockComment)*
H1            <- (' ' / '\\t' / BlockComment) H
Gap           <- (' ' / '\\t' / Eol / LineComment / BlockComment)*
Gap1          <- (' ' / '\\t' / Eol / LineComment / BlockComment) Gap
LineComment   <- '--' (!Eol .)*
BlockComment  <- '{-' (BlockComment / !'-}' .)* '-}'
Eol           <- '\\r\\n' / '\\n' / '\\r'
"""


type alias IfLayout =
    { start : Int, column : Int, afterKeyword : Int, thenEnd : Int }


type alias LetLayout =
    { start : Int
    , column : Int
    , bindingColumn : Int
    , valueStart : Int
    , bindingEnd : Int
    , afterIn : Int
    , pending : Maybe Name
    , params : List Name
    , arity : Int
    , signatures : List ( Name, Int )
    , bindings : List Binding
    }


type alias CaseLayout =
    { start : Int
    , column : Int
    , afterOf : Int
    , armColumn : Int
    , bodyStart : Int
    , armEnd : Int
    , pending : Maybe Name
    , field : PatternField
    , arms : List CaseArm
    }


type alias TypeDecl =
    { name : Name, pending : Maybe Variant, variants : List Variant }


type alias State =
    { all : Bool
    , exports : List Name
    , definitions : List Definition
    , signatures : List ( Name, Int )
    , name : Name
    , params : List Name
    , arity : Int
    , expressions : List Expr
    , calls : List ( Name, List Expr )
    , groups : List Int
    , ifs : List IfLayout
    , lets : List LetLayout
    , cases : List CaseLayout
    , typeDecl : Maybe TypeDecl
    , customTypes : List CustomType
    , bodyStart : Int
    }


initial : State
initial =
    { all = False
    , exports = []
    , definitions = []
    , signatures = []
    , name = { text = "", span = { start = 0, end = 0 } }
    , params = []
    , arity = 0
    , expressions = []
    , calls = []
    , groups = []
    , ifs = []
    , lets = []
    , cases = []
    , typeDecl = Nothing
    , customTypes = []
    , bodyStart = 0
    }


rules : Result Peg.Error Peg.Grammar
rules =
    Peg.fromString grammar


parse : String -> Result Peg.Error Source
parse source =
    let
        lines =
            lineStarts source
    in
    rules
        |> Result.andThen (\parsedRules -> Peg.parseLocated parsedRules initial (action source lines) (predicate lines) source)
        |> Result.map
            (\state ->
                { exports =
                    if state.all then
                        All

                    else
                        Only (List.reverse state.exports)
                , definitions = List.reverse state.definitions
                , signatures = List.reverse state.signatures
                , customTypes = List.reverse state.customTypes
                }
            )


lineStarts : String -> Array Int
lineStarts source =
    let
        bareCarriageReturns =
            String.indexes "\u{000D}" source
                |> List.filter (\offset -> String.slice (offset + 1) (offset + 2) source /= "\n")
    in
    (String.indexes "\n" source ++ bareCarriageReturns)
        |> List.sort
        |> List.map ((+) 1)
        |> (::) 0
        |> Array.fromList


startOfLine : Array Int -> Int -> Int
startOfLine lines offset =
    let
        search low high previous =
            if low > high then
                previous

            else
                let
                    middle =
                        low + (high - low) // 2

                    start =
                        Array.get middle lines |> Maybe.withDefault 0
                in
                if start > offset then
                    search low (middle - 1) previous

                else
                    search (middle + 1) high start
    in
    search 0 (Array.length lines - 1) 0


layoutColumn : String -> Array Int -> Int -> Int
layoutColumn source lines offset =
    let
        before =
            String.slice (startOfLine lines offset) offset source

        leading =
            String.length before - String.length (String.trimLeft before)
    in
    -- An indented `else if` shares the layout of its `else` line.
    -- On an unindented definition line, anchor at the keyword itself.
    if leading == 0 then
        String.length before

    else
        leading


predicate : Array Int -> Peg.LocatedPredicate State
predicate lines event _ offset state =
    let
        row =
            startOfLine lines offset

        column =
            offset - row

        onSameLine mark =
            startOfLine lines mark == row

        within frames check =
            List.head frames |> Maybe.map check |> Maybe.withDefault False
    in
    ( case event of
        "topLevel" ->
            column == 0

        "bodyIndent" ->
            onSameLine state.bodyStart || column > 0

        "branchIndent" ->
            within state.ifs (\layout -> onSameLine layout.afterKeyword || column > layout.column)

        "elseIndent" ->
            within state.ifs (\layout -> onSameLine layout.thenEnd || column == layout.column)

        "firstBindingIndent" ->
            within state.lets (\layout -> onSameLine layout.start || column > layout.column)

        "nextBindingIndent" ->
            within state.lets (\layout -> not (onSameLine layout.bindingEnd) && column == layout.bindingColumn)

        "localValueIndent" ->
            within state.lets (\layout -> onSameLine layout.valueStart || column > layout.bindingColumn)

        "inIndent" ->
            within state.lets (\layout -> onSameLine layout.bindingEnd || column == layout.column)

        "letBodyIndent" ->
            within state.lets (\layout -> onSameLine layout.afterIn || column >= layout.column)

        "firstArmIndent" ->
            within state.cases (\layout -> onSameLine layout.afterOf || column > layout.column)

        "nextArmIndent" ->
            within state.cases (\layout -> not (onSameLine layout.armEnd) && column == layout.armColumn)

        "armBodyIndent" ->
            within state.cases (\layout -> onSameLine layout.bodyStart || column > layout.armColumn)

        _ ->
            False
    , state
    )


action : String -> Array Int -> Peg.LocatedActions State
action source lines event value offset state =
    let
        token =
            { start = offset - String.length value, end = offset }

        name =
            { text = value, span = token }

        updateIf update =
            case state.ifs of
                layout :: rest ->
                    Ok { state | ifs = update layout :: rest }

                [] ->
                    Err "Missing if layout"

        updateLet update =
            case state.lets of
                layout :: rest ->
                    Ok { state | lets = update layout :: rest }

                [] ->
                    Err "Missing let layout"

        updateCase update =
            case state.cases of
                layout :: rest ->
                    Ok { state | cases = update layout :: rest }

                [] ->
                    Err "Missing case layout"

        updateType update =
            case state.typeDecl of
                Just decl ->
                    update decl |> Result.map (\updated -> { state | typeDecl = Just updated })

                Nothing ->
                    Err "Missing type declaration"
    in
    case event of
        "exportAll" ->
            Ok { state | all = True }

        "export" ->
            Ok { state | exports = name :: state.exports }

        "name" ->
            Ok { state | name = name, params = [], arity = 0 }

        "param" ->
            Ok { state | params = name :: state.params }

        "arrow" ->
            Ok { state | arity = state.arity + 1 }

        "signature" ->
            Ok { state | signatures = ( state.name, state.arity ) :: state.signatures }

        "typeName" ->
            Ok { state | typeDecl = Just { name = name, pending = Nothing, variants = [] } }

        "variantName" ->
            updateType (\decl -> Ok { decl | pending = Just { name = name, hasPayload = False } })

        "variantPayload" ->
            updateType (\decl -> Ok { decl | pending = Maybe.map (\variant -> { variant | hasPayload = True }) decl.pending })

        "variantEnd" ->
            updateType
                (\decl ->
                    case decl.pending of
                        Just variant ->
                            Ok { decl | pending = Nothing, variants = variant :: decl.variants }

                        Nothing ->
                            Err "Missing constructor name"
                )

        "typeEnd" ->
            case state.typeDecl of
                Just decl ->
                    Ok { state | typeDecl = Nothing, customTypes = { name = decl.name, variants = List.reverse decl.variants } :: state.customTypes }

                Nothing ->
                    Err "Missing type declaration"

        "bodyStart" ->
            Ok { state | bodyStart = offset }

        "definition" ->
            case state.expressions of
                [ body ] ->
                    Ok { state | definitions = { name = state.name, params = List.reverse state.params, body = body } :: state.definitions, expressions = [] }

                _ ->
                    Err "Expected one function body"

        "integer" ->
            case String.toInt value of
                Just number ->
                    if number >= -2147483648 && number <= 2147483647 then
                        push token (IntLiteral number) state

                    else
                        Err "Integer literals must fit in a signed 32-bit Int"

                Nothing ->
                    Err "Invalid integer literal"

        "boolean" ->
            push token (BoolLiteral (value == "True")) state

        "reference" ->
            push token (Apply name []) state

        "callStart" ->
            Ok { state | calls = ( name, [] ) :: state.calls }

        "callArg" ->
            case ( state.calls, state.expressions ) of
                ( ( callee, args ) :: calls, arg :: rest ) ->
                    Ok { state | calls = ( callee, arg :: args ) :: calls, expressions = rest }

                _ ->
                    Err "Missing call argument"

        "callEnd" ->
            case state.calls of
                ( callee, args ) :: calls ->
                    push { start = callee.span.start, end = offset } (Apply callee (List.reverse args)) { state | calls = calls }

                [] ->
                    Err "Missing call target"

        "groupStart" ->
            Ok { state | groups = token.start :: state.groups }

        "groupEnd" ->
            case ( state.groups, state.expressions ) of
                ( start :: groups, expr :: rest ) ->
                    push { start = start, end = offset } expr.node { state | groups = groups, expressions = rest }

                _ ->
                    Err "Missing parenthesized expression"

        "ifStart" ->
            Ok { state | ifs = { start = token.start, column = layoutColumn source lines token.start, afterKeyword = offset, thenEnd = offset } :: state.ifs }

        "branchStart" ->
            updateIf (\layout -> { layout | afterKeyword = offset })

        "thenEnd" ->
            updateIf (\layout -> { layout | thenEnd = offset })

        "ifEnd" ->
            case ( state.ifs, state.expressions ) of
                ( layout :: ifs, no :: yes :: condition :: rest ) ->
                    push { start = layout.start, end = offset } (If condition yes no) { state | ifs = ifs, expressions = rest }

                _ ->
                    Err "Expected a condition and two branches"

        "letStart" ->
            let
                layout =
                    { start = token.start
                    , column = layoutColumn source lines token.start
                    , bindingColumn = 0
                    , valueStart = offset
                    , bindingEnd = offset
                    , afterIn = offset
                    , pending = Nothing
                    , params = []
                    , arity = 0
                    , signatures = []
                    , bindings = []
                    }
            in
            Ok { state | lets = layout :: state.lets }

        "localName" ->
            updateLet (\layout -> { layout | pending = Just name, params = [], arity = 0, bindingColumn = token.start - startOfLine lines token.start })

        "localArrow" ->
            updateLet (\layout -> { layout | arity = layout.arity + 1 })

        "localSignatureEnd" ->
            case state.lets of
                ({ pending } as layout) :: rest ->
                    case pending of
                        Just signatureName ->
                            Ok { state | lets = { layout | pending = Nothing, signatures = ( signatureName, layout.arity ) :: layout.signatures, bindingEnd = offset } :: rest }

                        Nothing ->
                            Err "Missing local annotation name"

                [] ->
                    Err "Missing let layout"

        "localParam" ->
            updateLet (\layout -> { layout | params = name :: layout.params })

        "localValueStart" ->
            updateLet (\layout -> { layout | valueStart = offset })

        "localValueEnd" ->
            case ( state.lets, state.expressions ) of
                ( layout :: lets, expr :: rest ) ->
                    case layout.pending of
                        Just bindingName ->
                            Ok
                                { state
                                    | lets = { layout | pending = Nothing, bindings = { name = bindingName, params = List.reverse layout.params, value = expr } :: layout.bindings, bindingEnd = offset } :: lets
                                    , expressions = rest
                                }

                        Nothing ->
                            Err "Missing local binding name"

                _ ->
                    Err "Missing local binding expression"

        "inStart" ->
            updateLet (\layout -> { layout | afterIn = offset })

        "letEnd" ->
            case ( state.lets, state.expressions ) of
                ( layout :: lets, body :: rest ) ->
                    push { start = layout.start, end = offset } (Let (List.reverse layout.signatures) (List.reverse layout.bindings) body) { state | lets = lets, expressions = rest }

                _ ->
                    Err "Missing let body"

        "caseStart" ->
            let
                layout =
                    { start = token.start
                    , column = layoutColumn source lines token.start
                    , afterOf = offset
                    , armColumn = 0
                    , bodyStart = offset
                    , armEnd = offset
                    , pending = Nothing
                    , field = NoField
                    , arms = []
                    }
            in
            Ok { state | cases = layout :: state.cases }

        "ofEnd" ->
            updateCase (\layout -> { layout | afterOf = offset })

        "armStart" ->
            updateCase (\layout -> { layout | pending = Just name, field = NoField, armColumn = token.start - startOfLine lines token.start })

        "armBinder" ->
            updateCase (\layout -> { layout | field = BindField name })

        "armIgnore" ->
            updateCase (\layout -> { layout | field = IgnoreField })

        "armBodyStart" ->
            updateCase (\layout -> { layout | bodyStart = offset })

        "armEnd" ->
            case ( state.cases, state.expressions ) of
                ( layout :: cases, body :: rest ) ->
                    case layout.pending of
                        Just constructor ->
                            Ok
                                { state
                                    | cases = { layout | pending = Nothing, arms = { constructor = constructor, field = layout.field, body = body } :: layout.arms, armEnd = offset } :: cases
                                    , expressions = rest
                                }

                        Nothing ->
                            Err "Missing constructor pattern"

                _ ->
                    Err "Missing case branch expression"

        "caseEnd" ->
            case ( state.cases, state.expressions ) of
                ( layout :: cases, subject :: rest ) ->
                    push { start = layout.start, end = offset } (Case subject (List.reverse layout.arms)) { state | cases = cases, expressions = rest }

                _ ->
                    Err "Missing case subject"

        "add" ->
            binary Add state

        "subtract" ->
            binary Subtract state

        "multiply" ->
            binary Multiply state

        "equal" ->
            binary Equal state

        "notEqual" ->
            binary NotEqual state

        "less" ->
            binary Less state

        "lessOrEqual" ->
            binary LessOrEqual state

        "greater" ->
            binary Greater state

        "greaterOrEqual" ->
            binary GreaterOrEqual state

        "expectedBody" ->
            Err "Expected a function body after '='"

        "expectedBodyIndent" ->
            Err "Indent a function body that starts on a new line"

        "expectedOperand" ->
            Err "Expected an expression after the operator"

        "expectedInt" ->
            Err "Only Int and Int -> Int signatures are supported"

        "expectedCondition" ->
            Err "Expected an expression after 'if'"

        "expectedThen" ->
            Err "Expected 'then' after the condition"

        "expectedElse" ->
            Err "Expected 'else' after the first branch"

        "expectedElseIndent" ->
            Err "Align 'else' with its 'if' line"

        "expectedBranch" ->
            Err "Expected a branch expression"

        "expectedBranchIndent" ->
            Err "Indent a branch that starts on a new line"

        "expectedLetIndent" ->
            Err "Indent a local binding below 'let'"

        "expectedBindingAlignment" ->
            Err "Start each local binding on its own line and align it with the first binding"

        "expectedBinding" ->
            Err "Expected a local declaration after 'let'"

        "expectedBindingEquals" ->
            Err "Expected '=' after the local name and parameters"

        "expectedLocalValueIndent" ->
            Err "Indent a local value that starts on a new line"

        "expectedLocalValue" ->
            Err "Expected an expression after '=' in the local binding"

        "expectedIn" ->
            Err "Expected 'in' after the local bindings"

        "expectedInAlignment" ->
            Err "Align 'in' with its 'let' line"

        "expectedLetBodyIndent" ->
            Err "Align or indent the expression after 'in'"

        "expectedLetBody" ->
            Err "Expected an expression after 'in'"

        "expectedTypeName" ->
            Err "Expected a capitalized custom type name"

        "expectedTypeEquals" ->
            Err "Expected '=' after the type name; type parameters are not supported"

        "expectedVariant" ->
            Err "Expected a capitalized constructor name"

        "unsupportedField" ->
            Err "A constructor can have at most one field of type Int"

        "expectedScrutinee" ->
            Err "Expected an expression after 'case'"

        "expectedOf" ->
            Err "Expected 'of' after the case subject"

        "expectedArmIndent" ->
            Err "Indent a pattern below 'case'"

        "expectedPattern" ->
            Err "Expected a constructor pattern"

        "expectedArmArrow" ->
            Err "Expected '->' after the constructor pattern"

        "expectedArmBodyIndent" ->
            Err "Indent the branch expression below its pattern"

        "expectedArmBody" ->
            Err "Expected a branch expression after '->'"

        "expectedLineEnd" ->
            Err "Unexpected token; expected the end of the declaration"

        "expectedDeclaration" ->
            Err "Expected a top-level function, Int signature, or custom type"

        _ ->
            Err ("Unknown grammar action: " ++ event)


push : Span -> Expression -> State -> Result String State
push span node state =
    Ok { state | expressions = { span = span, node = node } :: state.expressions }


binary : Operator -> State -> Result String State
binary operator state =
    case state.expressions of
        right :: left :: rest ->
            push { start = left.span.start, end = right.span.end } (Binary operator left right) { state | expressions = rest }

        _ ->
            Err "Missing operator operand"
