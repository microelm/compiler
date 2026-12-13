module MicroElm.Parser exposing (Binding, CaseArm, CustomType, Definition, Exports(..), Expr, Expression(..), Import, Name, Operator(..), Pattern(..), Source, Span, TypeAlias, TypeExposure, TypeRef(..), Variant, grammar, parse, parseCore, parseCoreData, parsePrelude, patternSpan)

import Array exposing (Array)
import Peg


{-| Half-open UTF-16 offsets into the original source, including for CRLF files.
-}
type alias Span =
    { start : Int, end : Int }


type alias Name =
    { text : String, span : Span }


type alias Source =
    { name : Name
    , imports : List Import
    , exports : Exports
    , exportedTypes : List TypeExposure
    , definitions : List Definition
    , signatures : List ( Name, List TypeRef )
    , customTypes : List CustomType
    , aliases : List TypeAlias
    , usesRecords : Bool
    , usesRows : Bool
    , recordKeys : List String
    , textLiterals : List String
    , tuples : List ( Name, Int )
    , usesLists : Bool
    , firstPipe : Maybe Span
    , consOperator : Maybe Name
    , fixities : List ( Name, Name )
    }


type alias Import =
    { name : Name, qualifier : Name, all : Bool, exposed : List Name, types : List TypeExposure }


type alias TypeExposure =
    { name : Name, open : Bool }


type alias CustomType =
    { name : Name, params : List Name, variants : List Variant }


type alias Variant =
    { name : Name, fields : List TypeRef }


type alias TypeAlias =
    { name : Name, params : List Name, body : TypeRef }


type TypeRef
    = TypeRef Name (List TypeRef)
    | RecordType Span (Maybe Name) (List ( Name, TypeRef ))
    | FunctionType Span (List TypeRef) TypeRef


type Exports
    = All
    | Only (List Name)


type alias Definition =
    { name : Name, params : List Name, body : Expr }


type alias Expr =
    { span : Span, node : Expression }


type Expression
    = IntLiteral Int
    | FloatLiteral String
    | BoolLiteral Bool
    | StringLiteral String
    | CharLiteral Char
    | Apply Name (List Expr)
    | Invoke Expr (List Expr)
    | Lambda Name (List Name) Expr
    | RecordExpr (Maybe Name) (List ( Name, Expr ))
    | FieldAccess Expr Name
    | Negate Expr
    | Binary Operator Expr Expr
    | Compose Bool Expr Expr
    | If Expr Expr Expr
    | Let (List ( Name, List TypeRef )) (List Binding) Expr
    | Case Expr (List CaseArm)


type alias CaseArm =
    { pattern : Pattern, body : Expr }


type Pattern
    = Match Name (List Pattern)
    | Bind Name
    | Alias Pattern Name
    | RecordPattern Span (List Name)
    | IntPattern Span Int
    | CharPattern Span Char
    | TextPattern Span String
    | BoolPattern Span Bool
    | Ignore Span


patternSpan : Pattern -> Span
patternSpan pattern =
    case pattern of
        Match name _ ->
            name.span

        Bind name ->
            name.span

        Alias inner name ->
            { start = (patternSpan inner).start, end = name.span.end }

        RecordPattern span _ ->
            span

        IntPattern span _ ->
            span

        CharPattern span _ ->
            span

        TextPattern span _ ->
            span

        BoolPattern span _ ->
            span

        Ignore span ->
            span


type alias Binding =
    { name : Name, params : List Name, pattern : Maybe Pattern, value : Expr }


type alias Parameter =
    { name : Name, pattern : Maybe Pattern }


type Operator
    = Add
    | Subtract
    | Multiply
    | Power
    | Divide
    | FloatDivide
    | Append
    | And
    | Or
    | Equal
    | NotEqual
    | Less
    | LessOrEqual
    | Greater
    | GreaterOrEqual


grammar : String
grammar =
    """
File          <- Gap Header Gap Import* Declaration* (!. / {expectedDeclaration})
Prelude       <- Gap ModuleHeader '(' Gap '..' Gap ')' Gap (PreludeImport Gap)* (!. / {unsupportedPreludeImport})
PreludeImport <- 'import' Gap1 <Upper> {importModule} (Gap1 'exposing' Gap '(' Gap (BasicsExposure / ListExposure / CharExposure / OpenType) Gap ')' / {qualifiedImport}) H LineComment? (Eol / !.)
BasicsExposure <- '..' {basicsImport}
ListExposure  <- 'List' Gap ',' Gap '(' Gap '::' Gap ')' {listImport}
CharExposure  <- 'Char' !IdentTail {charImport}
OpenType      <- <Upper> {openType} AllConstructors
AllConstructors <- Gap '(' Gap '..' Gap ')'
CoreData      <- Gap 'module' Gap1 <Upper> {coreName} Gap1 'exposing' Gap '(' Gap <Upper> {coreName} AllConstructors Gap ')' Gap CustomType Gap !.
Header        <- 'module' Gap1 <ModuleName> {moduleName} Gap1 'exposing' Gap '(' Gap Exports Gap ')'
ModuleHeader  <- 'module' Gap1 ModuleName Gap1 'exposing' Gap
ModuleName    <- Upper ('.' Upper)*
Import        <- 'import' H1 <ModuleName> {importName} (H1 'as' H1 <Upper> {importAlias})? (H1 'exposing' !IdentTail Gap '(' Gap ('..' {importAll} / ImportedItem (Gap ',' Gap ImportedItem)*) Gap ')')? H LineComment? (Eol / !. / {expectedImportEnd}) Gap
ImportedItem  <- <Name> {importValue} / <PackageOp> {importValue} / '(' Gap <'::'> {importValue} Gap ')' / <Upper> {importType} (AllConstructors {importConstructors})? / {expectedImportedItem}
Exports       <- '..' {exportAll} / Export (Gap ',' Gap Export)*
Export        <- <Name> {export} / <PackageOp> {export} / <Upper> {exportType} (AllConstructors {exportConstructors})?
Declaration   <- &{topLevel} (TypeAlias / CustomType / CoreInfix / PackageInfix / Signature / Definition) H LineComment? (Eol / !. / {expectedLineEnd}) Gap
PackageOp     <- '(|=)' / '(|.)'
PackageInfix  <- 'infix' H1 'left' H1 ('5' H1 '(|=)' H '=' H <'keeper'> !IdentTail {keeperFixity} / '6' H1 '(|.)' H '=' H <'ignorer'> !IdentTail {ignorerFixity})
CoreInfix     <- &{trusted} 'infix' H1 'right' H1 '5' H1 '(::)' H '=' H <Name> {consOperator}
CustomType    <- 'type' !IdentTail H1 (<Upper> {typeName} / {expectedTypeName}) (H1 <Name> {typeParam})* Gap ('=' / {expectedTypeEquals}) Gap Variant (Gap '|' Gap Variant)* {typeEnd}
TypeAlias     <- 'type' H1 'alias' H1 <Upper> {typeName} (H1 <Name> {typeParam})* Gap '=' Gap (ArrowType / {expectedAliasType}) {aliasEnd}
Variant       <- (<ConstructorName> {variantName} / {expectedVariant}) (H1 TypeAtom {variantField})* {variantEnd}
Signature     <- <Name> {name} Gap ':' Gap TopType (Gap '->' Gap TopType)* {signature}
TopType       <- (TypeExpr / {expectedSignatureType}) {topType}
Definition    <- <Name> {name} (H1 Parameter)* Gap '=' {bodyStart} Gap (&{bodyIndent} / {expectedBodyIndent}) (Expr / {expectedBody}) {definition}
Parameter     <- <Name> {param} / <'_'> !IdentTail {ignoredParam} / Destructured {patternParam}
Destructured  <- {patternArgumentStart} (UnitToken {unitPattern} / '(' Gap Pattern Gap PatternTuple? ')' / RecordPattern)
Expr          <- Case / If / Let / Lambda / Pipe
Pipe          <- {pipeStart} LogicalOr (RightPipe / LeftPipes)? {pipeEnd}
LeftPipes     <- LeftStep+ (&RightPipeOp {mixedPipes})?
LeftStep      <- LeftPipeOp Gap (LogicalOr / {expectedPipeOperand}) {pipeForward}
RightPipe     <- RightPipeOp Gap (Case / If / Let / Lambda / RightOperand / {expectedPipeOperand}) {pipeBackward}
RightOperand  <- {pipeStart} LogicalOr (RightPipe / (&LeftPipeOp {mixedPipes}))? {pipeEnd}
LeftPipeOp    <- H '|>' / Gap &{pipeIndent} '|>'
RightPipeOp   <- H '<|' / Gap &{pipeIndent} '<|'
Lambda        <- <'\\\\'> {lambdaStart} H (LambdaParam / {expectedLambdaParam}) (H1 LambdaParam)* H ('->' / {expectedLambdaArrow}) Gap (Expr / {expectedLambdaBody}) {lambdaEnd}
LambdaParam   <- <Name> {lambdaParam} / <'_'> !IdentTail {ignoredLambdaParam} / Destructured {lambdaPattern}
Case          <- <'case'> !IdentTail {caseStart} Gap (Expr / {expectedScrutinee}) Gap ('of' !IdentTail / {expectedOf}) {ofEnd} Gap (&{firstArmIndent} / {expectedArmIndent}) CaseArm (Gap &{nextArmIndent} &PatternHead CaseArm)* {caseEnd}
CaseArm       <- {armStart} (Pattern / {expectedPattern}) H ('->' / {expectedArmArrow}) {armBodyStart} Gap (&{armBodyIndent} / {expectedArmBodyIndent}) (Expr / {expectedArmBody}) {armEnd}
Pattern       <- ConsPattern (H1 'as' !IdentTail (H1 <Name> {patternAlias} / {expectedPatternAlias}))?
ConsPattern   <- ConstructorPattern (H '::' H (ConsPattern / {expectedListPattern}) {patternCons})?
ConstructorPattern <- <ConstructorRef> {patternStart} (H1 PatternAtom {patternField})* {patternEnd} / PatternAtom
PatternAtom   <- UnitToken {unitPattern} / '(' Gap Pattern Gap PatternTuple? ')' / ListPattern / RecordPattern / TextToken {patternText} / CharacterToken {patternCharacter} / <'-'? IntegerDigits> {patternInteger} / <BooleanLiteral> {patternBoolean} / <ConstructorRef> {patternLeaf} / <Name> {patternBind} / <'_'> !IdentTail {patternIgnore}
PatternTuple  <- ',' Gap (Pattern / {expectedTuplePattern}) Gap (',' Gap (Pattern / {expectedTuplePattern}) Gap {patternTriple} / {patternPair}) TupleEnd
ListPattern   <- <'[' Gap ']'> {emptyPatternList} / '[' Gap (ListPatternItems / {expectedListPattern}) ']'
ListPatternItems <- Pattern Gap (',' Gap (ListPatternItems / {expectedListPattern}) / {patternListEnd}) {patternCons}
RecordPattern <- <'{'> {recordPatternStart} Gap RecordPatField (',' Gap RecordPatField)* '}' {recordPatternEnd}
RecordPatField <- <Name> {recordPatternField} Gap
PatternHead   <- BooleanLiteral / ConstructorRef / Name / '_' / '(' / '[' / '{' / '"' / "'" / '-' / [0-9]
If            <- <'if'> !IdentTail {ifStart} Gap (Expr / {expectedCondition}) Gap ('then' !IdentTail / {expectedThen}) Branch {thenEnd} Gap (&('else' !IdentTail) / {expectedElse}) (&{elseIndent} / {expectedElseIndent}) 'else' Branch {ifEnd}
Branch        <- {branchStart} Gap (&{branchIndent} / {expectedBranchIndent}) (Expr / {expectedBranch})
Let           <- <'let'> !IdentTail {letStart} Gap (&{firstBindingIndent} / {expectedLetIndent}) LocalEntry (Gap &(Name / '(' / '{' / '_') (&{nextBindingIndent} / {expectedBindingAlignment}) LocalEntry)* Gap (&InKeyword / {expectedIn}) (&{inIndent} / {expectedInAlignment}) InKeyword {inStart} Gap (&{letBodyIndent} / {expectedLetBodyIndent}) (Expr / {expectedLetBody}) {letEnd}
LocalEntry    <- LocalSignature / LocalBinding
LocalSignature <- <Name> {localName} H ':' H LocalType (H '->' H LocalType)* {localSignatureEnd}
LocalType     <- (TypeExpr / {expectedSignatureType}) {localType}
TypeExpr      <- TypeAtom {typeRefStart} (H1 TypeAtom {typeArg})* {typeRefEnd}
ArrowType     <- TypeExpr (Gap '->' {typeRefStart} Gap ArrowPart (Gap '->' Gap ArrowPart)* {arrowEnd})?
ArrowPart     <- (TypeExpr / {expectedSignatureType}) {typeArg}
TypeAtom      <- UnitToken {unitType} / '(' Gap ArrowType Gap TypeTuple? ')' / RecordType / <(ModuleName / Name)> {simpleType}
RecordType    <- <'{'> {recordTypeStart} Gap (<Name> Gap '|' {rowBase} Gap)? (TypeField (',' Gap TypeField)*)? '}' {recordTypeEnd}
TypeField     <- <Name> {fieldName} Gap ':' Gap ArrowType {typeField} Gap
TypeTuple     <- ',' Gap (ArrowType / {expectedTupleType}) Gap (',' Gap (ArrowType / {expectedTupleType}) Gap {typeTriple} / {typePair}) TupleEnd
LocalBinding  <- (<Name> {localName} (H1 LocalParam)* / (Destructured / {patternArgumentStart} <'_'> !IdentTail {patternIgnore}) {localPattern} / {expectedBinding}) H ('=' !'=' / {expectedBindingEquals}) {localValueStart} Gap (&{localValueIndent} / {expectedLocalValueIndent}) (Expr / {expectedLocalValue}) {localValueEnd}
LocalParam    <- <Name> {localParam} / <'_'> !IdentTail {ignoredLocalParam} / Destructured {localParamPattern}
InKeyword     <- 'in' !IdentTail
LogicalOr     <- LogicalAnd (OrOp H (LogicalOr / {expectedOperand}) {logicalOr})?
LogicalAnd    <- Comparison (AndOp H (LogicalAnd / {expectedOperand}) {logicalAnd})?
OrOp          <- H '||' / Gap &{logicalIndent} '||'
AndOp         <- H '&&' / Gap &{logicalIndent} '&&'
Comparison    <- AppendOrCons (H ( '==' H Compared {equal} / '/=' H Compared {notEqual} / '<=' H Compared {lessOrEqual} / '>=' H Compared {greaterOrEqual} / '<' !('|' / '<') H Compared {less} / '>' !'>' H Compared {greater} ))?
Compared      <- AppendOrCons / {expectedOperand}
AppendOrCons  <- Sum ((OperatorGap '|=' OperatorGap (Sum / {expectedOperand}) {keeper})+ / ConsOp Gap (AppendOrCons / {expectedListExpr}) {exprCons} / AppendOp Gap (AppendOrCons / {expectedOperand}) {append})?
ConsOp        <- H '::' / Gap &{pipeIndent} '::'
AppendOp      <- H '++' / Gap &{pipeIndent} '++'
OperatorGap   <- H (LineComment? Eol Gap &{operatorIndent})?
Sum           <- Product (OperatorGap ('|.' OperatorGap (Product / {expectedOperand}) {ignorer} / '+' !'+' OperatorGap (Product / {expectedOperand}) {add} / '-' !'-' OperatorGap (Product / {expectedOperand}) {subtract}))*
Product       <- Power (OperatorGap ('*' OperatorGap (Power / {expectedOperand}) {multiply} / '//' OperatorGap (Power / {expectedOperand}) {divide} / '/' ![=/] OperatorGap (Power / {expectedOperand}) {floatDivide}))*
Power         <- Composition (OperatorGap '^' OperatorGap (Power / {expectedOperand}) {power})?
Composition   <- Value (ComposeForward / (ComposeLeftOp Gap (Value / {expectedOperand}) {composeBackward})+)?
ComposeForward <- ComposeRightOp Gap (Value / {expectedOperand}) ComposeForward? {composeForward}
ComposeLeftOp <- H '<<' / Gap &{pipeIndent} '<<'
ComposeRightOp <- H '>>' / Gap &{pipeIndent} '>>'
Value         <- Application / Negative / Atom
Negative      <- NegativeLiteral / '-' Atom {negate}
NegativeLiteral <- <'-' FloatDigits> {float} / <'-' IntegerDigits> {integer}
FloatDigits   <- ('0' / [1-9] [0-9]*) ('.' [0-9]+ Exponent? / Exponent)
Exponent      <- [eE] ('+' / '-')? [0-9]+
IntegerDigits <- '0x' [0-9A-Fa-f]+ / !'0x' [0-9]+
Qualified     <- ModuleName '.' Name
Application   <- (NamedCallee / DynamicCallee {valueCallStart}) (Gap1 &{callArgIndent} (Negative / Atom) {callArg})* {callEnd}
NamedCallee   <- (<(Qualified / Name / ConstructorRef)> !'.' / <('.' Name / OperatorRef)>) {callStart}
OperatorRef   <- PackageOp / '(+)' / '(-)' / '(*)' / '(/)' / '(//)' / '(^)' / '(==)' / '(/=)' / '(<)' / '(>)' / '(<=)' / '(>=)' / '(&&)' / '(||)' / '(++)' / '(::)' / '(|>)' / '(<|)' / '(>>)' / '(<<)'
DynamicCallee <- Group FieldSuffix* / <(Qualified / Name)> {reference} FieldSuffix+
Atom          <- Primary FieldSuffix*
FieldSuffix   <- '.' <Name> {fieldAccess}
Primary       <- UnitToken {unitReference} / <OperatorRef> {reference} / Group / ListExpr / RecordExpr / TextLiteral / CharacterLiteral / <FloatDigits> {float} / <IntegerDigits> {integer} / <BooleanLiteral> {boolean} / <(Qualified / Name / ConstructorRef / '.' Name)> {reference}
UnitToken     <- <'(' Gap ')'>
BooleanLiteral <- ('True' / 'False') !IdentTail
TripleQuote   <- '\"\"\"'
TextLiteral   <- <TripleQuote (Escape / !(TripleQuote / '\\\\') .)* TripleQuote> {multilineString} / TextToken {string} / &'"' {invalidString}
TextToken     <- !TripleQuote <'"' (Escape / !('"' / '\\\\' / Eol) .)* '"'>
CharacterLiteral <- CharacterToken {character} / &"'" {invalidChar}
CharacterToken <- <"'" (Escape / !("'" / '\\\\' / Eol) .)* "'">
Escape        <- '\\\\' !Eol .
RecordExpr    <- <'{'> {recordStart} Gap ((<Name> {updateBase} Gap '|' Gap) RecordFields / RecordFields?) '}' {recordEnd}
RecordFields  <- ExprField (',' Gap ExprField)*
ExprField     <- <Name> {fieldName} Gap '=' Gap Expr {exprField} Gap
Group         <- <'('> {groupStart} Gap Expr Gap ExprTuple? ')' {groupEnd}
ExprTuple     <- ',' Gap (Expr / {expectedTupleExpr}) Gap (',' Gap (Expr / {expectedTupleExpr}) Gap {exprTriple} / {exprPair}) TupleEnd
TupleEnd      <- (&',' {tupleTooWide}) / !','
ListExpr      <- <'['> {groupStart} Gap (ListExprItems / {exprListEnd}) ']' {groupEnd}
ListExprItems <- Expr Gap (',' Gap (ListExprItems / {expectedListExpr}) / {exprListEnd}) {exprListCons}
Name          <- !Keyword [a-z] IdentTail*
Keyword       <- ('if' / 'then' / 'else' / 'let' / 'in' / 'case' / 'of' / 'module' / 'import' / 'exposing' / 'type' / 'port' / 'as') !IdentTail
Upper         <- [A-Z] IdentTail*
ConstructorRef <- !(('True' / 'False') !IdentTail) ModuleName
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
    , pendingPattern : Maybe Pattern
    , params : List Parameter
    , signatureTypes : List TypeRef
    , signatures : List ( Name, List TypeRef )
    , bindings : List Binding
    }


type alias CaseLayout =
    { start : Int
    , column : Int
    , afterOf : Int
    , armColumn : Int
    , bodyStart : Int
    , armEnd : Int
    , arms : List CaseArm
    }


type alias TypeDecl =
    { name : Name, params : List Name, pending : Maybe Variant, variants : List Variant }


type alias RecordFrame a =
    { start : Int, base : Maybe Name, fields : List ( Name, a ) }


type alias State =
    { all : Bool
    , moduleName : Name
    , imports : List Import
    , exports : List Name
    , exportedTypes : List TypeExposure
    , definitions : List Definition
    , signatures : List ( Name, List TypeRef )
    , name : Name
    , params : List Parameter
    , signatureTypes : List TypeRef
    , expressions : List Expr
    , calls : List ( Expr, List Expr )
    , argumentFloors : List Int
    , pipeColumns : List Int
    , firstPipe : Maybe Span
    , lambdas : List ( Name, List Parameter )
    , groups : List Int
    , ifs : List IfLayout
    , lets : List LetLayout
    , cases : List CaseLayout
    , patterns : List Pattern
    , patternArguments : List Int
    , patternFrames : List ( Name, List Pattern )
    , recordPattern : Maybe ( Int, List Name )
    , typeDecl : Maybe TypeDecl
    , types : List TypeRef
    , typeFrames : List ( TypeRef, List TypeRef )
    , aliases : List TypeAlias
    , usesRecords : Bool
    , usesRows : Bool
    , recordKeys : List String
    , textLiterals : List String
    , recordTypes : List (RecordFrame TypeRef)
    , records : List (RecordFrame Expr)
    , fieldNames : List Name
    , customTypes : List CustomType
    , tuples : List ( Name, Int )
    , usesLists : Bool
    , consOperator : Maybe Name
    , fixities : List ( Name, Name )
    , trusted : Bool
    , bodyStart : Int
    }


initial : State
initial =
    { all = False
    , moduleName = { text = "", span = { start = 0, end = 0 } }
    , imports = []
    , exports = []
    , exportedTypes = []
    , definitions = []
    , signatures = []
    , name = { text = "", span = { start = 0, end = 0 } }
    , params = []
    , signatureTypes = []
    , expressions = []
    , calls = []
    , argumentFloors = []
    , pipeColumns = []
    , firstPipe = Nothing
    , lambdas = []
    , groups = []
    , ifs = []
    , lets = []
    , cases = []
    , patterns = []
    , patternArguments = []
    , patternFrames = []
    , recordPattern = Nothing
    , typeDecl = Nothing
    , types = []
    , typeFrames = []
    , aliases = []
    , usesRecords = False
    , usesRows = False
    , recordKeys = []
    , textLiterals = []
    , recordTypes = []
    , records = []
    , fieldNames = []
    , customTypes = []
    , tuples = []
    , usesLists = False
    , consOperator = Nothing
    , fixities = []
    , trusted = False
    , bodyStart = 0
    }


rules : Result Peg.Error Peg.Grammar
rules =
    Peg.fromString grammar


rulesFrom : String -> Result Peg.Error Peg.Grammar
rulesFrom entry =
    rules
        |> Result.map
            (\parsed -> List.filter (\rule -> Tuple.first rule == entry) parsed ++ List.filter (\rule -> Tuple.first rule /= entry) parsed)


parsePrelude : String -> Result Peg.Error (List String)
parsePrelude source =
    let
        importModule event value ( current, imported ) =
            let
                addImport =
                    if List.any (\existing -> current == existing) imported then
                        Err ("Duplicate import: " ++ current)

                    else
                        Ok ( current, current :: imported )
            in
            case event of
                "importModule" ->
                    Ok ( value, imported )

                "qualifiedImport" ->
                    if current == "Tuple" || current == "String" then
                        addImport

                    else
                        Err "Only Tuple and String can be qualified-only in the prelude"

                "basicsImport" ->
                    if current == "Basics" then
                        addImport

                    else
                        Err "Only Basics can expose (..) in the prelude"

                "listImport" ->
                    if current == "List" then
                        addImport

                    else
                        Err "Only List exposes List and (::)"

                "charImport" ->
                    if current == "Char" then
                        addImport

                    else
                        Err "Only Char exposes Char by default"

                "openType" ->
                    if current == value && current /= "List" && current /= "Basics" then
                        addImport

                    else
                        Err "A data import must expose the type named after its module; List exposes (List, (::))"

                _ ->
                    Err "Expected a default import such as 'import Maybe exposing (Maybe(..))'"
    in
    rulesFrom "Prelude"
        |> Result.andThen (\preludeRules -> Peg.parse preludeRules ( "", [] ) importModule (\_ _ state -> ( False, state )) source)
        |> Result.map (Tuple.second >> List.reverse)


parseCoreData : String -> String -> Result Peg.Error CustomType
parseCoreData moduleName source =
    let
        lines =
            lineStarts source

        coreAction event value offset state =
            if event == "coreName" then
                if value == moduleName then
                    Ok state

                else
                    Err ("Expected " ++ moduleName ++ ", got " ++ value)

            else
                action source lines event value offset state
    in
    rulesFrom "CoreData"
        |> Result.andThen (\dataRules -> Peg.parseLocated dataRules initial coreAction (predicate lines) source)
        |> Result.andThen
            (\state ->
                case state.customTypes of
                    [ decl ] ->
                        if decl.name.text == moduleName then
                            Ok decl

                        else
                            Err { position = decl.name.span.start, message = "Define the exported type " ++ moduleName }

                    _ ->
                        Err { position = 0, message = "Expected one exported custom type" }
            )


parse : String -> Result Peg.Error Source
parse =
    parseWithTrust False


parseCore : String -> Result Peg.Error Source
parseCore =
    parseWithTrust True


parseWithTrust : Bool -> String -> Result Peg.Error Source
parseWithTrust trusted source =
    let
        lines =
            lineStarts source
    in
    rules
        |> Result.andThen (\parsedRules -> Peg.parseLocated parsedRules { initial | trusted = trusted } (action source lines) (predicate lines) source)
        |> Result.map
            (\state ->
                { name = state.moduleName
                , imports = List.reverse state.imports
                , exports =
                    if state.all then
                        All

                    else
                        Only (List.reverse state.exports)
                , exportedTypes = List.reverse state.exportedTypes
                , definitions = List.reverse state.definitions
                , signatures = List.reverse state.signatures
                , customTypes = List.reverse state.customTypes
                , tuples = List.reverse state.tuples
                , aliases = List.reverse state.aliases
                , usesRecords = state.usesRecords
                , usesRows = state.usesRows
                , recordKeys = state.recordKeys
                , textLiterals = state.textLiterals
                , usesLists = state.usesLists
                , firstPipe = state.firstPipe
                , consOperator = state.consOperator
                , fixities = state.fixities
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

        "trusted" ->
            state.trusted

        "bodyIndent" ->
            onSameLine state.bodyStart || column > 0

        "pipeIndent" ->
            within state.pipeColumns (\base -> column > base)

        "logicalIndent" ->
            column > 0 && within state.pipeColumns (\base -> column >= base)

        "operatorIndent" ->
            column > (List.head state.argumentFloors |> Maybe.withDefault 0)

        "callArgIndent" ->
            within state.calls
                (\( callee, args ) ->
                    let
                        previousEnd =
                            List.head args |> Maybe.map (.span >> .end) |> Maybe.withDefault callee.span.end

                        -- Use the enclosing sibling column, not the callee's column.
                        floorColumn =
                            List.head state.argumentFloors |> Maybe.withDefault 0
                    in
                    onSameLine previousEnd || column > floorColumn
                )

        "branchIndent" ->
            within state.ifs (\layout -> onSameLine layout.afterKeyword || column > layout.column)

        "elseIndent" ->
            within state.ifs
                (\layout ->
                    let
                        ifLine =
                            startOfLine lines layout.start
                    in
                    onSameLine layout.thenEnd
                        || column == layout.column
                        || (startOfLine lines layout.afterKeyword > ifLine
                                && column == layout.afterKeyword - startOfLine lines layout.afterKeyword - 4
                           )
                        || (column == layout.start - ifLine
                                && within state.groups (\start -> start < layout.start)
                           )
                )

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

        -- Unannotated top-level helpers may acquire row constraints during
        -- inference. Reserve only the keys they can project, not every literal.
        projected : String -> State -> State
        projected field next =
            case state.signatures of
                ( annotated, _ ) :: _ ->
                    if annotated.text == state.name.text then
                        next

                    else
                        { next | usesRows = True, recordKeys = field :: next.recordKeys }

                [] ->
                    { next | usesRows = True, recordKeys = field :: next.recordKeys }

        -- Give the core list constructors the same private names used by list syntax.
        usesImplicit qualifier =
            not (List.any (\item -> item.qualifier.text == qualifier) state.imports)

        requiresList =
            (String.startsWith "List." value && usesImplicit "List")
                || ((value == "String.toList" || value == "String.indexes") && usesImplicit "String")

        unitName =
            { name | text = "()" }

        constructorName =
            if state.trusted && value == "Nil" then
                { name | text = "[]" }

            else if state.trusted && value == "Cons" then
                { name | text = "::" }

            else
                name

        updateIf : (IfLayout -> IfLayout) -> Result String State
        updateIf update =
            case state.ifs of
                layout :: rest ->
                    Ok { state | ifs = update layout :: rest }

                [] ->
                    Err "Missing if layout"

        updateLet : (LetLayout -> LetLayout) -> Result String State
        updateLet update =
            case state.lets of
                layout :: rest ->
                    Ok { state | lets = update layout :: rest }

                [] ->
                    Err "Missing let layout"

        updateCase : (CaseLayout -> CaseLayout) -> Result String State
        updateCase update =
            case state.cases of
                layout :: rest ->
                    Ok { state | cases = update layout :: rest }

                [] ->
                    Err "Missing case layout"

        updateType : (TypeDecl -> Result String TypeDecl) -> Result String State
        updateType update =
            case state.typeDecl of
                Just decl ->
                    update decl |> Result.map (\updated -> { state | typeDecl = Just updated })

                Nothing ->
                    Err "Missing type declaration"

        popType : (TypeRef -> Result String State) -> Result String State
        popType consume =
            case state.types of
                ref :: rest ->
                    consume ref |> Result.map (\updated -> { updated | types = rest })

                [] ->
                    Err "Missing type expression"

        recordFrame =
            { start = token.start, base = Nothing, fields = [] }

        patterned : (Parameter -> State -> Result String State) -> Result String State
        patterned consume =
            case ( state.patterns, state.patternArguments ) of
                ( pattern :: rest, start :: starts ) ->
                    consume
                        { name = hiddenName "$pattern" { start = start, end = offset }, pattern = Just pattern }
                        { state | patterns = rest, patternArguments = starts }

                _ ->
                    Err "Missing destructuring pattern"

        named =
            { name = name, pattern = Nothing }

        fixity operator =
            if not (List.member state.moduleName.text [ "Parser", "Parser.Advanced" ]) then
                Err "Infix declarations are restricted to supported packages"

            else if List.any (\( symbol, _ ) -> symbol.text == operator) state.fixities then
                Err ("Duplicate infix declaration for " ++ operator)

            else
                Ok { state | fixities = ( { name | text = operator }, name ) :: state.fixities }

        packageCall operator =
            binaryNode
                (\left right ->
                    Apply { text = operator, span = { start = left.span.end, end = right.span.start } } [ left, right ]
                )
                state

        addLambdaParam : Parameter -> State -> Result String State
        addLambdaParam parameter current =
            case current.lambdas of
                ( marker, params ) :: rest ->
                    Ok { current | lambdas = ( marker, parameter :: params ) :: rest }

                [] ->
                    Err "Missing lambda"

        addLocalParam : Parameter -> State -> Result String State
        addLocalParam parameter current =
            case current.lets of
                layout :: rest ->
                    Ok { current | lets = { layout | params = parameter :: layout.params } :: rest }

                [] ->
                    Err "Missing let layout"
    in
    case event of
        "moduleName" ->
            Ok { state | moduleName = name }

        "importName" ->
            Ok { state | imports = { name = name, qualifier = name, all = False, exposed = [], types = [] } :: state.imports }

        "importAlias" ->
            case state.imports of
                entry :: rest ->
                    Ok { state | imports = { entry | qualifier = name } :: rest }

                [] ->
                    Err "Missing import module name"

        "importAll" ->
            case state.imports of
                entry :: rest ->
                    Ok { state | imports = { entry | all = True } :: rest }

                [] ->
                    Err "Missing import module name"

        "importValue" ->
            case state.imports of
                entry :: rest ->
                    Ok { state | imports = { entry | exposed = name :: entry.exposed } :: rest }

                [] ->
                    Err "Missing import module name"

        "importType" ->
            case state.imports of
                entry :: rest ->
                    Ok { state | imports = { entry | types = { name = name, open = False } :: entry.types } :: rest }

                [] ->
                    Err "Missing import module name"

        "importConstructors" ->
            case state.imports of
                ({ types } as entry) :: rest ->
                    case types of
                        item :: others ->
                            Ok { state | imports = { entry | types = { item | open = True } :: others } :: rest }

                        [] ->
                            Err "Missing imported type"

                [] ->
                    Err "Missing import module name"

        "exportType" ->
            Ok { state | exportedTypes = { name = name, open = False } :: state.exportedTypes }

        "exportConstructors" ->
            case state.exportedTypes of
                item :: rest ->
                    Ok { state | exportedTypes = { item | open = True } :: rest }

                [] ->
                    Err "Missing exported type"

        "expectedImportedItem" ->
            Err "Expected a selected value or type name"

        "expectedImportEnd" ->
            Err "Expected the end of the import"

        "exportAll" ->
            Ok { state | all = True }

        "export" ->
            Ok { state | exports = name :: state.exports }

        "keeperFixity" ->
            fixity "(|=)"

        "ignorerFixity" ->
            fixity "(|.)"

        "consOperator" ->
            if state.consOperator == Nothing then
                Ok { state | consOperator = Just name }

            else
                Err "Duplicate core declaration for (::)"

        "name" ->
            Ok { state | name = name, params = [], signatureTypes = [] }

        "param" ->
            Ok { state | params = named :: state.params }

        "ignoredParam" ->
            Ok { state | params = { name = hiddenName "$ignore" token, pattern = Nothing } :: state.params }

        "patternArgumentStart" ->
            Ok { state | patternArguments = offset :: state.patternArguments }

        "patternParam" ->
            patterned (\parameter current -> Ok { current | params = parameter :: current.params })

        "unitType" ->
            Ok { state | types = TypeRef unitName [] :: state.types }

        "simpleType" ->
            Ok { state | types = TypeRef name [] :: state.types, usesLists = state.usesLists || value == "List" }

        "typeRefStart" ->
            popType (\ref -> Ok { state | typeFrames = ( ref, [] ) :: state.typeFrames })

        "typeArg" ->
            case state.typeFrames of
                ( ref, args ) :: rest ->
                    popType (\arg -> Ok { state | typeFrames = ( ref, arg :: args ) :: rest })

                [] ->
                    Err "Missing type application"

        "typeRefEnd" ->
            case state.typeFrames of
                ( TypeRef head previous, args ) :: rest ->
                    Ok { state | typeFrames = rest, types = TypeRef head (previous ++ List.reverse args) :: state.types }

                ( ref, [] ) :: rest ->
                    Ok { state | typeFrames = rest, types = ref :: state.types }

                ( RecordType _ _ _, _ ) :: _ ->
                    Err "A record type cannot take type arguments"

                ( FunctionType _ _ _, _ ) :: _ ->
                    Err "A function type cannot take type arguments"

                [] ->
                    Err "Missing type application"

        "arrowEnd" ->
            case state.typeFrames of
                ( first, result :: params ) :: rest ->
                    let
                        span =
                            { start = (typeSpan first).start, end = offset }
                    in
                    Ok { state | typeFrames = rest, types = FunctionType span (first :: List.reverse params) result :: state.types }

                _ ->
                    Err "Missing function type"

        "fieldName" ->
            Ok { state | fieldNames = name :: state.fieldNames }

        "recordTypeStart" ->
            Ok { state | recordTypes = recordFrame :: state.recordTypes, usesRecords = True }

        "rowBase" ->
            case state.recordTypes of
                frame :: rest ->
                    Ok { state | recordTypes = { frame | base = Just name } :: rest, usesRows = True }

                [] ->
                    Err "Missing extensible record"

        "typeField" ->
            case ( state.recordTypes, state.fieldNames ) of
                ( frame :: frames, field :: names ) ->
                    popType
                        (\ref ->
                            Ok
                                { state
                                    | recordTypes = { frame | fields = ( field, ref ) :: frame.fields } :: frames
                                    , fieldNames = names
                                    , recordKeys =
                                        case frame.base of
                                            Just _ ->
                                                field.text :: state.recordKeys

                                            Nothing ->
                                                state.recordKeys
                                }
                        )

                _ ->
                    Err "Missing record type field"

        "recordTypeEnd" ->
            case state.recordTypes of
                frame :: rest ->
                    Ok { state | recordTypes = rest, types = RecordType { start = frame.start, end = offset } frame.base (List.reverse frame.fields) :: state.types }

                [] ->
                    Err "Missing record type"

        "aliasEnd" ->
            case ( state.typeDecl, state.types ) of
                ( Just decl, body :: rest ) ->
                    Ok { state | typeDecl = Nothing, types = rest, aliases = { name = decl.name, params = List.reverse decl.params, body = body } :: state.aliases }

                _ ->
                    Err "Missing type alias body"

        "expectedAliasType" ->
            Err "Expected a type after '=' in the alias"

        "typePair" ->
            finishTypeTuple 2 offset state

        "typeTriple" ->
            finishTypeTuple 3 offset state

        "topType" ->
            popType (\ref -> Ok { state | signatureTypes = ref :: state.signatureTypes })

        "signature" ->
            Ok { state | signatures = ( state.name, List.reverse state.signatureTypes ) :: state.signatures }

        "typeName" ->
            Ok { state | typeDecl = Just { name = name, params = [], pending = Nothing, variants = [] } }

        "typeParam" ->
            updateType (\decl -> Ok { decl | params = name :: decl.params })

        "variantName" ->
            updateType (\decl -> Ok { decl | pending = Just { name = constructorName, fields = [] } })

        "variantField" ->
            popType (\ref -> updateType (\decl -> Ok { decl | pending = Maybe.map (\variant -> { variant | fields = ref :: variant.fields }) decl.pending }))

        "variantEnd" ->
            updateType
                (\decl ->
                    case decl.pending of
                        Just variant ->
                            Ok { decl | pending = Nothing, variants = { variant | fields = List.reverse variant.fields } :: decl.variants }

                        Nothing ->
                            Err "Missing constructor name"
                )

        "typeEnd" ->
            case state.typeDecl of
                Just decl ->
                    Ok { state | typeDecl = Nothing, customTypes = { name = decl.name, params = List.reverse decl.params, variants = List.reverse decl.variants } :: state.customTypes }

                Nothing ->
                    Err "Missing type declaration"

        "bodyStart" ->
            Ok { state | bodyStart = offset }

        "definition" ->
            case state.expressions of
                [ body ] ->
                    let
                        ( params, expanded ) =
                            case ( state.params, body.node, state.signatures ) of
                                ( [], Lambda _ names inner, ( annotated, [ _ ] ) :: _ ) ->
                                    if annotated.text == state.name.text then
                                        ( [], body )

                                    else
                                        ( names, inner )

                                ( [], Lambda _ names inner, _ ) ->
                                    ( names, inner )

                                _ ->
                                    expandParameters (List.reverse state.params) body
                    in
                    Ok { state | definitions = { name = state.name, params = params, body = expanded } :: state.definitions, expressions = [] }

                _ ->
                    Err "Expected one function body"

        "float" ->
            push token (FloatLiteral value) state

        "integer" ->
            parseInteger value |> Result.andThen (\number -> push token (IntLiteral number) state)

        "patternInteger" ->
            parseInteger value |> Result.map (\number -> { state | patterns = IntPattern token number :: state.patterns })

        "patternBoolean" ->
            Ok { state | patterns = BoolPattern token (value == "True") :: state.patterns }

        "boolean" ->
            push token (BoolLiteral (value == "True")) state

        "string" ->
            textLiteral 1 value token state

        "multilineString" ->
            textLiteral 3 value token state

        "character" ->
            parseCharacter value |> Result.andThen (\char -> push token (CharLiteral char) state)

        "patternCharacter" ->
            parseCharacter value |> Result.map (\char -> { state | patterns = CharPattern token char :: state.patterns })

        "patternText" ->
            decodeLiteral 1 value |> Result.map (\chars -> { state | patterns = TextPattern token (String.fromList chars) :: state.patterns })

        "invalidString" ->
            Err "Unterminated string literal"

        "invalidChar" ->
            Err "Unterminated character literal"

        "unitReference" ->
            push token (Apply unitName []) state

        "reference" ->
            push token (Apply constructorName []) { state | usesLists = state.usesLists || requiresList }

        "callStart" ->
            Ok
                { state
                    | calls = ( { span = token, node = Apply constructorName [] }, [] ) :: state.calls
                    , usesLists = state.usesLists || value == "(::)" || requiresList
                }

        "valueCallStart" ->
            case state.expressions of
                callee :: rest ->
                    Ok { state | expressions = rest, calls = ( callee, [] ) :: state.calls }

                [] ->
                    Err "Missing function expression"

        "callArg" ->
            case ( state.calls, state.expressions ) of
                ( ( callee, args ) :: calls, arg :: rest ) ->
                    Ok { state | calls = ( callee, arg :: args ) :: calls, expressions = rest }

                _ ->
                    Err "Missing call argument"

        "callEnd" ->
            case state.calls of
                ( callee, args ) :: calls ->
                    let
                        node =
                            case ( callee.node, args ) of
                                ( _, [] ) ->
                                    callee.node

                                ( Apply target [], _ ) ->
                                    Apply target (List.reverse args)

                                _ ->
                                    Invoke callee (List.reverse args)
                    in
                    push { start = callee.span.start, end = offset } node { state | calls = calls }

                [] ->
                    Err "Missing call target"

        "fieldAccess" ->
            case state.expressions of
                base :: rest ->
                    push { start = base.span.start, end = offset } (FieldAccess base name) (projected name.text { state | expressions = rest })

                [] ->
                    Err "Missing record expression before field access"

        "recordStart" ->
            Ok { state | records = recordFrame :: state.records, usesRecords = True }

        "updateBase" ->
            case state.records of
                frame :: rest ->
                    Ok { state | records = { frame | base = Just name } :: rest }

                [] ->
                    Err "Missing record update"

        "exprField" ->
            case ( state.records, state.fieldNames, state.expressions ) of
                ( frame :: frames, field :: names, expr :: rest ) ->
                    let
                        next =
                            { state | records = { frame | fields = ( field, expr ) :: frame.fields } :: frames, fieldNames = names, expressions = rest }
                    in
                    case frame.base of
                        Nothing ->
                            Ok next

                        Just _ ->
                            Ok (projected field.text next)

                _ ->
                    Err "Missing record field expression"

        "recordEnd" ->
            case state.records of
                frame :: rest ->
                    push { start = frame.start, end = offset } (RecordExpr frame.base (List.reverse frame.fields)) { state | records = rest }

                [] ->
                    Err "Missing record expression"

        "pipeStart" ->
            let
                before =
                    String.slice (startOfLine lines offset) offset source
            in
            Ok { state | pipeColumns = (String.length before - String.length (String.trimLeft before)) :: state.pipeColumns }

        "pipeEnd" ->
            Ok { state | pipeColumns = List.drop 1 state.pipeColumns }

        "pipeForward" ->
            finishPipe True state

        "pipeBackward" ->
            finishPipe False state

        "mixedPipes" ->
            Err "Use parentheses to mix |> and <|"

        "expectedPipeOperand" ->
            Err "Expected an expression after the pipe operator"

        "lambdaStart" ->
            Ok { state | lambdas = ( { name | text = "$lambda" }, [] ) :: state.lambdas }

        "lambdaParam" ->
            addLambdaParam named state

        "ignoredLambdaParam" ->
            addLambdaParam { name = hiddenName "$ignore" token, pattern = Nothing } state

        "lambdaPattern" ->
            patterned addLambdaParam

        "lambdaEnd" ->
            case ( state.lambdas, state.expressions ) of
                ( ( marker, params ) :: lambdas, body :: rest ) ->
                    let
                        ( names, expanded ) =
                            expandParameters (List.reverse params) body
                    in
                    push { start = marker.span.start, end = offset } (Lambda marker names expanded) { state | lambdas = lambdas, expressions = rest }

                _ ->
                    Err "Missing lambda body"

        "groupStart" ->
            Ok { state | groups = token.start :: state.groups }

        "exprListEnd" ->
            let
                span =
                    { start = offset, end = offset }
            in
            push span (Apply { text = "[]", span = span } []) { state | usesLists = True }

        "exprCons" ->
            finishCons "(::)" state

        "exprListCons" ->
            finishCons "::" state

        "exprPair" ->
            finishExprTuple 2 offset state

        "exprTriple" ->
            finishExprTuple 3 offset state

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
                    , pendingPattern = Nothing
                    , params = []
                    , signatureTypes = []
                    , signatures = []
                    , bindings = []
                    }
            in
            Ok { state | lets = layout :: state.lets }

        "localName" ->
            updateLet (\layout -> { layout | pending = Just name, pendingPattern = Nothing, params = [], signatureTypes = [], bindingColumn = token.start - startOfLine lines token.start })

        "localPattern" ->
            patterned
                (\parameter current ->
                    case current.lets of
                        layout :: rest ->
                            let
                                start =
                                    parameter.name.span.start
                            in
                            Ok { current | lets = { layout | pending = Just parameter.name, pendingPattern = parameter.pattern, params = [], bindingColumn = start - startOfLine lines start } :: rest }

                        [] ->
                            Err "Missing let layout"
                )

        "localType" ->
            popType (\ref -> updateLet (\layout -> { layout | signatureTypes = ref :: layout.signatureTypes }))

        "localSignatureEnd" ->
            case state.lets of
                ({ pending } as layout) :: rest ->
                    case pending of
                        Just signatureName ->
                            Ok { state | lets = { layout | pending = Nothing, signatures = ( signatureName, List.reverse layout.signatureTypes ) :: layout.signatures, bindingEnd = offset } :: rest }

                        Nothing ->
                            Err "Missing local annotation name"

                [] ->
                    Err "Missing let layout"

        "localParam" ->
            addLocalParam named state

        "ignoredLocalParam" ->
            addLocalParam { name = hiddenName "$ignore" token, pattern = Nothing } state

        "localParamPattern" ->
            patterned addLocalParam

        "localValueStart" ->
            case state.lets of
                layout :: rest ->
                    Ok { state | lets = { layout | valueStart = offset } :: rest, argumentFloors = layout.bindingColumn :: state.argumentFloors }

                [] ->
                    Err "Missing let layout"

        "localValueEnd" ->
            case ( state.lets, state.expressions ) of
                ( layout :: lets, expr :: rest ) ->
                    case layout.pending of
                        Just bindingName ->
                            let
                                ( params, expanded ) =
                                    case ( layout.pendingPattern, layout.params, expr.node ) of
                                        -- Give f = \x -> ... the same generalization and captures as f x = ...
                                        ( Nothing, [], Lambda _ names body ) ->
                                            ( names, body )

                                        ( Nothing, _, _ ) ->
                                            expandParameters (List.reverse layout.params) expr

                                        _ ->
                                            ( [], expr )
                            in
                            Ok
                                { state
                                    | lets = { layout | pending = Nothing, bindings = { name = bindingName, params = params, pattern = layout.pendingPattern, value = expanded } :: layout.bindings, bindingEnd = offset } :: lets
                                    , expressions = rest
                                    , argumentFloors = List.drop 1 state.argumentFloors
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
                    , arms = []
                    }
            in
            Ok { state | cases = layout :: state.cases }

        "ofEnd" ->
            updateCase (\layout -> { layout | afterOf = offset })

        "armStart" ->
            updateCase (\layout -> { layout | armColumn = offset - startOfLine lines offset })

        "patternStart" ->
            Ok { state | patternFrames = ( constructorName, [] ) :: state.patternFrames }

        "patternAlias" ->
            case state.patterns of
                pattern :: rest ->
                    Ok { state | patterns = Alias pattern name :: rest }

                [] ->
                    Err "Missing aliased pattern"

        "expectedPatternAlias" ->
            Err "Expected a name after 'as'"

        "recordPatternStart" ->
            Ok { state | recordPattern = Just ( token.start, [] ) }

        "recordPatternField" ->
            Ok (projected name.text { state | recordPattern = Maybe.map (Tuple.mapSecond ((::) name)) state.recordPattern })

        "recordPatternEnd" ->
            case state.recordPattern of
                Just ( start, fields ) ->
                    Ok { state | recordPattern = Nothing, patterns = RecordPattern { start = start, end = offset } (List.reverse fields) :: state.patterns }

                Nothing ->
                    Err "Missing record pattern"

        "patternField" ->
            case ( state.patterns, state.patternFrames ) of
                ( field :: patterns, ( constructor, fields ) :: frames ) ->
                    Ok { state | patterns = patterns, patternFrames = ( constructor, field :: fields ) :: frames }

                _ ->
                    Err "Missing constructor field pattern"

        "patternEnd" ->
            case state.patternFrames of
                ( constructor, fields ) :: frames ->
                    Ok { state | patterns = Match constructor (List.reverse fields) :: state.patterns, patternFrames = frames }

                [] ->
                    Err "Missing constructor pattern"

        "emptyPatternList" ->
            Ok { state | patterns = Match { text = "[]", span = token } [] :: state.patterns, usesLists = True }

        "patternListEnd" ->
            Ok { state | patterns = Match { text = "[]", span = { start = offset, end = offset } } [] :: state.patterns, usesLists = True }

        "patternCons" ->
            case state.patterns of
                tail :: head :: rest ->
                    let
                        consName =
                            { text = "::", span = { start = (patternSpan head).start, end = offset } }
                    in
                    Ok { state | patterns = Match consName [ head, tail ] :: rest, usesLists = True }

                _ ->
                    Err "Missing list field patterns"

        "patternPair" ->
            finishPatternTuple 2 offset state

        "patternTriple" ->
            finishPatternTuple 3 offset state

        "unitPattern" ->
            Ok { state | patterns = Match unitName [] :: state.patterns }

        "patternLeaf" ->
            Ok { state | patterns = Match constructorName [] :: state.patterns }

        "patternBind" ->
            Ok { state | patterns = Bind name :: state.patterns }

        "patternIgnore" ->
            Ok { state | patterns = Ignore token :: state.patterns }

        "armBodyStart" ->
            case state.cases of
                layout :: rest ->
                    Ok { state | cases = { layout | bodyStart = offset } :: rest, argumentFloors = layout.armColumn :: state.argumentFloors }

                [] ->
                    Err "Missing case layout"

        "armEnd" ->
            case ( state.cases, state.patterns, state.expressions ) of
                ( layout :: cases, pattern :: patterns, body :: rest ) ->
                    Ok
                        { state
                            | cases = { layout | arms = { pattern = pattern, body = body } :: layout.arms, armEnd = offset } :: cases
                            , patterns = patterns
                            , expressions = rest
                            , argumentFloors = List.drop 1 state.argumentFloors
                        }

                _ ->
                    Err "Missing case branch pattern or expression"

        "caseEnd" ->
            case ( state.cases, state.expressions ) of
                ( layout :: cases, subject :: rest ) ->
                    push { start = layout.start, end = offset } (Case subject (List.reverse layout.arms)) { state | cases = cases, expressions = rest }

                _ ->
                    Err "Missing case subject"

        "keeper" ->
            packageCall "(|=)"

        "ignorer" ->
            packageCall "(|.)"

        "add" ->
            binary Add state

        "subtract" ->
            binary Subtract state

        "negate" ->
            case state.expressions of
                valueExpr :: rest ->
                    let
                        start =
                            valueExpr.span.start - 1
                    in
                    push { start = start, end = offset } (Negate valueExpr) { state | expressions = rest }

                [] ->
                    Err "Missing negated expression"

        "power" ->
            binary Power state

        "multiply" ->
            binary Multiply state

        "floatDivide" ->
            binary FloatDivide state

        "divide" ->
            binary Divide state

        "append" ->
            binary Append state

        "composeForward" ->
            binaryNode (Compose True) state

        "composeBackward" ->
            binaryNode (Compose False) state

        "logicalAnd" ->
            binary And state

        "logicalOr" ->
            binary Or state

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
            Err "Expected '=' after the type name and parameters"

        "expectedVariant" ->
            Err "Expected a capitalized constructor name"

        "expectedSignatureType" ->
            Err "Expected Int, Bool, or a custom type name"

        "expectedLambdaParam" ->
            Err "Expected a lambda parameter"

        "expectedLambdaArrow" ->
            Err "Expected '->' after lambda parameters"

        "expectedLambdaBody" ->
            Err "Expected a lambda body after '->'"

        "expectedScrutinee" ->
            Err "Expected an expression after 'case'"

        "expectedOf" ->
            Err "Expected 'of' after the case subject"

        "expectedArmIndent" ->
            Err "Indent a pattern below 'case'"

        "expectedPattern" ->
            Err "Expected a case pattern"

        "expectedArmArrow" ->
            Err "Expected '->' after the constructor pattern"

        "expectedArmBodyIndent" ->
            Err "Indent the branch expression below its pattern"

        "expectedArmBody" ->
            Err "Expected a branch expression after '->'"

        "expectedTupleExpr" ->
            Err "Expected a tuple expression after ','"

        "expectedTupleType" ->
            Err "Expected a tuple field type after ','"

        "expectedTuplePattern" ->
            Err "Expected a tuple field pattern after ','"

        "tupleTooWide" ->
            Err "Tuples can have only two or three elements"

        "expectedListExpr" ->
            Err "Expected a list expression after ',' or '::'"

        "expectedListPattern" ->
            Err "Expected a list pattern"

        "expectedLineEnd" ->
            Err "Unexpected token; expected the end of the declaration"

        "expectedDeclaration" ->
            Err "Expected a top-level function, type signature, or custom type"

        _ ->
            Err ("Unknown grammar action: " ++ event)


decodeLiteral : Int -> String -> Result String (List Char)
decodeLiteral delimiterWidth value =
    let
        decode pending reversed =
            case pending of
                [] ->
                    Ok (List.reverse reversed)

                '\\' :: 'u' :: '{' :: rest ->
                    case decodeUnicode rest of
                        Ok ( char, trailing ) ->
                            decode trailing (char :: reversed)

                        Err message ->
                            Err message

                '\\' :: escaped :: rest ->
                    case escapeCharacter escaped of
                        Just char ->
                            decode rest (char :: reversed)

                        Nothing ->
                            Err ("Invalid literal escape: \\" ++ String.fromChar escaped)

                '\\' :: [] ->
                    Err "Incomplete literal escape"

                char :: rest ->
                    if isScalar (Char.toCode char) then
                        decode rest (char :: reversed)

                    else
                        Err "Invalid Unicode character in literal"
    in
    String.slice delimiterWidth (String.length value - delimiterWidth) value
        |> String.toList
        |> (\chars -> decode chars [])


escapeCharacter : Char -> Maybe Char
escapeCharacter char =
    case char of
        'n' ->
            Just '\n'

        'r' ->
            Just '\u{000D}'

        't' ->
            Just '\t'

        '\\' ->
            Just '\\'

        '"' ->
            Just '"'

        '\'' ->
            Just '\''

        _ ->
            Nothing


decodeUnicode : List Char -> Result String ( Char, List Char )
decodeUnicode =
    let
        invalid =
            Err "Invalid Unicode escape; expected \\u{XXXX} with 4 to 6 hex digits and a Unicode scalar"

        consume count code chars =
            case chars of
                '}' :: rest ->
                    if count >= 4 && isScalar code then
                        Ok ( Char.fromCode code, rest )

                    else
                        invalid

                digit :: rest ->
                    if count < 6 && Char.isHexDigit digit then
                        let
                            number =
                                if Char.isDigit digit then
                                    Char.toCode digit - Char.toCode '0'

                                else
                                    10 + Char.toCode (Char.toLower digit) - Char.toCode 'a'
                        in
                        consume (count + 1) (16 * code + number) rest

                    else
                        invalid

                [] ->
                    invalid
    in
    consume 0 0


textLiteral : Int -> String -> Span -> State -> Result String State
textLiteral delimiter value token state =
    decodeLiteral delimiter value
        |> Result.andThen
            (\chars ->
                let
                    text =
                        String.fromList chars
                in
                push token (StringLiteral text) { state | textLiterals = text :: state.textLiterals }
            )


parseCharacter : String -> Result String Char
parseCharacter value =
    decodeLiteral 1 value
        |> Result.andThen
            (\chars ->
                case chars of
                    [ char ] ->
                        Ok char

                    _ ->
                        Err "A character literal must contain exactly one character"
            )


isScalar : Int -> Bool
isScalar code =
    code <= 0x0010FFFF && (code < 0xD800 || code > 0xDFFF)


finishPipe : Bool -> State -> Result String State
finishPipe forward state =
    case state.expressions of
        right :: left :: rest ->
            let
                ( target, argument ) =
                    if forward then
                        ( right, left )

                    else
                        ( left, right )

                span =
                    { start = left.span.start, end = right.span.end }
            in
            push span
                (case target.node of
                    Apply callee args ->
                        Apply callee (args ++ [ argument ])

                    _ ->
                        Invoke target [ argument ]
                )
                { state | expressions = rest, firstPipe = Just (Maybe.withDefault span state.firstPipe) }

        _ ->
            Err "Missing pipe operands"


finishCons : String -> State -> Result String State
finishCons target state =
    case state.expressions of
        tail :: head :: rest ->
            let
                span =
                    { start = head.span.start, end = tail.span.end }
            in
            push span (Apply { text = target, span = span } [ head, tail ]) { state | expressions = rest, usesLists = True }

        _ ->
            Err "Missing list elements"


finishTuple : Int -> Int -> (item -> Span) -> (Name -> List item -> item) -> List item -> (List item -> State -> State) -> State -> Result String State
finishTuple arity offset spanOf build stack store state =
    case List.reverse (List.take arity stack) of
        first :: rest ->
            let
                span =
                    { start = (spanOf first).start, end = offset }

                name =
                    { text = "(" ++ String.repeat (arity - 1) "," ++ ")", span = span }

                tuples =
                    if List.any (\tuple -> Tuple.second tuple == arity) state.tuples then
                        state.tuples

                    else
                        ( name, arity ) :: state.tuples
            in
            Ok (store (build name (first :: rest) :: List.drop arity stack) { state | tuples = tuples })

        [] ->
            Err "Missing tuple elements"


finishExprTuple : Int -> Int -> State -> Result String State
finishExprTuple arity offset state =
    finishTuple arity
        offset
        .span
        (\name args -> { span = name.span, node = Apply name args })
        state.expressions
        (\items current -> { current | expressions = items })
        state


parseInteger : String -> Result String Int
parseInteger value =
    let
        limit =
            9007199254740991

        negative =
            String.startsWith "-" value

        digits =
            if negative then
                String.dropLeft 1 value

            else
                value

        hexadecimal =
            String.startsWith "0x" digits

        ( radix, payload ) =
            if hexadecimal then
                ( 16, String.dropLeft 2 digits )

            else
                ( 10, digits )

        digitValue digit =
            let
                code =
                    Char.toCode digit
            in
            if code <= 57 then
                code - 48

            else if code <= 70 then
                code - 55

            else
                code - 87

        -- The grammar guarantees valid digits. Stop accumulating once out of range.
        step digit total =
            if total > limit then
                total

            else
                radix * total + digitValue digit

        magnitude =
            String.foldl step 0 payload
    in
    if magnitude > limit then
        Err "Integer literals must be within the exact range ±9007199254740991"

    else if negative then
        Ok (0 - magnitude)

    else
        Ok magnitude


hiddenName : String -> Span -> Name
hiddenName prefix span =
    { text = prefix ++ String.fromInt span.start, span = span }


expandParameters : List Parameter -> Expr -> ( List Name, Expr )
expandParameters parameters body =
    let
        bind parameter =
            parameter.pattern
                |> Maybe.map
                    (\pattern ->
                        { name = hiddenName "$destructure" parameter.name.span
                        , params = []
                        , pattern = Just pattern
                        , value = { span = parameter.name.span, node = Apply parameter.name [] }
                        }
                    )

        names =
            List.map .name parameters
    in
    case List.filterMap bind parameters of
        [] ->
            expandAccessor names body

        bindings ->
            ( names, { body | node = Let [] bindings body } )


-- shortcut: expand accessor bindings into one-argument functions until functions can be values.
expandAccessor : List Name -> Expr -> ( List Name, Expr )
expandAccessor params body =
    case ( params, body.node ) of
        ( [], Apply name [] ) ->
            if String.startsWith "." name.text then
                let
                    param =
                        { name | text = "$record" }
                in
                ( [ param ], { body | node = Apply name [ { span = name.span, node = Apply param [] } ] } )

            else
                ( params, body )

        _ ->
            ( params, body )


typeSpan : TypeRef -> Span
typeSpan ref =
    case ref of
        TypeRef name _ ->
            name.span

        RecordType span _ _ ->
            span

        FunctionType span _ _ ->
            span


finishTypeTuple : Int -> Int -> State -> Result String State
finishTypeTuple arity offset state =
    finishTuple arity
        offset
        typeSpan
        TypeRef
        state.types
        (\items current -> { current | types = items })
        state


finishPatternTuple : Int -> Int -> State -> Result String State
finishPatternTuple arity offset state =
    finishTuple arity
        offset
        patternSpan
        Match
        state.patterns
        (\items current -> { current | patterns = items })
        state


push : Span -> Expression -> State -> Result String State
push span node state =
    Ok { state | expressions = { span = span, node = node } :: state.expressions }


binary : Operator -> State -> Result String State
binary operator =
    binaryNode (Binary operator)


binaryNode : (Expr -> Expr -> Expression) -> State -> Result String State
binaryNode node state =
    case state.expressions of
        right :: left :: rest ->
            push { start = left.span.start, end = right.span.end } (node left right) { state | expressions = rest }

        _ ->
            Err "Missing operator operand"
