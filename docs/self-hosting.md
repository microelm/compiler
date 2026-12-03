# Self-hosting inventory

The milestone is **a Wasm-built MicroElm compiler that compiles a second generation**, with both Wasm generations passing the same compiler execution fixtures. Today the Elm 0.19.1 compiler builds the JavaScript workbench; MicroElm compiles application examples and has compiled the unchanged vendored `Peg.Rule` module in an integration test. It does not compile its own source yet. No compiler generation has run in Wasm yet.

## Bootstrap scope

Start with the pure [`MicroElm.Compiler.compile`](../src/MicroElm/Compiler.elm) entry point and its transitive dependencies: seven MicroElm modules, five `Wasm.Core` modules, and four vendored PEG modules (16 source modules total), plus the `elm/core` APIs they use. The browser workbench and its ports, `elm/json` integration, the PEG test helper, and `UniversalEncoder` are outside that source set. Keep the existing JavaScript workbench as a reference host rather than porting it or TEA.

| Blocker | Evidence in the source | What the bootstrap needs |
| --- | --- | --- |
| Modules and visibility | `MicroElm.Compiler` imports `MicroElm.Parser as Parser exposing (...)` and `Wasm.Core.Type as Type`. `Wasm.Core` imports selected functions and types from siblings. | Qualified and selected imports work for values and custom types, with module-scoped identities and opaque constructor visibility. Type aliases can also be exported and imported, including function aliases. Only direct record aliases generate constructors. The trusted prelude remains separate. |
| Everyday syntax and layout | `MicroElm.Parser` uses a multiline grammar string, pipes, composition, and multiline applications. `MicroElm.Infer` uses `()` and boolean operators. | Unit, list `++`, general multiline signatures, and broader inference for composition. Keep layout tests grounded in source examples. |
| Patterns, aliases, and type checking | `MicroElm.Compiler` destructures tuples in `let` and lambdas. `Wasm.Core.Bytes` uses an alias for `Result String Chunk` and lambdas such as `\(Chunk length _) -> ...`. `Peg` defines parameterized function aliases for actions and predicates. | Tuple and single-constructor destructuring now work in bindings and parameters. `as` patterns and record destructuring work. Extend inference beyond simple private definitions to captures, callbacks, patterns and recursive groups. |
| Core APIs and representation | The sources use `Array`, `Bitwise`, `Char`, `Dict`, `List`, `Maybe`, `Result`, `Set`, `String`, and `Tuple`. Lists and the default `Maybe`/`Result` constructors are only a start. | Provide the APIs the source uses, not the entire Elm package surface. Start with `List.map`/folds and `Maybe`/`Result`/`Tuple` helpers, then strings and characters, collections, and bitwise operations. `String.length` already counts UTF-16 code units. The parser still needs string operations with compatible offsets, and the encoder can use unsigned 32-bit magnitudes internally even though the host ABI remains signed i32. |
| Host boundary | `compile` takes source text and core-module inputs and returns an artifact or a diagnostic, not just integers. The workbench currently handles this with Elm ports. | Define a small Wasm host adapter for source input and artifact/diagnostic output. The examples can continue to use their existing `Int` exports. |

## Completed milestone: qualified and selected value imports

Compile two supplied application modules and call one export:

```elm
module Offset exposing (add)

add : Int -> Int -> Int
add base delta = base + delta
```

```elm
module Demo exposing (answer)

import Offset as O

answer base = O.add base 2
```

The Node integration tests instantiate the output Wasm and check `answer(40) == 42`, entry-only host exports, transitive calls, and error locations for missing modules, private names, and cycles. `compileWithModules` takes the supplied sources explicitly; `compile` keeps the single-source API. `import Offset as O exposing (add)` also binds `add` unqualified without removing `O.add`. Tests cover private or missing selected values and ambiguous names.

## Completed milestone: custom types across modules

The compiler distinguishes `Alpha.Token` from `Beta.Token` even if their declarations use the same type and constructor names. A library may expose the type without exposing its constructors. Integration tests exercise imported types in signatures and constructor patterns, including a third module whose custom type wraps a value from the first.

## Completed milestone: record aliases across modules

A public record alias brings its structural type and generated constructor into scope. Tests cover a generic alias, transitive aliases, private types in alias fields, and identically named constructors with different argument orders.

## Completed milestone: general type aliases

Modules can share aliases for applied types such as `Result Int a` and function types such as `Int -> Outcome a`. Tests cover imported function annotations, alias chains, arity, and cycle checks. Non-record aliases do not generate constructors.

## Completed milestone: text values and the first unchanged dependency

The integration suite compiles vendored [`Peg.Rule`](../deps/elm-peg/src/Peg/Rule.elm) unchanged and runs a Wasm entry point that constructs and matches its rules. The two paths read a string payload's UTF-16 length and a character payload's code point. This does not yet execute the PEG parser itself.

## Completed milestone: upstream Basics operators

The prelude loads the unchanged `elm/core` 1.0.5 `Basics.elm`. MicroElm validates the upstream fixities and kernel bindings for `&&`, `||`, and `//`. Their infix forms now run in Wasm with short-circuiting and signed division. The remainder of the upstream export surface stays intact in the source but is not yet compiled.

## Completed milestone: upstream Bitwise

Explicit imports now link the unchanged `elm/core` 1.0.5 `Bitwise.elm` to Wasm kernel operations. Tests cover all seven exports, shift operand order, and signed and zero-fill results. With i64 internal values, `shiftRightZfBy` zero-extends its 32-bit bit pattern; all other Bitwise results sign-extend.

## Completed milestone: pipes and destructuring

Pipes now work for named calls, including indented chains. Existing tuple and constructor patterns can also destructure values in `let` and parameters when they cover every value of the type.

## Completed milestone: the unchanged byte encoder executes in Wasm

`make test-compiler` compiles the unchanged [`Wasm.Core.Bytes`](../src/Wasm/Core/Bytes.elm), invokes `Bytes.finish` in Wasm, and checks each output byte through signed i32 exports. Fixtures cover signed and unsigned LEB128, fixed-width words, nested sized vectors, multi-byte UTF-8 name lengths, and out-of-range errors. String `++`, indented multiline arguments, `as` patterns, function composition, and the unsigned word literal now parse. Signed i64 values preserve `4294967295` independently of `-1`, while signed i32 wrappers keep the existing host ABI. The whole encoder now parses, including the record parameter and multiline `||`. `finish` is checked as a two-parameter function that returns another function. A single self-recursive local helper can now infer its signature from nested constructor patterns and captured types; `finish`'s `walk` passes. The unchanged upstream `Maybe` and `Result` sources now supply the required qualified mapping and chaining helpers. The probe passes `finish` and `checked` with the new `String.fromInt` primitive. The unchanged upstream `List` now supplies `foldl`, `foldr`, `length`, `map`, and `reverse`, so the probe also passes `bytes`. Recursive inference now preserves generalized types carried from inputs to outputs, so `together`'s `collect` passes. The probe passes `modBy`, and local inference now recovers `utf8`'s `Char` argument through a nested `let`. `String.toList` decodes code points from UTF-16, completing the encoder's remaining text dependency.

## Next

The unchanged PEG evaluator (`Peg.Parse`) now parses, including calls to function-valued record fields. The unchanged `elm/core` `Dict.elm` now resolves its `Basics`, `Maybe`, and `List` wildcard imports. The built-in `comparable` constraint carries a private comparison witness through calls and callbacks for signed `Int`, UTF-16-ordered `String` and `Char`, and lexicographically ordered lists and tuples, with no change to the host ABI. The unchanged upstream `Dict.elm` now executes in Wasm when supplied as a library: fixtures exercise replacement and lookup by `String` content, ordered `Int` removal, and merge. The PEG probe now adapts lambdas that return the remaining function of a callback type. Local annotations now refer to the enclosing function’s rigid variables, so `ParserState state` checks. Local inference can now learn `farther`’s closed record layout from its caller `choose`, and equality by tag covers PEG’s `ErrorCode`. The unchanged `Tuple` module now supplies its public helpers through the default qualified import. The unchanged `String` source now supplies the required text operations. The unchanged `Peg.Parse` evaluator runs in Wasm with upstream `Dict`: the integration test builds a grammar, evaluates a rule reference and located callbacks, and checks both successful capture across a surrogate pair and failure at UTF-16 offset 3. Next, bring up grammar parsing and `MicroElm.Compiler.compile`. The unchanged `Peg` facade now also executes through `Peg.fromString` and `Peg.parseLocated` in Wasm. Its `stripError` callback reads fields from an explicitly extensible record. Modules using this feature carry private record field IDs, while closed fields still use static offsets. Open-record updates and destructuring are not needed by this facade and remain unsupported. Wildcard parameters, expression pipes and character patterns now let unchanged `Peg.PegInPeg` parse. The selected `(::)` import and operator values in argument position now parse. The basic `Float` operations required by `Array` (`toFloat`, `/`, `floor`, and `ceiling`) now use f64 internally without changing the host ABI. Rounding non-finite or out-of-range values traps. The unchanged `Array.elm` now parses. Its dependency on the unchanged `Elm.JsArray` source links through a trusted native projection; `empty`, `singleton`, `length`, and `unsafeGet` execute in Wasm. When a module references `Basics.logBase`, the compiler links its unchanged Elm body and a software f64 logarithm; emitted Wasm still requires no math imports. The integration test covers the powers-of-32 boundaries used by `Array` and subnormal input. The probe now passes `logBase`, `remainderBy`, and `JsArray` construction from a callback or list prefix. `JsArray.unsafeSet` and `push` now copy before updating. Native left and right folds take the unchanged `Array` past its recursive `foldr` helper. When argument checking needs more context, the compiler retries with types learned from the expected result. The inner fold in `Array.filter` now checks with its empty list accumulator, without replacing existing error diagnostics. The trusted `Elm.JsArray` now supplies all of its kernel operations, including maps, slices and bounded append. The unchanged upstream `Array` now runs in Wasm with the original `Basics.max` and `List.drop` bodies. A regression test crosses a 32-element tree boundary, updates and indexes elements, and checks slicing and append. The unchanged grammar parser now checks its action dispatcher. Shared inference learns closed record layouts from sibling calls; immediate lambdas can specialize a mixed callback collection using the lambda body. Fold callbacks now refine holes inside a closed accumulator record, and direct `Char` cases check coverage. The unchanged grammar parser executes in Wasm: a test parses a grammar with a character range and escape, runs the rules with a capture action, and checks malformed grammar and failed input. Separately, a probe of `Wasm.Core.encode Core.empty` now parses the hexadecimal Wasm magic bytes and list-item `if`/`else` layout. Nested integer patterns such as `ActiveData 0 offset` now parse and check coverage. Unparenthesized negative arguments also work. Boolean patterns now work both directly and inside tuples. After linking `Basics.not`, `List.singleton`, and `List.isEmpty`, the full encoder checks its type and instruction modules. The result type of composition now specializes the `encodeInto` sink record's `(::)` callback. The local `group` helper now learns its concrete `ValueType` from the fold, and uses structural equality on the constructor tags and payloads. The full unchanged `Wasm.Core` encoder runs in Wasm: the integration test checks the exact empty header and instantiates a second module emitted by that encoder, verifying its grouped locals and signed `i32.const`. The full compiler source bundle is now the next probe. Its own code uses explicit lambdas in place of unsupported comparison operator sections; indented cons/append operators and string patterns now parse. With unit and grouped unary negation, all modules in the compiler source bundle now parse. The first checking failure is `List.filter` in `MicroElm.Parser.rulesFrom`. A true second generation must rebuild the compiler source bundle itself, not just compile a fixture; that will need a way to transfer sources and artifacts without exporting Elm pointers.
