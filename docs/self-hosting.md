# Self-hosting inventory

The milestone is **a Wasm-built MicroElm compiler that compiles a second generation**, with both Wasm generations passing the same compiler execution fixtures. Today the Elm 0.19.1 compiler builds the JavaScript workbench; MicroElm compiles app examples, not its own source. No compiler generation has run in Wasm yet.

## Bootstrap scope

Start with the pure [`MicroElm.Compiler.compile`](../src/MicroElm/Compiler.elm) entry point and its transitive dependencies: seven MicroElm modules, five `Wasm.Core` modules, and four vendored PEG modules (16 source modules total), plus the `elm/core` APIs they use. The browser workbench and its ports, `elm/json` integration, the PEG test helper, and `UniversalEncoder` are outside that source set. Keep the existing JavaScript workbench as a reference host rather than porting it or TEA.

| Blocker | Evidence in the source | What the bootstrap needs |
| --- | --- | --- |
| Modules and visibility | `MicroElm.Compiler` imports `MicroElm.Parser as Parser exposing (...)` and `Wasm.Core.Type as Type`. `Wasm.Core` imports selected functions and types from siblings. | Resolve qualified names, aliases, and selected exposures for values, types, and constructors across separately supplied source modules. Check dependency order, name collisions, visibility, and source locations. The current trusted prelude loader is not general import support. |
| Everyday syntax and layout | `MicroElm.Parser` uses a multiline grammar string, pipes, composition, and multiline applications. `MicroElm.Infer` uses `()` and boolean operators. | String and character literals, unit, `|>`, composition (`>>`), `++`, `&&`/`\|\|`, `//`, and multiline applications and signatures. Keep layout tests grounded in source examples. |
| Patterns, aliases, and type checking | `MicroElm.Compiler` destructures tuples in `let` and lambdas. `Wasm.Core.Bytes` uses an alias for `Result String Chunk` and lambdas such as `\(Chunk length _) -> ...`. `Peg` defines parameterized function aliases for actions and predicates. | Support non-record aliases and destructuring in binding and parameter positions. Extend inference beyond simple private definitions to captures, callbacks, patterns and recursive groups; retain explicit annotations where the bootstrap can use them. |
| Core APIs and representation | The sources use `Array`, `Bitwise`, `Char`, `Dict`, `List`, `Maybe`, `Result`, `Set`, `String`, and `Tuple`. Lists and the default `Maybe`/`Result` constructors are only a start. | Provide the APIs the source uses, not the entire Elm package surface. Start with `List.map`/folds and `Maybe`/`Result`/`Tuple` helpers, then strings and characters, collections, and bitwise operations. Check UTF-16 offsets for the parser and the encoder's unsigned 32-bit words (including `4294967295`); neither should be assumed to match the current signed-`Int` ABI automatically. |
| Host boundary | `compile` takes source text and core-module inputs and returns an artifact or a diagnostic, not just integers. The workbench currently handles this with Elm ports. | Define a small Wasm host adapter for source input and artifact/diagnostic output. The examples can continue to use their existing `Int` exports. |

## Next executable milestone

Compile two supplied application modules and call one export. Use only syntax and runtime types already supported except for module declarations and imports:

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

The Node compiler integration test should instantiate the output Wasm and assert that `answer(40)` returns `42` and that `add` is not a host export. Add negative cases for an unknown module, a non-exposed name, and a dependency cycle. Preserve the existing single-source workbench API while deciding how callers supply additional modules. Start with qualified value calls, then add selected value exposures and imported types/constructors.

After that, use one actual repository module as a ratchet. [`Wasm.Core.Bytes`](../src/Wasm/Core/Bytes.elm) is a useful candidate: it has only one explicit import (`Bitwise`) and a native encoder test suite for comparison, but still needs syntax, library, and numeric support. Once the encoder runs, bring up the PEG parser and then `MicroElm.Compiler.compile`. Compare diagnostics and behavior against the reference compiler before attempting the second generation.
