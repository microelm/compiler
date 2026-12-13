---
title: Self-hosting inventory
status: reference
---

# Self-hosting inventory

**Verified:** the stock Elm 0.19.1 build of MicroElm emits a standalone Wasm compiler that rebuilds itself byte-for-byte. Both generations run the same fixtures. See [[self-hosting#Verified two-generation bootstrap|the bootstrap check]] for the current result. The inventory below records the original scope and intermediate milestones.

## Bootstrap scope

Start with the pure [`MicroElm.Compiler.compile`](https://github.com/microelm/compiler/blob/release/src/MicroElm/Compiler.elm) entry point and its transitive dependencies: eleven MicroElm modules, five `Wasm.Core` modules, and four vendored PEG modules (20 source modules total), plus the `elm/core` APIs they use. The browser workbench and its ports, `elm/json` integration, the PEG test helper, and `UniversalEncoder` are outside that source set. Keep the existing JavaScript workbench as a reference host rather than porting it or TEA.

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

The integration suite compiles vendored [`Peg.Rule`](https://github.com/microelm/compiler/blob/release/deps/elm-peg/src/Peg/Rule.elm) unchanged and runs a Wasm entry point that constructs and matches its rules. The two paths read a string payload's UTF-16 length and a character payload's code point. This does not yet execute the PEG parser itself.

## Completed milestone: upstream Basics operators

The prelude loads the unchanged `elm/core` 1.0.5 `Basics.elm`. MicroElm validates the upstream fixities and kernel bindings for `&&`, `||`, and `//`. Their infix forms now run in Wasm with short-circuiting and signed division. The remainder of the upstream export surface stays intact in the source but is not yet compiled.

## Completed milestone: upstream Bitwise

Explicit imports now link the unchanged `elm/core` 1.0.5 `Bitwise.elm` to Wasm kernel operations. Tests cover all seven exports, shift operand order, and signed and zero-fill results. With i64 internal values, `shiftRightZfBy` zero-extends its 32-bit bit pattern; all other Bitwise results sign-extend.

## Completed milestone: pipes and destructuring

Pipes now work for named calls, including indented chains. Existing tuple and constructor patterns can also destructure values in `let` and parameters when they cover every value of the type.

## Completed milestone: the unchanged byte encoder executes in Wasm

`make test-compiler` compiles the unchanged [`Wasm.Core.Bytes`](https://github.com/microelm/compiler/blob/release/src/Wasm/Core/Bytes.elm), invokes `Bytes.finish` in Wasm, and checks each output byte through signed i32 exports. Fixtures cover signed and unsigned LEB128, fixed-width words, nested sized vectors, multi-byte UTF-8 name lengths, and out-of-range errors. String `++`, indented multiline arguments, `as` patterns, function composition, and the unsigned word literal now parse. Signed i64 values preserve `4294967295` independently of `-1`, while signed i32 wrappers keep the existing host ABI. The whole encoder now parses, including the record parameter and multiline `||`. `finish` is checked as a two-parameter function that returns another function. A single self-recursive local helper can now infer its signature from nested constructor patterns and captured types; `finish`'s `walk` passes. The unchanged upstream `Maybe` and `Result` sources now supply the required qualified mapping and chaining helpers. The probe passes `finish` and `checked` with the new `String.fromInt` primitive. The unchanged upstream `List` now supplies `foldl`, `foldr`, `length`, `map`, and `reverse`, so the probe also passes `bytes`. Recursive inference now preserves generalized types carried from inputs to outputs, so `together`'s `collect` passes. The probe passes `modBy`, and local inference now recovers `utf8`'s `Char` argument through a nested `let`. `String.toList` decodes code points from UTF-16, completing the encoder's remaining text dependency.

## Bootstrap transport proof

[`compileBootstrapWithModules`](https://github.com/microelm/compiler/blob/release/src/MicroElm/Compiler.elm) uses the same source inputs as `compileWithModules`, but checks the entry module for an exposed `run : String -> List Int`. Only mailbox functions become Wasm exports, even if the entry exposes other Elm values. The test Workbench can send `{ entry, modules }` on `compileBootstrapModules` and receive the existing `compiled` response. This private protocol is independent of the [[host-abi|library host ABI]], which supports scalar arguments and packed buffers.

The bootstrap Wasm module has no imports and exports no memory or Elm pointers. All arguments and results are signed i32. Send one request per instance at a time:

| Export | Contract |
| --- | --- |
| `begin(unitCount)` | Discard any previous input and result, even if the new count is invalid. Return `0` for an accepted count in `0..1048576`, `-2` otherwise. |
| `pushUnit(unit)` | Append one UTF-16 code unit (`0..65535`), in order, and return `0`. Return `-1` if there is no request accepting units, or `-2` for an invalid unit while accepting input. A rejected push does not advance the count. Use JS `charCodeAt` and `length`, not iteration by Unicode code point. |
| `run()` | Return `-1` if input is missing or incomplete; an incomplete request can still be filled. Otherwise consume the request, call the Elm entry once, and copy its list to packed bytes. Return `0` on success, `-3` if the list exceeds 1048576 bytes, or `-4` for a non-byte element. A failed copy publishes no result. Call `begin` before another invocation. |
| `resultLen()` | Return the byte count (including `0` for an empty list), or `-1` if no result is available. |
| `resultAt(index)` | Return the byte at a zero-based index, `-1` if no result is available, or `-2` if the index is out of bounds. Reads are O(1), nonmutating, and valid in any order until the next `begin`. |

The packed input and output reserve the first 48 pages (3 MiB) of the instance's private memory. A private 256 KiB concatenation cache and interned string literals follow the mailbox. The Wasm data segment stores each length and UTF-16 unit as a 32-bit word. At instantiation a private start function expands the words backwards in place into 64-bit slots, so the binary stays smaller without changing the mailbox limits. Each invocation clears the cache, resets scratch above the expanded literals, and invalidates memoized zero-argument functions such as the parsed compiler grammar. Bootstrap memory grows in 2 MiB batches. Bootstrap instances can grow to 61,440 pages (3.75 GiB); ordinary applications still have a 256-page (16 MiB) limit. A request can still exhaust scratch within the transfer caps. A Wasm trap is not a status or a compiler diagnostic: the run has consumed the request and published no output, and a fresh `begin` is required. Hosts should validate numbers before the Wasm i32 coercion and catch runtime traps separately from status handling.

The Node proof sends UTF-16 data to a typed adapter and exercises multiple requests, bounds and traps. It also runs the unchanged `Wasm.Core.encode` once per request and instantiates a second module from its output.

[`MicroElm.Bootstrap.run`](https://github.com/microelm/compiler/blob/release/src/MicroElm/Bootstrap.elm) decodes a compiler request: version `1:`, then a compilation profile (`0:` ordinary, `1:` bootstrap), prelude, trusted modules, application modules, and entry source. Text is framed as `<UTF-16 length>:<text>`; each module group begins with `<count>:` and contains name/source pairs. The response starts with byte `0` for Wasm, `1` for a diagnostic, or `2` for invalid framing. Diagnostics carry a length-prefixed UTF-8 stage, two unsigned LEB128 offsets (`0` absent, otherwise one-based), and a length-prefixed UTF-8 message. The Node codec is in [`tools/bootstrap-protocol.cjs`](https://github.com/microelm/compiler/blob/release/tools/bootstrap-protocol.cjs). Its request/response behavior is tested against stock Elm Workbench and the generation 1 Wasm compiler.

## Verified two-generation bootstrap

The unchanged `Peg` facade now generates and runs grammars in Wasm with upstream `Dict`, `Array`, and `Elm.JsArray`. Its error adapter uses explicitly extensible record reads. The unchanged `Wasm.Core` encoder runs in Wasm and emits an executable module; the bootstrap mailbox transfers its bytes without recompiling for each byte.

`make self-host` uses stock Elm to build the bootstrap entry and its full source closure, then has generation 1 rebuild that same entry and closure. Both generations must run the same fixtures, compared with Workbench. The literal fixtures exercise decimal parsing and binary64 rounding in Wasm, including negative zero, the smallest subnormal, the largest finite value and a halfway case. Generation 1 compiles the signed-i32 and UTF-16 module fixtures and agrees with Workbench on the diagnostic fixture. It uses direct self-tail-call loops to encode large byte lists and avoids copying a string suffix for each PEG literal test. Generation 1 rebuilds the same compiler source closure byte-for-byte, and generation 2 passes the same execution fixtures and diagnostic checks. Bootstrap compilation interns literal strings, uses compact open-record layout tags, and reclaims temporary PEG allocations after each application module parse. The parser result is copied by its typed layout; pre-existing values are retained, and pointer-based caches are invalidated at the checkpoint. Upstream `Set.map` now links unchanged: multiple constrained variables share a private vector of comparison witnesses.
