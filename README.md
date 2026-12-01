# MicroElm

MicroElm is an experimental Elm-to-WebAssembly compiler, implemented in Elm. The current target is a module of plain functions that a Wasm host can call—not the Elm Architecture (TEA) or a browser application runtime.

## Try it

Run `direnv allow` once to load the pinned Nix development shell (Elm 0.19.1, Node 24, Python 3, and GNU Make). Without direnv, use `nix develop`; the same tools also work if installed manually.

Run `make run` and open <http://127.0.0.1:8888/>. Choose an example, click **Compile to Wasm**, and call its exports. Arguments and results are signed 32-bit integers. The workbench shows parse locations and compiler errors, lets you jump to the offending source, and offers the `.wasm` binary for download. The legacy PEG editor is still available at `playground.html`.

`make build` produces a static site in `build.nosync/`. `make test-compiler test-wasm` (Node 24) exercises the PEG engine, compiles source examples, and calls the resulting Wasm exports.

## Compiler stages

1. [`MicroElm.Parser`](src/MicroElm/Parser.elm) runs the vendored Elm PEG engine and builds a source AST with half-open UTF-16 spans. It handles module headers, exports, comments, optional `Int` signatures, arithmetic, full calls, integer comparisons, `if … then … else`, local values and functions in `let … in`, and custom types with constructor patterns in `case`.
2. [`MicroElm.Compiler`](src/MicroElm/Compiler.elm) resolves names, checks arities and conditional types, and lowers the AST to indexed Wasm. Calls can refer to later definitions. Local bindings may refer to later siblings; the compiler initializes them in dependency order and rejects cycles and shadowing. Local values can be `Int`, `Bool`, or a custom type. Fully applied local calls are lifted to private Wasm functions; captured values are passed as hidden parameters. Local function parameters are `Int`, while the inferred result can also be `Bool` or a custom type. Local declarations can also have explicit `Int` or `Int -> … -> Int` annotations. An annotated helper can call itself using ordinary Wasm calls and receives the same captures on each call. The exported function ABI still takes and returns `i32` integers.
3. [`Wasm.Core`](src/Wasm/README.md) encodes the module as raw Wasm bytes. Elm ports and JavaScript are only the browser workbench adapter; the compiler's entry point is the pure `MicroElm.Compiler.compile` function.

Seven of the original eight examples run through this path. V006 still needs new language features: it uses the floating-point `/` operator and `remainderBy`. This is not a full Elm parser: imports, `let` pattern bindings, mutually recursive sibling helpers, and higher-order calls are not supported yet. Recursive local calls are not optimized into tail calls. A multiline function body must be indented. Multiline `if` branches are indented relative to the `if` line, and a separate `else` line aligns with it. Multiline `let` bindings share one indentation level below `let`, a separate `in` aligns with `let`, and its result expression can start on that line or at the same or greater indentation on the next. General Elm layout (such as multiline applications) is not implemented.

Custom types are nonrecursive and have no type parameters. A constructor takes zero fields or one `Int`. `case` checks that all constructors are covered once; a payload can be bound or ignored with `_`. The arms share an indentation level, and a multiline arm body is indented below its pattern. Custom values are internal: signatures and function parameters do not yet accept custom types. [`CustomRuntime`](src/MicroElm/CustomRuntime.elm) stores values in a private linear-memory arena, reset on each host call and bounded to 16 MiB per invocation.

## Path toward self-hosting

- Extend constructor fields and patterns to support recursive custom types, so MicroElm can represent tree-shaped ASTs.
- Expand the integer operators and multiline expression support, with execution tests for each new construct.
- Extend the scope analysis to support mutually recursive groups and functions as values.
- Extend name resolution and type checking across modules. Use the compiler's own dependencies to prioritize support.
- Compile the compiler itself to Wasm and have it compile a second generation. Run the same exported-function tests against both generations. Keep TEA outside this milestone.