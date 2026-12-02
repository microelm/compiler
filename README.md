# MicroElm

MicroElm is an experimental Elm-to-WebAssembly compiler, implemented in Elm. The current target is a module of plain functions that a Wasm host can call—not the Elm Architecture (TEA) or a browser application runtime.

## Try it

Run `direnv allow` once to load the pinned Nix development shell (Elm 0.19.1, Node 24, Python 3, and GNU Make). Without direnv, use `nix develop`; the same tools also work if installed manually.

Run `make run` and open <http://127.0.0.1:8888/>. Choose an example, click **Compile to Wasm**, and call its exports. Arguments and results are signed 32-bit integers. The workbench shows parse locations and compiler errors, lets you jump to the offending source, and offers the `.wasm` binary for download. The legacy PEG editor is still available at `playground.html`.

`make build` produces a static site in `build.nosync/`. `make test-compiler test-wasm` (Node 24) exercises the PEG engine, compiles source examples, and calls the resulting Wasm exports.

## Compiler stages

1. [`MicroElm.Parser`](src/MicroElm/Parser.elm) runs the vendored Elm PEG engine and builds a source AST with half-open UTF-16 spans. It handles module headers, exports, comments, optional type signatures, arithmetic, full calls, integer comparisons, `if … then … else`, local values and functions in `let … in`, and custom types with constructor patterns in `case`.
2. [`MicroElm.Compiler`](src/MicroElm/Compiler.elm) resolves names, checks arities and conditional types, and lowers the AST to indexed Wasm. Calls can refer to later definitions. Local bindings may refer to later siblings; the compiler initializes them in dependency order and rejects cycles and shadowing. Local values can be `Int`, `Bool`, or a custom type. Fully applied local calls are lifted to private Wasm functions; captured values are passed as hidden parameters. Top-level and local annotations may name `Int`, `Bool`, or a custom type as parameters or results. Unannotated top-level signatures and unannotated local parameters default to `Int`. An annotated helper can call itself using ordinary Wasm calls and receives the same captures on each call. The exported function ABI still takes and returns `i32` integers.
3. [`Wasm.Core`](src/Wasm/README.md) encodes the module as raw Wasm bytes. Elm ports and JavaScript are only the browser workbench adapter; the compiler's entry point is the pure `MicroElm.Compiler.compile { prelude, modules } applicationSource` function.

Seven of the original eight examples run through this path. V006 still needs new language features: it uses the floating-point `/` operator and `remainderBy`. This is not a full Elm parser: imports, `let` pattern bindings, mutually recursive sibling helpers, and higher-order calls are not supported yet. Recursive local calls are not optimized into tail calls. A multiline function body must be indented. Multiline `if` branches are indented relative to the `if` line, and a separate `else` line aligns with it. Multiline `let` bindings share one indentation level below `let`, a separate `in` aligns with `let`, and its result expression can start on that line or at the same or greater indentation on the next. General Elm layout (such as multiline applications) is not implemented.

Custom types can be recursive and take type parameters, such as `type Chain a = End | Link a (Chain a)`. Constructors infer type arguments from their fields; the same declaration can be used as `Chain Int` or `Chain Expr`. Private top-level annotations can quantify type variables, as in `length : Chain a -> Int`. Each call infers its own type arguments, but all calls share one Wasm function. Local annotations still require concrete types. Ambiguous `case` subjects such as bare `End` still need a typed binding first. `case` supports nested constructor patterns like `Add (Literal x) (Literal y)` and reports missing or unreachable branches. A name binds the matched value, and `_` ignores it; both can be used as a fallback arm. The arms share an indentation level, and a multiline arm body is indented below its pattern. Custom values stay internal: private top-level functions and local functions can accept and return them, but the host ABI stays `Int`-only. Use an explicit `exposing` list when a module includes private helpers with non-`Int` signatures. Try **Recursive types: expression trees** for private `build` and `eval` functions, **Parameterized types: Chain Int and Chain Expr** for two instantiations of the same type, or **Polymorphic functions: one length helper** to use one function at both types. [`CustomRuntime`](src/MicroElm/CustomRuntime.elm) stores values in a private linear-memory arena, reset on each host call and bounded to 16 MiB per invocation.

Pairs and triples work in expressions, type signatures, and `case` patterns, including when nested in a custom value. Try **Tuples: return a value and offset** in the workbench. Tuples stay private to Wasm; tuple patterns in `let` bindings and function parameters are not supported yet.

Lists support `List a` in signatures, literals (`[]` and `[x, y]`), right-associative `::`, and both forms in `case` patterns. Elements must agree on one type. Try **Lists: sum with head and tail** in the workbench. List values are private to Wasm. The compiler reads [`src/core/Prelude.elm`](src/core/Prelude.elm) separately and applies its default imports to application modules, not to core modules. [`src/core/List.elm`](src/core/List.elm) defines the list type and the function behind `::` and `(::) head tail`; its private names do not enter the application scope or Wasm exports. List literals and patterns still use the constructors directly. Only the trusted core can declare this operator. General imports, custom fixities, partial application, and the rest of the `List` library are not supported yet.

The prelude also exposes [`Maybe(..)`](src/core/Maybe.elm) and [`Result(..)`](src/core/Result.elm). An import of the form `import Name exposing (Name(..))` loads a core module that defines and exposes one custom type of that name. Try **Maybe and Result: read a digit** in the workbench. Helpers such as `Maybe.map` and general application imports are not supported yet.

## Path toward self-hosting

- Add record literals, named fields, and updates so the compiler can represent its own state.
- Add inferred polymorphism and higher-order functions.
- Expand the integer operators and multiline expression support, with execution tests for each new construct.
- Extend the scope analysis to support mutually recursive groups and functions as values.
- Extend name resolution and type checking across modules. Use the compiler's own dependencies to prioritize support.
- Compile the compiler itself to Wasm and have it compile a second generation. Run the same exported-function tests against both generations. Keep TEA outside this milestone.