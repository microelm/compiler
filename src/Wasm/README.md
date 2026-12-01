# WebAssembly Core 3.0 binary encoder

New compiler stages can use `Wasm.Core` to build a module and emit `.wasm` bytes, entirely in Elm. `Wasm.Core.Instruction` has a constructor and binary encoding for every instruction in the pinned [Core 3.0 opcode index][opcodes] (497 constructors). `else` and `end` are emitted by the enclosing syntax; reserved opcodes are excluded. This target does not include extensions outside that spec, such as threads/atomics, or the Component Model.

```elm
import Wasm.Core as Core
import Wasm.Core.Instruction as Op
import Wasm.Core.Type as Type


answer : Result String (List Int)
answer =
    let
        mod =
            Core.empty
    in
    Core.encode
        { mod
            | types =
                [ [ { final = True, supertype = Nothing, composite = Type.FunctionType [] [ Type.I32 ] } ] ]
            , functions = [ { typeIndex = 0, locals = [], body = [ Op.I32Const 42 ] } ]
            , exports = [ { name = "answer", description = Core.FunctionRef 0 } ]
        }
```

- `Core.encode` returns bytes in file order. `Core.encodeInto` takes an `addByte` function if the caller already has a byte builder or output buffer.
- Indices are zero-based. Imports of each kind come before definitions of that kind. `types` is a list of recursion groups; type indices count the individual subtypes across those groups.
- For exact `i64`, `f64`, and `u64` values, use `{ high, low }` with two unsigned 32-bit words. `F32Const` and `F64Const` take raw IEEE bit patterns. `V128Const` takes 16 bytes in wire order. Memarg alignment is a base-two exponent, not a byte count.
- The encoder checks binary operand sizes and ranges, but does not check stack types or resolve references. The compiler must build a valid module. There is no decoder or WAT printer for this AST.

The original `Wasm.Module`, `Wasm.Instruction`, and `Wasm.Encode` remain in place for the existing playground versions, which have not migrated to `Wasm.Core`.

## Checks

- `make test-wasm` (Elm 0.19.1, Node 24): compiles the encoder with `--optimize`, checks wire bytes, and instantiates and runs sample modules.
- `python3 tools/generate-wasm-instructions.py --check`: checks the committed instruction file against the pinned opcode index. Python and network access are only needed for generator maintenance, not to compile or run the encoder. The generator also accepts a local copy of the exact snapshot with `--source`.

[opcodes]: https://github.com/WebAssembly/spec/blob/a3cfcf280eb1f136c24a40280907988d938cbf4e/core/appendix/index-instructions.html
