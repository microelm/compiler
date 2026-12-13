---
title: MicroElm host ABI v1
status: reference
---

# MicroElm host ABI v1

A library is a standalone WebAssembly module. It needs no imports, scheduler, JavaScript runtime, metadata file or Elm ports. The compiler uses inferred or declared function types to select the Wasm lanes. For example, `greet name = "Hello " ++ name` infers `String -> String`. If a function is polymorphic, give the export a concrete signature or expose a concrete wrapper instead. Type aliases are resolved before lowering. This contract is separate from the [[self-hosting#Bootstrap transport proof|compiler bootstrap mailbox]].

| Elm | Wasm parameters or results | Contract |
| --- | --- | --- |
| `Int` | `i32` | Signed. Results keep the low 32 bits. |
| `Float` | `f64` | IEEE 754 double. |
| `Bool` | `i32` | `0` or `1`. |
| `()` | no lanes | No argument or result in Wasm. |
| `String` | `i32, i32` | Byte address, number of UTF-16LE code units. No terminator or BOM processing. |
| `Bytes` | `i32, i32` | Byte address, number of bytes. |

Concatenate the lanes of the arguments in declaration order. Buffer results use Wasm multi-value returns, not a pointer to a descriptor. For example, `String -> () -> Bool -> Bytes` lowers to `(i32, i32, i32) -> (i32, i32)`. Empty buffers have length zero. Address zero is valid. Do not assume alignment. Other types, including callbacks, records, lists, and unconstrained type variables, cannot cross this boundary.

## Lifetime

Only modules with at least one buffer in an export signature expose these additional names:

- `memory`: the instance's unshared linear memory. The Elm export name `memory` is reserved for these libraries.
- `__microelm_reset : () -> ()`: rewind the arena. All previous addresses become invalid. This does not shrink or scrub memory.
- `__microelm_alloc : (i32) -> i32`: reserve the given **byte count** and return its start address.

For one request, reset, allocate and populate input buffers, call the function, and read or copy the output. The host owns the lifetime: no export implicitly resets a buffer-enabled module, even a scalar function. You can pass a returned buffer to another compatible function before resetting. Input and output bytes remain stable until reset. There is no individual free. Scalar-only libraries keep their private per-call reset behavior.

The host is trusted. Use valid lengths, addresses, boolean values and argument types. Write only to buffers you allocated, never to internal storage or returned buffers. Do not use the same instance concurrently. This is not a security boundary: the exported memory contains internal data, and an in-bounds but invalid pointer may read unrelated data. Elm values are immutable, but evaluation still allocates temporaries. The 16 MiB instance limit includes input, internal representations, intermediate values and output. A UTF-16 unit currently occupies eight bytes internally. Oversized allocations, invalid memory accesses and other runtime errors can trap. Discard failed results and reset before reuse.

**Reacquire views after every allocation or call that can grow memory.** JavaScript `memory.grow` can detach the old `ArrayBuffer` even though the numeric offsets still work.

## Example without a binding generator

Pin `elm/bytes` 1.0.8 in the application's `elm.json` and save `src/Message.elm`:

```elm
module Message exposing (encode)

import Bytes exposing (Bytes)
import Bytes.Encode as Encode

encode : String -> Bytes
encode text =
    Encode.encode (Encode.string text)
```

Run `make build` in the MicroElm checkout, then from the application directory:

```sh
node /path/to/microelm/tools/compile.cjs Message message.wasm
```

Given `binary` containing `message.wasm`:

```js
const { instance } = await WebAssembly.instantiate(binary);
const wasm = instance.exports;
const text = 'hello 🚀';
wasm.__microelm_reset();
const p = wasm.__microelm_alloc(text.length * 2);
const view = new DataView(wasm.memory.buffer);
for (let i = 0; i < text.length; i++) {
    view.setUint16(p + 2 * i, text.charCodeAt(i), true);
}
const [offset, size] = wasm.encode(p, text.length);
const utf8 = new Uint8Array(wasm.memory.buffer, offset, size).slice();
wasm.__microelm_reset(); // utf8 is an independent copy
```

The optional `--metadata message.json` flag writes a separate file without changing the binary:

```json
{
  "abi": 1,
  "module": "Message",
  "exports": [
    { "name": "encode", "parameters": ["text"], "inputs": ["String"], "result": "Bytes" }
  ]
}
```

`parameters` and `inputs` describe Elm arguments, including unit, not flattened lanes. The [workbench adapter](https://github.com/microelm/compiler/blob/release/src/script/playground/host.js) is an optional consumer. It resets before each invocation and copies out results. The browser displays bytes as hexadecimal pairs.

## Binary codecs

The compiler projects the original `Bytes` and `Bytes.Encode` sources from [elm/bytes 1.0.8](https://github.com/elm/bytes/tree/1.0.8) ([license](https://github.com/microelm/compiler/blob/release/src/core/LICENSE.elm-bytes)). The kernels are implemented in Wasm. `Bytes.Decode` is a MicroElm implementation of the public decoder API: it checks each read and propagates `Nothing` instead of catching JavaScript exceptions. It rejects malformed or truncated UTF-8. UTF-8 encoding replaces unpaired surrogates with U+FFFD; direct `String` transfers preserve the original code units. `Bytes.getHostEndianness` (a `Task`) and structural equality on opaque `Bytes` are not supported. Choose `LE` or `BE` explicitly for multibyte numeric codecs.
