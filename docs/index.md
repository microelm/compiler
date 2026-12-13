---
title: Getting started
status: reference
---

# MicroElm

MicroElm compiles pure Elm functions into standalone WebAssembly libraries. Your host calls the exported functions directly and owns the application lifecycle.

## Try a function

From the repository root, run `nix develop` to enter the development shell, then `make run`. Open the [workbench](http://127.0.0.1:8888/), paste this module, and select **Compile to Wasm**:

```elm
module Greeting exposing (greet)

greet : String -> String
greet name =
    "Hello, " ++ name ++ "!"
```

Enter `World` and select **Call**. The result is `Hello, World!`. Download the Wasm file to use it outside the workbench.

## Use a library from your host

Read the [[host-abi|host ABI]] for the supported types, buffer lifetime, optional JSON metadata, and a JavaScript example that calls Wasm without a binding generator.

## Verify the compiler

Run `make self-host` to build the Wasm compiler, have it rebuild itself, and compare the two binaries. The [[self-hosting|self-hosting inventory]] explains the compiler's dependencies and private bootstrap protocol.
