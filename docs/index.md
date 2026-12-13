---
title: Getting started
status: reference
---

# MicroElm

MicroElm compiles pure Elm functions into standalone WebAssembly libraries. Your host calls the exported functions directly and owns the application lifecycle.

See the [[roadmap|language roadmap]] for the current milestone and the [[compatibility|compatibility scorecard]] for examples checked against stock Elm.

## Try a function

From the repository root, run `nix develop` to enter the development shell, then `make run`. Open the [workbench](http://127.0.0.1:8888/), paste this module, and select **Compile to Wasm**:

```elm
module Greeting exposing (greet)

greet : String -> String
greet name =
    "Hello, " ++ name ++ "!"
```

Enter `World` and select **Call**. The result is `Hello, World!`. Download the Wasm file to use it outside the workbench.

## Remove duplicate words and lengths

Open **Generic equality: unique words and lengths**. Both functions use the same `unique : List a -> List a` helper, which preserves the first occurrence of each item. For `one two one 🚀 four`, `words` returns `"one two 🚀 four"` and `lengths` returns `"3, 2, 4"`. The rocket takes two UTF-16 units. The first call compares strings, the second compares integers, and neither needs an equality callback from the host.

## Build a list of functions

Open **Curried callbacks: a list of functions**. `List.map String.append [ "Start: ", "End: " ]` supplies only the first argument of each append. The result is a list of functions, each remembering a different prefix. Call `labels` with `Go` to get `"Start: Go | End: Go"`. In `total`, mapping `(+)` over three offsets works the same way. Calling `total 14` adds 12, 14 and 16 to give 42.

## Try polar coordinates

Open **Polar coordinates: Float text and angles**. Call `distance` with the strings `3` and `4e0` to get `"5"`. This parses the two coordinates with `String.toFloat`, converts them with `toPolar`, then formats the radius with `String.fromFloat`. Invalid input returns `"Invalid coordinates"`. The other exports use Float directly: `heading 0 1` returns 90 degrees and `vertical 5 90` returns 5.

## Try Unicode string functions

Open **Unicode: casing and character traversal**. Call `shout` with `  Straße!  ` to get `STRASSE!`. Compare `lowercase "ΟΣ ΟΣΑ"` → `"ος οσα"`: the last sigma in the first word changes form. Try `backwards "A🚀B"` → `"B🚀A"` and `digits "Room 42"` → `"42"`. Reversal keeps UTF-16 surrogate pairs together, but does not group combining marks with their base characters.

## Parse and total signed integers

Open **Parse and total signed integers** and enter `40 +5 ignored -3`. The `total` export returns `42`, and `largest` returns `40`. Both split the input with `String.words` and use `List.filterMap String.toInt` to keep only valid integers. If no words parse, both exports return zero.

## Call an operator as a function

Open **Operator values: partial application and composition**. Call `twice 40` to get `42`: `inc = (+) 1` supplies the first argument of addition, and `twice = inc >> inc` applies it twice. Try `divide 3 2` for `1.5`, or `check 42` for `True`. The host calls ordinary Wasm functions, not closure pointers.

## Try numeric polymorphism

Choose **Numbers: shared Int and Float arithmetic**, then compile. Both `squareInt` and `squareFloat` call the same `square : number -> number` helper. Try `12` and `1.5` to get `144` and `2.25`. The host only sees the concrete signatures. For a square root, call `power` with `9` and `0.5`.

## Update two record layouts

Open **Extensible records: one update, two layouts** and call `score 15`. The result is `42`: the original count (15), the updated count (16), the untouched bonus (10) and the second counter (1). The same unannotated `increment` helper works on records with a bonus or a label. The exported function still takes and returns an Int.

## Try inference without annotations

Compile **Inferred exports: no type annotations**. The host sees `greet : String -> String`, `isPositive : Int -> Bool` and `half : Float -> Float`. The two mutually recursive helpers behind `isEven` are private. For a polymorphic example, switch back to **Numbers**, remove only the `square : number -> number` line and recompile. Both square exports still work.

## Pass mixed types

Select **Host ABI: Bool, Float and String to Bytes** and compile it. In `pack`, check **active**, enter `21.5` for **value** and `Lab` for **name**, then click **Call**. Copy the eight hex bytes `01 00 00 ac 41 4c 61 62` into the readers:

| Export | Result |
| --- | --- |
| `isActive` | `true` |
| `reading` | `21.5` |
| `label` | `Lab` |

The host passes the number as an f64 and the name as UTF-16. The Elm code chooses a different format for the packet: a flag byte, a little-endian f32, and UTF-8 text. Try changing the first byte to `00` and calling `isActive` again.

## Use a library from your host

Read the [[host-abi|host ABI]] for the supported types, buffer lifetime, optional JSON metadata, and a JavaScript example that calls Wasm without a binding generator.

## Verify the compiler

Run `make self-host` to build the Wasm compiler, have it rebuild itself, and compare the two binaries. The [[self-hosting|self-hosting inventory]] explains the compiler's dependencies and private bootstrap protocol.
