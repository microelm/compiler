---
title: Language roadmap
status: in-progress
---

# Language roadmap

**Goal:** compile unchanged pure Elm 0.19.1 modules and packages into standalone WebAssembly libraries. Keep the [[host-abi|host ABI v1]] stable while improving what can run behind it.

**Milestone 6: Pure core APIs — inventory and package checks complete.** The [[compatibility#Pure core inventory|core inventory]] now has a stock Elm execution probe for each of the 236 public values and operators. Each probe checks one use, not every type, input or combination. For example, the `never` probe checks passing it as a callback on an `Ok` value; there is no `Never` input to supply.

The initial gaps in `round`, `truncate`, `String.toInt` and `List.sum` are resolved. Try [[index#Parse and total signed integers|parsing a list of signed integers]]. String traversal and casing use native Wasm. Casing follows Unicode 16.0, including multi-character expansions and Greek final sigma. The locale-specific Char functions use default Unicode casing because the host ABI has no locale. The compiler links the upstream `never` body while keeping the recursive constructor of `Never` private. Float text conversions run in Wasm, including shortest round-trip formatting and subnormal numbers. The trigonometric probes include large-angle reduction and [[index#Try polar coordinates|polar conversions]]. Results can differ from JavaScript math in the last digits. All 236 inventory probes now pass.

Arithmetic continuations, ignored bindings, built-in operator values and concrete [[index#Call an operator as a function|function-valued exports]] now work. Both unchanged Elm modules from `elm/parser` 1.1.0 run with seven private Elm helpers compiled to Wasm. The [parser fixture](https://github.com/microelm/compiler/blob/release/tests/compat/src/Parsing.elm) agrees with stock Elm on numbers, optional trailing separators, failed parses and Unicode positions. Run `make test-compat` with that package installed or set `ELM_PARSER_SOURCE` to its unpacked release for the stock comparison. The compiler recognizes the package's two fixities, not arbitrary infix declarations. Large scans can still exhaust the arena. The fixture now chains `|=` and `|.` with a two-argument custom constructor and a three-argument position callback. The compiler adapts flat callbacks to unary calls when a combinator expects one argument at a time. Higher-order inference can still require explicit callback types.

The full unchanged [elm-community/list-extra 8.7.0](https://github.com/elm-community/list-extra/tree/8.7.0) module compiles. The [fixture](https://github.com/microelm/compiler/blob/release/tests/compat/src/Lists.elm) compares selected operations against stock Elm, including stable sorting, grouping, deduplication and permutations. Its helpers rely on implicit `Basics.Order`, local patterns shadowing imported names, and generic equality through recursive calls. Try [[index#Remove duplicate words and lengths|unique words and lengths]]. Helpers needing multiple independent equality parameters or both equality and ordering evidence remain outside this check.

The unchanged [elm-community/basics-extra 4.1.0](https://github.com/elm-community/basics-extra/tree/4.1.0) module runs in the package comparison and both compiler generations. A constrained alias like `atMost = min` now receives the comparison type from its caller, so the same function can bound integers, floats and strings.

Explicit and inferred extensible record updates and patterns preserve extra fields. Try [[index#Update two record layouts|one helper with two record layouts]]. Private top-level helpers can infer `appendable`, `compappend` and `comparable`. Ordering supports Float values, including those nested in lists and tuples. These cases do not establish full row inference for arbitrary combinations of local functions, callbacks and recursive definitions.

The [[index#Try inference without annotations|inference examples]] cover concrete exports, independent let functions and lambdas, fresh local annotation variables, inferred numeric helpers and top-level mutual recursion. These are not full Elm inference: local mutual recursion is still unsupported, and complex captured or recursive helpers can require annotations. The [[compatibility|executable scorecard]] tracks individual programs and includes an [[compatibility#Pure core inventory|inventory of all 11 pure core modules]].

The numeric probes cover explicit and inferred `number` signatures. Try the [[index#Try numeric polymorphism|Numbers example]]. Remaining differences include negative integer powers and rounding of fractional powers; see the [numeric notes](https://github.com/microelm/compiler/blob/release/README.md).

| Milestone | State | Completion criteria |
| --- | --- | --- |
| 1. Compatibility inventory | Complete | Track representative language cases, inventory the public pure APIs of pinned `elm/core` by module, and distinguish untested APIs from known gaps. |
| 2. Numbers | Complete with documented differences | Decimal and exponent literals, negation, arithmetic, powers, equality, ordering and `number` work for both concrete and polymorphic code. Check precision and boundary cases against stock Elm. |
| 3. Type inference | Core cases complete | Infer concrete exports before ABI selection. Generalize local functions and lambdas, check polymorphic annotations, and infer mutually recursive groups. Reject ill-typed and ambiguous uses. |
| 4. Structural polymorphism | Core cases complete | Infer record fields, read, update and destructure extensible records without losing extra fields. Support Elm's built-in `appendable`, `compappend` and remaining `comparable` cases. |
| 5. Syntax and application | Core cases complete | Handle remaining operator values, multiline expressions, ignored bindings, function-valued definitions and package fixities. Check invalid layouts as well as valid ones. |
| 6. Pure core APIs | Complete with documented differences | Exercise the in-scope APIs from the inventory, implement missing native operations in Wasm and run unchanged packages against the stock Elm oracle. Document any remaining exceptions. |

## How to track progress

1. Add a small stock-valid example in [the probe list](https://github.com/microelm/compiler/blob/release/tests/compat/milestones.cjs). Keep existing passing cases when adding harder ones.
2. Run `make doc-assets`. Review the diff in `docs/compatibility.md` and commit it with the change. A new gap in a previously passing case needs investigation. The generator records known gaps; it does not treat them as test failures.
3. Run `make validate-docs` and preview with `make serve-docs`. Neither command rebuilds the scorecard.
4. Change the milestone state here when its completion criteria are met. Passing every sample alone is not enough.

## Checks for compiler changes

- Add permanent regression tests for new behavior, including rejection of invalid Elm. Run `make test-compiler test-wasm`.
- Run `make test-compat` for unchanged application and package fixtures. Preserve upstream sources rather than editing them to fit the compiler.
- Run `make self-host`. Both compiler generations must pass the same fixtures and produce [[self-hosting|byte-identical compiler binaries]].

## Outside this roadmap

The host owns I/O, scheduling and application state. Ports, effect modules, TEA, persistent Wasm state, garbage collection and additional host types are separate design decisions, not requirements for these milestones.
