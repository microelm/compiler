'use strict';

const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const { encodeRequest, decodeResponse } = require('./bootstrap-protocol.cjs');

const { read, modules, core, request } = require('./workbench.cjs');
const closure = [
    ...modules('src', ['MicroElm.Compiler', 'MicroElm.Bindings', 'MicroElm.ByteRuntime', 'MicroElm.CustomRuntime', 'MicroElm.Decimal', 'MicroElm.FloatText', 'MicroElm.Trigonometry', 'MicroElm.Infer', 'MicroElm.Kind', 'MicroElm.Parser', 'MicroElm.Patterns',
        'Wasm.Core', 'Wasm.Core.Bytes', 'Wasm.Core.Immediate', 'Wasm.Core.Instruction', 'Wasm.Core.Type']),
    ...modules('deps/elm-peg/src', ['Peg', 'Peg.Parse', 'Peg.PegInPeg', 'Peg.Rule']),
    ...modules('src/core', ['Array', 'Dict']),
];
const entry = read('src/MicroElm/Bootstrap.elm');

function stock(Elm, source, libraries, bootstrap) {
    return request(Elm, bootstrap ? 'compileBootstrapModules' : 'compileModules', { entry: source, modules: libraries });
}

function machine(artifact, label) {
    if (artifact.error) {
        const { stage, message, offset } = artifact.error;
        throw new Error(`${label}: ${stage}: ${message}${offset === null ? '' : ` (UTF-16 offset ${offset})`}`);
    }
    const binary = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(binary), []);
    const { exports } = new WebAssembly.Instance(binary);
    return exports;
}

function compileInWasm(wasm, source, libraries, bootstrap) {
    const wire = encodeRequest(core, libraries, source, bootstrap);
    assert.equal(wasm.begin(wire.length), 0, `Cannot transfer ${wire.length} UTF-16 units`);
    for (let i = 0; i < wire.length; i++) assert.equal(wasm.pushUnit(wire.charCodeAt(i)), 0);
    assert.equal(wasm.run(), 0, 'Bootstrap mailbox rejected the compiler result');
    const length = wasm.resultLen();
    assert.ok(length > 0);
    const packet = Uint8Array.from({ length }, (_, i) => wasm.resultAt(i));
    return decodeResponse(packet);
}

const fixtures = [
    { name: 'unchanged list-extra', entry: read('tests/compat/src/Lists.elm'), exported: 'score',
      libs: modules('deps/list-extra/src', ['List.Extra']), input: [1, 2, 40], expected: [42715, 32437, 51742] },
    { name: 'unchanged basics-extra', entry: read('tests/compat/src/Helpers.elm'), exported: 'score',
      libs: modules('deps/basics-extra/src', ['Basics.Extra']), input: [44, 0], expected: [12, 4] },
    { name: 'unchanged elm/parser', entry: `module Demo exposing (answer)
import Parsing
answer n = Parsing.total ("[" ++ String.fromInt n ++ ",0x2]") + Parsing.point "4,2"`,
      libs: [...modules('src/core', ['Dict', 'Elm.Kernel.Parser']), ...modules('deps/elm-parser/src', ['Parser', 'Parser.Advanced']),
          ...modules('tests/compat/src', ['Parsing'])], input: [40, 0], expected: [84, 44] },
    { name: 'decimal literals', entry: 'module Demo exposing (answer)\nanswer : Float -> Float\nanswer x = x * -1.25e+1 + 0.1', libs: [], input: [0, 2], expected: [0.1, -24.9] },
    { name: 'binary64 boundaries', entry: `module Demo exposing (answer)
answer : Int -> Float
answer n =
    if n == 0 then -0.0 else if n == 1 then 5E-324 else if n == 2 then 1.7976931348623157e308 else 1.00000000000000011102230246251565404236316680908203125`,
        libs: [], input: [0, 1, 2, 3], expected: [-0, Number.MIN_VALUE, Number.MAX_VALUE, 1] },
    { name: 'combined constraints', entry: `module Demo exposing (answer)
ordered x y = if x < y then x ++ y else y ++ x
answer n = if ordered "b" "a" == "ab" && ordered [ 1.5 ] [ -0.5 ] == [ -0.5, 1.5 ] then n else 0`,
        libs: [], input: [42], expected: [42] },
    { name: 'opaque Never', entry: `module Demo exposing (answer)
unwrap : Result Never Int -> Int
unwrap value =
    case value of
        Err error -> never error
        Ok n -> n
answer n = unwrap (Ok n)`, libs: [], input: [42], expected: [42] },
    { name: 'Unicode casing', entry: `module Demo exposing (answer)
answer n =
    if String.toUpper "ßﬃ" == "SSFFI" && String.toLower "ΟΣ" == "ος" && String.fromChar (Char.toUpper 'ﬃ') == "FFI" then n else 0`,
        libs: [], input: [42], expected: [42] },
    { name: 'string traversal', entry: `module Demo exposing (answer)
answer n =
    let
        text = String.trim "  a🚀1 "
        mapped = String.map (\\c -> if c == 'a' then '🚀' else c) text
    in
    if String.endsWith "🚀🚀" (String.reverse mapped) && String.foldr String.cons "" text == text && String.any Char.isDigit text then
        n + String.length (String.filter Char.isDigit text)
    else
        0`, libs: [], input: [41], expected: [42] },
    { name: 'result equality', entry: `module Demo exposing (answer)
answer n = if Result.andThen Ok (Ok n) == Ok 42 && Char.isAlphaNum 'A' then 1 else 0`, libs: [], input: [42, 0], expected: [1, 0] },
    { name: 'list reductions', entry: `module Demo exposing (answer)
answer n =
    List.map3 (\\a b c -> a + b + c) [ n, 2 ] [ 1, 3 ] [ 1, 4 ]
        |> List.sortWith (\\a b -> compare b a)
        |> List.take 1
        |> List.sum`, libs: [], input: [40, 0], expected: [42, 9] },
    { name: 'polar coordinates', entry: `module Demo exposing (answer)
answer n =
    let
        ( r, a ) = toPolar ( 3, 4 )
        ( x, y ) = fromPolar ( r, a )
    in
    if round (sin 1e300 * 1000) == -818 && abs (asin 0.5 - pi / 6) < 1e-14 then n + round (x + y) else 0`, libs: [], input: [35], expected: [42] },
    { name: 'binary64 text', entry: `module Demo exposing (answer)
answer n = if String.toFloat "5e-324" == Just 5e-324 && String.toFloat "1e+" == Nothing && String.fromFloat 5e-324 == "5e-324" then n else 0`, libs: [], input: [42], expected: [42] },
    { name: 'decimal text', entry: `module Demo exposing (answer)
answer n = Maybe.withDefault 0 (String.toInt (String.padLeft 5 '0' (String.fromInt n)))`, libs: [], input: [42, 12345], expected: [42, 12345] },
    { name: 'numeric conversions', entry: `module Demo exposing (answer)
answer n = round (degrees 180 / pi * 2.5) + truncate -1.75 + clamp 0 40 (abs n)`, libs: [], input: [-50], expected: [42] },
    { name: 'package fixities', entry: `module Demo exposing (answer)
import Parser exposing ((|=), (|.))
answer n = n |= 8 |. 3 |. 2 |= 4`, libs: [{ name: 'Parser', source: `module Parser exposing ((|=), (|.))
infix left 5 (|=) = keeper
infix left 6 (|.) = ignorer
keeper a b = a * 10 + b
ignorer a b = a - b` }], input: [1], expected: [134] },
    { name: 'operator values', entry: `module Demo exposing (answer)
answer n =
    let
        _ = n + 1
    in
    if List.any ((==) n) [ 1, 42 ] then
        (/) 3 2
            + 0.5
    else
        0.0`, libs: [], input: [42, 0], expected: [2, 0] },
    { name: 'signed Int', entry: 'module Demo exposing (answer)\nanswer n = n + 1', libs: [], input: [-2147483648, 41, 2147483647], expected: [-2147483647, 42, -2147483648] },
    { name: 'module and UTF-16', entry: 'module Demo exposing (answer)\nimport Token\nanswer n = if String.length Token.word == 2 then n + 2 else 0',
        libs: [{ name: 'Token', source: 'module Token exposing (word)\nword : String\nword = "🚀"' }], input: [40, -2], expected: [42, 0] },
    { name: 'parse diagnostic', entry: 'module Demo exposing (answer)\nanswer = String.length "🚀" +', libs: [], expected: null },
    ...[
        ['rows', 'score', [15, -6], [42, 0]],
        ['inferred-exports', 'half', [2.5, -1.5], [1.25, -0.75]],
        ['numbers', 'squareFloat', [1.5, -0.5], [2.25, 0.25]],
        ['bitwise', 'secondByte', [42 * 256, -1], [42, 255]],
        ['closures', 'answer', [40], [42]],
        ['destructuring', 'answer', [40], [42]],
        ['higher-order', 'score', [41, -21], [42, -42]],
        ['records', 'score', [20, -20], [42, 0]],
        ['text-literals', 'answer', [[]], [42]],
    ].map(([name, exported, input, expected]) => ({ name, exported, input, expected, libs: [], entry: read(`src/examples/workbench/${name}.txt`) })),
];

async function main() {
    if (!process.argv[2]) throw new Error('Usage: node tools/self-host.cjs <optimized Workbench.js>');
    const { Elm } = require(path.resolve(process.argv[2]));
    const firstArtifact = await stock(Elm, entry, closure, true);
    const first = machine(firstArtifact, 'stock compiler building generation 1');
    if (process.env.MICROELM_DUMP_G1) fs.writeFileSync(process.env.MICROELM_DUMP_G1, Uint8Array.from(firstArtifact.bytes));
    console.log(`Stock compiler emitted generation 1 (${firstArtifact.bytes.length} bytes).`);
    const oracle = await Promise.all(fixtures.map(fixture => stock(Elm, fixture.entry, fixture.libs, false)));
    const verify = (wasm, label) => {
        const buffers = machine(compileInWasm(wasm, read('src/examples/workbench/buffers.txt'), [], false), `${label}: buffer ABI`);
        buffers.__microelm_reset();
        const text = 'hello 🚀';
        const ptr = buffers.__microelm_alloc(text.length * 2);
        Buffer.from(buffers.memory.buffer).write(text, ptr, 'utf16le');
        const encoded = buffers.encode(ptr, text.length);
        assert.deepEqual(Buffer.from(buffers.memory.buffer, ...encoded), Buffer.from(text));
        const [result, units] = buffers.decode(...encoded);
        assert.equal(Buffer.from(buffers.memory.buffer, result, units * 2).toString('utf16le'), text);
        console.log(`${label}: String and Bytes ABI`);
        fixtures.forEach((fixture, index) => {
            const reference = oracle[index];
            console.log(`${label}: ${fixture.name}`);
            const result = compileInWasm(wasm, fixture.entry, fixture.libs, false);
            assert.deepEqual(result.error, reference.error, `${label}: ${fixture.name}`);
            if (fixture.expected === null) {
                assert.notEqual(reference.error, null);
            } else {
                const actual = machine(result, `${label}: ${fixture.name}`);
                const baseline = machine(reference, `Workbench: ${fixture.name}`);
                const name = fixture.exported || 'answer';
                const run = wasm => fixture.input.map(args => wasm[name](...(Array.isArray(args) ? args : [args])));
                assert.deepEqual(Object.keys(actual), Object.keys(baseline), `${label}: ${fixture.name} exports`);
                assert.deepEqual(run(baseline), fixture.expected, `Workbench: ${fixture.name}`);
                assert.deepEqual(run(actual), fixture.expected, `${label}: ${fixture.name}`);
            }
        });
    };
    verify(first, 'generation 1');
    console.log('Generation 1 passes the execution fixtures.');

    const secondArtifact = compileInWasm(first, entry, closure, true);
    const second = machine(secondArtifact, 'generation 1 rebuilding the compiler');
    console.log(`Generation 1 emitted generation 2 (${secondArtifact.bytes.length} bytes).`);
    verify(second, 'generation 2');
    assert.equal(Buffer.compare(Buffer.from(firstArtifact.bytes), Buffer.from(secondArtifact.bytes)), 0, 'Generation 2 differs from generation 1');
    console.log('Generation 2 is byte-identical and passes the same execution fixtures.');
}

main().catch(problem => {
    console.error(problem instanceof WebAssembly.RuntimeError || problem instanceof RangeError ? problem.stack : problem.message);
    process.exitCode = 1;
});
