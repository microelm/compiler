'use strict';

const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const { encodeRequest, decodeResponse } = require('./bootstrap-protocol.cjs');

const repo = path.resolve(__dirname, '..');
const read = file => fs.readFileSync(path.join(repo, file), 'utf8');
const modules = (root, names) => names.map(name => ({ name, source: read(`${root}/${name.replaceAll('.', '/')}.elm`) }));
const core = {
    prelude: read('src/core/Prelude.elm'),
    modules: modules('src/core', ['Basics', 'Bitwise', 'Char', 'Elm.JsArray', 'List', 'Maybe', 'Result', 'Set', 'String', 'Tuple']),
};
const closure = [
    ...modules('src', ['MicroElm.Compiler', 'MicroElm.Bindings', 'MicroElm.CustomRuntime', 'MicroElm.Infer', 'MicroElm.Kind', 'MicroElm.Parser', 'MicroElm.Patterns',
        'Wasm.Core', 'Wasm.Core.Bytes', 'Wasm.Core.Immediate', 'Wasm.Core.Instruction', 'Wasm.Core.Type']),
    ...modules('deps/elm-peg/src', ['Peg', 'Peg.Parse', 'Peg.PegInPeg', 'Peg.Rule']),
    ...modules('src/core', ['Array', 'Dict']),
];
const entry = read('src/MicroElm/Bootstrap.elm');

function stock(Elm, source, libraries, bootstrap) {
    return new Promise(resolve => {
        const worker = Elm.MicroElm.Workbench.init({ flags: core });
        worker.ports.compiled.subscribe(resolve);
        worker.ports[bootstrap ? 'compileBootstrapModules' : 'compileModules'].send({ entry: source, modules: libraries });
    });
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
    { name: 'signed Int', entry: 'module Demo exposing (answer)\nanswer n = n + 1', libs: [], input: [-2147483648, 41, 2147483647], expected: [-2147483647, 42, -2147483648] },
    { name: 'module and UTF-16', entry: 'module Demo exposing (answer)\nimport Token\nanswer n = if String.length Token.word == 2 then n + 2 else 0',
        libs: [{ name: 'Token', source: 'module Token exposing (word)\nword : String\nword = "🚀"' }], input: [40, -2], expected: [42, 0] },
    { name: 'parse diagnostic', entry: 'module Demo exposing (answer)\nanswer = String.length "🚀" +', libs: [], expected: null },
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
        fixtures.forEach((fixture, index) => {
            const reference = oracle[index];
            console.log(`${label}: ${fixture.name}`);
            const result = compileInWasm(wasm, fixture.entry, fixture.libs, false);
            assert.deepEqual(result.error, reference.error, `${label}: ${fixture.name}`);
            if (fixture.expected === null) {
                assert.notEqual(reference.error, null);
            } else {
                const outputs = fixture.input.map(machine(result, `${label}: ${fixture.name}`).answer);
                assert.deepEqual(outputs, fixture.expected);
            }
        });
    };
    verify(first, 'generation 1');
    console.log('Generation 1 passes the execution fixtures.');

    const second = machine(compileInWasm(first, entry, closure, true), 'generation 1 rebuilding the compiler');
    verify(second, 'generation 2');
    console.log('Generation 2 passes the same execution fixtures.');
}

main().catch(problem => {
    console.error(problem instanceof WebAssembly.RuntimeError || problem instanceof RangeError ? problem.stack : problem.message);
    process.exitCode = 1;
});
