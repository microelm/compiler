'use strict';

const assert = require('node:assert/strict');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { spawnSync } = require('node:child_process');
const { test } = require('node:test');
const { request } = require('../../tools/workbench.cjs');
const { compileProject } = require('../../tools/compile.cjs');
const { Elm } = require(path.resolve(process.argv[2]));

test('both unchanged elm/parser 1.1.0 modules parse, including their operator declarations', async () => {
    for (const [name, imports] of [
        ['Parser', ['Char', 'Parser.Advanced', 'Set']],
        ['Parser.Advanced', ['Char', 'Elm.Kernel.Parser', 'Set']],
    ]) {
        const source = fs.readFileSync(path.resolve(__dirname, '../../deps/elm-parser/src', name.replace('.', '/') + '.elm'), 'utf8');
        assert.deepEqual(await request(Elm, 'inspectSource', source, 'inspected'), { name, imports, error: null });
    }
});

// Give stock Elm the vendored package without modifying the developer's cache.
function fixture(tmp) {
    const cache = path.join('0.19.1', 'packages');
    const original = path.join(process.env.ELM_HOME || path.join(os.homedir(), '.elm'), cache);
    const packages = path.join(tmp, cache);
    fs.mkdirSync(packages, { recursive: true });
    fs.copyFileSync(path.join(original, 'registry.dat'), path.join(packages, 'registry.dat'));
    for (const [id, pin] of Object.entries(require('./elm.json').dependencies.direct)) {
        const source = id.startsWith('elm-community/') ? path.resolve(__dirname, '../../deps', id.split('/')[1]) : path.join(original, id, pin);
        fs.cpSync(source, path.join(packages, id, pin), { recursive: true });
    }
    const root = path.join(tmp, 'project');
    fs.cpSync(path.join(__dirname, 'src'), path.join(root, 'src'), { recursive: true });
    fs.copyFileSync(path.join(__dirname, 'elm.json'), path.join(root, 'elm.json'));
    return root;
}

test('unchanged elm/parser 1.1.0 executes sequences, numbers and source positions', async t => {
    const home = fs.mkdtempSync(path.join(os.tmpdir(), 'microelm-parser-'));
    t.after(() => fs.rmSync(home, { recursive: true, force: true }));
    const root = fixture(home);
    const pkg = '0.19.1/packages/elm/parser/1.1.0';
    const parser = path.join(home, pkg);
    fs.cpSync(path.resolve(__dirname, '../../deps/elm-parser'), parser, { recursive: true });
    const app = JSON.parse(fs.readFileSync(path.join(root, 'elm.json')));
    app.dependencies.direct['elm/parser'] = '1.1.0';
    fs.writeFileSync(path.join(root, 'elm.json'), JSON.stringify(app));
    const binary = new WebAssembly.Module(await compileProject(Elm, root, 'Parsing', home));
    assert.deepEqual(WebAssembly.Module.imports(binary), []);
    const { exports } = new WebAssembly.Instance(binary);
    const { invoke } = await import('../../src/script/playground/host.js');
    const inputs = ['[42]', '[0xff, 0b11, 0o10, 1.25e2,]', '[]', '[1,,]', '[2]x', 'abc:foo!', 'x:\n🚀!', 'x:no', '42', '4,2', '4,2x'];
    const actual = inputs.map(text => ['total', 'locate', 'advanced', 'point'].map(name =>
        invoke(exports, { name, inputs: ['String'], result: 'Int' }, [text])));
    assert.deepEqual(actual, [
        [42,-101,-1,-1], [391,-101,-1,-1], [0,-101,-1,-1], [-1,-101,-1,-1], [-1,-101,-1,-1],
        [-1,11008,-1,-1], [-1,20406,-1,-1], [-1,-105,-1,-1], [-1,-101,42,-1], [-1,-101,4,42], [-1,-101,4,-1],
    ]);
    fs.writeFileSync(path.join(root, 'src/Private.elm'), 'module Private exposing (run)\nimport Elm.Kernel.Parser\nrun = 0');
    await assert.rejects(compileProject(Elm, root, 'Private', home), /unexposed module: Elm.Kernel.Parser/);

    // Only the stock compiler uses its JS kernel. Never bundle it with MicroElm.
    const original = process.env.ELM_PARSER_SOURCE || path.join(process.env.ELM_HOME || path.join(os.homedir(), '.elm'), pkg);
    const kernel = path.resolve(original, 'src/Elm/Kernel/Parser.js');
    await t.test('compare with stock elm/parser', { skip: !fs.existsSync(kernel) && !process.env.ELM_PARSER_SOURCE && 'install elm/parser 1.1.0 or set ELM_PARSER_SOURCE' }, async () => {
        fs.mkdirSync(path.join(parser, 'src/Elm/Kernel'), { recursive: true });
        fs.symlinkSync(kernel, path.join(parser, 'src/Elm/Kernel/Parser.js'));
        const result = spawnSync(process.env.ELM || 'elm', ['make', 'src/ParserOracle.elm', '--optimize', '--output=parser.js'], {
            cwd: root, env: { ...process.env, ELM_HOME: home }, encoding: 'utf8',
        });
        assert.equal(result.status, 0, result.stderr);
        const oracle = require(path.join(root, 'parser.js')).Elm.ParserOracle.init({ flags: inputs });
        assert.deepEqual(actual, await new Promise(resolve => oracle.ports.results.subscribe(resolve)));
    });
});

test('offline resolver follows package-private and indirect imports only within their owners', async t => {
    const home = fs.mkdtempSync(path.join(os.tmpdir(), 'microelm-project-'));
    t.after(() => fs.rmSync(home, { recursive: true, force: true }));
    const cache = path.join(home, '0.19.1/packages');
    function write(file, source) {
        fs.mkdirSync(path.dirname(file), { recursive: true });
        fs.writeFileSync(file, source);
    }
    function pkg(name, exposed, deps) {
        const dir = path.join(cache, name, '1.0.0');
        write(path.join(dir, 'elm.json'), JSON.stringify({
            type: 'package', name, version: '1.0.0', 'exposed-modules': { Public: [exposed] }, dependencies: deps,
        }));
        return path.join(dir, 'src');
    }
    const first = pkg('test/first', 'Api', { 'test/second': '1.0.0 <= v < 2.0.0' });
    const second = pkg('test/second', 'Base', {});
    write(path.join(first, 'Api.elm'), 'module Api exposing (add)\nimport Internal\nadd n = Internal.inc n');
    write(path.join(first, 'Internal.elm'), 'module Internal exposing (inc)\nimport Base\ninc n = n + Base.delta');
    write(path.join(second, 'Base.elm'), 'module Base exposing (delta)\ndelta = 2');
    write(path.join(home, 'elm.json'), JSON.stringify({
        ...require('./elm.json'), dependencies: { direct: { 'elm/core': '1.0.5', 'test/first': '1.0.0' }, indirect: { 'test/second': '1.0.0' } },
    }));
    const build = name => {
        write(path.join(home, 'src/Entry.elm'), `module Entry exposing (answer)\nimport ${name}\nanswer = ${name}.add 40`);
        return compileProject(Elm, home, 'Entry', home);
    };
    const { instance } = await WebAssembly.instantiate(await build('Api'));
    assert.equal(instance.exports.answer(), 42);
    await assert.rejects(build('Internal'), /unexposed module: Internal/);
    await assert.rejects(build('Base'), /unexposed module: Base/);
});

test('project CLI infers String -> Bytes and emits identical Wasm with or without a JSON sidecar', async t => {
    const root = fs.mkdtempSync(path.join(os.tmpdir(), 'microelm-abi-'));
    t.after(() => fs.rmSync(root, { recursive: true, force: true }));
    const app = { ...require('./elm.json'), dependencies: { direct: { 'elm/core': '1.0.5', 'elm/bytes': '1.0.8' }, indirect: {} } };
    fs.writeFileSync(path.join(root, 'elm.json'), JSON.stringify(app));
    fs.mkdirSync(path.join(root, 'src'));
    fs.writeFileSync(path.join(root, 'src/Message.elm'), `module Message exposing (encode)
import Bytes.Encode as E
encode text = E.encode (E.string text)`);
    function run(...args) {
        const result = spawnSync(process.execPath, [path.resolve(__dirname, '../../tools/compile.cjs'), 'Message', 'out.wasm', ...args], {
            cwd: root, env: { ...process.env, MICROELM_WORKBENCH: path.resolve(process.argv[2]) }, encoding: 'utf8',
        });
        assert.equal(result.status, 0, result.stderr);
        return fs.readFileSync(path.join(root, 'out.wasm'));
    }
    const binary = run();
    assert.deepEqual(fs.readdirSync(root).sort(), ['elm.json', 'out.wasm', 'src']);
    assert.deepEqual(run('--metadata', 'out.json'), binary);
    const metadata = JSON.parse(fs.readFileSync(path.join(root, 'out.json'), 'utf8'));
    assert.deepEqual(metadata, { abi: 1, module: 'Message', exports: [{ name: 'encode', parameters: ['text'], inputs: ['String'], result: 'Bytes' }] });
    const { invoke } = await import('../../src/script/playground/host.js');
    const wasm = new WebAssembly.Instance(new WebAssembly.Module(binary)).exports;
    assert.deepEqual(Buffer.from(invoke(wasm, metadata.exports[0], ['hello 🚀'])), Buffer.from('hello 🚀'));
});

test('pinned Elm project agrees with stock Elm 0.19.1', async t => {
    const home = fs.mkdtempSync(path.join(os.tmpdir(), 'microelm-compat-'));
    t.after(() => fs.rmSync(home, { recursive: true, force: true }));
    const root = fixture(home);
    function stock() {
        const result = spawnSync(process.env.ELM || 'elm', ['make', 'src/Oracle.elm', '--optimize', '--output=oracle.js', '--report=json'], {
            cwd: root, env: { ...process.env, ELM_HOME: home }, encoding: 'utf8',
        });
        if (result.error) throw result.error;
        return result;
    }
    const compile = () => compileProject(Elm, root, 'Example', home);
    await t.test('unchanged community packages: callbacks, arrays, equality and constrained aliases', async () => {
        const result = stock();
        assert.equal(result.status, 0, result.stderr);
        const inputs = [-2147483648, -1, 0, 1, 2, 10, 40, 1000000];
        const oracle = require(path.join(root, 'oracle.js')).Elm.Oracle.init({ flags: inputs });
        const expected = await new Promise(resolve => oracle.ports.results.subscribe(resolve));
        const binary = new WebAssembly.Module(await compile());
        assert.deepEqual(WebAssembly.Module.imports(binary), []);
        const { exports } = new WebAssembly.Instance(binary);
        assert.deepEqual(Object.keys(exports).sort(), ['rank', 'score']);
        async function score(moduleName) {
            const wasm = new WebAssembly.Module(await compileProject(Elm, root, moduleName, home));
            assert.deepEqual(WebAssembly.Module.imports(wasm), []);
            return new WebAssembly.Instance(wasm).exports.score;
        }
        const helpers = await score('Helpers');
        const lists = await score('Lists');
        assert.deepEqual(inputs.map(n => [n, exports.score(n), exports.rank(n), helpers(n), lists(n)]), expected);
    });
    for (const [label, body, title, diagnostic] of [
        ['package visibility', 'import Elm.JsArray\nscore n = n', 'MODULE NOT FOUND', /unexposed module: Elm.JsArray/],
        ['type error', 'score : Int -> Int\nscore n = n + True', 'TYPE MISMATCH', /Expected Int, got Bool/],
        ['syntax error', 'score n = n +', 'MISSING EXPRESSION', /Expected an expression/],
    ]) {
        await t.test(`both reject ${label}`, async () => {
            fs.writeFileSync(path.join(root, 'src/Example.elm'), `module Example exposing (score, rank)\n${body}\nrank n = n\n`);
            const result = stock();
            assert.equal(result.status, 1);
            const report = JSON.parse(result.stderr);
            assert.equal(report.type, 'compile-errors');
            assert.ok(report.errors.some(error => error.name === 'Example' && error.problems.some(p => p.title.includes(title))), result.stderr);
            await assert.rejects(compile, diagnostic);
        });
    }
});
