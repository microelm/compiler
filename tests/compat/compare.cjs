'use strict';

const assert = require('node:assert/strict');
const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { spawnSync } = require('node:child_process');
const { test } = require('node:test');
const { compileProject } = require('../../tools/compile.cjs');
const { Elm } = require(path.resolve(process.argv[2]));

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
    await t.test('maybe-extra and dict-extra: callbacks, arrays and independent key types', async () => {
        const result = stock();
        assert.equal(result.status, 0, result.stderr);
        const inputs = [-2147483648, -1, 0, 1, 2, 10, 40, 1000000];
        const oracle = require(path.join(root, 'oracle.js')).Elm.Oracle.init({ flags: inputs });
        const expected = await new Promise(resolve => oracle.ports.results.subscribe(resolve));
        const binary = new WebAssembly.Module(await compile());
        assert.deepEqual(WebAssembly.Module.imports(binary), []);
        const { exports } = new WebAssembly.Instance(binary);
        assert.deepEqual(Object.keys(exports).sort(), ['rank', 'score']);
        assert.deepEqual(inputs.map(n => [n, exports.score(n), exports.rank(n)]), expected);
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
