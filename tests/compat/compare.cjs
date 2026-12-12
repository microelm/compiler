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
        const source = id === 'elm-community/maybe-extra' ? path.resolve(__dirname, '../../deps/maybe-extra') : path.join(original, id, pin);
        fs.cpSync(source, path.join(packages, id, pin), { recursive: true });
    }
    const root = path.join(tmp, 'project');
    fs.cpSync(path.join(__dirname, 'src'), path.join(root, 'src'), { recursive: true });
    fs.copyFileSync(path.join(__dirname, 'elm.json'), path.join(root, 'elm.json'));
    return root;
}

test('pinned Elm project agrees with stock Elm 0.19.1', { timeout: 60000 }, async t => {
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
    await t.test('elm-community/maybe-extra: polymorphic callbacks and arrays', async () => {
        const result = stock();
        assert.equal(result.status, 0, result.stderr);
        const inputs = [-2147483648, -1, 0, 40, 1000000];
        const oracle = require(path.join(root, 'oracle.js')).Elm.Oracle.init({ flags: inputs });
        const expected = await new Promise(resolve => oracle.ports.results.subscribe(resolve));
        const binary = new WebAssembly.Module(await compile());
        assert.deepEqual(WebAssembly.Module.imports(binary), []);
        const { exports } = new WebAssembly.Instance(binary);
        assert.deepEqual(Object.keys(exports), ['score']);
        assert.deepEqual(inputs.map(n => [n, exports.score(n)]), expected);
    });
    for (const [label, body, title, diagnostic] of [
        ['package visibility', 'import Elm.JsArray\nscore n = n', 'MODULE NOT FOUND', /unexposed module: Elm.JsArray/],
        ['type error', 'score : Int -> Int\nscore n = n + True', 'TYPE MISMATCH', /Expected Int, got Bool/],
        ['syntax error', 'score n = n +', 'MISSING EXPRESSION', /Expected an expression/],
    ]) {
        await t.test(`both reject ${label}`, async () => {
            fs.writeFileSync(path.join(root, 'src/Example.elm'), `module Example exposing (score)\n${body}\n`);
            const result = stock();
            assert.equal(result.status, 1);
            const report = JSON.parse(result.stderr);
            assert.equal(report.type, 'compile-errors');
            assert.ok(report.errors.some(error => error.name === 'Example' && error.problems.some(p => p.title.includes(title))), result.stderr);
            await assert.rejects(compile, diagnostic);
        });
    }
});
