'use strict';

const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { execFileSync } = require('node:child_process');
const { modules, read, request } = require('./workbench.cjs');
const milestones = require('../tests/compat/milestones.cjs');
const { Elm } = require(path.resolve(process.argv[2]));

// Check the same sources together in one stock Elm worker. Only the oracle uses a port.
async function checkReference(sources) {
    const cwd = fs.mkdtempSync(path.join(os.tmpdir(), 'microelm-milestones-'));
    try {
        fs.mkdirSync(path.join(cwd, 'src'));
        fs.writeFileSync(path.join(cwd, 'elm.json'), JSON.stringify({
            ...require('../tests/compat/elm.json'),
            dependencies: { direct: { 'elm/core': '1.0.5', 'elm/json': '1.1.2' }, indirect: {} },
        }));
        const names = sources.map((source, i) => {
            const name = `Probe${i}`;
            fs.writeFileSync(path.join(cwd, 'src', `${name}.elm`), source);
            return name;
        });
        fs.writeFileSync(path.join(cwd, 'src', 'Oracle.elm'), `port module Oracle exposing (main)
${names.map(name => `import ${name}`).join('\n')}
port results : List Bool -> Cmd msg
main : Program () () Never
main =
    Platform.worker
        { init = \\() -> ( (), results [ ${names.map(name => `${name}.run`).join(', ')} ] )
        , update = \\msg _ -> never msg
        , subscriptions = \\_ -> Sub.none
        }
`);
        execFileSync(process.env.ELM || 'elm', ['make', 'src/Oracle.elm', '--optimize', '--output=oracle.js'], { cwd });
        const app = require(path.join(cwd, 'oracle.js')).Elm.Oracle.init();
        const results = await new Promise(resolve => app.ports.results.subscribe(resolve));
        results.forEach((value, i) => {
            if (value !== true) throw new Error(`Stock Elm failed ${names[i]}:\n${sources[i]}`);
        });
    } finally {
        fs.rmSync(cwd, { recursive: true, force: true });
    }
}

// Only inspect the fixed elm/core 1.0.5 headers, never arbitrary user modules.
function inventory(results) {
    const rows = ['| Module | Passing | Gaps | Not probed |', '| --- | ---: | ---: | --- |'];
    const remaining = new Set(results.keys());
    for (const name of ['Array', 'Basics', 'Bitwise', 'Char', 'Dict', 'List', 'Maybe', 'Result', 'Set', 'String', 'Tuple']) {
        const source = read(`src/core/${name}.elm`);
        const header = source.match(/^module\s+\w+\s+exposing\s*\(([\s\S]*?)\n\s*\)/)[1];
        const values = header.split(',').map(s => s.trim()).filter(s => !/^[A-Z]/.test(s));
        let passed = 0, gaps = 0;
        const untested = [];
        for (const value of values) {
            const key = name + '.' + value;
            if (!remaining.delete(key)) untested.push(value);
            else if (results.get(key)) gaps++;
            else passed++;
        }
        const names = untested.length ? untested.length + ': ' + untested.join(', ').replaceAll('|', '\\|') : '0';
        rows.push(`| [${name}](https://github.com/elm/core/blob/1.0.5/src/${name}.elm) | ${passed} | ${gaps} | ${names} |`);
    }
    if (remaining.size) throw new Error('Unmatched core probes: ' + [...remaining].join(', '));
    return rows.join('\n');
}

async function check(source) {
    const libraries = source.includes('import Array') ? ['Array'] : /import (Dict|Set)\b/.test(source) ? ['Dict'] : [];
    const result = await request(Elm, 'compileModules', { entry: source, modules: modules('src/core', libraries) });
    if (result.error) return result.error.message;
    const module = new WebAssembly.Module(Uint8Array.from(result.bytes));
    if (WebAssembly.Module.imports(module).length) return 'Unexpected host import';
    if (result.exports[0].result !== 'Bool') return 'Expected a Bool export';
    return new WebAssembly.Instance(module).exports.run() === 1 ? null : 'Result differs from stock Elm';
}

async function main() {
    const sources = milestones.flatMap(([, probes]) => probes).map(([, body, helpers = '', annotated = true], i) =>
        `module Probe${i} exposing (run)\n\n${helpers}\n\n${annotated ? 'run : Bool\n' : ''}run =\n    ${body}\n`);
    await checkReference(sources);
    const summary = ['| Milestone | Passing probes |', '| --- | ---: |'];
    const details = [];
    const core = new Map();
    let i = 0;
    for (const [title, probes] of milestones) {
        let passed = 0;
        details.push('', `## ${title}`, '', '| Probe | MicroElm |', '| --- | --- |');
        for (const [name] of probes) {
            const error = await check(sources[i++]);
            if (title === '6. Pure core APIs') core.set(name, error);
            if (!error) passed++;
            details.push(`| ${name.replaceAll('|', '\\|')} | ${error ? 'Gap: ' + error.replaceAll('|', '\\|').replaceAll('\n', ' ') : 'Pass'} |`);
        }
        summary.push(`| ${title} | ${passed} / ${probes.length} |`);
    }
    console.log(`---
title: Compatibility scorecard
status: reference
---

# Compatibility scorecard

Generated by \`make doc-assets\` from [the probes](https://github.com/microelm/compiler/blob/release/tests/compat/milestones.cjs). See the [[roadmap|milestones]] for scope and completion criteria.

All ${sources.length} examples compile and return True in Elm 0.19.1. A pass means MicroElm also produces an import-free Wasm module that returns True. These counts describe the selected examples, not a percentage of Elm supported. A gap shows the first failure, not necessarily its root cause.

${summary.join('\n')}
${details.join('\n')}

## Pure core inventory

Public values and operators from the pinned elm/core 1.0.5 exposing lists. Only the dedicated probes in milestone 6 count here. “Not probed” does not mean unsupported. A pass covers one use, not every type or edge case. Types and constructors are exercised through the language cases. Debug, Platform, Process and Task are outside this pure library scope.

${inventory(core)}`);
}

main().catch(error => { console.error(error); process.exitCode = 1; });
