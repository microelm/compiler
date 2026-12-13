'use strict';

const fs = require('node:fs');
const os = require('node:os');
const path = require('node:path');
const { core, modules, request } = require('./workbench.cjs');

const read = file => fs.readFileSync(file, 'utf8');
const manifest = dir => JSON.parse(read(path.join(dir, 'elm.json')));
const version = /^\d+\.\d+\.\d+$/;

// Resolve only reachable imports. A dependency can use its own private modules,
// but importers see only the exposed modules of their direct dependencies.
async function buildProject(Elm, root, entryName, home = process.env.ELM_HOME || path.join(os.homedir(), '.elm')) {
    const app = manifest(root);
    if (app.type !== 'application' || app['elm-version'] !== '0.19.1' || app.dependencies.direct['elm/core'] !== '1.0.5') {
        throw new Error('Expected an Elm 0.19.1 application pinned to elm/core 1.0.5');
    }
    const pins = { ...app.dependencies.indirect, ...app.dependencies.direct };
    const application = { dirs: app['source-directories'].map(dir => path.resolve(root, dir)), deps: app.dependencies.direct };
    const bytes = { exposed: new Set(['Bytes', 'Bytes.Encode', 'Bytes.Decode']) };
    const builtin = { exposed: new Set([...core.modules.map(m => m.name), 'Array', 'Dict'].filter(name => name !== 'Elm.JsArray' && !bytes.exposed.has(name))) };
    const packages = new Map([['elm/core', builtin]]);
    if (pins['elm/bytes'] === '1.0.8') packages.set('elm/bytes', bytes);
    function dependency(id) {
        if (packages.has(id)) return packages.get(id);
        if (!/^[\w-]+\/[\w-]+$/.test(id) || !version.test(pins[id])) throw new Error(`Missing or invalid package pin: ${id}`);
        const dir = path.join(home, '0.19.1', 'packages', id, pins[id]);
        const pkg = manifest(dir);
        if (pkg.type !== 'package' || pkg.name !== id || pkg.version !== pins[id]) throw new Error(`Package mismatch: ${dir}`);
        const exposed = new Set(Object.values(pkg['exposed-modules']).flat());
        const owner = { id, dirs: [path.join(dir, 'src')], deps: pkg.dependencies, exposed };
        packages.set(id, owner);
        return owner;
    }

    const sources = new Map();
    async function visit(name, owner, entry = false) {
        if (!/^[A-Z][\w]*(\.[A-Z][\w]*)*$/.test(name)) throw new Error(`Invalid module name: ${name}`);
        const relative = name.replaceAll('.', '/') + '.elm';
        const local = owner.dirs.map(dir => path.join(dir, relative)).filter(file => fs.existsSync(file));
        const external = entry ? [] : Object.keys(owner.deps).map(dependency).filter(pkg => pkg.exposed.has(name));
        if (local.length + external.length > 1) throw new Error(`Ambiguous module: ${name}`);
        if (external[0] === builtin || external[0] === bytes) return;
        const provider = external[0] || owner;
        const file = external.length ? path.join(provider.dirs[0], relative) : local[0];
        if (!file) throw new Error(`Missing or unexposed module: ${name}`);
        if (sources.has(name)) {
            if (sources.get(name).file !== file) throw new Error(`Conflicting module identities: ${name}`);
            return;
        }
        const source = read(file);
        const info = await request(Elm, 'inspectSource', source, 'inspected');
        if (info.error) throw new Error(`${file}: ${info.error}`);
        if (info.name !== name) throw new Error(`${file}: expected module ${name}, got ${info.name}`);
        sources.set(name, { file, source });
        for (const imported of info.imports) {
            if (imported === 'Elm.Kernel.Parser' && name === 'Parser.Advanced' && provider.id === 'elm/parser' && pins['elm/parser'] === '1.1.0') {
                const kernel = path.resolve(__dirname, '../src/core/Elm/Kernel/Parser.elm');
                if (sources.has(imported)) throw new Error(`Conflicting module identities: ${imported}`);
                sources.set(imported, { file: kernel, source: read(kernel) });
            } else {
                await visit(imported, provider);
            }
        }
    }

    await visit(entryName, application, true);
    const entry = sources.get(entryName).source;
    sources.delete(entryName);
    const libraries = modules('src/core', ['Array', 'Dict']);
    for (const [name, { source }] of sources) libraries.push({ name, source });
    const result = await request(Elm, 'compileModules', { entry, modules: libraries });
    if (result.error) {
        const { stage, message, offset } = result.error;
        throw new Error(`${stage}: ${message}${offset === null ? '' : ` at UTF-16 offset ${offset}`}`);
    }
    return { bytes: Uint8Array.from(result.bytes), metadata: { abi: 1, module: entryName, exports: result.exports } };
}

async function compileProject(...args) {
    return (await buildProject(...args)).bytes;
}

module.exports = { compileProject, buildProject };

if (require.main === module) {
    const [, , entry, output, flag, metadataFile] = process.argv;
    if (!entry || !output || (flag !== undefined && (flag !== '--metadata' || !metadataFile || process.argv.length !== 6))) {
        throw new Error('Usage: node tools/compile.cjs Module.Name output.wasm [--metadata output.json] (from the application directory)');
    }
    if (metadataFile && path.resolve(output) === path.resolve(metadataFile)) throw new Error('Metadata needs a separate file');
    const { Elm } = require(process.env.MICROELM_WORKBENCH || '../build.nosync/MicroElm/Workbench.js');
    buildProject(Elm, process.cwd(), entry).then(({ bytes, metadata }) => {
        fs.writeFileSync(output, bytes);
        if (metadataFile) fs.writeFileSync(metadataFile, JSON.stringify(metadata, null, 2) + '\n');
    }).catch(error => {
        console.error(error.message);
        process.exitCode = 1;
    });
}
