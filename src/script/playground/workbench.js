import { highlightElm } from './elm-highlight.js';
import { invoke } from './host.js';

const $ = id => document.getElementById(id);
const source = $('source');
const sourceHighlight = $('source-highlight');
const example = $('example');
const compile = $('compile');
const status = $('status');
const diagnostic = $('diagnostic');
const showSource = $('show-source');
const exportsList = $('exports');
const download = $('download');

let downloadUrl;

function syncSourceScroll() {
    sourceHighlight.scrollTop = source.scrollTop;
    sourceHighlight.scrollLeft = source.scrollLeft;
}

function refreshSourceHighlight() {
    highlightElm(source.value, sourceHighlight);
    sourceHighlight.hidden = false;
    syncSourceScroll();
}

function showStatus(message, state = 'normal') {
    status.textContent = message;
    status.dataset.state = state;
}

function clearResults() {
    exportsList.replaceChildren();
    diagnostic.hidden = true;
    showSource.hidden = true;
    showSource.onclick = null;
    download.hidden = true;
    download.removeAttribute('href');
    if (downloadUrl) URL.revokeObjectURL(downloadUrl);
    downloadUrl = undefined;
}

function showError(stage, message, text = '', offset = null, endOffset = null) {
    showStatus(`${stage} failed`, 'error');
    if (offset == null) {
        diagnostic.textContent = message;
    } else {
        const rows = text.slice(0, offset).split(/\r\n|\r|\n/);
        const line = rows.length;
        const column = rows.at(-1).length + 1;
        diagnostic.textContent = `Line ${line}, column ${column}: ${message}`;
        showSource.hidden = false;
        showSource.onclick = () => {
            source.focus();
            source.setSelectionRange(offset, endOffset ?? offset);
        };
    }
    diagnostic.hidden = false;
}

function readInt(input, name) {
    const text = input.value.trim();
    const value = Number(text);
    if (!/^[+-]?\d+$/.test(text) || value < -2147483648 || value > 2147483647) {
        throw new Error(`${name} must be a signed 32-bit integer.`);
    }
    return value;
}

function argument(input, name, type) {
    if (type === 'String') return input.value;
    if (type === 'Bool') return input.checked;
    if (type === '()') return undefined;
    if (type === 'Float') {
        if (!input.value.trim() || Number.isNaN(Number(input.value))) throw new Error(`${name} must be a number.`);
        return Number(input.value);
    }
    if (type === 'Bytes') {
        const hex = input.value.replace(/\s/g, '');
        if (!/^(?:[0-9a-f]{2})*$/i.test(hex)) throw new Error(`${name} must contain hexadecimal byte pairs.`);
        return Uint8Array.from(hex.match(/../g) || [], pair => parseInt(pair, 16));
    }
    return readInt(input, name);
}

function renderExport(signature, wasm) {
    const form = document.createElement('form');
    form.className = 'export';
    const title = document.createElement('h3');
    title.textContent = `${signature.name}(${signature.parameters.join(', ')}) → ${signature.result}`;
    const controls = document.createElement('div');
    controls.className = 'controls';
    const inputs = signature.parameters.map((name, index) => {
        const type = signature.inputs[index];
        const label = document.createElement('label');
        label.className = 'argument';
        label.textContent = `${name}: ${type}`;
        const input = document.createElement('input');
        if (type === 'Bool') input.type = 'checkbox';
        if (type === 'Bytes') {
            input.placeholder = 'Hex bytes';
            input.className = 'hex';
        }
        if (type === '()') input.disabled = true;
        if (type === 'Int' || type === 'Float') input.value = '0';
        label.append(input);
        controls.append(label);
        return input;
    });
    const button = document.createElement('button');
    button.textContent = 'Call';
    button.setAttribute('aria-label', `Call ${signature.name}`);
    const output = document.createElement('output');
    output.className = 'call-result';
    controls.append(button);
    form.append(title, controls, output);
    form.addEventListener('submit', event => {
        event.preventDefault();
        try {
            const args = inputs.map((input, i) => argument(input, signature.parameters[i], signature.inputs[i]));
            const result = invoke(wasm, signature, args);
            const display = result instanceof Uint8Array ? Array.from(result, x => x.toString(16).padStart(2, '0')).join(' ') : result;
            output.textContent = `Result: ${display ?? '()'}`;
            output.dataset.state = 'ok';
        } catch (error) {
            output.textContent = error.message;
            output.dataset.state = 'error';
        }
    });
    return form;
}

async function loadExample(name) {
    clearResults();
    showStatus('Loading example…');
    source.disabled = compile.disabled = example.disabled = true;
    try {
        const response = await fetch(`examples/workbench/${name}.txt`);
        if (!response.ok) throw new Error(`Could not load example (${response.status}).`);
        source.value = await response.text();
        refreshSourceHighlight();
        showStatus('Ready to compile.');
    } catch (error) {
        showError('Example load', error.message);
    } finally {
        source.disabled = compile.disabled = example.disabled = false;
    }
}

async function init() {
    if (!globalThis.Elm?.MicroElm?.Workbench) {
        showError('Compiler load', 'Build the playground with make build and serve the build directory.');
        return;
    }
    const loadCore = async name => {
        const response = await fetch(`core/${name.replaceAll('.', '/')}.elm`);
        if (!response.ok) throw new Error(`Could not load core/${name}.elm (${response.status}).`);
        return response.text();
    };
    const [prelude, modules] = await Promise.all([
        loadCore('Prelude'),
        Promise.all(['Basics', 'Bitwise', 'Bytes', 'Bytes.Encode', 'Bytes.Decode', 'Char', 'Elm.JsArray', 'List', 'Maybe', 'Result', 'Set', 'String', 'Tuple'].map(async name => ({ name, source: await loadCore(name) }))),
    ]);
    const worker = globalThis.Elm.MicroElm.Workbench.init({ flags: { prelude, modules } });
    let pendingSource;
    worker.ports.compiled.subscribe(result => {
        compile.disabled = example.disabled = false;
        if (source.value !== pendingSource) return;
        if (result.error) {
            const { stage, message, offset, endOffset } = result.error;
            showError(stage, message, pendingSource, offset, endOffset);
            return;
        }
        const bytes = Uint8Array.from(result.bytes);
        try {
            const instance = new WebAssembly.Instance(new WebAssembly.Module(bytes));
            exportsList.replaceChildren(...result.exports.map(signature => renderExport(signature, instance.exports)));
            downloadUrl = URL.createObjectURL(new Blob([bytes], { type: 'application/wasm' }));
            download.href = downloadUrl;
            download.hidden = false;
            const count = result.exports.length;
            showStatus(`Compiled ${bytes.length} bytes · ${count} exported ${count === 1 ? 'function' : 'functions'}`);
        } catch (error) {
            showError('Wasm loading', error.message);
        }
    });
    compile.addEventListener('click', () => {
        pendingSource = source.value;
        compile.disabled = example.disabled = true;
        clearResults();
        showStatus('Compiling Elm to Wasm…');
        worker.ports.compileSource.send(pendingSource);
    });
    source.addEventListener('scroll', syncSourceScroll);
    source.addEventListener('input', () => {
        refreshSourceHighlight();
        example.value = '';
        clearResults();
        showStatus('Source changed. Compile to see updated exports.');
    });
    source.addEventListener('keydown', event => {
        if (event.key === 'Enter' && (event.ctrlKey || event.metaKey)) {
            event.preventDefault();
            compile.click();
        }
    });
    example.addEventListener('change', () => {
        if (example.value) loadExample(example.value);
    });
    await loadExample(example.value || 'answer');
}

init().catch(error => showError('Compiler setup', error.message));
