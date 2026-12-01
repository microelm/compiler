const assert = require('node:assert/strict');
const path = require('node:path');
const test = require('node:test');
const { Elm } = require(path.resolve(process.argv[2]));

const results = new Promise((resolve) => {
    const worker = Elm.Smoke.init();
    worker.ports.report.subscribe((cases) => resolve(new Map(cases.map(item => [item.name, item]))));
});

async function get(name) {
    const item = (await results).get(name);
    assert.ok(item, `Missing test fixture: ${name}`);
    return item;
}

async function bytes(name) {
    const item = await get(name);
    assert.equal(item.error, null);
    return Uint8Array.from(item.bytes);
}

async function instantiate(name, imports) {
    const module = new WebAssembly.Module(await bytes(name));
    return new WebAssembly.Instance(module, imports).exports;
}

test('emits the exact header for an empty module', async () => {
    assert.equal(Buffer.from(await bytes('empty')).toString('hex'), '0061736d01000000');
});

test('executes constants, arithmetic, early returns, and prefixed SIMD', async () => {
    const exports = await instantiate('numeric');
    assert.equal(exports.zero(), 0);
    assert.equal(exports.add(), 3);
    assert.equal(exports.large(), 4294967297n);
    assert.equal(exports.min(), -(2n ** 63n));
    assert.equal(exports.max(), 2n ** 63n - 1n);
    assert.equal(exports.negativeZero(), -0);
    assert.equal(exports.simd(), 7);
});

test('encodes imports, local groups, globals, and a start function', async () => {
    const exports = await instantiate('imports-and-locals', { host: { bump: n => n + 1 } });
    assert.equal(exports.bump(17), 18);
    assert.equal(exports.global.value, 42);
});

test('encodes multi-byte type and export indices and UTF-8 byte lengths', async () => {
    const module = new WebAssembly.Module(await bytes('indices-and-names'));
    const exports = new WebAssembly.Instance(module).exports;
    assert.equal(exports['a'.repeat(128) + 'é😀'](), 128);
    assert.deepEqual(new Uint8Array(WebAssembly.Module.customSections(module, 'µ')[0]), Uint8Array.of(0, 255));
});

test('encodes element and data segments, data count, and nonzero memory indices', async () => {
    const exports = await instantiate('segments');
    assert.equal(exports.indirect(), 9);
    assert.equal(exports.init(), 42);
    assert.deepEqual(new Uint8Array(exports.memory.buffer, 0, 3), Uint8Array.of(11, 0, 42));
});

test('encodes recursive type groups, GC instructions, tags, and try_table', async () => {
    const exports = await instantiate('gc-and-exceptions');
    assert.equal(exports.gc(), -7);
    assert.equal(exports.catch(), 19);
});

test('encodes a 64-bit memory and a table with an explicit initializer', async () => {
    const exports = await instantiate('memory64-and-initialized-table');
    assert.equal(exports.size(), 1n);
    assert.equal(exports.call(), 1n);
});

test('uses the specified wire layout for nontrivial immediates', async () => {
    const expected = {
        'wide-block-type': '02ffffffff0f0b',
        'wide-memory-offset': '284202ffffffffffffffffff01',
        'relaxed-opcode': 'fd8002',
        'indirect-and-cast': '0240130203fb1801046e050b',
        'saturating-opcode': 'fc00',
    };
    for (const [fixture, hex] of Object.entries(expected)) {
        assert.equal(Buffer.from(await bytes(fixture)).toString('hex'), hex, fixture);
    }
});

test('rejects invalid binary operand ranges, widths, and raw bytes', async () => {
    for (const name of ['invalid-index', 'invalid-word', 'invalid-lane', 'invalid-shuffle', 'invalid-data']) {
        const item = await get(name);
        assert.equal(typeof item.error, 'string', name);
        assert.deepEqual(item.bytes, [], name);
    }
});
