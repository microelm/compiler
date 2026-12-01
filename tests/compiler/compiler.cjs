const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const { Elm } = require(path.resolve(process.argv[2]));

const read = file => fs.readFileSync(path.join(__dirname, '../../src/examples', file), 'utf8');

function compile(source) {
    return new Promise(resolve => {
        const worker = Elm.MicroElm.Workbench.init();
        worker.ports.compiled.subscribe(resolve);
        worker.ports.compileSource.send(source);
    });
}

async function instantiate(source) {
    const artifact = await compile(source);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const bytes = Uint8Array.from(artifact.bytes);
    const instance = new WebAssembly.Instance(new WebAssembly.Module(bytes));
    return { metadata: artifact.exports, exports: instance.exports };
}

test('workbench examples compile and export directly callable Wasm functions', async () => {
    const answer = await instantiate(read('workbench/answer.txt'));
    assert.equal(answer.exports.answer(), 42);

    const calls = await instantiate(read('workbench/calls.txt'));
    assert.deepEqual(calls.metadata, [
        { name: 'add', parameters: ['x', 'y'] },
        { name: 'doubleThenAdd', parameters: ['x', 'y'] },
    ]);
    assert.equal(calls.exports.doubleThenAdd(20, 2), 42);

    const exports = await instantiate(read('workbench/exports.txt'));
    assert.deepEqual(Object.keys(exports.exports), ['adjust']);
    assert.equal(exports.exports.adjust(47), 42);
});

test('runs historical examples supported by the integer subset', async () => {
    for (const [file, name, args, expected] of [
        ['V001', 'main', [], 42],
        ['V002', 'nice', [], 69],
        ['V003', 'main', [], 3],
        ['V004', 'main', [], 3],
        ['V005', 'main', [], 13],
        ['V007', 'doAdd', [], 242],
        ['V008', 'doAdd', [22, 20], 42],
    ]) {
        const { exports } = await instantiate(read(`code/${file}.txt`));
        assert.equal(exports[name](...args), expected, file);
    }
});

test('arithmetic precedence, grouping, associativity, and comments', async () => {
    const { exports } = await instantiate(`module Demo exposing (..)
-- Multiplication binds more tightly; subtraction associates left.
a = 20 - 3 * 2 - 1
b = (20 - 3) * 2
c = 4 {- outer {- nested -} comment -} + 6
zero = 0
minimum = -2147483648
`);
    assert.equal(exports.a(), 13);
    assert.equal(exports.b(), 34);
    assert.equal(exports.c(), 10);
    assert.equal(exports.zero(), 0);
    assert.equal(exports.minimum(), -2147483648);
});

test('multiline, nested and inline conditionals execute both branches', async () => {
    const { exports } = await instantiate(read('workbench/conditionals.txt'));
    assert.equal(exports.maxInt(7, 3), 7);
    assert.equal(exports.maxInt(3, 7), 7);
    assert.equal(exports.maxInt(-3, -7), -3);

    const nested = await instantiate(`module Demo exposing (..)
classify x =
    if x < 0 then
        if x <= -10 then
            -2
        else
            -1
    else if x == 0 then
        0
    else
        1
never = never
onlyWinner = if True then 42 else never
otherOperators a b = if a /= b then (if a >= b then 1 else 2) else 3
`);
    assert.deepEqual([-10, -5, 0, 3].map(nested.exports.classify), [-2, -1, 0, 1]);
    assert.equal(nested.exports.onlyWinner(), 42);
    assert.deepEqual([[3, 2], [2, 3], [3, 3]].map(([a, b]) => nested.exports.otherOperators(a, b)), [1, 2, 3]);
});

test('let bindings use dependency order and preserve local Int and Bool types', async () => {
    const { exports } = await instantiate(read('workbench/locals.txt'));
    assert.deepEqual([7, -7, 0].map(exports.score), [18, -18, 4]);

    const nested = await instantiate(`module Demo exposing (..)
add a b = a + b
answer limit =
    let
        outer =
            let
                inner = offset + 10
            in
            inner * 2
        offset = limit + 1
    in
    add (let temp = outer in temp) (let temp = offset in temp + 1)
branchy condition =
    if condition > 0 then
        let t = condition * 2 in t
    else
        let t = 42 in t
`);
    assert.equal(nested.exports.answer(6), 42);
    assert.equal(nested.exports.branchy(5), 10);
    assert.equal(nested.exports.branchy(0), 42);
});

test('local functions capture values transitively and only module exports are public', async () => {
    const { exports } = await instantiate(read('workbench/local-functions.txt'));
    assert.deepEqual(Object.keys(exports), ['adjust']);
    assert.equal(exports.adjust(10, 11), 42);
    assert.equal(exports.adjust(10, -11), -42);
    assert.equal(exports.adjust(7, 1), 16);

    const nested = await instantiate(`module Demo exposing (..)
f base =
    let
        outer amount =
            let
                inner extra = other extra + amount
            in
            inner 1

        other term = term + base
    in
    outer 2

g limit =
    let
        exceeds candidate = candidate > limit
    in
    if exceeds 5 then 42 else 0

h x = (let bump y = x + y in bump 1) + (let bump y = x * y in bump 2)
`);
    assert.deepEqual(Object.keys(nested.exports), ['f', 'g', 'h']);
    assert.equal(nested.exports.f(39), 42);
    assert.equal(nested.exports.g(0), 42);
    assert.equal(nested.exports.g(10), 0);
    assert.equal(nested.exports.h(3), 10);
});

test('annotated self-recursive helpers keep captured values across calls', async () => {
    const { exports } = await instantiate(read('workbench/recursive-functions.txt'));
    assert.deepEqual(Object.keys(exports), ['repeatAdd']);
    assert.equal(exports.repeatAdd(7, 6), 42);
    assert.equal(exports.repeatAdd(-7, 6), -42);
    assert.equal(exports.repeatAdd(7, 0), 0);
    assert.equal(exports.repeatAdd(7, -1), 0);

    const nested = await instantiate(`module Demo exposing (..)
repeat step count =
    let
        start : Int
        start = 0

        addStep increment = increment + step

        go : Int -> Int
        go remaining =
            if remaining <= 0 then
                start
            else
                let
                    keepGoing current = go (current - 1)
                in
                addStep 0 + keepGoing remaining
    in
    go count
`);
    assert.equal(nested.exports.repeat(7, 6), 42);
    assert.equal(nested.exports.repeat(5, 3), 15);
});

test('custom types carry signed payloads and case matches by constructor', async () => {
    const { exports } = await instantiate(read('workbench/custom-types.txt'));
    assert.deepEqual(Object.keys(exports), ['adjust']);
    assert.equal(exports.adjust(1, 40, 2), 42);
    assert.equal(exports.adjust(-1, 40, 2), 38);
    assert.equal(exports.adjust(-1, 40, -2), 42);
    assert.equal(exports.adjust(1, 0, -2147483648), -2147483648);

    const nested = await instantiate(`module Demo exposing (..)
type Event = NoneYet | Amount Int | Ignored Int

result n =
    case (if n < 0 then NoneYet else if n == 0 then Ignored 7 else Amount n) of
        Ignored _ -> 17
        Amount field ->
            let
                make value = Amount (value + field)
                wrapped = make 1
            in
            case wrapped of
                NoneYet -> 0
                Amount inner -> inner
                Ignored _ -> 5
        NoneYet -> 13
next n = result n + 1
`);
    assert.deepEqual(Object.keys(nested.exports), ['result', 'next']);
    assert.deepEqual([-1, 0, 3].map(nested.exports.result), [13, 17, 4]);
    assert.equal(nested.exports.next(3), 5);
});

test('the private custom-value arena grows within a call and resets between calls', async () => {
    const { exports } = await instantiate(`module Demo exposing (allocateMany)
type Item = Item Int

allocateMany batches size =
    let
        batch : Int -> Int
        batch i =
            if i <= 0 then
                0
            else
                case Item i of
                    Item value -> value + batch (i - 1)

        repeat : Int -> Int
        repeat remaining =
            if remaining <= 0 then
                0
            else
                batch size + repeat (remaining - 1)
    in
    repeat batches
`);
    // Over 16 MiB in aggregate; without an export-boundary reset this would trap.
    for (let i = 0; i < 160; i++) assert.equal(exports.allocateMany(128, 128), 1056768);
});

test('validates case exhaustiveness, layout, fields, and the Int export ABI', async () => {
    const header = 'module Demo exposing (..)\ntype Adjustment = Add Int | Subtract Int | NoChange\ntype Other = Other\n';
    for (const [body, stage, token, message] of [
        ['answer =\n    case Add 1 of\n        Add delta -> delta', 'Compile', 'Add 1', 'Missing case branches: Subtract, NoChange'],
        ['answer =\n    case Add 1 of\n        Add delta -> delta\n        Add _ -> 0', 'Compile', 'Add', 'Duplicate case branch'],
        ['answer =\n    case Add 1 of\n        Other -> 0', 'Compile', 'Other', 'belongs to Other, not Adjustment'],
        ['answer =\n    case Add 1 of\n        Add -> 0', 'Compile', 'Add', 'needs a field pattern'],
        ['answer =\n    case NoChange of\n        NoChange delta -> 0', 'Compile', 'NoChange', 'has no field to match'],
        ['answer =\n    case 42 of\n        Add _ -> 0', 'Compile', '42', 'Case expects a custom type, got Int'],
        ['answer = Add 42', 'Compile', 'Add 42', 'Expected Int, got Adjustment'],
        ['answer =\n    case NoChange of\n    NoChange -> 0', 'Parse', 'NoChange', 'Indent a pattern'],
        ['answer =\n    case NoChange of\n        NoChange ->\n        42', 'Parse', '42', 'Indent the branch expression'],
        ['type Wider = WithFields Int Int\nanswer = 0', 'Parse', 'Int', 'at most one field of type Int'],
        ['type Duplicate = Add\nanswer = 0', 'Compile', 'Add', 'Duplicate constructor'],
    ]) {
        const source = header + body;
        const { error } = await compile(source);
        assert.equal(error?.stage, stage, source);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(error.offset, source.lastIndexOf(token), source);
        if (stage === 'Compile') assert.equal(source.slice(error.offset, error.endOffset), token);
    }
});

test('enforces indentation and points at the first misaligned token', async () => {
    const header = 'module Demo exposing (..)\n';
    for (const [body, token, message] of [
        ['answer =\n42', '42', 'Indent a function body'],
        ['answer =\n    if True then\n    42\n    else\n        0', '42', 'Indent a branch'],
        ['answer =\n    if True then\n        42\n      else\n        0', 'else', "Align 'else'"],
        ['answer =\n    let\n    local = 42\n    in 0', 'local', 'Indent a local binding'],
        ['answer =\n    let\n        first = 41\n          second = 1\n    in 0', 'second', 'align it with the first binding'],
        ['answer =\n    let\n        local =\n        42\n    in 0', '42', 'Indent a local value'],
        ['answer =\n    let\n        local = 42\n      in 0', 'in', "Align 'in'"],
        ['answer =\n    let\n        local = 42\n    in\n  local', 'local', 'expression after'],
    ]) {
        const source = header + body;
        const { error } = await compile(source);
        assert.equal(error?.stage, 'Parse');
        assert.ok(error.message.includes(message), error.message);
        assert.equal(error.offset, source.lastIndexOf(token));
    }
    const crlf = await instantiate(read('workbench/conditionals.txt').replaceAll('\n', '\r\n'));
    assert.equal(crlf.exports.maxInt(3, 7), 7);
});

test('uses source spans for resolution and conditional type diagnostics', async () => {
    const header = 'module Demo exposing (..)\n';
    for (const [body, token, message] of [
        ['answer =\n    if False then\n        42\n    else\n        {- 😀 -} (missing 1)', 'missing', 'Unknown name: missing'],
        ['answer = if 1 + 2 then 42 else 0', '1 + 2', 'Expected Bool, got Int'],
        ['answer = if True then 42 else False', 'False', 'Expected Int, got Bool'],
        ['answer = (1 < 2)', '(1 < 2)', 'Expected Int, got Bool'],
        ['answer = 0\nanswer = 1', 'answer', 'Duplicate definition'],
    ]) {
        const source = header + body;
        const { error } = await compile(source);
        assert.equal(error?.stage, 'Compile');
        assert.ok(error.message.includes(message), error.message);
        assert.equal(error.offset, source.lastIndexOf(token));
        assert.equal(source.slice(error.offset, error.endOffset), token);
    }
});

test('rejects duplicate, shadowed, cyclic and out-of-scope local names', async () => {
    const header = 'module Demo exposing (..)\n';
    for (const [body, startOf, token, message] of [
        ['answer =\n    let\n        same = 1\n        same = 2\n    in 0', 'same = 2', 'same', 'Duplicate local binding'],
        ['answer input = let input = 1 in 0', 'input = 1', 'input', 'shadows an existing name'],
        ['top = 1\nanswer = let top = 2 in 0', 'top = 2', 'top', 'shadows an existing name'],
        ['answer =\n    let\n        outer = let later = 2 in later\n        later = 3\n    in 0', 'later = 2', 'later', 'shadows an existing name'],
        ['answer = let cycle = cycle in 0', 'cycle in', 'cycle', 'Cyclic local binding'],
        ['answer =\n    let\n        first = second\n        second = first\n    in 0', 'first\n', 'first', 'Cyclic local binding'],
        ['f = let hidden = 42 in hidden\nanswer = hidden', 'hidden', 'hidden', 'Unknown name: hidden'],
        ['answer = let value = 42 in value 1', 'value 1', 'value', 'expects 0 argument(s)'],
        ['answer = let truth = True in truth + 1', 'truth +', 'truth', 'Expected Int, got Bool'],
    ]) {
        const source = header + body;
        const { error } = await compile(source);
        assert.equal(error?.stage, 'Compile', body);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(error.offset, source.lastIndexOf(startOf));
        assert.equal(source.slice(error.offset, error.endOffset), token);
    }

    const missingIn = await compile(header + 'answer = let value = 42');
    assert.match(missingIn.error?.message, /Expected 'in'/);
});

test('rejects partial, unannotated recursive, or out-of-scope local calls with a source span', async () => {
    const header = 'module Demo exposing (..)\n';
    for (const [body, startOf, token, message] of [
        ['answer = let helper a b = a + b in helper 1', 'helper 1', 'helper', 'expects 2 argument(s), got 1'],
        ['answer = let helper a = a in helper', 'helper', 'helper', 'expects 1 argument(s), got 0'],
        ['answer = let helper a = helper a in 0', 'helper a in', 'helper', 'Recursive local function needs an Int annotation'],
        ['first = let helper a = a in helper 1\nanswer = helper 2', 'helper 2', 'helper', 'Unknown name: helper'],
        ['answer base = let helper base = base in helper 1', 'base = base', 'base', 'Local parameter shadows'],
        ['answer = let helper a a = a in helper 1 2', 'a = a', 'a', 'Duplicate parameter'],
    ]) {
        const source = header + body;
        const { error } = await compile(source);
        assert.equal(error?.stage, 'Compile', body);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(error.offset, source.lastIndexOf(startOf));
        assert.equal(source.slice(error.offset, error.endOffset), token);
    }

});

test('validates local signatures and rejects mutual recursion', async () => {
    const header = 'module Demo exposing (..)\n';
    const declaration = lines => header + 'answer =\n    let\n        ' + lines.join('\n        ') + '\n    in\n    0';
    for (const [lines, location, token, message] of [
        [['helper : Int -> Int'], 'helper :', 'helper', 'Local annotation has no definition'],
        [['helper : Int -> Int', 'helper : Int -> Int', 'helper x = x'], 'helper :', 'helper', 'Duplicate local annotation'],
        [['helper : Int -> Int -> Int', 'helper x = x'], 'helper :', 'helper', 'expects 2 argument(s), got 1'],
        [['flag : Int', 'flag = False'], 'False', 'False', 'Expected Int, got Bool'],
        [['helper : Int -> Int', 'helper x = x > 0'], 'x > 0', 'x > 0', 'Expected Int, got Bool'],
        [['helper : Int -> Int', 'helper x = helper x x'], 'helper x x', 'helper', 'expects 1 argument(s), got 2'],
        [['first : Int -> Int', 'first x = second x', 'second : Int -> Int', 'second y = first y'], 'first y', 'first', 'Cyclic local binding'],
        [['value : Int', 'value = value'], 'value\n', 'value', 'Cyclic local binding'],
    ]) {
        const source = declaration(lines);
        const { error } = await compile(source);
        assert.equal(error?.stage, 'Compile', source);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(error.offset, source.lastIndexOf(location), source);
        assert.equal(source.slice(error.offset, error.endOffset), token);
    }

    const unsupported = await compile(declaration(['helper : Int -> Bool', 'helper x = x > 0']));
    assert.equal(unsupported.error?.stage, 'Parse');
    assert.match(unsupported.error.message, /Only Int/);
});

test('reports parse errors with an offset and resolution errors by name', async () => {
    const header = 'module Demo exposing (..)\n';
    for (const [line, stage, message] of [
        ['answer = 2 +', 'Parse', 'expression after the operator'],
        ['answer = 2147483648', 'Parse', 'signed 32-bit Int'],
        ['answer : String\nanswer = 42', 'Parse', 'Only Int'],
        ['answer = missing 1', 'Compile', 'Unknown name: missing'],
        ['f x = x\nanswer = f 1 2', 'Compile', 'f expects 1 argument(s), got 2'],
        ['f x x = x', 'Compile', 'Duplicate parameter: x'],
        ['answer = 1\nanswer = 2', 'Compile', 'Duplicate definition: answer'],
    ]) {
        const { error, bytes } = await compile(header + line);
        assert.equal(error?.stage, stage, line);
        assert.ok(error.message.includes(message), error.message);
        if (stage === 'Parse') assert.ok(error.offset >= header.length, line);
        assert.deepEqual(bytes, [], line);
    }
    const parse = await compile(header + 'answer = 2 +');
    assert.equal(parse.error.offset, (header + 'answer = 2 +').length);
    const hidden = await compile('module Demo exposing (missing)\nanswer = 1');
    assert.equal(hidden.error.message, 'Export is not defined: missing');
});

test('PEG regression checks', async () => {
    const cases = await new Promise(resolve => Elm.PegChecks.init().ports.report.subscribe(resolve));
    assert.ok(cases.length);
    for (const { name, passed } of cases) assert.ok(passed, name);
});
