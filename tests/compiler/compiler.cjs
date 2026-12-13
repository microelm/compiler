const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');
const test = require('node:test');
const { Elm } = require(path.resolve(process.argv[2]));
const { encodeRequest, decodeResponse } = require('../../tools/bootstrap-protocol.cjs');

const read = file => fs.readFileSync(path.join(__dirname, '../../src/examples', file), 'utf8');

const readCore = file => fs.readFileSync(path.join(__dirname, '../../src/core', file), 'utf8');
const listCore = readCore('List.elm');
const customList = `module List exposing (..)
type List a = Nil | Cons a (List a)
infix right 5 (::) = cons
cons : a -> List a -> List a
cons head tail = Cons head tail
`;
const preludeCore = readCore('Prelude.elm');
const coreData = ['Basics', 'Bitwise', 'Bytes', 'Bytes.Encode', 'Bytes.Decode', 'Char', 'Elm.JsArray', 'Maybe', 'Result', 'Set', 'String', 'Tuple'].map(name => ({ name, source: readCore(`${name.replaceAll('.', '/')}.elm`) }));

function requestCompilation(port, request, list, prelude, data) {
    return new Promise(resolve => {
        const modules = [{ name: 'List', source: list }, ...data];
        const worker = Elm.MicroElm.Workbench.init({ flags: { prelude, modules } });
        worker.ports.compiled.subscribe(resolve);
        worker.ports[port].send(request);
    });
}

function compile(source, list = listCore, prelude = preludeCore, data = coreData, applicationModules) {
    return applicationModules
        ? requestCompilation('compileModules', { entry: source, modules: applicationModules }, list, prelude, data)
        : requestCompilation('compileSource', source, list, prelude, data);
}

function compileBootstrap(entry, modules = [], list = listCore) {
    return requestCompilation('compileBootstrapModules', { entry, modules }, list, preludeCore, coreData);
}

function writeBootstrapInput(wasm, source) {
    assert.equal(wasm.begin(source.length), 0);
    for (let i = 0; i < source.length; i++) {
        assert.equal(wasm.pushUnit(source.charCodeAt(i)), 0);
    }
}

function readBootstrapResult(wasm) {
    const length = wasm.resultLen();
    assert.ok(length >= 0);
    return Array.from({ length }, (_, i) => wasm.resultAt(i));
}

async function instantiate(source, core) {
    const artifact = await compile(source, core);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const bytes = Uint8Array.from(artifact.bytes);
    const instance = new WebAssembly.Instance(new WebAssembly.Module(bytes));
    return { metadata: artifact.exports, exports: instance.exports };
}

test('bootstrap compiler request framing matches the stock Workbench oracle', async () => {
    const modules = [{ name: 'List', source: listCore }, ...coreData];
    const core = { prelude: preludeCore, modules };
    const libraries = [{ name: 'Token', source: 'module Token exposing (word)\nword : String\nword = "🚀"' }];
    const adapt = wire => new Promise(resolve => Elm.BootstrapChecks.init({ flags: wire }).ports.bootstrapReport.subscribe(resolve));
    const source = 'module Demo exposing (answer)\nimport Token\nanswer = if Token.word == "🚀" then 42 else 0';
    const wire = encodeRequest(core, libraries, source);
    const actual = decodeResponse(Uint8Array.from(await adapt(wire)));
    const expected = await compile(source, listCore, preludeCore, coreData, libraries);
    assert.equal(expected.error, null);
    assert.deepEqual(actual, { bytes: Uint8Array.from(expected.bytes), error: null });

    const bad = 'module Demo exposing (answer)\nanswer = String.length "🚀" +';
    const problem = decodeResponse(Uint8Array.from(await adapt(encodeRequest(core, [], bad))));
    assert.deepEqual(problem.error, (await compile(bad)).error);
    const missing = { ...core, modules: [] };
    const missingTrusted = decodeResponse(Uint8Array.from(await adapt(encodeRequest(missing, [], source.replace('import Token\n', '').replace('Token.word', '"🚀"')))));
    assert.equal(missingTrusted.error.stage, 'Core');
    assert.equal(missingTrusted.error.offset, null);
    assert.equal(missingTrusted.error.endOffset, null);

    const entry = 'module Demo exposing (run)\nrun : String -> List Int\nrun text = [String.length text]';
    const child = decodeResponse(Uint8Array.from(await adapt(encodeRequest(core, [], entry, true))));
    assert.equal(child.error, null);
    const wasm = new WebAssembly.Instance(new WebAssembly.Module(child.bytes)).exports;
    writeBootstrapInput(wasm, '🚀!');
    assert.equal(wasm.run(), 0);
    assert.deepEqual(readBootstrapResult(wasm), [3]);

    for (const malformed of ['', '2:', ':', '1:2:', '1:0:999999999999:', wire.slice(0, -1), wire + 'x']) {
        const invalid = Uint8Array.from(await adapt(malformed));
        assert.deepEqual(invalid, Uint8Array.of(2));
        assert.throws(() => decodeResponse(invalid), /Invalid bootstrap request/);
    }
});

test('host ABI packs multiple UTF-16 buffers and retains results until explicit reset', async () => {
    const { exports: wasm, metadata } = await instantiate(`module Demo exposing (join, echo, size, constant)
join : String -> Bool -> () -> Int -> String -> String
join left flag _ n right = if flag then left ++ String.fromInt n ++ right else right
echo : String -> String
echo s = s
size : String -> Int
size s = String.length s
constant : String
constant = "🚀"
`);
    assert.deepEqual(metadata[0].inputs, ['String', 'Bool', '()', 'Int', 'String']);
    assert.equal(metadata[0].result, 'String');
    const put = s => {
        const ptr = wasm.__microelm_alloc(s.length * 2);
        Buffer.from(wasm.memory.buffer).write(s, ptr, 'utf16le');
        return [ptr, s.length];
    };
    const get = ([ptr, len]) => Buffer.from(wasm.memory.buffer, ptr, len * 2).toString('utf16le');
    for (const s of ['', 'a\0🚀\ud800', 'ab'.repeat(50000), 'end']) {
        wasm.__microelm_reset();
        assert.equal(wasm.__microelm_alloc(1), 0);
        const left = put(s);
        const right = put('!');
        const output = wasm.join(...left, 1, -42, ...right);
        assert.equal(wasm.size(...left), s.length);
        assert.equal(get(wasm.echo(...left)), s);
        assert.equal(get(wasm.constant()), '🚀');
        assert.equal(get(output), s + '-42!');
        assert.equal(get(left), s);
    }
    assert.throws(() => wasm.__microelm_alloc(-1), WebAssembly.RuntimeError);
    assert.throws(() => wasm.echo(0, -1), WebAssembly.RuntimeError);
    wasm.__microelm_reset();
    assert.equal(get(wasm.constant()), '🚀');
    const conflict = await compile('module Demo exposing (memory)\nmemory : String\nmemory = ""');
    assert.match(conflict.error.message, /reserved/);
});

test('scalar ABI uses native f64, boolean i32 and zero lanes for unit without memory exports', async () => {
    const { exports } = await instantiate(`module Demo exposing (ratio, flip, empty)
ratio : () -> Float -> Int -> Float
ratio _ x n = x / toFloat n
flip : Bool -> Bool
flip flag = not flag
empty : () -> ()
empty _ = ()`);
    assert.deepEqual(Object.keys(exports), ['ratio', 'flip', 'empty']);
    assert.equal(exports.ratio(2.5, 2), 1.25);
    assert.equal(exports.ratio(-0, 1), -0);
    assert.equal(exports.flip(1), 0);
    assert.equal(exports.flip(0), 1);
    assert.equal(exports.empty(), undefined);
});

test('workbench host ABI example packs mixed arguments and reads back the same packet', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const artifact = await compile(read('workbench/host-abi.txt'));
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    const call = (name, ...args) => invoke(instance.exports, artifact.exports.find(item => item.name === name), args);
    const packet = call('pack', true, 21.5, 'Lab');
    assert.deepEqual(packet, Uint8Array.of(1, 0, 0, 172, 65, 76, 97, 98));
    assert.equal(call('isActive', packet), true);
    assert.equal(call('reading', packet), 21.5);
    assert.equal(call('label', packet), 'Lab');
    const second = call('pack', false, -2.25, '🌡');
    assert.equal(call('isActive', second), false);
    assert.equal(call('reading', second), -2.25);
    assert.equal(call('label', second), '🌡');
    assert.equal(call('label', packet.slice(0, 4)), 'Invalid packet');
});

test('packed Bytes round-trip through the public host adapter and import-free elm/bytes codecs', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const artifact = await compile(`module Demo exposing (echo, size, packet, parse, label, unpack, slice, width, count)
import Bytes exposing (Bytes, Endianness(..))
import Bytes.Encode as E
import Bytes.Decode as D

echo : Bytes -> Bytes
echo input = input
size : Bytes -> Int
size input = Bytes.width input
packet : Int -> Float -> Bytes -> Bytes
packet n f tail = E.encode (E.sequence [E.signedInt8 -1, E.signedInt16 BE n, E.unsignedInt32 LE 4294967295, E.float32 BE f, E.float64 LE f, E.bytes tail])
parse : Bytes -> Int
parse b =
    D.decode (D.map5 (\\a c d f g -> if d == 4294967295 then a + c + floor f + floor g else 0) D.signedInt8 (D.signedInt16 BE) (D.unsignedInt32 LE) (D.float32 BE) (D.float64 LE)) b
        |> Maybe.withDefault -1000
label : String -> Bytes
label text = E.encode (E.string text)
width : String -> Int
width text = E.getStringWidth text
unpack : Bytes -> String
unpack b = D.decode (D.string (Bytes.width b)) b |> Maybe.withDefault "invalid"
slice : Int -> Bytes -> Bytes
slice n b = D.decode (D.bytes n) b |> Maybe.withDefault (E.encode (E.sequence []))
count : Bytes -> Int
count b = D.decode (D.loop 0 step) b |> Maybe.withDefault -1
step : Int -> D.Decoder (D.Step Int Int)
step n = D.map (\\x -> if x == 0 then D.Done n else D.Loop (n + 1)) D.unsignedInt8
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const module = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    const wasm = new WebAssembly.Instance(module).exports;
    const call = (name, ...args) => invoke(wasm, artifact.exports.find(item => item.name === name), args);
    const input = Uint8Array.from({ length: 70003 }, (_, i) => i);
    const saved = call('echo', input);
    assert.equal(call('size', input), input.length);
    assert.deepEqual(call('slice', 33, input), input.slice(0, 33));
    assert.deepEqual(call('slice', -1, input), new Uint8Array());
    assert.deepEqual(call('slice', 70004, input), new Uint8Array());
    const packet = call('packet', -42, 3.25, Uint8Array.of(0, 255));
    const expected = Buffer.alloc(21, 255);
    expected.writeInt16BE(-42, 1);
    expected.writeFloatBE(3.25, 7);
    expected.writeDoubleLE(3.25, 11);
    expected[19] = 0;
    assert.deepEqual(Buffer.from(packet), expected);
    assert.equal(call('parse', packet), -37);
    assert.equal(call('parse', packet.slice(0, 18)), -1000);
    assert.equal(call('count', Uint8Array.of(7, 8, 0)), 2);
    assert.equal(call('count', Uint8Array.of(7, 8)), -1);
    for (const text of ['', '\ufeffA\0é世🚀', '🌍'.repeat(5000), '\ud800']) {
        const bytes = call('label', text);
        assert.deepEqual(Buffer.from(bytes), Buffer.from(text));
        assert.equal(call('width', text), bytes.length);
        assert.equal(call('unpack', bytes), Buffer.from(text).toString());
    }
    for (const bytes of [[0x80], [0xc0, 0xaf], [0xf0, 0x9f], [0xed, 0xa0, 0x80]]) {
        assert.equal(call('unpack', Uint8Array.from(bytes)), 'invalid');
    }
    assert.deepEqual(saved, input);
});

test('Bytes stays opaque and its internal kernels are unavailable to application code', async () => {
    for (const [body, problem] of [
        ['answer : Bytes -> Int\nanswer b = Elm.Kernel.Bytes.read_u8 b 0', /Unknown.*Elm.Kernel.Bytes/],
        ['answer : Bytes -> Bool\nanswer b = b == b', /Unsupported equality/],
        ['answer : Bytes\nanswer = Bytes', /Unknown name: Bytes/],
    ]) {
        const { error } = await compile('module Demo exposing (answer)\nimport Bytes exposing (Bytes)\n' + body);
        assert.match(error?.message, problem);
    }
});

test('workbench examples compile and export directly callable Wasm functions', async () => {
    const answer = await instantiate(read('workbench/answer.txt'));
    assert.equal(answer.exports.answer(), 42);

    const calls = await instantiate(read('workbench/calls.txt'));
    assert.deepEqual(calls.metadata, [
        { name: 'add', parameters: ['x', 'y'], inputs: ['Int', 'Int'], result: 'Int' },
        { name: 'doubleThenAdd', parameters: ['x', 'y'], inputs: ['Int', 'Int'], result: 'Int' },
    ]);
    assert.equal(calls.exports.doubleThenAdd(20, 2), 42);

    const exports = await instantiate(read('workbench/exports.txt'));
    assert.deepEqual(Object.keys(exports.exports), ['adjust']);
    assert.equal(exports.exports.adjust(47), 42);
});

test('qualified imports link transitive application modules without exporting library functions', async () => {
    const source = `module Demo exposing (answer)
import Math.Offset as O
import Shared.Shift

answer base = O.add (Shared.Shift.identity base) 2
`;
    const artifact = await compile(source, listCore, preludeCore, coreData, [
        { name: 'Math.Offset', source: `module Math.Offset exposing (add)
import Shared.Shift as S

add : Int -> Int -> Int
add base delta = hidden [S.identity base, delta]

hidden : List Int -> Int
hidden values =
    case values of
        x :: y :: _ -> x + y
        _ -> 0
` },
        { name: 'Shared.Shift', source: `module Shared.Shift exposing (..)
identity x = x
` },
    ]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.deepEqual(artifact.exports, [{ name: 'answer', parameters: ['base'], inputs: ['Int'], result: 'Int' }]);
    assert.equal(instance.exports.answer(40), 42);
});

test('selected imports add unqualified values without hiding qualified exports', async () => {
    const artifact = await compile(`module Demo exposing (answer)
import Math as M exposing (adjust,
    select)

select x = x > 0
useLocal x = select x

answer offset =
    if useLocal offset then adjust offset + M.extra else M.select offset
`, listCore, preludeCore, coreData, [
        { name: 'Math', source: `module Math exposing (adjust, extra, select)
import Base exposing (inc)

adjust n = inc n
extra = 1
select x = x - 1
` },
        { name: 'Base', source: `module Base exposing (inc)
inc x = x + 1
` },
    ]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.deepEqual([40, 0].map(instance.exports.answer), [42, -1]);
});

test('wildcard imports expose public names without exposing opaque constructors', async () => {
    const libraries = [{ name: 'Values', source: `module Values exposing (Hidden, Open(..), make)
type Hidden = Secret Int
type Open = Visible Int
make n = Visible n
` }];
    const header = 'module Demo exposing (answer)\nimport Values exposing (..)\n';
    const { error, bytes } = await compile(header + `answer n =
    case make n of
        Visible value -> value + 1
`, listCore, preludeCore, coreData, libraries);
    assert.equal(error, null, JSON.stringify(error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(bytes));
    assert.equal(instance.exports.answer(41), 42);
    const hidden = await compile(header + 'answer = let item = Secret 1 in 0', listCore, preludeCore, coreData, libraries);
    assert.match(hidden.error?.message, /Unknown name: Secret/);
});

test('wildcard imports resolve trusted core helpers and allow local definitions to shadow them', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
import Basics as Base exposing (..)
import Maybe as Opt exposing (..)
import List as Seq exposing (..)

map n = n + 1
sum x y = x + y

answer n =
    case Base.compare n 0 of
        Base.LT -> 0
        Base.EQ -> 1
        Base.GT -> Opt.withDefault 0 (Opt.map map (Just (Seq.foldl sum 0 [ n, 2 ])))
`);
    assert.deepEqual([-1, 0, 39].map(exports.answer), [0, 1, 42]);
});

test('selected imports reject ambiguous, missing, and private names at the import token', async () => {
    const entry = body => `module Demo exposing (answer)\n${body}\nanswer = 42`;
    const sources = [
        { name: 'A', source: 'module A exposing (value)\nvalue = 1\nhidden = 3' },
        { name: 'B', source: 'module B exposing (value)\nvalue = 2' },
        { name: 'C', source: 'module C exposing (value)\nimport A exposing (value)' },
    ];
    for (const [imports, message, token, location] of [
        ['import A exposing (value)\nimport B exposing (value)', 'Ambiguous imported value: value', 'value'],
        ['import A exposing (value, value)', 'Ambiguous imported value: value', 'value'],
        ['import A exposing (hidden)', 'A does not expose hidden', 'hidden'],
        ['import A exposing (absent)', 'A does not expose absent', 'absent'],
        ['import C exposing (value)', 'C.elm: Export is not defined: value', 'value', sources[2].source],
    ]) {
        const source = entry(imports);
        const { error, bytes } = await compile(source, listCore, preludeCore, coreData, sources);
        assert.equal(error?.stage, 'Compile', JSON.stringify(error));
        assert.ok(error.message.includes(message), error.message);
        assert.equal((location ?? source).slice(error.offset, error.endOffset), token);
        if (!location) assert.equal(error.offset, source.lastIndexOf(token));
        assert.deepEqual(bytes, []);
    }
});

const tokenModules = [
    { name: 'Alpha', source: `module Alpha exposing (Token(..), create)

type Token a = Token a | Empty
type Secret = Secret Int

create : Int -> Token Int
create n = Token n
` },
    { name: 'Beta', source: `module Beta exposing (Token, create, read)

type Token a = Token a

create : Int -> Token Int
create n = Token (n + 2)

read : Token Int -> Int
read value =
    case value of
        Token n -> n
` },
    { name: 'Wrap', source: `module Wrap exposing (..)
import Alpha as A

type Wrapped = Wrapped (A.Token Int)
` },
];

test('modules share selected and qualified custom types and constructors without exporting them to Wasm', async () => {
    const artifact = await compile(`module Demo exposing (Local(..), answer)
import Alpha as A exposing (Token(..))
import Beta as B
import Wrap as W

type Local = Local Int

readAlpha : Token Int -> Int
readAlpha value =
    case W.Wrapped value of
        W.Wrapped (A.Token n) -> n
        W.Wrapped Empty -> 0

readBeta : B.Token Int -> Int
readBeta value =
    case value of
        _ -> B.read value

answer offset = readAlpha (Token offset) + readBeta (B.create 0)
`, listCore, preludeCore, coreData, tokenModules);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.deepEqual([40, 0].map(instance.exports.answer), [42, 2]);
});

test('module-scoped types are distinct and opaque constructors are not visible', async () => {
    const entry = body => `module Demo exposing (answer)\n${body}`;
    for (const [body, message, token] of [
        ['import Alpha as A\nimport Beta as B\n\nanswer = B.read (A.create 1)', 'Expected Beta.Token Int, got Alpha.Token Int', '(A.create 1)'],
        ['import Beta as B\n\nanswer = B.read (B.Token 1)', 'Unknown or unexposed name: B.Token', 'B.Token'],
        ['import Beta as B\n\nanswer =\n    case B.create 1 of\n        B.Token n -> n', 'Unknown constructor: B.Token', 'B.Token'],
        ['import Beta exposing (Token(..))\n\nanswer = 0', 'Beta does not expose constructors of Token', 'Token'],
        ['import Alpha exposing (Token)\nimport Beta exposing (Token)\n\nanswer = 0', 'Ambiguous imported type: Token', 'Token'],
        ['import Alpha exposing (Missing)\n\nanswer = 0', 'Alpha does not expose type Missing', 'Missing'],
        ['import Alpha exposing (Token)\n\nanswer = Token 1', 'Unknown name: Token', 'Token'],
        ['import Alpha as A\n\nread : A.Secret -> Int\nread value = 0\nanswer = 0', 'Unknown type: A.Secret', 'A.Secret'],
    ]) {
        const source = entry(body);
        const { error, bytes } = await compile(source, listCore, preludeCore, coreData, tokenModules);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.equal(source.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

const recordModules = [
    { name: 'Alpha', source: `module Alpha exposing (Pair, Envelope, read)

type Hidden = Hidden Int

type alias Private = { wrapped : Hidden }
type alias Pair a = { second : a, first : a }
type alias Envelope = { contents : Private }

read : Envelope -> Int
read envelope =
    case envelope.contents.wrapped of
        Hidden value -> value
` },
    { name: 'Beta', source: `module Beta exposing (..)

type alias Pair = { first : Int, second : Int }
` },
    { name: 'Wrap', source: `module Wrap exposing (Box, pack)
import Alpha as A

type alias Box = { payload : A.Pair Int }

pack : Int -> Box
pack n = Box (A.Pair n 2)
` },
];

test('exported record aliases keep structural types and distinct constructor helpers', async () => {
    const artifact = await compile(`module Demo exposing (answer)
import Alpha as A exposing (Pair, Envelope)
import Beta as B
import Wrap exposing (Box, pack)

type Hidden = Hidden Bool

make : (Int -> Int -> Pair Int) -> Int -> Pair Int
make build n = build n 3

readBox : Box -> Int
readBox box = box.payload.second

answer offset =
    let
        build = B.Pair 4
        left = make A.Pair offset
        right = build 5
        copy : B.Pair
        copy = Pair left.second left.first
    in
    readBox (pack offset) + copy.second + left.first + right.first + right.second
`, listCore, 'module Prelude exposing (..)', [], recordModules);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.deepEqual([15, 0].map(instance.exports.answer), [42, 12]);
});

test('record alias diagnostics respect module privacy and defining-module types', async () => {
    for (const [body, message, token] of [
        ['import Alpha exposing (Pair(..))\nanswer = 0', 'Alpha does not expose constructors of Pair', 'Pair'],
        ['import Alpha exposing (Private)\nanswer = 0', 'Alpha does not expose type Private', 'Private'],
        ['import Alpha as A\nanswer = (A.Private 1).wrapped', 'Unknown or unexposed name: A.Private', 'A.Private'],
        ['import Alpha as A\ntype Hidden = Hidden Int\nanswer = A.read (A.Envelope { wrapped = Hidden 1 })', 'Expected { wrapped : Alpha.Hidden }, got { wrapped : Hidden }', '{ wrapped = Hidden 1 }'],
        ['import Alpha exposing (Pair)\nimport Beta exposing (Pair)\nanswer = 0', 'Ambiguous imported type: Pair', 'Pair'],
    ]) {
        const source = 'module Demo exposing (answer)\n' + body;
        const { error, bytes } = await compile(source, listCore, preludeCore, coreData, recordModules);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.equal(source.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

const aliasModules = [
    { name: 'Support', source: `module Support exposing (Action, Outcome, Number, Copy)

type alias Action a = Int -> Outcome a
type alias Outcome a = Result Int a
type alias Number = Int
type alias Private = { value : Int }
type alias Copy = Private
` },
    { name: 'Math', source: `module Math exposing (advance)
import Support exposing (Action)

advance : Action Int
advance n = Ok (n + 2)
` },
];

test('general aliases expand through imports, callback annotations, and private aliases', async () => {
    const artifact = await compile(`module Demo exposing (answer)
import Math
import Support as S exposing (Outcome)

read : Outcome Int -> S.Number
read result =
    case result of
        Ok n -> n
        Err reason -> reason

run : S.Action Int -> S.Action Int
run action n = action n

answer offset =
    let
        copy : S.Copy
        copy = { value = offset }
        step : S.Action Int
        step n = run Math.advance n
    in
    read (step copy.value)
`, listCore, preludeCore, coreData, aliasModules);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.deepEqual([40, 0].map(instance.exports.answer), [42, 2]);
});

test('general aliases check arity and cycles but do not generate value constructors', async () => {
    for (const [body, message, token] of [
        ['import Support as S\nanswer = S.Number 1', 'Unknown or unexposed name: S.Number', 'S.Number'],
        ['import Support as S\nanswer = S.Outcome 1', 'Unknown or unexposed name: S.Outcome', 'S.Outcome'],
        ['import Support as S\nanswer = S.Action 1', 'Unknown or unexposed name: S.Action', 'S.Action'],
        ['import Support as S\nanswer = (S.Copy 1).value', 'Unknown or unexposed name: S.Copy', 'S.Copy'],
        ['import Support as S\nhelper : S.Action -> Int\nhelper value = 0\nanswer = 0', 'S.Action expects 1 type argument(s), got 0', 'S.Action'],
        ['type alias Loop = Int -> Loop\nanswer = 0', 'Recursive type alias: Loop', 'Loop'],
        ['type alias First = Second\ntype alias Second = First\nanswer = 0', 'Recursive type alias: First', 'First'],
    ]) {
        const source = 'module Demo exposing (answer)\n' + body;
        const { error, bytes } = await compile(source, listCore, preludeCore, coreData, aliasModules);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.equal(source.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('libraries keep separate closure indices, private definitions and source offsets', async () => {
    const library = (name, operator) => ({ name, source: `module ${name} exposing (run)
run n =
    let
        helper a b = n + a ${operator} b
        staged = helper 2
    in
    staged 3
` });
    const artifact = await compile(`module Demo exposing (answer)
import A
import B

answer n = A.run n - B.run n
`, listCore, 'module Prelude exposing (..)', [], [library('A', '+'), library('B', '-')]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.equal(instance.exports.answer(40), 6);
    assert.equal(instance.exports.answer(-40), 6);
});

test('module diagnostics locate missing imports, cycles, duplicate aliases and private references', async () => {
    const entry = body => `module Demo exposing (answer)\n${body}`;
    const lib = (name, body) => ({ name, source: `module ${name} exposing (value)\n${body}` });
    const a = lib('A', 'value = 1\nhidden = 2');
    const b = lib('B', 'value = 2');
    for (const [source, modules, message, token, location = source] of [
        [entry('import Missing\nanswer = 0'), [], 'Missing module: Missing', 'Missing'],
        [entry('import A\nanswer = A.hidden'), [a], 'Unknown or unexposed name: A.hidden', 'A.hidden'],
        [entry('import A as X\nimport B as X\nanswer = 0'), [a, b], 'Duplicate import qualifier: X', 'X'],
        [entry('import A\nanswer = 0'), [lib('A', 'import B\nvalue = 1'), lib('B', 'import A\nvalue = 2')], 'B.elm: Cyclic module import: A', 'A', lib('B', 'import A\nvalue = 2').source],
        [entry('import A\nanswer = A.value'), [{ name: 'A', source: b.source }], 'Expected module A, got B', 'B', b.source],
        [entry('import A\nanswer = A.value'), [lib('A', 'value = hidden'), lib('B', 'value = 2\nhidden = 2')], 'A.elm: value: Unknown name: hidden', 'hidden', lib('A', 'value = hidden').source],
    ]) {
        const { error, bytes } = await compile(source, listCore, preludeCore, coreData, modules);
        assert.equal(error?.stage, 'Compile', JSON.stringify(error));
        assert.ok(error.message.includes(message), error.message);
        assert.equal(location.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('String and Char literals preserve UTF-16 lengths and Unicode code points', async () => {
    const example = await instantiate(read('workbench/text-literals.txt'));
    assert.equal(example.exports.answer(), 42);

    const artifact = await compile(String.raw`module Demo exposing (empty, escaped, multiline, codes)
empty = String.length ""
escaped = String.length "a\n\t\r\"\'\\\u{1F680}🚀"
multiline = String.length """one
"two" """

codes = Char.toCode '🚀' + Char.toCode '\u{1F680}' + Char.toCode '\'' + Char.toCode '\\' + Char.toCode '\t'
`, listCore, 'module Prelude exposing (..)', []);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.equal(instance.exports.empty(), 0);
    assert.equal(instance.exports.escaped(), 11);
    assert.equal(instance.exports.multiline(), 10);
    assert.equal(instance.exports.codes(), 2 * 0x1F680 + 39 + 92 + 9);
});

test('the upstream Char projection preserves code units and ASCII classifications', async () => {
    const artifact = await compile(String.raw`module Demo exposing (code, classify, surrogate, surrogatePair, wide)
import Char as C exposing (Char, isDigit)

flags : C.Char -> Int
flags character =
    let
        digit = if isDigit character then 1 else 0
        hexDigit = if C.isHexDigit character then 2 else 0
        lower = if C.isLower character then 4 else 0
    in
    digit + hexDigit + lower

code value = C.toCode (C.fromCode value)
classify value = flags (C.fromCode value)
surrogate value =
    if String.length (String.fromChar (C.fromCode value)) == 1 then 1 else 0
surrogatePair =
    if String.fromChar (C.fromCode 0xD800) ++ String.fromChar (C.fromCode 0xDC00) == "\u{10000}" then 42 else 0
wide = C.toCode (C.fromCode (4294967296 + 65))
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const wasm = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(wasm), []);
    const { exports } = new WebAssembly.Instance(wasm);
    assert.deepEqual(Object.keys(exports), ['code', 'classify', 'surrogate', 'surrogatePair', 'wide']);
    for (const point of [-2147483648, -1, 0, 0xd7ff, 0xd800, 0xdbff, 0xdc00, 0xdfff, 0xe000, 0xffff, 0x10000, 0x1f680, 0x10ffff, 0x110000, 2147483647]) {
        const char = point < 0 || point > 0x10ffff ? '\uFFFD' : String.fromCodePoint(point);
        // Stock Char.toCode reads a missing low surrogate and returns NaN in JS.
        const stockCode = point >= 0xd800 && point <= 0xdbff ? char.charCodeAt(1) : char.codePointAt(0);
        assert.equal(exports.code(point), Number.isNaN(stockCode) ? point : stockCode, `fromCode ${point}`);
        assert.equal(exports.surrogate(point), Number(char.length === 1), `UTF-16 width ${point}`);
    }
    assert.equal(exports.surrogatePair(), 42);
    assert.equal(exports.wide(), 0xfffd);
    for (const point of [...Array(128).keys(), 0x03c0, 0x0660, 0xff10, 0x10428]) {
        const char = String.fromCodePoint(point);
        const flags = Number(/[0-9]/.test(char)) + 2 * Number(/[0-9A-Fa-f]/.test(char)) + 4 * Number(/[a-z]/.test(char));
        assert.equal(exports.classify(point), flags, `classify ${char}`);
    }
});

test('Char.toLower matches JS Unicode casing, including expanded UTF-16 text', async () => {
    const { exports } = await instantiate(String.raw`module Demo exposing (lowerCode, dottedI)
import Char as C exposing (toLower)

lowerCode value = C.toCode (toLower (C.fromCode value))
dottedI =
    let
        lowered = C.toLower '\u{0130}'
    in
    if String.fromChar lowered == "i\u{0307}"
        && String.cons lowered "!" == "i\u{0307}!"
        && C.toLower lowered == lowered
        && 'i' < lowered && lowered < 'j'
        && C.fromCode 0x110000 /= lowered
    then
        42
    else
        0
`);
    assert.equal(exports.dottedI(), 42);
    for (const point of [0, 0x41, 0x5a, 0x7a, 0xc9, 0x0130, 0x0178, 0x01c5, 0x03a3, 0x0416, 0x1e9e, 0x212a, 0xab70, 0x10400, 0x1e900, 0x1f680, 0x10ffff]) {
        assert.equal(exports.lowerCode(point), String.fromCodePoint(point).toLowerCase().codePointAt(0), `lowercase U+${point.toString(16)}`);
    }
    if (process.versions.unicode === '16.0') {
        for (let point = 0; point <= 0x10ffff; point++) {
            const expected = String.fromCodePoint(point).toLowerCase().codePointAt(0);
            const actual = exports.lowerCode(point);
            if (actual !== expected) assert.equal(actual, expected, `lowercase U+${point.toString(16)}`);
        }
    }
});

test('workbench Unicode example exports callable string transformations', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(read('workbench/unicode.txt'));
    const call = (name, value) => invoke(exports, metadata.find(fn => fn.name === name), [value]);
    assert.equal(call('shout', '  Straße!  '), 'STRASSE!');
    assert.equal(call('lowercase', 'ΟΣ ΟΣΑ'), 'ος οσα');
    assert.equal(call('backwards', 'A🚀B'), 'B🚀A');
    assert.equal(call('digits', 'Room 42'), '42');
});

test('Unicode casing preserves expansions, supplementary letters and final sigma context', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(`module Demo exposing (upper, lower, mapUpper, expanded, locale)
upper text = String.toUpper text
lower text = String.toLower text
mapUpper text = String.map Char.toUpper text
expanded =
    let
        ligature = Char.toUpper 'ﬃ'
        sharp = Char.toUpper 'ß'
    in
    if Char.toCode ligature == 70 && 'F' < ligature && ligature < 'G' && Char.toUpper ligature == ligature then
        String.fromList [ ligature, sharp, Char.toLower ligature, Char.toLower sharp, Char.toUpper (Char.toLower 'İ') ]
    else
        ""
locale = String.fromList [ Char.toLocaleUpper 'ß', Char.toLocaleLower 'İ' ]
`);
    const call = (name, ...args) => invoke(exports, metadata.find(fn => fn.name === name), args);
    assert.equal(call('expanded'), 'FFISSffissI\u0307');
    assert.equal(call('locale'), 'SSi\u0307');
    const check = text => {
        assert.equal(call('upper', text), text.toUpperCase());
        assert.equal(call('lower', text), text.toLowerCase());
        assert.equal(call('mapUpper', text), text.toUpperCase());
    };
    for (const text of ['', 'Straße İı ﬃ ᾷ ΐ', '𐐀𐐨🚀', 'Σ ΣΣ ΣΣΣ', 'ΟΣ! ΟΣΑ', 'AΣ\u0301B AΣ\u0301!', 'A\u0345Σ', 'AΣ.ΣΣ', '\ud800Σ\udc00']) check(text);
    if (process.versions.unicode === '16.0') {
        for (let point = 0; point <= 0x10ffff; point += 4096) {
            check(String.fromCodePoint(...Array.from({ length: 4096 }, (_, i) => point + i)));
        }
    }
});

test('Char requires the upstream source and keeps kernel operations private', async () => {
    const demo = body => `module Demo exposing (answer)\nanswer = ${body}`;
    const source = demo("Char.toCode (Char.toLower 'A')");
    const absent = await compile(source, listCore, preludeCore, coreData.filter(module => module.name !== 'Char'));
    assert.equal(absent.error?.stage, 'Core');
    assert.match(absent.error.message, /Char.elm: Module source was not provided/);
    const changed = (before, after) => coreData.map(module => module.name === 'Char'
        ? { ...module, source: module.source.replace(before, after) }
        : module);
    const invalid = await compile(source, listCore, preludeCore, changed('Elm.Kernel.Char.toLower', 'Elm.Kernel.Char.toUpper'));
    assert.equal(invalid.error?.stage, 'Core');
    assert.match(invalid.error.message, /Char.elm: Expected the upstream Char signature and kernel binding for toLower/);
    const pure = await compile(demo("if Char.isLower 'a' then 1 else 0"), listCore, preludeCore, changed('0x61 <= code && code <= 0x7A', '0x62 <= code && code <= 0x7A'));
    assert.equal(pure.error, null, JSON.stringify(pure.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(pure.bytes));
    assert.equal(instance.exports.answer(), 0);
    const privateKernel = await compile(demo("Char.toCode (Elm.Kernel.Char.toLower 'A')"));
    assert.match(privateKernel.error?.message, /Unknown or unexposed name: Elm.Kernel.Char.toLower/);
});

test('direct self tail calls use constant stack space and preserve simultaneous arguments', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

walk : Int -> Int -> Int -> Int
walk steps first second =
    if steps <= 0 then first
    else
        case (steps, first) of
            (1, _) -> walk 0 second first
            _ -> walk (steps - 1) second first

answer steps = walk steps 41 42
`);
    assert.deepEqual([0, 1, 150000, 150001].map(exports.answer), [41, 42, 41, 42]);
});

test('a prefix check over a core suffix matches clipping without replacing custom bodies', async () => {
    const source = `module Demo exposing (match, empty)
match offset = if String.startsWith "🚀" (String.dropLeft offset "a🚀b") then 42 else 0
empty offset = if String.startsWith "" (String.dropLeft offset "a🚀b") then 42 else 0
`;
    const { exports } = await instantiate(source);
    assert.deepEqual([-1, 0, 1, 2, 4, 99].map(exports.match), [0, 0, 42, 0, 0, 0]);
    assert.deepEqual([-1, 4, 99].map(exports.empty), [42, 42, 42]);
    const modified = coreData.map(item => item.name === 'String'
        ? { ...item, source: item.source.replace('slice n (length string) string', '""') }
        : item);
    const artifact = await compile(source, listCore, preludeCore, modified);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.equal(instance.exports.match(1), 0);
});

test('the upstream String helpers preserve UTF-16 slicing and keep kernels private', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer =
    let
        full = "a🚀b"
    in
    if String.slice -3 -1 full == String.fromChar '🚀'
        && String.slice -20 10 full == full
        && String.isEmpty (String.slice 3 2 full)
        && String.dropLeft 3 full == "b"
        && String.startsWith "a🚀" full
        && not (String.startsWith "a🚀c" full)
    then
        42
    else
        0
`);
    assert.equal(exports.answer(), 42);
    const { error } = await compile('module Demo exposing (answer)\nanswer = String.length (Elm.Kernel.String.slice 0 1 "a")');
    assert.equal(error?.stage, 'Compile');
    assert.match(error.message, /Unknown or unexposed name: Elm.Kernel.String.slice/);
});

test('String.fromInt formats signed and unsigned magnitudes without overflowing', async () => {
    const { exports } = await instantiate(`module Demo exposing (width, unsigned, min64)
import Bitwise

width n = String.length (String.fromInt n)
unsigned n = width (Bitwise.shiftRightZfBy 0 n)
min64 = width (0 - (2147483648 * 4294967296))
`);
    assert.deepEqual([0, 9, 10, -1, -100, -2147483648].map(exports.width), [1, 1, 2, 2, 4, 11]);
    assert.equal(exports.unsigned(-1), 10);
    assert.equal(exports.min64(), 20);
});

test('String.toList decodes code points in order and preserves formatted content', async () => {
    const { exports } = await instantiate(`module Demo exposing (code, minCode, empty)

at : Int -> List Char -> Int
at index chars =
    case chars of
        [] -> -1
        char :: rest -> if index == 0 then Char.toCode char else at (index - 1) rest

code index = at index (String.toList ("A🚀é" ++ String.fromInt (-42) ++ "🙈"))
minCode index = at index (String.toList (String.fromInt (2147483648 * 4294967296)))
empty = List.length (String.toList "")
`);
    for (const [exportName, expected] of [['code', 'A🚀é-42🙈'], ['minCode', '-9223372036854775808']]) {
        const codes = Array.from(expected, char => char.codePointAt(0));
        assert.deepEqual(codes.map((_, index) => exports[exportName](index)), codes);
        assert.equal(exports[exportName](codes.length), -1);
    }
    assert.equal(exports.empty(), 0);
});

test('string append joins dynamic UTF-16 values, including across arena growth', async () => {
    const { exports } = await instantiate(`module Demo exposing (join, grow)
join n = String.length (choose n ++ "" ++ ("🚀" ++ choose (n + 1)))
grow n = String.length (repeat n)

choose n =
    if n == 0 then "" else "élm"

double text = text ++ text

repeat : Int -> String
repeat count =
    if count == 0 then "🚀" else double (repeat (count - 1))
`);
    assert.deepEqual([-1, 0, 1].map(exports.join), [5, 5, 8]);
    assert.equal(exports.grow(14), 32768);
    assert.equal(exports.grow(0), 2);
});

test('string append shares right-associative precedence with cons and rejects non-strings', async () => {
    const header = 'module Demo exposing (answer)\n';
    const { exports } = await instantiate(header + `answer =
    case ("a" ++ "b") :: [] of
        head :: _ -> String.length head
        [] -> 0
`);
    assert.equal(exports.answer(), 2);
    for (const [body, operand] of [
        ['String.length ("a" ++ "b" :: [])', '"b" :: []'],
        ['String.length ("a" ++ (40 + 2))', '(40 + 2)'],
    ]) {
        const source = header + 'answer = ' + body;
        const { error } = await compile(source);
        assert.equal(error?.stage, 'Compile', JSON.stringify(error));
        assert.equal(source.slice(error.offset, error.endOffset), operand);
    }
});

test('the unchanged vendored Peg.Rule module constructs and matches rules in Wasm', async () => {
    const source = fs.readFileSync(path.join(__dirname, '../../deps/elm-peg/src/Peg/Rule.elm'), 'utf8');
    const artifact = await compile(`module Demo exposing (score)
import Peg.Rule as P exposing (Rule(..))

score flag =
    if flag == 0 then
        inspect (MatchLiteral "peg🚀")
    else
        inspect (Sequence [P.MatchNot 'A', P.MatchAny])

inspect : Rule -> Int
inspect rule =
    case rule of
        MatchLiteral text -> String.length text
        P.Sequence (P.MatchNot char :: _) -> Char.toCode char
        _ -> 0
`, listCore, preludeCore, coreData, [{ name: 'Peg.Rule', source }]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['score']);
    assert.deepEqual([0, 1, 0].map(instance.exports.score), [5, 65, 5]);
});

test('the unchanged PEG evaluator runs located callbacks and reports UTF-16 failures in Wasm', async () => {
    const modules = [
        ...['Peg.Parse', 'Peg.Rule'].map(name => ({ name, source: fs.readFileSync(path.join(__dirname, '../../deps/elm-peg/src', name.replace('.', '/') + '.elm'), 'utf8') })),
        { name: 'Dict', source: readCore('Dict.elm') },
    ];
    const artifact = await compile(`module Demo exposing (run)
import Peg.Parse as Peg
import Peg.Rule exposing (Rule(..))

save : String -> String -> Int -> Int -> Result String Int
save label text offset state =
    if label == "save" && text == "🚀" then Ok (state + offset) else Err "wrong capture"

check : String -> String -> Int -> Int -> (Bool, Int)
check label text offset state = (label == "check" && offset == 3 && text == "🚀", state)

run mode =
    let
        input = if mode == 0 then "a🚀!" else "a🚀?"
        rules =
            [ ("start", Sequence [MatchLiteral "a", Collect (RuleRef "token"), ConditionalPredicate "check", Action "save", MatchLiteral "!"])
            , ("token", Sequence [MatchAny, MatchNot 'x'])
            ]
    in
    case Peg.parseLocated rules 39 save check input of
        Ok value -> value
        Err error -> 0 - (error.position + 1)
`, listCore, preludeCore, coreData, modules);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual([0, 1, 0].map(instance.exports.run), [42, -4, 42]);
});

test('unchanged upstream Dict executes ordered lookups, removal, and merge in Wasm', async () => {
    const artifact = await compile(`module Demo exposing (lookup, removal, merged)
import Dict

lookup key =
    let
        values = Dict.fromList [("key1", 7), ("key2", 9), ("key1", 42)]
    in
    case Dict.get ("key" ++ String.fromInt key) values of
        Just value -> value
        Nothing -> -1

removal key =
    Dict.foldl (\\_ digit total -> total * 10 + digit) 0 (Dict.remove key (Dict.fromList [(-4, 7), (0, 9), (3, 2)]))

left key value total = total * 10 + value
both key a b total = total * 10 + a + b
right key value total = total * 10 + value

merged = Dict.merge left both right (Dict.fromList [("c", 3), ("a", 1)]) (Dict.fromList [("b", 2), ("c", 1)]) 0
`, listCore, preludeCore, coreData, [{ name: 'Dict', source: readCore('Dict.elm') }]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    const { lookup, removal, merged } = instance.exports;
    assert.deepEqual([1, 2, 3].map(lookup), [42, 9, -1]);
    assert.deepEqual([-4, 0, 3, 42].map(removal), [92, 72, 79, 792]);
    assert.equal(merged(), 124);
});

test('the unchanged Wasm.Core encoder emits a valid module through the bootstrap mailbox', async () => {
    const modules = ['Wasm.Core', 'Wasm.Core.Bytes', 'Wasm.Core.Immediate', 'Wasm.Core.Instruction', 'Wasm.Core.Type'].map(name => ({
        name,
        source: fs.readFileSync(path.join(__dirname, '../../src', name.replaceAll('.', '/') + '.elm'), 'utf8'),
    }));
    const artifact = await compileBootstrap(`module Demo exposing (run)
import Wasm.Core as Core
import Wasm.Core.Instruction exposing (Instruction(..))
import Wasm.Core.Type exposing (Composite(..), ValueType(..))

program : Core.Module
program =
    let
        empty = Core.empty
    in
    { empty
        | types = [ [ { final = True, supertype = Nothing, composite = FunctionType [] [ I32 ] } ] ]
        , functions = [ { typeIndex = 0, locals = [ I32, I32, I64, I32 ], body = [ I32Const -42 ] } ]
        , exports = [ { name = "answer", description = Core.FunctionRef 0 } ]
    }

run : String -> List Int
run input =
    case Core.encode (if String.length input == 0 then Core.empty else program) of
        Ok bytes -> bytes
        Err _ -> [ -1 ]
`, modules);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    const emit = input => {
        writeBootstrapInput(instance.exports, input);
        assert.equal(instance.exports.run(), 0);
        return readBootstrapResult(instance.exports);
    };
    assert.deepEqual(emit(''), [0, 0x61, 0x73, 0x6d, 1, 0, 0, 0]);
    const bytes = emit('😀');
    assert.deepEqual(bytes.slice(-14), [0x0a, 12, 1, 10, 3, 2, 0x7f, 1, 0x7e, 1, 0x7f, 0x41, 0x56, 0x0b]);
    const encoded = await WebAssembly.instantiate(Uint8Array.from(bytes));
    assert.equal(encoded.instance.exports.answer(), -42);
    assert.deepEqual(emit(''), [0, 0x61, 0x73, 0x6d, 1, 0, 0, 0]);
});

test('compileBootstrapWithModules checks its typed entry without changing ordinary exports', async () => {
    const entry = `module Demo exposing (run, normal)
run : String -> List Int
run input = [ String.length input ]
normal value = value + 0
`;
    const normal = await compile(entry);
    assert.match(normal.error?.message, /Export run must take and return only Int/);
    const { exports } = await instantiate(entry.replace('(run, normal)', '(normal)'));
    assert.deepEqual(Object.keys(exports), ['normal']);
    assert.equal(exports.normal(-2147483648), -2147483648);

    for (const [source, message] of [
        [entry.replace('(run, normal)', '(normal)'), /must expose run : String -> List Int/],
        [entry.replace('run : String -> List Int\n', ''), /must have type run : String -> List Int/],
        [entry.replace('String -> List Int', 'Int -> List Int'), /must have type run : String -> List Int/],
        [entry.replace('String -> List Int', 'String -> List String'), /must have type run : String -> List Int/],
    ]) {
        const artifact = await compileBootstrap(source);
        assert.equal(artifact.error?.stage, 'Compile');
        assert.match(artifact.error.message, message);
        assert.deepEqual(artifact.bytes, []);
    }

    const reversedList = customList.replace('Nil | Cons a (List a)', 'Cons a (List a) | Nil');
    const artifact = await compileBootstrap(entry, [], reversedList);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const wasm = new WebAssembly.Instance(new WebAssembly.Module(Uint8Array.from(artifact.bytes))).exports;
    writeBootstrapInput(wasm, 'AB');
    assert.equal(wasm.run(), 0);
    assert.deepEqual(readBootstrapResult(wasm), [2]);

    const incompatibleList = customList.replace('Nil | Cons a (List a)', 'Nil | Cons a (List a) | Other');
    const incompatible = await compileBootstrap(entry, [], incompatibleList);
    assert.equal(incompatible.error?.stage, 'Core');
    assert.match(incompatible.error.message, /standard List layout/);
});

test('bootstrap parser checkpoints retain recursive results and discard temporary values', async () => {
    const libraries = [{ name: 'MicroElm.Compiler', source: `module MicroElm.Compiler exposing (parseSource, Item(..))

type Item = Item { original : String, changed : String } (List Item)

parseSource : String -> List Item
parseSource input =
    let
        changed = input ++ "🚀"
    in
    [ Item { original = input, changed = changed } [Item { original = changed, changed = "inside" } []] ]
` }];
    const artifact = await compileBootstrap(`module Demo exposing (run)
import MicroElm.Compiler exposing (Item(..), parseSource)

run : String -> List Int
run input =
    case (parseSource input, parseSource (input ++ "x")) of
        ( [Item first [Item child []]], [Item second _] ) ->
            if child.original == first.changed && child.changed == "inside" then
                [String.length first.original, String.length first.changed, String.length second.changed]
            else []
        _ -> []
`, libraries);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    for (const input of ['', 'a'.repeat(320), '🚀', 'x']) {
        // Keep byte outputs in range even when allocation patterns differ.
        const wire = input.slice(0, 100);
        writeBootstrapInput(instance.exports, wire);
        assert.equal(instance.exports.run(), 0);
        assert.deepEqual(readBootstrapResult(instance.exports), [wire.length, wire.length + 2, wire.length + 3]);
    }
});

test('bootstrap string literals survive scratch resets and dynamic string allocation', async () => {
    const artifact = await compileBootstrap(`module Demo exposing (run)
run : String -> List Int
run input =
    let
        label = "🚀!"
        joined = label ++ input
        again = label ++ input
    in
    if joined == again && String.startsWith label joined && String.dropLeft 3 joined == input then
        [String.length label, String.length joined]
    else
        []
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    for (const input of ['', 'a'.repeat(240), '🚀', 'x', 'y']) {
        writeBootstrapInput(instance.exports, input);
        assert.equal(instance.exports.run(), 0);
        assert.deepEqual(readBootstrapResult(instance.exports), [3, 3 + input.length]);
    }
});

test('bootstrap startup expands packed literal lengths and units before the first request', async () => {
    const build = text => compileBootstrap(`module Demo exposing (run)
run : String -> List Int
run input =
    let
        label = "${text}"
    in
    if String.endsWith "🚀" label then
        [ String.length label // 65536, String.length label - 65536, String.length input ]
    else
        []
`);
    const artifact = await build('a'.repeat(65536) + '🚀');
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const small = await build('🚀');
    // A u32 per added unit plus the variable-length section sizes.
    assert.ok(artifact.bytes.length - small.bytes.length < 65536 * 4 + 128);
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    for (const input of ['abc', '']) {
        writeBootstrapInput(instance.exports, input);
        assert.equal(instance.exports.run(), 0);
        assert.deepEqual(readBootstrapResult(instance.exports), [1, 2, input.length]);
    }
});

test('bootstrap mailbox bounds UTF-16 input and packed output across requests and failures', async () => {
    const inputCapacity = 1048576;
    const resultCapacity = 1048576;
    const artifact = await compileBootstrap(`module Demo exposing (run)

repeat : Int -> List Int -> List Int
repeat count tail =
    if count == 0 then
        tail
    else if count == 1 then
        255 :: tail
    else
        let
            half = count // 2
        in
        repeat half (repeat (count - half) tail)

run : String -> List Int
run input =
    let
        width = String.length input
    in
    if width > 16 then
        if String.startsWith "T" input then
            [ modBy 0 width ]
        else
            case String.toList (String.slice (width - 1) width input) of
                [ last ] -> [ width // 65536, Char.toCode last ]
                _ -> [ 0 ]
    else
        case String.toList input of
            [ 'x' ] -> 0 :: repeat ${resultCapacity - 2} [ 128 ]
            [ 'y' ] -> 7 :: repeat ${resultCapacity} []
            [ 'z' ] -> [ 7, -1 ]
            [ 'w' ] -> [ 7, 4294967296 ]
            [ single ] -> [ width, Char.toCode single // 256, modBy 256 (Char.toCode single) ]
            [ first, second, last ] ->
                [ width, Char.toCode first, Char.toCode second // 65536
                , modBy 256 (Char.toCode second // 256), modBy 256 (Char.toCode second), Char.toCode last
                ]
            _ -> []
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const module = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    assert.deepEqual(artifact.exports, [
        { name: 'begin', parameters: ['unitCount'], inputs: ['Int'], result: 'Int' },
        { name: 'pushUnit', parameters: ['unit'], inputs: ['Int'], result: 'Int' },
        { name: 'run', parameters: [], inputs: [], result: 'Int' },
        { name: 'resultLen', parameters: [], inputs: [], result: 'Int' },
        { name: 'resultAt', parameters: ['index'], inputs: ['Int'], result: 'Int' },
    ]);
    assert.deepEqual(WebAssembly.Module.exports(module), artifact.exports.map(({ name }) => ({ name, kind: 'function' })));
    const wasm = new WebAssembly.Instance(module).exports;
    const noResult = () => {
        assert.equal(wasm.resultLen(), -1);
        assert.equal(wasm.resultAt(0), -1);
    };
    const request = (source, status = 0) => {
        writeBootstrapInput(wasm, source);
        noResult();
        assert.equal(wasm.run(), status);
    };

    noResult();
    assert.equal(wasm.pushUnit(0), -1);
    assert.equal(wasm.run(), -1);
    assert.equal(wasm.begin(4), 0);
    assert.equal(wasm.pushUnit(65), 0);
    assert.equal(wasm.run(), -1); // Incomplete requests can be finished.
    for (const invalid of [-2147483648, -1, 65536, 2147483647]) {
        assert.equal(wasm.pushUnit(invalid), -2);
    }
    for (const unit of [0xd83d, 0xde00, 66]) {
        assert.equal(wasm.pushUnit(unit), 0);
    }
    assert.equal(wasm.pushUnit(0), -1);
    assert.equal(wasm.run(), 0);
    assert.deepEqual(readBootstrapResult(wasm), [4, 65, 1, 246, 0, 66]);
    assert.equal(wasm.run(), -1); // A run consumes the request, without invalidating the result.
    assert.equal(wasm.pushUnit(0), -1);
    for (const index of [-2147483648, -1, 6, 2147483647]) {
        assert.equal(wasm.resultAt(index), -2);
    }
    assert.deepEqual([5, 1, 5, 4, 0].map(wasm.resultAt), [66, 65, 66, 0, 4]);

    for (const invalid of [-2147483648, -1, inputCapacity + 1, 2147483647]) {
        assert.equal(wasm.begin(invalid), -2);
        noResult();
        assert.equal(wasm.run(), -1);
    }
    request('\ud800');
    assert.deepEqual(readBootstrapResult(wasm), [1, 216, 0]);
    request('\u0000');
    assert.deepEqual(readBootstrapResult(wasm), [1, 0, 0]);
    request('\uffff');
    assert.deepEqual(readBootstrapResult(wasm), [1, 255, 255]);
    request('a'.repeat(inputCapacity - 1) + 'Z');
    assert.deepEqual(readBootstrapResult(wasm), [16, 90]);

    for (let i = 0; i < 2; i++) {
        request('x'); // Repeated requests replace the scratch result.
        assert.equal(wasm.resultLen(), resultCapacity);
        assert.deepEqual([resultCapacity - 1, 65536, 0, 65535, resultCapacity - 1].map(wasm.resultAt), [128, 255, 0, 255, 128]);
        assert.equal(wasm.resultAt(resultCapacity), -2);
    }
    for (const [input, status] of [['y', -3], ['z', -4], ['w', -4]]) {
        request(input, status);
        noResult(); // A partial copy is never published.
        assert.equal(wasm.run(), -1);
    }
    writeBootstrapInput(wasm, 'T' + 'a'.repeat(inputCapacity - 1));
    assert.throws(() => wasm.run(), WebAssembly.RuntimeError); // Wasm execution traps are not mailbox statuses.
    noResult();
    assert.equal(wasm.run(), -1);
    request('');
    assert.equal(wasm.resultLen(), 0);
    assert.equal(wasm.resultAt(0), -2);
    request('A😀B');
    assert.deepEqual(readBootstrapResult(wasm), [4, 65, 1, 246, 0, 66]);
});

test('the unchanged Wasm.Core.Bytes encoder emits exact Wasm wire bytes', async () => {
    const source = fs.readFileSync(path.join(__dirname, '../../src/Wasm/Core/Bytes.elm'), 'utf8');
    const name = 'a'.repeat(128) + 'é😀';
    const artifact = await compile(`module Demo exposing (readByte)
import Bitwise
import Wasm.Core.Bytes as Bytes

readByte fixture input index =
    case Bytes.finish prepend [] (encode fixture input) of
        Ok reversed ->
            if index < 0 then List.length reversed else at index (List.reverse reversed)
        Err _ -> -2

prepend : Int -> List Int -> List Int
prepend byte bytes = byte :: bytes

at : Int -> List Int -> Int
at index bytes =
    case bytes of
        byte :: rest -> if index == 0 then byte else at (index - 1) rest
        [] -> -1

encode : Int -> Int -> Bytes.Encoding
encode fixture input =
    if fixture == 0 then
        Bytes.byte input
    else if fixture == 1 then
        Bytes.uint32 (Bitwise.shiftRightZfBy 0 input)
    else if fixture == 2 then
        Bytes.signed (-2147483648) 2147483647 input
    else if fixture == 3 then
        Bytes.unsigned64 { high = 4294967295, low = 4294967295 }
    else if fixture == 4 then
        Bytes.signed64 { high = 2147483648, low = 0 }
    else if fixture == 5 then
        Bytes.little64 { high = 19088743, low = 2309737967 }
    else if fixture == 6 then
        Bytes.sized (Bytes.together [ Bytes.bytes [ 1, 2 ], Bytes.vector Bytes.byte [ 0, input ], Bytes.empty ])
    else
        Bytes.name "${name}"
`, listCore, preludeCore, coreData, [{ name: 'Wasm.Core.Bytes', source }]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    const { readByte } = instance.exports;
    for (const [fixture, input, hex] of [
        [0, 42, '2a'],
        [1, 0, '00'],
        [1, 128, '8001'],
        [1, -1, 'ffffffff0f'],
        [2, -1, '7f'],
        [2, -65, 'bf7f'],
        [2, -2147483648, '8080808078'],
        [3, 0, 'ffffffffffffffffff01'],
        [4, 0, '8080808080808080807f'],
        [5, 0, 'efcdab8967452301'],
        [6, 255, '0501020200ff'],
        [7, 0, '8601' + Buffer.from(name).toString('hex')],
    ]) {
        const expected = Buffer.from(hex, 'hex');
        assert.equal(readByte(fixture, input, -1), expected.length);
        assert.deepEqual(Array.from(expected, (_, index) => readByte(fixture, input, index)), [...expected]);
        assert.equal(readByte(fixture, input, expected.length), -1);
    }
    assert.equal(readByte(0, 256, -1), -2);
    assert.equal(readByte(6, 256, -1), -2);
});

test('text literal and unsupported Char export errors are reported', async () => {
    const header = 'module Demo exposing (answer)\n';
    for (const [body, stage, message] of [
        ['answer = String.length "unterminated', 'Parse', 'Unterminated string literal'],
        [String.raw`answer = String.length "\q"`, 'Parse', 'Invalid literal escape'],
        [String.raw`answer = Char.toCode '\u{110000}'`, 'Parse', 'Invalid Unicode escape'],
        [String.raw`answer = Char.toCode '\u{D800}'`, 'Parse', 'Invalid Unicode escape'],
        ["answer = Char.toCode 'ab'", 'Parse', 'exactly one character'],
        ["answer = Char.toCode 'a", 'Parse', 'Unterminated character literal'],
        ["answer = String.length 'a'", 'Compile', 'Expected String, got Char'],
        ['answer = Char.toCode "a"', 'Compile', 'Expected Char, got String'],
        ["answer : Char\nanswer = 'a'", 'Compile', 'must take and return only Int'],
    ]) {
        const { error, bytes } = await compile(header + body);
        assert.equal(error?.stage, stage, JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        if (stage === 'Parse') assert.ok(error.offset >= header.length, JSON.stringify(error));
        assert.deepEqual(bytes, []);
    }
});

test('runs historical examples supported by the integer subset', async () => {
    for (const [file, name, args, expected] of [
        ['V001', 'main', [], 42],
        ['V002', 'nice', [], 69],
        ['V003', 'main', [], 3],
        ['V004', 'main', [], 3],
        ['V005', 'main', [], 13],
        ['V006', 'doDiv8And4', [], 2],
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

test('Basics infix operators follow Elm precedence, short-circuiting, and i32 division', async () => {
    const example = await instantiate(read('workbench/basics-operators.txt'));
    assert.deepEqual([84, -2, 200, 201].map(example.exports.score), [42, 0, 100, 0]);

    const { exports } = await instantiate(`module Demo exposing (divide, arithmetic, nested, logic, andSkip, orSkip)
divide a b = a // b
arithmetic = 6 + 4 * 8 // 3 // 2
nested n = (let x = n + 1 in x) // (n // 2)
logic n = if n == 0 || n > 0 && n < 10 then 1 else 0

trap : Int -> Bool
trap n = modBy 0 n == 0

andSkip n = if n < 0 && trap n then 1 else 0
orSkip n = if n >= 0 || trap n then 1 else 0
`);
    for (const [a, b] of [[7, 3], [-7, 3], [7, -3], [-7, -3], [11, 0], [0, 0], [-2147483648, -1]]) {
        assert.equal(exports.divide(a, b), (a / b) | 0);
    }
    assert.equal(exports.arithmetic(), 11);
    assert.equal(exports.nested(9), 2);
    assert.deepEqual([-1, 0, 5, 10].map(exports.logic), [0, 1, 1, 0]);
    assert.equal(exports.andSkip(0), 0);
    assert.equal(exports.orSkip(0), 1);
    assert.throws(() => exports.andSkip(-1), WebAssembly.RuntimeError);
    assert.throws(() => exports.orSkip(-1), WebAssembly.RuntimeError);
});

test('core comparable forwards ordering witnesses through calls and callbacks', async () => {
    const { exports } = await instantiate(`module Demo exposing (numbers, text, characters)

order : comparable -> comparable -> Int
order a b =
    case Basics.compare a b of
        LT -> -1
        EQ -> 0
        GT -> 1

check : comparable -> comparable -> Int
check a b =
    let
        forward offset =
            if a < b then order a b + offset else compareRest offset
        compareRest offset =
            if a == b then offset else order a b + offset
    in
    forward 0

apply : (String -> String -> Int) -> String -> String -> Int
apply callback a b = callback a b

numbers n = check n 0
text n =
    if n == 0 then
        apply order ("a" ++ "é") "aé"
    else if n < 0 then
        check "a" "ab"
    else
        let
            after = order "b"
        in
        after "az"
characters n = if n < 0 then check '🚀' '\\u{E000}' else check 'a' 'a'
`);
    assert.deepEqual([-1, 0, 1].map(exports.numbers), [-1, 0, 1]);
    assert.deepEqual([-1, 0, 1].map(exports.text), [-1, 0, 1]);
    assert.deepEqual([-1, 0].map(exports.characters), [-1, 0]);
});

test('independent comparable constraints survive forwarding, callbacks and partial applications', async () => {
    const { exports } = await instantiate(`module Demo exposing (direct, callback, partial)
rank : comparable2 -> comparable2 -> comparable1 -> comparable1 -> Int
rank a b c d =
    if a < b && c < d then 42 else 0

swap : comparable -> comparable -> comparable1 -> comparable1 -> Int
swap a b c d = rank c d a b

apply : (String -> String -> Int -> Int -> Int) -> Int
apply f = f "a" "z" 2 10

direct = swap [ 2 ] [ 10 ] "a" "z"
callback = apply rank
partial n =
    let
        test : String -> String -> Int
        test = rank n 10
    in
    test "a" "z"
`);
    assert.deepEqual([exports.direct(), exports.callback(), exports.partial(2), exports.partial(12)], [42, 42, 42, 0]);
    const invalid = await compile(`module Demo exposing (answer)
choose : comparable1 -> comparable2 -> Int
choose a b = if b < b then 0 else 1
answer = choose 1 True`);
    assert.match(invalid.error?.message, /Expected comparable2, got Bool/);
});

test('an imported comparable function gets a witness from the caller', async () => {
    const artifact = await compile(`module Demo exposing (answer)
import Keys

answer n = if Keys.before "prefix" ("prefix" ++ " suffix") && Keys.before n 43 then 42 else 0
`, listCore, preludeCore, coreData, [{ name: 'Keys', source: `module Keys exposing (before)

before : comparable -> comparable -> Bool
before key bound = key < bound
` }]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual([41, 43].map(instance.exports.answer), [42, 0]);
});

test('comparable orders lists and tuples lexicographically through generic calls', async () => {
    const { exports } = await instantiate(`module Demo exposing (nested, prefix, partial, lastField)

order : comparable -> comparable -> Int
order a b =
    case compare a b of
        LT -> -1
        EQ -> 0
        GT -> 1

through : comparable -> comparable -> Int
through a b = order ([a], 9) ([b], 9)

nested n =
    if n < 0 then through ("a", 9) ("b", 0)
    else if n == 0 then through ("a", 0) ("a", 0)
    else through ("a", 1) ("a", 0)
prefix n = order [] [ n ]
partial n =
    let
        before = order [ 3, 5 ]
    in
    before [ 3, n ]
lastField n = if (1, "same", n) > (1, "same", 3) then 1 else 0
`);
    assert.deepEqual([-1, 0, 1].map(exports.nested), [-1, 0, 1]);
    assert.equal(exports.prefix(42), -1);
    assert.deepEqual([4, 5, 6].map(exports.partial), [1, 0, -1]);
    assert.deepEqual([3, 4].map(exports.lastField), [0, 1]);
});

test('unit values pass through Results and destructure without crossing the host ABI', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

check : () -> Result String ()
check ( ) = Ok ()

answer n =
    let
        () = ( )
    in
    case check () of
        Ok () -> -(0 - n)
        Err _ -> 0
`);
    assert.equal(exports.answer(42), 42);
    const unit = await instantiate('module Demo exposing (answer)\nanswer : ()\nanswer = ()');
    assert.equal(unit.exports.answer(), undefined);
});

test('string patterns compare UTF-16 content with a fallback and nested coverage', async () => {
    const { exports } = await instantiate(String.raw`module Demo exposing (answer)
answer n =
    let
        values =
            (if n < 0 then "🚀\n" else "🚀")
                :: []
                ++ ["tail"]
    in
    case values of
        "🚀\n" :: _ -> 42
        "🚀" :: _ -> 41
        _ -> 0
`);
    assert.deepEqual([-1, 0].map(exports.answer), [42, 41]);
    const { error } = await compile('module Demo exposing (answer)\nanswer =\n    case "abc" of\n        "abc" -> 1\n        "abc" -> 2\n        _ -> 3');
    assert.match(error?.message, /Duplicate case branch/);
});

test('Char patterns match escaped and supplementary characters inside constructors', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    case Just (if n == 0 then '🚀' else if n == 1 then '\\n' else 'x') of
        Just '🚀' -> 42
        Just '\\n' -> 10
        _ -> 0
`);
    assert.deepEqual([0, 1, 2].map(exports.answer), [42, 10, 0]);
    const { error } = await compile("module Demo exposing (answer)\nanswer =\n    case 65 of\n        'A' -> 42\n        _ -> 0");
    assert.equal(error?.stage, 'Compile');
    assert.match(error.message, /Expected Char, got Int/);
});

test('unchanged Elm.JsArray links opaque Wasm arrays through trusted kernel bindings', async () => {
    const source = `module Demo exposing (answer, get)
import Elm.JsArray as Array exposing (JsArray)

value : JsArray Int
value = Array.singleton 42

answer = Array.length Array.empty + Array.unsafeGet 0 value
get index = Array.unsafeGet index value
`;
    const { exports } = await instantiate(source);
    assert.equal(exports.answer(), 42);
    assert.throws(() => exports.get(-1), WebAssembly.RuntimeError);
    assert.throws(() => exports.get(1), WebAssembly.RuntimeError);

    const missing = await compile(source, listCore, preludeCore, coreData.filter(module => module.name !== 'Elm.JsArray'));
    assert.equal(missing.error?.stage, 'Core');
    const hidden = await compile('module Demo exposing (answer)\nimport Elm.JsArray exposing (JsArray(..))\nanswer = 0');
    assert.match(hidden.error?.message, /does not expose constructors of JsArray/);
    const kernel = await compile('module Elm.JsArray exposing (answer)\nanswer = Elm.Kernel.JsArray.length 0');
    assert.match(kernel.error?.message, /Unknown or unexposed name: Elm.Kernel.JsArray.length/);
});

test('sibling definitions and a piped dictionary constrain closed callback records', async () => {
    const dict = { name: 'Dict', source: readCore('Dict.elm') };
    const artifact = await compile(`module Demo exposing (answer)
import Dict

start = { item = Nothing, unused = Nothing, count = 40, label = "original" }

bump _ state = { state | count = state.count + 2 }
setItem wrap text state = { state | item = Just (wrap text) }

type Item = Item String

choose key text state =
    Dict.fromList
        [ ( "set", setItem Item )
        , ( "bump", bump )
        , ( "label", \\value current -> { current | label = value } )
        ]
        |> (\\dict ->
                case Dict.get key dict of
                    Just operation -> operation text state
                    Nothing -> state
           )

answer n =
    let
        changed = choose (if n < 0 then "set" else "bump") "set" start
    in
    case changed.item of
        Just (Item text) -> if text == "set" && changed.label == "original" then 41 else 0
        Nothing -> changed.count
`, listCore, preludeCore, coreData, [dict]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual([-1, 0].map(instance.exports.answer), [41, 42]);
});

test('private inference sees record updates, projections, and callback expressions', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

update input =
    let
        state = { count = input + 1, keep = "initial" }
    in
    List.map (\\n -> { state | count = n + state.count }) [2]
        |> List.head

readCount value =
    case update value of
        Just state -> state.count
        Nothing -> 0

answer n = readCount n
`);
    assert.equal(exports.answer(39), 42);
});

test('constructors and native functions can be passed as callbacks', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

answer n =
    let
        count : String -> Int
        count = String.toList >> List.length
    in
    case List.map Just [n, 0] of
        Just value :: _ -> value + count "🚀x"
        _ -> 0
`);
    assert.equal(exports.answer(40), 42);
});

test('upstream Maybe and Result helpers keep absence and the first error', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    let
        chosen = Maybe.andThen (\\value -> if value >= 0 then Just value else Nothing) (Just n)
        checked = Result.fromMaybe "missing" chosen
        joined = Result.map4 (\\a b c d -> a + b + c + d) checked (Ok 1) (Ok 2) (Ok 3)
    in
    case joined of
        Ok number -> Maybe.map3 (\\a b c -> a + b + c) (Just 1) (Just 2) (Result.toMaybe (Ok number)) |> Maybe.withDefault 0
        Err reason -> if reason == "missing" then 41 else 0
`);
    assert.deepEqual([-1, 33].map(exports.answer), [41, 42]);
});

test('Basics.never eliminates impossible errors without exposing its constructor', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
import Basics as B exposing (Never, never)
resolve : Result B.Never Int -> Int
resolve result =
    case result of
        Err impossible -> never impossible
        Ok n -> n
answer n = resolve (Result.mapError B.never (Ok n))
`);
    assert.equal(exports.answer(42), 42);
    for (const body of ['never 42', 'JustOneMore 1', 'Basics.JustOneMore 1']) {
        const { error } = await compile('module Demo exposing (answer)\nanswer = ' + body);
        assert.equal(error?.stage, 'Compile', body);
    }
    const opened = await compile('module Demo exposing (answer)\nimport Basics exposing (Never(..))\nanswer = 42');
    assert.equal(opened.error?.stage, 'Compile');
});

test('Result equality closes absent payloads but still checks both inhabited branches', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(`module Demo exposing (ok, err, mixed)
ok n = Result.andThen Ok (Ok n) == Ok 42
err text = Result.mapError String.length (Err text) == Err 3
mixed n =
    let
        result = if n > 0 then Ok n else Err "zero"
    in
    result == Err ("ze" ++ "ro")
`);
    assert.equal(invoke(exports, metadata[1], ['abc']), true);
    assert.equal(invoke(exports, metadata[1], ['xy']), false);
    assert.deepEqual([exports.ok(42), exports.ok(41), exports.mixed(0), exports.mixed(1)], [1, 0, 1, 0]);
    const invalid = await compile('module Demo exposing (answer)\nanswer = Ok 42 == Ok "42"');
    assert.equal(invalid.error?.stage, 'Compile');
});

test('upstream Maybe.map5 and Result.map5 propagate absence and the first error', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
add a b c d e = a + b + c + d + e
answer n =
    let
        optional = if n < 0 then Nothing else Just n
        first = Result.fromMaybe "first" optional
        second = if n <= 0 then Err "second" else Ok 2
        total = Maybe.map5 add optional (Just 2) (Just 3) (Just 4) (Just 5)
    in
    case Result.map5 add first second (Ok 3) (Ok 4) (Ok 5) of
        Err why -> if why == "first" then Maybe.withDefault -1 total else 0
        Ok value -> if total == Just value then value else -2
`);
    assert.deepEqual([-1, 0, 28].map(exports.answer), [-1, 0, 42]);
});

test('wildcards only collide when an ambiguous value is used unqualified', async () => {
    const source = 'module Demo exposing (answer)\nimport List exposing (..)\nimport Maybe exposing (..)\n';
    const { exports } = await instantiate(source + 'answer = List.length (List.map2 (+) [1] [2])');
    assert.equal(exports.answer(), 1);
    const { error } = await compile(source + 'answer = List.length (map2 (+) [1] [2])');
    assert.match(error?.message, /Ambiguous imported value: map2/);
});

test('upstream List tuple helpers and map2 share the native list representation', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer =
    let
        values = List.map2 (\\left right -> left + right) [ 10, 20, 30 ] [ 1, 2 ]
        ( odds, evens ) = List.partition (\\value -> modBy 2 value == 1) values
        ( names, numbers ) = List.unzip (List.indexedMap (\\index value -> (String.fromInt index, value)) (List.take 2 (odds ++ evens)))
    in
    if List.all (\\name -> String.length name == 1) names then
        List.foldl (\\value acc -> value + acc) 9 numbers
    else
        0
`);
    assert.equal(exports.answer(), 42);
});

test('upstream List filtering, generation, and concatenation compose in Wasm', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer =
    List.range 1 4
        |> List.filter (\\n -> n > 1)
        |> List.filterMap (\\n -> if n < 4 then Just n else Nothing)
        |> List.concatMap (List.repeat 2)
        |> List.foldl (\\n acc -> acc * 10 + n) 0
`);
    assert.equal(exports.answer(), 2233);
});

test('workbench totals parse signed words, skip malformed tokens and handle empty input', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(read('workbench/totals.txt'));
    const run = text => metadata.map(fn => invoke(exports, fn, [text]));
    assert.deepEqual(run('40 +5 ignored -3'), [42, 40]);
    assert.deepEqual(run('-5 -2'), [-7, -2]);
    assert.deepEqual(run(''), [0, 0]);
});

test('List reductions share their numeric and ordering witnesses with upstream folds', async () => {
    const { exports } = await instantiate(`module Demo exposing (total, product, empty, extrema)
import List as L exposing (sum, maximum)
total : Float -> Float
total x = sum [ x, 1.25, 2.5 ]
product : Float -> Float
product x = L.product [ x, 1.5, 2.0 ]
empty : Float
empty = L.product []
extrema =
    if maximum [ 2.5, -0.5 ] == Just 2.5 && L.minimum [ "b", "a" ] == Just "a" then
        sum [] + L.product []
    else
        0
`);
    assert.equal(exports.total(0.25), 4);
    assert.equal(exports.product(-1.5), -4.5);
    assert.equal(exports.empty(), 1);
    assert.equal(exports.extrema(), 1);
    for (const body of ['List.sum [ True ]', 'List.product [ "x" ]', 'List.sortWith (\\a b -> a - b) [ 1 ]']) {
        assert.equal((await compile('module Demo exposing (answer)\nanswer = ' + body)).error?.stage, 'Compile');
    }
});

test('List.mapN stops at the shortest list and sortWith preserves ties with captured callbacks', async () => {
    const { exports } = await instantiate(String.raw`module Demo exposing (zip, stable)
zip n =
    List.map5 (\a b c d e -> if b then n + a + String.length c + d + e else 0)
        [ 1, 2, 3 ] [ True, False ] [ "elm", "wasm" ] [ 4, 5 ] [ 6 ]
        |> List.sum
stable n =
    List.sortWith (\a b -> compare (modBy n a) (modBy n b)) [ 5, 2, 3, 4, 1 ] == [ 2, 4, 5, 3, 1 ]
`);
    assert.equal(exports.zip(28), 42);
    assert.equal(exports.stable(2), 1);
});

test('upstream List.sort and List.sortBy use stable comparable ordering in Wasm', async () => {
    const artifact = await compile(String.raw`module Demo exposing (sorted, intKeys, textKeys, tupleKeys, empty, singleton)

sorted = List.foldl (\n acc -> acc * 10 + n) 0 (List.sort [5, 1, 4, 1, 3])

intKeys =
    List.sortBy Tuple.second [(1, 2), (2, -1), (3, 2), (4, -1), (5, 0), (6, 2)]
        |> List.foldl (\item acc -> acc * 10 + Tuple.first item) 0

textKeys =
    List.sortBy .key
        [ { key = "z", value = 1 }, { key = "🚀", value = 2 }, { key = "a", value = 3 }
        , { key = "z", value = 4 }, { key = "\u{E000}", value = 5 }, { key = "a", value = 6 }
        ]
        |> List.foldl (\item acc -> acc * 10 + item.value) 0

orderedBy : (a -> comparable) -> List a -> List a
orderedBy key values = List.sortBy key values

tupleKeys =
    orderedBy Tuple.second [(1, (0, "z")), (2, (0, "a")), (3, (-1, "z")), (4, (0, "a"))]
        |> List.foldl (\item acc -> acc * 10 + Tuple.first item) 0

emptyInts : List Int
emptyInts = []

empty = List.length (List.sort emptyInts)
singleton = List.foldl (+) 0 (List.sort [42])
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance, module } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    assert.deepEqual(artifact.exports.map(item => instance.exports[item.name]()), [11345, 245136, 361425, 3241, 0, 42]);
});

test('List.sort orders thousands of mixed line offsets in the bootstrap ABI', async () => {
    const artifact = await compileBootstrap(String.raw`module Demo exposing (run)

run : String -> List Int
run source =
    let
        bareCarriageReturns =
            String.indexes "\u{000D}" source
                |> List.filter (\offset -> String.slice (offset + 1) (offset + 2) source /= "\n")
    in
    (String.indexes "\n" source ++ bareCarriageReturns)
        |> List.sort
        |> List.map ((+) 1)
        |> (::) 0
        |> List.concatMap (\offset -> [modBy 256 offset, offset // 256])
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance, module } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    const source = '🦊\nabc\r42\r\n'.repeat(2049) + 'x\r';
    const expected = [0];
    for (const match of source.matchAll(/\r\n|\r|\n/g)) {
        expected.push(match.index + match[0].length);
    }
    writeBootstrapInput(instance.exports, source);
    assert.equal(instance.exports.run(), 0);
    assert.deepEqual(readBootstrapResult(instance.exports), expected.flatMap(offset => [offset & 255, offset >>> 8]));
});

test('List sorting respects trusted custom definitions and does not require Basics', async () => {
    const source = `module Demo exposing (answer)
import List exposing (sort)

answer =
    case sort [3, 1, 2] of
        first :: _ -> first
        [] -> 42
`;
    const prelude = 'module Prelude exposing (..)\nimport List exposing (List, (::))';
    const stock = await compile(source, listCore, prelude, []);
    assert.equal(stock.error, null, JSON.stringify(stock.error));
    const custom = await compile(source, customList + '\nsort : List a -> List a\nsort xs = []', prelude, []);
    assert.equal(custom.error, null, JSON.stringify(custom.error));
    for (const [artifact, answer] of [[stock, 1], [custom, 42]]) {
        const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
        assert.equal(instance.exports.answer(), answer);
    }

    const kernel = 'Elm.Kernel.List.sortBy';
    const app = await compile(`module Demo exposing (answer)\nanswer = ${kernel} 0`);
    assert.match(app.error?.message, /Unknown or unexposed name: Elm\.Kernel\.List\.sortBy/);
    const customKernel = await compile(source, customList + `\nsort xs = ${kernel} xs`, prelude, []);
    assert.equal(customKernel.error?.stage, 'Core');
    assert.match(customKernel.error?.message, /Unknown or unexposed name: Elm\.Kernel\.List\.sortBy/);
});

test('the upstream List append and head preserve element type and order', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

repeat : List a -> List a
repeat items = items ++ items

answer n =
    let
        values = [] ++ repeat [n, 2] ++ [3]
    in
    case List.head values of
        Just value -> value + List.foldl (\\digit acc -> acc * 10 + digit) 0 values
        Nothing -> 0
`);
    assert.equal(exports.answer(4), 42427);
    const { error } = await compile('module Demo exposing (answer)\nanswer = List.length ([1] ++ ["x"])');
    assert.equal(error?.stage, 'Compile');
});

test('String.indexes returns ascending UTF-16 offsets for non-overlapping matches', async () => {
    const { exports } = await instantiate(`module Demo exposing (matches, empty, missing)

matches =
    String.indexes "aa" "🚀aa🚀aaaa"
        |> List.foldl (\\index count -> count * 10 + index) 0

empty = List.length (String.indexes "" "abc")
missing = List.length (String.indexes "abcd" "abc")
`);
    assert.deepEqual([exports.matches(), exports.empty(), exports.missing()], [268, 0, 0]);
});

test('unchanged String.replace, split and join use literal UTF-16 semantics in Wasm', async () => {
    const artifact = await compile(String.raw`module Demo exposing (matches, boundaries, units, literal, joins)

matches =
    if String.replace "aa" "X" "aaaaa" == "XXa"
        && String.replace "🚀" "X" "🚀a🚀" == "XaX"
    then 1 else 0

boundaries =
    if String.join "|" (String.split "," ",a,,") == "|a||"
        && List.length (String.split "missing" "") == 1
        && String.join "|" (String.split "missing" "text") == "text"
    then 1 else 0

units =
    let
        high = String.slice 0 1 "🚀"
        low = String.slice 1 2 "🚀"
    in
    case String.split "" "🚀" of
        first :: second :: [] ->
            if first == high && second == low
                && String.replace "" "-" "🚀" == (high ++ "-" ++ low)
                && String.replace low "?" "🚀" == (high ++ "?")
                && List.length (String.split "" "") == 0
            then 1 else 0
        _ -> 0

literal =
    if String.replace "." "$&" "a.b.." == "a$&b$&$&"
        && ("a\\n" |> String.replace "\\n" "\n") == "a\n"
    then 1 else 0

joins =
    if String.join "🚀" [] == ""
        && String.join "🚀" ["one"] == "one"
        && String.join "🚀" ["", "one", ""] == "🚀one🚀"
        && String.join "" ["a", "", "b"] == "ab"
    then 1 else 0
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance, module } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    assert.deepEqual(artifact.exports.map(item => instance.exports[item.name]()), [1, 1, 1, 1, 1]);
});

test('String list-backed helpers load List only when needed and keep the kernels private', async () => {
    const noList = preludeCore.replace('import List exposing', '-- import List exposing');
    const unrelated = await compile('module Demo exposing (answer)\nanswer = String.length "text"', '', noList);
    assert.equal(unrelated.error, null, JSON.stringify(unrelated.error));
    const missing = await compile('module Demo exposing (answer)\nanswer = String.length (String.replace "a" "b" "aa")', listCore, noList);
    assert.match(missing.error?.message, /require a List import in Prelude\.elm/);

    for (const replace of ['replace', 'Text.replace']) {
        const { exports } = await instantiate(`module Demo exposing (answer)
import String as Text exposing (..)
answer = if ${replace} "a" "b" "a" == "b" then 42 else 0
`);
        assert.equal(exports.answer(), 42);
    }

    for (const kernel of ['Elm.Kernel.String.split', 'Elm.Kernel.String.join', 'Elm.Kernel.List.fromArray', 'Elm.Kernel.List.toArray']) {
        const { error } = await compile(`module String exposing (answer)\nanswer = String.length (String.replace "a" "b" "a") + ${kernel} 0`);
        assert.equal(error?.stage, 'Compile');
        assert.equal(error.message, `answer: Unknown or unexposed name: ${kernel}`);
    }
});

test('String.trimLeft, String.words, and String.lines match the upstream JS kernels', async () => {
    const artifact = await compileBootstrap(`module Demo exposing (run)

pack value = [modBy 256 value, modBy 256 (value // 256), value // 65536]

encode text = pack (String.length text) ++ List.concatMap (Char.toCode >> pack) (String.toList text)

run : String -> List Int
run source =
    let
        lines = String.lines source
        words = String.words source
    in
    pack (List.length lines) ++ pack (List.length words)
        ++ List.concatMap encode (String.trimLeft source :: (lines ++ words))
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance, module } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    const wasm = instance.exports;
    const spaces = '\t\n\v\f\r \u00a0\u1680\u2000\u2001\u2002\u2003\u2004\u2005\u2006\u2007\u2008\u2009\u200a\u2028\u2029\u202f\u205f\u3000\ufeff';
    const notSpaces = '\0\u0085\u180e\u200b\u2060';
    const pack = value => [value & 255, (value >>> 8) & 255, value >>> 16];
    const encode = text => [...pack(text.length), ...Array.from(text).flatMap(char => pack(char.codePointAt(0)))];
    for (const source of [
        '', spaces, '\r', '\n', '\r\n', '\r\r\n\n', '\n\r', '🚀\r\né\rx\ny\r\n',
        spaces + '🚀a' + spaces + 'β' + spaces, notSpaces + ' x ',
        '\ud83d\t\ude80\r\n', '🚀\r\n\rword\n'.repeat(32),
    ]) {
        const lines = source.split(/\r\n|\r|\n/g);
        const words = source.trim().split(/\s+/g);
        const trimmed = source.replace(/^\s+/, '');
        writeBootstrapInput(wasm, source);
        assert.equal(wasm.run(), 0);
        assert.deepEqual(readBootstrapResult(wasm), [
            ...pack(lines.length), ...pack(words.length), ...[trimmed, ...lines, ...words].flatMap(encode),
        ], JSON.stringify(source.slice(0, 40)));
    }
});

test('String.contains is case-sensitive and searches literal UTF-16 units', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

answer =
    let
        high = String.slice 0 1 "🚀"
        low = String.slice 1 2 "🚀"
    in
    if String.contains "" ""
        && String.contains "" "rocket"
        && String.contains "aab" "aaab"
        && String.contains "🚀" "a🚀b"
        && String.contains high "a🚀b"
        && String.contains (low ++ "b") "a🚀b"
        && String.contains "." "a.b"
        && not (String.contains "." "abc")
        && not (String.contains "🚀" low)
        && not (String.contains "Rocket" "rocket")
        && not (String.contains "é" "")
    then 42 else 0
`);
    assert.equal(exports.answer(), 42);
});

test('String whitespace and search projection checks upstream bindings and loads List lazily', async () => {
    const noList = preludeCore.replace('import List exposing', '-- import List exposing');
    const noListSource = `module Demo exposing (answer)
answer = if String.contains "x" (String.trimLeft "  x") then 42 else 0`;
    for (const prelude of [preludeCore, noList]) {
        const artifact = await compile(noListSource, '', prelude);
        assert.equal(artifact.error, null, JSON.stringify(artifact.error));
        const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
        assert.equal(instance.exports.answer(), 42);
    }

    const listSource = (exposing, call) => `module Demo exposing (answer)
import String as Text exposing (${exposing})
ignore : a -> Int
ignore value = 42
answer = ignore (${call} "text")`;
    for (const source of [listSource('lines', 'Text.lines'), listSource('..', 'words')]) {
        const present = await compile(source);
        assert.equal(present.error, null, JSON.stringify(present.error));
        const { instance } = await WebAssembly.instantiate(Uint8Array.from(present.bytes));
        assert.equal(instance.exports.answer(), 42);
        const missing = await compile(source, listCore, noList);
        assert.match(missing.error?.message, /require a List import in Prelude\.elm/);
    }

    for (const name of ['trimLeft', 'contains', 'lines', 'words']) {
        const kernel = `Elm.Kernel.String.${name}`;
        const app = await compile(`module String exposing (answer)\nanswer = ${kernel} "text"`);
        assert.equal(app.error?.stage, 'Compile');
        assert.equal(app.error.message, `answer: Unknown or unexposed name: ${kernel}`);
        const changed = coreData.map(item => item.name === 'String'
            ? { ...item, source: item.source.replace(kernel, `${kernel}Changed`) }
            : item);
        const invalid = await compile(listSource('..', 'lines'), listCore, preludeCore, changed);
        assert.equal(invalid.error?.stage, 'Core');
        assert.equal(invalid.error.message, `String.elm: Expected the upstream String kernel binding for ${name}`);
    }
});

test('String.fromList writes exact UTF-16 for BMP, supplementary, expanded, and surrogate Chars', async () => {
    const artifact = await compile(String.raw`module Demo exposing (empty, encoded, roundTrip, large)
import String as Text exposing (fromList)

empty = String.length (fromList [])

encoded =
    let
        dotted = Char.toLower '\u{0130}'
        high = Char.fromCode 0xD800
        low = Char.fromCode 0xDC00
        expected = "\u{0000}🚀i\u{0307}" ++ String.fromChar high ++ "!" ++ String.fromChar low
    in
    if Text.fromList ['\u{0000}', '🚀', dotted, high, '!', low] == expected
        && fromList [high, low] == "\u{10000}"
    then
        42
    else
        0

roundTrip =
    if fromList (String.toList "aé\u{10FFFF}") == "aé\u{10FFFF}" then 42 else 0

large count = String.length (fromList (List.repeat count '🚀'))
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const wasm = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(wasm), []);
    const { exports } = new WebAssembly.Instance(wasm);
    assert.deepEqual([exports.empty(), exports.encoded(), exports.roundTrip()], [0, 42, 42]);
    assert.deepEqual([-2147483648, 0, 1, 6000, 1].map(exports.large), [0, 0, 2, 12000, 2]);
});

test('String scans preserve UTF-16 boundaries, change widths and short-circuit predicates', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(String.raw`module Demo exposing (reverse, rebuild, mapped, digits, some, every, trimmed, right, suffix)
reverse text = String.reverse text
rebuild text = String.foldr String.cons "" text
mapped replacement text =
    String.map (\c -> if c == 'a' then Char.fromCode replacement else if c == '🚀' then 'z' else c) text
digits text = String.filter Char.isDigit text
some text = String.any Char.isDigit text
every text = String.all Char.isDigit text
trimmed text = String.trim text
right text = String.trimRight text
suffix part text = String.endsWith part text
`);
    const call = (name, ...args) => invoke(exports, metadata.find(fn => fn.name === name), args);
    for (const text of ['', 'a🚀b23', '123', '🚀🧪', '\ud800a\udc00', '\udc00🚀\ud800', '\ufeff \t\n', '\u2000  a🚀 \r\n', 'a'.repeat(5000)]) {
        assert.equal(call('reverse', text), [...text].reverse().join(''));
        if (text.length < 100) assert.equal(call('rebuild', text), text);
        assert.equal(call('mapped', 0x1f9ea, text), text.replaceAll('a', '🧪').replaceAll('🚀', 'z'));
        assert.equal(call('digits', text), text.replace(/[^0-9]/g, ''));
        assert.equal(call('some', text), /[0-9]/.test(text));
        assert.equal(call('every', text), !/[^0-9]/.test(text));
        assert.equal(call('trimmed', text), text.trim());
        assert.equal(call('right', text), text.trimEnd());
        for (const part of ['', text, '🚀', '3', text + 'x', '\ude80']) {
            assert.equal(call('suffix', part, text), text.endsWith(part));
        }
    }
    const short = await instantiate(`module Demo exposing (answer)
check c = if c == 'x' then modBy 0 1 == 0 else c == '1'
answer = String.any check "1x1" && not (String.all check "0x0")`);
    assert.equal(short.exports.answer(), 1);
});

test('Float text kernels link only when referenced and validate the pinned bindings', async () => {
    const changed = coreData.map(m => m.name !== 'String' ? m : { ...m, source: m.source
        .replace('fromFloat =\n  Elm.Kernel.String.fromNumber', 'fromFloat =\n  Elm.Kernel.String.changed')
        .replace('Elm.Kernel.String.toFloat', 'Elm.Kernel.String.changed') });
    const build = expr => compile('module Demo exposing (run)\nrun = ' + expr, listCore, preludeCore, changed);
    assert.equal((await build('String.fromInt 42')).error, null);
    for (const [name, expr] of [['fromFloat', 'String.fromFloat 42'], ['toFloat', 'String.toFloat "42"']]) {
        assert.equal((await build(expr)).error?.message, `String.elm: Expected the upstream String kernel binding for ${name}`);
    }
});

test('String.fromFloat emits shortest round-trip text with stock notation thresholds', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(`module Demo exposing (format, parse)
import String exposing (fromFloat)
format x = fromFloat x
parse text = Maybe.withDefault (0 / 0) (String.toFloat text)
`);
    const call = (name, value) => invoke(exports, metadata.find(fn => fn.name === name), [value]);
    const bits = new DataView(new ArrayBuffer(8));
    let state = 123456789;
    const random = () => state = (Math.imul(state, 1664525) + 1013904223) >>> 0;
    const samples = [0, -0, -Infinity, Infinity, NaN, 1, -1.25, 1e-6, 1e-7, 1e20, 1e21, 0.1 + 0.2,
        Number.MIN_VALUE, Number.MAX_VALUE, 2 ** -1022, 2 ** 53, 1000000000000000128, 1.2345678901234567];
    for (let i = 0; i < 256; i++) {
        bits.setUint32(0, random());
        bits.setUint32(4, random());
        samples.push(bits.getFloat64(0));
    }
    for (const n of samples) {
        const text = call('format', n);
        assert.equal(text, String(n), String(n));
        assert.equal(call('parse', text), n === 0 ? 0 : n, text);
    }
});

test('String.toFloat rounds decimal input once and rejects malformed numbers', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(`module Demo exposing (parse)
parse : String -> Float
parse text = Maybe.withDefault (0 / 0) (String.toFloat text)
`);
    const parse = text => invoke(exports, metadata[0], [text]);
    const midpoint = '1.00000000000000011102230246251565404236316680908203125';
    for (const text of ['0', '-0', '+.2', '1.', '1.e3', '001.2300E-6', '-1.25e2', '5e-324',
        '2.4703282292062327e-324', '2.4703282292062328e-324', '2.2250738585072014e-308',
        '1.7976931348623157e308', '1.8e308', '1e99999', '-1e-9999', '-Infinity', '+Infinity',
        '0Xff', '0B101', '0O77', '0X20000000000003', '0X' + 'F'.repeat(260), '9007199254740993', midpoint, midpoint + '0'.repeat(800) + '1']) {
        assert.equal(parse(text), Number(text), text);
    }
    for (const text of ['', '+', '-', '.', '-.', 'e2', '1e', '1e+', '2..3', '4e2e3', ' 1', '1 ', '0x10', '0Xb', '-0X12', '0B2', '0O8', '1_0', 'NaN', '１２', '1🚀']) {
        assert.ok(Number.isNaN(parse(text)), text);
    }
});

test('String.toInt accepts signed decimal digits and rejects malformed UTF-16 input', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(`module Demo exposing (normalize)
import String as Text exposing (toInt)
normalize text =
    case toInt text of
        Just n -> Text.fromInt n
        Nothing -> "invalid"
`);
    const parse = text => invoke(exports, metadata[0], [text]);
    for (const text of ['0', '-0', '+00042', '-123', '4294967295', '9007199254740991', '0'.repeat(5000) + '42']) {
        assert.equal(parse(text), String(BigInt(text)));
    }
    for (const text of ['', '+', '-', '--1', '+-2', ' 1', '1 ', '42\n', '1.0', '1e3', '0x10', '3_4', '１２', '٣', '1🚀', '\ud800', '1\0']) {
        assert.equal(parse(text), 'invalid', JSON.stringify(text));
    }
});

test('String.uncons constructs Maybe pairs and consumes only valid surrogate pairs', async () => {
    const artifact = await compile(String.raw`module Demo exposing (empty, head, malformed)
import String as Text exposing (uncons)

empty =
    case uncons "" of
        Nothing -> 42
        Just _ -> 0

head =
    case Text.uncons "\u{10FFFF}é🚀" of
        Just (character, rest) ->
            if rest == "é🚀" then Char.toCode character else -1
        Nothing -> -1

malformed n =
    let
        unit = Char.fromCode n
        rest = if n == 0xD800 then "!" else ""
    in
    case String.uncons (String.cons unit rest) of
        Just (character, remaining) ->
            if remaining == rest then Char.toCode character else -1
        Nothing -> -1
`, '', preludeCore.replace('import List exposing', '-- import List exposing'));
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const wasm = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(wasm), []);
    const { exports } = new WebAssembly.Instance(wasm);
    assert.equal(exports.empty(), 42);
    assert.equal(exports.head(), 0x10ffff);
    const units = [0, 0xd800, 0xdbff, 0xdc00, 0xdfff];
    assert.deepEqual(units.map(exports.malformed), units);
});

test('String.foldl calls capturing closures in UTF-16 character order with polymorphic state', async () => {
    const artifact = await compileBootstrap(String.raw`module Demo exposing (run)

run : String -> List Int
run source =
    let
        width = String.length source
        reverse = String.foldl String.cons "" source
        add : Char -> List Int -> List Int
        add character codes =
            let
                value = width + Char.toCode character
            in
            [modBy 256 value, modBy 256 (value // 256), value // 65536] ++ codes
    in
    [String.length reverse] ++ String.foldl add [] source ++ [String.foldl (\_ n -> n + 1) 0 source]
`);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const wasm = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(wasm), []);
    const { exports } = new WebAssembly.Instance(wasm);
    for (const text of ['', 'a🚀é', '\0i\u0307\u{10FFFF}', '\uD800!\uDC00\uDBFF', '\uD800🚀']) {
        writeBootstrapInput(exports, text);
        assert.equal(exports.run(), 0);
        // Unlike the stock foldl, MicroElm does not attach a non-low unit to a high surrogate.
        const characters = Array.from(text);
        const packed = characters.map(char => text.length + char.codePointAt(0)).reverse()
            .flatMap(value => [value & 255, (value >> 8) & 255, value >> 16]);
        assert.deepEqual(readBootstrapResult(exports), [text.length, ...packed, characters.length]);
    }
});

test('String.repeat links the upstream body and signed Bitwise shifts without List or Maybe', async () => {
    const prelude = preludeCore.replace('import List exposing', '-- import List exposing').replace('import Maybe exposing', '-- import Maybe exposing');
    const source = `module Demo exposing (width, content, wide)
import String as Text exposing (..)

width n = Text.length (repeat n "é🚀")
content = if Text.repeat 3 "ab" == "ababab" && String.repeat 8 "" == "" then 42 else 0
wide = String.length (Text.repeat 4294967299 "🚀") + String.length (Text.repeat 2147483649 "!")
`;
    const artifact = await compile(source, '', prelude, coreData.filter(module => module.name !== 'Maybe'));
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const wasm = new WebAssembly.Module(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(wasm), []);
    const { exports } = new WebAssembly.Instance(wasm);
    assert.deepEqual([-2147483648, -1, 0, 1, 5, 16, 3000].map(exports.width), [0, 0, 0, 3, 15, 48, 9000]);
    assert.equal(exports.content(), 42);
    assert.equal(exports.wide(), 7);

    const changed = coreData.map(module => module.name === 'String'
        ? { ...module, source: module.source.replace('repeatHelp n chunk ""', 'repeatHelp n chunk "?"') }
        : module);
    const patched = await compile(source, '', prelude, changed);
    assert.equal(patched.error, null, JSON.stringify(patched.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(patched.bytes));
    assert.equal(instance.exports.width(0), 1);

    for (const name of ['String.repeatHelp', 'Text.repeatHelp']) {
        const invalid = await compile(`${source}\nprivate = ${name} 2 "a" ""`);
        assert.equal(invalid.error?.message, `private: Unknown or unexposed name: ${name}`);
    }
});

test('String.fromList, uncons, foldl and repeat validate their projection and load dependencies only on use', async () => {
    const prelude = preludeCore.replace('import List exposing', '-- import List exposing').replace('import Maybe exposing', '-- import Maybe exposing');
    const data = coreData.filter(module => !['Maybe', 'Bitwise'].includes(module.name));
    const demo = body => `module Demo exposing (answer)\nanswer = ${body}`;
    const unrelated = await compile(demo('String.foldl (\\_ n -> n + 1) 41 "é"'), '', prelude, data);
    assert.equal(unrelated.error, null, JSON.stringify(unrelated.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(unrelated.bytes));
    assert.equal(instance.exports.answer(), 42);

    const fromList = demo('String.length (String.fromList [])');
    const withList = await compile(fromList, listCore, prelude.replace('-- import List exposing', 'import List exposing'), data);
    assert.equal(withList.error, null, JSON.stringify(withList.error));
    const noList = await compile(fromList, '', prelude, data);
    assert.match(noList.error?.message, /require a List import in Prelude\.elm/);
    const noMaybe = await compile(demo('Maybe.withDefault 0 (Maybe.map (\\_ -> 42) (String.uncons "x"))'), '', prelude, data);
    assert.match(noMaybe.error?.message, /String\.uncons requires a Maybe import in Prelude\.elm/);
    const noBitwise = await compile(demo('String.length (String.repeat 2 "x")'), '', prelude, data);
    assert.match(noBitwise.error?.message, /Bitwise\.elm: Module source was not provided/);

    for (const [name, body] of [
        ['fromList', 'String.length (String.fromList [])'],
        ['toInt', 'Maybe.withDefault 0 (String.toInt "42")'],
        ['uncons', 'Maybe.withDefault 0 (Maybe.map (\\_ -> 42) (String.uncons "x"))'],
        ['foldl', 'String.foldl (\\_ n -> n + 1) 41 "x"'],
    ]) {
        const kernel = `Elm.Kernel.String.${name}`;
        const changed = coreData.map(module => module.name === 'String'
            ? { ...module, source: module.source.replace(kernel, `${kernel}Changed`) }
            : module);
        const invalid = await compile(demo(body), listCore, preludeCore, changed);
        assert.equal(invalid.error?.stage, 'Core');
        assert.equal(invalid.error.message, `String.elm: Expected the upstream String kernel binding for ${name}`);
        const app = await compile(`module String exposing (answer)\nanswer = ${kernel} 0`);
        assert.equal(app.error?.message, `answer: Unknown or unexposed name: ${kernel}`);
    }
});

test('inferred extensible updates and patterns preserve both layouts in the workbench', async () => {
    const { exports } = await instantiate(read('workbench/rows.txt'));
    assert.equal(exports.score(15), 42);
    assert.equal(exports.score(-6), 0);
});

test('inferred row projections share repeated fields and accept independent types', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
get m = m.value
choose m = if m.ok then m.value else m.value
answer = if get { value = True } then choose { ok = True, value = 42, z = 1 } else 0
`);
    assert.equal(exports.answer(), 42);
    const bad = await compile('module Demo exposing (answer)\nget m = m.value\nanswer = get { other = 1 }');
    assert.equal(bad.error?.stage, 'Compile');
});

test('extensible record reads work across different field offsets and preserve extra fields', async () => {
    const source = `module Demo exposing (answer)

get : { r | count : Int } -> Int
get record = record.count

keep : { r | count : Int } -> { r | count : Int }
keep record = record

answer n =
    get { z = 99, count = n } + get { count = 2, a = False } + (keep { count = 1, extra = 3 }).extra
`;
    const { exports } = await instantiate(source);
    assert.equal(exports.answer(37), 42);
    for (const record of ['{ extra = 3 }', '{ count = "invalid", extra = 3 }']) {
        const { error } = await compile(source.slice(0, source.indexOf('answer n =')) + `answer = get ${record}`);
        assert.equal(error?.stage, 'Compile');
    }
});

test('extensible updates copy packed and wide layouts, including unknown fields', async () => {
    for (const wide of [false, true]) {
        const source = `module Demo exposing (answer)
${wide ? 'wide : { r | a : Int, b : Int, c : Int, d : Int, e : Int } -> Int\nwide r = r.a' : ''}
swap : { r | left : Int, right : Int } -> { r | left : Int, right : Int }
swap m = { m | left = m.right, right = m.left }
score : { r | left : Int, right : Int } -> Int
score { right, left } = left * 10 + right
answer n =
    let
        original = { a = "hello", left = n, right = 3, z = 5 }
        updated = swap original
    in
    if updated.a == "hello" then
        score original + score updated + updated.z + score (swap { left = 2, right = 1 })
    else
        0
`;
        const { exports } = await instantiate(source);
        assert.equal(exports.answer(4), 43 + 34 + 5 + 12);
    }
});

test('extensible patterns and updates reject missing fields and incompatible replacements', async () => {
    for (const body of ['{ m | missing = 1 }', '{ m | x = False }', 'let { missing } = m in m']) {
        const { error } = await compile(`module Demo exposing (answer)
change : { r | x : Int } -> { r | x : Int }
change m = ${body}
answer = (change { x = 1, missing = 2 }).x`);
        assert.match(error?.message, /Record has no field: missing|Expected Int, got Bool/);
    }
});

test('extensible record reads also work with more keys than fit in a packed tag', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

wide : { r | a : Int, b : Int, c : Int, d : Int, e : Int, f : Int, g : Int } -> Int
wide record = record.a + record.b + record.c + record.d + record.e + record.f + record.g

answer = wide { a = 1, b = 2, c = 3, d = 4, e = 5, f = 6, g = 21, extra = "ignored" }
`);
    assert.equal(exports.answer(), 42);
});

test('the unchanged PEG facade generates and runs executable rules in Wasm', async () => {
    const modules = [
        ...['Peg', 'Peg.PegInPeg', 'Peg.Parse', 'Peg.Rule'].map(name => ({ name, source: fs.readFileSync(path.join(__dirname, '../../deps/elm-peg/src', name.replace('.', '/') + '.elm'), 'utf8') })),
        ...['Array', 'Dict'].map(name => ({ name, source: readCore(`${name}.elm`) })),
    ];
    const artifact = await compile(String.raw`module Demo exposing (run)
import Peg

capture : String -> String -> Int -> Int -> Result String Int
capture label value offset state =
    if label == "take" && value == "abc" && offset == 3 then Ok (state + 2) else Err "wrong capture"

run mode =
    let
        source = if mode == 2 then "start <- (" else "start <- < [a-c]+ > {take} '\\n' !."
        input = if mode == 1 then "abc?" else "abc\n"
    in
    case Peg.fromString source of
        Ok grammar ->
            case Peg.parseLocated grammar 40 capture (\_ _ _ state -> (True, state)) input of
                Ok value -> value
                Err error -> 0 - (error.position + 1)

        Err _ -> -99
`, listCore, preludeCore, coreData, modules);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual([0, 1, 2].map(instance.exports.run), [42, -4, -99]);
});

test('the upstream Set projection runs ordered set operations in Wasm', async () => {
    const libraries = [{ name: 'Dict', source: readCore('Dict.elm') }];
    const artifact = await compile(`module Demo exposing (answer)
import Set

answer =
    let
        values = Set.union (Set.fromList [ "z", "a", "z" ]) (Set.singleton "b")
        kept = Set.diff values (Set.singleton "z")
    in
    case Set.toList kept of
        ["a", "b"] -> if Set.member "a" kept then 42 else 0
        _ -> 0
`, listCore, preludeCore, coreData, libraries);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.equal(instance.exports.answer(), 42);
});

test('unchanged upstream Array runs tree operations on the native kernel', async () => {
    const artifact = await compile(`module Demo exposing (answer, maximum)
import Array

answer index =
    let
        initial = Array.initialize 70 (\\n -> n)
        changed = Array.set 32 99 initial
        mapped = Array.indexedMap (\\i n -> i + n) changed
        cut = Array.slice 30 36 mapped
        joined = Array.append cut (Array.fromList [8, 9])
    in
    case Array.get index joined of
        Just n -> n
        Nothing -> -1

maximum n = if max "z" "a" == "z" then max n 42 else -1
`, listCore, preludeCore, coreData, [{ name: 'Array', source: readCore('Array.elm') }]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance, module } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    assert.deepEqual(Array.from({ length: 10 }, (_, i) => instance.exports.answer(i - 1)), [-1, 60, 62, 131, 66, 68, 70, 8, 9, -1]);
    assert.deepEqual([41, 43].map(instance.exports.maximum), [42, 43]);
});

test('Elm.JsArray maps, slices, and appends without changing its inputs', async () => {
    const { exports } = await instantiate(`module Demo exposing (mapped, chunk)
import Elm.JsArray as Array

values : Array.JsArray Int
values = Array.initialize 4 1 (\\n -> n)

mapped =
    let
        indexed = Array.indexedMap (\\index value -> index * 10 + value) 3 values
        names = Array.map (\\value -> String.fromInt value) indexed
    in
    if Array.unsafeGet 1 names == "42" && Array.unsafeGet 1 values == 2 then 42 else 0

chunk limit =
    let
        left = Array.slice -3 -1 values
        right = Array.slice 3 99 values
        combined = Array.appendN limit left right
    in
    Array.foldl (\\value acc -> acc * 10 + value) 0 combined
`);
    assert.equal(exports.mapped(), 42);
    assert.deepEqual([0, 2, 3, 10].map(exports.chunk), [23, 23, 234, 234]);
});

test('a folded callback can return a function and specialize an initially empty accumulator', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer =
    List.foldl (\\value -> List.append [value]) [] [1, 2, 3]
        |> List.foldl (\\digit acc -> acc * 10 + digit) 0
`);
    assert.equal(exports.answer(), 321);
});

test('call result context reaches an inner fold with an empty accumulator', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

wrap : List a -> Maybe (List a)
wrap items = Just items

keep : (a -> Bool) -> List a -> Maybe (List a)
keep predicate items =
    wrap (List.foldr (\\value acc -> if predicate value then value :: acc else acc) [] items)

answer n =
    case keep (\\value -> value > n) [1, 2, 3] of
        Just kept -> List.length kept
        Nothing -> -1
`);
    assert.deepEqual([0, 1, 2, 3].map(exports.answer), [3, 2, 1, 0]);
});

test('Elm.JsArray folds in both directions and leaves an empty accumulator untouched', async () => {
    const { exports } = await instantiate(`module Demo exposing (left, right, empty)
import Elm.JsArray as Array

step digit acc = acc * 10 + digit
values : Array.JsArray Int
values = Array.initialize 3 1 (\\n -> n)
left = Array.foldl step 4 values
right = Array.foldr step 4 values
empty = Array.foldr step 42 Array.empty
`);
    assert.deepEqual([exports.left(), exports.right(), exports.empty()], [4123, 4321, 42]);
});

test('Elm.JsArray updates and appends without mutating earlier values', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
import Elm.JsArray as Array

answer n =
    let
        original = Array.push 2 (Array.singleton 1)
        changed = Array.unsafeSet 1 n original
        extended = Array.push 3 changed
    in
    Array.unsafeGet 1 original + Array.unsafeGet 1 changed + Array.unsafeGet 2 extended
`);
    assert.equal(exports.answer(37), 42);
});

test('Elm.JsArray initializes from a captured callback or a list prefix', async () => {
    const { exports } = await instantiate(`module Demo exposing (generate, prefix, empty)
import Elm.JsArray as Array

generate size captured =
    let
        values = Array.initialize size 5 (\\i -> i + captured)
    in
    Array.unsafeGet (size - 1) values

prefix take =
    let
        ( values, rest ) = Array.initializeFromList take [ 1, 2, 39 ]
        head =
            case rest of
                value :: _ -> value
                [] -> 0
    in
    Array.length values + head

empty = Array.length (Array.initialize 0 0 (\\_ -> modBy 0 0))
`);
    assert.equal(exports.generate(1, 37), 42);
    assert.equal(exports.generate(9000, 3), 9007);
    assert.throws(() => exports.generate(-1, 0), WebAssembly.RuntimeError);
    assert.deepEqual([0, 1, 2, 3, 5].map(exports.prefix), [1, 3, 41, 3, 3]);
    assert.equal(exports.empty(), 0);
});

test('remainderBy uses the dividend sign and rejects division by zero', async () => {
    const { exports } = await instantiate(`module Demo exposing (remainder)
import Basics as B exposing (remainderBy)
remainder divisor dividend = B.remainderBy divisor dividend
`);
    assert.deepEqual([[3, 5], [-3, 5], [3, -5], [-3, -5], [-1, -2147483648]].map(args => exports.remainder(...args)), [2, 2, -2, -2, 0]);
    assert.throws(() => exports.remainder(0, 5), WebAssembly.RuntimeError);
});

test('workbench polar coordinates combine Float text and angles', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(read('workbench/polar.txt'));
    const call = (name, ...args) => invoke(exports, metadata.find(fn => fn.name === name), args);
    assert.equal(call('distance', '3', '4e0'), '5');
    assert.equal(call('distance', 'bad', '4'), 'Invalid coordinates');
    assert.equal(call('heading', 0, 1), 90);
    assert.equal(call('vertical', 5, 90), 5);
});

test('portable trigonometry reduces large angles and preserves quadrants and signed zero', async () => {
    const { exports } = await instantiate(`module Demo exposing (s, c, t, arcs, arcc, arct, angle, radius, vertical)
import Basics as B exposing (atan2)
s x = B.sin x
c x = cos x
t x = tan x
arcs x = asin x
arcc x = acos x
arct x = atan x
angle y x = atan2 y x
radius x y = Tuple.first (toPolar (x, y))
vertical r a = Tuple.second (fromPolar (r, a))
`);
    const close = (actual, expected, label) => {
        if (expected === 0 || !Number.isFinite(expected)) assert.equal(actual, expected, label);
        else assert.ok(Math.abs(actual - expected) <= Math.abs(expected) * 1e-14, label + ': ' + actual + ' vs ' + expected);
    };
    const values = [0, -0, Number.MIN_VALUE, -1e-200, -0.75, 0.1, 0.9999999999999999, -1, 1,
        Math.PI / 4, Math.PI / 2, -Math.PI, 3 * Math.PI / 2, 1e8, -1e25, 1e150, 1e300,
        Number.MAX_VALUE, -Infinity, Infinity, NaN];
    for (const x of values) {
        for (const [fn, op] of [['s','sin'], ['c','cos'], ['t','tan'], ['arcs','asin'], ['arcc','acos'], ['arct','atan']]) {
            close(exports[fn](x), Math[op](x), op + '(' + x + ')');
        }
        for (const y of values) close(exports.angle(y,x), Math.atan2(y,x), 'atan2(' + y + ',' + x + ')');
    }
    assert.equal(exports.radius(3, 4), 5);
    close(exports.vertical(10, Math.PI / 6), 5, 'fromPolar');
});

test('Basics.logBase links portable Wasm only when the application references it', async () => {
    const source = `module Demo exposing (scaled, tiny, special, depth)
import Basics as B exposing (logBase)

scaled base x = floor (B.logBase (toFloat base) (toFloat x / 1000) / (1 / 10000000))

halve : Int -> Float -> Float
halve steps value = if steps == 0 then value else halve (steps - 1) (value / 2)

tiny steps = ceiling (logBase 2 (halve steps 1))
depth n = floor (logBase 32 (toFloat n))
special mode =
    if mode == 0 then floor (logBase 2 0)
    else if mode == 1 then floor (logBase 2 -1)
    else if mode == 2 then floor (logBase 2 (1 / 0))
    else floor (logBase 2 (0 / 0))
`;
    const artifact = await compile(source);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance, module } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(WebAssembly.Module.imports(module), []);
    for (const base of [2, 3, 10, 32, 199]) {
        for (const x of [1, 299, 500, 999, 1000, 1001, 1414, 1415, 6000, 32000, 32768000, 2147483647]) {
            const reference = Math.floor(Math.log(x / 1000) / Math.log(base) * 1e7);
            assert.ok(Math.abs(instance.exports.scaled(base, x) - reference) <= 1, `${base}: ${x}`);
        }
    }
    assert.deepEqual([0, 1, 1022, 1023, 1074].map(instance.exports.tiny), [0, -1, -1022, -1023, -1074]);
    for (let depth = 1; depth <= 6; depth++) {
        assert.equal(instance.exports.depth(32 ** depth), depth);
        assert.equal(instance.exports.depth(32 ** depth - 1), depth - 1);
    }
    for (const mode of [0, 1, 2, 3]) assert.throws(() => instance.exports.special(mode), WebAssembly.RuntimeError);

    const unused = 'module Demo exposing (answer)\nimport Basics as B exposing (logBase)\nanswer = 42';
    const mutated = coreData.map(item => item.name === 'Basics'
        ? { ...item, source: item.source.replace('fdiv\n    (Elm.Kernel.Basics.log number)', '^\n    (Elm.Kernel.Basics.log number)') }
        : item);
    const omit = await compile(unused, listCore, preludeCore, mutated);
    assert.equal(omit.error, null, JSON.stringify(omit.error));
    assert.deepEqual(omit.bytes, (await compile(unused)).bytes);
    assert.equal((await compile(source, listCore, preludeCore, mutated)).error?.stage, 'Core');
});

test('decimal literals round once to binary64, including halfway cases and subnormals', async () => {
    const halfway = '1.00000000000000011102230246251565404236316680908203125';
    const literals = [
        '0.1', '-0.0', '3.141592653589793', '-2.5e+2', '1E-3', '4e0', '9007199254740993.0',
        halfway, halfway + '0'.repeat(800) + '1', '1.00000000000000033306690738754696212708950042724609375',
        '1.99999999999999999', '1.7976931348623157e308', '1.7976931348623159e308',
        '2.2250738585072014e-308', '2.225073858507201e-308', '5e-324',
        '2.4703282292062327e-324', '2.4703282292062328e-324', '-1e-9999999999999', '0e9999999999999',
    ];
    const definitions = literals.map((value, i) => `x${i} : Float\nx${i} = ${value}\n`);
    const { exports } = await instantiate('module Demo exposing (..)\n' + definitions.join(''));
    literals.forEach((value, i) => assert.equal(exports['x' + i](), Number(value), value));
});

test('Float literals work in calls and inferred bindings, but not Int positions or patterns', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
scale : Float -> Float -> Float
scale x factor = x * factor
answer : Float
answer =
    let
        quarter = 2.5e-1
    in
    scale -1.5 quarter-0.125
`);
    assert.equal(exports.answer(), -0.5);
    for (const bad of ['1.', '.25', '1e', '1e+', '1.2e-', '1.2.3', '01.25']) {
        const result = await compile(`module Demo exposing (x)\nx : Float\nx = ${bad}`);
        assert.ok(result.error, bad);
    }
    const typed = await compile('module Demo exposing (x)\nx : Int\nx = 1.0');
    assert.match(typed.error.message, /Expected Int, got Float/);
    const pattern = await compile('module Demo exposing (x)\nx n = case n of\n    1.0 -> 1\n    _ -> 0');
    assert.equal(pattern.error.stage, 'Parse');
});

test('concrete Float arithmetic and comparisons preserve f64 semantics and reject typed Int operands', async () => {
    const { exports } = await instantiate(`module Demo exposing (area, scaled, same, different, less, bounded, above, offset)
area : Float -> Float -> Float
area x y = x * y
scaled : Float -> Float
scaled x = (1 + x - 2) * (3 / 2)
same : Float -> Float -> Bool
same x y = x == y
different : Float -> Float -> Bool
different x y = x /= y
less : Float -> Bool
less x = 1 < x
bounded : Float -> Bool
bounded x = x >= -1 && x <= 1
above : Float -> Bool
above x = x > 0
offset : Float -> Float
offset x =
    let
        y = x + 1
    in
    y - 2
`);
    assert.equal(exports.area(1.25, 2.5), 3.125);
    assert.equal(exports.area(-0, 3), -0);
    assert.equal(exports.scaled(2.5), 2.25);
    assert.equal(exports.offset(2.5), 1.5);
    assert.equal(exports.same(-0, 0), 1);
    assert.equal(exports.same(NaN, NaN), 0);
    assert.equal(exports.different(NaN, NaN), 1);
    assert.equal(exports.less(1.25), 1);
    assert.equal(exports.bounded(-1), 1);
    assert.equal(exports.bounded(NaN), 0);
    assert.equal(exports.above(Infinity), 1);
    for (const expression of ['n + f', 'f * n', 'f // 2', 'if n < f then f else 0']) {
        const bad = await compile(`module Demo exposing (bad)\nbad : Int -> Float -> Float\nbad n f = ${expression}`);
        assert.match(bad.error.message, /Expected (Int|Float), got (Float|Int)/);
    }
});

test('Basics numeric conversions handle ties, large values and non-finite inputs', async () => {
    const { exports: f } = await instantiate(`module Demo exposing (nearest, cut, root, nan, infinite, narrow)
import Basics as B
nearest x = B.round x
cut x = truncate x
root x = sqrt x
nan x = isNaN x
infinite x = B.isInfinite x
narrow x = truncate x < 0
`);
    for (const x of [0, -0, 0.49999999999999994, 0.5, 1.5, 2.5, -0.5, -0.5000000000000001, -1.5, -1.8,
        2147483648, -2147483649, 4294967297.75, 2 ** 52 + 1, 2 ** 64 + 4096, Number.MAX_VALUE, NaN, Infinity, -Infinity]) {
        if (Math.abs(x) < 2 ** 63) assert.equal(f.nearest(x), Math.round(x) | 0);
        else assert.throws(() => f.nearest(x), WebAssembly.RuntimeError);
        assert.equal(f.cut(x), x | 0);
        assert.equal(f.narrow(x), Number((x | 0) < 0));
        assert.equal(f.root(x), Math.sqrt(x));
        assert.equal(f.nan(x), Number(Number.isNaN(x)));
        assert.equal(f.infinite(x), Number(Math.abs(x) === Infinity));
    }
});

test('Float division and rounding use f64 internally and at the host boundary', async () => {
    const { exports } = await instantiate(`module Demo exposing (lower, upper)
import Basics as B exposing (toFloat)
ratio : Int -> Float
ratio n = toFloat n / toFloat 2
lower n = B.floor (ratio n)
upper n = ceiling (ratio n)
`);
    assert.deepEqual([-7, -6, 6, 7].map(exports.lower), [-4, -3, 3, 3]);
    assert.deepEqual([-7, -6, 6, 7].map(exports.upper), [-3, -3, 3, 4]);
    const floating = await instantiate('module Demo exposing (answer)\nanswer : Float\nanswer = toFloat 42');
    assert.equal(floating.exports.answer(), 42);
});

test('a selected cons import can pass the operator as an ungrouped argument', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
import List exposing ((::))
answer = List.length (List.foldr (::) [] [1, 2, 3])
`);
    assert.equal(exports.answer(), 3);
    const { error } = await compile('module Demo exposing (answer)\nimport Tuple exposing ((::))\nanswer = 0');
    assert.equal(error?.stage, 'Compile');
    assert.match(error.message, /Tuple does not expose ::/);
});

test('named functions can discard multiple arguments with wildcard parameters', async () => {
    const { metadata, exports } = await instantiate(`module Demo exposing (answer)
answer : Int -> Int -> Int -> Int
answer _ value _ =
    let
        keep _ x _ = x
    in
    keep 1 value 2
`);
    assert.deepEqual(metadata, [{ name: 'answer', parameters: ['_', 'value', '_'], inputs: ['Int', 'Int', 'Int'], result: 'Int' }]);
    assert.equal(exports.answer(1, 42, 2), 42);
});

test('workbench unique keeps first occurrences with String and Int equality', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(read('workbench/unique.txt'));
    const call = (name, value) => invoke(exports, metadata.find(fn => fn.name === name), [value]);
    assert.equal(call('words', 'one two one 🚀 four'), 'one two 🚀 four');
    assert.equal(call('lengths', 'one two one 🚀 four'), '3, 2, 4');
    assert.equal(call('words', ''), '');
});

test('generic equality reaches callers, constructor values, partial applications and captured comparisons', async () => {
    const { exports } = await instantiate(String.raw`module Demo exposing (check)
type Box = Box String
same x y = x == y
matches : a -> List a -> List a
matches needle items = List.filter (\item -> same item needle) items
contains : a -> List a -> Bool
contains needle items = not (List.isEmpty (matches needle items))
check : String -> Bool
check text =
    let
        dynamic = Box (text ++ "!")
        existing = [ Box "no", Box "yes!" ]
    in
    contains dynamic existing
        && same [ 1, 2 ] [ 1, 2 ]
        && not (same True False)
        && List.any (same "yes!") [ text ++ "!" ]
        && same { x = text } { x = "yes" }
`);
    const { invoke } = await import('../../src/script/playground/host.js');
    const check = value => invoke(exports, { name: 'check', inputs: ['String'], result: 'Bool' }, [value]);
    assert.equal(check('yes'), true);
    assert.equal(check('no'), false);
    for (const body of ['same 42 True', 'same identity identity']) {
        const { error } = await compile('module Demo exposing (answer)\nsame : a -> a -> Bool\nsame x y = x == y\nanswer = ' + body);
        assert.equal(error?.stage, 'Compile', body);
    }
});

test('implicit Basics types and constructors coexist with shadowed imported values', async () => {
    const { exports } = await instantiate(`module Demo exposing (run)
import Tuple exposing (first)
order : Int -> Basics.Order
order n = Basics.compare n 42
run n =
    case order n of
        Basics.EQ ->
            case [ n ] of
                first :: _ -> first
                [] -> 0
        _ -> first ( 1, 2 )
`);
    assert.equal(exports.run(42), 42);
    assert.equal(exports.run(41), 1);
});

test('unchanged List.member uses equality for strings and recursive data', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

type Chain = End | Next String Chain

answer n =
    let
        name = if n < 0 then "🚀" else "🛰"
        has = List.member (Next name (Next "tail" End))
    in
    if List.member "🚀" [ "a", "🚀" ] && has [End, Next "🚀" (Next "tail" End)] then 42 else 0
`);
    assert.deepEqual([-1, 0].map(exports.answer), [42, 0]);
});

test('structural equality follows recursive layouts without comparing pointers', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

type Tree = Leaf String | Branch { left : Tree, right : List Tree }

build : Int -> String -> Tree
build depth word =
    if depth <= 0 then Leaf word else Branch { left = Leaf "same", right = [build (depth - 1) word] }

answer n =
    let
        left = build 20 "🚀"
        right = build 20 (if n < 0 then "🚀" else "🛰")
        nested = Just (Just left) == Just (Just right)
    in
    if nested then 42 else if left /= right then 7 else 0
`);
    assert.deepEqual([-1, 0].map(exports.answer), [42, 7]);
});

test('structural equality checks constructor tags and nested record payloads', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

type Shape = Empty | Ref { nullable : Bool, name : String } | Other { nullable : Bool, name : String }

answer mode =
    let
        value = Ref { name = "ref", nullable = True }
        other =
            if mode == 0 then Ref { nullable = True, name = "ref" }
            else if mode == 1 then Ref { nullable = False, name = "ref" }
            else if mode == 2 then Other { nullable = True, name = "ref" }
            else Empty
    in
    if value == other then 42 else if value /= other then 7 else 0
`);
    assert.deepEqual([0, 1, 2, 3].map(exports.answer), [42, 7, 7, 7]);
});

test('equality on payload-free custom types compares constructor tags, not pointers', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

type Code = Critical | Recoverable
code n = if n < 0 then Critical else Recoverable
isCritical item = item == Critical

answer n = if isCritical (code n) && code n /= code 0 then 42 else 0
`);
    assert.deepEqual([-1, 0].map(exports.answer), [42, 0]);
    const { error } = await compile('module Demo exposing (answer)\ntype Code = Critical | Recoverable\nanswer = if Critical < Recoverable then 1 else 0');
    assert.equal(error?.stage, 'Compile');
    assert.match(error.message, /Expected comparable/);
});

test('comparable does not accept Bool, records, or mixed operand types', async () => {
    for (const [body, message] of [
        ['compare True False', /Expected comparable, got Bool/],
        ['{ key = 1 } < { key = 2 }', /Expected comparable Int, Float, String, Char, list, or tuple/],
        ['compare "1" 1', /Expected String, got Int/],
        ['compare [True] [False]', /Expected comparable, got List Bool/],
    ]) {
        const { error } = await compile(`module Demo exposing (answer)\nanswer = let test = ${body} in 0`);
        assert.equal(error?.stage, 'Compile', JSON.stringify(error));
        assert.match(error.message, message);
    }
});

test('Basics.not negates a Bool through either imported name', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
import Basics as Base exposing (not)
answer n = if Base.not (not (n == 42)) then 42 else 0
`);
    assert.deepEqual([41, 42].map(exports.answer), [0, 42]);
});

test('Basics.modBy uses the modulus sign and traps on zero', async () => {
    const { exports } = await instantiate(`module Demo exposing (modulo, byteOf, wide)
modulo modulus n = modBy modulus n

byteOf n =
    let
        low = modBy 256
    in
    low n

wide = modBy 10 4294967295
`);
    for (const [modulus, n, expected] of [[4, -5, 3], [-4, 5, -3], [-4, -5, -1], [-4, 8, 0]]) {
        assert.equal(exports.modulo(modulus, n), expected);
    }
    assert.equal(exports.byteOf(-1), 255);
    assert.equal(exports.wide(), 5);
    assert.throws(() => exports.modulo(0, 5), WebAssembly.RuntimeError);
});

test('indented boolean operators preserve precedence and short-circuiting', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
never : Int -> Bool
never n = never n

answer n =
    if n > 0
        && n < 43
        || n < 0 && never n
    then
        42
    else
        0
`);
    assert.deepEqual([41, 43, 0].map(exports.answer), [42, 0, 0]);
});

test('Basics operators require the upstream core declarations and still type-check skipped operands', async () => {
    const source = 'module Demo exposing (answer)\nanswer = 84 // 2';
    const without = await compile(source, listCore, 'module Prelude exposing (..)', []);
    assert.match(without.error?.message, /requires a Basics import/);
    const missing = await compile(source, listCore, preludeCore, coreData.filter(module => module.name !== 'Basics'));
    assert.equal(missing.error?.stage, 'Core');
    assert.match(missing.error.message, /Basics.elm: Module source was not provided/);

    const changeBasics = (before, after) => coreData.map(module => module.name === 'Basics'
        ? { ...module, source: module.source.replace(before, after) }
        : module);
    const badFixity = await compile(source, listCore, preludeCore, changeBasics('infix left  7 (//)', 'infix right 7 (//)'));
    assert.equal(badFixity.error?.stage, 'Core');
    assert.match(badFixity.error.message, /Expected the upstream fixity and binding for \(\/\/\)/);
    const badKernel = await compile(source, listCore, preludeCore, changeBasics('Elm.Kernel.Basics.idiv', 'Elm.Kernel.Basics.add'));
    assert.equal(badKernel.error?.stage, 'Core');
    assert.match(badKernel.error.message, /idiv to use Elm.Kernel.Basics.idiv/);
    const badAppend = await compile(source, listCore, preludeCore, changeBasics('Elm.Kernel.Utils.append', 'Elm.Kernel.Utils.eq'));
    assert.equal(badAppend.error?.stage, 'Core');
    assert.match(badAppend.error.message, /append to use Elm.Kernel.Utils.append/);

    const mismatch = await compile('module Demo exposing (answer)\nanswer = if False && 1 then 0 else 42');
    assert.equal(mismatch.error?.stage, 'Compile');
    assert.match(mismatch.error.message, /Expected Bool, got Int/);
});

test('the upstream Bitwise exports execute on i32 bit patterns', async () => {
    const example = await instantiate(read('workbench/bitwise.txt'));
    assert.equal(example.exports.secondByte(42 * 256), 42);
    assert.equal(example.exports.secondByte(-1), 255);

    const { exports } = await instantiate(`module Demo exposing (mask, set, flip, invert, left, signed, unsigned, callback)
import Bitwise as B exposing (and, or, xor, complement, shiftRightBy)

mask a b = and a b
set a b = or a b
flip a b = xor a b
invert a = complement a
left amount value = B.shiftLeftBy amount value
signed amount value = shiftRightBy amount value
unsigned amount value = B.shiftRightZfBy amount value

apply : (Int -> Int) -> Int -> Int
apply f n = f n

callback n = apply complement (apply (B.shiftLeftBy 2) n)
`);
    assert.equal(exports.mask(-1, 42), 42);
    assert.equal(exports.set(-2147483648, 42), -2147483606);
    assert.equal(exports.flip(-1, 42), ~42);
    assert.equal(exports.invert(-1), 0);
    for (const [amount, value] of [[1, -32], [0, -1], [31, 1], [32, -1], [33, 5], [-1, -1]]) {
        assert.equal(exports.left(amount, value), value << amount);
        assert.equal(exports.signed(amount, value), value >> amount);
        assert.equal(exports.unsigned(amount, value) >>> 0, value >>> amount);
    }
    assert.equal(exports.unsigned(0, -1), -1);
    assert.equal(exports.callback(10), ~40);
});

test('unannotated numeric helpers generalize across calls without changing concrete exports', async () => {
    const { exports, metadata } = await instantiate(`module Demo exposing (whole, fractional, defaultSquare, forced)
square x = x * x
step n = square n + 1
whole x = step x
fractional x = step (x / 2)
defaultSquare n = n * n
forced x = floor (x + 1)
`);
    assert.deepEqual(metadata.map(item => [item.inputs[0], item.result]), [
        ['Int', 'Int'], ['Float', 'Float'], ['Int', 'Int'], ['Float', 'Int'],
    ]);
    assert.equal(exports.whole(4), 17);
    assert.equal(exports.fractional(3), 3.25);
    assert.equal(exports.defaultSquare(-7), 49);
    assert.equal(exports.forced(1.75), 2);
    const bad = await compile('module Demo exposing (answer)\nsquare x = x * x\nanswer = square True');
    assert.match(bad.error?.message, /Expected Int, got Bool/);
});

test('the Numbers workbench shares a numeric definition across Int and Float exports', async () => {
    const { exports } = await instantiate(read('workbench/numbers.txt'));
    assert.equal(exports.squareInt(12), 144);
    assert.equal(exports.squareFloat(1.5), 2.25);
    assert.equal(exports.power(9, 0.5), 3);
    assert.equal(exports.reflect(0.75), 0.25);
});

test('numeric witnesses forward through calls, callbacks, literals and independent constraints', async () => {
    const { exports } = await instantiate(`module Demo exposing (whole, fraction, positive, callback, both, mixed, constant)
square : number -> number
square x = x ^ 2
shift : number -> number
shift x = square (-x) + 1
above : number -> Bool
above x = 0 < x
add : number -> number -> number
add x y = x + y
pair : number -> number1 -> Bool
pair x y = x * 2 == x + x && y + 1 > y
whole : Int -> Int
whole x = shift x
fraction : Float -> Float
fraction x = shift x
positive : Float -> Bool
positive x = above x
callback : Float -> Float
callback x = Maybe.withDefault 0.0 (Maybe.map square (Just x))
both : Int -> Float -> Bool
both x y = pair x y
mixed : Float -> Float
mixed x = add 2 x
constant : Float
constant = square 3
`);
    assert.equal(exports.whole(4), 17);
    assert.equal(exports.fraction(1.5), 3.25);
    assert.equal(exports.positive(0.5), 1);
    assert.equal(exports.positive(-0.5), 0);
    assert.equal(exports.callback(-1.5), 2.25);
    assert.equal(exports.both(3, 0.25), 1);
    assert.equal(exports.both(3, NaN), 0);
    assert.equal(exports.mixed(0.5), 2.5);
    assert.equal(exports.constant(), 9);
    for (const body of ['square True', 'square "x"', 'square [ 1 ]']) {
        const bad = await compile(`module Demo exposing (answer)
square : number -> number
square x = x * x
answer = ${body}`);
        assert.ok(bad.error, body);
    }
});

test('powers associate to the right, bind above products, and run without math imports', async () => {
    const { exports } = await instantiate(`module Demo exposing (nested, signed, product, intPower, power, root)
nested = 2 ^ 3 ^ 2
signed = -2 ^ 2
product = 3 * 2 ^ 3
intPower : Int -> Int -> Int
intPower n e = n ^ e
power : Float -> Float -> Float
power n e = n ^ e
root : Float -> Float
root n = n ^ 0.5
`);
    assert.equal(exports.nested(), 512);
    assert.equal(exports.signed(), 4);
    assert.equal(exports.product(), 24);
    assert.equal(exports.intPower(0, 0), 1);
    assert.equal(exports.intPower(-2, 5), -32);
    assert.equal(exports.intPower(2, 31), -2147483648);
    assert.equal(exports.intPower(-1, -3), -1);
    assert.equal(exports.intPower(2, -1), 0);
    assert.equal(exports.root(9), 3);
    for (const x of [-Infinity, -3, -1, -0, 0, 0.25, 1, 2, 8, 10, Infinity, NaN]) {
        for (const y of [-Infinity, -3, -0.5, 0, 0.5, 1.25, 2, 3, Infinity, NaN]) {
            const actual = exports.power(x, y);
            const expected = x ** y;
            assert.ok(Object.is(actual, expected) || Math.abs(actual - expected) < 1e-13 * Math.abs(expected), `${x} ^ ${y}: ${actual}`);
        }
    }
    assert.equal(exports.power(2, -1074), Number.MIN_VALUE);
    const bad = await compile('module Demo exposing (bad)\nbad : Int -> Float -> Float\nbad x y = x ^ y');
    assert.match(bad.error.message, /Expected Float, got Int/);
});

test('unary minus handles variables, fields, grouped expressions and signed zero', async () => {
    const { exports } = await instantiate(`module Demo exposing (flip, field, difference, argument)
flip : Float -> Float
flip x = -x
field : Float -> Float
field n =
    let
        model = { velocity = n }
    in
    -model.velocity
difference n = n-n - (0 - n)
argument n = identity -n
`);
    assert.equal(exports.flip(0), -0);
    assert.equal(exports.field(-3.25), 3.25);
    assert.equal(exports.difference(7), 7);
    assert.equal(exports.argument(7), -7);
    const bad = await compile('module Demo exposing (bad)\nbad : Bool -> Bool\nbad b = -b');
    assert.match(bad.error.message, /Expected Int or Float/);
});

test('a minus adjacent to an argument literal stays distinct from subtraction', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
combine a b c = c - a - b
answer n = combine -2147483648 2147483647 -0x1 + n-1
`);
    assert.equal(exports.answer(43), 42);
});

test('hexadecimal literals share the exact Int range and arithmetic of decimal literals', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer, maximum, minimum)
answer = 0xAb - 0x7f + (-0x2)
maximum = 0x1FFFFFFFFFFFFF - 9007199254740990
minimum = -0x80000000
`);
    assert.equal(exports.answer(), 42);
    assert.equal(exports.maximum(), 1);
    assert.equal(exports.minimum(), -2147483648);
    const { error } = await compile('module Demo exposing (answer)\nanswer = 0x20000000000000');
    assert.equal(error?.stage, 'Parse');
    assert.match(error.message, /exact range/);
});

test('wide Int values survive calls, captures, and storage without widening the host ABI', async () => {
    const { exports } = await instantiate(`module Demo exposing (inspect, limits, wrapped, signedInput)
import Bitwise

type Word = Word Int

apply : (Int -> Int) -> Int -> Int
apply callback n = callback n

inspect n =
    let
        unsigned = Bitwise.shiftRightZfBy 0 n
        unpack : Word -> Int
        unpack (Word value) =
            apply (\\delta ->
                if value == 4294967295 && value > 2147483647 && Bitwise.or 0 value == -1 then
                    (value + delta) // 4294967296
                else
                    -1
            ) 1
    in
    unpack (Word unsigned)

limits = ((9007199254740991 - 9007199254740990) + (-9007199254740990 - -9007199254740991)) * 21
wrapped = 4294967295
signedInput n = if n < 0 then 1 else 0
`);
    assert.deepEqual([-1, 0, -2147483648].map(exports.inspect), [1, -1, -1]);
    assert.equal(exports.limits(), 42);
    assert.equal(exports.wrapped(), -1);
    assert.equal(exports.signedInput(-1), 1);
});

test('Bitwise loads on explicit import, including from a dependency, and validates its kernel bindings', async () => {
    const entry = 'module Demo exposing (answer)\nimport Math\nanswer = Math.byte 42';
    const math = { name: 'Math', source: 'module Math exposing (byte)\nimport Bitwise\nbyte n = Bitwise.and 255 n' };
    const artifact = await compile(entry, listCore, 'module Prelude exposing (..)', coreData.filter(module => module.name === 'Bitwise'), [math]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.equal(instance.exports.answer(), 42);

    const missing = await compile(entry, listCore, preludeCore, coreData.filter(module => module.name !== 'Bitwise'), [math]);
    assert.equal(missing.error?.stage, 'Core');
    assert.match(missing.error.message, /Bitwise.elm: Module source was not provided/);
    const changed = coreData.map(module => module.name === 'Bitwise'
        ? { ...module, source: module.source.replace('Elm.Kernel.Bitwise.and', 'Elm.Kernel.Bitwise.or') }
        : module);
    const invalid = await compile(entry, listCore, preludeCore, changed, [math]);
    assert.equal(invalid.error?.stage, 'Core');
    assert.match(invalid.error.message, /Elm.Kernel.Bitwise binding for and/);
    const unimported = await compile('module Demo exposing (answer)\nanswer = Bitwise.and 255 42');
    assert.equal(unimported.error?.stage, 'Compile');
    assert.match(unimported.error.message, /Unknown or unexposed name: Bitwise.and/);
});

test('function-valued exports call aliases, partial applications and compositions', async () => {
    const { exports, metadata } = await instantiate(read('workbench/operator-values.txt'));
    assert.deepEqual(metadata.map(item => item.inputs), [['Int'], ['Int'], ['Float', 'Float'], ['Int']]);
    assert.equal(exports.inc(41), 42);
    assert.equal(exports.twice(40), 42);
    assert.equal(exports.divide(3, 2), 1.5);
    assert.equal(exports.check(42), 1);
});

test('elm/parser fixities bind left at 5 and 6, including imported operator aliases', async () => {
    const declarations = `infix left 5 (|=) = keeper
infix left 6 (|.) = ignorer
keeper : Int -> Int -> Int
ignorer : Int -> Int -> Int`;
    const advanced = `module Parser.Advanced exposing ((|=), (|.))
${declarations}
keeper a b = a * 10 + b
ignorer a b = a - b`;
    const facade = `module Parser exposing ((|=), (|.))
import Parser.Advanced as A exposing ((|=), (|.))
${declarations}
keeper = (|=)
ignorer = (|.)`;
    const modules = [{ name: 'Parser.Advanced', source: advanced }, { name: 'Parser', source: facade }];
    const run = (source, libs = modules) => compile(source, listCore, preludeCore, coreData, libs);
    const entry = `module Demo exposing (answer)
import Parser exposing ((|=), (|.))
answer =
    1
        |= 8
        |. 3
        |. 2
        |= 4`;
    const artifact = await run(entry);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.equal(instance.exports.answer(), 134);
    for (const bad of [entry.replace('(|=), (|.)', '(|=)'), entry.replace('1\n', 'keeper 1 2\n'), advanced, advanced.replace('Parser.Advanced', 'Demo')]) {
        assert.ok((await run(bad)).error, bad);
    }
    for (const wrong of ['infix right 5', 'infix left 4']) {
        assert.ok((await run(entry, [modules[0], { ...modules[1], source: facade.replace('infix left 5', wrong) }])).error);
    }
});

test('operator values use infix semantics for scalar and structural operands', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer, divide, float)
answer =
    List.any ((==) 42) [ 1, 42 ]
        && ((/=) { x = "no" }) { x = "yes" }
        && (==) [ 1, 2 ] [ 1, 2 ]
        && (&&) True ((||) False True)
        && (>) "z" "a" && (<=) [ 1 ] [ 2 ] && (>=) 2 2 && (<) -1.5 0.5
        && (++) [ True ] [ False ] == [ True, False ]
        && (++) "a" "b" == "ab"
        && (//) -7 2 == -3 && (^) 2 3 == 8
divide n = (/) n 2
float n = (+) 0.5 ((*) n 2.0)
`);
    assert.equal(exports.answer(), 1);
    assert.equal(exports.divide(3), 1.5);
    assert.equal(exports.float(1.25), 3);
    const bad = await compile('module Demo exposing (answer)\nanswer = (==) True 1');
    assert.equal(bad.error?.stage, 'Compile');
});

test('pipe and composition values link the private Basics implementations without exposing their names', async () => {
    const { exports } = await instantiate(`module Demo exposing (forward, backward, compose, reverseCompose)
inc n = n + 1
double n = n * 2
forward n = Maybe.withDefault 0 (Maybe.map2 (|>) (Just n) (Just inc))
backward n = (<|) inc n
compose n = (>>) inc double n
reverseCompose n = (<<) inc double n
`);
    assert.deepEqual([exports.forward(20), exports.backward(20), exports.compose(20), exports.reverseCompose(20)], [21, 21, 42, 41]);
    const hidden = await compile('module Demo exposing (answer)\nanswer = (|>) 1 (apR 1)');
    assert.match(hidden.error?.message, /Unknown name: apR/);
});

test('pipes apply named functions with Elm grouping and multiline layout', async () => {
    const example = await instantiate(read('workbench/pipes.txt'));
    assert.equal(example.exports.answer(42 * 256), 42);

    const { exports } = await instantiate(`module Demo exposing (forward, backward, mixed, layout)
minus a b = a - b
double a = a * 2

forward n = n + 1 |> minus 50 |> double
backward n = minus 50 <| double <| n + 2
mixed n = double <| (n |> minus 50)

layout n =
    let
        next =
            n
                |> double
        offset = 2
    in
    next |> minus offset
`);
    assert.equal(exports.forward(28), 42);
    assert.equal(exports.backward(2), 42);
    assert.equal(exports.mixed(29), 42);
    assert.equal(exports.layout(20), -38);
});

test('pipes apply a grouped lambda or a function-valued expression', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    let
        twice x = x * 2
        addOne x = x + 1
    in
    n |> (\\value -> value + 1) |> (if n < 30 then twice else addOne)
`);
    assert.deepEqual([20, 40].map(exports.answer), [42, 42]);
    const { error } = await compile('module Demo exposing (answer)\nanswer = 42 |> 1');
    assert.equal(error?.stage, 'Compile');
});

test('pipes reject mixed grouping and missing operands', async () => {
    const header = 'module Demo exposing (answer)\nidentity x = x\n';
    for (const [body, message] of [
        ['answer = identity <| 42 |> identity', 'Use parentheses to mix'],
        ['answer = 42 |> identity <| 0', 'Use parentheses to mix'],
        ['answer = 42 |>', 'Expected an expression after the pipe operator'],
    ]) {
        const { error, bytes } = await compile(header + body);
        assert.equal(error?.stage, 'Parse', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.deepEqual(bytes, []);
    }
    const missing = await compile(header + 'answer = 42 |> identity', listCore, 'module Prelude exposing (..)', []);
    assert.match(missing.error?.message, /require a Basics import/);
});

test('irrefutable destructuring works in named parameters, lambdas, and dependency-ordered let bindings', async () => {
    const example = await instantiate(read('workbench/destructuring.txt'));
    assert.equal(example.exports.answer(40), 42);

    const { exports } = await instantiate(String.raw`module Demo exposing (answer)
type Chunk = Chunk (Int, Int)

apply : (Chunk -> Int) -> Chunk -> Int
apply callback value = callback value

answer n =
    let
        result = fromPair (left, right)
        (left, right) = (n, 2)

        fromPair : (Int, Int) -> Int
        fromPair (x, y) =
            apply (\(Chunk (a, b)) -> a + b + right) (Chunk (x, y))

        (Chunk (_, extra)) = Chunk (0, 3)
    in
    result + extra
`);
    assert.deepEqual([35, 0].map(exports.answer), [42, 7]);
});

test('destructuring checks names, dependencies, and pattern exhaustiveness', async () => {
    const header = 'module Demo exposing (answer)\n';
    for (const [body, message, token] of [
        ['answer = let (x, x) = (1, 2) in x', 'Duplicate local binding: x', 'x'],
        ['answer = let (x, y) = (y, 2) in x', 'Cyclic local binding: y', 'y'],
        ['answer n = let (n, x) = (1, 2) in x', 'Local binding shadows an existing name: n', 'n'],
        ['answer = let (Just x) = Just 42 in x', 'Destructuring pattern must match every value', 'Just'],
        ['answer = let (x, y) = (1, 2, 3) in x', 'Tuple pattern has 2 fields', 'x, y'],
    ]) {
        const { error, bytes } = await compile(header + body);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.equal((header + body).slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('composition captures partial applications and calls unary functions in either direction', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
minus a b = a - b

double n = n * 2
positive n = n > 0

apply : (Int -> Bool) -> Int -> Int
apply callback n = if callback n then 1 else 0

answer n =
    let
        forward = minus 21
            >> double >> positive
        backward = positive << minus 43 << double
    in
    2 * apply forward n + apply backward n
`);
    assert.deepEqual([20, 21, 22].map(exports.answer), [3, 1, 0]);
});

test('composition result context specializes callbacks inside a sink record', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

encodeInto : { initialState : state, addByte : Int -> state -> state } -> Int -> Result String state
encodeInto sink n = Ok (sink.addByte 2 (sink.addByte n sink.initialState))

encode : Int -> Result String (List Int)
encode = encodeInto { initialState = [], addByte = (::) } >> Result.map List.reverse

answer n =
    case encode n of
        Ok [a, b] -> a * 10 + b
        _ -> 0
`);
    assert.equal(exports.answer(4), 42);
});

test('composition rejects incompatible intermediate types', async () => {
    const { error } = await compile(`module Demo exposing (answer)
positive n = n > 0
double n = n * 2
answer = let mismatch = positive >> double in 0
`);
    assert.equal(error?.stage, 'Compile');
    assert.match(error.message, /Expected \(Bool -> \?\), got \(Int -> Int\)/);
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

test('else can align with its if after a list comma', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
add a b = a + b
answer n =
    List.foldl add 0
        [ 0
        , if n > 0 then
            n

          else
            42
        ]
`);
    assert.equal(exports.answer(0), 42);
    assert.equal(exports.answer(1), 1);
});

test('multiline arithmetic respects precedence, comments and sibling layout', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    let
        a = n
            + 2 -- multiply first
            * 3
            ^ 2
        b = a //
            2
    in
    case n of
        0 -> b
        -1 -> b - 1
        _ -> b
            + 2
`);
    assert.deepEqual([0, -1, 62].map(exports.answer), [9, 7, 42]);
    for (const body of ['answer = 1\n+ 2', 'answer = 1 +\n2', 'answer = let\n    a = 1\n    + 2\nin a']) {
        assert.equal((await compile('module Demo exposing (answer)\n' + body)).error?.stage, 'Parse');
    }
});

test('ignored bindings stay distinct and their expressions are checked', async () => {
    const source = `module Demo exposing (answer)
answer n =
    let
        _ = n + 1
        a = n * 2
        _ = a == 0
    in
    a
`;
    const { exports } = await instantiate(source);
    assert.equal(exports.answer(21), 42);
    assert.match((await compile(source.replace('a == 0', 'a + True'))).error?.message, /Expected Int, got Bool/);
});

test('top-level lambdas expose their parameters to the library ABI', async () => {
    const { exports, metadata } = await instantiate(String.raw`module Demo exposing (inc, half)
inc : Int -> Int
inc = \x -> x + 1
half = \x -> x / 2
`);
    assert.deepEqual(metadata.map(item => item.inputs), [['Int'], ['Float']]);
    assert.equal(exports.inc(41), 42);
    assert.equal(exports.half(3), 1.5);
});

test('multiline calls accept grouped arguments, comments, and equal indentation', async () => {
    const source = `module Demo exposing (answer)
answer n =
    add -- first argument follows on the next line
    n
        (if n < 0 then
            1

         else
            2
        )

add a b = a + b
`;
    for (const input of [source, source.replaceAll('\n', '\r\n')]) {
        const { exports } = await instantiate(input);
        assert.equal(exports.answer(40), 42);
        assert.equal(exports.answer(-1), 0);
    }
});

test('multiline calls stop at sibling let bindings and case arms', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
type Switch = Off | On

answer n =
    let x = add
            n
            1
        y = 2
    in
    case On of
        On -> add
            x
            y

        Off -> 0

add a b = a + b
`);
    assert.equal(exports.answer(39), 42);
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

test('recursive custom types preserve field order, types and captured pointers', async () => {
    const { exports } = await instantiate(read('workbench/recursive-types.txt'));
    assert.deepEqual(Object.keys(exports), ['evaluate']);
    assert.equal(exports.evaluate(10, 11), 42);
    assert.equal(exports.evaluate(10, -11), -2);

    const tree = await instantiate(`module Demo exposing (walk)
type Tree = Empty | Node Int Tree Tree

walk amount =
    let
        build : Int -> Tree
        build depth =
            if depth <= 0 then
                Empty
            else
                Node depth (build (depth - 1)) (Node 3 Empty Empty)

        root : Tree
        root = build amount

        total : Tree -> Int
        total current =
            case current of
                Empty -> 0
                Node n left _ -> n + total left

        readRoot unused = total root + unused
    in
    readRoot 0
`);
    assert.deepEqual([0, 1, 7].map(tree.exports.walk), [0, 1, 28]);
});

test('private top-level signatures check calls and prevent custom-type exports', async () => {
    const source = `module Demo exposing (evaluate)
type Tree = Leaf Int

evaluate : Int -> Int
evaluate amount = if positive (build amount) then 42 else 0

positive : Tree -> Bool
positive tree =
    case tree of
        Leaf payload -> payload > 0

build : Int -> Tree
build amount = Leaf amount
`;
    const { exports } = await instantiate(source);
    assert.deepEqual(Object.keys(exports), ['evaluate']);
    assert.equal(exports.evaluate(1), 42);
    assert.equal(exports.evaluate(-1), 0);

    for (const [from, to, target, message] of [
        ['exposing (evaluate)', 'exposing (evaluate, build)', 'build)', 'Export build must take and return only Int'],
        ['exposing (evaluate)', 'exposing (evaluate, positive)', 'positive)', 'Export positive must take and return only Int'],
        ['exposing (evaluate)', 'exposing (..)', 'positive tree', 'Export positive must take and return only Int'],
        ['positive (build amount)', 'positive amount', 'amount then', 'Expected Tree, got Int'],
        ['build amount = Leaf amount', 'build amount = amount', 'amount\n', 'Expected Tree, got Int'],
        ['build : Int -> Tree', 'build : Int -> Unknown', 'Unknown', 'Unknown type: Unknown'],
        ['build : Int -> Tree', 'build : Tree', 'build :', 'expects 0 argument(s), got 1'],
    ]) {
        const changed = source.replace(from, to);
        const { error, bytes } = await compile(changed);
        assert.equal(error?.stage, 'Compile', changed);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(error.offset, changed.indexOf(target), changed);
        assert.ok(error.endOffset > error.offset);
        assert.deepEqual(bytes, []);
    }

    const boolExport = await instantiate('module Demo exposing (flag)\nflag : Bool\nflag = True');
    assert.equal(boolExport.exports.flag(), 1);
});

test('parameterized constructors work at multiple concrete types with one runtime layout', async () => {
    const { exports } = await instantiate(read('workbench/parameterized-types.txt'));
    assert.deepEqual(Object.keys(exports), ['score']);
    assert.equal(exports.score(6, 8), 42);
    assert.equal(exports.score(-5, 3), -6);

    const nested = await instantiate(`module Demo exposing (evaluate)
type Chain a = End | Link a (Chain a)
type Pair a b = Both a b

make : Int -> Pair (Chain Int) Bool
make n = Both (if n < 0 then End else Link n End) True

evaluate amount =
    let
        empty : Chain Int
        empty = End

        pick : Pair (Chain Int) Bool -> Chain Int
        pick pair =
            case pair of
                Both values flag -> if flag then values else empty

        sum : Chain Int -> Int
        sum items =
            case items of
                End -> 0
                Link number rest -> number + sum rest
    in
    sum (pick (make amount)) + sum End
`);
    assert.equal(nested.exports.evaluate(42), 42);
    assert.equal(nested.exports.evaluate(-1), 0);
});

test('rejects incompatible type arguments with source locations', async () => {
    const demo = read('workbench/parameterized-types.txt');
    for (const [source, token, message] of [
        [demo.replace('sumInts integers + sumExprs expressions', 'sumInts expressions'), 'expressions', 'Expected Chain Int, got Chain Expr'],
        [demo.replace('Link first (Link second End)', 'Link first (Link (Literal second) End)'), '(Link (Literal second) End)', 'Expected Chain Int, got Chain Expr'],
        [demo.replace('sumInts : Chain Int', 'sumInts : Chain'), 'Chain', 'Chain expects 1 type argument(s), got 0'],
        [demo.replace('sumInts : Chain Int', 'sumInts : Chain Int Bool'), 'Chain', 'Chain expects 1 type argument(s), got 2'],
        [demo.replace('Link a (Chain a)', 'Link b (Chain a)'), 'b', 'Unknown type: b'],
        [demo.replace('type Chain a', 'type Chain a a'), 'a', 'Duplicate type parameter: a'],
        [demo.replace('sumInts : Chain Int', 'sumInts : Chain Missing'), 'Missing', 'Unknown type: Missing'],
        [`module Demo exposing (answer)\ntype Chain a = End | Link a (Chain a)\nanswer =\n    case End of\n        End -> 0\n        Link _ _ -> 1`, 'End', 'Case subject needs a concrete type annotation'],
        [`module Demo exposing (answer)\ntype Chain a = End | Link a (Chain a)\ntype Token = Token Int\nanswer n =\n    let\n        choice =\n            case Token n of\n                Token value -> if value == 0 then End else Link True End\n    in\n    expect choice\nexpect : Chain Int -> Int\nexpect items = 1`, 'choice', 'Expected Chain Int, got Chain Bool'],
    ]) {
        const { error, bytes } = await compile(source);
        assert.equal(error?.stage, 'Compile', source);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(source.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('polymorphic top-level functions are reused across concrete calls', async () => {
    const { exports } = await instantiate(read('workbench/polymorphic-functions.txt'));
    assert.deepEqual(Object.keys(exports), ['totalLengths']);
    assert.equal(exports.totalLengths(6, 8), 3);

    const copies = await instantiate(`module Demo exposing (answer)
type Chain a = End | Link a (Chain a)

answer n =
    if identity True then
        sum (copy (Link (identity n) (Link 2 empty)))
    else
        0

identity : a -> a
identity value = value

empty : Chain a
empty = End

copy : Chain a -> Chain a
copy chain =
    case chain of
        End -> empty
        Link value rest -> Link (identity value) (copy rest)

sum : Chain Int -> Int
sum chain =
    case chain of
        End -> 0
        Link number rest -> number + sum rest
`);
    assert.equal(copies.exports.answer(40), 42);
});

test('private functions infer polymorphic signatures across forward calls', async () => {
    const { exports } = await instantiate(read('workbench/inferred-polymorphism.txt'));
    assert.deepEqual(Object.keys(exports), ['score']);
    assert.equal(exports.score(40), 42);
    assert.equal(exports.score(-1), 0);
});

test('inference propagates constraints through calls, constructors and structural records', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
type alias Twin a = { first : a, second : a }

inferPair x y = Twin x y
readPair x y = .second (inferPair x y)
getFlag x = if x then False else True
increment x = x + 1
chain x = x :: [x]
boxed x = { value = Just x }

run : List Int -> { value : Maybe Int } -> Int
run items box =
    case (items, box.value) of
        (first :: _, Just second) -> first + second
        _ -> 0

answer n =
    if getFlag (readPair False False) then
        increment (readPair 1 (run (chain n) (boxed n)))
    else
        0
`);
    assert.equal(exports.answer(20), 41);
    assert.equal(exports.answer(0), 1);
});

test('inferred exports drive both host metadata and actual Wasm lanes', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { metadata, exports } = await instantiate(read('workbench/inferred-exports.txt'));
    assert.deepEqual(metadata, [
        { name: 'greet', parameters: ['name'], inputs: ['String'], result: 'String' },
        { name: 'isPositive', parameters: ['x'], inputs: ['Int'], result: 'Bool' },
        { name: 'half', parameters: ['value'], inputs: ['Float'], result: 'Float' },
        { name: 'isEven', parameters: ['n'], inputs: ['Int'], result: 'Bool' },
    ]);
    assert.equal(invoke(exports, metadata[0], ['Elm 🚀']), 'Hello, Elm 🚀!');
    assert.equal(invoke(exports, metadata[1], [-3]), false);
    assert.equal(invoke(exports, metadata[2], [2.5]), 1.25);
    assert.equal(invoke(exports, metadata[3], [-3]), false);
    assert.equal(invoke(exports, metadata[3], [4]), true);

    const other = await instantiate(`module Demo exposing (encode, width, empty, truth)
import Bytes
import Bytes.Encode as E
encode text = E.encode (E.string text)
width bytes = Bytes.width bytes
empty = ()
truth = 1 < 2`);
    const packet = invoke(other.exports, other.metadata[0], ['🌍']);
    assert.equal(invoke(other.exports, other.metadata[1], [packet]), 4);
    assert.equal(other.exports.empty(), undefined);
    assert.equal(invoke(other.exports, other.metadata[3], []), true);
});

test('rejects unresolved export parameters and unsupported inferred result types', async () => {
    for (const body of ['answer x = x', 'answer unused = True', 'answer = [ 1 ]', 'answer = \\x -> x']) {
        const { error, bytes } = await compile('module Demo exposing (answer)\n' + body);
        assert.match(error?.message, /Export answer must take and return only/);
        assert.deepEqual(bytes, []);
    }
});

test('independent let functions and lambdas generalize without generalizing captures', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    for (const binding of ['ident x = x', 'ident = \\x -> x']) {
        const { metadata, exports } = await instantiate(`module Demo exposing (greet)
greet name =
    let
        ${binding}
    in
    if ident True then ident ("Hello " ++ name) else ""`);
        assert.equal(invoke(exports, metadata[0], ['Elm']), 'Hello Elm');
    }
    const invalid = await compile(`module Demo exposing (bad)
bad input =
    let
        saved = \\_ -> input
    in
    if saved () then saved () + 1 else 0`);
    assert.equal(invalid.error?.stage, 'Compile');
});

test('local lambda inference and fresh annotation variables do not specialize sibling calls', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer : Int -> Int
answer n =
    let
        ident : a -> a
        ident x = x
        inc = \\x -> x + n
    in
    if ident True then inc (ident 1) else 0`);
    assert.equal(exports.answer(41), 42);
    const invalid = await compile(`module Demo exposing (answer)
answer : Int
answer =
    let
        bad : a -> a
        bad x = 1
    in
    bad 0`);
    assert.match(invalid.error?.message, /Expected a, got Int/);
});

test('inference preserves shared variables and checks recursive calls', async () => {
    for (const [body, message, token] of [
        ['pick test a b = if test then a else b\nanswer = pick True 42 False', 'Expected Int, got Bool', 'False'],
        ['repeat x = if True then x else [x]\nanswer = 0', 'Expected Int, got List Int', '[x]'],
        ['through x = answer x\nanswer : Int -> Int\nanswer x = if False then through True else x', 'Expected Int, got Bool', 'True'],
        ['number : Int -> Int\nnumber x = x\nanswer = number True', 'Expected Int, got Bool', 'True'],
    ]) {
        const source = 'module Demo exposing (answer)\n' + body;
        const { error } = await compile(source);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.equal(source.slice(error.offset, error.endOffset), token);
    }

    const { exports } = await instantiate(`module Demo exposing (answer)
answer n = step n
step n = if n <= 0 then 42 else next (n - 1)
next n = step n
`);
    assert.equal(exports.answer(5), 42);
});

test('higher-order functions dispatch named callbacks through a private Wasm table', async () => {
    const source = read('workbench/higher-order.txt');
    const { exports } = await instantiate(source);
    assert.deepEqual(Object.keys(exports), ['score']);
    assert.equal(exports.score(41), 42);
    assert.equal(exports.score(-21), -42);

    // Check table and signature indices without arena constructors or export wrappers.
    const artifact = await compile(source, listCore, 'module Prelude exposing (..)', []);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['score']);
    assert.equal(instance.exports.score(41), 42);
});

test('named local callbacks, nested function types and different arities share the table', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
apply : (Int -> Int) -> Int -> Int
apply operation input =
    if input > 0 then operation input else 0

run : ((Int -> Int) -> Int -> Int) -> Int -> Int
run use value =
    let
        inc x = x + 1
    in
    use inc value

combine : (Int -> Int -> Int) -> Int -> Int
combine operation n = operation n 2

subtract a b = a - b

choose : Bool -> (Int -> Int)
choose flag =
    if flag then offset else zero

offset x = x + 2
zero x = x - x

type alias Handler = { operation : Int -> Int }

answer input =
    let
        handler = Handler (choose True)
    in
    combine subtract (run apply input) + apply handler.operation 1
`);
    assert.equal(exports.answer(40), 42);
    assert.equal(exports.answer(-1), 1);
});

test('call results constrain polymorphic callbacks and lambdas passed to folds', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
fold : (a -> b -> b) -> b -> List a -> b
fold step state items =
    case items of
        [] -> state
        item :: rest -> fold step (step item state) rest

push : a -> List a -> List a
push a items = a :: items

reverse : List a -> List a
reverse items = fold push [] items

mapped : (a -> b) -> List a -> List b
mapped transform items = fold (\\item acc -> transform item :: acc) [] items

double n = n * 2

answer n =
    case mapped double (reverse [ n, 2 ]) of
        [ a, b ] -> a * 10 + b
        _ -> 0
`);
    assert.equal(exports.answer(2), 44);
    assert.equal(exports.answer(3), 64);
});

test('polymorphic consumers check a concrete callback type before the indirect call', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
apply : (a -> b) -> a -> b
apply operation input = operation input

negate : Bool -> Bool
negate flag = if flag then False else True

decrement n = n - 1

relay f value = apply f value

answer n =
    if relay negate (n > 0) then 0 else relay decrement n
`);
    assert.equal(exports.answer(43), 42);
    assert.equal(exports.answer(-1), 0);
});

test('named closures capture values, outlive their scope and keep independent environments', async () => {
    const example = await instantiate(read('workbench/closures.txt'));
    assert.equal(example.exports.answer(40), 42);

    const artifact = await compile(`module Demo exposing (answer)
make : Int -> Int -> (Int -> Int)
make offset bonus =
    let
        helper n = offset * 10 + n
        add n = helper n + bonus
    in
    add

answer offset =
    let
        first = make offset 1
        second = make 3 2
        combine n = first n + second n
        selected = if offset > 0 then combine else second
    in
    selected 2
`, listCore, 'module Prelude exposing (..)', []);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.deepEqual([1, 2, -1, 1].map(instance.exports.answer), [47, 57, 34, 47]);
});

test('lambdas capture values and get parameter types from the callback context', async () => {
    const example = await instantiate(read('workbench/lambdas.txt'));
    assert.equal(example.exports.answer(40), 42);

    const { exports } = await instantiate(String.raw`module Demo exposing (answer)
apply : (a -> b) -> a -> b
apply callback value = callback value

combine : (Int -> Int -> Int) -> Int -> Int
combine callback x = callback x 2

make : Int -> (Int -> (Int -> Int))
make offset =
    let
        basis = offset * 10
    in
    \tens -> \units -> basis + tens * 10 + units

answer input =
    if apply (\flag -> flag) (input > 0) then
        apply (apply (make input) 1) 2 + combine (\a b -> a - b) input
    else
        0
`);
    assert.deepEqual([3, 0, 4].map(exports.answer), [43, 0, 54]);
});

test('a lambda can return the remaining function for a callback', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

apply : (Int -> Bool -> Int -> Int) -> Int -> Int
apply callback n = callback n True 2

add a b = a + b
answer n = apply (\\a _ -> add a) n
`);
    assert.equal(exports.answer(40), 42);
});

test('lambda diagnostics point to bad parameters and bodies', async () => {
    const header = 'module Demo exposing (answer)\napply : (Int -> Int) -> Int\napply callback = callback 1\n';
    for (const [body, stage, message, token] of [
        ['answer = apply (\\x y -> x)', 'Compile', 'Lambda expects 1 parameter(s), got 2', '\\'],
        ['answer = apply (\\x -> True)', 'Compile', 'Expected Int, got Bool', 'True'],
        ['answer : Int\nanswer = \\x -> x', 'Compile', 'Lambda needs an expected function type', '\\'],
        ['answer = apply (\\ -> 42)', 'Parse', 'Expected a lambda parameter'],
        ['answer = apply (\\x = 42)', 'Parse', "Expected '->' after lambda parameters"],
        ['answer = apply (\\x -> )', 'Parse', "Expected a lambda body after '->'"],
    ]) {
        const source = header + body;
        const { error, bytes } = await compile(source);
        assert.equal(error?.stage, stage, JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        if (token) assert.equal(source.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('partial application keeps independent bound arguments and can be staged through a callback', async () => {
    const example = await instantiate(read('workbench/partial-application.txt'));
    assert.equal(example.exports.answer(40), 42);

    const artifact = await compile(`module Demo exposing (answer)
apply : (Int -> Int) -> Int -> Int
apply callback value = callback value

make : Int -> (Int -> Int -> Int)
make offset =
    let
        subtract x y = offset + x - y
    in
    subtract

answer offset =
    let
        subtract = make offset
        fromFive = subtract (let a = 5 in a)
        other = subtract 9
    in
    apply fromFive 2 + other 4
`, listCore, 'module Prelude exposing (..)', []);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.deepEqual([17, 0, 17].map(instance.exports.answer), [42, 8, 42]);
});

test('partial calls preserve argument order and specialize polymorphic functions and constructors', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
type alias Pair a = { second : a, first : a }
type Item = Item Int Bool

pick first second =
    if second then first else 0

keep : a -> b -> a
keep saved ignored = saved

forInt : Int -> (Bool -> Int)
forInt n = keep n

apply : (Int -> Int) -> Int -> Int
apply callback n = callback n

answer n =
    let
        buildPair = Pair n
        pair = buildPair 1
        buildItem = Item pair.second
        choose chosen =
            let
                others = pick chosen
            in
            others True
    in
    case buildItem True of
        Item value flag ->
            if flag then
                apply ((+) value) (choose pair.first + apply (keep 1) 0 + (let result = forInt 0 in result flag))
            else
                0
`);
    assert.equal(exports.answer(40), 42);
    assert.equal(exports.answer(-2), 0);
});

test('an unused callback consumer validates even without any closure values', async () => {
    const artifact = await compile(`module Demo exposing (answer)
apply : (Int -> Int) -> Int
apply f = f 1
answer = 42
`, listCore, 'module Prelude exposing (..)', []);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.equal(instance.exports.answer(), 42);
});

test('function-valued fields and grouped expressions can be called directly', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

type alias Callbacks = { decode : Int -> Int -> Int }

build : Int -> Callbacks
build offset =
    let
        decode a b = a * 10 + b + offset
    in
    { decode = decode }

answer n =
    let
        callbacks = build n
        partial = callbacks.decode 4
    in
    if callbacks.decode 4 2 == (callbacks.decode) 4 2 then
        partial 2
    else
        -1
`);
    assert.deepEqual([0, 5].map(exports.answer), [42, 47]);
    const { error } = await compile('module Demo exposing (answer)\nanswer = ({ field = 1 }).field 2');
    assert.equal(error?.stage, 'Compile');
    assert.match(error.message, /Expected a returned function to apply/);
});

test('trailing signature arrows describe returned functions callable in the same expression', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
make : Int -> Int -> Int
make offset = \\value -> value + offset

alias : Int -> Int
alias = make 2

answer n =
    let
        local : Int -> Int -> Int
        local offset = \\value -> value + offset
    in
    make n 1 + alias 2 + local 3 4
`);
    assert.equal(exports.answer(30), 42);
});

test('workbench curried callbacks retain each mapped value behind the host ABI', async () => {
    const { invoke } = await import('../../src/script/playground/host.js');
    const { exports, metadata } = await instantiate(read('workbench/curried.txt'));
    const call = (name, value) => invoke(exports, metadata.find(fn => fn.name === name), [value]);
    assert.equal(call('labels', 'Go'), 'Start: Go | End: Go');
    assert.equal(call('total', 14), 42);
    assert.equal(call('labels', '🚀'), 'Start: 🚀 | End: 🚀');
});

test('unary combinators curry flat callbacks without losing captures, types or argument order', async () => {
    const { exports } = await instantiate(String.raw`module Demo exposing (digits, captured, pair, plain)
apply : (a -> b) -> a -> b
apply f x = f x
digits3 : Int -> Int -> Int -> Int
digits3 a b c = 100 * a + 10 * b + c
digits n = apply digits3 n 2 3
captured : Int -> Int
captured n = apply (apply (\a b -> n * a + b) 10) 2
type alias Pair = { a : Int, b : Int }
pair : Int -> Int
pair n =
    let
        value = apply Pair n 2
    in
    value.a + value.b
plain : Int -> Int
plain n = List.sum (List.map2 (+) [ n ] [ 2 ])
`);
    assert.equal(exports.digits(1), 123);
    assert.equal(exports.captured(4), 42);
    assert.equal(exports.captured(5), 52);
    assert.equal(exports.pair(40), 42);
    assert.equal(exports.plain(40), 42);
    const bad = await compile('module Demo exposing (run)\napply : (a -> b) -> a -> b\napply f x = f x\nrun : Int\nrun = apply (+) 1 "two"');
    assert.equal(bad.error?.stage, 'Compile');
});

test('callback diagnostics reject type mismatches, bad arity and unsupported references', async () => {
    const source = 'module Demo exposing (answer)\n';
    for (const [body, message, token] of [
        ['apply : (Int -> Int) -> Int -> Int\napply f x = f x\nnegate : Bool -> Bool\nnegate b = if b then False else True\nanswer = apply negate 1', 'Expected (Int -> Int), got (Bool -> Bool)', 'negate'],
        ['apply : (Int -> Int -> Int) -> Int\napply f = f 1\nanswer = 0', 'Expected Int, got (Int -> Int)', 'f 1'],
        ['keep : a -> b -> a\nkeep x y = x\nanswer = let partial = keep 1 in 42', 'Partial application needs a known remaining function type', 'keep'],
        ['identity x = x\nanswer = let callback = identity in 0', 'A callback needs a concrete signature: identity', 'identity'],
        ['answer : (Int -> Int) -> Int\nanswer f = f 1', 'Export answer must take and return only Int', 'answer'],
    ]) {
        const input = source + body;
        const { error, bytes } = await compile(input);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.equal(input.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('constrained function aliases specialize their witnesses for each caller', async () => {
    const source = `module Demo exposing (run)
limit : comparable -> comparable -> comparable
limit = min
run : Int -> Bool
run n =
    limit n 42 == 42
        && limit 2.5 2.75 == 2.5
        && limit "z" "a" == "a"
        && List.map (limit 42) [ n, 2 ] == [ 42, 2 ]
`;
    const { exports } = await instantiate(source);
    assert.equal(exports.run(45), 1);
    assert.equal(exports.run(41), 0);
    const invalid = await compile(source.replace('limit n 42 == 42', 'limit True False'));
    assert.equal(invalid.error?.stage, 'Compile');
});

test('appendable and compappend distinguish text, unordered lists and comparable lists', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
cat : appendable -> appendable -> appendable
cat x y = x ++ y
ordered : compappend -> compappend -> compappend
ordered x y = if x < y then cat x y else cat y x
answer = cat [ True ] [ False ] == [ True, False ] && ordered "z" "a" == "az" && ordered [ 2.5 ] [ -1.5 ] == [ -1.5, 2.5 ]
`);
    assert.equal(exports.answer(), 1);
    for (const [type, body, args] of [
        ['appendable', 'x ++ y', '1 2'],
        ['appendable', 'x ++ y', '"a" [ 1 ]'],
        ['compappend', 'x ++ y', '[ True ] [ False ]'],
        ['appendable', 'if x < y then x else y', '"x" "y"'],
        ['comparable', 'x ++ y', '"x" "y"'],
    ]) {
        const { error } = await compile(`module Demo exposing (answer)
join : ${type} -> ${type} -> ${type}
join x y = ${body}
answer = let ignored = join ${args} in 0`);
        assert.equal(error?.stage, 'Compile', body + ' ' + args);
    }
});

test('inferred append and ordering constraints propagate through helpers', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
join x y = x ++ y
before x y = x < y
ordered x y = if before x y then join x y else join y x
answer = ordered "b" "a" == "ab" && ordered [ 1.5 ] [ -2.0 ] == [ -2.0, 1.5 ] && join [ True ] [ False ] == [ True, False ]
`);
    assert.equal(exports.answer(), 1);
});

test('Float witnesses order nested values and forward through number helpers', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
before : comparable -> comparable -> Bool
before x y = x < y
numeric : number -> number -> Bool
numeric x y = before x y
answer = numeric -1.25 -0.5 && numeric 1 2 && before ( 1, [ -2.0 ] ) ( 1, [ -1.0 ] ) && List.sort [ 0.5, -1.5, -2.5 ] == [ -2.5, -1.5, 0.5 ]
`);
    assert.equal(exports.answer(), 1);
});

test('polymorphic annotations enforce variable consistency in bodies and calls', async () => {
    for (const [source, token, message] of [
        ['answer = keep 1 True\nkeep : a -> a -> a\nkeep first second = first', 'True', 'Expected Int, got Bool'],
        ['answer = 0\nwrong : a -> a\nwrong value = value + 1', 'value', 'Expected Int, got a'],
        ['answer = 0\nwrong : a -> b -> a\nwrong first second = second', 'second', 'Expected a, got b'],
        ['answer = 0\nwrong : a -> a\nwrong value = 42', '42', 'Expected a, got Int'],
    ]) {
        const { error, bytes } = await compile('module Demo exposing (answer)\n' + source);
        assert.equal(error?.stage, 'Compile', source);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(('module Demo exposing (answer)\n' + source).slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }

    const exported = await compile('module Demo exposing (identity)\nidentity : a -> a\nidentity value = value');
    assert.match(exported.error?.message, /Export identity must take and return only Int/);
});

test('nested constructor patterns bind fields and fall through on a child mismatch', async () => {
    const { exports } = await instantiate(read('workbench/nested-patterns.txt'));
    assert.deepEqual(Object.keys(exports), ['foldPair']);
    assert.equal(exports.foldPair(0, 19, 23), 42);
    assert.equal(exports.foldPair(1, 19, 23), 0);

    const matrix = await instantiate(`module Demo exposing (answer)
type Item = Empty | Full Int
type Pair = Pair Item Item

answer left right =
    let
        first = if left > 0 then Full left else Empty
        second = if right > 0 then Full right else Empty
    in
    case Pair first second of
        Pair (Full x) (Full y) ->
            let
                sum n = x + y + n
            in
            sum 0
        Pair (Full _) Empty -> 12
        Pair Empty (Full _) -> 21
        Pair Empty Empty -> 22
`);
    assert.deepEqual([[19, 23], [2, 0], [0, 3], [0, 0]].map(([a, b]) => matrix.exports.answer(a, b)), [42, 12, 21, 22]);
});

test('integer patterns match signed and wide literals inside constructors and cases', async () => {
    const { exports } = await instantiate(`module Demo exposing (match, wide)

type Box = Box Int Int | Empty

match input =
    case Box input 42 of
        Box 0 n -> n
        Box (-1) n -> n + 1
        Box _ n -> n + 2
        Empty -> 0

wide =
    case 4294967295 of
        -1 -> 0
        0xFFFFFFFF -> 42
        _ -> 2
`);
    assert.deepEqual([0, -1, 21].map(exports.match), [42, 43, 44]);
    assert.equal(exports.wide(), 42);
});

test('Boolean patterns are exhaustive with exactly True and False', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    case (n > 0, Just n) of
        (False, _) -> 0
        (True, Just value) -> value + 1
        (True, Nothing) -> -1
`);
    assert.deepEqual([-1, 0, 41].map(exports.answer), [0, 0, 42]);
    const { error } = await compile('module Demo exposing (answer)\nanswer =\n    case True of\n        True -> 42');
    assert.match(error?.message, /Missing case branches: False/);
});

test('integer coverage rejects duplicate literals and requires a fallback', async () => {
    for (const [arms, message] of [
        [['42 -> 1'], /add a fallback for other integers/],
        [['42 -> 1', '0x2A -> 2', '_ -> 0'], /unreachable pattern/],
        [['_ -> 0', '42 -> 1'], /unreachable pattern/],
    ]) {
        const source = 'module Demo exposing (answer)\nanswer n =\n    case n of\n        ' + arms.join('\n        ');
        assert.match((await compile(source)).error?.message, message);
    }
});

test('nested coverage diagnoses missing combinations, unreachable arms, and invalid fields', async () => {
    const header = 'module Demo exposing (answer)\ntype Item = Empty | Full Int\ntype Pair = Pair Item Item\nanswer =\n    case Pair Empty Empty of\n';
    for (const [arms, token, message] of [
        [['Pair (Full _) _ -> 1', 'Pair _ (Full _) -> 2'], 'Pair Empty Empty', 'nested patterns do not cover every value'],
        [['Pair Empty _ -> 1', 'Pair (Full _) _ -> 2', 'Pair _ Empty -> 3'], 'Pair', 'unreachable pattern'],
        [['_ -> 1', 'Pair Empty Empty -> 2'], 'Pair', 'unreachable pattern'],
        [['Pair (Full x) (Full x) -> x', '_ -> 0'], 'x', 'Pattern name shadows'],
        [['Pair (Pair _ _) _ -> 1', '_ -> 0'], 'Pair', 'belongs to Pair, not Item'],
        [['Pair Full _ -> 1', '_ -> 0'], 'Full', 'needs a field pattern'],
        [['Pair (Full Empty) _ -> 1', '_ -> 0'], 'Empty', 'belongs to Item, not Int'],
    ]) {
        const source = header + '        ' + arms.join('\n        ');
        const { error, bytes } = await compile(source);
        assert.equal(error?.stage, 'Compile', source);
        assert.ok(error.message.includes(message), error.message);
        assert.equal(source.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('pattern aliases bind the matched value without changing coverage or cons precedence', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
type Chunk = Chunk Int

size : Chunk -> Int
size (Chunk n) = n

withChunk : Chunk -> List (Result Int Chunk)
withChunk value = [Ok value]

answer n =
    let
        (Chunk original as chunk) = Chunk n
    in
    case withChunk chunk of
        (Ok ((Chunk length) as nested)) :: _ as all ->
            let
                total k = k + original + length + size nested
            in
            case all of
                _ :: _ -> total 1
                [] -> -1

        _ -> 0
`);
    assert.equal(exports.answer(13), 40);
    assert.equal(exports.answer(0), 1);
});

test('pattern aliases preserve nested coverage and reject duplicate names', async () => {
    const header = 'module Demo exposing (answer)\n';
    for (const [body, message] of [
        ['answer =\n    case [Just 1] of\n        (Just _ as item) :: _ -> 1', 'Missing case branches'],
        ['answer =\n    case Just 1 of\n        Just _ as item -> 1\n        Just _ -> 2\n        Nothing -> 0', 'Unreachable'],
        ['answer =\n    case (1, 2) of\n        (name, _) as name -> 1', 'Pattern name shadows'],
    ]) {
        const { error } = await compile(header + body);
        assert.equal(error?.stage, 'Compile', JSON.stringify(error));
        assert.match(error.message, new RegExp(message, 'i'));
    }
});

test('tuples carry distinct field types and destructure in nested case patterns', async () => {
    const { exports } = await instantiate(read('workbench/tuples.txt'));
    assert.deepEqual(Object.keys(exports), ['scanScore']);
    assert.equal(exports.scanScore(81, 8), 42);
    assert.equal(exports.scanScore(48, 0), 1);

    const result = await instantiate(`module Demo exposing (answer)
type Item = Empty | Full (Int, Bool)

answer n =
    case inspect (n, True, 2) of
        (Full (found, flag), _, extra) -> if flag then found + extra else 0
        (Empty, _, extra) -> extra

inspect : (Int, Bool, Int) -> (Item, (Int, Int), Int)
inspect triple =
    case triple of
        (value, flag, extra) ->
            ( if value > 0 then Full (value, flag) else Empty
            , (0, 0)
            , extra
            )
`);
    assert.equal(result.exports.answer(40), 42);
    assert.equal(result.exports.answer(0), 2);
});

test('tuple diagnostics preserve type, field order, and export boundaries', async () => {
    const header = 'module Demo exposing (answer)\n';
    for (const [body, stage, message] of [
        ['answer = take (True, 1)\ntake : (Int, Bool) -> Int\ntake pair = 1', 'Compile', 'Expected (Int, Bool), got (Bool, Int)'],
        ['answer =\n    case (1, 2) of\n        (a, b, c) -> a', 'Compile', 'Tuple pattern has 3 fields; subject has type (Int, Int)'],
        ['answer =\n    case (1, 2) of\n        (a, a) -> a', 'Compile', 'Pattern name shadows'],
        ['answer = (1, 2, 3, 4)', 'Parse', 'Tuples can have only two or three elements'],
        ['answer =\n    case (1, 2, 3) of\n        (a, b, c, d) -> a', 'Parse', 'Tuples can have only two or three elements'],
        ['answer : (Int, Int, Int, Int) -> Int\nanswer input = 0', 'Parse', 'Tuples can have only two or three elements'],
        ['answer = (1, )', 'Parse', 'Expected a tuple expression'],
        ['answer : (Int, Int)\nanswer = (1, 2)', 'Compile', 'Export answer must take and return only Int'],
    ]) {
        const { error, bytes } = await compile(header + body);
        assert.equal(error?.stage, stage, body);
        assert.ok(error.message.includes(message), error.message);
        assert.deepEqual(bytes, []);
    }
});

test('records update immutably and alias constructors take fields in declaration order', async () => {
    const { exports } = await instantiate(read('workbench/records.txt'));
    assert.deepEqual(Object.keys(exports), ['score']);
    assert.equal(exports.score(20), 42);
    assert.equal(exports.score(-20), 0);
});

test('record types are structural and field access works through calls, nesting and captures', async () => {
    const source = `module Demo exposing (answer)
type alias Pair a = { second : a, first : a }
type Item = Item { inner : Pair Int, flag : Bool }

firstOf : Pair a -> a
firstOf = .first

wrap : { first : Int, second : Int } -> Item
wrap pair = Item { inner = pair, flag = True }

answer input =
    let
        addTo amount =
            { original | first = original.first + amount, second = 2 }

        original = { second = 0, first = input }

        updated = addTo 2
    in
    case wrap updated of
        Item data ->
            if firstOf (Pair False data.flag) then
                firstOf data.inner + data.inner.second + .first original + .first { first = 2 }
            else
                0
`;
    const { exports } = await instantiate(source);
    assert.equal(exports.answer(18), 42);
    assert.equal(exports.answer(10), 26);

    // Check record allocation with no core/custom constructors to turn on memory.
    const artifact = await compile(`module Demo exposing (answer)
type alias Empty = {}
ignore : {} -> Int
ignore rec = 1
answer =
    { value =
        let
            addOne n = n + 1
        in
        addOne 40
    }.value + ignore Empty
`, listCore, 'module Prelude exposing (..)', []);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.equal(instance.exports.answer(), 42);
});

test('bare record accessor callbacks use the receiver shape and infer a generic result', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
readSmall : ({ flag : Bool } -> Bool) -> Bool -> Bool
readSmall get flag = get { flag = flag }

readWide : ({ flag : Bool, after : Int, before : Int } -> a) -> Bool -> a
readWide get flag = get { flag = flag, before = 1, after = 0 }

apply : (a -> b) -> a -> b
apply get value = get value

answer n =
    (if readSmall .flag (n > 0) then 40 else 0) + (if readWide .flag (n < 10) then apply .value { value = 2 } else 0)
`);
    assert.deepEqual([-3, 5, 10].map(exports.answer), [2, 42, 40]);
});

test('alias constructor callbacks use declaration order and specialize generic aliases', async () => {
    const example = await instantiate(read('workbench/record-callbacks.txt'));
    assert.equal(example.exports.score(40), 42);

    const { exports } = await instantiate(`module Demo exposing (answer)
type alias Coordinates = { y : Int, x : Int }
type alias Box a = { item : a }
type alias Empty = {}

place : (Int -> Int -> Coordinates) -> Int -> Int
place make n =
    let
        point = make n 2
    in
    point.y * 10 + point.x

unwrap : (Int -> Box Int) -> Int -> Int
unwrap make n = (make n).item

choose : (Bool -> Box Bool) -> Empty -> Bool -> Bool
choose make empty flag = (make flag).item

answer n =
    if choose Box Empty (n > 0) then place Coordinates (unwrap Box n) else 0
`);
    assert.deepEqual([-4, 4, 7].map(exports.answer), [0, 42, 72]);
});

test('record callback diagnostics reject incompatible accessor and alias constructor types', async () => {
    for (const [signature, callback] of [
        ['Int -> Int', '.value'],
        ['{ other : Int } -> Int', '.value'],
        ['{ value : Bool } -> Int', '.value'],
        ['Int -> Pair Int', 'Pair'],
        ['Int -> Bool -> Pair Int', 'Pair'],
        ['Int -> Int -> { first : Int }', 'Pair'],
        ['Int -> Empty', 'Empty'],
    ]) {
        const source = `module Demo exposing (answer)
type alias Pair a = { second : a, first : a }
type alias Empty = {}

ignore : (${signature}) -> Int
ignore callback = 42

answer = ignore ${callback}
`;
        const { error, bytes } = await compile(source);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ signature, callback, error }));
        assert.equal(source.slice(error.offset, error.endOffset), callback, error.message);
        assert.deepEqual(bytes, []);
    }
});

test('record patterns bind selected fields by name in parameters, let, and case', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
type alias Word = { high : Int, low : Int, unused : Bool }
type Box = Box Word | Empty

pack : Word -> Box
pack { low, high } = Box (Word low high True)

answer n =
    let
        { high } = Word n 9 False
    in
    case pack (Word 2 high False) of
        Box ({ unused, low } as word) -> if unused then word.high + low else 0
        Empty -> 0
`);
    assert.equal(exports.answer(40), 42);
});

test('record patterns reject missing fields, duplicates, and non-record subjects', async () => {
    const header = 'module Demo exposing (answer)\n';
    for (const [body, message] of [
        ['answer = let { missing } = { known = 1 } in missing', /no field: missing/],
        ['answer = let { known, known } = { known = 1 } in known', /Duplicate local binding/],
        ['answer = let { known } = 1 in known', /Expected a record/],
    ]) {
        const { error } = await compile(header + body);
        assert.equal(error?.stage, 'Compile', JSON.stringify(error));
        assert.match(error.message, message);
    }
});

test('record diagnostics reject invalid fields, updates, alias uses and exports', async () => {
    const header = 'module Demo exposing (answer)\n';
    for (const [body, message, token] of [
        ['answer = { x = 1, x = 2 }.x', 'Duplicate record field: x', 'x'],
        ['answer = { x = 1 }.absent', 'Record has no field: absent', 'absent'],
        ['answer = .x 1', 'Expected a record, got Int', '1'],
        ['answer n = n.x', 'Expected a record, got Int', 'n'],
        ['answer = { missing | x = 1 }.x', 'Unknown name: missing', 'missing'],
        ['answer =\n    let r = { x = 1 } in { r | y = 2 }.x', 'Record has no field: y', 'y'],
        ['answer =\n    let r = { x = 1 } in { r | x = True }.x', 'Expected Int, got Bool', 'True'],
        ['type alias Point = { x : Int, y : Int }\nanswer = (Point 1 2 3).x', 'Point expects 2 argument(s), got 3', 'Point'],
        ['type alias Pair a = { a1 : a, a2 : a }\nanswer = (Pair 1 True).a1', 'Expected Int, got Bool', 'True'],
        ['answer = get { y = 42 }\nget : { x : Int } -> Int\nget = .x', 'Expected { x : Int }, got { y : Int }', '{ y = 42 }'],
        ['type alias Bad = { bad : Bad }\nanswer = 0', 'Recursive type alias: Bad', 'Bad'],
        ['type alias Bad = { x : Int, x : Int }\nanswer = 0', 'Duplicate record field: x', 'x'],
        ['answer : { value : Int }\nanswer = { value = 42 }', 'Export answer must take and return only Int', 'answer'],
    ]) {
        const source = header + body;
        const { error, bytes } = await compile(source);
        assert.equal(error?.stage, 'Compile', JSON.stringify({ body, error }));
        assert.ok(error.message.includes(message), error.message);
        assert.equal(source.slice(error.offset, error.endOffset), token);
        assert.deepEqual(bytes, []);
    }
});

test('lists construct and match with literals and right-associative cons', async () => {
    const { exports } = await instantiate(read('workbench/lists.txt'));
    assert.deepEqual(Object.keys(exports), ['sumThree']);
    assert.equal(exports.sumThree(12, 14, 16), 42);
    assert.equal(exports.sumThree(-12, 12, 0), 0);

    const result = await instantiate(`module Demo exposing (fromEmpty, inspect, nested, lengths)
type Item = Item Int

fromEmpty n = classify [] + n
inspect n = classify (n + 1 :: n * 2 :: [])
lengths : Int -> Int
lengths n = count [n, n] + count [True]

nested n =
    case [ [], [ (Item n, True) ] ] of
        [ [], [ (Item value, flag) ] ] -> if flag then value else 0
        _ -> 0

classify : List Int -> Int
classify items =
    case items of
        [] -> 0
        [only] -> only
        [first, second] -> first * 10 + second
        head :: _ -> head

count : List a -> Int
count items =
    case items of
        [] -> 0
        _ :: rest -> 1 + count rest
`);
    assert.equal(result.exports.fromEmpty(7), 7);
    assert.equal(result.exports.inspect(3), 46);
    assert.equal(result.exports.nested(42), 42);
    assert.equal(result.exports.lengths(42), 3);
});

test('the upstream List helpers preserve order and use qualified names', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer, singleton)

answer n =
    let
        values = List.map (\\item -> item + 1) (List.reverse [ n, 3 ])
    in
    case values of
        [ ten, one ] -> ten * 10 + one
        _ -> 0

singleton : Int -> Int
singleton n =
    let
        values = Maybe.withDefault [] (Maybe.map List.singleton (Just n))
    in
    if List.isEmpty values then 0 else List.length values
`);
    assert.equal(exports.answer(1), 42);
    assert.equal(exports.singleton(42), 1);
});

test('list operators call the trusted core target without changing literals or patterns', async () => {
    const source = `module Demo exposing (infixValue, prefixValue, literal, marker)

type Marker = Nil | Cons Int
cons value = value + 1

infixValue : Int -> Int
infixValue n = count (n :: [])
prefixValue : Int -> Int
prefixValue n = count ((::) n [])
literal : Int -> Int
literal n = count [n]
marker n =
    case Cons (cons n) of
        Cons value -> value
        Nil -> 0

count : List a -> Int
count items =
    case items of
        [] -> 0
        _ :: rest -> 1 + count rest
`;
    const modifiedCore = customList.replace('= cons', '= twice') + `
twice : a -> List a -> List a
twice head tail =
    cons head (cons head tail)
`;
    const standard = await instantiate(source);
    assert.equal(standard.exports.prefixValue(42), 1);

    const { exports } = await instantiate(source, modifiedCore);
    assert.deepEqual(Object.keys(exports), ['infixValue', 'prefixValue', 'literal', 'marker']);

    assert.equal(exports.infixValue(42), 2);
    assert.equal(exports.prefixValue(42), 2);
    assert.equal(exports.literal(42), 1);
    assert.equal(exports.marker(41), 42);
});

test('only trusted core source can declare the list operator', async () => {
    const source = 'module Demo exposing (answer)\nanswer = 42\n';
    const app = await compile(source + 'infix right 5 (::) = answer\n');
    assert.equal(app.error?.stage, 'Parse');

    const missing = await compile(read('workbench/lists.txt'), customList.replace('= cons', '= missing'));
    assert.equal(missing.error?.stage, 'Core');
    assert.match(missing.error.message, /define its target function/);

    const { exports } = await instantiate(`module Demo exposing (..)
answer =
    case 42 :: [] of
        first :: _ -> first
        [] -> 0
`);
    assert.deepEqual(Object.keys(exports), ['answer']);
    assert.equal(exports.answer(), 42);
});

test('the prelude supplies default imports without changing application offsets', async () => {
    const source = read('workbench/lists.txt');
    const disabled = preludeCore.replace('import List exposing', '-- import List exposing');
    const missing = await compile(source, listCore, disabled);
    assert.equal(missing.error?.stage, 'Compile');
    assert.match(missing.error.message, /require a List import in Prelude\.elm/);
    assert.deepEqual(missing.bytes, []);

    const unrelated = await compile(read('workbench/answer.txt'), '', disabled);
    assert.equal(unrelated.error, null);

    const unsupported = await compile(source, listCore, preludeCore.replace('import Maybe exposing (Maybe(..))', 'import Maybe exposing (..)'));
    assert.equal(unsupported.error?.stage, 'Core');
    assert.match(unsupported.error.message, /^Prelude\.elm:/);

    const invalid = 'module Demo exposing (answer)\nanswer = missing :: []';
    const padded = await compile(invalid, listCore, '\n-- Separate source file\n\n' + preludeCore);
    assert.equal(padded.error?.offset, invalid.indexOf('missing'));
    assert.equal(padded.error?.endOffset, invalid.indexOf('missing') + 'missing'.length);
});

test('Maybe and Result come from ordinary prelude imports', async () => {
    const source = read('workbench/maybe-result.txt');
    const { exports } = await instantiate(source);
    assert.deepEqual(Object.keys(exports), ['digitOr']);
    assert.equal(exports.digitOr(55, -1), 7);
    assert.equal(exports.digitOr(65, -1), -1);
    assert.equal(exports.digitOr(47, -1), -1);

    const missing = await compile(source, listCore, preludeCore.replace('import Maybe', '-- import Maybe'));
    assert.equal(missing.error?.stage, 'Compile');
    assert.match(missing.error.message, /Unknown type: Maybe/);

    const absent = await compile(source, listCore, preludeCore, coreData.filter(module => module.name !== 'Maybe'));
    assert.equal(absent.error?.stage, 'Core');
    assert.match(absent.error.message, /^Maybe\.elm: Module source was not provided/);

    const isolated = await compile(read('workbench/lists.txt'), customList.replace('Cons head tail', 'Just head'));
    assert.equal(isolated.error?.stage, 'Core');
    assert.match(isolated.error.message, /^List\.elm: .*Unknown name: Just/);
});

test('the qualified Tuple prelude runs unchanged upstream tuple helpers', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    let
        pair = Tuple.mapSecond (\\value -> value + 1) (Tuple.pair 2 n)
    in
    Tuple.first pair + Tuple.second pair
`);
    assert.equal(exports.answer(39), 42);
});

test('qualified prelude helpers run the upstream Maybe and Result bodies', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer, skipped)

choose : Int -> Result Int Int
choose n = if n < 0 then Err n else Ok n

bump offset n = n + offset

mapper : Int -> Result Int Int -> Result Int Int
mapper offset = Result.map (bump offset)

finish : Int -> Result Int Int
finish n = Ok (Maybe.withDefault 0 (Maybe.map (\\value -> value + 1) (Just n)))

never : Int -> Int
never n = never n

answer n =
    case Result.andThen finish (mapper 2 (choose n)) of
        Ok value -> value
        Err code -> code

skipped =
    case Result.map never (choose (-1)) of
        Ok value -> value
        Err code -> code
`);
    assert.deepEqual([39, -7].map(exports.answer), [42, -7]);
    assert.equal(exports.skipped(), -1);
});

test('prelude data imports work for a new module without compiler changes', async () => {
    const prelude = preludeCore + '\nimport Marker exposing (Marker(..))\n';
    const marker = { name: 'Marker', source: 'module Marker exposing (Marker(..))\ntype Marker a = Mark a\n' };
    const source = `module Demo exposing (..)
answer =
    case Mark 42 of
        Mark value -> value
`;
    const artifact = await compile(source, listCore, prelude, [...coreData, marker]);
    assert.equal(artifact.error, null, JSON.stringify(artifact.error));
    const { instance } = await WebAssembly.instantiate(Uint8Array.from(artifact.bytes));
    assert.deepEqual(Object.keys(instance.exports), ['answer']);
    assert.equal(instance.exports.answer(), 42);
});

test('list diagnostics reject mixed elements, invalid tails, and missing patterns', async () => {
    const header = 'module Demo exposing (answer)\n';
    for (const [body, stage, message] of [
        ['answer =\n    let\n        items = [1, True]\n    in\n    0', 'Compile', 'Expected List Int, got List Bool'],
        ['answer = 1 :: 2', 'Compile', 'Expected List Int, got Int'],
        ['answer =\n    case [1] of\n        [] -> 0', 'Compile', 'Missing case branches: ::'],
        ['answer =\n    case [1] of\n        [] -> 0\n        [first] -> first', 'Compile', 'nested patterns do not cover every value'],
        ['answer =\n    case [1] of\n        [] -> 0\n        head :: _ -> head\n        [first] -> first', 'Compile', 'unreachable pattern'],
        ['answer = [1, ]', 'Parse', 'Expected a list expression'],
        ['answer = 1 ::', 'Parse', 'Expected a list expression'],
        ['answer =\n    case [1] of\n        head :: -> head', 'Parse', 'Expected a list pattern'],
        ['answer : List Int\nanswer = []', 'Compile', 'Export answer must take and return only Int'],
    ]) {
        const { error, bytes } = await compile(header + body);
        assert.equal(error?.stage, stage, body);
        assert.ok(error.message.includes(message), error.message);
        assert.deepEqual(bytes, []);
    }
});

test('the private custom-value arena grows within a call and resets between calls', async () => {
    const { exports } = await instantiate(`module Demo exposing (allocateMany)
type Item = Item Int Int Int

allocateMany batches size =
    let
        batch : Int -> Int
        batch i =
            if i <= 0 then
                0
            else
                case Item i 0 0 of
                    Item value _ _ -> value + batch (i - 1)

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
        ['answer =\n    case 42 of\n        Add _ -> 0', 'Compile', 'Add', 'belongs to Adjustment, not Int'],
        ['answer : Int\nanswer = Add 42', 'Compile', 'Add 42', 'Expected Int, got Adjustment'],
        ['answer =\n    case NoChange of\n    NoChange -> 0', 'Parse', 'NoChange', 'Indent a pattern'],
        ['answer =\n    case NoChange of\n        NoChange ->\n        42', 'Parse', '42', 'Indent the branch expression'],
        ['type Wider = WithFields Int Missing\nanswer = 0', 'Compile', 'Missing', 'Unknown type: Missing'],
        ['type Tree = Leaf | Branch Int Tree Tree\nanswer = Branch 9 Leaf 42', 'Compile', '42', 'Expected Tree, got Int'],
        ['type Tree = Leaf | Branch Int Tree Tree\nanswer = Branch 9 Leaf Leaf Leaf', 'Compile', 'Branch', 'expects 3 argument(s), got 4'],
        ['type Tree = Leaf | Branch Int Tree Tree\nanswer =\n    case Leaf of\n        Leaf -> 0\n        Branch _ child -> 1', 'Compile', 'Branch', 'needs 3 field patterns'],
        ['type Tree = Leaf | Branch Int Tree Tree\nanswer =\n    case Leaf of\n        Leaf -> 0\n        Branch field field _ -> 1', 'Compile', 'field', 'Pattern name shadows'],
        ['type Tree = Leaf\nanswer =\n    let\n        use : Tree -> Int\n        use current = 42\n    in\n    use 17', 'Compile', '17', 'Expected Tree, got Int'],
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
        ['answer : Int\nanswer = (1 < 2)', '(1 < 2)', 'Expected Int, got Bool'],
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

test('local functions infer non-Int parameters through dependency-ordered let values', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    let
        score char =
            let
                total = code + n
                code = Char.toCode char
            in
            total
    in
    score '*'
`);
    assert.equal(exports.answer(0), 42);
    assert.equal(exports.answer(1), 43);
});

test('local recursion infers nested patterns and preserves the enclosing callback state type', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
type Part = Byte Int | Nested Chunk
type Chunk = Chunk (List Part)

fold : (Int -> state -> state) -> state -> List (List Part) -> state
fold add initial items =
    let
        walk lists state =
            case lists of
                [] -> state
                [] :: rest -> walk rest state
                ((Byte n) :: parts) :: rest -> walk (parts :: rest) (add n state)
                ((Nested (Chunk child)) :: parts) :: rest -> walk (child :: parts :: rest) state
    in
    walk items initial

digits n total = total * 10 + n
positive n valid = n > 0 && valid

answer n =
    let
        parts = [ [], [ Byte n, Nested (Chunk [ Byte 2 ]) ] ]
    in
    if fold positive True parts then fold digits 0 parts else -1
`);
    assert.deepEqual([4, 8, 0].map(exports.answer), [42, 82, -1]);
});

test('an inferred recursive helper can preserve different input error types at separate calls', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

numeric : Int -> List (Result Int Int)
numeric n = if n < 0 then [ Err n ] else [ Ok n, Ok 2 ]

message : List (Result String Int)
message = [ Ok 5, Err "failure" ]

answer n =
    let
        collect items total =
            case items of
                [] -> Ok total
                Ok value :: rest -> collect rest (total + value)
                Err code :: _ -> Err code

        number =
            case collect (numeric n) 0 of
                Ok total -> total
                Err code -> code

        width =
            case collect message 0 of
                Ok total -> total
                Err code -> String.length code
    in
    number * 10 + width
`);
    assert.deepEqual([1, -1].map(exports.answer), [37, -3]);
});

test('local recursive inference does not specialize captured rigid type variables', async () => {
    const { error } = await compile(`module Demo exposing (answer)
fold : (Int -> state -> state) -> state -> Int -> state
fold add initial count =
    let
        walk n state =
            if n == 0 then add n state else walk (n - 1) 42
    in
    walk count initial
answer = 0
`);
    assert.equal(error?.stage, 'Compile');
    assert.match(error.message, /Recursive local function needs a type annotation: walk/);
});

test('rejects arity errors, underconstrained recursion, and out-of-scope local calls with a source span', async () => {
    const header = 'module Demo exposing (..)\n';
    for (const [body, startOf, token, message] of [
        ['answer = let helper a b = a + b in helper 1 2 3', 'helper 1', 'helper', 'expects 2 argument(s), got 3'],
        ['answer : Int\nanswer = let helper a = a + 0 in helper', 'let helper a = a + 0 in helper', 'let helper a = a + 0 in helper', 'Expected Int, got (Int -> Int)'],
        ['answer = let helper a = helper a in 0', 'helper a in', 'helper', 'Recursive local function needs a type annotation'],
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

test('a sibling call resolves closed record layouts for an unannotated local helper', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)
answer n =
    let
        best left right =
            if left.detail.score > right.detail.score then left else right

        choose k =
            if k == 0 then
                { detail = { score = 1, bonus = 7 }, label = "base" }
            else
                best { detail = { score = k, bonus = 41 }, label = "chosen" } (choose (k - 1))
    in
    (choose n).detail.bonus + 1
`);
    assert.deepEqual([0, 1, 2, 4].map(exports.answer), [8, 8, 42, 42]);
    const { error } = await compile('module Demo exposing (answer)\nanswer = let score value = value.score in score { other = 1 }');
    assert.equal(error?.stage, 'Compile');
});

test('local annotations share rigid type variables from their enclosing function', async () => {
    const { exports } = await instantiate(`module Demo exposing (answer)

wrap : a -> a
wrap original =
    let
        state : { value : a }
        state = { value = original }

        unwrap : { value : a } -> a
        unwrap item = item.value
    in
    unwrap state

answer n = if wrap True then wrap n + 2 else 0
`);
    assert.equal(exports.answer(40), 42);
    const { error } = await compile(`module Demo exposing (answer)
bad : a -> a
bad input =
    let
        value : a
        value = 42
    in
    value
answer = 0
`);
    assert.match(error?.message, /Expected a, got Int/);
});

test('validates local signatures and rejects mutual recursion', async () => {
    const header = 'module Demo exposing (..)\n';
    const declaration = lines => header + 'answer =\n    let\n        ' + lines.join('\n        ') + '\n    in\n    0';
    for (const [lines, location, token, message] of [
        [['helper : Int -> Int'], 'helper :', 'helper', 'local annotation has no definition'],
        [['helper : Int -> Int', 'helper : Int -> Int', 'helper x = x'], 'helper :', 'helper', 'Duplicate local annotation'],
        [['helper : Int -> Int -> Int', 'helper x = x'], 'x\n', 'x', 'Expected (Int -> Int), got Int'],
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

    const unknown = await compile(declaration(['helper : Int -> Missing', 'helper x = x']));
    assert.equal(unknown.error?.stage, 'Compile');
    assert.match(unknown.error.message, /Unknown type: Missing/);
});

test('reports parse errors with an offset and resolution errors by name', async () => {
    const header = 'module Demo exposing (..)\n';
    for (const [line, stage, message] of [
        ['answer = 2 +', 'Parse', 'expression after the operator'],
        ['answer = 9007199254740992', 'Parse', 'exact range'],
        ['answer = -9007199254740992', 'Parse', 'exact range'],
        ['answer : Missing\nanswer = 42', 'Compile', 'Unknown type: Missing'],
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
