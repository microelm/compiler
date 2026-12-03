// Generate the single-code-point ranges for Char.toLower from pinned JS casing data.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';

assert.equal(process.versions.unicode, '16.0', 'Use Node with Unicode 16.0 (the pinned development shell)');

const mappings = [];
for (let point = 0; point <= 0x10ffff; point++) {
    const char = String.fromCodePoint(point);
    const lower = char.toLowerCase();
    if (lower === char) continue;
    if (point === 0x0130) {
        assert.equal(lower, 'i\u0307'); // The runtime handles this expansion separately.
        continue;
    }
    assert.equal(Array.from(lower).length, 1);
    mappings.push({ point, delta: lower.codePointAt(0) - point });
}

const hex = n => `0x${n.toString(16).toUpperCase().padStart(n > 0xffff ? 8 : 4, '0')}`;
const ranges = [];
for (let i = 0; i < mappings.length;) {
    const { point: first, delta } = mappings[i++];
    const stride = mappings[i]?.delta === delta && mappings[i].point - first === 2 ? 2 : 1;
    let last = first;
    while (mappings[i]?.delta === delta && mappings[i].point === last + stride) {
        last = mappings[i++].point;
    }
    ranges.push(`range ${hex(first)} ${hex(last)} ${stride} ${delta < 0 ? `(${delta})` : delta}`);
}

const generated = `lowercaseRanges : List LowercaseRange
lowercaseRanges =
    let
        range : Int -> Int -> Int -> Int -> LowercaseRange
        range first last stride delta =
            { first = first, last = last, stride = stride, delta = delta }
    in
    [ ${ranges.join('\n    , ')}
    ]\n`;

if (process.argv.includes('--check')) {
    const source = readFileSync(new URL('../src/MicroElm/CustomRuntime.elm', import.meta.url), 'utf8');
    assert.equal(source.match(/^lowercaseRanges :[^]*?^    \]\n/m)?.[0], generated);
} else {
    process.stdout.write(generated);
}
