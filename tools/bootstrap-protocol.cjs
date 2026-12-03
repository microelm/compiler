'use strict';

// Offsets and lengths on the request side count UTF-16 code units, not scalars.
function encodeRequest(core, libraries, entry, bootstrap = false) {
    const text = value => `${value.length}:${value}`;
    const modules = entries => `${entries.length}:` + entries.map(({ name, source }) => text(name) + text(source)).join('');
    return (bootstrap ? '1:1:' : '1:0:') + text(core.prelude) + modules(core.modules) + modules(libraries) + text(entry);
}

function decodeResponse(bytes) {
    if (bytes[0] === 0) return { bytes: bytes.subarray(1), error: null };
    if (bytes[0] === 2 && bytes.length === 1) throw new Error('Invalid bootstrap request');
    if (bytes[0] !== 1) throw new Error('Unknown bootstrap response');

    let cursor = 1;
    function uint32() {
        let value = 0;
        for (let shift = 0; shift <= 28; shift += 7) {
            if (cursor >= bytes.length) throw new Error('Truncated bootstrap response');
            const byte = bytes[cursor++];
            value += (byte & 127) * 2 ** shift;
            if (byte < 128 && value <= 0xffffffff) return value;
        }
        throw new Error('Invalid bootstrap response length');
    }
    function text() {
        const length = uint32();
        if (length > bytes.length - cursor) throw new Error('Truncated bootstrap response');
        const start = cursor;
        cursor += length;
        return new TextDecoder('utf-8', { fatal: true }).decode(bytes.subarray(start, cursor));
    }
    function offset() {
        const index = uint32();
        return index === 0 ? null : index - 1;
    }
    const error = { stage: text(), offset: offset(), endOffset: offset(), message: text() };
    if (cursor !== bytes.length) throw new Error('Trailing bootstrap response data');
    return { bytes: new Uint8Array(), error };
}

module.exports = { encodeRequest, decodeResponse };
