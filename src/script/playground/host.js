// Optional host adapter. Each call owns one arena lifetime and returns a copy.
export function invoke(wasm, signature, args) {
    wasm.__microelm_reset?.();
    const lanes = [];
    for (const [index, type] of signature.inputs.entries()) {
        const value = args[index];
        if (type === 'String') {
            const pointer = wasm.__microelm_alloc(value.length * 2);
            const view = new DataView(wasm.memory.buffer);
            for (let i = 0; i < value.length; i++) view.setUint16(pointer + 2 * i, value.charCodeAt(i), true);
            lanes.push(pointer, value.length);
        } else if (type === 'Bytes') {
            const pointer = wasm.__microelm_alloc(value.length);
            new Uint8Array(wasm.memory.buffer, pointer, value.length).set(value);
            lanes.push(pointer, value.length);
        } else if (type !== '()') {
            lanes.push(value);
        }
    }
    const result = wasm[signature.name](...lanes);
    if (signature.result === 'Bool') return Boolean(result);
    if (signature.result === 'Bytes') return new Uint8Array(wasm.memory.buffer, ...result).slice();
    if (signature.result !== 'String') return result;
    // Reacquire after possible memory.grow. Preserve lone surrogates and BOMs.
    const [pointer, length] = result;
    const view = new DataView(wasm.memory.buffer, pointer, length * 2);
    let text = '';
    for (let i = 0; i < length; i++) text += String.fromCharCode(view.getUint16(2 * i, true));
    return text;
}
