const keywords = new Set('module exposing import as port type alias if then else let in case of'.split(' '));

export function* elmTokens(source) {
    // Match whole identifiers so keyword prefixes and trailing apostrophes stay intact.
    const tokens = /--[^\r\n]*|\{-|[a-zA-Z_][\w']*|0x[\da-fA-F]+|\d+(?:\.\d+)?(?:[eE][+-]?\d+)?|->|==|\/=|<=|>=|\/\/|\+\+|::|&&|\|\||\|[>=.]|<\||<<|>>|[=:+*<>|.^\/-]/g;
    const commentDelimiters = /\{-|-\}/g;
    let end = 0;
    for (let match; (match = tokens.exec(source));) {
        const { index } = match;
        const word = match[0];
        let kind;
        if (word === '{-') {
            commentDelimiters.lastIndex = tokens.lastIndex;
            let depth = 1;
            for (let delimiter; depth && (delimiter = commentDelimiters.exec(source));) {
                depth += delimiter[0] === '{-' ? 1 : -1;
            }
            tokens.lastIndex = depth ? source.length : commentDelimiters.lastIndex;
            kind = 'comment';
        } else if (word.startsWith('--')) {
            kind = 'comment';
        } else if (keywords.has(word)) {
            kind = 'keyword';
        } else if (/^[A-Z]/.test(word)) {
            kind = 'constructor';
        } else if (/^\d/.test(word)) {
            kind = 'number';
        } else if (!/^[a-z_]/.test(word)) {
            kind = 'operator';
        }
        if (!kind) continue;
        if (end < index) yield [null, source.slice(end, index)];
        end = tokens.lastIndex;
        yield [kind, source.slice(index, end)];
    }
    if (end < source.length) yield [null, source.slice(end)];
}

export function highlightElm(source, mirror) {
    const fragment = document.createDocumentFragment();
    for (const [kind, text] of elmTokens(source)) {
        if (kind) {
            const span = document.createElement('span');
            span.className = `elm-${kind}`;
            span.textContent = text;
            fragment.append(span);
        } else {
            fragment.append(text);
        }
    }
    // Preserve the last empty line so both layers scroll to the same height.
    if (source.endsWith('\n')) fragment.append(' ');
    mirror.replaceChildren(fragment);
}
