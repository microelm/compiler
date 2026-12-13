'use strict';

const fs = require('node:fs');
const path = require('node:path');

const read = file => fs.readFileSync(path.resolve(__dirname, '..', file), 'utf8');
const modules = (root, names) => names.map(name => ({ name, source: read(`${root}/${name.replaceAll('.', '/')}.elm`) }));
const core = {
    prelude: read('src/core/Prelude.elm'),
    modules: modules('src/core', ['Basics', 'Bitwise', 'Bytes', 'Bytes.Encode', 'Bytes.Decode', 'Char', 'Elm.JsArray', 'List', 'Maybe', 'Result', 'Set', 'String', 'Tuple']),
};

function request(Elm, port, input, response = 'compiled') {
    return new Promise(resolve => {
        const worker = Elm.MicroElm.Workbench.init({ flags: core });
        worker.ports[response].subscribe(resolve);
        worker.ports[port].send(input);
    });
}

module.exports = { read, modules, core, request };
