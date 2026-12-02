import assert from 'node:assert/strict';
import { elmTokens } from '../../src/script/playground/elm-highlight.js';

const source = "module Demo exposing (..)\nif' ifx IntList = {- outer {- nested -} still comment -}\n\tif n <= 42 then True else False -- <&>\n{- unfinished";
const tokens = [...elmTokens(source)];
assert.equal(tokens.map(([, text]) => text).join(''), source);
assert.deepEqual(tokens.filter(([kind]) => kind), [
    ['keyword', 'module'],
    ['constructor', 'Demo'],
    ['keyword', 'exposing'],
    ['operator', '.'],
    ['operator', '.'],
    ['constructor', 'IntList'],
    ['operator', '='],
    ['comment', '{- outer {- nested -} still comment -}'],
    ['keyword', 'if'],
    ['operator', '<='],
    ['number', '42'],
    ['keyword', 'then'],
    ['constructor', 'True'],
    ['keyword', 'else'],
    ['constructor', 'False'],
    ['comment', '-- <&>'],
    ['comment', '{- unfinished'],
]);
