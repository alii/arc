//// Comparing with a constant of one character, in every form the interpreter has for it

import arc/engine.{Returned}

const program =
  "
// what is compared with a character, and how each use of it is compiled
const values = ['', 'a', 'b', 'm', 'z', 'ab', 'ma', 'é', 'ÿ', '\\u0100', '😀', 'm'.concat('').slice(0, 1), ('x' + 'm')[1], '1', '9', ' ', '\\n', 0, 1, 9, 109, -0, NaN, 1.5, null, undefined, true, false, 9n, 109n, { valueOf: () => 'm' }, { toString: () => 'n' }, [1], ['m'], [], new String('m'), Symbol.iterator, new Date(5)];
const name = v => typeof v === 'symbol' ? 'symbol' : typeof v === 'object' && v ? 'object' : typeof v + String(v).replace('\\n', 'nl');
const out = [];
const say = (v, f) => { let r; try { r = f(v) } catch (e) { r = e.name } return r === true ? 1 : r === false ? 0 : r };
const uses = [
  x => x < 'm', x => x <= 'm', x => x > 'm', x => x >= 'm', x => x === 'm', x => x !== 'm', x => x == 'm', x => x != 'm',
  x => { if (x < 'm') return 1; return 0 }, x => { if (x <= 'm') return 1; return 0 }, x => { if (x > 'm') return 1; return 0 }, x => { if (x >= 'm') return 1; return 0 },
  x => { if (x === 'm') return 1; return 0 }, x => { if (x !== 'm') return 1; return 0 }, x => { if (x == 'm') return 1; return 0 }, x => { if (x != 'm') return 1; return 0 },
  x => 'm' < x, x => 'm' >= x, x => 'm' === x, x => 'm' == x,
  x => { const o = { x }; if (o.x < '9') return 1; return 0 }, x => { const o = { x }; return o.x >= '1' && o.x <= '9' }, x => { const o = { x }; if (o.x === '9') return 1; return 0 }, x => [x][0] == '9', x => [x][0] != '9',
  x => { switch (x) { case 'a': return 'A'; case 'm': return 'M'; case 'é': return 'E'; case ' ': return 'S'; default: return 'D' } },
  x => { let n = 0; for (const c of [x, x]) if ((c >= 'a' && c <= 'z') || c === '_') n++; return n },
  x => x === 'é', x => x < 'é', x => x === '\\u0000', x => x >= '\\u007f'];
for (const v of values) { let line; for (let i = 0; i < 40; i++) line = uses.map(f => say(v, f)).join(''); out.push(name(v) + ' ' + line) }
const early = [() => { if (later === 'm') return 1; let later }, () => { if (later < 'm') return 1; let later }, () => { return later == 'm'; let later }, () => { return later >= 'm'; let later }, () => { if (later == 'm') return 1; let later }];
for (let i = 0; i < 40; i++) early.map(f => say(0, f));
out.push(early.map(f => say(0, f)).join(' '));
out.join('\\n')
"

pub fn comparing_with_one_character_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), program)
  assert engine.inspect(eng, value)
    == "'"
    <> "string 1100010111000101010010001D00100\\n"
    <> "stringa 1100010111000101010000001A20100\\n"
    <> "stringb 1100010111000101010000001D20100\\n"
    <> "stringm 0101101001011010011100001M20100\\n"
    <> "stringz 0011010100110101100000001D20100\\n"
    <> "stringab 1100010111000101010000001D20100\\n"
    <> "stringma 0011010100110101100000001D20100\\n"
    <> "stringé 0011010100110101100000001E01001\\n"
    <> "stringÿ 0011010100110101100000001D00001\\n"
    <> "stringĀ 0011010100110101100000001D00001\\n"
    <> "string😀 0011010100110101100000001D00001\\n"
    <> "stringm 0101101001011010011100001M20100\\n"
    <> "stringm 0101101001011010011100001M20100\\n"
    <> "string1 1100010111000101010011001D00100\\n"
    <> "string9 1100010111000101010001110D00100\\n"
    <> "string  1100010111000101010010001S00100\\n"
    <> "stringnl 1100010111000101010010001D00100\\n"
    <> "number0 0000010100000101000010001D00000\\n"
    <> "number1 0000010100000101000011001D00000\\n"
    <> "number9 0000010100000101000001010D00000\\n"
    <> "number109 0000010100000101000000001D00000\\n"
    <> "number0 0000010100000101000010001D00000\\n"
    <> "numberNaN 0000010100000101000000001D00000\\n"
    <> "number1.5 0000010100000101000011001D00000\\n"
    <> "objectnull 0000010100000101000010001D00000\\n"
    <> "undefinedundefined 0000010100000101000000001D00000\\n"
    <> "booleantrue 0000010100000101000011001D00000\\n"
    <> "booleanfalse 0000010100000101000010001D00000\\n"
    <> "bigint9 0000010100000101000001010D00000\\n"
    <> "bigint109 0000010100000101000000001D00000\\n"
    <> "object 0101011001010110010100001D20100\\n"
    <> "object 0011010100110101100000001D20100\\n"
    <> "object 1100010111000101010011001D00100\\n"
    <> "object 0101011001010110010100001D20100\\n"
    <> "object 1100010111000101010010001D00100\\n"
    <> "object 0101011001010110010100001D20100\\n"
    <> "symbol TypeErrorTypeErrorTypeErrorTypeError0101TypeErrorTypeErrorTypeErrorTypeError0101TypeErrorTypeError00TypeErrorTypeError001DTypeError0TypeError0TypeError\\n"
    <> "object 0000010100000101000011001D00000\\n"
    <> "ReferenceError ReferenceError ReferenceError ReferenceError ReferenceError"
    <> "'"
}
