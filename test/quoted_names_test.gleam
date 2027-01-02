//// Reads and calls of a['some name'], which are compiled like those of a.name
//// where the text can't be an index or a private name. The answers are Node's.

import arc/engine.{Returned}

const reads =
  "
var out = [];
function t(f) { try { return String(f()) } catch (e) { return e.name + ': ' + e.message } }
var o = { 'some-name': 1, '#x': 2, '0': 'zero', '01': 'one', '': 'empty', '-1': 'less', 'é': 3, get 'a b'() { return this.y }, y: 4, 'f g'(v) { return this.y + v }, '#f'() { return this.y }, 1e21: 5, '1e+21': 6 };
out.push([o['some-name'], o['#x'], o['0'], o['01'], o[''], o['-1'], o['é'], o['a b'], o['1e+21'], o['nope']].join());
out.push([o['f g'](1), o['#f'](), o?.['f g'](2), o?.['some-name'], null?.['x'], o['f g']?.(3), (o['f g'])(4)].join());
out.push(t(() => o['no-such']()).split(':')[0], t(() => o['#no']()).split(':')[0], t(() => undefined['some-name']), t(() => null['f g'](1)), t(() => o['nope']['deep']));
class P { #x = 1; static has(p) { return #x in p && p['#x'] === undefined } } out.push(P.has(new P));
out.push([[1, 2]['length'], [1, 2]['1'], 'abc'['length'], 'abc'['2'], 'abc'['toUpperCase'](), (5)['toFixed'](1)].join());
var u = new Uint8Array([7, 8]); Object.prototype['-0'] = 'inherited'; Object.prototype['Infinity'] = 'inherited'; Object.prototype['k-k'] = 'inherited';
out.push([u['0'], u['-0'], u['Infinity'], u['1.5'], u['k-k'], u['length'], u['-1']].join()); delete Object.prototype['-0']; delete Object.prototype.Infinity; delete Object.prototype['k-k'];
var seen = []; var p = new Proxy({}, { get(_, k) { seen.push(k); return (...a) => a.length } });
out.push(p['x y'](1, 2), p['#z'](), p['5'](3)); p['x y']; p['0']; out.push(seen.join());
out.push((function () { return arguments['length'] + arguments['0'] })(3, 4), { __proto__: { z: 9 } }['__proto__'].z, (function (a) { return Math['max']['apply'](null, arguments) })(3, 8, 5));
class B { 'm m'() { return 'base' } get 'g g'() { return this.v } } class D extends B { constructor() { super(); this.v = 6 } 'm m'() { return super['m m']() + super['g g'] } } out.push(new D()['m m']());
for (var i = 0, s = 0; i < 300; i++) { var q = i % 3 ? { 'a-b': i } : { z: 1, 'a-b': 2 }; s += q['a-b']; q['a-b'] += 1; q['a-b']++; s += q['a-b'] } out.push(s);
out.join('\\n')
"

pub fn quoted_names_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), reads)
  assert engine.inspect(eng, value)
    == "'"
    <> "1,2,zero,one,empty,less,3,4,6,\\n"
    <> "5,4,6,1,,7,8\\n"
    <> "TypeError\\n"
    <> "TypeError\\n"
    <> "TypeError: Cannot read properties of undefined (reading \\'some-name\\')\\n"
    <> "TypeError: Cannot read properties of null (reading \\'f g\\')\\n"
    <> "TypeError: Cannot read properties of undefined (reading \\'deep\\')\\n"
    <> "true\\n"
    <> "2,2,3,c,ABC,5.0\\n"
    <> "7,,,,inherited,2,\\n"
    <> "2\\n"
    <> "0\\n"
    <> "1\\n"
    <> "x y,#z,5,x y,0\\n"
    <> "5\\n"
    <> "9\\n"
    <> "8\\n"
    <> "base6\\n"
    <> "61000'"
}
