//// Object.assign, rest patterns and the lists of an object's own properties do all
//// of a plain object at once. Each must agree with the same thing written out

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

const sources =
  "
  const sym = Symbol('s'), log = [];
  class K { constructor() { this.x = 1; this.y = 2 } get z() { return 3 } }
  const numbered = (n, name, o = {}) => { for (let i = 0; i < n; i++) o[name + i * 7 % n] = i; return o };
  const hide = (o, k) => Object.defineProperty(o, k, { enumerable: false });
  const queue = [1, 2, 3, 4]; queue.shift();
  const sparse = [, 1]; sparse[3000000] = 2; sparse.name = 'n';
  const deleted = { a: 1, b: 2, c: 3 }; delete deleted.b; deleted.b = 4;
  const sources = () => [{}, { a: 1 }, { b: 2, a: 1, 7: 7, 1: 1 }, new K, { a: 1, get g() { log.push('g'); return 'got' }, b: 2 },
    hide({ a: 1, h: 2 }, 'h'), hide({ a: 1, 5: 2 }, 5), deleted, { [sym]: 1, a: 2 }, JSON.parse('{\"__proto__\": 1, \"a\": 2}'),
    numbered(40, ''), numbered(64, 'k'), numbered(65, 'k'), numbered(90, '', { a: 1 }), Object.freeze(numbered(90, '')),
    Object.freeze({ f: 1, 3: 3 }), hide(numbered(90, 'k'), 'k8'), [1, 2], [1, , 3], queue, sparse, hide([1, 2, 3], 1),
    Object.freeze([1, 2]), Object.create({ up: 1 }, { own: { value: 1, enumerable: true } }), 'str', 5, null, undefined,
    function () {}, new Map([[1, 2]]), new Uint8Array(2), (function () { return arguments })(1, 2),
    new Proxy({ p: 1, q: 2 }, { ownKeys(t) { log.push('keys'); return Reflect.ownKeys(t) }, get(t, k) { log.push(String(k)); return t[k] } })];
  const show = o => o == null ? String(o) : Reflect.ownKeys(o).map(k => { const d = Reflect.getOwnPropertyDescriptor(o, k);
    return String(k) + '=' + ('value' in d ? String(d.value) : 'accessor') + (d.writable ? 'w' : '') + (d.enumerable ? 'e' : '') + (d.configurable ? 'c' : '') }).join();
  const attempt = f => { log.length = 0; let r; try { r = show(f()) } catch (e) { r = e.name } return r + '|' + log.join() };
  const wrong = [], same = (name, a, b) => { const x = attempt(a), y = attempt(b); if (x !== y) wrong.push(name + ': ' + x + ' not ' + y) };
  const each = (from, f) => { if (from != null) { from = Object(from); for (const k of Reflect.ownKeys(from))
    if ((Reflect.getOwnPropertyDescriptor(from, k) || {}).enumerable) f(k, from[k]) } };
"

pub fn assign_agrees_with_setting_each_test() {
  assert run(sources <> "
  const up = Object.create({ set a(v) { log.push('set ' + v) }, get b() { return 1 } });
  const targets = () => [{}, { a: 0, z: 1, 7: 0 }, new K, Object.create(up), Object.create(Object.freeze({ b: 1, k3: 1, 1: 1 })),
    numbered(63, 'k'), [9, 9, 9], Object.freeze({ a: 1 }), Object.preventExtensions({ a: 1 }), function () {},
    Object.defineProperty({ b: 1 }, 'a', { value: 1, configurable: true }), hide({ a: 1, b: 1 }, 'a'), K.prototype, new Uint8Array(3)];
  for (let round = 0; round < 2; round++) for (let s = 0; s < sources().length; s++) for (let t = 0; t < targets().length; t++)
    same(round + ' ' + s + ' ' + t, () => Object.assign(targets()[t], sources()[s]), () => {
      const target = targets()[t];
      each(sources()[s], (k, v) => { if (!Reflect.set(target, k, v, target)) throw new TypeError });
      return target;
    });
  Object.defineProperty(Object.prototype, 'x', { set(v) { log.push('x ' + v) }, configurable: true });
  same('setter added', () => Object.assign({}, new K), () => { const o = {}; o.x = 1; o.y = 2; return o });
  delete Object.prototype.x;
  wrong.join() + show(Object.assign({ a: 1 }, { b: 2 }, null, [3]))") == "'0=3wec,a=1wec,b=2wec'"
}

pub fn a_rest_pattern_agrees_with_a_copy_without_some_test() {
  assert run(sources <> "
  for (let round = 0; round < 2; round++) for (let s = 0; s < sources().length; s++) {
    const rest = (...without) => () => {
      const o = {}, from = sources()[s]; if (from == null) throw new TypeError;
      for (const k of without) from[k];
      each(from, (k, v) => { if (!without.includes(k)) Object.defineProperty(o, k, { value: v, writable: true, enumerable: true, configurable: true }) });
      return o;
    };
    if (s === sources().length - 1) break;
    same('a ' + s, () => { const { a, ...r } = sources()[s]; return r }, rest('a'));
    same('k3 7 ' + s, () => { const { k3, 7: seven, ...r } = sources()[s]; return r }, rest('k3', '7'));
    same('none ' + s, () => { const { ...r } = sources()[s]; return r }, rest());
  }
  const { a, [sym]: b, ...r } = { a: 1, [sym]: 2, c: 3 };
  wrong.join() + show(r)") == "'c=3wec'"
}

pub fn names_and_values_agree_with_the_descriptors_test() {
  assert run(sources <> "
  const listed = (o, f) => { const r = []; each(o, (k, v) => { if (typeof k === 'string') r.push(f(k, v)) }); return r };
  const proxy = sources().length - 1;
  for (let s = 0; s < sources().length; s++) {
    if (sources()[s] == null) continue;
    same('entries ' + s, () => Object.entries(sources()[s]).map(String), () => listed(sources()[s], (k, v) => k + ',' + v));
    same('values ' + s, () => Object.values(sources()[s]), () => listed(sources()[s], (k, v) => v));
    if (s === proxy || s === 4) continue; // these log what reading a value does
    same('keys ' + s, () => Object.keys(sources()[s]), () => listed(sources()[s], k => k));
    same('for in ' + s, () => { const r = []; for (const k in sources()[s]) r.push(k); return r },
      () => { const from = Object(sources()[s]), r = listed(from, k => k); if ('up' in from) r.push('up'); return r });
  }
  const o = { b: 1, get a() { log.push('read') }, 3: 1, 1: 1 }; log.length = 0;
  wrong.join() + Object.keys(o) + log.length") == "'1,3,b,a0'"
}

// the answers are node's
pub fn a_descriptor_is_read_the_same_wherever_its_fields_are_test() {
  assert run(
      "
  const log = [], f = () => 1, g = () => 2;
  const show = (o, k) => { const d = Object.getOwnPropertyDescriptor(o, k); return d ? Object.keys(d).map(n => n[0] + (d[n] === f ? 'f' : d[n] === g ? 'g' : d[n] === undefined ? 'u' : Number(d[n]))).join('') : 'none' };
  const on = (o, desc) => { try { return show(Object.defineProperty(o, 'k', desc), 'k') } catch (e) { return e.name } };
  const noting = d => Object.defineProperties({}, Object.fromEntries(Object.keys(d).map(k => [k, { get() { log.push(k); return d[k] } }])));
  class D { constructor() { this.value = 1; this.writable = 1 } get enumerable() { return true } }
  const big = {}; for (let i = 0; i < 70; i++) big['b' + i] = i; big.value = 5;
  const descs = () => [{}, { value: 1 }, { value: undefined }, { writable: 'x', value: 2, enumerable: 0, configurable: 1 }, { get: f }, { set: g, get: undefined },
    { get: f, set: g, enumerable: true }, { get: 1 }, { set: null }, { get: f, value: 1 }, { set: undefined, writable: undefined }, { value: 1, get: 1 },
    Object.create({ value: 3, enumerable: 1 }), Object.assign(Object.create({ get: f }), { value: 3 }), Object.create(null), new D, big, Object.freeze({ value: 4 }),
    Object.defineProperty({ value: 1 }, 'writable', { value: 1 }), Object.assign([], { value: 6 }), Object.assign(() => 1, { get: g }),
    noting({ set: g, get: f, configurable: 1, enumerable: 0 }), noting({ writable: 1, set: 1, value: 1, get: f }),
    new Proxy({ value: 7 }, { has(t, k) { log.push('has ' + k); return k in t }, get(t, k) { log.push('get ' + k); return t[k] } }), 1, null, 'value', undefined];
  const all = descs().map(d => on({}, d)).join() + '|' + descs().map(d => on({ k: 1 }, d)).join() + '|' + descs().map(d => on(Object.defineProperty({}, 'k', { value: 1 }), d)).join();
  Object.prototype.get = f; const inherited = [on({}, { enumerable: 1 }), on({}, { value: 1 }), on({}, Object.create(null))].join(); delete Object.prototype.get;
  Object.defineProperty(Object.prototype, 'writable', { get() { log.push('up'); return 1 }, configurable: true });
  const up = on({}, { value: 1 }); delete Object.prototype.writable;
  [...all.split('|'), inherited, up, log.length, log.slice(0, 31).join(' '), log[log.length - 1]].join('|').replaceAll('TypeError', 'E')",
    )
    == "'"
    <> "vuw0e0c0,v1w0e0c0,vuw0e0c0,v2w1e0c1,gfsue0c0,gusge0c0,gfsge1c0,E,E,E,E,E,v3w0e1c0,E"
    <> ",vuw0e0c0,v1w1e1c0,v5w0e0c0,v4w0e0c0,v1w1e0c0,v6w0e0c0,ggsue0c0,gfsge0c1,E,v7w0e0c0"
    <> ",E,E,E,E|"
    <> "v1w1e1c1,v1w1e1c1,vuw1e1c1,v2w1e0c1,gfsue1c1,gusge1c1,gfsge1c1,E,E,E,E,E,v3w1e1c1,E"
    <> ",v1w1e1c1,v1w1e1c1,v5w1e1c1,v4w1e1c1,v1w1e1c1,v6w1e1c1,ggsue1c1,gfsge0c1,E,v7w1e1c1"
    <> ",E,E,E,E|"
    <> "v1w0e0c0,v1w0e0c0,E,E,E,E,E,E,E,E,E,E,E,E,v1w0e0c0,E,E,E,E,E,E,E,E,E,E,E,E,E|"
    <> "gfsue1c0,E,vuw0e0c0|"
    <> "v1w1e0c0|"
    <> "46|"
    <> "enumerable configurable get set value writable get set has enumerable has configurable has value get value has writable has get has set enumerable configurable get set value writable get set has enumerable has configurable has value get value has writable has get has set enumerable|"
    <> "up"
    <> "'"
}
