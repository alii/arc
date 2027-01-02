import arc/engine

fn value_of(source: String) -> String {
  let assert Ok(#(engine.Returned(value:), engine)) =
    engine.eval(engine.new(), source)
  engine.inspect(engine, value)
}

/// objects of many kinds, and how to show all there is to see of one
const objects =
  "
  const g = function () { return 1 }, s = Symbol('s');
  const ids = (n, from, step) =>
    Object.fromEntries(Array.from({ length: n }, (_, i) => [from + i * step, i]));
  const named = (n) =>
    Object.fromEntries(Array.from({ length: n }, (_, i) => ['k' + i, i]));
  const starts = [
    () => ({}),
    () => ({ a: 1, b: 'é', c: null }),
    () => ({ b: 1, 7: 2, a: 3, 0: 4, [s]: 5 }),
    () => ({ 4294967295: 1, 4294967294: 2, '-1': 3, 1.5: 4, '01': 5, 2: 6 }),
    () => ({ get a() { return this.b }, b: 2, get 3() { return 4 } }),
    () => ids(20, 50, 1),
    () => ids(100, 3000, -7),
    () => ({ ...ids(10, 1, 3), z: 1, [s]: 2, 2: 3 }),
    () => named(40),
    () => named(100),
    () => ({ ...named(70), 5: 1, 3: 2 }),
    () => Object.defineProperty({ a: 1, 5: 2, c: 3 }, 'b', { value: 2 }),
    () => Object.defineProperty(ids(5, 0, 1), 3, { value: 9, enumerable: false }),
    () => Object.defineProperty(named(80), 'k7', { writable: false }),
    () => { const o = ids(8, 0, 1); delete o[3]; o[3] = 1; delete o[0]; return o },
    () => { const o = named(70); delete o.k3; o.k3 = 1; return o },
    () => Object.create(ids(3, 0, 1), { own: { value: 1, enumerable: true } }),
    () => Object.assign(Object.create(null), { a: 1, 2: 3 }),
    () => new (class { #p = 1; x = 2; 1 = 3; m() { return this.#p } })(),
    () => Object.preventExtensions({ a: 1, 2: 3 }),
    () => Object.seal({ a: 1, b: 2 }),
    () => Object.freeze({ a: 1, b: 2 }),
    () => Object.freeze(ids(4, 0, 1)),
    () => [],
    () => [1, , 3],
    () => [1, 2, 3, 4, 5],
    () => Object.freeze([1, 2]),
    () => Object.assign([1, 2], { x: 1, '-1': 2 }),
    () => Object.defineProperty([1, 2], 0, { enumerable: false }),
    () => { const a = []; a[5000000] = 1; return a },
    () => (function () { return arguments })(1, 2),
    () => function named(a, b) {},
    () => Object.assign(() => 1, { x: 1 }),
    () => class { static x = 1 },
    () => new String('ab'),
    () => new Uint8Array([1, 2]),
    () => new Map([[1, 2]]),
    () => new Date(0),
    () => /x/g,
    () => Promise.resolve(1),
    () => new Error('m'),
  ];
  const text = (v) => v === g ? 'g' : typeof v === 'object' && v !== null
    ? (Array.isArray(v) ? '[' + Array.prototype.map.call(v, text) + ']' : 'object')
    : typeof v === 'function' ? 'function' : typeof v + String(v);
  const show = (o) => o === null || typeof o !== 'object' && typeof o !== 'function'
    ? text(o)
    : Reflect.ownKeys(o).map((k) => {
        const d = Object.getOwnPropertyDescriptor(o, k);
        return String(k) + ':' + ('value' in d ? text(d.value) : 'getter')
          + d.writable + d.enumerable + d.configurable;
      }).join(';') + Object.isExtensible(o) + Array.isArray(o);
  const tried = (f) => { try { return f() } catch (e) { return e.name } };
  const passing = (o) => new Proxy(o, {});
"

/// what a proxy is asked goes the long way, so both ways have to agree
pub fn objects_say_what_they_say_through_a_proxy_test() {
  let source = objects <> "
    const calls = {
      keys: (o) => show(Object.keys(o)),
      values: (o) => show(Object.values(o)),
      entries: (o) => show(Object.entries(o)),
      again: (o) => show(Object.fromEntries(Object.entries(o))),
      names: (o) => { let all = []; for (const k in o) all.push(k); return text(all) },
      ownKeys: (o) => show(Reflect.ownKeys(o)),
      spread: (o) => show({ ...o }),
      spreadAfter: (o) => show({ a: 1, 5: 2, ...o, b: 3, 1: 4 }),
      rest: ({ a, 5: b, k3: c, ...rest }) => text([a, b, c]) + show(rest),
      assign: (o) => show(Object.assign({}, o)),
      assignTo: (o) => show(Object.assign({ a: 9, 2: 8 }, o, null, 1, { z: 1 })),
      assignToArray: (o) => show(Object.assign([7, 8, 9], o)),
      assignToSealed: (o) => {
        const t = Object.seal({ a: 1, k0: 2, 1: 3 });
        return tried(() => show(Object.assign(t, o))) + show(t);
      },
      describe: (o) => ['a', 'length', 2, s, 'none'].map((k) =>
        show(Object.getOwnPropertyDescriptor(o, k))
          + show(Reflect.getOwnPropertyDescriptor(o, k))).join(),
      enumerable: (o) => ['a', 'length', 2, s, 'none', '01'].map((k) =>
        Object.prototype.propertyIsEnumerable.call(o, k)).join(),
      get: (o) => ['a', 2, s, 'none'].map((k) => text(Reflect.get(o, k))).join(),
      has: (o) => ['a', 2, s, 'none', 'toString'].map((k) => Reflect.has(o, k)).join(),
      proto: (o) => Object.getPrototypeOf(o) === Reflect.getPrototypeOf(o)
        && starts.indexOf(Object.getPrototypeOf(o)),
      above: (o) => [Object.prototype, Array.prototype].map((p) => p.isPrototypeOf(o)).join(),
      is: (o) => [Object.isFrozen(o), Object.isSealed(o), Object.isExtensible(o),
        Reflect.isExtensible(o)].join(),
    };
    let count = 0, wrong = [];
    for (const start of starts)
      for (const [name, call] of Object.entries(calls)) {
        const o = start(), before = show(o);
        count++;
        if (tried(() => call(o)) !== tried(() => call(passing(start()))))
          wrong.push(name + ' of ' + start);
        if (show(o) !== before) wrong.push(name + ' changed ' + start);
      }
    wrong.slice(0, 5).join() + (count > 800)"
  assert value_of(source) == "'true'"
}

/// the object itself is changed, once directly and once through a proxy
pub fn objects_change_as_they_do_through_a_proxy_test() {
  let source = objects <> "
    const other = { inherited: 1 };
    const calls = {
      freeze: (o) => Object.freeze(o) === o,
      seal: (o) => Object.seal(o) === o,
      prevent: (o) => Object.preventExtensions(o) === o,
      reflectPrevent: (o) => Reflect.preventExtensions(o),
      sealFreeze: (o) => Object.freeze(Object.seal(o)) === o,
      freezeSeal: (o) => Object.seal(Object.freeze(o)) === o,
      proto: (o) => Object.setPrototypeOf(o, other) === o && o.inherited,
      noProto: (o) => Reflect.setPrototypeOf(o, null),
      set: (o) => ['a', 2, s, 'none'].map((k) => Reflect.set(o, k, 'new')).join(),
      remove: (o) => ['a', 2, 's', 'none', 'k5'].map((k) =>
        Reflect.deleteProperty(o, k)).join(),
      define: (o) => ['a', 2, 'none'].map((k) =>
        Reflect.defineProperty(o, k, { value: 5, enumerable: true })).join(),
      assign: (o) => Object.assign(o, { a: 5, 2: 6, none: 7 }) === o,
      assignIds: (o) => Object.assign(o, ids(3, 0, 1)) === o,
    };
    let count = 0, wrong = [];
    for (const start of starts)
      for (const [name, call] of Object.entries(calls)) {
        const o = start(), p = start(), proxy = passing(p);
        const told = tried(() => call(o)), expected = tried(() => call(proxy));
        count++;
        // a proxy isn't the object that it stands for
        if (told !== expected || show(o) !== show(p)
          || Object.isFrozen(o) !== Object.isFrozen(p)) {
          wrong.push(name + ' of ' + start + told + expected);
        }
        const then = (o) => tried(() => { o.a = 'later'; o[1] = 1; delete o.b }) + show(o);
        if (then(o) !== then(p)) wrong.push('writing after ' + name + ' of ' + start);
      }
    wrong.slice(0, 5).join() + (count > 500)"
  assert value_of(source) == "'true'"
}

pub fn keys_that_are_indices_come_first_and_in_order_test() {
  let source =
    "
    const o = { b: 1, 10: 2, a: 3, 9: 4, 4294967294: 5, 4294967295: 6, '-1': 7, 0: 8 };
    const { 9: nine, b, ...rest } = o;
    let all = '';
    for (const k in o) all += k + ' ';
    [all, Object.keys(o), Object.keys({ ...o, 5: 1 }), Object.keys(rest),
      Object.keys(Object.assign({ z: 1 }, o)),
      Object.keys(Object.fromEntries([['x', 1], [3, 2], ['1', 3]])),
    ].join('|')"
  assert value_of(source)
    == "'0 9 10 4294967294 b a 4294967295 -1 |"
    <> "0,9,10,4294967294,b,a,4294967295,-1|"
    <> "0,5,9,10,4294967294,b,a,4294967295,-1|"
    <> "0,10,4294967294,a,4294967295,-1|"
    <> "0,9,10,4294967294,z,b,a,4294967295,-1|1,3,x'"
}

pub fn a_copy_and_its_source_change_apart_test() {
  let source =
    "
    const out = [];
    for (const n of [3, 100, 1500]) {
      const o = Object.fromEntries(Array.from({ length: n }, (_, i) => [i, i]));
      const { 1: gone, ...rest } = o;
      for (const copy of [{ ...o }, Object.assign({}, o), rest]) {
        copy[0] = 'copy'; copy.more = 1; delete copy[2];
        out.push(o[0] === 0 && !('more' in o) && o[2] === 2
          && Object.keys(o).length === n);
      }
      const copy = { ...o };
      o[0] = 'source'; delete o[2];
      out.push(copy[0] === 0 && copy[2] === 2 && !(1 in rest));
    }
    out.join()"
  assert value_of(source)
    == "'true,true,true,true,true,true,true,true,true,true,true,true'"
}

/// a spread defines the property and an assignment sets the prototype
pub fn an_own_proto_is_assigned_as_a_prototype_test() {
  let source =
    "
    [1, 80, 1200].map((n) => {
      const names = Array.from({ length: n }, (_, i) => `\"k${i}\":1`).join();
      return ['', '\"5\":1,'].map((index) => {
        const o = JSON.parse('{\"__proto__\":{\"z\":1},' + index + names + '}');
        const a = Object.assign({}, o), b = { ...o };
        return [Object.hasOwn(a, '__proto__'), a.z, Object.hasOwn(b, '__proto__'), b.z];
      });
    }).join(';')"
  let each = "false,1,true,,false,1,true,"
  assert value_of(source) == "'" <> each <> ";" <> each <> ";" <> each <> "'"
}

pub fn assigning_runs_what_the_prototypes_say_test() {
  let source =
    "
    const seen = [];
    const take = (k) => ({ set(v) { seen.push(k + v) }, configurable: true });
    const ids = Object.fromEntries(Array.from({ length: 70 }, (_, i) => [i, i]));
    Object.defineProperty(Object.prototype, 3, take('three'));
    const a = Object.assign({}, ids);
    const b = Object.assign({ x: 1 }, { 3: 'x', 4: 5 });
    const c = { ...ids };
    delete Object.prototype[3];
    Object.defineProperty(Object.prototype, 'k', take('k'));
    const d = Object.assign({}, { 1: 1, k: 2 });
    delete Object.prototype.k;
    const e = Object.assign(Object.create({ set 5(v) { seen.push('five' + v) } }), ids);
    [seen, 3 in a, a[4], 3 in b, b[4], c[3], 'k' in d, Object.hasOwn(e, 5), e[6]].join()"
  assert value_of(source)
    == "'three3,threex,k2,five5,false,4,false,5,3,false,false,6'"
}

pub fn for_in_of_an_array_looks_at_its_prototypes_test() {
  let source =
    "
    const names = (o) => { const all = []; for (const k in o) all.push(k); return all.join() };
    const out = [names(['a', , 'c']), names(Object.assign(['a'], { x: 1, 7: 2 }))];
    Array.prototype.extra = 1;
    out.push(names([1, 2]));
    delete Array.prototype.extra;
    Object.prototype[1] = 'up';
    out.push(names([1]), names({ 3: 1, a: 2 }));
    delete Object.prototype[1];
    out.push(names([1]), names(Object.setPrototypeOf([5], { 0: 1, 2: 3 })));
    const a = [1, 2, 3], seen = [];
    for (const k in a) { seen.push(k); a.length = 2; a.push(9); a.push(9) }
    out.push(seen.join());
    out.join('|')"
  assert value_of(source) == "'0,2|0,7,x|0,1,extra|0,1|3,a,1|0|0,2|0,1,2'"
}

pub fn keys_of_entries_are_made_names_in_order_test() {
  let source =
    "
    const log = [];
    const key = (t) => ({ toString() { log.push(t); return t } });
    const o = Object.fromEntries([[1, 'a'], ['1', 'b'], [-0, 'c'], [1.5, 'd'], [key('x'), 'e'],
      [Symbol.iterator, 'f'], [1e21, 'g'], [NaN, 'h'], [null, 'i'], [7n, 'j']]);
    [Object.entries(o), log, o[Symbol.iterator],
      Object.keys(Object.fromEntries([[2, 1], ['a', 1], [1, 1]])),
      Object.getPrototypeOf(Object.fromEntries([['__proto__', 1]])) === Object.prototype,
      Object.hasOwn(Object.fromEntries([['__proto__', 1], [3, 1]]), '__proto__'),
    ].join('|')"
  assert value_of(source)
    == "'0,c,1,b,7,j,1.5,d,x,e,1e+21,g,NaN,h,null,i|x|f|1,2,a|true|true'"
}
