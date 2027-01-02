import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn a_copy_of_a_locked_object_is_open_test() {
  assert run(
      "
  const show = o => Reflect.ownKeys(o).map(k => { const d = Object.getOwnPropertyDescriptor(o, k); return String(k) + d.value + d.get + d.writable + d.enumerable + d.configurable }).join();
  const sym = Symbol('s'), names = [i => 'n' + i, i => 300 - i, i => i % 2 ? 'n' + i : i];
  const make = (name, proto = Object.prototype) => { const o = Object.create(proto); for (let i = 0; i < 200; i++) o[name(i)] = i; return o };
  const makers = [make, name => make(name, { up: 1 }), name => Object.assign(make(name), { x: 2, [sym]: 3 }),
    name => Object.defineProperty(make(name), 'x', { value: 1, writable: true }),
    name => Object.defineProperty(make(name), 'x', { get: () => 5, enumerable: true })];
  const copies = [o => ({ ...o }), o => ({ a: 1, ...o }), o => Object.assign({}, o), o => Object.assign({ n3: 1 }, o), o => { const { n1, ...rest } = o; return rest }];
  let same = 0, kept = 0, locked = 0;
  for (const lock of [Object.freeze, Object.seal, Object.preventExtensions]) for (const name of names) for (const maker of makers) {
    const open = maker(name), shut = lock(maker(name)), before = show(shut);
    for (const copy of copies) {
      const a = copy(open), b = copy(shut); for (const o of [a, b]) { o.more = 1; o.n5 = 'new'; delete o.n7; delete o[299] }
      same += show(a) === show(b) && Object.isExtensible(b) && Object.getPrototypeOf(b) === Object.prototype;
    }
    kept += show(shut) === before; locked += !Object.isExtensible(shut);
  }
  [same, kept, locked].join()",
    )
    == "'225,45,45'"
}

// the answers are node's
pub fn listing_what_an_object_has_test() {
  assert run(
      "
  const out = [];
  const show = (v) => out.push(JSON.stringify(v));
  const forIn = (o) => { const ks = []; for (const k in o) ks.push(k); return ks };
  const all = (o) => show([Object.keys(o), Object.entries(o), Object.values(o), forIn(o)]);
  all([3, 4, 5]);
  all([, 1, , 2]);
  const named = [1, 2]; named.b = 7; named[-1] = 8; named.a = 9; all(named);
  all(Object.freeze([1, { x: 1 }]));
  all({ 10: 'a', 9: 'b', x: 1, 0: 'c' });
  all(Object.assign(new String('hé'), { 5: 1, z: 2 }));
  all(Object.assign(new Date(0), { q: 1 }));
  all(Object.assign(function f(a) {}, { 3: 1, q: 1 }));
  all(Object.defineProperty([1, 2, 3], 1, { value: 5, enumerable: false }));
  all(Object.defineProperty({ 1: 1, 2: 2 }, 2, { enumerable: false }));
  const quiet = Object.defineProperty([1], 'length', { writable: false }); all(quiet);
  all(new Uint8Array([1, 2]));
  (function () { all(arguments) })(1, 'b');
  // a getter that changes what comes after it
  const o = { 1: 1, get a() { delete this.b; this.c = 3; return 1 }, b: 2, c: 1 };
  show(Object.entries(o));
  const arr = [1, 2, 3]; Object.defineProperty(arr, 0, { get() { arr.length = 2; return 9 }, enumerable: true });
  show(Object.entries(arr));
  // behind an array
  class L extends Array { m() {} } ; all(L.from([1, 2]));
  const child = Object.create([7, 8], { 1: { value: 1, enumerable: false }, 5: { value: 2, enumerable: true } }); all(child);
  show(forIn(Object.create(Object.create({ x: 1 }, { 3: { value: 1 } }), { 4: { value: 1, enumerable: true } })));
  Array.prototype.extra = 1; show(forIn([1, 2])); delete Array.prototype.extra;
  Object.prototype.more = 1; show(forIn([1])); show(forIn({ 1: 1 })); delete Object.prototype.more;
  show(forIn(Object.create(new String('ab'), { 7: { value: 1, enumerable: true } })));
  show(forIn(Object.setPrototypeOf([1], null)));
  show(forIn(new Proxy([1, 2], {})));
  out.join('\\n')",
    )
    == "'"
    <> "[[\"0\",\"1\",\"2\"],[[\"0\",3],[\"1\",4],[\"2\",5]],[3,4,5],[\"0\",\"1\",\"2\"]]\\n"
    <> "[[\"1\",\"3\"],[[\"1\",1],[\"3\",2]],[1,2],[\"1\",\"3\"]]\\n"
    <> "[[\"0\",\"1\",\"b\",\"-1\",\"a\"],[[\"0\",1],[\"1\",2],[\"b\",7],[\"-1\",8],[\"a\",9]],[1,2,7,8,9],[\"0\",\"1\",\"b\",\"-1\",\"a\"]]\\n"
    <> "[[\"0\",\"1\"],[[\"0\",1],[\"1\",{\"x\":1}]],[1,{\"x\":1}],[\"0\",\"1\"]]\\n"
    <> "[[\"0\",\"9\",\"10\",\"x\"],[[\"0\",\"c\"],[\"9\",\"b\"],[\"10\",\"a\"],[\"x\",1]],[\"c\",\"b\",\"a\",1],[\"0\",\"9\",\"10\",\"x\"]]\\n"
    <> "[[\"0\",\"1\",\"5\",\"z\"],[[\"0\",\"h\"],[\"1\",\"é\"],[\"5\",1],[\"z\",2]],[\"h\",\"é\",1,2],[\"0\",\"1\",\"5\",\"z\"]]\\n"
    <> "[[\"q\"],[[\"q\",1]],[1],[\"q\"]]\\n"
    <> "[[\"3\",\"q\"],[[\"3\",1],[\"q\",1]],[1,1],[\"3\",\"q\"]]\\n"
    <> "[[\"0\",\"2\"],[[\"0\",1],[\"2\",3]],[1,3],[\"0\",\"2\"]]\\n"
    <> "[[\"1\"],[[\"1\",1]],[1],[\"1\"]]\\n"
    <> "[[\"0\"],[[\"0\",1]],[1],[\"0\"]]\\n"
    <> "[[\"0\",\"1\"],[[\"0\",1],[\"1\",2]],[1,2],[\"0\",\"1\"]]\\n"
    <> "[[\"0\",\"1\"],[[\"0\",1],[\"1\",\"b\"]],[1,\"b\"],[\"0\",\"1\"]]\\n"
    <> "[[\"1\",1],[\"a\",1],[\"c\",3]]\\n"
    <> "[[\"0\",9],[\"1\",2]]\\n"
    <> "[[\"0\",\"1\"],[[\"0\",1],[\"1\",2]],[1,2],[\"0\",\"1\"]]\\n"
    <> "[[\"5\"],[[\"5\",2]],[2],[\"5\",\"0\"]]\\n"
    <> "[\"4\",\"x\"]\\n"
    <> "[\"0\",\"1\",\"extra\"]\\n"
    <> "[\"0\",\"more\"]\\n"
    <> "[\"1\",\"more\"]\\n"
    <> "[\"7\",\"0\",\"1\"]\\n"
    <> "[\"0\"]\\n"
    <> "[\"0\",\"1\"]"
    <> "'"
}
