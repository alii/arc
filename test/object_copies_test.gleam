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
