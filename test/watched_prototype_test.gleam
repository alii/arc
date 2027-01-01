//// A site remembers what it found on a prototype until something writes to one of
//// the prototypes it was found through, so these write to them in every way there is.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

// what each write leaves a method, a method with an argument and two reads to find
const sites =
  "
  function look(o) {
    try { return [o.get(), o.get1(7), o.value, typeof o.get].join(); }
    catch (e) { return e.name; }
  }
  function each(o) {
    const seen = [];
    for (let i = 0; i < 40; i++) seen.push(look(o));
    return [...new Set(seen)].join('/');
  }
  const large = {};
  for (let i = 0; i < 40; i++) large['k' + i] = i;
  function chain(own, middle, top) {
    const t = Object.assign({ get() { return 'get'; }, get1(x) { return 'one' + x; }, value: 1 }, top);
    const m = Object.assign(Object.create(t), middle);
    return [Object.assign(Object.create(m), own), m, t];
  }
"

pub fn a_write_to_a_prototype_is_seen_test() {
  assert result(sites <> "
    const writes = {
      assign: (m, t) => { t.get = () => 'new'; },
      hide: (m, t) => { m.get = () => 'hidden'; },
      computed: (m, t) => { t['va' + 'lue'] = 2; },
      add: (m, t) => { t.value += 1; },
      remove: (m, t) => { delete t.get1; },
      define: (m, t) => { Object.defineProperty(t, 'value', { value: 3 }); },
      getter: (m, t) => { Object.defineProperty(m, 'value', { get: () => 4 }); },
      freeze: (m, t) => { Object.freeze(t); try { t.value = 9; } catch (e) {} },
      copy: (m, t) => { Object.assign(m, { value: 5 }); },
      spread: (m, t) => { Object.assign(m, large, { value: 6 }); },
      reflect: (m, t) => { Reflect.set(t, 'value', 7); },
      through: (m, t) => { Reflect.set({}, 'value', 7, m); },
      move: (m, t) => { Object.setPrototypeOf(m, { get: () => 'moved', get1: x => x, value: 8 }); },
      proto: (m, t) => { m.__proto__ = null; },
      above: (m, t) => { delete t.value; Object.prototype.value = 'far'; },
    };
    const seen = [];
    for (const name of Object.keys(writes)) {
      for (const [own, middle, top] of [[{}, {}, {}], [{ a: 1 }, large, large]]) {
        const [o, m, t] = chain(own, middle, top);
        const before = each(o);
        writes[name](m, t);
        const after = each(o);
        delete Object.prototype.value;
        if (before !== 'get,one7,1,function') seen.push(before);
        seen.push(name + ':' + after);
      }
    }
    [...new Set(seen)].join(' ')
  ") == "'assign:new,one7,1,function hide:hidden,one7,1,function computed:get,one7,2,function add:get,one7,2,function remove:TypeError define:get,one7,3,function getter:get,one7,4,function freeze:get,one7,1,function copy:get,one7,5,function spread:get,one7,6,function reflect:get,one7,7,function through:get,one7,7,function move:moved,7,8,function proto:TypeError above:get,one7,far,function'"
}

pub fn a_prototype_is_still_an_object_of_its_own_test() {
  assert result(sites <> "
    const [o, m, t] = chain({}, { b: 1, a: 2 }, { z: 1, 3: 'three' });
    const before = each(o);
    const keys = [Object.keys(t), Object.keys(m), JSON.stringify(m), JSON.stringify({ ...t })];
    t.z++; m.c = 3; m.b = 4;
    [before, each(o), each(t), ...keys, Object.keys(m), JSON.stringify(m), t.z,
     Object.isExtensible(t), Object.prototype.toString.call(t), t.propertyIsEnumerable('get'),
     JSON.stringify(Object.getOwnPropertyDescriptor(m, 'b'))].join(' ')
  ") == "'get,one7,1,function get,one7,1,function get,one7,1,function 3,get,get1,value,z b,a {\"b\":1,\"a\":2} {\"3\":\"three\",\"value\":1,\"z\":1} b,a,c {\"b\":4,\"a\":2,\"c\":3} 2 true [object Object] true {\"value\":4,\"writable\":true,\"enumerable\":true,\"configurable\":true}'"
}

pub fn a_prototype_written_on_every_call_test() {
  assert result(
      "
    class Counter { bump() { Counter.prototype.count++; return this.count; } }
    Counter.prototype.count = 0;
    class Named extends Counter { get() { return this.bump() + this.count; } }
    const c = new Named();
    let sum = 0;
    for (let i = 0; i < 200; i++) sum += c.get();
    [sum, c.count].join()
  ",
    )
    == "'40200,200'"
}

pub fn objects_of_one_shape_with_other_prototypes_test() {
  assert result(
      "
    function make(k) { return new (class { constructor() { this.x = k; } get() { return this.x + k; } }); }
    function get(o) { return o.get(); }
    const all = [];
    for (let i = 0; i < 30; i++) all.push(make(i));
    let sum = 0;
    for (let j = 0; j < 5; j++) for (const o of all) sum += get(o);
    sum
  ",
    )
    == "4350"
}

pub fn a_value_found_on_a_prototype_can_be_any_test() {
  assert result(
      "
    function A() { this.own = 1; }
    Object.assign(A.prototype, { zero: 0, no: null, un: undefined, text: 'text', list: [1], big: 5n });
    const a = new A();
    function look() { return [a.zero, a.no, a.un, a.text, a.list, a.big, a.missing, a.own].map(String).join(); }
    const seen = new Set();
    for (let i = 0; i < 40; i++) seen.add(look());
    a.list.push(2);
    for (let i = 0; i < 40; i++) seen.add(look());
    [...seen].join(' ')
  ",
    )
    == "'0,null,undefined,text,1,5,undefined,1 0,null,undefined,text,1,2,5,undefined,1'"
}

pub fn a_snapshot_taken_while_prototypes_are_read_past_test() {
  let run = fn(eng, source) {
    let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
    #(engine.inspect(eng, value), eng)
  }
  let #(_, eng) =
    run(
      engine.new(),
      "
    var o = new (class extends (class { get() { return 1; } }) { });
    function look(o) { let sum = 0; for (let i = 0; i < 50; i++) sum += o.get() + (o.missing ?? 0); return sum; }
    look(o);
    look(o)
  ",
    )
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let again =
    "
    function again(o) { let sum = 0; for (let i = 0; i < 50; i++) sum += o.get() + (o.missing ?? 0); return sum; }
    [look(o), look(o), again(o), again(o)].join()
  "
  let #(before, eng) = run(eng, again)
  assert before == "'50,50,50,50'"
  let #(after, _) =
    run(
      eng,
      "Object.getPrototypeOf(Object.getPrototypeOf(o)).get = () => 2; Object.prototype.missing = 1;
    [look(o), look(o), again(o), again(o)].join()",
    )
  assert after == "'150,150,150,150'"
}
