//// Object.fromEntries, and reading the size of a collection.

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

pub fn from_entries_test() {
  assert run(
      "var s = x => JSON.stringify(Object.fromEntries(x));
       [s([['a', 1], ['b', 2], ['a', 3]]), s([]), s([['z', 1], ['2', 2], [1, 3]]),
        s(new Map([['k', 'v']])), s([[null, 1], [1.5, 2]]),
        s([[{ toString() { return 'made' } }, 1]])].join(' ')",
    )
    == "'{\"a\":3,\"b\":2} {} {\"1\":3,\"2\":2,\"z\":1} {\"k\":\"v\"} {\"null\":1,\"1.5\":2} {\"made\":1}'"
}

pub fn from_many_entries_test() {
  assert run(
      "var o = Object.fromEntries(Array.from({ length: 500 }, (_, i) => ['k' + i % 300, i]));
       var n = Object.keys(o).length; delete o.k0; o.k1 = 'new';
       [n, o.k0, o.k1, o.k199, o.k200, Object.keys(o)[0]].join()",
    )
    == "'300,,new,499,200,k1'"
}

pub fn from_entries_defines_test() {
  assert run(
      "Object.defineProperty(Object.prototype, 'x', { set() { throw 1 }, configurable: true });
       var o = Object.fromEntries([['x', 1], ['__proto__', 2]]);
       delete Object.prototype.x;
       [o.x, Object.getOwnPropertyNames(o), Object.getPrototypeOf(o) === Object.prototype].join()",
    )
    == "'1,x,__proto__,true'"
  assert run(
      "var i = new Map([['a', 1], [{}, 2]]).entries();
       var o = Object.fromEntries(i); JSON.stringify([o, i.next().done])",
    )
    == "'[{\"a\":1,\"[object Object]\":2},true]'"
}

pub fn sizes_test() {
  assert run(
      "function size(x) { return x.size } function len(x) { return x.length }
       var m = new Map([[1, 2]]), b = new ArrayBuffer(4, { maxByteLength: 8 });
       var t = new Uint8Array(b), f = new Uint16Array(b, 0, 2);
       var out = [size(m), size(new Set('abc')), size({ size: 9 }), len(t), len(f)];
       b.resize(2); m.delete(1); out.push(size(m), len(t), len(f));
       b.resize(8); out.push(len(t), len(f)); b.transfer(); out.push(len(t), len(f));
       out.join()",
    )
    == "'1,3,9,4,2,0,2,0,8,2,0,0'"
  assert run(
      "function size(x) { return x.size }
       class Own extends Map { get size() { return -1 } }
       var out = [size(new Own), size(new (class extends Map {})([[1, 1]]))];
       try { size(Object.create(new Map)) } catch (e) { out.push(e.name) }
       var was = Object.getOwnPropertyDescriptor(Map.prototype, 'size');
       Object.defineProperty(Map.prototype, 'size', { get() { return 'changed' }, configurable: true });
       out.push(size(new Map)); Object.defineProperty(Map.prototype, 'size', was);
       out.push(size(new Map)); out.join()",
    )
    == "'-1,1,TypeError,changed,0'"
}
