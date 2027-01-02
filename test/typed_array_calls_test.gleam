import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// a direct call may be answered without the full call; the same method reached
// with arguments that are no array never is, so the two must agree
const both_ways =
  "
  var KINDS = [Int8Array, Uint8Array, Int32Array, Float32Array, Float64Array, BigUint64Array];
  function one(x) { return typeof x === 'bigint' ? x + 'n' : Object.is(x, -0) ? '-0' : String(x); }
  function show(t) {
    if (t instanceof ArrayBuffer) return 'buffer ' + show(new Uint8Array(t));
    if (!ArrayBuffer.isView(t) || t instanceof DataView) return typeof t + ' ' + one(t);
    return t.constructor.name + t.byteOffset + '(' + Array.from(t, one).join() + ')';
  }
  function outcome(run, t) {
    try { return show(run()) + show(t.buffer); } catch (e) { return e.name; }
  }
  var wrong = [], tried = 0;
  function fully(f, self, args) { return Reflect.apply(f, self, { length: args.length, ...args }); }
  function same(make, name, ...args) {
    var a = make(), b = make();
    var direct = outcome(() => a[name](...args), a);
    var full = outcome(() => fully(b[name], b, args), b);
    tried++;
    if (direct !== full) wrong.push(name + ' ' + args.map(x => typeof x) + ': ' + direct + ' not ' + full);
  }
"

pub fn short_answers_agree_with_the_full_call_test() {
  assert run(both_ways <> "
  function check(kinds, searches) {
    for (const Kind of kinds) {
      const big = Kind.name.startsWith('Big'), size = Kind.BYTES_PER_ELEMENT;
      const of = x => big ? BigInt(x) : x;
      const values = [of(1), of(3), of(200), of(-1), 1n, 1.5, -0, NaN, Infinity, undefined, '3', { valueOf: () => of(3) }];
      const makes = [
        () => Kind.of(...[1, 2, 3, 200, 3, 0].map(of)),
        () => new Kind(Kind.of(...[1, 2, 3, 200, 3, 0].map(of)).buffer, size, 3),
        () => { const t = new Kind(80); t[70] = of(3); t[33] = of(1); return t; },
        () => new Kind(new ArrayBuffer(size * 3, { maxByteLength: size * 9 }), size),
        () => new Kind(0),
      ];
      for (const make of makes) {
        for (const v of searches ? values : []) {
          for (const name of ['fill', 'indexOf', 'includes', 'lastIndexOf']) {
            same(make, name, v); same(make, name, v, 2); same(make, name, v, -2);
          }
          same(make, 'set', [v, v]); same(make, 'set', [v], 1); same(make, 'set', [v, , v], 0);
        }
        for (const args of [[], [1], [-2], [1, 3], [3, 1], [0, undefined], [1.5], ['1', 2], [1, 2000]]) {
          for (const name of ['subarray', 'slice', 'copyWithin', 'at', 'join', 'reverse']) same(make, name, ...args);
        }
        same(make, 'copyWithin', 1, 0, 2); same(make, 'copyWithin', 0, 2, 9);
        for (const From of KINDS) {
          const some = new From(2);
          same(make, 'set', some); same(make, 'set', some, 1); same(make, 'set', some, 5); same(make, 'set', some, -1);
        }
        const buffer = () => make().buffer;
        same(buffer, 'slice'); same(buffer, 'slice', 1, 3); same(buffer, 'slice', -2); same(buffer, 'slice', 3, 1);
      }
    }
  }
  check(KINDS, true);
  const some = [Int8Array, Uint8Array, Int32Array];
  Object.defineProperty(Int8Array.prototype, 'constructor', { value: Uint8Array, configurable: true });
  Object.defineProperty(Uint8Array, Symbol.species, { value: Uint16Array });
  Object.defineProperty(ArrayBuffer, Symbol.species, { value: undefined });
  check(some, false);
  Object.defineProperty(Object.getPrototypeOf(Uint8Array), Symbol.species, { value: Float64Array });
  check(some, false);
  wrong.slice(0, 5).join('; ') + (tried > 5000 ? 'tried' : tried)") == "'tried'"
}

pub fn short_answers_of_a_data_view_test() {
  assert run(both_ways <> "
  for (const make of [
    () => new DataView(Uint8Array.of(1, 130, 255, 127, 240, 0, 0, 0, 0, 0, 240, 127).buffer),
    () => new DataView(new ArrayBuffer(16), 2, 9),
    () => { const view = new DataView(new ArrayBuffer(90)); view.setUint8(63, 9); return view; },
    () => new DataView(new ArrayBuffer(12, { maxByteLength: 20 }), 2),
  ]) {
    for (const kind of ['Int8', 'Uint8', 'Int16', 'Uint16', 'Float16', 'Int32', 'Uint32', 'Float32', 'Float64', 'BigInt64', 'BigUint64']) {
      for (const at of [0, 1, 8, 62, -1, undefined]) {
        for (const little of [[], [true], ['']]) {
          same(make, 'get' + kind, at, ...little);
          for (const v of [-2.5, 300, 1e300, NaN, -1n, '8']) same(make, 'set' + kind, at, v, ...little);
        }
      }
    }
  }
  wrong.slice(0, 5).join('; ') + (tried > 5000 ? 'tried' : tried)") == "'tried'"
}

pub fn searches_go_by_value_test() {
  assert run(
      "
  const floats = Float64Array.of(1, -0, NaN, 0.1, 16777217, Infinity), singles = Float32Array.from(floats);
  const big = new Float32Array(5000);
  big[2999] = 7; big[4000] = NaN; big[4001] = 7;
  const shared = new Int32Array(new SharedArrayBuffer(16));
  shared[2] = -5;
  [
    floats.indexOf(0), floats.includes(-0), floats.indexOf(NaN), floats.includes(NaN), floats.indexOf(0.1),
    singles.indexOf(0.1), singles.indexOf(Math.fround(0.1)), singles.indexOf(16777217), singles.indexOf(Infinity),
    singles.indexOf(1e300), big.indexOf(7), big.indexOf(7, 3000), big.lastIndexOf(7), big.lastIndexOf(7, 4000), big.includes(NaN, 4001),
    big.includes(NaN), shared.indexOf(-5), shared.lastIndexOf(4294967291), Uint8Array.of(1, 2).indexOf(257), Int8Array.of(-1).indexOf(255),
  ].join()",
    )
    == "'1,true,-1,true,3,-1,3,-1,5,-1,2999,4001,4001,2999,false,true,2,-1,-1,-1'"
}

pub fn a_buffer_that_shrinks_during_a_search_test() {
  assert run(
      "
  const made = () => {
    const buffer = new ArrayBuffer(8, { maxByteLength: 8 }), t = new Uint8Array(buffer).fill(3);
    return [t, { valueOf() { buffer.resize(4); return 2; } }];
  };
  const search = (name, v) => { const [t, from] = made(); return t[name](v, from); };
  [search('indexOf', 3), search('includes', undefined), search('includes', 4), search('indexOf', undefined),
    search('lastIndexOf', 3)].join()",
    )
    == "'2,true,false,-1,2'"
}

pub fn getters_and_constructors_agree_with_the_full_call_test() {
  assert run(both_ways <> "
  var proto = Object.getPrototypeOf(Uint8Array.prototype);
  var grow = new ArrayBuffer(16, { maxByteLength: 32 }), gone = new ArrayBuffer(8), onGone = new Uint8Array(gone);
  gone.transfer();
  var bytes = new Uint8Array([1, 2, 3, 4, 5, 250, 7, 8]), odd = new ArrayBuffer(7);
  var sources = [bytes, bytes.buffer, odd, grow, new Uint16Array(grow), new Uint8Array(grow, 4, 4), gone, onGone,
    new Float64Array([1.5, NaN, -3]), new BigInt64Array([1n, -1n]), new SharedArrayBuffer(8), [1, 2], 0, 3, 128, 129, -1, 1.5, '4'];
  var wrong = [], tried = 0;
  function agree(name, direct, full) {
    const text = (f) => { try { var v = f(); return v instanceof ArrayBuffer || typeof v !== 'object' ? v : show(v) + v.byteLength + v.length + v.buffer.byteLength; } catch (e) { return e.name + e.message; } };
    tried++;
    if (!Object.is(text(direct), text(full))) wrong.push(name + ' ' + text(direct) + ' not ' + text(full));
  }
  for (const source of sources) {
    for (const name of ['buffer', 'byteLength', 'byteOffset', 'length']) {
      const get = Object.getOwnPropertyDescriptor(proto, name).get;
      if (ArrayBuffer.isView(source)) agree(name, () => source[name], () => fully(get, source, []));
      agree(name, () => get.call(source), () => fully(get, source, []));
    }
    const size = Object.getOwnPropertyDescriptor(ArrayBuffer.prototype, 'byteLength').get;
    agree('size', () => size.call(source), () => fully(size, source, []));
    for (const Kind of KINDS) for (const rest of [[], [0], [undefined], [4], [8], [3], [-1], [99], [0, 1], [8, 0], [2, 2], [0, undefined], [undefined, 1], ['4', 1], [0, 1.5]])
      agree(Kind.name + rest, () => new Kind(source, ...rest), () => Reflect.construct(Kind, [source, ...rest], new Proxy(Kind, {})));
  }
  wrong.slice(0, 5).concat(tried > 1500).join('; ')") == "'true'"
}
