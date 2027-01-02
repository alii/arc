//// Methods of typed arrays that call a function for each element

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const prelude =
  "
  const t = () => Float64Array.of(1, 2, 3, 4);
  const many = (n, K = Float64Array) => { const a = new K(n); for (let i = 0; i < n; i++) a[i] = i; return a; };
  const tried = (f) => { try { return String(f()); } catch (e) { return e.name; } };
  "

pub fn each_method_calls_it_with_the_element_the_index_and_the_array_test() {
  assert run(
      prelude
      <> "const a = t(); const log = []; const see = function (...args) { log.push(args.map(x => x === a ? 'a' : x).join(':') + ':' + (this === globalThis ? 'global' : this)); return args[args.length - 3] > 2; }; const out = ['map', 'filter', 'forEach', 'some', 'every', 'find', 'findIndex', 'reduce'].map(name => { log.length = 0; const r = name == 'reduce' ? a.reduce(see) : a[name](see, 'x'); return [name, r, log].join(' '); }); out.join(' | ')",
    )
    == "'map 0,0,1,1 1:0:a:x,2:1:a:x,3:2:a:x,4:3:a:x | filter 3,4 1:0:a:x,2:1:a:x,3:2:a:x,4:3:a:x | forEach  1:0:a:x,2:1:a:x,3:2:a:x,4:3:a:x | some true 1:0:a:x,2:1:a:x,3:2:a:x | every false 1:0:a:x | find 3 1:0:a:x,2:1:a:x,3:2:a:x | findIndex 2 1:0:a:x,2:1:a:x,3:2:a:x | reduce true 1:2:1:a:global,false:3:2:a:global,true:4:3:a:global'"
}

pub fn a_callback_sees_what_it_wrote_test() {
  assert run(
      prelude
      <> "const a = many(40); a.forEach((x, i) => { a[i + 1] = x + a[i + 1]; }); const b = many(300, Uint16Array); const sum = b.reduce((n, x, i) => { b[299 - i] = 0; return n + x; }, 0); const c = many(20, Int8Array); [a[39], sum, c.map((x, i) => { c[i + 2] = -x; return x; }).join(), c.filter((x, i) => { c[i + 1] = 5; return true; }).join()].join(' ')",
    )
    == "'780 11175 0,1,0,-1,0,1,0,-1,0,1,0,-1,0,1,0,-1,0,1,0,-1 0,5,5,5,5,5,5,5,5,5,5,5,5,5,5,5,5,5,5,5'"
}

pub fn the_array_may_end_on_the_way_test() {
  assert run(
      prelude
      <> "const gone = (name, k) => { const a = many(20); let n = 0; const r = a[name]((x, i) => { n++; if (i == k) a.buffer.transfer(); return name == 'every' || name == 'map' ? 1 : undefined; }); return name + ' ' + n + ' ' + (r && r.length !== undefined ? r.join('') : r); }; const shrunk = () => { const a = new Uint8Array(new ArrayBuffer(18, { maxByteLength: 40 })).fill(7); const log = []; a.forEach((x, i) => { if (i == 2) a.buffer.resize(4); if (i == 15) a.buffer.resize(40); log.push(x); }); return log.join(); }; [gone('map', 3), gone('forEach', 16), gone('some', 0), gone('every', 19), shrunk()].join(' | ')",
    )
    == "'map 20 11111111111111111111 | forEach 20 undefined | some 20 false | every 20 true | 7,7,7,7,,,,,,,,,,,,,0,0'"
}

pub fn a_result_becomes_a_number_before_the_next_call_test() {
  assert run(
      prelude
      <> "const log = []; const a = Uint8Array.of(1, 2, 3); const b = a.map((x, i) => { log.push('call' + i); return { valueOf() { log.push('value' + i); a[2] = 9; return x * 100; } }; }); [b, log, tried(() => t().map(() => 1n)), tried(() => t().map(x => { if (x == 3) throw new RangeError('no'); return x; })), t().map(x => [NaN, '7', null, undefined][x - 1]), BigInt64Array.of(1n, 2n).map(x => x * -3n), tried(() => BigInt64Array.of(1n).map(() => 1))].join(' | ')",
    )
    == "'100,200,132 | call0,value0,call1,value1,call2,value2 | TypeError | RangeError | NaN,7,0,NaN | -3,-6 | TypeError'"
}

pub fn a_class_can_say_what_the_new_array_is_test() {
  assert run(
      prelude
      <> "class Mine extends Float64Array {} const a = Mine.of(1, 2, 3); const b = t(); b.constructor = { [Symbol.species]: Uint8Array }; const c = t(); Object.defineProperty(c, 'constructor', { get() { log.push('constructor'); return Float64Array; } }); const log = []; const f = x => { log.push(x); return x * 200; }; const names = [a.map(f), a.filter(f), b.map(f), b.filter(f)].map(x => x.constructor.name + x); log.length = 0; c.map(f); c.filter(f); names.join(' ') + ' ' + log",
    )
    == "'Mine200,400,600 Mine1,2,3 Uint8Array200,144,88,32 Uint8Array1,2,3,4 constructor,1,2,3,4,1,2,3,4,constructor'"
}

pub fn long_arrays_come_out_whole_test() {
  assert run(
      prelude
      <> "[255, 256, 257, 4095, 4096, 4097, 9000].map(n => { const a = many(n); const m = a.map(x => x * 2), f = a.filter(x => x % 3 == 1); return [m.length, m[n - 1], f.length, f[f.length - 1], a.reduce((s, x) => s + x), Int32Array.from(a, x => -x)[n - 1], Int32Array.from({ length: n }, (_, i) => i)[n - 1], a.findIndex(x => x == n - 1), a.every(x => x < n)].join(); }).join(' ')",
    )
    == "'255,508,85,253,32385,-254,254,254,true 256,510,85,253,32640,-255,255,255,true 257,512,86,256,32896,-256,256,256,true 4095,8188,1365,4093,8382465,-4094,4094,4094,true 4096,8190,1365,4093,8386560,-4095,4095,4095,true 4097,8192,1366,4096,8390656,-4096,4096,4096,true 9000,17998,3000,8998,40495500,-8999,8999,8999,true'"
}

pub fn from_has_all_values_before_the_first_call_test() {
  assert run(
      prelude
      <> "const list = [1, 2, 3, 4]; const a = Uint8Array.from(list, (x, i) => { list[i + 1] = 9; list.length = 2; return x; }); const like = { length: 4, 0: 5, 2: 6 }; const b = Uint8Array.from(like, (x, i) => { like[i + 1] = 8; return x; }); const c = Uint8Array.from({ length: 40 }, (x, i) => { if (i == 20) Object.prototype[21] = 3; return x === undefined ? i : x * 50; }); delete Object.prototype[21]; const d = Uint8Array.from('añb', function (x, i) { return x.length + i + this.k; }, { k: 10 }); [a, b, c[20], c[21], c[22], d, tried(() => Uint8Array.from([1, 2], (x, i) => { if (i) throw new SyntaxError('x'); return x; }))].join(' | ')",
    )
    == "'1,2,3,4 | 5,8,8,8 | 20 | 150 | 22 | 11,12,13 | SyntaxError'"
}

pub fn sorting_with_and_reversing_test() {
  assert run(
      prelude
      <> "const a = Float64Array.of(3, NaN, -0, 0, -Infinity, 1); const show = x => Array.from(x, v => Object.is(v, -0) ? '-0' : String(v)).join(); const s = a.toSorted(), same = a.sort() === a; const b = Int8Array.of(5, 1, 4).subarray(1); const w = b.with(-1, 300); const c = Uint8Array.of(1, 2, 3); [show(s), same, show(a), b.sort(), w, tried(() => c.with(3, 0)), tried(() => c.with(-4, 0)), c.with(0, { valueOf() { c[1] = 7; return 9; } }), c.toReversed(), c, tried(() => c.sort(null)), BigInt64Array.of(2n, -1n).with(0, 5n).toSorted(), tried(() => c.with(0, 1n))].join(' | ')",
    )
    == "'-Infinity,-0,0,1,3,NaN | true | -Infinity,-0,0,1,3,NaN | 1,4 | 1,44 | RangeError | RangeError | 9,7,3 | 3,7,1 | 1,7,3 | TypeError | -1,5 | TypeError'"
}
