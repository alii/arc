import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// typed, frozen, sealed and named arrays and arguments, read as a whole. Each is checked
// against a plain array of the same values
pub fn arrays_that_are_not_plain_read_as_plain_ones_do_test() {
  assert run(
      "
  function shown(v) { return JSON.stringify(v, (k, x) => typeof x === 'bigint' ? x + 'n' : x === undefined ? 'U' : x); }
  function count() { return arguments.length + ':' + arguments[0] + arguments[arguments.length - 1]; }
  var used = {
    apply: a => count.apply(null, a) + Math.max.apply(null, [].slice.call(a).map(Number)), codes: a => String.fromCharCode.apply(null, [].slice.call(a).map(Number)),
    forOf: a => { var r = []; for (var v of a) r.push(v); return r; }, spread: a => [0, ...a, 1],
    spreadCall: a => count(...a, ...a), from: a => Array.from(a), fromWith: a => Array.from(a, (v, i) => String(v) + i),
    keys: a => Object.keys(a).filter(k => k >= 0), values: a => Object.values(a).slice(0, a.length),
    entries: a => Object.entries(a).slice(0, a.length), forIn: a => { var r = []; for (var k in a) if (k >= 0) r.push(k, a[k]); return r; },
    copy: a => { var o = { ...a }; delete o.x; return o; }, assign: a => { var o = Object.assign({ 1: 'z' }, a); delete o.x; return o; },
    slice: a => [[].slice.call(a), [].slice.call(a, 1, 3), [].slice.call(a, -2)], join: a => [].join.call(a, '-'),
    last: a => [].findLast.call(a, v => v == 2), right: a => [].reduceRight.call(a, (s, v, i) => s + v + i, ''),
  };
  var made = {
    frozen: v => Object.freeze(v), sealed: v => Object.seal(v), closed: v => Object.preventExtensions(v),
    named: v => { v.x = 1; return v; }, args: v => (function () { return arguments; }).apply(null, v),
    hidden: v => Object.defineProperty(v, 'x', { value: 1 }), both: v => { v.x = 1; return Object.freeze(v); },
  };
  for (let T of [Uint8Array, Int8Array, Uint8ClampedArray, Int16Array, Uint16Array, Int32Array, Uint32Array, Float32Array, Float64Array])
    made[T.name] = v => new T(v), made[T.name + 'x'] = v => { var t = new T(v); t.x = 1; return t; };
  var wrong = [];
  for (var size of [0, 1, 3, 64, 65, 200]) for (var how of Object.keys(used)) for (var kind of Object.keys(made)) {
    var plain = []; for (var i = 0; i < size; i++) plain.push(i * 7 % 101);
    var expected = shown(used[how](plain)), got = shown(used[how](made[kind](plain.slice())));
    if (got !== expected) wrong.push([how, kind, size]);
  }
  wrong.join(' ')
  ",
    )
    == "''"
}

pub fn typed_arrays_as_json_and_sources_test() {
  assert run(
      "
  var big = new BigInt64Array([1n, -2n]), named = new Int16Array([5, -6]), b = new ArrayBuffer(8, { maxByteLength: 16 }), view = new Uint8Array(b, 6);
  named.b = 'x'; named[Symbol('s')] = 1; view[0] = 9;
  var out = [JSON.stringify(new Uint8Array([1, 2])), JSON.stringify({ a: new Float64Array([-0, NaN, 1.5]) }), JSON.stringify(named), JSON.stringify(view, null, 1).split('\\n').join('~'),
    JSON.stringify([new Uint8Array(0)]), Object.values(big).map(typeof0).join(), Object.keys({ ...big, a: 1 }).join(), Reflect.ownKeys(Object.assign({}, named)).length];
  function typeof0(v) { return typeof v; }
  try { JSON.stringify(big); } catch (e) { out.push(e.name); }
  b.resize(4); out.push(Object.keys(view).length, JSON.stringify(view), tried(() => Array.from(view)), count.apply(null, view));
  function tried(f) { try { f(); return 'fine'; } catch (e) { return e.name; } }
  function count() { return arguments.length; }
  b.resize(16); out.push(Object.keys(view).length, count.apply(null, view));
  b.transfer(); out.push(JSON.stringify(view), Object.entries(view).length, count.apply(null, view));
  out.join(' ')
  ",
    )
    == "'{\"0\":1,\"1\":2} {\"a\":{\"0\":0,\"1\":null,\"2\":1.5}} {\"0\":5,\"1\":-6,\"b\":\"x\"} {~ \"0\": 9,~ \"1\": 0~} [{}] bigint,bigint 0,1,a 4 TypeError 0 {} TypeError 0 10 10 {} 0 0'"
}

// a gap stays one in a copy, and is read as undefined, unless a prototype has something there
pub fn arrays_with_gaps_test() {
  assert run(
      "
  function shown(a) { var s = []; for (var i = 0; i < a.length; i++) s.push(i in a ? a[i] : '_'); return s.join() + ':' + a.length; }
  function gappy(n) { var a = Array.from({ length: n }, (_, i) => i); delete a[1]; delete a[n - 1]; return a; }
  function all(a) {
    return [shown(a.slice()), shown(a.slice(1)), shown(a.slice(0, 2)), shown(a.concat([8, , 9])), shown([7].concat(a)), shown(a.slice().reverse()),
      a.join(), JSON.stringify(a), JSON.stringify({ a }, null, 1).length, (function () { return arguments.length + String(arguments[1]); }).apply(null, a), Object.keys(a).join()].join(' ');
  }
  var out = [all(gappy(5))], many = gappy(200);
  out.push(shown(many.slice()) === shown(many), many.slice(1).length, many.concat([1, , 2]).length, 1 in many.concat([1]), 1 in many.slice(0, 150), many.slice().reverse().length, JSON.stringify(many).length);
  Array.prototype[1] = 'up';
  out.push(all(gappy(5)));
  Object.defineProperty(Array.prototype, 1, { get() { return 'got' + this.length; }, configurable: true });
  out.push(gappy(5).slice().join(), gappy(5).concat([1, , 2]).join(), JSON.stringify(gappy(3)), many.slice(0, 3).join());
  delete Array.prototype[1];
  out.push(all(gappy(4)));
  out.join('~')
  ",
    )
    == "'0,_,2,3,_:5 _,2,3,_:4 0,_:2 0,_,2,3,_,8,_,9:8 7,0,_,2,3,_:6 _,3,2,_,0:5 0,,2,3, [0,null,2,3,null] 44 5undefined 0,2,3~true~199~203~false~false~200~695~0,up,2,3,_:5 up,2,3,_:4 0,up:2 0,up,2,3,_,8,up,9:8 7,0,up,2,3,_:6 _,3,2,up,0:5 0,up,2,3, [0,\"up\",2,3,null] 44 5up 0,2,3~0,got5,2,3,~0,got5,2,3,,1,got3,2~[0,\"got3\",null]~0,got200,2~0,_,2,_:4 _,2,_:3 0,_:2 0,_,2,_,8,_,9:7 7,0,_,2,_:5 _,2,_,0:4 0,,2, [0,null,2,null] 39 4undefined 0,2'"
}

pub fn frozen_arrays_give_arrays_that_can_be_changed_test() {
  assert run(
      "
  var a = Object.freeze([1, 2, [3]]), s = a.slice(), c = a.concat(4), f = a.flat(); s.push(4); c.push(5); f.pop();
  class Sub extends Array {} var sub = Object.freeze(Sub.from([1, 2])), own = Object.freeze(Object.assign([1, 2], { constructor: { [Symbol.species]: Sub } }));
  [Object.isFrozen(s), s.length, c.length, f.length, a.at(-1).length, sub.slice() instanceof Sub, own.slice() instanceof Sub, own.concat(1) instanceof Sub].join()
  ",
    )
    == "'false,4,5,2,1,true,true,true'"
}

// for...in leaves out what was deleted before its turn, whatever holds it
pub fn for_in_without_what_was_deleted_test() {
  assert run(
      "
  function keys(a, when, act) { var r = []; for (var k in a) { r.push(k); if (k === when) act(a); } return r.join(); }
  var resizable = (T, n) => new T(new ArrayBuffer(32, { maxByteLength: 64 }), 8, n), to = n => a => { a.buffer.resize(n); };
  [(function (x, y, z) { return keys(arguments, '0', a => { delete a[1]; }); })(1, 2, 3),
    (function () { return keys(arguments, '1', a => { delete a[2]; }); })(1, 2, 3, 4),
    keys(Object.assign(Object('abc'), { 5: 1, 6: 1 }), '0', a => { delete a[5]; }),
    keys(Object.assign([1, 2, 3], { x: 1 }), '0', a => { delete a[1]; }), keys(Object.defineProperty([1, 2, 3], 'x', { value: 1 }), '0', a => { a.length = 2; }),
    keys(resizable(Uint8Array), '1', to(12)), keys(resizable(Int32Array, 3), '1', to(16)), keys(resizable(BigInt64Array), '0', to(23)),
    keys(Object.assign(resizable(Float64Array), { x: 1 }), '0', to(16)), keys(new Uint8Array(3), '0', a => { a.buffer.transfer(); })].join(' ')
  ",
    )
    == "'0,2 0,1,3 0,1,2,6 0,2,x 0,1 0,1,2,3 0,1 0 0,x 0'"
}

// node has no such buffers yet
pub fn for_in_over_an_immutable_buffer_test() {
  assert run(
      "
  var a = new Uint8Array(new ArrayBuffer(3).transferToImmutable()), r = []; for (var k in a) r.push(k); r.join()
  ",
    )
    == "'0,1,2'"
}
