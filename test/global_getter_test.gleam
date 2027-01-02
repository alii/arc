import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn getters_on_the_global_object_test() {
  assert run(
      "
  var out = [], count = 0;
  function attempt(f) { try { out.push(String(f())); } catch (e) { out.push(e.constructor.name); } }
  function getter(name, get, on) { Object.defineProperty(on || globalThis, name, { get: get, configurable: true }); }
  getter('counted', function () { return ++count; });
  getter('strictThis', function () { 'use strict'; return this === globalThis; });
  getter('sloppyThis', function () { return this === globalThis; });
  getter('failing', function () { throw new RangeError('x'); });
  getter('native', Object.getOwnPropertyDescriptor(Map.prototype, 'size').get);
  getter('inherited', () => 'from the prototype', Object.prototype);
  Object.defineProperty(globalThis, 'onlySet', { set(v) {}, configurable: true });
  function all() {
    attempt(() => counted + counted);
    attempt(() => strictThis);
    attempt(() => sloppyThis);
    attempt(() => failing);
    attempt(() => native);
    attempt(() => inherited);
    attempt(() => onlySet);
    attempt(() => typeof counted);
    attempt(() => counted.toFixed(1));
  }
  all(); all();
  Object.defineProperty(globalThis, 'counted', { value: 'data' });
  attempt(() => counted);
  delete globalThis.counted;
  attempt(() => counted);
  delete Object.prototype.inherited;
  attempt(() => inherited);
  out.join()
  ",
    )
    == "'3,true,true,RangeError,TypeError,from the prototype,undefined,number,4.0,11,true,true,RangeError,TypeError,from the prototype,undefined,number,8.0,data,ReferenceError,ReferenceError'"
}

pub fn a_global_getter_between_two_yields_test() {
  assert run(
      "
  Object.defineProperty(globalThis, 'box', { get() { let n = 0; for (const x of [1, 2, 3]) n += x; return n; } });
  function* gen() { const a = [1, box, (yield box), box]; return a.join(); }
  const it = gen();
  [it.next().value, it.next('in').value].join(';')
  ",
    )
    == "'6;1,6,in,6'"
}
