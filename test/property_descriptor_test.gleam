import arc/engine
import gleam/string

fn value_of(source: String) -> String {
  let assert Ok(#(engine.Returned(value:), engine)) =
    engine.eval(engine.new(), source)
  engine.inspect(engine, value)
}

/// what a proxy is asked goes the long way, so both ways have to agree
pub fn defining_gives_what_it_gives_through_a_proxy_test() {
  let source =
    "const g = function () { return 1 }, s = function () {};
     const fields = {
       value: [1, undefined, 'é'],
       writable: [true, false, 0, 'x'],
       get: [g, undefined, 1],
       set: [s, undefined],
       enumerable: [true, false],
       configurable: [true, false, null],
     };
     const descs = [{}];
     for (const [name, values] of Object.entries(fields))
       for (const desc of descs.slice())
         if (!('value' in desc || 'writable' in desc) || descs.length < 200)
           for (const value of values) descs.push({ ...desc, [name]: value });
     const key = Symbol('k');
     const starts = [
       () => ({}),
       () => ({ a: 1, x: 5, b: 2 }),
       () => ({ get x() { return 3 }, b: 2 }),
       () => Object.defineProperty({}, 'x', { value: 7 }),
       () => Object.defineProperty({}, 'x', { value: 7, writable: true }),
       () => Object.defineProperty({}, 'x', { get: g, enumerable: true }),
       () => Object.preventExtensions({ a: 1 }),
       () => Object.seal({ x: 1 }),
       () => Object.freeze({ x: 1 }),
       () => Object.create({ x: 1 }),
       () => Object.create(null),
       () => new (class { #p = 1; x = 2 })(),
       () => [1, 2],
       () => function x() {},
     ];
     const show = (o) => Reflect.ownKeys(o).map((k) => {
       const d = Object.getOwnPropertyDescriptor(o, k);
       const e = Reflect.getOwnPropertyDescriptor(new Proxy(o, {}), k);
       const text = (d) => Object.keys(d).map((f) => f + '=' +
         (d[f] === g ? 'g' : d[f] === s ? 's' : typeof d[f] + String(d[f]))).join();
       if (text(d) !== text(e)) return 'differs';
       return String(k) + ':' + text(d);
     }).join(';');
     const define = (start, key, desc) => {
       const o = start();
       let got;
       try { got = Object.defineProperty(o, key, desc) === o } catch (e) { got = e.message }
       return got + '|' + show(o) + '|' + Object.isExtensible(o) + Object.keys(o);
     };
     let count = 0, wrong = [];
     for (const start of starts)
       for (const at of ['x', key, 'longer name', '7', 'length', 'constructor'])
         for (const desc of at === 'x' ? descs : descs.slice(0, 40)) {
           count++;
           if (define(start, at, desc) !== define(start, at, new Proxy(desc, {})))
             wrong.push(start + String(at) + JSON.stringify(desc));
         }
     wrong.slice(0, 3).join() + (count > 5000)"
  assert value_of(source) == "'true'"
}

pub fn a_name_on_object_prototype_is_seen_test() {
  assert value_of(
      "const o = {}, seen = [];
       const before = Object.defineProperty({}, 'x', { value: 1 });
       Object.prototype.enumerable = true;
       Object.defineProperty(o, 'x', { value: 1 });
       delete Object.prototype.enumerable;
       Object.defineProperty(Object.prototype, 'writable',
         { get() { seen.push(this.value); return true }, configurable: true });
       Object.defineProperty(o, 'y', { value: 2 });
       delete Object.prototype.writable;
       const d = Object.getOwnPropertyDescriptor(o, 'y');
       [Object.keys(before), Object.keys(o), d.writable, seen].join('|')",
    )
    == "'|x|true|2'"
}

pub fn a_function_keeps_what_it_was_given_test() {
  assert value_of(
      "const make = (n) => Object.defineProperty({}, 'n', { get: () => n, enumerable: true });
       const made = [];
       for (let i = 0; i < 3000; i++) made.push(make(i));
       let sum = 0;
       for (const m of made) sum += m.n + Object.getOwnPropertyDescriptor(m, 'n').get();
       sum",
    )
    == string.inspect(2 * { 2999 * 3000 / 2 })
}
