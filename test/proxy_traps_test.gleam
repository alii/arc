//// What a trap answers must agree with what is fixed in the target. The engine looks
//// only where something can be fixed, so this goes through targets of every sort

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

const targets =
  "
  const fixed = (o, k, d) => Object.defineProperty(o, k, d);
  class K { constructor() { this.a = 1 } }
  const targets = [() => ({}), () => ({ a: 1 }), () => new K, () => ({ get a() { return 1 } }), () => Object.freeze({ a: 1 }), () => Object.seal({ a: 1 }),
    () => Object.preventExtensions({ a: 1 }), () => fixed({}, 'a', { value: 1 }), () => fixed({}, 'a', { value: 1, writable: true }), () => fixed({}, 'a', { value: 1, configurable: true }),
    () => fixed({}, 'a', { set() {} }), () => fixed({}, 'a', { get() { return 1 } }), () => fixed({ a: 1 }, 'b', { value: 1 }), () => fixed([], 'a', { value: 1 }), () => fixed(() => 1, 'a', { value: 1 }),
    () => fixed({}, Symbol.iterator, { value: 1 }), () => Object.create(Object.freeze({ a: 1 })), () => fixed({}, 1, { value: 1 }), () => new Proxy(Object.freeze({ a: 1 }), {})];
  const attempt = f => { try { return String(f()) } catch (e) { return e.name[0] } };
  const of = f => targets.map(t => attempt(() => f(t()))).join(' ');
"

pub fn an_answer_to_get_or_set_agrees_with_the_target_test() {
  assert run(targets <> "
  [of(t => new Proxy(t, { get: () => 2 }).a), of(t => new Proxy(t, { get: () => 1 }).a), of(t => new Proxy(t, { get() {} }).a), of(t => new Proxy(t, { get: () => 2 })[1]),
   of(t => new Proxy(t, { get: () => 2 })[Symbol.iterator]), of(t => Reflect.set(new Proxy(t, { set: () => true }), 'a', 2)), of(t => Reflect.set(new Proxy(t, { set: () => true }), 'a', 1)),
   of(t => Reflect.set(new Proxy(t, { set: () => false }), 'a', 2)), of(t => Reflect.set(new Proxy(t, { set: () => 1 }), 1, 2))].join('|')") == "'"
    <> "2 2 2 2 T 2 2 T 2 2 T 2 2 T T 2 2 2 T|"
    <> "1 1 1 1 1 1 1 1 1 1 T 1 1 1 1 1 1 1 1|"
    <> "undefined undefined undefined undefined T undefined undefined T undefined undefined undefined undefined undefined T T undefined undefined undefined T|"
    <> "2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 T 2|"
    <> "2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 T 2 2 2|"
    <> "true true true true T true true T true true true T true T T true true true T|"
    <> "true true true true true true true true true true true T true true true true true true true|"
    <> "false false false false false false false false false false false false false false false false false false false|"
    <> "true true true true true true true true true true true true true true true true true T true"
    <> "'"
}

pub fn the_keys_a_trap_lists_agree_with_the_target_test() {
  assert run(targets <> "
  const keys = list => of(t => '[' + Reflect.ownKeys(new Proxy(t, { ownKeys: () => list })).map(String) + ']');
  [keys(['a']), keys([]), keys(['a', 'b']), keys(['b', 'a', Symbol.iterator, 'length', 'name', '1']), keys(['a', 'a']), keys(['a', 1]), keys({ length: 2, 0: 'a', 1: 'c' }), keys([, 'a']), keys(1)].join('|')") == "'"
    <> "[a] [a] [a] [a] [a] [a] [a] [a] [a] [a] [a] [a] T T [a] T [a] T [a]|"
    <> "[] [] [] [] T T T T T [] T T T T T T [] T T|"
    <> "[a,b] [a,b] [a,b] [a,b] T T T [a,b] [a,b] [a,b] [a,b] [a,b] [a,b] T [a,b] T [a,b] T T|"
    <> "[b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] T T T [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] [b,a,Symbol(Symbol.iterator),length,name,1] T|"
    <> "T T T T T T T T T T T T T T T T T T T|"
    <> "T T T T T T T T T T T T T T T T T T T|"
    <> "[a,c] [a,c] [a,c] [a,c] T T T [a,c] [a,c] [a,c] [a,c] [a,c] T T [a,c] T [a,c] T T|"
    <> "T T T T T T T T T T T T T T T T T T T|"
    <> "T T T T T T T T T T T T T T T T T T T"
    <> "'"
}
