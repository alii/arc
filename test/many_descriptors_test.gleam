//// Object.defineProperties, Object.create with properties and
//// Object.getOwnPropertyDescriptors, on objects of each kind.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const helpers =
  "
  const flags = d => 'writable' in d ? (typeof d.value === 'function' ? 'fn' : String(d.value)) + +d.writable + +d.enumerable + +d.configurable : typeof d.get + typeof d.set + +d.enumerable + +d.configurable;
  const all = o => { const ds = Object.getOwnPropertyDescriptors(o); return Object.getPrototypeOf(ds) === Object.prototype && Reflect.ownKeys(ds).map(k => String(k) + '=' + flags(ds[k])).join() };
  const thrown = f => { try { return f() } catch (e) { return e.constructor.name } };
"

pub fn each_kind_of_object_is_described_test() {
  assert result(helpers <> "
  const s = Symbol('s'), many = {}; for (let i = 0; i < 40; i++) many['k' + i] = i;
  class A { x = 1; #hidden = 2; m() { } get g() { return 1 } static t = 1 }
  [{}, { a: 1, [s]: 2 }, { b: 1, get a() { return 1 }, 2: 'two' }, Object.freeze({ a: 1 }), Object.seal({ a: 1 }), Object.preventExtensions({ a: 1 }), [1, , 3], Object.freeze([1]), new A, A.prototype, 'aé', new String('b'), 5, new Uint8Array([7]), Object.create({ up: 1 }, { own: { value: 1 } })]
    .map(all).join(' ; ') + ' ; ' + all(many).length + thrown(() => all(null)) + all(new Proxy({ p: 1 }, { ownKeys: () => ['p'] }))") == "' ; a=1111,Symbol(s)=2111 ; 2=two111,b=1111,a=functionundefined11 ; a=1010 ; a=1110 ; a=1111 ; 0=1111,2=3111,length=3100 ; 0=1010,length=1000 ; x=1111 ; constructor=fn101,m=fn101,g=functionundefined01 ; 0=a010,1=é010,length=2000 ; 0=b010,length=1000 ;  ; 0=7111 ; own=1000 ; 379TypeErrorp=1111'"
}

pub fn what_was_described_is_defined_again_test() {
  assert result(helpers <> "
  const copy = (to, from) => Object.defineProperties(to, Object.getOwnPropertyDescriptors(from)), s = Symbol('s');
  const plain = copy({ a: 1, b: 2 }, { b: 3, c: 4, [s]: 5 }); plain.d = 6; const seen = [];
  const own = copy({}, { get g() { return this.v }, set g(v) { this.v = v }, v: 1 }); own.g = 9;
  [all(plain), all(own), own.g, all(copy([1], { 1: 'one', 3: 'three' })), thrown(() => copy([1], { length: 3 })), all(copy(Object.create({ set a(v) { seen.push(v) } }), { a: 1 })) + seen, thrown(() => copy(Object.freeze({ a: 1 }), { a: 2 })), thrown(() => copy(Object.preventExtensions({ a: 1 }), { a: 2, b: 1 })), all(copy({}, [1, 2])), all(copy({}, 'hi'))].join(' ; ')") == "'a=1111,b=3111,c=4111,d=6111,Symbol(s)=5111 ; g=functionfunction11,v=9111 ; 9 ; 0=1111,1=one111,3=three111,length=4100 ; TypeError ; a=1111 ; TypeError ; TypeError ; 0=1111,1=2111,length=2100 ; 0=h010,1=i010,length=2000'"
}

pub fn all_descriptors_are_read_before_any_is_used_test() {
  assert result(helpers <> "
  const o = { value: 1 }, log = [];
  Object.defineProperties(o, { value: { value: 'new' }, b: o });
  const kept = {}, bad = thrown(() => Object.defineProperties(kept, { a: { value: 1 }, b: { get: 5 } }));
  const read = thrown(() => Object.defineProperties(kept, { a: { value: 1 }, b: { get value() { log.push('value'); return 2 }, get writable() { log.push('writable'); throw new RangeError() } } }));
  Object.prototype.enumerable = true; const inherited = Object.defineProperties({}, { a: { value: 1 } }); delete Object.prototype.enumerable;
  function A() { } function B() { }
  const made = Object.create(A.prototype, { constructor: { value: B, writable: true, configurable: true }, 1: { value: 'one' } });
  [all(o), bad, read, log, all(kept), Object.keys(inherited), made.constructor === B, Object.keys(made).length, made instanceof A, made[1], all(Object.create(null, { a: { value: 1, writable: true, enumerable: true, configurable: true } })), all(Object.create({}, undefined)), thrown(() => Object.create({}, null)), thrown(() => Object.defineProperties({}, { a: 1 })), Object.keys(Object.defineProperties({}, Object.defineProperty({ b: { enumerable: true } }, 'a', { value: 1 })))].join(' ; ')") == "'value=new111,b=1000 ; TypeError ; RangeError ; value,writable ;  ; a ; true ; 0 ; true ; one ; a=1111 ;  ; TypeError ; TypeError ; b'"
}
