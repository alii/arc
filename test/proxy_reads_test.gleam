//// Proxies: what their traps are called with and may answer, where no code but
//// theirs runs and where a trap changes things on the way.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const log = [];
  const attempt = f => { try { return String(f()); } catch (e) { return e instanceof Error ? e.name : 'threw ' + e; } };
  const why = f => { try { return String(f()); } catch (e) { return e.name + ': ' + e.message.replaceAll(\"'\", ''); } };
"

pub fn what_traps_are_called_with_test() {
  assert result(made <> "
  const t = { a: 1 }, h = {
    get(...args) { log.push('get', this === h, args[0] === t, args[1], args[2] === p, args.length); return Reflect.get(...args); },
    set(...args) { log.push('set', this === h, args[0] === t, args[1], args[2], args[3] === p, args.length); return Reflect.set(...args); },
    apply(...args) { log.push('apply', this === h, args[1] === 7, Array.isArray(args[2]), args[2].join('+')); return args[2].length; }
  };
  const p = new Proxy(t, h), f = new Proxy(function () {}, h);
  p.a; p[0]; p['1.5']; p.a = 2; p[3] = 4; f.call(7, 1, 2); f();
  log.push(t.a, t[3], p.length);
  log.join()
") == "'get,true,true,a,true,3,get,true,true,0,true,3,get,true,true,1.5,true,3,set,true,true,a,2,true,4,set,true,true,3,4,true,4,get,true,false,call,false,3,apply,true,true,true,1+2,apply,true,false,true,,get,true,true,length,true,3,2,4,'"
}

pub fn a_loop_of_reads_and_writes_test() {
  assert result(made <> "
  const p = new Proxy({ n: 0, list: [] }, { get(t, k, r) { return Reflect.get(t, k, r); }, set(t, k, v, r) { return Reflect.set(t, k, v, r); } });
  const bare = new Proxy([], {});
  for (let i = 0; i < 100; i++) { p.n += i; p.n++; p['k' + i % 3] = p.n; bare.push(i); bare[i % 7] = bare.length; }
  [p.n, Object.keys(p), p.k0 + p.k1 + p.k2, bare.length, bare.slice(0, 8)].join()
") == "'5050,n,list,k0,k1,k2,14851,100,99,100,94,95,96,97,98,7'"
}

pub fn reads_that_a_trap_may_not_answer_test() {
  assert result(made <> "
  const t = Object.defineProperties({ free: 1 }, { fixed: { value: 1 }, set: { set(v) {} }, got: { get() { return 2; } } });
  const p = new Proxy(t, { get() { return 5; } }), q = new Proxy(Object.freeze([1, 2]), { get(t, k) { return k === 'length' ? 9 : k === '0' ? 1 : 3; } });
  const read = [() => p.free, () => p.fixed, () => p.set, () => p.got, () => p.none, () => q[0], () => q[1], () => q.length, () => q[2]];
  read.map(attempt).join(' ; ')
") == "'5 ; TypeError ; TypeError ; 5 ; 5 ; 1 ; TypeError ; TypeError ; 3'"
}

pub fn writes_that_a_trap_may_not_claim_test() {
  assert result(made <> "
  const t = Object.defineProperties({ free: 1 }, { fixed: { value: 1 }, got: { get() { return 2; }, set: undefined }, both: { get() { return 2; }, set(v) { log.push('setter ' + v); }, configurable: false } });
  const p = new Proxy(t, { set() { return true; } });
  const write = [() => p.free = 2, () => p.fixed = 2, () => p.fixed = 1, () => p.got = 1, () => p.both = 1, () => p.none = 1];
  write.map(f => why(f).replace('and non-writable accessor', 'accessor')).join(' ; ') + log
") == "'2 ; TypeError: set on proxy: trap returned truish for property fixed which exists in the proxy target as a non-configurable and non-writable data property with a different value ; 1 ; TypeError: set on proxy: trap returned truish for property got which exists in the proxy target as a non-configurable accessor property without a setter ; 1 ; 1'"
}

pub fn a_write_that_a_trap_refuses_test() {
  assert result(made <> "
  const p = new Proxy({}, { set() { return 0; } });
  const loose = new Function('p', 'return p.x = 1')(p), no = () => { 'use strict'; p.x = 1; }, at = () => { 'use strict'; p[2] = 1; };
  [loose, 'x' in p, why(no), why(at)].join(' ; ')
") == "'1 ; false ; TypeError: set on proxy: trap returned falsish for property x ; TypeError: set on proxy: trap returned falsish for property 2'"
}

pub fn handlers_of_every_kind_test() {
  assert result(made <> "
  const t = { a: 1 }, get = (t, k) => 'own ' + k;
  const p = h => attempt(() => { const p = new Proxy(t, h); return p.a + '/' + p.b; });
  class Handler { get(t, k) { return super.toString === Object.prototype.toString && k; } }
  [p(Reflect), p({ get: undefined }), p({ get: null }), p({ get: 5 }), p(Object.create({ get })), p({ get get() { log.push('asked'); return get; } }), p(new Handler),
    p(new Proxy({ get }, {})), p(new Proxy({ get }, { get(t, k) { log.push('handler ' + k); return t[k]; } })), p({ get: get.bind(0) }), p({ get: new Proxy(get, {}) }), p({ get: Math.max }),
    p({ get: class {} }), p({ get: async () => 1 }), String(new Proxy(t, { get: function* (t, k) { yield k; } }).a.next().value), log].join(' ; ')
") == "'1/undefined ; 1/undefined ; 1/undefined ; TypeError ; own a/own b ; own a/own b ; a/b ; own a/own b ; own a/own b ; own a/own b ; own a/own b ; TypeError ; TypeError ; [object Promise]/[object Promise] ; a ; asked,asked,handler get,handler get'"
}

pub fn traps_that_change_things_test() {
  assert result(made <> "
  const t = { a: 1 }, h = { get(t, k, r) { delete h.get; Object.defineProperty(t, k, { value: 'fixed', writable: false, configurable: false }); return 'mine'; } }, p = new Proxy(t, h);
  const first = attempt(() => p.a), then = attempt(() => p.a), { proxy, revoke } = Proxy.revocable({ a: 1, b: 2 }, { get(t, k) { revoke(); return t[k]; } });
  const f = Proxy.revocable(() => 1, {}), set = new Proxy({}, { set(t, k, v) { Object.defineProperty(t, k, { value: 'other' }); return true; } });
  f.revoke();
  [first, then, attempt(() => proxy.a), attempt(() => proxy.b), attempt(() => proxy.b = 1), attempt(() => f.proxy()), typeof f.proxy, attempt(() => set.q = 1)].join(' ; ')
") == "'TypeError ; fixed ; 1 ; TypeError ; TypeError ; TypeError ; function ; TypeError'"
}

pub fn proxies_of_proxies_test() {
  assert result(made <> "
  const layer = (t, name) => new Proxy(t, { get(t, k, r) { log.push(name + (r === outer)); return Reflect.get(t, k, r); }, has(t, k) { log.push(name + '?'); return k in t; } });
  const t = { a: 1, get self() { return this === outer; } }, outer = layer(new Proxy(layer(t, 'in'), {}), 'out');
  [outer.a, outer.self, 'a' in outer, 'b' in outer, log].join()
") == "'1,true,true,false,outtrue,intrue,outtrue,intrue,out?,in?,out?,in?'"
}

pub fn a_proxy_that_others_inherit_from_test() {
  assert result(made <> "
  const p = new Proxy({ a: 1 }, { get(t, k, r) { log.push('get ' + String(k), r === o); return Reflect.get(t, k, r); }, set(t, k, v, r) { log.push('set ' + k, r === o); return Reflect.set(t, k, v, r); }, has(t, k) { log.push('has ' + k); return k in t; } });
  const o = Object.create(p);
  o.b = 1; o.b = 2; o.a; o.a = 3; 'zz' in o; o[0] = 1;
  class Made extends function () { return p; } { #own = 8; static of(x) { return x.#own; } }
  log.push(Object.keys(o), Made.of(new Made));
  log.join()
") == "'set b,true,get a,true,set a,true,has zz,set 0,true,0,b,a,8'"
}

pub fn errors_go_to_who_reads_test() {
  assert result(made <> "
  const p = new Proxy({}, { get(t, k) { throw new RangeError('no ' + k); }, set(t, k) { throw 'set ' + k; }, has() { throw 1; } });
  const out = [], f = new Proxy(() => 1, { apply() { throw 'apply'; } });
  for (const k of ['a', 'b']) { try { p[k]; } catch (e) { out.push(e.message); } finally { out.push('finally'); } try { p[k] = 1; } catch (e) { out.push(e); } }
  try { f(); } catch (e) { out.push(e); }
  function* g() { try { yield p.c; } catch (e) { yield e.message; } return new Proxy({ d: 4 }, {}).d; }
  for (const it = g(), all = [it.next(), it.next(), it.next()]; all.length;) out.push(all.shift().value);
  out.join()
") == "'no a,finally,set a,no b,finally,set b,apply,no c,4,'"
}

pub fn traps_without_end_test() {
  assert result(made <> "
  const p = new Proxy({}, { get(t, k, r) { return r[k]; }, set(t, k, v, r) { r[k] = v; return true; } }), f = new Proxy(() => 1, { apply() { return f(); } });
  const name = f => { try { f(); } catch (e) { return e.name; } };
  [name(() => p.a), name(() => p.a = 1), name(() => f())].join()
") == "'RangeError,RangeError,RangeError'"
}

pub fn calls_through_a_proxy_test() {
  assert result(made <> "
  class A { constructor(x) { this.x = x; } static make(x) { return new this(x); } m() { return this === p ? 'proxy' : 'target'; } }
  const C = new Proxy(A, {}), f = new Proxy(function () { return [this === o, ...arguments]; }, {}), o = { f };
  const p = new Proxy(new A(1), {}), plain = new Proxy({}, { apply() { return 1; } });
  const k = new Proxy(A, { construct(t, args, target) { return target === k ? { args } : 5; } });
  class D extends k {}
  [new C(3).x, C.make(4).x, o.f(1, 2), f(1).length, p.m(), [1, 2].map(new Proxy(x => x * 2, {})), attempt(() => plain()), attempt(() => C()), new k(1, 2).args, attempt(() => new D)].join(' ; ')
") == "'3 ; 4 ; true,1,2 ; 2 ; proxy ; 2,4 ; TypeError ; TypeError ; 1,2 ; TypeError'"
}

pub fn kept_through_collections_test() {
  assert result(made <> "
  const p = new Proxy({}, { get(t, k) { t.x = { deep: { k } }; for (let i = 0; i < 30; i++) [{}]; return t.x; }, set(t, k, v) { for (let i = 0; i < 30; i++) [{}]; t[k] = v; return true; } });
  let n = 0;
  for (let i = 0; i < 4000; i++) { n += p.foo.deep.k.length; p.y = { i }; }
  n + ' ' + p.foo.deep.k
") == "'12000 foo'"
}

pub fn a_list_of_keys_test() {
  assert result(made <> "
  const list = keys => attempt(() => Object.keys(new Proxy({ a: 1, b: 2 }, { ownKeys() { return keys; } }))), t = Object.preventExtensions({ a: 1, b: 2 });
  const tight = keys => attempt(() => Reflect.ownKeys(new Proxy(t, { ownKeys() { return keys; } })));
  const fixed = Object.defineProperty({ a: 1 }, 'z', { value: 1 }), must = keys => attempt(() => Reflect.ownKeys(new Proxy(fixed, { ownKeys() { return keys; } })));
  const many = Array.from({ length: 2000 }, (_, i) => 'k' + i);
  [list(['b', 'a', 'c']), list(['a', 'a']), list([1]), tight(['b', 'a']), tight(['a']), tight(['a', 'b', 'c']), must(['z']), must(['a']), Reflect.ownKeys(new Proxy({}, { ownKeys: () => many })).length].join(' ; ')
") == "'b,a ; TypeError ; TypeError ; b,a ; TypeError ; TypeError ; z ; TypeError ; 2000'"
}

pub fn loops_over_proxied_arrays_test() {
  assert result(made <> "
  const t = [1, , 3], seen = [], p = new Proxy(t, { get(t, k, r) { seen.push(String(k)); return Reflect.get(t, k, r); } });
  for (const x of p) log.push(x);
  const [a, ...rest] = p, bare = new Proxy([4, 5], {});
  log.push(a, rest.length, [...bare].join('+'), Math.max(...bare), new Set(bare).size, [...bare.entries()].join('+'), [...bare.keys()].join('+'));
  [log.join(), seen.length, seen.slice(0, 7).join().replace('Symbol(Symbol.iterator)', '@')].join(' ; ')
") == "'1,,3,1,2,4+5,5,2,0,4+1,5,0+1 ; 16 ; @,length,0,length,1,length,2'"
}

pub fn iterators_over_anything_test() {
  assert result(made <> "
  const over = o => Array.prototype[Symbol.iterator].call(o), out = [];
  const grows = { length: 2, 0: 'a', get 1() { this.length = 4; return 'b'; }, 3: 'd' };
  out.push([...over(grows)].join(), [...over('hé!')].join(), [...over({ length: 2.9 })].length, [...over({})].length, [...over(5)].length);
  const fails = { get length() { if (log.length > 1) throw 'length'; log.push(0); return 9; }, 0: 1, 1: 2, 2: 3 };
  for (const way of [it => { for (const x of it) out.push(x); }, it => [...it], it => { let a, b, c; [a, b, c] = it; }, it => new Map(new Set(it))]) { log.length = 0; try { way(over(fails)); } catch (e) { out.push(e); } }
  const it = over([1, 2]); it.next(); it.next(); it.next(); out.push(it.next().done, over(grows).next().value, attempt(() => it.next.call({})));
  out.join()
") == "'a,b,,d,h,é,!,2,0,0,1,2,length,length,length,length,true,a,TypeError'"
}

pub fn array_methods_of_a_proxied_array_test() {
  assert result(made <> "
  const t = [3, 1, 2], p = new Proxy(t, { set(t, k, v, r) { log.push(k + '=' + v); return Reflect.set(t, k, v, r); }, deleteProperty(t, k) { log.push('-' + k); return delete t[k]; } });
  p.push(4, 5); p.pop(); p.sort(); p.unshift(0); p.splice(1, 2); p.length = 1; p.length = 1; p.push(p.length); delete t[0]; t[3] = 3; p.sort();
  [log.join(), t.join(), t.length, Array.isArray(p), JSON.stringify(p), p.concat([7]).join(), [].concat(p).length].join(' ; ')
") == "'3=4,4=5,length=5,-4,length=4,0=1,1=2,2=3,3=4,4=4,3=3,2=2,1=1,0=0,length=5,1=3,2=4,-4,-3,length=3,length=1,length=1,1=1,length=2,0=1,1=3,-2,-3 ; 1,3,, ; 4 ; true ; [1,3,null,null] ; 1,3,,,7 ; 4'"
}

pub fn writes_past_a_proxy_without_a_trap_test() {
  assert result(made <> "
  const fixed = Object.freeze({ a: 1 }), list = Object.defineProperty([1, 2], 'length', { writable: false });
  const set = (t, k, v, h) => { const p = new Proxy(t, h || {}); return attempt(() => { 'use strict'; p[k] = v; return Object.keys(t) + ' ' + t[k]; }); };
  const watched = { getOwnPropertyDescriptor(t, k) { log.push('look ' + k); return Reflect.getOwnPropertyDescriptor(t, k); }, defineProperty(t, k, d) { log.push('define ' + k + ' ' + Object.keys(d)); return Reflect.defineProperty(t, k, d); } };
  [set({}, 'a', 1), set(fixed, 'a', 2), set(fixed, 'b', 2), set([1], 3, 2), set(list, 'length', 2), set(list, 2, 2), set({ set a(v) { log.push('setter', v); } }, 'a', 5), set({ a: 1 }, 'a', 2, watched), set({}, 'b', 2, watched), set([1, 2, 3], 'length', 1), set([1], 'length', 1), log].join(' ; ')
") == "'a 1 ; TypeError ; TypeError ; 0,3 2 ; TypeError ; TypeError ; a undefined ; a 2 ; b 2 ; 0 1 ; 0 1 ; setter,5,look a,define a value,look b,define b value,writable,enumerable,configurable'"
}
