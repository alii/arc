//// Reading, writing and looking for properties with operators on a proxy, which
//// threaded code does without going through the builtins.

import arc/engine.{Returned}

const start =
  "
  var out = [];
  const log = (...v) => { out.push(v.join(' ')); };
"

fn logged(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(engine.new(), start <> source <> ";out.join(', ')")
  engine.inspect(eng, value)
}

pub fn traps_are_given_what_the_operators_have_test() {
  assert logged(
      "const s = Symbol('s'), seen = (k) => typeof k === 'symbol' ? '@' : typeof k + k;
  const target = { x: 1, get own() { return this.x + 1; } };
  const handler = {
    get(t, k, r) { log('get', seen(k), t === target, r === proxy, this === handler); return Reflect.get(t, k, r); },
    set(t, k, v, r) { log('set', seen(k), v, t === target, r === proxy); t[k] = v; return true; },
    has(t, k) { log('has', seen(k)); return k in t; },
  };
  const proxy = new Proxy(target, handler), key = 'x';
  log(proxy.x, proxy[key], proxy[7], proxy[s], proxy.own);
  log(proxy.y = 2, proxy['z' + 1] = 3, proxy[5] = 4, proxy[s] = 5, proxy.x++, proxy.x += 2);
  log('x' in proxy, 9 in proxy, s in proxy, typeof proxy, typeof new Proxy(() => 1, {}), typeof new Proxy(new Proxy(class {}, {}), {}));",
    )
    == "'get stringx true true true, get stringx true true true, get string7 true true true, get @ true true true, get stringown true true true, get stringx true true true, 1 1   2, set stringy 2 true true, set stringz1 3 true true, set string5 4 true true, set @ 5 true true, get stringx true true true, set stringx 2 true true, get stringx true true true, set stringx 4 true true, 2 3 4 5 1 4, has stringx, has string9, has @, true false true object function function'"
}

pub fn what_has_no_trap_reaches_the_target_test() {
  assert logged(
      "const inner = { base: 2, get twice() { return this.base * 2; }, set twice(v) { this.got = v; } };
  const plain = new Proxy(new Proxy(inner, {}), { get: undefined, has: null });
  const heir = Object.create(plain, { base: { value: 5 } });
  log(plain.base, plain.twice, plain.nothing, plain[3], 'base' in plain, 3 in plain, heir.twice, 'twice' in heir);
  plain.twice = 7; plain.added = 1; log(inner.got, inner.added, plain.toString === Object.prototype.toString);
  const list = new Proxy([1, 2], {}); list.push(3); list[3] = 4; log(list.length, list.join(), list[1], 2 in list, 9 in list);",
    )
    == "'2 4   true false 10 true, 7 1 true, 4 1,2,3,4 2 true false'"
}

pub fn traps_must_agree_with_what_is_fixed_in_the_target_test() {
  assert logged(
      "(function () { 'use strict';
  const tries = [
    () => p.fixed, () => p.open, () => p.hidden, () => (p.fixed = 1), () => (p.fixed = 2), () => (p.hidden = 1), () => (p.no = 1), () => (p['no'] = 1),
    () => 'fixed' in p, () => 'open' in p, () => 'lacking' in p,
  ];
  const t = Object.defineProperties({ open: 1 }, { fixed: { value: 1 }, hidden: { set: undefined, get: undefined } });
  const p = new Proxy(t, { get: () => 2, set: (t, k) => k !== 'no', has: () => false });
  const all = () => tries.map((f) => { try { return f(); } catch (e) { return e.name; } }).join();
  log(all()); Object.preventExtensions(t); log(all());
  })();",
    )
    == "'TypeError,2,TypeError,1,TypeError,TypeError,TypeError,TypeError,TypeError,false,false, TypeError,2,TypeError,1,TypeError,TypeError,TypeError,TypeError,TypeError,TypeError,false'"
}

pub fn handlers_that_throw_or_are_no_use_test() {
  assert logged(
      "const bad = (h) => { const p = new Proxy({ a: 1 }, h); return [() => p.a, () => (p.a = 1), () => 'a' in p].map((f) => { try { return f(); } catch (e) { return e.message ?? e; } }).join(); };
  log(bad({ get: 1, set: 'x', has: {} }));
  log(bad({ get() { throw 'g'; }, set() { throw 's'; }, has() { throw 'h'; } }));
  log(bad({ get get() { throw 'late'; } }));
  const gone = Proxy.revocable({ a: 1 }, {}); gone.revoke();
  for (const f of [() => gone.proxy.a, () => (gone.proxy.a = 1), () => 'a' in gone.proxy, () => typeof gone.proxy]) { try { log(f()); } catch (e) { log(e.name); } }",
    )
    == "'\\'get\\' trap of proxy handler is not a function,\\'set\\' trap of proxy handler is not a function,\\'has\\' trap of proxy handler is not a function, g,s,h, late,1,true, TypeError, TypeError, TypeError, object'"
}

pub fn traps_run_like_any_other_call_test() {
  assert logged(
      "function* steps(p) { yield p.a; p.b = yield p.c; yield 'd' in p; }
  const made = new Proxy({ a: 1 }, { get(t, k) { const junk = []; for (let i = 0; i < 9000; i++) junk.push({ i }); return [k, junk.length, t.a]; }, set(t, k, v) { for (let i = 0; i < 9000; i++) ({ i }); t[k] = v; return true; } });
  const g = steps(made); log(g.next().value, g.next().value, g.next('v').value, Object.keys(made));
  const deep = new Proxy({}, { get(t, k, r) { return k === 'n0' ? 0 : 1 + r['n' + (k.slice(1) - 1)]; } }); log(deep.n200);
  const where = new Proxy({}, { get: function trap() { return new Error('x').stack.split('\\n').length; } }); log((function outer() { return where.a; })());",
    )
    == "'a,9000,1 c,9000,1 false a,b, 200, 4'"
}
