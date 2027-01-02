//// What functions say their name and length are, before and after that is changed.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const both = (...list) => list.map(f => JSON.stringify(f.name) + f.length).join();
"

pub fn of_every_kind_test() {
  assert result(made <> "
  const o = { m(a) {}, get g() { return 1; }, plain: (a, b = 1, c) => 1, async *ag(a, b) {} }, k = Symbol('sym');
  class A { constructor(a, b) {} static s(...r) {} #p() {} static q = function () {}; static p(x) { return x.#p; } [k](a) {} }
  class B extends A {}
  const first = both(o.m, o.plain, o.ag, A, B, A.s, A.q, A.p(new A), A.prototype[k], function () {}, (() => {}), Math.max, Array, [].map, new Function('a', 'b', ''), Object.getOwnPropertyDescriptor(o, 'g').get, A.bind(0, 1), Symbol.prototype[Symbol.toPrimitive]);
  first + ';' + new B().constructor.name + ';' + new A().constructor.length
") == "'\"m\"1,\"plain\"1,\"ag\"2,\"A\"2,\"B\"0,\"s\"0,\"q\"0,\"#p\"0,\"[sym]\"1,\"\"0,\"\"0,\"max\"2,\"Array\"1,\"map\"1,\"anonymous\"2,\"get g\"0,\"bound A\"1,\"[Symbol.toPrimitive]\"1;B;2'"
}

pub fn after_a_change_test() {
  assert result(made <> "
  const f = function (a) {}, g = (a, b) => {}, h = Math.min, out = [];
  f.name = 'no'; out.push(both(f));
  Object.defineProperty(f, 'name', { value: 'yes' }); Object.defineProperty(f, 'length', { get() { return 7; } }); out.push(both(f));
  delete g.name; delete g.length; out.push(both(g));
  delete h.name; out.push(JSON.stringify(h.name), h.length);
  class S { static name = 'own'; static length() {} } out.push(S.name, typeof S.length);
  class N { static name() { return 'called'; } } out.push(N.name(), N.length);
  const named = {}; named.late = function () {}; let later; later = () => {}; out.push(both(named.late, later));
  const p = function () { 'use strict'; }; p.prototype.x = 1; p.other = 2; out.push(both(p), Object.getOwnPropertyNames(p).join('+'));
  out.join()
") == "'\"f\"1,\"yes\"7,\"\"0,\"\",2,own,function,called,0,\"\"0,\"later\"0,\"p\"0,length+name+prototype+other'"
}

pub fn inherited_test() {
  assert result(made <> "
  const f = function base(a) {}, o = Object.create(f), a = Object.setPrototypeOf(() => 1, f);
  delete a.name; delete a.length;
  const proxied = new Proxy(f, {}), bound = f.bind(null, 1, 2);
  [o.name, o.length, a.name, a.length, proxied.name, proxied.length, bound.name, bound.length, Function.prototype.name === '', Function.prototype.length].join()
") == "'base,1,base,1,base,1,bound base,0,true,0'"
}

pub fn in_a_loop_test() {
  assert result(made <> "
  const fs = [function one(a) {}, (a, b) => 1, class three {}, Math.max, parseInt.bind(0)], out = {};
  for (let i = 0; i < 50; i++) { const f = fs[i % 5]; if (i === 30) Object.defineProperty(fs[0], 'name', { value: 'uno' }); out[f.name + f.length] = (out[f.name + f.length] || 0) + 1; }
  JSON.stringify(out)
") == "'{\"2\":10,\"one1\":6,\"three0\":10,\"max2\":10,\"bound parseInt2\":10,\"uno1\":4}'"
}
