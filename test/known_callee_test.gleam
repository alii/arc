//// Calls go straight to the function the site called before, so these change
//// what it would call after it has settled.

import arc/compiler
import arc/engine.{Returned}
import arc/interp/entry
import arc/parser
import arc/rt/builtins as rt_builtins
import arc/rt/call.{NormalCompletion}
import arc/rt/gc as rt_gc
import arc/rt/inspect as rt_inspect
import arc/rt/types.{type Agent}
import gleam/int
import gleam/list
import rt_helpers

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const sites =
  "
  function method(o) { return o.get(); }
  function method1(o, x) { return o.get(x); }
  function method2(o, x, y) { return o.get(x, y); }
  function plain(f) { return f() }
  function each(f) {
    const seen = [];
    for (let i = 0; i < 40; i++) seen.push(f());
    return [...new Set(seen)].join();
  }
"

pub fn a_replaced_method_is_the_one_called_test() {
  assert result(sites <> "
    class A { get(x, y) { return 'old' + x + y; } }
    const a = new A();
    const all = () => method(a) + ' ' + method1(a, 1) + ' ' + method2(a, 1, 2);
    const before = each(all);
    A.prototype.get = function (x, y) { return 'new' + x + y; };
    const replaced = each(all);
    delete A.prototype.get;
    Object.prototype.get = () => 'above';
    const above = each(all);
    a.get = () => 'own';
    [before, replaced, above, each(all)].join(' | ')
  ") == "'oldundefinedundefined old1undefined old12 | newundefinedundefined new1undefined new12 | above above above | own own own'"
}

pub fn an_inherited_method_can_be_hidden_or_moved_test() {
  assert result(sites <> "
    class A { get() { return 'A' + this.n; } }
    class B extends A {}
    class C extends B { constructor() { super(); this.n = 1; } }
    const c = new C();
    const all = () => method(c) + method1(c, 0);
    const seen = [each(all)];
    B.prototype.get = function () { return 'B' + this.n; };
    seen.push(each(all));
    C.prototype.get = function () { return 'C' + this.n; };
    seen.push(each(all));
    delete C.prototype.get;
    Object.setPrototypeOf(C.prototype, { get() { return 'other' + this.n; } });
    seen.push(each(all));
    Object.setPrototypeOf(c, { get: () => 'arrow' });
    seen.push(each(all));
    seen.join(' ')
  ") == "'A1A1 B1B1 C1C1 other1other1 arrowarrow'"
}

pub fn a_getter_in_place_of_a_method_runs_test() {
  assert result(sites <> "
    class A { get() { return 'method'; } }
    const a = new A();
    const seen = [each(() => method(a))];
    let reads = 0;
    Object.defineProperty(A.prototype, 'get', { get() { reads++; return () => 'got'; } });
    seen.push(each(() => method(a)), reads);
    seen.join(' ')
  ") == "'method got 40'"
}

pub fn a_call_that_is_no_longer_one_throws_test() {
  assert result(sites <> "
    class A { get() { return 1; } }
    const a = new A();
    const seen = [each(() => method(a)), each(() => plain(() => 2))];
    A.prototype.get = 3;
    for (const f of [() => method(a), () => plain(4)]) {
      try { f(); } catch (e) { seen.push(e.name); }
    }
    seen.join(' ')
  ") == "'1 2 TypeError TypeError'"
}

pub fn closures_of_one_function_keep_their_own_captures_test() {
  assert result(sites <> "
    function make(n) {
      return { f: function () { return n; }, o: new (class { get() { return n; } })() };
    }
    const one = make(1), two = make(2);
    const seen = [
      each(() => plain(one.f)), each(() => plain(two.f)),
      each(() => method(one.o)), each(() => method(two.o)),
    ];
    seen.join(' ')
  ") == "'1 2 1 2'"
}

pub fn this_is_bound_as_the_callee_asks_test() {
  assert result(
      "
    function sloppy() { return typeof this; }
    function strict() { 'use strict'; return typeof this; }
    const o = { sloppy, strict };
    String.prototype.sloppy = sloppy;
    String.prototype.strict = strict;
    const seen = new Set();
    for (let i = 0; i < 40; i++) {
      seen.add([sloppy(), strict(), o.sloppy(), o.strict(), 's'.sloppy(), 's'.strict()].join());
    }
    [...seen].join(' ')
  ",
    )
    == "'object,undefined,object,object,object,string'"
}

pub fn deep_recursion_through_a_settled_call_throws_test() {
  assert result(
      "
    class A { down(n) { return n === 0 ? 0 : 1 + this.down(n - 1); } }
    const a = new A();
    for (let i = 0; i < 40; i++) a.down(20);
    let name;
    try { a.down(1e7); } catch (e) { name = e.name; }
    a.down(100) + name
  ",
    )
    == "'100RangeError'"
}

fn run_script(st: Agent, source: String) -> #(String, Agent) {
  let assert Ok(#(body, scopes)) = parser.parse_script(source)
  let assert Ok(template) = compiler.compile_script(body, scopes)
  let assert #(NormalCompletion(value), st) = entry.run_script(st, template)
  #(rt_inspect.describe(st, value), st)
}

// a full collection hands out the ids of dead cells again, so what `make` builds
// can look just like what it built the time before
pub fn a_new_function_is_not_taken_for_a_dead_one_test() {
  let st = rt_builtins.new_agent(rt_helpers.quiet_hooks()) |> entry.link
  let #(_, st) = run_script(st, sites <> "
    function field(o) { const f = o.f; return f(); }
    function make(n) {
      function A() { this.x = 0; }
      A.prototype = { get: () => n };
      function B() { this.x = 0; }
      B.prototype = Object.create(A.prototype);
      return { a: new A(), b: new B(), f: () => n };
    }
    0")
  use st, n <- list.fold([1, 2, 3, 4, 5, 6], rt_gc.collect(st, []))
  let n = int.to_string(n)
  let #(seen, st) = run_script(st, "
    var made = make(" <> n <> ");
    var seen = each(() => method(made.a)) + each(() => method1(made.b, 0))
      + each(() => field(made));
    made = null;
    seen")
  assert seen == "'" <> n <> n <> n <> "'"
  rt_gc.collect(st, [])
}

pub fn a_replaced_prototype_is_the_one_new_uses_test() {
  assert result(sites <> "
    const ways = [
      (F, k, v) => { F[k] = v },
      (F, k, v) => Object.defineProperty(F, k, { value: v }),
      (F, k, v) => Object.defineProperties(F, { [k]: { value: v } }),
      (F, k, v) => Object.assign(F, { [k]: v }),
      (F, k, v) => Reflect.set({}, k, v, F),
      (F, k, v) => { new Proxy(F, {})[k] = v },
    ];
    ways.map((set) => {
      function F(a) { this.a = a }
      F.prototype.who = () => 'old';
      const make = () => { const o = new F(1); return o.who ? o.who() + o.a : 'none' };
      const before = each(make);
      set(F, 'prototype', { who: () => 'new' });
      const replaced = each(make);
      set(F, 'prototype', 5);
      return [before, replaced, each(make)].join();
    }).filter((seen) => seen !== 'old1,new1,none').length
  ") == "0"
}

pub fn a_replaced_static_method_is_the_one_called_test() {
  assert result(sites <> "
    class A { static get(x) { return 'a' + x } static made = 0; constructor() { A.made++ } }
    class B extends A {}
    const call = () => A.get(1) + B.get(2);
    const seen = [each(call)];
    Object.assign(A, { get: (x) => 'b' + x });
    seen.push(each(call));
    B.get = (x) => 'c' + x;
    seen.push(each(call));
    delete B.get;
    seen.push(each(call));
    Object.setPrototypeOf(B, { get: (x) => 'd' + x });
    seen.push(each(call));
    each(() => new A());
    seen.push(A.made);
    seen.join(' ')
  ") == "'a1a2 b1b2 b1c2 b1b2 b1d2 40'"
}

pub fn new_gives_what_the_constructor_says_test() {
  assert result(sites <> "
    function R(x) { if (x) return { odd: x }; this.even = new.target === R }
    class T { constructor(x) { if (x > 30) throw new RangeError('x' + x); this.x = x } }
    const names = (o) => Object.keys(o).join();
    const made = (K, x) => { try { return names(new K(x)) } catch (e) { return e.name } };
    let i = 0;
    const seen = [each(() => made(R, 0)), each(() => made(R, 1)), each(() => made(T, i++))];
    [...seen, made(() => 1), made({ m() {} }.m), made(R.bind(null), 2), made(null), made(Date)].join()
  ") == "'even,odd,x,RangeError,TypeError,TypeError,odd,TypeError,'"
}

pub fn a_class_that_is_called_as_a_method_throws_test() {
  assert result(sites <> "
    class B { constructor() { ran++ } }
    var ran = 0;
    each(() => new B());
    class A {}
    A.prototype.K = B;
    const inherits = new A(), owns = { K: B }, keeps = class { static K = B };
    const name = (call) => { try { return call() } catch (e) { return e.name } };
    const x = 1;
    [inherits, owns, keeps].map((o) => each(() => name(() => o.K())) + each(() => name(() => o.K(x)))).join() + ran
  ") == "'TypeErrorTypeError,TypeErrorTypeError,TypeErrorTypeError40'"
}

pub fn super_goes_to_the_parent_there_is_now_test() {
  assert result(sites <> "
    const show = (o) => o && typeof o === 'object' ? JSON.stringify(o) : o;
    const classes = () => {
      class B { constructor(a) { this.a = a } m(x) { return 'B' + x } }
      class C extends B { constructor(a) { super(a); this.c = 1 } m(x) { return 'C' + super.m(x) } }
      class D extends C {}
      return { B, C, D };
    };
    const changes = [
      ({ C }) => Object.setPrototypeOf(C, class { constructor(a) { this.x = a } }),
      ({ C }) => Object.setPrototypeOf(C, function (a) { this.f = a }),
      ({ C }) => Object.setPrototypeOf(C, () => 1),
      ({ C }) => Object.setPrototypeOf(C.prototype, { m: (x) => 'X' + x }),
      ({ B }) => { B.prototype.m = (x) => 'Y' + x },
      ({ B }) => { delete B.prototype.m },
      ({ B, C }) => { B.count = C.count = 1 },
    ];
    changes.map((change) => {
      const all = classes(), { C, D } = all;
      const use = () => { try { const o = new C(1), d = new D(2); return show(o) + show(d) + o.m(3) + d.m(4) } catch (e) { return e.name } };
      const before = each(use);
      change(all);
      return [before === '{\"a\":1,\"c\":1}{\"a\":2,\"c\":1}CB3CB4', each(use)];
    }).join(' ')
  ") == "'true,{\"x\":1,\"c\":1}{\"x\":2,\"c\":1}CB3CB4 true,{\"f\":1,\"c\":1}{\"f\":2,\"c\":1}CB3CB4 true,TypeError true,{\"a\":1,\"c\":1}{\"a\":2,\"c\":1}CX3CX4 true,{\"a\":1,\"c\":1}{\"a\":2,\"c\":1}CY3CY4 true,TypeError true,{\"a\":1,\"c\":1}{\"a\":2,\"c\":1}CB3CB4'"
}

pub fn super_makes_an_object_for_the_class_that_was_asked_for_test() {
  assert result(sites <> "
    class A { constructor(x) { if (x === 1) return { odd: 1 }; this.t = new.target.name } }
    class S extends A { constructor(x) { const r = super(x); this.same = r === this } }
    class T extends S { constructor(x) { super(x); if (x === 2) return 5; if (x === 3) return { t: 3 } } }
    class U extends S { constructor(x) { if (x) super(x) } }
    class V extends S { constructor(x) { super(x); if (x > 2) super(x) } }
    class W extends S { constructor(x) { const f = () => super(x); f() } }
    const made = (K, x) => { try { return JSON.stringify(new K(x)) } catch (e) { return e.name } };
    const kinds = [0, 1, 2].map((i) => class extends A { constructor() { super(); this.i = i } });
    let i = 0;
    [T, U, V, W].map((K) => [0, 1, 2, 3].map((x) => each(() => made(K, x))).join()).join(' ').replaceAll('\"', '').replaceAll(',same:true', '')
      + each(() => { const K = kinds[i++ % 3], o = new K(); return o.i + String(Object.getPrototypeOf(o) === K.prototype) })
  ") == "'{t:T},{odd:1},TypeError,{t:3} ReferenceError,{odd:1},{t:U},{t:U} {t:V},{odd:1},{t:V},ReferenceError {t:W},{odd:1},{t:W},{t:W}0true,1true,2true'"
}

pub fn a_call_that_ends_a_strict_function_goes_back_to_its_caller_test() {
  assert result(sites <> "(function () { 'use strict';
    const g = (a, b) => [a, b].join(), ends = (a) => g(a, 1), boom = () => { throw new TypeError('x') };
    const tries = (f) => { try { return f() } catch (e) { return e.name } finally { ran++ } };
    let ran = 0;
    const even = (n) => n === 0 ? true : odd(n - 1), odd = (n) => n === 0 ? false : even(n - 1);
    class G { constructor() { return this.make() } make() { return { made: 1 } } }
    const o = { f() { return this === o }, h() { return this.f() }, i() { const f = this.f; return f() } };
    const lib = { f: (x) => 'one' + x, call(x) { return this.f(x) } };
    const seen = [each(() => ends(7)), each(() => tries(boom)), ran, each(() => even(51)) + even(9001), each(() => new G().made),
      each(() => o.h()), each(() => o.i()), each(() => lib.call(1))];
    lib.f = (x) => 'two' + x;
    return [...seen, each(() => lib.call(1))].join(' ');
  })()") == "'7,1 TypeError 40 falsefalse 1 true false one1 two1'"
}

// what such a variable holds is kept with the code that reads it
pub fn a_variable_written_once_is_read_as_it_is_test() {
  assert result(sites <> "
    const counted = () => { let late; const read = () => late; const seen = [each(read)]; late = 3; seen.push(each(read)); return seen };
    const own = (n) => { let v = n * 2; return () => v };
    const fns = [1, 2, 3].map(own);
    const inLoop = []; for (let i = 0; i < 3; i++) { let v = i; if (i) v = i * 10; var last = i; inLoop.push(() => v + last) }
    const branch = (b) => { var v; if (b) v = 1; else v = 2; return each(() => v) };
    const param = (v, get = () => v) => { var v; const mine = () => v; const first = each(mine); v = 5; return first + each(mine) + each(get) };
    const dead = () => { const read = () => v; let e; try { read() } catch (x) { e = x.name } const v = 1; return e + each(read) };
    const late = () => { const read = () => typeof f + v; const seen = each(read); var v = 1; function f() {} return seen + each(read) };
    [counted(), fns.map(each), each(() => fns.map((f) => f()).join()), inLoop.map(each), branch(true), branch(false), param(4), dead(), late()].join(' ')
  ") == "',3 2,4,6 2,4,6 2,12,22 1 2 454 ReferenceError1 functionundefinedfunction1'"
}

// a full collection hands out the ids of dead cells again, but not that of a variable
// which code has met
pub fn a_new_variable_is_not_taken_for_a_dead_one_test() {
  let st = rt_builtins.new_agent(rt_helpers.quiet_hooks()) |> entry.link
  let #(_, st) = run_script(st, sites <> "
    function make(n) { let v = { n }; let w = n; return () => v.n + '' + w }
    0")
  use st, n <- list.fold([1, 2, 3, 4, 5, 6], rt_gc.collect(st, []))
  let n = int.to_string(n)
  let #(seen, st) =
    run_script(
      st,
      "var made = make(" <> n <> "); var seen = each(made); made = null; seen",
    )
  assert seen == "'" <> n <> n <> "'"
  rt_gc.collect(st, [])
}

// their code is built again for what it met too
pub fn an_async_function_and_a_generator_read_as_cheaply_as_a_function_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "
    const o = { a: 1, b: 2 };
    const loops = (n) => { let s = 0; for (let i = 0; i < n; i++) s += o.a + o.b; return s };
    async function waits(n) { let s = 0; for (let i = 0; i < n; i++) s += o.a + o.b; return s }
    function* steps(n) { let s = 0; for (let i = 0; i < n; i++) s += o.a + o.b; yield s }
    var plain = (n) => loops(n), async = (n) => waits(n), stepping = (n) => steps(n).next().value;
    for (let i = 0; i < 20; i++) { plain(9); async(9); stepping(9) }",
    )
  let cost = fn(name) {
    let assert Ok(#(_, eng)) = engine.eval(eng, name <> "(10)")
    use <- reductions
    engine.eval(eng, name <> "(20000)")
  }
  let plain = cost("plain")
  assert cost("async") * 10 < plain * 11
  assert cost("stepping") * 10 < plain * 11
}

@external(erlang, "rt_helpers_ffi", "reductions")
fn reductions(run: fn() -> a) -> Int

pub fn functions_and_classes_made_anew_are_called_as_cheaply_as_others_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "
    function kept(n) { let s = 0; for (let i = 0; i < n; i++) s += one() + new Point(i).x; return s }
    const one = () => 1;
    class Point { constructor(x) { this.x = x } }
    function anew(n) {
      const one = () => 1;
      class Point { constructor(x) { this.x = x } }
      let s = 0;
      for (let i = 0; i < n; i++) s += one() + new Point(i).x;
      return s;
    }
    for (let i = 0; i < 20; i++) { kept(20); anew(20) }",
    )
  let cost = fn(name) {
    let assert Ok(#(_, eng)) = engine.eval(eng, name <> "(10)")
    use <- reductions
    engine.eval(eng, name <> "(20000)")
  }
  assert cost("anew") * 10 < cost("kept") * 11
}

pub fn a_function_made_anew_has_its_own_variables_and_this_test() {
  assert result(
      "
    function outer(k) {
      const arrow = (a) => k + a;
      function sloppy() { return this === globalThis }
      function strict() { 'use strict'; return this === undefined }
      class Point { constructor(a, b, c, d) { this.sum = k + a + b + c + d } }
      let s = '';
      for (let i = 0; i < 3; i++)
        s += arrow(i) + [sloppy(), strict()].join() + new Point(i, 0, 0, 1).sum;
      return s;
    }
    const seen = [];
    for (let k = 0; k < 40; k++) seen.push(outer(k) === [0, 1, 2].map((i) => (k + i) + 'true,true' + (k + i + 1)).join(''));
    String(seen.every(Boolean)) + seen.length
  ",
    )
    == "'true40'"
}

pub fn a_call_with_many_arguments_finds_what_is_there_now_test() {
  assert result(
      "
    const four = (f, x) => f(x, 2, 3, 4), five = (f, x) => f(x, 2, 3, 4, 5), six = (f, x) => f(x, 2, 3, 4, 5, 6);
    const method = (o, x) => o.f(x, 2, 3, 4, 5), made = (C, x) => new C(x, 2, 3, 4).last;
    const count = function () { return arguments.length }, last = (a, b, c, d, e) => e, max = Math.max;
    class Four { constructor(a, b, c, d) { this.last = d } }
    class Spread { constructor(...all) { this.last = all.length } }
    const all = () => [count, last, max, count.bind(0, 1)].map((f) => [four(f, 9), five(f, 9), six(f, 9), method({ f }, 9)].join()).join(' ')
      + [Four, Spread].map((C) => made(C, 1)).join();
    const seen = new Set();
    for (let i = 0; i < 30; i++) seen.add(all());
    [...seen].join('|')
  ",
    )
    == "'4,5,6,5 ,5,5,5 9,9,9,9 5,6,7,64,4'"
}
