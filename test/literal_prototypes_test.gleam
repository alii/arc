//// An object literal that begins with __proto__ is made with that prototype, and
//// an object that gets another prototype keeps its shape

import arc/engine.{Returned}
import arc/rt/types.{KStr}
import rt_helpers

fn text_of(source: String) -> String {
  let assert Ok(#(Returned(value:), _)) = engine.eval(engine.new(), source)
  let assert KStr(text) = rt_helpers.classify(value)
  text
}

pub fn only_an_object_or_null_becomes_the_prototype_test() {
  assert text_of(
      "const p = { k: 1 }; const make = (q, x) => ({ __proto__: q, x, y: 2 });"
      <> "[null, p, undefined, 5, p].map((q, i) => { const o = make(q, i), t = Object.getPrototypeOf(o);"
      <> "return (t === p ? 'p' : t === Object.prototype ? 'o' : '' + t) + o.x + o.y + o.k }).join()",
    )
    == "null02undefined,p121,o22undefined,o32undefined,p421"
}

pub fn a_method_finds_super_and_other_keys_come_after_test() {
  assert text_of(
      "const p = { hi() { return 'p' + this.v } };"
      <> "const a = { __proto__: p, v: 1, hi() { return super.hi() + '!' } };"
      <> "const b = { '__proto__': p, v: 2, get w() { return this.v }, 7: 8 };"
      <> "const c = { __proto__: p, ...a, v: 3 }; const d = { v: 4, __proto__: p };"
      <> "[a.hi(), b.hi(), b.w, b[7], c.hi(), d.hi(), Object.keys(c)].join()",
    )
    == "p1!,p2,2,8,p3!,p4,v,hi"
}

pub fn another_prototype_is_seen_where_it_was_read_before_test() {
  assert text_of(
      "class A { m() { return 'a' } } class B { m() { return 'b' } }"
      <> "const all = [new A, new B]; let said = '';"
      <> "for (let i = 0; i < 6; i++) { for (const o of all) said += o.m();"
      <> "Object.setPrototypeOf(all[i % 2], i % 3 ? A.prototype : B.prototype) }"
      <> "const o = { x: 1 }, top = { __proto__: o }; said += top.y;"
      <> "Object.setPrototypeOf(o, { y: 2 }); said += top.y;"
      <> "Object.setPrototypeOf(o, null); said + top.y",
    )
    == "abbbbaaaababundefined2undefined"
}

pub fn a_frozen_object_or_a_circle_is_refused_test() {
  assert text_of(
      "const frozen = Object.freeze({ a: 1 }), x = {}, y = { __proto__: x };"
      <> "const tried = (o, p) => { try { Object.setPrototypeOf(o, p); return 'done' }"
      <> "catch (e) { return e.name } };"
      <> "[tried(frozen, x), tried(frozen, Object.prototype), tried(x, y),"
      <> "Reflect.setPrototypeOf(x, y)].join()",
    )
    == "TypeError,done,TypeError,false"
}
