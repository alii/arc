//// Methods of object literals. Only one that may use super has to know its
//// object, and the others are values of the literal like any other.

import arc/engine.{Returned}

fn round(n: String) -> String {
  "own base base "
  <> n
  <> " base 1|"
  <> n
  <> " "
  <> n
  <> " undefined undefined"
  <> "|v,m,arrows,plain,byEval,arrowEval,fromDefault,nested,inClass"
  <> "|true 2 1|true|1 true 3 true 5|a,one,two,key,key4,key5 one"
  <> "|2 4 f,a false|5 6 __proto__,gen"
}

const program =
  "
var out = [];
const log = (...a) => out.push(a.map(String).join(' '));
const base = { m() { return 'base'; }, get g() { return this.v; } };
const k = 'key';
for (let round = 0; round < 3; round++) {
  const o = {
    __proto__: base,
    v: round,
    m() { return 'own ' + super.m(); },
    arrows() { return (() => () => super.m())()(); },
    plain() { return this.v; },
    byEval(s) { return eval(s); },
    arrowEval() { return (() => eval('super.g'))(); },
    fromDefault(x = super.g) { return x; },
    nested() { return { m() { return 1; }, get() { return super.m; } }.get(); },
    inClass() { return new (class { m() { return super.m; } })().m(); },
  };
  log(o.m(), o.arrows(), o.plain(), o.byEval('super.m()'), o.byEval('1'));
  log(o.arrowEval(), o.fromDefault(), o.nested(), o.inClass());
  log(Object.keys(o));
  const first = { a: 1, one() { return super.toString; }, two() { return 2; } };
  const last = { a: 1, one() { return 1; }, two() { return super.toString; } };
  log(first.one() === Object.prototype.toString, first.two(), last.one());
  log(last.two() === Object.prototype.toString);
  const rest = {
    ...{ a: 1 },
    one() { return 1; },
    two() { return super.valueOf === Object.prototype.valueOf; },
    [k]() { return 3; },
    [(() => k + 4)()]() { return super.valueOf === Object.prototype.valueOf; },
    [(() => k + 5)()]() { return 5; },
  };
  log(rest.one(), rest.two(), rest.key(), rest.key4(), rest.key5());
  log(Object.keys(rest), rest.one.name);
  const again = { f() { return 1; }, f() { return 2; }, a: 3, a() { return 4; } };
  log(again.f(), again.a(), Object.keys(again), 'prototype' in again.f);
  const named = { __proto__() { return 5; }, *gen() { yield 6; } };
  log(named.__proto__(), [...named.gen()], Object.keys(named));
}
"

pub fn methods_of_literals_test() {
  let assert Ok(#(_, eng)) = engine.eval(engine.new(), program)
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, "out.join('|')")
  assert engine.inspect(eng, value)
    == "'" <> round("0") <> "|" <> round("1") <> "|" <> round("2") <> "'"
}
