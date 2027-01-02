//// (a.b)() is a call on a, and so is (a?.b)(), where the chain ends at the
//// parenthesis. The answers are Node's.

import arc/engine.{Returned}

const calls =
  "
var out = [], none = null, log = [];
function t(f) { try { return String(f()) } catch (e) { return e.name } }
function all() { for (var f of arguments) out.push(t(f)) }
var o = { y: 4, f(v) { return this === undefined ? 'lost' : this.y + v }, 0(v) { return this.y + v }, self() { return this }, inner: { y: 5, f(v) { return this.y + v } } };
var g = { get m() { log.push('get'); return function () { log.push('call'); return this === g } } };
class A { #p(v) { return this.y + v } y = 7; f(v) { return this.y + v } t(q) { return (q.#p)(1) + (q?.#p)(1) } }
class B extends A { f(v) { return (super.f)(v) + (super['f'])(v) } }
all(() => (o.f)(1), () => (o['f'])(1), () => ((o.f))(1), () => (o[0])(1), () => (o.f)(...[6]), () => (o.f)?.(1), () => (o.f)`x`, () => new A().t(new A), () => new B().f(2));
all(() => (o?.f)(1), () => (o?.['f'])(...[1]), () => (o?.inner.f)(1), () => (o.self?.().f)(2), () => ((o?.self)()?.f)(3), () => (o?.inner.f)`x`);
all(() => (none?.f)(1), () => (none?.f)?.(1), () => (none?.inner.f)?.(1), () => (o.nope?.().f)?.(2), () => (none?.())?.(1), () => (none?.f)(log.push('arg')), () => log.pop());
all(() => (0, o.f)(1), () => (o.inner, o.f)(1), () => (o.f || 0)(1), () => ((x) => x + 1)(1), () => (o.self)() === o, () => (g.m)() + log.join());
out.join(' ')
"

pub fn called_in_parentheses_test() {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), calls)
  assert engine.inspect(eng, value)
    == "'"
    <> "5 5 5 5 10 5 4x 16 18 "
    <> "5 5 6 6 7 5x "
    <> "TypeError undefined undefined undefined undefined TypeError arg "
    <> "NaN NaN NaN 2 true trueget,call'"
}
