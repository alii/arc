import arc/engine.{Returned}
import arc/rt/types.{mk_string}

fn same(source: String, expected: String) -> Nil {
  let assert Ok(#(Returned(value), _)) = engine.eval(engine.new(), source)
  assert value == mk_string(expected)
}

pub fn reflect_apply_hands_on_this_and_arguments_test() {
  "function f(a, b) { 'use strict'; return [this, a, b, arguments.length].join() }
  const args = [1, , 3], like = { length: 1, 0: 'x' };
  [Reflect.apply(f, 7, [1, 2]), Reflect.apply(f, 7, args),
   Reflect.apply(f, 7, like), Reflect.apply(f, 7, []),
   Reflect.apply(Reflect.apply, null, [f, 7, [9]])].join(' ')"
  |> same("7,1,2,2 7,1,,3 7,x,,1 7,,,0 7,9,,1")
}

pub fn reflect_apply_refuses_what_it_cannot_call_test() {
  "[[{}, null, []], [1, null, []], [() => 1, null], [() => 1, null, 5]]
    .map((args) => { try { return Reflect.apply(...args) } catch (e) { return e.name } })
    .join()"
  |> same("TypeError,TypeError,TypeError,TypeError")
}
