import arc/engine.{Returned}

// A parameter that is a name takes its argument where it stays, unless
// something may look at it before it has its value

pub fn defaults_see_the_parameters_before_them_test() {
  assert printed(
      "
const f = (a, b = a + 1, c = () => [a, b], d = c()) => [a, b, c(), d];
function g(a, b = { k: a }, ...r) { var a; a++; return [a, b, r, arguments.length] }
function* h(a = 1, b = a) { a = 5; yield [a, b]; }
JSON.stringify([f(1), f(1, 5), g(1), g(1, 2, 3), [...h()], [...h(undefined, 3)], f.length, g.length])",
    )
    == "'[[1,2,[1,2],[1,2]],[1,5,[1,5],[1,5]],[2,{\"k\":1},[],1],[2,2,[3],3],[[5,1]],[[5,3]],1,1]'"
}

pub fn parameters_are_dead_before_their_turn_test() {
  assert printed(
      "
const dead = (f, ...args) => { try { return f(...args) } catch (e) { return e.name } };
[
  dead((a = a) => a), dead((a = b, b) => a), dead((a = b, b) => a, 1, 2),
  dead((a = (() => b)(), b = 1) => a), dead((a = () => b, b = a()) => b),
  dead((a = () => b, b = 1) => a()), dead((...[a = a]) => a), dead((a, ...[b = a]) => b, 4),
  dead((a = eval('b'), b) => a), dead((a = typeof b, b) => a), dead((a, { k: b = c } = {}, c) => b, 1),
].join()",
    )
    == "'ReferenceError,ReferenceError,1,ReferenceError,ReferenceError,1,ReferenceError,4,ReferenceError,ReferenceError,ReferenceError'"
}

pub fn closures_over_parameters_with_defaults_test() {
  assert printed(
      "
const fs = [];
function f(a, b = 2, c = () => b) { b++; fs.push(() => [a, b, c()]); return () => { b += a; return b } }
const g = f(1), h = f(2, 5);
g(); h(); h();
function k(a, b = a) { var b; const c = b; b = 9; return [c, b, (() => a)()] }
function x(a = 1) { eval('var a = 3'); return a }
JSON.stringify([fs[0](), fs[1](), k(4), k(4, 1), x()])",
    )
    == "'[[1,4,4],[2,10,10],[4,9,4],[1,9,4],3]'"
}

fn printed(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}
