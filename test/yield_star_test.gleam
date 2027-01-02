import arc/engine.{Returned}
import gleam/list

// §27.5.3.8: yield* hands on the results of another iterator as it gets them. It reads
// done, and value only of the last, and whoever steps the generator reads them again
const prelude =
  "
  const log = [];
  const spy = (v, done, name) => ({
    get done() { log.push(name + '.done'); return done; },
    get value() { log.push(name + '.value'); return v; },
  });
  const own = list => {
    let i = 0;
    return {
      [Symbol.iterator]() { return this; },
      next() { return list[i++]; },
      return(v) { log.push('return ' + v); return list[i++]; },
      throw(v) { log.push('throw ' + v); return list[i++]; },
    };
  };
  const a = { done: false, value: 1 }, b = { done: false }, end = { done: true, value: 9 };
  const spies = () => [spy(1, false, 'a'), spy(2, 0, 'b'), spy(3, 1, 'c')];
"

// each program runs as a function called a few times, so that the code rebuilt for
// what it met is used too
fn agrees(cases: List(#(String, String))) -> Nil {
  use #(body, expected) <- list.each(cases)
  let source =
    prelude
    <> "const f = () => { "
    <> body
    <> " }; let out = []; for (let n = 0; n < 4; n++) { log.length = 0; out.push(JSON.stringify(f())); } [...new Set(out)].join(' or ')"
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  assert engine.inspect(eng, value) == "'" <> expected <> "'"
}

pub fn the_result_is_the_same_object_test() {
  agrees([
    #(
      "function* g() { return yield* own([a, b, end]); } const it = g(); const r = [it.next(), it.next(), it.next()]; return [r[0] === a, r[1] === b, r[2] === end, r[2].value];",
      "[true,true,false,9]",
    ),
    #(
      "function* g() { yield* own([a, end]); } function* h() { yield 0; yield* g(); } const it = h(); it.next(); return it.next() === a;",
      "true",
    ),
    #(
      "function* g() { yield* own([a, b, end]); } const it = g(); it.next(); return [it.return(7) === b, it.return(8), log];",
      "[true,{\"value\":9,\"done\":true},[\"return 7\",\"return 8\"]]",
    ),
    #(
      "function* g() { return 'of ' + (yield* own([a, b, end])); } const it = g(); it.next(); return [it.throw(7) === b, it.throw(8), log];",
      "[true,{\"value\":\"of 9\",\"done\":true},[\"throw 7\",\"throw 8\"]]",
    ),
  ])
}

pub fn value_is_read_by_who_steps_the_generator_test() {
  agrees([
    #(
      "function* g() { log.push(yield* own(spies())); } const it = g(); it.next(); it.next(); it.next(); return log;",
      "[\"a.done\",\"b.done\",\"c.done\",\"c.value\",3]",
    ),
    #(
      "const got = []; function* g() { yield* own(spies()); } for (const x of g()) got.push(x); return [got, log];",
      "[[1,2],[\"a.done\",\"a.done\",\"a.value\",\"b.done\",\"b.done\",\"b.value\",\"c.done\",\"c.value\"]]",
    ),
    #(
      "function* g() { yield* own(spies()); } const got = [...g()]; return [got, log.length];",
      "[[1,2],8]",
    ),
    #(
      "function* g() { try { yield* own([{ done: false, get value() { throw 3; } }]); } catch (e) { yield 'inside'; } } try { for (const x of g()) return x; } catch (e) { return 'outside ' + e; }",
      "\"outside 3\"",
    ),
  ])
}

// done said no to yield* and then yes to the loop
pub fn done_can_change_its_mind_test() {
  let once =
    "let asked = 0; const turns = { get done() { return asked++ > 0; }, value: 4 }; function* g() { return 'g' + (yield* own([turns, end])); } "
  agrees([
    #(
      once
        <> "const it = g(), got = []; for (const x of it) got.push(x); return [got, it.next()];",
      "[[],{\"value\":\"g9\",\"done\":true}]",
    ),
    #(
      once
        <> "function* h() { return 'h' + (yield* g()); } return [h().next(), log];",
      "[{\"value\":\"h4\",\"done\":true},[]]",
    ),
  ])
}
