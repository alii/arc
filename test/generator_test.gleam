//// Generators, which the heap keeps small for as long as nobody adds a property
//// to one, and which run as calls of whoever asks for their next value.

import arc/engine.{Returned}
import arc/rt/arena
import arc/rt/types.{
  type Agent, type Cell, BodyEnded, BodyWaits, GeneratorObj, KHandle, SGenerator,
  SObject, classify,
}
import gleam/option.{Some}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

// what a program logged, and what it gives at its end
fn log(source: String) -> String {
  run("var log = []; " <> source <> "; log.join(' ')")
}

// the cell of the object `source` gives, as the heap keeps it
fn cell_of(source: String) -> Cell {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  let agent: Agent = engine.agent(eng)
  let assert KHandle(handle) = classify(value)
  let assert Some(cell) = arena.get_option(types.handle_id(handle), agent.cells)
  cell
}

const two = "function* two() { yield 1; yield 2 } var g = two(); "

pub fn generators_are_small_test() {
  let assert SGenerator(body: BodyWaits(_), ..) = cell_of(two <> "g")
  let assert SGenerator(body: BodyWaits(_), ..) = cell_of(two <> "g.next(); g")
  let assert SGenerator(body: BodyEnded, ..) = cell_of(two <> "[...g]; g")
  let assert SGenerator(body: BodyEnded, ..) =
    cell_of(two <> "for (const x of g) break; g")
  let assert SGenerator(..) =
    cell_of(
      two
      <> "typeof g; String(g); g.nope; 'next' in g; Object.keys(g); JSON.stringify(g);
          g instanceof two; Object.getPrototypeOf(g); g",
    )
}

pub fn a_generator_with_a_property_is_an_object_test() {
  let assert SObject(kind: GeneratorObj(BodyWaits(_)), ..) =
    cell_of(two <> "g.x = 1; g.next(); g")
  assert run(two <> "g.x = 5; g.next(); [g.x, g.next().value].join()")
    == "'5,2'"
  assert run(
      two
      <> "Object.freeze(g); g.x = 1; [g.x, g.next().value, Object.isFrozen(g)].join()",
    )
    == "',1,true'"
  assert run(
      two
      <> "Object.setPrototypeOf(g, { next() { return { done: true } }, [Symbol.iterator]() { return this } });
          [...g].length",
    )
    == "0"
}

pub fn a_throw_ends_a_generator_test() {
  assert log(
      "function* g() { yield 1; throw 'boom' }
       const it = g();
       try { for (const x of it) log.push(x) } catch (e) { log.push(e) }
       log.push(JSON.stringify(it.next()))",
    )
    == "'1 boom {\"done\":true}'"
  // through the generators and the calls between
  assert log(
      "function* inner() { try { yield 1; null.x } finally { log.push('inner') } }
       function* outer() { try { yield* inner() } finally { log.push('outer') } }
       const f = it => { for (const x of it) log.push(x) };
       try { f(outer()) } catch (e) { log.push(e.name) }",
    )
    == "'1 inner outer TypeError'"
  // out of a call that a builtin made
  assert log(
      "function* g() { yield 1; throw 'boom' }
       const it = g(); it.next();
       try { [1].forEach(() => it.next()) } catch (e) { log.push(e) }
       log.push(it.next().done)",
    )
    == "'boom true'"
  // caught where the generator waits for its caller
  assert log(
      "function* g() { while (true) try { log.push(yield) } catch (e) { log.push('c' + e) } }
       const it = g(); it.next(); it.next('a'); it.throw('b'); it.next('d')",
    )
    == "'a cb d'"
}

pub fn a_generator_cannot_run_twice_at_once_test() {
  assert log(
      "let it;
       function* g() { try { it.next() } catch (e) { log.push(e.name) } yield 1; for (const x of it); }
       it = g();
       log.push(it.next().value);
       try { it.next() } catch (e) { log.push(e.name) }
       log.push(it.next().done)",
    )
    == "'TypeError 1 TypeError true'"
  assert log(
      "let it;
       function* g() { it.return(3) }
       it = g(); try { it.next() } catch (e) { log.push(e.name) }",
    )
    == "'TypeError'"
}

pub fn a_return_waits_for_finally_test() {
  assert log(
      "function* g() { try { yield 1 } finally { yield 2; log.push('end') } }
       const it = g(), show = r => log.push(r.value, r.done);
       show(it.next()); show(it.return(5)); show(it.next()); show(it.next());
       log.push('after')",
    )
    == "'1 false 2 false end 5 true  true after'"
  // the finally further out runs as well, when the inner one waited
  assert log(
      "function* g() { try { for (const x of [1, 2]) try { yield 1 } finally { yield 2; log.push('in') } } finally { yield 3; log.push('out') } }
       const it = g(), show = r => log.push(r.value, r.done);
       show(it.next()); show(it.return(5)); show(it.next()); show(it.next()); show(it.next())",
    )
    == "'1 false 2 false in 3 false out 5 true  true'"
  // and a loop over one that is left early
  assert log(
      "function* g() { try { yield 1; yield 2 } finally { log.push('end') } }
       for (const x of g()) break;
       const [a] = g();
       (() => { for (const x of g()) return x })();
       a: for (;;) for (const x of g()) break a;
       try { for (const x of g()) throw 'out' } catch (e) { log.push(e) }",
    )
    == "'end end end end end out'"
}

pub fn leaving_a_loop_early_calls_return_test() {
  // the generator's own, its prototype's, and the one that all of them have
  assert log(
      "function* g() { yield 1; yield 2 }
       const own = g(); own.return = () => { log.push('own'); return {} };
       for (const x of own) break;
       log.push(own.next().value);
       g.prototype.return = function () { log.push('proto'); return {} };
       for (const x of g()) break;
       delete g.prototype.return;
       const all = Object.getPrototypeOf(g.prototype), was = all.return;
       all.return = function () { log.push('all'); return {} };
       for (const x of g()) break;
       all.return = was;
       const last = g(); for (const x of last) break;
       log.push(last.next().done)",
    )
    == "'own 2 proto all true'"
  assert log(
      "const it = { [Symbol.iterator]() { return this }, next: () => ({ value: 1 }), return() { log.push('in'); return {} } };
       function* g() { yield* it }
       for (const x of g()) break",
    )
    == "'in'"
}

pub fn a_changed_next_is_called_test() {
  let source =
    "function* g() { yield 1; yield 2 }
     const all = Object.getPrototypeOf(g.prototype);
     const use = () => { let s = ''; for (const x of g()) s += x; return s + [...g()] + Array.from(g()) + new Set(g()).size };
     log.push(use(), use());
     const change = (o, k, v) => { const had = Object.getOwnPropertyDescriptor(o, k); o[k] = v; log.push(use()); had ? Object.defineProperty(o, k, had) : delete o[k]; log.push(use()) };"
  assert log(source <> "change(all, 'next', () => ({ done: true }));
          change(g.prototype, 'next', () => ({ done: true }));
          change(g.prototype, Symbol.iterator, () => [7].values())") == "'121,21,22 121,21,22 0 121,21,22 0 121,21,22 7771 121,21,22'"
}

pub fn what_a_generator_returns_is_no_element_test() {
  assert run(
      "function* g() { yield 1; return 4 }
       function f(it) { const [a, b, c] = it; return [a, b, c].join() }
       const e = f(g()), h = (function* () { return 4 })();
       const [x] = h, [p, q = 7] = g(), [r, ...s] = g();
       [e, f(g()), f(g()), x, p, q, r, s.length].join(' ')",
    )
    == "'1,, 1,, 1,,  1 7 1 0'"
}

pub fn builtins_step_a_generator_test() {
  assert log(
      "function* g(n) { for (let i = 0; i < n; i++) yield i; log.push('end') }
       log.push(Math.max(...g(4)), [...g(3), ...g(2)], new Map((function* () { yield [1, 2] })()).get(1));
       const [a, , b = 9, ...c] = g(6); log.push(a, b, c);
       try { Array.from(g(3), x => { if (x) throw 'no' }) } catch (e) { log.push(e) }",
    )
    == "'end end end 3 0,1,2,0,1 2 end 0 2 3,4,5 no'"
  assert log(
      "function* g() { yield 1; throw 'boom' }
       for (const f of [x => [...x], Array.from, x => new Set(x), x => Math.max(...x), x => { const [a, b] = x }])
         try { f(g()) } catch (e) { log.push(e) }",
    )
    == "'boom boom boom boom boom'"
}

pub fn a_paused_generator_keeps_what_it_holds_test() {
  // enough garbage for many collections while the bodies wait
  assert run(
      "function* g(n) {
         const mine = { n }, list = [[1], [2]];
         for (const l of list) { let s = 0; for (let i = 0; i < 20000; i++) s += [i].length; yield mine.n + l[0] }
         try { yield* g2(mine) } finally { mine.n = 0 }
       }
       function* g2(o) { const p = { o }; for (let i = 0; i < 30000; i++) [i]; yield p.o.n; yield [p.o.n] }
       const a = g(10), b = g(20), out = [];
       for (const x of a) { out.push(x, b.next().value); for (let i = 0; i < 20000; i++) ({ i }) }
       out.join()",
    )
    == "'11,21,12,22,10,20,10,20'"
}

pub fn generators_nest_deep_test() {
  assert run(
      "function* g(n) { if (n) yield* g(n - 1); yield n }
       let s = 0; for (const x of g(300)) s += x; s",
    )
    == "45150"
  assert run(
      "function* g() { for (const x of g()) yield x }
       let e; try { g().next() } catch (x) { e = x } [e.name, [...'ok'].join('')].join()",
    )
    == "'RangeError,ok'"
}

pub fn a_saved_engine_goes_on_with_its_generators_test() {
  let assert Ok(#(_, eng)) =
    engine.eval(
      engine.new(),
      "var end = [];
       function* g(k) { const o = { k }; try { for (let i = 0; i < 4; i++) yield o.k + i } finally { end.push(k) } }
       function* h() { yield 0; yield* g('y'); return 'r' }
       var started = g('a'), fresh = g('b'), over = g('c'), named = g('d'), outer = h();
       started.next(); for (const x of over); named.x = 1; named.next(); outer.next(); outer.next()",
    )
  let assert Ok(image) = engine.serialize(eng)
  let assert Ok(eng) = engine.deserialize(image)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(
      eng,
      "[started, fresh, over, named, outer].map(x => [...x].join('')).join() + ' ' + named.x + ' ' + end",
    )
  assert engine.inspect(eng, value)
    == "'a1a2a3,b0b1b2b3,,d1d2d3,y1y2y3 1 c,a,b,d,y'"
}

pub fn a_generator_sees_its_own_this_and_arguments_test() {
  assert run(
      "function* g(a, b = a + 1, ...r) { yield arguments.length; yield [a, b, r.length]; yield this.v }
       const o = { v: 7, g, *m() { yield super.toString === Object.prototype.toString } };
       [[...o.g(1)].join(), [...o.g(1, 5, 6, 7)].join(), [...o.m()].join()].join(' ')",
    )
    == "'1,1,2,0,7 4,1,5,2,7 true'"
  // what goes wrong before the first yield is thrown by the call itself
  assert log(
      "function* g(a = (() => { throw 'early' })()) { log.push('body') }
       try { g() } catch (e) { log.push(e) }
       g(1); log.push('made'); g(1).next()",
    )
    == "'early made body'"
}
