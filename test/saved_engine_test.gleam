import arc/engine.{type Engine, Returned}
import arc/rt/gc as rt_gc
import arc/rt/snapshot.{IncompatibleSnapshot}
import gleam/bit_array
import gleam/int
import gleam/list
import gleam/string
import rt_helpers

fn run(eng: Engine(Nil), source: String) -> #(String, Engine(Nil)) {
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  #(engine.inspect(eng, value), eng)
}

fn started(source: String) -> Engine(Nil) {
  let eng = engine.new() |> engine.with_host_hooks(rt_helpers.quiet_hooks())
  let #(_, eng) = run(eng, source)
  eng
}

fn saved(eng: Engine(Nil)) -> BitArray {
  let assert Ok(data) = engine.serialize(eng)
  data
}

fn loaded(data: BitArray) -> Engine(Nil) {
  let assert Ok(eng) = engine.deserialize(data)
  engine.with_host_hooks(eng, rt_helpers.quiet_hooks())
}

/// what `source` leaves must say `after` the same of itself, saved or not
fn same_after_saving(source: String, after: String) -> String {
  let eng = started(source)
  let #(expected, _) = run(eng, after)
  let #(seen, _) = run(loaded(saved(eng)), after)
  assert seen == expected
  seen
}

@external(erlang, "erts_debug", "size_shared")
fn words(term: a) -> Int

/// without the builtins, which every engine has in common
fn own_words(eng: Engine(Nil)) -> Int {
  let fresh: Engine(Nil) = engine.new()
  words(#(fresh, eng)) - words(fresh)
}

pub fn only_what_an_engine_adds_is_saved_test() {
  let fresh: Engine(Nil) = engine.new()
  assert bit_array.byte_size(saved(fresh)) < 500
  assert own_words(loaded(saved(fresh))) < 500
  let counter = started("var n = 0; function f() { return ++n } f()")
  assert bit_array.byte_size(saved(counter)) < 2000
  assert own_words(loaded(saved(counter))) < 2000
}

pub fn closures_still_share_their_code_test() {
  let eng =
    started(
      "var all = [];
       function make(i) {
         return function (x) { let t = 0; for (let j = 0; j < x; j++) t += j * i; return t }
       }
       for (let i = 0; i < 1000; i++) all.push(make(i));
       0",
    )
  let back = loaded(saved(eng))
  assert own_words(back) < own_words(eng) * 5 / 4
  let #(seen, _) = run(back, "all[0](4) + ',' + all[3](4) + ',' + all[999](4)")
  assert seen == "'0,18,5994'"
}

pub fn saving_again_gives_the_same_bytes_test() {
  let data = saved(started("var o = { a: [1, 2], f() { return this.a } }; 0"))
  assert saved(loaded(data)) == data
}

pub fn functions_named_as_they_run_keep_their_names_test() {
  assert same_after_saving(
      "var make = (key) => class { static [key]() { return 1 } }[key];
       var made = [make('a'), make('b'), make('a'), new Function('return 2')]; 0",
      "made.map((f) => f.name + f()).join()",
    )
    == "'a1,b1,a1,anonymous2'"
}

pub fn classes_and_control_flow_come_back_test() {
  let seen =
    same_after_saving(
      "class Base { static #n = 1; #x = 1.5; get x() { return this.#x } set x(v) { this.#x = v }
         static next() { return ++Base.#n } has(o) { return #x in o } }
       class Sub extends Base { constructor() { super(); this.z = -0 } get x() { return super.x + 1 } set x(v) { super.x = v } }
       function all(a, { b, ...c }, ...d) {
         label: for (const k of a) { switch (k) { case 1: continue label; case 'two': break label; default: delete c.q } }
         try { null.x } catch ({ name }) { return [name, b, Object.keys(c), d, a?.[0], `t${b}`, 10n ** 20n, /r+/g.source, typeof nope] }
         finally { d.push(a.length) }
       }
       var describe = () => {
         const s = new Sub(); s['y' + 1] = 2; s.x = 5;
         const tag = (parts, ...vs) => parts.raw.join('|') + vs;
         return [s.x, Object.is(s.z, -0), s.y1, s.has(s), s.has({}), Base.next(), tag`a${1}b`,
           all([1, 'two', 3], { b: 2, q: 3, r: 4 }, 7).map(String).join(';')].join();
       }; 0",
      "describe()",
    )
  assert seen
    == "'6,true,2,true,false,2,a|b1,TypeError;2;q,r;7,3;1;t2;100000000000000000000;r+;undefined'"
}

pub fn parked_functions_go_on_test() {
  let eng =
    started(
      "function* count(n) { try { while (true) n += (yield n) ?? 1 } finally { log.push('closed') } }
       var log = [];
       var g = count(1); g.next(); g.next(5);
       async function* pairs() { for (let i = 0; i < 3; i++) yield [i, await i * 2] }
       var p = pairs(); p.next().then((r) => log.push(String(r.value)));
       var open; var gate = new Promise((resolve) => { open = resolve });
       (async () => { const local = 'kept'; log.push(local + await gate) })();
       0",
    )
  let #(_, eng) =
    run(
      loaded(saved(eng)),
      "log.push(g.next(10).value, g.return(3).value);
       p.next().then((r) => log.push(String(r.value))); open('!'); 0",
    )
  let #(seen, _) = run(eng, "log.sort().join(' ')")
  assert seen == "'0,0 1,2 16 3 closed kept!'"
}

pub fn changed_builtins_stay_changed_test() {
  assert same_after_saving(
      "delete Math.max; delete globalThis.escape; Math.min = () => 'mine';
       Array.prototype.first = function () { return this[0] };
       Object.defineProperty(String.prototype, 'loud', { get() { return this.toUpperCase() } });
       Object.freeze(JSON); Map.prototype.extra = Symbol.for('extra');
       Object.setPrototypeOf(Reflect, Array.prototype); 0",
      "[typeof Math.max, typeof escape, Math.min(), [7].first(), 'a'.loud, Object.isFrozen(JSON),
        new Map().extra === Symbol.for('extra'), Reflect.first === [].first, Math.abs(-2)].join()",
    )
    == "'undefined,undefined,mine,7,A,true,true,true,2'"
}

pub fn a_loaded_engine_grows_and_collects_test() {
  let back =
    loaded(saved(started("var keep = { list: [1, 2, 3] }; var made = []; 0")))
  let #(last, back) =
    run(
      back,
      "for (let i = 0; i < 20000; i++) made = [{ i, pad: [i] }]; made[0].i",
    )
  assert last == "19999"
  let fresh: Engine(Nil) = engine.new()
  let live = fn(eng) {
    rt_gc.stats(engine.agent(engine.collect_garbage(eng))).live_count
  }
  assert live(back) < live(fresh) + 200
  let #(seen, _) = run(back, "keep.list.join() + [3, 1, 2].sort()")
  assert seen == "'1,2,31,2,3'"
}

pub fn an_engine_saved_by_another_build_is_refused_test() {
  let eng = started("var n = 1; n")
  assert refused(engine.deserialize(from_another_build(saved(eng))))
  assert refused(
    engine.deserialize_with_builtins(
      saved_with_builtins(eng),
      rt_helpers.quiet_hooks(),
      build: <<"another":utf8>>,
    ),
  )
}

fn from_another_build(image: BitArray) -> BitArray {
  let assert <<"arc-engine":utf8, print:128, rest:bits>> = image
  <<"arc-engine":utf8, { print + 1 }:128, rest:bits>>
}

fn refused(loaded: Result(Engine(Nil), snapshot.DeserializeError)) -> Bool {
  loaded == Error(IncompatibleSnapshot)
}

pub fn code_that_has_yet_to_run_survives_being_saved_twice_test() {
  let source =
    "function outer(n) {
       const inner = (a = -0, b = 1.5) => [a + n, b, 'text', 12345678901n, { k: [a, b] }.k.length];
       class Box { #v = n; static make() { return new Box() } get v() { return this.#v } }
       return [inner().join(), Box.make().v, 1 / (() => -0)()].join(';');
     }
     function fails() {

       null.x;
     }
     function* counts() { yield 1; yield* [2, 3] }
     var parked = counts(); parked.next();
     0"
  let seen = fn(eng) {
    run(
      eng,
      "var at; try { fails() } catch (error) { at = error.stack.match(/fails.*?:(\\d+)/)[1] }
       [outer(2), at, [...parked].join(), [...counts()].join()].join('|')",
    ).0
  }
  let before = seen(started(source))
  assert before == "'2,1.5,text,12345678901,2;2;-Infinity|8|2,3|1,2,3'"
  let once = loaded(saved(started(source)))
  assert seen(loaded(saved(once))) == before
  assert seen(once) == before
}

@external(erlang, "rt_helpers_ffi", "in_another_process")
fn in_another_process(work: fn() -> a) -> a

pub fn engines_made_from_a_shared_one_go_their_own_ways_test() {
  let shared =
    started("var n = 1; function bump() { return ++n } var made = []; 0")
    |> engine.share("saved_engine_test.ways")
  let bumped = fn(source) {
    use <- in_another_process
    let #(_, eng) =
      run(shared, "for (let i = 0; i < 20000; i++) made = [{ i }]; 0")
    run(engine.collect_garbage(eng), source <> "; n").0
  }
  assert bumped("bump()") == "2"
  assert bumped("bump(); bump()") == "3"
  assert run(shared, "n").0 == "1"
}

pub fn sharing_another_as_the_same_name_leaves_the_first_working_test() {
  let name = "saved_engine_test.twice"
  let first = started("var who = { is: 'first' }; 0") |> engine.share(name)
  let second = started("var who = { is: 'second' }; 0") |> engine.share(name)
  assert run(first, "who.is").0 == "'first'"
  assert run(second, "who.is").0 == "'second'"
}

pub fn a_shared_engine_can_be_saved_test() {
  let shared =
    started("var o = { a: 1 }; function f() { return o.a++ } f()")
    |> engine.share("saved_engine_test.saved")
  let #(_, eng) = run(shared, "f()")
  assert run(loaded(saved(eng)), "f() + ',' + o.a").0 == "'3,4'"
}

fn saved_with_builtins(eng: Engine(Nil)) -> BitArray {
  let assert Ok(data) =
    engine.serialize_with_builtins(eng, build: snapshot.this_build())
  data
}

fn with_builtins(
  data: BitArray,
) -> Result(Engine(Nil), snapshot.DeserializeError) {
  let build = snapshot.this_build()
  engine.deserialize_with_builtins(data, rt_helpers.quiet_hooks(), build:)
}

pub fn an_engine_saved_with_its_builtins_works_the_same_test() {
  let eng =
    started(
      "class A { #n = 1; bump() { return ++this.#n } }
       var a = new A(), seen = new Map([[a, 'kept']]), s = Symbol.for('mine');
       Array.prototype.last = function () { return this[this.length - 1] };
       delete String.prototype.trim;
       a.bump()",
    )
  let after =
    "[a.bump(), seen.get(a), [1, 2].last(), typeof ''.trim, s === Symbol.for('mine'),
      [3, 1, 2].sort() instanceof Array, JSON.stringify({ d: new Date(0) }), /b+/.exec('abbc')[0],
      (() => { try { null.x } catch (e) { return e instanceof TypeError } })()].join()"
  let assert Ok(back) = with_builtins(saved_with_builtins(eng))
  let #(seen, back) = run(back, after)
  assert seen == run(eng, after).0
  let #(seen, _) = run(engine.collect_garbage(back), after)
  assert string.starts_with(seen, "'4,kept,2,undefined,true,true,")
}

// enough of them that they are in several parts
pub fn many_functions_come_back_test() {
  let functions =
    int.range(from: 0, to: 700, with: [], run: fn(all, i) {
      let i = int.to_string(i)
      ["function f" <> i <> "(x) { return () => x + " <> i <> " }", ..all]
    })
    |> list.reverse
    |> string.join("\n")
  let all =
    "var sum = 0; for (let i = 0; i < 700; i++) sum += globalThis['f' + i](1)(); sum"
  assert same_after_saving(functions, all) == "245350"
  let assert Ok(back) = with_builtins(saved_with_builtins(started(functions)))
  assert run(back, all).0 == "245350"
}

pub fn an_engine_saved_with_or_without_builtins_loads_only_as_that_test() {
  let eng = started("var n = 1; n")
  assert refused(engine.deserialize(saved_with_builtins(eng)))
  assert refused(with_builtins(saved(eng)))
}

pub fn a_saved_engine_cut_short_is_refused_test() {
  let data = saved(started("function f() { return 1 } f()"))
  let size = bit_array.byte_size(data)
  list.each([30, 31, 40, size / 2, size - 1], fn(kept) {
    let assert Ok(cut) = bit_array.slice(data, 0, kept)
    let result: Result(Engine(Nil), _) = engine.deserialize(cut)
    assert result == Error(IncompatibleSnapshot)
  })
}

pub fn functions_inside_ones_that_have_yet_to_run_come_back_test() {
  let source =
    "function outer(a, b = 2, ...more) {
       const arrow = async (x, { y } = {}) => x + a + (y ?? b);
       function* steps(n) { for (let i = 0; i < n; i++) yield () => i + a; }
       class Shape { #side = a; static made = 0; constructor() { Shape.made++ } get area() { return this.#side ** 2 } }
       class Square extends Shape { get area() { return super.area + b } }
       const deep = () => () => function named(p, q, r) { return [a, b, more.length, p, arguments.length, this.k] };
       function sloppy() { return eval('a + b') }
       return { arrow, steps, Square, Shape, deep, sloppy };
     }
     function twice() { return outer.bind(null, 5) }
     var early = outer(1); early.deep();"
  let after =
    "var late = outer(3, 4, 5, 6), own = twice()(7), heard = [];
     late.arrow(1, { y: 1 }).then(x => heard.push(x)); early.arrow(1).then(x => heard.push(x));
     [late, early, own].map(({ arrow, steps, Square, Shape, deep, sloppy }) => [
       arrow.name, arrow.length, steps.name, steps.length, [...steps(3)].map(f => f()).join(),
       new Square().area, Shape.made, Square.name, deep()().name, deep()().length,
       deep()().call({ k: 'k' }, 8, 9).join(), sloppy() ].join(' ')).join('\\n')"
  let seen = same_after_saving(source, after)
  assert string.contains(
    seen,
    "arrow 1 steps 1 3,4,5 13 1 Square named 3 3,4,2,8,2,k 7",
  )
  let again = fn(eng) {
    let #(_, eng) = run(eng, after)
    run(eng, "heard.join()").0
  }
  assert again(loaded(saved(loaded(saved(started(source)))))) == "'5,4'"
}

pub fn sorting_with_a_function_that_has_yet_to_run_test() {
  let source =
    "var by = {
       up(a, b) { return a - b }, down: (a, b) => b - a, name: (a, b) => a.n - b.n,
       last: (a, b) => a.s < b.s ? 1 : a.s > b.s ? -1 : 0,
     };"
  let after =
    "var nums = Array.from({ length: 12 }, (_, i) => i * 7 % 12), objs = nums.map((n) => ({ n, s: 'k' + n }));
     [nums.toSorted(by.up).join(), nums.toSorted(by.down).join(), objs.toSorted(by.name).map((o) => o.n).join(),
      objs.toSorted(by.last).map((o) => o.s).join()].join(' ')"
  assert same_after_saving(source, after)
    == "'0,1,2,3,4,5,6,7,8,9,10,11 11,10,9,8,7,6,5,4,3,2,1,0 0,1,2,3,4,5,6,7,8,9,10,11 k9,k8,k7,k6,k5,k4,k3,k2,k11,k10,k1,k0'"
}

pub fn what_is_inside_a_function_waits_with_it_test() {
  let inner =
    list.repeat("() => { let a = 1, b = 2; return [a, b, a + b] }", 300)
    |> string.join(", ")
  let eng = started("function holds() { return [" <> inner <> "] }")
  assert own_words(loaded(saved(eng))) < 2000
  assert same_after_saving(
      "function holds() { return [" <> inner <> "] }",
      "holds().length + holds()[299]()[2]",
    )
    == "303"
}
