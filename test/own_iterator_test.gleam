import arc/engine.{Returned}

fn run(body: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(eng, prelude <> "twice(() => {" <> body <> "})")
  engine.inspect(eng, value)
}

// what each program notes, which has to be the same once its code was rebuilt with what
// it had found
const prelude =
  "
  var notes = [];
  const note = (...what) => { notes.push(what.join(' ')); };
  function twice(f) {
    const ran = [];
    for (let i = 0; i < 20; i++) {
      notes = [];
      try { note('gave', f()); } catch (e) { note('threw', e && e.message); }
      ran.push(notes.join());
    }
    return ran.every(r => r === ran[0]) ? ran[0] : 'differs: ' + ran;
  }
  const over = (next, more) => ({ [Symbol.iterator]() { return { next, ...more }; } });
  const upTo = (n, more) => ({ [Symbol.iterator]() { let k = 0; return { next() { return { value: k, done: k++ >= n }; }, ...more }; } });
  const closing = { return() { note('closed'); return {}; } };
"

pub fn a_loop_takes_every_value_test() {
  assert run("let s = 0; for (const x of upTo(5)) s += x; return s;")
    == "'gave 10'"
  assert run(
      "class Count { i = 0; [Symbol.iterator]() { return this; } next() { return this.i < 4 ? { done: false, value: this.i++ } : { done: true, value: 9 }; } }
       const c = new Count(); let s = ''; for (const x of c) s += x; for (const x of c) s += 'again'; return s;",
    )
    == "'gave 0123'"
  assert run(
      "let s = ''; for (const x of upTo(3)) for (const y of upTo(x)) s += x + '' + y + ' '; return s;",
    )
    == "'gave 10 20 21 '"
}

pub fn the_iterator_is_closed_only_when_left_early_test() {
  assert run("for (const x of upTo(3, closing)); return 1;") == "'gave 1'"
  assert run("for (const x of upTo(3, closing)) if (x === 1) break; return 1;")
    == "'closed,gave 1'"
  assert run("for (const x of upTo(3, closing)) return x;") == "'closed,gave 0'"
  assert run(
      "a: for (const y of [1, 2]) for (const x of upTo(3, closing)) continue a; return 1;",
    )
    == "'closed,closed,gave 1'"
  assert run("for (const x of upTo(3, closing)) throw new Error('body');")
    == "'closed,threw body'"
  assert run(
      "'use strict'; for (const x of upTo(3, closing)) { const y = [x]; return y.length; }",
    )
    == "'closed,gave 1'"
  assert run("'use strict'; for (const x of upTo(3, closing)) return;")
    == "'closed,gave '"
  assert run("for (const x of upTo(3)) break; return 1;") == "'gave 1'"
  assert run("for (const x of upTo(3, { return: null })) break; return 1;")
    == "'gave 1'"
}

pub fn what_goes_wrong_in_closing_test() {
  let bad =
    "const bad = { return() { note('closed'); throw new Error('bad'); } };"
  assert run(bad <> "for (const x of upTo(3, bad)) break;")
    == "'closed,threw bad'"
  assert run(bad <> "for (const x of upTo(3, bad)) throw new Error('body');")
    == "'closed,threw body'"
  assert run("for (const x of upTo(3, { return() { return 1; } })) break;")
    == "'threw Iterator return result is not an object'"
  assert run(
      "for (const x of upTo(3, { get return() { note('read'); } })) break; return 1;",
    )
    == "'read,gave 1'"
  assert run("for (const x of upTo(3, { return: 1 })) break;")
    == "'threw iterator.return is not a function'"
}

pub fn a_step_that_throws_closes_nothing_test() {
  let catching = fn(next) {
    run(
      "try { for (const x of over("
      <> next
      <> ", closing)) note(x); } catch (e) { return 'caught ' + e.message; }",
    )
  }
  assert catching("() => { throw new Error('step'); }") == "'gave caught step'"
  assert catching("() => 5") == "'gave caught Iterator result is not an object'"
  assert catching("() => undefined")
    == "'gave caught Iterator result is not an object'"
  assert catching("() => ({ get done() { throw new Error('done'); } })")
    == "'gave caught done'"
  assert catching("() => ({ get value() { throw new Error('value'); } })")
    == "'gave caught value'"
  assert catching("1") == "'gave caught number is not a function'"
}

pub fn a_result_is_read_as_far_as_it_is_needed_test() {
  assert run(
      "let k = 0; for (const x of over(() => ({ get value() { note('value'); return k; }, get done() { note('done'); return ++k > 2; } }))) note(x); return k;",
    )
    == "'done,value,1,done,value,2,done,gave 3'"
  assert run(
      "let k = 0; for (const x of over(() => k++ < 1 ? {} : { done: 'yes', get value() { note('value'); } })) note(x); return k;",
    )
    == "',gave 2'"
  assert run(
      "let k = 0; const proto = { get done() { return k > 1; } }; for (const x of over(() => ({ value: k++, __proto__: proto }))) note(x); return k;",
    )
    == "'0,gave 2'"
}

pub fn what_is_no_iterator_test() {
  assert run("for (const x of { [Symbol.iterator]() { return 5; } });")
    == "'threw Result of the Symbol.iterator method is not an object'"
  assert run("for (const x of { [Symbol.iterator]: 5 });")
    == "'threw object is not iterable'"
  assert run(
      "for (const x of { [Symbol.iterator]() { throw new Error('made'); } });",
    )
    == "'threw made'"
  assert run(
      "let reads = 0; const it = { get next() { reads++; return () => ({ done: reads > 5 || ++reads > 3 }); } }; for (const x of { [Symbol.iterator]: () => it }); return reads;",
    )
    == "'gave 4'"
}

pub fn a_pattern_takes_what_it_names_test() {
  assert run("const [a, b] = upTo(5, closing); return [a, b];")
    == "'closed,gave 0,1'"
  assert run("const [a, b, c] = upTo(2, closing); return [a, b, c];")
    == "'gave 0,1,'"
  assert run("const [a, ...b] = upTo(4, closing); return a + '/' + b;")
    == "'gave 0/1,2,3'"
  assert run(
      "const [a = (() => { throw new Error('init'); })()] = upTo(0, closing);",
    )
    == "'threw init'"
  assert run(
      "const [a, b = (() => { throw new Error('init'); })()] = over(() => ({}), closing);",
    )
    == "'closed,threw init'"
}

pub fn a_generator_passes_another_iterator_on_test() {
  assert run("function* g() { return yield* upTo(3); } return [...g()];")
    == "'gave 0,1,2'"
  assert run(
      "let k = 0; function* g() { note('got', yield* over(v => { note('sent', v); return { value: k++, done: k > 2 }; })); }
       const it = g(); it.next('a'); it.next('b'); return it.next('c').done;",
    )
    == "'sent ,sent b,sent c,got 2,gave true'"
  assert run(
      "function* g() { try { yield* over(() => { throw new Error('step'); }); } catch (e) { yield e.message; } } return [...g()];",
    )
    == "'gave step'"
  assert run(
      "function* g() { try { yield* over(() => 5); } catch (e) { yield e.message; } } return [...g()];",
    )
    == "'gave Iterator result is not an object'"
  assert run(
      "function* g() { yield* upTo(3, closing); } for (const x of g()) break; return 1;",
    )
    == "'closed,gave 1'"
}

pub fn a_method_can_be_any_function_test() {
  assert run(
      "let k = 0; let s = 0; for (const x of over(function () { return { value: k++, done: k > 3 }; }.bind(null))) s += x; return s;",
    )
    == "'gave 3'"
  assert run(
      "'use strict'; let k = 0, s = 0; const step = () => ({ value: k++, done: k > 3 }); for (const x of over(() => step())) s += x; return s;",
    )
    == "'gave 3'"
  assert run(
      "let s = 0; for (const x of { *[Symbol.iterator]() { yield 1; yield 2; } }) s += x; return s;",
    )
    == "'gave 3'"
  assert run(
      "let n = 0; const deep = over(() => { f(); return { done: true }; }); function f() { n++; for (const x of deep); } try { f(); } catch (e) { return e.constructor.name + (n > 1000); }",
    )
    == "'gave RangeErrortrue'"
}

pub fn builtins_go_through_an_iterator_to_its_end_test() {
  assert run(
      "const uses = [x => new Set(x), x => Array.from(x), x => Array.from(x, (v, i) => v * i), x => new Uint8Array(x), x => Iterator.from(x).toArray(),
         x => Iterator.from(x).map((v, i) => v * i).toArray(), x => [Iterator.from(x).reduce((a, b) => a + b)], x => Iterator.from(x).drop(2).toArray()];
       const pairs = over(); let k;
       pairs[Symbol.iterator] = () => { k = 0; return { next: () => k < 3 ? { value: ['k' + k, k++], done: false } : { value: undefined, done: true } }; };
       return uses.map(f => [...f(upTo(5, closing))].join('')).join(' ') + JSON.stringify([...new Map(pairs), Object.fromEntries(pairs)]);",
    )
    == "'gave 01234 01234 014916 01234 01234 014916 10 234[[\"k0\",0],[\"k1\",1],[\"k2\",2],{\"k0\":0,\"k1\":1,\"k2\":2}]'"
}

pub fn builtins_read_a_result_as_far_as_they_need_it_test() {
  assert run(
      "const seen = i => ({ get done() { note('done'); return i > 2 ? 'yes' : 0; }, get value() { note('value'); return i; } });
       const uses = [x => new Set(x), x => Array.from(x), x => Array.from(x, v => v), x => Iterator.from(x).toArray(), x => Iterator.from(x).drop(1).toArray(), x => [Iterator.from(x).drop(1).next().value]];
       return uses.map(f => { let i = 0; note('/'); return [...f(over(() => seen(i++)))].join(''); }).join(' ');",
    )
    == "'/,done,value,done,value,done,value,done,/,done,value,done,value,done,value,done,/,done,value,done,value,done,value,done,/,done,value,done,value,done,value,done,/,done,done,value,done,value,done,/,done,done,value,gave 012 012 012 012 12 1'"
}

pub fn builtins_take_any_result_test() {
  assert run(
      "const of = (...results) => Array.from(over(() => results.shift())).map(v => typeof v + v).join();
       const extra = [1]; extra.value = 5;
       return [of({ value: 1 }, { done: 0 }, { done: null, value: 2 }, extra, { done: 1 }), of(Object.create({ value: 3, done: false }), { done: true }), of({ value: 1, done: false, more: 2 }, { __proto__: null, done: true })].join('/');",
    )
    == "'gave number1,undefinedundefined,number2,number5/number3/number1'"
}

pub fn a_step_for_a_builtin_that_goes_wrong_test() {
  assert run(
      "const uses = [x => new Set(x), x => Array.from(x), x => Array.from(x, v => v), x => new Map(x), x => Iterator.from(x).toArray(), x => Iterator.from(x).drop(1).toArray(), x => Iterator.from(x).forEach(v => v)];
       const ways = [() => { throw new Error('broken'); }, () => 5, () => ({ get done() { throw new Error('no done'); } }), () => ({ get value() { throw new Error('no value'); } })];
       return uses.map(f => ways.map(way => { let i = 0; try { f(over(() => i++ ? way() : { value: [1, 2], done: false }, closing)); return 'fine'; } catch (e) { return e instanceof TypeError ? 'TypeError' : e.message; } }).join()).join(' / ');",
    )
    == "'gave broken,TypeError,no done,no value / broken,TypeError,no done,no value / broken,TypeError,no done,no value / broken,TypeError,no done,no value / broken,TypeError,no done,no value / broken,TypeError,no done,no value / broken,TypeError,no done,no value'"
}

pub fn next_is_looked_up_once_for_a_builtin_test() {
  assert run(
      "return [x => new Set(x), x => Array.from(x), x => Iterator.from(x).toArray()].map(f => {
         let k = 0; const it = { next() { note(this === it, arguments.length); it.next = () => ({ done: true }); return { value: k, done: k++ > 2 }; } };
         return [...f({ [Symbol.iterator]: () => it })].join('');
       }).join(' ');",
    )
    == "'true 0,true 0,true 0,true 0,true 0,true 0,true 0,true 0,true 0,true 0,true 0,true 0,gave 012 012 012'"
}
