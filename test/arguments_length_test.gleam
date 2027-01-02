//// The length of an arguments object is a property that code can change, and its
//// elements can be more than the arguments of the call.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  function args() { return arguments; }
  function strict() { 'use strict'; return arguments; }
  function each(a) {
    let seen = [];
    for (const x of a) seen.push(x);
    const [first, second, third] = a;
    return [seen, [...a], Array.from(a), [first, second, third], Math.max(...a)].join('/');
  }
"

pub fn iteration_follows_the_length_test() {
  assert result(made <> "[args, strict].map(f => {
    const a = f(1, 2, 3);
    a.length = 2;
    return each(a);
  }).join(' ')") == "'1,2/1,2/1,2/1,2,/2 1,2/1,2/1,2/1,2,/2'"
  assert result(made <> "const a = args(1, 2);
    a.length = 3;
    each(a)") == "'1,2,/1,2,/1,2,/1,2,/NaN'"
  assert result(made <> "const a = args(1, 2);
    a.length = '1.5';
    each(a)") == "'1/1/1/1,,/1'"
  assert result(made <> "const a = args(1, 2);
    delete a.length;
    each(a)") == "'///,,/-Infinity'"
  assert result(made <> "const a = args(1, 2);
    Object.defineProperty(a, 'length', { get: () => 1 });
    each(a)") == "'1/1/1/1,,/1'"
}

pub fn length_that_changes_during_a_loop_test() {
  assert result(made <> "const a = args(1, 2, 3, 4), seen = [];
    for (const x of a) { seen.push(x); if (x === 2) a.length = 3; }
    seen.join()") == "'1,2,3'"
}

pub fn elements_that_are_missing_or_odd_test() {
  assert result(made <> "const a = args(1, 2, 3);
    delete a[1];
    Object.defineProperty(a, 2, { get: () => 'got' });
    Object.prototype[1] = 'far';
    const s = each(a);
    delete Object.prototype[1];
    s") == "'1,far,got/1,far,got/1,far,got/1,far,got/NaN'"
}

pub fn keys_list_elements_past_the_arguments_test() {
  assert result(made <> "const a = args('a', 'b');
    a[2] = 'c';
    a[300] = 'd';
    const all = [];
    for (const k in a) all.push(k);
    [all, Object.keys(a), JSON.stringify(a), Reflect.ownKeys(a).length, a.length].join(' ')") == "'0,1,2,300 0,1,2,300 {\"0\":\"a\",\"1\":\"b\",\"2\":\"c\",\"300\":\"d\"} 7 2'"
}

pub fn a_changed_length_is_how_many_are_applied_test() {
  assert result(made <> "function count() { return arguments.length; }
    const changes = [
      a => { a.length = -1; },
      a => { delete a[Symbol.iterator]; a.length = -1; },
      a => { a.length = 1; },
      a => { a.length = 3; },
      a => { a.length = '1'; },
    ];
    changes.map(change => {
      const a = args(1, 2);
      change(a);
      return [count.apply(null, a), Math.max.apply(null, a), Reflect.construct(Array, a).length];
    }).join(' ')") == "'0,-Infinity,0 0,-Infinity,0 1,1,1 3,NaN,3 1,1,1'"
}

pub fn a_length_that_is_an_object_is_asked_for_a_number_test() {
  assert result(made <> "const a = args(1, 2, 3);
    a.length = { valueOf: () => 2 };
    const seen = [];
    for (const x of a) seen.push(x);
    const [x, ...rest] = a;
    [seen, [...a], rest, Math.max(...a), Array.from(a)].join(' ')") == "'1,2 1,2 2 2 1,2'"
}
