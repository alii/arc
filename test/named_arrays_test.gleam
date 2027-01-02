//// Arrays with properties of their own next to the elements, like what a regex
//// matched, and arrays made with a length and filled later.

import arc/engine.{Returned}

fn result(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const made =
  "
  const named = () => Object.assign([3, 1, 2], { n: 1 });
  const keys = a => Reflect.ownKeys(a).join();
  const attempt = f => { try { return f(); } catch (e) { return e.name; } };
"

pub fn names_stay_when_elements_move_test() {
  let all =
    "[a => a.push(4), a => a.pop(), a => a.shift(), a => a.unshift(0), a => a.reverse(),
      a => a.splice(0, 2), a => a.fill(0), a => a.sort(), a => a.sort((p, q) => p - q)]"
  assert result(
      made
      <> all
      <> ".map(act => { const a = named(); act(a); return a + ' ' + a.length + a.n; }).join('; ')",
    )
    == "'3,1,2,4 41; 3,1 21; 1,2 21; 0,3,1,2 41; 2,1,3 31; 2 11; 0,0,0 31; 1,2,3 31; 1,2,3 31'"
}

pub fn what_is_made_has_no_names_test() {
  let all =
    "[a => a.slice(), a => a.concat(4), a => a.map(x => x), a => a.filter(x => x > 1),
      a => [...a], a => Array.from(a), a => a.toSorted(), a => a.with(0, 1)]"
  assert result(made <> all <> ".map(act => keys(act(named()))).join('; ')")
    == "'0,1,2,length; 0,1,2,3,length; 0,1,2,length; 0,1,length; 0,1,2,length; 0,1,2,length; 0,1,2,length; 0,1,2,length'"
}

pub fn a_match_is_read_like_an_array_test() {
  assert result(
      "const m = /(a)(b)?(c)/.exec('xac');
      const [all, , b = 'none', ...rest] = m;
      const seen = [];
      for (const x of m) seen.push(x);
      [all, b, rest, m.slice(1), seen, [...m], new Set(m).size, JSON.stringify(m),
        String.raw({ raw: m }, 1), ((...p) => p.length)(...m), Math.max.apply(null, [1].concat(m)),
        m.index, m.input].map(String).join('; ')",
    )
    == "'ac; none; c; a,,c; ac,a,,c; ac,a,,c; 4; [\"ac\",\"a\",null,\"c\"]; ac1aundefinedc; 4; NaN; 1; xac'"
}

pub fn an_element_that_is_not_plain_is_asked_for_test() {
  let all =
    "[a => [...a], a => { const [x, y] = a; return y; }, a => { const [x, ...r] = a; return r; },
      a => Array.from(a), a => [0].concat(a), a => Math.max(...a), a => Math.max.apply(null, a),
      a => JSON.stringify(a), a => a.map(x => x), a => a.slice(), a => a.includes(9),
      a => { let n = 0; for (const x of a) n += x; return n; }, a => a.toSorted((p, q) => p - q)]"
  assert result(made <> all <> ".map(act => {
        const a = named();
        Object.defineProperty(a, 1, { get: () => 9 });
        return String(act(a));
      }).join('; ')") == "'3,9,2; 9; 9,2; 3,9,2; 0,3,9,2; 9; 9; [3,9,2]; 3,9,2; 3,9,2; true; 14; 2,3,9'"
}

pub fn own_methods_and_marks_count_test() {
  assert result(
      made <> "const own = (k, v) => { const a = named(); a[k] = v; return a; };
      const iterated = own(Symbol.iterator, function* () { yield 'own'; });
      const [first, ...rest] = iterated;
      const apart = own(Symbol.isConcatSpreadable, false);
      const species = own('constructor', { [Symbol.species]: function (n) { this.made = n; } });
      [[...iterated], first, rest.length, new Set(iterated).size, Math.max(...iterated),
        [0].concat(apart).length, apart.concat(0).length,
        JSON.stringify([own('toJSON', () => 'mine'), own('toJSON', 1)]),
        species.slice().made, species.map(x => x).made, species.filter(x => x).length,
        species.concat().made].map(String).join('; ')",
    )
    == "'own; own; 0; 1; NaN; 2; 2; [\"mine\",[3,1,2]]; 3; 3; undefined; 0'"
}

pub fn locked_arrays_stay_as_they_are_test() {
  let locks =
    "[a => Object.freeze(a), a => Object.seal(a), a => Object.preventExtensions(a),
      a => Object.defineProperty(a, 'length', { writable: false })]"
  let acts =
    "[a => a.sort().join(), a => a.reverse().join(), a => a.push(1), a => a.pop(), a => a.shift(),
      a => a.fill(0).join(), a => a.map(x => x).push(1)]"
  assert result(
      made
      <> locks
      <> ".map(lock => "
      <> acts
      <> ".map(act => attempt(() => act(lock(named())))).join(' ')).join('; ')",
    )
    == "'TypeError TypeError TypeError TypeError TypeError TypeError 4; 1,2,3 2,1,3 TypeError TypeError TypeError 0,0,0 4; 1,2,3 2,1,3 TypeError 2 3 0,0,0 4; 1,2,3 2,1,3 TypeError TypeError TypeError 0,0,0 4'"
}

pub fn an_array_made_with_a_length_is_filled_in_any_order_test() {
  assert result(
      "const fill = (n, order) => {
        const a = new Array(n);
        for (const i of order) a[i] = i * 2;
        return a;
      };
      const up = [...Array(70).keys()], down = up.toReversed(), some = [3, 1];
      [fill(70, up), fill(70, down), fill(70, some)].map(a => {
        a.push('end');
        return [a.length, 2 in a, a[3], a.map(x => 1).filter(x => x).length, a.indexOf('end'),
          Object.keys(a).length, a.pop(), a.length].join();
      }).join('; ')",
    )
    == "'71,true,6,71,70,71,end,70; 71,true,6,71,70,71,end,70; 71,false,6,3,70,3,end,70'"
}

pub fn a_callback_may_change_the_array_test() {
  assert result(made <> "const during = (act, method = 'map') => {
        const a = named();
        const r = a[method]((x, i) => { if (i === 0) act(a); return x; });
        return r + ' ' + a.n + a.length;
      };
      [during(a => { a[2] = 'x'; }), during(a => a.pop()), during(a => a.push(4)),
        during(a => { a.other = 1; }), during(a => { delete a[1]; }, 'filter')].join('; ')") == "'3,1,x 13; 3,1, 12; 3,1,2 14; 3,1,2 13; 3,2 13'"
}
