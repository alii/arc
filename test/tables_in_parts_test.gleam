//// Maps and sets made from more values than go into a table in one step

import arc/engine.{Returned}

fn run(source: String) -> String {
  let assert Ok(#(Returned(value), eng)) = engine.eval(engine.new(), source)
  engine.inspect(eng, value)
}

const kinds =
  "const lists = {
        different: n => Array.from({ length: n }, (_, i) => i * 7),
        again: n => Array.from({ length: n }, (_, i) => i % 16500),
        few: n => Array.from({ length: n }, (_, i) => 'k' + i % 5),
        some: n => Array.from({ length: n }, (_, i) => i % 50 / 2),
        late: n => Array.from({ length: n }, (_, i) => i < n - 9 ? 1 : -i),
        zeros: n => Array.from({ length: n }, (_, i) => [0, -0, NaN, '0', null, undefined, true][i % 7]),
      };
      const sizes = [0, 5, 9, 40, 16384, 16385, 33000];
      const same = (a, b) => a.length === b.length && a.every((v, i) => Object.is(v, b[i]));
      "

pub fn a_set_holds_each_value_where_it_came_first_test() {
  assert run(kinds <> "const wrong = [];
      for (const k in lists) for (const n of sizes) {
        const list = lists[k](n), one = new Set(list), two = new Set();
        for (const v of list) two.add(v);
        if (one.size !== two.size || !same([...one], [...two])) wrong.push(k + n);
        one.delete(list[0]); two.delete(list[0]); one.add('x'); two.add('x');
        if (!same([...one], [...two]) || one.has(list[0])) wrong.push(k + n + ' after');
      }
      wrong.join() + [...new Set(lists.zeros(20000))].map(v => Object.is(v, -0) ? '-0' : String(v))") == "'0,NaN,0,null,undefined,true'"
}

pub fn a_map_has_the_last_value_of_a_key_test() {
  assert run(kinds <> "const wrong = [];
      for (const k of ['again', 'few', 'late']) for (const n of [9, 16385, 17000]) {
        const list = lists[k](n).map((key, i) => [key, i]), one = new Map(list), two = new Map();
        for (const [key, v] of list) two.set(key, v);
        if (one.size !== two.size || !same([...one.keys()], [...two.keys()])) wrong.push(k + n);
        if (!same([...one.values()], [...two.values()])) wrong.push(k + n + ' values');
      }
      wrong.join() + JSON.stringify([...new Map(lists.few(40000).map((key, i) => [key, i]))])") == "'[[\"k0\",39995],[\"k1\",39996],[\"k2\",39997],[\"k3\",39998],[\"k4\",39999]]'"
}
