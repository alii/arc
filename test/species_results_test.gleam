//// A class that extends Array may say what its methods put their results in, and can then
//// look at that from a callback or a getter. Each value has to be there before the next
//// one is asked for. Node gives the same answers

import arc/engine.{Returned}
import gleam/list

const program =
  "
(name => {
  let held, log = [];
  const look = () => held.length + ':' + Array.from(held, (x, i) => i in held ? x : '_').join('');
  class Seen extends Array { static get [Symbol.species]() { return function (n) { return held = n === undefined ? [] : new Array(n); } } }
  // the second value can't be written
  class Locked extends Array { static get [Symbol.species]() { return function () { held = []; Object.defineProperty(held, 1, { value: 0 }); return held; } } }
  const steps = {
    map: (a, f) => a.map(f), filter: (a, f) => a.filter(f), flatMap: (a, f) => a.flatMap(f), nested: (a, f) => a.flatMap(x => [f(x), [x]]),
    slice: a => a.slice(0, 3), splice: a => a.splice(0, 3), flat: a => a.flat(), concat: a => a.concat([7, 8]),
  };
  return [Seen, Locked].map(C => {
    log = [];
    const a = new C();
    for (let i = 1; i < 4; i++) Object.defineProperty(a, i - 1, { get() { log.push(look()); return i === 2 ? [2, 2] : i }, configurable: true, enumerable: true });
    let r;
    try { r = steps[name](a, x => { log.push(look()); return x }).length } catch (e) { r = e.name }
    return r + ' ' + log.join(' ');
  }).join(', ');
})"

const expected = [
  #(
    "map",
    "3 3:___ 3:___ 3:1__ 3:1__ 3:12,2_ 3:12,2_, TypeError 2:_0 2:_0 2:10 2:10",
  ),
  #("filter", "3 0: 0: 1:1 1:1 2:12,2 2:12,2, TypeError 2:_0 2:_0 2:10 2:10"),
  #("flatMap", "4 0: 0: 1:1 1:1 3:122 3:122, TypeError 2:_0 2:_0 2:10 2:10"),
  #("nested", "6 0: 0: 2:11 2:11 4:112,22,2 4:112,22,2, TypeError 2:_0 2:_0"),
  #("slice", "3 3:___ 3:1__ 3:12,2_, TypeError 2:_0 2:10"),
  #("splice", "3 3:___ 3:1__ 3:12,2_, TypeError 2:_0 2:10"),
  #("flat", "4 0: 1:1 3:122, TypeError 2:_0 2:10"),
  #("concat", "5 0: 1:1 2:12,2, TypeError 2:_0 2:10"),
]

pub fn results_are_written_one_by_one_test() {
  use #(name, answer) <- list.each(expected)
  let assert Ok(#(Returned(value), eng)) =
    engine.eval(engine.new(), program <> "('" <> name <> "')")
  assert #(name, engine.inspect(eng, value)) == #(name, "'" <> answer <> "'")
}
