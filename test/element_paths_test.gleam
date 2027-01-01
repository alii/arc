//// elements read and written where there is none, and arrays cut by their length.
//// Expected strings are what Node prints

import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

pub fn absent_elements_ask_the_prototypes_test() {
  assert run(
      "
  const seen = [], up = { 1: 'up', '-1': 'minus', get 4() { return this.length } };
  const over = a => Object.setPrototypeOf(a, Object.assign(Object.create(Array.prototype), { 1: 'over' }));
  const args = function () { return arguments };
  for (const a of [[0, , 2], over([0, , 2]), Object.setPrototypeOf([0, , 2], up), args(0), args.call(0, 0, 1, 2),
                   Object.setPrototypeOf([7], [8, 9]), [0, , 2].slice(1)]) {
    seen.push([a[0], a[1], a[2], a[3], a[4], a[-1], a[1.5], a[4294967295], a['-1']].join());
  }
  Array.prototype[3] = 'late';
  seen.push([[0, 1][3], args(1)[3]].join());
  delete Array.prototype[3];
  Object.prototype[3] = 'later';
  seen.push([[0, 1][3], args(1)[3]].join());
  seen.join('|')
  ",
    )
    == "'0,,2,,,,,,|0,over,2,,,,,,|0,up,2,,3,minus,,,minus|0,,,,,,,,|0,1,2,,,,,,|7,9,,,,,,,|,2,,,,,,,|late,|later,later'"
}
