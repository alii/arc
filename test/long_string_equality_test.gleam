import arc/engine.{Returned}

fn run(source: String) -> String {
  let eng = engine.new()
  let assert Ok(#(Returned(value), eng)) = engine.eval(eng, source)
  engine.inspect(eng, value)
}

// long text that was joined is held differently from text made in one go
pub fn equal_long_strings_are_equal_however_they_were_made_test() {
  assert run(
      "
  var wrong = [];
  for (var n of [1, 10, 16, 17, 40, 130, 4097, 20000]) {
    var once = '\\u2026'.repeat(n * 2), joined = '\\u2026'.repeat(n) + '\\u2026'.repeat(n);
    var other = once.slice(1) + 'x';
    var literal = (0, eval)('(s) => [s === \"' + once + '\", s !== \"' + once + '\", s == \"' + once + '\"].join()');
    var switched = (0, eval)('(s) => { switch (s) { case \"' + once + '\": return true; default: return false; } }');
    var checks = {
      strict: once === joined, strictBack: joined === once, loose: once == joined,
      not: !(once !== joined), notLoose: !(once != joined), is: Object.is(once, joined),
      branch: once === joined ? true : false,
      includes: [once].includes(joined), indexOf: [once].indexOf(joined) === 0,
      lastIndexOf: [once].lastIndexOf(joined) === 0, map: new Map([[once, 1]]).has(joined),
      set: new Set([once, joined]).size === 1, key: joined in { [once]: 1 },
      literal: literal(joined) === 'true,false,true' && literal(once) === 'true,false,true',
      switched: switched(joined) && switched(once) && !switched(other),
      wrapped: new String(once) == joined,
      different: other !== joined && joined !== other && other != joined && !Object.is(other, joined),
    };
    for (var name in checks) if (!checks[name]) wrong.push(name + ' ' + n);
  }
  wrong.join() + '|'
  ",
    )
    == "'|'"
}
